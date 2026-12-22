//! From CLI metadata to catalog types: the public types of one assembly and
//! their public members, read in safe Rust with no .NET runtime.

use std::borrow::Cow;
use std::collections::{HashMap, HashSet, VecDeque};

use crate::bytes::to_usize;
use crate::catalog::{
    DotnetMember, DotnetMemberKind, DotnetParam, DotnetType, DotnetTypeKind, MAX_CATALOG_TYPES,
    MAX_MEMBERS_PER_TYPE, ParamMode,
};
use crate::error::MetadataError;
use crate::metadata::Metadata;
use crate::pe::PeImage;
use crate::schema::{
    self, ASSEMBLY, ASSEMBLY_REF, EVENT, EVENT_MAP, FIELD, GENERIC_PARAM, INTERFACE_IMPL,
    METHOD_DEF, METHOD_SEMANTICS, MODULE, NESTED_CLASS, PARAM, PROPERTY, PROPERTY_MAP, TYPE_DEF,
    TYPE_REF,
};
use crate::signature::{self, Scope, TypeNames};

/// The deepest nesting of types the reader follows when it names a nested type.
pub const MAX_NESTING_DEPTH: u32 = 64;

const TYPE_VISIBILITY_MASK: u32 = 0x7;
const TYPE_PUBLIC: u32 = 1;
const TYPE_NESTED_PUBLIC: u32 = 2;
const TYPE_INTERFACE: u32 = 0x20;
const TYPE_SEALED: u32 = 0x100;
const MEMBER_ACCESS_MASK: u32 = 0x7;
const MEMBER_PUBLIC: u32 = 6;
const MEMBER_STATIC: u32 = 0x10;
const FIELD_LITERAL: u32 = 0x40;
const PARAM_IN: u32 = 0x1;
const PARAM_OUT: u32 = 0x2;
const SEMANTICS_SETTER: u32 = 0x1;
const SEMANTICS_GETTER: u32 = 0x2;
const SEMANTICS_ADD_ON: u32 = 0x8;

const TYPE_DEF_OR_REF_TAGS: u32 = 2;
const TYPE_SPEC_TABLE: u8 = 0x1B;

/// The most public members the reader collects from one assembly.
const MAX_MEMBERS_PER_ASSEMBLY: usize = 500_000;
/// The most `Param` rows one method may claim.
const MAX_PARAMS_PER_METHOD: usize = 1_024;
/// The most parameters the reader handles for one assembly.
const MAX_PARAMS_PER_ASSEMBLY: usize = 1_000_000;

/// The public surface of one assembly.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Assembly {
    /// The simple name of the assembly, from its `Assembly` table row.
    pub name: String,
    /// Its public types, in the order of its `TypeDef` table.
    pub types: Vec<DotnetType>,
    /// Its interfaces that are not public, each with the names that its
    /// `implements` would hold.
    hidden: Vec<(InterfaceKey, Vec<String>)>,
    /// The definition that each name of an `implements` list stands for.
    targets: Targets,
}

/// An interface by where it is defined: the assembly in lower case, and the
/// name as the metadata writes it, with its arity.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct InterfaceKey {
    assembly: String,
    name: String,
}

type Targets = HashMap<String, InterfaceKey>;

/// Take the interfaces that are not public out of each `implements` list of
/// `assemblies`, and put the public interfaces that each one inherits in its
/// place. ABL cannot name such an interface, so it gives a class no member that
/// ABL can call, and its name would only leave the hierarchy incomplete. An
/// interface of an assembly that is not in `assemblies` stays.
pub(crate) fn leave_out_hidden_interfaces(assemblies: &mut [Assembly]) {
    let sources: Vec<_> = assemblies
        .iter_mut()
        .map(|a| {
            (
                std::mem::take(&mut a.targets),
                std::mem::take(&mut a.hidden),
            )
        })
        .collect();
    let mut hidden = HashMap::new();
    for (targets, found) in &sources {
        for (key, inherited) in found {
            hidden.entry(key).or_insert((inherited, targets));
        }
    }
    for (assembly, (targets, _)) in assemblies.iter_mut().zip(&sources) {
        for ty in &mut assembly.types {
            let mut seen = HashSet::new();
            let mut pending: VecDeque<_> = ty.implements.drain(..).map(|n| (n, targets)).collect();
            while let Some((name, targets)) = pending.pop_front() {
                let found = targets.get(&name).and_then(|key| hidden.get_key_value(key));
                match found {
                    // `seen` bounds the walk: each hidden interface once.
                    Some((key, (inherited, targets))) => {
                        if seen.insert(*key) {
                            pending.extend(inherited.iter().map(|n| (n.clone(), *targets)));
                        }
                    }
                    None if ty.implements.contains(&name) => {}
                    None => ty.implements.push(name),
                }
            }
        }
    }
}

/// Read the public types of the assembly in `bytes`, a PE32 or PE32+ file.
///
/// A malformed file gives an error. A malformed part of a well-formed file (a
/// signature that does not decode, a name outside the heap) drops that member
/// or type and keeps the rest, so one bad row never hides a whole assembly.
pub fn read_assembly(bytes: &[u8]) -> Result<Assembly, MetadataError> {
    let image = PeImage::parse(bytes)?;
    let metadata = Metadata::parse(image.metadata()?)?;
    validate_list_indices(&metadata)?;
    let index = Index::build(&metadata);
    let mut context = Context {
        meta: &metadata,
        index: &index,
        budget: AssemblyBudget::default(),
        targets: Targets::new(),
    };
    let name = context.assembly_name();
    let types = context.public_types()?;
    let hidden = context.hidden_interfaces();
    Ok(Assembly {
        name,
        types,
        hidden,
        targets: context.targets,
    })
}

/// ECMA-335 II.22 requires each list column to be non-decreasing: row `n + 1`
/// starts where row `n` ends. A decrease makes the ranges overlap and lets a
/// small table name the same members again and again.
fn validate_list_indices(meta: &Metadata<'_>) -> Result<(), MetadataError> {
    for (table, column) in [(TYPE_DEF, 4), (TYPE_DEF, 5), (METHOD_DEF, 5)] {
        let mut previous = 0;
        for row in 1..=meta.tables().rows(table) {
            let Some(value) = meta.tables().cell(table, row, column) else {
                return Err(MetadataError::BadTables("missing list index"));
            };
            if value < previous {
                return Err(MetadataError::BadTables("decreasing list index"));
            }
            previous = value;
        }
    }
    Ok(())
}

/// Maps built once from the tables that relate rows to rows.
struct Index {
    /// Nested `TypeDef` row to its enclosing row.
    nested: HashMap<u32, u32>,
    /// `TypeDef` row to its generic parameter names, in order.
    type_params: HashMap<u32, Vec<String>>,
    /// `MethodDef` row to its generic parameter names, in order.
    method_params: HashMap<u32, Vec<String>>,
    /// `TypeDef` row to the coded `TypeDefOrRef` values it implements.
    interfaces: HashMap<u32, Vec<u32>>,
    /// `TypeDef` row to its `Property` rows.
    properties: HashMap<u32, Vec<u32>>,
    /// `TypeDef` row to its `Event` rows.
    events: HashMap<u32, Vec<u32>>,
    /// `Property` row to its accessors.
    property_accessors: HashMap<u32, Accessors>,
    /// `Event` row to its accessors.
    event_accessors: HashMap<u32, Accessors>,
    /// `MethodDef` rows that a property or event owns.
    accessor_methods: HashSet<u32>,
}

#[derive(Default, Clone, Copy)]
struct Accessors {
    getter: Option<u32>,
    setter: Option<u32>,
    adder: Option<u32>,
}

/// The work the reader has done for one assembly.
#[derive(Default)]
struct AssemblyBudget {
    members: usize,
    params: usize,
}

impl AssemblyBudget {
    fn add_member(&mut self) -> Result<(), MetadataError> {
        let next = self
            .members
            .checked_add(1)
            .ok_or(MetadataError::LimitExceeded("members of one assembly"))?;
        if next > MAX_MEMBERS_PER_ASSEMBLY {
            return Err(MetadataError::LimitExceeded("members of one assembly"));
        }
        self.members = next;
        Ok(())
    }

    fn add_params(&mut self, count: usize) -> Result<(), MetadataError> {
        let next = self
            .params
            .checked_add(count)
            .ok_or(MetadataError::LimitExceeded("parameters of one assembly"))?;
        if next > MAX_PARAMS_PER_ASSEMBLY {
            return Err(MetadataError::LimitExceeded("parameters of one assembly"));
        }
        self.params = next;
        Ok(())
    }
}

impl Index {
    fn build(meta: &Metadata<'_>) -> Self {
        let tables = meta.tables();
        let mut index = Index {
            nested: HashMap::new(),
            type_params: HashMap::new(),
            method_params: HashMap::new(),
            interfaces: HashMap::new(),
            properties: HashMap::new(),
            events: HashMap::new(),
            property_accessors: HashMap::new(),
            event_accessors: HashMap::new(),
            accessor_methods: HashSet::new(),
        };
        for row in 1..=tables.rows(NESTED_CLASS) {
            if let (Some(nested), Some(outer)) = (
                tables.cell(NESTED_CLASS, row, 0),
                tables.cell(NESTED_CLASS, row, 1),
            ) {
                index.nested.insert(nested, outer);
            }
        }
        index.read_generic_params(meta);
        for row in 1..=tables.rows(INTERFACE_IMPL) {
            if let (Some(class), Some(interface)) = (
                tables.cell(INTERFACE_IMPL, row, 0),
                tables.cell(INTERFACE_IMPL, row, 1),
            ) {
                index.interfaces.entry(class).or_default().push(interface);
            }
        }
        index.properties = members_by_parent(meta, PROPERTY_MAP, PROPERTY);
        index.events = members_by_parent(meta, EVENT_MAP, EVENT);
        index.read_semantics(meta);
        index
    }

    fn read_generic_params(&mut self, meta: &Metadata<'_>) {
        let tables = meta.tables();
        let mut found: Vec<(bool, u32, u32, String)> = Vec::new();
        for row in 1..=tables.rows(GENERIC_PARAM) {
            let (Some(number), Some(owner), Some(name)) = (
                tables.cell(GENERIC_PARAM, row, 0),
                tables.cell(GENERIC_PARAM, row, 2),
                tables
                    .cell(GENERIC_PARAM, row, 3)
                    .and_then(|i| meta.string(i)),
            ) else {
                continue;
            };
            // TypeOrMethodDef: one tag bit, 0 is a type and 1 is a method.
            found.push((owner & 1 == 1, owner >> 1, number, name.into_owned()));
        }
        found.sort_by_key(|(is_method, owner, number, _)| (*is_method, *owner, *number));
        for (is_method, owner, _, name) in found {
            let map = if is_method {
                &mut self.method_params
            } else {
                &mut self.type_params
            };
            map.entry(owner).or_default().push(name);
        }
    }

    fn read_semantics(&mut self, meta: &Metadata<'_>) {
        let tables = meta.tables();
        for row in 1..=tables.rows(METHOD_SEMANTICS) {
            let (Some(kind), Some(method), Some(association)) = (
                tables.cell(METHOD_SEMANTICS, row, 0),
                tables.cell(METHOD_SEMANTICS, row, 1),
                tables.cell(METHOD_SEMANTICS, row, 2),
            ) else {
                continue;
            };
            // HasSemantics: one tag bit, 0 is an event and 1 is a property.
            let (target, owner) = if association & 1 == 0 {
                (&mut self.event_accessors, association >> 1)
            } else {
                (&mut self.property_accessors, association >> 1)
            };
            let accessors = target.entry(owner).or_default();
            if kind & SEMANTICS_GETTER != 0 {
                accessors.getter = Some(method);
            }
            if kind & SEMANTICS_SETTER != 0 {
                accessors.setter = Some(method);
            }
            if kind & SEMANTICS_ADD_ON != 0 {
                accessors.adder = Some(method);
            }
            self.accessor_methods.insert(method);
        }
    }
}

/// The member rows of each parent, from a map table (`PropertyMap`,
/// `EventMap`): each map row starts a run that ends where the next one starts.
fn members_by_parent(meta: &Metadata<'_>, map: u8, member: u8) -> HashMap<u32, Vec<u32>> {
    let tables = meta.tables();
    let mut runs: Vec<(u32, u32)> = Vec::new();
    for row in 1..=tables.rows(map) {
        if let (Some(parent), Some(start)) = (tables.cell(map, row, 0), tables.cell(map, row, 1)) {
            runs.push((start, parent));
        }
    }
    runs.sort_unstable();
    let end_of_table = tables.rows(member).saturating_add(1);
    let mut by_parent: HashMap<u32, Vec<u32>> = HashMap::new();
    for (position, (start, parent)) in runs.iter().enumerate() {
        let end = runs
            .get(position + 1)
            .map_or(end_of_table, |(next, _)| (*next).min(end_of_table));
        by_parent
            .entry(*parent)
            .or_default()
            .extend(*start..end.max(*start));
    }
    by_parent
}

struct Context<'m, 'a> {
    meta: &'m Metadata<'a>,
    index: &'m Index,
    budget: AssemblyBudget,
    targets: Targets,
}

impl Context<'_, '_> {
    fn text(&self, table: u8, row: u32, column: usize) -> Cow<'_, str> {
        self.meta
            .tables()
            .cell(table, row, column)
            .and_then(|index| self.meta.string(index))
            .unwrap_or(Cow::Borrowed(""))
    }

    fn flags(&self, table: u8, row: u32, column: usize) -> u32 {
        self.meta.tables().cell(table, row, column).unwrap_or(0)
    }

    fn assembly_name(&self) -> String {
        let name = self.text(ASSEMBLY, 1, 7);
        if !name.is_empty() {
            return name.into_owned();
        }
        let module = self.text(MODULE, 1, 1);
        module.strip_suffix(".dll").unwrap_or(&module).to_string()
    }

    fn public_types(&mut self) -> Result<Vec<DotnetType>, MetadataError> {
        let mut types = Vec::new();
        for row in 1..=self.meta.tables().rows(TYPE_DEF) {
            if !self.is_exported(row, 0) || self.text(TYPE_DEF, row, 1).starts_with('<') {
                continue;
            }
            if types.len() >= MAX_CATALOG_TYPES {
                return Err(MetadataError::LimitExceeded("types in an assembly"));
            }
            if let Some(found) = self.read_type(row)? {
                types.push(found);
            }
        }
        Ok(types)
    }

    /// Whether the type is visible outside the assembly: public, or nested
    /// public in an exported type.
    fn is_exported(&self, row: u32, depth: u32) -> bool {
        if depth >= MAX_NESTING_DEPTH {
            return false;
        }
        let visibility = self.flags(TYPE_DEF, row, 0) & TYPE_VISIBILITY_MASK;
        match self.index.nested.get(&row) {
            None => visibility == TYPE_PUBLIC,
            Some(&outer) => visibility == TYPE_NESTED_PUBLIC && self.is_exported(outer, depth + 1),
        }
    }

    /// The names of the interfaces of `TypeDef` row `row`, each once. Records
    /// the definition of each.
    fn implemented(&mut self, row: u32, type_params: &[String]) -> Vec<String> {
        let mut implements: Vec<String> = Vec::new();
        for coded in self.index.interfaces.get(&row).into_iter().flatten() {
            let Some(name) = self.type_name(*coded, type_params, 0) else {
                continue;
            };
            if !implements.contains(&name) {
                if let Some(key) = self.interface_key(*coded) {
                    self.targets.insert(name.clone(), key);
                }
                implements.push(name);
            }
        }
        implements
    }

    fn hidden_interfaces(&mut self) -> Vec<(InterfaceKey, Vec<String>)> {
        let assembly = self.assembly_name().to_ascii_lowercase();
        let mut hidden = Vec::new();
        for row in 1..=self.meta.tables().rows(TYPE_DEF) {
            let is_interface = self.flags(TYPE_DEF, row, 0) & TYPE_INTERFACE != 0;
            if !is_interface || self.is_exported(row, 0) {
                continue;
            }
            let Some(name) = self.type_def_name(row, 0, as_written) else {
                continue;
            };
            let type_params = self.index.type_params.get(&row).cloned();
            let inherited = self.implemented(row, &type_params.unwrap_or_default());
            let key = InterfaceKey {
                assembly: assembly.clone(),
                name,
            };
            hidden.push((key, inherited));
        }
        hidden
    }

    /// Where the interface of a coded `TypeDefOrRef` is defined. For a generic
    /// instance, that of its generic type.
    fn interface_key(&self, coded: u32) -> Option<InterfaceKey> {
        let mut coded = coded;
        if coded & ((1 << TYPE_DEF_OR_REF_TAGS) - 1) == 2 {
            let row = coded >> TYPE_DEF_OR_REF_TAGS;
            let blob = self.meta.tables().cell(TYPE_SPEC_TABLE, row, 0)?;
            coded = signature::generic_base(self.meta.blob(blob)?)?;
        }
        let row = coded >> TYPE_DEF_OR_REF_TAGS;
        let (assembly, name) = match coded & ((1 << TYPE_DEF_OR_REF_TAGS) - 1) {
            0 => (
                self.assembly_name(),
                self.type_def_name(row, 0, as_written)?,
            ),
            1 => (
                self.type_ref_assembly(row, 0)?,
                self.type_ref_name(row, 0, as_written)?,
            ),
            _ => return None,
        };
        Some(InterfaceKey {
            assembly: assembly.to_ascii_lowercase(),
            name,
        })
    }

    /// The simple name of the assembly that `TypeRef` row `row` points into.
    fn type_ref_assembly(&self, row: u32, depth: u32) -> Option<String> {
        if depth >= MAX_NESTING_DEPTH || row == 0 || row > self.meta.tables().rows(TYPE_REF) {
            return None;
        }
        let scope = self.flags(TYPE_REF, row, 0);
        match scope & 3 {
            2 => Some(self.text(ASSEMBLY_REF, scope >> 2, 6).into_owned()),
            3 => self.type_ref_assembly(scope >> 2, depth + 1),
            _ => Some(self.assembly_name()),
        }
    }

    fn read_type(&mut self, row: u32) -> Result<Option<DotnetType>, MetadataError> {
        let Some(name) = self.type_def_name(row, 0, strip_arity) else {
            return Ok(None);
        };
        let flags = self.flags(TYPE_DEF, row, 0);
        let type_params = self
            .index
            .type_params
            .get(&row)
            .cloned()
            .unwrap_or_default();
        let scope = Scope {
            type_params: &type_params,
            method_params: &[],
        };
        let extends = self.flags(TYPE_DEF, row, 3);
        let inherits = (extends >> TYPE_DEF_OR_REF_TAGS != 0)
            .then(|| self.type_name(extends, &type_params, 0))
            .flatten();
        let kind = match inherits.as_deref() {
            _ if flags & TYPE_INTERFACE != 0 => DotnetTypeKind::Interface,
            Some("System.Enum") => DotnetTypeKind::Enum,
            Some("System.ValueType") => DotnetTypeKind::Struct,
            _ => DotnetTypeKind::Class,
        };
        let implements = self.implemented(row, &type_params);
        let members = self.read_members(row, &name, kind, &scope)?;
        let assembly = self.assembly_name();
        Ok(Some(DotnetType {
            name,
            kind,
            type_params,
            inherits,
            implements,
            is_final: flags & TYPE_SEALED != 0,
            assembly,
            members,
        }))
    }

    fn read_members(
        &mut self,
        row: u32,
        type_name: &str,
        kind: DotnetTypeKind,
        scope: &Scope<'_>,
    ) -> Result<Vec<DotnetMember>, MetadataError> {
        let mut members = Vec::new();
        for field in self.range_of(TYPE_DEF, row, 4, FIELD) {
            let member = self.read_field(field, type_name, kind, scope);
            self.push_member(&mut members, member)?;
        }
        for method in self.range_of(TYPE_DEF, row, 5, METHOD_DEF) {
            let member = self.read_method(method, type_name, scope)?;
            self.push_member(&mut members, member)?;
        }
        for property in self.index.properties.get(&row).into_iter().flatten() {
            let member = self.read_property(*property, scope)?;
            self.push_member(&mut members, member)?;
        }
        for event in self.index.events.get(&row).into_iter().flatten() {
            let member = self.read_event(*event, scope);
            self.push_member(&mut members, member)?;
        }
        Ok(members)
    }

    /// Add one member that a read produced, if the per-type and assembly
    /// budgets still have room. The check runs before the vector grows.
    fn push_member(
        &mut self,
        members: &mut Vec<DotnetMember>,
        member: Option<DotnetMember>,
    ) -> Result<(), MetadataError> {
        let Some(member) = member else {
            return Ok(());
        };
        if members.len() >= MAX_MEMBERS_PER_TYPE {
            return Err(MetadataError::LimitExceeded("members of one type"));
        }
        self.budget.add_member()?;
        members.push(member);
        Ok(())
    }

    /// The rows `[start, end)` of `target` that row `row` of `table` owns by its
    /// list column `column`: from its own start to the start of the next row's
    /// list, or the end of the target table.
    fn range_of(&self, table: u8, row: u32, column: usize, target: u8) -> std::ops::Range<u32> {
        let tables = self.meta.tables();
        let end_of_target = tables.rows(target).saturating_add(1);
        let start = tables.cell(table, row, column).unwrap_or(end_of_target);
        let end = tables
            .cell(table, row + 1, column)
            .unwrap_or(end_of_target)
            .min(end_of_target);
        start.max(1)..end.max(start.max(1))
    }

    fn read_field(
        &self,
        row: u32,
        type_name: &str,
        kind: DotnetTypeKind,
        scope: &Scope<'_>,
    ) -> Option<DotnetMember> {
        let flags = self.flags(FIELD, row, 0);
        if flags & MEMBER_ACCESS_MASK != MEMBER_PUBLIC {
            return None;
        }
        let name = self.text(FIELD, row, 1).into_owned();
        let is_static = flags & MEMBER_STATIC != 0;
        // The instance field `value__` holds an enum's value; it is not a member.
        if kind == DotnetTypeKind::Enum && !is_static {
            return None;
        }
        let (member_kind, return_type) =
            if kind == DotnetTypeKind::Enum && flags & FIELD_LITERAL != 0 {
                (DotnetMemberKind::EnumValue, type_name.to_string())
            } else {
                let blob = self.meta.tables().cell(FIELD, row, 2)?;
                let blob = self.meta.blob(blob)?;
                (
                    DotnetMemberKind::Field,
                    signature::field_signature(blob, self, scope)?,
                )
            };
        Some(DotnetMember {
            name,
            kind: member_kind,
            is_static,
            return_type: Some(return_type),
            params: Vec::new(),
            read_only: false,
            write_only: false,
        })
    }

    fn read_method(
        &mut self,
        row: u32,
        type_name: &str,
        scope: &Scope<'_>,
    ) -> Result<Option<DotnetMember>, MetadataError> {
        let flags = self.flags(METHOD_DEF, row, 2);
        if flags & MEMBER_ACCESS_MASK != MEMBER_PUBLIC || self.index.accessor_methods.contains(&row)
        {
            return Ok(None);
        }
        let raw_name = self.text(METHOD_DEF, row, 3);
        if raw_name == ".cctor" {
            return Ok(None);
        }
        let method_params = self
            .index
            .method_params
            .get(&row)
            .cloned()
            .unwrap_or_default();
        let scope = Scope {
            type_params: scope.type_params,
            method_params: &method_params,
        };
        let Some(blob) = self.meta.tables().cell(METHOD_DEF, row, 4) else {
            return Ok(None);
        };
        let Some(blob) = self.meta.blob(blob) else {
            return Ok(None);
        };
        let Some(sig) = signature::method_signature(blob, self, &scope) else {
            return Ok(None);
        };
        let is_constructor = raw_name == ".ctor";
        let name = if is_constructor {
            simple_type_name(type_name).to_string()
        } else {
            raw_name.into_owned()
        };
        let params = self.parameters(row, &sig.params)?;
        Ok(Some(DotnetMember {
            name,
            kind: if is_constructor {
                DotnetMemberKind::Constructor
            } else {
                DotnetMemberKind::Method
            },
            is_static: flags & MEMBER_STATIC != 0,
            return_type: (!is_constructor).then_some(sig.return_type),
            params,
            read_only: false,
            write_only: false,
        }))
    }

    /// The parameters of method `row`, named from the `Param` table.
    fn parameters(
        &mut self,
        method: u32,
        types: &[(String, bool)],
    ) -> Result<Vec<DotnetParam>, MetadataError> {
        let range = self.range_of(METHOD_DEF, method, 5, PARAM);
        let param_rows = to_usize(range.end.saturating_sub(range.start));
        if param_rows > MAX_PARAMS_PER_METHOD {
            return Err(MetadataError::LimitExceeded("parameters of one method"));
        }
        self.budget.add_params(param_rows.max(types.len()))?;
        let mut named: HashMap<u32, (String, u32)> = HashMap::new();
        for param in range {
            let sequence = self.flags(PARAM, param, 1);
            if sequence != 0 {
                named.insert(
                    sequence,
                    (
                        self.text(PARAM, param, 2).into_owned(),
                        self.flags(PARAM, param, 0),
                    ),
                );
            }
        }
        let mut out = Vec::with_capacity(types.len());
        for (position, (type_name, by_ref)) in types.iter().enumerate() {
            let sequence = u32::try_from(position + 1).unwrap_or(u32::MAX);
            let (name, flags) = match named.get(&sequence) {
                Some((name, flags)) if !name.is_empty() => (name.clone(), *flags),
                Some((_, flags)) => (format!("arg{sequence}"), *flags),
                None => (format!("arg{sequence}"), 0),
            };
            let mode = if !by_ref {
                ParamMode::Input
            } else if flags & PARAM_OUT != 0 && flags & PARAM_IN == 0 {
                ParamMode::Output
            } else {
                ParamMode::InputOutput
            };
            out.push(DotnetParam {
                name,
                type_name: type_name.clone(),
                mode,
            });
        }
        Ok(out)
    }

    fn accessor_is_public(&self, method: Option<u32>) -> bool {
        method
            .is_some_and(|row| self.flags(METHOD_DEF, row, 2) & MEMBER_ACCESS_MASK == MEMBER_PUBLIC)
    }

    fn read_property(
        &mut self,
        row: u32,
        scope: &Scope<'_>,
    ) -> Result<Option<DotnetMember>, MetadataError> {
        let accessors = self.index.property_accessors.get(&row).copied();
        let (getter, setter) = accessors.map_or((None, None), |a| {
            (
                a.getter.filter(|m| self.accessor_is_public(Some(*m))),
                a.setter.filter(|m| self.accessor_is_public(Some(*m))),
            )
        });
        // A property whose accessors are all non-public is not public. With no
        // accessor rows at all, nothing says otherwise.
        let has_rows = accessors.is_some_and(|a| a.getter.is_some() || a.setter.is_some());
        if has_rows && getter.is_none() && setter.is_none() {
            return Ok(None);
        }
        let Some(blob) = self.meta.tables().cell(PROPERTY, row, 2) else {
            return Ok(None);
        };
        let Some(blob) = self.meta.blob(blob) else {
            return Ok(None);
        };
        let Some(sig) = signature::property_signature(blob, self, scope) else {
            return Ok(None);
        };
        let names = match getter {
            Some(getter) => Some(self.parameters(getter, &accessor_types(&sig.index_params))?),
            None => None,
        };
        let params = match names {
            Some(names) => names,
            None => {
                let params: Vec<DotnetParam> = sig
                    .index_params
                    .iter()
                    .enumerate()
                    .map(|(position, type_name)| DotnetParam {
                        name: format!("arg{}", position + 1),
                        type_name: type_name.clone(),
                        mode: ParamMode::Input,
                    })
                    .collect();
                self.budget.add_params(params.len())?;
                params
            }
        };
        Ok(Some(DotnetMember {
            name: self.text(PROPERTY, row, 1).into_owned(),
            kind: DotnetMemberKind::Property,
            is_static: !sig.has_this,
            return_type: Some(sig.property_type),
            params,
            read_only: has_rows && getter.is_some() && setter.is_none(),
            write_only: has_rows && setter.is_some() && getter.is_none(),
        }))
    }

    fn read_event(&self, row: u32, scope: &Scope<'_>) -> Option<DotnetMember> {
        let adder = self.index.event_accessors.get(&row).and_then(|a| a.adder);
        if adder.is_some() && !self.accessor_is_public(adder) {
            return None;
        }
        let handler = self.flags(EVENT, row, 2);
        let handler_type = self.type_name(handler, scope.type_params, 0);
        let is_static = adder.is_some_and(|m| self.flags(METHOD_DEF, m, 2) & MEMBER_STATIC != 0);
        Some(DotnetMember {
            name: self.text(EVENT, row, 1).into_owned(),
            kind: DotnetMemberKind::Event,
            is_static,
            return_type: handler_type,
            params: Vec::new(),
            read_only: false,
            write_only: false,
        })
    }

    /// The qualified name of `TypeDef` row `row`: `Ns.Name`, or
    /// `Ns.Outer+Inner` for a nested type, each part
    /// of the name as `segment` gives it.
    fn type_def_name(&self, row: u32, depth: u32, segment: Segment) -> Option<String> {
        if depth >= MAX_NESTING_DEPTH || row == 0 || row > self.meta.tables().rows(TYPE_DEF) {
            return None;
        }
        let name = segment(&self.text(TYPE_DEF, row, 1)).to_string();
        if let Some(&outer) = self.index.nested.get(&row) {
            let outer = self.type_def_name(outer, depth + 1, segment)?;
            return Some(format!("{outer}+{name}"));
        }
        Some(qualify(&self.text(TYPE_DEF, row, 2), &name))
    }

    fn type_ref_name(&self, row: u32, depth: u32, segment: Segment) -> Option<String> {
        if depth >= MAX_NESTING_DEPTH || row == 0 || row > self.meta.tables().rows(TYPE_REF) {
            return None;
        }
        let name = segment(&self.text(TYPE_REF, row, 1)).to_string();
        // ResolutionScope: two tag bits; tag 3 is another `TypeRef`, which
        // makes this one nested in it.
        let scope = self.flags(TYPE_REF, row, 0);
        if scope & 3 == 3 {
            let outer = self.type_ref_name(scope >> 2, depth + 1, segment)?;
            return Some(format!("{outer}+{name}"));
        }
        Some(qualify(&self.text(TYPE_REF, row, 2), &name))
    }
}

impl TypeNames for Context<'_, '_> {
    fn type_name(&self, coded: u32, type_params: &[String], depth: u32) -> Option<String> {
        let row = coded >> TYPE_DEF_OR_REF_TAGS;
        match coded & ((1 << TYPE_DEF_OR_REF_TAGS) - 1) {
            0 => self.type_def_name(row, depth, strip_arity),
            1 => self.type_ref_name(row, depth, strip_arity),
            2 => {
                let blob = self.meta.tables().cell(TYPE_SPEC_TABLE, row, 0)?;
                let scope = Scope {
                    type_params,
                    method_params: &[],
                };
                signature::type_spec(self.meta.blob(blob)?, self, &scope, depth + 1)
            }
            _ => None,
        }
    }
}

/// The parameter types of an indexer, as the pairs a method signature gives.
fn accessor_types(index_params: &[String]) -> Vec<(String, bool)> {
    index_params.iter().map(|t| (t.clone(), false)).collect()
}

/// What a part of a type name becomes: [`strip_arity`] or [`as_written`].
type Segment = fn(&str) -> &str;

fn as_written(name: &str) -> &str {
    name
}

/// The name without its generic arity suffix: ``List`1`` is `List`.
fn strip_arity(name: &str) -> &str {
    match name.rsplit_once('`') {
        Some((base, arity)) if !arity.is_empty() && arity.bytes().all(|b| b.is_ascii_digit()) => {
            base
        }
        _ => name,
    }
}

fn qualify(namespace: &str, name: &str) -> String {
    if namespace.is_empty() {
        name.to_string()
    } else {
        format!("{namespace}.{name}")
    }
}

/// The last segment of a qualified name, for a nested type its own name.
fn simple_type_name(qualified: &str) -> &str {
    qualified.rsplit(['.', '+']).next().unwrap_or(qualified)
}

const _: () = assert!((TYPE_SPEC_TABLE as usize) < schema::TABLE_COUNT);
const _: () = assert!(MEMBER_PUBLIC == 6);
