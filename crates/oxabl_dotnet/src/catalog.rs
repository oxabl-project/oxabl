//! The catalog of .NET types: the data model, its JSON form, and the lookups
//! that resolution, completion and hover use.
//!
//! The catalog is sorted by a folded key (ASCII lower case, with the `+` of a
//! nested type read as `.`), so a lookup is a binary search with no allocation
//! and `Outer+Inner` and `Outer.Inner` name the same type.

use std::cmp::Ordering;
use std::collections::HashSet;

use serde::{Deserialize, Serialize};

use crate::error::CatalogError;

/// The schema version of the catalog file.
pub const CATALOG_VERSION: u32 = 1;
/// The most types that one catalog holds. `System.Private.CoreLib` has about
/// 20,000 types; a full framework reference set has fewer than 100,000.
pub const MAX_CATALOG_TYPES: usize = 1 << 20;
/// The most members of one type.
pub const MAX_MEMBERS_PER_TYPE: usize = 1 << 16;
/// The deepest inheritance chain the hierarchy walk follows.
pub const MAX_HIERARCHY_DEPTH: usize = 64;
/// The most types one hierarchy walk visits, so a wide interface fan-out stops.
pub const MAX_HIERARCHY_TYPES: usize = 4096;
/// The largest catalog file that is read.
pub const MAX_CATALOG_FILE_BYTES: u64 = 512 * 1024 * 1024;

const _: () = assert!(MAX_HIERARCHY_DEPTH <= 64);
const _: () = assert!(MAX_CATALOG_TYPES <= 1 << 24);

/// The kind of a .NET type.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DotnetTypeKind {
    Class,
    Interface,
    Enum,
    Struct,
}

impl DotnetTypeKind {
    /// The word that hover shows for the kind.
    pub fn word(self) -> &'static str {
        match self {
            Self::Class => "class",
            Self::Interface => "interface",
            Self::Enum => "enum",
            Self::Struct => "struct",
        }
    }
}

/// The kind of a member.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DotnetMemberKind {
    Method,
    Property,
    Field,
    Event,
    Constructor,
    EnumValue,
}

impl DotnetMemberKind {
    /// The word that hover shows for the kind.
    pub fn word(self) -> &'static str {
        match self {
            Self::Method => "method",
            Self::Property => "property",
            Self::Field => "field",
            Self::Event => "event",
            Self::Constructor => "constructor",
            Self::EnumValue => "enum value",
        }
    }
}

/// How a parameter passes its value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ParamMode {
    Input,
    Output,
    InputOutput,
}

impl ParamMode {
    /// The ABL keyword for the mode.
    pub fn keyword(self) -> &'static str {
        match self {
            Self::Input => "INPUT",
            Self::Output => "OUTPUT",
            Self::InputOutput => "INPUT-OUTPUT",
        }
    }
}

/// One parameter of a method, constructor or indexer.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DotnetParam {
    pub name: String,
    /// The ABL name of a primitive type, or the qualified name of a class.
    #[serde(rename = "type")]
    pub type_name: String,
    pub mode: ParamMode,
}

/// One member of a .NET type.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DotnetMember {
    pub name: String,
    pub kind: DotnetMemberKind,
    #[serde(default, skip_serializing_if = "is_false")]
    pub is_static: bool,
    /// The return type of a method, the type of a property, field or enum
    /// value, and the handler type of an event. `None` for a constructor.
    /// `VOID` for a method that returns nothing.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub return_type: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub params: Vec<DotnetParam>,
    /// A property with a getter and no setter.
    #[serde(default, skip_serializing_if = "is_false")]
    pub read_only: bool,
    /// A property with a setter and no getter.
    #[serde(default, skip_serializing_if = "is_false")]
    pub write_only: bool,
}

/// A public .NET type and its public members.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DotnetType {
    /// The qualified name: `Namespace.Name`, and `Namespace.Outer+Inner` for a
    /// nested type. No generic arity suffix.
    pub name: String,
    pub kind: DotnetTypeKind,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub type_params: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub inherits: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub implements: Vec<String>,
    #[serde(default, skip_serializing_if = "is_false")]
    pub is_final: bool,
    /// The simple name of the assembly that declares the type.
    pub assembly: String,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub members: Vec<DotnetMember>,
}

fn is_false(value: &bool) -> bool {
    !*value
}

impl DotnetType {
    /// The namespace: the part before the first nested-type `+` and before the
    /// last `.` of what is left. Empty for a type in the global namespace.
    pub fn namespace(&self) -> &str {
        let outer = self.name.split('+').next().unwrap_or(&self.name);
        outer
            .rsplit_once('.')
            .map_or("", |(namespace, _)| namespace)
    }

    /// The name after the namespace, such as `Outer+Inner` or `Form`.
    pub fn local_name(&self) -> &str {
        let namespace_len = self.namespace().len();
        let start = if namespace_len == 0 {
            0
        } else {
            namespace_len + 1
        };
        self.name.get(start..).unwrap_or(&self.name)
    }

    /// The last segment, for a nested type its own name: `Inner`, `Form`.
    pub fn simple_name(&self) -> &str {
        self.name.rsplit(['.', '+']).next().unwrap_or(&self.name)
    }

    /// The members whose name is `name`, ignoring case.
    pub fn members_named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a DotnetMember> {
        self.members
            .iter()
            .filter(move |member| member.name.eq_ignore_ascii_case(name))
    }
}

/// The index of a type in a [`DotnetCatalog`]. It means something only for the
/// catalog that made it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct DotnetTypeId(u32);

impl DotnetTypeId {
    pub fn index(self) -> usize {
        usize::try_from(self.0).unwrap_or(usize::MAX)
    }
}

/// One member found on the hierarchy of a type, with the type that declares it.
#[derive(Debug, Clone, Copy)]
pub struct HierarchyMember<'a> {
    pub owner_id: DotnetTypeId,
    pub owner: &'a DotnetType,
    /// The position of the member in `owner.members`.
    pub index: usize,
    pub member: &'a DotnetMember,
}

/// The members a type offers through its own declaration, its base classes and
/// its interfaces.
#[derive(Debug, Clone)]
pub struct Hierarchy<'a> {
    /// Nearest type first, each type's members in declaration order.
    pub members: Vec<HierarchyMember<'a>>,
    /// Whether every base class and interface on the chain is in the catalog,
    /// and the walk met no limit. When `false`, a name that is not in
    /// `members` may still be a member.
    pub complete: bool,
}

impl Hierarchy<'_> {
    /// The type of the catalog that a member access or call of this name gives:
    /// when the members found are all of one kind of result (they all return
    /// the same type), and that type is in `catalog`. `None` for an event, whose
    /// handler type is not what is called on it, for constructors (which a
    /// member access never reaches), and when the overloads disagree.
    pub fn result_type(&self, catalog: &DotnetCatalog) -> Option<DotnetTypeId> {
        let mut found = self
            .members
            .iter()
            .filter(|found| found.member.kind != DotnetMemberKind::Constructor);
        let first = found.next()?;
        if first.member.kind == DotnetMemberKind::Event
            || found.any(|other| other.member.return_type != first.member.return_type)
        {
            return None;
        }
        catalog.find_type_id(first.member.return_type.as_deref()?)
    }
}

/// What the file holds, before the invariants of the catalog are enforced.
#[derive(Deserialize)]
struct CatalogFile {
    version: u32,
    #[serde(default)]
    assemblies: Vec<String>,
    #[serde(default)]
    types: Vec<DotnetType>,
}

/// The catalog of .NET types. See the module documentation.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct DotnetCatalog {
    version: u32,
    assemblies: Vec<String>,
    types: Vec<DotnetType>,
}

impl Default for DotnetCatalog {
    fn default() -> Self {
        DotnetCatalog {
            version: CATALOG_VERSION,
            assemblies: Vec::new(),
            types: Vec::new(),
        }
    }
}

impl DotnetCatalog {
    /// A catalog of `types`, sorted by folded name. Two types with the same
    /// folded name and the same number of type parameters are one: the first
    /// by assembly name stays.
    pub fn new(
        mut assemblies: Vec<String>,
        mut types: Vec<DotnetType>,
    ) -> Result<Self, CatalogError> {
        if types.len() > MAX_CATALOG_TYPES {
            return Err(CatalogError::Limit("types in a catalog"));
        }
        if types.iter().any(|t| t.members.len() > MAX_MEMBERS_PER_TYPE) {
            return Err(CatalogError::Limit("members of one type"));
        }
        assemblies.sort_by_cached_key(|name| name.to_ascii_lowercase());
        assemblies.dedup_by(|a, b| a.eq_ignore_ascii_case(b));
        types.sort_by(|a, b| {
            fold_cmp(&a.name, &b.name)
                .then_with(|| a.type_params.len().cmp(&b.type_params.len()))
                .then_with(|| {
                    a.assembly
                        .to_ascii_lowercase()
                        .cmp(&b.assembly.to_ascii_lowercase())
                })
        });
        types.dedup_by(|later, earlier| {
            fold_cmp(&later.name, &earlier.name) == Ordering::Equal
                && later.type_params.len() == earlier.type_params.len()
        });
        let catalog = DotnetCatalog {
            version: CATALOG_VERSION,
            assemblies,
            types,
        };
        assert!(catalog.is_sorted());
        Ok(catalog)
    }

    /// Read a catalog from its JSON text. The file need not be sorted: the
    /// catalog sorts it, so a hand-edited file still answers correctly.
    pub fn from_json(text: &str) -> Result<Self, CatalogError> {
        let file: CatalogFile =
            serde_json::from_str(text).map_err(|error| CatalogError::Json(error.to_string()))?;
        if file.version != CATALOG_VERSION {
            return Err(CatalogError::Version {
                found: file.version,
            });
        }
        Self::new(file.assemblies, file.types)
    }

    /// The catalog as pretty JSON, ending with a newline.
    pub fn to_json(&self) -> Result<String, CatalogError> {
        let mut text = serde_json::to_string_pretty(self)
            .map_err(|error| CatalogError::Json(error.to_string()))?;
        text.push('\n');
        Ok(text)
    }

    /// The simple names of the assemblies the types come from, sorted.
    pub fn assemblies(&self) -> &[String] {
        &self.assemblies
    }

    /// Every type, sorted by folded name.
    pub fn types(&self) -> &[DotnetType] {
        &self.types
    }

    pub fn is_empty(&self) -> bool {
        self.types.is_empty()
    }

    /// The type with this id.
    pub fn type_at(&self, id: DotnetTypeId) -> Option<&DotnetType> {
        self.types.get(id.index())
    }

    /// The type named `name`, ignoring case. Generic arguments (`List<T>`) and
    /// an arity suffix (``List`1``) are read as written: they pick between types
    /// of one name by their count, and are not part of the name. `+` and `.`
    /// both separate a nested type.
    pub fn find_type(&self, name: &str) -> Option<&DotnetType> {
        self.find_type_id(name).and_then(|id| self.type_at(id))
    }

    /// [`find_type`](Self::find_type), as the id of the type.
    pub fn find_type_id(&self, name: &str) -> Option<DotnetTypeId> {
        let (base, arity) = split_generic(name);
        if base.is_empty() {
            return None;
        }
        let first = self
            .types
            .partition_point(|t| fold_cmp(&t.name, base) == Ordering::Less);
        let mut best: Option<(usize, usize)> = None;
        for (offset, candidate) in self.types.iter().skip(first).enumerate() {
            if fold_cmp(&candidate.name, base) != Ordering::Equal {
                break;
            }
            let distance = candidate.type_params.len().abs_diff(arity.unwrap_or(0));
            if best.is_none_or(|(_, nearest)| distance < nearest) {
                best = Some((first + offset, distance));
            }
        }
        let (index, _) = best?;
        u32::try_from(index).ok().map(DotnetTypeId)
    }

    /// The type that `name` means under the `USING` statements `usings`: the
    /// name as written first, then each import. An import is `Ns.*` (every
    /// type of the namespace), `Ns.Type` (that one type, by its last segment)
    /// or a bare namespace `Ns`.
    pub fn find_type_in_usings(&self, name: &str, usings: &[&str]) -> Option<&DotnetType> {
        self.find_type_id_in_usings(name, usings)
            .and_then(|id| self.type_at(id))
    }

    /// [`find_type_in_usings`](Self::find_type_in_usings), as the id.
    pub fn find_type_id_in_usings(&self, name: &str, usings: &[&str]) -> Option<DotnetTypeId> {
        if let Some(id) = self.find_type_id(name) {
            return Some(id);
        }
        let (base, _) = split_generic(name);
        usings.iter().find_map(|using| {
            if let Some(namespace) = using.strip_suffix(".*") {
                return self.find_type_id(&format!("{namespace}.{name}"));
            }
            let last = using.rsplit(['.', '+']).next().unwrap_or(using);
            if last.eq_ignore_ascii_case(base) {
                if let Some(id) = self.find_type_id(using) {
                    return Some(id);
                }
            }
            self.find_type_id(&format!("{using}.{name}"))
        })
    }

    /// Whether some type has `name` as its simple name, ignoring case. A scan:
    /// the sort is by qualified name.
    pub fn has_simple_name(&self, name: &str) -> bool {
        let (base, _) = split_generic(name);
        self.types
            .iter()
            .any(|t| t.simple_name().eq_ignore_ascii_case(base))
    }

    /// Whether some type is in the namespace `namespace`, or in a namespace
    /// below it.
    pub fn has_namespace(&self, namespace: &str) -> bool {
        !self.types_in_namespace(namespace).is_empty()
    }

    /// The types whose qualified name starts with `prefix` and a dot, sorted:
    /// the types of the namespace `prefix` and of the namespaces below it. An
    /// empty `prefix` gives every type.
    pub fn types_in_namespace(&self, prefix: &str) -> &[DotnetType] {
        if prefix.is_empty() {
            return &self.types;
        }
        let key = prefix.trim_end_matches('.');
        let starts = |t: &DotnetType| has_prefix_fold(&t.name, key);
        // The names that start with `key.` are one run, and the first of them
        // is the first name that is not less than `key.`.
        let lower = format!("{key}.");
        let first = self
            .types
            .partition_point(|t| fold_cmp(&t.name, &lower) == Ordering::Less);
        let count = self
            .types
            .iter()
            .skip(first)
            .take_while(|t| starts(t))
            .count();
        self.types.get(first..first + count).unwrap_or(&[])
    }

    /// The members of `type_name` and of everything it inherits or implements.
    /// See [`Hierarchy`]. `None` when the type is not in the catalog.
    ///
    /// Breadth first from the type, base class before interfaces. A visited set
    /// and [`MAX_HIERARCHY_DEPTH`] stop a cycle, and [`MAX_HIERARCHY_TYPES`]
    /// stops a fan-out.
    pub fn members_of_hierarchy(&self, type_name: &str) -> Option<Hierarchy<'_>> {
        let start = self.find_type_id(type_name)?;
        Some(self.hierarchy_of(start))
    }

    /// The members of the type with this id and of everything it inherits or
    /// implements. See [`Hierarchy`].
    pub fn hierarchy_of(&self, start: DotnetTypeId) -> Hierarchy<'_> {
        self.walk_hierarchy(start, |_| true)
    }

    /// The members named `name` (ignoring case) on the hierarchy of the type
    /// with this id. `complete` says whether a name that is absent is absent
    /// from the type, or only from the part of the hierarchy the catalog holds.
    pub fn find_members(&self, start: DotnetTypeId, name: &str) -> Hierarchy<'_> {
        self.walk_hierarchy(start, |member| member.name.eq_ignore_ascii_case(name))
    }

    fn walk_hierarchy(
        &self,
        start: DotnetTypeId,
        keep: impl Fn(&DotnetMember) -> bool,
    ) -> Hierarchy<'_> {
        let mut visited: HashSet<DotnetTypeId> = HashSet::new();
        let mut level = vec![start];
        let mut members = Vec::new();
        let mut complete = true;
        let mut depth = 0;
        while !level.is_empty() {
            if depth >= MAX_HIERARCHY_DEPTH {
                complete = false;
                break;
            }
            let mut next = Vec::new();
            for id in level {
                if !visited.insert(id) {
                    continue;
                }
                if visited.len() > MAX_HIERARCHY_TYPES {
                    return Hierarchy {
                        members,
                        complete: false,
                    };
                }
                let Some(owner) = self.type_at(id) else {
                    complete = false;
                    continue;
                };
                for (index, member) in owner.members.iter().enumerate() {
                    if keep(member) {
                        members.push(HierarchyMember {
                            owner_id: id,
                            owner,
                            index,
                            member,
                        });
                    }
                }
                for base in owner.inherits.iter().chain(&owner.implements) {
                    match self.find_type_id(base) {
                        Some(base_id) => next.push(base_id),
                        None => complete = false,
                    }
                }
            }
            level = next;
            depth += 1;
        }
        Hierarchy { members, complete }
    }

    fn is_sorted(&self) -> bool {
        self.types.windows(2).all(|pair| match pair {
            [a, b] => fold_cmp(&a.name, &b.name) != Ordering::Greater,
            _ => true,
        })
    }
}

/// Split a type name into its base and the number of generic arguments it
/// shows: `List<A, B>` is (`List`, 2), ``List`1`` is (`List`, 1), `Form` is
/// (`Form`, none). Brackets nest.
fn split_generic(name: &str) -> (&str, Option<usize>) {
    let name = name.trim();
    if let Some(open) = name.find('<') {
        let base = name.get(..open).unwrap_or(name);
        let inner = name.get(open + 1..).unwrap_or("");
        return (base.trim_end(), Some(count_arguments(inner)));
    }
    if let Some((base, arity)) = name.rsplit_once('`') {
        if let Ok(count) = arity.parse::<usize>() {
            return (base, Some(count));
        }
    }
    (name, None)
}

/// The number of top-level arguments in the text after a `<`, up to its close.
fn count_arguments(inner: &str) -> usize {
    let mut depth = 0usize;
    let mut count = 1usize;
    let mut empty = true;
    for ch in inner.chars() {
        match ch {
            '<' => depth += 1,
            '>' if depth == 0 => break,
            '>' => depth -= 1,
            ',' if depth == 0 => count += 1,
            c if !c.is_whitespace() => empty = false,
            _ => {}
        }
    }
    if empty { 0 } else { count }
}

fn fold_byte(byte: u8) -> u8 {
    if byte == b'+' {
        b'.'
    } else {
        byte.to_ascii_lowercase()
    }
}

/// Compare two names by the folded key: ASCII lower case, `+` as `.`.
fn fold_cmp(a: &str, b: &str) -> Ordering {
    a.bytes().map(fold_byte).cmp(b.bytes().map(fold_byte))
}

/// Whether `name` is `prefix`, a dot and more, by the folded key.
fn has_prefix_fold(name: &str, prefix: &str) -> bool {
    let mut bytes = name.bytes().map(fold_byte);
    let matched = prefix
        .bytes()
        .map(fold_byte)
        .all(|expected| bytes.next() == Some(expected));
    matched && bytes.next() == Some(b'.')
}
