//! A builder for small, valid .NET assemblies, in memory.
//!
//! The tests need real bytes: a PE32 or PE32+ file with a CLR header, a
//! metadata root, the `#~`, `#Strings`, `#Blob` and `#GUID` streams and the
//! tables of ECMA-335 II.22. This module writes them from a description of the
//! types, so no .NET toolchain is needed. It shares no code with the reader: the
//! row layouts and the index widths are written out again here, so a mistake in
//! the reader's tables does not hide behind the same mistake in the builder.
//!
//! Only what the tests need is written: types (class, interface, enum, struct,
//! nested, generic), fields, methods, properties, events and interface
//! implementations, and the references they make to types outside the assembly.
//!
//! Enabled by the `test-support` feature for the tests of other crates.

use std::collections::{BTreeMap, HashMap};

/// The layout of the PE file around the metadata.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PeKind {
    /// A PE32 image (magic `0x10b`).
    Pe32,
    /// A PE32+ image (magic `0x20b`).
    Pe32Plus,
}

/// A type as a signature writes it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SigType {
    Void,
    Bool,
    Char,
    Int32,
    Int64,
    Double,
    Str,
    Object,
    /// A class, by qualified name (`Ns.Outer+Inner` for a nested one). A name
    /// the assembly declares becomes a `TypeDef`, any other a `TypeRef`.
    Class(String),
    /// A value type, by qualified name.
    ValueType(String),
    /// A single-dimension array.
    Array(Box<SigType>),
    /// A generic parameter of the type, by position.
    Var(u32),
    /// A generic parameter of the method, by position.
    MethodVar(u32),
    /// A generic class instance: `Name<args>`.
    Generic(String, Vec<SigType>),
}

impl SigType {
    pub fn class(name: &str) -> Self {
        SigType::Class(name.to_string())
    }
}

/// The kind of type to write.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeKind {
    Class,
    Interface,
    Enum,
    Struct,
}

/// A parameter of a method.
#[derive(Debug, Clone)]
pub struct ParamSpec {
    pub name: String,
    pub ty: SigType,
    pub by_ref: bool,
    /// `[Out]`, so a by-reference parameter is `OUTPUT` and not `INPUT-OUTPUT`.
    pub out: bool,
}

impl ParamSpec {
    pub fn new(name: &str, ty: SigType) -> Self {
        ParamSpec {
            name: name.to_string(),
            ty,
            by_ref: false,
            out: false,
        }
    }

    pub fn by_ref(mut self) -> Self {
        self.by_ref = true;
        self
    }

    pub fn out(mut self) -> Self {
        self.by_ref = true;
        self.out = true;
        self
    }
}

/// A method, constructor or static constructor.
#[derive(Debug, Clone)]
pub struct MethodSpec {
    pub name: String,
    pub public: bool,
    pub is_static: bool,
    pub ret: SigType,
    pub params: Vec<ParamSpec>,
    /// Names of the method's own generic parameters.
    pub type_params: Vec<String>,
}

impl MethodSpec {
    pub fn new(name: &str, ret: SigType, params: Vec<ParamSpec>) -> Self {
        MethodSpec {
            name: name.to_string(),
            public: true,
            is_static: false,
            ret,
            params,
            type_params: Vec::new(),
        }
    }

    pub fn constructor(params: Vec<ParamSpec>) -> Self {
        MethodSpec::new(".ctor", SigType::Void, params)
    }

    pub fn static_method(mut self) -> Self {
        self.is_static = true;
        self
    }

    pub fn non_public(mut self) -> Self {
        self.public = false;
        self
    }

    pub fn generic(mut self, names: &[&str]) -> Self {
        self.type_params = names.iter().map(|n| (*n).to_string()).collect();
        self
    }
}

/// A field. `literal` makes it a constant, as the members of an enum are.
#[derive(Debug, Clone)]
pub struct FieldSpec {
    pub name: String,
    pub ty: SigType,
    pub public: bool,
    pub is_static: bool,
    pub literal: bool,
}

impl FieldSpec {
    pub fn new(name: &str, ty: SigType) -> Self {
        FieldSpec {
            name: name.to_string(),
            ty,
            public: true,
            is_static: false,
            literal: false,
        }
    }

    pub fn static_field(mut self) -> Self {
        self.is_static = true;
        self
    }

    pub fn non_public(mut self) -> Self {
        self.public = false;
        self
    }
}

/// A property with the accessors it names.
#[derive(Debug, Clone)]
pub struct PropertySpec {
    pub name: String,
    pub ty: SigType,
    pub getter: bool,
    pub setter: bool,
    pub is_static: bool,
    /// Whether the accessors are public.
    pub public: bool,
    pub index_params: Vec<ParamSpec>,
}

impl PropertySpec {
    pub fn new(name: &str, ty: SigType, getter: bool, setter: bool) -> Self {
        PropertySpec {
            name: name.to_string(),
            ty,
            getter,
            setter,
            is_static: false,
            public: true,
            index_params: Vec::new(),
        }
    }

    pub fn static_property(mut self) -> Self {
        self.is_static = true;
        self
    }

    pub fn non_public(mut self) -> Self {
        self.public = false;
        self
    }

    pub fn indexed(mut self, params: Vec<ParamSpec>) -> Self {
        self.index_params = params;
        self
    }
}

/// An event with `add_` and `remove_` accessors.
#[derive(Debug, Clone)]
pub struct EventSpec {
    pub name: String,
    pub handler: SigType,
    pub public: bool,
}

impl EventSpec {
    pub fn new(name: &str, handler: SigType) -> Self {
        EventSpec {
            name: name.to_string(),
            handler,
            public: true,
        }
    }
}

/// A type declaration.
#[derive(Debug, Clone)]
pub struct TypeSpec {
    pub namespace: String,
    /// The name as the metadata stores it, with its arity suffix when generic.
    pub name: String,
    pub kind: TypeKind,
    pub public: bool,
    pub sealed: bool,
    pub extends: Option<SigType>,
    pub implements: Vec<SigType>,
    pub type_params: Vec<String>,
    /// The index of the enclosing type in the assembly's list, for a nested type.
    pub enclosing: Option<usize>,
    pub fields: Vec<FieldSpec>,
    pub methods: Vec<MethodSpec>,
    pub properties: Vec<PropertySpec>,
    pub events: Vec<EventSpec>,
}

impl TypeSpec {
    pub fn class(namespace: &str, name: &str) -> Self {
        TypeSpec {
            namespace: namespace.to_string(),
            name: name.to_string(),
            kind: TypeKind::Class,
            public: true,
            sealed: false,
            extends: Some(SigType::class("System.Object")),
            implements: Vec::new(),
            type_params: Vec::new(),
            enclosing: None,
            fields: Vec::new(),
            methods: Vec::new(),
            properties: Vec::new(),
            events: Vec::new(),
        }
    }

    pub fn interface(namespace: &str, name: &str) -> Self {
        TypeSpec {
            kind: TypeKind::Interface,
            extends: None,
            ..TypeSpec::class(namespace, name)
        }
    }

    pub fn enumeration(namespace: &str, name: &str, values: &[&str]) -> Self {
        let mut spec = TypeSpec {
            kind: TypeKind::Enum,
            sealed: true,
            extends: Some(SigType::ValueType("System.Enum".to_string())),
            ..TypeSpec::class(namespace, name)
        };
        let own = SigType::ValueType(format!("{namespace}.{name}"));
        for value in values {
            spec.fields.push(FieldSpec {
                name: (*value).to_string(),
                ty: own.clone(),
                public: true,
                is_static: true,
                literal: true,
            });
        }
        spec
    }

    pub fn structure(namespace: &str, name: &str) -> Self {
        TypeSpec {
            kind: TypeKind::Struct,
            sealed: true,
            extends: Some(SigType::ValueType("System.ValueType".to_string())),
            ..TypeSpec::class(namespace, name)
        }
    }

    pub fn extending(mut self, base: SigType) -> Self {
        self.extends = Some(base);
        self
    }

    pub fn implementing(mut self, interface: SigType) -> Self {
        self.implements.push(interface);
        self
    }

    pub fn generic(mut self, names: &[&str]) -> Self {
        self.type_params = names.iter().map(|n| (*n).to_string()).collect();
        self
    }

    pub fn non_public(mut self) -> Self {
        self.public = false;
        self
    }

    pub fn nested_in(mut self, enclosing: usize) -> Self {
        self.enclosing = Some(enclosing);
        self
    }

    pub fn sealed(mut self) -> Self {
        self.sealed = true;
        self
    }

    pub fn with_method(mut self, method: MethodSpec) -> Self {
        self.methods.push(method);
        self
    }

    pub fn with_field(mut self, field: FieldSpec) -> Self {
        self.fields.push(field);
        self
    }

    pub fn with_property(mut self, property: PropertySpec) -> Self {
        self.properties.push(property);
        self
    }

    pub fn with_event(mut self, event: EventSpec) -> Self {
        self.events.push(event);
        self
    }
}

/// A description of an assembly to write.
#[derive(Debug, Clone)]
pub struct AssemblySpec {
    pub name: String,
    pub pe: PeKind,
    /// Write four-byte `#Strings`, `#GUID` and `#Blob` indexes.
    pub wide_heaps: bool,
    pub types: Vec<TypeSpec>,
    /// Referenced type names and the assembly each one is in. A name that is
    /// not here is in `mscorlib`.
    pub references: Vec<(String, String)>,
}

impl AssemblySpec {
    pub fn new(name: &str, types: Vec<TypeSpec>) -> Self {
        AssemblySpec {
            name: name.to_string(),
            pe: PeKind::Pe32Plus,
            wide_heaps: false,
            types,
            references: Vec::new(),
        }
    }

    pub fn pe32(mut self) -> Self {
        self.pe = PeKind::Pe32;
        self
    }

    pub fn wide_heaps(mut self) -> Self {
        self.wide_heaps = true;
        self
    }

    pub fn referencing(mut self, type_name: &str, assembly: &str) -> Self {
        self.references
            .push((type_name.to_string(), assembly.to_string()));
        self
    }
}

/// The bytes of an assembly, and where its parts are, so a test can damage one
/// part and leave the rest.
#[derive(Debug, Clone)]
pub struct Image {
    pub bytes: Vec<u8>,
    /// The offset of the `e_lfanew` field.
    pub e_lfanew_field: usize,
    pub pe_offset: usize,
    /// The offset of the number of sections in the COFF header.
    pub section_count_field: usize,
    /// The offset of the optional header magic.
    pub optional_magic_field: usize,
    /// The offset of the data directory count.
    pub directory_count_field: usize,
    /// The offset of the CLR data directory entry (RVA, then size).
    pub clr_directory_entry: usize,
    pub clr_header: usize,
    pub metadata_root: usize,
    /// For each stream name, the offset of its header (offset, size, name).
    pub stream_headers: Vec<(String, usize)>,
    pub tables_stream: usize,
    /// For each table id that has rows, the offset of its row count field.
    pub row_count_fields: Vec<(u8, usize)>,
    /// Where each table and its columns are in `bytes`.
    table_layouts: Vec<TableLayout>,
}

#[derive(Debug, Clone)]
struct TableLayout {
    id: u8,
    rows: u32,
    start: usize,
    row_bytes: usize,
    columns: Vec<usize>,
    widths: Vec<usize>,
}

#[derive(Debug)]
struct TableMap {
    count_fields: Vec<(u8, usize)>,
    layouts: Vec<TableLayout>,
}

impl TableMap {
    fn into_locations(self, tables_stream: usize) -> (Vec<(u8, usize)>, Vec<TableLayout>) {
        let count_fields = self
            .count_fields
            .into_iter()
            .map(|(table, offset)| (table, tables_stream + offset))
            .collect();
        (count_fields, self.layouts)
    }
}

impl Image {
    /// The offset of the row count field of table `id`.
    pub fn row_count_field(&self, id: u8) -> Option<usize> {
        self.row_count_fields
            .iter()
            .find(|(table, _)| *table == id)
            .map(|(_, offset)| *offset)
    }

    /// The offset of the header of stream `name`.
    pub fn stream_header(&self, name: &str) -> Option<usize> {
        self.stream_headers
            .iter()
            .find(|(stream, _)| stream == name)
            .map(|(_, offset)| *offset)
    }

    /// The bytes of `column` of `row` (1-based) of table `id`.
    pub fn table_cell(&self, id: u8, row: u32, column: usize) -> Option<std::ops::Range<usize>> {
        let layout = self.table_layouts.iter().find(|layout| layout.id == id)?;
        if row == 0 || row > layout.rows {
            return None;
        }
        let row = usize::try_from(row - 1).ok()?;
        let start = self
            .tables_stream
            .checked_add(layout.start)?
            .checked_add(row.checked_mul(layout.row_bytes)?)?
            .checked_add(*layout.columns.get(column)?)?;
        let end = start.checked_add(*layout.widths.get(column)?)?;
        Some(start..end)
    }
}

/// Write the assembly `spec` describes.
pub fn build(spec: &AssemblySpec) -> Image {
    let mut writer = Writer::new(spec);
    writer.write_rows();
    writer.assemble()
}

/// A compressed unsigned integer, as signatures and blob lengths write it.
pub fn compress(value: u32) -> Vec<u8> {
    let bytes = value.to_be_bytes();
    if value < 0x80 {
        vec![bytes[3]]
    } else if value < 0x4000 {
        vec![0x80 | bytes[2], bytes[3]]
    } else {
        vec![0xC0 | bytes[0], bytes[1], bytes[2], bytes[3]]
    }
}

fn to_u32(value: usize) -> u32 {
    u32::try_from(value).unwrap_or(u32::MAX)
}

const MODULE: u8 = 0x00;
const TYPE_REF: u8 = 0x01;
const TYPE_DEF: u8 = 0x02;
const FIELD: u8 = 0x04;
const METHOD_DEF: u8 = 0x06;
const PARAM: u8 = 0x08;
const INTERFACE_IMPL: u8 = 0x09;
const EVENT_MAP: u8 = 0x12;
const EVENT: u8 = 0x14;
const PROPERTY_MAP: u8 = 0x15;
const PROPERTY: u8 = 0x17;
const METHOD_SEMANTICS: u8 = 0x18;
const TYPE_SPEC: u8 = 0x1B;
const ASSEMBLY: u8 = 0x20;
const ASSEMBLY_REF: u8 = 0x23;
const NESTED_CLASS: u8 = 0x29;
const GENERIC_PARAM: u8 = 0x2A;

/// The coded indexes the builder writes, with their tables in tag order.
#[derive(Clone, Copy)]
enum Coded {
    TypeDefOrRef,
    ResolutionScope,
    HasSemantics,
    TypeOrMethodDef,
}

impl Coded {
    fn bits(self) -> u32 {
        match self {
            Coded::TypeDefOrRef | Coded::ResolutionScope => 2,
            Coded::HasSemantics | Coded::TypeOrMethodDef => 1,
        }
    }

    fn tables(self) -> &'static [u8] {
        match self {
            Coded::TypeDefOrRef => &[TYPE_DEF, TYPE_REF, TYPE_SPEC],
            Coded::ResolutionScope => &[MODULE, 0x1A, ASSEMBLY_REF, TYPE_REF],
            Coded::HasSemantics => &[EVENT, PROPERTY],
            Coded::TypeOrMethodDef => &[TYPE_DEF, METHOD_DEF],
        }
    }
}

/// One cell of a row. The width of an index depends on the final row counts, so
/// a row keeps its cells until every table is complete.
#[derive(Clone, Copy)]
enum Cell {
    Fixed(u32, u8),
    Str(u32),
    Blob(u32),
    Guid(u32),
    /// A row of one table.
    Row(u8, u32),
    /// A coded index: the tag (position in the coded index's table list) and
    /// the row. A row of 0 is a null reference.
    Coded(Coded, u32, u32),
}

#[derive(Default)]
struct Heap {
    bytes: Vec<u8>,
    seen: HashMap<Vec<u8>, u32>,
}

impl Heap {
    fn new() -> Self {
        Heap {
            bytes: vec![0],
            seen: HashMap::new(),
        }
    }

    fn add(&mut self, entry: &[u8], with_length: bool) -> u32 {
        if let Some(at) = self.seen.get(entry) {
            return *at;
        }
        let at = to_u32(self.bytes.len());
        if with_length {
            self.bytes.extend(compress(to_u32(entry.len())));
            self.bytes.extend(entry);
        } else {
            self.bytes.extend(entry);
            self.bytes.push(0);
        }
        self.seen.insert(entry.to_vec(), at);
        at
    }
}

type Row = Vec<Cell>;
/// `MethodSemantics` pending rows: (kind, method row, is property, owner row).
type Semantic = (u32, u32, bool, u32);

struct Writer<'a> {
    spec: &'a AssemblySpec,
    strings: Heap,
    blobs: Heap,
    tables: BTreeMap<u8, Vec<Row>>,
    /// Qualified name to the `TypeDef` row of a type this assembly declares.
    defined: HashMap<String, u32>,
    /// Qualified name to the `TypeRef` row of a type it only names.
    referenced: HashMap<String, u32>,
    semantics: Vec<Semantic>,
}

impl<'a> Writer<'a> {
    fn new(spec: &'a AssemblySpec) -> Self {
        let mut writer = Writer {
            spec,
            strings: Heap::new(),
            blobs: Heap::new(),
            tables: BTreeMap::new(),
            defined: HashMap::new(),
            referenced: HashMap::new(),
            semantics: Vec::new(),
        };
        // Row 1 is the `<Module>` type; the declared types follow it.
        for (position, ty) in spec.types.iter().enumerate() {
            let name = writer.qualified(ty);
            writer.defined.insert(name, to_u32(position + 2));
        }
        writer
    }

    /// The qualified name of a declared type, with the nesting `+` and no arity.
    /// A nesting cycle (a spec a test makes on purpose) stops at a fixed depth.
    fn qualified(&self, ty: &TypeSpec) -> String {
        self.qualified_at(ty, 0)
    }

    fn qualified_at(&self, ty: &TypeSpec, depth: usize) -> String {
        let local = ty.name.split('`').next().unwrap_or(&ty.name);
        let outer = ty.enclosing.and_then(|outer| self.spec.types.get(outer));
        match outer {
            Some(outer) if depth < 8 => {
                format!("{}+{}", self.qualified_at(outer, depth + 1), local)
            }
            _ if ty.namespace.is_empty() => local.to_string(),
            _ => format!("{}.{}", ty.namespace, local),
        }
    }

    fn string(&mut self, text: &str) -> Cell {
        if text.is_empty() {
            return Cell::Str(0);
        }
        Cell::Str(self.strings.add(text.as_bytes(), false))
    }

    fn blob(&mut self, bytes: &[u8]) -> Cell {
        Cell::Blob(self.blobs.add(bytes, true))
    }

    fn push(&mut self, table: u8, row: Row) -> u32 {
        let rows = self.tables.entry(table).or_default();
        rows.push(row);
        to_u32(rows.len())
    }

    fn row_count(&self, table: u8) -> u32 {
        self.tables.get(&table).map_or(0, |rows| to_u32(rows.len()))
    }

    /// The `(tag, row)` of a coded `TypeDefOrRef` for `name`: a `TypeDef` of
    /// this assembly, else a `TypeRef` made on first use.
    fn type_coded(&mut self, name: &str) -> (u32, u32) {
        if let Some(row) = self.defined.get(name) {
            return (0, *row);
        }
        if let Some(row) = self.referenced.get(name) {
            return (1, *row);
        }
        let row = self.add_type_ref(name);
        self.referenced.insert(name.to_string(), row);
        (1, row)
    }

    fn add_type_ref(&mut self, name: &str) -> u32 {
        // A nested reference names its enclosing type as the resolution scope.
        let (scope, namespace, simple) = match name.rsplit_once('+') {
            Some((outer, inner)) => {
                let (_, outer_row) = self.type_coded(outer);
                (Cell::Coded(Coded::ResolutionScope, 3, outer_row), "", inner)
            }
            None => {
                let (namespace, simple) = name.rsplit_once('.').unwrap_or(("", name));
                let row = self.assembly_ref_row(name);
                (
                    Cell::Coded(Coded::ResolutionScope, 2, row),
                    namespace,
                    simple,
                )
            }
        };
        let simple = self.string(simple);
        let namespace = self.string(namespace);
        self.push(TYPE_REF, vec![scope, simple, namespace])
    }

    /// The `AssemblyRef` row of the assembly of a referenced type: row 1 is
    /// `mscorlib`, and the assemblies of the spec follow in order.
    fn assembly_ref_row(&self, type_name: &str) -> u32 {
        let references = &self.spec.references;
        references
            .iter()
            .position(|(name, _)| name == type_name)
            .map_or(1, |at| to_u32(at + 2))
    }

    fn sig_type(&mut self, ty: &SigType, out: &mut Vec<u8>) {
        match ty {
            SigType::Void => out.push(0x01),
            SigType::Bool => out.push(0x02),
            SigType::Char => out.push(0x03),
            SigType::Int32 => out.push(0x08),
            SigType::Int64 => out.push(0x0A),
            SigType::Double => out.push(0x0D),
            SigType::Str => out.push(0x0E),
            SigType::Object => out.push(0x1C),
            SigType::Class(name) => self.sig_named(0x12, name, out),
            SigType::ValueType(name) => self.sig_named(0x11, name, out),
            SigType::Array(element) => {
                out.push(0x1D);
                self.sig_type(element, out);
            }
            SigType::Var(n) => {
                out.push(0x13);
                out.extend(compress(*n));
            }
            SigType::MethodVar(n) => {
                out.push(0x1E);
                out.extend(compress(*n));
            }
            SigType::Generic(name, arguments) => {
                out.push(0x15);
                self.sig_named(0x12, name, out);
                out.extend(compress(to_u32(arguments.len())));
                for argument in arguments {
                    self.sig_type(argument, out);
                }
            }
        }
    }

    fn sig_named(&mut self, element: u8, name: &str, out: &mut Vec<u8>) {
        out.push(element);
        let (tag, row) = self.type_coded(name);
        out.extend(compress((row << 2) | tag));
    }

    /// A coded `TypeDefOrRef` for a type that may be generic: a `TypeSpec` for
    /// an instance, else [`type_coded`](Self::type_coded).
    fn base_cell(&mut self, ty: &SigType) -> Cell {
        let (tag, row) = match ty {
            SigType::Class(name) | SigType::ValueType(name) => self.type_coded(name),
            other => {
                let mut blob = Vec::new();
                self.sig_type(other, &mut blob);
                let blob = self.blob(&blob);
                (2, self.push(TYPE_SPEC, vec![blob]))
            }
        };
        Cell::Coded(Coded::TypeDefOrRef, tag, row)
    }

    fn method_blob(&mut self, method: &MethodSpec, has_this: bool) -> Vec<u8> {
        let mut blob = Vec::new();
        let mut flags = if has_this { 0x20 } else { 0x00 };
        if !method.type_params.is_empty() {
            flags |= 0x10;
        }
        blob.push(flags);
        if !method.type_params.is_empty() {
            blob.extend(compress(to_u32(method.type_params.len())));
        }
        blob.extend(compress(to_u32(method.params.len())));
        self.sig_type(&method.ret, &mut blob);
        for param in &method.params {
            if param.by_ref {
                blob.push(0x10);
            }
            self.sig_type(&param.ty, &mut blob);
        }
        blob
    }

    fn write_rows(&mut self) {
        self.write_assembly_rows();
        self.write_module_type();
        let types = self.spec.types.clone();
        for (position, ty) in types.iter().enumerate() {
            self.write_type(to_u32(position + 2), ty);
        }
        let semantics = std::mem::take(&mut self.semantics);
        for (kind, method, is_property, owner) in semantics {
            self.push(
                METHOD_SEMANTICS,
                vec![
                    Cell::Fixed(kind, 2),
                    Cell::Row(METHOD_DEF, method),
                    Cell::Coded(Coded::HasSemantics, u32::from(is_property), owner),
                ],
            );
        }
    }

    /// The `Module`, `Assembly` and `AssemblyRef` rows.
    fn write_assembly_rows(&mut self) {
        let module_name = self.string(&format!("{}.dll", self.spec.name));
        self.push(
            MODULE,
            vec![
                Cell::Fixed(0, 2),
                module_name,
                Cell::Guid(1),
                Cell::Guid(0),
                Cell::Guid(0),
            ],
        );
        let name = self.string(&self.spec.name.clone());
        let empty = self.string("");
        let no_key = Cell::Blob(0);
        self.push(
            ASSEMBLY,
            vec![
                Cell::Fixed(0x8004, 4),
                Cell::Fixed(1, 2),
                Cell::Fixed(0, 2),
                Cell::Fixed(0, 2),
                Cell::Fixed(0, 2),
                Cell::Fixed(0, 4),
                no_key,
                name,
                empty,
            ],
        );
        let corlib = self.string("mscorlib");
        let culture = self.string("");
        let token = self.blob(&[0xB7, 0x7A, 0x5C, 0x56, 0x19, 0x34, 0xE0, 0x89]);
        self.push(
            ASSEMBLY_REF,
            vec![
                Cell::Fixed(4, 2),
                Cell::Fixed(0, 2),
                Cell::Fixed(0, 2),
                Cell::Fixed(0, 2),
                Cell::Fixed(0, 4),
                token,
                corlib,
                culture,
                Cell::Blob(0),
            ],
        );
        let spec = self.spec;
        for (_, assembly) in &spec.references {
            let name = self.string(assembly);
            self.push(
                ASSEMBLY_REF,
                vec![
                    Cell::Fixed(1, 2),
                    Cell::Fixed(0, 2),
                    Cell::Fixed(0, 2),
                    Cell::Fixed(0, 2),
                    Cell::Fixed(0, 4),
                    Cell::Blob(0),
                    name,
                    culture,
                    Cell::Blob(0),
                ],
            );
        }
    }

    /// Row 1 of `TypeDef`: the `<Module>` type that every assembly has.
    fn write_module_type(&mut self) {
        let module_type = self.string("<Module>");
        let empty = self.string("");
        self.push(
            TYPE_DEF,
            vec![
                Cell::Fixed(0, 4),
                module_type,
                empty,
                Cell::Coded(Coded::TypeDefOrRef, 0, 0),
                Cell::Row(FIELD, 1),
                Cell::Row(METHOD_DEF, 1),
            ],
        );
    }

    fn write_type(&mut self, row: u32, ty: &TypeSpec) {
        let mut flags = match (ty.public, ty.enclosing.is_some()) {
            (true, false) => 1,
            (true, true) => 2,
            (false, false) => 0,
            (false, true) => 3,
        };
        if ty.kind == TypeKind::Interface {
            flags |= 0x20 | 0x80;
        }
        if ty.sealed || matches!(ty.kind, TypeKind::Enum | TypeKind::Struct) {
            flags |= 0x100;
        }
        let extends = match &ty.extends {
            Some(base) => self.base_cell(base),
            None => Cell::Coded(Coded::TypeDefOrRef, 0, 0),
        };
        let name = self.string(&ty.name);
        let namespace = self.string(if ty.enclosing.is_some() {
            ""
        } else {
            &ty.namespace
        });
        let first_field = self.row_count(FIELD) + 1;
        let first_method = self.row_count(METHOD_DEF) + 1;
        self.push(
            TYPE_DEF,
            vec![
                Cell::Fixed(flags, 4),
                name,
                namespace,
                extends,
                Cell::Row(FIELD, first_field),
                Cell::Row(METHOD_DEF, first_method),
            ],
        );
        for interface in &ty.implements {
            let coded = self.base_cell(interface);
            self.push(INTERFACE_IMPL, vec![Cell::Row(TYPE_DEF, row), coded]);
        }
        if let Some(outer) = ty.enclosing {
            self.push(
                NESTED_CLASS,
                vec![
                    Cell::Row(TYPE_DEF, row),
                    Cell::Row(TYPE_DEF, to_u32(outer + 2)),
                ],
            );
        }
        for (number, param) in ty.type_params.iter().enumerate() {
            let name = self.string(param);
            self.push(
                GENERIC_PARAM,
                vec![
                    Cell::Fixed(to_u32(number), 2),
                    Cell::Fixed(0, 2),
                    Cell::Coded(Coded::TypeOrMethodDef, 0, row),
                    name,
                ],
            );
        }
        self.write_members(ty, row);
    }

    fn write_members(&mut self, ty: &TypeSpec, row: u32) {
        if ty.kind == TypeKind::Enum {
            let name = self.string("value__");
            let blob = self.blob(&[0x06, 0x08]);
            self.push(FIELD, vec![Cell::Fixed(0x606, 2), name, blob]);
        }
        for field in &ty.fields {
            self.write_field(field);
        }
        for method in &ty.methods {
            self.write_method(method, true);
        }
        let first_property = self.row_count(PROPERTY) + 1;
        for property in &ty.properties {
            self.write_property(property);
        }
        let first_event = self.row_count(EVENT) + 1;
        for event in &ty.events {
            self.write_event(event);
        }
        if !ty.properties.is_empty() {
            self.push(
                PROPERTY_MAP,
                vec![
                    Cell::Row(TYPE_DEF, row),
                    Cell::Row(PROPERTY, first_property),
                ],
            );
        }
        if !ty.events.is_empty() {
            self.push(
                EVENT_MAP,
                vec![Cell::Row(TYPE_DEF, row), Cell::Row(EVENT, first_event)],
            );
        }
    }

    fn write_field(&mut self, field: &FieldSpec) {
        let mut flags = if field.public { 6 } else { 1 };
        if field.is_static {
            flags |= 0x10;
        }
        if field.literal {
            flags |= 0x40;
        }
        let name = self.string(&field.name);
        let mut sig = vec![0x06];
        self.sig_type(&field.ty, &mut sig);
        let blob = self.blob(&sig);
        self.push(FIELD, vec![Cell::Fixed(flags, 2), name, blob]);
    }

    fn write_method(&mut self, method: &MethodSpec, has_this: bool) -> u32 {
        let mut flags = if method.public { 6 } else { 1 };
        if method.is_static {
            flags |= 0x10;
        }
        let name = self.string(&method.name);
        let sig = self.method_blob(method, has_this && !method.is_static);
        let blob = self.blob(&sig);
        let first_param = self.row_count(PARAM) + 1;
        let row = self.row_count(METHOD_DEF) + 1;
        self.push(
            METHOD_DEF,
            vec![
                Cell::Fixed(0, 4),
                Cell::Fixed(0, 2),
                Cell::Fixed(flags, 2),
                name,
                blob,
                Cell::Row(PARAM, first_param),
            ],
        );
        for (number, param) in method.params.iter().enumerate() {
            let param_flags = match (param.out, param.by_ref) {
                (true, _) => 2,
                (false, true) => 1,
                (false, false) => 0,
            };
            let name = self.string(&param.name);
            self.push(
                PARAM,
                vec![
                    Cell::Fixed(param_flags, 2),
                    Cell::Fixed(to_u32(number + 1), 2),
                    name,
                ],
            );
        }
        for (number, name) in method.type_params.iter().enumerate() {
            let name = self.string(name);
            self.push(
                GENERIC_PARAM,
                vec![
                    Cell::Fixed(to_u32(number), 2),
                    Cell::Fixed(0, 2),
                    Cell::Coded(Coded::TypeOrMethodDef, 1, row),
                    name,
                ],
            );
        }
        row
    }

    fn write_property(&mut self, property: &PropertySpec) {
        let owner = self.row_count(PROPERTY) + 1;
        let accessor = |name: String, ret: SigType, params: Vec<ParamSpec>| MethodSpec {
            name,
            public: property.public,
            is_static: property.is_static,
            ret,
            params,
            type_params: Vec::new(),
        };
        if property.getter {
            let getter = accessor(
                format!("get_{}", property.name),
                property.ty.clone(),
                property.index_params.clone(),
            );
            let row = self.write_method(&getter, true);
            self.semantics.push((2, row, true, owner));
        }
        if property.setter {
            let mut params = property.index_params.clone();
            params.push(ParamSpec::new("value", property.ty.clone()));
            let setter = accessor(format!("set_{}", property.name), SigType::Void, params);
            let row = self.write_method(&setter, true);
            self.semantics.push((1, row, true, owner));
        }
        let name = self.string(&property.name);
        let mut sig = vec![if property.is_static { 0x08 } else { 0x28 }];
        sig.extend(compress(to_u32(property.index_params.len())));
        self.sig_type(&property.ty, &mut sig);
        for param in &property.index_params {
            self.sig_type(&param.ty, &mut sig);
        }
        let blob = self.blob(&sig);
        self.push(PROPERTY, vec![Cell::Fixed(0, 2), name, blob]);
    }

    fn write_event(&mut self, event: &EventSpec) {
        let owner = self.row_count(EVENT) + 1;
        for (prefix, kind) in [("add_", 8), ("remove_", 0x10)] {
            let accessor = MethodSpec {
                name: format!("{prefix}{}", event.name),
                public: event.public,
                is_static: false,
                ret: SigType::Void,
                params: vec![ParamSpec::new("value", event.handler.clone())],
                type_params: Vec::new(),
            };
            let row = self.write_method(&accessor, true);
            self.semantics.push((kind, row, false, owner));
        }
        let name = self.string(&event.name);
        let handler = self.base_cell(&event.handler);
        self.push(EVENT, vec![Cell::Fixed(0, 2), name, handler]);
    }
}

/// The width of an index into `tables` with `bits` of tag: two bytes when every
/// row number fits in the bits the tag leaves, else four.
fn index_width(counts: &BTreeMap<u8, u32>, tables: &[u8], bits: u32) -> usize {
    let largest = tables
        .iter()
        .map(|table| counts.get(table).copied().unwrap_or(0))
        .max()
        .unwrap_or(0);
    if largest >= 1 << (16 - bits) { 4 } else { 2 }
}

fn put(out: &mut Vec<u8>, value: u32, width: usize) {
    out.extend(&value.to_le_bytes()[..width]);
}

impl Writer<'_> {
    fn heap_width(&self) -> usize {
        if self.spec.wide_heaps { 4 } else { 2 }
    }

    fn write_table_rows(
        &self,
        out: &mut Vec<u8>,
        counts: &BTreeMap<u8, u32>,
        heap: usize,
    ) -> Vec<TableLayout> {
        let mut table_layouts = Vec::new();
        for (table, rows) in &self.tables {
            let start = out.len();
            let mut row_bytes = 0;
            let mut columns = Vec::new();
            let mut widths = Vec::new();
            for (row_index, row) in rows.iter().enumerate() {
                let row_start = out.len();
                for cell in row {
                    if row_index == 0 {
                        columns.push(out.len() - row_start);
                    }
                    let before = out.len();
                    match *cell {
                        Cell::Fixed(value, width) => put(out, value, usize::from(width)),
                        Cell::Str(value) | Cell::Blob(value) | Cell::Guid(value) => {
                            put(out, value, heap);
                        }
                        Cell::Row(table, value) => {
                            let width = index_width(counts, &[table], 0);
                            put(out, value, width);
                        }
                        Cell::Coded(kind, tag, value) => {
                            let width = index_width(counts, kind.tables(), kind.bits());
                            put(out, (value << kind.bits()) | tag, width);
                        }
                    }
                    if row_index == 0 {
                        widths.push(out.len() - before);
                    }
                }
                if row_index == 0 {
                    row_bytes = out.len() - row_start;
                }
            }
            table_layouts.push(TableLayout {
                id: *table,
                rows: to_u32(rows.len()),
                start,
                row_bytes,
                columns,
                widths,
            });
        }
        table_layouts
    }

    fn encode_tables(&self) -> (Vec<u8>, TableMap) {
        let counts: BTreeMap<u8, u32> = self
            .tables
            .iter()
            .map(|(table, rows)| (*table, to_u32(rows.len())))
            .collect();
        let heap = self.heap_width();
        let mut valid = 0u64;
        for table in counts.keys() {
            valid |= 1 << table;
        }
        let mut out = vec![0, 0, 0, 0, 2, 0];
        out.push(if self.spec.wide_heaps { 0x07 } else { 0x00 });
        out.push(1);
        out.extend(valid.to_le_bytes());
        out.extend(0u64.to_le_bytes());
        let mut count_fields = Vec::new();
        for (table, rows) in &counts {
            count_fields.push((*table, out.len()));
            out.extend(rows.to_le_bytes());
        }
        let table_layouts = self.write_table_rows(&mut out, &counts, heap);
        (
            out,
            TableMap {
                count_fields,
                layouts: table_layouts,
            },
        )
    }

    fn assemble(&self) -> Image {
        let (tables, table_map) = self.encode_tables();
        let guid = vec![0u8; 16];
        let streams: [(&str, &[u8]); 4] = [
            ("#~", &tables),
            ("#Strings", &self.strings.bytes),
            ("#GUID", &guid),
            ("#Blob", &self.blobs.bytes),
        ];
        // The metadata root: signature, versions, the version string, flags and
        // the stream headers, then each stream padded to four bytes.
        let version = b"v4.0.30319\0\0";
        let mut root = Vec::new();
        root.extend(0x424A_5342u32.to_le_bytes());
        root.extend([1, 0, 1, 0, 0, 0, 0, 0]);
        root.extend(to_u32(version.len()).to_le_bytes());
        root.extend(version);
        root.extend([0, 0]);
        root.extend(
            u16::try_from(streams.len())
                .unwrap_or(u16::MAX)
                .to_le_bytes(),
        );
        let headers_len: usize = streams
            .iter()
            .map(|(name, _)| 8 + (name.len() + 1).next_multiple_of(4))
            .sum();
        let mut data_offset = root.len() + headers_len;
        // The tables stream is the first stream, so its data starts first.
        let tables_in_root = data_offset;
        let mut header_offsets = Vec::new();
        let mut bodies = Vec::new();
        for (name, data) in &streams {
            header_offsets.push(((*name).to_string(), root.len()));
            root.extend(to_u32(data_offset).to_le_bytes());
            root.extend(to_u32(data.len()).to_le_bytes());
            root.extend(name.as_bytes());
            root.resize(
                root.len() + (name.len() + 1).next_multiple_of(4) - name.len(),
                0,
            );
            let padded = data.len().next_multiple_of(4);
            bodies.extend(*data);
            bodies.resize(bodies.len() + padded - data.len(), 0);
            data_offset += padded;
        }
        root.extend(&bodies);
        self.wrap_in_pe(&root, tables_in_root, header_offsets, table_map)
    }

    /// Put the metadata root in a PE file: the headers, one `.text` section
    /// that holds the CLR header and the root, and the data directory entry
    /// that points at the CLR header.
    fn wrap_in_pe(
        &self,
        root: &[u8],
        tables_in_root: usize,
        stream_headers: Vec<(String, usize)>,
        table_map: TableMap,
    ) -> Image {
        const FILE_ALIGNMENT: usize = 0x200;
        const TEXT_RVA: u32 = 0x2000;
        const CLR_HEADER_BYTES: usize = 72;
        let plus = self.spec.pe == PeKind::Pe32Plus;
        let optional_len = if plus { 240 } else { 224 };
        let (count_at, directories_at) = if plus { (108, 112) } else { (92, 96) };
        let mut bytes = b"MZ".to_vec();
        bytes.resize(0x3C, 0);
        bytes.extend(0x40u32.to_le_bytes());
        bytes.extend(b"PE\0\0");
        bytes.extend(if plus { 0x8664u16 } else { 0x014C }.to_le_bytes());
        let section_count_field = bytes.len();
        bytes.extend(1u16.to_le_bytes());
        bytes.extend([0u8; 12]);
        bytes.extend(u16::try_from(optional_len).unwrap_or(0).to_le_bytes());
        bytes.extend(0x2022u16.to_le_bytes());
        let optional_start = bytes.len();
        let mut optional = vec![0u8; optional_len];
        let magic: u16 = if plus { 0x20B } else { 0x10B };
        optional[..2].copy_from_slice(&magic.to_le_bytes());
        optional[32..36].copy_from_slice(&0x2000u32.to_le_bytes());
        optional[36..40].copy_from_slice(&0x200u32.to_le_bytes());
        optional[count_at..count_at + 4].copy_from_slice(&16u32.to_le_bytes());
        let section_len = CLR_HEADER_BYTES + root.len();
        let clr_entry = directories_at + 14 * 8;
        optional[clr_entry..clr_entry + 4].copy_from_slice(&TEXT_RVA.to_le_bytes());
        optional[clr_entry + 4..clr_entry + 8]
            .copy_from_slice(&to_u32(CLR_HEADER_BYTES).to_le_bytes());
        bytes.extend(&optional);
        let raw_size = section_len.next_multiple_of(FILE_ALIGNMENT);
        bytes.extend(b".text\0\0\0");
        bytes.extend(to_u32(section_len).to_le_bytes());
        bytes.extend(TEXT_RVA.to_le_bytes());
        bytes.extend(to_u32(raw_size).to_le_bytes());
        bytes.extend(to_u32(FILE_ALIGNMENT).to_le_bytes());
        bytes.extend([0u8; 12]);
        bytes.extend(0x6000_0020u32.to_le_bytes());
        bytes.resize(FILE_ALIGNMENT, 0);
        let clr_header = bytes.len();
        bytes.extend(to_u32(CLR_HEADER_BYTES).to_le_bytes());
        bytes.extend([2, 0, 5, 0]);
        bytes.extend((TEXT_RVA + to_u32(CLR_HEADER_BYTES)).to_le_bytes());
        bytes.extend(to_u32(root.len()).to_le_bytes());
        bytes.extend(1u32.to_le_bytes());
        bytes.resize(clr_header + CLR_HEADER_BYTES, 0);
        let metadata_root = bytes.len();
        bytes.extend(root);
        bytes.resize(FILE_ALIGNMENT + raw_size, 0);
        let tables_stream = metadata_root + tables_in_root;
        let (row_count_fields, table_layouts) = table_map.into_locations(tables_stream);
        Image {
            bytes,
            e_lfanew_field: 0x3C,
            pe_offset: 0x40,
            section_count_field,
            optional_magic_field: optional_start,
            directory_count_field: optional_start + count_at,
            clr_directory_entry: optional_start + clr_entry,
            clr_header,
            metadata_root,
            stream_headers: stream_headers
                .into_iter()
                .map(|(name, offset)| (name, metadata_root + offset))
                .collect(),
            tables_stream,
            row_count_fields,
            table_layouts,
        }
    }
}
