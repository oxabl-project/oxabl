//! The types of the model, which are also the types of its JSON form
//! (`docs/design/api-model.md`). A change here changes the format: the schema
//! test fails until the committed schema is written again.

use schemars::JsonSchema;
use serde::Serialize;

/// The version of the JSON form.
pub const FORMAT_VERSION: u32 = 1;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct ApiModel {
    pub format_version: u32,
    pub units: Vec<Unit>,
    pub includes: Vec<Include>,
    pub types: Vec<TypeItem>,
    /// Each procedure and window file.
    pub programs: Vec<ProgramItem>,
}

/// One file.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Unit {
    pub path: String,
    pub kind: UnitKind,
    pub parse: ParseState,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum UnitKind {
    Class,
    Interface,
    Enum,
    Procedure,
    Window,
    Include,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum ParseState {
    Parsed,
    /// The file, or its expanded text, has parse errors.
    Errors,
    Unreadable,
    Encrypted,
    /// oxabl itself stopped on the file.
    Failed,
}

/// Why an item is not whole.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum Reason {
    ConditionalMember,
    IncludeNotRead,
    ParseErrors,
    PreprocessorReference,
    UndefinedReference,
}

/// A line and column of a file, both from 1; the column counts characters.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Place {
    pub file: String,
    pub line: u32,
    pub column: u32,
}

/// An include file as an item of its own.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Include {
    pub path: String,
    /// The `{1}`, `{2}`, ... the file reads.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub positional_arguments: Vec<u32>,
    /// The `{&name}` references the file reads and does not define itself.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub named_references: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub defines: Vec<Define>,
    /// The files that include this one.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub included_by: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Define {
    pub name: String,
    pub scope: DefineScope,
    pub place: Place,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum DefineScope {
    Global,
    Scoped,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum TypeKind {
    Class,
    Interface,
    Enum,
}

/// A class, an interface or an enum.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct TypeItem {
    pub kind: TypeKind,
    pub name: String,
    pub unit: String,
    pub place: Place,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_abstract: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_final: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_serializable: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_flags: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub inherits: Vec<SuperType>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub implements: Vec<SuperType>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<Annotation>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub values: Vec<EnumValue>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub members: Vec<Member>,
    pub complete: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub incomplete: Vec<Reason>,
}

/// A name in `INHERITS` or `IMPLEMENTS`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct SuperType {
    /// As written.
    pub name: String,
    /// The declared name of the type of the model that `name` resolves to.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub resolved: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct EnumValue {
    pub name: String,
    /// The text after `=`, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub value: Option<String>,
    pub place: Place,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum MemberKind {
    Constructor,
    Method,
    Property,
    Event,
    Variable,
    Buffer,
    TempTable,
    Dataset,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum Access {
    Public,
    Protected,
    Private,
    PackagePrivate,
    PackageProtected,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Member {
    pub kind: MemberKind,
    pub name: String,
    pub access: Access,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_static: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_abstract: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_override: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_final: bool,
    /// The return type of a method, the value type of a property or variable.
    /// Absent for `VOID` and for a member with no type.
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<TypeRef>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extent: Option<Extent>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parameters: Vec<Parameter>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub get: Option<Accessor>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub set: Option<Accessor>,
    /// The delegate type of an event declared with `DELEGATE`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub delegate: Option<String>,
    /// The table of a buffer, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub buffer_for: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<Annotation>,
    pub place: Place,
    pub complete: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub incomplete: Vec<Reason>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Accessor {
    pub access: Access,
}

/// A declared type: exactly one field is present.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, JsonSchema)]
pub struct TypeRef {
    /// An ABL data type, in upper case.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub data_type: Option<String>,
    /// A class or interface, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub class: Option<String>,
    /// The source of `LIKE`, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub like: Option<String>,
}

/// `EXTENT`: a size, or none for an indeterminate array.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Extent {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub size: Option<u32>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum Mode {
    Input,
    Output,
    InputOutput,
    Return,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum ParameterForm {
    Value,
    Table,
    TableHandle,
    Dataset,
    DatasetHandle,
    Buffer,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Parameter {
    pub name: String,
    pub mode: Mode,
    pub form: ParameterForm,
    /// Absent for the table, dataset and handle forms.
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<TypeRef>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extent: Option<Extent>,
    /// The table of a buffer parameter.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub buffer_for: Option<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub by_reference: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub by_value: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub bind: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub append: bool,
}

/// A procedure or window file: what `RUN` of it takes and what it declares
/// for others.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct ProgramItem {
    pub unit: String,
    /// The parameters of the program.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parameters: Vec<Parameter>,
    /// Internal procedures, functions and external declarations.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub routines: Vec<Routine>,
    /// `NEW SHARED`, `NEW GLOBAL SHARED` and `SHARED` definitions.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub shared: Vec<Shared>,
    /// Annotations of the main block that are on no routine and no shared
    /// definition: those of the program itself are here.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<Annotation>,
    pub complete: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub incomplete: Vec<Reason>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum RoutineKind {
    Procedure,
    Function,
}

/// An internal procedure, a user-defined function or a declaration of one
/// that is elsewhere.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Routine {
    pub kind: RoutineKind,
    pub name: String,
    /// `private` or `public`.
    pub access: Access,
    /// The return type of a function.
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<TypeRef>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extent: Option<Extent>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parameters: Vec<Parameter>,
    /// `PROCEDURE ... EXTERNAL`: an entry point of a shared library.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub external: Option<External>,
    /// What follows `IN`, as written: `SUPER`, a handle, and so on.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub declared_in: Option<String>,
    /// The name after `MAP TO`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub maps_to: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<Annotation>,
    pub place: Place,
    pub complete: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub incomplete: Vec<Reason>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct External {
    /// The library, without its quotes.
    pub library: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ordinal: Option<u32>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum SharedKind {
    Variable,
    Buffer,
    TempTable,
    WorkTable,
    Dataset,
    DataSource,
    Stream,
    Query,
    Browse,
    Frame,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum SharedScope {
    /// `NEW SHARED`
    New,
    /// `NEW GLOBAL SHARED`
    NewGlobal,
    /// `SHARED`: another program makes it.
    Shared,
}

/// A definition that other programs see.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Shared {
    pub kind: SharedKind,
    pub name: String,
    pub scope: SharedScope,
    /// The type of a variable.
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<TypeRef>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extent: Option<Extent>,
    /// The table of a buffer, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub buffer_for: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<Annotation>,
    pub place: Place,
    pub complete: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub incomplete: Vec<Reason>,
}

/// An annotation, raw.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Annotation {
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub qualifier: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub attributes: Vec<Attribute>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Attribute {
    pub name: String,
    pub value: String,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub quoted: bool,
}
