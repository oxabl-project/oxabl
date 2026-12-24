//! The types of the model, which are also the types of its JSON form
//! (`docs/design/api-model.md`). A change here changes the format: the schema
//! test fails until the committed schema is written again.

use oxabl_workspace::HttpMethod;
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
    /// Each HTTP route to ABL code.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub routes: Vec<Route>,
    /// What a file that lists routes holds and the model does not read, so routes can be
    /// missing.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub route_problems: Vec<RouteProblem>,
}

/// An HTTP route to a class or a program.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Route {
    /// The URL path below the web application, for example `/web/orders/{id}`: `/web`, the
    /// service and the URI with the patterns of its parameters removed. Absent for the default
    /// handler and for a URI that is not understood.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    /// The URI template as the source writes it. Absent for the default handler.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub uri: Option<String>,
    /// The handler of the requests that no URI matches.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_default: bool,
    /// The path parameters, in the order of the path.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parameters: Vec<PathParameter>,
    /// The class that serves the route: its declared name when it is found.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub class: Option<String>,
    /// The procedure that a convention names, as the path of its unit.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub program: Option<String>,
    /// The HTTP methods of the route, sorted.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub operations: Vec<Operation>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub web_app: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub service: Option<String>,
    /// The `N` of a `handlerN=` line. PASOE tries these in this order.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub order: Option<u32>,
    /// The source says `"enabled": false`.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_disabled: bool,
    pub source: RouteSource,
    pub complete: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub incomplete: Vec<RouteReason>,
}

/// A `{name}` or `{name:pattern}` of a URI template.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct PathParameter {
    pub name: String,
    /// The regular expression after `:`, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub pattern: Option<String>,
}

/// One HTTP method of a route.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Operation {
    pub method: HttpMethod,
    /// The class that declares the member, which can be a superclass of the class of the route.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub class: Option<String>,
    /// The `Handle<Verb>` method that serves the request. Absent when the route lists the
    /// method and no class overrides it, so `HandleNotAllowedMethod` answers.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub member: Option<String>,
}

/// Where a route comes from.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct RouteSource {
    pub kind: SourceKind,
    /// The entry of the file, or the declaration that a convention matched.
    pub place: Place,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum SourceKind {
    /// A `<service>.handlers` file.
    Handlers,
    /// A `handlerN=` or `defaultHandler=` line.
    OpenedgeProperties,
    /// A `[[routes.convention]]` of `oxabl.toml`.
    Convention,
}

/// Why a route is not whole.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum RouteReason {
    /// The members of the class or of a superclass are not all known.
    ClassIncomplete,
    ClassNotFound,
    /// The class is a `${name}` reference, which the model does not resolve.
    ClassReference,
    /// A file that would declare the class cannot be used.
    ClassUnreadable,
    /// A gap or a repeat in the numbers of the `handlerN=` lines.
    HandlerOrder,
    /// Neither the source nor the class says which methods the route serves.
    MethodsUnknown,
    /// The class does not inherit `OpenEdge.Web.WebHandler`.
    NotAWebHandler,
    /// The class overrides `HandleRequest`, so a method can be served elsewhere.
    OwnDispatch,
    SuperclassNotFound,
    /// The entry has a key that the model does not read.
    UnknownKey,
    /// The URI is not literal text with `{name}` or `{name:pattern}` parameters.
    UriPattern,
}

/// A part of a route file that the model does not read.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct RouteProblem {
    pub kind: RouteProblemKind,
    pub place: Place,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum RouteProblemKind {
    /// The file is not read: it is not there, is not a regular file, or is too long.
    Unreadable,
    NotUtf8,
    NotJson,
    /// A `.handlers` file whose `version` is not `2.0`.
    UnsupportedVersion,
    /// An entry with no URI or class, or with a value of the wrong type.
    InvalidEntry,
    /// A key at the top of the file that the model does not read.
    UnknownKey,
    /// A handler line or a `WEB` section of a properties file.
    LineNotUnderstood,
    /// There are more entries in the file, or more files, than the model reads.
    TooMany,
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
    /// A clause of the declaration that oxabl does not read.
    UnreadClause,
    /// A `LIKE` with a source that the model does not find, or does not see
    /// whole.
    UnresolvedLike,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
    /// The `{1}`, `{2}`, ... the file reads.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub positional_arguments: Vec<u32>,
    /// The `{&name}` references the file reads and does not define itself,
    /// apart from a default.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub named_references: Vec<NamedReference>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub defines: Vec<Define>,
    /// The files that include this one.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub included_by: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct NamedReference {
    pub name: String,
    /// The file defines the name when its includer did not.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub optional: bool,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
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
    /// What a temp-table holds.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub table: Option<Box<TempTable>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub dataset: Option<Box<Dataset>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub annotations: Vec<Annotation>,
    pub place: Place,
    pub complete: bool,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub incomplete: Vec<Reason>,
}

/// The fields and indexes of a temp-table, those of its `LIKE` source
/// included.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct TempTable {
    /// The source of `LIKE`, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub like: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub serialization: Option<Serialization>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub fields: Vec<Field>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub indexes: Vec<Index>,
}

/// The XML and JSON names of a temp-table or a dataset.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Serialization {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub namespace_uri: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub namespace_prefix: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub xml_node_name: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub xml_node_type: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub serialize_name: Option<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub serialize_hidden: bool,
}

/// A field of a temp-table. A string value is given without its quotes.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Field {
    pub name: String,
    /// Absent when the `LIKE` of the field is not resolved.
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<TypeRef>,
    /// The source of the `LIKE` of the field, as written.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub like: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extent: Option<Extent>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub format: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub label: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub initial: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub serialize_name: Option<String>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub serialize_hidden: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub xml_node_type: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub xml_node_name: Option<String>,
    /// The table that the `LIKE` of the temp-table took the field from.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub from: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
    /// Absent for a field of a database table.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub place: Option<Place>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Index {
    pub name: String,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub primary: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub unique: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub word: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub inactive: bool,
    pub fields: Vec<IndexField>,
    /// The table that the index comes from, through `LIKE`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub from: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct IndexField {
    pub name: String,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub descending: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Dataset {
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_serializable: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub is_non_serializable: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub reference_only: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub serialization: Option<Serialization>,
    /// The buffers, as written.
    pub buffers: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub relations: Vec<Relation>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parent_id_relations: Vec<ParentIdRelation>,
}

/// A `DATA-RELATION`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Relation {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    pub parent: String,
    pub child: String,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub fields: Vec<RelationField>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub nested: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub foreign_key_hidden: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub reposition: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub recursive: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub not_active: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct RelationField {
    pub parent: String,
    pub child: String,
}

/// A `PARENT-ID-RELATION`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct ParentIdRelation {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
    pub parent: String,
    pub child: String,
    pub id_field: String,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub fields_before: Vec<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub fields_after: Vec<String>,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
}

/// A procedure or window file: what `RUN` of it takes and what it declares
/// for others.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct ProgramItem {
    pub unit: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
    /// The parameters of the program.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub parameters: Vec<Parameter>,
    /// Internal procedures, functions and external declarations.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub routines: Vec<Routine>,
    /// `NEW SHARED`, `NEW GLOBAL SHARED` and `SHARED` definitions.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub shared: Vec<Shared>,
    /// The temp-tables and datasets of the main block, shared ones included.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub data: Vec<Member>,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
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
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub doc: Option<Box<Doc>>,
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

/// A doc comment and its parsed parts, or a `@Deprecated` annotation.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Doc {
    /// The comment as written, with its delimiters. Lines end with `\n`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub raw: Option<String>,
    /// The first paragraph that is no copyright notice.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub summary: Option<String>,
    /// The text without its tags, as Markdown; the summary is its start.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub body: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub params: Vec<DocParam>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub returns: Option<String>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub throws: Vec<DocThrows>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub deprecated: Option<Deprecation>,
    /// Every other `@name` tag, in order.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub tags: Vec<DocTag>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub links: Vec<DocLink>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub findings: Vec<Finding>,
    /// `///` or `/**`: written for a tool, so a broken link is a finding.
    #[serde(skip)]
    pub(crate) marked: bool,
    /// Marked, or with tags or headings: it wins over a plain comment.
    #[serde(skip)]
    pub(crate) strong: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct DocParam {
    pub name: String,
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub text: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct DocThrows {
    /// The error class, as written.
    #[serde(rename = "type")]
    pub ty: String,
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub text: String,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Deprecation {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub since: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct DocTag {
    pub name: String,
    #[serde(default, skip_serializing_if = "String::is_empty")]
    pub text: String,
}

/// A link to another item. With neither `type` nor `member`, the model did not
/// find the target.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct DocLink {
    /// What stands in the brackets, so that a reader of the Markdown finds it.
    pub text: String,
    /// The declared name of a type of the model.
    #[serde(rename = "type", skip_serializing_if = "Option::is_none")]
    pub ty: Option<String>,
    /// A member of `type`, or with no `type` a routine of the same program.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub member: Option<String>,
    /// The folded name that the index gave for the type part.
    #[serde(skip)]
    pub(crate) class: Option<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, JsonSchema)]
#[serde(rename_all = "snake_case")]
pub enum FindingKind {
    /// A `@param` that names no parameter.
    UnknownParam,
    /// A `@return` on a `VOID` method.
    ReturnOnVoid,
    UnresolvedLink,
    /// The comment is longer than the model reads.
    TooLong,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, JsonSchema)]
pub struct Finding {
    pub kind: FindingKind,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub name: Option<String>,
}
