//! The in-memory model of the catalog that the writer turns into a blob. The join of the
//! reflected catalog and the crawl fills it: it holds the facts of each type and member as the
//! join knows them, by name. The writer computes the rest: the ids, the sorted order, the
//! flattened surfaces, the transitive supertypes, the subtypes, `can_new` and `complete`.

use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::{
    AccessModifier, BlobSource, BuiltinMemberKind, BuiltinShape, PageForm, ParamMode, PrimitiveTy,
};

#[derive(Debug, Clone, PartialEq)]
pub struct CatalogModel {
    /// The version of OpenEdge: major and minor.
    pub version: (u16, u16),
    pub source: BlobSource,
    /// The types, in any order: the writer sorts them by the folded qualified name.
    pub types: Vec<TypeModel>,
    /// The type whose own members (not constructors, enum values or implicit ones) are the tail
    /// that every surface shares: `Progress.Lang.Object`.
    pub object_tail: Option<String>,
    /// The type that owns the implicit rows of every enum (`GetEnum`).
    pub enum_tail: Option<String>,
    /// The type that owns the implicit rows of every flags enum (`SetFlag`, `UnsetFlag`, `ToggleFlag`).
    pub flags_enum_tail: Option<String>,
}

impl CatalogModel {
    pub fn new(version: (u16, u16), source: BlobSource) -> Self {
        Self {
            version,
            source,
            types: Vec::new(),
            object_tail: None,
            enum_tail: None,
            flags_enum_tail: None,
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct TypeModel {
    /// The qualified name, as documented, with no generic marker.
    pub name: String,
    pub kind: ClassKind,
    pub is_abstract: bool,
    pub is_final: bool,
    pub is_flags_enum: bool,
    pub is_documented: bool,
    pub is_reflected: bool,
    /// The suffix of the page of the type.
    pub page_form: PageForm,
    /// The page is in the ABL Reference, else in the API reference.
    pub in_abl_reference: bool,
    /// The qualified name of the parent class, or none for `Progress.Lang.Object` and an interface.
    pub parent: Option<String>,
    /// The qualified names of the interfaces that it implements, or extends.
    pub interfaces: Vec<String>,
    /// The names of the type parameters of a generic type.
    pub type_params: Vec<String>,
    /// The type has a public or protected member at run time that the join did not write.
    pub unwritten_members: bool,
    /// The type has a supertype that is not in the model.
    pub external_supertype: bool,
    /// The own member rows, in catalog order.
    pub members: Vec<MemberModel>,
}

impl TypeModel {
    pub fn new(name: &str, kind: ClassKind) -> Self {
        Self {
            name: name.to_string(),
            kind,
            is_abstract: false,
            is_final: false,
            is_flags_enum: false,
            is_documented: true,
            is_reflected: true,
            page_form: PageForm::Plain,
            in_abl_reference: false,
            parent: None,
            interfaces: Vec::new(),
            type_params: Vec::new(),
            unwritten_members: false,
            external_supertype: false,
            members: Vec::new(),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct MemberModel {
    pub name: String,
    pub kind: BuiltinMemberKind,
    /// `Public` or `Protected`: the catalog holds no other member.
    pub access: AccessModifier,
    pub is_static: bool,
    pub is_abstract: bool,
    pub is_final: bool,
    pub is_override: bool,
    pub is_docs_only: bool,
    /// An implicit method of an enum: a row of a shared tail.
    pub is_implicit: bool,
    /// The type of a method, property or variable. `Void` for a constructor and an event.
    pub ty: TypeRefModel,
    pub params: Vec<ParamModel>,
    pub getter: Option<AccessModifier>,
    pub setter: Option<AccessModifier>,
    /// The number of an enum value. Set for an enum value row and for no other row.
    pub enum_value: Option<i64>,
}

impl MemberModel {
    pub fn new(name: &str, kind: BuiltinMemberKind, ty: TypeRefModel) -> Self {
        Self {
            name: name.to_string(),
            kind,
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            is_final: false,
            is_override: false,
            is_docs_only: false,
            is_implicit: false,
            ty,
            params: Vec::new(),
            getter: None,
            setter: None,
            enum_value: None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParamModel {
    pub name: String,
    /// None for a `BUFFER` parameter, which has no direction.
    pub mode: Option<ParamMode>,
    pub append: bool,
    pub bind: bool,
    pub by_reference: bool,
    pub ty: TypeRefModel,
}

impl ParamModel {
    pub fn new(name: &str, mode: ParamMode, ty: TypeRefModel) -> Self {
        Self {
            name: name.to_string(),
            mode: Some(mode),
            append: false,
            bind: false,
            by_reference: false,
            ty,
        }
    }
}

/// The extent of a type. A fixed extent over 255 is an error of the writer.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExtentModel {
    Scalar,
    Indeterminate,
    Fixed(u32),
}

/// A type as a signature writes it. A class is named by its qualified name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeRefModel {
    Void,
    Primitive(PrimitiveTy, ExtentModel),
    Class(String, ExtentModel),
    TypeParam(u8, ExtentModel),
    /// A generic type with arguments. An argument is not a generic instance.
    GenericInstance {
        base: String,
        args: Vec<TypeRefModel>,
        extent: ExtentModel,
    },
    External(String, ExtentModel),
    Shape(BuiltinShape),
    Any,
    SelfType,
    Unknown,
}
