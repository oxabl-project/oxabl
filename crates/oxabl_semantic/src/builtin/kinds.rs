//! The small enums and views of the catalog API.

use super::ids::{BuiltinGenericId, BuiltinTypeId, StrRef};
pub use crate::ParamMode;
pub use crate::types::PrimitiveTy;

/// What a member row is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BuiltinMemberKind {
    Constructor,
    Method,
    Property,
    Event,
    Variable,
    EnumValue,
}

impl BuiltinMemberKind {
    pub const ALL: [BuiltinMemberKind; 6] = [
        BuiltinMemberKind::Constructor,
        BuiltinMemberKind::Method,
        BuiltinMemberKind::Property,
        BuiltinMemberKind::Event,
        BuiltinMemberKind::Variable,
        BuiltinMemberKind::EnumValue,
    ];

    pub fn bits(self) -> u32 {
        self as u32
    }

    pub fn from_bits(bits: u32) -> Option<Self> {
        Self::ALL.get(usize::try_from(bits).ok()?).copied()
    }
}

/// A tail that every surface shares, read after a miss in the surface.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Tail {
    /// The members of `Progress.Lang.Object`.
    Object,
    /// The implicit methods of every enum.
    Enum,
    /// The implicit methods of every flags enum.
    FlagsEnum,
}

impl Tail {
    /// The position of the pair (start, end) in the `Tails` column, times two.
    pub(crate) fn slot(self) -> u32 {
        match self {
            Tail::Object => 0,
            Tail::Enum => 2,
            Tail::FlagsEnum => 4,
        }
    }
}

/// Where a catalog comes from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BlobSource {
    /// The table that ships with oxabl.
    Shipped,
    /// A table made from an installation of OpenEdge.
    Installation,
}

impl BlobSource {
    pub fn bits(self) -> u32 {
        self as u32
    }

    pub fn from_bits(bits: u32) -> Option<Self> {
        match bits {
            0 => Some(BlobSource::Shipped),
            1 => Some(BlobSource::Installation),
            _ => None,
        }
    }
}

/// The suffix of the page of a type in the documentation, before `.html`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PageForm {
    /// No suffix: a page of the API reference.
    Plain,
    Class,
    Interface,
    Enumeration,
    /// `-enumeration-class`: a type of the ABL Reference that is an enum and a class.
    EnumerationClass,
}

impl PageForm {
    pub const ALL: [PageForm; 5] = [
        PageForm::Plain,
        PageForm::Class,
        PageForm::Interface,
        PageForm::Enumeration,
        PageForm::EnumerationClass,
    ];

    pub fn bits(self) -> u32 {
        self as u32
    }

    pub fn from_bits(bits: u32) -> Option<Self> {
        Self::ALL.get(usize::try_from(bits).ok()?).copied()
    }

    pub fn suffix(self) -> &'static str {
        match self {
            PageForm::Plain => "",
            PageForm::Class => "-class",
            PageForm::Interface => "-interface",
            PageForm::Enumeration => "-enumeration",
            PageForm::EnumerationClass => "-enumeration-class",
        }
    }
}

/// The kinds of parameter that are not a value.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BuiltinShape {
    Buffer,
    Table,
    TableHandle,
    Dataset,
    DatasetHandle,
}

impl BuiltinShape {
    pub const ALL: [BuiltinShape; 5] = [
        BuiltinShape::Buffer,
        BuiltinShape::Table,
        BuiltinShape::TableHandle,
        BuiltinShape::Dataset,
        BuiltinShape::DatasetHandle,
    ];

    pub fn bits(self) -> u32 {
        self as u32
    }

    pub fn from_bits(bits: u32) -> Option<Self> {
        Self::ALL.get(usize::try_from(bits).ok()?).copied()
    }
}

/// The extent of a type in a signature.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Extent {
    Scalar,
    /// 1 to 255.
    Fixed(u8),
    Indeterminate,
}

/// A type as a signature writes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BuiltinType {
    Void,
    Primitive(PrimitiveTy, Extent),
    Class(BuiltinTypeId, Extent),
    GenericInstance(BuiltinGenericId, Extent),
    /// The index of a type parameter of the owner.
    TypeParam(u8, Extent),
    /// A type that the catalog does not hold, such as a .NET type.
    External(StrRef, Extent),
    Shape(BuiltinShape),
    Any,
    /// The type of the receiver (the implicit rows of an enum).
    SelfType,
    Unknown,
}

/// One parameter of a signature. A `BUFFER` parameter reads `Input` with `Shape(Buffer)`, as a
/// workspace method does.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BuiltinParam {
    pub mode: ParamMode,
    pub append: bool,
    pub bind: bool,
    pub by_reference: bool,
    pub name: StrRef,
    pub ty: BuiltinType,
}
