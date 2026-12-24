//! The layout of the built-in catalog blob: the header, the columns, the widths, the bit fields
//! and the bounds. The reader (`view`), the validation (`validate`) and the writer of the
//! codegen all read this file, so the layout has one definition. See
//! `docs/design/builtin-data-layout.md`.

use super::kinds::Extent;
use crate::types::PrimitiveTy;

/// The first bytes of a blob.
pub const MAGIC: [u8; 8] = *b"OXBICAT\0";
/// Any change of the layout raises it.
pub const FORMAT_VERSION: u32 = 1;
/// Magic, format version, catalog version, source, name hash and column count.
pub const HEADER_BYTES: usize = 28;
/// Column id, offset and length, `u32` each.
pub const ENTRY_BYTES: usize = 12;
/// The id of the name index in the header: buckets of the member names by their first two
/// bytes (`name_bucket`). The id 1 was a hash table of the names and is refused.
pub const NAME_INDEX_BUCKETS: u32 = 2;
/// The buckets of the name index: 29 classes of the first byte and 29 of the second.
pub const NAME_BUCKETS: u32 = 29 * 29;

/// A column id that means "none" where a column allows none.
pub const NONE_ID: u32 = 0xFFFF;
/// The most rows of one kind (types, members, strings, ...): ids are `u16` and `0xFFFF` is none.
pub const MAX_COUNT: u32 = 65_534;
/// The most entries of all flattened surfaces together (the entries are `u32` starts).
pub const MAX_SURFACE_ENTRIES: u32 = 1 << 22;
/// The reader refuses a blob over this size.
pub const MAX_BLOB_BYTES: usize = 64 << 20;
/// The most bytes of a qualified type name. `type_named` folds the key into a buffer of this
/// size, so a longer key names no type: the writer and the validation refuse a longer name.
pub const MAX_TYPE_NAME_BYTES: usize = 128;
/// The most bytes of a member name. `member_name` folds its key into a buffer of this size, so a
/// longer key names no member: the writer and the validation refuse a longer name.
pub const MAX_NAME_BYTES: usize = 64;
/// The longest parent chain, the type itself not counted.
pub const MAX_PARENT_CHAIN: u32 = 32;
/// The most transitive supertypes of one type.
pub const MAX_ANCESTORS: u32 = 64;
/// The most constructors of one type (`TYPE_CTOR_COUNT` is a `u8`).
pub const MAX_CONSTRUCTORS: u32 = 255;
/// The most type parameters of one type, and the largest parameter index of a reference.
pub const MAX_TYPE_PARAMS: u32 = 255;
/// The largest fixed extent (`EXTENT 255`).
pub const MAX_EXTENT: u32 = 255;
/// The number of entries of the `Tails` column: a start and an end for each of three tails.
pub const TAIL_ENTRIES: u32 = 6;

/// The primitive types in the order of their payload.
pub const PRIMITIVES: [PrimitiveTy; 17] = [
    PrimitiveTy::Integer,
    PrimitiveTy::Int64,
    PrimitiveTy::Decimal,
    PrimitiveTy::Character,
    PrimitiveTy::Longchar,
    PrimitiveTy::Logical,
    PrimitiveTy::Date,
    PrimitiveTy::Datetime,
    PrimitiveTy::DatetimeTz,
    PrimitiveTy::Handle,
    PrimitiveTy::Rowid,
    PrimitiveTy::Recid,
    PrimitiveTy::Raw,
    PrimitiveTy::Memptr,
    PrimitiveTy::Clob,
    PrimitiveTy::Blob,
    PrimitiveTy::ComHandle,
];

/// A kind of row. A column holds the count of its group, or a count that depends on it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Group {
    Types,
    Members,
    Ifaces,
    Tparams,
    Ancestors,
    Subtypes,
    EnumValues,
    ParamLists,
    ParamRows,
    TypeRefs,
    Instances,
    GenericArgs,
    Names,
    Strings,
    Surface,
}

pub const GROUP_COUNT: usize = 15;

impl Group {
    pub const ALL: [Group; GROUP_COUNT] = [
        Group::Types,
        Group::Members,
        Group::Ifaces,
        Group::Tparams,
        Group::Ancestors,
        Group::Subtypes,
        Group::EnumValues,
        Group::ParamLists,
        Group::ParamRows,
        Group::TypeRefs,
        Group::Instances,
        Group::GenericArgs,
        Group::Names,
        Group::Strings,
        Group::Surface,
    ];

    pub fn index(self) -> usize {
        self as usize
    }

    /// The most rows of this group.
    pub fn max(self) -> u32 {
        match self {
            Group::Surface => MAX_SURFACE_ENTRIES,
            _ => MAX_COUNT,
        }
    }

    /// The name of the group in a message of the writer.
    pub fn label(self) -> &'static str {
        match self {
            Group::Types => "types",
            Group::Members => "member rows",
            Group::Ifaces => "interface entries",
            Group::Tparams => "type parameter entries",
            Group::Ancestors => "ancestor entries",
            Group::Subtypes => "subtype entries",
            Group::EnumValues => "enum values",
            Group::ParamLists => "parameter lists",
            Group::ParamRows => "parameter rows",
            Group::TypeRefs => "type references",
            Group::Instances => "generic instances",
            Group::GenericArgs => "generic arguments",
            Group::Names => "member names",
            Group::Strings => "strings",
            Group::Surface => "surface entries",
        }
    }
}

/// How the length of a column follows from the counts.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Len {
    /// The column has one entry for each row of the group: it gives the count.
    Defines(Group),
    /// The column has one entry more than the rows of the group (a start column): it gives the count.
    DefinesPlusOne(Group),
    Of(Group),
    OfPlusOne(Group),
    /// A pool of bytes: any length.
    Bytes,
    Fixed(u32),
}

macro_rules! columns {
    ($($name:ident = $width:expr, $len:expr;)*) => {
        /// One column of the blob. The order is the order of the ids.
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        pub enum Column { $($name),* }

        /// Every column, in the order of the ids.
        pub const COLUMNS: &[Column] = &[$(Column::$name),*];

        impl Column {
            /// The bytes of one entry.
            pub fn width(self) -> usize {
                match self { $(Column::$name => $width),* }
            }

            /// How the length follows from the counts.
            pub fn len_rule(self) -> Len {
                match self { $(Column::$name => $len),* }
            }
        }
    };
}

columns! {
    TypeFlags = 2, Len::Defines(Group::Types);
    TypeParent = 2, Len::Of(Group::Types);
    TypeIfaceStart = 2, Len::OfPlusOne(Group::Types);
    Iface = 2, Len::Defines(Group::Ifaces);
    TypeMemberStart = 2, Len::OfPlusOne(Group::Types);
    TypeCtorCount = 1, Len::Of(Group::Types);
    TypeEnumStart = 2, Len::OfPlusOne(Group::Types);
    TypeSurfaceStart = 4, Len::OfPlusOne(Group::Types);
    TypeTparamStart = 2, Len::OfPlusOne(Group::Types);
    Tparam = 2, Len::Defines(Group::Tparams);
    TypeAncestorStart = 2, Len::OfPlusOne(Group::Types);
    Ancestor = 2, Len::Defines(Group::Ancestors);
    TypeSubtypeStart = 2, Len::OfPlusOne(Group::Types);
    Subtype = 2, Len::Defines(Group::Subtypes);
    MemberName = 2, Len::Defines(Group::Members);
    MemberOwner = 2, Len::Of(Group::Members);
    MemberFlags = 2, Len::Of(Group::Members);
    MemberType = 2, Len::Of(Group::Members);
    MemberParams = 2, Len::Of(Group::Members);
    EnumValue = 8, Len::Defines(Group::EnumValues);
    ParamListStart = 2, Len::DefinesPlusOne(Group::ParamLists);
    ParamName = 2, Len::Defines(Group::ParamRows);
    ParamType = 2, Len::Of(Group::ParamRows);
    ParamMode = 1, Len::Of(Group::ParamRows);
    TypeRef = 4, Len::Defines(Group::TypeRefs);
    GenericStart = 2, Len::DefinesPlusOne(Group::Instances);
    GenericBase = 2, Len::Of(Group::Instances);
    GenericArg = 2, Len::Defines(Group::GenericArgs);
    MnameStart = 4, Len::DefinesPlusOne(Group::Names);
    MnamePool = 1, Len::Bytes;
    MnameBucket = 2, Len::Fixed(NAME_BUCKETS + 1);
    StrStart = 4, Len::DefinesPlusOne(Group::Strings);
    StrPool = 1, Len::Bytes;
    SurfaceMember = 2, Len::Defines(Group::Surface);
    Tails = 2, Len::Fixed(TAIL_ENTRIES);
}

pub const COLUMN_COUNT: usize = 35;
const _: () = assert!(COLUMNS.len() == COLUMN_COUNT);

/// The columns that hold each byte of their entries as a plane: the first plane has the low
/// byte of every entry, the next one the byte above it, and so on, so byte `k` of entry `i` of
/// a column of `n` entries is at `k * n + i`. The ids of such a column are small and rise, so
/// the high bytes of the entries run together in a plane and compress to little; with the bytes
/// of an entry together they would not (the blob is compressed in the `oxabl_wasm` module). A
/// read costs one load more for each byte. Only columns that no lookup reads many times are
/// planar. The two start columns of the pools of text are `u32`: their starts rise, so the two
/// high planes are almost all the same byte.
const PLANAR: [Column; 7] = [
    Column::SurfaceMember,
    Column::ParamListStart,
    Column::TypeMemberStart,
    Column::TypeAncestorStart,
    Column::Subtype,
    Column::MnameStart,
    Column::StrStart,
];

impl Column {
    /// Whether the column is stored as planes of bytes (see `PLANAR`).
    pub fn is_planar(self) -> bool {
        PLANAR.contains(&self)
    }

    pub fn index(self) -> usize {
        self as usize
    }

    /// The column of an id in a header entry.
    pub fn from_id(id: u32) -> Option<Column> {
        COLUMNS.get(usize::try_from(id).ok()?).copied()
    }

    /// The id in a header entry.
    pub fn id(self) -> u32 {
        u32::try_from(self.index()).unwrap_or(u32::MAX)
    }
}

/// The bits of `TypeFlags`.
pub mod type_flags {
    pub const KIND_MASK: u32 = 0b11;
    pub const ABSTRACT: u32 = 1 << 2;
    pub const FINAL: u32 = 1 << 3;
    pub const FLAGS_ENUM: u32 = 1 << 4;
    pub const GENERIC: u32 = 1 << 5;
    pub const DOCUMENTED: u32 = 1 << 6;
    pub const REFLECTED: u32 = 1 << 7;
    pub const CAN_NEW: u32 = 1 << 8;
    pub const COMPLETE: u32 = 1 << 9;
    pub const PAGE_SHIFT: u32 = 10;
    pub const PAGE_MASK: u32 = 0b111;
    /// A direct supertype is a .NET type, or another one that the table does not hold.
    pub const OUTSIDE_SUPERTYPE: u32 = 1 << 13;
    /// The bits that no field uses: they must be zero.
    pub const UNUSED: u32 = !((1 << 14) - 1);
}

/// The bits of `MemberFlags`.
pub mod member_flags {
    pub const KIND_MASK: u32 = 0b111;
    pub const PROTECTED: u32 = 1 << 3;
    pub const STATIC: u32 = 1 << 4;
    pub const ABSTRACT: u32 = 1 << 5;
    pub const FINAL: u32 = 1 << 6;
    pub const OVERRIDE: u32 = 1 << 7;
    pub const DOCS_ONLY: u32 = 1 << 8;
    pub const IMPLICIT: u32 = 1 << 9;
    pub const GETTER_SHIFT: u32 = 10;
    pub const SETTER_SHIFT: u32 = 12;
    pub const ACCESS_MASK: u32 = 0b11;
    pub const UNUSED: u32 = !((1 << 14) - 1);
}

/// The bits of `ParamMode`.
pub mod param_mode {
    pub const DIRECTION_MASK: u32 = 0b11;
    pub const APPEND: u32 = 1 << 2;
    pub const BIND: u32 = 1 << 3;
    pub const BY_REFERENCE: u32 = 1 << 4;
    pub const UNUSED: u32 = !((1 << 5) - 1);
}

/// The kind of a type reference, bits 0 to 3.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RefKind {
    Void,
    Primitive,
    Class,
    TypeParam,
    GenericInstance,
    External,
    Shape,
    Any,
    SelfType,
    Unknown,
}

impl RefKind {
    pub const ALL: [RefKind; 10] = [
        RefKind::Void,
        RefKind::Primitive,
        RefKind::Class,
        RefKind::TypeParam,
        RefKind::GenericInstance,
        RefKind::External,
        RefKind::Shape,
        RefKind::Any,
        RefKind::SelfType,
        RefKind::Unknown,
    ];

    pub fn bits(self) -> u32 {
        self as u32
    }

    pub fn from_bits(bits: u32) -> Option<RefKind> {
        Self::ALL.get(usize::try_from(bits).ok()?).copied()
    }

    /// Whether the kind may carry an extent.
    pub fn has_extent(self) -> bool {
        matches!(
            self,
            RefKind::Primitive
                | RefKind::Class
                | RefKind::TypeParam
                | RefKind::GenericInstance
                | RefKind::External
        )
    }
}

const REF_EXTENT_SHIFT: u32 = 4;
const REF_FIXED_SHIFT: u32 = 6;
const REF_PAYLOAD_SHIFT: u32 = 14;
const EXTENT_SCALAR: u32 = 0;
const EXTENT_INDETERMINATE: u32 = 1;
const EXTENT_FIXED: u32 = 2;

/// Pack a type reference: bits 0 to 3 the kind, bits 4 and 5 the extent, bits 6 to 13 a fixed
/// extent, bits 14 to 29 the payload, bits 30 and 31 zero. `None` when a part does not fit: a
/// payload over 16 bits, a fixed extent of 0 or over 255, or an extent on a kind with none.
pub fn pack_ref(kind: RefKind, extent: Extent, payload: u32) -> Option<u32> {
    if payload > 0xFFFF {
        return None;
    }
    let (extent_bits, fixed) = match extent {
        Extent::Scalar => (EXTENT_SCALAR, 0),
        Extent::Indeterminate => (EXTENT_INDETERMINATE, 0),
        Extent::Fixed(0) => return None,
        Extent::Fixed(n) => (EXTENT_FIXED, u32::from(n)),
    };
    if extent_bits != EXTENT_SCALAR && !kind.has_extent() {
        return None;
    }
    Some(
        kind.bits()
            | (extent_bits << REF_EXTENT_SHIFT)
            | (fixed << REF_FIXED_SHIFT)
            | (payload << REF_PAYLOAD_SHIFT),
    )
}

/// The parts of a packed type reference. `None` for a kind that is not known, for bits 30 and
/// 31 that are not zero, for an extent that is not valid, and for a fixed extent without the
/// fixed kind of extent, or the fixed kind with the value 0.
pub fn unpack_ref(raw: u32) -> Option<(RefKind, Extent, u32)> {
    if raw >> 30 != 0 {
        return None;
    }
    let kind = RefKind::from_bits(raw & 0xF)?;
    let fixed = (raw >> REF_FIXED_SHIFT) & 0xFF;
    let extent = match (raw >> REF_EXTENT_SHIFT) & 0b11 {
        EXTENT_SCALAR if fixed == 0 => Extent::Scalar,
        EXTENT_INDETERMINATE if fixed == 0 => Extent::Indeterminate,
        EXTENT_FIXED if fixed != 0 => Extent::Fixed(u8::try_from(fixed).ok()?),
        _ => return None,
    };
    if extent != Extent::Scalar && !kind.has_extent() {
        return None;
    }
    Some((kind, extent, raw >> REF_PAYLOAD_SHIFT))
}
