//! The columns of the metadata tables and the coded indexes (ECMA-335 II.22
//! and II.24.2.6).
//!
//! A row has no length field, so the reader must know the width of every
//! column of every table that is present to find where the next table starts.
//! The columns below are that knowledge, and nothing else in the crate repeats
//! it.

/// The number of table ids this reader knows: 0x00 to 0x2C.
pub(crate) const TABLE_COUNT: usize = 0x2D;
/// The most columns of any table (`Assembly` and `AssemblyRef` have nine).
pub(crate) const MAX_COLUMNS: usize = 9;

pub(crate) const MODULE: u8 = 0x00;
pub(crate) const TYPE_REF: u8 = 0x01;
pub(crate) const TYPE_DEF: u8 = 0x02;
pub(crate) const FIELD: u8 = 0x04;
pub(crate) const METHOD_DEF: u8 = 0x06;
pub(crate) const PARAM: u8 = 0x08;
pub(crate) const INTERFACE_IMPL: u8 = 0x09;
pub(crate) const EVENT_MAP: u8 = 0x12;
pub(crate) const EVENT: u8 = 0x14;
pub(crate) const PROPERTY_MAP: u8 = 0x15;
pub(crate) const PROPERTY: u8 = 0x17;
pub(crate) const METHOD_SEMANTICS: u8 = 0x18;
pub(crate) const ASSEMBLY: u8 = 0x20;
pub(crate) const ASSEMBLY_REF: u8 = 0x23;
pub(crate) const NESTED_CLASS: u8 = 0x29;
pub(crate) const GENERIC_PARAM: u8 = 0x2A;

/// A coded index: a column that names a row of one of several tables. The low
/// bits of the value select the table, and the rest is the row.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Coded {
    TypeDefOrRef,
    HasConstant,
    HasCustomAttribute,
    HasFieldMarshal,
    HasDeclSecurity,
    MemberRefParent,
    HasSemantics,
    MethodDefOrRef,
    MemberForwarded,
    Implementation,
    CustomAttributeType,
    ResolutionScope,
    TypeOrMethodDef,
}

impl Coded {
    /// The number of low bits that hold the table tag.
    pub(crate) fn tag_bits(self) -> u32 {
        match self {
            Self::HasFieldMarshal
            | Self::HasSemantics
            | Self::MethodDefOrRef
            | Self::MemberForwarded
            | Self::TypeOrMethodDef => 1,
            Self::TypeDefOrRef
            | Self::HasConstant
            | Self::HasDeclSecurity
            | Self::Implementation
            | Self::ResolutionScope => 2,
            Self::MemberRefParent | Self::CustomAttributeType => 3,
            Self::HasCustomAttribute => 5,
        }
    }

    /// The tables the tag values select, in tag order. `0xFF` is an unused tag.
    pub(crate) fn tables(self) -> &'static [u8] {
        match self {
            Self::TypeDefOrRef => &[TYPE_DEF, TYPE_REF, 0x1B],
            Self::HasConstant => &[FIELD, PARAM, PROPERTY],
            Self::HasCustomAttribute => &[
                METHOD_DEF,
                FIELD,
                TYPE_REF,
                TYPE_DEF,
                PARAM,
                INTERFACE_IMPL,
                0x0A,
                MODULE,
                0x0E,
                PROPERTY,
                EVENT,
                0x11,
                0x1A,
                0x1B,
                ASSEMBLY,
                0x23,
                0x26,
                0x27,
                0x28,
                GENERIC_PARAM,
                0x2C,
                0x2B,
            ],
            Self::HasFieldMarshal => &[FIELD, PARAM],
            Self::HasDeclSecurity => &[TYPE_DEF, METHOD_DEF, ASSEMBLY],
            Self::MemberRefParent => &[TYPE_DEF, TYPE_REF, 0x1A, METHOD_DEF, 0x1B],
            Self::HasSemantics => &[EVENT, PROPERTY],
            Self::MethodDefOrRef => &[METHOD_DEF, 0x0A],
            Self::MemberForwarded => &[FIELD, METHOD_DEF],
            Self::Implementation => &[0x26, 0x23, 0x27],
            Self::CustomAttributeType => &[0xFF, 0xFF, METHOD_DEF, 0x0A, 0xFF],
            Self::ResolutionScope => &[MODULE, 0x1A, 0x23, TYPE_REF],
            Self::TypeOrMethodDef => &[TYPE_DEF, METHOD_DEF],
        }
    }
}

/// One column of a table.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Column {
    /// A fixed width of 1, 2 or 4 bytes.
    Fixed(u8),
    /// An index into the `#Strings` heap.
    Str,
    /// An index into the `#GUID` heap.
    Guid,
    /// An index into the `#Blob` heap.
    Blob,
    /// An index into one table.
    Index(u8),
    /// A coded index.
    Coded(Coded),
}

const U1: Column = Column::Fixed(1);
const U2: Column = Column::Fixed(2);
const U4: Column = Column::Fixed(4);
const STR: Column = Column::Str;
const GUID: Column = Column::Guid;
const BLOB: Column = Column::Blob;

const fn index(table: u8) -> Column {
    Column::Index(table)
}

const fn coded(kind: Coded) -> Column {
    Column::Coded(kind)
}

const TYPE_DEF_OR_REF: Column = coded(Coded::TypeDefOrRef);
const METHOD_DEF_OR_REF: Column = coded(Coded::MethodDefOrRef);

/// The columns of each table, by table id.
const COLUMNS: [&[Column]; TABLE_COUNT] = [
    /* 0x00 Module */ &[U2, STR, GUID, GUID, GUID],
    /* 0x01 TypeRef */ &[coded(Coded::ResolutionScope), STR, STR],
    /* 0x02 TypeDef */
    &[
        U4,
        STR,
        STR,
        TYPE_DEF_OR_REF,
        index(FIELD),
        index(METHOD_DEF),
    ],
    /* 0x03 FieldPtr */ &[index(FIELD)],
    /* 0x04 Field */ &[U2, STR, BLOB],
    /* 0x05 MethodPtr */ &[index(METHOD_DEF)],
    /* 0x06 MethodDef */ &[U4, U2, U2, STR, BLOB, index(PARAM)],
    /* 0x07 ParamPtr */ &[index(PARAM)],
    /* 0x08 Param */ &[U2, U2, STR],
    /* 0x09 InterfaceImpl */ &[index(TYPE_DEF), TYPE_DEF_OR_REF],
    /* 0x0A MemberRef */ &[coded(Coded::MemberRefParent), STR, BLOB],
    /* 0x0B Constant */ &[U1, U1, coded(Coded::HasConstant), BLOB],
    /* 0x0C CustomAttribute */
    &[
        coded(Coded::HasCustomAttribute),
        coded(Coded::CustomAttributeType),
        BLOB,
    ],
    /* 0x0D FieldMarshal */ &[coded(Coded::HasFieldMarshal), BLOB],
    /* 0x0E DeclSecurity */ &[U2, coded(Coded::HasDeclSecurity), BLOB],
    /* 0x0F ClassLayout */ &[U2, U4, index(TYPE_DEF)],
    /* 0x10 FieldLayout */ &[U4, index(FIELD)],
    /* 0x11 StandAloneSig */ &[BLOB],
    /* 0x12 EventMap */ &[index(TYPE_DEF), index(EVENT)],
    /* 0x13 EventPtr */ &[index(EVENT)],
    /* 0x14 Event */ &[U2, STR, TYPE_DEF_OR_REF],
    /* 0x15 PropertyMap */ &[index(TYPE_DEF), index(PROPERTY)],
    /* 0x16 PropertyPtr */ &[index(PROPERTY)],
    /* 0x17 Property */ &[U2, STR, BLOB],
    /* 0x18 MethodSemantics */ &[U2, index(METHOD_DEF), coded(Coded::HasSemantics)],
    /* 0x19 MethodImpl */ &[index(TYPE_DEF), METHOD_DEF_OR_REF, METHOD_DEF_OR_REF],
    /* 0x1A ModuleRef */ &[STR],
    /* 0x1B TypeSpec */ &[BLOB],
    /* 0x1C ImplMap */ &[U2, coded(Coded::MemberForwarded), STR, index(0x1A)],
    /* 0x1D FieldRVA */ &[U4, index(FIELD)],
    /* 0x1E EncLog */ &[U4, U4],
    /* 0x1F EncMap */ &[U4],
    /* 0x20 Assembly */ &[U4, U2, U2, U2, U2, U4, BLOB, STR, STR],
    /* 0x21 AssemblyProcessor */ &[U4],
    /* 0x22 AssemblyOS */ &[U4, U4, U4],
    /* 0x23 AssemblyRef */ &[U2, U2, U2, U2, U4, BLOB, STR, STR, BLOB],
    /* 0x24 AssemblyRefProcessor */ &[U4, index(0x23)],
    /* 0x25 AssemblyRefOS */ &[U4, U4, U4, index(0x23)],
    /* 0x26 File */ &[U4, STR, BLOB],
    /* 0x27 ExportedType */ &[U4, U4, STR, STR, coded(Coded::Implementation)],
    /* 0x28 ManifestResource */ &[U4, U4, STR, coded(Coded::Implementation)],
    /* 0x29 NestedClass */ &[index(TYPE_DEF), index(TYPE_DEF)],
    /* 0x2A GenericParam */ &[U2, U2, coded(Coded::TypeOrMethodDef), STR],
    /* 0x2B MethodSpec */ &[METHOD_DEF_OR_REF, BLOB],
    /* 0x2C GenericParamConstraint */ &[index(GENERIC_PARAM), TYPE_DEF_OR_REF],
];

/// The columns of table `id`, or `None` for an id this reader does not know.
pub(crate) fn columns(id: u8) -> Option<&'static [Column]> {
    COLUMNS.get(usize::from(id)).copied()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_known_table_has_columns_within_the_bound() {
        for id in 0..TABLE_COUNT {
            let id = u8::try_from(id).unwrap();
            let columns = columns(id).unwrap_or_else(|| panic!("table {id:#x} has no columns"));
            assert!(
                !columns.is_empty() && columns.len() <= MAX_COLUMNS,
                "{id:#x}"
            );
        }
        assert!(columns(u8::try_from(TABLE_COUNT).unwrap()).is_none());
    }

    #[test]
    fn coded_indexes_have_enough_tag_bits_for_their_tables() {
        let all = [
            Coded::TypeDefOrRef,
            Coded::HasConstant,
            Coded::HasCustomAttribute,
            Coded::HasFieldMarshal,
            Coded::HasDeclSecurity,
            Coded::MemberRefParent,
            Coded::HasSemantics,
            Coded::MethodDefOrRef,
            Coded::MemberForwarded,
            Coded::Implementation,
            Coded::CustomAttributeType,
            Coded::ResolutionScope,
            Coded::TypeOrMethodDef,
        ];
        for coded in all {
            let tables = coded.tables();
            assert!(tables.len() <= 1 << coded.tag_bits(), "{coded:?}");
            // The smallest tag width that holds the number of tables, as the
            // specification gives it.
            assert!(
                tables.len() > 1 << (coded.tag_bits() - 1) || coded.tag_bits() == 1,
                "{coded:?} has more tag bits than it needs"
            );
        }
    }
}
