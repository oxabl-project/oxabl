//! The bytes of the blob: the columns, then the header that names them.

use oxabl_semantic::ClassKind;
use oxabl_semantic::builtin::format::{
    COLUMN_COUNT, COLUMNS, Column, ENTRY_BYTES, FORMAT_VERSION, Group, HEADER_BYTES, MAGIC,
    NAME_BUCKETS, NAME_INDEX_BUCKETS, NONE_ID, TAIL_ENTRIES, type_flags,
};
use oxabl_semantic::builtin::name_bucket;

use super::graph::Graph;
use super::index::{Names, TypeIndex};
use super::intern::Pools;
use super::model::CatalogModel;
use super::rows::Rows;
use super::surface::Surfaces;
use super::{WriteError, too_many};

/// What `emit` reads: everything that the earlier steps made.
pub(super) struct Parts<'m> {
    pub model: &'m CatalogModel,
    pub types: &'m TypeIndex,
    pub names: &'m Names,
    pub pools: &'m Pools,
    pub rows: &'m Rows,
    pub graph: &'m Graph,
    pub surfaces: &'m Surfaces,
    /// The string id of the name of each type and of each type parameter.
    pub type_strings: &'m [(u32, Vec<u32>)],
    /// The first and the end row of each tail: the object tail, the enum tail, the flags tail.
    pub tails: [(u32, u32); 3],
}

/// The bytes of each column.
struct Columns {
    data: Vec<Vec<u8>>,
}

impl Columns {
    fn new() -> Self {
        Self {
            data: vec![Vec::new(); COLUMN_COUNT],
        }
    }

    fn put16(&mut self, column: Column, value: u32) -> Result<(), WriteError> {
        let value = u16::try_from(value).map_err(|_| overflow(column))?;
        self.data[column.index()].extend_from_slice(&value.to_le_bytes());
        Ok(())
    }

    fn put8(&mut self, column: Column, value: u32) -> Result<(), WriteError> {
        let value = u8::try_from(value).map_err(|_| overflow(column))?;
        self.data[column.index()].push(value);
        Ok(())
    }

    fn put32(&mut self, column: Column, value: u32) {
        self.data[column.index()].extend_from_slice(&value.to_le_bytes());
    }

    fn put_i64(&mut self, column: Column, value: i64) {
        self.data[column.index()].extend_from_slice(&value.to_le_bytes());
    }

    fn put_bytes(&mut self, column: Column, bytes: &[u8]) {
        self.data[column.index()].extend_from_slice(bytes);
    }
}

fn overflow(column: Column) -> WriteError {
    WriteError::Invalid(format!("a value does not fit in the column {column:?}"))
}

fn count_u32(count: usize) -> Result<u32, WriteError> {
    u32::try_from(count).map_err(|_| WriteError::Invalid("a column is over 2^32 entries".into()))
}

/// Refuse more rows of a kind than the bound allows.
pub(super) fn check_bounds(parts: &Parts<'_>) -> Result<(), WriteError> {
    let counts = [
        (Group::Types, parts.types.len()),
        (Group::Members, parts.rows.rows.len()),
        (Group::Ifaces, parts.graph.ifaces.iter().map(Vec::len).sum()),
        (
            Group::Tparams,
            parts
                .type_strings
                .iter()
                .map(|(_, params)| params.len())
                .sum(),
        ),
        (
            Group::Ancestors,
            parts.graph.ancestors.iter().map(Vec::len).sum(),
        ),
        (
            Group::Subtypes,
            parts.graph.subtypes.iter().map(Vec::len).sum(),
        ),
        (Group::EnumValues, parts.rows.enum_values.len()),
        (Group::ParamLists, parts.pools.lists.len()),
        (
            Group::ParamRows,
            parts.pools.lists.iter().map(Vec::len).sum(),
        ),
        (Group::TypeRefs, parts.pools.refs.len()),
        (Group::Instances, parts.pools.instances.len()),
        (
            Group::GenericArgs,
            parts
                .pools
                .instances
                .iter()
                .map(|(_, args)| args.len())
                .sum(),
        ),
        (Group::Names, parts.names.texts.len()),
        (Group::Strings, parts.pools.strings.len()),
        (Group::Surface, parts.surfaces.total),
    ];
    for (group, count) in counts {
        if count > group.max() as usize {
            return Err(too_many(group, count));
        }
    }
    Ok(())
}

/// The whole blob. The bounds are checked.
pub(super) fn emit(parts: &Parts<'_>) -> Result<Vec<u8>, WriteError> {
    check_bounds(parts)?;
    let mut columns = Columns::new();
    type_columns(parts, &mut columns)?;
    member_columns(parts, &mut columns)?;
    pool_columns(parts, &mut columns)?;
    surface_columns(parts, &mut columns)?;
    for (start, end) in parts.tails {
        columns.put16(Column::Tails, start)?;
        columns.put16(Column::Tails, end)?;
    }
    assert_eq!(
        columns.data[Column::Tails.index()].len(),
        TAIL_ENTRIES as usize * 2
    );
    assemble(parts.model, &columns)
}

fn assemble(model: &CatalogModel, columns: &Columns) -> Result<Vec<u8>, WriteError> {
    let mut out = Vec::new();
    out.extend_from_slice(&MAGIC);
    out.extend_from_slice(&FORMAT_VERSION.to_le_bytes());
    out.extend_from_slice(&model.version.0.to_le_bytes());
    out.extend_from_slice(&model.version.1.to_le_bytes());
    out.extend_from_slice(&model.source.bits().to_le_bytes());
    out.extend_from_slice(&NAME_INDEX_BUCKETS.to_le_bytes());
    out.extend_from_slice(&count_u32(COLUMN_COUNT)?.to_le_bytes());
    let mut offset = HEADER_BYTES + COLUMN_COUNT * ENTRY_BYTES;
    for column in COLUMNS {
        let len = columns.data[column.index()].len();
        out.extend_from_slice(&column.id().to_le_bytes());
        out.extend_from_slice(&count_u32(offset)?.to_le_bytes());
        out.extend_from_slice(&count_u32(len)?.to_le_bytes());
        offset += len.next_multiple_of(4);
    }
    for column in COLUMNS {
        let data = &columns.data[column.index()];
        if column.is_planar() {
            out.extend_from_slice(&planes(data, column.width()));
        } else {
            out.extend_from_slice(data);
        }
        out.resize(out.len() + (data.len().next_multiple_of(4) - data.len()), 0);
    }
    Ok(out)
}

/// The bytes of a column of entries of `width` bytes as planes: byte `k` of every entry, for each
/// `k` in turn. The entries were written one after the other.
fn planes(data: &[u8], width: usize) -> Vec<u8> {
    assert_eq!(data.len() % width, 0);
    (0..width)
        .flat_map(|byte| data.iter().skip(byte).step_by(width).copied())
        .collect()
}

fn csr(
    columns: &mut Columns,
    column: Column,
    total: &mut u32,
    step: usize,
) -> Result<(), WriteError> {
    *total += count_u32(step)?;
    match column.width() {
        4 => columns.put32(column, *total),
        _ => columns.put16(column, *total)?,
    }
    Ok(())
}

/// The type columns. A start column starts at 0 with the first entry written here, so each
/// writes its 0 before the loop and the end of each type in it.
fn type_columns(parts: &Parts<'_>, columns: &mut Columns) -> Result<(), WriteError> {
    let starts = [
        Column::TypeIfaceStart,
        Column::TypeMemberStart,
        Column::TypeEnumStart,
        Column::TypeSurfaceStart,
        Column::TypeTparamStart,
        Column::TypeAncestorStart,
        Column::TypeSubtypeStart,
    ];
    let mut totals = [0u32; 7];
    for column in starts {
        if column.width() == 4 {
            columns.put32(column, 0);
        } else {
            columns.put16(column, 0)?;
        }
    }
    for (id, &position) in parts.types.order.iter().enumerate() {
        let ty = &parts.model.types[position];
        let (name, tparams) = &parts.type_strings[id];
        let rows = &parts.rows.per_type[id];
        assert_eq!(*name as usize, id, "the string of a type is its name");
        columns.put16(Column::TypeFlags, flags_of(parts, id)?)?;
        columns.put16(
            Column::TypeParent,
            parts.graph.parent[id].unwrap_or(NONE_ID),
        )?;
        columns.put8(Column::TypeCtorCount, rows.constructors)?;
        for &iface in &parts.graph.ifaces[id] {
            columns.put16(Column::Iface, iface)?;
        }
        for &param in tparams {
            columns.put16(Column::Tparam, param)?;
        }
        for &ancestor in &parts.graph.ancestors[id] {
            columns.put16(Column::Ancestor, ancestor)?;
        }
        for &subtype in &parts.graph.subtypes[id] {
            columns.put16(Column::Subtype, subtype)?;
        }
        let steps = [
            parts.graph.ifaces[id].len(),
            (rows.end - rows.start) as usize,
            rows.enum_values as usize,
            parts.surfaces.entries[id].len(),
            ty.type_params.len(),
            parts.graph.ancestors[id].len(),
            parts.graph.subtypes[id].len(),
        ];
        for ((column, total), step) in starts.iter().zip(totals.iter_mut()).zip(steps) {
            csr(columns, *column, total, step)?;
        }
    }
    Ok(())
}

fn flags_of(parts: &Parts<'_>, id: usize) -> Result<u32, WriteError> {
    let ty = &parts.model.types[parts.types.order[id]];
    let rows = &parts.rows.per_type[id];
    let public_constructor = (rows.start..rows.start + rows.constructors)
        .any(|row| !parts.rows.rows[row as usize].is_protected);
    let can_new = ty.kind == ClassKind::Class && !ty.is_abstract && public_constructor;
    let mut bits = match ty.kind {
        ClassKind::Class => 0,
        ClassKind::Interface => 1,
        ClassKind::Enum => 2,
    };
    for (set, bit) in [
        (ty.is_abstract, type_flags::ABSTRACT),
        (ty.is_final, type_flags::FINAL),
        (ty.is_flags_enum, type_flags::FLAGS_ENUM),
        (!ty.type_params.is_empty(), type_flags::GENERIC),
        (ty.is_documented, type_flags::DOCUMENTED),
        (ty.is_reflected, type_flags::REFLECTED),
        (can_new, type_flags::CAN_NEW),
        (is_complete(parts, id), type_flags::COMPLETE),
        (ty.external_supertype, type_flags::OUTSIDE_SUPERTYPE),
    ] {
        if set {
            bits |= bit;
        }
    }
    Ok(bits | (ty.page_form.bits() << type_flags::PAGE_SHIFT))
}

/// A type is complete when it was reflected, no type of its closure lost a member or has a
/// supertype outside the table, no supertype is generic, and its surface has no row that only
/// the documentation lists.
fn is_complete(parts: &Parts<'_>, id: usize) -> bool {
    let model_type = |at: usize| &parts.model.types[parts.types.order[at]];
    let ty = model_type(id);
    let open = |at: usize| model_type(at).unwritten_members || model_type(at).external_supertype;
    let closure_open = open(id) || parts.graph.ancestors[id].iter().any(|&a| open(a as usize));
    let generic_supertype = parts.graph.ancestors[id]
        .iter()
        .any(|&a| !model_type(a as usize).type_params.is_empty());
    let docs_only = parts.surfaces.entries[id]
        .iter()
        .any(|&(_, row)| parts.rows.rows[row as usize].is_docs_only);
    ty.is_reflected && !closure_open && !generic_supertype && !docs_only
}

fn member_columns(parts: &Parts<'_>, columns: &mut Columns) -> Result<(), WriteError> {
    for row in &parts.rows.rows {
        columns.put16(Column::MemberName, row.name)?;
        columns.put16(Column::MemberOwner, row.owner)?;
        columns.put16(Column::MemberFlags, row.flags)?;
        columns.put16(Column::MemberType, row.ty)?;
        columns.put16(Column::MemberParams, row.list)?;
    }
    for &value in &parts.rows.enum_values {
        columns.put_i64(Column::EnumValue, value);
    }
    Ok(())
}

fn pool_columns(parts: &Parts<'_>, columns: &mut Columns) -> Result<(), WriteError> {
    let mut total = 0;
    columns.put16(Column::ParamListStart, 0)?;
    for list in &parts.pools.lists {
        for param in list {
            columns.put16(Column::ParamName, param.name)?;
            columns.put16(Column::ParamType, param.ty)?;
            columns.put8(Column::ParamMode, param.mode)?;
        }
        csr(columns, Column::ParamListStart, &mut total, list.len())?;
    }
    for &reference in &parts.pools.refs {
        columns.put32(Column::TypeRef, reference);
    }
    let mut total = 0;
    columns.put16(Column::GenericStart, 0)?;
    for (base, args) in &parts.pools.instances {
        columns.put16(Column::GenericBase, *base)?;
        for &arg in args {
            columns.put16(Column::GenericArg, arg)?;
        }
        csr(columns, Column::GenericStart, &mut total, args.len())?;
    }
    text_pool(
        columns,
        Column::MnameStart,
        Column::MnamePool,
        &parts.names.texts,
    )?;
    text_pool(
        columns,
        Column::StrStart,
        Column::StrPool,
        &parts.pools.strings,
    )?;
    name_buckets(parts, columns)
}

fn text_pool(
    columns: &mut Columns,
    starts: Column,
    pool: Column,
    texts: &[String],
) -> Result<(), WriteError> {
    let mut end = 0;
    columns.put32(starts, 0);
    for text in texts {
        columns.put_bytes(pool, text.as_bytes());
        end += count_u32(text.len())?;
        columns.put32(starts, end);
    }
    Ok(())
}

/// The first name of each bucket and, last, the count of names: the names are sorted, so the
/// names of a bucket are a run.
fn name_buckets(parts: &Parts<'_>, columns: &mut Columns) -> Result<(), WriteError> {
    let names = &parts.names.texts;
    let mut next = 0;
    for bucket in 0..=NAME_BUCKETS {
        while next < names.len() && name_bucket(names[next].as_bytes()) < bucket {
            next += 1;
        }
        columns.put16(Column::MnameBucket, count_u32(next)?)?;
    }
    Ok(())
}

fn surface_columns(parts: &Parts<'_>, columns: &mut Columns) -> Result<(), WriteError> {
    for surface in &parts.surfaces.entries {
        for &(_, row) in surface {
            columns.put16(Column::SurfaceMember, row)?;
        }
    }
    Ok(())
}
