//! The writer of the built-in catalog blob (`docs/design/builtin-data-layout.md`). It turns a
//! [`CatalogModel`] into the bytes that `oxabl_semantic::builtin::Catalog` reads. The format, the
//! reader and the validation are in `oxabl_semantic`; every blob that a test writes is read back
//! through `Catalog::decode`, and so is every blob that this function returns.
//!
//! The writer refuses a model that the format cannot hold: more rows of a kind than a `u16` id
//! holds, an extent over 255, an unknown type name, a cycle of supertypes. The same model gives
//! the same bytes, whatever the order of its types.

mod emit;
mod graph;
mod index;
mod intern;
mod model;
mod rows;
mod surface;

use std::fmt;

use oxabl_semantic::builtin::Catalog;
use oxabl_semantic::builtin::format::{
    Group, MAX_ANCESTORS, MAX_NAME_BYTES, MAX_TYPE_NAME_BYTES, MAX_TYPE_PARAMS,
};

pub use model::{CatalogModel, ExtentModel, MemberModel, ParamModel, TypeModel, TypeRefModel};

use emit::Parts;
use graph::Graph;
use index::{Names, TypeIndex};
use intern::Pools;
use rows::Rows;
use surface::Surfaces;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WriteError {
    /// More rows of a kind than the format holds (`what` names the kind).
    TooMany {
        what: &'static str,
        count: usize,
        max: u32,
    },
    /// A fixed extent that is 0 or over 255.
    ExtentOutOfRange {
        context: String,
        extent: u32,
    },
    UnknownType {
        name: String,
        context: String,
    },
    DuplicateType(String),
    /// A model that the format cannot hold, for another reason.
    Invalid(String),
    /// The bytes did not pass `Catalog::decode`: a defect of the writer.
    SelfCheck,
}

impl fmt::Display for WriteError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            WriteError::TooMany { what, count, max } => {
                write!(out, "{count} {what}: the format holds at most {max}")
            }
            WriteError::ExtentOutOfRange { context, extent } => {
                write!(
                    out,
                    "{context}: the extent {extent} is not between 1 and 255"
                )
            }
            WriteError::UnknownType { name, context } => {
                write!(out, "{context}: the type `{name}` is not in the catalog")
            }
            WriteError::DuplicateType(name) => {
                write!(out, "the type `{name}` is in the catalog twice")
            }
            WriteError::Invalid(why) => out.write_str(why),
            WriteError::SelfCheck => out.write_str("the writer made a blob that does not decode"),
        }
    }
}

impl std::error::Error for WriteError {}

pub(crate) fn too_many(group: Group, count: usize) -> WriteError {
    WriteError::TooMany {
        what: group.label(),
        count,
        max: group.max(),
    }
}

/// The text in the order of the types and of the names: the bytes of the ASCII-folded text.
pub(crate) fn fold(text: &str) -> String {
    text.to_ascii_lowercase()
}

/// The per-type bounds that the writer checks. The format fixes them (`MAX_ANCESTORS`,
/// `MAX_TYPE_PARAMS`, `MAX_TYPE_NAME_BYTES` and `MAX_NAME_BYTES`), and `Limits::default` is those values. Only a test raises them, with
/// [`write_with`] or [`write_unchecked`], to make a blob that the reader must refuse.
#[doc(hidden)]
#[derive(Debug, Clone, Copy)]
pub struct Limits {
    pub ancestors: u32,
    pub type_params: u32,
    pub type_name_bytes: usize,
    pub name_bytes: usize,
}

impl Default for Limits {
    fn default() -> Self {
        Self {
            ancestors: MAX_ANCESTORS,
            type_params: MAX_TYPE_PARAMS,
            type_name_bytes: MAX_TYPE_NAME_BYTES,
            name_bytes: MAX_NAME_BYTES,
        }
    }
}

/// The blob of a model.
pub fn write(model: &CatalogModel) -> Result<Vec<u8>, WriteError> {
    write_with(model, Limits::default())
}

/// The blob of a model, with other per-type bounds. It still decodes its own bytes.
#[doc(hidden)]
pub fn write_with(model: &CatalogModel, limits: Limits) -> Result<Vec<u8>, WriteError> {
    let bytes = write_unchecked(model, limits)?;
    // The postcondition: a blob that the writer returns is a blob that the reader accepts.
    Catalog::decode(&bytes).ok_or(WriteError::SelfCheck)?;
    Ok(bytes)
}

/// The bytes of a model with no check by the reader, for a test of the reader.
#[doc(hidden)]
pub fn write_unchecked(model: &CatalogModel, limits: Limits) -> Result<Vec<u8>, WriteError> {
    let types = TypeIndex::build(model, limits)?;
    let names = Names::build(model, &types, limits)?;
    let mut pools = Pools::default();
    let type_strings = type_strings(model, &types, &mut pools)?;
    let rows = Rows::build(model, &types, &names, &mut pools)?;
    let graph = Graph::build(model, &types, limits)?;
    let shared = tail_owner(&model.object_tail, &types, "the object tail")?;
    let surfaces = Surfaces::build(&graph, &rows, &pools, shared)?;
    let tails = [
        tail_rows(&rows, shared, TailPart::Own),
        tail_rows(
            &rows,
            tail_owner(&model.enum_tail, &types, "the enum tail")?,
            TailPart::Implicit,
        ),
        tail_rows(
            &rows,
            tail_owner(&model.flags_enum_tail, &types, "the flags enum tail")?,
            TailPart::Implicit,
        ),
    ];
    let parts = Parts {
        model,
        types: &types,
        names: &names,
        pools: &pools,
        rows: &rows,
        graph: &graph,
        surfaces: &surfaces,
        type_strings: &type_strings,
        tails,
    };
    emit::emit(&parts)
}

/// The string ids of the name of each type and of its type parameters. The name of the type with
/// the id `n` is the string `n`.
fn type_strings(
    model: &CatalogModel,
    types: &TypeIndex,
    pools: &mut Pools,
) -> Result<Vec<(u32, Vec<u32>)>, WriteError> {
    // The names of the types are the first strings, in the order of the types, so that the string
    // with the id of a type is its name and no column holds it.
    let mut names = Vec::with_capacity(types.len());
    for &position in &types.order {
        names.push(pools.string(&model.types[position].name)?);
    }
    let mut out = Vec::with_capacity(types.len());
    for (&position, name) in types.order.iter().zip(names) {
        let ty = &model.types[position];
        let mut params = Vec::with_capacity(ty.type_params.len());
        for param in &ty.type_params {
            params.push(pools.string(param)?);
        }
        out.push((name, params));
    }
    Ok(out)
}

fn tail_owner(
    name: &Option<String>,
    types: &TypeIndex,
    context: &str,
) -> Result<Option<u32>, WriteError> {
    name.as_deref()
        .map(|name| types.id(name, context))
        .transpose()
}

#[derive(Clone, Copy)]
enum TailPart {
    /// The rows that are not constructors, enum values or implicit rows.
    Own,
    Implicit,
}

/// The rows of a tail as a start and an end, or an empty range when there is no tail.
fn tail_rows(rows: &Rows, owner: Option<u32>, part: TailPart) -> (u32, u32) {
    let Some(owner) = owner else { return (0, 0) };
    let at = &rows.per_type[owner as usize];
    match part {
        TailPart::Own => (
            at.start + at.constructors + at.enum_values,
            at.implicit_start,
        ),
        TailPart::Implicit => (at.implicit_start, at.end),
    }
}
