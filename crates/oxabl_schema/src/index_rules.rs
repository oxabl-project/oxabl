//! The one definition of a redundant index.
//!
//! The `redundant-index` lint (DF008) and the index usage report both read it,
//! so an index is called redundant by both or by neither.
//!
//! An index `X` is redundant to an index `Y` of the same table when all these
//! hold:
//!
//! - `X` is active, not primary, not a `WORD` index and has at least one
//!   field. A primary `X` is never redundant, because dropping it changes the
//!   primary index;
//! - `Y` is active, not a `WORD` index and has at least one field (a primary
//!   `Y` counts: the path is still there);
//! - the fields of `X` are a leading prefix of the fields of `Y`, with the
//!   same name, direction and `ABBREVIATED` flag;
//! - `X` is not unique, or `X` and `Y` have the same fields and `Y` is unique.
//!
//! Two indexes with the same fields and the same uniqueness: the later one is
//! the redundant one. A unique index that is a proper prefix of another index
//! is not redundant: it still enforces uniqueness of its fields.

use crate::schema::{Index, IndexField, Table};

/// The index that makes `index` redundant, and whether both have the same
/// fields. `index` must be an element of `table.indexes`, else the answer is
/// `None`.
pub fn redundant_to<'t>(table: &'t Table, index: &Index) -> Option<(&'t Index, bool)> {
    if index.primary || !can_cover(index) {
        return None;
    }
    let at = table
        .indexes
        .iter()
        .position(|candidate| std::ptr::eq(candidate, index))?;
    for (other_at, other) in table.indexes.iter().enumerate() {
        if !can_cover(other) || !is_prefix(index, other) {
            continue;
        }
        let same = index.fields.len() == other.fields.len();
        if same {
            if index.unique == other.unique {
                // Two equal indexes: only the later one is redundant. An
                // index is equal to itself and is not later than itself.
                if at <= other_at {
                    continue;
                }
            } else if index.unique {
                // A unique index beside the same non-unique one is not
                // redundant: it still enforces uniqueness.
                continue;
            }
        } else if index.unique {
            continue;
        }
        return Some((other, same));
    }
    None
}

/// Whether an index can be the one that makes another redundant (or be
/// redundant): active, not a word index, with a field.
fn can_cover(index: &Index) -> bool {
    !index.inactive && !index.word && !index.fields.is_empty()
}

/// Whether the fields of `index` are a leading prefix of the fields of
/// `other`, with the same name, direction and `ABBREVIATED` flag.
fn is_prefix(index: &Index, other: &Index) -> bool {
    index.fields.len() <= other.fields.len()
        && index
            .fields
            .iter()
            .zip(&other.fields)
            .all(|(a, b)| same_component(a, b))
}

fn same_component(a: &IndexField, b: &IndexField) -> bool {
    a.name == b.name && a.ascending == b.ascending && a.abbreviated == b.abbreviated
}
