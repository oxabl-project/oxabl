//! `redundant-index` lint (DF008).
//!
//! Fires on an index whose fields are a leading prefix of the fields of
//! another index of the same table: the other index gives every access path
//! that this one gives. It is a design rule, not a load error, so it is in the
//! opt-in `schema` group.
//!
//! ```text
//! ADD INDEX "by-name" ON "customer"
//!   INDEX-FIELD "name" ASCENDING
//!
//! ADD INDEX "by-name-city" ON "customer"
//!   INDEX-FIELD "name" ASCENDING
//!   INDEX-FIELD "city" ASCENDING
//! ```
//!
//! The first index adds nothing to the second one. Remove it.
//!
//! # What is reported
//!
//! Only an index that an `ADD INDEX` of the file declares can be reported. It
//! is judged in the schema, after the file. The other index can come from an
//! earlier file. The finding sits on the name of the redundant index and names
//! the other one.
//!
//! An index `X` is redundant to an index `Y` when all these hold:
//!
//! - both are active and neither is a `WORD` index;
//! - `X` has at least one field;
//! - the fields of `X` are a leading prefix of the fields of `Y`, with the same
//!   field name, direction and `ABBREVIATED` flag;
//! - `X` is not unique, or `X` and `Y` have the same fields and `Y` is unique.
//!
//! Two indexes with the same fields and the same uniqueness: the later one in
//! the fold is the redundant one. A primary `X` is never reported, because
//! dropping it changes the primary index.
//!
//! # What is not reported, and why
//!
//! A unique index that is a proper prefix of another index is not reported:
//! it still enforces uniqueness of its fields. A `WORD` index, an inactive
//! index, an index with no field, and an index that only differs in the
//! direction of a field are not reported. An index that the schema does not
//! hold under the name of the `ADD` gives no finding.

use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{Index, IndexField, Table, fold_atom};

use super::added_indexes_by_table;
use crate::df::DfInput;
use crate::registry::{FnRule, RuleMeta, Stability, groups};

/// Diagnostic code for `redundant-index` (DF008).
pub const DF008: &str = "DF008";
pub const NAME: &str = "redundant-index";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str = "An index whose fields are a leading prefix of another index of the \
     same table, so the other index gives the same access path: a redundant non-unique index.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF008, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let added = added_indexes_by_table(input);
    let mut out = Vec::new();
    for named in input.named_tables() {
        let table = named.object;
        let Some(indexes) = added.get(&fold_atom(&table.display_name)) else {
            continue;
        };
        for &(index, directive) in indexes {
            if !reportable(index) {
                continue;
            }
            let Some((other, same)) = redundant_with(table, index) else {
                continue;
            };
            let span = input.name_span(directive, 0);
            out.push(finding(input, index, other, same, span));
        }
    }
    out
}

/// Whether `X` can be redundant: active, not a word index, with a field.
fn reportable(index: &Index) -> bool {
    !index.primary && !index.inactive && !index.word && !index.fields.is_empty()
}

/// Whether an index can be the one that makes another redundant. A primary
/// index counts: the index that gives the same path is still there.
fn can_cover(index: &Index) -> bool {
    !index.inactive && !index.word && !index.fields.is_empty()
}

fn redundant_with<'a>(table: &'a Table, index: &Index) -> Option<(&'a Index, bool)> {
    let at = table
        .indexes
        .iter()
        .position(|candidate| std::ptr::eq(candidate, index))?;
    for (other_at, other) in table.indexes.iter().enumerate() {
        if at == other_at || !can_cover(other) || !is_prefix(index, other) {
            continue;
        }
        let same = index.fields.len() == other.fields.len();
        if same {
            if index.unique == other.unique {
                // Two equal indexes: only the later one is redundant.
                if at < other_at {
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

fn finding(
    input: &DfInput<'_>,
    index: &Index,
    other: &Index,
    same: bool,
    span: oxabl_ast::Span,
) -> Diagnostic {
    let name = &index.display_name;
    let other_name = &other.display_name;
    let relation = if same {
        "has the same fields"
    } else {
        "starts with the same fields"
    };
    input
        .finding(
            DF008,
            format!(
                "index `{name}` is redundant: index `{other_name}` {relation}, so `{name}` adds \
                 no access path"
            ),
            span,
        )
        .with_help(
            "Remove the redundant index. A unique index is only reported when another unique \
             index has the same fields; a primary, word, inactive or empty index is not reported."
                .to_string(),
        )
}
