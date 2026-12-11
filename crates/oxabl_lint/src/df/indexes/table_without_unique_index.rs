//! `table-without-unique-index` lint (DF009).
//!
//! Fires on a table that has no unique index. Without one, no record of the
//! table has a key that a `FIND` can use to identify it, and an OpenEdge
//! `DELETE` or `UPDATE` has no unique row to address. It is a design rule, not
//! a load error, so it is in the opt-in `schema` group.
//!
//! ```text
//! ADD TABLE "customer"
//!   AREA "Schema Area"
//!
//! ADD INDEX "by-name" ON "customer"
//!   INDEX-FIELD "name" ASCENDING
//! ```
//!
//! `by-name` is not unique, so the table has no unique index. Add `UNIQUE` to an
//! index, or add a primary index.
//!
//! # What is reported
//!
//! Each table that an `ADD TABLE` of the file declares is judged in the schema,
//! after the file. It is reported when no index of the table is both `UNIQUE`
//! and active, including an index that a later `ADD INDEX` or `UPDATE INDEX` of
//! the same file adds or changes. The finding sits on the table name.
//!
//! # What is not reported, and why
//!
//! A table with a unique index is not reported. An inactive unique index does
//! not count, so a table that has only one is reported. A table that the schema
//! does not hold under the name of the `ADD`, because the file renames or drops
//! it, gives no finding.

use oxabl_common::{Diagnostic, Severity};

use crate::df::DfInput;
use crate::registry::{FnRule, RuleMeta, Stability, groups};

/// Diagnostic code for `table-without-unique-index` (DF009).
pub const DF009: &str = "DF009";
pub const NAME: &str = "table-without-unique-index";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str =
    "A table that has no unique active index, so no index identifies one record of the table.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF009, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let mut out = Vec::new();
    for named in input.named_tables() {
        if named.directive.verb != oxabl_schema::Verb::Add {
            continue;
        }
        let table = named.object;
        let has_unique = table
            .indexes
            .iter()
            .any(|index| index.unique && !index.inactive);
        if has_unique {
            continue;
        }
        let span = input.name_span(named.directive, 0);
        out.push(
            input
                .finding(
                    DF009,
                    format!(
                        "table `{}` has no unique index, so no index identifies one record",
                        table.display_name
                    ),
                    span,
                )
                .with_help(
                    "Add `UNIQUE` to an index that identifies a record, or add a unique index. \
                     An inactive unique index does not count."
                        .to_string(),
                ),
        );
    }
    out
}
