//! `mandatory-unknown-initial` lint (DF005).
//!
//! Fires on a `MANDATORY` field whose `INITIAL` is the unknown value `?`. A
//! mandatory field may not be unknown when a record is written, so each `CREATE`
//! that does not assign the field fails at run time. OpenEdge 12.8.9 loads the
//! file without a message, and the dump keeps both attributes (M01, M02), so
//! this is a design rule in the `schema` group at warning.
//!
//! ```text
//! ADD FIELD "code" OF "item" AS character
//!   INITIAL ?
//!   MANDATORY
//! ```
//!
//! A `CREATE item.` that does not assign `code` stops with `item.code is
//! mandatory, but has unknown (?) value. (110)`; a `CREATE` that assigns it
//! runs. Give the field a known initial value, such as `INITIAL ""`, or drop
//! `MANDATORY`.
//!
//! # What is reported
//!
//! The fields judged are the fields that an `ADD FIELD` or `UPDATE FIELD` of the
//! file names, as the schema holds them after the file, when that directive sets
//! `MANDATORY` or `INITIAL`. The field must be mandatory and its `INITIAL` must
//! be the bare `?`. The finding sits on the `INITIAL` value, or on the field name
//! when the directive sets no `INITIAL`.
//!
//! # What is not reported, and why
//!
//! - A quoted `"?"` is a string of one character, not the unknown value.
//! - A field that a later `NULL-ALLOWED` makes optional is not mandatory in the
//!   schema, so it gives no finding.
//! - A field with no `INITIAL`: the rule judges the written value only.

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::Field;

use super::super::{DfInput, Named};
use super::sets;
use crate::registry::{FnRule, RuleMeta, Stability, groups};

/// Diagnostic code for `mandatory-unknown-initial` (DF005).
pub const DF005: &str = "DF005";
pub const NAME: &str = "mandatory-unknown-initial";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str = "A MANDATORY field whose INITIAL is the unknown value: a CREATE \
     that does not assign the field fails at run time with error 110. OpenEdge loads the field \
     without a message.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF005, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let mut out = Vec::new();
    for named in input.named_fields() {
        let field = named.object;
        if !(field.mandatory && field.initial_is_unknown()) {
            continue;
        }
        if !(sets(input, named.directive, "MANDATORY") || sets(input, named.directive, "INITIAL")) {
            continue;
        }
        // The `INITIAL` value when the directive sets one, else the field name.
        let place = input.value_span(named.directive, "INITIAL");
        out.push(finding(input, &named, place));
    }
    out
}

fn finding(input: &DfInput<'_>, named: &Named<'_, Field>, place: Span) -> Diagnostic {
    let field = named.object;
    let name = &field.display_name;
    let table = named
        .table
        .map_or("the table", |table| table.display_name.as_str());
    input
        .finding(
            DF005,
            format!("the field `{name}` is `MANDATORY` and its `INITIAL` value is `?`"),
            place,
        )
        .with_help(format!(
            "OpenEdge loads the field, but a `CREATE {table}.` that does not assign `{name}` \
             fails at run time: \"{table}.{name} is mandatory, but has unknown (?) value. \
             (110)\". Give the field a known `INITIAL` value, or remove `MANDATORY`."
        ))
}
