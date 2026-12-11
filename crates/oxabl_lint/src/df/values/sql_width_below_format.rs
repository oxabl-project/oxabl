//! `sql-width-below-format` lint (DF004).
//!
//! Fires on a character field whose `MAX-WIDTH` is below the width of its
//! `FORMAT`. `MAX-WIDTH` is the width that the SQL engine gives the column, in
//! bytes; the format is how many characters an ABL program shows. A value that
//! fits the format can then be too wide for an SQL client. OpenEdge 12.8.9 loads
//! such a field without a message (S01), so this is a design rule in the
//! `schema` group at warning.
//!
//! ```text
//! ADD FIELD "name" OF "customer" AS character
//!   FORMAT "x(30)"
//!   MAX-WIDTH 10
//! ```
//!
//! A load with no `MAX-WIDTH` makes the dictionary write `MAX-WIDTH 60`, twice
//! the format width (S02). Write the same, or leave the attribute out.
//!
//! # What is reported
//!
//! The fields judged are the character fields that an `ADD FIELD` or
//! `UPDATE FIELD` of the file names, as the schema holds them after the file,
//! when that directive sets `MAX-WIDTH` or `FORMAT`. The field must have both
//! attributes, and `MAX-WIDTH` must be below the width of the format. The finding
//! sits on the `MAX-WIDTH` value, or on the `FORMAT` value of a directive that
//! sets no `MAX-WIDTH`.
//!
//! # What is not reported, and why
//!
//! - A field of another type: a numeric `MAX-WIDTH` is a storage width (S03:
//!   `MAX-WIDTH 4` on an integer).
//! - A field with no `MAX-WIDTH` or no `FORMAT`: the dictionary writes the
//!   width itself.
//! - A format that does not fit the type: that is DF003's finding.
//! - A field with an `EXTENT`: the dictionary counts `MAX-WIDTH` over the whole
//!   array (S04: 186 for three elements of `x(30)`), and no run decided how a
//!   written value compares with the format.

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{Field, SchemaType, parse_display_format};

use super::super::{DfInput, Named};
use super::sets;
use crate::registry::{FnRule, RuleMeta, Stability, groups};

/// Diagnostic code for `sql-width-below-format` (DF004).
pub const DF004: &str = "DF004";
pub const NAME: &str = "sql-width-below-format";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str = "A character field whose MAX-WIDTH is below the width of its \
     FORMAT: a value that fits the format can be too wide for an SQL client. OpenEdge loads \
     the field without a message.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF004, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let mut out = Vec::new();
    for named in input.named_fields() {
        let field = named.object;
        if field.data_type != SchemaType::Character || field.extent.is_some() {
            continue;
        }
        let (Some(max_width), Some(format)) = (field.max_width, field.format.as_deref()) else {
            continue;
        };
        let Some(place) = judged_place(input, &named) else {
            continue;
        };
        let Ok(parsed) = parse_display_format(format, &field.data_type) else {
            continue;
        };
        if max_width < parsed.width {
            out.push(finding(input, field, (max_width, parsed.width), place));
        }
    }
    out
}

/// The `MAX-WIDTH` value of the last directive of the field, else its `FORMAT`
/// value; `None` when the directive sets neither.
fn judged_place(input: &DfInput<'_>, named: &Named<'_, Field>) -> Option<Span> {
    let directive = named.directive;
    if sets(input, directive, "MAX-WIDTH") {
        return Some(input.value_span(directive, "MAX-WIDTH"));
    }
    sets(input, directive, "FORMAT").then(|| input.value_span(directive, "FORMAT"))
}

fn finding(
    input: &DfInput<'_>,
    field: &Field,
    (max_width, width): (u32, u32),
    place: Span,
) -> Diagnostic {
    let name = &field.display_name;
    input
        .finding(
            DF004,
            format!(
                "the `MAX-WIDTH` {max_width} of the field `{name}` is below the width {width} of \
                 its `FORMAT`"
            ),
            place,
        )
        .with_help(format!(
            "An SQL client sees a column of {max_width} bytes, and an ABL program can store \
             a value of {width} characters. OpenEdge loads the field without a message. Raise \
             `MAX-WIDTH` to at least {width}, or leave it out: the dictionary then writes \
             twice the width of the format."
        ))
}
