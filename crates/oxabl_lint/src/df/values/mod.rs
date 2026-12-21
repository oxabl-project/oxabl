//! Rules about the values in a `.df` file: `INITIAL`, `FORMAT`, `MAX-WIDTH`,
//! `MANDATORY`, the trigger procedures and the validation expressions.

pub mod format_type_mismatch;
pub mod initial_type_mismatch;
pub mod invalid_valexp;
pub mod mandatory_unknown_initial;
pub mod missing_trigger_procedure;
pub mod sql_width_below_format;

use oxabl_schema::Directive;

use super::DfInput;
use crate::registry::FnRule;

/// The rules of this module, in registration order.
pub(crate) const RULES: &[FnRule] = &[
    initial_type_mismatch::RULE,
    format_type_mismatch::RULE,
    sql_width_below_format::RULE,
    mandatory_unknown_initial::RULE,
    missing_trigger_procedure::RULE,
    invalid_valexp::RULE,
];

/// Whether `directive` sets `attribute` (compared without case).
pub(super) fn sets(input: &DfInput<'_>, directive: &Directive, attribute: &str) -> bool {
    directive
        .attributes
        .iter()
        .any(|found| found.name(input.tree).eq_ignore_ascii_case(attribute))
}
