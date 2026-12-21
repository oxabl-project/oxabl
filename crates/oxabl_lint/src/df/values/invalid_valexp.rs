//! `invalid-valexp` lint (DF011).
//!
//! Fires on the `VALEXP` of a field that is not a valid ABL expression, or that
//! names a field its table does not have. OpenEdge 12.8.9 loads such a field
//! without a message (V01, V03), but every program that updates or validates the
//! field then fails to compile: `Unknown Field or Variable name - nosuch. (201)`
//! or the syntax errors 247 and 250, each followed by `Unable to analyze
//! dictionary validate expression for field f. (575)`.
//!
//! ```text
//! ADD FIELD "qty" OF "item" AS integer
//!   VALEXP "nosuch > 0"
//!   VALMSG "Quantity must be positive"
//! ```
//!
//! Write the name of a field of the table (`qty > 0`) and the programs compile.
//!
//! # What is reported
//!
//! The pipeline reads each `VALEXP` of the file as one ABL expression
//! (`oxabl_pipeline::schema_valexp`) and gives the problems in
//! [`DfInput::valexp`]. Each problem of a field is one finding, on the place of
//! the problem in the `.df` text: a syntax error, or an unqualified name, or a
//! name qualified by the table itself, that is neither a field of the table, a
//! built-in function nor a table of the schema.
//!
//! # What is not reported, and why
//!
//! - The `VALEXP` of a table: no OpenEdge run decided how a bad table
//!   expression compiles (V04 is a valid one).
//! - A name qualified by another table, and the record operands of `CAN-FIND`:
//!   the schema may not hold that table, and the pipeline does not check them.
//! - A `VALEXP` that a later directive of the file replaces, a field that a later
//!   directive renames or drops, and a field that the schema does not have.
//! - A run that did not compute the problems: [`DfInput::valexp`] is empty.

use std::collections::HashMap;

use oxabl_common::{Diagnostic, Severity};
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{Directive, ObjectKind, Verb, fold_atom};

use super::super::{DfInput, DfProblem, directive_name};
use super::sets;
use crate::registry::{FnRule, RuleMeta, groups};

/// Diagnostic code for `invalid-valexp` (DF011).
pub const DF011: &str = "DF011";
pub const NAME: &str = "invalid-valexp";
pub const GROUP: &str = groups::DEFAULT;
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
pub const DESCRIPTION: &str = "The VALEXP of a field is not a valid ABL expression or names a \
     field its table does not have: OpenEdge loads the field, and every program that updates \
     or validates it fails to compile.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF011, NAME, GROUP, DESCRIPTION).with_default_severity(DEFAULT_SEVERITY),
    check,
);

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    if input.valexp.is_empty() {
        return Vec::new();
    }
    let last_valexp = last_valexp_directives(input);
    input
        .valexp
        .iter()
        .filter_map(|problem| {
            let directive = input.tree.directive_at(problem.span.start)?;
            let field = judged_field(input, directive, &last_valexp)?;
            Some(finding(input, problem, &field))
        })
        .collect()
}

/// The last directive of the file that sets the `VALEXP` of each field, by
/// folded table and field name. One reverse pass, so a problem does not scan
/// the directives that follow it.
fn last_valexp_directives(input: &DfInput<'_>) -> HashMap<(OxablAtom, OxablAtom), u32> {
    let tree = input.tree;
    let mut last: HashMap<(OxablAtom, OxablAtom), u32> = HashMap::default();
    for directive in tree.directives().iter().rev() {
        if !matches!(directive.verb, Verb::Add | Verb::Update)
            || directive.object != ObjectKind::Field
            || !sets(input, directive, "VALEXP")
        {
            continue;
        }
        let (Some(name), Some(table)) = (
            directive_name(tree, directive, 0),
            directive_name(tree, directive, 1),
        ) else {
            continue;
        };
        last.entry((fold_atom(&table), fold_atom(&name)))
            .or_insert(directive.span.start);
    }
    last
}

/// The name of the field that `directive` sets a `VALEXP` for, when the problem
/// is judged: an `ADD` or `UPDATE FIELD` of a field that the schema still has,
/// and no later directive of the file sets its `VALEXP` again.
fn judged_field(
    input: &DfInput<'_>,
    directive: &Directive,
    last_valexp: &HashMap<(OxablAtom, OxablAtom), u32>,
) -> Option<String> {
    let tree = input.tree;
    if !matches!(directive.verb, Verb::Add | Verb::Update) {
        return None;
    }
    // A table directive has one name, so it has no table name to look up.
    let name = directive_name(tree, directive, 0)?;
    let table_name = directive_name(tree, directive, 1)?;
    input.schema.table(&table_name)?.field(&name)?;
    let replaced = last_valexp
        .get(&(fold_atom(&table_name), fold_atom(&name)))
        .is_some_and(|&at| at > directive.span.start);
    (!replaced).then(|| name.into_owned())
}

fn finding(input: &DfInput<'_>, problem: &DfProblem, field: &str) -> Diagnostic {
    let errors = if problem.unknown_field {
        "\"Unknown Field or Variable name\" (201)"
    } else {
        "the syntax errors 247 and 250"
    };
    input
        .finding(
            DF011,
            format!(
                "the `VALEXP` of the field `{field}` is not valid: {}",
                problem.message
            ),
            problem.span,
        )
        .with_help(format!(
            "OpenEdge loads the field, but every program that updates or validates it fails to \
             compile with {errors}, then \"Unable to analyze dictionary validate expression for \
             field {field}.\" (575). Write one ABL expression over the fields of the table."
        ))
}
