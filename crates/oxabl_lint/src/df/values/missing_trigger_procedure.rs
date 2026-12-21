//! `missing-trigger-procedure` lint (DF006).
//!
//! Fires on a `TABLE-TRIGGER` or `FIELD-TRIGGER` whose `PROCEDURE` names a
//! program that the include paths do not hold. OpenEdge 12.8.9 loads the file
//! without a message, and the trigger fails when it fires, with `"nosuch.p" was
//! not found. (293)` (P01, P05). The programs that run are on the `PROPATH` of
//! the session, which is not always the include paths of the workspace, so this
//! is a design rule in the `schema` group at warning.
//!
//! ```text
//! ADD TABLE "order"
//!   TABLE-TRIGGER "CREATE" NO-OVERRIDE PROCEDURE "trg/crt.p" CRC "?"
//! ```
//!
//! When `trg/crt.p` is on no include path, a `CREATE order.` fails. Add the
//! directory to `[workspace.sources].include_paths`, or fix the name.
//!
//! # What is reported
//!
//! The triggers judged are the `TABLE-TRIGGER` and `FIELD-TRIGGER` attributes of
//! the `ADD` and `UPDATE` directives of the file, each at its last directive for
//! the same object and event, when the object is still in the schema after the
//! file. The name must end in `.p`. The finding sits on the procedure name.
//!
//! A program counts as present when the include paths hold it as source
//! (`trg/crt.p`) or as r-code (`trg/crt.r`, the same name with the extension
//! `r`, P04). The names are compared as the file system compares them: a file
//! `trg/Crt.p` does not supply `trg/crt.p` on a case-sensitive file system (P06).
//!
//! # What is not reported, and why
//!
//! - A `DELETE` trigger names no procedure.
//! - A run with no include path, or with no way to look at the paths for r-code:
//!   nothing was searched.
//! - A name that starts with `..` or is absolute: it is relative to a directory
//!   that the include paths do not cover.
//! - A path into a directory that the OpenEdge install ships (`prodict/`,
//!   `adecomm/`, ...): a workspace that does not configure the install cannot
//!   supply it. The rule shares the list with `unresolved-call` (CL004).
//! - A name that several files match, or a file that exists and cannot be read or
//!   parsed.
//! - A name with no `.p` extension: no OpenEdge run decided it.
//! - A trigger that a later directive of the file replaces for the same event, or
//!   deletes, and a trigger of an object that a later directive renames or drops.

use std::collections::HashMap;

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_index::calls::{ProgramAnswer, UnknownCall, resolve_program};
use oxabl_schema::{AttributeValue, Directive, ObjectKind, Verb};
use oxabl_semantic::{WorkspaceIndex, run_target_climbs_out};

use super::super::{DfInput, decode_quoted, directive_name};
use crate::registry::{FnRule, RuleMeta, Stability, groups};
use crate::rules::unresolved_call::shipped_library;

/// Diagnostic code for `missing-trigger-procedure` (DF006).
pub const DF006: &str = "DF006";
pub const NAME: &str = "missing-trigger-procedure";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str = "A TABLE-TRIGGER or FIELD-TRIGGER whose procedure is on none of \
     the include paths, as source or as r-code: the trigger fails with error 293 when it fires. \
     OpenEdge loads the file without a message.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF006, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

/// One trigger of a directive: the object and the event it belongs to, and the
/// procedure name token (`None` for a `DELETE`).
struct Trigger {
    key: String,
    procedure: Option<Span>,
    name: String,
    object: String,
}

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let (Some(index), Some(rcode)) = (input.index, input.rcode) else {
        return Vec::new();
    };
    if !index.searches_any_path() {
        return Vec::new();
    }
    let mut last: HashMap<String, Trigger> = HashMap::new();
    for directive in input.tree.directives() {
        for trigger in triggers(input, directive) {
            last.insert(trigger.key.clone(), trigger);
        }
    }
    let mut found: Vec<&Trigger> = last.values().collect();
    found.sort_by_key(|trigger| trigger.procedure.map(|span| span.start));
    found
        .into_iter()
        .filter_map(|trigger| {
            let span = trigger.procedure?;
            absent(index, rcode, &trigger.name).then(|| finding(input, trigger, span))
        })
        .collect()
}

/// The triggers of an `ADD` or `UPDATE` of a table or a field whose object is
/// still in the schema after the file.
fn triggers(input: &DfInput<'_>, directive: &Directive) -> Vec<Trigger> {
    let tree = input.tree;
    if !matches!(directive.verb, Verb::Add | Verb::Update) {
        return Vec::new();
    }
    let (attribute, object) = match directive.object {
        ObjectKind::Table => ("TABLE-TRIGGER", object_of(input, directive, false)),
        ObjectKind::Field => ("FIELD-TRIGGER", object_of(input, directive, true)),
        _ => return Vec::new(),
    };
    let Some(object) = object else {
        return Vec::new();
    };
    let mut out = Vec::new();
    for found in &directive.attributes {
        let AttributeValue::Trigger(tokens) = found.value else {
            continue;
        };
        if !found.name(tree).eq_ignore_ascii_case(attribute) {
            continue;
        }
        let event = tokens
            .event
            .map(|at| decode_quoted(tree.token_text(at)).to_ascii_lowercase())
            .unwrap_or_default();
        let procedure = tokens.procedure.filter(|_| !tokens.delete);
        out.push(Trigger {
            key: format!("{attribute}\u{0}{object}\u{0}{event}"),
            procedure: procedure.map(|at| tree.tokens()[at as usize].span),
            name: procedure
                .map(|at| decode_quoted(tree.token_text(at)).into_owned())
                .unwrap_or_default(),
            object: object.clone(),
        });
    }
    out
}

/// The folded name of the table, or of the field with its table, that the
/// directive names, when the schema after the file still has it.
fn object_of(input: &DfInput<'_>, directive: &Directive, field: bool) -> Option<String> {
    let tree = input.tree;
    if field {
        let name = directive_name(tree, directive, 0)?;
        let table = input.schema.table(&directive_name(tree, directive, 1)?)?;
        table.field(&name)?;
        Some(format!("{}.{}", table.display_name, name).to_ascii_lowercase())
    } else {
        let table = input.schema.table(&directive_name(tree, directive, 0)?)?;
        Some(table.display_name.to_ascii_lowercase())
    }
}

/// Whether the index searched the include paths for `name` and neither the
/// source nor the r-code is there. `false` for every case that proves nothing.
fn absent(index: &dyn WorkspaceIndex, rcode: &dyn Fn(&str) -> bool, name: &str) -> bool {
    let Some(stem) = name.strip_suffix(".p") else {
        return false;
    };
    if stem.is_empty() || is_absolute(name) || run_target_climbs_out(name) || shipped_library(name)
    {
        return false;
    }
    if resolve_program(index, name) != ProgramAnswer::Unknown(UnknownCall::NotFound) {
        return false;
    }
    !rcode(&format!("{stem}.r"))
}

/// A path that starts at a root or a drive.
fn is_absolute(name: &str) -> bool {
    let bytes = name.as_bytes();
    name.starts_with(['/', '\\']) || (bytes.get(1) == Some(&b':') && bytes[0].is_ascii_alphabetic())
}

fn finding(input: &DfInput<'_>, trigger: &Trigger, span: Span) -> Diagnostic {
    let name = &trigger.name;
    input
        .finding(
            DF006,
            format!("the trigger procedure `{name}` is on none of the include paths"),
            span,
        )
        .with_help(format!(
            "OpenEdge loads the file, but the trigger of `{}` fails when it fires: \
             \"{name} was not found. (293)\". Add the directory of the program to \
             `[workspace.sources].include_paths`, or fix the name. The program may be on the \
             `PROPATH` of the session and on no include path.",
            trigger.object
        ))
}
