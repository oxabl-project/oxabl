//! `valexp-bypassed` lint (IG003), group `strict.integrity`.
//!
//! Fires on an assignment to a database field that has a validation
//! expression (`VALEXP`), when the statement does not run it: an assignment
//! (`t.f = x`, `ASSIGN`), a `BUFFER-COPY` or `RAW-TRANSFER` into the record, or
//! an `IMPORT` of the field or of the whole record. The expression and its message are for the statements that read user
//! input (`UPDATE`, `SET`, `PROMPT-FOR`). The others store any value, and the
//! database has no other check of the expression.
//!
//! # Why
//!
//! A schema that has a validation expression says that the field has a rule. A
//! program that assigns the field in code skips the rule with no message and no
//! error, and the record keeps the value that the rule refuses.
//!
//! ```abl
//! ASSIGN Parcel.Qty = -1.
//! ```
//!
//! Fixed, with a test of the same rule, or with a statement that validates:
//!
//! ```abl
//! IF NewQty > 0 THEN Parcel.Qty = NewQty.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic for each write of a field with a `VALEXP`, at the field. A
//! `BUFFER-COPY` or `RAW-TRANSFER` into a record, and an `IMPORT` of a whole
//! record, have one diagnostic at the buffer, naming up to 3 fields with a
//! `VALEXP` that the statement writes and the count of the rest. A
//! later `VALIDATE` of the record does not make a finding silent: it does not
//! run the validation expression of a field (VX04). The screen form `ASSIGN
//! t.f.` (a field with no `=`) is not reported: it moves the value that a
//! `PROMPT-FOR` read, and no OpenEdge run says whether `ASSIGN` checks it
//! (pending OpenEdge confirmation).
//!
//! Not reported:
//!
//! - a field written by `UPDATE`, `SET`, `INSERT` or `PROMPT-FOR`: they run the
//!   expression (VX05);
//! - the `VALEXP` of a table: it is the validation of a `DELETE` and an
//!   assignment does not bypass it (VX06);
//! - a field of a temp-table, a table the schema does not have, and a file with
//!   no schema;
//! - a field with no `VALEXP`;
//! - a file the scope analysis cannot judge (a recovered parse, an unexpanded
//!   include).
//!
//! # OpenEdge results (12.8.9)
//!
//! A table `v` has an integer field `f` with `VALEXP "f > 0"` and `VALMSG "f
//! must be positive"`. A table `w` has the table `VALEXP "w.g > 0"`.
//!
//! | Id | Program | Result | Rule |
//! |---|---|---|---|
//! | VX01 | `ASSIGN v.f = -1.` | runs, no message | reports |
//! | VX02 | `v.f = -1.` | runs, no message | reports |
//! | VX03 | `BUFFER-COPY src TO v` (`src.f = -1`) | runs, no message | reports |
//! | VX04 | `v.f = -1. VALIDATE v.` | runs, no message | reports |
//! | VX05 | `SET v.f.` from a file holding `-1` | the `VALMSG` | silent |
//! | VX06 | `ASSIGN w.g = -1.` then `DELETE w.` | no message at the assign; the delete is refused | silent |
//! | VX07 | `IMPORT v.f.` from a file holding `-1` | runs, no message | reports |
//! | VX08 | `RAW-TRANSFER src TO r.` then `RAW-TRANSFER r TO v.` (`src.f = -1`) | runs, `v.f = -1` | reports |
//! | VX09 | `RAW-TRANSFER src TO v.` (buffer to buffer) | runs, `v.f = -1` | reports |
//! | VX10 | `IMPORT v.` (whole record) from a file holding `-1` | runs, `v.f = -1` | reports |

use std::collections::HashMap;

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::{FieldAccess, FieldList, FileEffects, RecordUseKind};
use oxabl_lexer::{Kind, Token};
use oxabl_schema::{Field, Table as SchemaTable, TableId};
use oxabl_scope::{FileScopes, UpdateKind};
use oxabl_semantic::AnalysisContext;

use super::IG003;
use super::handle_support::warning;
use super::integrity_support::{not_judged, schema_table};

/// Kebab-case rule name.
pub const NAME: &str = "valexp-bypassed";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.integrity";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "An assignment, BUFFER-COPY or IMPORT that writes a field with a validation expression, which \
     only UPDATE, SET and PROMPT-FOR run";

/// Most fields in one message of a `BUFFER-COPY`.
const NAMED_MAX: usize = 3;

/// Entry point: analyse the file, then [`check`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    let shared = crate::RunShared::default();
    check(
        shared.effects(program, ctx),
        shared.scopes(program, ctx),
        program,
        ctx,
    )
}

/// The fields of each table that have a validation expression, by table.
#[derive(Default)]
struct Validated<'s> {
    tables: HashMap<TableId, Vec<&'s Field>>,
}

impl<'s> Validated<'s> {
    fn of(&mut self, id: TableId, table: &'s SchemaTable) -> &[&'s Field] {
        self.tables.entry(id).or_insert_with(|| {
            table
                .fields
                .iter()
                .filter(|f| f.valexp.as_deref().is_some_and(|v| !v.trim().is_empty()))
                .collect()
        })
    }
}

/// The findings over an analysed file.
pub fn check(
    effects: &FileEffects,
    scopes: &FileScopes,
    _program: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    if not_judged(scopes, ctx) || !ctx.schema_loaded {
        return Vec::new();
    }
    let mut validated = Validated::default();
    let mut lexed = None;
    let mut diags = Vec::new();
    for u in effects.field_uses() {
        let FieldAccess::Write(kind) = u.access else {
            continue;
        };
        let Some((id, table)) = schema_table(ctx, &u.table) else {
            continue;
        };
        let Some(field) = validated
            .of(id, table)
            .iter()
            .find(|f| f.display_name.eq_ignore_ascii_case(&u.field))
        else {
            continue;
        };
        let how = match kind {
            // The screen form `ASSIGN t.f.` moves the value that an earlier
            // `PROMPT-FOR` read and checked: pending OpenEdge confirmation.
            UpdateKind::Assign if is_screen_target(ctx, &mut lexed, u.statement, u.at) => continue,
            UpdateKind::Assign | UpdateKind::BufferCopy => "an assignment",
            UpdateKind::Input if starts_with_import(ctx, &mut lexed, u.statement) => "`IMPORT`",
            _ => continue,
        };
        diags.push(warning(
            ctx,
            IG003,
            format!(
                "{how} does not run the validation of `{}.{}` (`{}`): only a statement that reads \
                 user input, such as `UPDATE` or `SET`, does",
                ctx.schema.qualified_name(id),
                field.display_name,
                field.valexp.as_deref().unwrap_or_default().trim(),
            ),
            help(),
            u.at,
        ));
    }
    for u in effects.record_uses() {
        let Some(form) = record_form(u.kind) else {
            continue;
        };
        let Some((id, table)) = schema_table(ctx, &u.table) else {
            continue;
        };
        let written: Vec<&str> = validated
            .of(id, table)
            .iter()
            .filter(|f| covers(&u.fields, &f.display_name))
            .map(|f| f.display_name.as_str())
            .collect();
        if written.is_empty() {
            continue;
        }
        diags.push(warning(
            ctx,
            IG003,
            record_message(form, ctx.schema.qualified_name(id), &written),
            help(),
            u.at,
        ));
    }
    diags
}

/// How a statement that writes a whole record is named in a finding, or none
/// for a use that writes nothing the rule judges.
fn record_form(kind: RecordUseKind) -> Option<(&'static str, &'static str)> {
    match kind {
        RecordUseKind::BufferCopyTarget => Some(("`BUFFER-COPY`", "into")),
        RecordUseKind::RawTransferTarget => Some(("`RAW-TRANSFER`", "into")),
        RecordUseKind::Import => Some(("`IMPORT`", "of")),
        _ => None,
    }
}

fn help() -> String {
    "Test the value yourself before you assign it, or read it with `UPDATE` or `SET`, which run \
     the validation expression of the field."
        .to_string()
}

/// Whether the list of a `BUFFER-COPY` writes the field `name`.
fn covers(list: &FieldList, name: &str) -> bool {
    let has = |names: &[String]| names.iter().any(|n| n.eq_ignore_ascii_case(name));
    match list {
        FieldList::All => true,
        FieldList::Only(names) => has(names),
        FieldList::Except(names) => !has(names),
    }
}

fn record_message(form: (&str, &str), table: &str, written: &[&str]) -> String {
    let mut names: Vec<String> = written
        .iter()
        .take(NAMED_MAX)
        .map(|n| format!("`{table}.{n}`"))
        .collect();
    if written.len() > NAMED_MAX {
        names.push(format!("{} more", written.len() - NAMED_MAX));
    }
    format!(
        "{} {} `{table}` does not run the validation of {}: only a statement that reads user \
         input, such as `UPDATE` or `SET`, does",
        form.0,
        form.1,
        names.join(", ")
    )
}

/// The tokens of the file: the context's, or a lexing of the source made on the
/// first question.
fn tokens_of<'a>(ctx: &'a AnalysisContext, lexed: &'a mut Option<Vec<Token>>) -> &'a [Token] {
    if ctx.tokens.is_empty() {
        lexed.get_or_insert_with(|| oxabl_lexer::tokenize(ctx.source))
    } else {
        ctx.tokens
    }
}

/// Whether the statement at `statement` is an `IMPORT`: a field of the form
/// `IMPORT t.f` is a write of kind input, as `UPDATE t.f` is, and only the
/// first word tells them apart.
fn starts_with_import(
    ctx: &AnalysisContext,
    lexed: &mut Option<Vec<Token>>,
    statement: Span,
) -> bool {
    starts_with(tokens_of(ctx, lexed), statement, Kind::Import)
}

fn starts_with(tokens: &[Token], statement: Span, kind: Kind) -> bool {
    let first = tokens.partition_point(|t| t.start < statement.start);
    tokens
        .get(first)
        .is_some_and(|t| t.start == statement.start && t.kind == kind)
}

/// Whether the field written at `at` is a target of the screen form of
/// `ASSIGN` (`ASSIGN t.f.`, or the part of `ASSIGN t.g = 1 t.f.` after the
/// pairs): a field that no `=` follows. A subscript `f[1]` is skipped.
fn is_screen_target(
    ctx: &AnalysisContext,
    lexed: &mut Option<Vec<Token>>,
    statement: Span,
    at: Span,
) -> bool {
    let tokens = tokens_of(ctx, lexed);
    if !starts_with(tokens, statement, Kind::Assign) {
        return false;
    }
    let mut next = tokens.partition_point(|t| t.start < at.end);
    if tokens
        .get(next)
        .is_some_and(|t| t.kind == Kind::LeftBracket)
    {
        while tokens
            .get(next)
            .is_some_and(|t| t.kind != Kind::RightBracket)
        {
            next += 1;
        }
        next += 1;
    }
    tokens.get(next).is_some_and(|t| t.kind != Kind::Equals)
}
