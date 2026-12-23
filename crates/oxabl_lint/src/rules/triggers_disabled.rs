//! `triggers-disabled` lint (ABLSEC017), group `security`.
//!
//! Fires on `DISABLE TRIGGERS FOR LOAD OF` or `FOR DUMP OF` a table that has a
//! schema trigger which the statement switches off, in a file that the policy
//! does not allow.
//!
//! # Why
//!
//! A schema trigger often holds the audit and integrity logic of its table. The
//! statement switches it off for the rest of the session's work on the table,
//! with no message.
//!
//! ```abl
//! DISABLE TRIGGERS FOR LOAD OF AccountEntry.
//! ```
//!
//! A load program that must do this is allowed by path in `oxabl.toml`:
//!
//! ```toml
//! [workspace.lint.security]
//! disable-triggers = ["load/**"]
//! ```
//!
//! # What is and is not reported
//!
//! The statement is judged by the file that holds it: an include file by its own
//! path, whichever program includes it.
//!
//! Which triggers a statement switches off (the ABL reference):
//!
//! - `FOR DUMP`: `FIND`;
//! - `FOR LOAD`: `CREATE`, `WRITE`, `DELETE`, the three `REPLICATION-` events
//!   and the `ASSIGN` field triggers;
//! - `FOR LOAD ... ALLOW-REPLICATION`: `CREATE`, `WRITE` and `ASSIGN` only.
//!
//! Not reported:
//!
//! - a table with none of those triggers in the schema;
//! - with two or more databases, a name that has no one table: an ambiguous
//!   one, or one that names no table of its database. The finding names
//!   `db.table`.
//! - a table that the schema does not have, and a file with no schema: nothing
//!   shows that the table has a trigger.

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lexer::{Kind, Token, tokenize};
use oxabl_schema::{DatabaseScope, Lookup, Schema, Table, fold_atom};
use oxabl_semantic::{AnalysisContext, Semantic};

use super::ABLSEC017;
use super::handle_support::warning;
use super::security_support;
use crate::groups;

pub const NAME: &str = "triggers-disabled";
pub const GROUP: &str = groups::SECURITY;
pub const DESCRIPTION: &str = "`DISABLE TRIGGERS` switches off a schema trigger of a table";
pub const HELP: &str = "A schema trigger often holds the audit and integrity logic of its table. \
                        Let the trigger run, or name the file in `disable-triggers` of \
                        `[workspace.lint.security]`.";
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;

/// The events `FOR LOAD` switches off.
const LOAD: &[&str] = &[
    "CREATE",
    "WRITE",
    "DELETE",
    "ASSIGN",
    "REPLICATION-CREATE",
    "REPLICATION-WRITE",
    "REPLICATION-DELETE",
];
/// The events `FOR LOAD ... ALLOW-REPLICATION` switches off.
const LOAD_ALLOWING_REPLICATION: &[&str] = &["CREATE", "WRITE", "ASSIGN"];
/// The events `FOR DUMP` switches off.
const DUMP: &[&str] = &["FIND"];

/// One `DISABLE TRIGGERS` statement.
struct Disable<'s> {
    span: Span,
    /// The table as written, with its database qualifier.
    table: &'s str,
    events: &'static [&'static str],
}

/// Run the check over one file.
pub fn check(_program: StmtList, _sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    if !ctx.schema_loaded {
        return Vec::new();
    }
    let lexed;
    let tokens = if ctx.tokens.is_empty() {
        lexed = tokenize(ctx.source);
        &lexed[..]
    } else {
        ctx.tokens
    };
    let mut out = Vec::new();
    for (at, token) in tokens.iter().enumerate() {
        if token.kind != Kind::Disable {
            continue;
        }
        let Some(statement) = disable_triggers(ctx.source, &tokens[at..]) else {
            continue;
        };
        if let Some(found) = judge(ctx, &statement) {
            out.push(found);
        }
    }
    out
}

/// The `DISABLE TRIGGERS` statement that `tokens` start with, if they do.
fn disable_triggers<'s>(source: &'s str, tokens: &[Token]) -> Option<Disable<'s>> {
    let mut words = tokens.iter().filter(|t| t.kind != Kind::Comment);
    let disable = words.next()?;
    if words.next()?.kind != Kind::Triggers {
        return None;
    }
    let mut word = || {
        let token = words.next()?;
        Some((token, text(source, token)?))
    };
    if !word()?.1.eq_ignore_ascii_case("for") {
        return None;
    }
    let direction = word()?.1;
    if !word()?.1.eq_ignore_ascii_case("of") {
        return None;
    }
    // The name runs over the tokens that touch each other: `db.table`, and the
    // period that ends the statement.
    let (first, _) = word()?;
    let start = first.start as usize;
    let mut end = first.end;
    let mut next = None;
    for token in words {
        if token.start != end || token.kind == Kind::Comment {
            next = Some(token);
            break;
        }
        end = token.end;
    }
    let table = source.get(start..end as usize)?.trim_end_matches('.');
    let mut end = start + table.len();
    let replication = next
        .and_then(|t| Some((t, text(source, t)?)))
        .filter(|(_, word)| {
            word.trim_end_matches('.')
                .eq_ignore_ascii_case("allow-replication")
        });
    if let Some((token, word)) = replication {
        end = token.start as usize + word.trim_end_matches('.').len();
    }
    let events = if direction.eq_ignore_ascii_case("dump") {
        DUMP
    } else if !direction.eq_ignore_ascii_case("load") {
        return None;
    } else if replication.is_some() {
        LOAD_ALLOWING_REPLICATION
    } else {
        LOAD
    };
    Some(Disable {
        span: Span {
            start: disable.start,
            end: u32::try_from(end).ok()?,
        },
        table,
        events,
    })
}

fn text<'s>(source: &'s str, token: &Token) -> Option<&'s str> {
    source.get(token.start as usize..token.end as usize)
}

fn judge(ctx: &AnalysisContext, statement: &Disable<'_>) -> Option<Diagnostic> {
    let (table, shown) = named_table(ctx.schema, statement.table)?;
    let off = switched_off(table, statement.events);
    let (last, rest) = off.split_last()?;
    let file = security_support::file_of(ctx, statement.span);
    if ctx
        .lint_severities
        .security_policy()
        .may_disable_triggers(file)
    {
        return None;
    }
    let events = match rest {
        [] => format!("`{last}` schema trigger"),
        rest => format!("`{}` and `{last}` schema triggers", rest.join("`, `")),
    };
    Some(warning(
        ctx,
        ABLSEC017,
        format!("`DISABLE TRIGGERS` switches off the {events} of `{shown}`"),
        HELP.to_string(),
        statement.span,
    ))
}

/// The table that `written` names, and its name as the finding writes it.
/// `None` when the schema does not say which table it is.
fn named_table<'a>(schema: &'a Schema, written: &str) -> Option<(&'a Table, &'a str)> {
    let (database, name) = match written.rsplit_once('.') {
        Some((database, name)) => (Some(database), name),
        None => (None, written),
    };
    let folded = fold_atom(name);
    let id = if schema.is_multi() {
        let scope = match database {
            Some(database) => DatabaseScope::In(schema.database_named(&fold_atom(database))?),
            None => DatabaseScope::Any,
        };
        let answer = schema.lookup_table(&folded, scope);
        let Lookup::One(id) = answer.lookup else {
            return None;
        };
        // A database with no file may hold a table of that very name, which
        // the abbreviation would then mean.
        if answer.no_file && schema.get_by_id(id)?.name != folded {
            return None;
        }
        id
    } else {
        schema.resolve_table(&folded)?
    };
    let table = schema.get_by_id(id)?;
    Some((table, schema.qualified_name(id)))
}

/// The events of `events` that `table` has a trigger for, in that order.
fn switched_off(table: &Table, events: &[&'static str]) -> Vec<&'static str> {
    events
        .iter()
        .copied()
        .filter(|event| {
            table
                .triggers
                .iter()
                .chain(table.fields.iter().flat_map(|f| f.triggers()))
                .any(|t| t.event.eq_ignore_ascii_case(event))
        })
        .collect()
}
