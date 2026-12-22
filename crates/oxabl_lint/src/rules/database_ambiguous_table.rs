//! `database-ambiguous-table` lint (LINT0011).
//!
//! Fires on a name that the compiler refuses because two databases of the
//! project hold it: an unqualified table name or abbreviation that no default
//! buffer decides (error 425), and an unqualified sequence (error 3589). A
//! project with one database never gets it.
//!
//! ```abl
//! FIND FIRST customer.
//! MESSAGE NEXT-VALUE(seq).
//! ```
//!
//! Fixed, with `customer` and `seq` in the databases `ledger` and `store`:
//!
//! ```abl
//! FIND FIRST ledger.customer.
//! MESSAGE NEXT-VALUE(seq, ledger).
//! ```
//!
//! # What is and is not reported
//!
//! The semantic pass decides: the rule reports each
//! [`TableResolution::Ambiguous`] and [`SequenceResolution::Ambiguous`] and
//! nothing else. So it is silent wherever a name that oxabl cannot know could
//! change the answer (every `NotKnown` and `Uncertain` name), and on a name
//! that is built at run time, which the compiler does not look up. It is also
//! silent after an include that did not expand, which may hold a statement or a
//! definition that decides the name.
//!
//! Each finding has one fix for each database, and none is preferred, because
//! the choice is the person's. There is no fix for a name in an include file.
//!
//! See `docs/design/multi-database.md`, "`database-ambiguous-table` (#806)".

use std::collections::BTreeMap;

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, Edit, Fix, Severity};
use oxabl_lexer::Kind;
use oxabl_schema::{LookupKey, fold_atom};
use oxabl_semantic::{AnalysisContext, Semantic, SequenceResolution, TableResolution};

use super::LINT0011;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "database-ambiguous-table";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A table or sequence name without a database that two databases of \
                               the project hold, which the compiler refuses (errors 425 and \
                               3589).";

const HELP_TABLE: &str = "The compiler refuses this name (error 425). Write the database before \
                          the table name.";
const HELP_SEQUENCE: &str = "The compiler refuses this name (error 3589). Give the database as \
                             the second argument.";

/// Entry point.
pub fn run(_program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    if !(ctx.schema_loaded && ctx.schema.is_multi()) {
        return Vec::new();
    }
    // By position: the side tables are hash maps, and an operand can start where
    // a record name of the AST does.
    let mut findings = BTreeMap::new();
    let operands = sem
        .operand_resolutions()
        .iter()
        .filter(|(span, _)| sem.table_operands().contains(span));
    let tables = sem.table_resolutions().iter().chain(operands);
    for (&span, (resolution, key)) in tables {
        if let Some((at, finding)) = table_finding(ctx, span, resolution, key) {
            findings.entry(at).or_insert(finding);
        }
    }
    for (&span, (resolution, _)) in sem.sequence_resolutions() {
        if let Some(finding) = sequence_finding(ctx, span, resolution) {
            findings.entry((span.start, span.end)).or_insert(finding);
        }
    }
    if findings.is_empty() {
        return Vec::new();
    }
    let lost = first_lost_include(ctx);
    findings
        .into_iter()
        .filter(|&((start, _), _)| lost.is_none_or(|lost| start < lost))
        .map(|(_, finding)| finding)
        .collect()
}

/// Where the first include that did not expand stands: a file that was not
/// found leaves no text, and `--no-preprocess` leaves the reference.
fn first_lost_include(ctx: &AnalysisContext) -> Option<u32> {
    let lexed;
    let tokens = if ctx.tokens.is_empty() {
        lexed = oxabl_lexer::tokenize(ctx.source);
        &lexed
    } else {
        ctx.tokens
    };
    let reference = tokens
        .iter()
        .find(|token| {
            matches!(
                token.kind,
                Kind::IncludeReference | Kind::IncludeArgReference
            )
        })
        .map(|token| token.start);
    ctx.elided_includes
        .first()
        .copied()
        .into_iter()
        .chain(reference)
        .min()
}

/// The finding of one table name, with the place of the name.
fn table_finding(
    ctx: &AnalysisContext,
    span: Span,
    resolution: &TableResolution,
    key: &LookupKey,
) -> Option<((u32, u32), Diagnostic)> {
    let (candidates, truncated) = match resolution {
        TableResolution::Ambiguous {
            candidates,
            truncated,
        } => (candidates, *truncated),
        TableResolution::One(_)
        | TableResolution::Uncertain { .. }
        | TableResolution::NotKnown { .. } => return None,
    };
    // An operand of the text can be `table.field`; the name is its start.
    let text = ctx.source.get(span.start as usize..span.end as usize)?;
    let name = text
        .get(..key.written.len())
        .filter(|name| fold_atom(name) == key.written);
    let written = name.unwrap_or(text);
    let at = Span {
        start: span.start,
        end: span.start + u32::try_from(written.len()).ok()?,
    };
    let names = candidates.iter().map(|&id| ctx.schema.qualified_name(id));
    let message = format!(
        "`{written}` is ambiguous: it is a table of database {}",
        databases(names.clone(), truncated)
    );
    let mut diagnostic =
        Diagnostic::error(LINT0011, message, file_span(ctx, at)).with_help(HELP_TABLE.to_owned());
    if name.is_some() && !ctx.in_include(at) {
        for name in names {
            let edit = Edit {
                span: file_span(ctx, at),
                new_text: name.to_owned(),
                statement: file_span(ctx, at),
            };
            diagnostic = diagnostic.with_fix(Fix::new(format!("Write {name}"), edit, false));
        }
    }
    Some(((at.start, at.end), diagnostic))
}

fn sequence_finding(
    ctx: &AnalysisContext,
    span: Span,
    resolution: &SequenceResolution,
) -> Option<Diagnostic> {
    let (candidates, truncated) = match resolution {
        SequenceResolution::Ambiguous {
            candidates,
            truncated,
        } => (candidates, *truncated),
        SequenceResolution::One(_)
        | SequenceResolution::Uncertain { .. }
        | SequenceResolution::NotKnown { .. } => return None,
    };
    let written = ctx.source.get(span.start as usize..span.end as usize)?;
    let names = candidates
        .iter()
        .map(|&id| ctx.schema.qualified_sequence_name(id));
    let message = format!(
        "`{written}` is ambiguous: it is a sequence of database {}",
        databases(names.clone(), truncated)
    );
    let mut diagnostic = Diagnostic::error(LINT0011, message, file_span(ctx, span))
        .with_help(HELP_SEQUENCE.to_owned());
    if ctx.in_include(span) {
        return Some(diagnostic);
    }
    let function = function_before(ctx.source, span.start);
    let after = Span {
        start: span.end,
        end: span.end,
    };
    for database in names.filter_map(|name| name.split_once('.').map(|(database, _)| database)) {
        let title = match function {
            Some(function) => format!("Write {function}({written}, {database})"),
            None => format!("Write {written}, {database}"),
        };
        let edit = Edit {
            span: file_span(ctx, after),
            new_text: format!(", {database}"),
            statement: file_span(ctx, span),
        };
        diagnostic = diagnostic.with_fix(Fix::new(title, edit, false));
    }
    Some(diagnostic)
}

/// The databases of the qualified `names`, as the compiler lists them:
/// `a and b`, or `a, b and c`.
fn databases<'a>(names: impl Iterator<Item = &'a str>, truncated: bool) -> String {
    let mut databases: Vec<&str> = names
        .filter_map(|name| name.split_once('.').map(|(database, _)| database))
        .collect();
    databases.dedup();
    if truncated {
        databases.push("others");
    }
    match databases.split_last() {
        Some((last, rest)) if !rest.is_empty() => format!("{} and {last}", rest.join(", ")),
        _ => databases.join(""),
    }
}

/// `NEXT-VALUE` or `CURRENT-VALUE`, when the name at `at` follows its `(`.
fn function_before(source: &str, at: u32) -> Option<&'static str> {
    let before = source.get(..at as usize)?.trim_end().strip_suffix('(')?;
    let before = before.trim_end().as_bytes();
    ["NEXT-VALUE", "CURRENT-VALUE"]
        .into_iter()
        .find(|function| {
            before.len() >= function.len()
                && before[before.len() - function.len()..].eq_ignore_ascii_case(function.as_bytes())
        })
}
