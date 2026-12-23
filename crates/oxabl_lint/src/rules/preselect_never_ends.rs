//! `preselect-never-ends` lint (DB014), group `strict.access`.
//!
//! Fires on `FIND NEXT t NO-ERROR` in a `REPEAT` that reads the list of a
//! `PRESELECT` of `t`, when nothing in the loop can end it.
//!
//! # Why
//!
//! `REPEAT PRESELECT EACH t: FIND NEXT t. ... END.` ends when the list runs
//! out: the `FIND NEXT` raises ENDKEY at the end of the list, and a `REPEAT`
//! block leaves on ENDKEY. It is not the error condition: a `CATCH` of
//! `Progress.Lang.Error` did not see it, `ON ERROR UNDO, RETRY` ended the loop
//! after the two records, and `ON ENDKEY UNDO, RETRY` retried without end. With
//! `NO-ERROR` the `FIND NEXT` raises nothing, finds no record, and the loop
//! starts again. OpenEdge 12.8.9 ran such a loop 51 times over two records,
//! until a counter stopped it, and printed no message; without `NO-ERROR` it
//! ran twice. The same holds for a `REPEAT` inside a `DO PRESELECT`.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD LineNum AS INTEGER.
//! DEFINE VARIABLE iCount AS INTEGER NO-UNDO.
//!
//! REPEAT PRESELECT EACH ttLine:
//!     FIND NEXT ttLine NO-ERROR.
//!     iCount = iCount + 1.
//! END.
//! ```
//!
//! Fixed: the test of the record ends the loop.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD LineNum AS INTEGER.
//! DEFINE VARIABLE iCount AS INTEGER NO-UNDO.
//!
//! REPEAT PRESELECT EACH ttLine:
//!     FIND NEXT ttLine NO-ERROR.
//!     IF NOT AVAILABLE ttLine THEN LEAVE.
//!     iCount = iCount + 1.
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! One finding for each `FIND NEXT t NO-ERROR` whose innermost loop is a
//! `REPEAT` with no `WHILE`, when the `REPEAT` or a block around it has a
//! `PRESELECT` of `t`. These runs were made on OpenEdge 12.8.9 over two
//! records and stopped at 50 passes:
//!
//! | Loop | Passes |
//! | --- | --- |
//! | `REPEAT PRESELECT EACH t: FIND NEXT t NO-ERROR.` | past 50 |
//! | `DO PRESELECT EACH t: REPEAT: FIND NEXT t NO-ERROR.` | past 50 |
//! | `REPEAT PRESELECT EACH t: FIND NEXT t.` | 2 |
//! | `... FIND NEXT t NO-ERROR. IF NOT AVAILABLE t THEN LEAVE.` | 2 |
//! | `... FIND NEXT t NO-ERROR. IF ERROR-STATUS:ERROR THEN LEAVE.` | past 50 |
//!
//! A database table gave the same: `REPEAT PRESELECT EACH Rec NO-LOCK: FIND NEXT
//! Rec NO-ERROR.` ran past 50 passes over five records, and without `NO-ERROR`
//! the loop ran 5.
//!
//! The last row shows that a test of `ERROR-STATUS` does not end the loop: the
//! end of the list is ENDKEY, which `ERROR-STATUS:ERROR` does not report. The
//! rule stays silent for it all the same, as for any loop that holds a way out
//! it cannot judge. Not reported:
//!
//! - a loop that holds a test of `AVAILABLE` for any record, a `LEAVE`,
//!   `RETURN`, `UNDO`, `QUIT`, `STOP` or `THROW`, a `WHILE` phrase, a test of
//!   `ERROR-STATUS`, a `FIND` of the same buffer with no `NO-ERROR`, or a call
//!   (`RUN`, a function or a method), which can raise;
//! - a `FIND NEXT` of a buffer that no `PRESELECT` around it names;
//! - a `FIND NEXT` in a `FOR EACH`, a `DO WHILE` or a counted `DO` inside the
//!   `REPEAT`: that loop ends its own way;
//! - a file the parser recovered from, or where an include did not arrive.

use oxabl_ast::{AstPools, FindType, HeaderStrength, Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_lexer::Kind;
use oxabl_semantic::AnalysisContext;

use super::DB014;
use super::handle_support::{quote, warning};
use super::syntactic::{Visitor, file_span, walk_block};

/// Kebab-case rule name.
pub const NAME: &str = "preselect-never-ends";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A REPEAT over a PRESELECT with FIND NEXT NO-ERROR and no way out: it never reaches the end of the list";

/// Entry point: analyse the file, then [`check_shared`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check_shared(program, ctx, &crate::RunShared::default())
}

/// The findings, over the analyses one registry run shares.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    if ctx.parse_recovered || !ctx.elided_includes.is_empty() {
        return Vec::new();
    }
    let mut file = File {
        pools: ctx.pools,
        blocks: Vec::new(),
        finds: Vec::new(),
    };
    walk_block(&mut file, ctx.pools, program);
    if !file.finds.iter().any(|f| f.next && f.no_error) {
        return Vec::new();
    }
    let mut out = Vec::new();
    for find in file.finds.iter().filter(|f| f.next && f.no_error) {
        let Some((repeat, preselect)) = file.endless(find) else {
            continue;
        };
        if file.has_way_out(ctx, shared, program, repeat, find) {
            continue;
        }
        let at = quote(ctx.source, find.span);
        let mut d = warning(
            ctx,
            DB014,
            format!(
                "`{at}` does not end this loop: at the end of the `PRESELECT` list it finds no \
                 record and raises nothing"
            ),
            "Write `FIND NEXT` with no `NO-ERROR`, which ends the loop at the end of the list, or \
             test `AVAILABLE` after it and `LEAVE`."
                .to_string(),
            find.span,
        );
        d.labels.push(Label {
            span: file_span(ctx, preselect),
            message: "the list of this `PRESELECT`".to_string(),
        });
        out.push(d);
    }
    out.sort_by_key(|d| d.span.span.start);
    out
}

/// A `DO`, `REPEAT` or `FOR EACH` block of the file.
struct Block {
    span: Span,
    /// The block repeats: it ends on its own terms.
    iterating: bool,
    /// A `REPEAT` with no `WHILE`.
    plain_repeat: bool,
    /// The records of its `PRESELECT` phrases: the name, folded and without its
    /// database, and where it is written.
    preselects: Vec<(String, Span)>,
}

/// A `FIND` of the file.
struct Find {
    span: Span,
    /// The buffer, folded and without its database.
    buffer: String,
    next: bool,
    no_error: bool,
}

struct File<'a> {
    pools: &'a AstPools,
    /// In source order, outer blocks first.
    blocks: Vec<Block>,
    finds: Vec<Find>,
}

/// The name without its database, folded.
fn table_of(name: &str) -> String {
    name.rsplit('.').next().unwrap_or(name).to_ascii_lowercase()
}

impl Visitor for File<'_> {
    fn statement(&mut self, stmt: &Statement) -> bool {
        let pools = self.pools;
        let preselects = |records| {
            pools
                .stmts
                .header_records(records)
                .iter()
                .filter(|r| r.strength == HeaderStrength::Preselect)
                .map(|r| (table_of(pools.ident(r.name)), r.name.span))
                .collect()
        };
        match &stmt.kind {
            StatementKind::Find {
                find_type,
                buffer,
                no_error,
                ..
            } => self.finds.push(Find {
                span: stmt.span,
                buffer: table_of(pools.ident(*buffer)),
                next: *find_type == FindType::Next,
                no_error: *no_error,
            }),
            StatementKind::Do {
                loop_var,
                while_condition,
                records,
                ..
            } => self.blocks.push(Block {
                span: stmt.span,
                iterating: loop_var.is_some() || while_condition.is_some(),
                plain_repeat: false,
                preselects: preselects(*records),
            }),
            StatementKind::Repeat {
                while_condition,
                records,
                ..
            } => self.blocks.push(Block {
                span: stmt.span,
                iterating: true,
                plain_repeat: while_condition.is_none(),
                preselects: preselects(*records),
            }),
            StatementKind::ForEach { .. } => self.blocks.push(Block {
                span: stmt.span,
                iterating: true,
                plain_repeat: false,
                preselects: Vec::new(),
            }),
            _ => {}
        }
        true
    }
}

impl File<'_> {
    /// The loop that `find` is in and where the `PRESELECT` of its buffer
    /// names it, when the innermost repeating block around it is a `REPEAT`
    /// with no `WHILE`, and it or a block around it preselects the buffer.
    fn endless(&self, find: &Find) -> Option<(&Block, Span)> {
        let around = |b: &&Block| b.span.start <= find.span.start && find.span.end <= b.span.end;
        let repeat = self.blocks.iter().filter(around).rfind(|b| b.iterating)?;
        if !repeat.plain_repeat {
            return None;
        }
        let preselect = self
            .blocks
            .iter()
            .filter(around)
            .flat_map(|b| &b.preselects)
            .find(|(name, _)| *name == find.buffer)?;
        Some((repeat, preselect.1))
    }

    /// Whether the loop holds a way out that the rule cannot judge.
    fn has_way_out(
        &self,
        ctx: &AnalysisContext,
        shared: &crate::RunShared,
        program: StmtList,
        repeat: &Block,
        find: &Find,
    ) -> bool {
        let inside = |at: u32| repeat.span.start <= at && at < repeat.span.end;
        let tokens = shared.tokens(ctx);
        let kinds = tokens.iter().any(|t| {
            inside(t.start)
                && matches!(
                    t.kind,
                    Kind::Leave
                        | Kind::KwReturn
                        | Kind::Undo
                        | Kind::Quit
                        | Kind::Stop
                        | Kind::Throw
                        | Kind::Available
                        | Kind::ErrorStatus
                        | Kind::KwWhile
                )
        });
        kinds
            || self
                .finds
                .iter()
                .any(|f| !f.no_error && f.buffer == find.buffer && inside(f.span.start))
            || shared
                .calls(program, ctx)
                .sites
                .iter()
                .any(|c| inside(c.at.start))
    }
}
