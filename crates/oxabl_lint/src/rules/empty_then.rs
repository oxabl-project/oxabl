//! `empty-then` lint (PF003), group `strict.pitfalls`.
//!
//! Fires on an `IF` whose `THEN` or `ELSE` has no statement after it and is
//! followed by `END`.
//!
//! # Why
//!
//! The compiler takes the `END` as the end of the enclosing block, not as the
//! end of the branch. On OpenEdge 12.8.9 `DO: IF i = 1 THEN END.` compiles, and
//! so do `ELSE END` and `IF i = 1 THEN END PROCEDURE.` in a procedure. The
//! statements that were meant for the branch, and every statement after the
//! `IF` in that block, are outside it.
//!
//! ```abl
//! DEFINE VARIABLE i AS INTEGER NO-UNDO.
//! DO:
//!     IF i = 1 THEN
//! END.
//! ```
//!
//! Fixed: the branch holds a statement.
//!
//! ```abl
//! DEFINE VARIABLE i AS INTEGER NO-UNDO.
//! DO:
//!     IF i = 1 THEN MESSAGE "one".
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! The finding is on the `THEN` or `ELSE`, with a label on the `END`.
//!
//! Not reported: an empty statement that the author wrote (`THEN .`), an empty
//! block (`THEN DO: END.`), a branch that holds a statement, a branch followed
//! by anything but `END`, text that the preprocessor may change, and a file the
//! parser had to recover from.

use oxabl_ast::{Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{AnalysisContext, Semantic};

use crate::RunShared;

use super::PF003;
use super::pitfall_support::may_differ;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "empty-then";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A THEN or ELSE with no statement, followed by END, which closes the enclosing block";

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// [`run`] over what a registry run shares.
pub(crate) fn check(
    program: StmtList,
    _sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    if ctx.parse_recovered {
        return Vec::new();
    }
    let mut walker = Walker {
        ctx,
        diags: Vec::new(),
    };
    for stmt in shared.statement_lists(program, ctx).ifs(ctx.pools) {
        walker.statement(stmt);
    }
    walker.diags
}

struct Walker<'a> {
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
}

impl Walker<'_> {
    fn statement(&mut self, stmt: &Statement) {
        if let StatementKind::If {
            then_branch,
            else_branch,
            ..
        } = &stmt.kind
        {
            for branch in [Some(*then_branch), *else_branch].into_iter().flatten() {
                self.branch(self.ctx.pools.stmt(branch));
            }
        }
    }
}

impl Walker<'_> {
    /// The parser gives a branch that `END` follows an empty statement at the
    /// `END`. A `.` that the author wrote is an empty statement too, but the
    /// word at its start is not `END`.
    fn branch(&mut self, branch: &Statement) {
        let at = branch.span.start;
        if !matches!(branch.kind, StatementKind::Empty) {
            return;
        }
        let source = self.ctx.source;
        let Some(end) = end_word_at(source, at) else {
            return;
        };
        let Some((keyword, name)) = keyword_before(source, at) else {
            return;
        };
        if may_differ(
            self.ctx,
            Span {
                start: keyword.start,
                end: end.end,
            },
        ) {
            return;
        }
        let ctx = self.ctx;
        self.diags.push(
            Diagnostic::warning(
                PF003,
                format!("nothing follows {name}: the END after it closes the enclosing block"),
                file_span(ctx, keyword),
            )
            .with_label(
                file_span(ctx, end),
                "this END ends the block that holds the IF".to_string(),
            )
            .with_help(
                "Write the statement of the branch. A branch that is empty on purpose is \
                 `DO: END.` or a lone period."
                    .to_string(),
            ),
        );
    }
}

/// The span of the word `END` that starts at `at`, after any white space.
fn end_word_at(source: &str, at: u32) -> Option<Span> {
    let rest = source.get(at as usize..)?;
    let skipped = rest.len() - rest.trim_start().len();
    let start = at + u32::try_from(skipped).ok()?;
    let end = start + 3;
    let word = source.get(start as usize..end as usize)?;
    let after = source.as_bytes().get(end as usize).copied();
    let is_word = word.eq_ignore_ascii_case("end") && !after.is_some_and(is_word_byte);
    is_word.then_some(Span { start, end })
}

/// The `THEN` or `ELSE` that ends just before `at`, with white space and block
/// comments between. A line comment in between is not read.
fn keyword_before(source: &str, at: u32) -> Option<(Span, &'static str)> {
    let bytes = source.as_bytes();
    let mut end = at as usize;
    loop {
        while end > 0 && bytes[end - 1].is_ascii_whitespace() {
            end -= 1;
        }
        if end >= 2 && &bytes[end - 2..end] == b"*/" {
            end = source[..end - 2].rfind("/*")?;
        } else {
            break;
        }
    }
    for (word, name) in [("then", "THEN"), ("else", "ELSE")] {
        let start = end.checked_sub(4)?;
        let spelled = source.get(start..end)?.eq_ignore_ascii_case(word);
        if spelled && (start == 0 || !is_word_byte(bytes[start - 1])) {
            let span = Span {
                start: u32::try_from(start).ok()?,
                end: u32::try_from(end).ok()?,
            };
            return Some((span, name));
        }
    }
    None
}

/// Whether `b` can be part of a word of ABL.
fn is_word_byte(b: u8) -> bool {
    b.is_ascii_alphanumeric() || b == b'-' || b == b'_'
}
