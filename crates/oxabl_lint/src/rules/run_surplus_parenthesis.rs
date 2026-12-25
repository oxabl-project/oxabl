//! `run-surplus-parenthesis` lint (PF004), group `strict.pitfalls`.
//!
//! Fires on a `RUN` whose argument list is followed by text that starts with
//! `)`.
//!
//! # Why
//!
//! The compiler takes the text after the argument list as compile-time
//! arguments, so `RUN abc("x"))).` compiles. On OpenEdge 12.8.9 the run of an
//! internal procedure then stops with error 5534, "Compile time arguments may
//! not be passed to an internal procedure", and nothing after it runs.
//!
//! An external program runs while its source is there, because compile-time
//! arguments make the session compile the source. With the r-code and no source,
//! as on a deployed system, the same `RUN` stops with error 14427, "Compile
//! arguments provided to the RUN statement, but could not find procedure"; the
//! `RUN` with balanced parentheses runs the r-code.
//!
//! ```abl
//! PROCEDURE greet:
//!     DEFINE INPUT PARAMETER cName AS CHARACTER NO-UNDO.
//!     MESSAGE "Hello" cName.
//! END PROCEDURE.
//! RUN greet("world")).
//! ```
//!
//! Fixed: the parentheses are balanced.
//!
//! ```abl
//! PROCEDURE greet:
//!     DEFINE INPUT PARAMETER cName AS CHARACTER NO-UNDO.
//!     MESSAGE "Hello" cName.
//! END PROCEDURE.
//! RUN greet("world").
//! ```
//!
//! # What is and is not reported
//!
//! The finding is on the first `)` of the statement that closes no `(` of it,
//! which is the one that follows the argument list. It holds for every form of
//! `RUN` (a name, a path, `VALUE(...)`, `PERSISTENT SET`, `NO-ERROR`). A `)` in
//! a string or a comment closes nothing and is not read.
//!
//! Not reported: real compile-time arguments (`RUN x.p ("a") arg1 arg2`), whose
//! text does not start with `)`, and a statement that text of the preprocessor
//! may change.

use oxabl_ast::{Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lexer::Kind;
use oxabl_semantic::{AnalysisContext, Semantic};

use crate::RunShared;

use super::PF004;
use super::pitfall_support::{may_differ, tokens_in};
use super::syntactic::{file_span, source_of};

/// Kebab-case rule name.
pub const NAME: &str = "run-surplus-parenthesis";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A RUN whose argument list is followed by a surplus `)`, which the compiler reads as a compile-time argument";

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
    let mut walker = Walker {
        ctx,
        diags: Vec::new(),
    };
    for stmt in shared.statement_lists(program, ctx).runs(ctx.pools) {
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
        if matches!(stmt.kind, StatementKind::Run { .. })
            && let Some(at) = self.surplus(stmt.span)
        {
            let ctx = self.ctx;
            self.diags.push(
                Diagnostic::error(
                    PF004,
                    "this `)` follows the argument list and is taken as a compile-time argument"
                        .to_string(),
                    file_span(ctx, at),
                )
                .with_help(
                    "Remove the surplus `)`. An internal procedure fails at run time with \
                     error 5534, and nothing after the RUN runs."
                        .to_string(),
                ),
            );
        }
    }
}

impl Walker<'_> {
    /// The first `)` of the statement that closes no `(` of it. The parser keeps
    /// the text after the argument list in no node, and a tail that holds no name
    /// is not kept at all, so the tokens are read.
    fn surplus(&self, span: Span) -> Option<Span> {
        let ctx = self.ctx;
        let text = source_of(ctx.source, span)?;
        if text.matches(')').count() <= text.matches('(').count() || may_differ(ctx, span) {
            return None;
        }
        let mut depth = 0u32;
        for token in tokens_in(ctx, span) {
            match token.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => match depth.checked_sub(1) {
                    Some(inner) => depth = inner,
                    None => {
                        return Some(Span {
                            start: token.start,
                            end: token.end,
                        });
                    }
                },
                _ => {}
            }
        }
        None
    }
}
