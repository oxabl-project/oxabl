//! `app-error-without-number` lint (PF005), group `strict.pitfalls`.
//!
//! Fires on `NEW Progress.Lang.AppError("msg")`, the constructor with one
//! `CHARACTER` argument.
//!
//! # Why
//!
//! That constructor sets `ReturnValue` and no message. On OpenEdge 12.8.9
//! `NumMessages` is 0 and `GetMessage(1)` is empty, while `NEW AppError("msg",
//! 1)` gives `NumMessages` 1 and `GetMessage(1)` `msg`. A handler that reads the
//! messages sees nothing. `UNDO, THROW NEW AppError("msg")` behaves the same
//! way, and the caller of the routine has `ERROR-STATUS:ERROR` no and
//! `NumMessages` 0. An error that nobody catches (`BLOCK-LEVEL ON ERROR UNDO,
//! THROW` and `RUN p`) ended the program with no text on the screen, while
//! `NEW AppError("with number", 1)` printed its text.
//!
//! ```abl
//! DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
//! oErr = NEW Progress.Lang.AppError("Order not found").
//! MESSAGE oErr:GetMessage(1).
//! ```
//!
//! Fixed: the second argument makes the text a message.
//!
//! ```abl
//! DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
//! oErr = NEW Progress.Lang.AppError("Order not found", 0).
//! MESSAGE oErr:GetMessage(1).
//! ```
//!
//! # What is and is not reported
//!
//! The class is `Progress.Lang.AppError` for sure (also through `USING`), there
//! is one argument, and its type is `CHARACTER`.
//!
//! Not reported: `RETURN ERROR NEW AppError("msg")`, where the caller has
//! `ERROR-STATUS:ERROR` yes, `NumMessages` 0 and `RETURN-VALUE` the text, which is
//! how the caller is meant to read it; a file that reads `:ReturnValue` of an
//! error or the function `RETURN-VALUE`, because the one-argument constructor
//! then does what the author wants; the constructor
//! with two arguments; a subclass of `AppError`, whose constructor can call
//! `SUPER` as it likes; an argument of another type.

use oxabl_ast::{Expression, ExpressionKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{
    AnalysisContext, PrimitiveTy, Resolution, ResolvedType, Semantic, builtin::Catalog,
};

use super::PF005;
use super::pitfall_support::{holds_word, occurrences};
use super::syntactic::file_span;
use crate::shared::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "app-error-without-number";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Info;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "NEW AppError(\"msg\") with one argument, which sets ReturnValue and no message";

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// [`run`] with the expression index that the run shares.
pub fn check(
    program: StmtList,
    sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    let mut walker = Walker {
        sem,
        ctx,
        diags: Vec::new(),
        reads_return_value: None,
    };
    for &id in &shared.expressions(program, ctx).news {
        walker.expression(ctx.pools.expr(id));
    }
    walker.diags
}

struct Walker<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
    /// Whether the file reads `:ReturnValue`, found on the first candidate.
    reads_return_value: Option<bool>,
}

impl Walker<'_> {
    fn expression(&mut self, expr: &Expression) {
        let ExpressionKind::New { arguments, .. } = expr.kind else {
            return;
        };
        let (ctx, sem) = (self.ctx, self.sem);
        let pools = ctx.pools;
        let &[argument] = pools.exprs(arguments) else {
            return;
        };
        let character = matches!(
            sem.types.get(pools.expr(argument).id),
            Some(ResolvedType::Primitive(PrimitiveTy::Character))
        );
        let app_error = match sem.references.get(expr.id) {
            Some(Resolution::Resolved(class)) => sem
                .symbols
                .builtin_class(*class)
                .is_some_and(|ty| Catalog::shipped().ty(ty).name() == "Progress.Lang.AppError"),
            _ => false,
        };
        if !character || !app_error {
            return;
        }
        let source = ctx.source;
        // `RETURN ERROR NEW AppError(x)` sets the error status of the caller and
        // its `RETURN-VALUE` to the text: the one-argument form is how the
        // caller is meant to read it.
        if after_return_error(source, expr.span.start) {
            return;
        }
        if *self
            .reads_return_value
            .get_or_insert_with(|| reads_return_value(source))
        {
            return;
        }
        self.diags.push(
            Diagnostic::info(
                PF005,
                "`NEW AppError` with one argument sets `ReturnValue` and no message".to_string(),
                file_span(ctx, expr.span),
            )
            .with_help(
                "A handler that reads `GetMessage(1)` or `NumMessages` sees nothing. Pass a \
                 message number as the second argument."
                    .to_string(),
            ),
        );
    }
}

/// Whether the text before `at` ends with `RETURN ERROR`, with white space
/// between the words.
fn after_return_error(source: &str, at: u32) -> bool {
    let Some(before) = source.get(..at as usize) else {
        return false;
    };
    let word_before = |text: &str, word: &str| -> Option<usize> {
        let text = text.trim_end();
        let start = text.len().checked_sub(word.len())?;
        let spelled = text.get(start..)?.eq_ignore_ascii_case(word);
        let boundary = !text.as_bytes()[..start]
            .last()
            .is_some_and(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_'));
        (spelled && boundary).then_some(start)
    };
    word_before(before, "error")
        .and_then(|start| word_before(&before[..start], "return"))
        .is_some()
}

/// Whether `source` reads the return value of an error: the word `ReturnValue`
/// after a colon, in any letter case, or the function `RETURN-VALUE`, which the
/// caller of a routine that ends with an error reads. A match in a string or a
/// comment counts too, which keeps the rule silent when in doubt.
fn reads_return_value(source: &str) -> bool {
    const WORD: &[u8] = b"returnvalue";
    let bytes = source.as_bytes();
    occurrences(bytes, WORD).any(|at| {
        at > 0
            && bytes[at - 1] == b':'
            && bytes
                .get(at + WORD.len())
                .is_some_and(|&b| !(b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_')))
    }) || holds_word(source, "return-value")
}
