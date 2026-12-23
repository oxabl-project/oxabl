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
//! messages sees nothing. `RETURN ERROR NEW AppError("msg")` and `UNDO, THROW
//! NEW AppError("msg")` behave the same way.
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
//! Not reported: a file that reads `:ReturnValue` of an error, because the
//! one-argument constructor then does what the author wants; the constructor
//! with two arguments; a subclass of `AppError`, whose constructor can call
//! `SUPER` as it likes; an argument of another type.

use oxabl_ast::{Expression, ExpressionKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{
    AnalysisContext, PrimitiveTy, Resolution, ResolvedType, Semantic, builtin::Catalog,
};

use super::PF005;
use super::syntactic::{Visitor, file_span, walk_block};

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
    let mut walker = Walker {
        sem,
        ctx,
        diags: Vec::new(),
        reads_return_value: None,
    };
    walk_block(&mut walker, ctx.pools, program);
    walker.diags
}

struct Walker<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
    /// Whether the file reads `:ReturnValue`, found on the first candidate.
    reads_return_value: Option<bool>,
}

impl Visitor for Walker<'_> {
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

/// Whether `source` has the word `ReturnValue` after a colon, in any letter
/// case. A match in a string or a comment counts too, which keeps the rule
/// silent when in doubt.
fn reads_return_value(source: &str) -> bool {
    const WORD: &[u8] = b"returnvalue";
    let bytes = source.as_bytes();
    bytes.windows(WORD.len() + 1).enumerate().any(|(at, w)| {
        at > 0
            && bytes[at - 1] == b':'
            && w[..WORD.len()].eq_ignore_ascii_case(WORD)
            && !(w[WORD.len()].is_ascii_alphanumeric() || matches!(w[WORD.len()], b'-' | b'_'))
    })
}
