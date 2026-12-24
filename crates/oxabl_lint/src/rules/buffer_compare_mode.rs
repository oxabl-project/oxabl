//! `buffer-compare-mode` lint (PF006), group `strict.pitfalls`.
//!
//! Fires on `BUFFER-COMPARE` with a string literal in the place of the mode that
//! is none of the modes.
//!
//! # Why
//!
//! The method is `BUFFER-COMPARE(source [, mode [, except [, pairs [,
//! no-lobs]]]])`. The mode comes before the list of fields to leave out. On
//! OpenEdge 12.8.9, `BUFFER a:BUFFER-COMPARE(BUFFER b:HANDLE, "k")` takes `"k"`
//! as the mode, writes message 20921 and returns NO for two records that differ
//! only in `k`. With `"case-sensitive"`, `?` or `""` before the list, it returns
//! YES.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttA NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER.
//! DEFINE TEMP-TABLE ttB NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER.
//! DEFINE VARIABLE lSame AS LOGICAL NO-UNDO.
//! lSame = BUFFER ttA:BUFFER-COMPARE(BUFFER ttB:HANDLE, "k").
//! ```
//!
//! Fixed: the mode first, then the list of fields to leave out.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttA NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER.
//! DEFINE TEMP-TABLE ttB NO-UNDO FIELD k AS INTEGER FIELD v AS CHARACTER.
//! DEFINE VARIABLE lSame AS LOGICAL NO-UNDO.
//! lSame = BUFFER ttA:BUFFER-COMPARE(BUFFER ttB:HANDLE, ?, "k").
//! ```
//!
//! # What is and is not reported
//!
//! The method is `BUFFER-COMPARE` of a buffer or a `HANDLE`, and the second
//! argument is a string literal that is none of `binary` and `case-sensitive`
//! (in any letter case) and not the empty string. A blank text such as `" "` is
//! reported, as the compiler gives message 20921 for it.
//!
//! Not reported: `?`, the empty string, `binary`, `case-sensitive`, a mode that
//! is not a literal, a call with fewer than two arguments, and a receiver of
//! another type.

use oxabl_ast::{Expression, ExpressionKind, Literal, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{AnalysisContext, PrimitiveTy, ResolvedType, Semantic};

use super::PF006;
use super::syntactic::file_span;
use crate::shared::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "buffer-compare-mode";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "BUFFER-COMPARE with a string that is no mode in the place of the mode, such as the list of fields to leave out";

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
    };
    for &id in &shared.expressions(program, ctx).method_calls {
        walker.expression(ctx.pools.expr(id));
    }
    walker.diags
}

struct Walker<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
}

impl Walker<'_> {
    fn expression(&mut self, expr: &Expression) {
        let ExpressionKind::MethodCall {
            object,
            method,
            arguments,
        } = expr.kind
        else {
            return;
        };
        let (ctx, sem) = (self.ctx, self.sem);
        let pools = ctx.pools;
        if !pools.ident(method).eq_ignore_ascii_case("BUFFER-COMPARE") {
            return;
        }
        let Some(&mode_id) = pools.exprs(arguments).get(1) else {
            return;
        };
        let mode = pools.expr(mode_id);
        let ExpressionKind::Literal(Literal::String(text)) = &mode.kind else {
            return;
        };
        let value = pools.name(text.value);
        let is_mode = value.is_empty()
            || value.eq_ignore_ascii_case("binary")
            || value.eq_ignore_ascii_case("case-sensitive");
        let receiver = matches!(
            sem.types.get(pools.expr(object).id),
            Some(ResolvedType::Primitive(PrimitiveTy::Handle) | ResolvedType::Buffer(_))
        );
        if is_mode || !receiver {
            return;
        }
        self.diags.push(
            Diagnostic::warning(
                PF006,
                format!(
                    "`\"{value}\"` is no mode of BUFFER-COMPARE: it stands where the mode goes"
                ),
                file_span(ctx, mode.span),
            )
            .with_help(
                "The mode comes first: `binary`, `case-sensitive`, `?` or an empty string. Write \
                 the list of fields to leave out after it."
                    .to_string(),
            ),
        );
    }
}
