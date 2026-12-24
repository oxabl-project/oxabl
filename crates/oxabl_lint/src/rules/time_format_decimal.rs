//! `time-format-decimal` lint (PF010), group `strict.pitfalls`.
//!
//! Fires on `STRING(x, "HH:MM:SS")` when `x` is a `DECIMAL`.
//!
//! # Why
//!
//! The time formats take an `INTEGER` or an `INT64`. With a `DECIMAL`, error
//! 148 is raised at run time and the result is blank. On OpenEdge 12.8.9
//! `STRING(3661, "HH:MM:SS")` is `01:01:01`, but `STRING(d, "HH:MM:SS")` with
//! `d` a `DECIMAL` of 3661, `STRING(3661.0, "HH:MM:SS")` and `STRING(i / 1,
//! "HH:MM:SS")` with an `INTEGER` `i` give error 148, because the division
//! gives a `DECIMAL`.
//!
//! ```abl
//! DEFINE VARIABLE dSeconds AS DECIMAL NO-UNDO INITIAL 3661.
//! DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
//! cText = STRING(dSeconds, "HH:MM:SS").
//! ```
//!
//! Fixed: convert to `INTEGER`. `INTEGER` rounds, so use `TRUNCATE` first when
//! the seconds must be cut.
//!
//! ```abl
//! DEFINE VARIABLE dSeconds AS DECIMAL NO-UNDO INITIAL 3661.
//! DEFINE VARIABLE cText AS CHARACTER NO-UNDO.
//! cText = STRING(INTEGER(dSeconds), "HH:MM:SS").
//! ```
//!
//! # What is and is not reported
//!
//! The format is a string literal that starts with `HH:` in any letter case
//! (`HH:MM`, `HH:MM:SS`, `HH:MM AM`, `HH:MM:SS.SSS`, `hh:mm:ss` all failed on
//! OpenEdge), and the first argument is a `DECIMAL` for sure: a variable,
//! parameter or field of that type, a decimal literal, a division, or a sum
//! with a decimal. `DECIMAL(i)` is a case that the model does not type, so it is silent.
//!
//! Not reported: an `INTEGER` or an `INT64`, `INTEGER(...)` of a decimal,
//! `MODULO`, a type that oxabl does not know (the result of a function such as
//! `TRUNCATE` or `ROUND`, whose type the semantic model does not give), a format
//! that is not a literal, and another format.

use oxabl_ast::{Expression, ExpressionKind, Literal, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{AnalysisContext, PrimitiveTy, ResolvedType, Semantic};

use super::PF010;
use super::syntactic::file_span;
use crate::shared::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "time-format-decimal";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "STRING of a DECIMAL with a time format such as HH:MM:SS, which raises error 148";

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
    for &id in &shared.expressions(program, ctx).function_calls {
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
        let ExpressionKind::FunctionCall { name, arguments } = expr.kind else {
            return;
        };
        let (ctx, sem) = (self.ctx, self.sem);
        let pools = ctx.pools;
        if !pools.ident(name).eq_ignore_ascii_case("STRING") {
            return;
        }
        let &[value, format] = pools.exprs(arguments) else {
            return;
        };
        let ExpressionKind::Literal(Literal::String(format)) = &pools.expr(format).kind else {
            return;
        };
        let format = pools.name(format.value);
        if !format
            .get(..3)
            .is_some_and(|head| head.eq_ignore_ascii_case("HH:"))
        {
            return;
        }
        let value = pools.expr(value);
        let decimal = matches!(
            sem.types.get(value.id),
            Some(ResolvedType::Primitive(PrimitiveTy::Decimal))
        );
        if !decimal {
            return;
        }
        self.diags.push(
            Diagnostic::error(
                PF010,
                format!("a DECIMAL with the format `{format}` raises error 148 and gives a blank"),
                file_span(ctx, value.span),
            )
            .with_help(
                "Pass an INTEGER or an INT64: `INTEGER(x)` rounds, so write \
                 `INTEGER(TRUNCATE(x, 0))` to cut the fraction."
                    .to_string(),
            ),
        );
    }
}
