//! `set-parameter-output` lint (PF007), group `strict.pitfalls`.
//!
//! Fires on `SET-PARAMETER` of a `CALL` object with the mode `OUTPUT` or
//! `INPUT-OUTPUT` and a value that is no variable: an attribute such as
//! `TEMP-TABLE tt:HANDLE`, a member of an object, a method call, a literal or a
//! function call.
//!
//! # Why
//!
//! An output parameter needs a place to write to. On OpenEdge 12.8.9,
//! `h:SET-PARAMETER(1, "TABLE-HANDLE", "OUTPUT", TEMP-TABLE tt:HANDLE)` fails
//! with error 12777 at run time, while the same call with the handle in a
//! variable works. A literal or a function call as the value fails with error
//! 10060.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttResult NO-UNDO FIELD k AS INTEGER.
//! DEFINE VARIABLE hCall AS HANDLE NO-UNDO.
//! CREATE CALL hCall.
//! hCall:CALL-NAME = "load.p".
//! hCall:NUM-PARAMETERS = 1.
//! hCall:SET-PARAMETER(1, "TABLE-HANDLE", "OUTPUT", TEMP-TABLE ttResult:HANDLE).
//! ```
//!
//! Fixed: the handle goes in a variable first.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttResult NO-UNDO FIELD k AS INTEGER.
//! DEFINE VARIABLE hCall AS HANDLE NO-UNDO.
//! DEFINE VARIABLE hResult AS HANDLE NO-UNDO.
//! hResult = TEMP-TABLE ttResult:HANDLE.
//! CREATE CALL hCall.
//! hCall:CALL-NAME = "load.p".
//! hCall:NUM-PARAMETERS = 1.
//! hCall:SET-PARAMETER(1, "TABLE-HANDLE", "OUTPUT", hResult).
//! ```
//!
//! # What is and is not reported
//!
//! The mode is the literal `OUTPUT` or `INPUT-OUTPUT` in any letter case, and
//! the value is one of:
//!
//! - an attribute or member of something (`x:HANDLE`, `hq:NAME`, `o:Prop`),
//!   other than `:BUFFER-VALUE`, error 12777;
//! - a method call (`o:Get()`), error 12777;
//! - a literal (also a negative number or `?`), a function call or a sum,
//!   error 10060.
//!
//! Not reported: a variable, a field, an array element, `h::field`, a
//! `:BUFFER-VALUE`, the mode `INPUT`, a mode that is not a literal, and the
//! method `SetParameter` of a class, which has no hyphen and is another method.

use oxabl_ast::{Expression, ExpressionKind, Literal, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{AnalysisContext, Semantic};

use super::PF007;
use super::syntactic::file_span;
use crate::shared::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "set-parameter-output";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
/// One-line description for listings.
pub const DESCRIPTION: &str = "SET-PARAMETER of a CALL object with mode OUTPUT or INPUT-OUTPUT and a value that is no variable";

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// [`run`] with the expression index that the run shares.
pub fn check(
    program: StmtList,
    _sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    let mut walker = Walker {
        ctx,
        diags: Vec::new(),
    };
    for &id in &shared.expressions(program, ctx).method_calls {
        walker.expression(ctx.pools.expr(id));
    }
    walker.diags
}

struct Walker<'a> {
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
}

impl Walker<'_> {
    fn expression(&mut self, expr: &Expression) {
        let ExpressionKind::MethodCall {
            method, arguments, ..
        } = expr.kind
        else {
            return;
        };
        let ctx = self.ctx;
        let pools = ctx.pools;
        if !pools.ident(method).eq_ignore_ascii_case("SET-PARAMETER") {
            return;
        }
        let &[_, _, mode, value, ..] = pools.exprs(arguments) else {
            return;
        };
        let ExpressionKind::Literal(Literal::String(mode)) = &pools.expr(mode).kind else {
            return;
        };
        let mode = pools.name(mode.value);
        if !(mode.eq_ignore_ascii_case("OUTPUT") || mode.eq_ignore_ascii_case("INPUT-OUTPUT")) {
            return;
        }
        let value = pools.expr(value);
        let (message, help) = match &value.kind {
            // `h::field` has the member after two colons and works.
            ExpressionKind::MemberAccess { object, member }
                if !pools.ident(*member).eq_ignore_ascii_case("BUFFER-VALUE")
                    && !double_colon(
                        ctx.source,
                        pools.expr(*object).span.end,
                        member.span.start,
                    ) =>
            {
                (
                    "an attribute or a member cannot be an OUTPUT argument of SET-PARAMETER: it fails with error 12777",
                    "Assign the value to a variable first and pass the variable.",
                )
            }
            ExpressionKind::MethodCall { method: member, .. }
                if !pools.ident(*member).eq_ignore_ascii_case("BUFFER-VALUE") =>
            {
                (
                    "an attribute or a member cannot be an OUTPUT argument of SET-PARAMETER: it fails with error 12777",
                    "Assign the value to a variable first and pass the variable.",
                )
            }
            ExpressionKind::Literal(_)
            | ExpressionKind::FunctionCall { .. }
            | ExpressionKind::Add(..) => (
                "a value that is no variable cannot be an OUTPUT argument of SET-PARAMETER: it fails with error 10060",
                "Pass a variable that receives the output.",
            ),
            ExpressionKind::Negate(inner)
                if matches!(pools.expr(*inner).kind, ExpressionKind::Literal(_)) =>
            {
                (
                    "a value that is no variable cannot be an OUTPUT argument of SET-PARAMETER: it fails with error 10060",
                    "Pass a variable that receives the output.",
                )
            }
            _ => return,
        };
        self.diags.push(
            Diagnostic::error(PF007, message.to_string(), file_span(ctx, value.span))
                .with_help(help.to_string()),
        );
    }
}

/// Whether the text between the object and the member holds two colons.
fn double_colon(source: &str, from: u32, to: u32) -> bool {
    source
        .get(from as usize..to as usize)
        .is_some_and(|between| between.contains("::"))
}
