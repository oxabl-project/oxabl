//! `json-write-output` lint (PF002), group `strict.pitfalls`.
//!
//! Fires on `Write(OUTPUT lc)` of a JSON object, array or construct, with a
//! `LONGCHAR` as the first argument.
//!
//! # Why
//!
//! The `OUTPUT` form of `Write` fails for a long document. On OpenEdge 12.8.9 a
//! document of 100,904 characters gives error 9324, and the `LONGCHAR` stays
//! empty. `Write(lc)` and `Write(INPUT-OUTPUT lc)` write all of it, so the code
//! works on small test data and fails in production.
//!
//! ```abl
//! USING Progress.Json.ObjectModel.*.
//! DEFINE VARIABLE oDoc AS JsonObject NO-UNDO.
//! DEFINE VARIABLE lcJson AS LONGCHAR NO-UNDO.
//! oDoc = NEW JsonObject().
//! oDoc:Write(OUTPUT lcJson).
//! ```
//!
//! Fixed: no mode, or `INPUT-OUTPUT`.
//!
//! ```abl
//! USING Progress.Json.ObjectModel.*.
//! DEFINE VARIABLE oDoc AS JsonObject NO-UNDO.
//! DEFINE VARIABLE lcJson AS LONGCHAR NO-UNDO.
//! oDoc = NEW JsonObject().
//! oDoc:Write(lcJson).
//! ```
//!
//! # What is and is not reported
//!
//! The receiver has the static type `JsonObject`, `JsonArray` or
//! `JsonConstruct`, the method is `Write`, and the first argument is written
//! `OUTPUT` and is a `LONGCHAR`. Further arguments do not matter.
//!
//! Not reported: `Write` with no mode or with `INPUT-OUTPUT`, `WriteFile`,
//! `WriteStream`, an `OUTPUT` argument of type `CHARACTER`, and a receiver
//! whose type is not one of the three (a handle, a class of the workspace, a
//! type that oxabl does not know).

use oxabl_ast::{Expression, ExpressionKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{AnalysisContext, PrimitiveTy, ResolvedType, Semantic};

use super::PF002;
use super::pitfall_support::builtin_class_of;
use super::syntactic::file_span;
use crate::shared::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "json-write-output";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "Write(OUTPUT lc) of a JsonObject, JsonArray or JsonConstruct, which fails for a long document";

/// The classes that have the `Write` method of the finding.
const RECEIVERS: [&str; 3] = [
    "Progress.Json.ObjectModel.JsonObject",
    "Progress.Json.ObjectModel.JsonArray",
    "Progress.Json.ObjectModel.JsonConstruct",
];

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
        if !pools.ident(method).eq_ignore_ascii_case("Write") {
            return;
        }
        let Some(&first_id) = pools.exprs(arguments).first() else {
            return;
        };
        let first = pools.expr(first_id);
        let output = pools
            .argument_mode(first_id)
            .is_some_and(|m| matches!(m, oxabl_ast::ParameterDirection::Output));
        let longchar = matches!(
            sem.types.get(first.id),
            Some(ResolvedType::Primitive(PrimitiveTy::Longchar))
        );
        let receiver = builtin_class_of(sem, pools.expr(object).id)
            .is_some_and(|name| RECEIVERS.iter().any(|r| r.eq_ignore_ascii_case(name)));
        if output && longchar && receiver {
            self.diags.push(
                Diagnostic::warning(
                    PF002,
                    "`Write(OUTPUT ...)` fails with error 9324 when the document is long"
                        .to_string(),
                    file_span(ctx, first.span),
                )
                .with_help(
                    "Write the argument with no mode, or as `INPUT-OUTPUT`: both write the whole \
                     document."
                        .to_string(),
                ),
            );
        }
    }
}
