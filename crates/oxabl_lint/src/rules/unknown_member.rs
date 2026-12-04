//! `unknown-member` lint (CL007), group `strict.calls`.
//!
//! Fires on a member name that a built-in type does not have: no method,
//! property, event or enum member of the type or of its supertypes has it.
//!
//! # Why
//!
//! ```abl
//! DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
//! oErr = NEW Progress.Lang.AppError("Order not found", 0).
//! MESSAGE oErr:GetMesage(1).
//! ```
//!
//! `GetMesage` is a typing error. The call does not compile.
//!
//! Fixed:
//!
//! ```abl
//! DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.
//! oErr = NEW Progress.Lang.AppError("Order not found", 0).
//! MESSAGE oErr:GetMessage(1).
//! ```
//!
//! # What is and is not reported
//!
//! The members come from the catalog of the built-in classes
//! (`docs/design/builtin-classes.md`). The catalog can lack a member, so the
//! rule judges only a type that the catalog has whole: a type with a member
//! that the catalog could not read, a type that does not load, a generic type
//! and an enum whose members the catalog does not list are not judged. Only a
//! receiver whose type is the built-in type is judged, not a user class that
//! inherits one. A name that the type has in another namespace (a property
//! called as a method) or that its access hides is a name the type has, so it
//! is no finding of this rule. Nothing in an include analysed alone is
//! reported.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_semantic::{AnalysisContext, Semantic, builtin::Catalog, unknown_builtin_member};

use super::CL007;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "unknown-member";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A member name that a built-in type does not have";

/// Entry point.
///
/// Reads every expression of the parse, not a walk of the statements: a member name that no pass
/// reached has no reference, and so no finding.
pub fn run(_program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut diags: Vec<Diagnostic> = ctx
        .pools
        .exprs
        .iter()
        .filter_map(|expr| unknown_builtin_member(sem, ctx, expr))
        .map(|found| {
            let class = Catalog::shipped().ty(found.class).name();
            let name = &ctx.source[found.span.start as usize..found.span.end as usize];
            Diagnostic::warning(
                CL007,
                format!("built-in type `{class}` has no member `{name}`"),
                file_span(ctx, found.span),
            )
            .with_help("Check the name in the Progress documentation.".to_string())
        })
        .collect();
    diags.sort_by_key(|d| d.span.span.start);
    diags
}
