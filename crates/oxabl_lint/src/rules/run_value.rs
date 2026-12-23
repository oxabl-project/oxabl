//! `run-value` lint (CL001), group `strict.calls`.
//!
//! Fires on `RUN VALUE(expr)`: a `RUN` whose target is computed at run time.
//! That covers every spelling of the statement — `RUN VALUE(x) IN h`,
//! `PERSISTENT`, `ASYNCHRONOUS`, `ON SERVER`, `NO-ERROR` and arguments change
//! nothing about the target being dynamic.
//!
//! # Why
//!
//! A static `RUN prog.p` names its callee. A tool can resolve it over PROPATH,
//! check its parameters, and follow it when it asks what a procedure reads or
//! writes. `RUN VALUE(cProg)` names nothing: the callee is whatever the
//! variable holds when the line runs, so every analysis that crosses the call
//! has to give up. Code that is read by searching for a procedure name also
//! stops showing up in the results.
//!
//! ```abl
//! DEFINE VARIABLE cProg AS CHARACTER NO-UNDO.
//! cProg = "post-" + cKind + ".p".
//! RUN VALUE(cProg) (INPUT iOrder).
//! ```
//!
//! Fixed — the target is visible, and an unknown kind is an explicit case:
//!
//! ```abl
//! CASE cKind:
//!     WHEN "invoice" THEN RUN post-invoice.p (INPUT iOrder).
//!     WHEN "credit"  THEN RUN post-credit.p (INPUT iOrder).
//!     OTHERWISE UNDO, THROW NEW Progress.Lang.AppError("unknown kind", 1).
//! END CASE.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic per place that the rename of a routine counts as a `RUN` of
//! a computed program, anchored on the expression: `RUN VALUE`, a trigger's `PERSISTENT
//! RUN VALUE`, also in the `TRIGGERS:` of a widget `CREATE` and in an
//! `EDITING:` block, and `CREATE CALL`, which `dynamic-invoke` (CL002) reports
//! too. `RUN VALUE("prog.p")` names its callee, but a rename of a procedure
//! does not edit the string, so it is reported with a message of its own. A
//! static `RUN` is never reported, even when the handle is dynamic: the
//! *procedure* is still named. Dispatch through `DYNAMIC-FUNCTION` and the
//! other dynamic calls belongs to `dynamic-invoke` (CL002).
//!
//! The places come from [`FileCalls::blockers`](oxabl_index::calls::FileCalls),
//! the facts that the rename reads.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_index::calls::Cause;
use oxabl_semantic::{AnalysisContext, Semantic};

use super::CL001;
use super::syntactic::file_span;
use crate::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "run-value";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "RUN VALUE(...) calls a procedure chosen at run time";

/// [`check`] with nothing shared with other rules.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// Entry point.
pub fn check(
    program: StmtList,
    _sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    let blockers = &shared.calls(program, ctx).blockers;
    blockers
        .iter()
        .filter_map(|blocker| {
            let (message, help) = match blocker.cause {
                Cause::RunValue { literal: false } => (
                    "`RUN VALUE(...)` calls a procedure chosen at run time",
                    "Name the procedure in a static `RUN`, or choose between known procedures \
                     with a `CASE`, so analysis can follow the call.",
                ),
                Cause::RunValue { literal: true } => (
                    "`RUN VALUE` with a literal name is a static call written as a computed one",
                    "Write the name in a static `RUN`: a rename of a procedure does not edit the string.",
                ),
                Cause::CreateCall => (
                    "`CREATE CALL` runs a procedure chosen at run time",
                    "Name the procedure in a static `RUN`, so analysis can follow the call.",
                ),
                _ => return None,
            };
            Some(
                Diagnostic::warning(CL001, message.to_string(), file_span(ctx, blocker.at))
                    .with_help(help.to_string()),
            )
        })
        .collect()
}
