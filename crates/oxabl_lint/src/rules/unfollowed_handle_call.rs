//! `unfollowed-handle-call` lint (CL013), group `strict.calls`.
//!
//! Fires on a call that runs a procedure or a function in a program that oxabl
//! cannot name:
//!
//! - `RUN name IN handle`, also as a trigger's `PERSISTENT RUN`, unless every
//!   write of the handle is `RUN program PERSISTENT SET` of one program, or the
//!   handle is `THIS-PROCEDURE`;
//! - a call of a routine declared `IN handle` or `IN SUPER`;
//! - `RUN SUPER` and `SUPER(...)` outside a class;
//! - the first call past [`MAX_SITES`](oxabl_index::calls::MAX_SITES).
//!
//! A rename refuses while such a call is there: the call with a name blocks the
//! rename of routines of that name, and the others block every routine.
//!
//! The answer needs the whole compilation unit, because the includer can
//! declare and set the handle. So an include that is checked alone is not
//! judged, and a finding in an include is reported at its `{...}` site.
//!
//! The places come from [`FileCalls::blockers`](oxabl_index::calls::FileCalls),
//! the facts that the rename reads.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_index::calls::Cause;
use oxabl_semantic::{AnalysisContext, Semantic};

use super::CL013;
use super::syntactic::file_span;
use crate::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "unfollowed-handle-call";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "a call through a handle that oxabl cannot follow, or a call of a super procedure";

const EVERY_ROUTINE: &str = "While this is here, a rename of a procedure or a function refuses.";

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
            let (message, help) = match &blocker.cause {
                Cause::Unfollowed(name) => (
                    format!("oxabl cannot find which program runs this call of `{name}`"),
                    format!(
                        "A rename of `{name}` refuses while this call is here. oxabl follows a \
                         handle that only `RUN program PERSISTENT SET` of one program sets."
                    ),
                ),
                Cause::Super => (
                    "this calls a super procedure that is chosen at run time".to_string(),
                    EVERY_ROUTINE.to_string(),
                ),
                Cause::TooManyCalls => (
                    "this file makes more calls than oxabl follows: this one and the calls \
                     after it are not followed"
                        .to_string(),
                    format!("Split the file. {EVERY_ROUTINE}"),
                ),
                _ => return None,
            };
            Some(Diagnostic::warning(CL013, message, file_span(ctx, blocker.at)).with_help(help))
        })
        .collect()
}
