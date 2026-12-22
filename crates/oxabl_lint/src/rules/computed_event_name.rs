//! `computed-event-name` lint (CL012), group `strict.calls`.
//!
//! Fires on an event statement or a callback that names its procedure with an
//! expression: `SUBSCRIBE` with no string, `RUN-PROCEDURE` or `EVENT-PROCEDURE`
//! followed by anything but a string, and `SET-CALLBACK`,
//! `SET-CALLBACK-PROCEDURE`, `SET-READ-RESPONSE-PROCEDURE` and
//! `SET-CONNECT-PROCEDURE` whose name argument is not one string.
//!
//! The name can then be that of any procedure, so a rename of a procedure or a
//! function refuses. `PUBLISH` and `UNSUBSCRIBE` run nothing by their own
//! name, so they are not reported.
//!
//! The places come from [`FileCalls::blockers`](oxabl_index::calls::FileCalls),
//! the facts that the rename reads.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_index::calls::Cause;
use oxabl_semantic::{AnalysisContext, Semantic};

use super::CL012;
use super::syntactic::file_span;
use crate::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "computed-event-name";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.calls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "an event statement or a callback names its procedure with an expression";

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
            let Cause::ComputedName(word) = blocker.cause else {
                return None;
            };
            let message = format!(
                "`{word}` names its procedure with an expression, so any procedure can run"
            );
            Some(
                Diagnostic::warning(CL012, message, file_span(ctx, blocker.at)).with_help(
                    "Write the name as a string literal. While this is here, a rename of a \
                     procedure or a function refuses."
                        .to_string(),
                ),
            )
        })
        .collect()
}
