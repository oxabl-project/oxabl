//! `super-procedure` lint (CL014), group `rename`.
//!
//! Fires on `ADD-SUPER-PROCEDURE`. A super procedure can then supply a routine
//! that a program runs and does not declare, so a rename of a routine refuses
//! when a `RUN` of its name has no declaration in its program, or goes through
//! the handle of another program.
//!
//! The places come from [`FileCalls::blockers`](oxabl_index::calls::FileCalls),
//! the facts that the rename reads.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_index::calls::Cause;
use oxabl_semantic::{AnalysisContext, Semantic};

use super::CL014;
use super::syntactic::file_span;
use crate::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "super-procedure";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "rename";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "ADD-SUPER-PROCEDURE adds a procedure that supplies others at run time";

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
        .filter(|blocker| blocker.cause == Cause::AddSuperProcedure)
        .map(|blocker| {
            let message = "`ADD-SUPER-PROCEDURE` lets a super procedure supply a routine at run \
                           time";
            Diagnostic::warning(CL014, message.to_string(), file_span(ctx, blocker.at)).with_help(
                "A rename of a routine refuses when a `RUN` of its name has no declaration in \
                 its program. Run the routine `IN` a handle of the program that has it."
                    .to_string(),
            )
        })
        .collect()
}
