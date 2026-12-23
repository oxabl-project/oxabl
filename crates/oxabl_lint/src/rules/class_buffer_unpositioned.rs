//! `class-buffer-unpositioned` lint (DB009), group `strict.access`.
//!
//! Fires in a method that tests `AVAILABLE` or reads a field of a class default
//! buffer before it positions the buffer.
//!
//! # Why
//!
//! The default buffer of a class keeps its record from one call to the next. A
//! method that reads it first answers from whatever an earlier call left, so
//! the result depends on the order of calls.
//!
//! ```abl
//! CLASS Lines:
//!     METHOD PUBLIC VOID load():
//!         FIND FIRST OrderLine NO-LOCK NO-ERROR.
//!     END METHOD.
//!     METHOD PUBLIC INTEGER lastLine():
//!         IF AVAILABLE OrderLine THEN RETURN OrderLine.LineNum.
//!         RETURN 0.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! Fixed: the method finds the record it answers with, into its own buffer.
//!
//! ```abl
//! CLASS Lines:
//!     METHOD PUBLIC VOID load():
//!         FIND FIRST OrderLine NO-LOCK NO-ERROR.
//!     END METHOD.
//!     METHOD PUBLIC INTEGER lastLine():
//!         DEFINE BUFFER bLine FOR OrderLine.
//!         FIND LAST bLine NO-LOCK NO-ERROR.
//!         IF AVAILABLE bLine THEN RETURN bLine.LineNum.
//!         RETURN 0.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! # What is and is not reported
//!
//! No path of the method to the read has positioned the buffer, and some method
//! or destructor of the class does position it. One finding for each buffer of
//! a method. A `DELETE` reads the record it removes, so a `DELETE` that comes
//! first is reported.
//!
//! Not reported:
//!
//! - a buffer that a `DEFINE BUFFER` names, a temp-table, a buffer parameter;
//! - a buffer that only a constructor positions, or that nothing in the class
//!   positions;
//! - a read after a `FIND`, `FOR`, `CREATE`, `INSERT`, `RELEASE` or `DELETE` on
//!   some path, or after a call of a method of the class that does one;
//! - a method that every call of it from the class makes with the buffer
//!   positioned: a helper that reads its caller's record;
//! - a method that reuses the record on purpose: an `IF` on `AVAILABLE` whose
//!   branches position the buffer, or a `FIND NEXT`, `PREV` or `CURRENT`;
//! - a constructor, a destructor, a trigger or a property accessor;
//! - after a call that can run other code of the object unnamed:
//!   `DYNAMIC-INVOKE`, `DYNAMIC-FUNCTION`, `PUBLISH`, `APPLY`, `WAIT-FOR`,
//!   `PROCESS EVENTS`, or `THIS-OBJECT` passed as a value;
//! - in a subclass, a buffer that an `OVERRIDE` method positions, since code of
//!   the superclass can call it at any time;
//! - a buffer that a query, a data source or a buffer handle of the class
//!   names, or that a trigger or a property accessor finds a record into;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_semantic::AnalysisContext;

use super::DB009;
use super::handle_support::warning;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "class-buffer-unpositioned";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A class default buffer tested or read before the method positions it";

/// Entry point: analyse the file, then [`check_shared`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check_shared(program, ctx, &crate::RunShared::default())
}

/// The findings, over the analyses one registry run shares.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    let Some(class) = shared.class_buffers(program, ctx) else {
        return Vec::new();
    };
    let scopes = shared.scopes(program, ctx);
    class
        .unpositioned(shared.flow(program, ctx), shared.statements(program, ctx))
        .into_iter()
        .map(|found| {
            let default = scopes.buffer(found.buffer);
            let (name, buffer) = (&default.name, default.label());
            let verb = if found.tested { "tested" } else { "read" };
            let mut d = warning(
                ctx,
                DB009,
                format!(
                    "`{buffer}` is {verb} before this method positions it; its record comes \
                     from an earlier call on this object"
                ),
                format!(
                    "Find the record in this method, into a local buffer (`DEFINE BUFFER \
                     b{name} FOR {buffer}.`)."
                ),
                found.at,
            );
            d.labels.push(Label {
                span: file_span(ctx, found.positioned),
                message: "the class default buffer is also positioned here".to_string(),
            });
            d
        })
        .collect()
}
