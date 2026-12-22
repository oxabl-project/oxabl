//! `class-buffer-moved` lint (DB008), group `strict.access`.
//!
//! Fires in a class on the read or write of a record that a method found in the
//! class default buffer, after a call that positions the same buffer.
//!
//! # Why
//!
//! A table name used without `DEFINE BUFFER` is the default buffer of the
//! class, which every method of the object shares. A called method that finds
//! into it leaves its own record there for the caller.
//!
//! ```abl
//! CLASS Pricing:
//!     METHOD PUBLIC VOID priceLast():
//!         FIND LAST OrderLine NO-LOCK NO-ERROR.
//!     END METHOD.
//!     METHOD PUBLIC VOID priceOrder():
//!         FOR EACH OrderLine NO-LOCK:
//!             priceLast().
//!             MESSAGE OrderLine.LineNum.  /* the last line, not this one */
//!         END.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! Fixed: each method has its own buffer.
//!
//! ```abl
//! CLASS Pricing:
//!     METHOD PUBLIC VOID priceLast():
//!         DEFINE BUFFER bLine FOR OrderLine.
//!         FIND LAST bLine NO-LOCK NO-ERROR.
//!     END METHOD.
//!     METHOD PUBLIC VOID priceOrder():
//!         FOR EACH OrderLine NO-LOCK:
//!             priceLast().
//!             MESSAGE OrderLine.LineNum.
//!         END.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! # What is and is not reported
//!
//! The method positions the buffer with a `FIND`, a `FOR`, a `CREATE` or an
//! `INSERT`, then calls a method of the same class that does so too, directly
//! or through up to sixteen levels of calls, and then names the buffer again.
//! One finding for each call, at the first such place.
//!
//! Not reported:
//!
//! - a buffer that a `DEFINE BUFFER` names, a temp-table, a buffer parameter;
//! - a call that leaves the class: another object, `SUPER:`, `RUN`, a method
//!   the class inherits, or a property. A base class and a subclass have
//!   separate default buffers;
//! - a callee that positions the buffer only when it holds no record, such as
//!   `IF NOT AVAILABLE OrderLine THEN FIND ...`, one that only reads the record
//!   again with `FIND CURRENT`, and one that reads `ROWID` or `RECID` of the
//!   buffer and so may find the record again;
//! - a caller that tests `AVAILABLE` after the call, or finds the buffer again
//!   first;
//! - a buffer that a query, a data source or a buffer handle of the class
//!   names, or that a trigger or a property accessor reads;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_semantic::AnalysisContext;

use super::DB008;
use super::handle_support::warning;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "class-buffer-moved";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A class default buffer used after a call of a method that positions it";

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
        .moved(shared.flow(program, ctx))
        .into_iter()
        .map(|moved| {
            let found = scopes.buffer(moved.buffer);
            let (name, buffer) = (&found.name, found.label());
            let method = &moved.method;
            let verb = if moved.written { "writes" } else { "reads" };
            let mut d = warning(
                ctx,
                DB008,
                format!(
                    "`{buffer}` is the class default buffer and `{method}` positions it, so \
                     this {verb} the record `{method}` left, not the one this method found"
                ),
                format!(
                    "Define a local buffer in each method (`DEFINE BUFFER b{name} FOR \
                     {buffer}.`)."
                ),
                moved.at,
            );
            d.labels.push(Label {
                span: file_span(ctx, moved.call),
                message: format!("`{method}` is called here"),
            });
            d.labels.push(Label {
                span: file_span(ctx, moved.positioned),
                message: "and positions the buffer here".to_string(),
            });
            d
        })
        .collect()
}
