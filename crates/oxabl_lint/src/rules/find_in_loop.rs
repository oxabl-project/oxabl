//! `find-in-loop` lint (DB001), group `strict.access`.
//!
//! Fires on a `FIND` or `CAN-FIND` of a database table that runs once per row
//! of a record loop of its routine (a `FOR EACH` block, or a `REPEAT` or
//! `DO WHILE` block that `GET NEXT` or `FIND NEXT` drives), and once per
//! iteration of a counted loop (`DO` or `REPEAT` `i = a TO b`) whose counter
//! the search uses.
//!
//! # Why
//!
//! Each `FIND` is a request to the database: one per row of the loop. A loop
//! over a thousand orders that finds each order's customer makes a thousand
//! and one requests (N+1). A join in the loop's own query lets the
//! database find both records in one pass, and a client-server client fetch
//! them in fewer messages.
//!
//! ```abl
//! FOR EACH Order NO-LOCK:
//!     FIND Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK NO-ERROR.
//!     DISPLAY Order.OrderNum Customer.Name.
//! END.
//! ```
//!
//! Fixed:
//!
//! ```abl
//! FOR EACH Order NO-LOCK,
//!     FIRST Customer WHERE Customer.CustNum = Order.CustNum NO-LOCK:
//!     DISPLAY Order.OrderNum Customer.Name.
//! END.
//! ```
//!
//! A join drops the rows that have no match; `OUTER-JOIN` keeps them.
//!
//! The finding says which kind of search it is, when `oxabl_effects` can tell
//! (`Effect::loop_key`), since the two need different fixes:
//!
//! - **invariant**: the search names nothing that the loop changes, the loop
//!   does not write the table or move the buffer, the read takes no lock and
//!   the loop calls nothing. Read the record once before the loop;
//! - **keyed on a row**: the key uses a record the loop reads, or the counter.
//!   The message names it (`` keyed on `OrderLine.ItemNum` ``).
//!
//! # What is and is not reported
//!
//! One diagnostic per `FIND` or `CAN-FIND`, naming the innermost such loop
//! around it. The model is the access shape of `oxabl_effects`
//! (`docs/design/strict-analysis-open-questions.md`, section 8.3).
//!
//! Not reported:
//!
//! - a read of a temp-table, or of a table the loaded schema does not have
//!   (with no schema, nothing is reported);
//! - `FIND NEXT` or `FIND PREV` that drives its own loop, `FIND CURRENT`,
//!   which reads the record already in the buffer again, and a `FIND` by
//!   `ROWID` or `RECID` of a record the program holds, which fetches it
//!   again, mostly to lock it (`lock-upgrade-in-loop`, LK003). A `FIND` whose
//!   `RECID` is a field of another table (`WHERE RECID(b) = a.b-recid`) is
//!   reported: it follows a stored reference, as a join does;
//! - a `CAN-FIND` in the header of the loop (its `WHERE`), which the scope
//!   model places in the block around the loop;
//! - a read in another routine that the loop calls (`RUN`, a function): the
//!   transitive summaries that would show it are a later slice;
//! - a counted loop whose counter the `WHERE` does not use (a retry loop asks
//!   for the same record again), also when the loop derives another variable
//!   from the counter and searches by that;
//! - a counted loop whose constant bounds allow one pass at most;
//! - a `DO WHILE` or `REPEAT` with no counter that drives no query, and
//!   `FOR FIRST` / `FOR LAST`, which read one record;
//! - a table that a base class the index cannot read may shadow with a
//!   temp-table or buffer of the same name;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! # Include files
//!
//! A finding in an include is reported in the include when the include alone
//! shows it, else at the `{...}` site in the including file.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::{Access, FileEffects, LoopKey, Op, RowidKey};
use oxabl_scope::{FileScopes, ReadKind, Table};
use oxabl_semantic::AnalysisContext;

use super::DB001;
use super::handle_support::{quote, warning};
use super::lock_support::{Unread, describe_block, not_judged};

/// Kebab-case rule name.
pub const NAME: &str = "find-in-loop";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A FIND or CAN-FIND that runs once per row of a FOR EACH, query or counted loop (N+1)";

/// Entry point: analyse the file, then [`check`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    let shared = crate::RunShared::default();
    check(
        shared.effects(program, ctx),
        shared.scopes(program, ctx),
        program,
        ctx,
    )
}

/// The findings over an analysed file.
pub fn check(
    effects: &FileEffects,
    scopes: &FileScopes,
    _program: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    if not_judged(scopes, ctx) {
        return Vec::new();
    }
    let unread = Unread::of(scopes);
    let mut diags = Vec::new();
    for e in effects.effects() {
        // The table may be a temp-table that an unread base class defines.
        if unread.effect(scopes, e) {
            continue;
        }
        let (Op::Read, Some(kind @ (ReadKind::Find | ReadKind::CanFind)), Some(lp)) =
            (e.op, e.read, e.per_row_of)
        else {
            continue;
        };
        // FIND CURRENT does not search; a find by ROWID fetches one known
        // record, mostly to lock it again (LK003). A find whose record id is a
        // field of another table follows a reference: it is a join.
        if matches!(e.access, None | Some(Access::Rowid(RowidKey::Record)))
            || !matches!(e.table, Table::Database(_))
        {
            continue;
        }
        let unit = scopes.unit(e.unit);
        let form = match kind {
            ReadKind::CanFind => "`CAN-FIND`",
            _ => "`FIND`",
        };
        let what = match kind {
            ReadKind::CanFind => "an existence check",
            _ => "a database request",
        };
        let each = if e.counted_loop { "iteration" } else { "row" };
        let head = format!(
            "{form} of `{}` runs once per {each} of {}",
            quote(ctx.source, e.at),
            describe_block(ctx.source, unit, lp),
        );
        let (message, help) = match &e.loop_key {
            Some(LoopKey::Invariant) => (
                format!(
                    "{head}, but its key does not depend on any {each} of the loop: \
                     {what} repeated for every {each}"
                ),
                "Read the record once before the loop.",
            ),
            key => {
                let keyed = match key {
                    Some(LoopKey::Row(names)) => format!("keyed on `{}`, ", names.join("`, `")),
                    _ => String::new(),
                };
                let help = if e.counted_loop {
                    "Read the whole range with one `FOR EACH` before the loop, or load the \
                     records into a temp-table once and search that."
                } else if key.is_some() {
                    "Join the table into the loop's query (`FOR EACH a NO-LOCK, FIRST b \
                     WHERE ... NO-LOCK:`; `OUTER-JOIN` keeps rows with no match), or load the \
                     records into a temp-table once and search that."
                } else {
                    "Join the table into the loop's query (`FOR EACH a NO-LOCK, FIRST b \
                     WHERE ... NO-LOCK:`; `OUTER-JOIN` keeps rows with no match), or read it \
                     once before the loop when it does not depend on the row."
                };
                (
                    format!("{head}: {keyed}{what} for every {each} (N+1)"),
                    help,
                )
            }
        };
        diags.push(warning(ctx, DB001, message, help.to_string(), e.at));
    }
    diags
}
