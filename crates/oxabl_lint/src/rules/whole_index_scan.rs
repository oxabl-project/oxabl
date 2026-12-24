//! `whole-index-scan` lint (DB002), group `strict.access`.
//!
//! Fires on a search of a database table that has a condition, when no
//! condition brackets the index the compiler is expected to use: the search
//! reads every entry of the index (XREF `WHOLE-INDEX`) and tests the condition
//! on each record.
//!
//! # Why
//!
//! A bracket is an equality match on the leading components of an index, or a
//! range match on the next one. Without it the database reads the index from
//! end to end, so the cost grows with the table and not with the answer. A
//! condition on a field no index starts with is the usual cause.
//!
//! ```abl
//! FOR EACH Customer WHERE Customer.Name = "Lift Tours" NO-LOCK:
//!     DISPLAY Customer.CustNum.
//! END.
//! ```
//!
//! Fixed, with a condition on the field that the index starts with:
//!
//! ```abl
//! FOR EACH Customer WHERE Customer.CustNum = 10 NO-LOCK:
//!     DISPLAY Customer.CustNum.
//! END.
//! ```
//!
//! When the condition is the point, an index that starts with its field (a
//! change to the schema) brackets it.
//!
//! # What is and is not reported
//!
//! One diagnostic per search. The model is the index choice of `oxabl_effects`
//! (`docs/design/strict-analysis-open-questions.md`, sections 8.2 and 8.8):
//! the index is the one the compiler is expected to use, or the one `USE-INDEX`
//! names. The rule is in preview until the XREF `WHOLE-INDEX` rows of a real
//! tree agree with it (section 8.8).
//!
//! Not reported:
//!
//! - a search with no condition at all (`FOR EACH Customer`,
//!   `FIND FIRST Customer`): it asks for the whole table, and no condition
//!   fails to bracket an index;
//! - `TABLE-SCAN`, which says that the search reads the table, and a search by
//!   `ROWID` or `RECID`, which reads one record;
//! - a search whose index the model cannot tell (a `FOR` that may use several
//!   indexes, an `OF` join with no shared unique index, text the preprocessor
//!   did not expand, no schema);
//! - a search whose condition compares a name that the file does not resolve
//!   (an abbreviation of a field, or a name that no declaration in the file
//!   shows, such as a member of a base class): it may be a value that
//!   brackets the index;
//! - a search with a `NOT f` or `f <> YES` term that an index of `f` would
//!   bracket: `not-on-indexed-logical` (DB017) reports it, with the fix;
//! - a read of a temp-table, or of a table the loaded schema does not have;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! A search with `USE-INDEX` is reported when the forced index is not
//! bracketed.
//!
//! # Include files
//!
//! A finding in an include is reported in the include when the include alone
//! shows it, else at the `{...}` site in the including file.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::{Access, Effect, FileEffects, IndexChoice, IndexReason, Op};
use oxabl_scope::{FileScopes, ReadKind, Table};
use oxabl_semantic::AnalysisContext;

use super::DB002;
use super::handle_support::{quote, warning};
use super::lock_support::{not_judged, read_form, table_label};

/// Kebab-case rule name.
pub const NAME: &str = "whole-index-scan";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A search with a condition that brackets no index, so it reads the whole index";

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

/// The read the rule reports for `e`: its form, its table and its index
/// choice. The inlay hints use it too, so a hint that names this rule and a
/// finding never disagree.
pub(crate) fn whole_scan(e: &Effect) -> Option<(ReadKind, &Table, &IndexChoice)> {
    let (Op::Read, Some(kind), table @ Table::Database { .. }, Some(Access::Index(c))) =
        (e.op, e.read, &e.table, &e.access)
    else {
        return None;
    };
    let spoken_for = c.negated.iter().any(|n| n.gain.is_some());
    (c.whole && c.criteria && !spoken_for).then_some((kind, table, c))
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
    let mut diags = Vec::new();
    for e in effects.effects() {
        let Some((kind, table, c)) = whole_scan(e) else {
            continue;
        };
        let at = quote(ctx.source, e.at);
        let form = read_form(kind);
        let table = table_label(table);
        let message = if c.reason == IndexReason::UseIndex {
            format!(
                "{form} of `{at}` is forced to the index `{}` by `USE-INDEX`, and no condition \
                 brackets it: the search reads the whole index of `{table}`",
                c.name
            )
        } else {
            format!(
                "{form} of `{at}` reads the whole index `{}` of `{table}`: no condition brackets \
                 it",
                c.name
            )
        };
        diags.push(warning(
            ctx,
            DB002,
            message,
            "Add an equality or a range condition on the leading field of an index \
             (`WHERE Table.Field = value`), or name an index that a condition of the search \
             brackets. When the whole table is meant, `TABLE-SCAN` says so in a Type II area."
                .to_string(),
            e.at,
        ));
    }
    diags
}
