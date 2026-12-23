//! `find-not-unique` lint (DB005), group `strict.access`.
//!
//! Fires on a `FIND` of a database table with no `FIRST`, `LAST`, `NEXT` or
//! `PREV`, when no unique index has an equality match on every one of its
//! components: the phrase can match more than one record.
//!
//! # Why
//!
//! A plain `FIND` must find exactly one record. When two records match, the
//! `FIND` fails at run time, and the failure shows only with data that has
//! two matches. A `FIRST` says that the first of several is what the code
//! wants, and a unique key says that there is one.
//!
//! ```abl
//! FIND Customer WHERE Customer.Name = "Lift Tours" NO-LOCK NO-ERROR.
//! ```
//!
//! Fixed, with the unique key:
//!
//! ```abl
//! FIND Customer WHERE Customer.CustNum = 10 NO-LOCK NO-ERROR.
//! ```
//!
//! Or `FIND FIRST Customer WHERE ...`, when the first match is the answer.
//!
//! # What is and is not reported
//!
//! One diagnostic per `FIND`. The model is the unique match of
//! `oxabl_effects` (`docs/design/strict-analysis-open-questions.md`, sections
//! 8.2 and 8.8): an active, non-word, unique index whose every component has
//! an active equality match, the fields of an `OF` join included.
//!
//! Not reported:
//!
//! - `FIND FIRST`, `LAST`, `NEXT`, `PREV` and `CURRENT`;
//! - `CAN-FIND`: with more than one match it answers true, and raises no
//!   error;
//! - `FIND table constant`, which uses the primary index;
//! - a `FIND` by `ROWID` or `RECID`, which reads one record;
//! - a `FIND` whose index the model cannot tell (an unreadable phrase, text
//!   the preprocessor did not expand, an `OF` join with no shared unique
//!   index, no schema): a condition that the analysis cannot read gives no
//!   finding;
//! - a read of a temp-table, or of a table the loaded schema does not have;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! # Include files
//!
//! A finding in an include is reported in the include when the include alone
//! shows it, else at the `{...}` site in the including file.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::{Access, FileEffects, FindForm, IndexChoice, IndexReason, Op};
use oxabl_scope::{FileScopes, ReadKind, Table};
use oxabl_semantic::AnalysisContext;

use super::DB005;
use super::handle_support::{quote, warning};
use super::lock_support::{not_judged, table_label};

/// Kebab-case rule name.
pub const NAME: &str = "find-not-unique";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A FIND with no FIRST or LAST whose condition does not match a unique index in full";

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

/// Whether the search finds at most one record: a unique index has an equality
/// match on every field, or the phrase is a key value of the primary index.
/// `for-without-each` (DB016) asks the same of a `FOR`.
pub(super) fn finds_one_record(c: &IndexChoice) -> bool {
    c.unique_match || c.reason == IndexReason::KeyValue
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
        let (
            Op::Read,
            Some(ReadKind::Find),
            Some(FindForm::Unique),
            table @ Table::Database { .. },
            Some(Access::Index(c)),
        ) = (e.op, e.read, e.find, &e.table, &e.access)
        else {
            continue;
        };
        if finds_one_record(c) {
            continue;
        }
        let table = table_label(table);
        diags.push(warning(
            ctx,
            DB005,
            format!(
                "`FIND` of `{}` can match more than one record: no unique index of `{table}` has \
                 an equality match on all its fields",
                quote(ctx.source, e.at),
            ),
            "Match every field of a unique index (`WHERE Table.Key = value`), or write `FIND \
             FIRST` when the first of several records is the answer."
                .to_string(),
            e.at,
        ));
    }
    diags
}
