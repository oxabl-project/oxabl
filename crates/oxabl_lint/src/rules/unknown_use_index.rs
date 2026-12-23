//! `unknown-use-index` lint (DB006), group `strict.access`.
//!
//! Fires on a `USE-INDEX` that names an index the table does not have, or an
//! index that is inactive.
//!
//! # Why
//!
//! The compiler refuses a `USE-INDEX` of a name that is not an index of the
//! table (error 229). A name that is out of date after a schema change (an
//! index renamed or dropped) fails when the program is compiled, not when the
//! schema changes.
//!
//! An inactive index is worse: the compiler accepts it. The program fails at
//! run time with error 995, "Index ... is inactive and cannot be referenced".
//! A `FIND ... NO-ERROR` finds no record and leaves the message in
//! `ERROR-STATUS`; a `FOR EACH` stops the session. A test with data may never
//! reach the line.
//!
//! ```abl
//! FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX Nope NO-LOCK NO-ERROR.
//! ```
//!
//! Fixed, with the name of an index of the table:
//!
//! ```abl
//! FIND FIRST Item WHERE Item.ItemNum = 1 USE-INDEX ItemNum NO-LOCK NO-ERROR.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic per search with a `USE-INDEX`, whatever else the phrase holds:
//! a `ROWID` criterion (an inactive index fails with error 995 there too), an
//! `OF` join or a name the model cannot resolve do not hide the name. The names are those of the
//! loaded schema (`docs/design/strict-analysis-open-questions.md`, sections
//! 8.2 and 8.8). Both cases were checked with a real OpenEdge compile and run.
//!
//! Not reported:
//!
//! - an active index of the table, whatever the condition;
//! - a read of a temp-table, or of a table the loaded schema does not have
//!   (with no schema, nothing is reported);
//! - a search with text the preprocessor did not expand in its phrase;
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
use oxabl_effects::{FileEffects, Op, UseIndexFault};
use oxabl_scope::{FileScopes, Table};
use oxabl_semantic::AnalysisContext;

use super::DB006;
use super::handle_support::warning;
use super::lock_support::{Unread, not_judged, table_label};

/// Kebab-case rule name.
pub const NAME: &str = "unknown-use-index";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A USE-INDEX that names no index of the table, or an inactive index";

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
        let (Op::Read, table @ Table::Database { .. }, Some(problem), Some(name)) =
            (e.op, &e.table, e.use_index_fault, &e.use_index)
        else {
            continue;
        };
        let table = table_label(table);
        let (message, help) = if problem == UseIndexFault::Inactive {
            (
                format!(
                    "`USE-INDEX {name}` names an inactive index of `{table}`: the program \
                     compiles and fails at run time with error 995"
                ),
                "A `USE-INDEX` of an inactive index is a run-time error 995 (a `FOR EACH` \
                 stops the session; a `FIND ... NO-ERROR` finds no record). Name an active \
                 index of the table, or drop the `USE-INDEX`."
                    .to_string(),
            )
        } else {
            (
                format!("`USE-INDEX {name}` names no index of `{table}`"),
                "The compiler refuses it (error 229). Name an index of the table as the schema \
                 spells it, or drop the `USE-INDEX`. An index that was renamed or dropped in \
                 the schema leaves the name behind."
                    .to_string(),
            )
        };
        diags.push(warning(ctx, DB006, message, help, e.at));
    }
    diags
}
