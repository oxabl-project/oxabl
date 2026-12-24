//! `for-without-each` lint (DB016), group `strict.access`.
//!
//! Fires on a `FOR` with a `WHERE` and no `EACH`, `FIRST` or `LAST`, when no
//! unique index of the table has an equality match on all its fields: the
//! block can match more than one record and runs for the first one only.
//!
//! # Why
//!
//! `FOR t WHERE ...:` is the form for a search that finds one record. When
//! several records match, OpenEdge 12.8.9 compiled the block, ran it once, for
//! the first record by the index, and printed no message. A temp-table with a
//! non-unique index on `a` and two records with `a` = 1 ran `FOR tt WHERE tt.a
//! = 1` once. The author most likely meant `EACH`.
//!
//! ```abl
//! FOR Customer WHERE Customer.Region = "East" NO-LOCK:
//!     DISPLAY Customer.CustNum.
//! END.
//! ```
//!
//! Fixed: `EACH` runs the block for every match.
//!
//! ```abl
//! FOR EACH Customer WHERE Customer.Region = "East" NO-LOCK:
//!     DISPLAY Customer.CustNum.
//! END.
//! ```
//!
//! Write `FOR FIRST` when the first record is what the code wants.
//!
//! # What is and is not reported
//!
//! One finding for each such `FOR`, on the table of its first record phrase.
//! The model is the one of `find-not-unique` (DB005): the index choice of
//! `oxabl_effects`, with a unique index that has an equality match on every
//! field. These runs were made on OpenEdge 12.8.9 on temp-tables (the table
//! `tt` has the non-unique index `ia` on `a` and the unique index `iu` on `b`;
//! `tU` has the unique index on `(a, b)`):
//!
//! | Statement | Passes |
//! | --- | --- |
//! | `FOR tt WHERE tt.a = 1` with two matches | 1 |
//! | `FOR tt WHERE tt.a > 0` | 1 |
//! | `FOR tt WHERE tt.b = 2` (the unique index) | 1 |
//! | `FOR tU WHERE tU.a = 1 AND tU.b = 2` | 1 |
//! | `FOR tU WHERE tU.a = 1`, a part of the unique key | not compiled, error 173 |
//! | `FOR tt WHERE tt.c = 5`, no index | not compiled, error 173 |
//! | `FOR tt` with no `WHERE` | not compiled, error 173 |
//! | `FOR tt WHERE tt.a = 1 BY tt.b DESCENDING` | 1, the record with the highest `b` |
//! | `FOR EACH p, q OF p`, `FOR EACH p, q WHERE q.k = p.k` | one pass for each match |
//!
//! The compiler refuses some of the reported forms. The rule reports them all,
//! since the finding is the same.
//!
//! Not reported:
//!
//! - a `WHERE` that matches a unique index in full, and an `OF` join that does;
//! - a record phrase after the first, which runs for each match as `EACH`
//!   does (`FOR EACH p, q OF p` ran once for each of three matches);
//! - a `FOR` with no `WHERE` and no `OF`: the compiler refuses it;
//! - a search whose index the model cannot tell (a `FOR` that may use several
//!   indexes, no schema for a database table, text the preprocessor did not
//!   expand);
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! A database table gave the same: with a non-unique index on `a` and two
//! records with `a` = 1, `FOR Rec WHERE Rec.a = 1` ran once, for the first by
//! the index, and `FOR EACH` ran twice.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_flow::ForQualifier;
use oxabl_semantic::AnalysisContext;

use super::DB016;
use super::find_not_unique::finds_one_record;
use super::for_phrase::for_reads;
use super::handle_support::{quote, warning};
use super::lock_support::{not_judged, table_label};

/// Kebab-case rule name.
pub const NAME: &str = "for-without-each";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "A FOR with a WHERE and no EACH, FIRST or LAST whose condition does not match a unique index in full";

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
    let scopes = shared.scopes(program, ctx);
    if not_judged(scopes, ctx) {
        return Vec::new();
    }
    let effects = shared.effects(program, ctx);
    let flow = shared.flow(program, ctx);
    let mut out = Vec::new();
    for read in for_reads(effects, flow) {
        let choice = read.choice;
        if read.qualifier != ForQualifier::Unqualified
            || !choice.criteria
            || finds_one_record(choice)
        {
            continue;
        }
        let at = quote(ctx.source, read.effect.at);
        let table = table_label(&read.effect.table);
        out.push(warning(
            ctx,
            DB016,
            format!(
                "`FOR {at}` has no `EACH`, `FIRST` or `LAST`, and no unique index of `{table}` has \
                 an equality match on all its fields: the block runs once, for the first match"
            ),
            "Write `FOR EACH` to run the block for every match, or `FOR FIRST` for the first. A \
             `WHERE` that matches a unique key in full needs neither."
                .to_string(),
            read.effect.at,
        ));
    }
    out
}
