//! `first-with-by` lint (DB011), group `strict.access`.
//!
//! Fires on `FOR FIRST` and `FOR LAST` with a `BY` that the index of the search
//! does not give.
//!
//! # Why
//!
//! `FOR FIRST t BY t.x` does not sort the table and take the smallest record.
//! The search takes the first record of an index, and the `BY` only orders what
//! that search returns: one record. OpenEdge 12.8.9 gives the record with the
//! lowest key of the index it walks, whatever `x` holds. The same holds for
//! `FOR LAST`, for `BREAK BY`, and for `DESCENDING`, which a `FIRST` or `LAST`
//! ignores. The program runs and shows no message.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD LineNum AS INTEGER
//!     FIELD Price AS DECIMAL
//!     INDEX LineNum IS PRIMARY UNIQUE LineNum.
//!
//! FOR FIRST ttLine BY ttLine.Price:
//!     DISPLAY ttLine.LineNum.
//! END.
//! ```
//!
//! Fixed: the loop sorts, and leaves after the first record.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD LineNum AS INTEGER
//!     FIELD Price AS DECIMAL
//!     INDEX LineNum IS PRIMARY UNIQUE LineNum.
//!
//! FOR EACH ttLine BY ttLine.Price:
//!     DISPLAY ttLine.LineNum.
//!     LEAVE.
//! END.
//! ```
//!
//! When the sort is the point and a table is large, an index that starts with
//! the `BY` field (in the same direction) lets `FOR FIRST` find the record at
//! once.
//!
//! # What is and is not reported
//!
//! One finding for each `FOR FIRST` or `FOR LAST` with one record phrase. The
//! model is the index choice of `oxabl_effects`: the rule reports when that
//! index does not give the `BY` items in order. The rows below were run on
//! OpenEdge 12.8.9, on temp-tables, with the data `(a, b)` = (1, 20), (2, 40),
//! (3, 10), (4, 30) and the unique primary index on `a`:
//!
//! | Statement | Record | Sorted answer |
//! | --- | --- | --- |
//! | `FOR FIRST t BY t.b` | a = 1 | a = 3 |
//! | `FOR LAST t BY t.b` | a = 4 | a = 2 |
//! | `FOR FIRST t BREAK BY t.b` | a = 1 | a = 3 |
//! | `FOR FIRST t BY t.b + 0` | a = 1 | a = 3 |
//! | `FOR FIRST t WHERE t.a > 0 BY t.b`, with an index on `b` | a = 1 | a = 3 |
//! | `FOR FIRST t BY t.b`, with an index on `b` | a = 3 | a = 3 |
//! | `FOR FIRST t BY t.b DESCENDING`, with an ascending index on `b` | a = 3 | a = 2 |
//! | `FOR FIRST t BY t.b DESCENDING`, with a descending index on `b` | a = 2 | a = 2 |
//!
//! With the index on `(a, b)` and the rows `(1, 20)`, `(1, 40)`, `(2, 10)`,
//! `(2, 30)`: `BY b` gives (1, 20) and not (2, 10); `WHERE a = 2 BY b` gives
//! (2, 10); `WHERE a >= 1 BY b` gives (1, 20). With the index on `b` and two
//! records with `b` = 10, `BY b BY c` takes the first of them by index order
//! and not the one with the lower `c`. A table with no index walks the records
//! in the order they were created.
//!
//! Not reported:
//!
//! - a `FOR` with more than one record phrase: `FOR EACH a, FIRST b OF a BY
//!   b.x` sorts the records of the first phrase, and is correct;
//! - a `BY` that the walked index gives: the index starts with the `BY`
//!   field, or continues with it after components that the `WHERE` fixes by
//!   equality, in the direction of the index;
//! - a `BY` on a field that the `WHERE` fixes by equality, and a `WHERE` that
//!   matches a unique index in full: at most one record matches;
//! - a search whose index the model cannot tell (a `FOR` that may use several
//!   indexes, no schema for a database table, text the preprocessor did not
//!   expand);
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! A database table gave the same answers. With the index `ia` (primary, not
//! unique) on `a`, the index `ib` on `b`, and the records (a, b, c) = (1, 20,
//! 20), (2, 40, 40), (3, 10, 10), (4, 30, 30), (1, 50, 50): `FOR FIRST Rec BY
//! Rec.c` gave a = 1 (sorted: a = 3), `FOR LAST Rec BY Rec.c` gave a = 4
//! (sorted: a = 1, b = 50), `FOR FIRST Rec BY Rec.b` gave a = 3, the sorted
//! answer, and `FOR FIRST Rec BY Rec.b DESCENDING` gave a = 3 (sorted: a = 1,
//! b = 50).

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_flow::ForQualifier;
use oxabl_semantic::AnalysisContext;

use super::DB011;
use super::for_phrase::{for_reads, undelivered};
use super::handle_support::{quote, warning};
use super::lock_support::not_judged;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "first-with-by";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A FOR FIRST or FOR LAST with a BY that its index does not give: BY sorts nothing";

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
        let (word, which) = match read.qualifier {
            ForQualifier::First => ("FIRST", "first"),
            ForQualifier::Last => ("LAST", "last"),
            _ => continue,
        };
        let choice = read.choice;
        if read.phrases != 1 || choice.sort.is_empty() || choice.unique_match {
            continue;
        }
        let Some(key) = undelivered(choice) else {
            continue;
        };
        let by = quote(ctx.source, key.at);
        let mut d = warning(
            ctx,
            DB011,
            format!(
                "`{by}` sorts nothing: `FOR {word}` takes the {which} record of the index `{}`",
                choice.name
            ),
            "Write `FOR EACH ... BY ...` and `LEAVE` after the first pass, or search by an index \
             that starts with the BY field in the same direction."
                .to_string(),
            key.at,
        );
        d.labels.push(Label {
            span: file_span(ctx, read.effect.at),
            message: format!("reads the {which} record of `{}`", choice.name),
        });
        out.push(d);
    }
    out
}
