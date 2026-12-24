//! `not-on-indexed-logical` lint (DB017), group `strict.access`.
//!
//! Fires on `NOT f` and on `f <> YES` (or `NO`, `TRUE`, `FALSE`) in a `WHERE`,
//! when `f` is a logical field and an index would bracket `f = NO`: the index
//! starts with `f`, or continues with it after fields that the same `WHERE`
//! fixes by equality.
//!
//! # Why
//!
//! A negation brackets no index. `WHERE f` and `WHERE f = NO` use the index of
//! `f`; `WHERE NOT f` and `WHERE f <> YES` read another index from end to end
//! and test the condition on each record. OpenEdge 12.8.9 printed
//! `WHOLE-INDEX` in the XREF of `FOR EACH`, `FIND`, `CAN-FIND` and `PRESELECT`,
//! and in `INDEX-INFORMATION` of a query, for the negations, and the index of
//! `f` for the equalities.
//!
//! ```abl
//! FOR EACH Account WHERE NOT Account.Active NO-LOCK:
//!     DISPLAY Account.AcctNum.
//! END.
//! ```
//!
//! Fixed: the equality brackets the index of `Active`.
//!
//! ```abl
//! FOR EACH Account WHERE Account.Active = NO NO-LOCK:
//!     DISPLAY Account.AcctNum.
//! END.
//! ```
//!
//! # The unknown value
//!
//! `NOT f` and `f = NO` find the same records: neither finds a record where `f`
//! is unknown. `f <> YES` and `f <> NO` do find it. With the rows `a` = 1
//! (`f` = yes), 2 (no), 3 (unknown) and 4 (no), OpenEdge 12.8.9 gave:
//!
//! | `WHERE` | Records | Index |
//! | --- | --- | --- |
//! | `NOT f` | 2, 4 | whole index |
//! | `f = NO` | 2, 4 | the index of `f` |
//! | `f <> YES`, `NOT f = YES` | 2, 3, 4 | whole index |
//! | `f <> NO` | 1, 3 | whole index |
//! | `f = YES`, `f` | 1 | the index of `f` |
//!
//! So `f = NO` replaces `NOT f` as it is. For `f <> YES` it leaves out the
//! records where `f` is unknown; the message says so, and `f = NO OR f = ?`
//! keeps them.
//!
//! A database table gave the same XREF rows. With the indexes `ia` on `a` and
//! `ixf` on `f`: `NOT f` and `f <> YES` gave `ia WHOLE-INDEX` (also in a
//! `FIND`), `f = NO` gave `ixf`, `NOT f AND a = 2` gave `ia`, and `f = NO AND
//! a = 2` gave `ia` and `ixf`.
//!
//! # What is and is not reported
//!
//! One finding for each such term that is a conjunct of the `WHERE` (a term of
//! an `OR` is left out), for a field of the table that the phrase searches. The
//! model is the index choice of `oxabl_effects`: the term is reported when the
//! index that `f = NO` would bracket gets more equality matches than the
//! search gets now. Not reported:
//!
//! - a search where another term already brackets as much or more: with the
//!   indexes `ia` on `a` and `ixf` on `f`, `WHERE NOT f AND a = 2` used `ia`,
//!   and `WHERE f = NO AND a = 2` used `ia` and `ixf` together, so the
//!   rewrite adds a second index to a search that has one bracket already; with
//!   the index `iab` on `(a, b)`, `WHERE NOT f AND a = 2 AND b = 3` used `iab`;
//!   the rule leaves these to the reader. A range is not as much: `WHERE NOT f
//!   AND a > 2` used `ia`, and `WHERE f = NO AND a > 2` used `ixf`;
//! - a search with `USE-INDEX`, which names the index;
//! - an index that holds `f` after a field that the `WHERE` does not fix: no
//!   rewrite brackets it (`WHERE f = NO` read the whole index of `(a, f)`);
//! - `f <> ?`, which is not a logical constant;
//! - a search whose index the model cannot tell, and a file the scope analysis
//!   cannot judge: a recovered parse, an unexpanded include, or a file past its
//!   work budget.
//!
//! A negation that no index of `f` helps is a whole-index scan: `whole-index-scan`
//! (DB002) reports it, and this rule does not. A search that DB017 reports is
//! left out of DB002, so one search gets one finding for one cause.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::{Access, Effect, IndexChoice, Negation, NegationKind, Op};
use oxabl_semantic::AnalysisContext;

use super::DB017;
use super::handle_support::{quote, warning};
use super::lock_support::not_judged;

/// Kebab-case rule name.
pub const NAME: &str = "not-on-indexed-logical";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "NOT or <> on a logical field that an index starts with: a negation brackets no index, f = NO does";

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
    if not_judged(shared.scopes(program, ctx), ctx) {
        return Vec::new();
    }
    let mut out = Vec::new();
    for e in shared.effects(program, ctx).effects() {
        let (Op::Read, Some(Access::Index(choice))) = (e.op, &e.access) else {
            continue;
        };
        for negation in &choice.negated {
            if let Some(d) = finding(ctx, choice, negation) {
                out.push(d);
            }
        }
    }
    out.sort_by_key(|d| d.span.span.start);
    out
}

/// Whether the rule reports a negation of the search `e`. The inlay hints use
/// it, so a hint that names this rule and a finding never disagree.
pub(crate) fn is_reported(e: &Effect, ctx: &AnalysisContext) -> bool {
    let (Op::Read, Some(Access::Index(choice))) = (e.op, &e.access) else {
        return false;
    };
    choice
        .negated
        .iter()
        .any(|negation| finding(ctx, choice, negation).is_some())
}

/// The finding for one negation of a search, when an index of the field would
/// bracket the equality.
fn finding(ctx: &AnalysisContext, choice: &IndexChoice, negation: &Negation) -> Option<Diagnostic> {
    let gain = negation.gain.as_ref()?;
    let term = quote(ctx.source, negation.at);
    let field = field_text(&term, negation.kind)?;
    let value = match negation.kind {
        NegationKind::Not | NegationKind::NotEqual(true) => "NO",
        NegationKind::NotEqual(false) => "YES",
    };
    let replacement = format!("{field} = {value}");
    let reads = if choice.whole {
        format!("reads the whole index `{}`", choice.name)
    } else {
        format!("brackets the index `{}` with fewer fields", choice.name)
    };
    let mut message = format!(
        "`{term}` brackets no index, so the search {reads}: `{replacement}` brackets the index \
         `{}`",
        gain.index
    );
    let mut help = format!("Write `{replacement}`.");
    if matches!(negation.kind, NegationKind::NotEqual(_)) {
        message.push_str(" and leaves out the records where the field is unknown");
        help.push_str(&format!(
            " `{field} = {value} OR {field} = ?` keeps the records where it is unknown."
        ));
    }
    Some(warning(ctx, DB017, message, help, negation.at))
}

/// The text of the field in the term, as written: `t.f` in `NOT t.f` and in
/// `t.f <> YES`.
fn field_text(term: &str, kind: NegationKind) -> Option<String> {
    let constant = |side: &str| {
        matches!(
            side.to_ascii_lowercase().as_str(),
            "yes" | "no" | "true" | "false"
        )
    };
    match kind {
        NegationKind::Not => {
            let rest = term.get(..3).filter(|w| w.eq_ignore_ascii_case("not"))?;
            Some(term[rest.len()..].trim().to_string())
        }
        NegationKind::NotEqual(_) => {
            let lower = term.to_ascii_lowercase();
            let (at, len) = lower
                .find("<>")
                .map(|at| (at, 2))
                .or_else(|| lower.find(" ne ").map(|at| (at, 4)))?;
            let (left, right) = (term[..at].trim(), term[at + len..].trim());
            if constant(right) {
                Some(left.to_string())
            } else if constant(left) {
                Some(right.to_string())
            } else {
                None
            }
        }
    }
}
