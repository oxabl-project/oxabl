//! What an index choice says about the index and the phrase, for the rules that
//! read how a search walks: the components with their direction, the fields
//! that the criteria fix, the `BY` items, and the `NOT f` terms.

mod support;

use oxabl_effects::{Access, IndexChoice, NegationKind};
use support::with_schema;

fn choice_of(source: &str, at: usize) -> IndexChoice {
    let effects = with_schema(source);
    match &effects.effects()[at].access {
        Some(Access::Index(c)) => c.clone(),
        other => panic!("not an index choice: {other:?}"),
    }
}

const TABLE: &str = "\
DEFINE TEMP-TABLE t NO-UNDO FIELD a AS INTEGER FIELD b AS INTEGER FIELD f AS LOGICAL
    INDEX ia IS PRIMARY a DESCENDING b
    INDEX ixf f
    INDEX iaf a f.
";

#[test]
fn an_unmarked_component_after_descending_is_descending() {
    let c = choice_of(&format!("{TABLE}FOR EACH t USE-INDEX ia:\nEND.\n"), 0);
    let parts: Vec<_> = c
        .parts
        .iter()
        .map(|p| (p.field.as_str(), p.descending))
        .collect();
    assert_eq!(parts, [("a", true), ("b", true)]);
}

#[test]
fn the_by_items_and_the_fixed_fields_are_listed() {
    let src =
        format!("{TABLE}FOR FIRST t WHERE t.a = 1 BY t.b DESCENDING BREAK BY t.a + 1:\nEND.\n");
    let c = choice_of(&src, 0);
    assert!(c.fixes("a") && c.fixed.len() == 1);
    let sort: Vec<_> = c
        .sort
        .iter()
        .map(|k| {
            (
                k.field.as_deref(),
                k.descending,
                &src[k.at.start as usize..k.at.end as usize],
            )
        })
        .collect();
    assert_eq!(
        sort,
        [
            (Some("b"), true, "BY t.b DESCENDING"),
            (None, false, "BY t.a + 1"),
        ]
    );
}

#[test]
fn a_negated_logical_brackets_nothing_and_names_the_index_that_f_equals_would() {
    let src = format!(
        "{TABLE}FOR EACH t WHERE NOT t.f:\nEND.\n\
         FOR EACH t WHERE t.a = 1 AND t.f <> YES:\nEND.\n\
         FOR EACH t WHERE t.b = 1 AND t.f <> NO USE-INDEX ia:\nEND.\n"
    );
    let first = choice_of(&src, 0);
    assert!(first.whole);
    assert_eq!(first.negated.len(), 1);
    assert_eq!(first.negated[0].kind, NegationKind::Not);
    let gain = first.negated[0].gain.as_ref().expect("a gain");
    assert_eq!((gain.index.as_str(), gain.equality), ("ixf", 1));

    // With `a = 1` fixed, the index (a, f) brackets two components.
    let second = choice_of(&src, 1);
    assert_eq!(second.negated[0].kind, NegationKind::NotEqual(true));
    let gain = second.negated[0].gain.as_ref().expect("a gain");
    assert_eq!((gain.index.as_str(), gain.equality), ("iaf", 2));

    // USE-INDEX names the index: no rewrite changes it.
    let third = choice_of(&src, 2);
    assert_eq!(third.negated[0].kind, NegationKind::NotEqual(false));
    assert!(third.negated[0].gain.is_none());
}

#[test]
fn a_search_in_a_loop_that_a_query_handle_drives_runs_once_per_row() {
    let per_row = |method: &str| {
        let src = format!(
            "{TABLE}DEFINE VARIABLE hq AS HANDLE NO-UNDO.\n\
             REPEAT:\n  hq:{method}().\n  FIND FIRST t WHERE t.a = 1.\nEND.\n"
        );
        with_schema(&src).effects()[0].per_row_of.is_some()
    };
    assert!(per_row("GET-NEXT"));
    assert!(per_row("get-prev"));
    assert!(!per_row("GET-FIRST"));
}
