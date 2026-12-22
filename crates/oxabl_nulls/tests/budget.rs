//! The work budget bounds the work on a unit with many locals and a long
//! loop; past it the unit is Unknown. `benches/budget_bench.rs` measures what
//! such a unit costs.

#[path = "common/budget.rs"]
mod sources;

use oxabl_flow::NodeKind;
use oxabl_nulls::ValueState;
use sources::{analyse_fields, analyse_finds, fields, finds, run, wide};

#[test]
fn a_wide_long_loop_is_past_the_budget_and_unknown() {
    let source = wide(250, 3000, true);
    let (nulls, flow) = run(&source);
    let cfg = &flow.units()[0];
    assert_eq!(nulls.exhausted(), [cfg.id()]);
    assert!(nulls.values().is_empty());
    let node = cfg
        .nodes()
        .find(|(_, n)| n.kind == NodeKind::Stmt)
        .map(|(n, _)| n)
        .expect("a statement");
    assert_eq!(
        nulls.value_before(cfg.id(), node, "d0"),
        Some(ValueState::Unknown)
    );
}

#[test]
fn a_unit_within_the_limit_is_still_analysed() {
    let source = wide(20, 100, true);
    let (nulls, _) = run(&source);
    assert!(nulls.exhausted().is_empty());
    assert!(!nulls.values().is_empty());
}

#[test]
fn many_failed_finds_in_a_loop_are_past_the_budget_and_unknown() {
    let nulls = analyse_finds(&finds(150, 4000));
    assert_eq!(nulls.exhausted().len(), 1);
    assert!(nulls.missing().is_empty());
}

#[test]
fn a_few_failed_finds_in_a_loop_are_still_analysed() {
    let nulls = analyse_finds(&finds(10, 200));
    assert!(nulls.exhausted().is_empty());
    assert!(!nulls.missing().is_empty());
}

#[test]
fn many_fields_in_a_long_loop_are_past_the_budget_and_unknown() {
    let nulls = analyse_fields(&fields(120, 3000));
    assert_eq!(nulls.exhausted().len(), 1);
    assert!(nulls.field_values().is_empty());
}

#[test]
fn a_few_fields_in_a_loop_are_still_analysed() {
    let nulls = analyse_fields(&fields(3, 60));
    assert!(nulls.exhausted().is_empty());
    assert!(!nulls.field_values().is_empty());
}
