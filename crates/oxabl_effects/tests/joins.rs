//! Join conditions: the comparisons of a record phrase with a field of another
//! buffer, and the `OF` phrase, through `analyze_file` over the schema of
//! `fields/schema.df`.

mod support;

use oxabl_effects::{Access, Effect, FileEffects, IndexUnknown, Join, JoinKind, JoinOp, Op};
use support::with_schema;

fn reads(fe: &FileEffects) -> Vec<&Effect> {
    fe.effects().iter().filter(|e| e.op == Op::Read).collect()
}

/// The joins of the last read of the source.
fn last_joins(source: &str) -> Vec<Join> {
    let fe = with_schema(source);
    reads(&fe).last().expect("a read").joins.clone()
}

#[test]
fn a_where_that_compares_with_another_buffer_is_a_join() {
    let source = "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum: END.";
    let fe = with_schema(source);
    let r = reads(&fe);
    assert!(
        r[0].joins.is_empty(),
        "the first phrase compares with nothing"
    );
    let [j] = r[1].joins.as_slice() else {
        panic!("{:?}", r[1].joins)
    };
    assert_eq!(j.field, "CustNum");
    assert_eq!(j.other_buffer, "customer");
    assert_eq!(j.other_table.name(), "customer");
    assert_eq!(j.other_field, "CustNum");
    assert_eq!(
        (j.op, j.kind, j.conjunct),
        (JoinOp::Eq, JoinKind::Where, true)
    );
    assert_eq!(
        &source[j.at.start as usize..j.at.end as usize],
        "ordhead.CustNum = customer.CustNum"
    );
}

#[test]
fn a_find_where_with_a_field_of_another_buffer_is_a_join() {
    let joins = last_joins(
        "FIND FIRST customer NO-LOCK.\nFIND FIRST ordhead WHERE ordhead.CustNum = customer.CustNum NO-LOCK.",
    );
    assert_eq!(joins.len(), 1);
    assert_eq!(joins[0].other_buffer, "customer");
}

#[test]
fn an_of_phrase_joins_on_the_common_unique_key() {
    let source = "FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.";
    let joins = last_joins(source);
    let [j] = joins.as_slice() else {
        panic!("{joins:?}")
    };
    assert_eq!(
        (j.field.as_str(), j.other_field.as_str()),
        ("CustNum", "CustNum")
    );
    assert_eq!((j.op, j.kind, j.conjunct), (JoinOp::Eq, JoinKind::Of, true));
    assert_eq!(
        &source[j.at.start as usize..j.at.end as usize],
        "OF customer"
    );
    let fe = with_schema(source);
    assert!(
        reads(&fe)[1].fields.read.contains(&"CustNum".to_string()),
        "the OF field is read"
    );
}

#[test]
fn an_of_phrase_with_two_candidate_unique_indexes_is_refused_by_the_compiler() {
    let source = "FOR EACH x NO-LOCK, EACH y OF x NO-LOCK: END.";
    let fe = with_schema(source);
    let y = reads(&fe)[1];
    assert!(y.joins.is_empty());
    assert_eq!(y.access, Some(Access::Unknown(IndexUnknown::OfJoin)));
}

#[test]
fn a_comparison_with_a_value_is_no_join() {
    let joins = last_joins(
        "DEFINE VARIABLE v AS INTEGER NO-UNDO.\nFOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = 5 AND ordhead.OrdNum = v AND ordhead.Status = \"a\": END.",
    );
    assert!(joins.is_empty(), "{joins:?}");
}

#[test]
fn an_expression_is_no_join() {
    let joins = last_joins(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum + 1: END.",
    );
    assert!(joins.is_empty(), "{joins:?}");
}

#[test]
fn a_qualifier_that_is_a_variable_is_no_join() {
    let joins = last_joins(
        "DEFINE VARIABLE cx AS HANDLE NO-UNDO.\nFOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = cx.CustNum: END.",
    );
    assert!(joins.is_empty(), "{joins:?}");
}

#[test]
fn a_branch_of_an_or_is_a_join_that_does_not_always_hold() {
    let joins = last_joins(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum OR ordhead.OrdNum = 1: END.",
    );
    let [j] = joins.as_slice() else {
        panic!("{joins:?}")
    };
    assert!(!j.conjunct);
}

#[test]
fn an_and_of_conditions_keeps_each_join_and_a_comparison_from_the_other_side_flips() {
    let joins = last_joins(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE customer.CustNum < ordhead.CustNum AND (customer.Region >= ordhead.Status): END.",
    );
    let ops: Vec<_> = joins
        .iter()
        .map(|j| (j.field.as_str(), j.op, j.conjunct))
        .collect();
    assert_eq!(
        ops,
        [("CustNum", JoinOp::Gt, true), ("Status", JoinOp::Le, true)],
        "{joins:?}"
    );
}

#[test]
fn greater_than_names_the_operator() {
    let joins = last_joins(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum > customer.CustNum: END.",
    );
    assert_eq!(joins[0].op, JoinOp::Gt);
}

#[test]
fn begins_joins_only_with_the_own_field_on_the_left() {
    let own_left = last_joins(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.Status BEGINS customer.Region: END.",
    );
    assert_eq!(own_left[0].op, JoinOp::Begins);
    let own_right = last_joins(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE customer.Region BEGINS ordhead.Status: END.",
    );
    assert!(own_right.is_empty(), "{own_right:?}");
}

#[test]
fn a_defined_buffer_of_the_same_table_is_another_buffer() {
    let joins = last_joins(
        "DEFINE BUFFER c2 FOR customer.\nFOR EACH customer NO-LOCK, EACH c2 NO-LOCK WHERE c2.Region = customer.Region: END.",
    );
    let [j] = joins.as_slice() else {
        panic!("{joins:?}")
    };
    assert_eq!(j.other_buffer, "customer");
    assert_eq!(j.field, "Region");
}

#[test]
fn a_bare_field_of_another_buffer_is_a_join() {
    // `Region` is a field of `customer` only.
    let joins = last_joins(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.Status = Region: END.",
    );
    let [j] = joins.as_slice() else {
        panic!("{joins:?}")
    };
    assert_eq!(
        (j.field.as_str(), j.other_field.as_str()),
        ("Status", "Region")
    );
    assert_eq!(j.other_buffer, "customer");
}

#[test]
fn joins_do_not_change_the_index_choice() {
    let with = with_schema(
        "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = customer.CustNum: END.",
    );
    let access = reads(&with)[1].access.clone();
    assert!(matches!(access, Some(Access::Index(ref i)) if i.name == "CustNum"));
}

/// OpenEdge accepts an abbreviated table name as the qualifier of a field
/// (AB07), on either side of a join condition and after `OF`.
#[test]
fn an_abbreviated_qualifier_on_the_other_side_of_a_join_is_that_buffer() {
    let source = "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.CustNum = custo.CustNum: END.";
    let fe = with_schema(source);
    let r = reads(&fe);
    let [j] = r[1].joins.as_slice() else {
        panic!("{:?}", r[1].joins)
    };
    assert_eq!(
        (
            j.field.as_str(),
            j.other_table.name(),
            j.other_field.as_str()
        ),
        ("CustNum", "customer", "CustNum")
    );
    assert_eq!(j.other_buffer, "custo", "the qualifier as written");
}

#[test]
fn an_abbreviated_qualifier_on_the_own_side_of_a_join_is_the_own_buffer() {
    let source = "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ord.CustNum = customer.CustNum: END.";
    let fe = with_schema(source);
    let r = reads(&fe);
    let [j] = r[1].joins.as_slice() else {
        panic!("{:?}", r[1].joins)
    };
    assert_eq!(
        (
            j.field.as_str(),
            j.other_table.name(),
            j.other_field.as_str()
        ),
        ("CustNum", "customer", "CustNum")
    );
}

#[test]
fn an_of_phrase_with_an_abbreviated_buffer_joins_like_the_full_name() {
    let full = last_joins("FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.");
    let abbreviated = last_joins("FOR EACH customer NO-LOCK, EACH ordhead OF custo NO-LOCK: END.");
    assert!(!full.is_empty());
    let key = |joins: &[Join]| -> Vec<(String, String, String)> {
        joins
            .iter()
            .map(|j| {
                (
                    j.field.clone(),
                    j.other_table.name().to_string(),
                    j.other_field.clone(),
                )
            })
            .collect()
    };
    assert_eq!(key(&abbreviated), key(&full));
    let access = |source: &str| reads(&with_schema(source)).last().map(|e| e.access.clone());
    assert_eq!(
        access("FOR EACH customer NO-LOCK, EACH ordhead OF custo NO-LOCK: END."),
        access("FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.")
    );
}
