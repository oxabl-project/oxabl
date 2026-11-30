//! The cost of typing a handle variable that other handle variables copy:
//! each variable is read once for each depth of the copy chain, and not once
//! for each path through the copies.

use super::completion_paths::{ask, files};

/// Five layers of handle variables: the first layer is `a0_0`, every other
/// layer has `width` variables, the last layer holds a query, and each
/// variable copies every variable of the layer below it. The stores agree, so
/// a read has to visit every copy before it knows the type. There are
/// `width` to the fourth power paths from `a0_0` to the last layer.
fn program(width: usize) -> String {
    let widths = [1, width, width, width, width];
    let mut text = String::new();
    for (layer, n) in widths.iter().enumerate() {
        for i in 0..*n {
            text.push_str(&format!(
                "DEFINE VARIABLE a{layer}_{i} AS HANDLE NO-UNDO.\n"
            ));
        }
    }
    for i in 0..width {
        text.push_str(&format!("CREATE QUERY a4_{i}.\n"));
    }
    for (layer, n) in widths.iter().enumerate().take(4) {
        for i in 0..*n {
            for j in 0..width {
                text.push_str(&format!("a{layer}_{i} = a{}_{j}.\n", layer + 1));
            }
        }
    }
    text.push_str("a0_0:|\n");
    text
}

/// The reads of a statement that one completion request makes.
fn reads(text: &str) -> usize {
    let fs = files(&[]);
    let label = "handle-cost".to_string();
    let list = oxabl_common::test_tally::within(
        || label.clone(),
        || ask(&fs, "main.p", text).expect("a list"),
    );
    assert!(!list.incomplete, "every store is a query: the query list");
    oxabl_common::test_tally::counts()
        .expect("a test build counts")
        .iter()
        .filter(|(l, event, _)| l == &label && *event == oxabl_pipeline::completion::STORED_AT)
        .map(|(_, _, n)| *n)
        .sum()
}

#[test]
fn a_request_reads_each_variable_once_for_each_depth_of_the_copies() {
    let width = 5;
    let reads = reads(&program(width));
    // A variable of layer `l` is read at depth `l` only: 1 + 4 * width reads,
    // and a read visits the sites of the variable: its `width` stores and the
    // `width` copies of it. Reading each path takes `width` to the fourth
    // power reads of the last layer alone.
    let bound = (1 + 4 * width) * (2 * width + 3);
    assert!(reads <= bound, "{reads} reads, at most {bound} expected");
}
