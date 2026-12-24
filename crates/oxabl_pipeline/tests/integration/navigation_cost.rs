//! The work one references search does in one unit: it lexes and parses the
//! expanded text once, and it works out the keys of a symbol once, however
//! often the unit names it.

use std::path::{Path, PathBuf};

use oxabl_common::test_tally;
use oxabl_pipeline::{LintPipeline, PipelineConfig, UnitReferences};
use oxabl_workspace::InMemoryFileSystem;

const UNIT: &str = "/proj/a.p";

/// A program that names the variable `total` `uses` times, has an internal
/// procedure, and runs a name through a handle.
fn program(uses: usize) -> String {
    format!(
        "DEFINE VARIABLE total AS INTEGER NO-UNDO.\nDEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
         PROCEDURE add-one:\n    total = total + 1.\nEND PROCEDURE.\n\
         RUN add-one.\nRUN add-one IN h.\n{}",
        "MESSAGE total.\n".repeat(uses)
    )
}

/// The references to `add-one` and to `total` in one navigation of `text`, with
/// its callers, and the counts of the work under `label`.
fn search(label: &str, text: &str) -> (Vec<UnitReferences>, usize) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from(UNIT), text);
    let config = PipelineConfig::default();
    let run = LintPipeline::new(&config, &fs);
    let handle = run.with_file(UNIT);
    let expansion = handle.expand(text);
    let file_of = |_| None;
    let counted = || label.to_string();
    let navigation = test_tally::within(counted, || {
        handle
            .navigation(&expansion, &file_of)
            .expect("the program preprocesses")
    });
    let found = ["add-one:", "total AS"]
        .into_iter()
        .map(|name| {
            let at = text.find(name).expect("the fixture declares the name");
            // Outside the count: it outlines the file as written, another text.
            let referent = navigation
                .referent_at(Path::new(UNIT), u32::try_from(at).unwrap())
                .expect("the declaration is a referent");
            test_tally::within(counted, || {
                navigation.incoming_calls(&referent);
                navigation.references(&referent)
            })
        })
        .collect();
    (found, count(label, test_tally::NAVIGATION_PARSE))
}

fn count(label: &str, event: &str) -> usize {
    test_tally::counts()
        .expect("the test-panics feature is on")
        .into_iter()
        .filter(|(held, name, _)| held == label && *name == event)
        .map(|(_, _, n)| n)
        .sum()
}

#[test]
fn a_search_of_one_unit_parses_it_once() {
    let (found, parses) = search("navigation-cost-parse", &program(3));
    // The `RUN` in the handle is one call that can reach the procedure.
    assert_eq!(found[0].unresolved_calls, 1);
    assert_eq!(found[0].occurrences.len(), 2);
    assert_eq!(found[1].occurrences.len(), 6);
    assert_eq!(parses, 1);
}

#[test]
fn a_symbol_named_often_has_its_keys_worked_out_once() {
    let (few, _) = search("navigation-cost-few", &program(3));
    let (many, _) = search("navigation-cost-many", &program(40));
    assert_eq!(
        many[1].occurrences.len(),
        few[1].occurrences.len() + 37,
        "each use is still found"
    );
    let computed = |label| count(label, test_tally::SYMBOL_KEYS);
    assert!(computed("navigation-cost-few") > 0);
    assert_eq!(
        computed("navigation-cost-many"),
        computed("navigation-cost-few")
    );
}
