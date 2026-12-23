//! What `oxabl rename` writes, compiled by a real AVM before and after: each
//! step compiles with no error, and the XREF is the one from before the step
//! with the name renamed.

use std::collections::BTreeMap;
use std::fs;
use std::path::Path;

use crate::common::openedge::compile::{Compile, compile_workspace};
use crate::rename_shapes::{STEPS, files, renamed, run};
use crate::setup;

/// Two compiles of one source differ in the `source-guid`, and the length of a
/// name that the compiler lists as a string changes with the name.
const NOT_COMPARED: [&str; 2] = ["<source-guid>", "<max-length>"];

/// The text `XREF` of each unit, by its path below `build/xref`.
fn xref(directory: &Path, below: &str, found: &mut BTreeMap<String, String>) {
    for entry in fs::read_dir(directory).unwrap() {
        let entry = entry.unwrap();
        let name = format!("{below}{}", entry.file_name().to_string_lossy());
        if entry.file_type().unwrap().is_dir() {
            xref(&entry.path(), &format!("{name}/"), found);
        } else {
            let bytes = fs::read(entry.path()).unwrap();
            let text = String::from_utf8_lossy(&bytes).to_lowercase();
            let compared = text
                .lines()
                .filter(|line| !NOT_COMPARED.iter().any(|tag| line.contains(tag)));
            found.insert(name, compared.collect::<Vec<_>>().join("\n"));
        }
    }
}

/// Compiles the whole workspace from nothing and gives the XREF.
fn compiled(workspace: &Compile) -> BTreeMap<String, String> {
    let output = workspace.path("build");
    if output.exists() {
        fs::remove_dir_all(&output).unwrap();
    }
    let report = workspace.build_report();
    assert_eq!(report["summary"]["failed"], 0, "{report}");
    let mut found = BTreeMap::new();
    xref(&workspace.path("build/xref"), "", &mut found);
    assert!(!found.is_empty(), "the build wrote no XREF");
    found
}

#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn rename_compiles_to_the_same_cross_reference() {
    let target = setup();
    let workspace = compile_workspace(&target);
    let mut held = files();
    for (path, text) in &held {
        workspace.write(path, text);
    }
    let mut before = compiled(&workspace);
    for step in STEPS {
        held = run(&workspace.host, step, &held);
        let after = compiled(&workspace);
        let (old, new) = (step.old.to_lowercase(), step.new.to_lowercase());
        let expected: BTreeMap<String, String> = before
            .iter()
            .map(|(unit, text)| (renamed(unit, step.old, step.new), renamed(text, &old, &new)))
            .collect();
        let units = |map: &BTreeMap<String, String>| map.keys().cloned().collect::<Vec<_>>();
        assert_eq!(units(&after), units(&expected), "{old} to {new}");
        for (unit, text) in &expected {
            assert_eq!(&after[unit], text, "{old} to {new}: {unit}");
        }
        before = after;
    }
}
