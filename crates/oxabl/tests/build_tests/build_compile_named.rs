//! `oxabl build --files`: files treated as changed in a real build. Each unit
//! that reaches a named file compiles, and nothing else does. The worker is the
//! fake AVM.

use crate::common;

use common::built::Built;

fn project() -> Built {
    let workspace = Built::new();
    workspace.write("src/inc/a.i", "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
    workspace.write("src/one.p", "{inc/a.i}\n");
    workspace.write("src/two.p", "{inc/a.i}\n");
    workspace.write("src/three.p", "MESSAGE \"three\".\n");
    workspace.build().succeeded();
    workspace.clear_log();
    workspace
}

#[test]
fn a_named_include_compiles_its_includers_and_nothing_else() {
    let workspace = project();
    let named = workspace.path("src/inc/a.i");

    let run = workspace.build_with(&["--files", &named.to_string_lossy()]);

    run.succeeded();
    let mut compiled = workspace.compiled();
    compiled.sort();
    assert_eq!(compiled, ["one.p", "two.p"], "{}", run.stdout);
}

#[test]
fn a_named_unit_compiles_although_nothing_changed() {
    let workspace = project();
    let named = workspace.path("src/three.p");

    workspace
        .build_with(&["--files", &named.to_string_lossy()])
        .succeeded();

    assert_eq!(workspace.compiled(), ["three.p"]);
}

#[test]
fn a_build_that_names_no_file_compiles_nothing_when_nothing_changed() {
    let workspace = project();

    workspace.build().succeeded();

    assert!(
        workspace.compiled().is_empty(),
        "{:?}",
        workspace.compiled()
    );
}

#[test]
fn a_named_file_outside_the_graph_changes_nothing_and_says_so() {
    let workspace = project();
    workspace.write("notes.txt", "not a source\n");
    let named = workspace.path("notes.txt");

    let run = workspace.build_with(&["--files", &named.to_string_lossy()]);

    run.succeeded();
    assert!(
        workspace.compiled().is_empty(),
        "{:?}",
        workspace.compiled()
    );
    assert!(
        run.stdout.contains("not in the dependency graph")
            || run.stderr.contains("not in the dependency graph"),
        "{}\n{}",
        run.stdout,
        run.stderr
    );
}

#[test]
fn files_are_refused_where_they_would_be_ignored() {
    let workspace = project();
    let named = workspace.path("src/three.p").to_string_lossy().into_owned();

    for args in [
        vec!["--print-config", "--files", &named],
        vec!["--view", "xref", "src/three.p", "--files", &named],
        vec!["--check-syntax", "src/three.p", "--files", &named],
        vec!["--probe", "--files", &named],
    ] {
        let run = workspace.build_with(&args);
        assert_eq!(
            run.code, 2,
            "{args:?} must be a usage error: {}",
            run.stderr
        );
        assert!(
            run.stderr.contains("cannot be used with '--files")
                || run.stderr.contains("--files takes effect"),
            "{args:?} names the option: {}",
            run.stderr
        );
    }
    assert!(
        workspace.compiled().is_empty(),
        "a refused call started a worker: {:?}",
        workspace.compiled()
    );
}
