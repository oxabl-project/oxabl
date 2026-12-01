//! `[build.workers].startup` against the fake AVM: the program runs once for
//! each worker before its first compile, a failing program fails the build
//! with its messages, and the program and the files it reads are part of every
//! compile key.

mod common;

use std::collections::BTreeMap;

use common::built::Built;
use serde_json::Value;

const STARTUP: &str = "src/startup.p";

fn workspace(workers: usize) -> Built {
    let workspace = Built::new();
    workspace.workers(&format!(
        "count = {workers}\nstartup = {STARTUP:?}\nstart_timeout = \"10s\""
    ));
    workspace.write(STARTUP, "FAKE-ALIAS zz ledger\n");
    for name in ["a", "b", "c", "d"] {
        workspace.write(&format!("src/{name}.p"), "MESSAGE \"x\".\n");
    }
    workspace
}

fn key_of(plan: &Value, path: &str) -> String {
    plan["units"]
        .as_array()
        .unwrap()
        .iter()
        .find(|unit| unit["path"] == path)
        .and_then(|unit| unit["key"].as_str())
        .unwrap_or_else(|| panic!("{path} has no key in {plan}"))
        .to_string()
}

fn keys(plan: &Value) -> BTreeMap<String, String> {
    ["src/a.p", "src/b.p", "src/c.p", "src/d.p", STARTUP]
        .iter()
        .map(|path| (path.to_string(), key_of(plan, path)))
        .collect()
}

/// For each worker process, the lines of the fake log in order.
fn by_worker(workspace: &Built) -> BTreeMap<u32, Vec<String>> {
    let mut workers: BTreeMap<u32, Vec<String>> = BTreeMap::new();
    for (pid, what) in workspace.log_lines() {
        workers.entry(pid).or_default().push(what);
    }
    workers
}

#[test]
fn the_startup_program_runs_once_for_each_worker_before_its_first_compile() {
    let workspace = workspace(2);

    workspace.build().succeeded();

    let workers = by_worker(&workspace);
    assert_eq!(workers.len(), 2, "{workers:?}");
    for (pid, lines) in &workers {
        let starts: Vec<usize> = (0..lines.len())
            .filter(|at| lines[*at] == format!("startup {STARTUP}"))
            .collect();
        assert_eq!(starts.len(), 1, "worker {pid} ran it once: {lines:?}");
        let first_compile = lines
            .iter()
            .position(|line| line.ends_with(".p") && !line.starts_with("startup "));
        if let Some(first_compile) = first_compile {
            assert!(starts[0] < first_compile, "worker {pid}: {lines:?}");
        }
    }
    assert!(
        workers
            .values()
            .any(|lines| lines.iter().any(|line| line == "a.p" || line == "b.p")),
        "something compiled: {workers:?}"
    );
}

#[test]
fn no_startup_program_means_no_startup_request() {
    let workspace = Built::new();
    workspace.write("src/a.p", "MESSAGE \"x\".\n");

    workspace.build().succeeded();

    assert!(
        !workspace
            .log_lines()
            .iter()
            .any(|(_, line)| line.starts_with("startup ")),
        "{:?}",
        workspace.log_lines()
    );
}

fn assert_failed_with(workspace: &Built, message: &str) {
    let run = workspace.build();
    assert_eq!(run.code, 2, "{}\n{}", run.stdout, run.stderr);
    assert!(
        run.stderr.contains(message),
        "stderr lacks `{message}`:\n{}",
        run.stderr
    );
    assert!(run.stderr.contains(STARTUP), "{}", run.stderr);
    assert!(
        workspace.compiled().is_empty(),
        "nothing compiles without the startup program: {:?}",
        workspace.compiled()
    );
    assert!(!workspace.exists("build/r/a.r"));
}

#[test]
fn a_startup_program_that_fails_fails_the_build_with_its_message() {
    let workspace = workspace(1);
    workspace.write(
        STARTUP,
        "FAKE-ALIAS zz ledger\nFAKE-FAIL no connection to ledger\n",
    );

    assert_failed_with(&workspace, "no connection to ledger");
}

#[test]
fn a_startup_program_that_raises_stop_fails_the_build() {
    let workspace = workspace(1);
    workspace.write(STARTUP, "FAKE-STOP\n");

    assert_failed_with(&workspace, "STOP condition");
}

#[test]
fn a_startup_program_that_quits_fails_the_build_without_a_second_start() {
    let workspace = workspace(1);
    workspace.write(STARTUP, "FAKE-QUIT\n");

    assert_failed_with(&workspace, "ended the worker");

    let starts = workspace
        .log_lines()
        .into_iter()
        .filter(|(_, line)| line == &format!("startup {STARTUP}"))
        .count();
    assert_eq!(starts, 1, "a program that quits is not run again");
}

#[test]
fn a_startup_program_that_does_not_exist_fails_the_build() {
    let workspace = workspace(1);
    workspace.remove(STARTUP);

    assert_failed_with(&workspace, "not found");
}

#[test]
fn an_empty_startup_path_is_a_usage_error() {
    let workspace = workspace(1);
    workspace.workers("count = 1\nstartup = \"\"");

    let run = workspace.build();

    assert_eq!(run.code, 2, "{}", run.stderr);
    assert!(run.stderr.contains("startup"), "{}", run.stderr);
}

#[test]
fn a_change_of_the_startup_program_changes_the_key_of_every_unit() {
    let workspace = workspace(1);
    let before = keys(&workspace.plan());

    workspace.write(STARTUP, "FAKE-ALIAS zz other\n");
    let after = keys(&workspace.plan());

    for (path, key) in &before {
        assert_ne!(Some(key), after.get(path), "the key of {path} did not move");
    }
}

#[test]
fn a_change_of_an_include_of_the_startup_program_changes_the_key_of_every_unit() {
    let workspace = workspace(1);
    workspace.write("src/inc/alias.i", "/* one */\n");
    workspace.write(STARTUP, "{inc/alias.i}\nFAKE-ALIAS zz ledger\n");
    let before = keys(&workspace.plan());

    workspace.write("src/inc/alias.i", "/* two */\n");
    let after = keys(&workspace.plan());

    for (path, key) in &before {
        assert_ne!(Some(key), after.get(path), "the key of {path} did not move");
    }
}

#[test]
fn a_change_of_an_unrelated_file_moves_only_its_own_key() {
    let workspace = workspace(1);
    let before = keys(&workspace.plan());

    workspace.write("src/a.p", "MESSAGE \"changed\".\n");
    let after = keys(&workspace.plan());

    assert_ne!(before["src/a.p"], after["src/a.p"]);
    for path in ["src/b.p", "src/c.p", "src/d.p", STARTUP] {
        assert_eq!(before[path], after[path], "{path}");
    }
}

#[test]
fn the_keys_differ_with_and_without_a_startup_program() {
    let with = workspace(1);
    let without = workspace(1);
    without.workers("count = 1");

    let (with, without) = (with.plan(), without.plan());

    assert_ne!(key_of(&with, "src/a.p"), key_of(&without, "src/a.p"));
}

#[test]
fn a_source_startup_program_the_build_does_not_track_leaves_no_key() {
    let workspace = workspace(1);
    workspace.write("tools/startup.p", "FAKE-ALIAS zz ledger\n");
    workspace.workers("count = 1\nstartup = \"tools/startup.p\"");

    let plan = workspace.plan();

    let unit = plan["units"]
        .as_array()
        .unwrap()
        .iter()
        .find(|unit| unit["path"] == "src/a.p")
        .unwrap();
    assert!(unit["key"].is_null(), "{unit}");
    assert!(
        unit["unkeyable"]
            .to_string()
            .contains("startup-untracked: tools/startup.p"),
        "{unit}"
    );
}
