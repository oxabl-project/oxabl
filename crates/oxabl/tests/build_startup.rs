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

    assert_failed_with(&workspace, "is not below");
    assert_failed_with(&workspace, "not on the PROPATH");
}

/// The fake says what the driver of the worker says, so that the message the
/// tests pin is the one a real worker writes.
#[test]
fn the_fake_writes_the_not_found_text_of_the_worker_driver() {
    use oxabl::build::worker::program::DRIVER_PART;

    assert!(
        DRIVER_PART.contains("\"the program is not below \" + gcCwd + \" and not on the PROPATH\""),
        "the driver's text changed: change the fake's text with it"
    );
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

#[test]
fn an_error_message_in_the_output_of_the_startup_program_fails_the_worker() {
    for line in [
        "** Cannot find the record. (565)",
        "No _File record is available (138)",
    ] {
        let workspace = workspace(1);
        workspace.write(
            STARTUP,
            &format!("FAKE-ALIAS zz ledger\nFAKE-OUT starting\nFAKE-OUT {line}\n"),
        );

        assert_failed_with(&workspace, line);
    }
}

#[test]
fn output_that_is_no_error_message_does_not_fail_the_worker() {
    let workspace = workspace(1);
    workspace.write(
        STARTUP,
        "FAKE-OUT connecting (to ledger)\nFAKE-OUT 3 aliases\nFAKE-PUT no line feed\nFAKE-ALIAS zz ledger\n",
    );

    workspace.build().succeeded();

    assert!(workspace.exists("build/r/a.r"));
}

#[test]
fn the_text_of_a_failure_is_read_in_the_code_page_of_the_worker() {
    let workspace = workspace(1);
    workspace.set_environment(&serde_json::json!({"env": {"cpinternal": "ISO8859-1"}}));
    workspace.write(STARTUP, "FAKE-FAIL-HEX 636166e9\n");

    assert_failed_with(&workspace, "caf\u{e9}");
}

#[test]
fn a_path_that_is_not_ascii_is_a_usage_error() {
    let workspace = workspace(1);
    workspace.write("src/st\u{e4}rtup.p", "FAKE-ALIAS zz ledger\n");
    workspace.workers("count = 1\nstartup = \"src/st\u{e4}rtup.p\"");

    let run = workspace.build();

    assert_eq!(run.code, 2, "{}", run.stderr);
    assert!(run.stderr.contains("ASCII"), "{}", run.stderr);
    assert!(
        workspace.log_lines().is_empty(),
        "no worker starts for a usage error: {:?}",
        workspace.log_lines()
    );
}

#[test]
fn a_worker_that_is_lost_after_its_start_runs_the_startup_program_again() {
    let workspace = Built::new();
    workspace.workers(&format!(
        "count = 1\nstartup = {STARTUP:?}\nstart_timeout = \"10s\""
    ));
    workspace.write(STARTUP, "FAKE-ALIAS zz ledger\n");
    workspace.write("src/crashy.p", "/* FAKE-CRASH-ONCE */\nMESSAGE \"c\".\n");

    workspace.build().succeeded();

    let workers = by_worker(&workspace);
    assert_eq!(
        workers.len(),
        2,
        "the lost worker was replaced: {workers:?}"
    );
    for (pid, lines) in &workers {
        let starts = lines
            .iter()
            .filter(|line| *line == &format!("startup {STARTUP}"))
            .count();
        assert_eq!(starts, 1, "worker {pid}: {lines:?}");
    }
    assert!(workspace.exists("build/r/crashy.r"));
}

fn propath_lines(workspace: &Built) -> Vec<String> {
    workspace
        .log_lines()
        .into_iter()
        .map(|(_, line)| line)
        .filter(|line| line.starts_with("startup propath "))
        .collect()
}

#[test]
fn the_program_runs_on_the_build_propath_of_its_directory() {
    let workspace = Built::with(
        "include_paths = [\"src\", \"shared\"]\nroot_relative_include_paths = [\"inc\"]",
        "",
    );
    workspace.workers(&format!("count = 1\nstartup = {STARTUP:?}"));
    workspace.write(STARTUP, "FAKE-ALIAS zz ledger\n");
    workspace.write("src/a.p", "MESSAGE \"x\".\n");

    workspace.build().succeeded();

    assert_eq!(
        propath_lines(&workspace),
        ["startup propath src/inc,src,shared"]
    );
}

#[test]
fn a_program_outside_the_root_runs_on_the_session_propath_and_gives_no_key() {
    let workspace = workspace(1);
    let other = tempfile::tempdir().expect("a directory outside the root");
    std::fs::write(other.path().join("elsewhere.p"), "FAKE-ALIAS zz ledger\n").unwrap();
    workspace.set_environment(&serde_json::json!({
        "env": { "propath": other.path().to_string_lossy() }
    }));
    workspace.workers("count = 1\nstartup = \"elsewhere.p\"");

    let plan = workspace.plan();
    workspace.build().succeeded();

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
            .contains("startup-untracked: elsewhere.p"),
        "{unit}"
    );
    assert_eq!(
        propath_lines(&workspace),
        Vec::<String>::new(),
        "a program that is not below the root keeps the session PROPATH"
    );
    assert!(workspace.exists("build/r/a.r"));
}

#[test]
fn a_view_runs_the_startup_program_before_it_compiles() {
    let workspace = workspace(1);

    let run = workspace.build_with(&["--view", "listing", "src/a.p"]);

    run.succeeded();
    let lines: Vec<String> = workspace
        .log_lines()
        .into_iter()
        .map(|(_, line)| line)
        .collect();
    let start = lines
        .iter()
        .position(|line| line == &format!("startup {STARTUP}"))
        .unwrap_or_else(|| panic!("the view ran the startup program: {lines:?}"));
    let view = lines
        .iter()
        .position(|line| line == "view listing a.p")
        .unwrap_or_else(|| panic!("the view compiled: {lines:?}"));
    assert!(start < view, "{lines:?}");
}

#[test]
fn a_view_fails_with_the_message_of_a_failing_startup_program() {
    let workspace = workspace(1);
    workspace.write(STARTUP, "FAKE-FAIL no connection to ledger\n");

    let run = workspace.build_with(&["--view", "listing", "src/a.p"]);

    assert_ne!(run.code, 0, "{}", run.stdout);
    assert!(
        run.stderr.contains("no connection to ledger"),
        "{}",
        run.stderr
    );
    assert!(
        !workspace
            .log_lines()
            .iter()
            .any(|(_, line)| line.starts_with("view ")),
        "nothing compiled"
    );
}

fn probed(workspace: &Built) -> Value {
    let run = workspace.build_with(&["--probe", "--json"]);
    run.succeeded();
    serde_json::from_str(&run.stdout).unwrap_or_else(|e| panic!("{e}: {}", run.stdout))
}

#[test]
fn the_digest_that_the_worker_reports_is_in_the_environment() {
    let workspace = workspace(1);
    let before = probed(&workspace);
    let hash_before = workspace.sha256(STARTUP);

    workspace.write(STARTUP, "FAKE-ALIAS zz ledger\nFAKE-OUT changed\n");
    let after = probed(&workspace);

    let digest = |report: &Value| report["environment"]["startup"]["digest"].clone();
    assert_eq!(digest(&before), hash_before.as_str());
    assert_eq!(digest(&after), workspace.sha256(STARTUP).as_str());
    assert_ne!(digest(&before), digest(&after));
    assert_ne!(
        before["environment"]["identity"],
        after["environment"]["identity"]
    );
}
