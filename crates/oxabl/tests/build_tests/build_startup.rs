//! `[build.workers].startup` against the fake AVM: the program runs once for
//! each worker before its first compile, a failing program fails the build
//! with its messages, and the program and the files it reads are part of every
//! compile key.

use crate::common;

use std::collections::BTreeMap;
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::time::{Duration, SystemTime};

use common::built::Built;
use serde_json::Value;

const STARTUP: &str = "src/startup.p";

fn workspace(workers: usize) -> Built {
    let workspace = Built::new();
    workspace.workers(&format!(
        "count = {workers}\nstartup = {STARTUP:?}\nstart_timeout = \"10s\""
    ));
    workspace.write(STARTUP, "// FAKE-ALIAS zz ledger\n");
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
        "// FAKE-ALIAS zz ledger\n// FAKE-FAIL no connection to ledger\n",
    );

    assert_failed_with(&workspace, "no connection to ledger");
}

#[test]
fn a_startup_program_that_raises_stop_fails_the_build() {
    let workspace = workspace(1);
    workspace.write(STARTUP, "// FAKE-STOP\n");

    assert_failed_with(&workspace, "STOP condition");
}

#[test]
fn a_startup_program_that_quits_fails_the_build_without_a_second_start() {
    let workspace = workspace(1);
    workspace.write(STARTUP, "// FAKE-QUIT\n");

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

    workspace.write(STARTUP, "// FAKE-ALIAS zz other\n");
    let after = keys(&workspace.plan());

    for (path, key) in &before {
        assert_ne!(Some(key), after.get(path), "the key of {path} did not move");
    }
}

#[test]
fn a_change_of_an_include_of_the_startup_program_changes_the_key_of_every_unit() {
    let workspace = workspace(1);
    workspace.write("src/inc/alias.i", "/* one */\n");
    workspace.write(STARTUP, "{inc/alias.i}\n// FAKE-ALIAS zz ledger\n");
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
    workspace.write("tools/startup.p", "// FAKE-ALIAS zz ledger\n");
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
            &format!("// FAKE-ALIAS zz ledger\n// FAKE-OUT starting\n// FAKE-OUT {line}\n"),
        );

        assert_failed_with(&workspace, line);
    }
}

#[test]
fn output_that_is_no_error_message_does_not_fail_the_worker() {
    let workspace = workspace(1);
    workspace.write(
        STARTUP,
        "// FAKE-OUT connecting (to ledger)\n// FAKE-OUT 3 aliases\n// FAKE-PUT no line feed\n// FAKE-ALIAS zz ledger\n",
    );

    workspace.build().succeeded();

    assert!(workspace.exists("build/r/a.r"));
}

#[test]
fn the_text_of_a_failure_is_read_in_the_code_page_of_the_worker() {
    let workspace = workspace(1);
    workspace.set_environment(&serde_json::json!({"env": {"cpinternal": "ISO8859-1"}}));
    workspace.write(STARTUP, "// FAKE-FAIL-HEX 636166e9\n");

    assert_failed_with(&workspace, "caf\u{e9}");
}

#[test]
fn a_path_that_is_not_ascii_is_a_usage_error() {
    let workspace = workspace(1);
    workspace.write("src/st\u{e4}rtup.p", "// FAKE-ALIAS zz ledger\n");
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
    workspace.write(STARTUP, "// FAKE-ALIAS zz ledger\n");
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
    workspace.write(STARTUP, "// FAKE-ALIAS zz ledger\n");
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
    std::fs::write(
        other.path().join("elsewhere.p"),
        "// FAKE-ALIAS zz ledger\n",
    )
    .unwrap();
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
fn a_program_at_an_absolute_path_outside_the_root_runs_on_the_session_propath() {
    let workspace = workspace(1);
    let other = tempfile::tempdir().expect("a directory outside the root");
    let program = other.path().join("elsewhere.p");
    std::fs::write(&program, "// FAKE-ALIAS zz ledger\n").unwrap();
    // On Windows this is `C:/...`: the AVM takes a slash, and a drive path is
    // outside the root as a `/` path is on Unix.
    let program = program.to_string_lossy().replace('\\', "/");
    workspace.workers(&format!("count = 1\nstartup = {program:?}"));

    workspace.build().succeeded();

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
    workspace.write(STARTUP, "// FAKE-FAIL no connection to ledger\n");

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

    workspace.write(STARTUP, "// FAKE-ALIAS zz ledger\n// FAKE-OUT changed\n");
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

/// The path the fake logged for the copy of the program, one per worker.
fn copies(workspace: &Built) -> Vec<String> {
    workspace
        .log_lines()
        .into_iter()
        .filter_map(|(_, line)| line.strip_prefix("startup copy ").map(str::to_string))
        .collect()
}

#[test]
fn the_copy_of_the_startup_program_keeps_the_extension_of_the_file() {
    for (path, extension) in [("src/startup.r", ".r"), ("src/startup.p", ".p")] {
        let workspace = workspace(1);
        workspace.write(path, "// FAKE-ALIAS zz ledger\n");
        workspace.workers(&format!("count = 1\nstartup = {path:?}"));

        workspace.build().succeeded();

        let copies = copies(&workspace);
        assert_eq!(copies.len(), 1, "{copies:?}");
        assert!(copies[0].ends_with(extension), "{path}: {copies:?}");
    }
}

#[cfg(unix)]
#[test]
fn the_copy_is_in_a_private_directory_below_the_state_directory() {
    let workspace = workspace(1);
    let directory = workspace.path(".oxabl/build/startup");
    std::fs::create_dir_all(&directory).unwrap();
    std::fs::set_permissions(&directory, std::fs::Permissions::from_mode(0o755)).unwrap();

    workspace.build().succeeded();

    let copies = copies(&workspace);
    assert_eq!(copies.len(), 1, "{copies:?}");
    let expected = format!("{}/oxstartup", directory.display());
    assert!(
        copies[0].starts_with(&expected),
        "{copies:?} not in {expected}"
    );
    let mode = std::fs::metadata(&directory).unwrap().permissions().mode();
    assert_eq!(mode & 0o777, 0o700, "mode {mode:o}");
    let outside: Vec<_> = walkdir_files(workspace.root())
        .into_iter()
        .filter(|path| path.contains("oxstartup") && !path.contains(".oxabl/build/startup"))
        .collect();
    assert_eq!(outside, Vec::<String>::new(), "no private file in the root");
}

#[cfg(unix)]
/// Every file below `root`, as a path text.
fn walkdir_files(root: &std::path::Path) -> Vec<String> {
    let mut found = Vec::new();
    let mut stack = vec![root.to_path_buf()];
    while let Some(directory) = stack.pop() {
        for entry in std::fs::read_dir(&directory).unwrap().flatten() {
            let path = entry.path();
            match path.is_dir() {
                true => stack.push(path),
                false => found.push(path.to_string_lossy().into_owned()),
            }
        }
    }
    found
}

#[test]
fn a_pool_removes_the_old_leftovers_of_the_startup_program_and_keeps_the_rest() {
    let workspace = workspace(1);
    let directory = workspace.path(".oxabl/build/startup");
    std::fs::create_dir_all(&directory).unwrap();
    let write = |name: &str, age_seconds: u64| {
        let file = std::fs::File::create(directory.join(name)).unwrap();
        let modified = SystemTime::now() - Duration::from_secs(age_seconds);
        file.set_modified(modified).unwrap();
    };
    write("oxstartupold1.p", 3 * 3600);
    write("oxstartupold2.p.out", 3 * 3600);
    write("oxstartupfresh.p", 5);
    write("notes.txt", 3 * 3600);

    workspace.build().succeeded();

    let mut left: Vec<String> = std::fs::read_dir(&directory)
        .unwrap()
        .flatten()
        .map(|entry| entry.file_name().to_string_lossy().into_owned())
        .collect();
    left.sort();
    assert_eq!(left, ["notes.txt", "oxstartupfresh.p"]);
}

fn assert_unkeyed(workspace: &Built, reason: &str) {
    assert_unkeyed_for(workspace, reason, "");
}

fn assert_unkeyed_for(workspace: &Built, reason: &str, case: &str) {
    let plan = workspace.plan();
    let unit = plan["units"]
        .as_array()
        .unwrap()
        .iter()
        .find(|unit| unit["path"] == "src/a.p")
        .unwrap();
    assert!(unit["key"].is_null(), "{case}: {unit}");
    assert!(
        unit["unkeyable"].to_string().contains(reason),
        "{case}: {unit}"
    );
}

#[test]
fn a_startup_program_that_changes_after_the_worker_read_it_leaves_no_key() {
    let workspace = workspace(1);
    workspace.write(
        STARTUP,
        &format!("// FAKE-ALIAS zz ledger\n// FAKE-APPEND {STARTUP} MESSAGE \"saved\".\n"),
    );

    assert_unkeyed(&workspace, "startup-changed: src/startup.p");
}

#[test]
fn a_startup_program_that_does_not_change_has_keys() {
    let workspace = workspace(1);
    workspace.write(
        STARTUP,
        "// FAKE-ALIAS zz ledger\n// FAKE-APPEND src/a.p MESSAGE \"saved\".\n",
    );

    let plan = workspace.plan();

    key_of(&plan, "src/a.p");
}

#[test]
fn a_startup_program_that_runs_a_program_file_leaves_no_key() {
    for run in [
        "RUN aliases.p.",
        "RUN missing.p.",
        "RUN VALUE(\"aliases.p\").",
    ] {
        let workspace = workspace(1);
        workspace.write("src/aliases.p", "MESSAGE \"x\".\n");
        workspace.write(STARTUP, &format!("// FAKE-ALIAS zz ledger\n{run}\n"));

        assert_unkeyed_for(
            &workspace,
            "startup-untracked: src/startup.p runs a program file",
            run,
        );
    }
}

#[test]
fn a_startup_program_that_runs_only_an_internal_procedure_has_keys() {
    let workspace = workspace(1);
    workspace.write(
        STARTUP,
        "// FAKE-ALIAS zz ledger\nRUN setup.\nPROCEDURE setup:\nEND PROCEDURE.\n",
    );

    let plan = workspace.plan();

    key_of(&plan, "src/a.p");
}

#[test]
fn a_startup_program_that_oxabl_cannot_read_whole_leaves_no_key() {
    let workspace = workspace(1);
    workspace.write(
        STARTUP,
        "// FAKE-ALIAS zz ledger\nDEFINE VARIABLE.\nRUN (((.\n",
    );

    assert_unkeyed(
        &workspace,
        "startup-untracked: src/startup.p is not read whole by oxabl",
    );
}
