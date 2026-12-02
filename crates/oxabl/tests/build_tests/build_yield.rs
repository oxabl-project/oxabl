//! `oxabl build --yield`: a build that steps aside for a newer build that does
//! not yield. The worker is the fake AVM.

use crate::common;

use std::process::Child;
use std::time::{Duration, Instant};

use common::built::Built;

const STOPPING: &str = "that yields to a newer one";

fn slow_workspace() -> Built {
    let workspace = Built::new();
    workspace.workers("count = 1");
    for n in 1..=3 {
        workspace.write(
            &format!("src/u{n}.p"),
            &format!("/* FAKE-SLOW */\nMESSAGE \"{n}\".\n"),
        );
    }
    workspace
}

/// Waits until the fake has started compiling a unit.
fn wait_for_compile(workspace: &Built) {
    let deadline = Instant::now() + Duration::from_secs(30);
    while workspace.compiled().is_empty() && Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(25));
    }
    assert!(!workspace.compiled().is_empty(), "the build never compiled");
}

fn exit_output(child: Child) -> (Option<i32>, String, String) {
    let output = child.wait_with_output().unwrap();
    (
        output.status.code(),
        String::from_utf8_lossy(&output.stdout).into_owned(),
        String::from_utf8_lossy(&output.stderr).into_owned(),
    )
}

fn events(stdout: &str) -> Vec<serde_json::Value> {
    stdout
        .lines()
        .map(|line| serde_json::from_str::<serde_json::Value>(line).unwrap())
        .collect()
}

fn summary(stdout: &str) -> serde_json::Value {
    events(stdout)
        .into_iter()
        .find(|event| event["event"] == "summary")
        .expect("a summary event")
}

#[test]
fn a_plain_build_stops_a_yielding_one_and_then_succeeds() {
    let workspace = slow_workspace();
    let yielding = workspace.spawn(&["--events", "--yield"]);
    wait_for_compile(&workspace);

    let plain = workspace.build();

    plain.succeeded();
    assert!(plain.stderr.contains(STOPPING), "{}", plain.stderr);
    let (code, stdout, _) = exit_output(yielding);
    assert_eq!(code, Some(130));
    assert_eq!(summary(&stdout)["exit"], 130);
}

#[test]
fn a_yielding_build_does_not_stop_a_plain_one() {
    let workspace = slow_workspace();
    let plain = workspace.spawn(&[]);
    wait_for_compile(&workspace);

    let newcomer = workspace.build_with(&["--yield"]);

    assert_eq!(newcomer.code, 3, "{}", newcomer.stderr);
    assert!(!newcomer.stderr.contains(STOPPING), "{}", newcomer.stderr);
    assert_eq!(exit_output(plain).0, Some(0));
}

#[test]
fn a_yielding_build_does_not_stop_an_older_yielding_one() {
    let workspace = slow_workspace();
    let older = workspace.spawn(&["--events", "--yield"]);
    wait_for_compile(&workspace);

    let newer = workspace.build_with(&["--yield"]);

    assert_eq!(newer.code, 3, "{}", newer.stderr);
    assert!(!newer.stderr.contains(STOPPING), "{}", newer.stderr);
    let (code, stdout, stderr) = exit_output(older);
    assert_eq!(code, Some(0), "{stderr}");
    assert_eq!(summary(&stdout)["exit"], 0);
}

#[test]
fn a_yielding_build_waits_for_an_older_yielding_one() {
    let workspace = slow_workspace();
    let older = workspace.spawn(&["--events", "--yield", "--wait-lock", "30"]);
    wait_for_compile(&workspace);

    let newer = workspace.spawn(&["--events", "--yield", "--wait-lock", "30"]);
    let (newer_code, newer_stdout, newer_stderr) = exit_output(newer);
    let (older_code, older_stdout, older_stderr) = exit_output(older);

    assert_eq!(older_code, Some(0), "{older_stderr}");
    assert!(!older_stderr.contains(STOPPING), "{older_stderr}");
    assert_eq!(summary(&older_stdout)["exit"], 0);

    assert_eq!(newer_code, Some(0), "{newer_stderr}");
    assert!(!newer_stderr.contains(STOPPING), "{newer_stderr}");
    let newer_summary = summary(&newer_stdout);
    assert_eq!(newer_summary["exit"], 0);
    assert_eq!(newer_summary["compiled"], 0);
    assert_eq!(newer_summary["failed"], 0);
    assert_eq!(workspace.compiled().len(), 3, "{:?}", workspace.compiled());
}

#[test]
fn a_waiting_yielding_build_sees_the_errors_of_the_first() {
    let workspace = Built::new();
    workspace.workers("count = 1");
    workspace.write("src/bad.p", "/* FAKE-FAIL */\nMESSAGE \"bad\".\n");
    workspace.write("src/slow.p", "/* FAKE-SLOW */\nMESSAGE \"slow\".\n");
    let older = workspace.spawn(&["--events", "--yield", "--wait-lock", "30"]);
    wait_for_compile(&workspace);

    let newer = workspace.spawn(&["--events", "--yield", "--wait-lock", "30"]);
    let (newer_code, newer_stdout, newer_stderr) = exit_output(newer);
    let (older_code, older_stdout, older_stderr) = exit_output(older);

    assert_eq!(older_code, Some(1), "{older_stderr}");
    assert_eq!(summary(&older_stdout)["failed"], 1);
    assert_eq!(newer_code, Some(1), "{newer_stderr}");
    let message = events(&newer_stdout)
        .into_iter()
        .find(|event| event["event"] == "message" && event["path"] == "src/bad.p")
        .expect("the failed unit's message");
    assert_eq!(message["type"], "error");
    assert_eq!(summary(&newer_stdout)["failed"], 1);
}

#[test]
fn a_lock_naming_another_process_is_not_signalled() {
    let workspace = Built::new();
    workspace.write("src/a.p", "MESSAGE \"a\".\n");
    let mut bystander = common::bystander();
    std::fs::create_dir_all(workspace.path(".oxabl/build")).unwrap();
    let lock = std::fs::File::create(workspace.path(".oxabl/build/build.lock")).unwrap();
    lock.lock().unwrap();
    // A locked region of a file cannot be read on Windows, so a holder there names itself in the
    // file beside the lock (`docs/design/windows.md`, "The workspace lock and `--yield`").
    let named = match cfg!(windows) {
        true => ".oxabl/build/build.lock.holder",
        false => ".oxabl/build/build.lock",
    };
    std::fs::write(workspace.path(named), format!("{} yield", bystander.id())).unwrap();

    let refused = workspace.build();

    let alive = bystander.try_wait().unwrap().is_none();
    let _ = bystander.kill();
    let _ = bystander.wait();
    assert_eq!(refused.code, 3, "{}", refused.stderr);
    assert!(!refused.stderr.contains(STOPPING), "{}", refused.stderr);
    assert!(alive, "the bystander was signalled");
}
