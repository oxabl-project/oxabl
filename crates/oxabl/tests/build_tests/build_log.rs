//! The build log: the text of `oxabl build` names what happened to each unit,
//! the log file holds the same text, and the messages of a unit stay known
//! while the unit is up to date or comes from a cache. The worker is the fake
//! AVM.

use crate::common;

use common::built::{Built, of_kind, unit};
use serde_json::Value;
use tempfile::TempDir;

const WARNS: &str = "/* FAKE-WARN-NOPOS */\nMESSAGE \"w\".\n";
const CLEAN: &str = "MESSAGE \"w\".\n";

fn report(run: &common::built::Run) -> Value {
    serde_json::from_str(&run.stdout).unwrap_or_else(|e| panic!("{e}: {}", run.stdout))
}

/// The lines of the text of a build before its counts.
fn unit_lines(stdout: &str) -> Vec<&str> {
    stdout
        .lines()
        .take_while(|line| !line.starts_with("compiled ") || line.starts_with("compiled   "))
        .collect()
}

#[test]
fn a_warning_is_shown_again_by_a_build_that_compiles_nothing() {
    let workspace = Built::new();
    workspace.write("src/w.p", WARNS);
    workspace.write("src/ok.p", CLEAN);
    let first = workspace.build();
    first.succeeded();
    assert!(
        first
            .stdout
            .contains("compiled   src/w.p\n  warning 214 src/w.p: FAKE-WARN-NOPOS\n"),
        "{}",
        first.stdout
    );

    workspace.clear_log();
    let second = workspace.build();

    second.succeeded();
    assert!(
        workspace.compiled().is_empty(),
        "{:?}",
        workspace.compiled()
    );
    assert_eq!(
        unit_lines(&second.stdout),
        [
            "up to date src/w.p",
            "  warning 214 src/w.p: FAKE-WARN-NOPOS"
        ],
        "{}",
        second.stdout
    );
    assert!(
        second
            .stdout
            .contains("\ncompiled 0, 2 up to date, 1 warning in "),
        "{}",
        second.stdout
    );
}

#[test]
fn a_warning_of_an_up_to_date_unit_is_an_event_and_a_unit_of_the_report() {
    let workspace = Built::new();
    workspace.write("src/w.p", WARNS);
    workspace.write("src/ok.p", CLEAN);
    workspace.build().succeeded();

    let run = workspace.build_with(&["--events"]);

    run.succeeded();
    let events = run.events();
    let names: Vec<&str> = events
        .iter()
        .map(|event| event["event"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        ["build-started", "message", "unit-up-to-date", "summary"],
        "{events:?}"
    );
    let message = of_kind(&events, "message")[0];
    assert_eq!(message["path"], "src/w.p");
    assert_eq!(message["number"], 214);
    assert_eq!(of_kind(&events, "unit-up-to-date")[0]["path"], "src/w.p");

    let run = workspace.build_with(&["--json"]);
    run.succeeded();
    let report = report(&run);
    let w = unit(&report, "src/w.p");
    assert_eq!(w["status"], "up-to-date");
    assert_eq!(w["messages"][0]["number"], 214);
    assert!(
        report["units"]
            .as_array()
            .unwrap()
            .iter()
            .all(|unit| unit["path"] != "src/ok.p"),
        "an up-to-date unit with no message is only a count: {report}"
    );
    assert_eq!(report["summary"]["up_to_date"], 2);
    assert_eq!(report["summary"]["warnings"], 1);
}

#[test]
fn a_warning_goes_away_when_the_unit_compiles_without_it() {
    let workspace = Built::new();
    workspace.write("src/w.p", WARNS);
    workspace.build().succeeded();
    workspace.write("src/w.p", CLEAN);

    let fixed = workspace.build();

    fixed.succeeded();
    assert_eq!(
        unit_lines(&fixed.stdout),
        ["compiled   src/w.p"],
        "{}",
        fixed.stdout
    );
    let again = workspace.build_with(&["--events"]);
    again.succeeded();
    let events = again.events();
    assert!(of_kind(&events, "message").is_empty(), "{events:?}");
    assert!(of_kind(&events, "unit-up-to-date").is_empty(), "{events:?}");
}

#[test]
fn a_unit_fetched_from_a_cache_has_the_messages_of_the_compile_that_made_it() {
    let cache = TempDir::new().unwrap();
    let first = Built::new();
    first.cache_in(cache.path());
    first.write("src/w.p", WARNS);
    first.build().succeeded();

    let second = Built::new();
    second.cache_in(cache.path());
    second.write("src/w.p", WARNS);
    let run = second.build_with(&["--events"]);

    run.succeeded();
    assert!(second.compiled().is_empty(), "{:?}", second.compiled());
    let events = run.events();
    let names: Vec<&str> = events
        .iter()
        .map(|event| event["event"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        ["build-started", "message", "unit-fetched", "summary"],
        "the messages come before the unit, as for a compile: {events:?}"
    );
    assert_eq!(of_kind(&events, "message")[0]["number"], 214);
    assert!(
        run.stderr
            .contains("fetched    src/w.p\n  warning 214 src/w.p: FAKE-WARN-NOPOS\n"),
        "{}",
        run.stderr
    );

    let third = second.build();
    third.succeeded();
    assert_eq!(
        unit_lines(&third.stdout),
        [
            "up to date src/w.p",
            "  warning 214 src/w.p: FAKE-WARN-NOPOS"
        ],
        "the store keeps the messages of a fetched unit: {}",
        third.stdout
    );
}

#[test]
fn the_text_names_each_unit_the_build_touched_and_the_counts_come_last() {
    let workspace = Built::new();
    workspace.write("src/a.p", "/* FAKE-FAIL */\nMESSAGE \"a\".\n");
    workspace.write("src/b.p", CLEAN);
    workspace.write("src/c.p", WARNS);

    let run = workspace.build_with(&["--fail-fast"]);

    assert_eq!(run.code, 1, "{}", run.stderr);
    let lines: Vec<&str> = run.stdout.lines().collect();
    assert_eq!(lines[0], "failed     src/a.p", "{}", run.stdout);
    assert!(lines[1].starts_with("  error "), "{}", run.stdout);
    assert_eq!(
        &lines[2..4],
        ["not run    src/b.p", "not run    src/c.p"],
        "{}",
        run.stdout
    );
    assert!(
        lines[4].starts_with("compiled 0, failed 1, not run 2, 0 up to date in "),
        "{}",
        run.stdout
    );

    let run = workspace.build();
    assert_eq!(run.code, 1, "{}", run.stderr);
    let lines: Vec<&str> = run.stdout.lines().collect();
    assert_eq!(lines[0], "failed     src/a.p", "{}", run.stdout);
    assert_eq!(lines[2], "compiled   src/b.p", "{}", run.stdout);
    assert_eq!(lines[3], "compiled   src/c.p", "{}", run.stdout);
    assert_eq!(
        lines[4], "  warning 214 src/c.p: FAKE-WARN-NOPOS",
        "{}",
        run.stdout
    );
    assert!(
        lines[5].starts_with("compiled 2, failed 1, 0 up to date, 1 warning in "),
        "{}",
        run.stdout
    );
}

#[test]
fn quiet_names_only_the_problems_and_all_names_every_up_to_date_unit() {
    let workspace = Built::new();
    workspace.write("src/a.p", CLEAN);
    workspace.write("src/w.p", WARNS);

    let quiet = workspace.build_with(&["--quiet"]);

    quiet.succeeded();
    assert_eq!(
        unit_lines(&quiet.stdout),
        [
            "compiled   src/w.p",
            "  warning 214 src/w.p: FAKE-WARN-NOPOS"
        ],
        "{}",
        quiet.stdout
    );
    workspace.write("src/b.p", CLEAN);
    let all = workspace.build_with(&["--all"]);
    all.succeeded();
    assert_eq!(
        unit_lines(&all.stdout),
        [
            "up to date src/a.p",
            "compiled   src/b.p",
            "up to date src/w.p",
            "  warning 214 src/w.p: FAKE-WARN-NOPOS",
        ],
        "{}",
        all.stdout
    );
}

#[test]
fn each_build_writes_its_log_file_and_the_latest_log() {
    let workspace = Built::new();
    workspace.write("src/w.p", WARNS);
    workspace.write("src/ok.p", CLEAN);

    let run = workspace.build_with(&["--quiet", "--report", "report.json"]);

    run.succeeded();
    let report: Value = serde_json::from_str(&workspace.read("report.json")).unwrap();
    let log = report["log"].as_str().expect("the report names the log");
    let text = std::fs::read_to_string(log).unwrap();
    assert!(
        text.contains("compiled   src/ok.p\ncompiled   src/w.p\n  warning 214"),
        "the log lists every unit the build touched, also with --quiet: {text}"
    );
    let build = report["build"].as_str().unwrap();
    let directory = workspace.path(".oxabl/build/logs").join(build);
    assert_eq!(std::path::Path::new(log), directory.join("build.log"));
    assert_eq!(workspace.read(".oxabl/build/logs/latest.log"), text);
    let empty_worker_logs: Vec<_> = std::fs::read_dir(&directory)
        .unwrap()
        .flatten()
        .filter(|entry| entry.metadata().unwrap().len() == 0)
        .map(|entry| entry.file_name())
        .collect();
    assert!(empty_worker_logs.is_empty(), "{empty_worker_logs:?}");

    workspace.build().succeeded();
    let latest = workspace.read(".oxabl/build/logs/latest.log");
    assert!(latest.starts_with("up to date src/w.p\n"), "{latest}");
}

#[test]
fn a_latest_log_that_cannot_be_replaced_is_a_note_and_leaves_no_staged_file() {
    let workspace = Built::new();
    workspace.write("src/w.p", WARNS);
    // A rename of a file onto a directory with content fails on every system.
    workspace.write(".oxabl/build/logs/latest.log/keep", "x");

    let run = workspace.build_with(&["--report", "report.json"]);

    run.succeeded();
    let report: Value = serde_json::from_str(&workspace.read("report.json")).unwrap();
    let log = report["log"]
        .as_str()
        .expect("build.log was written, so the report names it");
    assert!(
        std::fs::read_to_string(log)
            .unwrap()
            .contains("compiled   src/w.p")
    );
    let notes = report["notes"].to_string();
    assert!(notes.contains("cannot update latest.log"), "{notes}");
    assert!(!notes.contains("cannot write the log"), "{notes}");
    let staged: Vec<_> = std::fs::read_dir(workspace.path(".oxabl/build/logs"))
        .unwrap()
        .flatten()
        .filter(|entry| {
            entry
                .file_name()
                .to_string_lossy()
                .starts_with(".latest.log.")
        })
        .collect();
    assert!(staged.is_empty(), "{staged:?}");
}

#[test]
fn a_build_removes_the_staged_latest_log_that_a_crash_left() {
    let workspace = Built::new();
    workspace.write("src/w.p", CLEAN);
    workspace.write(".oxabl/build/logs/.latest.log.01OLDBUILD", "stale");

    workspace.build().succeeded();

    assert!(!workspace.exists(".oxabl/build/logs/.latest.log.01OLDBUILD"));
    assert!(workspace.exists(".oxabl/build/logs/latest.log"));
}

/// A project whose worker has its installation at `dlc`, with the cache in
/// `cache`: two of them stand for two machines.
fn machine(cache: &TempDir, dlc: &str) -> Built {
    let workspace = Built::new();
    workspace.cache_in(cache.path());
    workspace.set_environment(&serde_json::json!({
        "env": { "dlc": dlc, "dlc_real": "/opt/openedge/real" }
    }));
    workspace.write("src/w.p", "/* FAKE-WARN-DLC */\nMESSAGE \"w\".\n");
    workspace
}

fn message_files(run: &common::built::Run) -> Vec<String> {
    of_kind(&run.events(), "message")
        .iter()
        .map(|event| event["file"].as_str().unwrap().to_string())
        .collect()
}

#[test]
fn a_cached_message_about_a_dlc_file_names_the_dlc_of_the_machine_that_reads_it() {
    let cache = TempDir::new().unwrap();
    let first = machine(&cache, "/opt/machine-a/dlc");
    let run = first.build_with(&["--events"]);
    run.succeeded();
    assert_eq!(
        message_files(&run),
        ["/opt/machine-a/dlc/src/dlc-include.i"],
        "a compile shows the name that the compiler gave"
    );

    let second = machine(&cache, "/opt/machine-b/dlc");
    let run = second.build_with(&["--events"]);

    run.succeeded();
    assert!(second.compiled().is_empty(), "{:?}", second.compiled());
    assert_eq!(
        message_files(&run),
        ["/opt/machine-b/dlc/src/dlc-include.i"],
        "the set names no directory of the first machine: {}",
        run.stderr
    );
    let held: Vec<_> = common::cache::entries(cache.path())
        .into_iter()
        .flat_map(|entry| common::cache::entry_files(&entry))
        .filter(|(path, _)| path.starts_with("msg/"))
        .map(|(_, disk)| std::fs::read(disk).unwrap())
        .collect();
    assert_eq!(held.len(), 1);
    let text = String::from_utf8_lossy(&held[0]);
    assert!(text.contains("$DLC/src/dlc-include.i"), "{text}");
    assert!(!text.contains("machine-a"), "{text}");
}

#[test]
fn the_default_text_counts_the_skipped_units_in_one_line_and_all_names_each() {
    let workspace = Built::new();
    workspace.write("src/ar/x.p", CLEAN);
    workspace.write("src/ar/x.w", CLEAN);
    workspace.write("src/ar/y.p", CLEAN);
    workspace.write("src/ar/y.w", CLEAN);

    let first = workspace.build();
    first.succeeded();
    let again = workspace.build();

    for run in [&first, &again] {
        let lines = unit_lines(&run.stdout);
        assert!(
            lines.contains(&"skipped 2, see --all"),
            "one count line: {}",
            run.stdout
        );
        assert!(
            !lines.iter().any(|line| line.starts_with("skipped   ")),
            "no unit line: {}",
            run.stdout
        );
        assert!(!run.stdout.contains("output-collision"), "{}", run.stdout);
    }

    let all = workspace.build_with(&["--all"]);
    all.succeeded();
    assert!(
        all.stdout
            .contains("skipped    src/ar/x.w\n  output-collision: src/ar/x.p\n"),
        "{}",
        all.stdout
    );
    assert!(!all.stdout.contains("see --all"), "{}", all.stdout);

    let quiet = workspace.build_with(&["--quiet"]);
    assert!(!quiet.stdout.contains("see --all"), "{}", quiet.stdout);
}

#[test]
fn all_with_json_in_a_build_is_a_usage_error_as_quiet_with_json_is() {
    let workspace = Built::new();
    workspace.write("src/a.p", CLEAN);

    let quiet = workspace.build_with(&["--quiet", "--json"]);
    let all = workspace.build_with(&["--all", "--json"]);

    assert_eq!(quiet.code, 2, "{}", quiet.stderr);
    assert_eq!(all.code, 2, "{}", all.stderr);
    assert!(all.stderr.contains("--all"), "{}", all.stderr);
    assert!(workspace.compiled().is_empty(), "no build ran");
    let plan = workspace.build_with(&["--plan", "--json", "--all"]);
    assert_eq!(plan.code, 0, "{}", plan.stderr);
}

#[test]
fn a_unit_with_too_many_messages_shows_the_same_capped_list_after_a_compile_and_in_the_next_build()
{
    let workspace = Built::new();
    let many: String = (0..600).map(|_| "/* FAKE-WARN */\n").collect();
    workspace.write("src/w.p", &many);

    let compiled = workspace.build_with(&["--json"]);
    let again = workspace.build_with(&["--json"]);

    for run in [&compiled, &again] {
        run.succeeded();
        let report = report(run);
        let messages = unit(&report, "src/w.p")["messages"].as_array().unwrap();
        assert_eq!(messages.len(), 500, "{}", run.stdout);
        assert!(
            messages[499]["text"]
                .as_str()
                .unwrap()
                .starts_with("oxabl keeps 499 messages"),
            "{:?}",
            messages[499]
        );
        assert_eq!(
            report["summary"]["warnings"], 499,
            "the notice of oxabl is no warning of the compiler"
        );
    }
}
