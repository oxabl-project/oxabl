//! `oxabl check` with the rules of the group `rcode`
//! (`docs/design/rcode-hygiene.md`). Every fixture is synthetic, and the times
//! of the files are set, so no test waits.

use std::fs::{self, File};
use std::path::Path;
use std::process::Command;
use std::time::{Duration, SystemTime};

use tempfile::TempDir;

const OFF: &str = "[workspace]\nname = \"p\"\n\n\
                   [workspace.sources]\ninclude_paths = [\"first\", \"src\", \"rcode\"]\n";

const ON: &str = "\n[workspace.lint]\nenable = [\"rcode\"]\n";

fn write(path: &Path, contents: &str, age: u64) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).unwrap();
    }
    fs::write(path, contents).unwrap();
    let time = SystemTime::UNIX_EPOCH + Duration::from_secs(1_700_000_000 - age);
    let file = File::options().write(true).open(path).unwrap();
    file.set_modified(time).unwrap();
}

/// A project with one file for each rule: `src/a.p` is hidden by
/// `first/a.p`, `rcode/gone.r` has no source, and `rcode/old.r` is older than
/// its source.
fn project(config: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    write(&root.join("oxabl.toml"), config, 0);
    write(&root.join("first/a.p"), "MESSAGE \"1\".\n", 0);
    write(&root.join("src/a.p"), "MESSAGE \"2\".\n", 0);
    write(&root.join("src/old.p"), "MESSAGE \"old\".\n", 0);
    write(&root.join("rcode/old.r"), "r", 60);
    write(&root.join("rcode/gone.r"), "r", 0);
    dir
}

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

fn check(dir: &Path, args: &[&str]) -> Run {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .env_remove("OXABL_DLC_SOURCES")
        .arg("check")
        .arg("--no-format")
        .args(args)
        .output()
        .unwrap();
    Run {
        code: output.status.code(),
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

/// Each finding of the `--json` report as `code severity path: message`.
fn findings(run: &Run) -> Vec<String> {
    let report: serde_json::Value = serde_json::from_str(&run.stdout)
        .unwrap_or_else(|e| panic!("{e}\nstdout:\n{}\nstderr:\n{}", run.stdout, run.stderr));
    let text = |row: &serde_json::Value, key: &str| row[key].as_str().unwrap().replace('\\', "/");
    let rows = report["diagnostics"].as_array().unwrap();
    rows.iter()
        .map(|row| {
            format!(
                "{} {} {}: {}",
                text(row, "code"),
                text(row, "severity"),
                text(row, "path"),
                text(row, "message")
            )
        })
        .collect()
}

const ALL: [&str; 3] = [
    "BL002 warning ./rcode/gone.r: r-code with no source beside it or on the PROPATH",
    "BL003 warning ./rcode/old.r: r-code older than `src/old.p`",
    "BL001 warning ./src/a.p: hidden on the PROPATH by `first/a.p`",
];

#[test]
fn the_rules_are_off_until_the_group_is_on() {
    let off = project(OFF);
    let run = check(off.path(), &[".", "--json"]);
    assert_eq!(findings(&run), Vec::<String>::new());
    assert_eq!(run.code, Some(0), "{}", run.stderr);

    let on = project(&format!("{OFF}{ON}"));
    let run = check(on.path(), &[".", "--json"]);
    assert_eq!(findings(&run), ALL);
    assert_eq!(run.code, Some(1), "{}", run.stderr);

    let text = check(on.path(), &["."]);
    assert!(
        text.stdout.contains("./rcode/gone.r:1:1: warning[BL002]"),
        "{}",
        text.stdout
    );
}

#[test]
fn one_rule_takes_its_severity_and_stays_alone() {
    let dir = project(&format!("{OFF}\n[workspace.lint]\nBL002 = \"error\"\n"));
    let run = check(dir.path(), &[".", "--json"]);
    assert_eq!(
        findings(&run),
        ["BL002 error ./rcode/gone.r: r-code with no source beside it or on the PROPATH"]
    );
}

#[test]
fn an_override_turns_the_rules_on_for_its_files_alone() {
    let dir = project(&format!(
        "{OFF}\n[[workspace.lint.overrides]]\nfiles = [\"src/**\"]\nenable = [\"rcode\"]\n"
    ));
    let run = check(dir.path(), &[".", "--json"]);
    assert_eq!(findings(&run), ALL[2..]);
}

#[test]
fn only_findings_below_the_checked_directory_are_reported() {
    let dir = project(&format!("{OFF}{ON}"));
    // A directory with r-code alone has nothing to analyse, and is judged.
    let run = check(dir.path(), &["rcode", "--json"]);
    assert_eq!(
        findings(&run),
        [
            "BL002 warning rcode/gone.r: r-code with no source beside it or on the PROPATH",
            "BL003 warning rcode/old.r: r-code older than `src/old.p`",
        ]
    );
    assert_eq!(run.code, Some(1), "{}", run.stderr);

    let file = check(dir.path(), &["src/a.p", "--json"]);
    assert_eq!(findings(&file), Vec::<String>::new());
    let off = project(OFF);
    let run = check(off.path(), &["rcode"]);
    assert_eq!(run.code, Some(2), "{}", run.stderr);
}

#[test]
fn a_baseline_records_the_findings() {
    let dir = project(&format!("{OFF}{ON}"));
    let baseline = ["--baseline", "baseline.json"];
    let update = check(
        dir.path(),
        &[".", baseline[0], baseline[1], "--update-baseline"],
    );
    assert_eq!(update.code, Some(0), "{}", update.stderr);
    let again = check(dir.path(), &[".", baseline[0], baseline[1], "--json"]);
    assert_eq!(findings(&again), Vec::<String>::new());
    assert_eq!(again.code, Some(0), "{}", again.stderr);
}

#[test]
fn the_ci_formats_and_the_summary_hold_the_findings_on_rcode() {
    let dir = project(&format!("{OFF}{ON}"));
    for format in ["sarif", "github"] {
        let run = check(dir.path(), &[".", "--format", format]);
        assert!(
            run.stdout.contains("BL002") && run.stdout.contains("rcode/gone.r"),
            "{format}: {}\n{}",
            run.stdout,
            run.stderr
        );
    }
    let summary = check(dir.path(), &[".", "--summary"]);
    assert!(summary.stdout.contains("BL003"), "{}", summary.stdout);
}
