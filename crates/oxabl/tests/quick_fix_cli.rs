//! `oxabl check --fix`: the files it writes, the files it leaves alone, and
//! what it reports. Black-box: every case drives the `oxabl` binary on a
//! temporary project of synthetic ABL. The all-or-none cases use the test
//! markers `OXABL-TEST-FAULT`, `OXABL-TEST-PANIC` and `OXABL-TEST-HOLD`, which
//! a build with `oxabl_common/test-panics` reads.

use std::fs;
use std::path::Path;
use std::process::{Command, Stdio};
use std::time::Duration;

use serde_json::{Value, json};
use tempfile::TempDir;

const CONF_TX: &str =
    "[workspace]\nname = \"fixes\"\n\n[workspace.lint]\nenable = [\"strict.transactions\"]\n";
const CONF_TX_INCLUDE: &str = "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n[workspace.lint]\nenable = [\"strict.transactions\"]\n";

const J1: &str = "DEFINE VARIABLE iCount AS INTEGER.\nDISPLAY iCount.\n";
const J1_FIXED: &str = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\nDISPLAY iCount.\n";
const F2: &str = "DEFINE VARIABLE iA AS INTEGER.\nDEFINE VARIABLE iB AS INTEGER.\nDISPLAY iA iB.\n";
const F2_FIXED: &str = "DEFINE VARIABLE iA AS INTEGER NO-UNDO.\nDEFINE VARIABLE iB AS INTEGER NO-UNDO.\nDISPLAY iA iB.\n";
const CONFLICT: &str = "/* OXABL-TEST-FAULT:fix.conflict */\nDEFINE VARIABLE iA AS INTEGER.\nDEFINE VARIABLE iB AS INTEGER.\nDISPLAY iA iB.\n";

struct Run {
    exit: Option<i32>,
    stdout: String,
    stderr: String,
}

impl Run {
    fn json(&self) -> Value {
        serde_json::from_str(&self.stdout)
            .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{}", self.stdout))
    }

    fn stderr_has(&self, line: &str) {
        assert!(
            self.stderr.lines().any(|l| l == line),
            "no stderr line `{line}` in:\n{}",
            self.stderr
        );
    }

    fn no_fix_lines(&self) {
        assert!(
            !self
                .stderr
                .lines()
                .any(|l| l.starts_with("fixed ") || l.starts_with("not fixed ")),
            "unexpected fix lines in:\n{}",
            self.stderr
        );
    }
}

struct Project {
    dir: TempDir,
}

impl Project {
    fn new(config: &str) -> Self {
        let project = Project {
            dir: TempDir::new().unwrap(),
        };
        project.write("oxabl.toml", config);
        project
    }

    fn root(&self) -> &Path {
        self.dir.path()
    }

    fn write(&self, rel: &str, bytes: impl AsRef<[u8]>) {
        let path = self.root().join(rel);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, bytes).unwrap();
    }

    fn read(&self, rel: &str) -> String {
        fs::read_to_string(self.root().join(rel)).unwrap()
    }

    fn bytes(&self, rel: &str) -> Vec<u8> {
        fs::read(self.root().join(rel)).unwrap()
    }

    fn command(&self, args: &[&str]) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
        command.current_dir(self.root()).arg("check").args(args);
        command
    }

    fn run(&self, args: &[&str]) -> Run {
        let output = self.command(args).output().unwrap();
        Run {
            exit: output.status.code(),
            stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        }
    }
}

fn tx006_rows(report: &Value) -> Vec<&Value> {
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|row| row["code"] == "TX006")
        .collect()
}

// F1
#[test]
fn f1_a_fix_is_written() {
    let project = Project::new(CONF_TX);
    project.write("main.p", J1);
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), J1_FIXED);
    run.stderr_has("fixed main.p: 1 fix");
    assert!(
        run.stdout
            .lines()
            .any(|l| l == "checked 1 file: no findings, format suppressed"),
        "{}",
        run.stdout
    );
    assert_eq!(run.exit, Some(0));
}

// F2
#[test]
fn f2_several_fixes_in_one_file() {
    let project = Project::new(CONF_TX);
    project.write("main.p", F2);
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), F2_FIXED);
    run.stderr_has("fixed main.p: 2 fixes");
    assert_eq!(run.exit, Some(0));
}

// F3
#[test]
fn f3_the_json_report_has_a_fix_object_only_with_fix() {
    let project = Project::new(CONF_TX);
    project.write("main.p", F2);
    let without = project.run(&["--json", "--no-format", "main.p"]).json();
    assert!(without.get("fix").is_none(), "{without}");
    assert_eq!(project.read("main.p"), F2);

    let run = project.run(&["--fix", "--json", "--no-format", "main.p"]);
    let report = run.json();
    assert_eq!(
        report["fix"],
        json!({"fixed": [{"path": "main.p", "fixes": 2}], "not_fixed": []})
    );
    assert!(tx006_rows(&report).is_empty(), "{report}");
    assert_eq!(report["version"], 6);
    assert_eq!(run.exit, Some(0));
}

// F4
#[test]
fn f4_the_findings_left_decide_the_exit_code() {
    let project = Project::new(CONF_TX);
    project.write(
        "main.p",
        "DEFINE VARIABLE iA AS INTEGER.\nDEFINE NEW SHARED VARIABLE gB AS INTEGER.\nDISPLAY iA gB.\n",
    );
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(
        project.read("main.p"),
        "DEFINE VARIABLE iA AS INTEGER NO-UNDO.\nDEFINE NEW SHARED VARIABLE gB AS INTEGER.\nDISPLAY iA gB.\n"
    );
    run.stderr_has("fixed main.p: 1 fix");
    assert!(run.stdout.contains("`gB`"), "{}", run.stdout);
    assert_eq!(run.exit, Some(1));
}

// F5
#[test]
fn f5_nothing_to_fix_prints_no_fix_line() {
    let project = Project::new(CONF_TX);
    let clean = "DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\nDISPLAY iCount.\n";
    project.write("main.p", clean);
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    run.no_fix_lines();
    assert_eq!(project.read("main.p"), clean);
    assert_eq!(run.exit, Some(0));
}

// F6
#[test]
fn f6_a_directory_fixes_each_file_with_fixes() {
    let project = Project::new(CONF_TX);
    project.write("src/a.p", J1);
    project.write("src/b.p", F2);
    project.write("src/c.p", "MESSAGE \"hi\".\n");
    let run = project.run(&["--fix", "--no-format", "src"]);
    assert_eq!(project.read("src/a.p"), J1_FIXED);
    assert_eq!(project.read("src/b.p"), F2_FIXED);
    assert_eq!(project.read("src/c.p"), "MESSAGE \"hi\".\n");
    run.stderr_has("fixed src/a.p: 1 fix");
    run.stderr_has("fixed src/b.p: 2 fixes");
    assert_eq!(run.exit, Some(0));
}

// F7
#[test]
fn f7_two_fixes_that_change_the_same_text_leave_the_file_alone() {
    let project = Project::new(CONF_TX);
    project.write("main.p", CONFLICT);
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), CONFLICT);
    run.stderr_has("not fixed main.p: two fixes change the same text");
    assert_eq!(run.stdout.matches("TX006").count(), 2, "{}", run.stdout);
    assert_eq!(run.exit, Some(1));

    let report = project
        .run(&["--fix", "--json", "--no-format", "main.p"])
        .json();
    assert_eq!(
        report["fix"],
        json!({"fixed": [], "not_fixed": [{"path": "main.p", "reason": "two fixes change the same text"}]})
    );
    assert_eq!(project.read("main.p"), CONFLICT);
}

// F8
#[test]
fn f8_a_fixed_text_that_fails_the_guard_is_not_written() {
    let project = Project::new(CONF_TX);
    let text = format!("/* OXABL-TEST-FAULT:fix.guard */\n{J1}");
    project.write("main.p", &text);
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), text);
    run.stderr_has("not fixed main.p: the fixed text changes more than the fixes");
    assert_eq!(run.exit, Some(1));
}

// F9
#[test]
fn f9_a_panic_in_the_engine_is_a_failure_and_writes_nothing() {
    let project = Project::new(CONF_TX);
    let text = format!("/* OXABL-TEST-PANIC:fix.apply */\n{J1}");
    project.write("main.p", &text);
    let run = project.run(&["--fix", "--json", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), text);
    let report = run.json();
    let failures = report["failures"].as_array().unwrap();
    assert!(failures.iter().any(|f| f["path"] == "main.p"), "{report}");
    assert_eq!(run.exit, Some(1));
}

// F10
#[test]
fn f10_one_file_refused_and_the_other_written() {
    let project = Project::new(CONF_TX);
    project.write("src/a.p", CONFLICT);
    project.write("src/b.p", J1);
    let run = project.run(&["--fix", "--no-format", "src"]);
    assert_eq!(project.read("src/a.p"), CONFLICT);
    assert_eq!(project.read("src/b.p"), J1_FIXED);
    run.stderr_has("not fixed src/a.p: two fixes change the same text");
    run.stderr_has("fixed src/b.p: 1 fix");
    assert_eq!(run.exit, Some(1));
}

// F11
#[test]
fn f11_a_file_that_changes_during_the_run_is_not_written() {
    let project = Project::new(CONF_TX);
    project.write(
        "main.p",
        format!("/* OXABL-TEST-HOLD:fix.write@2000 */\n{J1}"),
    );
    let child = project
        .command(&["--fix", "--no-format", "main.p"])
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    std::thread::sleep(Duration::from_millis(500));
    project.write("main.p", "MESSAGE \"changed\".\n");
    let output = child.wait_with_output().unwrap();
    assert_eq!(project.read("main.p"), "MESSAGE \"changed\".\n");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr
            .lines()
            .any(|l| l == "not fixed main.p: the file changed on disk during the run"),
        "{stderr}"
    );
}

// F12
#[test]
fn f12_the_encoding_and_the_byte_order_mark_are_kept() {
    let project = Project::new(&format!(
        "{CONF_TX}\n[workspace.sources]\nencoding = \"windows-1252\"\n"
    ));
    let mut bytes = b"/* caf\xE9 */\n".to_vec();
    bytes.extend_from_slice(J1.as_bytes());
    project.write("main.p", &bytes);
    project.run(&["--fix", "--no-format", "main.p"]);
    let mut want = b"/* caf\xE9 */\n".to_vec();
    want.extend_from_slice(J1_FIXED.as_bytes());
    assert_eq!(project.bytes("main.p"), want);

    let project = Project::new(CONF_TX);
    let mut bytes = vec![0xEF, 0xBB, 0xBF];
    bytes.extend_from_slice(J1.as_bytes());
    project.write("main.p", &bytes);
    project.run(&["--fix", "--no-format", "main.p"]);
    let mut want = vec![0xEF, 0xBB, 0xBF];
    want.extend_from_slice(J1_FIXED.as_bytes());
    assert_eq!(project.bytes("main.p"), want);
}

// F13
#[test]
fn f13_crlf_is_kept() {
    let project = Project::new(CONF_TX);
    project.write(
        "main.p",
        "DEFINE VARIABLE iCount AS INTEGER.\r\nDISPLAY iCount.\r\n",
    );
    project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(
        project.bytes("main.p"),
        b"DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\r\nDISPLAY iCount.\r\n"
    );
}

// F14
#[test]
fn f14_fix_only_limits_the_rules() {
    let text = "DEFINE VARIABLE iA AS INTEGER.\nDEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\nDISPLAY iA.\n";
    let fixed = "DEFINE VARIABLE iA AS INTEGER NO-UNDO.\nDEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\nDISPLAY iA.\n";
    for only in ["TX006", "missing-no-undo", "tx006,LINT0001"] {
        let project = Project::new(CONF_TX);
        project.write("main.p", text);
        project.run(&["--fix", "--fix-only", only, "--no-format", "main.p"]);
        assert_eq!(project.read("main.p"), fixed, "--fix-only {only}");
    }
    let project = Project::new(CONF_TX);
    project.write("main.p", text);
    project.run(&["--fix", "--fix-only", "LINT0002", "--no-format", "main.p"]);
    assert!(
        project
            .read("main.p")
            .starts_with("DEFINE VARIABLE iA AS INTEGER.\n"),
        "{}",
        project.read("main.p")
    );
}

// F15
#[test]
fn f15_usage_errors_exit_2_and_write_nothing() {
    let project = Project::new(CONF_TX);
    project.write("main.p", F2);
    for args in [
        vec!["--fix", "--no-lint", "main.p"],
        vec!["--fix", "--watch", "main.p"],
        vec![
            "--fix",
            "--baseline",
            "b.json",
            "--update-baseline",
            "main.p",
        ],
        vec!["--fix-only", "TX006", "main.p"],
        vec!["--fix", "--fix-only", "NO-SUCH-RULE", "main.p"],
    ] {
        let run = project.run(&args);
        assert_eq!(run.exit, Some(2), "{args:?}\n{}", run.stderr);
        assert_eq!(project.read("main.p"), F2, "{args:?}");
    }
}

// F16
#[test]
fn f16_a_baselined_finding_is_not_fixed() {
    let project = Project::new(CONF_TX);
    project.write("main.p", J1);
    project.run(&[
        "--no-format",
        "--baseline",
        "b.json",
        "--update-baseline",
        "main.p",
    ]);
    let run = project.run(&["--fix", "--no-format", "--baseline", "b.json", "main.p"]);
    assert_eq!(project.read("main.p"), J1);
    assert_eq!(run.exit, Some(0));
    run.no_fix_lines();
}

// F17
#[test]
fn f17_include_and_preprocessor_text_is_never_written() {
    let cases: Vec<(&str, Vec<(&str, &str)>)> = vec![
        (
            CONF_TX,
            vec![(
                "main.p",
                "&SCOPED-DEFINE T INTEGER\nDEFINE VARIABLE iX AS {&T}.\nDISPLAY iX.\n",
            )],
        ),
        (
            CONF_TX,
            vec![(
                "main.p",
                "&SCOPED-DEFINE VARDEF DEFINE VARIABLE iX AS INTEGER.\n{&VARDEF}\nDISPLAY iX.\n",
            )],
        ),
        (
            CONF_TX,
            vec![(
                "main.p",
                "DEFINE VARIABLE iX AS INTEGER {&EXTRA}.\nDISPLAY iX.\n",
            )],
        ),
        (
            CONF_TX_INCLUDE,
            vec![
                ("defs.i", "DEFINE VARIABLE iInc AS INTEGER.\n"),
                ("main.p", "{defs.i}\nDISPLAY iInc.\n"),
            ],
        ),
        (
            CONF_TX,
            vec![(
                "main.p",
                "DEFINE VARIABLE iX AS INTEGER.\n@ @ @\nDISPLAY iX.\n",
            )],
        ),
        (
            CONF_TX_INCLUDE,
            vec![
                (
                    "shared.p",
                    "DEFINE VARIABLE iShared AS INTEGER.\nDISPLAY iShared.\n",
                ),
                ("main.p", "{shared.p}\n"),
            ],
        ),
    ];
    for (config, files) in cases {
        let project = Project::new(config);
        for (name, text) in &files {
            project.write(name, text);
        }
        let run = project.run(&["--fix", "--no-format", "."]);
        for (name, text) in &files {
            assert_eq!(project.read(name), *text, "{name}\n{}", run.stderr);
        }
        run.no_fix_lines();
    }
}

// F18
#[test]
fn f18_the_format_channel_judges_the_fixed_text() {
    let project = Project::new(CONF_TX);
    project.write("main.p", J1);
    let run = project.run(&["--fix", "main.p"]);
    assert_eq!(project.read("main.p"), J1_FIXED);
    let formatted = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(project.root())
        .args(["format", "--check", "main.p"])
        .output()
        .unwrap();
    let drifts = !formatted.status.success();
    assert_eq!(
        run.stdout.contains("would be reformatted"),
        drifts,
        "{}",
        run.stdout
    );
}
