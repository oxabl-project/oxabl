//! `oxabl check --format sarif|github`: the SARIF log validates against the
//! official 2.1.0 schema, and both formats hold the findings of `--json`.
//!
//! All fixtures are synthetic ABL.

use std::fs;
use std::path::Path;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

/// The OASIS schema; see `fixtures/sarif/README.md`.
const SCHEMA: &str = include_str!("../fixtures/sarif/sarif-schema-2.1.0.json");

fn write(path: &Path, contents: &str) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).unwrap();
    }
    fs::write(path, contents).unwrap();
}

/// Run `oxabl check <args>` in `dir`; `(exit, stdout, stderr)`.
fn check(dir: &Path, args: &[&str]) -> (Option<i32>, String, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        // CI sets it, and the annotation paths are relative to it.
        .env_remove("GITHUB_WORKSPACE")
        .arg("check")
        .args(args)
        .output()
        .unwrap();
    (
        output.status.code(),
        String::from_utf8(output.stdout).expect("stdout is UTF-8"),
        String::from_utf8_lossy(&output.stderr).to_string(),
    )
}

/// What the schema says is wrong with `log`; `None` for a valid log.
fn schema_errors(log: &Value) -> Option<String> {
    let url = "https://docs.oasis-open.org/sarif/sarif/v2.1.0/errata01/os/schemas/sarif-schema-2.1.0.json";
    let mut schemas = boon::Schemas::new();
    let mut compiler = boon::Compiler::new();
    compiler.enable_format_assertions();
    let schema: Value = serde_json::from_str(SCHEMA).unwrap();
    compiler.add_resource(url, schema).unwrap();
    let index = compiler.compile(url, &mut schemas).unwrap();
    schemas
        .validate(log, index)
        .err()
        .map(|error| format!("{error:#}"))
}

/// The log of a `--format sarif` run, which must be one valid document.
fn sarif(dir: &Path, args: &[&str]) -> (Option<i32>, Value) {
    let (exit, stdout, stderr) = check(dir, &[args, &["--format", "sarif"]].concat());
    let log: Value =
        serde_json::from_str(&stdout).unwrap_or_else(|e| panic!("{e}: {stdout}{stderr}"));
    assert_eq!(schema_errors(&log), None, "{log:#}");
    (exit, log)
}

fn results(log: &Value) -> &[Value] {
    log["runs"][0]["results"].as_array().unwrap()
}

fn of_rule<'a>(log: &'a Value, code: &str) -> &'a Value {
    results(log)
        .iter()
        .find(|result| result["ruleId"] == code)
        .unwrap_or_else(|| panic!("no {code} in {log:#}"))
}

fn location(result: &Value) -> &Value {
    &result["locations"][0]["physicalLocation"]
}

fn notifications(log: &Value) -> Vec<(String, String)> {
    let all = &log["runs"][0]["invocations"][0]["toolExecutionNotifications"];
    all.as_array()
        .into_iter()
        .flatten()
        .map(|n| {
            (
                n["level"].as_str().unwrap().to_string(),
                n["message"]["text"].as_str().unwrap().to_string(),
            )
        })
        .collect()
}

/// `RUN VALUE(...)` over two lines (CL001), a finding after characters outside
/// ASCII, an unused variable with a fix, and a finding in an include.
fn workspace() -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    write(
        &root.join("oxabl.toml"),
        "[workspace]\nname = \"p\"\n[workspace.lint]\nenable = [\"strict.calls\"]\n\
         no-such-rule = \"off\"\n",
    );
    write(
        &root.join("src/a b,c%d.p"),
        "DEFINE VARIABLE v-old AS CHARACTER NO-UNDO.\n\
         MESSAGE \"é😀\" v-missing%x.\n\
         RUN VALUE(v-old +\n  \".p\").\n",
    );
    write(&root.join("src/inc.i"), "v-from-include = 1.\n");
    write(&root.join("src/b.p"), "{inc.i}\n");
    write(
        &root.join("src/fix.p"),
        "DEFINE VARIABLE v-unused AS INTEGER NO-UNDO.\nMESSAGE v-nope.\n",
    );
    dir
}

const INCLUDES: [&str; 4] = ["src", "-I", "src", "--include-findings"];

#[test]
fn the_sarif_log_is_valid_and_holds_the_run() {
    let dir = workspace();
    let (exit, log) = sarif(dir.path(), &INCLUDES);
    assert_eq!(exit, Some(1));
    let run = &log["runs"][0];
    assert_eq!(run["tool"]["driver"]["name"], "oxabl");
    assert_eq!(run["columnKind"], "utf16CodeUnits");

    // Every rule of the registry is described, found or not.
    let rules = run["tool"]["driver"]["rules"].as_array().unwrap();
    assert!(rules.len() > 40, "{}", rules.len());
    let cl001 = rules.iter().find(|r| r["id"] == "CL001").unwrap();
    assert_eq!(cl001["name"], "run-value");
    assert_eq!(cl001["defaultConfiguration"]["level"], "warning");
    assert!(cl001["shortDescription"]["text"].is_string());
    assert!(cl001["help"]["text"].is_string());
    assert_eq!(cl001["properties"].get("security-severity"), None);
    let security = rules
        .iter()
        .find(|rule| rule["id"] == "ABLSEC019")
        .expect("a rule of the security group");
    assert_eq!(security["properties"]["security-severity"], "5.5");
    assert_eq!(security["properties"]["tags"][0], "security");
    assert_ne!(
        security["help"]["text"],
        security["shortDescription"]["text"]
    );
    for result in results(&log) {
        let index = result["ruleIndex"].as_u64().unwrap() as usize;
        assert_eq!(rules[index]["id"], result["ruleId"], "{result:#}");
    }

    // Lines and UTF-16 columns: `é` is one unit and the emoji is two.
    let undefined = results(&log)
        .iter()
        .find(|r| r["message"]["text"] == "undefined symbol `v-missing%x`")
        .unwrap();
    assert_eq!(undefined["level"], "error");
    assert_eq!(
        location(undefined)["region"],
        serde_json::json!({"startLine": 2, "startColumn": 15, "endLine": 2, "endColumn": 26})
    );

    let ranged = of_rule(&log, "CL001");
    let region = &location(ranged)["region"];
    assert_eq!(region["startLine"], 3, "{ranged:#}");
    assert_eq!(region["endLine"], 4, "{ranged:#}");

    let artifact = &location(ranged)["artifactLocation"];
    assert_eq!(artifact["uri"], "src/a%20b%2Cc%25d.p");
    assert_eq!(artifact["uriBaseId"], "%SRCROOT%");
    let base = run["originalUriBaseIds"]["%SRCROOT%"]["uri"]
        .as_str()
        .unwrap();
    assert!(
        base.starts_with("file:///") && base.ends_with('/'),
        "{base}"
    );

    assert!(ranged["partialFingerprints"]["oxablFinding/v1"].is_string());

    let fix = &of_rule(&log, "LINT0002")["fixes"][0];
    assert!(fix["description"]["text"].is_string(), "{fix:#}");
    let change = &fix["artifactChanges"][0];
    assert_eq!(change["artifactLocation"]["uri"], "src/fix.p");
    assert_eq!(
        change["replacements"][0]["deletedRegion"]["startLine"], 1,
        "{fix:#}"
    );

    let included = results(&log)
        .iter()
        .find(|r| location(r)["artifactLocation"]["uri"] == "src/inc.i")
        .unwrap_or_else(|| panic!("{log:#}"));
    assert!(
        included["message"]["text"]
            .as_str()
            .unwrap()
            .contains("(in the compilation unit of "),
        "{included:#}"
    );

    assert_eq!(run["invocations"][0]["executionSuccessful"], true);
    assert!(
        notifications(&log)
            .iter()
            .any(|(level, text)| level == "warning" && text.contains("no-such-rule")),
        "{log:#}"
    );
}

/// Columns count the decoded text, not the bytes of the file or of its UTF-8
/// form, and a CRLF line end is no part of a line.
#[test]
fn a_crlf_file_in_a_code_page_has_utf16_columns() {
    let dir = TempDir::new().unwrap();
    write(
        &dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"p\"\n[workspace.sources]\nencoding = \"windows-1252\"\n\
         [workspace.lint]\nenable = [\"strict.calls\"]\n",
    );
    fs::write(
        dir.path().join("a.p"),
        b"MESSAGE \"\xe9\xe9\" v-none.\r\nRUN VALUE(\"a\" +\r\n  STRING(TIME) + \"\xe9\").\r\n",
    )
    .unwrap();

    let (_, log) = sarif(dir.path(), &["a.p", "--no-format"]);
    let undefined = of_rule(&log, "LINT0001");
    assert_eq!(
        location(undefined)["region"],
        serde_json::json!({"startLine": 1, "startColumn": 14, "endLine": 1, "endColumn": 20})
    );
    let region = &location(of_rule(&log, "CL001"))["region"];
    assert_eq!(
        (
            &region["startLine"],
            &region["endLine"],
            &region["endColumn"]
        ),
        (&2.into(), &3.into(), &21.into()),
        "{region:#}"
    );

    let (_, stdout, _) = check(dir.path(), &["a.p", "--no-format", "--format", "github"]);
    assert!(!stdout.contains('\r'), "{stdout:?}");
    assert!(
        stdout.contains(",line=1,col=14,endLine=1,endColumn=20,"),
        "{stdout}"
    );
}

#[test]
fn the_schema_check_can_fail() {
    let dir = workspace();
    let (_, mut log) = sarif(dir.path(), &["src"]);
    log["runs"][0]["results"][0]["locations"][0]["physicalLocation"]["region"]["startLine"] =
        0.into();
    assert!(schema_errors(&log).is_some());
}

#[test]
fn a_failed_file_a_drift_and_a_stale_entry_are_notifications() {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    write(&root.join("oxabl.toml"), "[workspace]\nname = \"p\"\n");
    let file = root.join("a.p");
    write(&file, "DEFINE VARIABLE v-old AS INTEGER NO-UNDO.\n");
    let base = [".", "--baseline", "b.json"];
    check(root, &[&base[..], &["--update-baseline"]].concat());
    write(&file, "DO:\n            MESSAGE 1.\nEND.\n");
    // Not UTF-8 text, so the file cannot be read.
    fs::write(root.join("bad.p"), [b'M', 0xff, 0xfe, b'.']).unwrap();

    let (exit, log) = sarif(root, &[&base[..], &["--ratchet"]].concat());
    assert_eq!(exit, Some(1), "{log:#}");
    assert!(results(&log).is_empty(), "{log:#}");
    assert_eq!(
        log["runs"][0]["invocations"][0]["executionSuccessful"],
        false
    );
    let found = notifications(&log);
    for expected in [
        "cannot read",
        "would be reformatted",
        "stale baseline entry",
    ] {
        assert!(
            found
                .iter()
                .any(|(level, text)| level == "error" && text.contains(expected)),
            "{expected}: {found:?}"
        );
    }

    let (exit, lines, stderr) = check(
        root,
        &[&base[..], &["--ratchet", "--format", "github"]].concat(),
    );
    assert_eq!(exit, Some(1), "{stderr}");
    for expected in [
        "::error file=bad.p,title=oxabl::cannot read",
        "::error file=a.p,title=format::",
        "::error file=a.p,title=stale baseline entry::stale baseline entry: LINT0002",
    ] {
        assert!(lines.contains(expected), "{expected}: {lines}");
    }
}

#[test]
fn github_annotations_escape_and_give_a_range() {
    let dir = workspace();
    let (exit, stdout, stderr) = check(dir.path(), &["src", "--no-format", "--format", "github"]);
    assert_eq!(exit, Some(1), "{stderr}");
    let lines: Vec<&str> = stdout.lines().collect();
    assert!(lines.iter().all(|line| line.starts_with("::")), "{stdout}");

    let file = "file=src/a b%2Cc%25d.p";
    let ranged = format!("::warning {file},line=3,endLine=4,title=CL001 run-value::");
    assert!(
        lines.iter().any(|line| line.starts_with(&ranged)),
        "{stdout}"
    );
    let undefined = format!(
        "::error {file},line=2,col=15,endLine=2,endColumn=26,title=LINT0001 undefined-symbol::\
         undefined symbol `v-missing%25x`"
    );
    assert!(lines.contains(&undefined.as_str()), "{stdout}");

    // GitHub shows only some annotations of each type: errors come first.
    let last_error = lines.iter().rposition(|l| l.starts_with("::error"));
    let first_warning = lines.iter().position(|l| l.starts_with("::warning"));
    assert!(last_error < first_warning, "{stdout}");
}

/// A Windows file name has no `:`.
#[cfg(unix)]
#[test]
fn a_colon_in_a_file_name_is_escaped_in_the_property_only() {
    let dir = TempDir::new().unwrap();
    write(&dir.path().join("a:b.p"), "MESSAGE v-none.\n");
    let (_, stdout, stderr) = check(dir.path(), &["a:b.p", "--no-format", "--format", "github"]);
    assert!(
        stdout.starts_with("::error file=a%3Ab.p,line=1,"),
        "{stdout}{stderr}"
    );
    assert!(
        stdout.ends_with("::undefined symbol `v-none`\n"),
        "{stdout}"
    );
}

#[test]
fn annotation_paths_are_relative_to_the_checkout_of_the_job() {
    let dir = TempDir::new().unwrap();
    let app = dir.path().join("app");
    write(&app.join("oxabl.toml"), "[workspace]\nname = \"p\"\n");
    write(&app.join("a.p"), "MESSAGE v-none.\n");
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(&app)
        .env("GITHUB_WORKSPACE", dir.path())
        .args(["check", "a.p", "--no-format", "--format", "github"])
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(stdout.starts_with("::error file=app/a.p,"), "{stdout}");
}

#[test]
fn with_a_baseline_only_new_findings_are_reported() {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    write(&root.join("oxabl.toml"), "[workspace]\nname = \"p\"\n");
    let file = root.join("a.p");
    write(&file, "MESSAGE v-old.\n");
    let base = [".", "--no-format", "--baseline", "b.json"];
    check(root, &[&base[..], &["--update-baseline"]].concat());

    let (exit, log) = sarif(root, &base);
    assert_eq!(exit, Some(0));
    assert!(results(&log).is_empty(), "{log:#}");

    // The same statement again: only the second is new, and its fingerprint is
    // not that of the recorded one.
    write(&file, "MESSAGE v-old.\nMESSAGE v-old.\n");
    let (exit, log) = sarif(root, &base);
    assert_eq!(exit, Some(1));
    let [new] = results(&log) else {
        panic!("{log:#}");
    };
    assert_eq!(location(new)["region"]["startLine"], 2);
    assert!(new.get("baselineState").is_none(), "{new:#}");
    let print = new["partialFingerprints"]["oxablFinding/v1"]
        .as_str()
        .unwrap();
    assert!(print.ends_with(":1"), "{print}");

    let (_, stdout, _) = check(root, &[&base[..], &["--format", "github"]].concat());
    assert_eq!(stdout.lines().count(), 1, "{stdout}");
    assert!(stdout.contains(",line=2,"), "{stdout}");
}

#[test]
fn stdout_stays_one_document_with_numbers_that_are_out_of_range() {
    let dir = TempDir::new().unwrap();
    let digits = "9".repeat(400);
    write(
        &dir.path().join("n.p"),
        &format!(
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
             i = {digits}.\n\
             DEFINE VARIABLE d AS DECIMAL NO-UNDO.\n\
             d = {digits}.{digits}.\n\
             MESSAGE i d v-none.\n"
        ),
    );
    let (_, log) = sarif(dir.path(), &["n.p"]);
    assert!(!results(&log).is_empty(), "{log:#}");
    for format in ["json", "github"] {
        let (_, stdout, stderr) = check(dir.path(), &["n.p", "--format", format]);
        assert!(!stdout.is_empty(), "{stderr}");
        if format == "json" {
            serde_json::from_str::<Value>(&stdout).unwrap_or_else(|e| panic!("{e}: {stdout}"));
        } else {
            assert!(stdout.lines().all(|l| l.starts_with("::")), "{stdout}");
        }
    }
}

#[test]
fn format_json_is_the_json_flag_and_text_stays_the_default() {
    let dir = workspace();
    let flag = check(dir.path(), &["src", "--json"]);
    let format = check(dir.path(), &["src", "--format", "json"]);
    assert_eq!((flag.0, flag.1), (format.0, format.1));
    let default = check(dir.path(), &["src"]);
    let text = check(dir.path(), &["src", "--format", "text"]);
    assert_eq!((default.0, default.1), (text.0, text.1));

    for args in [
        &["src", "--json", "--format", "sarif"][..],
        &["src", "--summary", "--format", "sarif"],
        &["src", "--summary", "--format", "github"],
        &["src", "--watch", "--format", "github"],
    ] {
        let (exit, stdout, stderr) = check(dir.path(), args);
        assert_eq!(exit, Some(2), "{args:?}: {stdout}{stderr}");
        assert_eq!(stdout, "", "{args:?}");
    }
}
