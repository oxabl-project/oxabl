//! The `USING` fix of `undefined-symbol` (LINT0001), through `oxabl check
//! --json`, `oxabl check --fix` and `oxabl lsp`. Synthetic ABL only.

#![cfg(unix)]

#[path = "common/quick_fix_project.rs"]
mod project;
#[path = "lsp/session.rs"]
mod session;

use project::{CONF_USING, Project, apply_fix, rows};
use serde_json::{Value, json};
use session::{Session, file_uri};

const HELPER: &str =
    "CLASS app.util.Helper:\n    METHOD PUBLIC VOID Run():\n    END METHOD.\nEND CLASS.\n";
const S1: &str = "DEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\noHelper:Run().\n";
const S1_FIXED: &str = "USING app.util.Helper.\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\noHelper:Run().\n";

fn project() -> Project {
    let project = Project::new(CONF_USING);
    project.write("src/app/util/Helper.cls", HELPER);
    project
}

fn helper_rows(report: &Value) -> Vec<&Value> {
    rows(report, "LINT0001")
        .into_iter()
        .filter(|row| row["message"].as_str().unwrap().contains("`Helper`"))
        .collect()
}

fn has_fix(row: &Value) -> bool {
    row.get("fixes")
        .is_some_and(|f| !f.as_array().unwrap().is_empty())
}

#[track_caller]
fn fix_main(project: &Project, file: &str) -> project::Run {
    let before = project::codes(&project.report(&[file]));
    let run = project.run(&["--fix", "--no-format", file]);
    let after = project.report(&[file]);
    assert!(
        helper_rows(&after).is_empty(),
        "a LINT0001 finding for Helper is left:\n{after}\n{}",
        project.read(file)
    );
    for code in project::codes(&after) {
        assert!(before.contains(&code), "new `{code}` finding: {after}");
    }
    run
}

// S1
#[test]
fn s1_no_using_yet() {
    let project = project();
    project.write("src/main.p", S1);
    let report = project.report(&["src/main.p"]);
    let rows = helper_rows(&report);
    assert_eq!(rows.len(), 1, "{report}");
    assert_eq!(
        rows[0]["fixes"],
        json!([{
            "title": "Add `USING app.util.Helper.`",
            "preferred": true,
            "edits": [{
                "path": "src/main.p",
                "span": {"start": 0, "end": 0},
                "start": {"byte": 0, "line": 1, "column": 1},
                "end": {"byte": 0, "line": 1, "column": 1},
                "new_text": "USING app.util.Helper.\n"
            }]
        }])
    );
    fix_main(&project, "src/main.p");
    assert_eq!(project.read("src/main.p"), S1_FIXED);
}

// S2
#[test]
fn s2_after_the_last_using() {
    let project = project();
    project.write(
        "src/app/model/Order.cls",
        "CLASS app.model.Order:\nEND CLASS.\n",
    );
    project.write(
        "src/main.p",
        "USING app.model.Order.\n\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\n",
    );
    fix_main(&project, "src/main.p");
    assert_eq!(
        project.read("src/main.p"),
        "USING app.model.Order.\nUSING app.util.Helper.\n\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\n"
    );
}

// S3
#[test]
fn s3_after_a_header_comment() {
    let project = project();
    project.write(
        "src/main.p",
        "/* order entry */\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\n",
    );
    fix_main(&project, "src/main.p");
    assert_eq!(
        project.read("src/main.p"),
        "/* order entry */\nUSING app.util.Helper.\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\n"
    );
}

// S4
#[test]
fn s4_one_using_for_several_findings() {
    let project = project();
    project.write(
        "src/main.p",
        "DEFINE VARIABLE o1 AS app.util.Helper NO-UNDO.\nDEFINE VARIABLE o2 AS app.util.Helper NO-UNDO.\no1 = NEW Helper().\no2 = NEW Helper().\n",
    );
    let report = project.report(&["src/main.p"]);
    assert_eq!(helper_rows(&report).len(), 2, "{report}");
    let run = fix_main(&project, "src/main.p");
    let text = project.read("src/main.p");
    assert_eq!(text.matches("USING app.util.Helper.").count(), 1, "{text}");
    assert!(
        run.stderr.lines().any(|l| l == "fixed src/main.p: 1 fix"),
        "{}",
        run.stderr
    );
}

// S5
#[test]
fn s5_a_class_file() {
    let project = project();
    let class = "CLASS app.Main:\n    METHOD PUBLIC VOID Go():\n        DEFINE VARIABLE o AS app.util.Helper NO-UNDO.\n        o = NEW Helper().\n    END METHOD.\nEND CLASS.\n";
    project.write("src/app/Main.cls", class);
    fix_main(&project, "src/app/Main.cls");
    assert_eq!(
        project.read("src/app/Main.cls"),
        format!("USING app.util.Helper.\n{class}")
    );
}

// S6
#[test]
fn s6_keyword_case_and_line_breaks() {
    let project = project();
    project.write(
        "src/main.p",
        "define variable oHelper as app.util.Helper no-undo.\noHelper = new Helper().\n",
    );
    fix_main(&project, "src/main.p");
    assert_eq!(
        project.read("src/main.p"),
        "using app.util.Helper.\ndefine variable oHelper as app.util.Helper no-undo.\noHelper = new Helper().\n"
    );
    let project = self::project();
    project.write(
        "src/main.p",
        "DEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\r\noHelper = NEW Helper().\r\n",
    );
    fix_main(&project, "src/main.p");
    assert_eq!(
        project.read("src/main.p"),
        "USING app.util.Helper.\r\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\r\noHelper = NEW Helper().\r\n"
    );
}

type Change = fn(&Project);

// S7
#[test]
fn s7_cases_with_no_fix_stay_unchanged() {
    let cases: &[(&str, Change, &str)] = &[
        (
            "S7a two classes of the name",
            |p| p.write("src/lib/Helper.cls", "CLASS lib.Helper:\nEND CLASS.\n"),
            S1,
        ),
        (
            "S7b no class of the name",
            |p| std::fs::remove_file(p.root().join("src/app/util/Helper.cls")).unwrap(),
            S1,
        ),
        (
            "S7c a directive before the first statement",
            |_| {},
            "&SCOPED-DEFINE X 1\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\n",
        ),
        (
            "S7d an include before the first statement",
            |p| p.write("src/top.i", ""),
            "{src/top.i}\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW Helper().\n",
        ),
        (
            "S7e the reference in an include",
            |p| p.write("src/new.i", "oHelper = NEW Helper().\n"),
            "DEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\n{src/new.i}\n",
        ),
        (
            "S7f the class name from the preprocessor",
            |_| {},
            "&SCOPED-DEFINE CLS Helper\nDEFINE VARIABLE oHelper AS app.util.Helper NO-UNDO.\noHelper = NEW {&CLS}().\n",
        ),
    ];
    for (name, change, main) in cases {
        let project = project();
        change(&project);
        project.write("src/main.p", main);
        // A live control: the same run fixes this file.
        project.write("src/control.p", S1);
        project.write(
            "src/app/other/Other.cls",
            "CLASS app.other.Other:\nEND CLASS.\n",
        );
        let report = project.report(&["src"]);
        for row in report["diagnostics"].as_array().unwrap() {
            if row["path"].as_str().unwrap().ends_with("main.p") {
                assert!(!has_fix(row), "{name}: {row}");
            }
        }
        let run = project.run(&["--fix", "--no-format", "src"]);
        assert_eq!(project.read("src/main.p"), *main, "{name}\n{}", run.stderr);
        if *name != "S7a two classes of the name" && *name != "S7b no class of the name" {
            // The control is fixed only when its class is the one class.
            assert_eq!(
                project.read("src/control.p"),
                S1_FIXED,
                "{name}: {}",
                run.stderr
            );
        }
    }
}

// A file named like the class whose header declares another name is no second class.
#[test]
fn s7g_a_class_file_with_another_declared_name_is_not_a_second_class() {
    let project = project();
    project.write("src/x/Helper.cls", "CLASS other.Helper:\nEND CLASS.\n");
    project.write("src/main.p", S1);
    fix_main(&project, "src/main.p");
    assert_eq!(project.read("src/main.p"), S1_FIXED);
}

// A built-in class with the same simple name makes the name ambiguous.
#[test]
fn s7h_a_built_in_class_of_the_same_simple_name_gets_no_fix() {
    let project = Project::new(CONF_USING);
    project.write(
        "src/app/util/JsonObject.cls",
        "CLASS app.util.JsonObject:\nEND CLASS.\n",
    );
    let text = "DEFINE VARIABLE o AS app.util.JsonObject NO-UNDO.\no = NEW JsonObject().\n";
    project.write("src/main.p", text);
    let report = project.report(&["src/main.p"]);
    let found = rows(&report, "LINT0001");
    assert_eq!(found.len(), 1, "the finding must exist: {report}");
    assert!(!has_fix(found[0]), "{}", found[0]);
    project.run(&["--fix", "--no-format", "src/main.p"]);
    assert_eq!(project.read("src/main.p"), text);
}

fn lsp_session(project: &Project) -> Session {
    let caps = json!({"textDocument": {
        "publishDiagnostics": {},
        "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}}
    }, "workspace": {"workspaceEdit": {"documentChanges": true}}});
    Session::start_with(project.root(), caps)
}

fn open(session: &mut Session, project: &Project, name: &str, version: u64) -> String {
    let path = project.root().join(name);
    let uri = file_uri(&path);
    session.open(&path, &project.read(name));
    session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == json!(uri)
            && m["params"]["version"] == json!(version)
    });
    uri
}

fn using_actions(session: &mut Session, uri: &str, line: u32) -> Vec<Value> {
    let answer = session.request(
        "textDocument/codeAction",
        json!({"textDocument": {"uri": uri},
               "range": {"start": {"line": line, "character": 10}, "end": {"line": line, "character": 10}},
               "context": {"diagnostics": []}}),
    );
    answer["result"]
        .as_array()
        .cloned()
        .unwrap_or_default()
        .into_iter()
        .filter(|a| a["title"].as_str().unwrap().starts_with("Add `USING"))
        .collect()
}

// S9
#[test]
fn s9_the_language_server_offers_the_using() {
    let project = project();
    project.write("src/main.p", S1);
    let mut session = lsp_session(&project);
    let uri = open(&mut session, &project, "src/main.p", 1);
    let actions = using_actions(&mut session, &uri, 1);
    assert_eq!(actions.len(), 1, "{actions:?}");
    assert_eq!(actions[0]["title"], "Add `USING app.util.Helper.`");
    assert_eq!(actions[0]["isPreferred"], true);
    let edit = &actions[0]["edit"]["documentChanges"][0]["edits"][0];
    assert_eq!(edit["newText"], "USING app.util.Helper.\n");
    assert_eq!(edit["range"]["start"], json!({"line": 0, "character": 0}));
    assert_eq!(edit["range"]["end"], json!({"line": 0, "character": 0}));
    // The JSON edit applies to the same text.
    let report = project.report(&["src/main.p"]);
    let fix = &helper_rows(&report)[0]["fixes"][0];
    assert_eq!(apply_fix(S1, fix), S1_FIXED);
}

// S8
#[test]
fn s8_a_new_class_file_is_seen() {
    let project = project();
    std::fs::remove_file(project.root().join("src/app/util/Helper.cls")).unwrap();
    project.write("src/main.p", S1);
    let mut session = lsp_session(&project);
    let uri = open(&mut session, &project, "src/main.p", 1);
    assert!(using_actions(&mut session, &uri, 1).is_empty());
    project.write("src/app/util/Helper.cls", HELPER);
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&project.root().join("src/app/util/Helper.cls")), "type": 1}]}
    }));
    // The listing drops on the event and the fix appears with the next request.
    let limit = std::time::Instant::now() + std::time::Duration::from_secs(20);
    loop {
        let actions = using_actions(&mut session, &uri, 1);
        if let Some(action) = actions.first() {
            assert_eq!(action["title"], "Add `USING app.util.Helper.`");
            assert_eq!(action["isPreferred"], true);
            return;
        }
        assert!(
            std::time::Instant::now() < limit,
            "the USING fix never appeared"
        );
        std::thread::sleep(std::time::Duration::from_millis(100));
    }
}
