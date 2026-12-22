//! The `USING` fix of `undefined-symbol` (LINT0001), through `oxabl check
//! --json`, `oxabl check --fix` and `oxabl lsp`. Synthetic ABL only.

use crate::project;
use crate::session;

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
    using_actions_at(session, uri, (line, 10))
}

fn using_actions_at(session: &mut Session, uri: &str, at: (u32, u32)) -> Vec<Value> {
    let (line, character) = at;
    let answer = session.request(
        "textDocument/codeAction",
        json!({"textDocument": {"uri": uri},
               "range": {"start": {"line": line, "character": character}, "end": {"line": line, "character": character}},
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

// The type of a declaration and the class of a `NEW` that resolve to no class,
// and the `USING` fix for a built-in class.

const JSON: &str = "Progress.Json.ObjectModel.JsonObject";
const J1: &str = "DEFINE VARIABLE j AS JsonObject NO-UNDO.\nj = NEW JsonObject().\nMESSAGE STRING(j:GetCharacter(\"a\")).\n";
const J1_FIXED: &str = "USING Progress.Json.ObjectModel.JsonObject.\nDEFINE VARIABLE j AS JsonObject NO-UNDO.\nj = NEW JsonObject().\nMESSAGE STRING(j:GetCharacter(\"a\")).\n";

// A `$LIB:` library whose packages are declared, and a procedure-only one.
const LIBRARIES: &str = "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"src\", \"$LIB:vendor\", \"$LIB:procs\"]\n\n[workspace.libraries]\nvendor = { packages = [\"vendor\"] }\nprocs = { packages = [] }\n";
const LIB_MAIN: &str = "DEFINE VARIABLE j AS JsonObject NO-UNDO.\nj = NEW JsonObject().\nDEFINE VARIABLE h AS Helper NO-UNDO.\nh = NEW Helper().\n";
const LIB_EXTERNAL: &str = "USING vendor.*.\nDEFINE VARIABLE v AS vendor.Client NO-UNDO.\nDEFINE VARIABLE c AS Client NO-UNDO.\n";

fn rows_for<'a>(report: &'a Value, name: &str) -> Vec<&'a Value> {
    let needle = format!("`{name}`");
    rows(report, "LINT0001")
        .into_iter()
        .filter(|row| row["message"].as_str().unwrap().contains(&needle))
        .collect()
}

/// The `LINT0001` rows of `file` for `name`, and the lines they sit on.
fn lines_of(rows: &[&Value]) -> Vec<u64> {
    let mut lines: Vec<u64> = rows
        .iter()
        .map(|row| row["start"]["line"].as_u64().unwrap())
        .collect();
    lines.sort_unstable();
    lines
}

#[test]
fn a_built_in_class_with_no_using_gets_a_finding_and_the_fix() {
    let project = project();
    project.write("src/main.p", J1);
    let report = project.report(&["src/main.p"]);
    let found = rows_for(&report, "JsonObject");
    assert_eq!(lines_of(&found), [1, 2], "{report}");
    let title = format!("Add `USING {JSON}.`");
    for row in &found {
        assert_eq!(project::fix_titles(row), [(title.as_str(), true)], "{row}");
        assert_eq!(apply_fix(J1, &row["fixes"][0]), J1_FIXED);
    }
    project.run(&["--fix", "--no-format", "src/main.p"]);
    assert_eq!(project.read("src/main.p"), J1_FIXED);
    assert!(rows_for(&project.report(&["src/main.p"]), "JsonObject").is_empty());
}

#[test]
fn a_type_with_no_class_gets_a_finding_and_no_fix() {
    let project = project();
    let text = "DEFINE VARIABLE n AS Nope NO-UNDO.\nMESSAGE STRING(n).\n";
    project.write("src/main.p", text);
    let report = project.report(&["src/main.p"]);
    let found = rows_for(&report, "Nope");
    assert_eq!(lines_of(&found), [1], "{report}");
    assert!(!has_fix(found[0]), "{}", found[0]);
    project.run(&["--fix", "--no-format", "src/main.p"]);
    assert_eq!(project.read("src/main.p"), text);
}

// Every place that takes a class type.
#[test]
fn each_place_of_a_class_type_is_checked() {
    let project = project();
    let text = "\
DEFINE VARIABLE a AS Nope1 NO-UNDO.
DEFINE INPUT PARAMETER b AS Nope2 NO-UNDO.
VAR Nope3 c.
VAR Nope7 d, e.
DEFINE TEMP-TABLE tt FIELD f AS Nope4.
FUNCTION fn RETURNS Nope5 ():
    RETURN ?.
END FUNCTION.
CATCH e AS Nope6:
END CATCH.
MESSAGE STRING(a) b c d e.
";
    project.write("src/main.p", text);
    let report = project.report(&["src/main.p"]);
    for number in [1, 2, 3, 4, 5, 6, 7] {
        let name = format!("Nope{number}");
        assert_eq!(rows_for(&report, &name).len(), 1, "{name}: {report}");
    }
}

// The type of a `VAR` list sits before the first name. Text of a string that
// looks like `VAR Name` must not stand for it.
#[test]
fn the_type_of_a_var_list_is_found_from_its_statement_and_not_from_nearby_text() {
    let project = project();
    let filler = "x ".repeat(400);
    let text = format!("VAR Nope a = \"{filler} var Nope \", b.\nMESSAGE STRING(a) STRING(b).\n");
    project.write("src/main.p", &text);
    let report = project.report(&["src/main.p"]);
    let found = rows_for(&report, "Nope");
    assert_eq!(found.len(), 1, "{report}");
    assert_eq!(found[0]["span"]["start"], 4, "{}", found[0]);
}

#[test]
fn a_member_of_a_class_file_with_an_unknown_type_is_checked() {
    let project = project();
    let class = "CLASS app.Main:\n    DEFINE PUBLIC PROPERTY P AS Nope GET. SET.\n    METHOD PUBLIC Nope2 Go(INPUT x AS Nope3):\n    END METHOD.\nEND CLASS.\n";
    project.write("src/app/Main.cls", class);
    let report = project.report(&["src/app/Main.cls"]);
    for name in ["Nope", "Nope2", "Nope3"] {
        assert_eq!(rows_for(&report, name).len(), 1, "{name}: {report}");
    }
}

// The compiler rejects a class header that names a missing super class or
// interface (12918, 12937, 16469 on OpenEdge 12.8).
#[test]
fn a_supertype_with_no_class_gets_a_finding() {
    let project = project();
    let files = [
        (
            "src/Base.cls",
            "CLASS Base INHERITS app.Nope:\nEND CLASS.\n",
            "app.Nope",
        ),
        (
            "src/Impl.cls",
            "CLASS Impl IMPLEMENTS Progress.Lang.IComparable, Nope:\nEND CLASS.\n",
            "Nope",
        ),
        (
            "src/IFace.cls",
            "INTERFACE IFace INHERITS app.Nope:\nEND INTERFACE.\n",
            "app.Nope",
        ),
    ];
    for (file, text, name) in files {
        project.write(file, text);
        let report = project.report(&[file]);
        let found = rows_for(&report, name);
        assert_eq!(lines_of(&found), [1], "{file}: {report}");
        assert!(!has_fix(found[0]), "{}", found[0]);
    }
}

#[test]
fn a_supertype_with_one_class_of_its_name_gets_the_using_fix() {
    let project = project();
    project.write(
        "src/Child.cls",
        "CLASS Child INHERITS Helper:\nEND CLASS.\n",
    );
    fix_main(&project, "src/Child.cls");
    assert_eq!(
        project.read("src/Child.cls"),
        "USING app.util.Helper.\nCLASS Child INHERITS Helper:\nEND CLASS.\n"
    );
}

// 12886 on OpenEdge 12.8 for each of the three.
#[test]
fn a_type_operand_with_no_class_gets_a_finding() {
    let project = project();
    project.write(
        "src/main.p",
        "\
DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.
DEFINE VARIABLE c AS Progress.Lang.Class NO-UNDO.
o = CAST(o, app.Nope1).
MESSAGE TYPE-OF(o, app.Nope2).
c = GET-CLASS(app.Nope3).
MESSAGE STRING(c).
",
    );
    let report = project.report(&["src/main.p"]);
    for (name, line) in [("app.Nope1", 3), ("app.Nope2", 4), ("app.Nope3", 5)] {
        assert_eq!(
            lines_of(&rows_for(&report, name)),
            [line],
            "{name}: {report}"
        );
    }
}

#[test]
fn a_type_operand_gets_the_using_fix() {
    let project = project();
    project.write(
        "src/main.p",
        "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no = CAST(o, Helper).\nMESSAGE STRING(o).\n",
    );
    fix_main(&project, "src/main.p");
    assert_eq!(
        project.read("src/main.p"),
        "USING app.util.Helper.\nDEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no = CAST(o, Helper).\nMESSAGE STRING(o).\n"
    );
}

#[test]
fn a_supertype_or_operand_that_may_exist_gets_no_finding() {
    let cases: &[(&str, &str)] = &[
        (
            "src/main.p",
            "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no = CAST(o, app.util.Helper).\no = CAST(o, Progress.Lang.AppError).\nMESSAGE TYPE-OF(o, System.Windows.Forms.Form) TYPE-OF(o, Object).\n",
        ),
        (
            "src/Net.cls",
            "CLASS Net INHERITS System.Windows.Forms.Form:\nEND CLASS.\n",
        ),
        (
            "src/Mac.cls",
            "&SCOPED-DEFINE B app.Nope\nCLASS Mac INHERITS {&B}:\nEND CLASS.\n",
        ),
        (
            "src/Asm.cls",
            "USING Vendor.Tools.* FROM ASSEMBLY.\nCLASS Asm INHERITS Nope:\nEND CLASS.\n",
        ),
    ];
    for (file, text) in cases {
        let project = project();
        project.write(file, text);
        let report = project.report(&[file]);
        assert!(rows(&report, "LINT0001").is_empty(), "{file}: {report}");
    }
}

#[test]
fn a_shared_simple_name_gets_a_finding_and_no_fix() {
    let project = Project::new(CONF_USING);
    // Two built-in classes of one name, in two packages.
    let both = "DEFINE VARIABLE c AS ConfigBuilder NO-UNDO.\nMESSAGE STRING(c).\n";
    // A built-in class and a workspace class of one name.
    project.write(
        "src/app/util/JsonObject.cls",
        "CLASS app.util.JsonObject:\nEND CLASS.\n",
    );
    project.write("src/two.p", both);
    project.write("src/mixed.p", J1);
    for file in ["src/two.p", "src/mixed.p"] {
        let report = project.report(&[file]);
        let found: Vec<&Value> = rows(&report, "LINT0001");
        assert!(!found.is_empty(), "{file}: {report}");
        assert!(found.iter().all(|row| !has_fix(row)), "{file}: {report}");
        project.run(&["--fix", "--no-format", file]);
    }
    assert_eq!(project.read("src/two.p"), both);
    assert_eq!(project.read("src/mixed.p"), J1);
}

// Each of these is a program that compiles, or that oxabl cannot judge.
#[test]
fn a_class_name_that_resolves_or_may_exist_gets_no_finding() {
    let cases: &[(&str, &str)] = &[
        ("the USING is written", J1_FIXED),
        (
            "a wildcard USING of the package",
            "USING Progress.Json.ObjectModel.*.\nDEFINE VARIABLE j AS JsonObject NO-UNDO.\nj = NEW JsonObject().\nMESSAGE STRING(j).\n",
        ),
        (
            "a qualified name",
            "DEFINE VARIABLE j AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\nj = NEW Progress.Json.ObjectModel.JsonObject().\nMESSAGE STRING(j).\n",
        ),
        (
            "a class of the unnamed package",
            "DEFINE VARIABLE p AS Plain NO-UNDO.\np = NEW Plain().\nMESSAGE STRING(p).\n",
        ),
        (
            "a class of the workspace with its USING",
            "USING app.util.Helper.\nDEFINE VARIABLE h AS Helper NO-UNDO.\nh = NEW Helper().\nMESSAGE STRING(h).\n",
        ),
        (
            "a class of Progress.Lang, which every file imports",
            "DEFINE VARIABLE o AS Object NO-UNDO.\nDEFINE VARIABLE e AS Error NO-UNDO.\nMESSAGE STRING(o) STRING(e).\n",
        ),
        (
            "a USING FROM ASSEMBLY, which can hold any class",
            "USING Vendor.Tools.* FROM ASSEMBLY.\nDEFINE VARIABLE n AS Nope NO-UNDO.\nMESSAGE STRING(n).\n",
        ),
        (
            "a class of a USING ... FROM ASSEMBLY, and another name beside it",
            "USING Vendor.Tools.Foo FROM ASSEMBLY.\nDEFINE VARIABLE n AS Foo NO-UNDO.\nDEFINE VARIABLE m AS Bar NO-UNDO.\nMESSAGE STRING(n) m.\n",
        ),
        (
            "a class name that the preprocessor writes",
            "&SCOPED-DEFINE T Nope\nDEFINE VARIABLE n AS {&T} NO-UNDO.\nMESSAGE STRING(n).\n",
        ),
        (
            "a primitive type",
            "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nDEFINE VARIABLE i AS INT NO-UNDO.\nMESSAGE c i.\n",
        ),
    ];
    for (name, text) in cases {
        let project = project();
        project.write("src/Plain.cls", "CLASS Plain:\nEND CLASS.\n");
        project.write("src/main.p", text);
        let report = project.report(&["src/main.p"]);
        assert!(rows(&report, "LINT0001").is_empty(), "{name}: {report}");
    }
}

// The compiler does not look in the package of the file, so a class of that
// package needs a `USING` like any other.
#[test]
fn a_class_of_the_package_of_the_file_still_needs_its_using() {
    let project = project();
    project.write("src/app/x/Third.cls", "CLASS app.x.Third:\nEND CLASS.\n");
    let class = "CLASS app.x.A1:\n    DEFINE PRIVATE VARIABLE t AS Third NO-UNDO.\nEND CLASS.\n";
    project.write("src/app/x/A1.cls", class);
    let report = project.report(&["src/app/x/A1.cls"]);
    let found = rows_for(&report, "Third");
    assert_eq!(found.len(), 1, "{report}");
    assert_eq!(
        project::fix_titles(found[0]),
        [("Add `USING app.x.Third.`", true)]
    );
}

fn silent_with(project: &Project, name: &str) {
    project.write(
        "src/operand.p",
        "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no = CAST(o, Nope).\nMESSAGE STRING(o).\n",
    );
    let operand = project.report(&["src/operand.p"]);
    assert!(rows(&operand, "LINT0001").is_empty(), "{name}: {operand}");
    project.write("src/main.p", J1);
    project.write("src/control.p", "MESSAGE STRING(TODAY).\n");
    let report = project.report(&["src/main.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{name}: {report}");
    project.run(&["--fix", "--no-format", "src/main.p"]);
    assert_eq!(project.read("src/main.p"), J1, "{name}");
}

// A class that oxabl cannot see makes the answer unsure: stay silent.
#[test]
fn a_workspace_that_may_hold_unseen_classes_gets_no_finding() {
    let with_workers =
        |args: &str| format!("{CONF_USING}\n[build.workers]\ncommand = [\"prowin\", {args}]\n");
    let cases: Vec<(&str, String)> = vec![
        ("assemblies in the worker command", with_workers("\"-assemblies\", \"asm\"")),
        (
            "a parameter file in the worker command",
            with_workers("\"-pf\", \"env.pf\""),
        ),
        (
            "a parameter file in the run parameters",
            format!("{CONF_USING}\n[run]\nparameters = [\"-pf\", \"env.pf\"]\n"),
        ),
        (
            "assemblies in the run parameters",
            format!("{CONF_USING}\n[run]\nparameters = [\"-assemblies\", \"asm\"]\n"),
        ),
        (
            "a library entry on the include path",
            "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"src\", \"$LIB:vendor\"]\n"
                .to_string(),
        ),
    ];
    for (name, config) in cases {
        let project = Project::new(&config);
        silent_with(&project, name);
    }
    let project = Project::new(CONF_USING);
    project.write("assemblies.xml", "<assemblies/>\n");
    silent_with(&project, "an assemblies.xml file");
    // The compiler loads a class from r-code alone: r-code with no source
    // beside it can be a class that no class file declares.
    let config = "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"src\", \"rcode\"]\n";
    for (name, file) in [
        (
            "r-code in a package folder of an include path",
            "src/lib/Foo.r",
        ),
        ("r-code in a folder with no source", "rcode/acme/Bar.r"),
    ] {
        let project = Project::new(config);
        project.write(file, "r-code bytes\n");
        silent_with(&project, name);
    }
}

// `$DLC` holds OpenEdge's shipped r-code, such as `tty/_admin.r`: the class
// listing skips those directories, so they hide no finding and no fix.
const DLC_MAIN: &str = "DEFINE VARIABLE j AS JsonObject NO-UNDO.\n\
DEFINE VARIABLE h AS pkg.Helper NO-UNDO.\n\
h = NEW Helper().\n\
MESSAGE STRING(j) STRING(h).\n";

fn project_with_dlc_r_code() -> Project {
    let project = Project::new(CONF_USING);
    let dlc = project.root().join("dlc");
    project.write(
        "oxabl.toml",
        format!(
            "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\n\
             include_paths = [\"src\", \"$DLC/tty\", \"$DLC\"]\ndlc = \"{}\"\n",
            dlc.display()
        ),
    );
    project.write("dlc/tty/_admin.r", "r-code bytes\n");
    project.write("src/pkg/Helper.cls", "CLASS pkg.Helper:\nEND CLASS.\n");
    project
}

#[test]
fn dlc_include_paths_do_not_hide_class_findings_or_their_fixes() {
    let project = project_with_dlc_r_code();
    project.write("src/main.p", DLC_MAIN);
    let report = project.report(&["src/main.p"]);
    let json_rows = rows_for(&report, "JsonObject");
    assert_eq!(lines_of(&json_rows), [1], "{report}");
    let helper_rows = rows_for(&report, "Helper");
    assert_eq!(lines_of(&helper_rows), [3], "{report}");
    let json_title = format!("Add `USING {JSON}.`");
    assert_eq!(
        project::fix_titles(json_rows[0]),
        [(json_title.as_str(), true)],
        "{}",
        json_rows[0]
    );
    assert_eq!(
        project::fix_titles(helper_rows[0]),
        [("Add `USING pkg.Helper.`", true)],
        "{}",
        helper_rows[0]
    );
}

#[test]
fn an_orphan_r_file_in_a_workspace_include_path_still_hides_the_class_findings() {
    let project = project_with_dlc_r_code();
    project.write("src/orphan.r", "r-code bytes\n");
    project.write("src/main.p", DLC_MAIN);
    let report = project.report(&["src/main.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{report}");
}

#[test]
fn the_language_server_lists_classes_past_dlc_r_code() {
    let project = project_with_dlc_r_code();
    project.write("src/main.p", DLC_MAIN);
    let mut session = lsp_session(&project);
    let path = project.root().join("src/main.p");
    let uri = file_uri(&path);
    session.open(&path, DLC_MAIN);
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == json!(uri)
            && m["params"]["diagnostics"]
                .as_array()
                .is_some_and(|found| found.iter().filter(|d| d["code"] == "LINT0001").count() == 2)
    });
    let ours: Vec<&Value> = published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == "LINT0001")
        .collect();
    assert_eq!(ours.len(), 2, "{published}");
    let json_actions = using_actions_at(&mut session, &uri, (0, 25));
    assert_eq!(json_actions.len(), 1, "{json_actions:?}");
    assert_eq!(json_actions[0]["title"], format!("Add `USING {JSON}.`"));
    let helper_actions = using_actions_at(&mut session, &uri, (2, 10));
    assert_eq!(helper_actions.len(), 1, "{helper_actions:?}");
    assert_eq!(helper_actions[0]["title"], "Add `USING pkg.Helper.`");
}

// A `-pf` file is read: a clean one leaves the finding, one that names
// `-assemblies` hides it, and one that is missing fails closed.
#[test]
fn a_parameter_file_is_read_before_it_hides_the_finding() {
    let config =
        format!("{CONF_USING}\n[build.workers]\ncommand = [\"prowin\", \"-pf\", \"connect.pf\"]\n");
    let project = Project::new(&config);
    project.write("connect.pf", "-db mydb -S 50000\n");
    project.write("src/main.p", J1);
    let report = project.report(&["src/main.p"]);
    let found = rows_for(&report, "JsonObject");
    assert_eq!(lines_of(&found), [1, 2], "{report}");
    let title = format!("Add `USING {JSON}.`");
    for row in &found {
        assert_eq!(project::fix_titles(row), [(title.as_str(), true)], "{row}");
    }

    project.write("connect.pf", "-db mydb -S 50000\n-assemblies asm\n");
    let report = project.report(&["src/main.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{report}");

    let missing = Project::new(&config);
    missing.write("src/main.p", J1);
    let report = missing.report(&["src/main.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{report}");
}

// R-code that its own source sits beside is the compile of that source.
#[test]
fn r_code_with_its_source_beside_it_does_not_hide_the_finding() {
    let project = project();
    project.write("src/util.p", "MESSAGE STRING(TODAY).\n");
    project.write("src/util.r", "r-code bytes\n");
    project.write("src/main.p", J1);
    assert_eq!(
        rows_for(&project.report(&["src/main.p"]), "JsonObject").len(),
        2
    );
}

// A package that `[build.external_packages]` names is supplied by a library.
#[test]
fn a_wildcard_over_an_external_package_gets_no_finding() {
    let text = "USING Vendor.Tools.*.\nDEFINE VARIABLE n AS Nope NO-UNDO.\nMESSAGE STRING(n).\n";
    let plain = Project::new(CONF_USING);
    plain.write("src/main.p", text);
    assert_eq!(rows_for(&plain.report(&["src/main.p"]), "Nope").len(), 1);
    let config = format!("{CONF_USING}\n[build.external_packages]\n\"Vendor.\" = [\"libs\"]\n");
    let external = Project::new(&config);
    external.write("src/main.p", text);
    let report = external.report(&["src/main.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{report}");
}

// `[workspace.libraries]` describes a `$LIB:` library: its packages are
// external, and a bare name that needs no package of the library is still
// decided by the class listing.
#[test]
fn a_declared_library_counts_as_listed_and_its_packages_as_external() {
    let project = Project::new(LIBRARIES);
    project.write("src/pkg/Helper.cls", "CLASS pkg.Helper:\nEND CLASS.\n");
    project.write("src/main.p", LIB_MAIN);
    let report = project.report(&["src/main.p"]);
    let json_rows = rows_for(&report, "JsonObject");
    assert_eq!(lines_of(&json_rows), [1, 2], "{report}");
    for row in &json_rows {
        assert_eq!(
            project::fix_titles(row),
            [("Add `USING Progress.Json.ObjectModel.JsonObject.`", true)],
            "{row}"
        );
    }
    let helper = rows_for(&report, "Helper");
    assert_eq!(lines_of(&helper), [3, 4], "{report}");
    for row in &helper {
        assert_eq!(
            project::fix_titles(row),
            [("Add `USING pkg.Helper.`", true)],
            "{row}"
        );
    }
    project.write("src/external.p", LIB_EXTERNAL);
    let report = project.report(&["src/external.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{report}");
}

#[test]
fn the_language_server_offers_the_using_with_a_declared_library() {
    let project = Project::new(LIBRARIES);
    project.write("src/pkg/Helper.cls", "CLASS pkg.Helper:\nEND CLASS.\n");
    let text = LIB_MAIN.to_string();
    project.write("src/main.p", &text);
    project.write("src/external.p", LIB_EXTERNAL);
    let mut session = lsp_session(&project);
    let path = project.root().join("src/main.p");
    let uri = file_uri(&path);
    session.open(&path, &text);
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == json!(uri)
            && m["params"]["version"] == json!(1)
    });
    let ours: Vec<&Value> = published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == "LINT0001")
        .collect();
    assert_eq!(ours.len(), 4, "{published}");
    let mut lines: Vec<u64> = ours
        .iter()
        .map(|d| d["range"]["start"]["line"].as_u64().unwrap() + 1)
        .collect();
    lines.sort_unstable();
    assert_eq!(lines, [1, 2, 3, 4], "{published}");
    let json_actions = using_actions_at(&mut session, &uri, (0, 25));
    assert_eq!(json_actions.len(), 1, "{json_actions:?}");
    assert_eq!(
        json_actions[0]["title"],
        "Add `USING Progress.Json.ObjectModel.JsonObject.`"
    );
    let helper_actions = using_actions_at(&mut session, &uri, (2, 25));
    assert_eq!(helper_actions.len(), 1, "{helper_actions:?}");
    assert_eq!(helper_actions[0]["title"], "Add `USING pkg.Helper.`");
    let external_path = project.root().join("src/external.p");
    let external_uri = file_uri(&external_path);
    session.open(&external_path, LIB_EXTERNAL);
    let external = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == json!(external_uri)
            && m["params"]["version"] == json!(1)
    });
    assert!(
        !external["params"]["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .any(|d| d["code"] == "LINT0001"),
        "{external}"
    );
}

// A library that is not described, or that says an empty package, can hold a
// class anywhere: every class-miss finding stays silent.
#[test]
fn an_undeclared_library_or_a_blank_package_silences_the_finding() {
    let cases = [
        (
            "an undeclared library",
            LIBRARIES.replace(
                "include_paths = [\"src\", \"$LIB:vendor\", \"$LIB:procs\"]",
                "include_paths = [\"src\", \"$LIB:vendor\", \"$LIB:procs\", \"$LIB:other\"]",
            ),
        ),
        (
            "a blank package",
            LIBRARIES.replace(
                "vendor = { packages = [\"vendor\"] }",
                "vendor = { packages = [\"\"] }",
            ),
        ),
    ];
    for (name, config) in cases {
        let project = Project::new(&config);
        project.write("src/pkg/Helper.cls", "CLASS pkg.Helper:\nEND CLASS.\n");
        project.write("src/main.p", LIB_MAIN);
        let report = project.report(&["src/main.p"]);
        assert!(rows(&report, "LINT0001").is_empty(), "{name}: {report}");
    }
}

// The listing met its limit: a class could be anywhere in the part that was
// not read.
#[test]
fn an_incomplete_class_listing_gets_no_finding() {
    let dir = "OXABL-TEST-BOUND:daemon.class-listing-files@1";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new(&config);
    for name in ["A", "B", "C"] {
        project.write(
            &format!("{dir}/{name}.cls"),
            format!("CLASS {name}:\nEND CLASS.\n"),
        );
    }
    project.write("main.p", J1);
    let report = project.report(&["main.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{report}");
    project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), J1);
    // The same workspace with a listing that is whole reports.
    let whole = Project::new(CONF_USING);
    for name in ["A", "B", "C"] {
        whole.write(
            &format!("src/{name}.cls"),
            format!("CLASS {name}:\nEND CLASS.\n"),
        );
    }
    whole.write("main.p", J1);
    assert_eq!(rows_for(&whole.report(&["main.p"]), "JsonObject").len(), 2);
}

#[test]
fn the_language_server_shows_the_finding_and_offers_the_built_in_using() {
    let project = project();
    project.write("src/main.p", J1);
    let mut session = lsp_session(&project);
    let path = project.root().join("src/main.p");
    let uri = file_uri(&path);
    session.open(&path, J1);
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == json!(uri)
    });
    let ours: Vec<&Value> = published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == "LINT0001")
        .collect();
    assert_eq!(ours.len(), 2, "{published}");
    let actions = using_actions_at(&mut session, &uri, (0, 25));
    assert_eq!(actions.len(), 1, "{actions:?}");
    assert_eq!(actions[0]["title"], format!("Add `USING {JSON}.`"));
    let edit = &actions[0]["edit"]["documentChanges"][0]["edits"][0];
    assert_eq!(edit["newText"], format!("USING {JSON}.\n"));
}

#[test]
fn the_language_server_shows_no_finding_for_an_incomplete_listing() {
    let dir = "OXABL-TEST-BOUND:daemon.class-listing-files@1";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new(&config);
    for name in ["A", "B", "C"] {
        project.write(
            &format!("{dir}/{name}.cls"),
            format!("CLASS {name}:\nEND CLASS.\n"),
        );
    }
    project.write("main.p", J1);
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, J1);
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == json!(uri)
    });
    let found = published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .any(|d| d["code"] == "LINT0001");
    assert!(!found, "{published}");
    assert!(using_actions_at(&mut session, &uri, (0, 25)).is_empty());
}

// A class name that a `{&name}` argument writes in an include is the caller's
// text, not the include's.
#[test]
fn a_class_name_from_an_include_argument_gets_no_finding() {
    let project = project();
    project.write(
        "src/decl.i",
        "DEFINE VARIABLE n AS {&T} NO-UNDO.\nMESSAGE STRING(n).\n",
    );
    project.write("src/main.p", "{decl.i &T=Nope}\n");
    let report = project.report(&["src/main.p"]);
    assert!(rows(&report, "LINT0001").is_empty(), "{report}");
}

// A workspace that starts to name assemblies is read again: the finding goes
// when `assemblies.xml` appears.
#[test]
fn the_language_server_reads_an_assemblies_file_that_appears() {
    let project = project();
    project.write("src/main.p", J1);
    let mut session = lsp_session(&project);
    let path = project.root().join("src/main.p");
    let uri = file_uri(&path);
    session.open(&path, J1);
    let has_finding = |m: &Value| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == json!(uri)
            && m["params"]["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .any(|d| d["code"] == "LINT0001")
    };
    session.wait_for(|m| has_finding(m));
    let assemblies = project.root().join("assemblies.xml");
    project.write("assemblies.xml", "<assemblies/>\n");
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&assemblies), "type": 1}]}
    }));
    session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == json!(uri)
            && !has_finding(m)
    });
}

// A parameter file is watched like `oxabl.toml`: a change that starts to name
// assemblies removes the finding.
#[test]
fn the_language_server_reads_a_parameter_file_that_changes() {
    let config =
        format!("{CONF_USING}\n[build.workers]\ncommand = [\"prowin\", \"-pf\", \"connect.pf\"]\n");
    let project = Project::new(&config);
    project.write("connect.pf", "-db mydb -S 50000\n");
    project.write("src/main.p", J1);
    let mut session = lsp_session(&project);
    let path = project.root().join("src/main.p");
    let uri = file_uri(&path);
    session.open(&path, J1);
    session.wait_for(|m| published_finding(m, &uri));

    let parameter_file = project.root().join("connect.pf");
    project.write("connect.pf", "-db mydb -S 50000\n-assemblies asm\n");
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&parameter_file), "type": 2}]}
    }));
    session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == json!(uri)
            && !published_finding(m, &uri)
    });
}

/// A project whose only include path entry is a directory with one class and a
/// walk that waits 2.5 s before it reads the directory, and a `main.p` with a
/// class type that no class declares.
fn project_with_a_slow_listing() -> Project {
    let dir = "OXABL-TEST-HOLD:daemon.class-listing-walk@2500";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new(&config);
    project.write(&format!("{dir}/A.cls"), "CLASS A:\nEND CLASS.\n");
    project.write("main.p", NOPE);
    project
}

const NOPE: &str = "DEFINE VARIABLE n AS Nope NO-UNDO.\nMESSAGE STRING(n).\n";

/// The start of the name of a project root with which a request that waits for
/// a class listing waits for longer than the test waits for an answer.
const LONG_USING_WAIT: &str = "OXABL-TEST-LIMIT=lsp.using-wait@600000-";

fn published_finding(m: &Value, uri: &str) -> bool {
    m["method"] == "textDocument/publishDiagnostics"
        && m["params"]["uri"] == json!(uri)
        && m["params"]["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .any(|d| d["code"] == "LINT0001")
}

/// Wait until the daemon logged `line`.
fn wait_for_log(session: &Session, line: &str) {
    let end = std::time::Instant::now() + std::time::Duration::from_secs(60);
    while !session.stderr().contains(line) {
        assert!(
            std::time::Instant::now() < end,
            "the daemon never logged `{line}`:\n{}",
            session.stderr()
        );
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
}

// An analysis that waits for the class listing holds no database snapshot: a
// write waits for every snapshot, so an edit would wait for the walk.
#[test]
fn an_edit_does_not_wait_for_a_class_listing_walk() {
    // The walk is held for longer than the test waits for an answer, and the
    // analysis waits for it as long.
    let dir = "OXABL-TEST-HOLD:daemon.class-listing-walk@600000";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new_under(LONG_USING_WAIT, &config);
    project.write(&format!("{dir}/A.cls"), "CLASS A:\nEND CLASS.\n");
    project.write("main.p", NOPE);
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, NOPE);
    // The walk of the listing holds, and the analysis that started it waits for
    // it: the walk starts only after the gate dropped the snapshot.
    wait_for_log(&session, "oxabl-test: class listing walk held");
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": uri, "version": 2},
            "contentChanges": [{
                "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
                "text": "\n"
            }]
        }
    }));
    let answer = session.request(
        "textDocument/foldingRange",
        json!({"textDocument": {"uri": uri}}),
    );
    assert!(answer.get("result").is_some(), "{answer}");
}

// The findings that the gate dropped for a listing that was not ready come
// back when it is: the buffer is analysed again.
#[test]
fn a_finding_that_waited_for_the_class_listing_is_shown_when_it_is_ready() {
    let project = project_with_a_slow_listing();
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, NOPE);
    session.wait_for(|m| published_finding(m, &uri));
}

fn published_without_finding(m: &Value, uri: &str) -> bool {
    m["method"] == "textDocument/publishDiagnostics"
        && m["params"]["uri"] == json!(uri)
        && !published_finding(m, uri)
}

const MAIN_WITH_A_CLASS: &str = "DEFINE VARIABLE a AS A NO-UNDO.\nDEFINE VARIABLE n AS Nope NO-UNDO.\nMESSAGE STRING(n) STRING(a).\n";

// A class file that is saved makes its listing stale and starts a walk. The
// finding goes while the walk runs, and comes back when it ends, with nothing
// else from the person: the server analyses the buffer again.
#[test]
fn a_finding_comes_back_when_a_changed_class_file_is_listed_again() {
    let dir = "OXABL-TEST-HOLD:daemon.class-listing-walk@2500";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new(&config);
    project.write(&format!("{dir}/A.cls"), "CLASS A:\nEND CLASS.\n");
    project.write("main.p", MAIN_WITH_A_CLASS);
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, MAIN_WITH_A_CLASS);
    session.wait_for(|m| published_finding(m, &uri));
    let class = project.root().join(dir).join("A.cls");
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&class), "type": 2}]}
    }));
    // The listing is stale and its walk is held: the finding is dropped for now.
    session.wait_for(|m| published_without_finding(m, &uri));
    // The walk ends and the finding returns.
    session.wait_for(|m| published_finding(m, &uri));
}

// The first walk of a large tree can take longer than any fixed number of
// tries: the finding is shown whenever the walk ends.
#[test]
fn a_finding_comes_back_after_a_walk_of_any_length() {
    let dir = "OXABL-TEST-HOLD:daemon.class-listing-walk@10000";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new(&config);
    project.write(&format!("{dir}/A.cls"), "CLASS A:\nEND CLASS.\n");
    project.write("main.p", NOPE);
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, NOPE);
    session.wait_for(|m| published_without_finding(m, &uri));
    session.wait_for(|m| published_finding(m, &uri));
}

/// The number of threads of the daemon of `session`.
#[cfg(target_os = "linux")]
fn daemon_threads(session: &Session) -> usize {
    let pid = session.daemon_pid().expect("the daemon registered");
    std::fs::read_dir(format!("/proc/{pid}/task"))
        .expect("the daemon runs")
        .count()
}

// An analysis that waits for a class listing keeps no thread: the server keeps
// one wait for each document and one notifier thread. A held walk and many
// edits must not make the daemon's thread count grow.
#[cfg(target_os = "linux")]
#[test]
fn many_edits_under_a_held_walk_park_no_threads() {
    let dir = "OXABL-TEST-HOLD:daemon.class-listing-walk@90000";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new(&config);
    project.write(&format!("{dir}/A.cls"), "CLASS A:\nEND CLASS.\n");
    project.write("main.p", NOPE);
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, NOPE);
    wait_for_log(&session, "oxabl-test: class listing walk held");
    // The first analysis ended without its finding and waits for the walk.
    session.wait_for(|m| published_without_finding(m, &uri));
    let before = daemon_threads(&session);
    const EDITS: u64 = 30;
    for version in 2..2 + EDITS {
        session.send(json!({
            "jsonrpc": "2.0", "method": "textDocument/didChange",
            "params": {
                "textDocument": {"uri": uri, "version": version},
                "contentChanges": [{"text": format!("{NOPE}/* {version} */\n")}]
            }
        }));
        std::thread::sleep(std::time::Duration::from_millis(300));
    }
    session.wait_for(|m| {
        published_without_finding(m, &uri) && m["params"]["version"] == json!(1 + EDITS)
    });
    let after = daemon_threads(&session);
    assert!(
        after <= before + 4,
        "{before} threads before the edits and {after} after {EDITS} edits"
    );
}

// A write that waits for the snapshot of an analysis cancels its read of the
// include path entries. The analysis must then run again: before, its result was
// published with no finding that needs the listing, and nothing scheduled it.
#[test]
fn a_write_that_cancels_the_read_of_the_entries_makes_the_buffer_analysed_again() {
    let project = project();
    let held = format!("/* OXABL-TEST-HOLD:lsp.listing-gate@1500 */\n{S1}");
    project.write("src/main.p", &held);
    project.write("src/other.p", "MESSAGE 1.\n");
    let mut session = lsp_session(&project);
    let path = project.root().join("src/main.p");
    let uri = file_uri(&path);
    session.open(&path, &held);
    // The gate holds its snapshot. A write now waits for it, and cancels the read.
    wait_for_log(&session, "oxabl-test: class listing gate held");
    session.open(&project.root().join("src/other.p"), "MESSAGE 1.\n");
    session.wait_for(|m| published_finding(m, &uri));
}

// A code action never waits for a stale listing: a class file that changed
// gives "no fix now", while the walk that replaces the list is held.
#[test]
fn a_code_action_does_not_wait_for_a_stale_class_listing() {
    // The walk that replaces the list is held for longer than the test waits
    // for an answer, and each part of an action that waits for it, waits as
    // long.
    let dir = "OXABL-TEST-HOLD:daemon.class-listing-rewalk@600000";
    let config = format!(
        "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    let project = Project::new_under(LONG_USING_WAIT, &config);
    project.write(&format!("{dir}/app/util/Helper.cls"), HELPER);
    project.write("main.p", S1);
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, S1);
    session.wait_for(|m| published_finding(m, &uri));
    assert_eq!(using_actions(&mut session, &uri, 1).len(), 1);
    let class = project.root().join(dir).join("app/util/Helper.cls");
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&class), "type": 2}]}
    }));
    let actions = using_actions(&mut session, &uri, 1);
    assert!(actions.is_empty(), "{actions:?}");
}

// R-code that appears in an include path directory can be a class that the
// compiler loads: the listing is no longer whole, and the finding goes. The
// server asks for no r-code events, but a client that reports every file sends
// them.
#[test]
fn r_code_that_appears_in_an_include_path_drops_the_finding() {
    let config = "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"src\", \"rcode\"]\n";
    let project = Project::new(config);
    project.write("src/A.cls", "CLASS A:\nEND CLASS.\n");
    project.write("rcode/keep.txt", "x\n");
    let text = "DEFINE VARIABLE b AS acme.Bar NO-UNDO.\nMESSAGE STRING(b).\n";
    project.write("main.p", text);
    let mut session = lsp_session(&project);
    let path = project.root().join("main.p");
    let uri = file_uri(&path);
    session.open(&path, text);
    session.wait_for(|m| published_finding(m, &uri));
    project.write("rcode/acme/Bar.r", "r-code bytes\n");
    let rcode = project.root().join("rcode/acme/Bar.r");
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&rcode), "type": 1}]}
    }));
    session.wait_for(|m| published_without_finding(m, &uri));
}

/// The text of the first pass of `oxabl check --watch` over the project: what
/// the process printed up to its `watching` line.
fn first_watch_pass(project: &Project) -> String {
    use std::io::{BufRead, BufReader};
    let mut child = std::process::Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--watch", "--no-format"])
        .arg(project.root())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::null())
        .spawn()
        .unwrap();
    let stdout = child.stdout.take().unwrap();
    let (sender, lines) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines().map_while(Result::ok) {
            if sender.send(line).is_err() {
                break;
            }
        }
    });
    let mut seen = String::new();
    let end = std::time::Instant::now() + std::time::Duration::from_secs(60);
    loop {
        let left = end.saturating_duration_since(std::time::Instant::now());
        let line = lines.recv_timeout(left);
        let done = line.as_ref().map_or(true, |line| line.contains("watching"));
        if let Ok(line) = line {
            seen.push_str(&line);
            seen.push('\n');
        }
        if done {
            break;
        }
    }
    child.kill().unwrap();
    child.wait().unwrap();
    assert!(seen.contains("watching"), "no first pass:\n{seen}");
    seen
}

// `check --watch` and `analyze` answer as `check` does: a listing that may miss
// a class gives no finding, and a whole one gives it.
#[test]
fn watch_and_analyze_report_an_unknown_class_type_only_for_a_whole_listing() {
    let config = "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"src\", \"rcode\"]\n";
    let text = "DEFINE VARIABLE b AS acme.Bar NO-UNDO.\nMESSAGE STRING(b).\n";
    let whole = Project::new(config);
    whole.write("src/main.p", text);
    let unsure = Project::new(config);
    unsure.write("src/main.p", text);
    unsure.write("rcode/acme/Bar.r", "r-code bytes\n");
    let check = |project: &Project| rows(&project.report(&["src/main.p"]), "LINT0001").len();
    assert_eq!((check(&whole), check(&unsure)), (1, 0));

    assert!(
        first_watch_pass(&whole).contains("LINT0001"),
        "a whole listing reports in watch mode"
    );
    let watched = first_watch_pass(&unsure);
    assert!(!watched.contains("LINT0001"), "{watched}");

    let analyze = |project: &Project| {
        let output = std::process::Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(project.root())
            .args(["analyze", "src/main.p"])
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(0));
        String::from_utf8_lossy(&output.stdout).into_owned()
    };
    assert!(analyze(&whole).contains("LINT0001"));
    let dumped = analyze(&unsure);
    assert!(!dumped.contains("LINT0001"), "{dumped}");
}
