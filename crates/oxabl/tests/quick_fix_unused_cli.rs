//! The removal of an unused variable (LINT0002), through `oxabl check --json`,
//! `oxabl check --fix` and `oxabl lsp`. Synthetic ABL only.

#![cfg(unix)]

#[path = "common/quick_fix_project.rs"]
mod project;
#[path = "lsp/session.rs"]
mod session;

use project::{CONF_DEFAULT, Project, apply_fix, fix_and_recheck, rows};
use serde_json::{Value, json};
use session::{Session, file_uri};

const CONF_TX: &str =
    "[workspace]\nname = \"fixes\"\n\n[workspace.lint]\nenable = [\"strict.transactions\"]\n";
const U1: &str = "DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.\nDEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\nDISPLAY iUsed.\n";

fn has_fix(row: &Value) -> bool {
    row.get("fixes")
        .is_some_and(|f| !f.as_array().unwrap().is_empty())
}

// U1
#[test]
fn u1_the_line_is_removed() {
    let project = Project::new(CONF_DEFAULT);
    project.write("main.p", U1);
    let report = project.report(&["main.p"]);
    let unused = rows(&report, "LINT0002");
    assert_eq!(unused.len(), 1, "{report}");
    assert_eq!(unused[0]["span"], json!({"start": 58, "end": 65}));
    assert_eq!(
        unused[0]["fixes"],
        json!([{
            "title": "Remove unused variable `iUnused`",
            "preferred": true,
            "edits": [{
                "path": "main.p",
                "span": {"start": 42, "end": 86},
                "start": {"byte": 42, "line": 2, "column": 1},
                "end": {"byte": 86, "line": 3, "column": 1},
                "new_text": ""
            }]
        }])
    );
    let run = fix_and_recheck(&project, "LINT0002");
    assert_eq!(
        project.read("main.p"),
        "DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.\nDISPLAY iUsed.\n"
    );
    assert!(
        run.stderr.lines().any(|l| l == "fixed main.p: 1 fix"),
        "{}",
        run.stderr
    );
    assert_eq!(run.exit, Some(0));
}

// U2
#[test]
fn u2_a_comment_line_stays_and_the_last_line_goes() {
    let project = Project::new(CONF_DEFAULT);
    project.write(
        "main.p",
        "/* scratch */\nDEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\nMESSAGE \"hi\".\nDEFINE VARIABLE iLast AS INTEGER NO-UNDO.",
    );
    let run = fix_and_recheck(&project, "LINT0002");
    assert_eq!(project.read("main.p"), "/* scratch */\nMESSAGE \"hi\".\n");
    assert!(
        run.stderr.lines().any(|l| l == "fixed main.p: 2 fixes"),
        "{}",
        run.stderr
    );
}

// U3
#[test]
fn u3_an_indented_statement_in_a_block() {
    let project = Project::new(CONF_DEFAULT);
    project.write(
        "main.p",
        "DO:\n    DEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\n    MESSAGE \"hi\".\nEND.\n",
    );
    fix_and_recheck(&project, "LINT0002");
    assert_eq!(project.read("main.p"), "DO:\n    MESSAGE \"hi\".\nEND.\n");
}

// U4
#[test]
fn u4_only_a_var_statement_with_one_name() {
    let project = Project::new(CONF_DEFAULT);
    project.write(
        "main.p",
        "VAR INTEGER iOne.\nVAR INTEGER iA, iB.\nMESSAGE \"hi\".\n",
    );
    let report = project.report(&["main.p"]);
    let unused = rows(&report, "LINT0002");
    assert!(
        unused
            .iter()
            .any(|r| r["message"].as_str().unwrap().contains("`iOne`") && has_fix(r)),
        "{report}"
    );
    for row in &unused {
        let message = row["message"].as_str().unwrap();
        if message.contains("`iA`") || message.contains("`iB`") {
            assert!(!has_fix(row), "{row}");
        }
    }
    project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(
        project.read("main.p"),
        "VAR INTEGER iA, iB.\nMESSAGE \"hi\".\n"
    );
}

// A `VAR` initial value can be a call.
#[test]
fn u4b_a_var_with_an_initial_value_is_kept() {
    let text = "FUNCTION Note RETURNS INTEGER ():\n    MESSAGE \"called\".\n    RETURN 1.\nEND FUNCTION.\nVAR INTEGER iOne = Note().\nMESSAGE \"hi\".\n";
    let project = Project::new(CONF_DEFAULT);
    project.write("main.p", text);
    let report = project.report(&["main.p"]);
    let unused = rows(&report, "LINT0002");
    assert_eq!(unused.len(), 1, "{report}");
    for row in unused {
        assert!(!has_fix(row), "{row}");
    }
    project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), text);
}

// U5
#[test]
fn u5_cases_with_no_fix_stay_unchanged() {
    let cases: &[(&str, &[(&str, &str)])] = &[
        (
            "U5a comment after",
            &[(
                "main.p",
                "DEFINE VARIABLE iTmp AS INTEGER NO-UNDO. /* keep */\nMESSAGE \"hi\".\n",
            )],
        ),
        (
            "U5b two statements on a line",
            &[(
                "main.p",
                "DEFINE VARIABLE iTmp AS INTEGER NO-UNDO. MESSAGE \"hi\".\n",
            )],
        ),
        (
            "U5c a parameter",
            &[(
                "main.p",
                "DEFINE INPUT PARAMETER pIn AS INTEGER NO-UNDO.\nMESSAGE \"hi\".\n",
            )],
        ),
        (
            "U5d read in a branch that is not taken",
            &[(
                "main.p",
                "DEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\n&IF DEFINED(DEBUG) &THEN\nDISPLAY iTmp.\n&ENDIF\nMESSAGE \"hi\".\n",
            )],
        ),
        (
            "U5e declared in a branch",
            &[(
                "main.p",
                "&IF 1 = 1 &THEN\nDEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\n&ENDIF\nMESSAGE \"hi\".\n",
            )],
        ),
        (
            "U5f an include that is not found",
            &[(
                "main.p",
                "{missing.i}\nDEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\nMESSAGE \"hi\".\n",
            )],
        ),
        (
            "U5g declared in an include",
            &[
                ("defs.i", "DEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\n"),
                ("main.p", "{defs.i}\nMESSAGE \"hi\".\n"),
            ],
        ),
        (
            "U5h a public member",
            &[(
                "src/app/Thing.cls",
                "CLASS app.Thing:\n    DEFINE PUBLIC VARIABLE Count AS INTEGER NO-UNDO.\nEND CLASS.\n",
            )],
        ),
        (
            "U5i a protected member",
            &[(
                "src/app/Thing.cls",
                "CLASS app.Thing:\n    DEFINE PROTECTED VARIABLE Count AS INTEGER NO-UNDO.\nEND CLASS.\n",
            )],
        ),
        (
            "U5j shared",
            &[(
                "main.p",
                "DEFINE NEW SHARED VARIABLE gTmp AS INTEGER NO-UNDO.\nMESSAGE \"hi\".\n",
            )],
        ),
    ];
    for (name, files) in cases {
        let project = Project::new(&format!(
            "{CONF_DEFAULT}\n[workspace.sources]\ninclude_paths = [\".\", \"src\"]\n"
        ));
        for (path, text) in *files {
            project.write(path, text);
        }
        // A live control: the same run fixes this file, so a case that stays
        // unchanged was refused and not missed.
        project.write("control.p", U1);
        for args in [&["."][..], &["--include-findings", "."][..]] {
            let report = project.report(args);
            for row in report["diagnostics"].as_array().unwrap().iter().chain(
                report["include_diagnostics"]
                    .as_array()
                    .into_iter()
                    .flatten(),
            ) {
                if row["path"] != "./control.p" && row["path"] != "control.p" {
                    assert!(!has_fix(row), "{name}: {row}");
                }
            }
        }
        let run = project.run(&["--fix", "--no-format", "."]);
        for (path, text) in *files {
            assert_eq!(project.read(path), *text, "{name}: {path}\n{}", run.stderr);
        }
        assert_eq!(
            project.read("control.p"),
            "DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.\nDISPLAY iUsed.\n",
            "{name}: {}",
            run.stderr
        );
        assert!(
            run.stderr.lines().all(|l| !l.starts_with("fixed ")
                || l.starts_with("fixed ./control.p")
                || l.starts_with("fixed control.p")),
            "{name}: {}",
            run.stderr
        );
    }
}

// U6
#[test]
fn u6_a_private_member_is_removed() {
    let project = Project::new(&format!(
        "{CONF_DEFAULT}\n[workspace.sources]\ninclude_paths = [\"src\"]\n"
    ));
    project.write(
        "src/app/Thing.cls",
        "CLASS app.Thing:\n    DEFINE PRIVATE VARIABLE iTmp AS INTEGER NO-UNDO.\n    METHOD PUBLIC VOID Go():\n    END METHOD.\nEND CLASS.\n",
    );
    let run = project.run(&["--fix", "--no-format", "src"]);
    assert_eq!(
        project.read("src/app/Thing.cls"),
        "CLASS app.Thing:\n    METHOD PUBLIC VOID Go():\n    END METHOD.\nEND CLASS.\n",
        "{}",
        run.stderr
    );
}

// U7
#[test]
fn u7_remove_wins_over_no_undo() {
    let project = Project::new(CONF_TX);
    project.write(
        "main.p",
        "DEFINE VARIABLE iUnused AS INTEGER.\nMESSAGE \"hi\".\n",
    );
    let report = project.report(&["main.p"]);
    assert!(has_fix(rows(&report, "LINT0002")[0]), "{report}");
    assert!(has_fix(rows(&report, "TX006")[0]), "{report}");
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), "MESSAGE \"hi\".\n");
    assert!(
        run.stderr.lines().any(|l| l == "fixed main.p: 1 fix"),
        "{}",
        run.stderr
    );
    assert_eq!(run.exit, Some(0));
}

// U8
#[test]
fn u8_the_language_server_offers_the_removal() {
    let project = Project::new(CONF_DEFAULT);
    project.write("main.p", U1);
    let u5d = "DEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\n&IF DEFINED(DEBUG) &THEN\nDISPLAY iTmp.\n&ENDIF\nMESSAGE \"hi\".\n";
    project.write("branch.p", u5d);
    let caps = json!({"textDocument": {
        "publishDiagnostics": {},
        "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}}
    }, "workspace": {"workspaceEdit": {"documentChanges": true}}});
    let mut session = Session::start_with(project.root(), caps);
    let ask = |session: &mut Session, name: &str, text: &str, line: u32| {
        let path = project.root().join(name);
        session.open(&path, text);
        let uri = file_uri(&path);
        session.wait_for(|m| {
            m["method"] == "textDocument/publishDiagnostics"
                && m["params"]["uri"] == json!(uri)
                && m["params"]["version"] == json!(1)
        });
        let answer = session.request(
            "textDocument/codeAction",
            json!({"textDocument": {"uri": uri},
                   "range": {"start": {"line": line, "character": 16}, "end": {"line": line, "character": 16}},
                   "context": {"diagnostics": []}}),
        );
        answer["result"].as_array().cloned().unwrap_or_default()
    };
    let actions = ask(&mut session, "main.p", U1, 1);
    assert_eq!(actions.len(), 1, "{actions:?}");
    assert_eq!(actions[0]["title"], "Remove unused variable `iUnused`");
    assert_eq!(actions[0]["isPreferred"], true);
    let edits = &actions[0]["edit"]["documentChanges"][0]["edits"];
    assert_eq!(
        edits,
        &json!([{
            "range": {"start": {"line": 1, "character": 0}, "end": {"line": 2, "character": 0}},
            "newText": ""
        }])
    );
    let blocked = ask(&mut session, "branch.p", u5d, 0);
    assert!(
        !blocked.iter().any(|a| a["title"]
            .as_str()
            .unwrap()
            .starts_with("Remove unused variable")),
        "{blocked:?}"
    );
    // Applying the edit to the text keeps the text that the JSON edit gives.
    let report = project.report(&["main.p"]);
    let fix = &rows(&report, "LINT0002")[0]["fixes"][0];
    assert_eq!(
        apply_fix(U1, fix),
        "DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.\nDISPLAY iUsed.\n"
    );
}
