//! The lock fixes of `default-lock` (LK001), through `oxabl check --json`,
//! `oxabl check --fix` and `oxabl lsp`. Synthetic ABL only.

#![cfg(unix)]

#[path = "common/quick_fix_project.rs"]
mod project;
#[path = "lsp/session.rs"]
mod session;

use project::{CONF_LK, Project, apply_fix, fix_and_recheck, fix_titles, rows};
use serde_json::json;
use session::{Session, file_uri};

const NO_LOCK: &str = "Add NO-LOCK";
const EXCLUSIVE: &str = "Add EXCLUSIVE-LOCK";

struct Form {
    name: &'static str,
    before: &'static str,
    /// The `(title, preferred)` of each fix, in order.
    fixes: &'static [(&'static str, bool)],
    after: &'static str,
}

const NO_LOCK_FIRST: &[(&str, bool)] = &[(NO_LOCK, true), (EXCLUSIVE, false)];

// L1
const FORMS: &[Form] = &[
    Form {
        name: "L1a",
        before: "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-ERROR.\nDISPLAY Customer.Name.\n",
        fixes: NO_LOCK_FIRST,
        after: "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK NO-ERROR.\nDISPLAY Customer.Name.\n",
    },
    Form {
        name: "L1b",
        before: "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-ERROR.\nCustomer.Name = \"x\".\n",
        fixes: &[(EXCLUSIVE, true), (NO_LOCK, false)],
        after: "FIND FIRST Customer WHERE Customer.CustNum = 1 EXCLUSIVE-LOCK NO-ERROR.\nCustomer.Name = \"x\".\n",
    },
    Form {
        name: "L1c",
        before: "FOR EACH Customer WHERE Customer.CustNum > 0 BY Customer.Name:\n    DISPLAY Customer.Name.\nEND.\n",
        fixes: NO_LOCK_FIRST,
        after: "FOR EACH Customer WHERE Customer.CustNum > 0 NO-LOCK BY Customer.Name:\n    DISPLAY Customer.Name.\nEND.\n",
    },
    Form {
        name: "L1d",
        before: "FOR EACH Customer:\n    DISPLAY Customer.Name.\nEND.\n",
        fixes: NO_LOCK_FIRST,
        after: "FOR EACH Customer NO-LOCK:\n    DISPLAY Customer.Name.\nEND.\n",
    },
    Form {
        name: "L1e",
        before: "FOR EACH Customer NO-LOCK, EACH Order OF Customer:\n    DISPLAY Order.OrderNum.\nEND.\n",
        fixes: NO_LOCK_FIRST,
        after: "FOR EACH Customer NO-LOCK, EACH Order OF Customer NO-LOCK:\n    DISPLAY Order.OrderNum.\nEND.\n",
    },
    Form {
        name: "L1f",
        before: "IF CAN-FIND(FIRST Customer WHERE Customer.CustNum = 1) THEN MESSAGE \"yes\".\n",
        fixes: &[(NO_LOCK, true)],
        after: "IF CAN-FIND(FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK) THEN MESSAGE \"yes\".\n",
    },
    Form {
        name: "L1g",
        before: "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-WAIT NO-ERROR.\nDISPLAY Customer.Name.\n",
        fixes: NO_LOCK_FIRST,
        after: "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK NO-WAIT NO-ERROR.\nDISPLAY Customer.Name.\n",
    },
    Form {
        name: "L1i",
        before: "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\nFOR EACH Customer WHERE Customer.Name = o:ToString():\n    DISPLAY Customer.Name.\nEND.\n",
        fixes: NO_LOCK_FIRST,
        after: "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\nFOR EACH Customer WHERE Customer.Name = o:ToString() NO-LOCK:\n    DISPLAY Customer.Name.\nEND.\n",
    },
    Form {
        name: "L1j",
        before: "FOR EACH Customer WHERE Customer.CustNum > 0 USE-INDEX CustNum TRANSACTION:\n    DISPLAY Customer.Name.\nEND.\n",
        fixes: NO_LOCK_FIRST,
        after: "FOR EACH Customer WHERE Customer.CustNum > 0 USE-INDEX CustNum NO-LOCK TRANSACTION:\n    DISPLAY Customer.Name.\nEND.\n",
    },
    Form {
        name: "L1h",
        before: "find first customer where customer.custnum = 1 no-error.\ndisplay customer.name.\n",
        fixes: NO_LOCK_FIRST,
        after: "find first customer where customer.custnum = 1 no-lock no-error.\ndisplay customer.name.\n",
    },
];

#[test]
fn l1_each_form_gets_the_lock_at_the_end_of_the_record_phrase() {
    for form in FORMS {
        let project = Project::with_schema(CONF_LK);
        project.write("main.p", form.before);
        let report = project.report(&["main.p"]);
        let lk = rows(&report, "LK001");
        assert_eq!(lk.len(), 1, "{}: {report}", form.name);
        assert_eq!(fix_titles(lk[0]), form.fixes, "{}: {}", form.name, lk[0]);
        // The JSON edit of the preferred fix gives the after text.
        let preferred = lk[0]["fixes"]
            .as_array()
            .unwrap()
            .iter()
            .find(|fix| fix["preferred"] == true)
            .unwrap();
        assert_eq!(
            apply_fix(form.before, preferred),
            form.after,
            "{} (json edit)",
            form.name
        );
        let run = fix_and_recheck(&project, "LK001");
        assert_eq!(project.read("main.p"), form.after, "{}", form.name);
        assert_eq!(
            run.exit,
            Some(0),
            "{}: {}{}",
            form.name,
            run.stdout,
            run.stderr
        );
    }
}

// L2
#[test]
fn l2_no_preferred_fix_when_a_call_may_change_the_record() {
    let before = "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-ERROR.\nRUN other.p (BUFFER Customer).\n";
    let project = Project::with_schema(CONF_LK);
    project.write("main.p", before);
    let report = project.report(&["main.p"]);
    let lk = rows(&report, "LK001");
    assert_eq!(lk.len(), 1, "{report}");
    assert_eq!(
        fix_titles(lk[0]),
        [(NO_LOCK, false), (EXCLUSIVE, false)],
        "{}",
        lk[0]
    );
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    assert_eq!(project.read("main.p"), before);
    run.no_fix_lines();
}

// L3
#[test]
fn l3_open_query() {
    let before = "DEFINE QUERY q FOR Customer.\nOPEN QUERY q FOR EACH Customer.\n";
    let project = Project::with_schema(CONF_LK);
    project.write("main.p", before);
    let report = project.report(&["main.p"]);
    let lk = rows(&report, "LK001");
    assert_eq!(lk.len(), 1, "{report}");
    let fix = lk[0]["fixes"]
        .as_array()
        .unwrap()
        .iter()
        .find(|fix| fix["title"] == NO_LOCK)
        .unwrap();
    assert_eq!(
        apply_fix(before, fix),
        "DEFINE QUERY q FOR Customer.\nOPEN QUERY q FOR EACH Customer NO-LOCK.\n"
    );
}

// An `OPEN QUERY` with the options that follow its record phrase.
#[test]
fn l3b_open_query_options_stay_after_the_lock() {
    let before = "DEFINE QUERY q FOR Customer.\nOPEN QUERY q FOR EACH Customer WHERE Customer.CustNum > 0 BY Customer.Name MAX-ROWS 5.\n";
    let project = Project::with_schema(CONF_LK);
    project.write("main.p", before);
    let report = project.report(&["main.p"]);
    let lk = rows(&report, "LK001");
    assert_eq!(lk.len(), 1, "{report}");
    for row in lk {
        for fix in row["fixes"].as_array().unwrap() {
            let fixed = apply_fix(before, fix);
            assert!(
                fixed.contains("> 0 NO-LOCK BY") || fixed.contains("> 0 EXCLUSIVE-LOCK BY"),
                "{fixed}"
            );
        }
    }
}

// L4
#[test]
fn l4_a_read_in_an_include_gets_no_fix() {
    let project = Project::with_schema(&format!(
        "{CONF_LK}\n[workspace.sources]\ninclude_paths = [\".\"]\n"
    ));
    let find = "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-ERROR.\n";
    project.write("find.i", find);
    project.write("main.p", "{find.i}\nDISPLAY Customer.Name.\n");
    for args in [&["."][..], &["--include-findings", "."][..]] {
        let report = project.report(args);
        for row in report["diagnostics"].as_array().unwrap().iter().chain(
            report["include_diagnostics"]
                .as_array()
                .into_iter()
                .flatten(),
        ) {
            assert!(row.get("fixes").is_none(), "{row}");
        }
    }
    let run = project.run(&["--fix", "--no-format", "."]);
    assert_eq!(project.read("find.i"), find);
    assert_eq!(project.read("main.p"), "{find.i}\nDISPLAY Customer.Name.\n");
    run.no_fix_lines();
}

// L5
#[test]
fn l5_a_record_phrase_from_the_preprocessor_gets_no_text_inside_it() {
    let before = "&SCOPED-DEFINE TBL Customer\nFIND FIRST {&TBL} WHERE {&TBL}.CustNum = 1 NO-ERROR.\nDISPLAY Customer.Name.\n";
    let project = Project::with_schema(CONF_LK);
    project.write("main.p", before);
    project.run(&["--fix", "--no-format", "main.p"]);
    let after = project.read("main.p");
    assert!(
        after == before || after.contains("= 1 NO-LOCK NO-ERROR"),
        "{after}"
    );
}

// L6
#[test]
fn l6_the_language_server_offers_both_locks() {
    let project = Project::with_schema(CONF_LK);
    let find = "FIND FIRST Customer WHERE Customer.CustNum = 1 NO-ERROR.\nDISPLAY Customer.Name.\n";
    project.write("main.p", find);
    project.write(
        "can.p",
        "IF CAN-FIND(FIRST Customer WHERE Customer.CustNum = 1) THEN MESSAGE \"yes\".\n",
    );
    let caps = json!({"textDocument": {
        "publishDiagnostics": {},
        "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}}
    }, "workspace": {"workspaceEdit": {"documentChanges": true}}});
    let mut session = Session::start_with(project.root(), caps);
    let lens = |session: &mut Session, name: &str, text: &str| {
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
                   "range": {"start": {"line": 0, "character": 0}, "end": {"line": 1, "character": 0}},
                   "context": {"diagnostics": []}}),
        );
        answer["result"].as_array().cloned().unwrap_or_default()
    };
    let actions = lens(&mut session, "main.p", find);
    let titles: Vec<_> = actions.iter().map(|a| a["title"].clone()).collect();
    assert_eq!(titles, [json!(NO_LOCK), json!(EXCLUSIVE)], "{actions:?}");
    assert_eq!(actions[0]["isPreferred"], true);
    assert!(
        actions[1].get("isPreferred").is_none() || actions[1]["isPreferred"] == false,
        "{}",
        actions[1]
    );
    for action in &actions {
        let edit = &action["edit"]["documentChanges"][0]["edits"][0];
        assert_eq!(edit["range"]["start"], json!({"line": 0, "character": 46}));
        assert_eq!(edit["range"]["end"], json!({"line": 0, "character": 46}));
    }
    let can = lens(&mut session, "can.p", &project.read("can.p"));
    assert_eq!(can.len(), 1, "{can:?}");
    assert_eq!(can[0]["title"], NO_LOCK);
}
