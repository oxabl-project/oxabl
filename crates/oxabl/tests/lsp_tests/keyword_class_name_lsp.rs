//! A class named like a keyword takes the same path as any other class,
//! through the real `oxabl lsp`.

use crate::session;

use crate::completion;
use crate::rename_class_lsp::{Workspace, apply, ask, position};

use completion::{Case, Files};
use serde_json::json;
use session::{Session, file_uri};

const MAP: &str = "CLASS Map:\n  METHOD PUBLIC STATIC INTEGER Of():\n    RETURN 1.\n  END METHOD.\n\
                   END CLASS.\n";

/// Each place that names the class, with the cursor on the name.
const PLACES: [&str; 6] = [
    "DEFINE VARIABLE m AS Ma|p NO-UNDO.\n",
    "VAR Ma|p m.\n",
    "DEFINE VARIABLE m AS Progress.Lang.Object NO-UNDO.\nm = NEW Ma|p().\n",
    "DEFINE VARIABLE m AS Progress.Lang.Object NO-UNDO.\nMESSAGE CAST(m, Ma|p).\n",
    "MESSAGE Ma|p:Of().\n",
    "USING Ma|p.\n",
];

#[test]
fn a_keyword_class_name_goes_to_its_class() {
    let mut ws = Files::config_a(Case::Upper)
        .file("lib/Map.cls", MAP)
        .start();
    let mut wrong = Vec::new();
    for marked in PLACES {
        let cursor = ws.open_marked("main.p", marked);
        let response = ws.session.request(
            "textDocument/definition",
            json!({
                "textDocument": {"uri": file_uri(&ws.path("main.p"))},
                "position": cursor.json()
            }),
        );
        let result = &response["result"];
        let first = result.get(0).unwrap_or(result);
        let found = first["uri"]
            .as_str()
            .is_some_and(|uri| uri.ends_with("lib/Map.cls"));
        if !found {
            wrong.push(format!("{marked}: {response}"));
        }
    }
    assert!(wrong.is_empty(), "{wrong:#?}");
}

#[test]
fn a_keyword_class_name_has_its_references() {
    let mut ws = Files::config_a(Case::Upper)
        .file("lib/Map.cls", MAP)
        .start();
    let text = "DEFINE VARIABLE m AS Ma|p NO-UNDO.\nm = NEW Map().\nMESSAGE Map:Of().\n";
    let cursor = ws.open_marked("main.p", text);
    let uri = file_uri(&ws.path("main.p"));
    let response = ws.session.request(
        "textDocument/references",
        json!({
            "textDocument": {"uri": uri},
            "position": cursor.json(),
            "context": {"includeDeclaration": false}
        }),
    );
    let lines: Vec<u64> = response["result"]
        .as_array()
        .into_iter()
        .flatten()
        .filter(|location| location["uri"] == uri.as_str())
        .filter_map(|location| location["range"]["start"]["line"].as_u64())
        .collect();
    assert_eq!(lines, [0, 1, 2], "{response}");
}

const PACKAGED: &str = "CLASS shop.order.Back:\n\
    \x20   DEFINE PUBLIC STATIC PROPERTY Total AS INTEGER NO-UNDO GET. SET.\n\
    \x20   CONSTRUCTOR PUBLIC Back():\n\
    \x20   END CONSTRUCTOR.\n\
    \x20   DESTRUCTOR PUBLIC Back():\n\
    \x20   END DESTRUCTOR.\n\
    \x20   METHOD PUBLIC Back Copy():\n\
    \x20       DEFINE VARIABLE oNew AS Back NO-UNDO.\n\
    \x20       oNew = NEW Back().\n\
    \x20       Back:Total = 1.\n\
    \x20       RETURN oNew.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const PACKAGED_USE: &str = "USING shop.order.Back.\n\
    DEFINE VARIABLE oBack AS Back NO-UNDO.\n\
    oBack = NEW Back().\n\
    Back:Total = 2.\n";

const PACKAGED_CONFIG: &str = "[workspace]\nname = \"keywords\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

#[test]
fn a_keyword_named_class_is_renamed_with_its_constructor_and_destructor() {
    let ws = Workspace::new(
        PACKAGED_CONFIG,
        &[("shop/order/Back.cls", PACKAGED), ("use.p", PACKAGED_USE)],
    );
    let mut session = ws.session();
    let applied = apply(&ask(&ws, &mut session, "use.p", "Back()", "Panel"));
    assert_eq!(
        applied.texts.get(&ws.path("shop/order/Back.cls")),
        Some(&PACKAGED.replace("Back", "Panel")),
        "{applied:?}"
    );
    assert_eq!(
        applied.texts.get(&ws.path("use.p")),
        Some(
            &PACKAGED_USE
                .replace(".Back.", ".Panel.")
                .replace("AS Back", "AS Panel")
                .replace("NEW Back", "NEW Panel")
                .replace("\nBack:", "\nPanel:")
        ),
        "{applied:?}"
    );
}

#[test]
fn a_keyword_named_class_has_its_hover_and_its_using_fix() {
    let ws = Workspace::new(
        PACKAGED_CONFIG,
        &[
            ("shop/order/Back.cls", PACKAGED),
            (
                "use.p",
                "DEFINE VARIABLE oBack AS Back NO-UNDO.\noBack = ?.\n",
            ),
            ("named.p", PACKAGED_USE),
        ],
    );
    let mut session = Session::start_with(
        &ws.root,
        json!({"textDocument": {"codeAction": {"codeActionLiteralSupport": {
            "codeActionKind": {"valueSet": ["quickfix"]}
        }}}}),
    );
    let named = file_uri(&ws.path("named.p"));
    session.open(&ws.path("named.p"), PACKAGED_USE);
    for needle in ["Back.\n", "Back NO", "Back()", "Back:"] {
        let response = session.request(
            "textDocument/hover",
            json!({"textDocument": {"uri": named}, "position": position(PACKAGED_USE, needle)}),
        );
        let shown = response["result"]["contents"]["value"].as_str();
        assert!(
            shown.is_some_and(|shown| shown.contains("CLASS shop.order.Back")),
            "{needle}: {response}"
        );
    }

    let text = std::fs::read_to_string(ws.path("use.p")).unwrap();
    session.open(&ws.path("use.p"), &text);
    let used = file_uri(&ws.path("use.p"));
    session.wait_for(|message| {
        message["params"]["uri"] == used.as_str()
            && message["params"]["diagnostics"]
                .as_array()
                .is_some_and(|found| found.iter().any(|d| d["code"] == "LINT0001"))
    });
    let at = position(&text, "Back NO");
    let response = session.request(
        "textDocument/codeAction",
        json!({
            "textDocument": {"uri": file_uri(&ws.path("use.p"))},
            "range": {"start": at, "end": at},
            "context": {"diagnostics": []}
        }),
    );
    let titles: Vec<&str> = response["result"]
        .as_array()
        .into_iter()
        .flatten()
        .filter_map(|action| action["title"].as_str())
        .collect();
    assert!(
        titles.contains(&"Add `USING shop.order.Back.`"),
        "{response}"
    );
}
