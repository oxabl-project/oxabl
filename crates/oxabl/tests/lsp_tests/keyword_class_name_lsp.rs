//! A class named like a keyword takes the same path as any other class,
//! through the real `oxabl lsp`.

use crate::session;

use crate::completion;

use completion::{Case, Files};
use serde_json::json;
use session::file_uri;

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
