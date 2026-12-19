//! The `preset` key of `[workspace.style]` through the real `oxabl lsp`: the
//! language server formats with the preset, and a bad preset name is shown to
//! the editor. All ABL fixtures are synthetic.

use crate::session::{Session, file_uri};

use serde_json::{Value, json};

const BARE_END: &str = "PROCEDURE foo:\n    MESSAGE \"x\".\nEND.\n";

fn project(style: &str) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(
        dir.path().join("oxabl.toml"),
        format!("[workspace]\nname = \"t\"\n[workspace.style]\n{style}"),
    )
    .unwrap();
    dir
}

/// The edits that a whole-document format of `BARE_END` gives.
fn format_edits(style: &str) -> Vec<Value> {
    let dir = project(style);
    let mut session = Session::start(dir.path());
    let path = dir.path().join("a.p");
    session.open(&path, BARE_END);
    let id = session.next_request_id();
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "textDocument/formatting",
        "params": {
            "textDocument": {"uri": file_uri(&path)},
            "options": {"tabSize": 4, "insertSpaces": true}
        }
    }));
    let answer = session.wait_for(|m| m["id"] == json!(id) && m.get("method").is_none());
    match &answer["result"] {
        Value::Null => Vec::new(),
        Value::Array(edits) => edits.clone(),
        other => panic!("expected edits, got {other}"),
    }
}

fn text_of(edits: &[Value]) -> String {
    edits
        .iter()
        .map(|edit| edit["newText"].as_str().unwrap())
        .collect()
}

#[test]
fn the_server_formats_with_the_preset_of_the_table() {
    let edits = format_edits("preset = \"oestandards\"\n");
    assert!(text_of(&edits).contains("END PROCEDURE."), "{edits:?}");
}

#[test]
fn the_server_shows_an_unknown_preset_to_the_editor() {
    let dir = project("preset = \"nope\"\n");
    let (session, early) = Session::start_with_params(dir.path(), json!({"capabilities": {}}));
    let shown = early
        .iter()
        .find(|m| m["method"] == json!("window/showMessage"))
        .cloned()
        .unwrap_or_else(|| session.wait_for(|m| m["method"] == json!("window/showMessage")));
    let message = shown["params"]["message"].as_str().unwrap();
    assert!(
        message.contains("nope")
            && message.contains("oestandards")
            && message.contains("consultingwerk"),
        "{message}"
    );
}
