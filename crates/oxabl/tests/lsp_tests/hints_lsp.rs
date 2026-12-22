//! Hints on findings in the editor (`docs/design/finding-hints.md`), through
//! the real `oxabl lsp`. Synthetic ABL only.

use crate::session;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONF: &str = "[workspace]\nname = \"hints\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n";
const SCHEMA: &str = "ADD TABLE \"Customer\"\nADD FIELD \"Cust-Num\" OF \"Customer\" AS integer\n";

#[test]
fn the_message_has_the_hint_and_the_quick_fix_is_not_preferred() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("oxabl.toml"), CONF).unwrap();
    std::fs::write(dir.path().join("schema.df"), SCHEMA).unwrap();
    let path = dir.path().join("main.p");
    let text = "DISPLAY customer.custnum.\n";
    std::fs::write(&path, text).unwrap();
    let capabilities = json!({"textDocument": {
        "publishDiagnostics": {},
        "codeAction": {"codeActionLiteralSupport": {"codeActionKind": {"valueSet": ["quickfix"]}}}
    }});
    let mut session = Session::start_with(dir.path(), capabilities);
    session.open(&path, text);
    let uri = file_uri(&path);
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == json!(uri)
    });
    let found: Vec<&Value> = published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["code"] == "LINT0003")
        .collect();
    assert_eq!(found.len(), 1, "{published}");
    assert_eq!(
        found[0]["message"],
        json!("unknown field `custnum`\ndid you mean `Cust-Num`?")
    );

    let answer = session.request(
        "textDocument/codeAction",
        json!({"textDocument": {"uri": uri}, "range": found[0]["range"], "context": {"diagnostics": []}}),
    );
    let action = answer["result"]
        .as_array()
        .unwrap()
        .iter()
        .find(|a| a["title"] == "Change to `Cust-Num`")
        .unwrap_or_else(|| panic!("no fix: {answer}"));
    assert_ne!(action["isPreferred"], json!(true), "{action}");
}
