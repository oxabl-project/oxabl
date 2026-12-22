//! `oxabl check` and the language server read a `.df` file of a multi-database
//! project with the files of its own database (`docs/design/multi-database.md`,
//! "A schema of one database").

use crate::session;

use std::process::Command;

use serde_json::{Value, json};
use session::{Launch, Session, file_uri};

const GATE: (&str, &str) = ("OXABL_TEST_MULTI_DATABASE", "1");

const CONFIG: &str = "[workspace]\nname = \"p\"\n\n[workspace.schema]\n\
    files = [\"dba.df\", \"dbb.df\", \"delta.df\"]\ndatabase = { \"delta.df\" = \"dbb\" }\n\n\
    [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";

/// The table that both databases have, with a field of its own in each.
fn base(field: &str) -> String {
    format!("ADD TABLE \"item\"\n\nADD FIELD \"{field}\" OF \"item\" AS integer\n  ORDER 10\n")
}

/// The field `a` is in the `item` of `dba`, not in that of `dbb`.
const DELTA: &str = "ADD INDEX \"bya\" ON \"item\"\n  INDEX-FIELD \"a\" ASCENDING\n";

/// The code, line and column (from 0) of each finding.
type Found = Vec<(String, u64, u64)>;

#[test]
fn check_and_the_server_give_one_finding_for_a_delta_of_the_second_database() {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    for (name, text) in [
        ("oxabl.toml", CONFIG.to_string()),
        ("dba.df", base("a")),
        ("dbb.df", base("b")),
        ("delta.df", DELTA.to_string()),
    ] {
        std::fs::write(root.join(name), text).unwrap();
    }

    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--json", "."])
        .current_dir(&root)
        .env(GATE.0, GATE.1)
        .output()
        .unwrap();
    let json: Value = serde_json::from_slice(&output.stdout).unwrap();
    let checked: Found = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            let code = d["code"].as_str().unwrap().to_string();
            let line = d["start"]["line"].as_u64().unwrap() - 1;
            (code, line, d["start"]["column"].as_u64().unwrap() - 1)
        })
        .collect();
    assert_eq!(checked, [("DF007".to_string(), 1, 14)], "{json:#}");

    let launch = Launch {
        env: &[GATE],
        ..Launch::default()
    };
    let (mut session, _) =
        Session::launch_with(&root, json!({"capabilities": {}}), launch, |_| {}).await_initialize();
    let uri = file_uri(&root.join("delta.df"));
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "df", "version": 1, "text": DELTA}}
    }));
    let message = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == uri
            && m["params"]["version"] == json!(1)
    });
    let served: Found = message["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            let code = d["code"].as_str().unwrap().to_string();
            let start = &d["range"]["start"];
            let character = start["character"].as_u64().unwrap();
            (code, start["line"].as_u64().unwrap(), character)
        })
        .collect();
    assert_eq!(served, checked, "{message:#}");
}
