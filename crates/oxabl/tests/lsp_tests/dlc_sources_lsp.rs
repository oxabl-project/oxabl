//! `OXABL_DLC_SOURCES` outranks `[workspace.sources].dlc` in the language server and
//! in the daemon it starts. Each client reads the variable once, at its edge: a
//! server that resolved its configuration with no override would use the `dlc` key
//! and ignore the variable. All fixtures are synthetic ABL.

use crate::session;

use std::path::Path;

use serde_json::{Value, json};
use session::{Launch, Session, file_uri};

/// The `dlc` key names `from_file`; the variable names `from_var`. Each directory
/// holds an `inc/a.i` that defines a different name, and `main.p` uses `gcVar`.
fn project() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    for (name, text) in [
        (
            "oxabl.toml",
            "[workspace]\nname = \"p\"\n[workspace.sources]\n\
             include_paths = [\"$DLC/inc\"]\ndlc = \"from_file\"\n",
        ),
        (
            "from_file/inc/a.i",
            "DEFINE VARIABLE gcFile AS CHARACTER NO-UNDO.\n",
        ),
        (
            "from_var/inc/a.i",
            "DEFINE VARIABLE gcVar AS CHARACTER NO-UNDO.\n",
        ),
        ("main.p", "{a.i}\nMESSAGE gcVar.\n"),
    ] {
        let path = root.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    dir
}

fn start(root: &Path, variable: Option<&Path>) -> Session {
    // An empty value is no value. The test run itself may hold the variable (the
    // `xtask` test job sets it to an absent path), and the child must not inherit it.
    let value = variable.map_or(String::new(), |path| path.to_str().unwrap().to_owned());
    let env = [("OXABL_DLC_SOURCES", value.as_str())];
    let launch = Launch {
        env: &env,
        ..Launch::default()
    };
    let session = Session::launch_with(root, json!({}), launch, |_| {});
    session.await_initialize().0
}

/// The expanded text of `main.p` from the language server and from the tool of the
/// daemon, and the codes of its diagnostics.
fn analyse(root: &Path, variable: Option<&Path>) -> (String, String, Vec<String>) {
    let mut session = start(root, variable);
    let main = oxabl_common::canonical_path(root.join("main.p")).unwrap();
    let text = std::fs::read_to_string(&main).unwrap();
    session.open(&main, &text);
    let uri = json!(file_uri(&main));
    let published = session.wait_for(|m| {
        m["method"] == json!("textDocument/publishDiagnostics") && m["params"]["uri"] == uri
    });
    let answer = session.request(
        "oxabl/expandedUnit",
        json!({"textDocument": {"uri": file_uri(&main)}}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    let expanded = answer["result"]["text"].as_str().unwrap().to_owned();
    let tool = session.request("oxabl/tool", json!({"tool": "expand", "path": "main.p"}));
    assert!(tool.get("error").is_none(), "{tool}");
    assert_eq!(tool["result"]["is_error"], false, "{tool}");
    let tool_text = tool["result"]["text"].as_str().unwrap().to_owned();
    let codes = published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d: &Value| d["code"].as_str().unwrap_or_default().to_owned())
        .collect();
    (expanded, tool_text, codes)
}

#[test]
fn the_server_uses_the_dlc_key_without_the_variable() {
    let dir = project();
    let (expanded, tool_text, codes) = analyse(dir.path(), None);
    for text in [&expanded, &tool_text] {
        assert!(text.contains("DEFINE VARIABLE gcFile"), "{text}");
        assert!(!text.contains("DEFINE VARIABLE gcVar"), "{text}");
    }
    assert!(codes.iter().any(|c| c == "LINT0001"), "{codes:?}");
}

#[test]
fn the_variable_replaces_the_dlc_key_in_the_server_and_its_daemon() {
    let dir = project();
    let variable = dir.path().join("from_var");
    let (expanded, tool_text, codes) = analyse(dir.path(), Some(&variable));
    for text in [&expanded, &tool_text] {
        assert!(text.contains("DEFINE VARIABLE gcVar"), "{text}");
        assert!(!text.contains("DEFINE VARIABLE gcFile"), "{text}");
    }
    assert!(codes.is_empty(), "{codes:?}");
}
