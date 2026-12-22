//! The class name against the path of the file, for buffers of the real
//! `oxabl lsp` that have no file yet.

use crate::session;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str =
    "[workspace]\nname = \"classes\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";

const WRONG: &str = "CLASS ap.Other:\nEND CLASS.\n";

/// The codes of the first publish for `uri`.
fn codes(session: &Session, uri: &str) -> Vec<Value> {
    let published = session.wait_for(|m| {
        m["method"] == json!("textDocument/publishDiagnostics") && m["params"]["uri"] == uri
    });
    published["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|found| found["code"].clone())
        .collect()
}

#[test]
fn a_buffer_is_judged_by_the_path_it_will_be_saved_at() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("oxabl.toml"), CONFIG).unwrap();
    std::fs::create_dir(dir.path().join("ap")).unwrap();
    let mut session = Session::start(dir.path());

    let unsaved = dir.path().join("ap/Thing.cls");
    session.open(&unsaved, WRONG);
    assert_eq!(codes(&session, &file_uri(&unsaved)), [json!("LINT0009")]);

    let untitled = "untitled:Untitled-1";
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {
            "uri": untitled, "languageId": "abl", "version": 1, "text": WRONG
        }}
    }));
    assert_eq!(codes(&session, untitled), Vec::<Value>::new());
}

#[test]
fn an_entry_class_of_the_build_is_silent_in_the_editor() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(
        dir.path().join("oxabl.toml"),
        format!("{CONFIG}[build]\nentry_classes = [\"web/Handler.cls\"]\n"),
    )
    .unwrap();
    std::fs::create_dir(dir.path().join("web")).unwrap();
    let mut session = Session::start(dir.path());

    let listed = dir.path().join("web/Handler.cls");
    session.open(&listed, "CLASS Handler:\nEND CLASS.\n");
    assert_eq!(codes(&session, &file_uri(&listed)), Vec::<Value>::new());

    let other = dir.path().join("web/Other.cls");
    session.open(&other, "CLASS Other:\nEND CLASS.\n");
    assert_eq!(codes(&session, &file_uri(&other)), [json!("LINT0010")]);
}
