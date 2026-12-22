//! `[workspace.schema].classes` through the real `oxabl lsp`: a change of the
//! classes file reads the configuration again. All fixtures are synthetic.

use crate::session;

use serde_json::json;
use session::{Session, file_uri};

#[test]
fn a_changed_classes_file_is_read_again() {
    let dir = tempfile::tempdir().unwrap();
    let config = "[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n\
                  classes = \"config/classes.toml\"\n";
    let schema = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS character\n\n.\n";
    let classes = dir.path().join("config/classes.toml");
    std::fs::create_dir_all(classes.parent().unwrap()).unwrap();
    std::fs::write(&classes, "pii = [\"t.f\"]\n").unwrap();
    std::fs::write(dir.path().join("oxabl.toml"), config).unwrap();
    std::fs::write(dir.path().join("schema.df"), schema).unwrap();
    let program = dir.path().join("a.p");
    let text = "DEFINE VARIABLE unused AS INTEGER NO-UNDO.\n";
    std::fs::write(&program, text).unwrap();

    let mut session = Session::start(dir.path());
    session.open(&program, text);
    session.wait_for(|m| m["method"] == json!("textDocument/publishDiagnostics"));

    std::fs::write(&classes, "personal = [\"t.f\"]\n").unwrap();
    session.send(json!({
        "jsonrpc": "2.0",
        "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&classes), "type": 2}]}
    }));
    let shown = session.wait_for(|m| m["method"] == json!("window/showMessage"));
    let message = shown["params"]["message"].as_str().unwrap();
    assert!(message.contains("unknown field `personal`"), "{message}");
    assert!(
        message.contains("security rules judge no field"),
        "{message}"
    );
}
