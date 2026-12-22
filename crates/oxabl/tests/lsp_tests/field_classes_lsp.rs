//! `[workspace.schema].classes` through the real `oxabl lsp`: a change of the
//! classes file reads the configuration again. All fixtures are synthetic.

use std::path::Path;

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
    assert!(message.contains("unknown key"), "{message}");
    assert!(!message.contains("personal"), "{message}");
    assert!(
        message.contains("security rules judge no field"),
        "{message}"
    );
}

const SCHEMA: &str = "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS character\n\n.\n";

/// A program that writes the classified field out.
const PROGRAM: &str = "FIND FIRST t NO-LOCK.\nMESSAGE t.f.\n";

const CLASSES: &str = "pii = [\"t.f\"]\n";

/// A workspace whose `oxabl.toml` names the classes file `classes`.
fn workspace(root: &Path, classes: &str) {
    let config = format!(
        "[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n\
         classes = \"{classes}\"\n\n[workspace.lint]\nenable = [\"security\"]\n"
    );
    std::fs::create_dir_all(root.join("config")).unwrap();
    std::fs::write(root.join("oxabl.toml"), config).unwrap();
    std::fs::write(root.join("schema.df"), SCHEMA).unwrap();
    std::fs::write(root.join("a.p"), PROGRAM).unwrap();
}

/// Tell the server that `path` was made (1) or deleted (3).
fn watched(session: &mut Session, path: &Path, kind: u8) {
    session.send(json!({
        "jsonrpc": "2.0",
        "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(path), "type": kind}]}
    }));
}

/// Whether the next publication holds the finding about the classified field.
fn next_publication_reports(session: &Session) -> bool {
    let message = session.wait_for(|m| m["method"] == json!("textDocument/publishDiagnostics"));
    let diagnostics = message["params"]["diagnostics"].as_array().unwrap();
    diagnostics.iter().any(|d| d["code"] == json!("ABLSEC020"))
}

#[test]
fn a_classes_file_that_is_made_after_the_start_is_read() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    // The file is named through `..`: its path cannot be resolved before it is there.
    workspace(root, "config/../classes.toml");

    let mut session = Session::start(root);
    session.open(&root.join("a.p"), PROGRAM);
    assert!(!next_publication_reports(&session));

    let classes = root.join("classes.toml");
    std::fs::write(&classes, CLASSES).unwrap();
    watched(&mut session, &classes, 1);
    assert!(next_publication_reports(&session));
}

#[cfg(unix)]
#[test]
fn a_classes_file_that_is_deleted_under_a_linked_root_is_read_again() {
    let dir = tempfile::tempdir().unwrap();
    let real = dir.path().join("real");
    workspace(&real, "config/classes.toml");
    std::fs::write(real.join("config/classes.toml"), CLASSES).unwrap();
    let root = dir.path().join("link");
    std::os::unix::fs::symlink(&real, &root).unwrap();

    let mut session = Session::start(&root);
    session.open(&root.join("a.p"), PROGRAM);
    assert!(next_publication_reports(&session));

    std::fs::remove_file(real.join("config/classes.toml")).unwrap();
    watched(&mut session, &root.join("config/classes.toml"), 3);
    let shown = session.wait_for(|m| m["method"] == json!("window/showMessage"));
    let message = shown["params"]["message"].as_str().unwrap();
    assert!(message.contains("classes.toml"), "{message}");
    assert!(!next_publication_reports(&session));
}
