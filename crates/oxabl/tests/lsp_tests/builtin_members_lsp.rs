//! The diagnostics of built-in members through `oxabl lsp`, which must agree with `oxabl check`
//! (`builtin_members_cli.rs`): the types of the members of a built-in class, the built-in levels
//! of a class of the workspace and of the file, and `PROTECTED` access. Step 2 of
//! `docs/design/builtin-classes-steps.md`. It uses the helpers of
//! `common/builtin_classes_ws.rs`.

use std::path::Path;
use std::time::Duration;

use serde_json::{Value, json};

use crate::common::builtin_classes_ws::{
    CONFIG, CONFIG_NO_SOURCES, Finding, Workspace, check, error_user_lint, members_lint0004,
    members_program,
};
use crate::session::{Session, file_uri};

/// The diagnostics of the last publish for `path` that arrives while the server is quiet for
/// `quiet` after the first one.
#[track_caller]
fn settled_diagnostics(session: &Session, path: &Path, quiet: Duration) -> Vec<Value> {
    let uri = json!(file_uri(path));
    let is_publish = |m: &Value| {
        m["method"] == json!("textDocument/publishDiagnostics") && m["params"]["uri"] == uri
    };
    let mut last = session.wait_for(|m| is_publish(m));
    while let Some(next) = session.try_next(quiet) {
        if is_publish(&next) {
            last = next;
        }
    }
    last["params"]["diagnostics"].as_array().unwrap().clone()
}

/// The `(line, message)` of the diagnostics of `code`, sorted, from a publish.
fn published(diagnostics: &[Value], code: &str) -> Vec<(u64, String)> {
    let mut found: Vec<_> = diagnostics
        .iter()
        .filter(|d| d["code"] == code)
        .map(|d| {
            (
                d["range"]["start"]["line"].as_u64().unwrap(),
                d["message"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    found.sort();
    found
}

/// `findings` of the file `text` as `(line, message)`: the line of a finding is the first line
/// of `text` that is its text.
#[track_caller]
fn at_lines(text: &str, findings: &[Finding]) -> Vec<(u64, String)> {
    let mut found: Vec<_> = findings
        .iter()
        .map(|(line, message, _)| {
            let at = text
                .lines()
                .position(|l| l.trim() == line)
                .unwrap_or_else(|| panic!("no line `{line}`"));
            (at as u64, message.clone())
        })
        .collect();
    found.sort();
    found
}

/// Open `file` of `ws` in a session and read the diagnostics that settle.
fn open_and_read(ws: &Workspace, file: &str, text: &str) -> Vec<Value> {
    let mut session = Session::start(&ws.root);
    let path = ws.path(file);
    session.open(&path, text);
    settled_diagnostics(&session, &path, Duration::from_secs(2))
}

#[test]
fn the_types_of_built_in_members_match_the_cli() {
    let ws = Workspace::new(Some(CONFIG));
    let text = members_program();
    ws.write("members.p", &text);
    let wanted = at_lines(&text, &members_lint0004(true));
    assert!(wanted.len() > 15, "the table holds its findings");
    let diagnostics = open_and_read(&ws, "members.p", &text);
    assert_eq!(published(&diagnostics, "LINT0004"), wanted);
    assert_eq!(
        check(&ws, "members.p").findings("LINT0004").len(),
        wanted.len()
    );
}

#[test]
fn the_types_of_built_in_members_with_no_search_path_match_the_cli() {
    let ws = Workspace::new(Some(CONFIG_NO_SOURCES));
    let text = members_program();
    ws.write("members.p", &text);
    let wanted = at_lines(&text, &members_lint0004(false));
    let diagnostics = open_and_read(&ws, "members.p", &text);
    assert_eq!(published(&diagnostics, "LINT0004"), wanted);
}

#[test]
fn a_class_with_a_built_in_parent_gets_the_diagnostics_of_the_cli() {
    for config in [CONFIG, CONFIG_NO_SOURCES] {
        let ws = Workspace::new(Some(config));
        let text = std::fs::read_to_string(ws.path("app/ErrorUser.cls")).unwrap();
        let (lint0004, lint0001) = error_user_lint();
        let diagnostics = open_and_read(&ws, "app/ErrorUser.cls", &text);
        assert_eq!(
            published(&diagnostics, "LINT0004"),
            at_lines(&text, &lint0004)
        );
        assert_eq!(
            published(&diagnostics, "LINT0001"),
            at_lines(&text, &lint0001)
        );
    }
}
