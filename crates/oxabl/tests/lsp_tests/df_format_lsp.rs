//! `textDocument/formatting` of a `.df` document through the real `oxabl lsp`
//! (`docs/design/df-documents.md`, "Formatting"): one edit of the whole text
//! from `oxabl_schema::format_df`, no edit for a text that stays as it is or
//! that has a parse error, and `null` for a version that no parse covers.
//!
//! All fixtures are synthetic.

use crate::session;

use std::path::PathBuf;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"shop\"\n";

const MESSY: &str = "add table \"t\"\n  description \"x\"\n  area \"Data\"\n\n\n\n\
    add field \"f\" of \"t\" as integer\n  order 10\n  format \"->9\"\n";
const FORMATTED: &str = "ADD TABLE \"t\"\n  AREA \"Data\"\n  DESCRIPTION \"x\"\n\n\
    ADD FIELD \"f\" OF \"t\" AS integer \n  FORMAT \"->9\"\n  ORDER 10\n\n";
/// A string that never ends: the text has a parse error.
const BROKEN: &str = "add table \"t\n  area \"Data\"\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new() -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        std::fs::write(root.join("oxabl.toml"), CONFIG).unwrap();
        Workspace { _dir: dir, root }
    }
}

fn open(session: &mut Session, ws: &Workspace, name: &str, version: i32, text: &str) -> String {
    let uri = file_uri(&ws.root.join(name));
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "df", "version": version, "text": text}}
    }));
    uri
}

fn change(session: &mut Session, uri: &str, version: i32, text: &str) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {"textDocument": {"uri": uri, "version": version},
                   "contentChanges": [{"text": text}]}
    }));
}

fn format(session: &mut Session, uri: &str) -> Value {
    let answer = session.request(
        "textDocument/formatting",
        json!({"textDocument": {"uri": uri}, "options": {"tabSize": 4, "insertSpaces": false}}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

/// The position of the end of `text`.
fn end_of(text: &str) -> Value {
    let line = text.matches('\n').count();
    let column = text.rsplit('\n').next().unwrap().chars().count();
    json!({"line": line, "character": column})
}

/// The edit that replaces the whole of `text`, and its new text.
fn whole_edit(result: &Value, text: &str) -> String {
    let edits = result.as_array().unwrap_or_else(|| panic!("{result}"));
    assert_eq!(edits.len(), 1, "{result}");
    assert_eq!(
        edits[0]["range"],
        json!({"start": {"line": 0, "character": 0}, "end": end_of(text)}),
        "the edit covers the whole text"
    );
    edits[0]["newText"].as_str().unwrap().to_string()
}

#[test]
fn a_messy_df_gets_one_edit_of_the_whole_text() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws, "shop.df", 1, MESSY);
    let result = format(&mut session, &uri);
    assert_eq!(whole_edit(&result, MESSY), FORMATTED);
}

#[test]
fn a_formatted_df_gets_no_edit_and_the_edit_is_stable() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws, "shop.df", 1, MESSY);
    let formatted = whole_edit(&format(&mut session, &uri), MESSY);
    change(&mut session, &uri, 2, &formatted);
    assert_eq!(format(&mut session, &uri), json!([]));
}

#[test]
fn a_request_after_an_edit_formats_the_text_of_the_edit() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws, "shop.df", 1, FORMATTED);
    assert_eq!(format(&mut session, &uri), json!([]));
    // The request comes right behind the change and waits for its parse: it
    // never formats the text of the version before.
    change(&mut session, &uri, 2, MESSY);
    let result = format(&mut session, &uri);
    assert_eq!(whole_edit(&result, MESSY), FORMATTED);
}

#[test]
fn a_df_with_a_parse_error_gets_no_edit() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws, "broken.df", 1, BROKEN);
    assert_eq!(format(&mut session, &uri), json!([]));
}

#[test]
fn a_version_that_no_parse_covers_gets_null() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws, "shop.df", 1, MESSY);
    assert!(format(&mut session, &uri).is_array());
    // The parse of this text fails: the model keeps the text before, and no
    // edit made from it fits the text that the editor holds.
    let panics = format!("{MESSY}# OXABL-TEST-PANIC:lsp.df-parse\n");
    change(&mut session, &uri, 2, &panics);
    assert_eq!(format(&mut session, &uri), Value::Null);
}

#[test]
fn range_formatting_of_a_df_document_stays_null() {
    let ws = Workspace::new();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws, "shop.df", 1, MESSY);
    let answer = session.request(
        "textDocument/rangeFormatting",
        json!({"textDocument": {"uri": uri},
               "range": {"start": {"line": 0, "character": 0}, "end": {"line": 2, "character": 0}},
               "options": {"tabSize": 4, "insertSpaces": true}}),
    );
    assert_eq!(answer["result"], Value::Null, "{answer}");
}
