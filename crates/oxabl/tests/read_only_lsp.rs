//! Read-only documents through the real `oxabl lsp` and its daemon: the old side
//! of a diff, which a client opens from another URI scheme (`git:`), gets the
//! semantic tokens, links, outline and folding of the file it shows, and nothing
//! else. The client names the file with `oxabl/readOnlyDocument` before it opens
//! the document (`docs/design/read-only-documents.md`).
//!
//! The text of such a document is analysed as the unsaved text at the path of its
//! file, for one request. It is never that file's buffer: it publishes no
//! diagnostics, and the open buffer of the same path, the workspace pass and the
//! other analyses do not see it.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

use std::path::{Path, PathBuf};
use std::time::Duration;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"diff\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/sports.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"Customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n  FORMAT \">>>>9\"\n\n\
    ADD FIELD \"Name\" OF \"Customer\" AS character\n  FORMAT \"x(30)\"\n\n";

/// The text on the old side of the diff: a table, a field and a variable that
/// the tokens colour, an include reference that links, and a procedure.
const OLD: &str = "{defs.i}\n\
    DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
    FOR EACH Customer NO-LOCK:\n\
    \x20   iCount = iCount + Customer.CustNum.\n\
    END.\n\
    RUN OldProc.\n\
    PROCEDURE OldProc:\n\
    END PROCEDURE.\n";

/// The text of the working tree: other names, and a variable no one reads.
const NEW: &str = "{defs.i}\n\
    DEFINE VARIABLE iFresh AS INTEGER NO-UNDO.\n\
    DEFINE VARIABLE iUnused AS INTEGER NO-UNDO.\n\
    iFresh = 1.\n\
    PROCEDURE NewProc:\n\
    END PROCEDURE.\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new() -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = std::fs::canonicalize(dir.path()).unwrap();
        let files: &[(&str, &str)] = &[
            ("oxabl.toml", CONFIG),
            ("db/sports.df", SCHEMA),
            ("defs.i", "DEFINE VARIABLE gcShared AS CHARACTER NO-UNDO.\n"),
            ("main.p", NEW),
        ];
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace { _dir: dir, root }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

fn capabilities() -> Value {
    json!({
        "textDocument": {"semanticTokens": {
            "requests": {"range": true, "full": {"delta": true}},
            "tokenTypes": [], "tokenModifiers": [], "formats": ["relative"]
        }},
        "workspace": {"semanticTokens": {"refreshSupport": true}}
    })
}

/// The URI the Git extension of VS Code gives the old side of a diff.
fn git_uri(path: &Path) -> String {
    format!("git:{}?%7B%22ref%22%3A%22~%22%7D", path.display())
}

fn announce(session: &mut Session, uri: &str, path: &Path) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "oxabl/readOnlyDocument",
        "params": {"uri": uri, "path": path.display().to_string()}
    }));
}

fn open_uri(session: &mut Session, uri: &str, text: &str) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "abl", "version": 1, "text": text}}
    }));
}

fn close_uri(session: &mut Session, uri: &str) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didClose",
        "params": {"textDocument": {"uri": uri}}
    }));
}

/// Announce and open the read-only document of `path` with `text`.
fn open_read_only(session: &mut Session, path: &Path, text: &str) -> String {
    let uri = git_uri(path);
    announce(session, &uri, path);
    open_uri(session, &uri, text);
    uri
}

#[track_caller]
fn answer(session: &mut Session, method: &str, params: Value) -> Value {
    let answer = session.request(method, params);
    assert!(
        answer.get("error").is_none(),
        "`{method}` failed: {}",
        answer["error"]
    );
    answer["result"].clone()
}

fn tokens(session: &mut Session, uri: &str) -> Value {
    answer(
        session,
        "textDocument/semanticTokens/full",
        json!({"textDocument": {"uri": uri}}),
    )["data"]
        .clone()
}

/// The diagnostics that the server published for `uri`, until `quiet` passes
/// with no message.
fn published_for(session: &Session, uri: &str, quiet: Duration) -> Vec<Value> {
    let mut found = Vec::new();
    while let Some(message) = session.try_next(quiet) {
        if message["method"] == "textDocument/publishDiagnostics" && message["params"]["uri"] == uri
        {
            found.push(message);
        }
    }
    found
}

fn symbol_names(session: &mut Session, query: &str) -> Vec<String> {
    let result = answer(session, "workspace/symbol", json!({"query": query}));
    result
        .as_array()
        .map(|rows| {
            rows.iter()
                .filter_map(|row| row["name"].as_str().map(str::to_string))
                .collect()
        })
        .unwrap_or_default()
}

#[test]
fn a_git_document_has_the_tokens_of_a_file_document_with_the_same_text() {
    let ws = Workspace::new();
    let old = ws.path("old.p");
    std::fs::write(&old, OLD).unwrap();
    let mut session = Session::start_with(&ws.root, capabilities());

    session.open(&old, OLD);
    let of_file = tokens(&mut session, &file_uri(&old));
    assert!(
        of_file.as_array().is_some_and(|data| !data.is_empty()),
        "the file document has tokens: {of_file}"
    );

    // The same text from the other scheme, at the path of a file that is open too.
    let uri = open_read_only(&mut session, &old, OLD);
    assert_eq!(tokens(&mut session, &uri), of_file);
}

#[test]
fn the_tokens_come_from_the_text_of_the_document_not_from_the_buffer_of_its_file() {
    let ws = Workspace::new();
    let main = ws.path("main.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    // The buffer of `main.p` holds the new text; the document holds the old one.
    session.open(&main, NEW);
    let new_tokens = tokens(&mut session, &file_uri(&main));

    let old_file = ws.path("reference.p");
    std::fs::write(&old_file, OLD).unwrap();
    session.open(&old_file, OLD);
    let old_tokens = tokens(&mut session, &file_uri(&old_file));
    assert_ne!(old_tokens, new_tokens);

    let uri = open_read_only(&mut session, &main, OLD);
    assert_eq!(
        tokens(&mut session, &uri),
        old_tokens,
        "the document is analysed as its own text, in the root of its file"
    );
    // The same request for the buffer still gives the new text's tokens.
    assert_eq!(tokens(&mut session, &file_uri(&main)), new_tokens);
}

#[test]
fn a_file_that_is_gone_from_disk_still_has_its_old_side_highlighted() {
    let ws = Workspace::new();
    // No file at this path: a diff of a deleted or renamed file.
    let gone = ws.path("deleted/old.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    let uri = open_read_only(&mut session, &gone, OLD);

    let data = tokens(&mut session, &uri);
    // `iCount` (declaration, two uses), `Customer`, `CustNum`, the `OldProc`
    // call and its declaration: the schema and the include path of the root apply.
    assert_eq!(data.as_array().unwrap().len() / 5, 8, "{data}");
}

#[test]
fn the_links_of_a_read_only_document_come_from_the_root_of_its_file() {
    let ws = Workspace::new();
    let gone = ws.path("deleted/old.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    let uri = open_read_only(&mut session, &gone, OLD);

    let links = answer(
        &mut session,
        "textDocument/documentLink",
        json!({"textDocument": {"uri": uri}}),
    );
    let links = links.as_array().unwrap();
    assert_eq!(links.len(), 1, "{links:?}");
    assert_eq!(links[0]["target"], file_uri(&ws.path("defs.i")));
    assert_eq!(links[0]["range"]["start"]["line"], 0);
}

#[test]
fn the_outline_folding_and_selection_of_a_read_only_document_come_from_its_text() {
    let ws = Workspace::new();
    let main = ws.path("main.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    session.open(&main, NEW);
    let uri = open_read_only(&mut session, &main, OLD);

    let symbols = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": uri}}),
    );
    let names: Vec<&str> = symbols
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|symbol| symbol["name"].as_str())
        .collect();
    assert!(names.contains(&"OldProc"), "{names:?}");
    assert!(!names.contains(&"NewProc"), "{names:?}");

    let folds = answer(
        &mut session,
        "textDocument/foldingRange",
        json!({"textDocument": {"uri": uri}}),
    );
    assert!(
        folds
            .as_array()
            .unwrap()
            .iter()
            .any(|fold| fold["startLine"] == 2),
        "the FOR EACH block of the old text folds: {folds}"
    );

    let selections = answer(
        &mut session,
        "textDocument/selectionRange",
        json!({"textDocument": {"uri": uri}, "positions": [{"line": 3, "character": 8}]}),
    );
    assert_eq!(selections.as_array().unwrap().len(), 1, "{selections}");
}

#[test]
fn a_read_only_document_publishes_no_diagnostics_and_changes_nothing_of_its_file() {
    let ws = Workspace::new();
    let main = ws.path("main.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    session.open(&main, NEW);
    let file = file_uri(&main);
    let before = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == file
    });
    let tokens_before = tokens(&mut session, &file);
    let symbols_before = answer(
        &mut session,
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": file}}),
    );

    // A text that is full of problems: a parse error and a variable no one reads.
    let broken = "DEFINE VARIABLE iNever AS INTEGER NO-UNDO.\nDEFINE DEFINE VARIABLE.\nRUN OldProc.\n\
        PROCEDURE OldProc:\nEND PROCEDURE.\n";
    let uri = open_read_only(&mut session, &main, broken);
    assert!(tokens(&mut session, &uri).is_array());
    assert_eq!(
        published_for(&session, &uri, Duration::from_millis(800)),
        Vec::<Value>::new(),
        "no diagnostics for a read-only document"
    );
    // Closing and opening it again changes nothing either.
    close_uri(&mut session, &uri);
    let reopened = open_read_only(&mut session, &main, broken);
    assert!(tokens(&mut session, &reopened).is_array());
    close_uri(&mut session, &reopened);
    assert_eq!(
        published_for(&session, &uri, Duration::from_millis(300)),
        Vec::<Value>::new(),
        "no diagnostics, not even the empty list a close clears"
    );
    assert_eq!(tokens(&mut session, &file), tokens_before);
    assert_eq!(
        answer(
            &mut session,
            "textDocument/documentSymbol",
            json!({"textDocument": {"uri": file}}),
        ),
        symbols_before
    );
    // The workspace pass reads the open buffer of the file, never the document.
    assert_eq!(symbol_names(&mut session, "NewProc"), ["NewProc"]);
    assert_eq!(symbol_names(&mut session, "OldProc"), Vec::<String>::new());
    // A second round of diagnostics for the buffer is what the first was.
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {"textDocument": {"uri": file, "version": 2},
                   "contentChanges": [{"text": NEW}]}
    }));
    let again = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == file
    });
    assert_eq!(
        again["params"]["diagnostics"],
        before["params"]["diagnostics"]
    );
}

#[test]
fn an_open_buffer_is_not_replaced_by_the_announcement_of_its_uri() {
    let ws = Workspace::new();
    let main = ws.path("main.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    session.open(&main, NEW);
    let file = file_uri(&main);
    let tokens_before = tokens(&mut session, &file);

    // A client that names a `file:` URI read-only is wrong: the buffer stays a
    // buffer, so an edit of it is analysed and its diagnostics are published.
    announce(&mut session, &file, &main);
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {"textDocument": {"uri": file, "version": 2},
                   "contentChanges": [{"text": OLD}]}
    }));
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics"
            && m["params"]["uri"] == file
            && m["params"]["version"] == 2
    });
    assert!(published["params"]["diagnostics"].is_array());
    assert_ne!(tokens(&mut session, &file), tokens_before);
}

#[test]
fn every_other_request_about_a_read_only_document_is_answered_with_null() {
    let ws = Workspace::new();
    let main = ws.path("main.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    let uri = open_read_only(&mut session, &main, OLD);

    let here = json!({"line": 3, "character": 8});
    let at = json!({"textDocument": {"uri": uri}, "position": here});
    let whole = json!({"textDocument": {"uri": uri}});
    let range = json!({"start": {"line": 0, "character": 0}, "end": {"line": 4, "character": 0}});
    let asks: Vec<(&str, Value)> = vec![
        ("textDocument/hover", at.clone()),
        ("textDocument/definition", at.clone()),
        ("textDocument/documentHighlight", at.clone()),
        ("textDocument/completion", at.clone()),
        ("textDocument/signatureHelp", at.clone()),
        ("textDocument/references", {
            let mut params = at.clone();
            params["context"] = json!({"includeDeclaration": true});
            params
        }),
        ("textDocument/formatting", {
            let mut params = whole.clone();
            params["options"] = json!({"tabSize": 4, "insertSpaces": true});
            params
        }),
        ("textDocument/codeLens", whole.clone()),
        (
            "textDocument/codeAction",
            json!({"textDocument": {"uri": uri}, "range": range, "context": {"diagnostics": []}}),
        ),
        (
            "textDocument/inlayHint",
            json!({"textDocument": {"uri": uri}, "range": range}),
        ),
        ("textDocument/prepareCallHierarchy", at.clone()),
    ];
    for (method, params) in asks {
        let answer = session.request(method, params);
        assert_eq!(
            answer["result"],
            Value::Null,
            "`{method}` of a read-only document gives null: {answer}"
        );
        assert!(answer.get("error").is_none(), "`{method}`: {answer}");
    }
}

#[test]
fn a_document_that_nobody_announced_is_still_an_ordinary_buffer() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let uri = "untitled:Untitled-1";
    open_uri(&mut session, uri, "DEFINE DEFINE VARIABLE.\n");
    let published = session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == uri
    });
    assert!(
        !published["params"]["diagnostics"]
            .as_array()
            .unwrap()
            .is_empty(),
        "{published}"
    );
}

#[test]
fn a_document_outside_the_root_is_read_only_and_not_served() {
    let ws = Workspace::new();
    let outside = tempfile::tempdir().unwrap();
    let elsewhere = std::fs::canonicalize(outside.path())
        .unwrap()
        .join("other.p");
    let mut session = Session::start_with(&ws.root, capabilities());
    let uri = open_read_only(&mut session, &elsewhere, OLD);
    let result = answer(
        &mut session,
        "textDocument/semanticTokens/full",
        json!({"textDocument": {"uri": uri}}),
    );
    assert_eq!(result, Value::Null, "not served outside the workspace");
    assert_eq!(
        published_for(&session, &uri, Duration::from_millis(500)),
        Vec::<Value>::new()
    );
    // The same name inside the root is served.
    let inside = ws.path("inside.p");
    let served = open_read_only(&mut session, &inside, OLD);
    assert!(tokens(&mut session, &served).is_array());
}

#[test]
fn only_a_bounded_number_of_read_only_documents_are_served() {
    let ws = Workspace::new();
    let mut session = Session::start_with(&ws.root, capabilities());
    let mut uris = Vec::new();
    for revision in 0..34 {
        let path = ws.path("main.p");
        let uri = format!("git:{}?%7B%22ref%22%3A%22r{revision}%22%7D", path.display());
        announce(&mut session, &uri, &path);
        open_uri(&mut session, &uri, OLD);
        uris.push(uri);
    }
    let newest = tokens(&mut session, uris.last().unwrap());
    assert!(
        newest.as_array().is_some_and(|data| !data.is_empty()),
        "{newest}"
    );
    let oldest = answer(
        &mut session,
        "textDocument/semanticTokens/full",
        json!({"textDocument": {"uri": uris[0]}}),
    );
    assert_eq!(
        oldest,
        Value::Null,
        "the oldest document is no longer served"
    );
    // The 32nd from the end is the last one that is served.
    assert!(tokens(&mut session, &uris[2]).is_array());
    assert_eq!(
        answer(
            &mut session,
            "textDocument/semanticTokens/full",
            json!({"textDocument": {"uri": uris[1]}}),
        ),
        Value::Null
    );
}
