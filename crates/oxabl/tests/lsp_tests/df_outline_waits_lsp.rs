//! The answers about a large `.df` document are bounded and built off the loop of
//! the server, through the real `oxabl lsp` (`docs/design/df-documents.md`, "The
//! tree").
//!
//! A schema dump of a large database has hundreds of thousands of lines, and an
//! editor asks for the outline, the folds and the semantic tokens after each edit.
//! The loop that handles every message must only hand over what the parse worker
//! built, so a request for another document never waits for the cost of the
//! document. A test build says which thread built each answer.

use crate::session;

use serde_json::{Value, json};
use session::{Session, file_uri};

/// The tables of the large document: about 100,000 lines, which hold 17,000
/// symbols. That is over the bound of the outline.
const TABLES: usize = 1200;

/// The `rangeLimit` that the client sends, as VS Code does.
const RANGE_LIMIT: usize = 5000;

/// A schema dump: `tables` tables with ten fields and three indexes each.
fn schema(tables: usize) -> String {
    // The marker makes a test build say which thread built each answer.
    let mut text = String::from("/* OXABL-TEST-COUNT:lsp.df-parse */\n");
    for table in 0..tables {
        text.push_str(&format!(
            "ADD TABLE \"t{table}\"\n  AREA \"Data\"\n  DESCRIPTION \"table {table}\"\n  \
             DUMP-NAME \"t{table}\"\n\n"
        ));
        for field in 0..10 {
            text.push_str(&format!(
                "ADD FIELD \"f{field}\" OF \"t{table}\" AS character\n  FORMAT \"x(20)\"\n  \
                 INITIAL \"\"\n  POSITION {}\n  ORDER {}\n\n",
                field + 2,
                (field + 1) * 10
            ));
        }
        for index in 0..3 {
            text.push_str(&format!(
                "ADD INDEX \"i{index}\" ON \"t{table}\"\n  AREA \"Index\"\n  \
                 INDEX-FIELD \"f{index}\" ASCENDING\n\n"
            ));
        }
    }
    text.push_str(".\nPSC\ncpstream=UTF-8\n.\n0000000100\n");
    text
}

/// The client of VS Code: a tree outline, a folding limit and semantic tokens.
fn capabilities() -> Value {
    json!({"textDocument": {
        "documentSymbol": {"hierarchicalDocumentSymbolSupport": true},
        "foldingRange": {"rangeLimit": RANGE_LIMIT},
        "semanticTokens": {
            "requests": {"range": true, "full": {"delta": true}},
            "tokenTypes": [], "tokenModifiers": [], "formats": ["relative"]
        }
    }})
}

struct Setup {
    _dir: tempfile::TempDir,
    session: Session,
    big: std::path::PathBuf,
}

/// A session with the large `.df` open and parsed: its first outline is answered.
fn setup(tables: usize) -> Setup {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    std::fs::write(root.join("oxabl.toml"), "[workspace]\nname = \"waits\"\n").unwrap();
    let big = root.join("big.df");
    let mut session = Session::start_with(&root, capabilities());
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {
            "uri": file_uri(&big), "languageId": "df", "version": 1, "text": schema(tables)
        }}
    }));
    // The first request waits for the first parse.
    let first = session.request(
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": file_uri(&big)}}),
    );
    assert!(first["result"].is_array(), "{first}");
    Setup {
        _dir: dir,
        session,
        big,
    }
}

/// What the three requests of an editor for one `.df` document answered.
struct DfAnswers {
    outline: Value,
    folds: Value,
    tokens: Value,
}

/// Send the requests that an editor sends for `big` after each edit (the outline,
/// the folds and the semantic tokens).
fn editor_requests(session: &mut Session, big: &std::path::Path) -> DfAnswers {
    let params = || json!({"textDocument": {"uri": file_uri(big)}});
    let [outline, folds, tokens] = [
        "textDocument/documentSymbol",
        "textDocument/foldingRange",
        "textDocument/semanticTokens/full",
    ]
    .map(|method| session.request(method, params())["result"].clone());
    DfAnswers {
        outline,
        folds,
        tokens,
    }
}

/// Each tree and answer was built by a worker of the server, and none by its loop.
fn assert_built_off_the_loop(session: &Session) {
    let stderr = session.stderr();
    let built: Vec<&str> = stderr
        .lines()
        .filter(|line| line.contains(" built on thread "))
        .collect();
    assert!(!built.is_empty(), "{stderr}");
    for line in built {
        let worker = if line.contains("df answer built") {
            "oxabl-df-answer"
        } else {
            "oxabl-df-parse"
        };
        assert!(
            line.ends_with(&format!(" built on thread {worker}")),
            "{line}"
        );
    }
}

#[test]
fn the_answers_about_a_large_df_are_bounded_and_built_off_the_loop() {
    let Setup {
        mut session,
        big,
        _dir,
    } = setup(TABLES);

    let answers = editor_requests(&mut session, &big);
    let outline = answers.outline;
    // Over the bound the answer holds the tables, with no children.
    let tables = outline.as_array().expect("the outline is answered");
    assert_eq!(tables.len(), TABLES, "{}", tables.len());
    assert!(tables.iter().all(|table| table.get("children").is_none()));
    assert_eq!(tables[0]["detail"], json!("outline limit reached"));
    // The folds stop at the limit of the client, and the tokens are all there.
    let folds = answers.folds.as_array().expect("the folds are answered");
    assert_eq!(folds.len(), RANGE_LIMIT);
    let data = answers.tokens["data"]
        .as_array()
        .expect("the tokens are answered");
    assert!(data.len() > TABLES * 5, "{}", data.len());
    assert_built_off_the_loop(&session);
}

/// One line for each tree and each answer: the test build says which thread built
/// each of them, and which thread copied each answer for its request.
#[test]
fn the_answers_are_built_by_the_parse_worker_and_not_on_the_loop() {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    std::fs::write(root.join("oxabl.toml"), "[workspace]\nname = \"waits\"\n").unwrap();
    let mut session = Session::start_with(&root, capabilities());
    let uri = file_uri(&root.join("counted.df"));
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {
            "uri": uri, "languageId": "df", "version": 1,
            "text": "ADD TABLE \"t\" /* OXABL-TEST-COUNT:lsp.df-parse */\n  AREA \"Data\"\n"
        }}
    }));
    for method in [
        "textDocument/documentSymbol",
        "textDocument/foldingRange",
        "textDocument/semanticTokens/full",
    ] {
        let answer = session.request(method, json!({"textDocument": {"uri": uri}}));
        assert!(!answer["result"].is_null(), "{method}: {answer}");
    }
    let mut lines: Vec<String> = session
        .stderr()
        .lines()
        .filter(|line| line.contains(" built on thread "))
        .map(str::to_string)
        .collect();
    lines.sort();
    assert_eq!(
        lines,
        [
            "oxabl-test: df answer built on thread oxabl-df-answer",
            "oxabl-test: df answer built on thread oxabl-df-answer",
            "oxabl-test: df answer built on thread oxabl-df-answer",
            "oxabl-test: df folds built on thread oxabl-df-parse",
            "oxabl-test: df outline built on thread oxabl-df-parse",
            "oxabl-test: df tokens built on thread oxabl-df-parse",
        ],
        "{}",
        session.stderr()
    );
}

#[test]
fn the_same_holds_right_after_an_edit_of_the_large_df() {
    let Setup {
        mut session,
        big,
        _dir,
    } = setup(TABLES);

    // The model is of the text before the edit while the new text is parsed.
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": file_uri(&big), "version": 2},
            "contentChanges": [{
                "range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}},
                "text": "\n"
            }]
        }
    }));
    let outline = editor_requests(&mut session, &big).outline;
    assert!(outline.is_array(), "the outline is answered: {outline}");
    assert_built_off_the_loop(&session);
}
