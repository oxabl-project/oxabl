//! The answers about a large `.df` document never make the server stop answering
//! requests for other documents, through the real `oxabl lsp`
//! (`docs/design/df-documents.md`, "The tree").
//!
//! A schema dump of a large database has hundreds of thousands of lines, and an
//! editor asks for the outline, the folds and the semantic tokens after each edit.
//! The loop that handles every message must only hand over what the parse worker
//! built, so an ABL request of the session never waits for the cost of the document. The
//! timing tests send the three requests and then a cheap request for an ABL buffer.
//! The text is real, and no test marker holds anything: only the real cost shows
//! whether the answers are built off that loop. The thread test reads which thread
//! built each answer.

use crate::session;

use std::path::Path;
use std::sync::{Mutex, MutexGuard};
use std::time::{Duration, Instant};

use serde_json::{Value, json};
use session::{Session, file_uri};

/// The tables of the large document: about 100,000 lines, which hold 17,000
/// symbols. That is over the bound of the outline.
const TABLES: usize = 1200;

/// The longest the ABL request may take. The answer for the whole outline takes
/// several times as long in a test build when it is built on the loop.
const LIMIT: Duration = Duration::from_millis(500);

/// The `rangeLimit` that the client sends, as VS Code does.
const RANGE_LIMIT: usize = 5000;

const SMALL: &str = "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n";

/// A schema dump: `tables` tables with ten fields and three indexes each.
fn schema(tables: usize) -> String {
    let mut text = String::new();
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
    small: std::path::PathBuf,
    big: std::path::PathBuf,
}

/// A session with `small.p` open and answered, and the large `.df` open and
/// parsed: its first outline is answered.
fn setup(tables: usize) -> Setup {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    std::fs::write(root.join("oxabl.toml"), "[workspace]\nname = \"waits\"\n").unwrap();
    let small = root.join("small.p");
    let big = root.join("big.df");
    std::fs::write(&small, SMALL).unwrap();
    let mut session = Session::start_with(&root, capabilities());
    session.open(&small, SMALL);
    probe(&mut session, &small);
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
        small,
        big,
    }
}

/// The time of one request for `file`, which is cheap to answer.
fn probe(session: &mut Session, file: &Path) -> Duration {
    let start = Instant::now();
    let answer = session.request(
        "textDocument/foldingRange",
        json!({"textDocument": {"uri": file_uri(file)}}),
    );
    assert!(answer.get("result").is_some(), "the answer: {answer}");
    start.elapsed()
}

/// The tests time requests and each one loads the machine, so they run one at a
/// time. `cargo test` runs them in one process, and this lock orders them; under
/// `cargo nextest` each test is a process, and the test group `timing-waits` of
/// `.config/nextest.toml` orders them.
static ONE_AT_A_TIME: Mutex<()> = Mutex::new(());

fn serial() -> MutexGuard<'static, ()> {
    ONE_AT_A_TIME.lock().unwrap_or_else(|e| e.into_inner())
}

/// What the three requests of an editor for one `.df` document answered.
struct DfAnswers {
    outline: Value,
    folds: Value,
    tokens: Value,
}

/// Send the requests that an editor sends for `big` after each edit (the outline,
/// the folds and the semantic tokens), then the request for `small`. Gives the
/// time from the send until the answer for `small` arrives, and the three answers.
fn requests_then_probe(session: &mut Session, big: &Path, small: &Path) -> (Duration, DfAnswers) {
    let methods = [
        "textDocument/documentSymbol",
        "textDocument/foldingRange",
        "textDocument/semanticTokens/full",
    ];
    let ids = methods.map(|_| session.next_request_id());
    let probe_id = session.next_request_id();
    let started = Instant::now();
    for (id, method) in ids.iter().zip(methods) {
        session.send(json!({
            "jsonrpc": "2.0", "id": id, "method": method,
            "params": {"textDocument": {"uri": file_uri(big)}}
        }));
    }
    session.send(json!({
        "jsonrpc": "2.0", "id": probe_id, "method": "textDocument/foldingRange",
        "params": {"textDocument": {"uri": file_uri(small)}}
    }));
    let mut answers: Vec<Option<Value>> = vec![None; ids.len()];
    session.wait_for(|m| {
        if let Some(at) = ids.iter().position(|id| m["id"] == json!(id)) {
            answers[at] = Some(m["result"].clone());
        }
        m["id"] == json!(probe_id)
    });
    let took = started.elapsed();
    let [outline, folds, tokens] = [0, 1, 2].map(|at| {
        answers[at].take().unwrap_or_else(|| {
            let id = ids[at];
            session.wait_for(|m| m["id"] == json!(id))["result"].clone()
        })
    });
    (
        took,
        DfAnswers {
            outline,
            folds,
            tokens,
        },
    )
}

#[test]
fn a_request_for_an_abl_buffer_after_the_outline_of_a_large_df_is_answered_at_once() {
    let _serial = serial();
    let Setup {
        mut session,
        small,
        big,
        _dir,
    } = setup(TABLES);

    let (took, answers) = requests_then_probe(&mut session, &big, &small);
    eprintln!("the request took {took:?}");
    assert!(
        took < LIMIT,
        "a request for an ABL buffer waited {took:?} for the answers about a .df"
    );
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
}

/// The timing tests cannot tell the answers that are built on the worker from ones
/// that are built on the loop when the bounds keep the answers small, so the test
/// build says which thread built each of them, and which thread copied each
/// answer for its request.
#[test]
fn the_answers_are_built_by_the_parse_worker_and_not_on_the_loop() {
    let _serial = serial();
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
    let _serial = serial();
    let Setup {
        mut session,
        small,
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
    let (took, answers) = requests_then_probe(&mut session, &big, &small);
    eprintln!("the request took {took:?}");
    assert!(
        took < LIMIT,
        "a request for an ABL buffer waited {took:?} for the answers about a .df"
    );
    let outline = answers.outline;
    assert!(outline.is_array(), "the outline is answered: {outline}");
}
