//! The workspace pass after an edit that keeps the tokens of a file, through
//! the real `oxabl lsp` and its daemon (`docs/design/workspace-pass.md`,
//! "Token-equal edits"): an edit of the comments or the white space of an
//! include analyses no includer, an edit of one token analyses each of them,
//! and every answer is the answer of a new daemon on the same text.
//!
//! A test build of the daemon writes one line to stderr for each pass when
//! `OXABL_TEST_PASS_COUNTS` is set: `oxabl-test: workspace pass analysed <n>
//! of <m> files, ...`.

use crate::session;

use std::collections::BTreeMap;
use std::path::PathBuf;

use serde_json::{Value, json};
use session::{Launch, Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"cutoff\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

const HOT: &str = "/* The procedures of the hot include. */\n\
    PROCEDURE fromHot:\n\
    \x20   MESSAGE \"hot\".\n\
    END PROCEDURE.\n";

/// The files that include `inc/hot.i`.
const INCLUDERS: usize = 5;

/// Files that name nothing of the others.
const FILLERS: usize = 20;

const UTIL: &str = "/* A program that others run. */\n\
    PROCEDURE doWork:\n\
    END PROCEDURE.\n";

const CALLER: &str = "RUN lib/util.p.\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
    /// The text of each file, as the open buffers hold it.
    texts: BTreeMap<String, String>,
}

impl Workspace {
    /// The workspace, with the files `extra` added and `oxabl.toml` replaced
    /// by `config`.
    fn with(config: &str, extra: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::Builder::new().prefix("tc-").tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        let mut texts = BTreeMap::new();
        texts.insert("inc/hot.i".to_string(), HOT.to_string());
        texts.insert("lib/util.p".to_string(), UTIL.to_string());
        texts.insert("caller.p".to_string(), CALLER.to_string());
        for n in 0..INCLUDERS {
            texts.insert(
                format!("u{n}.p"),
                format!("{{inc/hot.i}}\nDEFINE VARIABLE v{n} AS INTEGER NO-UNDO.\nRUN fromHot.\n"),
            );
        }
        for (name, text) in extra {
            texts.insert((*name).to_string(), (*text).to_string());
        }
        let write = |name: &str, text: &str| {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        };
        write("oxabl.toml", config);
        for (name, text) in &texts {
            write(name, text);
        }
        for n in 0..FILLERS {
            write(
                &format!("filler/f{n}.p"),
                &format!("DEFINE VARIABLE i{n} AS INTEGER NO-UNDO.\ni{n} = {n}.\n"),
            );
        }
        Workspace {
            _dir: dir,
            root,
            texts,
        }
    }

    fn new() -> Workspace {
        Workspace::with(CONFIG, &[])
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }

    fn open_names(&self) -> Vec<String> {
        self.texts.keys().cloned().collect()
    }
}

fn start(ws: &Workspace) -> Session {
    let params = json!({
        "capabilities": {
            "textDocument": {"codeLens": {"dynamicRegistration": false}},
            "workspace": {"codeLens": {"refreshSupport": true}}
        },
        "initializationOptions": {"referenceLenses": {"enable": true}}
    });
    let launch = Launch {
        env: &[("OXABL_TEST_PASS_COUNTS", "1")],
        ..Launch::default()
    };
    let (session, _) = Session::launch_with(&ws.root, params, launch, |_| {}).await_initialize();
    session
}

/// A session with every file of `ws` open, with the text of its buffer.
fn open_all(ws: &Workspace) -> Session {
    let mut session = start(ws);
    for (name, text) in &ws.texts {
        session.open(&ws.path(name), text);
    }
    session
}

/// How many files each pass that the daemon of `session` ran so far analysed.
fn analysed(session: &Session) -> Vec<usize> {
    session
        .stderr()
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: workspace pass analysed "))
        .map(|rest| rest.split_whitespace().next().unwrap().parse().unwrap())
        .collect()
}

fn position(ws: &Workspace, name: &str, needle: &str) -> Value {
    let text = &ws.texts[name];
    let at = text
        .find(needle)
        .unwrap_or_else(|| panic!("no `{needle}` in {name}"))
        + 1;
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    let line = text[..at].matches('\n').count();
    let character = text[line_start..at].encode_utf16().count();
    json!({
        "textDocument": {"uri": file_uri(&ws.path(name))},
        "position": {"line": line, "character": character}
    })
}

fn sorted(value: &Value) -> Value {
    match value.as_array() {
        Some(items) => {
            let mut items = items.clone();
            items.sort_by_key(|item| item.to_string());
            Value::Array(items)
        }
        None => value.clone(),
    }
}

#[track_caller]
fn ok(session: &mut Session, method: &str, params: Value) -> Value {
    let answer = session.request(method, params);
    assert!(answer.get("error").is_none(), "{method} gave {answer}");
    answer["result"].clone()
}

/// The references, the incoming calls, the workspace symbols and the lens
/// titles of the open files `open`.
fn answers(session: &mut Session, ws: &Workspace, open: &[String]) -> BTreeMap<String, Value> {
    let mut found = BTreeMap::new();
    for (name, needle) in [
        ("u0.p", "fromHot."),
        ("inc/hot.i", "fromHot:"),
        ("lib/util.p", "doWork"),
    ] {
        if !open.iter().any(|o| o == name) {
            continue;
        }
        let mut params = position(ws, name, needle);
        params["context"] = json!({"includeDeclaration": true});
        let refs = ok(session, "textDocument/references", params);
        found.insert(format!("references {name} {needle}"), sorted(&refs));
    }
    if open.iter().any(|o| o == "inc/hot.i") {
        let items = ok(
            session,
            "textDocument/prepareCallHierarchy",
            position(ws, "inc/hot.i", "fromHot:"),
        );
        for item in items.as_array().cloned().unwrap_or_default() {
            let incoming = ok(
                session,
                "callHierarchy/incomingCalls",
                json!({"item": item}),
            );
            found.insert("incoming fromHot".to_string(), sorted(&incoming));
        }
    }
    let symbols = ok(session, "workspace/symbol", json!({"query": ""}));
    found.insert("symbols".to_string(), sorted(&symbols));
    for name in open {
        let lenses = ok(
            session,
            "textDocument/codeLens",
            json!({"textDocument": {"uri": file_uri(&ws.path(name))}}),
        );
        let mut titles = Vec::new();
        for lens in lenses.as_array().cloned().unwrap_or_default() {
            let resolved = ok(session, "codeLens/resolve", lens);
            titles.push(json!([resolved["range"], resolved["command"]["title"]]));
        }
        found.insert(format!("lenses {name}"), Value::Array(titles));
    }
    found
}

/// The answers of a new daemon with the same buffers open.
fn fresh_answers(ws: &Workspace) -> BTreeMap<String, Value> {
    let mut fresh = open_all(ws);
    answers(&mut fresh, ws, &ws.open_names())
}

/// Replace the text of the open `name` in `session` and in `ws`.
fn edit(session: &mut Session, ws: &mut Workspace, name: &str, text: String, version: u64) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": file_uri(&ws.path(name)), "version": version},
            "contentChanges": [{"text": text}]
        }
    }));
    ws.texts.insert(name.to_string(), text);
}

/// Edit `name` with `text`, ask every answer, and give how many files the
/// passes since the edit analysed. The answers must be those of a new daemon.
#[track_caller]
fn edit_and_count(
    session: &mut Session,
    ws: &mut Workspace,
    name: &str,
    text: String,
    version: u64,
    what: &str,
) -> usize {
    let seen = analysed(session).len();
    edit(session, ws, name, text, version);
    let edited = answers(session, ws, &ws.open_names());
    let runs = analysed(session);
    assert!(runs.len() > seen, "{what} ran a pass: {runs:?}");
    assert_eq!(
        edited,
        fresh_answers(ws),
        "after {what}, an answer differs from a new daemon"
    );
    runs[seen..].iter().sum()
}

/// A comment edit of the hot include.
fn hot_comment(ws: &Workspace) -> String {
    ws.texts["inc/hot.i"].replace("hot include", "include that many files read")
}

#[test]
fn a_comment_or_white_space_edit_of_an_include_analyses_no_includer() {
    let mut ws = Workspace::new();
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let text = hot_comment(&ws);
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/hot.i",
        text,
        2,
        "a comment edit",
    );
    assert_eq!(
        count, 0,
        "a comment edit of an include analyses no includer"
    );

    // The column of `fromHot` moves; no line does.
    let text = ws.texts["inc/hot.i"].replace("PROCEDURE fromHot:", "PROCEDURE   fromHot:");
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/hot.i",
        text,
        3,
        "a white-space edit",
    );
    assert_eq!(
        count, 0,
        "a white-space edit of an include analyses no includer"
    );

    // A comment line after the last statement.
    let text = format!("{}/* the end */\n", ws.texts["inc/hot.i"]);
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/hot.i",
        text,
        4,
        "a comment line",
    );
    assert_eq!(count, 0, "a comment line at the end analyses no includer");
}

#[test]
fn a_comment_edit_of_an_include_on_disk_analyses_no_includer() {
    let mut ws = Workspace::new();
    let mut session = start(&ws);
    session.open(&ws.path("u0.p"), &ws.texts["u0.p"]);
    let open = vec!["u0.p".to_string()];
    let _ = answers(&mut session, &ws, &open);
    let seen = analysed(&session).len();

    let text = hot_comment(&ws);
    std::fs::write(ws.path("inc/hot.i"), &text).unwrap();
    ws.texts.insert("inc/hot.i".to_string(), text);
    let edited = answers(&mut session, &ws, &open);
    let runs = analysed(&session);
    assert!(
        runs.len() > seen,
        "the write made the index stale: {runs:?}"
    );
    assert_eq!(runs[seen..].iter().sum::<usize>(), 0, "{runs:?}");

    let mut fresh = start(&ws);
    fresh.open(&ws.path("u0.p"), &ws.texts["u0.p"]);
    assert_eq!(edited, answers(&mut fresh, &ws, &open));
}

#[test]
fn an_edit_of_one_token_of_an_include_analyses_every_includer() {
    let mut ws = Workspace::new();
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let text = ws.texts["inc/hot.i"].replace("\"hot\"", "\"warm\"");
    let count = edit_and_count(&mut session, &mut ws, "inc/hot.i", text, 2, "a token edit");
    assert_eq!(count, INCLUDERS, "a token edit analyses each includer");

    // A comment that now spans a line end moves the lines after it.
    let text = ws.texts["inc/hot.i"].replace("hot include. */", "hot\ninclude. */");
    let count = edit_and_count(&mut session, &mut ws, "inc/hot.i", text, 3, "a line end");
    assert_eq!(
        count, INCLUDERS,
        "a line end in a comment analyses each includer"
    );

    // The tokens of the first text, with another comment: the pass compares
    // with the tokens of the text it read last, not of the first one.
    let text = HOT.replace("hot include", "include that many files read");
    let count = edit_and_count(&mut session, &mut ws, "inc/hot.i", text, 4, "a return");
    assert_eq!(
        count, INCLUDERS,
        "a return to the first tokens analyses each includer"
    );
}

#[test]
fn a_comment_edit_of_a_program_analyses_the_program_and_not_its_callers() {
    let mut ws = Workspace::new();
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let text = UTIL.replace("others run", "other programs run");
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "lib/util.p",
        text,
        2,
        "a comment edit",
    );
    assert_eq!(count, 1, "the edited program alone is analysed again");

    // The symbol row of `doWork` moves, and moves back: the pass must know
    // that it read the second text, or the return looks like no change.
    let text = UTIL.replace("PROCEDURE doWork", "PROCEDURE   doWork");
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "lib/util.p",
        text,
        3,
        "a white-space edit",
    );
    assert_eq!(count, 1, "the edited program alone is analysed again");
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "lib/util.p",
        UTIL.to_string(),
        4,
        "a return",
    );
    assert_eq!(count, 1, "the program is analysed for its first text again");
}

#[test]
fn an_includer_that_reads_a_file_with_no_token_hash_is_analysed_again() {
    // `{&LINE-NUMBER}` reads the lines of the text, so the file has no token
    // hash, and its part may depend on the bytes of what it reads.
    let lined = "{inc/hot.i}\nRUN fromHot.\nMESSAGE {&LINE-NUMBER}.\n";
    let mut ws = Workspace::with(CONFIG, &[("lined.p", lined)]);
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let text = hot_comment(&ws);
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/hot.i",
        text,
        2,
        "a comment edit",
    );
    assert_eq!(count, 1, "only the includer with no token hash is analysed");
}

/// A program that reads `inc/q.i` through `root`, which `edit` of the include
/// changes in text that the program holds; the program is analysed again and
/// every answer is that of a new daemon.
#[track_caller]
fn assert_reader_analysed_again(root: &str, before: &str, after: &str) {
    let mut ws = Workspace::with(CONFIG, &[("str.p", root), ("inc/q.i", before)]);
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/q.i",
        after.to_string(),
        2,
        "an edit of the include",
    );
    assert_eq!(count, 1, "only the program that reads it is analysed");
}

const STRING_OF_DEFINE: &str = "DEFINE VARIABLE x AS CHARACTER NO-UNDO.\n\
    &SCOPED-DEFINE v {inc/q.i}\nx = \"{&v}\".\nRUN lib/util.p.\nMESSAGE x.\n";

#[test]
fn a_comment_in_an_include_that_a_define_puts_in_a_string_analyses_the_reader() {
    assert_reader_analysed_again(STRING_OF_DEFINE, "a /* x */ b\n", "a /* \" */ b\n");
}

#[test]
fn white_space_in_an_include_that_a_define_puts_in_a_string_analyses_the_reader() {
    assert_reader_analysed_again(STRING_OF_DEFINE, "a b\n", "a  b\n");
}

#[test]
fn an_include_with_no_token_hash_analyses_every_includer() {
    let mut ws = Workspace::new();
    let text = ws.texts["inc/hot.i"].replace("*/", "line-number */");
    std::fs::write(ws.path("inc/hot.i"), &text).unwrap();
    ws.texts.insert("inc/hot.i".to_string(), text);
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let text = ws.texts["inc/hot.i"].replace("hot include", "include");
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/hot.i",
        text,
        2,
        "a comment edit",
    );
    assert_eq!(
        count, INCLUDERS,
        "an include with no token hash keeps no includer"
    );
}

#[test]
fn an_includer_that_reads_a_file_with_a_quote_in_its_path_is_analysed_again() {
    // `{&FILE-NAME}` of that file could open a string where it lands.
    let mut ws = Workspace::with(
        CONFIG,
        &[
            ("lib/it's.p", "MESSAGE 1.\n"),
            (
                "quoted.p",
                "{inc/hot.i}\nRUN fromHot.\nRUN \"lib/it's.p\".\n",
            ),
        ],
    );
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let text = hot_comment(&ws);
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/hot.i",
        text,
        2,
        "a comment edit",
    );
    assert_eq!(
        count, 1,
        "only the includer that reads the quoted path is analysed"
    );
}

#[test]
fn a_predefined_name_with_a_quote_keeps_no_includer() {
    let config = format!("{CONFIG}[workspace.preprocessor]\nopsys = \"UN'X\"\n");
    let mut ws = Workspace::with(&config, &[]);
    let mut session = open_all(&ws);
    let _ = answers(&mut session, &ws, &ws.open_names());

    let text = hot_comment(&ws);
    let count = edit_and_count(
        &mut session,
        &mut ws,
        "inc/hot.i",
        text,
        2,
        "a comment edit",
    );
    assert_eq!(
        count, INCLUDERS,
        "a value that could open a string keeps no includer"
    );
}

const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n.\n";

const RD: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Region.\n";

/// The `Region` usage rows of a session, with the place of each.
fn region_rows(session: &mut Session) -> Value {
    let answer = ok(
        session,
        "oxabl/fieldUsage",
        json!({"table": "customer", "field": "Region"}),
    );
    sorted(&answer["rows"])
}

#[test]
fn an_includer_with_a_usage_row_in_the_edited_include_is_analysed_again() {
    let config = format!("{CONFIG}[workspace.schema]\nfiles = [\"schema.df\"]\n");
    let mut ws = Workspace::with(
        &config,
        &[
            ("inc/rd.i", RD),
            ("reader.p", "{inc/rd.i}\n"),
            ("other.p", "{inc/rd.i}\nFIND FIRST customer NO-LOCK.\n"),
        ],
    );
    std::fs::write(ws.path("schema.df"), DF).unwrap();
    let mut session = start(&ws);
    let before = region_rows(&mut session);
    assert_eq!(before.as_array().map(Vec::len), Some(2), "{before:#}");
    let seen = analysed(&session).len();

    // The column of `customer.Region` in the include moves.
    let text = RD.replace("DISPLAY customer", "DISPLAY   customer");
    std::fs::write(ws.path("inc/rd.i"), &text).unwrap();
    ws.texts.insert("inc/rd.i".to_string(), text);
    let after = region_rows(&mut session);
    let runs = analysed(&session);
    assert!(runs.len() > seen, "the write made the pass stale: {runs:?}");
    assert_eq!(
        runs[seen..].iter().sum::<usize>(),
        2,
        "the two includers hold a usage row in the include: {runs:?}"
    );
    assert_ne!(before, after, "the place moved");
    let mut fresh = start(&ws);
    assert_eq!(after, region_rows(&mut fresh));
}
