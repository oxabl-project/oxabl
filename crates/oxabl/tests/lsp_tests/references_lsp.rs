//! `textDocument/references` and the call hierarchy through the real
//! `oxabl lsp` and its daemon: local names, names other files use without
//! being open, calls oxabl cannot resolve, and answers that can be short.

use crate::common::wait;
use crate::session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"references\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n";

const DEFS: &str = "DEFINE VARIABLE gcShared AS CHARACTER NO-UNDO.\n\
    PROCEDURE fromInclude:\n\
    \x20   gcShared = \"y\".\n\
    END PROCEDURE.\n";

const MAIN: &str = "{defs.i}\n\
    DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n\
    DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
    DEFINE VARIABLE cProg AS CHARACTER NO-UNDO.\n\
    DEFINE VARIABLE oCalc AS CLASS app.Calc NO-UNDO.\n\
    iCount = iCount + 1.\n\
    gcShared = \"x\".\n\
    RUN lib/util.p PERSISTENT SET hLib.\n\
    RUN doWork IN hLib.\n\
    RUN localStep.\n\
    RUN fromInclude.\n\
    RUN VALUE(cProg).\n\
    oCalc = NEW app.Calc().\n\
    oCalc:Add(1).\n\
    iCount = fnTwice(iCount).\n\
    PROCEDURE localStep:\n\
    \x20   RUN lib/util.p.\n\
    \x20   iCount = fnTwice(2).\n\
    END PROCEDURE.\n\
    FUNCTION fnTwice RETURNS INTEGER (INPUT piValue AS INTEGER):\n\
    \x20   RETURN piValue * 2.\n\
    END FUNCTION.\n";

const UTIL: &str = "PROCEDURE doWork:\n\
    \x20   RUN helper.\n\
    END PROCEDURE.\n\
    PROCEDURE helper:\n\
    END PROCEDURE.\n";

const OTHER: &str = "DEFINE VARIABLE hUtil AS HANDLE NO-UNDO.\n\
    DEFINE VARIABLE oOther AS CLASS app.Calc NO-UNDO.\n\
    RUN lib/util.p PERSISTENT SET hUtil.\n\
    RUN doWork IN hUtil.\n\
    oOther = NEW app.Calc().\n\
    oOther:Add(2).\n";

const THIRD: &str = "RUN lib/util.p.\n";

const CALC: &str = "CLASS app.Calc:\n\
    \x20   METHOD PUBLIC INTEGER Add(INPUT piValue AS INTEGER):\n\
    \x20       RETURN Twice(piValue).\n\
    \x20   END METHOD.\n\
    \x20   METHOD PRIVATE INTEGER Twice(INPUT piValue AS INTEGER):\n\
    \x20       RETURN piValue * 2.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

/// Calls whose target is known only at run time.
const DYNAMIC: &str = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
    DEFINE VARIABLE hAny AS HANDLE NO-UNDO.\n\
    RUN VALUE(cName).\n\
    RUN doWork IN hAny.\n\
    DYNAMIC-FUNCTION(cName).\n\
    PUBLISH \"somethingHappened\".\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new(files: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace { _dir: dir, root }
    }

    fn standard() -> Workspace {
        Workspace::new(&[
            ("oxabl.toml", CONFIG),
            ("defs.i", DEFS),
            ("main.p", MAIN),
            ("lib/util.p", UTIL),
            ("other.p", OTHER),
            ("third.p", THIRD),
            ("app/Calc.cls", CALC),
            ("dynamic.p", DYNAMIC),
        ])
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }
}

/// The UTF-16 `(line, character)` of byte `at` in `text`.
fn utf16_at(text: &str, at: usize) -> (u64, u64) {
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    let line = text[..at].matches('\n').count();
    let character = text[line_start..at].encode_utf16().count();
    (line as u64, character as u64)
}

/// The byte of the `nth` (0-based) occurrence of `needle` in `text`.
#[track_caller]
fn nth(text: &str, needle: &str, nth: usize) -> usize {
    text.match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of `{needle}`"))
        .0
}

/// The position one character into occurrence `occurrence` of `needle`.
fn position(file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    let (line, character) = utf16_at(text, nth(text, needle, occurrence) + 1);
    json!({
        "textDocument": {"uri": file_uri(file)},
        "position": {"line": line, "character": character}
    })
}

/// A range spanning occurrence `occurrence` of `needle` in `text`.
fn range(text: &str, needle: &str, occurrence: usize) -> Value {
    let start = nth(text, needle, occurrence);
    let (line, character) = utf16_at(text, start);
    let (end_line, end_character) = utf16_at(text, start + needle.len());
    json!({
        "start": {"line": line, "character": character},
        "end": {"line": end_line, "character": end_character}
    })
}

fn location(file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    json!({"uri": file_uri(file), "range": range(text, needle, occurrence)})
}

/// The answer to one request, and every `window/showMessage` sent before it.
fn ask(session: &mut Session, method: &str, params: Value) -> (Value, Vec<String>) {
    let (result, shown, _) = ask_logged(session, method, params);
    (result, shown)
}

/// The answer to one request, every `window/showMessage` and every
/// `window/logMessage` from oxabl about an incomplete answer sent before it.
fn ask_logged(
    session: &mut Session,
    method: &str,
    params: Value,
) -> (Value, Vec<String>, Vec<String>) {
    let answer = send_and_wait(session, method, params);
    assert!(
        answer.0.get("error").is_none(),
        "`{method}` gave an error: {}",
        answer.0
    );
    (answer.0["result"].clone(), answer.1, answer.2)
}

/// Send a request and wait for its response, whatever it holds.
fn send_and_wait(
    session: &mut Session,
    method: &str,
    params: Value,
) -> (Value, Vec<String>, Vec<String>) {
    let id = 9_000 + next_id();
    session.send(json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params}));
    wait_answer(session, id)
}

fn wait_answer(session: &mut Session, id: u64) -> (Value, Vec<String>, Vec<String>) {
    let mut shown = Vec::new();
    let mut logged = Vec::new();
    loop {
        let message = session.wait_for(|_| true);
        let text = message["params"]["message"].as_str().unwrap_or_default();
        if message["method"] == json!("window/showMessage") {
            shown.push(text.to_string());
        }
        if message["method"] == json!("window/logMessage") && text.contains("may be incomplete") {
            logged.push(text.to_string());
        }
        if message["id"] == json!(id) && message.get("method").is_none() {
            return (message, shown, logged);
        }
    }
}

/// The gap that every request for an internal procedure or function has.
const HANDLES: &str = "a RUN ... IN a handle that a file gets from elsewhere";

fn next_id() -> u64 {
    use std::sync::atomic::{AtomicU64, Ordering};
    static NEXT: AtomicU64 = AtomicU64::new(0);
    NEXT.fetch_add(1, Ordering::Relaxed)
}

fn references(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
    include_declaration: bool,
) -> (Vec<Value>, Vec<String>) {
    let mut params = position(file, text, needle, occurrence);
    params["context"] = json!({"includeDeclaration": include_declaration});
    let (result, warnings) = ask(session, "textDocument/references", params);
    let mut found = match result {
        Value::Null => Vec::new(),
        Value::Array(found) => found,
        other => panic!("references gave {other}"),
    };
    found.sort_by_key(|location| location.to_string());
    (found, warnings)
}

fn sorted(mut locations: Vec<Value>) -> Vec<Value> {
    locations.sort_by_key(|location| location.to_string());
    locations
}

fn prepare(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
) -> Vec<Value> {
    let (result, warnings) = ask(
        session,
        "textDocument/prepareCallHierarchy",
        position(file, text, needle, occurrence),
    );
    assert_eq!(warnings, Vec::<String>::new(), "prepare at `{needle}`");
    match result {
        Value::Null => Vec::new(),
        Value::Array(items) => items,
        other => panic!("prepareCallHierarchy gave {other}"),
    }
}

/// The one item prepared at `needle`.
#[track_caller]
fn item(session: &mut Session, file: &Path, text: &str, needle: &str, occurrence: usize) -> Value {
    let items = prepare(session, file, text, needle, occurrence);
    assert_eq!(items.len(), 1, "items at `{needle}`: {items:?}");
    items[0].clone()
}

/// One call of a call hierarchy answer: the other item's name, symbol kind
/// and file, and the ranges of the call.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
struct Call {
    name: String,
    kind: u64,
    uri: String,
    ranges: Vec<String>,
}

fn call(name: &str, kind: u64, file: &Path, ranges: Vec<Value>) -> Call {
    Call {
        name: name.to_string(),
        kind,
        uri: file_uri(file),
        ranges: ranges.iter().map(Value::to_string).collect(),
    }
}

/// The calls of `item` in `direction` (`incoming` or `outgoing`), sorted, and
/// the warnings sent with them.
fn calls(session: &mut Session, direction: &str, item: &Value) -> (Vec<Call>, Vec<String>) {
    let (result, warnings) = ask(
        session,
        &format!("callHierarchy/{direction}Calls"),
        json!({"item": item}),
    );
    let side = if direction == "incoming" {
        "from"
    } else {
        "to"
    };
    let Value::Array(found) = result else {
        panic!("{direction} calls gave {result}");
    };
    let mut found: Vec<Call> = found
        .iter()
        .map(|call| {
            let other = &call[side];
            let mut ranges: Vec<String> = call["fromRanges"]
                .as_array()
                .unwrap()
                .iter()
                .map(Value::to_string)
                .collect();
            ranges.sort();
            Call {
                name: other["name"].as_str().unwrap().to_string(),
                kind: other["kind"].as_u64().unwrap(),
                uri: other["uri"].as_str().unwrap().to_string(),
                ranges,
            }
        })
        .collect();
    found.sort();
    (found, warnings)
}

fn sorted_calls(mut calls: Vec<Call>) -> Vec<Call> {
    for call in &mut calls {
        call.ranges.sort();
    }
    calls.sort();
    calls
}

const FILE: u64 = 1;
const METHOD: u64 = 6;
const FUNCTION: u64 = 12;
const NULL: u64 = 21;

#[test]
fn local_references_stay_in_their_unit_and_are_placed_in_includes() {
    let ws = Workspace::standard();
    let main = ws.path("main.p");
    let defs = ws.path("defs.i");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);

    let (found, warnings) = references(&mut session, &main, MAIN, "iCount + 1", 0, true);
    let expected: Vec<Value> = (0..6).map(|n| location(&main, MAIN, "iCount", n)).collect();
    assert_eq!(found, sorted(expected));
    assert_eq!(warnings, Vec::<String>::new());

    let (found, _) = references(&mut session, &main, MAIN, "iCount + 1", 0, false);
    let expected: Vec<Value> = (1..6).map(|n| location(&main, MAIN, "iCount", n)).collect();
    assert_eq!(found, sorted(expected), "without the declaration");

    // Declared and used in an include: each place in the file that writes it.
    let (found, warnings) = references(&mut session, &main, MAIN, "gcShared", 0, true);
    let expected = vec![
        location(&defs, DEFS, "gcShared", 0),
        location(&defs, DEFS, "gcShared", 1),
        location(&main, MAIN, "gcShared", 0),
    ];
    assert_eq!(found, sorted(expected));
    assert_eq!(warnings, Vec::<String>::new());

    // A function call shows the name, not the whole call.
    let (found, warnings) = references(&mut session, &main, MAIN, "fnTwice(iCount)", 0, true);
    let expected: Vec<Value> = (0..3)
        .map(|n| location(&main, MAIN, "fnTwice", n))
        .collect();
    assert_eq!(found, sorted(expected));
    assert_eq!(warnings, Vec::<String>::new());

    let (found, _) = references(&mut session, &main, MAIN, "localStep.", 0, true);
    let expected: Vec<Value> = (0..2)
        .map(|n| location(&main, MAIN, "localStep", n))
        .collect();
    assert_eq!(found, sorted(expected));
}

#[test]
fn references_are_found_in_files_that_are_not_open() {
    let ws = Workspace::standard();
    let main = ws.path("main.p");
    let calc = ws.path("app/Calc.cls");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);

    let (found, warnings) = references(&mut session, &main, MAIN, "lib/util.p", 0, true);
    let expected = vec![
        location(&main, MAIN, "lib/util.p", 0),
        location(&main, MAIN, "lib/util.p", 1),
        location(&ws.path("other.p"), OTHER, "lib/util.p", 0),
        location(&ws.path("third.p"), THIRD, "lib/util.p", 0),
    ];
    assert_eq!(found, sorted(expected));
    assert_eq!(warnings, Vec::<String>::new());

    // An internal procedure, run through a handle each file sets.
    let (found, warnings) = references(&mut session, &main, MAIN, "doWork", 0, true);
    let expected = vec![
        location(&main, MAIN, "doWork", 0),
        location(&ws.path("other.p"), OTHER, "doWork", 0),
        location(&ws.path("lib/util.p"), UTIL, "doWork", 0),
    ];
    assert_eq!(found, sorted(expected));
    assert_eq!(warnings, Vec::<String>::new());

    // A method, from a call and from its declaration.
    let expected = sorted(vec![
        location(&main, MAIN, "Add", 0),
        location(&ws.path("other.p"), OTHER, "Add", 0),
        location(&calc, CALC, "Add", 0),
    ]);
    let (found, warnings) = references(&mut session, &main, MAIN, "Add(", 0, true);
    assert_eq!(found, expected);
    assert_eq!(warnings, Vec::<String>::new());
    session.open(&calc, CALC);
    let (found, _) = references(&mut session, &calc, CALC, "Add(", 0, true);
    assert_eq!(found, expected, "from the declaration");
}

#[test]
fn the_call_hierarchy_follows_static_calls_across_files() {
    let ws = Workspace::standard();
    let main = ws.path("main.p");
    let util = ws.path("lib/util.p");
    let other = ws.path("other.p");
    let calc = ws.path("app/Calc.cls");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);

    let local_step = item(&mut session, &main, MAIN, "localStep.", 0);
    assert_eq!(local_step["name"], json!("localStep"));
    assert_eq!(local_step["uri"], json!(file_uri(&main)));
    assert_eq!(local_step["selectionRange"], range(MAIN, "localStep", 1));

    let (found, warnings) = calls(&mut session, "outgoing", &local_step);
    assert_eq!(
        found,
        sorted_calls(vec![
            call("util.p", FILE, &util, vec![range(MAIN, "lib/util.p", 1)]),
            call("fnTwice", FUNCTION, &main, vec![range(MAIN, "fnTwice", 1)]),
        ])
    );
    assert_eq!(warnings, Vec::<String>::new());

    // Callers in the main block are the program itself. Another program can
    // run a routine through a handle oxabl cannot follow, so the answer says
    // it can be short.
    let fn_twice = item(&mut session, &main, MAIN, "fnTwice(2)", 0);
    let (found, _) = calls(&mut session, "incoming", &fn_twice);
    assert_eq!(
        found,
        sorted_calls(vec![
            call("incomplete", NULL, &main, vec![]),
            call("main.p", FILE, &main, vec![range(MAIN, "fnTwice", 0)]),
            call(
                "localStep",
                FUNCTION,
                &main,
                vec![range(MAIN, "fnTwice", 1)]
            ),
        ])
    );

    // A program's callers, in files that are not open.
    let program = item(&mut session, &main, MAIN, "lib/util.p", 0);
    assert_eq!(program["name"], json!("util.p"));
    let (found, warnings) = calls(&mut session, "incoming", &program);
    assert_eq!(
        found,
        sorted_calls(vec![
            call("main.p", FILE, &main, vec![range(MAIN, "lib/util.p", 0)]),
            call(
                "localStep",
                FUNCTION,
                &main,
                vec![range(MAIN, "lib/util.p", 1)]
            ),
            call("other.p", FILE, &other, vec![range(OTHER, "lib/util.p", 0)]),
            call(
                "third.p",
                FILE,
                &ws.path("third.p"),
                vec![range(THIRD, "lib/util.p", 0)]
            ),
        ])
    );
    assert_eq!(warnings, Vec::<String>::new());

    // An internal procedure of another program: its callers and its calls.
    let do_work = item(&mut session, &main, MAIN, "doWork", 0);
    assert_eq!(do_work["uri"], json!(file_uri(&util)));
    let (found, _) = calls(&mut session, "incoming", &do_work);
    assert_eq!(
        found,
        sorted_calls(vec![
            call("incomplete", NULL, &util, vec![]),
            call("main.p", FILE, &main, vec![range(MAIN, "doWork", 0)]),
            call("other.p", FILE, &other, vec![range(OTHER, "doWork", 0)]),
        ])
    );
    let (found, _) = calls(&mut session, "outgoing", &do_work);
    assert_eq!(
        found,
        vec![call(
            "helper",
            FUNCTION,
            &util,
            vec![range(UTIL, "helper", 0)]
        )]
    );

    // A method: its callers on objects of the class, and its own calls.
    let add = item(&mut session, &main, MAIN, "Add(", 0);
    assert_eq!(add["uri"], json!(file_uri(&calc)));
    let (found, _) = calls(&mut session, "incoming", &add);
    assert_eq!(
        found,
        sorted_calls(vec![
            call("main.p", FILE, &main, vec![range(MAIN, "Add", 0)]),
            call("other.p", FILE, &other, vec![range(OTHER, "Add", 0)]),
        ])
    );
    let (found, _) = calls(&mut session, "outgoing", &add);
    assert_eq!(
        found,
        vec![call("Twice", METHOD, &calc, vec![range(CALC, "Twice", 0)])]
    );

    // Outside every routine and name, the program itself.
    let whole = item(&mut session, &main, MAIN, "\n", 0);
    assert_eq!(whole["name"], json!("main.p"));
    let (found, _) = calls(&mut session, "outgoing", &whole);
    let names: Vec<&str> = found.iter().map(|call| call.name.as_str()).collect();
    assert_eq!(
        names,
        vec![
            "Add",
            "RUN VALUE(cProg)",
            "doWork",
            "fnTwice",
            "fromInclude",
            "localStep",
            "util.p"
        ]
    );
}

#[test]
fn dynamic_calls_are_listed_as_unresolved() {
    let ws = Workspace::standard();
    let dynamic = ws.path("dynamic.p");
    let mut session = Session::start(&ws.root);
    session.open(&dynamic, DYNAMIC);

    let program = item(&mut session, &dynamic, DYNAMIC, "\n", 0);
    let (result, _) = ask(
        &mut session,
        "callHierarchy/outgoingCalls",
        json!({"item": program}),
    );
    let found = result.as_array().unwrap();
    let mut shown: Vec<(String, u64, String)> = found
        .iter()
        .map(|call| {
            (
                call["to"]["name"].as_str().unwrap().to_string(),
                call["to"]["kind"].as_u64().unwrap(),
                call["to"]["detail"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    shown.sort();
    let unresolved = |name: &str, why: &str| (name.to_string(), NULL, format!("unresolved: {why}"));
    assert_eq!(
        shown,
        vec![
            unresolved(
                "DYNAMIC-FUNCTION(cName)",
                "the target is computed at run time"
            ),
            unresolved(
                "PUBLISH \"somethingHappened\"",
                "PUBLISH: the subscribers are known at run time"
            ),
            unresolved("RUN VALUE(cName)", "the target is computed at run time"),
            unresolved(
                "doWork",
                "it runs through a handle that oxabl cannot follow"
            ),
        ]
    );
    // Each sits where the call is written, and has no calls of its own.
    for call in found {
        assert_eq!(call["to"]["uri"], json!(file_uri(&dynamic)));
        assert_eq!(call["fromRanges"].as_array().unwrap().len(), 1);
        let (inner, _) = calls(&mut session, "incoming", &call["to"]);
        assert_eq!(inner, Vec::<Call>::new());
    }
}

#[test]
fn an_answer_that_can_be_short_says_so() {
    // No include path: other files cannot be searched.
    let ws = Workspace::new(&[("main.p", MAIN), ("other.p", OTHER)]);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let (found, _) = references(&mut session, &main, MAIN, "fnTwice(2)", 0, false);
    assert_eq!(
        found,
        sorted(vec![
            location(&main, MAIN, "fnTwice", 0),
            location(&main, MAIN, "fnTwice", 1)
        ])
    );
    // The whole search of other files is left out: shown on each request.
    for _ in 0..2 {
        let (_, warnings) = references(&mut session, &main, MAIN, "fnTwice(2)", 0, false);
        assert_eq!(warnings.len(), 1, "{warnings:?}");
        assert!(
            warnings[0].contains("other files are not searched")
                && warnings[0].contains("no include path"),
            "{warnings:?}"
        );
    }
    let fn_twice = item(&mut session, &main, MAIN, "fnTwice(2)", 0);
    let (result, warnings) = ask(
        &mut session,
        "callHierarchy/incomingCalls",
        json!({"item": fn_twice}),
    );
    assert_eq!(result[0]["from"]["name"], json!("incomplete"), "{result}");
    assert!(
        result[0]["from"]["detail"]
            .as_str()
            .unwrap()
            .contains("other files are not searched"),
        "{result}"
    );
    assert_eq!(result.as_array().unwrap().len(), 3, "{result}");
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    // The marker has no calls of its own.
    let (inner, _) = calls(&mut session, "incoming", &result[0]["from"]);
    assert_eq!(inner, Vec::<Call>::new());
    drop(session);

    // A file whose dependency set is incomplete can hide a caller. An include
    // that no include path holds is text that oxabl cannot read.
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("main.p", MAIN),
        ("defs.i", DEFS),
        ("lib/util.p", UTIL),
        ("lost.p", "{missing.i}\n"),
    ]);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let mut params = position(&main, MAIN, "lib/util.p", 0);
    params["context"] = json!({"includeDeclaration": false});
    let (found, warnings, logged) =
        ask_logged(&mut session, "textDocument/references", params.clone());
    assert_eq!(found.as_array().unwrap().len(), 2, "{found}");
    // A gap of the workspace, the same for every request: logged once per
    // session, not shown.
    assert_eq!(warnings, Vec::<String>::new());
    assert_eq!(logged.len(), 1, "{logged:?}");
    assert!(
        logged[0].contains("1 file(s) of the workspace cannot be read in full")
            && logged[0].contains("lost.p: include `missing.i` did not resolve"),
        "{logged:?}"
    );
    let (_, warnings, logged) = ask_logged(&mut session, "textDocument/references", params);
    assert_eq!(warnings, Vec::<String>::new());
    assert_eq!(logged, Vec::<String>::new(), "logged again");
    let program = item(&mut session, &main, MAIN, "lib/util.p", 0);
    let (result, _) = ask(
        &mut session,
        "callHierarchy/incomingCalls",
        json!({"item": program}),
    );
    assert_eq!(result[0]["from"]["name"], json!("incomplete"), "{result}");
}

#[test]
fn a_truncated_call_list_says_so() {
    let mut big = String::from(
        "FUNCTION fnOne RETURNS INTEGER ():\n    RETURN 1.\nEND FUNCTION.\n\
         DEFINE VARIABLE iValue AS INTEGER NO-UNDO.\n",
    );
    for _ in 0..20_001 {
        big.push_str("iValue = fnOne().\n");
    }
    let ws = Workspace::new(&[("oxabl.toml", CONFIG), ("big.p", &big)]);
    let path = ws.path("big.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, &big);
    let program = item(&mut session, &path, &big, "\nDEFINE", 0);
    let (result, warnings) = ask(
        &mut session,
        "callHierarchy/outgoingCalls",
        json!({"item": program}),
    );
    assert_eq!(result[0]["to"]["name"], json!("incomplete"), "{result}");
    assert!(
        result[0]["to"]["detail"]
            .as_str()
            .unwrap()
            .contains("more than 20000 calls"),
        "{result}"
    );
    assert_eq!(result[1]["to"]["name"], json!("fnOne"));
    assert_eq!(result[1]["fromRanges"].as_array().unwrap().len(), 20_000);
    assert_eq!(warnings.len(), 1, "{warnings:?}");
}

#[test]
fn a_file_whose_analysis_fails_costs_only_that_file() {
    // The test build panics when the language server's index reads a file
    // with this marker; only `boom.p` names the class.
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("defs.i", DEFS),
        ("main.p", MAIN),
        ("lib/util.p", UTIL),
        ("third.p", THIRD),
        (
            "app/Boom.cls",
            "/* OXABL-TEST-PANIC:lsp.index */\nCLASS app.Boom:\nEND CLASS.\n",
        ),
        (
            "boom.p",
            "DEFINE VARIABLE oBoom AS CLASS app.Boom NO-UNDO.\nRUN lib/util.p.\n",
        ),
    ]);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let (found, warnings) = references(&mut session, &main, MAIN, "lib/util.p", 0, false);
    assert_eq!(
        found,
        sorted(vec![
            location(&main, MAIN, "lib/util.p", 0),
            location(&main, MAIN, "lib/util.p", 1),
            location(&ws.path("third.p"), THIRD, "lib/util.p", 0),
        ])
    );
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert!(
        warnings[0].contains("1 file(s) that can name `util.p` could not be analysed")
            && warnings[0].contains("boom.p"),
        "{warnings:?}"
    );
}

/// References with the declaration, sorted, and the warnings and log lines.
fn references_logged(
    session: &mut Session,
    file: &Path,
    text: &str,
    needle: &str,
    occurrence: usize,
) -> (Vec<Value>, Vec<String>, Vec<String>) {
    let mut params = position(file, text, needle, occurrence);
    params["context"] = json!({"includeDeclaration": true});
    let (result, shown, logged) = ask_logged(session, "textDocument/references", params);
    let found = match result {
        Value::Null => Vec::new(),
        Value::Array(found) => found,
        other => panic!("references gave {other}"),
    };
    (sorted(found), shown, logged)
}

const COLOR: &str = "ENUM app.Color:\n    DEFINE ENUM Red Green.\nEND ENUM.\n";
const PAINT: &str = "DEFINE VARIABLE eColor AS app.Color NO-UNDO.\n\
    eColor = app.Color:Red.\n\
    eColor = app.Color:Green.\n\
    RUN app/Color.cls.\n";
const PAINT_TOO: &str = "DEFINE VARIABLE eOther AS app.Color NO-UNDO.\neOther = app.Color:Red.\n";

#[test]
fn an_enum_member_is_its_own_referent() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("app/Color.cls", COLOR),
        ("paint.p", PAINT),
        ("paint-too.p", PAINT_TOO),
    ]);
    let paint = ws.path("paint.p");
    let mut session = Session::start(&ws.root);
    session.open(&paint, PAINT);
    let (found, shown, _) = references_logged(&mut session, &paint, PAINT, "Red", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&paint, PAINT, "Red", 0),
            location(&ws.path("paint-too.p"), PAINT_TOO, "Red", 0),
            location(&ws.path("app/Color.cls"), COLOR, "Red", 0),
        ])
    );
    assert_eq!(shown, Vec::<String>::new());
}

const MIXED: &str = "CLASS app.Mixed:\n{mixed-members.i}\n\
    METHOD PUBLIC VOID Go():\n    Inc().\nEND METHOD.\nEND CLASS.\n";
const MIXED_MEMBERS: &str = "METHOD PUBLIC VOID Inc():\nEND METHOD.\n\
    METHOD PUBLIC VOID Dec():\nEND METHOD.\n";
const MIXER: &str = "DEFINE VARIABLE oMix AS app.Mixed NO-UNDO.\n\
    oMix = NEW app.Mixed().\n\
    oMix:Inc().\n\
    oMix:Dec().\n";

#[test]
fn a_member_written_in_an_include_of_its_class_is_one_member() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("app/Mixed.cls", MIXED),
        ("mixed-members.i", MIXED_MEMBERS),
        ("mixer.p", MIXER),
    ]);
    let mixer = ws.path("mixer.p");
    let mixed = ws.path("app/Mixed.cls");
    let members = ws.path("mixed-members.i");
    // Not `Dec`, which is also written in the include.
    let expected = sorted(vec![
        location(&mixer, MIXER, "Inc", 0),
        location(&mixed, MIXED, "Inc", 0),
        location(&members, MIXED_MEMBERS, "Inc", 0),
    ]);
    let mut session = Session::start(&ws.root);
    for (file, text, needle) in [
        (&mixer, MIXER, "Inc"),
        (&mixed, MIXED, "Inc()"),
        (&members, MIXED_MEMBERS, "Inc"),
    ] {
        session.open(file, text);
        let (found, shown, _) = references_logged(&mut session, file, text, needle, 0);
        assert_eq!(found, expected, "from {}", file.display());
        assert_eq!(shown, Vec::<String>::new(), "from {}", file.display());
    }
}

/// One overload of `Inc` in the class text, one in its include.
const MIXED_SPLIT: &str = "CLASS app.Mixed:\n{mixed-members.i}\n\
    METHOD PUBLIC VOID Inc(INPUT p AS INTEGER):\nEND METHOD.\n\
    METHOD PUBLIC VOID Go():\n    Inc().\nEND METHOD.\nEND CLASS.\n";

#[test]
fn overloads_in_the_class_and_in_its_include_are_one_member() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("app/Mixed.cls", MIXED_SPLIT),
        ("mixed-members.i", MIXED_MEMBERS),
        ("mixer.p", MIXER),
    ]);
    let mixer = ws.path("mixer.p");
    let mixed = ws.path("app/Mixed.cls");
    let members = ws.path("mixed-members.i");
    let expected = sorted(vec![
        location(&mixer, MIXER, "Inc", 0),
        location(&mixed, MIXED_SPLIT, "Inc", 0),
        location(&mixed, MIXED_SPLIT, "Inc", 1),
        location(&members, MIXED_MEMBERS, "Inc", 0),
    ]);
    let mut session = Session::start(&ws.root);
    // A call refers to each overload, so each declaration is listed.
    for (file, text, needle) in [(&mixer, MIXER, "Inc"), (&mixed, MIXED_SPLIT, "Inc()")] {
        session.open(file, text);
        let (found, shown, _) = references_logged(&mut session, file, text, needle, 0);
        assert_eq!(found, expected, "from {}", file.display());
        assert_eq!(shown, Vec::<String>::new(), "from {}", file.display());
    }
    // A declaration is one overload: each call, and only its own declaration.
    session.open(&members, MIXED_MEMBERS);
    let (found, shown, _) = references_logged(&mut session, &members, MIXED_MEMBERS, "Inc", 0);
    let own: Vec<Value> = expected
        .iter()
        .filter(|place| **place != location(&mixed, MIXED_SPLIT, "Inc", 0))
        .cloned()
        .collect();
    assert_eq!(found, own);
    assert_eq!(shown, Vec::<String>::new());
    // The same from the overload the class text declares.
    let (found, shown, _) = references_logged(&mut session, &mixed, MIXED_SPLIT, "Inc(INPUT", 0);
    let own: Vec<Value> = expected
        .iter()
        .filter(|place| **place != location(&members, MIXED_MEMBERS, "Inc", 0))
        .cloned()
        .collect();
    assert_eq!(found, own);
    assert_eq!(shown, Vec::<String>::new());
}

const PROCS: &str = "PROCEDURE incProc:\nEND PROCEDURE.\n";
const LIBRARY: &str = "{procs.i}\nRUN incProc.\n";
const CALLER: &str = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
    RUN library.p PERSISTENT SET hLib.\n\
    RUN incProc IN hLib.\n";

#[test]
fn a_procedure_from_an_include_of_the_program_is_found() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("procs.i", PROCS),
        ("library.p", LIBRARY),
        ("caller.p", CALLER),
    ]);
    let caller = ws.path("caller.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, CALLER);
    let (found, shown, logged) = references_logged(&mut session, &caller, CALLER, "incProc", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&caller, CALLER, "incProc", 0),
            location(&ws.path("library.p"), LIBRARY, "incProc", 0),
            location(&ws.path("procs.i"), PROCS, "incProc", 0),
        ])
    );
    assert_eq!(shown, Vec::<String>::new());
    // Calls through a handle the graph cannot see stay possible: logged.
    assert!(
        logged.iter().any(|line| line.contains(HANDLES)),
        "{logged:?}"
    );
}

#[test]
fn references_past_the_call_limit_of_a_unit_say_so() {
    let mut big = String::from(
        "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\nRUN lib/util.p PERSISTENT SET hLib.\n",
    );
    for _ in 0..10_001 {
        big.push_str("RUN doWork IN hLib.\nRUN lib/util.p.\n");
    }
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("lib/util.p", UTIL),
        ("big.p", &big),
    ]);
    let path = ws.path("big.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, &big);
    let (_, shown, _) = references_logged(&mut session, &path, &big, "doWork", 0);
    assert!(
        shown
            .iter()
            .any(|line| line.contains("big.p has more than 20000 calls")),
        "{shown:?}"
    );
}

const MACRO: &str = "&SCOPED-DEFINE DOIT RUN lib/util.p\n{&DOIT}.\nRUN lib/util.p.\n";

#[test]
fn a_call_written_through_a_preprocessor_name_is_placed_at_the_name() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("lib/util.p", UTIL),
        ("macro.p", MACRO),
    ]);
    let path = ws.path("macro.p");
    let util = ws.path("lib/util.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, MACRO);
    let (found, shown, _) = references_logged(&mut session, &path, MACRO, "lib/util.p", 1);
    assert_eq!(
        found,
        sorted(vec![
            location(&path, MACRO, "{&DOIT}", 0),
            location(&path, MACRO, "lib/util.p", 1),
        ])
    );
    assert_eq!(shown, Vec::<String>::new());

    let program = item(&mut session, &path, MACRO, "lib/util.p", 1);
    let (found, _) = calls(&mut session, "incoming", &program);
    assert_eq!(
        found,
        sorted_calls(vec![call(
            "macro.p",
            FILE,
            &path,
            vec![range(MACRO, "{&DOIT}", 0), range(MACRO, "lib/util.p", 1)]
        )])
    );
    let whole = item(&mut session, &path, MACRO, "RUN lib", 0);
    let (found, _) = calls(&mut session, "outgoing", &whole);
    assert_eq!(
        found,
        sorted_calls(vec![call(
            "util.p",
            FILE,
            &util,
            vec![range(MACRO, "{&DOIT}", 0), range(MACRO, "lib/util.p", 1)]
        )])
    );
}

#[test]
fn incoming_calls_of_a_class_are_the_places_that_name_it() {
    let ws = Workspace::standard();
    let calc = ws.path("app/Calc.cls");
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&calc, CALC);
    let class = item(&mut session, &calc, CALC, "CLASS app", 0);
    assert_eq!(class["name"], json!("Calc.cls"));
    let (found, shown) = calls(&mut session, "incoming", &class);
    assert_eq!(
        found,
        sorted_calls(vec![
            call(
                "main.p",
                FILE,
                &main,
                vec![range(MAIN, "app.Calc", 0), range(MAIN, "app.Calc", 1)]
            ),
            call(
                "other.p",
                FILE,
                &ws.path("other.p"),
                vec![range(OTHER, "app.Calc", 0), range(OTHER, "app.Calc", 1)]
            ),
        ])
    );
    assert_eq!(shown, Vec::<String>::new());
}

const WORKER: &str = "CLASS app.Worker:\n\
    \x20   METHOD PUBLIC VOID Work():\n\
    \x20       DEFINE VARIABLE iTmp AS INTEGER NO-UNDO.\n\
    \x20       iTmp = 1.\n\
    \x20       iTmp = iTmp + 1.\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

#[test]
fn a_variable_of_a_method_is_searched_only_in_its_class() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("app/Worker.cls", WORKER),
        (
            "uses-worker.p",
            "DEFINE VARIABLE o AS app.Worker NO-UNDO.\n",
        ),
        ("lost.p", "{missing.i}\n"),
    ]);
    let worker = ws.path("app/Worker.cls");
    let mut session = Session::start(&ws.root);
    session.open(&worker, WORKER);
    let (found, shown, logged) = references_logged(&mut session, &worker, WORKER, "iTmp = 1", 0);
    let expected: Vec<Value> = (0..4)
        .map(|n| location(&worker, WORKER, "iTmp", n))
        .collect();
    assert_eq!(found, sorted(expected));
    // No search of other files, so no gap of the workspace either.
    assert_eq!(shown, Vec::<String>::new());
    assert_eq!(logged, Vec::<String>::new());
}

const SHARED_MAIN: &str = "DEFINE NEW SHARED VARIABLE gsTotal AS INTEGER NO-UNDO.\n\
    RUN shared-sub.p.\n\
    gsTotal = 1.\n";
const SHARED_SUB: &str = "DEFINE SHARED VARIABLE gsTotal AS INTEGER NO-UNDO.\ngsTotal = 2.\n";
const SHOP: &str = "ADD TABLE \"Item\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"ItemNum\" OF \"Item\" AS integer\n  FORMAT \">>>>9\"\n\n";
const READS: &str = "FIND FIRST Item NO-LOCK NO-ERROR.\nDISPLAY Item.ItemNum.\n";
const READS_TOO: &str = "FOR EACH Item NO-LOCK:\n    DISPLAY Item.ItemNum.\nEND.\n";
const VARS: &str = "DEFINE VARIABLE gcName AS CHARACTER NO-UNDO.\n";
const USES_VARS: &str = "{vars.i}\ngcName = \"a\".\n";
const USES_VARS_TOO: &str = "{vars.i}\ngcName = \"b\".\n";

#[test]
fn names_other_units_share_are_searched_or_said_to_be_short() {
    let config = "[workspace]\nname = \"references\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
    let ws = Workspace::new(&[
        ("oxabl.toml", config),
        ("db/shop.df", SHOP),
        ("shared-main.p", SHARED_MAIN),
        ("shared-sub.p", SHARED_SUB),
        ("reads.p", READS),
        ("reads-too.p", READS_TOO),
        ("vars.i", VARS),
        ("uses-vars.p", USES_VARS),
        ("uses-vars-too.p", USES_VARS_TOO),
    ]);
    let mut session = Session::start(&ws.root);

    // A shared variable: other programs that define it SHARED are not searched.
    let shared = ws.path("shared-main.p");
    session.open(&shared, SHARED_MAIN);
    let (found, shown, _) = references_logged(&mut session, &shared, SHARED_MAIN, "gsTotal", 0);
    assert_eq!(found.len(), 2, "{found:?}");
    assert_eq!(shown.len(), 1, "{shown:?}");
    assert!(shown[0].contains("`gsTotal` is shared"), "{shown:?}");

    // A database field: each file that reads its table.
    let reads = ws.path("reads.p");
    session.open(&reads, READS);
    let (found, shown, _) = references_logged(&mut session, &reads, READS, "ItemNum", 0);
    let df = json!(file_uri(&ws.path("db/shop.df")));
    let (declared, used): (Vec<Value>, Vec<Value>) = found
        .into_iter()
        .partition(|location| location["uri"] == df);
    assert_eq!(
        used,
        sorted(vec![
            location(&reads, READS, "ItemNum", 0),
            location(&ws.path("reads-too.p"), READS_TOO, "ItemNum", 0),
        ])
    );
    assert_eq!(declared.len(), 1, "the ADD FIELD in the .df: {declared:?}");
    assert_eq!(shown, Vec::<String>::new());

    // A variable of an include: each unit that expands the include.
    let uses = ws.path("uses-vars.p");
    session.open(&uses, USES_VARS);
    let (found, shown, _) = references_logged(&mut session, &uses, USES_VARS, "gcName", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&uses, USES_VARS, "gcName", 0),
            location(&ws.path("uses-vars-too.p"), USES_VARS_TOO, "gcName", 0),
            location(&ws.path("vars.i"), VARS, "gcName", 0),
        ])
    );
    assert_eq!(shown, Vec::<String>::new());
}

const SUPERED: &str = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
    RUN lib/util.p PERSISTENT SET hLib.\n\
    RUN notThere IN hLib.\n";

#[test]
fn the_calls_of_a_procedure_a_super_procedure_supplies_are_unknown() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("lib/util.p", UTIL),
        ("supered.p", SUPERED),
    ]);
    let path = ws.path("supered.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, SUPERED);
    let undeclared = item(&mut session, &path, SUPERED, "notThere", 0);
    assert_eq!(undeclared["uri"], json!(file_uri(&ws.path("lib/util.p"))));
    let (result, shown) = ask(
        &mut session,
        "callHierarchy/outgoingCalls",
        json!({"item": undeclared}),
    );
    let calls = result.as_array().unwrap();
    assert_eq!(calls.len(), 1, "{result}");
    assert_eq!(calls[0]["to"]["name"], json!("incomplete"));
    let detail = calls[0]["to"]["detail"].as_str().unwrap();
    assert!(
        detail.contains("a super procedure of util.p supplies `notthere`"),
        "{detail}"
    );
    assert!(!detail.contains("no longer declares"), "{detail}");
    assert_eq!(shown.len(), 1, "{shown:?}");
}

#[cfg(unix)]
#[test]
fn a_workspace_index_that_is_out_of_date_is_rebuilt_or_said_to_be() {
    let ws = Workspace::standard();
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, MAIN);
    let (found, _, _) = references_logged(&mut session, &main, MAIN, "lib/util.p", 0);
    assert_eq!(found.len(), 4, "{found:?}");

    // A caller written on disk after the pass, with no notice to the server.
    // A search reuses a walk for added files for one second.
    let late = ws.path("late.p");
    std::fs::write(&late, THIRD).unwrap();
    std::thread::sleep(std::time::Duration::from_millis(1_100));
    let (found, shown, logged) = references_logged(&mut session, &main, MAIN, "lib/util.p", 0);
    assert!(
        found.contains(&location(&late, THIRD, "lib/util.p", 0)),
        "the pass was not run again: {found:?}"
    );
    assert_eq!(shown, Vec::<String>::new());
    assert!(
        !logged.iter().any(|line| line.contains("out of date")),
        "{logged:?}"
    );

    // A file that can no longer be read changes the index: the pass runs
    // again, and the answer says the file cannot be read.
    let third = ws.path("third.p");
    std::fs::set_permissions(&third, std::os::unix::fs::PermissionsExt::from_mode(0o000)).unwrap();
    let (_, _, logged) = references_logged(&mut session, &main, MAIN, "lib/util.p", 0);
    std::fs::set_permissions(&third, std::os::unix::fs::PermissionsExt::from_mode(0o644)).unwrap();
    assert!(
        logged
            .iter()
            .any(|line| line.contains("1 file(s) of the workspace cannot be read in full")),
        "{logged:?}"
    );
}

const WIDE_UTIL: &str = "PROCEDURE doWork:\nEND PROCEDURE.\n\
    PROCEDURE again:\n    RUN doWork.\nEND PROCEDURE.\n";
const WIDE_CALLER: &str = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
    RUN lib/util.p PERSISTENT SET hLib.\n\
    RUN doWork IN hLib.\n";

/// More callers than one search analyses, named to sort before `lib/`.
fn wide_workspace() -> Workspace {
    let names: Vec<String> = (0..2_050).map(|n| format!("a{n:04}.p")).collect();
    let mut files: Vec<(&str, &str)> = vec![("oxabl.toml", CONFIG), ("lib/util.p", WIDE_UTIL)];
    files.extend(names.iter().map(|name| (name.as_str(), WIDE_CALLER)));
    Workspace::new(&files)
}

#[test]
fn a_search_past_the_limit_keeps_the_declaring_program() {
    let ws = wide_workspace();
    let caller = ws.path("a0000.p");
    let util = ws.path("lib/util.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, WIDE_CALLER);
    let (found, shown, _) = references_logged(&mut session, &caller, WIDE_CALLER, "doWork", 0);
    assert!(
        found.contains(&location(&util, WIDE_UTIL, "doWork", 1)),
        "the call in the program that declares it is missing"
    );
    assert!(
        shown
            .iter()
            .any(|line| line.contains("the search stopped after 2000 of the 2050 files")),
        "{shown:?}"
    );
}

/// A workspace whose pass is long: many heavy files that do not name the
/// program, and a few callers, so a search after the pass is short.
fn long_pass_workspace() -> Workspace {
    let mut other = String::from("DEFINE VARIABLE iWork AS INTEGER NO-UNDO.\n");
    for _ in 0..400 {
        other.push_str("iWork = iWork + 1.\n");
    }
    let names: Vec<String> = (0..3_000).map(|n| format!("b{n:04}.p")).collect();
    let callers: Vec<String> = (0..5).map(|n| format!("a{n:04}.p")).collect();
    let mut files: Vec<(&str, &str)> = vec![("oxabl.toml", CONFIG), ("lib/util.p", WIDE_UTIL)];
    files.extend(callers.iter().map(|name| (name.as_str(), WIDE_CALLER)));
    files.extend(names.iter().map(|name| (name.as_str(), other.as_str())));
    Workspace::new(&files)
}

/// Send a request for the references of `doWork` in `a0000.p`, and return its id.
fn ask_references(session: &mut Session, caller: &Path, text: &str) -> u64 {
    let id = 9_000 + next_id();
    let mut params = position(caller, text, "doWork", 0);
    params["context"] = json!({"includeDeclaration": true});
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "textDocument/references", "params": params
    }));
    id
}

fn answered_references(session: &mut Session, caller: &Path, text: &str) -> Value {
    let id = ask_references(session, caller, text);
    wait_answer(session, id).0
}

fn cancel(session: &mut Session, id: u64) {
    session.send(json!({"jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": id}}));
}

/// The workspace passes that the daemon of a session started with
/// `OXABL_TEST_PASS_COUNTS` has run so far: it writes one line at the end of
/// each pass, before the requests that wait for the pass go on.
fn passes_run(session: &Session) -> usize {
    session
        .stderr()
        .lines()
        .filter(|line| line.starts_with("oxabl-test: workspace pass analysed "))
        .count()
}

#[test]
fn requests_on_a_stale_index_share_one_pass() {
    let ws = long_pass_workspace();
    let caller = ws.path("a0000.p");
    let text = std::fs::read_to_string(&caller).unwrap();
    let launch = session::Launch {
        env: &[("OXABL_TEST_PASS_COUNTS", "1")],
        ..session::Launch::default()
    };
    let mut session = Session::launch_with(&ws.root, json!({"capabilities": {}}), launch, |_| {})
        .await_initialize()
        .0;
    session.open(&caller, &text);
    let answer = answered_references(&mut session, &caller, &text);
    assert!(answer.get("error").is_none(), "{answer}");
    let before = passes_run(&session);
    assert!(before > 0, "no pass line: {}", session.stderr());

    // One file changes on disk; four requests come at once.
    let changed = ws.path("b0000.p");
    let mut body = std::fs::read_to_string(&changed).unwrap();
    body.push_str("iWork = 2.\n");
    std::fs::write(&changed, body).unwrap();
    let mut params = position(&caller, &text, "doWork", 0);
    params["context"] = json!({"includeDeclaration": true});
    let ids: Vec<u64> = (0..4).map(|_| 9_000 + next_id()).collect();
    for id in &ids {
        session.send(json!({
            "jsonrpc": "2.0", "id": id, "method": "textDocument/references", "params": params
        }));
    }
    let mut left = ids.clone();
    while !left.is_empty() {
        let message = session.wait_for(|_| true);
        if let Some(at) = left.iter().position(|id| message["id"] == json!(id))
            && message.get("method").is_none()
        {
            assert!(message.get("error").is_none(), "{message}");
            left.remove(at);
        }
    }
    // The four requests find the index out of date, and one pass serves all
    // of them. Counts and not times: a loaded machine changes the time.
    assert_eq!(
        passes_run(&session) - before,
        1,
        "the passes after the change: {}",
        session.stderr()
    );
}

#[test]
fn a_cancel_stops_the_wait_for_the_workspace_pass() {
    // The pass waits at `held.p` until the test makes `release`.
    let scratch = tempfile::tempdir().unwrap();
    let release = scratch.path().join("release");
    let held = format!(
        "/* OXABL-TEST-HOLD:daemon.pass-file@120000|{}| */\nDEFINE VARIABLE iHeld AS INTEGER NO-UNDO.\n",
        release.display()
    );
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("lib/util.p", WIDE_UTIL),
        ("a0000.p", WIDE_CALLER),
        ("held.p", &held),
    ]);
    let caller = ws.path("a0000.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, WIDE_CALLER);
    // The first search waits for the workspace pass.
    let id = ask_references(&mut session, &caller, WIDE_CALLER);
    wait::until("the workspace pass is held", || {
        session.stderr().contains("oxabl-test: workspace pass held")
    });
    cancel(&mut session, id);
    let (cancelled, _, _) = wait_answer(&mut session, id);
    assert_eq!(cancelled["error"]["code"], json!(-32800), "{cancelled}");
    // The pass goes on; the next request waits for the rest of it, and searches.
    std::fs::write(&release, "").unwrap();
    let answer = answered_references(&mut session, &caller, WIDE_CALLER);
    assert!(answer.get("error").is_none(), "{answer}");
}

#[test]
fn a_cancel_stops_a_search_between_files() {
    // The analysis of each caller waits until the test makes `release`, so the
    // search holds one file on each of its threads and has the rest to do.
    const CALLERS: usize = 400;
    let scratch = tempfile::tempdir().unwrap();
    let release = scratch.path().join("release");
    let held = format!(
        "/* OXABL-TEST-HOLD:daemon.reference-unit@120000|{}| */\n{WIDE_CALLER}",
        release.display()
    );
    let names: Vec<String> = (0..CALLERS).map(|n| format!("a{n:04}.p")).collect();
    let mut files: Vec<(&str, &str)> = vec![("oxabl.toml", CONFIG), ("lib/util.p", WIDE_UTIL)];
    files.extend(names.iter().map(|name| (name.as_str(), held.as_str())));
    let ws = Workspace::new(&files);
    let util = ws.path("lib/util.p");
    let launch = session::Launch {
        env: &[("OXABL_TEST_TALLY", "1")],
        ..session::Launch::default()
    };
    let mut session = Session::launch_with(&ws.root, json!({"capabilities": {}}), launch, |_| {})
        .await_initialize()
        .0;
    session.open(&util, WIDE_UTIL);
    let id = ask_references(&mut session, &util, WIDE_UTIL);
    wait::until("an analysis is held", || {
        session.stderr().contains("oxabl-test: reference unit held")
    });
    // The answer comes while the files in progress are held.
    cancel(&mut session, id);
    let (cancelled, _, _) = wait_answer(&mut session, id);
    assert_eq!(cancelled["error"]["code"], json!(-32800), "{cancelled}");
    // A second search takes turns with whatever is left of the cancelled one, so
    // it ends after that one. A cancelled search takes no more files.
    std::fs::write(&release, "").unwrap();
    let answer = answered_references(&mut session, &util, WIDE_UTIL);
    assert!(answer.get("error").is_none(), "{answer}");
    let analysed = session
        .stderr()
        .matches("oxabl-test: tally daemon.reference-unit ")
        .count();
    assert!(
        analysed < CALLERS + CALLERS / 2,
        "{analysed} analyses for one search of {CALLERS} callers and a cancelled one"
    );
}

#[test]
fn a_cancelled_search_answers_request_cancelled() {
    let ws = wide_workspace();
    let caller = ws.path("a0000.p");
    let mut session = Session::start(&ws.root);
    session.open(&caller, WIDE_CALLER);
    let id = 9_000 + next_id();
    let mut params = position(&caller, WIDE_CALLER, "doWork", 0);
    params["context"] = json!({"includeDeclaration": true});
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "textDocument/references", "params": params
    }));
    session.send(json!({"jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": id}}));
    let (answer, _, _) = wait_answer(&mut session, id);
    assert_eq!(answer["error"]["code"], json!(-32800), "{answer}");
}

/// The bare `ItemNum` stands before any record is in scope, so it names nothing.
const SHOP_FIELDS: &str =
    "DISPLAY ItemNum.\nFIND FIRST Item NO-LOCK NO-ERROR.\nDISPLAY Item.ItemNum.\n";

#[test]
fn a_name_like_the_referent_that_does_not_resolve_is_counted() {
    let config = "[workspace]\nname = \"references\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
    let ws = Workspace::new(&[
        ("oxabl.toml", config),
        ("db/shop.df", SHOP),
        ("fields.p", SHOP_FIELDS),
        ("reads-too.p", READS_TOO),
    ]);
    let path = ws.path("fields.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, SHOP_FIELDS);
    let (_, shown, _) = references_logged(&mut session, &path, SHOP_FIELDS, "ItemNum.\n", 1);
    assert_eq!(shown.len(), 1, "{shown:?}");
    assert!(
        shown[0].contains("1 name(s) `itemnum` in fields.p did not resolve"),
        "{shown:?}"
    );
}

const SHARED_TT: &str = "DEFINE NEW SHARED TEMP-TABLE ttShared NO-UNDO\n    FIELD amount AS INTEGER.\n\
    CREATE ttShared.\nttShared.amount = 1.\n";

#[test]
fn a_field_of_a_shared_temp_table_is_said_to_be_short() {
    let ws = Workspace::new(&[("oxabl.toml", CONFIG), ("tt.p", SHARED_TT)]);
    let path = ws.path("tt.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, SHARED_TT);
    let (found, shown, _) = references_logged(&mut session, &path, SHARED_TT, "amount = 1", 0);
    assert_eq!(found.len(), 2, "{found:?}");
    // That gap alone: the joined message hides no other one.
    assert_eq!(
        shown,
        vec![
            "oxabl: references may be incomplete: `amount` is a field of the shared \
             temp-table `ttShared`: other programs that define it SHARED are not searched"
                .to_string()
        ]
    );
}

const LOCAL_TT: &str = "DEFINE TEMP-TABLE tt NO-UNDO\n    FIELD amount AS INTEGER.\n\
    CREATE tt.\ntt.amount = 1.\nDISPLAY tt.amount.\n";

#[test]
fn a_qualified_field_of_a_local_temp_table_is_complete() {
    let ws = Workspace::new(&[("oxabl.toml", CONFIG), ("tt.p", LOCAL_TT)]);
    let path = ws.path("tt.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, LOCAL_TT);
    let (found, shown, logged) = references_logged(&mut session, &path, LOCAL_TT, "amount = 1", 0);
    let expected: Vec<Value> = (0..3)
        .map(|n| location(&path, LOCAL_TT, "amount", n))
        .collect();
    assert_eq!(found, sorted(expected));
    assert_eq!(shown, Vec::<String>::new());
    assert_eq!(logged, Vec::<String>::new());
}

/// A program with `n` variables and `n` calls of one function.
fn many_calls(n: usize) -> String {
    let mut text =
        String::from("FUNCTION fnOne RETURNS INTEGER ():\n    RETURN 1.\nEND FUNCTION.\n");
    for at in 0..n {
        text.push_str(&format!("DEFINE VARIABLE v{at} AS INTEGER NO-UNDO.\n"));
    }
    for at in 0..n {
        text.push_str(&format!("v{at} = fnOne().\n"));
    }
    text
}

/// The work of one outgoing calls request for a program of `n` calls: the
/// spans its lookups examined and the steps of its walk over the calls, as the
/// daemon of a session started with `OXABL_TEST_TALLY` counts them. Counts and
/// not times: a loaded machine changes the time and not the work.
fn outgoing_work(n: usize) -> usize {
    let text = many_calls(n);
    let ws = Workspace::new(&[("oxabl.toml", CONFIG), ("many.p", &text)]);
    let path = ws.path("many.p");
    let launch = session::Launch {
        env: &[("OXABL_TEST_TALLY", "1")],
        ..session::Launch::default()
    };
    let mut session = Session::launch_with(&ws.root, json!({"capabilities": {}}), launch, |_| {})
        .await_initialize()
        .0;
    session.open(&path, &text);
    let program = item(&mut session, &path, &text, "\nDEFINE", 0);
    let before = work_counted(&session, &path);
    let (result, _) = ask(
        &mut session,
        "callHierarchy/outgoingCalls",
        json!({"item": program}),
    );
    assert_eq!(result[0]["fromRanges"].as_array().unwrap().len(), n);
    work_counted(&session, &path) - before
}

/// The steps of the outgoing calls and the spans examined so far in the unit
/// of `file`, from the last tally lines of each event.
fn work_counted(session: &Session, file: &Path) -> usize {
    let label = format!("references {}", file.display());
    let stderr = session.stderr();
    ["references.outgoing_step", "navigation.span_scan"]
        .iter()
        .map(|event| {
            let prefix = format!("oxabl-test: tally {event} ");
            stderr
                .lines()
                .filter_map(|line| line.strip_prefix(prefix.as_str()))
                .filter_map(|rest| {
                    let (count, named) = rest.split_once(' ')?;
                    (named == label).then(|| count.parse::<usize>().unwrap())
                })
                .next_back()
                .unwrap_or(0)
        })
        .sum()
}

#[test]
fn outgoing_calls_cost_work_linear_in_the_calls() {
    let small = outgoing_work(500);
    let large = outgoing_work(8_000);
    eprintln!("outgoing calls: 500 in {small} steps, 8,000 in {large}");
    assert!(
        small >= 500,
        "the request counted {small} steps for 500 calls"
    );
    // Linear is 16 times; a lookup that examines more spans as the unit grows
    // is about 256 times.
    assert!(
        large <= small * 20,
        "500 calls took {small} steps, 8,000 took {large}"
    );
}

const FORMS: &str = "DEFINE TEMP-TABLE ttL NO-UNDO LIKE Item.\nCREATE ttL.\nttL.ItemNum = 1.\n\
    DISPLAY ttL.ItemNum.\n";

#[test]
fn a_field_of_a_like_temp_table_is_not_the_database_field() {
    let config = "[workspace]\nname = \"references\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
    let ws = Workspace::new(&[
        ("oxabl.toml", config),
        ("db/shop.df", SHOP),
        ("forms.p", FORMS),
        ("reads.p", READS),
    ]);
    let forms = ws.path("forms.p");
    let reads = ws.path("reads.p");
    let mut session = Session::start(&ws.root);

    // From the temp-table's field: its uses, and nothing of the table.
    session.open(&forms, FORMS);
    let (found, shown, _) = references_logged(&mut session, &forms, FORMS, "ItemNum = 1", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&forms, FORMS, "ItemNum", 0),
            location(&forms, FORMS, "ItemNum", 1),
        ])
    );
    assert_eq!(shown, Vec::<String>::new());
    // Go to definition still goes to the database field it copies.
    let (definition, _) = ask(
        &mut session,
        "textDocument/definition",
        position(&forms, FORMS, "ItemNum = 1", 0),
    );
    assert_eq!(
        definition[0]["uri"],
        json!(file_uri(&ws.path("db/shop.df"))),
        "{definition}"
    );

    // From the database field: no use of the temp-table's field.
    session.open(&reads, READS);
    let (found, _, _) = references_logged(&mut session, &reads, READS, "ItemNum", 0);
    let in_forms: Vec<&Value> = found
        .iter()
        .filter(|place| place["uri"] == json!(file_uri(&forms)))
        .collect();
    assert_eq!(in_forms, Vec::<&Value>::new());
    assert!(
        found.contains(&location(&reads, READS, "ItemNum", 0)),
        "{found:?}"
    );
}

const BARE_FORMS: &str = "DEFINE TEMP-TABLE ttL NO-UNDO LIKE Item.\n\
    DEFINE TEMP-TABLE ttM NO-UNDO LIKE ttL.\n\
    DEFINE BUFFER bL FOR ttL.\n\
    FOR EACH ttL:\n    DISPLAY ItemNum.\nEND.\n\
    FOR EACH bL WHERE ItemNum = 2:\n    DISPLAY bL.ItemNum.\nEND.\n\
    FOR EACH ttM:\n    DISPLAY ItemNum.\nEND.\n";

#[test]
fn an_unqualified_field_of_a_like_temp_table_is_not_the_database_field() {
    let config = "[workspace]\nname = \"references\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
    let ws = Workspace::new(&[
        ("oxabl.toml", config),
        ("db/shop.df", SHOP),
        ("bare.p", BARE_FORMS),
        ("reads.p", READS),
    ]);
    let bare = ws.path("bare.p");
    let reads = ws.path("reads.p");
    let mut session = Session::start(&ws.root);

    // The bare name in a loop over `ttL`: the uses of `ttL`'s field, through
    // its buffer too, and none of `ttM`'s copy or of the database field.
    session.open(&bare, BARE_FORMS);
    let (found, shown, _) = references_logged(&mut session, &bare, BARE_FORMS, "ItemNum", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&bare, BARE_FORMS, "ItemNum", 0),
            location(&bare, BARE_FORMS, "ItemNum", 1),
            location(&bare, BARE_FORMS, "ItemNum", 2),
        ])
    );
    assert_eq!(shown, Vec::<String>::new());
    // The copy in `ttM` is a field of its own.
    let (found, _, _) = references_logged(&mut session, &bare, BARE_FORMS, "ItemNum", 3);
    assert_eq!(found, vec![location(&bare, BARE_FORMS, "ItemNum", 3)]);
    // Go to definition still goes to the database field.
    let (definition, _) = ask(
        &mut session,
        "textDocument/definition",
        position(&bare, BARE_FORMS, "ItemNum", 0),
    );
    assert_eq!(
        definition[0]["uri"],
        json!(file_uri(&ws.path("db/shop.df"))),
        "{definition}"
    );

    // From the database field: nothing of the temp-tables' fields.
    session.open(&reads, READS);
    let (found, _, _) = references_logged(&mut session, &reads, READS, "ItemNum", 0);
    let in_bare: Vec<&Value> = found
        .iter()
        .filter(|place| place["uri"] == json!(file_uri(&bare)))
        .collect();
    assert_eq!(in_bare, Vec::<&Value>::new());
}

const UNMODELLED: &str = "DEFINE VARIABLE gcName AS CHARACTER NO-UNDO.\ngcName = \"a\".\n\
    FOO BAR ((( gcName +++ .\ngcName = \"b\".\nDISPLAY gcName.\n";
const DAMAGED: &str = "DEFINE VARIABLE gcName AS CHARACTER NO-UNDO.\n\
    FIND FIRST Item. Item.ItemNum = (2. gcName = \"a\".\nDISPLAY gcName.\n";

#[test]
fn a_unit_the_search_cannot_read_whole_says_it_can_miss_uses() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("u.p", UNMODELLED),
        ("d.p", DAMAGED),
        ("ok.p", VARS),
    ]);
    let unmodelled = ws.path("u.p");
    let damaged = ws.path("d.p");
    let ok = ws.path("ok.p");
    let mut session = Session::start(&ws.root);

    // A name in a statement form that oxabl does not model.
    session.open(&unmodelled, UNMODELLED);
    let (_, shown, _) = references_logged(&mut session, &unmodelled, UNMODELLED, "gcName", 0);
    assert_eq!(shown.len(), 1, "{shown:?}");
    assert!(
        shown[0].contains("`gcName` is named in a statement of u.p that oxabl does not model"),
        "{shown:?}"
    );

    // A file with a parse error.
    session.open(&damaged, DAMAGED);
    let (_, shown, _) = references_logged(&mut session, &damaged, DAMAGED, "gcName", 0);
    assert_eq!(shown.len(), 1, "{shown:?}");
    assert!(
        shown[0].contains("d.p has parse errors") && shown[0].contains("can be missed"),
        "{shown:?}"
    );

    // A whole unit gives no warning.
    session.open(&ok, VARS);
    let (_, shown, _) = references_logged(&mut session, &ok, VARS, "gcName", 0);
    assert_eq!(shown, Vec::<String>::new());
}

/// A program that calls a method of each of `classes` classes, each class
/// with `lines` lines of body and no include, and one of the same size that
/// calls nothing.
fn class_callers(classes: usize, lines: usize) -> (Workspace, String, String) {
    let mut class_texts = Vec::new();
    for at in 0..classes {
        let mut text = format!(
            "CLASS app.C{at}:\n    METHOD PUBLIC VOID Work():\n        DEFINE VARIABLE i AS INTEGER NO-UNDO.\n"
        );
        for _ in 0..lines {
            text.push_str("        i = i + 1.\n");
        }
        text.push_str("    END METHOD.\nEND CLASS.\n");
        class_texts.push((format!("app/C{at}.cls"), text));
    }
    let mut caller = String::from("DEFINE VARIABLE iCount AS INTEGER NO-UNDO.\n");
    let mut plain = caller.clone();
    for at in 0..classes {
        caller.push_str(&format!(
            "DEFINE VARIABLE o{at} AS app.C{at} NO-UNDO.\no{at} = NEW app.C{at}().\no{at}:Work().\n"
        ));
        plain.push_str(&format!(
            "DEFINE VARIABLE v{at} AS INTEGER NO-UNDO.\nv{at} = {at}.\nv{at} = v{at} + 1.\n"
        ));
    }
    caller.push_str("iCount = iCount + 1.\n");
    plain.push_str("iCount = iCount + 1.\n");
    let mut files: Vec<(&str, &str)> = vec![
        ("oxabl.toml", CONFIG),
        ("caller.p", caller.as_str()),
        ("plain.p", plain.as_str()),
    ];
    files.extend(
        class_texts
            .iter()
            .map(|(name, text)| (name.as_str(), text.as_str())),
    );
    (Workspace::new(&files), caller, plain)
}

/// The sites of `file` that the search resolved so far, as the daemon of a
/// session started with `OXABL_TEST_TALLY` reports them.
fn resolved_sites(session: &Session, file: &Path) -> usize {
    let label = format!("references {}", file.display());
    session
        .stderr()
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: tally references.site_keys "))
        .filter_map(|rest| {
            let (count, named) = rest.split_once(' ')?;
            (named == label).then(|| count.parse::<usize>().unwrap())
        })
        .next_back()
        .unwrap_or(0)
}

#[test]
fn a_local_name_costs_no_resolution_of_class_calls() {
    let (ws, caller, plain) = class_callers(200, 300);
    let caller_path = ws.path("caller.p");
    let plain_path = ws.path("plain.p");
    let launch = session::Launch {
        env: &[("OXABL_TEST_TALLY", "1")],
        ..session::Launch::default()
    };
    let mut session = Session::launch_with(&ws.root, json!({"capabilities": {}}), launch, |_| {})
        .await_initialize()
        .0;
    session.open(&caller_path, &caller);
    session.open(&plain_path, &plain);
    let (found, _, _) = references_logged(&mut session, &plain_path, &plain, "iCount + 1", 0);
    assert_eq!(found.len(), 3, "{found:?}");
    let base = resolved_sites(&session, &plain_path);
    let (found, _, _) = references_logged(&mut session, &caller_path, &caller, "iCount + 1", 0);
    assert_eq!(found.len(), 3, "{found:?}");
    let calls = resolved_sites(&session, &caller_path);
    // The class of each call is resolved only for a name that the call can
    // be: not for a local variable. So the sites that the search resolves are
    // those that spell the name, however many calls the unit holds.
    assert!(
        base > 0,
        "the search of the unit with no calls resolved no site"
    );
    assert_eq!(
        calls, base,
        "the search resolved {calls} sites in a unit that calls 200 classes, {base} in one that calls none"
    );
}

const ABBREVIATED: &str = "FIND FIRST Item NO-LOCK NO-ERROR.\nDISPLAY Item.ItemN.\n";

#[test]
fn an_abbreviated_field_name_is_a_reference() {
    let config = "[workspace]\nname = \"references\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
    let ws = Workspace::new(&[
        ("oxabl.toml", config),
        ("db/shop.df", SHOP),
        ("reads.p", READS),
        ("short.p", ABBREVIATED),
    ]);
    let reads = ws.path("reads.p");
    let mut session = Session::start(&ws.root);
    session.open(&reads, READS);
    let (found, _, _) = references_logged(&mut session, &reads, READS, "ItemNum", 0);
    assert!(
        found.contains(&location(&ws.path("short.p"), ABBREVIATED, "ItemN", 0)),
        "{found:?}"
    );
}

const SCHEMA_CONFIG: &str = "[workspace]\nname = \"references\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n";

const SHOP_LINES: &str = "ADD TABLE \"Item\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"ItemNum\" OF \"Item\" AS integer\n  FORMAT \">>>>9\"\n\n\
    ADD TABLE \"Line\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"LineNum\" OF \"Line\" AS integer\n  FORMAT \">>>>9\"\n\n";

/// The warnings that the references of `needle` (its first occurrence) give in
/// a workspace of one program, `text`, and the shop schema.
fn warnings_in_one_program(text: &str, needle: &str) -> Vec<String> {
    let ws = Workspace::new(&[
        ("oxabl.toml", SCHEMA_CONFIG),
        ("db/shop.df", SHOP_LINES),
        ("one.p", text),
    ]);
    let path = ws.path("one.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, text);
    let (_, shown, _) = references_logged(&mut session, &path, text, needle, 0);
    shown
}

#[test]
fn a_field_or_buffer_named_in_text_oxabl_does_not_model_says_it_can_miss_uses() {
    let forms = [
        (
            "CHOOSE",
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\nCHOOSE ROW Item.ItemNum.\n",
            "Item.ItemNum",
        ),
        (
            "an unmodelled statement",
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\nUNDERLINE Item.ItemNum.\n",
            "Item.ItemNum",
        ),
        (
            "DEFINE FRAME",
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\nDEFINE FRAME f Item.ItemNum WITH 1 DOWN.\n",
            "Item.ItemNum",
        ),
        (
            "a joined FOR EACH",
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\n\
             FOR EACH Item, EACH Line WHERE Line.LineNum = Item.ItemNum:\nEND.\n",
            "Item.ItemNum",
        ),
        (
            "BY",
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\nFOR EACH Item BY Item.ItemNum:\nEND.\n",
            "Item.ItemNum",
        ),
        (
            "a temp-table field",
            "DEFINE TEMP-TABLE ttZ FIELD a AS INTEGER.\nCREATE ttZ.\nttZ.a = 1.\n\
             UNDERLINE ttZ.a.\n",
            "ttZ.a = 1",
        ),
        (
            "a buffer",
            "DEFINE BUFFER bI FOR Item.\nFIND FIRST bI.\nDISPLAY bI.ItemNum.\nUNDERLINE bI.\n",
            "bI.ItemNum",
        ),
    ];
    for (what, text, needle) in forms {
        let shown = warnings_in_one_program(text, needle);
        assert_eq!(shown.len(), 1, "{what}: {shown:?}");
        assert!(
            shown[0].contains("does not model") && shown[0].contains("one.p"),
            "{what}: {shown:?}"
        );
    }

    // Skipped text that does not hold the name gives no warning.
    let shown = warnings_in_one_program(
        "FIND FIRST Item.\nDISPLAY Item.ItemNum WITH FRAME f TITLE \"t\".\n\
         PUT UNFORMATTED \"x\".\nFOR EACH Line BY Line.LineNum:\nEND.\n",
        "Item.ItemNum",
    );
    assert_eq!(shown, Vec::<String>::new());
}

#[test]
fn damaged_files_give_one_short_gap() {
    let damaged = "FIND FIRST Item.\nDISPLAY Item.ItemNum.\nIF THEN ELSE DISPLAY.\n";
    let names: Vec<String> = (0..50).map(|n| format!("dam{n:02}.p")).collect();
    let mut files: Vec<(&str, &str)> = vec![
        ("oxabl.toml", SCHEMA_CONFIG),
        ("db/shop.df", SHOP),
        ("reads.p", READS),
    ];
    files.extend(names.iter().map(|name| (name.as_str(), damaged)));
    let ws = Workspace::new(&files);
    let reads = ws.path("reads.p");
    let mut session = Session::start(&ws.root);
    session.open(&reads, READS);
    let (_, shown, logged) = references_logged(&mut session, &reads, READS, "ItemNum", 0);
    assert_eq!(shown.len(), 1, "{shown:?}");
    assert!(
        shown[0].len() < 300,
        "{} characters: {shown:?}",
        shown[0].len()
    );
    assert!(
        shown[0].contains("50 file(s) have parse errors, such as dam"),
        "{shown:?}"
    );
    // The log holds the same text and the standing gap, each short.
    assert_eq!(logged.len(), 2, "{logged:?}");
    assert!(logged.iter().all(|line| line.len() < 300), "{logged:?}");
}

/// The warnings, of those that say the text oxabl does not model can hold
/// uses, that the references of `needle` give.
fn unmodelled_warnings(text: &str, needle: &str) -> Vec<String> {
    warnings_in_one_program(text, needle)
        .into_iter()
        .filter(|warning| warning.contains("does not model"))
        .collect()
}

#[test]
fn names_in_text_the_parser_reads_and_drops_say_it_can_miss_uses() {
    let field = "FIND FIRST Item.\nDISPLAY Item.ItemNum.\n";
    let forms = [
        (
            "a FIELDS list",
            format!("{field}FOR EACH Item FIELDS (ItemNum) NO-LOCK:\nEND.\n"),
            "ItemNum",
        ),
        (
            "a BUFFER-COPY EXCEPT list",
            format!("{field}BUFFER-COPY Item EXCEPT ItemNum TO Item.\n"),
            "ItemNum",
        ),
        (
            "a temp-table LIKE EXCEPT list",
            format!("{field}DEFINE TEMP-TABLE tt LIKE Item EXCEPT ItemNum.\n"),
            "ItemNum",
        ),
        (
            "a PRESELECT BY",
            format!("{field}REPEAT PRESELECT EACH Item BY Item.ItemNum:\nEND.\n"),
            "ItemNum",
        ),
        (
            "a variable in a PRESELECT WHERE",
            "DEFINE VARIABLE gcV AS INTEGER NO-UNDO.\ngcV = 1.\n\
             REPEAT PRESELECT EACH Item WHERE Item.ItemNum = gcV:\nEND.\n"
                .to_string(),
            "gcV",
        ),
    ];
    for (what, text, needle) in forms {
        let shown = unmodelled_warnings(&text, needle);
        assert_eq!(shown.len(), 1, "{what}: {shown:?}");
    }

    // The same statements without the dropped part give no warning.
    let shown = unmodelled_warnings(
        &format!(
            "{field}FOR EACH Line NO-LOCK:\nEND.\nBUFFER-COPY Line TO Line.\n\
             REPEAT PRESELECT EACH Line:\nEND.\n"
        ),
        "ItemNum",
    );
    assert_eq!(shown, Vec::<String>::new());
}

#[test]
fn a_routine_or_a_variable_named_in_skipped_text_says_it_can_miss_uses() {
    let function = "FUNCTION fnX RETURNS INTEGER ():\n    RETURN 1.\nEND FUNCTION.\n\
                    DISPLAY fnX().\n";
    let forms = [
        (
            "BY",
            format!("{function}FOR EACH Item BY fnX():\nEND.\n"),
            "fnX",
        ),
        (
            "a joined WHERE",
            format!("{function}FOR EACH Item, EACH Line WHERE Line.LineNum = fnX():\nEND.\n"),
            "fnX",
        ),
        (
            "an unmodelled statement",
            format!("{function}UNDERLINE fnX().\n"),
            "fnX",
        ),
        (
            "DEFINE FRAME",
            format!("{function}DEFINE FRAME f fnX() WITH 1 DOWN.\n"),
            "fnX",
        ),
        (
            "a variable in a joined WHERE",
            "DEFINE VARIABLE gcV AS INTEGER NO-UNDO.\ngcV = 1.\n\
             FOR EACH Item, EACH Line WHERE Line.LineNum = gcV:\nEND.\n"
                .to_string(),
            "gcV",
        ),
    ];
    for (what, text, needle) in forms {
        let shown = unmodelled_warnings(&text, needle);
        assert_eq!(shown.len(), 1, "{what}: {shown:?}");
    }

    // The incoming calls read the same gap.
    let text = format!("{function}FOR EACH Item BY fnX():\nEND.\n");
    let ws = Workspace::new(&[
        ("oxabl.toml", SCHEMA_CONFIG),
        ("db/shop.df", SHOP_LINES),
        ("one.p", &text),
    ]);
    let path = ws.path("one.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, &text);
    let function_item = item(&mut session, &path, &text, "fnX", 0);
    let (_, shown) = ask(
        &mut session,
        "callHierarchy/incomingCalls",
        json!({"item": function_item}),
    );
    assert!(
        shown
            .iter()
            .any(|warning| warning.contains("does not model")),
        "{shown:?}"
    );

    // The name in a string literal is no use of it.
    let shown = unmodelled_warnings(&format!("{function}UNDERLINE \"fnX\" 'fnX'.\n"), "fnX");
    assert_eq!(shown, Vec::<String>::new());
    // A stray quote hides nothing that follows it.
    let shown = unmodelled_warnings(&format!("{function}UNDERLINE \"a fnX().\n"), "fnX");
    assert_eq!(shown.len(), 1, "{shown:?}");
}

#[test]
fn a_prefix_of_a_field_name_in_skipped_text_counts_from_three_letters() {
    let text = |word: &str| {
        format!(
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\nDEFINE BUFFER bI FOR Item.\n\
             UNDERLINE bI.{word}.\n"
        )
    };
    for word in ["ItemN", "Ite", "itemnum"] {
        let shown = unmodelled_warnings(&text(word), "ItemNum");
        assert_eq!(shown.len(), 1, "{word}: {shown:?}");
    }
    for word in ["It", "Xtem", "ItemNumber"] {
        let shown = unmodelled_warnings(&text(word), "ItemNum");
        assert_eq!(shown, Vec::<String>::new(), "{word}");
    }
}

const TABLES_AS_PARAMETERS: &str = "DEFINE TEMP-TABLE ttZ NO-UNDO FIELD a AS INTEGER.\n\
    DEFINE TEMP-TABLE ttY NO-UNDO FIELD b AS INTEGER.\n\
    DEFINE DATASET dsZ FOR ttZ, ttY\n    DATA-RELATION r FOR ttZ, ttY RELATION-FIELDS (a, b).\n\
    DEFINE INPUT PARAMETER TABLE FOR ttZ.\n\
    DEFINE OUTPUT PARAMETER TABLE FOR ttZ.\n\
    CREATE ttZ.\n";

#[test]
fn a_temp_table_named_in_a_parameter_or_a_dataset_is_a_reference() {
    let ws = Workspace::new(&[("oxabl.toml", CONFIG), ("p.p", TABLES_AS_PARAMETERS)]);
    let path = ws.path("p.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, TABLES_AS_PARAMETERS);
    let (found, shown, _) = references_logged(&mut session, &path, TABLES_AS_PARAMETERS, "ttZ", 0);
    // The definition, the dataset's buffer list and its relation, the two
    // parameters and the use.
    let places: Vec<Value> = (0..6)
        .map(|at| location(&path, TABLES_AS_PARAMETERS, "ttZ", at))
        .collect();
    assert_eq!(found, sorted(places), "{shown:?}");
    // The other temp-table of the dataset: its list and its relation.
    let (found, _, _) = references_logged(&mut session, &path, TABLES_AS_PARAMETERS, "ttY", 0);
    assert_eq!(found.len(), 3, "{found:?}");
    // From the name in a parameter: the same temp-table.
    let (found, _, _) = references_logged(&mut session, &path, TABLES_AS_PARAMETERS, "ttZ", 3);
    assert_eq!(found.len(), 6, "{found:?}");
    let (definition, _) = ask(
        &mut session,
        "textDocument/definition",
        position(&path, TABLES_AS_PARAMETERS, "ttZ", 4),
    );
    assert_eq!(
        definition,
        json!([location(&path, TABLES_AS_PARAMETERS, "ttZ", 0)]),
        "{definition}"
    );
}

const DATASET_PARAMETER: &str = "DEFINE TEMP-TABLE ttZ NO-UNDO FIELD a AS INTEGER.\n\
    DEFINE DATASET dsZ FOR ttZ.\n\
    PROCEDURE load:\n    DEFINE INPUT-OUTPUT PARAMETER DATASET FOR dsZ.\nEND PROCEDURE.\n";

#[test]
fn a_dataset_named_in_a_parameter_is_a_reference() {
    let ws = Workspace::new(&[("oxabl.toml", CONFIG), ("p.p", DATASET_PARAMETER)]);
    let path = ws.path("p.p");
    let mut session = Session::start(&ws.root);
    session.open(&path, DATASET_PARAMETER);
    let (found, shown, _) = references_logged(&mut session, &path, DATASET_PARAMETER, "dsZ", 0);
    assert_eq!(
        found,
        sorted(vec![
            location(&path, DATASET_PARAMETER, "dsZ", 0),
            location(&path, DATASET_PARAMETER, "dsZ", 1),
        ]),
        "{shown:?}"
    );
}

#[test]
fn a_damaged_or_skipped_include_names_its_own_file_once() {
    let inc_damaged = "IF THEN ELSE DISPLAY.\n";
    let inc_skipped = "UNDERLINE Item.ItemNum.\n";
    let unit = "FIND FIRST Item.\nDISPLAY Item.ItemNum.\n";
    for (what, include, expected) in [
        ("damaged", inc_damaged, "inc.i has parse errors"),
        ("skipped", inc_skipped, "of inc.i that oxabl does not model"),
    ] {
        let units: Vec<(String, String)> = ["a.p", "b.p", "c.p"]
            .iter()
            .map(|name| (name.to_string(), format!("{{inc.i}}\n{unit}")))
            .collect();
        let mut files: Vec<(&str, &str)> = vec![
            ("oxabl.toml", SCHEMA_CONFIG),
            ("db/shop.df", SHOP_LINES),
            ("inc.i", include),
        ];
        files.extend(units.iter().map(|(n, t)| (n.as_str(), t.as_str())));
        let ws = Workspace::new(&files);
        let a = ws.path("a.p");
        let mut session = Session::start(&ws.root);
        session.open(&a, &units[0].1);
        let (_, shown, _) = references_logged(&mut session, &a, &units[0].1, "ItemNum", 0);
        assert_eq!(shown.len(), 1, "{what}: {shown:?}");
        assert!(
            shown[0].contains(expected) && !shown[0].contains("file(s)"),
            "{what}: {shown:?}"
        );
    }
}

#[test]
fn the_gaps_of_many_files_fold_into_one_line_for_each_kind() {
    let kinds = [
        (
            "unmodelled",
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\nUNDERLINE Item.ItemNum.\n",
            "20 file(s)",
            "does not model",
        ),
        (
            "unresolved",
            "DISPLAY ItemNum.\nFIND FIRST Item NO-LOCK NO-ERROR.\nDISPLAY Item.ItemNum.\n",
            "20 name(s)",
            "did not resolve",
        ),
    ];
    for (what, text, count, reason) in kinds {
        let names: Vec<String> = (0..20).map(|n| format!("f{n:02}.p")).collect();
        let mut files: Vec<(&str, &str)> = vec![
            ("oxabl.toml", SCHEMA_CONFIG),
            ("db/shop.df", SHOP_LINES),
            ("reads.p", "FIND FIRST Item.\nDISPLAY Item.ItemNum.\n"),
        ];
        files.extend(names.iter().map(|name| (name.as_str(), text)));
        let ws = Workspace::new(&files);
        let reads = ws.path("reads.p");
        let mut session = Session::start(&ws.root);
        session.open(&reads, "FIND FIRST Item.\nDISPLAY Item.ItemNum.\n");
        let (_, shown, logged) = references_logged(
            &mut session,
            &reads,
            "FIND FIRST Item.\nDISPLAY Item.ItemNum.\n",
            "ItemNum",
            0,
        );
        assert_eq!(shown.len(), 1, "{what}: {shown:?}");
        assert!(
            shown[0].len() < 300
                && shown[0].contains(count)
                && shown[0].contains("such as f")
                && shown[0].contains(reason),
            "{what}: {shown:?}"
        );
        assert!(
            logged.iter().all(|line| line.len() < 300),
            "{what}: {logged:?}"
        );
    }
}

#[test]
fn include_variable_references_ignore_recovered_and_unmodelled_files_while_program_references_keep_them()
 {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("vars.i", VARS),
        ("uses-vars.p", USES_VARS),
        ("lib/util.p", UTIL),
        ("main.p", MAIN),
        ("defs.i", DEFS),
        ("broken.p", "DO:\nEND.\nDO:\n  MESSAGE \"unclosed\".\n"),
        ("unmod.p", "UNDERLINE orders.nothere:two().\n"),
    ]);
    let uses = ws.path("uses-vars.p");
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&uses, USES_VARS);
    session.open(&main, MAIN);

    // Include-only search: parse-recovered and unmodelled files cannot hide an
    // include edge to `vars.i`.
    let (found, shown, logged) = references_logged(&mut session, &uses, USES_VARS, "gcName", 0);
    assert_eq!(found.len(), 2, "{found:?}");
    assert_eq!(shown, Vec::<String>::new());
    assert_eq!(logged, Vec::<String>::new());

    // Program search: non-include questions still report workspace degradations
    // and name the first files.
    let (_, shown, logged) = references_logged(&mut session, &main, MAIN, "lib/util.p", 0);
    assert_eq!(shown, Vec::<String>::new());
    assert_eq!(logged.len(), 1, "{logged:?}");
    assert!(
        logged[0].contains("2 file(s) of the workspace have an incomplete dependency set")
            && logged[0].contains("broken.p: parse error")
            && logged[0].contains("unmod.p: unmodelled statement"),
        "{logged:?}"
    );
}

#[test]
fn an_unresolved_include_of_any_name_is_a_gap_of_a_search_that_asks_only_for_includers() {
    // The file that `{nowhere.i}` names is outside the view of oxabl and can
    // include `vars.i`, so its name never narrows the gap.
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("vars.i", VARS),
        ("uses-vars.p", USES_VARS),
        ("other.p", "{nowhere.i}\n"),
    ]);
    let uses = ws.path("uses-vars.p");
    let mut session = Session::start(&ws.root);
    session.open(&uses, USES_VARS);
    let (found, shown, logged) = references_logged(&mut session, &uses, USES_VARS, "gcName", 0);
    assert_eq!(found.len(), 2, "{found:?}");
    assert_eq!(shown, Vec::<String>::new());
    assert_eq!(logged.len(), 1, "{logged:?}");
    assert!(
        logged[0].contains("1 file(s) of the workspace cannot be read in full")
            && logged[0].contains("other.p: include `nowhere.i` did not resolve"),
        "{logged:?}"
    );
}

const TRIGGER_PROGRAM: &str = "PROCEDURE hello:\nEND PROCEDURE.\n";
const TRIGGER_MAIN: &str = "DEFINE BUTTON b.\nON CHOOSE OF b PERSISTENT RUN prog.p.\n";

#[test]
fn a_persistent_trigger_that_names_a_program_is_a_reference_and_a_call() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("prog.p", TRIGGER_PROGRAM),
        ("main.p", TRIGGER_MAIN),
    ]);
    let main = ws.path("main.p");
    let prog = ws.path("prog.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, TRIGGER_MAIN);

    let (found, _) = references(&mut session, &main, TRIGGER_MAIN, "prog.p", 0, false);
    assert_eq!(
        found,
        vec![location(&main, TRIGGER_MAIN, "prog.p", 0)],
        "find references"
    );

    let program = item(&mut session, &main, TRIGGER_MAIN, "prog.p", 0);
    assert_eq!(program["uri"], json!(file_uri(&prog)));
    let (incoming, _) = calls(&mut session, "incoming", &program);
    assert_eq!(
        incoming,
        vec![call(
            "main.p",
            FILE,
            &main,
            vec![range(TRIGGER_MAIN, "prog.p", 0)]
        )],
        "incoming calls"
    );

    // The main block that holds the trigger calls the program.
    let block = item(&mut session, &main, TRIGGER_MAIN, "\nON", 0);
    let (outgoing, _) = calls(&mut session, "outgoing", &block);
    assert_eq!(
        outgoing,
        vec![call(
            "prog.p",
            FILE,
            &prog,
            vec![range(TRIGGER_MAIN, "prog.p", 0)]
        )],
        "outgoing calls"
    );
}

/// Two triggers of one statement: each name is its own reference.
const WIDGET_TRIGGERS: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
    CREATE BUTTON h TRIGGERS:\n\
    \x20 ON CHOOSE PERSISTENT RUN prog.p.\n\
    \x20 ON LEAVE PERSISTENT RUN other.p.\n\
    END TRIGGERS.\n";

#[test]
fn a_persistent_trigger_of_a_created_widget_is_a_reference() {
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("prog.p", TRIGGER_PROGRAM),
        ("other.p", TRIGGER_PROGRAM),
        ("main.p", WIDGET_TRIGGERS),
    ]);
    let main = ws.path("main.p");
    let mut session = Session::start(&ws.root);
    session.open(&main, WIDGET_TRIGGERS);
    for program in ["prog.p", "other.p"] {
        let (found, _) = references(&mut session, &main, WIDGET_TRIGGERS, program, 0, false);
        assert_eq!(
            found,
            vec![location(&main, WIDGET_TRIGGERS, program, 0)],
            "{program}"
        );
    }
}

#[test]
fn an_event_named_with_no_receiver_is_a_reference_of_the_event() {
    const BASE: &str = "CLASS app.Base:\n\
        \x20 DEFINE PUBLIC EVENT Changed SIGNATURE VOID ().\n\
        \x20 METHOD PUBLIC VOID Fire():\n    Changed:Publish().\n  END METHOD.\n\
        END CLASS.\n";
    const DERIVED: &str = "CLASS app.Derived INHERITS app.Base:\n\
        \x20 METHOD PUBLIC VOID Hook():\n    Changed:Subscribe(THIS-OBJECT:Hook).\n  END METHOD.\n\
        \x20 METHOD PUBLIC VOID Shadow(Changed AS Progress.Lang.Object):\n\
        \x20   Changed:ToString().\n  END METHOD.\n\
        END CLASS.\n";
    const USE: &str = "DEFINE VARIABLE o AS app.Derived NO-UNDO.\n\
        o = NEW app.Derived().\no:Changed:Unsubscribe(o:Hook).\n";
    let ws = Workspace::new(&[
        ("oxabl.toml", CONFIG),
        ("app/Base.cls", BASE),
        ("app/Derived.cls", DERIVED),
        ("use.p", USE),
    ]);
    let (base, derived, user) = (
        ws.path("app/Base.cls"),
        ws.path("app/Derived.cls"),
        ws.path("use.p"),
    );
    let mut session = Session::start(&ws.root);
    session.open(&derived, DERIVED);

    let (found, warnings) = references(&mut session, &derived, DERIVED, "Changed:Sub", 0, true);
    let expected = vec![
        location(&base, BASE, "Changed", 0),
        location(&base, BASE, "Changed", 1),
        location(&derived, DERIVED, "Changed", 0),
        location(&user, USE, "Changed", 0),
    ];
    assert_eq!(found, sorted(expected));
    assert_eq!(warnings, Vec::<String>::new());
}
