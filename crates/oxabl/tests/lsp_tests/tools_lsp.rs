//! `oxabl/tools` and `oxabl/tool` through the real `oxabl lsp`: the requests that
//! an editor's language model tools send. They give the answers of the MCP server's
//! tools (`mcp_stdio.rs`) over the buffers of the editor.
//!
//! All fixtures are synthetic ABL.

use crate::session;

use serde_json::{Value, json};
use session::Session;

const CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"shop.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"Customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n  FORMAT \">>>>9\"\n\n";

const MAIN: &str = "{defs.i}\n\
    PROCEDURE greet:\n\
    \x20   FOR EACH Customer NO-LOCK:\n\
    \x20       MESSAGE Customer.CustNum.\n\
    \x20   END.\n\
    END PROCEDURE.\n\
    RUN greet.\n";

fn tree() -> tempfile::TempDir {
    tree_named("ws-")
}

/// A tree whose directory name starts with `prefix`, so that a marker in it
/// reaches the server through the path of the root.
fn tree_named(prefix: &str) -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix(prefix).tempdir().unwrap();
    let files = [
        ("oxabl.toml", CONFIG),
        ("shop.df", SCHEMA),
        ("main.p", MAIN),
        ("defs.i", "DEFINE VARIABLE giCount AS INTEGER NO-UNDO.\n"),
    ];
    for (name, text) in files {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

#[track_caller]
fn tool(session: &mut Session, arguments: Value) -> Value {
    let answer = session.request("oxabl/tool", arguments);
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

#[test]
fn the_list_is_the_list_of_the_mcp_server() {
    let dir = tree();
    let mut session = Session::start(dir.path());
    let answer = session.request("oxabl/tools", json!({}));
    let mut names: Vec<&str> = answer["result"]
        .as_array()
        .unwrap()
        .iter()
        .map(|tool| tool["name"].as_str().unwrap())
        .collect();
    names.sort_unstable();
    assert_eq!(
        names,
        [
            "check",
            "definition",
            "effects",
            "expand",
            "explain",
            "field_usage",
            "hover",
            "index_usage",
            "outline",
            "references",
            "schema_diff",
            "table_usage",
            "what_if",
            "workspace_symbols"
        ]
    );
}

#[test]
fn each_new_tool_answers_over_the_open_buffer_of_the_editor() {
    let dir = tree();
    let mut session = Session::start(dir.path());
    let unsaved = format!(
        "{MAIN}PROCEDURE extra:\n    FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.\nEND PROCEDURE.\n"
    );
    session.open(&dir.path().join("main.p"), &unsaved);

    let expand = tool(&mut session, json!({"tool": "expand", "path": "main.p"}));
    assert_eq!(expand["is_error"], false, "{expand}");
    let text = expand["text"].as_str().unwrap();
    assert!(text.contains("DEFINE VARIABLE giCount"), "got {text}");
    assert!(!text.contains("{defs.i}"), "got {text}");

    let effects = tool(
        &mut session,
        json!({"tool": "effects", "table": "Customer"}),
    );
    let text = effects["text"].as_str().unwrap();
    assert!(
        text.contains("main.p:2  procedure greet: read NO-LOCK"),
        "got {text}"
    );
    assert!(
        !text.contains("  main:"),
        "the caller is not listed: {text}"
    );
    assert!(
        text.contains("main.p:8  procedure extra: read EXCLUSIVE-LOCK"),
        "the routine of the unsaved buffer is listed: {text}"
    );

    // The usage tools read the unsaved text through the workspace pass, too.
    let usage = tool(
        &mut session,
        json!({"tool": "table_usage", "table": "Customer"}),
    );
    assert_eq!(usage["is_error"], false, "{usage}");
    let text = usage["text"].as_str().unwrap();
    assert!(
        text.contains("main.p:9  procedure extra: read EXCLUSIVE-LOCK"),
        "the statement of the unsaved buffer is listed: {text}"
    );
    assert!(
        text.contains("main.p:3  procedure greet: read NO-LOCK"),
        "got {text}"
    );

    let check = tool(&mut session, json!({"tool": "check", "path": "main.p"}));
    assert_eq!(check["is_error"], false, "{check}");
}

#[test]
fn a_bad_call_is_an_error_response_and_an_unanswerable_one_a_tool_error() {
    let dir = tree();
    let mut session = Session::start(dir.path());
    let bad = session.request("oxabl/tool", json!({"tool": "expand"}));
    assert_eq!(bad["error"]["code"], -32602, "{bad}");
    let unknown = session.request("oxabl/tool", json!({"tool": "nope"}));
    assert_eq!(unknown["error"]["code"], -32602, "{unknown}");

    let outside = tool(
        &mut session,
        json!({"tool": "expand", "path": "/etc/passwd"}),
    );
    assert_eq!(outside["is_error"], true, "{outside}");
    assert!(
        outside["text"]
            .as_str()
            .unwrap()
            .contains("is outside the workspace"),
        "{outside}"
    );
    let missing = tool(&mut session, json!({"tool": "expand", "path": "gone.p"}));
    assert_eq!(missing["is_error"], true, "{missing}");
}

/// A call that holds for `ms` before it answers: the marker is read from the
/// text of the call, in test builds only.
fn held(ms: u32) -> Value {
    json!({"tool": "workspace_symbols", "query": format!("OXABL-TEST-HOLD:daemon.tool@{ms}")})
}

fn send_call(session: &mut Session, call: Value) -> u64 {
    let id = session.next_request_id();
    session.send(json!({"jsonrpc": "2.0", "id": id, "method": "oxabl/tool", "params": call}));
    id
}

fn cancel(session: &mut Session, id: u64) {
    session.send(json!({"jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": id}}));
}

#[test]
fn a_cancelled_call_answers_request_cancelled_and_the_place_is_free_again() {
    // One place: a place that the cancelled call kept would refuse the next call.
    let dir = tree_named("ws-OXABL-TEST-BOUND=lsp.tool-calls@1-");
    let mut session = Session::start(dir.path());
    let id = send_call(&mut session, held(1500));
    std::thread::sleep(std::time::Duration::from_millis(300));
    cancel(&mut session, id);
    let answer = session.wait_for(|m| m["id"] == json!(id));
    assert_eq!(answer["error"]["code"], -32800, "{answer}");

    let again = tool(
        &mut session,
        json!({"tool": "workspace_symbols", "query": "greet"}),
    );
    assert_eq!(again["is_error"], false, "{again}");
}

#[test]
fn a_call_over_the_limit_of_the_workspace_is_refused_until_one_ends() {
    let dir = tree_named("ws-OXABL-TEST-BOUND=lsp.tool-calls@1-");
    let mut session = Session::start(dir.path());
    let first = send_call(&mut session, held(1500));
    std::thread::sleep(std::time::Duration::from_millis(300));
    let second = send_call(&mut session, json!({"tool": "outline", "path": "main.p"}));
    let refused = session.wait_for(|m| m["id"] == json!(second));
    assert_eq!(refused["error"]["code"], -32803, "{refused}");
    let message = refused["error"]["message"].as_str().unwrap();
    assert!(message.contains("at the same time"), "{refused}");

    let done = session.wait_for(|m| m["id"] == json!(first));
    assert!(
        done.get("result").is_some(),
        "the first call is not hurt: {done}"
    );
    let third = tool(&mut session, json!({"tool": "outline", "path": "main.p"}));
    assert_eq!(third["is_error"], false, "the place is free again: {third}");
}

/// The extension finds the place of a name by reading these rows
/// (`clients/vscode/src/lmToolsModel.ts`, `SYMBOL_ROW`): a change of their form
/// fails here, and not only in an editor.
#[test]
fn workspace_symbol_rows_have_the_form_that_the_extension_reads() {
    let dir = tree();
    let mut session = Session::start(dir.path());
    for exact in [false, true] {
        let found = tool(
            &mut session,
            json!({"tool": "workspace_symbols", "query": "GREET", "exact": exact}),
        );
        assert_eq!(found["is_error"], false, "{found}");
        let rows: Vec<&str> = found["text"]
            .as_str()
            .unwrap()
            .lines()
            .filter(|line| line.contains("greet"))
            .collect();
        assert_eq!(rows, ["procedure greet  main.p:2:11"], "exact: {exact}");
    }
    let table = tool(
        &mut session,
        json!({"tool": "workspace_symbols", "query": "Customer", "exact": true}),
    );
    assert!(
        table["text"]
            .as_str()
            .unwrap()
            .contains("table customer  (database table)"),
        "{table}"
    );
}
