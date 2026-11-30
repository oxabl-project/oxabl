//! `oxabl/tools` and `oxabl/tool` through the real `oxabl lsp`: the requests that
//! an editor's language model tools send. They give the answers of the MCP server's
//! tools (`mcp_stdio.rs`) over the buffers of the editor.
//!
//! All fixtures are synthetic ABL.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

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
    let dir = tempfile::tempdir().unwrap();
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
            "hover",
            "outline",
            "references",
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
