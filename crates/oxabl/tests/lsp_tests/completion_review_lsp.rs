//! Completion cases from the first review: the server stays free while a base
//! is refreshed, a root edit does not stall a request in an include, the
//! accessor and shadowing scopes, the keywords of method and function bodies,
//! the trigger characters, a document closed during a refresh, and a static
//! method. The marker `OXABL-TEST-HOLD:completion.refresh` holds the
//! background analysis for three seconds, or until the test releases it, in
//! test builds only.
//!
//! All fixtures are synthetic ABL.

use crate::common::wait;
use crate::session;

use crate::completion;

use std::thread::sleep;
use std::time::Duration;

use completion::{Answer, Case, Files, KEYWORD, PROPERTY, VARIABLE, Ws};
use serde_json::json;
use session::{file_uri, hold_marker};

const HOLD: &str = "/* OXABL-TEST-HOLD:completion.refresh */\n";

/// The answer of `rel` at `cursor`, asked until it is complete.
fn settled(ws: &mut Ws, rel: &str, cursor: completion::Cursor) -> Answer {
    let mut settled = None;
    wait::until("the list is complete", || {
        let answer = ws.complete_at(rel, cursor, None);
        if !answer.list().incomplete {
            settled = Some(answer);
        }
        settled.is_some()
    });
    settled.expect("the wait found an answer")
}

#[test]
fn an_edit_during_a_held_refresh_does_not_stop_the_server() {
    let mut ws = Files::config_n(Case::Upper).start();
    let release = ws.path("release");
    let hold = hold_marker("completion.refresh", &release);
    let cursor = ws.open_after(
        "main.p",
        &hold,
        "DEFINE VARIABLE iKeep AS INTEGER NO-UNDO.\ni|",
    );
    ws.complete_at("main.p", cursor, None).list();
    // The edit makes the base stale; the next request starts a held refresh.
    ws.insert_at_line_start("main.p", 2, 2, "iKeep = 1.\n");
    let after = completion::Cursor {
        line: cursor.line + 1,
        ..cursor
    };
    let stale = ws.complete_at("main.p", after, None);
    assert!(stale.list().incomplete, "{}", stale.summary());
    // A second edit while the refresh is held, then a request the server
    // answers at once. It comes although the refresh is not released.
    ws.insert_at_line_start("main.p", 3, 3, "iKeep = 2.\n");
    let missing = file_uri(&ws.path("not-open.p"));
    let response = ws.session.request(
        "textDocument/completion",
        json!({
            "textDocument": {"uri": missing},
            "position": {"line": 0, "character": 0},
            "context": {"triggerKind": 1}
        }),
    );
    assert!(
        response.get("error").is_some(),
        "a file that is not open has no completion: {response}"
    );
    std::fs::write(release, "").unwrap();
}

#[test]
fn a_root_edit_does_not_make_a_request_in_its_include_wait() {
    let dir = tempfile::tempdir().unwrap();
    let release = dir.path().join("release");
    let mut root = hold_marker("completion.refresh", &release);
    root.push_str("DEFINE VARIABLE gcRoot AS CHARACTER NO-UNDO.\n");
    for k in 0..10_000 {
        root.push_str(&format!(
            "PROCEDURE p{k}:\n    DEFINE VARIABLE i{k} AS INTEGER NO-UNDO.\n    i{k} = i{k} + 1.\nEND PROCEDURE.\n"
        ));
    }
    root.push_str("{inc/body.i}\n");
    // Diagnostics off: their analysis of the large root runs under a
    // snapshot, and the edit would wait for it, whatever completion does.
    let mut ws = Files::config_a(Case::Upper)
        .file(
            "oxabl.toml",
            "[workspace]\nname = \"complete\"\n\
             [workspace.sources]\ninclude_paths = [\".\", \"lib\"]\n\
             [workspace.schema]\nfiles = [\"db/shop.df\"]\n\
             [workspace.features]\ndiagnostics = false\n\
             [workspace.style]\nkeyword_case = \"Uppercase\"\n",
        )
        .file("big.p", &root)
        .start();
    ws.session.open(&ws.path("big.p"), &root);
    let cursor = ws.open_marked(
        "inc/body.i",
        "DEFINE VARIABLE iInInclude AS INTEGER NO-UNDO.\n|\n",
    );
    let selected = ws.session.request(
        "oxabl/selectIncluderContext",
        json!({
            "textDocument": {"uri": file_uri(&ws.path("inc/body.i"))},
            "root": ws.canonical("big.p")
        }),
    );
    assert!(selected.get("error").is_none(), "{selected}");
    let first = ws.complete_at("inc/body.i", cursor, None);
    first.list().contains(VARIABLE, &["gcRoot", "iInInclude"]);

    // An edit of the root, then a request in the include. It comes, with the
    // old base, although the refresh is held.
    ws.insert_at_line_start(
        "big.p",
        2,
        1,
        "DEFINE VARIABLE gcAdded AS CHARACTER NO-UNDO.\n",
    );
    let after = ws.complete_at("inc/body.i", cursor, None);
    let list = after.list();
    assert!(list.incomplete, "{}", after.summary());
    list.contains(VARIABLE, &["gcRoot", "iInInclude"]);

    // The refresh brings the new name.
    std::fs::write(release, "").unwrap();
    let fresh = settled(&mut ws, "inc/body.i", cursor);
    fresh
        .list()
        .contains(VARIABLE, &["gcRoot", "gcAdded", "iInInclude"]);
}

#[test]
fn a_getter_offers_its_own_locals() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        "Box.cls",
        "CLASS Box:\n    DEFINE PUBLIC PROPERTY Size AS INTEGER NO-UNDO\n        GET():\n            DEFINE VARIABLE xGet AS INTEGER NO-UNDO.\n            xGet = x|\n        END GET.\n        SET(INPUT arg AS INTEGER):\n            DEFINE VARIABLE xSet AS INTEGER NO-UNDO.\n        END SET.\nEND CLASS.\n",
    );
    let list = answer.list();
    list.contains(VARIABLE, &["xGet"]);
    list.lacks(&["xSet", "arg"]);
    // The same with each accessor closed by a bare `END.`.
    let answer = ws.complete(
        "Bare.cls",
        "CLASS Bare:\n    DEFINE PUBLIC PROPERTY Size AS INTEGER NO-UNDO\n        GET():\n            DEFINE VARIABLE xGet AS INTEGER NO-UNDO.\n            xGet = x|\n        END.\n        SET(INPUT arg AS INTEGER):\n            DEFINE VARIABLE xSet AS INTEGER NO-UNDO.\n        END.\nEND CLASS.\n",
    );
    let list = answer.list();
    list.contains(VARIABLE, &["xGet"]);
    list.lacks(&["xSet", "arg"]);
}

#[test]
fn a_later_inner_declaration_does_not_hide_the_outer_name() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        "main.p",
        "DEFINE VARIABLE xVal AS INTEGER NO-UNDO.\nPROCEDURE p:\n    DEFINE VARIABLE iY AS INTEGER NO-UNDO.\n    iY = x|\n    DEFINE VARIABLE xVal AS CHARACTER NO-UNDO.\nEND PROCEDURE.\n",
    );
    let list = answer.list();
    list.contains(VARIABLE, &["xVal"]);
    assert_eq!(
        completion::new_text(list.item(VARIABLE, "xVal")),
        "xVal",
        "{}",
        answer.summary()
    );
    let detail = list.item(VARIABLE, "xVal")["detail"].clone();
    assert_eq!(
        detail,
        json!("INTEGER"),
        "the outer variable: {}",
        answer.summary()
    );
}

#[test]
fn a_method_body_offers_no_shared_or_parameter_words() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        "Box.cls",
        "CLASS Box:\n    METHOD PUBLIC VOID Fill():\n        DEFINE |\n    END METHOD.\nEND CLASS.\n",
    );
    let list = answer.list();
    list.contains(KEYWORD, &["VARIABLE", "BUFFER", "TEMP-TABLE"]);
    list.lacks_kind(
        KEYWORD,
        &[
            "NEW",
            "SHARED",
            "GLOBAL",
            "INPUT",
            "OUTPUT",
            "INPUT-OUTPUT",
            "RETURN",
            "PARAMETER",
        ],
    );
}

#[test]
fn a_function_body_offers_no_parameter_words() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        "main.p",
        "FUNCTION f RETURNS INTEGER ():\n    DEFINE |\n    RETURN 1.\nEND FUNCTION.\n",
    );
    let list = answer.list();
    list.contains(KEYWORD, &["VARIABLE", "BUFFER"]);
    list.lacks_kind(KEYWORD, &["PARAMETER", "INPUT", "OUTPUT", "INPUT-OUTPUT"]);
}

#[test]
fn the_statement_after_then_is_not_a_file_statement() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        "main.p",
        "DEFINE VARIABLE x AS LOGICAL NO-UNDO.\nIF x THEN |",
    );
    let list = answer.list();
    list.contains(KEYWORD, &["MESSAGE", "RUN", "DO"]);
    list.lacks_kind(
        KEYWORD,
        &[
            "PROCEDURE",
            "FUNCTION",
            "USING",
            "BLOCK-LEVEL",
            "ROUTINE-LEVEL",
        ],
    );
}

#[test]
fn a_slash_with_nothing_before_it_gives_no_list() {
    let mut ws = Files::config_n(Case::Upper).start();
    // The start of a comment at a statement start.
    ws.complete_trigger("a.p", "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n/|", "/")
        .assert_null();
    // A division typed with no space.
    ws.complete_trigger(
        "b.p",
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nx = x /|",
        "/",
    )
    .assert_null();
    // A period typed inside a name in an expression asks for a qualified name,
    // which has no list yet; a period at the end of a statement gives none.
    ws.complete_trigger("c.p", "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nx = 1.|", ".")
        .assert_null();
}

#[test]
fn a_document_closed_during_a_refresh_starts_again_fresh() {
    let mut ws = Files::config_n(Case::Upper).start();
    let text = format!("{HOLD}DEFINE VARIABLE iOld AS INTEGER NO-UNDO.\ni|");
    let cursor = ws.open_marked("main.p", &text);
    ws.complete_at("main.p", cursor, None).list();
    ws.insert_at_line_start("main.p", 2, 1, "DEFINE VARIABLE iMid AS INTEGER NO-UNDO.\n");
    let after = completion::Cursor {
        line: cursor.line + 1,
        ..cursor
    };
    assert!(ws.complete_at("main.p", after, None).list().incomplete);
    // Close while the refresh is held, and wait for it to end.
    ws.session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didClose",
        "params": {"textDocument": {"uri": file_uri(&ws.path("main.p"))}}
    }));
    sleep(Duration::from_secs(4));
    // Open the file again with other text: the first answer is of that text.
    let answer = ws.complete("main.p", "DEFINE VARIABLE iNew AS INTEGER NO-UNDO.\ni|");
    let list = answer.list();
    assert!(!list.incomplete, "{}", answer.summary());
    list.contains(VARIABLE, &["iNew"]);
    list.lacks(&["iOld", "iMid"]);
}

#[test]
fn a_static_method_offers_no_instance_member() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        "Box.cls",
        "CLASS Box:\n    DEFINE PRIVATE VARIABLE iInst AS INTEGER NO-UNDO.\n    DEFINE PRIVATE STATIC VARIABLE iShared AS INTEGER NO-UNDO.\n    METHOD PUBLIC STATIC VOID m():\n        DEFINE VARIABLE o AS INTEGER NO-UNDO.\n        o = |\n    END METHOD.\nEND CLASS.\n",
    );
    let list = answer.list();
    list.contains(PROPERTY, &["iShared"]);
    list.contains(VARIABLE, &["o"]);
    list.lacks(&["iInst"]);
}

/// A `.` typed at the end of a statement answers `null` with no analysis:
/// the first request on a document that never had one is a trigger at a
/// statement end, and it answers while the first analysis of the document is
/// held. Diagnostics are off: the server computes those of a newly opened file
/// on its main loop, and the request would wait for them, whatever completion
/// does.
#[test]
fn a_period_at_a_statement_end_answers_without_an_analysis() {
    let mut ws = Files::config_n(Case::Upper)
        .file(
            "oxabl.toml",
            "[workspace]\nname = \"bare\"\n[workspace.features]\ndiagnostics = false\n",
        )
        .start();
    let release = ws.path("release");
    let hold = hold_marker("completion.base", &release);
    let mut text = String::new();
    for k in 0..100 {
        text.push_str(&format!(
            "PROCEDURE p{k}:\n    DEFINE VARIABLE i{k} AS INTEGER NO-UNDO.\n    i{k} = i{k} + 1.\nEND PROCEDURE.\n"
        ));
    }
    text.push_str("DEFINE VARIABLE x AS INTEGER NO-UNDO.\nx = 1.|");
    let cursor = ws.open_after("large.p", &hold, &text);
    ws.complete_at("large.p", cursor, Some(".")).assert_null();
    // The control: a request that needs the analysis has no answer while it is held.
    let id = ws.session.next_request_id();
    ws.session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "textDocument/completion",
        "params": {
            "textDocument": {"uri": file_uri(&ws.path("large.p"))},
            "position": {"line": cursor.line, "character": 0},
            "context": {"triggerKind": 1}
        }
    }));
    let early = ws.session.try_next(Duration::from_millis(500));
    assert!(
        early.is_none(),
        "the hold of the analysis did not act: {early:?}"
    );
    std::fs::write(release, "").unwrap();
    ws.session.wait_for(|m| m["id"] == json!(id));
}
