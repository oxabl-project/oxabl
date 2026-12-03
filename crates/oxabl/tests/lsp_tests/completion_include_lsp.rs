//! `textDocument/completion` in an include file through the real `oxabl lsp`:
//! the names of the selected includer context, the fragment mode, an include
//! that a root reads twice, a root that stops reading the include, an
//! include that starts inside a statement, and an include that changed on disk.
//!
//! All fixtures are synthetic ABL.

use crate::session;

use crate::completion;

use std::path::Path;
use std::thread::sleep;
use std::time::{Duration, Instant};

use completion::{Case, Files, KEYWORD, SNIPPET, STRUCT, VARIABLE, Ws};
use serde_json::json;
use session::file_uri;

/// The selection of `root` as the includer context of `include`, or none.
#[track_caller]
fn select(ws: &mut Ws, include: &str, root: Option<&Path>) {
    let answer = ws.session.request(
        "oxabl/selectIncluderContext",
        json!({"textDocument": {"uri": file_uri(&ws.path(include))}, "root": root}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
}

const DEFS_USER: &str = "DEFINE VARIABLE gcRoot AS CHARACTER NO-UNDO.\n{inc/body.i}\n";
const BODY: &str = "DEFINE VARIABLE iInInclude AS INTEGER NO-UNDO.\n|";

fn body_workspace() -> Ws {
    Files::config_a(Case::Upper)
        .file("defs_user.p", DEFS_USER)
        .file("inc/body.i", &BODY.replace('|', ""))
        .start()
}

/// I1.
#[test]
fn an_include_in_a_selected_root_context_sees_the_names_of_the_root() {
    let mut ws = body_workspace();
    let cursor = ws.open_marked("inc/body.i", BODY);
    let root = ws.canonical("defs_user.p");
    select(&mut ws, "inc/body.i", Some(&root));
    let answer = ws.complete_at("inc/body.i", cursor, None);
    answer.list().contains(VARIABLE, &["gcRoot", "iInInclude"]);
}

/// I2.
#[test]
fn an_include_in_fragment_mode_gives_an_incomplete_list() {
    let mut ws = body_workspace();
    let answer = ws.complete("inc/body.i", BODY);
    let list = answer.list();
    assert!(list.incomplete, "{}", list.summary());
    list.contains(VARIABLE, &["iInInclude"]);
    list.lacks(&["gcRoot"]);

    // A selection of `null` is the fragment mode too.
    let mut ws = body_workspace();
    let cursor = ws.open_marked("inc/body.i", BODY);
    select(&mut ws, "inc/body.i", None);
    let answer = ws.complete_at("inc/body.i", cursor, None);
    let list = answer.list();
    assert!(list.incomplete, "{}", list.summary());
    list.contains(VARIABLE, &["iInInclude"]);
    list.lacks(&["gcRoot"]);
}

/// I3.
#[test]
fn an_include_that_one_root_reads_twice_gives_the_names_of_both_places() {
    let mut ws = Files::config_a(Case::Upper)
        .file(
            "twice.p",
            "PROCEDURE a:
    DEFINE VARIABLE iA AS INTEGER NO-UNDO.
    DEFINE VARIABLE iBoth AS INTEGER NO-UNDO.
    {inc/use.i}
END PROCEDURE.
PROCEDURE b:
    DEFINE VARIABLE iB AS INTEGER NO-UNDO.
    DEFINE VARIABLE iBoth AS INTEGER NO-UNDO.
    {inc/use.i}
END PROCEDURE.
",
        )
        .file("inc/use.i", "iBoth = 1.\n")
        .start();
    let cursor = ws.open_marked("inc/use.i", "iBoth = 1.\n|");
    let root = ws.canonical("twice.p");
    select(&mut ws, "inc/use.i", Some(&root));
    let answer = ws.complete_at("inc/use.i", cursor, None);
    let list = answer.list();
    list.contains(VARIABLE, &["iBoth"]);
    list.lacks(&["iA", "iB"]);
}

/// I4.
#[test]
fn a_root_that_no_longer_reads_the_include_gives_no_list() {
    let mut ws = body_workspace();
    let cursor = ws.open_marked("inc/body.i", BODY);
    let root = ws.canonical("defs_user.p");
    select(&mut ws, "inc/body.i", Some(&root));
    ws.complete_at("inc/body.i", cursor, None)
        .list()
        .contains(VARIABLE, &["gcRoot", "iInInclude"]);

    let path = ws.path("defs_user.p");
    ws.session
        .open(&path, "DEFINE VARIABLE gcRoot AS CHARACTER NO-UNDO.\n");
    ws.complete_at("inc/body.i", cursor, None).assert_null();
}

/// I5.
#[test]
fn an_include_that_starts_inside_a_statement_gives_no_list() {
    let mut ws = Files::config_a(Case::Upper)
        .file(
            "mid.p",
            "FIND FIRST Customer\n  {inc/where.i}\n  NO-LOCK NO-ERROR.\n",
        )
        .file("inc/where.i", "WHERE Customer.\n")
        .start();
    let cursor = ws.open_marked("inc/where.i", "WHERE Customer.|\n");
    ws.complete_at("inc/where.i", cursor, None).assert_null();

    let root = ws.canonical("mid.p");
    select(&mut ws, "inc/where.i", Some(&root));
    ws.complete_at("inc/where.i", cursor, None).assert_null();
}

/// I6.
#[test]
fn a_statement_start_below_a_comment_include_offers_keywords_and_snippets() {
    for comment in ["/* a comment */\n", "// a comment\n"] {
        let mut ws = Files::config_a(Case::Upper).file("test.i", comment).start();
        let answer = ws.complete(
            "main.p",
            "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n{test.i}\nfo|\nMESSAGE i.",
        );
        let list = answer.list();
        list.contains(KEYWORD, &["FOR", "FUNCTION"]);
        list.contains(SNIPPET, &["foreach"]);
    }
}

/// I7.
#[test]
fn a_comment_include_at_the_start_of_the_file_is_a_statement_start() {
    let mut ws = Files::config_a(Case::Upper)
        .file("test.i", "/* a comment */")
        .start();
    let answer = ws.complete("main.p", "{test.i}\nfo|");
    let list = answer.list();
    list.contains(KEYWORD, &["FOR", "FUNCTION"]);
    list.contains(SNIPPET, &["foreach"]);
}

/// I8.
#[test]
fn a_statement_start_below_a_statement_include_offers_keywords_and_snippets() {
    let mut ws = Files::config_a(Case::Upper)
        .file("test.i", "MESSAGE \"hi\".\n")
        .start();
    let answer = ws.complete(
        "main.p",
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n{test.i}\nfo|\nMESSAGE i.",
    );
    let list = answer.list();
    list.contains(KEYWORD, &["FOR", "FUNCTION"]);
    list.contains(SNIPPET, &["foreach"]);
}

/// I9.
#[test]
fn a_declaration_of_the_include_is_offered_at_the_statement_start_below_it() {
    let mut ws = Files::config_a(Case::Upper)
        .file("test.i", "DEFINE VARIABLE from_inc AS INTEGER NO-UNDO.\n")
        .start();
    let answer = ws.complete("main.p", "{test.i}\nfo|");
    let list = answer.list();
    list.contains(KEYWORD, &["FOR", "FUNCTION"]);
    list.contains(SNIPPET, &["foreach"]);
    list.contains(VARIABLE, &["from_inc"]);
}

/// I10.
#[test]
fn an_include_with_arguments_is_a_statement_boundary_when_it_ends_one() {
    let mut ws = Files::config_a(Case::Upper)
        .file("test.i", "MESSAGE \"hi\".\n")
        .start();
    let answer = ws.complete("main.p", "{test.i \"-inc\"}\nfo|");
    let list = answer.list();
    list.contains(KEYWORD, &["FOR", "FUNCTION"]);
    list.contains(SNIPPET, &["foreach"]);
}

/// I11.
#[test]
fn a_cursor_right_after_the_include_at_the_end_of_the_file_is_a_statement_start() {
    for include in ["/* a comment */", ""] {
        let mut ws = Files::config_a(Case::Upper).file("test.i", include).start();
        let answer = ws.complete("main.p", "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n{test.i}|");
        let list = answer.list();
        list.contains(KEYWORD, &["FOR", "FUNCTION"]);
        list.contains(SNIPPET, &["foreach"]);
        list.contains(VARIABLE, &["i"]);
    }
}

/// I12.
#[test]
fn an_include_that_does_not_end_a_statement_gives_no_statement_start() {
    for fragment in ["FIND ", "ASSIGN x = "] {
        let mut ws = Files::config_a(Case::Upper)
            .file("test.i", fragment)
            .start();
        ws.complete("main.p", "{test.i}\nfo|").assert_null();
    }
}

/// I13.
#[test]
fn an_inline_include_is_no_statement_start() {
    let mut ws = Files::config_a(Case::Upper)
        .file("test.i", "Customer")
        .start();
    ws.complete("main.p", "FIND {test.i} |").assert_null();
}

/// I14.
#[test]
fn a_type_position_below_an_include_reads_the_window_after_it() {
    let mut ws = Files::config_a(Case::Upper)
        .file("test.i", "/* a comment */\n")
        .start();
    let answer = ws.complete("main.p", "{test.i}\nDEFINE VARIABLE x AS |");
    answer.list().contains(KEYWORD, &["INTEGER", "CHARACTER"]);
}

/// I15.
#[test]
fn a_record_position_below_an_include_reads_the_window_after_it() {
    let mut ws = Files::config_a(Case::Upper)
        .file("test.i", "/* a comment */\n")
        .start();
    let answer = ws.complete("main.p", "{test.i}\nFIND FIRST |");
    answer.list().contains(STRUCT, &["Customer", "Order"]);
}

const PREWARM_COUNT: &str = "/* OXABL-TEST-COUNT:completion.prewarm */\n";

/// Open `rel` and wait until the job that makes its first base in the
/// background has ended, so that no job reads the disk after the test changes
/// it.
fn open_and_wait_for_the_job(ws: &mut Ws, rel: &str, marked: &str) -> completion::Cursor {
    let cursor = ws.open_marked(rel, &format!("{PREWARM_COUNT}{marked}"));
    let deadline = Instant::now() + Duration::from_secs(60);
    while !ws.session.stderr().lines().any(|line| {
        line.contains("oxabl-test: completion base prewarm made")
            || line.contains("oxabl-test: completion base prewarm not needed")
    }) {
        assert!(
            Instant::now() < deadline,
            "the prewarm job did not end: {}",
            ws.session.stderr()
        );
        sleep(Duration::from_millis(20));
    }
    cursor
}

/// I16.
#[test]
fn an_include_that_changed_on_disk_shows_after_its_watched_change() {
    let mut ws = Files::config_a(Case::Upper)
        .file("inc/defs.i", "DEFINE VARIABLE iOld AS INTEGER NO-UNDO.\n")
        .start();
    let cursor = open_and_wait_for_the_job(&mut ws, "main.p", "{inc/defs.i}\n|");
    ws.complete_at("main.p", cursor, None)
        .list()
        .contains(VARIABLE, &["iOld"]);
    std::fs::write(
        ws.path("inc/defs.i"),
        "DEFINE VARIABLE iNew AS INTEGER NO-UNDO.\n",
    )
    .unwrap();
    // The text of `main.p` did not change: the base stays fresh until a
    // file event says that an include it read changed.
    let before = ws.complete_at("main.p", cursor, None);
    let before = before.list();
    assert!(!before.incomplete, "{}", before.summary());
    before.lacks(&["iNew"]);
    ws.session.send(json!({
        "jsonrpc": "2.0",
        "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&ws.path("inc/defs.i")), "type": 2}]}
    }));
    // The first answer after the event comes from the old base, marked
    // incomplete, and starts a refresh; a later answer comes from the new base.
    let stale = ws.complete_at("main.p", cursor, None);
    let stale = stale.list();
    assert!(stale.incomplete, "{}", stale.summary());
    let deadline = Instant::now() + Duration::from_secs(60);
    loop {
        let answer = ws.complete_at("main.p", cursor, None);
        let list = answer.list();
        if !list.incomplete {
            list.contains(VARIABLE, &["iNew"]);
            list.lacks(&["iOld"]);
            break;
        }
        assert!(
            Instant::now() < deadline,
            "no fresh base after the refresh: {}",
            list.summary()
        );
        sleep(Duration::from_millis(20));
    }
}
