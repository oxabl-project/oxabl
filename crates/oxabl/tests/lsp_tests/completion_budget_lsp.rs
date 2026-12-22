//! The budget of completion in a file of 10,000 lines: a request after an edit
//! does not wait for the analysis of the new text. The marker
//! `OXABL-TEST-HOLD:completion.refresh` holds the background analysis until the
//! test releases it, in test builds only.
//!
//! All fixtures are synthetic ABL.

use crate::common::wait;
use crate::completion;
use crate::session::hold_marker;

use completion::{Case, Files, KEYWORD, VARIABLE};

const NEW_DECLARATION: &str = "DEFINE VARIABLE zNewName AS INTEGER NO-UNDO.\n";

/// 2,500 procedures of four lines, and `last` as the last line.
fn large(last: &str) -> String {
    let mut text = String::new();
    for k in 0..2500 {
        text.push_str(&format!(
            "PROCEDURE p{k}:\n    DEFINE VARIABLE i{k} AS INTEGER NO-UNDO.\n    i{k} = i{k} + 1.\nEND PROCEDURE.\n"
        ));
    }
    text.push_str(last);
    text
}

/// The first request, an edit, and the request at once after it.
struct Run {
    ws: completion::Ws,
    /// The answer to the request after the edit, given while the refresh is held.
    stale: completion::Answer,
    cursor: completion::Cursor,
}

fn run(word: &str) -> Run {
    let mut ws = Files::config_n(Case::Upper).start();
    let release = ws.path("release");
    let hold = hold_marker("completion.refresh", &release);
    let text = large(word);
    let first_line = (hold.matches('\n').count() + text.matches('\n').count()) as u32;
    let cursor = ws.open_after("large.p", &hold, &format!("{text}|"));
    assert_eq!(cursor.line, first_line);

    // 1. The first request makes a base.
    let first = ws.complete_at("large.p", cursor, None);
    first.list();
    if word == "DE" {
        first.list().contains(KEYWORD, &["DEFINE"]);
    }

    // 2. The edit adds a declaration above the last line.
    ws.insert_at_line_start("large.p", 2, first_line, NEW_DECLARATION);

    // 3. The request at once after it.
    let cursor = completion::Cursor {
        line: first_line + 1,
        character: word.len() as u32,
    };
    let stale = ws.complete_at("large.p", cursor, None);
    Run { ws, stale, cursor }
}

/// B1.
#[test]
fn a_completion_after_an_edit_does_not_wait_for_an_analysis() {
    let Run {
        mut ws,
        stale,
        cursor,
    } = run("DE");
    let list = stale.list();
    assert!(
        list.incomplete,
        "a stale base is incomplete: {}",
        list.summary()
    );
    list.contains(KEYWORD, &["DEFINE"]);

    // 4. The refresh ends once it is released.
    let fresh = settled(&mut ws, cursor);
    fresh.list().contains(KEYWORD, &["DEFINE"]);
}

/// B2.
#[test]
fn a_stale_base_misses_the_new_name_and_the_fresh_base_has_it() {
    let Run {
        mut ws,
        stale,
        cursor,
    } = run("zN");
    let list = stale.list();
    assert!(
        list.incomplete,
        "a stale base is incomplete: {}",
        list.summary()
    );
    list.lacks(&["zNewName"]);

    let fresh = settled(&mut ws, cursor);
    fresh.list().contains(VARIABLE, &["zNewName"]);
}

/// Release the refresh, and ask at `cursor` until the list is complete.
fn settled(ws: &mut completion::Ws, cursor: completion::Cursor) -> completion::Answer {
    std::fs::write(ws.path("release"), "").unwrap();
    let mut settled = None;
    wait::until("the list is complete", || {
        let answer = ws.complete_at("large.p", cursor, None);
        if !answer.list().incomplete {
            settled = Some(answer);
        }
        settled.is_some()
    });
    settled.expect("the wait found an answer")
}
