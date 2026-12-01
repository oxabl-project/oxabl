//! The first base of a document, made in the background when it opens: the
//! first completion request in a file of 10,000 lines answers within 100 ms,
//! a request does not wait for a held job, at most two jobs run at once, and an
//! edit or a close drops a job that waits (`docs/design/completion.md`, "The
//! base"). A source with `OXABL-TEST-COUNT:completion.prewarm` makes a test
//! build of the daemon log `oxabl-test: completion base prewarm made` (or
//! `not needed`, when a request made the base first) as a job ends, and
//! `OXABL-TEST-HOLD:completion.prewarm@<ms>` holds the job before it analyses.
//!
//! All fixtures are synthetic ABL.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

#[path = "lsp/completion.rs"]
mod completion;

use std::thread::sleep;
use std::time::{Duration, Instant};

use completion::{Case, Cursor, Files, KEYWORD, Ws};
use serde_json::json;
use session::file_uri;

const LIMIT: Duration = Duration::from_millis(100);
const COUNT: &str = "/* OXABL-TEST-COUNT:completion.prewarm */\n";
const MADE: &str = "oxabl-test: completion base prewarm made";
const NOT_NEEDED: &str = "oxabl-test: completion base prewarm not needed";

/// The marker line, 2,500 procedures of four lines, and `last`: 10,002 lines.
fn large(marker: &str, last: &str) -> String {
    let mut text = String::from(marker);
    for k in 0..2500 {
        text.push_str(&format!(
            "PROCEDURE p{k}:\n    DEFINE VARIABLE i{k} AS INTEGER NO-UNDO.\n    i{k} = i{k} + 1.\nEND PROCEDURE.\n"
        ));
    }
    text.push_str(last);
    text
}

/// Open `rel` with `text`, and the cursor at the end of it.
fn open(ws: &mut Ws, rel: &str, text: &str) -> Cursor {
    let path = ws.path(rel);
    std::fs::write(&path, text).unwrap();
    ws.session.open(&path, text);
    let line = text.matches('\n').count() as u32;
    let character = text.rsplit('\n').next().unwrap().encode_utf16().count() as u32;
    Cursor { line, character }
}

fn lines_with(ws: &Ws, needle: &str) -> usize {
    ws.session
        .stderr()
        .lines()
        .filter(|line| line.contains(needle))
        .count()
}

/// Wait until the daemon has logged `count` lines with `needle`.
#[track_caller]
fn wait_for_lines(ws: &Ws, needle: &str, count: usize) {
    let end = Instant::now() + Duration::from_secs(60);
    while lines_with(ws, needle) < count {
        assert!(
            Instant::now() < end,
            "the daemon logged {} of {count} lines `{needle}`: {}",
            lines_with(ws, needle),
            ws.session.stderr()
        );
        sleep(Duration::from_millis(50));
    }
}

fn ask(
    ws: &mut Ws,
    rel: &str,
    cursor: Cursor,
    trigger: Option<&str>,
) -> (Duration, completion::Answer) {
    let sent = Instant::now();
    let answer = ws.complete_at(rel, cursor, trigger);
    (sent.elapsed(), answer)
}

#[test]
fn the_first_request_after_an_open_answers_within_100_ms() {
    let mut ws = Files::config_a(Case::Upper).start();
    let cases = [
        ("a.p", "FI"),
        ("b.p", "DEFINE "),
        ("c.p", "FIND FIRST Cu"),
        ("d.p", "DISPLAY Customer.Cu"),
    ];
    let cursors: Vec<Cursor> = cases
        .iter()
        .map(|(rel, last)| open(&mut ws, rel, &large(COUNT, last)))
        .collect();
    wait_for_lines(&ws, MADE, cases.len());

    let mut times = Vec::new();
    for ((rel, last), cursor) in cases.iter().zip(cursors) {
        let (took, answer) = ask(&mut ws, rel, cursor, None);
        assert!(
            !answer.list().items.is_empty(),
            "`{last}` gave no item: {}",
            answer.summary()
        );
        eprintln!("`{last}`: the first request took {took:?}");
        times.push(took);
    }
    times.sort();
    let middle = times[times.len() / 2];
    assert!(
        middle < LIMIT,
        "the first request after the open took {middle:?} at the median ({times:?}); \
         it analysed the file"
    );
}

#[test]
fn a_request_does_not_wait_for_a_held_job() {
    let mut ws = Files::config_a(Case::Upper).start();
    let held = "/* OXABL-TEST-HOLD:completion.prewarm@3000 */\n";
    let marker = format!("{held}{COUNT}");
    let statement = open(&mut ws, "a.p", &large(&marker, "DE"));
    let period = open(
        &mut ws,
        "b.p",
        &large(&marker, "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nx = 1."),
    );

    // A `.` that ends a statement needs no base.
    let (took, answer) = ask(&mut ws, "b.p", period, Some("."));
    assert!(
        took < Duration::from_millis(1500),
        "a request that needs no base waited {took:?} for the held job"
    );
    answer.assert_null();

    // A request that needs a base makes its own, and does not wait for the job.
    let (took, answer) = ask(&mut ws, "a.p", statement, None);
    assert!(
        took < Duration::from_millis(1500),
        "a request waited {took:?} for the held job"
    );
    answer.list().contains(KEYWORD, &["DEFINE"]);

    // A job that ends after the request made the base makes nothing more; the
    // other one makes the base of its document.
    wait_for_lines(&ws, NOT_NEEDED, 1);
    wait_for_lines(&ws, MADE, 1);
    assert_eq!(lines_with(&ws, MADE), 1, "{}", ws.session.stderr());
}

/// A tiny file that holds its job for `ms`.
fn held_file(ms: u32) -> String {
    format!(
        "/* OXABL-TEST-HOLD:completion.prewarm@{ms} */\n{COUNT}DEFINE VARIABLE x AS INTEGER NO-UNDO.\n"
    )
}

fn change(ws: &mut Ws, rel: &str) {
    ws.change(rel, 2, (2, 0), (2, 0), " ");
}

#[test]
fn at_most_two_jobs_run_at_once_and_an_edit_or_a_close_drops_a_waiting_one() {
    let mut ws = Files::config_a(Case::Upper).start();
    // Two jobs hold their threads for 2.5 s. Three more wait behind them.
    open(&mut ws, "h1.p", &held_file(2500));
    open(&mut ws, "h2.p", &held_file(2500));
    sleep(Duration::from_millis(500));
    open(&mut ws, "edited.p", &held_file(0));
    open(&mut ws, "closed.p", &held_file(0));
    open(&mut ws, "kept.p", &held_file(0));
    sleep(Duration::from_millis(500));
    assert_eq!(
        lines_with(&ws, "oxabl-test: completion base prewarm"),
        0,
        "a third job ran while two were held: {}",
        ws.session.stderr()
    );

    change(&mut ws, "edited.p");
    let closed = file_uri(&ws.path("closed.p"));
    ws.session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didClose",
        "params": {"textDocument": {"uri": closed}}
    }));

    // The two held jobs end, then the job of `kept.p` runs, and no other.
    wait_for_lines(&ws, MADE, 3);
    sleep(Duration::from_millis(1000));
    assert_eq!(
        lines_with(&ws, MADE),
        3,
        "the job of an edited or a closed document ran: {}",
        ws.session.stderr()
    );
}

#[test]
fn a_client_that_does_not_declare_completion_gets_no_job() {
    let mut ws = Files::config_a(Case::Upper).start_with(json!({}));
    open(&mut ws, "a.p", &held_file(0));
    sleep(Duration::from_millis(1500));
    assert_eq!(
        lines_with(&ws, "oxabl-test: completion base prewarm"),
        0,
        "a job ran for a client that never asks: {}",
        ws.session.stderr()
    );

    // The control: a client that declares completion gets its job.
    let mut ws = Files::config_a(Case::Upper).start();
    open(&mut ws, "a.p", &held_file(0));
    wait_for_lines(&ws, MADE, 1);
}
