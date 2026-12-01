//! The first base of a document, made in the background when it opens: the
//! first completion request in a file of 10,000 lines answers within 100 ms,
//! a request does not wait for a held job, at most two jobs run at once, an
//! edit or a close drops a job that waits, a panic of a job leaves the document
//! free to refresh, a job of a closed document keeps nothing in the document
//! that opens again, a running job does not stop a refresh, a change of the
//! configuration queues the open documents again, a large text gets no job, and
//! a base that no request read stays for the newest four documents only
//! (`docs/design/completion.md`, "The first base"). A source with
//! `OXABL-TEST-COUNT:completion.prewarm` makes a test build of the daemon log
//! `oxabl-test: completion base prewarm made <uri>` (or `not needed`, when a
//! request made the base first, or `evicted`, when a newer document took its
//! place) as a job ends, `OXABL-TEST-HOLD:completion.prewarm@<ms>` holds the job
//! before it analyses, and `OXABL-TEST-PANIC:completion.prewarm` makes it panic
//! after it claimed the document. A source with
//! `OXABL-TEST-COUNT:completion.prewarm-events` also logs
//! `oxabl-test: completion prewarm queued <uri>` and `... held <uri>`, and a
//! held job ends when the test makes the file `<path>.release`: the tests that
//! need two held jobs wait for those lines and release the jobs themselves, so
//! no result depends on how long a machine takes.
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
const EVICTED: &str = "oxabl-test: completion base prewarm evicted";
const QUEUED: &str = "oxabl-test: completion prewarm queued";
const HELD: &str = "oxabl-test: completion prewarm held";
const EVENTS: &str = "/* OXABL-TEST-COUNT:completion.prewarm-events */\n";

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

/// Wait until the daemon has logged `count` lines with `needle`, at most
/// `seconds`. `false` when it did not.
fn wait_within(ws: &Ws, needle: &str, count: usize, seconds: u64) -> bool {
    let end = Instant::now() + Duration::from_secs(seconds);
    while lines_with(ws, needle) < count {
        if Instant::now() >= end {
            return false;
        }
        sleep(Duration::from_millis(50));
    }
    true
}

/// Wait until the daemon has logged `count` lines with `needle`.
#[track_caller]
fn wait_for_lines(ws: &Ws, needle: &str, count: usize) {
    assert!(
        wait_within(ws, needle, count, 60),
        "the daemon logged {} of {count} lines `{needle}`: {}",
        lines_with(ws, needle),
        ws.session.stderr()
    );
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

/// A tiny file that logs its progress, with a job that waits until the test
/// calls [`release`] (or a minute passes, so a failed test leaves no thread).
fn gated_file() -> String {
    format!("{EVENTS}{}", held_file(60_000))
}

/// A tiny file that logs its progress, with a job that does not wait.
fn logged_file() -> String {
    format!("{EVENTS}{}", held_file(0))
}

/// End the hold of the job of `rel`.
fn release(ws: &Ws, rel: &str) {
    let mut name = ws.path(rel).into_os_string();
    name.push(".release");
    std::fs::write(name, "").unwrap();
}

/// The name of the document a log line ends with: `d3.p`.
fn document(line: &str) -> &str {
    line.rsplit('/').next().unwrap_or(line)
}

/// The lines of the daemon with `needle` for the document `name`.
fn lines_of(ws: &Ws, needle: &str, name: &str) -> usize {
    ws.session
        .stderr()
        .lines()
        .filter(|line| line.contains(needle) && document(line) == name)
        .count()
}

/// Wait until the job of `name` logged `needle`.
#[track_caller]
fn wait_for_document(ws: &Ws, needle: &str, name: &str) {
    wait_until(ws, &format!("a `{needle}` line of {name}"), || {
        lines_of(ws, needle, name) >= 1
    });
}

/// The jobs that ended, whether they made a base or found none needed.
fn outcomes(ws: &Ws) -> usize {
    lines_with(ws, MADE) + lines_with(ws, NOT_NEEDED)
}

/// Wait until `count` jobs ended. A job logs its outcome after it kept its
/// base and dropped the bases it outranked, so no other line follows.
#[track_caller]
fn wait_for_outcomes(ws: &Ws, count: usize) {
    wait_until(ws, &format!("{count} ended jobs"), || outcomes(ws) >= count);
}

#[track_caller]
fn wait_until(ws: &Ws, what: &str, done: impl Fn() -> bool) {
    let end = Instant::now() + Duration::from_secs(60);
    while !done() {
        let stderr = ws.session.stderr();
        assert!(
            !stderr.contains("prewarm failed") && !stderr.contains("refresh failed"),
            "a job failed before the daemon logged {what}: {stderr}"
        );
        assert!(
            Instant::now() < end,
            "the daemon never logged {what}: {}",
            ws.session.stderr()
        );
        sleep(Duration::from_millis(20));
    }
}

fn change(ws: &mut Ws, rel: &str) {
    ws.change(rel, 2, (2, 0), (2, 0), " ");
}

#[test]
fn at_most_two_jobs_run_at_once_and_an_edit_or_a_close_drops_a_waiting_one() {
    let mut ws = Files::config_a(Case::Upper).start();
    // Two jobs hold their workers until the test lets them go.
    open(&mut ws, "h1.p", &gated_file());
    open(&mut ws, "h2.p", &gated_file());
    wait_for_document(&ws, HELD, "h1.p");
    wait_for_document(&ws, HELD, "h2.p");
    // Three more wait behind them. `kept.p` is the oldest, so the newest-first
    // queue runs it last.
    open(&mut ws, "kept.p", &logged_file());
    open(&mut ws, "edited.p", &logged_file());
    open(&mut ws, "closed.p", &logged_file());
    wait_until(&ws, "five queued jobs", || lines_with(&ws, QUEUED) >= 5);
    assert_eq!(
        lines_with(&ws, HELD),
        2,
        "a third job ran while two were held: {}",
        ws.session.stderr()
    );
    assert_eq!(outcomes(&ws), 0, "{}", ws.session.stderr());

    change(&mut ws, "edited.p");
    close(&mut ws, "closed.p");
    // The answer to a request comes after the server handled both notices.
    ws.session.request(
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": file_uri(&ws.path("h1.p"))}}),
    );

    // One worker goes on, and it takes a job from the end of the queue, so
    // the job of `kept.p` ends last: any job of an edited or a closed document
    // would have logged before it.
    release(&ws, "h1.p");
    wait_for_document(&ws, MADE, "kept.p");
    assert_eq!(
        outcomes(&ws),
        2,
        "the job of an edited or a closed document ran: {}",
        ws.session.stderr()
    );
    release(&ws, "h2.p");
    wait_for_outcomes(&ws, 3);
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

fn close(ws: &mut Ws, rel: &str) {
    let uri = file_uri(&ws.path(rel));
    ws.session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didClose",
        "params": {"textDocument": {"uri": uri}}
    }));
}

/// The answer for `rel` at `cursor`, asked again until it is complete or
/// `seconds` pass. `None` when it stayed incomplete.
fn settled_within(
    ws: &mut Ws,
    rel: &str,
    cursor: Cursor,
    seconds: u64,
) -> Option<completion::Answer> {
    let end = Instant::now() + Duration::from_secs(seconds);
    loop {
        let answer = ws.complete_at(rel, cursor, None);
        if !answer.list().incomplete {
            return Some(answer);
        }
        if Instant::now() >= end {
            return None;
        }
        sleep(Duration::from_millis(100));
    }
}

#[test]
fn a_job_that_panics_ends_no_worker() {
    let mut ws = Files::config_a(Case::Upper).start();
    let panic = "/* OXABL-TEST-PANIC:completion.prewarm */\n";
    // Two panics. A worker that a panic ended would stay counted, and with two
    // of them no worker would run a job again.
    open(&mut ws, "p1.p", &format!("{panic}{COUNT}"));
    open(&mut ws, "p2.p", &format!("{panic}{COUNT}"));
    wait_for_lines(&ws, "a completion prewarm failed", 2);
    open(&mut ws, "ok.p", &held_file(0));
    assert!(
        wait_within(&ws, MADE, 1, 10),
        "no job ran after two panics: {}",
        ws.session.stderr()
    );
}

#[test]
fn a_refresh_that_panics_leaves_the_document_free_to_refresh() {
    let mut ws = Files::config_a(Case::Upper).start();
    let panic = "/* OXABL-TEST-PANIC:completion.refresh */";
    let text = "DEFINE VARIABLE iOne AS INTEGER NO-UNDO.\ni";
    let cursor = open(&mut ws, "a.p", text);
    ws.complete_at("a.p", cursor, None).list();

    // The edit adds the marker: the request finds a stale base, and its refresh panics.
    ws.change("a.p", 2, (0, 0), (0, 0), &format!("{panic}\n"));
    let after = Cursor {
        line: cursor.line + 1,
        ..cursor
    };
    ws.complete_at("a.p", after, None).list();
    wait_for_lines(&ws, "a completion refresh failed", 1);

    // The text with no marker: the next refresh must run.
    ws.change(
        "a.p",
        3,
        (0, 0),
        (1, 0),
        "DEFINE VARIABLE iTwo AS INTEGER NO-UNDO.\n",
    );
    let answer = settled_within(&mut ws, "a.p", after, 10);
    let answer = answer.expect("the document never refreshed: the panic kept its claim");
    answer.list().contains(completion::VARIABLE, &["iTwo"]);
}

#[test]
fn a_job_of_a_closed_document_keeps_nothing_in_the_one_that_opens_again() {
    let mut ws = Files::config_a(Case::Upper).start();
    // Two held jobs keep both workers, so the reopened document's job waits.
    open(&mut ws, "h.p", &gated_file());
    open(&mut ws, "a.p", &gated_file());
    wait_for_document(&ws, HELD, "h.p");
    wait_for_document(&ws, HELD, "a.p");
    close(&mut ws, "a.p");
    let text = format!("{EVENTS}{COUNT}DEFINE VARIABLE yNew AS INTEGER NO-UNDO.\ny");
    let cursor = open(&mut ws, "a.p", &text);
    wait_until(&ws, "the job of the new open", || {
        lines_of(&ws, QUEUED, "a.p") >= 2
    });

    // The job of the first open ends, then the new job runs. It must make the
    // base of the new text, and not find one of the old text.
    release(&ws, "a.p");
    wait_for_outcomes(&ws, 2);
    assert_eq!(
        lines_with(&ws, NOT_NEEDED),
        0,
        "the old job filled the slot of the new open: {}",
        ws.session.stderr()
    );
    assert_eq!(lines_of(&ws, MADE, "a.p"), 2, "{}", ws.session.stderr());
    let answer = ws.complete_at("a.p", cursor, None);
    assert!(!answer.list().incomplete, "{}", answer.summary());
    answer.list().contains(completion::VARIABLE, &["yNew"]);
}

#[test]
fn a_running_job_does_not_stop_the_refresh_of_a_request() {
    let mut ws = Files::config_a(Case::Upper).start();
    // The job holds its claim until the test lets it go.
    let text = format!(
        "{EVENTS}/* OXABL-TEST-HOLD:completion.prewarm@60000 */\n{COUNT}DEFINE VARIABLE iOne AS INTEGER NO-UNDO.\ni"
    );
    let cursor = open(&mut ws, "a.p", &text);
    wait_for_document(&ws, HELD, "a.p");
    // The request makes its own base, an edit makes it stale.
    ws.complete_at("a.p", cursor, None).list();
    ws.change(
        "a.p",
        2,
        (3, 0),
        (3, 0),
        "DEFINE VARIABLE iTwo AS INTEGER NO-UNDO.\n",
    );
    let after = Cursor {
        line: cursor.line + 1,
        ..cursor
    };
    let answer = settled_within(&mut ws, "a.p", after, 30);
    assert!(
        answer.is_some(),
        "no refresh ran while the job held its claim: {}",
        ws.session.stderr()
    );
    assert_eq!(
        outcomes(&ws),
        0,
        "the job ended first: {}",
        ws.session.stderr()
    );
}

/// Switch the keyword case of `oxabl.toml` and tell the server the file
/// changed on disk.
fn change_configuration(ws: &mut Ws, from: &str, to: &str) {
    let toml = ws.path("oxabl.toml");
    let text = std::fs::read_to_string(&toml).unwrap();
    assert!(text.contains(from), "{text}");
    std::fs::write(&toml, text.replace(from, to)).unwrap();
    ws.session.send(json!({
        "jsonrpc": "2.0",
        "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&toml), "type": 2}]}
    }));
}

#[test]
fn a_change_of_the_configuration_queues_the_open_documents_again() {
    let mut ws = Files::config_a(Case::Upper).start();
    open(&mut ws, "a.p", &held_file(0));
    wait_for_lines(&ws, MADE, 1);

    change_configuration(&mut ws, "Uppercase", "Lowercase");
    assert!(
        wait_within(&ws, MADE, 2, 10),
        "the open document got no base after the configuration changed: {}",
        ws.session.stderr()
    );
}

#[test]
fn after_a_change_of_the_configuration_the_document_used_last_keeps_its_base() {
    let mut ws = Files::config_a(Case::Upper).start();
    let names = ["d0", "d1", "d2", "d3", "d4", "d5"];
    for name in names {
        open(&mut ws, &format!("{name}.p"), &held_file(0));
    }
    // Six jobs for four places. A job that starts after four newer bases are
    // kept makes none, so how many bases go depends on the two workers.
    wait_for_outcomes(&ws, names.len());
    // Each document is the last one used once, and its base must stay while
    // the others queue behind it; the order of a map would drop it for two
    // rounds in six.
    let mut seen = lines_with(&ws, "prewarm");
    let mut ended = outcomes(&ws);
    let mut case = ("Uppercase", "Lowercase");
    for name in names {
        change(&mut ws, &format!("{name}.p"));
        change_configuration(&mut ws, case.0, case.1);
        case = (case.1, case.0);
        // Each document gets an outcome line: made, or not needed behind four
        // newer ones. A job logs it after it kept its base and dropped the
        // bases it outranked, so the round is whole when all six are there.
        ended += names.len();
        wait_for_outcomes(&ws, ended);
        let stderr = ws.session.stderr();
        let round: Vec<&str> = stderr
            .lines()
            .filter(|line| line.contains("prewarm"))
            .skip(seen)
            .collect();
        seen += round.len();
        assert!(
            round
                .iter()
                .any(|line| line.contains(MADE) && line.ends_with(&format!("/{name}.p"))),
            "{name} was used last and got no base: {round:#?}"
        );
        assert!(
            !round
                .iter()
                .any(|line| line.contains(EVICTED) && line.ends_with(&format!("/{name}.p"))),
            "{name} was used last and lost its base: {round:#?}"
        );
    }
}

#[test]
fn one_change_of_the_configuration_queues_the_open_documents_once() {
    let mut ws = Files::config_a(Case::Upper).start();
    // Large texts, so the requeue of the four takes long enough for the first
    // job to claim its slot, and a hold that keeps two jobs running across it.
    let marker = format!("/* OXABL-TEST-HOLD:completion.prewarm@800 */\n{COUNT}");
    for name in ["a", "b", "c", "d"] {
        open(&mut ws, &format!("{name}.p"), &large(&marker, ""));
    }
    wait_for_lines(&ws, MADE, 4);

    // A requeue before the last drop of the bases starts jobs that analyse
    // for nothing: they log a base as well.
    change_configuration(&mut ws, "Uppercase", "Lowercase");
    wait_for_lines(&ws, MADE, 8);
    sleep(Duration::from_millis(4000));
    assert_eq!(
        lines_with(&ws, MADE),
        8,
        "a job ran for nothing: {}",
        ws.session.stderr()
    );
}

#[test]
fn a_text_over_the_limit_gets_no_job() {
    let mut ws = Files::config_a(Case::Upper).start();
    let mut big = String::from(COUNT);
    while big.len() < (1 << 20) + 1024 {
        big.push_str("DEFINE VARIABLE iBig AS INTEGER NO-UNDO.\n");
    }
    open(&mut ws, "big.p", &big);
    // The control: a small file opened after it gets its job.
    open(&mut ws, "small.p", &held_file(0));
    wait_for_lines(&ws, MADE, 1);
    sleep(Duration::from_millis(1000));
    let stderr = ws.session.stderr();
    assert!(
        stderr
            .lines()
            .all(|line| !(line.contains("prewarm") && line.contains("/big.p"))),
        "a job ran for a text over the limit: {stderr}"
    );
}

#[test]
fn only_the_newest_four_unread_bases_stay() {
    let mut ws = Files::config_a(Case::Upper).start();
    // Two held jobs keep both workers while ten more documents open.
    open(&mut ws, "d0.p", &gated_file());
    open(&mut ws, "d1.p", &gated_file());
    wait_for_document(&ws, HELD, "d0.p");
    wait_for_document(&ws, HELD, "d1.p");
    for n in 2..12 {
        open(&mut ws, &format!("d{n}.p"), &logged_file());
    }
    wait_until(&ws, "twelve queued jobs", || lines_with(&ws, QUEUED) >= 12);

    // The queue holds eight: d2 and d3 never run. The newest documents run
    // first, and the oldest base goes whenever a fifth is kept. Whether a held
    // job still makes a base, and which of d4 to d7 do, depends on how the two
    // workers run, and the bound does not.
    release(&ws, "d0.p");
    release(&ws, "d1.p");
    wait_for_outcomes(&ws, 10);

    let stderr = ws.session.stderr();
    assert!(!stderr.contains("prewarm failed"), "{stderr}");
    let mut unread = 0;
    let mut kept: std::collections::BTreeMap<&str, i32> = std::collections::BTreeMap::new();
    for line in stderr.lines() {
        let step = if line.contains(MADE) {
            1
        } else if line.contains(EVICTED) {
            -1
        } else {
            continue;
        };
        unread += step;
        *kept.entry(document(line)).or_default() += step;
        // The daemon logs an eviction when it happens, and a base only after
        // it is kept: this count never passes the number of unread bases.
        assert!(
            unread <= 4,
            "{unread} unread bases after `{line}`: {stderr}"
        );
    }
    for name in ["d2.p", "d3.p"] {
        assert!(
            !kept.contains_key(name),
            "the job of {name} ran, and the queue holds eight: {stderr}"
        );
    }
    let stay: Vec<&str> = kept
        .iter()
        .filter(|(_, count)| **count > 0)
        .map(|(name, _)| *name)
        .collect();
    assert_eq!(
        stay,
        ["d10.p", "d11.p", "d8.p", "d9.p"],
        "the bases that stay: {stderr}"
    );
    // A held job that ends after four newer bases are kept makes none, and
    // then it has none to lose.
    for name in ["d0.p", "d1.p"] {
        assert_eq!(
            lines_of(&ws, MADE, name),
            lines_of(&ws, EVICTED, name),
            "{name} kept its base: {stderr}"
        );
    }
}

#[test]
fn a_base_that_a_request_read_is_not_evicted() {
    let mut ws = Files::config_a(Case::Upper).start();
    let cursor = open(&mut ws, "a.p", &held_file(0));
    wait_for_lines(&ws, MADE, 1);
    // The request reads the prewarmed base. a.p is the oldest document.
    ws.complete_at("a.p", cursor, None).list();
    for (made, name) in ["b", "c", "d", "e", "f"].iter().enumerate() {
        open(&mut ws, &format!("{name}.p"), &held_file(0));
        wait_for_lines(&ws, MADE, made + 2);
    }
    // Five unread bases: the oldest of them goes, and not the one that was read.
    wait_for_lines(&ws, EVICTED, 1);
    sleep(Duration::from_millis(500));
    let stderr = ws.session.stderr();
    let evicted: Vec<&str> = stderr.lines().filter(|l| l.contains(EVICTED)).collect();
    assert_eq!(evicted.len(), 1, "{stderr}");
    assert!(evicted[0].ends_with("/b.p"), "{stderr}");
}
