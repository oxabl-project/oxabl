//! The speed of completion in a file of 10,000 lines, through the real
//! `oxabl lsp`: after the request that makes the base of the document, a request
//! answers within 100 ms, also after an edit that makes the base stale.
//!
//! The limit is on the median of several requests, so one slow scheduling of a
//! loaded machine does not fail it. A request that runs an analysis of the file
//! takes more than 200 ms in a test build and fails it. The contexts are the
//! ones that a test build answers in under 30 ms: the benches of
//! `oxabl_pipeline` (`completion_bench`) cover the ones that collect more names
//! in a release build. The first request after the
//! document opened makes the base and is not counted (`docs/design/completion.md`,
//! "The budget").
//!
//! All fixtures are synthetic ABL.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

#[path = "lsp/completion.rs"]
mod completion;

use std::time::{Duration, Instant};

use completion::{Case, Cursor, Files, Ws};

const LIMIT: Duration = Duration::from_millis(100);
const REQUESTS: usize = 9;

/// Where the file's own text ends, and the words to ask about after it.
const CONTEXTS: [(&str, &str); 4] = [
    ("a statement start", "FI"),
    ("after DEFINE", "DEFINE "),
    ("a table after FIND", "FIND FIRST Cu"),
    ("the fields of a table", "DISPLAY Customer.Cu"),
];

/// 2,500 procedures of four lines, and `last` on the last line: 10,001 lines.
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

fn median(mut times: Vec<Duration>) -> Duration {
    times.sort();
    times[times.len() / 2]
}

fn ask(ws: &mut Ws, file: &str, cursor: Cursor) -> (Duration, usize) {
    let sent = Instant::now();
    let answer = ws.complete_at(file, cursor, None);
    let took = sent.elapsed();
    (took, answer.list().items.len())
}

#[test]
fn a_completion_in_a_file_of_10000_lines_answers_within_100_ms() {
    let mut ws = Files::config_a(Case::Upper).start();
    let mut slow = Vec::new();
    for (at, (context, word)) in CONTEXTS.into_iter().enumerate() {
        let file = format!("large{at}.p");
        let text = large(word);
        let lines = text.matches('\n').count() as u32;
        let cursor = Cursor {
            line: lines,
            character: word.encode_utf16().count() as u32,
        };
        assert!(lines >= 10_000, "the file has {lines} lines");
        let path = ws.path(&file);
        std::fs::write(&path, &text).unwrap();
        ws.session.open(&path, &text);

        // The first request makes the base; it has no limit.
        let (_, first) = ask(&mut ws, &file, cursor);
        assert!(first > 0, "{context}: the first request gave no item");

        let fresh: Vec<Duration> = (0..REQUESTS)
            .map(|_| ask(&mut ws, &file, cursor).0)
            .collect();

        // A one-character edit above the cursor: the base is older than the text.
        let stale: Vec<Duration> = (0..REQUESTS as u32)
            .map(|step| {
                ws.change(&file, 2 + step, (0, 0), (0, 0), " ");
                ask(&mut ws, &file, cursor).0
            })
            .collect();

        for (series, times) in [("fresh", fresh), ("stale", stale)] {
            let middle = median(times);
            eprintln!("{context}, {series}: median {middle:?}");
            if middle >= LIMIT {
                slow.push(format!("{context}, {series}: {middle:?}"));
            }
        }
    }
    assert!(
        slow.is_empty(),
        "a completion must answer within {LIMIT:?} in a file of 10,000 lines: {slow:?}"
    );
}
