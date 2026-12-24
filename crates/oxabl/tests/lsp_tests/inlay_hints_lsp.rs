//! Inlay hints through the real `oxabl lsp`: the lock a read takes, the index
//! a search uses, and where a raised buffer scope or an implicit transaction
//! starts and ends.
//!
//! The hints must say what the strict database rules say. The tests compare
//! them with the findings of `oxabl check --json` and the index choices of
//! `oxabl explain --json` over the same synthetic files, each a separate run.

use crate::common::wait::{self, Deadline};
use crate::session;

use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::Duration;

use serde_json::{Value, json};
use session::{Launch, Session};

const OXABL_BIN: &str = env!("CARGO_BIN_EXE_oxabl");
const FILES: [&str; 4] = ["schema.df", "billing.p", "reset.p", "partial.p"];
const STRICT: &str = "enable = [\"strict.locks\", \"strict.transactions\", \"strict.access\"]";

fn fixtures() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/inlay_hints")
}

/// A workspace with the fixture files and `lint` as its `[workspace.lint]`.
fn workspace(lint: &str) -> tempfile::TempDir {
    let root = tempfile::tempdir().unwrap();
    for name in FILES {
        std::fs::copy(fixtures().join(name), root.path().join(name)).unwrap();
    }
    std::fs::write(
        root.path().join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"hints\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n\
             [workspace.lint]\n{lint}\n"
        ),
    )
    .unwrap();
    root
}

fn capabilities() -> Value {
    json!({
        "textDocument": {"inlayHint": {}},
        "workspace": {"inlayHint": {"refreshSupport": true}}
    })
}

/// One hint, at a byte offset of its file.
#[derive(Debug, Clone)]
struct Hint {
    at: usize,
    line: usize,
    label: String,
    tooltip: String,
}

fn line_starts(text: &str) -> Vec<usize> {
    std::iter::once(0)
        .chain(text.match_indices('\n').map(|(i, _)| i + 1))
        .collect()
}

/// The hints of the open file `name` in the lines `from..to` (zero-based).
/// An answer an edit overtook is asked again.
fn hints_in(session: &mut Session, root: &Path, name: &str, from: u32, to: u32) -> Vec<Hint> {
    let path = root.join(name);
    let text = std::fs::read_to_string(&path).unwrap();
    let starts = line_starts(&text);
    for _ in 0..50 {
        let answer = session.request(
            "textDocument/inlayHint",
            json!({
                "textDocument": {"uri": session::file_uri(&path)},
                "range": {"start": {"line": from, "character": 0},
                          "end": {"line": to, "character": 0}}
            }),
        );
        if answer["error"]["code"] == json!(-32801) {
            std::thread::sleep(Duration::from_millis(20));
            continue;
        }
        let hints = answer["result"]
            .as_array()
            .unwrap_or_else(|| panic!("inlayHint gave no list: {answer}"));
        return hints
            .iter()
            .map(|h| {
                let line = h["position"]["line"].as_u64().unwrap() as usize;
                let character = h["position"]["character"].as_u64().unwrap() as usize;
                Hint {
                    at: starts[line] + character,
                    line: line + 1,
                    label: h["label"].as_str().unwrap().to_string(),
                    tooltip: h["tooltip"].as_str().unwrap_or_default().to_string(),
                }
            })
            .collect();
    }
    panic!("every inlayHint answer for {name} was overtaken by an edit");
}

/// The hints of the whole open file `name`.
fn hints(session: &mut Session, root: &Path, name: &str) -> Vec<Hint> {
    hints_in(session, root, name, 0, 10_000)
}

fn open(session: &mut Session, root: &Path, name: &str) {
    let path = root.join(name);
    session.open(&path, &std::fs::read_to_string(&path).unwrap());
}

/// The findings `oxabl check --json` reports for `name`: code and byte span.
fn findings(root: &Path, name: &str) -> Vec<(String, usize, usize)> {
    let output = Command::new(OXABL_BIN)
        .args(["check", "--json", name])
        .current_dir(root)
        .output()
        .unwrap();
    let report: Value = serde_json::from_slice(&output.stdout)
        .unwrap_or_else(|e| panic!("check --json: {e}: {output:?}"));
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            (
                d["code"].as_str().unwrap().to_string(),
                d["span"]["start"].as_u64().unwrap() as usize,
                d["span"]["end"].as_u64().unwrap() as usize,
            )
        })
        .collect()
}

/// The findings the server published for the open file `name`: code and
/// byte span.
fn published(session: &Session, root: &Path, name: &str) -> Vec<(String, usize, usize)> {
    let path = root.join(name);
    let uri = session::file_uri(&path);
    let starts = line_starts(&std::fs::read_to_string(&path).unwrap());
    let message = session.wait_for(|m| {
        m["method"] == json!("textDocument/publishDiagnostics") && m["params"]["uri"] == json!(uri)
    });
    let at = |p: &Value| {
        starts[p["line"].as_u64().unwrap() as usize] + p["character"].as_u64().unwrap() as usize
    };
    let mut found: Vec<_> = message["params"]["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            (
                d["code"].as_str().unwrap().to_string(),
                at(&d["range"]["start"]),
                at(&d["range"]["end"]),
            )
        })
        .collect();
    found.sort();
    found
}

/// The index choices `oxabl explain --json` names for `name`: line, index,
/// whole-index scan. Tables the schema does not have are left out.
fn index_choices(root: &Path, name: &str) -> Vec<(usize, String, bool)> {
    let output = Command::new(OXABL_BIN)
        .args(["explain", "--json", "--schema", "schema.df", name])
        .current_dir(root)
        .output()
        .unwrap();
    let report: Value = serde_json::from_slice(&output.stdout)
        .unwrap_or_else(|e| panic!("explain --json: {e}: {output:?}"));
    let mut choices: Vec<_> = report["units"]
        .as_array()
        .unwrap()
        .iter()
        .flat_map(|u| u["effects"].as_array().unwrap())
        .filter(|e| !e["table"].as_str().unwrap().starts_with("?:"))
        .filter_map(|e| {
            Some((
                e["line"].as_u64()? as usize,
                e["index"].as_str()?.to_string(),
                e["reason"].as_str()?.contains("whole=true"),
            ))
        })
        .collect();
    choices.sort();
    choices
}

/// The `(start, end)` pairs of the block hints whose labels end in
/// `starts` / `ends` after `prefix`, matched in nesting order.
fn blocks(hints: &[Hint], prefix: &str) -> Vec<(usize, usize, String)> {
    let mut open: Vec<&Hint> = Vec::new();
    let mut pairs = Vec::new();
    for h in hints {
        if let Some(what) = h.label.strip_suffix(" starts") {
            if what.ends_with(prefix) {
                open.push(h);
            }
        } else if let Some(what) = h.label.strip_suffix(" ends")
            && what.ends_with(prefix)
        {
            let start = open.pop().expect("an end hint with no start hint");
            assert_eq!(start.label.strip_suffix(" starts"), Some(what));
            pairs.push((start.at, h.at, what.to_string()));
        }
    }
    assert!(open.is_empty(), "start hints with no end hint: {open:?}");
    pairs.sort();
    pairs
}

/// The findings of the strict database rules.
fn database(findings: &[(String, usize, usize)]) -> Vec<(String, usize, usize)> {
    let mut found: Vec<_> = findings
        .iter()
        .filter(|(c, ..)| ["LK", "TX", "DB"].iter().any(|p| c.starts_with(p)))
        .cloned()
        .collect();
    found.sort();
    found
}

fn coded(findings: &[(String, usize, usize)], codes: &[&str]) -> Vec<(usize, usize)> {
    let mut spans: Vec<_> = findings
        .iter()
        .filter(|(c, ..)| codes.contains(&c.as_str()))
        .map(|(_, s, e)| (*s, *e))
        .collect();
    spans.sort();
    spans
}

/// Every finding lies in one block pair, and each pair holds one finding.
#[track_caller]
fn one_finding_per_block(pairs: &[(usize, usize, String)], spans: &[(usize, usize)]) {
    assert_eq!(pairs.len(), spans.len(), "{pairs:?} against {spans:?}");
    for (s, e) in spans {
        let holding = pairs.iter().filter(|(a, b, _)| a <= s && e <= b).count();
        assert!(
            holding >= 1,
            "no block hint holds the finding at {s}..{e}: {pairs:?}"
        );
    }
}

#[test]
fn the_hints_say_what_the_strict_rules_and_explain_say() {
    let root = workspace(STRICT);
    let mut session = Session::start_with(root.path(), capabilities());
    assert_eq!(
        session.initialized["result"]["capabilities"]["inlayHintProvider"],
        json!(true)
    );
    let mut kinds_seen = [0usize; 4];
    for name in ["billing.p", "reset.p"] {
        open(&mut session, root.path(), name);
        let found = findings(root.path(), name);
        // The editor's database findings are those of `oxabl check`.
        assert_eq!(
            database(&published(&session, root.path(), name)),
            database(&found),
            "{name}"
        );
        let hints = hints(&mut session, root.path(), name);

        // A lock hint follows the name of each read LK001 reports, and only there.
        let locks: Vec<_> = hints.iter().filter(|h| h.label == "SHARE-LOCK").collect();
        let mut at: Vec<_> = locks.iter().map(|h| h.at).collect();
        at.sort();
        let lk001: Vec<_> = coded(&found, &["LK001"]).iter().map(|(_, e)| *e).collect();
        assert_eq!(at, lk001, "{name}: lock hints against LK001");
        assert!(locks.iter().all(|h| h.tooltip.contains("LK001")));

        // An index hint for each search explain names an index for.
        let mut index: Vec<_> = hints
            .iter()
            .filter_map(|h| {
                let rest = h.label.strip_prefix("index ")?;
                let (name, whole) = match rest.strip_suffix(", WHOLE-INDEX") {
                    Some(name) => (name, true),
                    None => (rest, false),
                };
                Some((h.line, name.to_string(), whole))
            })
            .collect();
        index.sort();
        assert_eq!(
            index,
            index_choices(root.path(), name),
            "{name}: index hints"
        );

        // A scope pair around each scope TX005 reports raised.
        let scopes = blocks(&hints, " scope");
        one_finding_per_block(&scopes, &coded(&found, &["TX005"]));

        // A transaction pair around the update of each block TX001 or TX002 reports.
        let transactions = blocks(&hints, "transaction");
        one_finding_per_block(&transactions, &coded(&found, &["TX001", "TX002"]));

        kinds_seen[0] += locks.len();
        kinds_seen[1] += index.len();
        kinds_seen[2] += scopes.len();
        kinds_seen[3] += transactions.len();
        assert_eq!(
            hints.len(),
            locks.len() + index.len() + 2 * (scopes.len() + transactions.len()),
            "{name}: a hint of no kind: {hints:?}"
        );
    }
    // Each comparison above compared something.
    assert_eq!(kinds_seen, [3, 7, 1, 2]);
}

#[test]
fn the_hints_are_placed_at_the_code_they_are_about() {
    let root = workspace(STRICT);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "billing.p");
    let hints = hints(&mut session, root.path(), "billing.p");
    let text = std::fs::read_to_string(root.path().join("billing.p")).unwrap();
    let placed: Vec<_> = hints
        .iter()
        .map(|h| {
            let line = text.lines().nth(h.line - 1).unwrap_or("");
            let column = h.at - line_starts(&text)[h.line - 1];
            (h.line, format!("{}|{}", &line[..column], h.label))
        })
        .collect();
    let expected = [
        (2, "|customer scope starts"),
        (7, "FOR EACH customer|index region-name"),
        (10, "FIND FIRST customer|SHARE-LOCK"),
        (10, "FIND FIRST customer|index custnum"),
        (13, "FIND FIRST ttnote|index pk"),
        (16, "    |transaction starts"),
        (16, "    FOR EACH invoice|SHARE-LOCK"),
        (16, "    FOR EACH invoice|index cust"),
        (18, "    END.|transaction ends"),
        (22, "    FOR EACH invoice|index invnum, WHOLE-INDEX"),
        (25, "    IF CAN-FIND(FIRST invoice|SHARE-LOCK"),
        (25, "    IF CAN-FIND(FIRST invoice|index invnum"),
        (27, "END PROCEDURE.|customer scope ends"),
    ];
    let expected: Vec<_> = expected.iter().map(|(l, s)| (*l, s.to_string())).collect();
    assert_eq!(placed, expected);
}

#[test]
fn a_file_the_analysis_cannot_judge_gives_no_hint() {
    let root = workspace(STRICT);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "partial.p");
    // Text the preprocessor did not expand stands where a lock phrase or a
    // condition may be: the rules are silent, explain names no index, and
    // the hints are silent too.
    let editor = published(&session, root.path(), "partial.p");
    assert!(editor.iter().any(|(c, ..)| c == "PREPROC007"), "{editor:?}");
    assert_eq!(database(&editor), []);
    assert_eq!(database(&findings(root.path(), "partial.p")), []);
    assert!(index_choices(root.path(), "partial.p").is_empty());
    let hints = hints(&mut session, root.path(), "partial.p");
    assert!(hints.is_empty(), "{hints:?}");
}

/// The `(line, index, whole)` of each index hint, in the order of `explain`.
fn index_labels(hints: &[Hint]) -> Vec<(usize, String, bool)> {
    let mut index: Vec<_> = hints
        .iter()
        .filter_map(|h| {
            let rest = h.label.strip_prefix("index ")?;
            Some(match rest.strip_suffix(", WHOLE-INDEX") {
                Some(name) => (h.line, name.to_string(), true),
                None => (h.line, rest.to_string(), false),
            })
        })
        .collect();
    index.sort();
    index
}

#[test]
fn a_workspace_without_strict_database_rules_gives_only_the_index_hint() {
    // No `[workspace.lint]` at all, and one that enables an unrelated group.
    for lint in ["", "enable = [\"strict.handles\"]"] {
        let root = workspace(lint);
        let mut session = Session::start_with(root.path(), capabilities());
        for name in ["billing.p", "reset.p"] {
            open(&mut session, root.path(), name);
            let hints = hints(&mut session, root.path(), name);
            // The same indexes `explain` names, and no hint of another kind.
            let expected = index_choices(root.path(), name);
            assert!(!expected.is_empty(), "{name}");
            assert_eq!(index_labels(&hints), expected, "{name}: {lint}");
            assert_eq!(hints.len(), expected.len(), "{name}: {hints:?}");
        }
    }
}

#[test]
fn the_strict_rules_add_their_kinds_to_the_index_hint() {
    let plain = workspace("");
    let strict = workspace(STRICT);
    let mut a = Session::start_with(plain.path(), capabilities());
    let mut b = Session::start_with(strict.path(), capabilities());
    open(&mut a, plain.path(), "billing.p");
    open(&mut b, strict.path(), "billing.p");
    let without = hints(&mut a, plain.path(), "billing.p");
    let with = hints(&mut b, strict.path(), "billing.p");
    assert!(with.len() > without.len());
    assert_eq!(index_labels(&with), index_labels(&without));
    assert!(with.iter().any(|h| h.label == "SHARE-LOCK"));
    assert!(with.iter().any(|h| h.label == "transaction starts"));
}

#[test]
fn the_index_setting_turns_the_default_index_hint_off() {
    let root = workspace("");
    let mut session = Session::start_with_options(
        root.path(),
        capabilities(),
        json!({"inlayHints": {"index": false}}),
    );
    open(&mut session, root.path(), "billing.p");
    let off = hints(&mut session, root.path(), "billing.p");
    assert!(off.is_empty(), "{off:?}");

    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeConfiguration",
        "params": {"settings": {"oxabl": {"inlayHints": {"index": true}}}}
    }));
    session.wait_for(|m| m["method"] == json!("workspace/inlayHint/refresh"));
    let on = hints(&mut session, root.path(), "billing.p");
    assert!(!index_labels(&on).is_empty(), "{on:?}");
}

#[test]
fn no_hint_without_diagnostics() {
    let root = workspace("[workspace.features]\ndiagnostics = false");
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "billing.p");
    let hints = hints(&mut session, root.path(), "billing.p");
    assert!(hints.is_empty(), "{hints:?}");
}

#[test]
fn the_index_hint_needs_a_file_the_analysis_can_judge() {
    let root = workspace_with(
        "",
        &[
            // A recovered parse: the second statement is broken.
            (
                "broken.p",
                "FIND FIRST customer WHERE customer.custnum = 1 NO-ERROR.\n\
                 FOR EACH ) invoice WHERE invoice.custnum = 5:\nEND.\n",
            ),
            (
                "ok.p",
                "FIND FIRST customer WHERE customer.custnum = 1 NO-ERROR.\n",
            ),
            // Text the preprocessor did not expand.
            (
                "partial.p",
                &std::fs::read_to_string(fixtures().join("partial.p")).unwrap(),
            ),
        ],
    );
    let mut session = Session::start_with(root.path(), capabilities());
    for name in ["broken.p", "ok.p", "partial.p"] {
        open(&mut session, root.path(), name);
    }
    let ok = hints(&mut session, root.path(), "ok.p");
    assert_eq!(index_labels(&ok).len(), 1, "{ok:?}");
    for name in ["broken.p", "partial.p"] {
        let hints = hints(&mut session, root.path(), name);
        assert!(hints.is_empty(), "{name}: {hints:?}");
    }
}

#[test]
fn a_read_after_an_include_that_did_not_arrive_gives_no_index_hint() {
    let find = "FIND FIRST customer WHERE customer.custnum = 1 NO-ERROR.\n";
    let root = workspace_with(
        "[workspace.sources]\ninclude_paths = [\".\"]",
        &[
            // The missing include may define a temp-table named `customer`.
            ("before.p", &format!("{{missing.i}}\n{find}")),
            ("after.p", &format!("{find}{{missing.i}}\n")),
            ("present.p", &format!("{{defs.i}}\n{find}")),
            ("defs.i", "DEFINE VARIABLE n AS INTEGER NO-UNDO.\n"),
        ],
    );
    let mut session = Session::start_with(root.path(), capabilities());
    for name in ["before.p", "after.p", "present.p"] {
        open(&mut session, root.path(), name);
    }
    let before = hints(&mut session, root.path(), "before.p");
    assert!(before.is_empty(), "{before:?}");
    // The same read with the include found, and with the missing include
    // after the read, shows its hint: the empty answer above comes from the
    // missing include before the read.
    for name in ["present.p", "after.p"] {
        let hints = hints(&mut session, root.path(), name);
        let labels: Vec<_> = hints.iter().map(|h| h.label.as_str()).collect();
        assert_eq!(labels, ["index custnum"], "{name}");
    }
}

/// The hints that follow a strict rule: every kind but the index hint.
fn rule_hints(hints: &[Hint]) -> Vec<&Hint> {
    hints
        .iter()
        .filter(|h| !h.label.starts_with("index "))
        .collect()
}

#[test]
fn a_file_the_rules_do_not_judge_gives_no_hint_of_a_rule_and_no_finding() {
    let body =
        "FIND FIRST customer.\nFOR EACH invoice EXCLUSIVE-LOCK:\n    invoice.invnum = 1.\nEND.\n";
    let method = |header: &str| {
        let indented: String = body.lines().map(|l| format!("        {l}\n")).collect();
        format!(
            "CLASS {header}:\n    METHOD PUBLIC VOID m():\n{indented}    END METHOD.\nEND CLASS.\n"
        )
    };
    let root = workspace_with(
        &format!("[workspace.sources]\ninclude_paths = [\".\"]\n[workspace.lint]\n{STRICT}"),
        &[
            ("control.p", body),
            // An include that did not arrive may hold a block, a buffer or a
            // transaction.
            ("lost.p", &format!("{body}{{missing.i}}\n")),
            ("control.cls", &method("control")),
            // A base class that is not read may define a temp-table named
            // `customer` or `invoice`.
            ("unread.cls", &method("unread INHERITS Nobody")),
        ],
    );
    let mut session = Session::start_with(root.path(), capabilities());
    for name in ["control.p", "lost.p", "control.cls", "unread.cls"] {
        open(&mut session, root.path(), name);
    }
    for name in ["control.p", "control.cls"] {
        let found = database(&findings(root.path(), name));
        assert!(!found.is_empty(), "{name}: the control has no finding");
        let hints = hints(&mut session, root.path(), name);
        assert!(!rule_hints(&hints).is_empty(), "{name}: {hints:?}");
    }
    for name in ["lost.p", "unread.cls"] {
        assert_eq!(database(&findings(root.path(), name)), [], "{name}");
        let hints = hints(&mut session, root.path(), name);
        assert!(rule_hints(&hints).is_empty(), "{name}: {hints:?}");
    }
}

#[test]
fn only_the_requested_range_is_answered() {
    let root = workspace(STRICT);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "billing.p");
    let all = hints(&mut session, root.path(), "billing.p");
    // Lines 15 to 21: the procedure `post-invoices`.
    let some = hints_in(&mut session, root.path(), "billing.p", 14, 21);
    let lines: Vec<_> = some.iter().map(|h| h.line).collect();
    assert_eq!(lines, [16, 16, 16, 18]);
    let expected: Vec<_> = all
        .iter()
        .filter(|h| (15..=21).contains(&h.line))
        .map(|h| &h.label)
        .collect();
    assert_eq!(some.iter().map(|h| &h.label).collect::<Vec<_>>(), expected);
}

#[test]
fn each_kind_turns_off_on_its_own() {
    let root = workspace(STRICT);
    let mut session = Session::start_with_options(
        root.path(),
        capabilities(),
        json!({"inlayHints": {"locks": false}}),
    );
    open(&mut session, root.path(), "billing.p");
    let kinds = |hints: &[Hint]| {
        let mut kinds: Vec<&str> = hints
            .iter()
            .map(|h| match h.label.as_str() {
                "SHARE-LOCK" => "locks",
                l if l.starts_with("index ") => "index",
                l if l.contains(" scope ") => "scope",
                _ => "transactions",
            })
            .collect();
        kinds.sort();
        kinds.dedup();
        kinds
    };
    let off = hints(&mut session, root.path(), "billing.p");
    assert_eq!(kinds(&off), ["index", "scope", "transactions"]);

    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeConfiguration",
        "params": {"settings": {"oxabl": {"inlayHints": {"locks": true, "index": false}}}}
    }));
    // The client is asked to ask again.
    session.wait_for(|m| m["method"] == json!("workspace/inlayHint/refresh"));
    let on = hints(&mut session, root.path(), "billing.p");
    assert_eq!(kinds(&on), ["locks", "scope", "transactions"]);

    for (key, left) in [
        ("scope", vec!["locks", "transactions"]),
        ("transactions", vec!["locks"]),
    ] {
        session.send(json!({
            "jsonrpc": "2.0", "method": "workspace/didChangeConfiguration",
            "params": {"settings": {"oxabl": {"inlayHints": {key: false}}}}
        }));
        session.wait_for(|m| m["method"] == json!("workspace/inlayHint/refresh"));
        assert_eq!(kinds(&hints(&mut session, root.path(), "billing.p")), left);
    }
}

#[test]
fn a_client_without_inlay_hints_is_offered_none() {
    let root = workspace(STRICT);
    let session = Session::start_with(root.path(), json!({}));
    assert!(
        session.initialized["result"]["capabilities"]
            .get("inlayHintProvider")
            .is_none()
    );
}

#[test]
fn an_edit_moves_the_hints_with_the_text() {
    let root = workspace(STRICT);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "billing.p");
    let before = hints_in(&mut session, root.path(), "billing.p", 9, 10);
    assert_eq!(
        before.iter().map(|h| h.label.as_str()).collect::<Vec<_>>(),
        ["SHARE-LOCK", "index custnum"]
    );
    // The read now names its lock: LK001 is silent, and the hint goes.
    let path = root.path().join("billing.p");
    let text = std::fs::read_to_string(&path)
        .unwrap()
        .replace("customer.custnum = 1.", "customer.custnum = 1 NO-LOCK.");
    std::fs::write(&path, &text).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": session::file_uri(&path), "version": 2},
            "contentChanges": [{"text": text}]
        }
    }));
    let after = hints_in(&mut session, root.path(), "billing.p", 9, 10);
    assert_eq!(
        after.iter().map(|h| h.label.as_str()).collect::<Vec<_>>(),
        ["index custnum"]
    );
    assert_eq!(
        coded(&findings(root.path(), "billing.p"), &["LK001"]).len(),
        2
    );
}

/// A workspace with the fixture schema, `toml` added to its `oxabl.toml`, and
/// `files`.
fn workspace_with(toml: &str, files: &[(&str, &str)]) -> tempfile::TempDir {
    let root = tempfile::tempdir().unwrap();
    std::fs::copy(fixtures().join("schema.df"), root.path().join("schema.df")).unwrap();
    std::fs::write(
        root.path().join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"hints\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n{toml}\n"
        ),
    )
    .unwrap();
    for (name, text) in files {
        std::fs::write(root.path().join(name), text).unwrap();
    }
    root
}

/// Replace the text of the open file `name` with `text`, on disk too.
fn change(session: &mut Session, root: &Path, name: &str, version: i32, text: &str) {
    let path = root.join(name);
    std::fs::write(&path, text).unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": session::file_uri(&path), "version": version},
            "contentChanges": [{"text": text}]
        }
    }));
}

/// Each hint as `line|text before it|label`.
fn placed(hints: &[Hint], text: &str) -> Vec<String> {
    let starts = line_starts(text);
    hints
        .iter()
        .map(|h| {
            let line = text.lines().nth(h.line - 1).unwrap_or("");
            let column = (h.at - starts[h.line - 1]).min(line.len());
            format!("{}|{}|{}", h.line, &line[..column], h.label)
        })
        .collect()
}

/// The hints a fresh server gives for `name` with its text on disk.
fn fresh_hints(root: &Path, name: &str) -> Vec<String> {
    let mut session = Session::start_with(root, capabilities());
    open(&mut session, root, name);
    let text = std::fs::read_to_string(root.join(name)).unwrap();
    placed(&hints(&mut session, root, name), &text)
}

#[test]
fn an_edit_that_keeps_the_expanded_text_moves_the_hints() {
    let lint = format!("[workspace.lint]\n{STRICT}");
    let before = "&SCOPED-DEFINE foo bar\nFIND FIRST customer WHERE customer.custnum = 1.\n\
                  DISPLAY customer.name.\n";
    let root = workspace_with(&lint, &[("defines.p", before)]);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "defines.p");
    let expected = [
        "2|FIND FIRST customer|SHARE-LOCK",
        "2|FIND FIRST customer|index custnum",
    ];
    assert_eq!(
        placed(&hints(&mut session, root.path(), "defines.p"), before),
        expected
    );

    // The directive line grows: the expanded text is the same, the file's
    // bytes move.
    let longer = before.replace("foo bar", "foo barbazqux /* longer */");
    change(&mut session, root.path(), "defines.p", 2, &longer);
    let after = placed(&hints(&mut session, root.path(), "defines.p"), &longer);
    assert_eq!(after, expected);

    // The table name comes from a define: the read now holds a reference,
    // and the answer is a fresh server's.
    let referenced = "&SCOPED-DEFINE t customer\nFIND FIRST {&t} WHERE customer.custnum = 1.\n\
                      DISPLAY customer.name.\n";
    change(&mut session, root.path(), "defines.p", 3, referenced);
    let after = placed(&hints(&mut session, root.path(), "defines.p"), referenced);
    assert_eq!(after, fresh_hints(root.path(), "defines.p"));

    change(&mut session, root.path(), "defines.p", 4, &longer);
    let after = placed(&hints(&mut session, root.path(), "defines.p"), &longer);
    assert_eq!(after, expected);
}

/// A procedure file of `procedures` procedures, each with reads and updates.
fn big_file(procedures: usize) -> String {
    let mut s = String::from("DEFINE VARIABLE total AS INTEGER NO-UNDO.\n");
    for k in 0..procedures {
        s.push_str(&format!(
            "PROCEDURE p{k}:\n\
                 FIND FIRST customer WHERE customer.custnum = {k} NO-ERROR.\n\
                 FOR EACH invoice WHERE invoice.custnum = {k}:\n\
                     invoice.amount = 0.\n\
                 END.\n\
             END PROCEDURE.\n"
        ));
    }
    s
}

#[test]
fn an_edit_of_another_file_does_not_overtake_the_answer() {
    let lint = format!("[workspace.lint]\n{STRICT}");
    let root = workspace_with(
        &lint,
        &[("big.p", &held(&big_file(20))), ("other.p", "MESSAGE 1.\n")],
    );
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "big.p");
    let big = root.path().join("big.p");
    let other = root.path().join("other.p");
    let ask = json!({
        "textDocument": {"uri": session::file_uri(&big)},
        "range": {"start": {"line": 0, "character": 0}, "end": {"line": 10, "character": 0}}
    });
    session.send(
        json!({"jsonrpc": "2.0", "id": 777, "method": "textDocument/inlayHint", "params": ask}),
    );
    // Another file opens and changes while the analysis runs.
    session.open(&other, "MESSAGE 1.\n");
    for version in 2..6 {
        session.send(json!({
            "jsonrpc": "2.0", "method": "textDocument/didChange",
            "params": {
                "textDocument": {"uri": session::file_uri(&other), "version": version},
                "contentChanges": [{"text": format!("MESSAGE {version}.\n")}]
            }
        }));
    }
    let answer = session.wait_for(|m| m["id"] == json!(777));
    // VS Code does not ask again after `ContentModified`: it shows no hints.
    assert!(answer.get("error").is_none(), "{answer}");
    let labels: Vec<_> = answer["result"]
        .as_array()
        .unwrap()
        .iter()
        .map(|h| h["label"].as_str().unwrap().to_string())
        .collect();
    assert!(labels.contains(&"SHARE-LOCK".to_string()), "{labels:?}");
}

/// The threads of `pid` whose name starts with `prefix`.
fn threads_named(pid: u32, prefix: &str) -> usize {
    let Ok(tasks) = std::fs::read_dir(format!("/proc/{pid}/task")) else {
        return 0;
    };
    tasks
        .flatten()
        .filter(|t| {
            std::fs::read_to_string(t.path().join("comm")).is_ok_and(|n| n.starts_with(prefix))
        })
        .count()
}

#[test]
fn a_burst_of_edits_runs_one_analysis_at_a_time() {
    let lint = format!("[workspace.lint]\n{STRICT}");
    let text = held(&big_file(20));
    let root = workspace_with(&lint, &[("big.p", &text)]);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "big.p");
    // The daemon serves the session once it has registered itself.
    hints_in(&mut session, root.path(), "big.p", 0, 1);
    let big = root.path().join("big.p");
    let count = 8;
    let send_edit_and_ask = |session: &mut Session, k: usize| {
        session.send(json!({
            "jsonrpc": "2.0", "method": "textDocument/didChange",
            "params": {
                "textDocument": {"uri": session::file_uri(&big), "version": 2 + k as i32},
                "contentChanges": [{"text": format!("{text}/* edit {k} */\n")}]
            }
        }));
        session.send(json!({
            "jsonrpc": "2.0", "id": 900 + k, "method": "textDocument/inlayHint",
            "params": {
                "textDocument": {"uri": session::file_uri(&big)},
                "range": {"start": {"line": 0, "character": 0}, "end": {"line": 10, "character": 0}}
            }
        }));
    };
    // The first request is in its analysis, which holds, before the rest of
    // the burst comes, so it is never stale. The hold lasts `HOLD_TIME` (3 s):
    // the test needs the server to read the rest of the burst within it.
    send_edit_and_ask(&mut session, 0);
    wait_for_analyses(&session, 2);
    for k in 1..count {
        send_edit_and_ask(&mut session, k);
    }
    let mut answers = std::collections::BTreeMap::new();
    let deadline = Deadline::after(wait::HANG_LIMIT);
    while answers.len() < count {
        assert!(!deadline.passed(), "answers: {answers:?}");
        if let Some(m) = session.try_next(Duration::from_millis(100))
            && let Some(id) = m["id"]
                .as_u64()
                .filter(|id| (900..900 + count as u64).contains(id))
            && m.get("method").is_none()
        {
            answers.insert(id, m);
        }
    }
    // Which requests an edit supersedes depends on when the server reads each
    // frame, so only what holds for every timing is asserted.
    assert_eq!(analyses_at_once(&session), 1, "{}", session.stderr());
    let mut with_hints = 0;
    for (id, answer) in &answers {
        match answer.get("result") {
            Some(_) => with_hints += 1,
            None => assert_eq!(answer["error"]["code"], json!(-32801), "request {id}"),
        }
    }
    let last = &answers[&(900 + count as u64 - 1)];
    assert!(
        last["result"].as_array().is_some_and(|h| !h.is_empty()),
        "{last}"
    );
    // A superseded request is answered with no analysis: the opening request
    // and each answer with hints are the only ones.
    assert!(with_hints < count, "{answers:?}");
    assert_eq!(
        analyses(&session),
        1 + with_hints,
        "{answers:?}\n{}",
        session.stderr()
    );
}

/// The most analyses of hints that were between their two lines of the
/// daemon's stderr at once.
fn analyses_at_once(session: &Session) -> usize {
    let (mut running, mut most) = (0usize, 0);
    for line in session.stderr().lines() {
        if line.contains("OXABL-TEST-HOLD started: lsp.inlay-hints") {
            running += 1;
            most = most.max(running);
        } else if line.contains("OXABL-TEST-HOLD ended: lsp.inlay-hints") {
            running -= 1;
        }
    }
    most
}

/// How many analyses of hints have started, from the daemon's stderr: each
/// writes a line when it begins to hold.
fn analyses(session: &Session) -> usize {
    session
        .stderr()
        .matches("OXABL-TEST-HOLD started: lsp.inlay-hints")
        .count()
}

#[track_caller]
fn wait_for_analyses(session: &Session, wanted: usize) {
    assert!(
        wait::poll(|| analyses(session) >= wanted),
        "no analysis {wanted}, so hung; stderr:\n{}",
        session.stderr()
    );
}

#[test]
fn a_kind_whose_rule_is_off_gives_no_hint() {
    let root = workspace(&format!("{STRICT}\nLK001 = \"off\"\nTX005 = \"off\""));
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "billing.p");
    let found = findings(root.path(), "billing.p");
    assert!(coded(&found, &["LK001", "TX005"]).is_empty(), "{found:?}");
    let hints = hints(&mut session, root.path(), "billing.p");
    let labels: Vec<_> = hints.iter().map(|h| h.label.as_str()).collect();
    assert!(!labels.contains(&"SHARE-LOCK"), "{labels:?}");
    assert!(!labels.iter().any(|l| l.contains(" scope ")), "{labels:?}");
    // The kinds whose rules are on still show.
    assert!(labels.contains(&"transaction starts"), "{labels:?}");
    assert!(labels.contains(&"index cust"), "{labels:?}");
}

#[test]
fn a_lock_hint_says_that_the_startup_option_is_not_read() {
    let root = workspace(STRICT);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "billing.p");
    let hints = hints(&mut session, root.path(), "billing.p");
    let lock = hints.iter().find(|h| h.label == "SHARE-LOCK").unwrap();
    assert!(lock.tooltip.contains("`-NL`"), "{}", lock.tooltip);
}

const INCLUDE: &str = "FIND FIRST customer WHERE customer.custnum = 1.\n\
                       &IF DEFINED(full) = 0 &THEN\n\
                       FIND FIRST invoice WHERE invoice.invnum = 7.\n\
                       &ENDIF\n";

const INCLUDER: &str = "DEFINE TEMP-TABLE customer NO-UNDO\n    FIELD custnum AS INTEGER\n    \
                        INDEX k custnum.\n{reads.i}\n";

#[test]
fn an_include_shows_its_context_or_only_what_no_includer_changes() {
    let toml = format!("[workspace.sources]\ninclude_paths = [\".\"]\n[workspace.lint]\n{STRICT}");
    let root = workspace_with(&toml, &[("reads.i", INCLUDE), ("main.p", INCLUDER)]);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "reads.i");

    // Alone: the read under `&IF` depends on the includer and gives no hint;
    // the other read says that an includer can change it.
    let alone = hints(&mut session, root.path(), "reads.i");
    assert_eq!(
        placed(&alone, INCLUDE),
        [
            "1|FIND FIRST customer|SHARE-LOCK",
            "1|FIND FIRST customer|index custnum"
        ]
    );
    assert!(
        alone.iter().all(|h| h.tooltip.contains("include alone")),
        "{alone:?}"
    );

    // In `main.p`, `customer` is a temp-table: no lock, its own index.
    let include = root.path().join("reads.i");
    let main = oxabl_common::canonical_path(root.path().join("main.p")).unwrap();
    let answer = session.request(
        "oxabl/selectIncluderContext",
        json!({"textDocument": {"uri": session::file_uri(&include)}, "root": main}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    let inside = hints(&mut session, root.path(), "reads.i");
    assert_eq!(
        placed(&inside, INCLUDE),
        [
            "1|FIND FIRST customer|index k",
            "3|FIND FIRST invoice|SHARE-LOCK",
            "3|FIND FIRST invoice|index invnum"
        ]
    );
    assert!(
        inside.iter().all(|h| h.tooltip.contains("`main.p`")),
        "{inside:?}"
    );

    // Back to fragment mode.
    let answer = session.request(
        "oxabl/selectIncluderContext",
        json!({"textDocument": {"uri": session::file_uri(&include)}, "root": null}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    let again = hints(&mut session, root.path(), "reads.i");
    assert_eq!(placed(&again, INCLUDE), placed(&alone, INCLUDE));
}

const NESTED: &str = "FOR EACH customer NO-LOCK:\n    DISPLAY customer.name.\nEND.\n\
                      FIND FIRST customer WHERE customer.custnum = 1 EXCLUSIVE-LOCK.\n\
                      customer.name = \"x\".\n";

#[test]
fn two_blocks_at_one_place_nest() {
    let lint = format!("[workspace.lint]\n{STRICT}");
    let root = workspace_with(&lint, &[("nested.p", NESTED)]);
    let found = findings(root.path(), "nested.p");
    assert_eq!(coded(&found, &["TX005"]).len(), 1, "{found:?}");
    assert_eq!(coded(&found, &["TX002"]).len(), 1, "{found:?}");
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "nested.p");
    let hints = hints(&mut session, root.path(), "nested.p");
    let blocks: Vec<_> = hints
        .iter()
        .filter(|h| h.label.ends_with(" starts") || h.label.ends_with(" ends"))
        .map(|h| h.label.as_str())
        .collect();
    assert_eq!(
        blocks,
        [
            "customer scope starts",
            "transaction starts",
            "transaction ends",
            "customer scope ends"
        ]
    );
    // A transaction starts here only when none is active yet.
    let tx = hints
        .iter()
        .find(|h| h.label == "transaction starts")
        .unwrap();
    assert!(
        tx.tooltip.contains("unless one is already active"),
        "{}",
        tx.tooltip
    );
}

/// `text` with the marker that makes the hint analysis of it wait (in test
/// builds), so that edits sent meanwhile are queued behind it, whatever the
/// speed of the machine.
fn held(text: &str) -> String {
    format!("/* OXABL-TEST-HOLD:lsp.inlay-hints */\n{text}")
}

/// Send `didChange` with the whole `text`, not on disk.
fn edit(session: &mut Session, path: &Path, version: i32, text: &str) {
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {
            "textDocument": {"uri": session::file_uri(path), "version": version},
            "contentChanges": [{"text": text}]
        }
    }));
}

fn ask(session: &mut Session, id: u64, path: &Path) {
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "textDocument/inlayHint",
        "params": {
            "textDocument": {"uri": session::file_uri(path)},
            "range": {"start": {"line": 0, "character": 0}, "end": {"line": 100, "character": 0}}
        }
    }));
}

/// The answers to the requests `ids`, the most `oxabl-inlay` threads the
/// daemon `pid` had at once meanwhile, and the inlay hint refresh requests
/// the server sent meanwhile.
fn collect_answers(
    session: &Session,
    pid: u32,
    ids: std::ops::Range<u64>,
) -> (std::collections::BTreeMap<u64, Value>, usize, usize) {
    let mut answers = std::collections::BTreeMap::new();
    let (mut most, mut refreshes) = (0, 0);
    let deadline = Deadline::after(wait::HANG_LIMIT);
    while answers.len() < ids.clone().count() {
        assert!(!deadline.passed(), "answers: {answers:?}");
        most = most.max(threads_named(pid, "oxabl-inlay"));
        if let Some(m) = session.try_next(Duration::from_millis(5)) {
            if m["method"] == json!("workspace/inlayHint/refresh") {
                refreshes += 1;
            } else if let Some(id) = m["id"].as_u64().filter(|id| ids.contains(id))
                && m.get("method").is_none()
            {
                answers.insert(id, m);
            }
        }
    }
    (answers, most, refreshes)
}

#[test]
fn edits_of_the_selected_root_run_one_analysis_and_one_refresh() {
    let toml = format!("[workspace.sources]\ninclude_paths = [\".\"]\n[workspace.lint]\n{STRICT}");
    let main = held(&format!("{{reads.i}}\n{}", big_file(20)));
    let root = workspace_with(
        &toml,
        &[
            ("reads.i", INCLUDE),
            ("main.p", &main),
            ("z.p", "MESSAGE 1.\n"),
        ],
    );
    let mut session = Session::start_with(root.path(), capabilities());
    let include = root.path().join("reads.i");
    let main_path = root.path().join("main.p");
    open(&mut session, root.path(), "reads.i");
    session.open(&main_path, &main);
    let answer = session.request(
        "oxabl/selectIncluderContext",
        json!({"textDocument": {"uri": session::file_uri(&include)},
               "root": oxabl_common::canonical_path(&main_path).unwrap()}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    let first = hints(&mut session, root.path(), "reads.i");
    assert!(!first.is_empty());
    let pid = session.daemon_pid().expect("the daemon registered itself");

    // Another file opens and changes: the root reads none of it, so the
    // answer comes from the cache, with no analysis. An analysis writes its
    // line and then holds for `HOLD_TIME` before the answer.
    let z = root.path().join("z.p");
    session.open(&z, "MESSAGE 1.\n");
    edit(&mut session, &z, 2, "MESSAGE 2.\n");
    let before = analyses(&session);
    let again = hints(&mut session, root.path(), "reads.i");
    assert_eq!(
        analyses(&session),
        before,
        "an edit of a file the root does not read ran the analysis again: {}",
        session.stderr()
    );
    assert_eq!(placed(&again, INCLUDE), placed(&first, INCLUDE));

    // A burst of edits of the root, each followed by the include's request.
    // The first request is in its analysis before the rest of the burst
    // comes, so it is never stale: when the server reads the second edit
    // before the worker takes the first job, that job is stale too.
    let count = 8u64;
    edit(
        &mut session,
        &main_path,
        2,
        &format!("{main}/* edit 0 */\n"),
    );
    ask(&mut session, 950, &include);
    wait_for_analyses(&session, before + 1);
    for k in 1..count {
        edit(
            &mut session,
            &main_path,
            2 + k as i32,
            &format!("{main}/* edit {k} */\n"),
        );
        ask(&mut session, 950 + k, &include);
    }
    let (answers, most, refreshes) = collect_answers(&session, pid, 950..950 + count);
    assert!(most <= 1, "{most} inlay hint threads at once");
    let stale = answers
        .values()
        .filter(|a| a["error"]["code"] == json!(-32801))
        .count();
    // The first is analysed while the rest queue; each but the last then
    // finds the root changed.
    assert_eq!(stale as u64, count - 2, "{answers:?}");
    assert!(answers[&950].get("result").is_some(), "{answers:?}");
    assert!(answers[&(950 + count - 1)].get("result").is_some());
    assert_eq!(analyses(&session), before + 2, "{}", session.stderr());
    // The client is asked again once the edits settle, not once per edit.
    let mut refreshes = refreshes;
    while let Some(m) = session.try_next(Duration::from_millis(600)) {
        if m["method"] == json!("workspace/inlayHint/refresh") {
            refreshes += 1;
        }
    }
    assert!(
        (1..count as usize / 2).contains(&refreshes),
        "{refreshes} refreshes"
    );
}

#[test]
fn an_unplaceable_finding_in_an_include_gives_no_hint() {
    let toml = format!("[workspace.sources]\ninclude_paths = [\".\"]\n[workspace.lint]\n{STRICT}");
    // The reference that raises the scope is in a nested include, so the
    // includer check cannot read its statement.
    let frag =
        "FOR EACH customer NO-LOCK:\n    DISPLAY customer.name.\nEND.\n{raise.i}\nMESSAGE 1.\n";
    let raise = "FIND FIRST customer WHERE customer.custnum = 1 NO-LOCK.\n";
    let root = workspace_with(&toml, &[("frag.i", frag), ("raise.i", raise)]);
    let found = findings(root.path(), "frag.i");
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "frag.i");
    let hints = hints(&mut session, root.path(), "frag.i");
    assert!(
        !hints.iter().any(|h| h.label.contains(" scope ")),
        "{hints:?}\n{found:?}"
    );
    // The rule reports the raise; the hint cannot be checked, so it goes.
    assert_eq!(coded(&found, &["TX005"]).len(), 1, "{found:?}");
    // A hint whose finding is in the include itself stays.
    let text = std::fs::read_to_string(root.path().join("frag.i")).unwrap();
    assert_eq!(
        placed(&hints, &text),
        ["1|FOR EACH customer|index custnum, WHOLE-INDEX"]
    );
}

#[test]
fn a_reference_after_a_qualified_name_in_an_include_gives_no_hint() {
    let toml = format!("[workspace.lint]\n{STRICT}");
    let qualified = "FOR EACH customer NO-LOCK WHERE customer.region = \"n\" {&extra}:\n    \
                     DISPLAY customer.name.\nEND.\n";
    let plain = qualified.replace(" {&extra}", "");
    let root = workspace_with(&toml, &[("w1.i", qualified), ("w0.i", &plain)]);
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "w1.i");
    let found = hints(&mut session, root.path(), "w1.i");
    assert!(found.is_empty(), "{found:?}");
    // The same read with no reference shows its hint: the empty answer
    // above comes from the reference, not from a fragment that shows none.
    open(&mut session, root.path(), "w0.i");
    let control = hints(&mut session, root.path(), "w0.i");
    let labels: Vec<_> = control.iter().map(|h| h.label.as_str()).collect();
    assert_eq!(labels, ["index region-name"]);
}

#[test]
fn an_edit_of_another_file_the_root_reads_refreshes_the_include() {
    let toml = format!("[workspace.sources]\ninclude_paths = [\".\"]\n[workspace.lint]\n{STRICT}");
    let reads = "FIND FIRST customer WHERE customer.custnum = 1.\n";
    let root = workspace_with(
        &toml,
        &[
            ("defs.i", "/* definitions */\n"),
            ("reads.i", reads),
            ("main.p", "{defs.i}\n{reads.i}\n"),
            ("z.p", "MESSAGE 1.\n"),
        ],
    );
    let mut session = Session::start_with(root.path(), capabilities());
    for name in ["defs.i", "reads.i", "main.p"] {
        open(&mut session, root.path(), name);
    }
    let include = root.path().join("reads.i");
    let main = oxabl_common::canonical_path(root.path().join("main.p")).unwrap();
    let answer = session.request(
        "oxabl/selectIncluderContext",
        json!({"textDocument": {"uri": session::file_uri(&include)}, "root": main}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    let before = hints(&mut session, root.path(), "reads.i");
    assert_eq!(
        placed(&before, reads),
        [
            "1|FIND FIRST customer|SHARE-LOCK",
            "1|FIND FIRST customer|index custnum"
        ]
    );
    // Wait out the refresh of the selection itself.
    while session.try_next(Duration::from_millis(600)).is_some() {}

    // A file the root does not read changes: no refresh.
    let z = root.path().join("z.p");
    session.open(&z, "MESSAGE 1.\n");
    edit(&mut session, &z, 2, "MESSAGE 2.\n");
    let refreshes = |session: &Session| {
        let mut count = 0;
        while let Some(m) = session.try_next(Duration::from_millis(800)) {
            if m["method"] == json!("workspace/inlayHint/refresh") {
                count += 1;
            }
        }
        count
    };
    assert_eq!(refreshes(&session), 0);

    // A sibling include that the root reads now makes `customer` a
    // temp-table: the client is asked again, and the answer changes.
    let defs = root.path().join("defs.i");
    edit(
        &mut session,
        &defs,
        2,
        "DEFINE TEMP-TABLE customer NO-UNDO\n    FIELD custnum AS INTEGER\n    INDEX k custnum.\n",
    );
    assert_eq!(refreshes(&session), 1);
    let after = hints(&mut session, root.path(), "reads.i");
    assert_eq!(placed(&after, reads), ["1|FIND FIRST customer|index k"]);
}

#[test]
fn a_whole_index_search_names_whole_index_scan_only_when_that_rule_reports_it() {
    let toml = format!("[workspace.lint]\n{STRICT}");
    let src = "\
FOR EACH customer NO-LOCK WHERE customer.name <> \"x\":
END.
FOR EACH customer NO-LOCK:
END.
DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.
FOR EACH tt WHERE tt.k = 1:
END.
DEFINE TEMP-TABLE tl NO-UNDO FIELD f AS LOGICAL FIELD k AS INTEGER INDEX ik IS PRIMARY k INDEX jf f.
FOR EACH tl WHERE NOT tl.f:
END.
";
    let root = workspace_with(&toml, &[("scan.p", src)]);
    let found = findings(root.path(), "scan.p");
    let mut session = Session::start_with(root.path(), capabilities());
    open(&mut session, root.path(), "scan.p");
    let hints = hints(&mut session, root.path(), "scan.p");
    let whole: Vec<_> = hints
        .iter()
        .filter(|h| h.label.ends_with("WHOLE-INDEX"))
        .collect();
    assert_eq!(whole.len(), 4, "{hints:?}");
    let line = |n: usize| whole.iter().find(|h| h.line == n).unwrap();
    // The search with a condition: DB002 reports it, and the tooltip says so.
    assert!(line(1).tooltip.contains("whole-index-scan (DB002)"));
    let at = |n: usize| {
        coded(&found, &["DB002"])
            .iter()
            .any(|(s, _)| *s == line(n).at - "customer".len())
    };
    assert!(at(1), "{found:?}");
    // A negation that an index of the field would bracket: DB017 reports it,
    // and the hint names that rule, not DB002.
    assert!(line(9).tooltip.contains("not-on-indexed-logical (DB017)"));
    assert!(!line(9).tooltip.contains("DB002"), "{}", line(9).tooltip);
    assert!(
        !coded(&found, &["DB017"]).is_empty(),
        "DB017 reports the search: {found:?}"
    );
    // No condition, or a temp-table: no rule reports it.
    for n in [3, 6] {
        assert!(
            line(n).tooltip.contains("No lint rule reports"),
            "{}",
            line(n).tooltip
        );
        assert!(!at(n), "{found:?}");
    }
}

/// With two databases that both have `acct`, a hint says which one it is
/// about.
#[test]
fn a_scope_hint_names_the_database_of_its_buffer() {
    const TABLE: &str = "ADD TABLE \"acct\"\n  AREA \"Data\"\n\n\
        ADD FIELD \"kb\" OF \"acct\" AS integer\n\n";
    const CODE: &str = "FOR EACH dba.acct NO-LOCK:\nEND.\nDISPLAY dba.acct.kb.\n\
        FOR EACH dbb.acct NO-LOCK:\nEND.\nDISPLAY dbb.acct.kb.\n";
    let root = tempfile::tempdir().unwrap();
    let config = format!(
        "[workspace]\nname = \"hints\"\n\
         [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n\
         [workspace.lint]\n{STRICT}\n"
    );
    for (name, text) in [
        ("oxabl.toml", config.as_str()),
        ("dba.df", TABLE),
        ("dbb.df", TABLE),
        ("two.p", CODE),
    ] {
        std::fs::write(root.path().join(name), text).unwrap();
    }
    let params = json!({"capabilities": capabilities()});
    let (mut session, _) =
        Session::launch_with(root.path(), params, Launch::default(), |_| {}).await_initialize();
    open(&mut session, root.path(), "two.p");

    let mut labels: Vec<String> = hints(&mut session, root.path(), "two.p")
        .into_iter()
        .map(|hint| hint.label)
        .filter(|label| label.contains("scope"))
        .collect();
    labels.sort();
    assert_eq!(
        labels,
        [
            "dba.acct scope ends",
            "dba.acct scope starts",
            "dbb.acct scope ends",
            "dbb.acct scope starts",
        ]
    );
}
