//! `oxabl/transactionBlocks` through the real `oxabl lsp`: the transaction
//! blocks and buffer scopes of a file, over synthetic files. The kinds must
//! be the ones the transaction rules give, so the tests compare them with the
//! findings of `oxabl check --json`, a separate run.

use crate::encrypted_source_lsp::encrypted_bytes;
use crate::session;

use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::Duration;

use serde_json::{Value, json};
use session::Session;

const OXABL_BIN: &str = env!("CARGO_BIN_EXE_oxabl");
const METHOD: &str = "oxabl/transactionBlocks";

fn workspace(lint: &str, files: &[(&str, &str)]) -> tempfile::TempDir {
    let root = tempfile::tempdir().unwrap();
    let schema = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/inlay_hints/schema.df");
    std::fs::copy(schema, root.path().join("schema.df")).unwrap();
    std::fs::write(
        root.path().join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"tx\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n\
             [workspace.lint]\n{lint}\n"
        ),
    )
    .unwrap();
    for (name, text) in files {
        std::fs::write(root.path().join(name), text).unwrap();
    }
    root
}

fn open(session: &mut Session, root: &Path, name: &str) {
    let path = root.join(name);
    session.open(&path, &std::fs::read_to_string(&path).unwrap());
}

/// The answer for the open file `path`. An answer an edit overtook is asked
/// again.
fn ask(session: &mut Session, path: &Path) -> Value {
    for _ in 0..50 {
        let answer = session.request(
            METHOD,
            json!({"textDocument": {"uri": session::file_uri(path)}}),
        );
        if answer["error"]["code"] == json!(-32801) {
            std::thread::sleep(Duration::from_millis(20));
            continue;
        }
        return answer;
    }
    panic!("every answer for {} was overtaken", path.display());
}

fn result(session: &mut Session, root: &Path, name: &str) -> Value {
    let answer = ask(session, &root.join(name));
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

/// One entry as text: its kind, its header, the lines it covers and the
/// entry around it. Lines are one-based.
fn summary(answer: &Value) -> Vec<String> {
    answer["blocks"]
        .as_array()
        .unwrap_or_else(|| panic!("no blocks: {answer}"))
        .iter()
        .map(|b| {
            let line = |place: &str| b["range"][place]["line"].as_u64().unwrap() + 1;
            let parent = b["parent"]
                .as_u64()
                .map_or("-".to_string(), |p| p.to_string());
            let mut text = format!(
                "{} `{}` {}-{} in {parent}",
                b["kind"].as_str().unwrap(),
                b["label"].as_str().unwrap(),
                line("start"),
                line("end"),
            );
            if let Some(buffer) = b["buffer"].as_str() {
                text.push_str(&format!(" buffer {buffer}"));
            }
            text
        })
        .collect()
}

fn entry<'a>(answer: &'a Value, kind: &str, label: &str) -> &'a Value {
    answer["blocks"]
        .as_array()
        .unwrap()
        .iter()
        .find(|b| b["kind"] == json!(kind) && b["label"] == json!(label))
        .unwrap_or_else(|| panic!("no {kind} `{label}`: {answer:#}"))
}

fn kinds(answer: &Value) -> Vec<&str> {
    answer["blocks"]
        .as_array()
        .unwrap()
        .iter()
        .map(|b| b["kind"].as_str().unwrap())
        .collect()
}

const BLOCKS: &str = "\
/* A synthetic program: each kind of entry. */
DEFINE TEMP-TABLE ttnote NO-UNDO FIELD k AS INTEGER.
DEFINE BUFFER bcust FOR customer.
DEFINE BUFFER binv FOR invoice.
DO TRANSACTION:
    FIND FIRST customer EXCLUSIVE-LOCK.
    FOR EACH invoice EXCLUSIVE-LOCK:
        invoice.amount = 0.
    END.
END.

PROCEDURE post:
    /* € */ FOR EACH bcust NO-LOCK:
        CREATE binv.
    END.
END PROCEDURE.

PROCEDURE note:
    CREATE ttnote.
END PROCEDURE.
";

#[test]
fn each_block_and_buffer_scope_is_listed_with_its_nesting() {
    // No lint rule is on: the view needs none.
    let root = workspace("", &[("blocks.p", BLOCKS)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "blocks.p");
    let answer = result(&mut session, root.path(), "blocks.p");
    assert_eq!(
        summary(&answer),
        [
            // A buffer of the main block that an internal procedure reads
            // is scoped to the main block.
            "bufferScope `main block` 2-20 in - buffer binv",
            "bufferScope `main block` 2-20 in - buffer customer",
            "tempTableBufferScope `main block` 2-20 in - buffer ttnote",
            "explicit `DO TRANSACTION` 5-10 in -",
            "subtransaction `FOR EACH invoice EXCLUSIVE-LOCK` 7-9 in 3",
            "bufferScope `FOR EACH invoice EXCLUSIVE-LOCK` 7-9 in 4 buffer invoice",
            "implicit `FOR EACH bcust NO-LOCK` 13-15 in -",
            "bufferScope `FOR EACH bcust NO-LOCK` 13-15 in 6 buffer bcust",
        ],
        "{answer:#}"
    );
    assert_eq!(answer["unknownScopes"], json!([]));
    assert_eq!(answer["incomplete"], Value::Null);

    // The main block spans the internal procedures, which are not part of it.
    let main = entry(&answer, "bufferScope", "main block");
    let excluded: Vec<&Value> = main["excludedRanges"]
        .as_array()
        .unwrap()
        .iter()
        .map(|r| &r["start"]["line"])
        .collect();
    assert_eq!(excluded, [&json!(11), &json!(17)], "{main:#}");

    let outer = entry(&answer, "explicit", "DO TRANSACTION");
    assert_eq!(outer["inTransaction"], json!(true));
    assert_eq!(outer["causeRange"], Value::Null);
    assert_eq!(
        outer["locks"],
        json!([
            {"table": "customer", "lock": "exclusive-lock"},
            {"table": "invoice", "lock": "exclusive-lock"}
        ])
    );

    // The ranges count UTF-16 units: `€` is one, and three bytes.
    let post = entry(&answer, "implicit", "FOR EACH bcust NO-LOCK");
    assert_eq!(post["range"]["start"], json!({"line": 12, "character": 12}));
    assert_eq!(
        post["headRange"],
        json!({"start": {"line": 12, "character": 12},
               "end": {"line": 12, "character": 34}})
    );
    assert_eq!(
        post["causeRange"]["start"],
        json!({"line": 13, "character": 15})
    );
    assert_eq!(
        post["reason"],
        json!(
            "This is a transaction block (TX001) because it creates a record of `invoice`. \
             A transaction starts here unless one is already active."
        )
    );
    // A `NO-LOCK` read locks nothing; the `CREATE` does.
    assert_eq!(
        post["locks"],
        json!([{"table": "invoice", "lock": "exclusive-lock"}])
    );
}

const WIDE: &str = "\
CREATE invoice.
FOR EACH customer EXCLUSIVE-LOCK:
    customer.name = \"x\".
END.
";

const NESTED: &str = "\
DEFINE VARIABLE n AS INTEGER NO-UNDO.
REPEAT n = 1 TO 2:
    FOR EACH customer EXCLUSIVE-LOCK:
        customer.name = \"x\".
    END.
    FIND FIRST invoice EXCLUSIVE-LOCK.
END.
DO ON ERROR UNDO, LEAVE:
    CREATE invoice.
END.
PROCEDURE one:
    CREATE invoice.
END PROCEDURE.
";

/// The spans, as `(start line, end line)`, of the entries of `kinds`.
fn lines_of(answer: &Value, kinds: &[&str]) -> Vec<(u64, u64)> {
    answer["blocks"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|b| kinds.contains(&b["kind"].as_str().unwrap()))
        .map(|b| {
            (
                b["range"]["start"]["line"].as_u64().unwrap() + 1,
                b["range"]["end"]["line"].as_u64().unwrap() + 1,
            )
        })
        .collect()
}

/// The one-based line of each TX001 and TX002 finding of `oxabl check`.
fn reported_lines(root: &Path, name: &str, codes: &[&str]) -> Vec<u64> {
    let output = Command::new(OXABL_BIN)
        .args(["check", "--json", name])
        .current_dir(root)
        .output()
        .unwrap();
    let report: Value = serde_json::from_slice(&output.stdout)
        .unwrap_or_else(|e| panic!("check --json: {e}: {output:?}"));
    let text = std::fs::read_to_string(root.join(name)).unwrap();
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| codes.contains(&d["code"].as_str().unwrap()))
        .map(|d| {
            let at = d["span"]["start"].as_u64().unwrap() as usize;
            text[..at].matches('\n').count() as u64 + 1
        })
        .collect()
}

#[test]
fn implicit_and_procedure_wide_are_what_tx001_and_tx002_report() {
    let root = workspace(
        "enable = [\"strict.transactions\"]",
        &[("wide.p", WIDE), ("nested.p", NESTED), ("blocks.p", BLOCKS)],
    );
    let mut session = Session::start(root.path());
    for (name, expected) in [("wide.p", 1), ("nested.p", 3), ("blocks.p", 1)] {
        open(&mut session, root.path(), name);
        let answer = result(&mut session, root.path(), name);
        let blocks = lines_of(&answer, &["implicit", "procedureWide"]);
        let findings = reported_lines(root.path(), name, &["TX001", "TX002"]);
        assert_eq!(findings.len(), expected, "{name}: {findings:?}");
        assert_eq!(blocks.len(), expected, "{name}: {answer:#}");
        for line in findings {
            assert!(
                blocks.iter().any(|(a, b)| (*a..=*b).contains(&line)),
                "{name}: no block holds the finding on line {line}: {blocks:?}"
            );
        }
    }
    let wide = result(&mut session, root.path(), "wide.p");
    assert_eq!(
        entry(&wide, "procedureWide", "main block")["parent"],
        Value::Null
    );
    entry(&wide, "subtransaction", "FOR EACH customer EXCLUSIVE-LOCK");
    let nested = result(&mut session, root.path(), "nested.p");
    entry(&nested, "implicit", "REPEAT n = 1 TO 2");
    entry(
        &nested,
        "subtransaction",
        "FOR EACH customer EXCLUSIVE-LOCK",
    );
    entry(&nested, "implicit", "DO ON ERROR UNDO, LEAVE");
    entry(&nested, "implicit", "procedure one");
}

#[test]
fn a_kind_the_rules_do_not_give_is_unknown() {
    let function = "\
FUNCTION grab RETURNS LOGICAL ():
    FIND FIRST customer EXCLUSIVE-LOCK.
    RETURN TRUE.
END FUNCTION.
";
    let partial = "\
{nowhere.i}
FOR EACH customer:
    DELETE customer.
END.
DO TRANSACTION:
    CREATE invoice.
END.
";
    let stray = "\
FOR EACH nothing:
    DELETE nothing.
END.
";
    // The function's own block may already hold a transaction, so what the
    // `FOR` block inside it starts is not known.
    let within = "\
FUNCTION purge RETURNS LOGICAL ():
    CREATE invoice.
    FOR EACH customer EXCLUSIVE-LOCK:
        DELETE customer.
    END.
    RETURN TRUE.
END FUNCTION.
";
    let root = workspace(
        "",
        &[
            ("within.p", within),
            ("function.p", function),
            ("partial.p", partial),
            ("stray.p", stray),
        ],
    );
    let mut session = Session::start(root.path());
    for name in ["within.p", "function.p", "partial.p", "stray.p"] {
        open(&mut session, root.path(), name);
    }

    let answer = result(&mut session, root.path(), "within.p");
    let inner = entry(&answer, "unknown", "FOR EACH customer EXCLUSIVE-LOCK");
    assert!(
        inner["reason"]
            .as_str()
            .unwrap()
            .contains("enclosing block"),
        "{inner:#}"
    );

    let answer = result(&mut session, root.path(), "function.p");
    let grab = entry(&answer, "unknown", "function grab");
    assert!(
        grab["reason"].as_str().unwrap().contains("do not judge"),
        "{grab:#}"
    );
    assert_eq!(grab["inTransaction"], json!(false));

    // An include did not arrive: only the written `TRANSACTION` is known, and
    // no buffer scope is named.
    let answer = result(&mut session, root.path(), "partial.p");
    assert_eq!(
        entry(&answer, "unknown", "FOR EACH customer")["reason"],
        json!("Not known: an include did not arrive.")
    );
    entry(&answer, "explicit", "DO TRANSACTION");
    assert!(
        !kinds(&answer)
            .iter()
            .any(|k| k.ends_with("Scope") || *k == "implicit"),
        "{answer:#}"
    );
    assert_eq!(answer["incomplete"], json!("an include did not arrive"));
    assert!(!answer["unknownScopes"].as_array().unwrap().is_empty());

    let answer = result(&mut session, root.path(), "stray.p");
    let stray = entry(&answer, "unknown", "FOR EACH nothing");
    assert!(
        stray["reason"].as_str().unwrap().contains("schema"),
        "{stray:#}"
    );
    assert_eq!(kinds(&answer), ["unknown"], "{answer:#}");
    assert_eq!(answer["unknownScopes"][0]["buffer"], json!("nothing"));
}

#[test]
fn an_include_read_alone_says_that_the_includer_decides() {
    let root = workspace(
        "[workspace.sources]\ninclude_paths = [\".\"]",
        &[
            ("body.i", "FOR EACH customer:\n    DELETE customer.\nEND.\n"),
            ("main.p", "DO TRANSACTION:\n    {body.i}\nEND.\n"),
        ],
    );
    let mut session = Session::start(root.path());
    let include = root.path().join("body.i");
    open(&mut session, root.path(), "body.i");
    let alone = result(&mut session, root.path(), "body.i");
    assert_eq!(
        alone["incomplete"],
        json!("an include file runs inside the blocks of the file that includes it")
    );
    entry(&alone, "implicit", "FOR EACH customer");

    let selected = session.request(
        "oxabl/selectIncluderContext",
        json!({"textDocument": {"uri": session::file_uri(&include)},
               "root": root.path().join("main.p")}),
    );
    assert!(selected.get("error").is_none(), "{selected}");
    let inside = result(&mut session, root.path(), "body.i");
    entry(&inside, "subtransaction", "FOR EACH customer");
    assert_eq!(
        inside["incomplete"],
        json!("the blocks of `main.p` around this include are not shown")
    );
}

#[test]
fn an_edit_changes_the_answer() {
    let root = workspace("", &[("a.p", "DO:\nEND.\n")]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "a.p");
    assert_eq!(
        result(&mut session, root.path(), "a.p")["blocks"],
        json!([])
    );
    let path = root.path().join("a.p");
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {"textDocument": {"uri": session::file_uri(&path), "version": 2},
                   "contentChanges": [{"text": "DO TRANSACTION:\nEND.\n"}]}
    }));
    let answer = result(&mut session, root.path(), "a.p");
    assert_eq!(summary(&answer), ["explicit `DO TRANSACTION` 1-2 in -"]);
}

#[test]
fn a_file_with_no_view_gives_an_error_that_says_why() {
    let root = workspace("", &[("a.p", "DO TRANSACTION:\nEND.\n"), ("b.p", "")]);
    std::fs::write(
        root.path().join("oxabl.toml"),
        "[workspace]\nname = \"tx\"\n[workspace.features]\ndiagnostics = false\n",
    )
    .unwrap();
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "a.p");
    let off = ask(&mut session, &root.path().join("a.p"));
    let message = off["error"]["message"].as_str().unwrap_or_default();
    assert!(message.contains("diagnostics"), "{off}");
    let closed: PathBuf = root.path().join("b.p");
    let closed = ask(&mut session, &closed);
    let message = closed["error"]["message"].as_str().unwrap_or_default();
    assert!(message.contains("not open"), "{closed}");
}

#[test]
fn the_hints_and_the_blocks_of_a_text_are_analysed_once() {
    // The marker makes a test build log each analysis of the database facts.
    let text = "/* OXABL-TEST-HOLD:lsp.inlay-hints@1 */\nDO TRANSACTION:\nEND.\n";
    let root = workspace("", &[("a.p", text)]);
    let mut session = Session::start_with(root.path(), json!({"textDocument": {"inlayHint": {}}}));
    open(&mut session, root.path(), "a.p");
    let path = root.path().join("a.p");
    for _ in 0..2 {
        let hints = session.request(
            "textDocument/inlayHint",
            json!({"textDocument": {"uri": session::file_uri(&path)},
                   "range": {"start": {"line": 0, "character": 0},
                             "end": {"line": 9, "character": 0}}}),
        );
        assert!(hints.get("error").is_none(), "{hints}");
        assert_eq!(
            summary(&result(&mut session, root.path(), "a.p")),
            ["explicit `DO TRANSACTION` 2-3 in -"]
        );
    }
    let analyses = session
        .stderr()
        .matches("OXABL-TEST-HOLD started: lsp.inlay-hints")
        .count();
    assert_eq!(analyses, 1, "{}", session.stderr());
}

#[test]
fn a_unit_that_reaches_encrypted_source_claims_nothing() {
    let main = "{enc.i}\nDO TRANSACTION:\n    FOR EACH customer EXCLUSIVE-LOCK:\n        \
                customer.name = \"x\".\n    END.\nEND.\n";
    let sources = "[workspace.sources]\ninclude_paths = [\".\"]";
    let root = workspace(sources, &[("main.p", main)]);
    std::fs::write(root.path().join("enc.i"), encrypted_bytes()).unwrap();
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "main.p");
    let answer = result(&mut session, root.path(), "main.p");
    // The diagnostics say only that the unit reaches encrypted source, so the
    // view names no block of it.
    assert_eq!(answer["blocks"], json!([]), "{answer:#}");
    assert_eq!(answer["unknownScopes"], json!([]));
    assert_eq!(
        answer["incomplete"],
        json!("the file reaches encrypted source, which is not read")
    );
}

#[track_caller]
fn assert_unknown(answer: &Value, label: &str, why: &str) {
    let reason = entry(answer, "unknown", label)["reason"].as_str().unwrap();
    assert!(reason.contains(why), "{reason}");
}

#[test]
fn each_other_unknown_is_said_with_its_reason() {
    let recovered = "\
FOR EACH customer EXCLUSIVE-LOCK:
    DELETE customer.
END.
DO :
";
    let trigger = "\
TRIGGER PROCEDURE FOR WRITE OF customer.
CREATE invoice.
";
    let dynamic = "\
DEFINE VARIABLE h AS HANDLE NO-UNDO.
FOR EACH customer NO-LOCK:
    BUFFER customer:HANDLE:BUFFER-CREATE().
END.
";
    let class = "\
CLASS widget:
    METHOD PUBLIC VOID purge():
        FOR EACH customer EXCLUSIVE-LOCK:
            DELETE customer.
        END.
        FIND FIRST invoice NO-LOCK.
    END METHOD.
END CLASS.
";
    let root = workspace(
        "",
        &[
            ("recovered.p", recovered),
            ("trigger.p", trigger),
            ("dynamic.p", dynamic),
            ("widget.cls", class),
        ],
    );
    let mut session = Session::start(root.path());
    for name in ["recovered.p", "trigger.p", "dynamic.p", "widget.cls"] {
        open(&mut session, root.path(), name);
    }

    let answer = result(&mut session, root.path(), "recovered.p");
    assert_unknown(&answer, "FOR EACH customer EXCLUSIVE-LOCK", "syntax error");
    assert_eq!(answer["incomplete"], json!("the file has a syntax error"));

    let answer = result(&mut session, root.path(), "trigger.p");
    assert_eq!(kinds(&answer)[0], "unknown", "{answer:#}");
    assert!(!kinds(&answer).contains(&"implicit"), "{answer:#}");
    assert!(!kinds(&answer).contains(&"procedureWide"), "{answer:#}");

    let answer = result(&mut session, root.path(), "dynamic.p");
    assert!(
        kinds(&answer)
            .iter()
            .all(|k| *k == "unknown" || k.ends_with("Scope")),
        "{answer:#}"
    );
    assert!(kinds(&answer).contains(&"unknown"), "{answer:#}");

    let answer = result(&mut session, root.path(), "widget.cls");
    assert!(!kinds(&answer).contains(&"procedureWide"), "{answer:#}");
    let invoice = answer["unknownScopes"]
        .as_array()
        .unwrap()
        .iter()
        .find(|s| s["buffer"] == json!("invoice"))
        .unwrap_or_else(|| panic!("{answer:#}"));
    assert!(
        invoice["reason"].as_str().unwrap().contains("class"),
        "{invoice:#}"
    );

    // With no schema loaded, no update names a database table.
    let bare = tempfile::tempdir().unwrap();
    std::fs::write(
        bare.path().join("oxabl.toml"),
        "[workspace]\nname = \"bare\"\n",
    )
    .unwrap();
    std::fs::write(
        bare.path().join("bare.p"),
        "FOR EACH customer:\n    DELETE customer.\nEND.\n",
    )
    .unwrap();
    let mut session = Session::start(bare.path());
    open(&mut session, bare.path(), "bare.p");
    let answer = result(&mut session, bare.path(), "bare.p");
    assert_unknown(&answer, "FOR EACH customer", "no schema is loaded");
}

#[test]
fn the_locks_of_a_block_are_the_ones_lk001_reports() {
    let locks = "\
DO TRANSACTION:
    FIND FIRST customer.
    FIND FIRST invoice NO-LOCK.
END.
FIND FIRST invoice.
";
    let root = workspace("enable = [\"strict.locks\"]", &[("locks.p", locks)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "locks.p");
    let answer = result(&mut session, root.path(), "locks.p");
    // The rule reports the two reads with no lock phrase, and only the first
    // is in a transaction block.
    assert_eq!(reported_lines(root.path(), "locks.p", &["LK001"]), [2, 5]);
    assert_eq!(
        entry(&answer, "explicit", "DO TRANSACTION")["locks"],
        json!([{"table": "customer", "lock": "share-lock"}])
    );
}

#[test]
fn a_table_an_unread_base_class_may_define_is_unknown() {
    let class = "\
CLASS unread INHERITS Nobody:
    METHOD PUBLIC VOID purge():
        FOR EACH customer EXCLUSIVE-LOCK:
            DELETE customer.
        END.
    END METHOD.
END CLASS.
";
    // With no source paths the rules do not look for the base class.
    let sources = "[workspace.sources]\ninclude_paths = [\".\"]";
    let root = workspace(sources, &[("unread.cls", class)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "unread.cls");
    let answer = result(&mut session, root.path(), "unread.cls");
    assert_unknown(&answer, "FOR EACH customer EXCLUSIVE-LOCK", "base class");
    assert!(
        !kinds(&answer)
            .iter()
            .any(|k| *k == "implicit" || k.ends_with("Scope")),
        "{answer:#}"
    );
}

const INCLUDES: &str = "[workspace.sources]\ninclude_paths = [\".\"]";

#[test]
fn a_file_that_starts_or_ends_with_an_include_keeps_its_procedure_wide_transaction() {
    let root = workspace(
        INCLUDES,
        &[
            ("defs.i", "DEFINE VARIABLE cDef AS CHARACTER NO-UNDO.\n"),
            ("first.p", "{defs.i}\nCREATE customer.\n"),
            ("last.p", "CREATE customer.\n{defs.i}\n"),
        ],
    );
    let mut session = Session::start(root.path());
    for name in ["first.p", "last.p"] {
        open(&mut session, root.path(), name);
        let answer = result(&mut session, root.path(), name);
        let main = entry(&answer, "procedureWide", "main block");
        assert_eq!(
            main["range"]["start"]["line"],
            json!(0),
            "{name}: {answer:#}"
        );
        assert_eq!(main["range"]["end"]["line"], json!(1), "{name}: {answer:#}");
    }
}

#[test]
fn the_main_block_has_its_header_outside_the_routines() {
    let program = "PROCEDURE helper:\n    DISPLAY 1.\nEND PROCEDURE.\nCREATE customer.\n";
    let root = workspace("", &[("after.p", program)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "after.p");
    let answer = result(&mut session, root.path(), "after.p");
    let main = entry(&answer, "procedureWide", "main block");
    assert_eq!(main["headRange"]["start"]["line"], json!(3), "{answer:#}");
}

#[test]
fn a_routine_whose_header_an_include_writes_is_not_part_of_the_main_block() {
    let root = workspace(
        INCLUDES,
        &[
            ("open.i", "PROCEDURE {1}:\n"),
            (
                "split.p",
                "CREATE customer.\n{open.i helper}\n    DISPLAY 1.\nEND PROCEDURE.\n",
            ),
        ],
    );
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "split.p");
    let answer = result(&mut session, root.path(), "split.p");
    let main = entry(&answer, "procedureWide", "main block");
    let excluded = &main["excludedRanges"][0];
    assert_eq!(excluded["start"]["line"], json!(1), "{answer:#}");
    assert_eq!(excluded["end"]["line"], json!(3), "{answer:#}");
}

#[test]
fn a_header_that_a_preprocessor_name_ends_keeps_its_block() {
    let program = "&SCOPED-DEFINE TX TRANSACTION\nDO {&TX}:\n    CREATE customer.\nEND.\n";
    let root = workspace("", &[("named.p", program)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "named.p");
    let answer = result(&mut session, root.path(), "named.p");
    let block = entry(&answer, "explicit", "DO TRANSACTION");
    assert_eq!(block["range"]["start"]["line"], json!(1), "{answer:#}");
    assert_eq!(block["range"]["end"]["line"], json!(3), "{answer:#}");
    assert_eq!(answer["incomplete"], json!(null), "{answer:#}");
}

#[test]
fn a_block_that_does_not_start_and_end_in_the_file_is_not_denied() {
    let root = workspace(
        INCLUDES,
        &[
            ("head.i", "DO TRANSACTION:\n"),
            ("tail.i", "END.\n"),
            ("whole.i", "DO TRANSACTION:\n    CREATE customer.\nEND.\n"),
            ("head.p", "{head.i}\n    CREATE customer.\nEND.\n"),
            (
                "tail.p",
                "DO TRANSACTION:\n    CREATE customer.\n{tail.i}\n",
            ),
            ("whole.p", "DISPLAY 1.\n{whole.i}\n"),
            (
                "opened.p",
                "&SCOPED-DEFINE OPEN DO TRANSACTION:\n{&OPEN}\n    CREATE customer.\nEND.\n",
            ),
            (
                "closed.p",
                "&SCOPED-DEFINE DONE END.\nDO TRANSACTION:\n    CREATE customer.\n{&DONE}\n",
            ),
            (
                "library.i",
                "PROCEDURE wipe:\n    FOR EACH customer:\n        DELETE customer.\n    END.\n\
                 END PROCEDURE.\n",
            ),
            ("uses.p", "DISPLAY 1.\n{library.i}\n"),
        ],
    );
    let mut session = Session::start(root.path());
    for name in ["head.p", "tail.p", "whole.p", "opened.p", "closed.p"] {
        open(&mut session, root.path(), name);
        let answer = result(&mut session, root.path(), name);
        let why = answer["incomplete"].as_str().unwrap_or_default();
        assert!(why.contains("include"), "{name}: {answer:#}");
    }
    // A routine that an include holds covers no line of the file.
    open(&mut session, root.path(), "uses.p");
    let answer = result(&mut session, root.path(), "uses.p");
    assert_eq!(answer["incomplete"], json!(null), "{answer:#}");
}

#[test]
fn a_can_find_holds_no_lock() {
    let program = "DO TRANSACTION:\n    IF CAN-FIND(FIRST invoice) THEN CREATE customer.\nEND.\n";
    let root = workspace("", &[("check.p", program)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "check.p");
    let answer = result(&mut session, root.path(), "check.p");
    assert_eq!(
        entry(&answer, "explicit", "DO TRANSACTION")["locks"],
        json!([{"table": "customer", "lock": "exclusive-lock"}]),
        "{answer:#}"
    );
}

#[test]
fn a_write_to_a_table_an_unread_base_class_may_define_holds_no_known_lock() {
    let class = "\
CLASS unread INHERITS Nobody:
    METHOD PUBLIC VOID add():
        DO TRANSACTION:
            CREATE customer.
        END.
    END METHOD.
END CLASS.
";
    let root = workspace(INCLUDES, &[("unread.cls", class)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "unread.cls");
    let answer = result(&mut session, root.path(), "unread.cls");
    assert_eq!(
        entry(&answer, "explicit", "DO TRANSACTION")["locks"],
        json!([]),
        "{answer:#}"
    );
}

/// The file name and the start of `causeFile`.
fn cause_file(block: &Value) -> (String, Value) {
    assert_eq!(block["causeRange"], Value::Null, "{block:#}");
    let uri = block["causeFile"]["uri"]
        .as_str()
        .unwrap_or_else(|| panic!("no causeFile: {block:#}"));
    let name = uri.rsplit('/').next().unwrap().to_string();
    (name, block["causeFile"]["range"]["start"].clone())
}

#[test]
fn a_cause_that_an_include_writes_is_placed_in_the_include() {
    let root = workspace(
        INCLUDES,
        &[
            // `€` is one UTF-16 unit and three bytes.
            ("upd.i", "/* writes */\n/* € */ customer.name = \"x\".\n"),
            (
                "loop.p",
                "FOR EACH customer EXCLUSIVE-LOCK:\n    DISPLAY customer.name.\nEND.\n\
                 FOR EACH customer:\n    {upd.i}\nEND.\n",
            ),
        ],
    );
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "loop.p");
    let answer = result(&mut session, root.path(), "loop.p");
    let written = entry(&answer, "implicit", "FOR EACH customer");
    assert_eq!(
        cause_file(written),
        ("upd.i".to_string(), json!({"line": 1, "character": 8})),
        "{answer:#}"
    );
    // The include path "." must not stay in the URI.
    let uri = written["causeFile"]["uri"].as_str().unwrap();
    assert!(!uri.contains("/./"), "{uri}");
    // A cause that the file itself writes has no other file.
    let read = entry(&answer, "implicit", "FOR EACH customer EXCLUSIVE-LOCK");
    assert_eq!(read["causeFile"], Value::Null, "{read:#}");
    assert_eq!(read["causeRange"]["start"]["line"], json!(0), "{read:#}");
}

#[test]
fn a_cause_of_a_selected_include_context_names_the_file_that_wrote_it() {
    let root = workspace(
        INCLUDES,
        &[
            ("upd.i", "DELETE customer.\n"),
            ("body.i", "FOR EACH customer:\n    {upd.i}\nEND.\n"),
            ("main.p", "{body.i}\n"),
        ],
    );
    let mut session = Session::start(root.path());
    let include = root.path().join("body.i");
    open(&mut session, root.path(), "body.i");
    let selected = session.request(
        "oxabl/selectIncluderContext",
        json!({"textDocument": {"uri": session::file_uri(&include)},
               "root": root.path().join("main.p")}),
    );
    assert!(selected.get("error").is_none(), "{selected}");
    let answer = result(&mut session, root.path(), "body.i");
    let block = entry(&answer, "implicit", "FOR EACH customer");
    assert_eq!(
        cause_file(block),
        ("upd.i".to_string(), json!({"line": 0, "character": 7})),
        "{answer:#}"
    );
}

#[test]
fn a_cause_that_a_preprocessor_name_writes_has_no_place() {
    let program = "&SCOPED-DEFINE KILL DELETE customer.\nFOR EACH customer:\n    {&KILL}\nEND.\n";
    let root = workspace("", &[("named.p", program)]);
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "named.p");
    let answer = result(&mut session, root.path(), "named.p");
    let block = entry(&answer, "implicit", "FOR EACH customer");
    assert_eq!(block["causeRange"], Value::Null, "{answer:#}");
    // The field is there and null: an absent one is an older server.
    let fields = block.as_object().unwrap();
    assert_eq!(fields.get("causeFile"), Some(&Value::Null), "{answer:#}");
}

/// Navigation and the cause name a file behind a link by the same URI.
#[cfg(unix)]
#[test]
fn a_cause_in_an_include_behind_a_link_names_the_file_as_navigation_does() {
    let root = workspace(
        INCLUDES,
        &[("loop.p", "FOR EACH customer:\n    {upd.i}\nEND.\n")],
    );
    std::fs::create_dir(root.path().join("real")).unwrap();
    let real = root.path().join("real/upd.i");
    std::fs::write(&real, "DELETE customer.\n").unwrap();
    std::os::unix::fs::symlink(&real, root.path().join("upd.i")).unwrap();
    let mut session = Session::start(root.path());
    open(&mut session, root.path(), "loop.p");
    let answer = result(&mut session, root.path(), "loop.p");
    let block = entry(&answer, "implicit", "FOR EACH customer");
    let canonical = std::fs::canonicalize(&real).unwrap();
    assert_eq!(
        block["causeFile"]["uri"],
        json!(session::file_uri(&canonical)),
        "{answer:#}"
    );
}
