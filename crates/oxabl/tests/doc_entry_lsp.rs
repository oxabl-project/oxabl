//! `oxabl/docEntry` through the real `oxabl lsp` and its daemon: the page of
//! the Progress documentation that explains the name at the cursor. The answer
//! names a page and holds no documentation text.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

use std::path::Path;

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"docs\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";

const MAIN: &str = "USING OpenEdge.Core.String.\n\
    DEFINE VARIABLE hBuf AS HANDLE NO-UNDO.\n\
    DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\n\
    DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
    DEFINE VARIABLE oStr AS String NO-UNDO.\n\
    DEFINE VARIABLE oMine AS app.Thing NO-UNDO.\n\
    DEFINE VARIABLE oGone AS some.Missing NO-UNDO.\n\
    cName = SUBSTRING(\"abc\", 1, 2).\n\
    cName = oObj:ToString().\n\
    cName = hBuf:NAME.\n\
    hBuf:GET-BUFFER-HANDLE(1).\n\
    MESSAGE SESSION:BATCH-MODE.\n\
    oMine:NAME = \"x\".\n\
    oMine:Compute().\n\
    oGone:NAME = \"y\".\n";

const THING: &str = "CLASS app.Thing:\n\
    \x20 DEFINE PUBLIC PROPERTY NAME AS CHARACTER NO-UNDO GET. SET.\n\
    \x20 METHOD PUBLIC VOID Compute():\n\
    \x20 END METHOD.\n\
    END CLASS.\n";

fn nth(text: &str, needle: &str, nth: usize) -> usize {
    text.match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of `{needle}`"))
        .0
}

fn position_of(text: &str, at: usize) -> (u64, u64) {
    let line_start = text[..at].rfind('\n').map_or(0, |n| n + 1);
    (
        text[..at].matches('\n').count() as u64,
        text[line_start..at].encode_utf16().count() as u64,
    )
}

/// The answer for the cursor one character into `needle`.
#[track_caller]
fn doc_entry(session: &mut Session, file: &Path, needle: &str) -> Value {
    let (line, character) = position_of(MAIN, nth(MAIN, needle, 0) + 1);
    let answer = session.request(
        "oxabl/docEntry",
        json!({
            "textDocument": {"uri": file_uri(file)},
            "position": {"line": line, "character": character}
        }),
    );
    assert!(answer.get("error").is_none(), "{needle}: {answer}");
    answer["result"].clone()
}

fn setup() -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("oxabl.toml"), CONFIG).unwrap();
    std::fs::create_dir(dir.path().join("app")).unwrap();
    std::fs::write(dir.path().join("app/Thing.cls"), THING).unwrap();
    let main = dir.path().join("main.p");
    std::fs::write(&main, MAIN).unwrap();
    (dir, main)
}

#[test]
fn each_kind_of_built_in_name_gets_its_page() {
    let (dir, main) = setup();
    let mut session = Session::start(dir.path());
    session.open(&main, MAIN);

    let cases: &[(&str, &str, &str, &str)] = &[
        // (needle, kind, bundle, page)
        (
            "SUBSTRING(",
            "function",
            "reference",
            "SUBSTRING-function.html",
        ),
        (
            "DEFINE VARIABLE cName",
            "statement",
            "reference",
            "DEFINE-VARIABLE-statement.html",
        ),
        ("NAME.\n", "attribute", "reference", "NAME-attribute.html"),
        (
            "GET-BUFFER-HANDLE(",
            "method",
            "reference",
            "GET-BUFFER-HANDLE-method.html",
        ),
        (
            "BATCH-MODE",
            "attribute",
            "reference",
            "BATCH-MODE-attribute.html",
        ),
        (
            "SESSION:",
            "system-handle",
            "reference",
            "SESSION-system-handle.html",
        ),
        (
            "Progress.Lang.Object NO-UNDO",
            "class",
            "reference",
            "Progress.Lang.Object-class.html",
        ),
    ];
    for (needle, kind, bundle, page) in cases {
        let found = doc_entry(&mut session, &main, needle);
        assert_eq!(found["kind"], json!(kind), "{needle}: {found}");
        assert_eq!(found["bundle"], json!(bundle), "{needle}: {found}");
        assert_eq!(found["page"], json!(page), "{needle}: {found}");
        assert!(found["member"].is_null(), "{needle}: {found}");
    }
}

#[test]
fn a_member_of_a_built_in_class_names_its_class_page_and_the_member() {
    let (dir, main) = setup();
    let mut session = Session::start(dir.path());
    session.open(&main, MAIN);

    let found = doc_entry(&mut session, &main, "ToString()");
    assert_eq!(found["kind"], json!("member"), "{found}");
    assert_eq!(
        found["page"],
        json!("Progress.Lang.Object-class.html"),
        "{found}"
    );
    assert_eq!(
        found["member"],
        json!({"name": "ToString", "kind": "method"}),
        "{found}"
    );
}

#[test]
fn a_name_of_the_workspace_and_a_name_that_is_nothing_have_no_page() {
    let (dir, main) = setup();
    let mut session = Session::start(dir.path());
    session.open(&main, MAIN);

    // `NAME` is a handle attribute, but here it is the property of a class
    // of the workspace.
    assert!(doc_entry(&mut session, &main, "NAME = ").is_null());
    assert!(doc_entry(&mut session, &main, "Compute()").is_null());
    // The class of `oGone` is not on the include path, so the member does not
    // resolve; the receiver is still an object, so `NAME` is no handle attribute.
    assert!(doc_entry(&mut session, &main, "NAME = \"y\"").is_null());
    assert!(doc_entry(&mut session, &main, "cName = oObj").is_null());
}
