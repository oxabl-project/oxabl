//! References and reference lenses of `.df` documents through the real `oxabl
//! lsp` (`docs/design/references.md`, "From a `.df` document"): the uses in code
//! of a table, a field and an index, the names that the `.df` files give them,
//! and the gaps that can make an answer short.
//!
//! All fixtures are synthetic.

use crate::session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n";

const SHOP: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 30\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n\
    ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n.\n\
    PSC\ncpstream=UTF-8\n.\n0000000100\n";

/// Reads three fields of `customer`, one of them by an abbreviation, and names
/// the index `Region`.
const READS: &str = "FIND FIRST customer NO-LOCK.\n\
    DISPLAY customer.CustNum.\n\
    DISPLAY customer.CustNa.\n\
    FOR EACH customer NO-LOCK USE-INDEX Region:\nEND.\n";
const USES_INCLUDE: &str = "{inc/name.i}\n";
const NAME_I: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
const WRITES: &str = "FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustName = \"x\".\n";
const OTHER: &str = "FOR EACH ordhead NO-LOCK:\nEND.\n";
/// A field named at run time, and no other gap.
const DYNAMIC: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nFIND FIRST customer NO-LOCK.\n\
    h = BUFFER customer:HANDLE.\nDISPLAY h:BUFFER-FIELD(\"Region\"):BUFFER-VALUE.\n";
/// Names that cannot be a table of the schema.
const NOT_A_TABLE: &str =
    "FIND FIRST widget NO-LOCK NO-ERROR.\nFIND FIRST otherdb.widget NO-LOCK NO-ERROR.\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new(extra: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        let base: &[(&str, &str)] = &[
            ("oxabl.toml", CONFIG),
            ("db/shop.df", SHOP),
            ("reads.p", READS),
            ("uses-include.p", USES_INCLUDE),
            ("inc/name.i", NAME_I),
            ("writes.p", WRITES),
            ("other.p", OTHER),
        ];
        for (name, text) in base.iter().chain(extra) {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        Workspace { _dir: dir, root }
    }

    fn path(&self, name: &str) -> PathBuf {
        name.split('/')
            .fold(self.root.clone(), |path, part| path.join(part))
    }
}

fn open_df(session: &mut Session, path: &Path, text: &str) -> String {
    let uri = file_uri(path);
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "df", "version": 1, "text": text}}
    }));
    session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == json!(uri)
    });
    uri
}

/// The position `shift` characters into the `n`th `needle` of `text`.
fn position(text: &str, needle: &str, n: usize, shift: usize) -> Value {
    let start = text
        .match_indices(needle)
        .nth(n)
        .unwrap_or_else(|| panic!("no {needle:?}"))
        .0
        + shift;
    let line = text[..start].matches('\n').count();
    let column = text[..start].rsplit('\n').next().unwrap().chars().count();
    json!({"line": line, "character": column})
}

/// The line of a place of an answer and the name of its file, relative to the
/// root: `("reads.p", 2)`.
fn place(root: &Path, location: &Value) -> (String, u64) {
    let uri = location["uri"].as_str().unwrap();
    let path = session::uri_path(uri);
    let name = path
        .strip_prefix(root)
        .unwrap_or(&path)
        .to_string_lossy()
        .replace('\\', "/");
    (name, location["range"]["start"]["line"].as_u64().unwrap())
}

/// The places of the references answer at `position`, as `(file, line)`, with
/// the messages the server sent about a gap before the answer.
fn references(
    session: &mut Session,
    root: &Path,
    df: &str,
    position: Value,
    include_declaration: bool,
) -> (Vec<(String, u64)>, Vec<String>) {
    let id = session.next_request_id();
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "textDocument/references",
        "params": {
            "textDocument": {"uri": df}, "position": position,
            "context": {"includeDeclaration": include_declaration}
        }
    }));
    let mut logged = Vec::new();
    let answer = loop {
        let message = session.wait_for(|_| true);
        if message["method"] == "window/logMessage" || message["method"] == "window/showMessage" {
            let text = message["params"]["message"].as_str().unwrap_or_default();
            if text.contains("may be incomplete") {
                logged.push(text.to_string());
            }
        }
        if message["id"] == json!(id) && message.get("method").is_none() {
            break message;
        }
    };
    assert!(answer.get("error").is_none(), "{answer}");
    let mut places: Vec<(String, u64)> = answer["result"]
        .as_array()
        .unwrap_or_else(|| panic!("no list: {answer}"))
        .iter()
        .map(|location| place(root, location))
        .collect();
    places.sort();
    (places, logged)
}

fn only_code(places: &[(String, u64)]) -> Vec<(String, u64)> {
    places
        .iter()
        .filter(|(file, _)| !file.ends_with(".df"))
        .cloned()
        .collect()
}

fn pair(file: &str, line: u64) -> (String, u64) {
    (file.to_string(), line)
}

#[test]
fn the_uses_in_code_of_a_table_a_field_and_an_index_are_its_references() {
    let ws = Workspace::new(&[]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let root = ws.root.clone();

    // A table: each statement and each qualifier that names it.
    let at = position(SHOP, "\"customer\"", 0, 1);
    let (found, _) = references(&mut session, &root, &df, at, false);
    let code = only_code(&found);
    for expected in [
        pair("reads.p", 0),
        pair("reads.p", 1),
        pair("reads.p", 3),
        pair("inc/name.i", 0),
        pair("inc/name.i", 1),
        pair("writes.p", 0),
        pair("writes.p", 1),
    ] {
        assert!(code.contains(&expected), "{expected:?} in {code:?}");
    }
    assert!(
        code.iter().all(|(file, _)| file != "other.p"),
        "ordhead is another table: {code:?}"
    );
    // The `OF` and `ON` of the other directives name it too; the declaration
    // is left out.
    let in_df = found
        .iter()
        .filter(|(file, _)| file == "db/shop.df")
        .count();
    assert_eq!(in_df, 5, "{found:?}");

    // A field, by an abbreviation, in an include and in a write.
    let at = position(SHOP, "\"CustName\"", 0, 1);
    let (found, _) = references(&mut session, &root, &df, at, false);
    assert_eq!(
        found,
        [
            pair("inc/name.i", 1),
            pair("reads.p", 2),
            pair("writes.p", 1)
        ],
        "an abbreviated use, a use in an include and a write"
    );

    // An index: the `USE-INDEX` that names it, and no search that only chose it.
    let at = position(SHOP, "ADD INDEX \"Region\"", 0, 12);
    let (found, _) = references(&mut session, &root, &df, at, false);
    assert_eq!(found, [pair("reads.p", 3)]);
    let at = position(SHOP, "ADD INDEX \"CustNum\"", 0, 12);
    let (found, _) = references(&mut session, &root, &df, at, false);
    assert_eq!(found, Vec::<(String, u64)>::new());
}

#[test]
fn the_declaration_and_the_names_of_the_df_files_come_with_the_include_declaration_flag() {
    let ws = Workspace::new(&[]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"CustNum\"", 0, 1);
    let (without, _) = references(&mut session, &ws.root, &df, at.clone(), false);
    let (with, _) = references(&mut session, &ws.root, &df, at, true);
    // `ADD FIELD`, and `INDEX-FIELD` of the index of the same name.
    let line = |text: &str, needle: &str| {
        u64::try_from(text[..text.find(needle).unwrap()].matches('\n').count()).unwrap()
    };
    let declared = pair("db/shop.df", line(SHOP, "ADD FIELD \"CustNum\""));
    let indexed = pair("db/shop.df", line(SHOP, "INDEX-FIELD \"CustNum\""));
    assert!(with.contains(&declared), "{with:?}");
    assert!(!without.contains(&declared), "{without:?}");
    assert!(
        without.contains(&indexed),
        "the index field is a use: {without:?}"
    );
    assert_eq!(with.len(), without.len() + 1);
}

#[test]
fn a_field_named_at_run_time_is_a_gap_and_a_name_that_is_no_table_is_not() {
    let at = |text: &str| position(text, "\"CustNum\"", 0, 1);
    // The gap must appear.
    let ws = Workspace::new(&[("dynamic.p", DYNAMIC)]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let (_, logged) = references(&mut session, &ws.root, &df, at(SHOP), false);
    assert!(
        logged
            .iter()
            .any(|line| line.contains("a field is named at run time")),
        "{logged:?}"
    );

    // And a name that cannot be the table must not make it.
    let ws = Workspace::new(&[("widget.p", NOT_A_TABLE)]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let (_, logged) = references(&mut session, &ws.root, &df, at(SHOP), false);
    assert_eq!(logged, Vec::<String>::new());
}

#[test]
fn a_name_that_is_no_object_and_a_document_that_is_not_open_have_no_references() {
    let ws = Workspace::new(&[]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    // `AREA`, in the middle of an attribute: no name.
    let answer = session.request(
        "textDocument/references",
        json!({"textDocument": {"uri": df}, "position": position(SHOP, "AREA", 0, 1),
               "context": {"includeDeclaration": true}}),
    );
    assert_eq!(answer["result"], Value::Null, "{answer}");
    let closed = file_uri(&ws.path("db/other.df"));
    let answer = session.request(
        "textDocument/references",
        json!({"textDocument": {"uri": closed}, "position": {"line": 0, "character": 0},
               "context": {"includeDeclaration": true}}),
    );
    assert_eq!(answer["result"], Value::Null, "{answer}");
}
