//! References and reference lenses of `.df` documents through the real `oxabl
//! lsp` (`docs/design/references.md`, "From a `.df` document", and
//! `docs/design/reference-lenses.md`, "On a `.df` document"): the uses in code
//! of a table, a field and an index, the names that the `.df` files give them,
//! the gaps that can make a count short, and a lens that never waits for the
//! index of a workspace pass.
//!
//! All fixtures are synthetic.

use crate::session;

use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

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
/// A query that is made at run time.
const QUERY: &str = "DEFINE VARIABLE q AS HANDLE NO-UNDO.\nCREATE QUERY q.\n\
    q:QUERY-PREPARE(\"FOR EACH customer\").\n";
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

fn capabilities() -> Value {
    json!({
        "textDocument": {"codeLens": {"dynamicRegistration": false}},
        "workspace": {"codeLens": {"refreshSupport": true}}
    })
}

/// A session of a client that wants the reference lenses.
fn start(ws: &Workspace) -> Session {
    Session::start_with_options(
        &ws.root,
        capabilities(),
        json!({"referenceLenses": {"enable": true}}),
    )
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

/// The lenses of `uri` with their titles, in file order, by the text of the line
/// they sit on.
fn resolved_titles(session: &mut Session, uri: &str, text: &str) -> Vec<(String, String)> {
    let answer = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": uri}}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    let lines: Vec<&str> = text.lines().collect();
    answer["result"]
        .as_array()
        .unwrap()
        .iter()
        .map(|lens| {
            let resolved = session.request("codeLens/resolve", lens.clone());
            assert!(resolved.get("error").is_none(), "{resolved}");
            let line = usize::try_from(lens["range"]["start"]["line"].as_u64().unwrap()).unwrap();
            (
                lines[line].to_string(),
                resolved["result"]["command"]["title"]
                    .as_str()
                    .unwrap()
                    .to_string(),
            )
        })
        .collect()
}

fn title_of(titles: &[(String, String)], line: &str) -> String {
    titles
        .iter()
        .find(|(shown, _)| shown == line)
        .unwrap_or_else(|| panic!("no lens on {line:?}: {titles:?}"))
        .1
        .clone()
}

/// Ask for the lenses and resolve them until none of them says that the usage is
/// not known, as a client does after the refresh. A request that waits for its
/// answer drops the messages before it, so the refresh is not waited for here:
/// the test that shows it does.
fn settled_titles(session: &mut Session, uri: &str, text: &str) -> Vec<(String, String)> {
    let limit = Instant::now() + Duration::from_secs(60);
    loop {
        let titles = resolved_titles(session, uri, text);
        if titles
            .iter()
            .all(|(_, title)| title != "usage not known yet")
        {
            return titles;
        }
        assert!(
            Instant::now() < limit,
            "the usage never became known: {titles:?}"
        );
        std::thread::sleep(Duration::from_millis(100));
    }
}

#[test]
fn each_declaration_gets_a_lens_with_the_count_of_its_kind() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let titles = settled_titles(&mut session, &uri, SHOP);
    assert_eq!(titles.len(), 8, "{titles:?}");
    // A table counts the units that use it, a field the places that name it.
    assert_eq!(
        title_of(&titles, "ADD TABLE \"customer\""),
        "used in 3 units, 1 writing"
    );
    assert_eq!(
        title_of(&titles, "ADD FIELD \"CustNum\" OF \"customer\" AS integer"),
        "1 reference, 0 writers"
    );
    assert_eq!(
        title_of(
            &titles,
            "ADD FIELD \"CustName\" OF \"customer\" AS character"
        ),
        "3 references, 1 writer"
    );
    // An index counts the searches that chose it, named or not.
    assert_eq!(
        title_of(&titles, "ADD INDEX \"Region\" ON \"customer\""),
        "used by 1 search"
    );
    assert!(title_of(&titles, "ADD INDEX \"CustNum\" ON \"customer\"").starts_with("used by "));
    assert_eq!(
        title_of(&titles, "ADD TABLE \"ordhead\""),
        "used in 1 unit, 0 writing"
    );
}

#[test]
fn a_lens_opens_the_places_that_it_counts() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    settled_titles(&mut session, &uri, SHOP);
    let lenses = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": uri}}),
    )["result"]
        .clone();
    let lens = lenses
        .as_array()
        .unwrap()
        .iter()
        .find(|lens| {
            lens["range"]["start"]["line"] == position(SHOP, "ADD FIELD \"CustName\"", 0, 0)["line"]
        })
        .unwrap();
    let resolved = session.request("codeLens/resolve", lens.clone())["result"].clone();
    assert_eq!(
        resolved["command"]["command"],
        json!("oxabl.showReferences")
    );
    let arguments = resolved["command"]["arguments"].as_array().unwrap();
    assert_eq!(arguments[0], json!(uri));
    let mut places: Vec<(String, u64)> = arguments[2]
        .as_array()
        .unwrap()
        .iter()
        .map(|location| place(&ws.root, location))
        .collect();
    places.sort();
    assert_eq!(
        places,
        [
            pair("inc/name.i", 1),
            pair("reads.p", 2),
            pair("writes.p", 1)
        ]
    );
}

#[test]
fn lenses_are_for_the_configured_schema_files_only_and_follow_the_setting() {
    let ws = Workspace::new(&[("other/loose.df", "ADD TABLE \"loose\"\n  AREA \"Data\"\n")]);
    let mut session = start(&ws);
    let loose = open_df(
        &mut session,
        &ws.path("other/loose.df"),
        "ADD TABLE \"loose\"\n  AREA \"Data\"\n",
    );
    let answer = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": loose}}),
    );
    assert_eq!(answer["result"], json!([]), "a file no oxabl.toml names");
    let shop = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let answer = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": shop}}),
    );
    assert_eq!(answer["result"].as_array().unwrap().len(), 8);

    // With the setting off, no lens.
    let mut off = Session::start_with(&ws.root, capabilities());
    let shop = open_df(&mut off, &ws.path("db/shop.df"), SHOP);
    let answer = off.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": shop}}),
    );
    assert_eq!(answer["result"], json!([]), "the setting is off by default");
}

#[test]
fn a_gap_that_can_hide_a_use_makes_the_count_a_lower_bound() {
    // The gap must appear: a field named at run time marks every count.
    let ws = Workspace::new(&[("dynamic.p", DYNAMIC)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let titles = settled_titles(&mut session, &uri, SHOP);
    let field = title_of(
        &titles,
        "ADD FIELD \"CustName\" OF \"customer\" AS character",
    );
    assert!(
        field.starts_with("3+ references, 1+ writer")
            && field.contains("incomplete: a field is named at run time"),
        "{field}"
    );
    let table = title_of(&titles, "ADD TABLE \"customer\"");
    assert!(
        table.contains('+') && table.contains("incomplete"),
        "{table}"
    );
    // A field named at run time can name a field and cannot choose an index.
    let region = title_of(&titles, "ADD INDEX \"Region\" ON \"customer\"");
    assert_eq!(region, "used by 1 search");

    // A query that is made at run time can search any index.
    let ws = Workspace::new(&[("query.p", QUERY)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let titles = settled_titles(&mut session, &uri, SHOP);
    let region = title_of(&titles, "ADD INDEX \"Region\" ON \"customer\"");
    assert!(
        region.starts_with("used by 1+ searches")
            && region.contains("incomplete: a search whose index oxabl cannot name"),
        "{region}"
    );

    // And a name that cannot be a table of the schema does not.
    let ws = Workspace::new(&[("widget.p", NOT_A_TABLE)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let titles = settled_titles(&mut session, &uri, SHOP);
    for (line, title) in &titles {
        assert!(
            !title.contains('+') && !title.contains("incomplete"),
            "{line}: {title}"
        );
    }
}

#[test]
fn a_save_that_changes_a_program_changes_the_count_after_the_refresh() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let before = settled_titles(&mut session, &uri, SHOP);
    let line = "ADD FIELD \"CustNum\" OF \"customer\" AS integer";
    assert_eq!(title_of(&before, line), "1 reference, 0 writers");

    // Another program reads `CustNum` now, and the client reports the file.
    let changed = ws.path("other.p");
    std::fs::write(
        &changed,
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNum.\n",
    )
    .unwrap();
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&changed), "type": 2}]}
    }));
    // The client is asked for the lenses again after a change on disk. Each
    // resolve starts the wait for a current pass, so the title is the new one
    // as soon as that pass is built.
    session.wait_for(|m| m["method"] == "workspace/codeLens/refresh");
    let limit = Instant::now() + Duration::from_secs(60);
    loop {
        let after = resolved_titles(&mut session, &uri, SHOP);
        if title_of(&after, line) == "2 references, 0 writers" {
            break;
        }
        assert!(
            Instant::now() < limit,
            "the count did not change: {after:?}"
        );
        std::thread::sleep(Duration::from_millis(100));
    }
}

#[test]
fn a_lens_never_waits_for_the_index_and_the_client_is_asked_again_when_it_is_built() {
    let ws = Workspace::new(&[(
        "oxabl-relations.toml",
        "# OXABL-TEST-HOLD:daemon.usage-index@5000\n",
    )]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let lenses = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": uri}}),
    )["result"]
        .clone();
    let first = lenses.as_array().unwrap()[0].clone();
    // The first resolve asks for the rows and the pass; the build of the index
    // is held for 5 s. Each resolve answers at once and says so.
    let started = Instant::now();
    let mut answered = 0;
    while started.elapsed() < Duration::from_millis(2500) {
        let asked = Instant::now();
        let resolved = session.request("codeLens/resolve", first.clone());
        assert!(
            asked.elapsed() < Duration::from_millis(2000),
            "a lens waited {:?} for the index",
            asked.elapsed()
        );
        let title = resolved["result"]["command"]["title"].as_str().unwrap();
        assert_eq!(title, "usage not known yet", "{resolved}");
        answered += 1;
        std::thread::sleep(Duration::from_millis(20));
    }
    assert!(answered > 3, "{answered}");
    // The held build ends, and the server asks for the lenses again.
    session.wait_for(|m| m["method"] == "workspace/codeLens/refresh");
    let resolved = session.request("codeLens/resolve", first);
    let title = resolved["result"]["command"]["title"].as_str().unwrap();
    assert!(title.starts_with("used in "), "{title}");
}

#[test]
fn a_lens_for_text_that_changed_is_a_content_modified_error() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let lenses = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": uri}}),
    )["result"]
        .clone();
    let first = lenses.as_array().unwrap()[0].clone();
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didChange",
        "params": {"textDocument": {"uri": uri, "version": 2},
                   "contentChanges": [{"text": format!("\n{SHOP}")}]}
    }));
    let answer = session.request("codeLens/resolve", first);
    assert_eq!(answer["error"]["code"], json!(-32801), "{answer}");
}

#[test]
fn a_client_that_registers_its_lenses_is_given_the_open_schema_file() {
    let ws = Workspace::new(&[("other/loose.df", "ADD TABLE \"loose\"\n  AREA \"Data\"\n")]);
    let (mut session, _) = Session::start_with_params(
        &ws.root,
        json!({
            "capabilities": {
                "textDocument": {"codeLens": {"dynamicRegistration": true}},
                "workspace": {"codeLens": {"refreshSupport": true}}
            },
            "initializationOptions": {"referenceLenses": {"enable": true}}
        }),
    );
    // A `.df` file that no configuration names gets no registration; the
    // configured one does. The registration is sent when the file opens, before
    // the first diagnostics, so the test reads it without waiting for those.
    let open = |session: &mut Session, name: &str, text: &str| {
        session.send(json!({
            "jsonrpc": "2.0", "method": "textDocument/didOpen",
            "params": {"textDocument": {"uri": file_uri(&ws.path(name)), "languageId": "df",
                                        "version": 1, "text": text}}
        }));
    };
    open(
        &mut session,
        "other/loose.df",
        "ADD TABLE \"loose\"\n  AREA \"Data\"\n",
    );
    open(&mut session, "db/shop.df", SHOP);
    let registration = session.wait_for(|m| {
        m["method"] == "client/registerCapability"
            && m["params"]["registrations"][0]["method"] == "textDocument/codeLens"
    });
    let options = &registration["params"]["registrations"][0]["registerOptions"];
    let selector = options["documentSelector"].as_array().unwrap().clone();
    assert_eq!(selector.len(), 1, "{selector:?}");
    let pattern = selector[0]["pattern"].as_str().unwrap().replace('\\', "/");
    assert!(pattern.ends_with("db/shop.df"), "{pattern}");
    assert_eq!(options["resolveProvider"], json!(true));
}

/// A schema with two sequences and a table.
const SEQUENCES: &str = "ADD SEQUENCE \"OrderNum\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n\
    ADD SEQUENCE \"Spare\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\n\
    ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n.\n\
    PSC\ncpstream=UTF-8\n.\n0000000100\n";
/// Two reads by name, in two cases, and a `CURRENT-VALUE`.
const SEQ_STATIC: &str = "DEFINE VARIABLE n AS INT64 NO-UNDO.\n\
    n = NEXT-VALUE(OrderNum).\n\
    n = NEXT-VALUE(ordernum).\n\
    n = CURRENT-VALUE(OrderNum).\n";
/// A dynamic call whose name is a literal.
const SEQ_LITERAL: &str =
    "DEFINE VARIABLE n AS INT64 NO-UNDO.\nn = DYNAMIC-NEXT-VALUE(\"OrderNum\", \"shop\").\n";
/// A sequence that is not `OrderNum`, and a name that is no sequence.
const SEQ_OTHER: &str = "DEFINE VARIABLE n AS INT64 NO-UNDO.\nn = NEXT-VALUE(Spare).\n\
    n = NEXT-VALUE(NoSuchSeq).\n";
/// A call whose sequence name is computed.
const SEQ_COMPUTED: &str = "DEFINE VARIABLE n AS INT64 NO-UNDO.\n\
    DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nc = \"x\".\n\
    n = DYNAMIC-NEXT-VALUE(c, \"shop\").\n";

fn sequence_workspace(extra: &[(&str, &str)]) -> Workspace {
    let mut files = vec![
        ("db/shop.df", SEQUENCES),
        ("seq-static.p", SEQ_STATIC),
        ("seq-literal.p", SEQ_LITERAL),
        ("seq-other.p", SEQ_OTHER),
    ];
    files.extend_from_slice(extra);
    Workspace::new(&files)
}

#[test]
fn the_uses_in_code_of_a_sequence_are_its_references() {
    let ws = sequence_workspace(&[]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SEQUENCES);
    let at = position(SEQUENCES, "\"OrderNum\"", 0, 1);
    let (found, logged) = references(&mut session, &ws.root, &df, at.clone(), false);
    let code = only_code(&found);
    assert_eq!(
        code,
        [
            pair("seq-literal.p", 1),
            pair("seq-static.p", 1),
            pair("seq-static.p", 2),
            pair("seq-static.p", 3),
        ],
        "each use by name, and the literal of a dynamic call; `Spare` is another sequence"
    );
    assert_eq!(logged, Vec::<String>::new(), "no gap: {logged:?}");

    // The declaration is a place of the `.df` and comes with the flag.
    let (with, _) = references(&mut session, &ws.root, &df, at, true);
    assert!(
        with.contains(&pair("db/shop.df", 0)),
        "the declaration: {with:?}"
    );

    // The other sequence has its own use only.
    let at = position(SEQUENCES, "\"Spare\"", 0, 1);
    let (found, _) = references(&mut session, &ws.root, &df, at, false);
    assert_eq!(only_code(&found), [pair("seq-other.p", 1)]);
}

#[test]
fn a_computed_sequence_name_is_a_gap_and_a_name_that_is_no_sequence_is_not() {
    let at = position(SEQUENCES, "\"OrderNum\"", 0, 1);
    // The gap must appear.
    let ws = sequence_workspace(&[("seq-computed.p", SEQ_COMPUTED)]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SEQUENCES);
    let (_, logged) = references(&mut session, &ws.root, &df, at.clone(), false);
    assert!(
        logged
            .iter()
            .any(|line| line.contains("DYNAMIC-NEXT-VALUE")),
        "{logged:?}"
    );
    // The control: the workspace of the other test has a name that is no
    // sequence (`NoSuchSeq`) and no gap.
    let ws = sequence_workspace(&[]);
    let mut session = Session::start(&ws.root);
    let df = open_df(&mut session, &ws.path("db/shop.df"), SEQUENCES);
    let (_, logged) = references(&mut session, &ws.root, &df, at, false);
    assert_eq!(logged, Vec::<String>::new());
}

#[test]
fn a_sequence_lens_counts_its_places_and_a_computed_name_makes_it_a_lower_bound() {
    let line = "ADD SEQUENCE \"OrderNum\"";
    let ws = sequence_workspace(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SEQUENCES);
    let titles = settled_titles(&mut session, &uri, SEQUENCES);
    assert_eq!(title_of(&titles, line), "4 references");
    assert_eq!(title_of(&titles, "ADD SEQUENCE \"Spare\""), "1 reference");

    // The count is the number of places of the references search.
    let (found, _) = references(
        &mut session,
        &ws.root,
        &uri,
        position(SEQUENCES, "\"OrderNum\"", 0, 1),
        false,
    );
    assert_eq!(only_code(&found).len(), 4);

    // A call with a computed name can read any sequence: the count is a lower
    // bound, for both sequences.
    let ws = sequence_workspace(&[("seq-computed.p", SEQ_COMPUTED)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SEQUENCES);
    let titles = settled_titles(&mut session, &uri, SEQUENCES);
    let title = title_of(&titles, line);
    assert!(
        title.starts_with("4+ references") && title.contains("incomplete: "),
        "{title}"
    );
}

#[test]
fn a_sequence_lens_never_waits_for_a_search_and_the_client_is_asked_again_when_it_ends() {
    // The analysis of one program that reads the sequence is held for 4 s.
    const HELD: &str = "/* OXABL-TEST-HOLD:daemon.reference-unit@4000 */\n\
        DEFINE VARIABLE n AS INT64 NO-UNDO.\nn = NEXT-VALUE(OrderNum).\n";
    let ws = sequence_workspace(&[("seq-held.p", HELD)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SEQUENCES);
    let lenses = session.request(
        "textDocument/codeLens",
        json!({"textDocument": {"uri": uri}}),
    )["result"]
        .clone();
    let lens_on = |line: usize| {
        lenses
            .as_array()
            .unwrap()
            .iter()
            .find(|lens| lens["range"]["start"]["line"] == json!(line))
            .unwrap_or_else(|| panic!("no lens on line {line}"))
            .clone()
    };
    let line_of = |needle: &str| SEQUENCES.lines().position(|l| l == needle).unwrap();
    let sequence = lens_on(line_of("ADD SEQUENCE \"OrderNum\""));
    let table = lens_on(line_of("ADD TABLE \"customer\""));
    let title = |resolved: &Value| resolved["result"]["command"]["title"].to_string();

    // The first resolve starts the pass and its index; the refresh comes when
    // the index is built.
    let resolved = session.request("codeLens/resolve", sequence.clone());
    assert_eq!(title(&resolved), "\"usage not known yet\"", "{resolved}");
    session.wait_for(|m| m["method"] == "workspace/codeLens/refresh");

    // The search for the places of the sequences is held now. No lens waits for
    // it: a table lens has its title, and the sequence lens says that it is not
    // known yet.
    let asked = Instant::now();
    let resolved = session.request("codeLens/resolve", table);
    assert!(title(&resolved).contains("used in "), "{resolved}");
    let resolved = session.request("codeLens/resolve", sequence.clone());
    assert_eq!(title(&resolved), "\"usage not known yet\"", "{resolved}");
    assert!(
        asked.elapsed() < Duration::from_millis(2500),
        "the lenses waited {:?} for the search of a sequence",
        asked.elapsed()
    );

    // The search ends, and the client is asked again.
    session.wait_for(|m| m["method"] == "workspace/codeLens/refresh");
    let resolved = session.request("codeLens/resolve", sequence);
    assert_eq!(title(&resolved), "\"5 references\"", "{resolved}");
}

#[test]
fn a_references_request_that_waits_for_the_index_of_another_reads_its_cancel() {
    // The build of the usage index is held for 8 s. The first request builds it;
    // the second waits for that build, and a cancel must end its wait.
    let ws = Workspace::new(&[(
        "oxabl-relations.toml",
        "# OXABL-TEST-HOLD:daemon.usage-index@8000\n",
    )]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"customer\"", 0, 1);
    let ask = |session: &mut Session| {
        let id = session.next_request_id();
        session.send(json!({
            "jsonrpc": "2.0", "id": id, "method": "textDocument/references",
            "params": {"textDocument": {"uri": uri}, "position": at,
                       "context": {"includeDeclaration": false}}
        }));
        id
    };
    let builder = ask(&mut session);
    std::thread::sleep(Duration::from_millis(2000));
    let waiter = ask(&mut session);
    std::thread::sleep(Duration::from_millis(300));
    let cancelled = Instant::now();
    session.send(json!({
        "jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": waiter}
    }));
    let answer = session.wait_for(|m| m["id"] == json!(waiter) && m.get("method").is_none());
    assert!(
        cancelled.elapsed() < Duration::from_millis(2500),
        "the cancelled request answered after {:?}",
        cancelled.elapsed()
    );
    assert!(answer.get("error").is_some(), "{answer}");
    // The control: the request that builds is not cut short, and gives its list.
    let answer = session.wait_for(|m| m["id"] == json!(builder) && m.get("method").is_none());
    assert!(answer["result"].is_array(), "{answer}");
}

/// A table `acct` with the field `ka`, as both databases declare it.
const ACCT: &str = "ADD TABLE \"acct\"\n\nADD FIELD \"ka\" OF \"acct\" AS integer\n  ORDER 10\n\n";
const OF_DBA: &str = "FIND FIRST dba.acct NO-LOCK.\nDISPLAY dba.acct.ka.\n";
const OF_DBB: &str = "FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.ka.\n";
/// A name that two databases hold: compile error 425.
const OF_EITHER: &str = "FIND FIRST acct NO-LOCK.\n";

/// A workspace of the databases that `config` declares, and a session of it.
fn databases(config: &str, files: &[(&str, &str)]) -> (tempfile::TempDir, PathBuf, Session) {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    std::fs::write(root.join("oxabl.toml"), config).unwrap();
    for (name, text) in files {
        std::fs::write(root.join(name), text).unwrap();
    }
    let launch = session::Launch {
        env: &[
            ("OXABL_TEST_MULTI_DATABASE", "1"),
            ("OXABL_TEST_TALLY", "1"),
        ],
        ..session::Launch::default()
    };
    let params = json!({
        "capabilities": capabilities(),
        "initializationOptions": {"referenceLenses": {"enable": true}}
    });
    let (session, _) = Session::launch_with(&root, params, launch, |_| {}).await_initialize();
    (dir, root, session)
}

#[test]
fn with_two_databases_the_references_of_a_df_name_are_the_uses_of_its_database() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let (_dir, root, mut session) = databases(
        config,
        &[
            ("dba.df", ACCT),
            ("dbb.df", ACCT),
            ("a.p", OF_DBA),
            ("b.p", OF_DBB),
            ("either.p", OF_EITHER),
        ],
    );
    let df = open_df(&mut session, &root.join("dba.df"), ACCT);

    let at = position(ACCT, "\"acct\"", 0, 1);
    let (found, logged) = references(&mut session, &root, &df, at, false);
    assert_eq!(
        only_code(&found),
        [pair("a.p", 0), pair("a.p", 1), pair("either.p", 0)],
        "no use of `dbb.acct`, and the ambiguous use is a place"
    );
    assert!(
        found.iter().all(|(file, _)| file != "dbb.df"),
        "the names of the other database's file are not places: {found:?}"
    );
    assert!(
        logged.iter().any(|line| line.contains("not certain")),
        "{logged:?}"
    );

    let at = position(ACCT, "\"ka\"", 0, 1);
    let (found, _) = references(&mut session, &root, &df, at, true);
    assert_eq!(found, [pair("a.p", 1), pair("dba.df", 2)]);
}

#[test]
fn the_references_of_a_table_of_a_shared_file_are_the_uses_of_each_database() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"shared.df\"]\n\
        [workspace.schema.database]\n\"shared.df\" = [\"dba\", \"dbb\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let (_dir, root, mut session) = databases(
        config,
        &[("shared.df", ACCT), ("a.p", OF_DBA), ("b.p", OF_DBB)],
    );
    let df = open_df(&mut session, &root.join("shared.df"), ACCT);
    let at = position(ACCT, "\"ka\"", 0, 1);
    let (found, _) = references(&mut session, &root, &df, at, false);
    assert_eq!(found, [pair("a.p", 1), pair("b.p", 1)]);
}

/// [`ACCT`] with a sequence.
const COUNTED: &str = "ADD SEQUENCE \"seqx\"\n  INITIAL 0\n\n\
    ADD TABLE \"acct\"\n\nADD FIELD \"ka\" OF \"acct\" AS integer\n  ORDER 10\n\n";
/// `dba.acct` is read by one unit, `dbb.acct` by two, one of which writes it
/// and takes a value of the sequence of `dbb`.
const READS_DBB: &str = "FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.ka.\n";
const WRITES_DBB: &str = "FIND FIRST dbb.acct EXCLUSIVE-LOCK.\n\
    dbb.acct.ka = NEXT-VALUE(seqx, dbb).\n";

fn counted_workspace(config: &str, schema: &[&str]) -> (tempfile::TempDir, PathBuf, Session) {
    let mut files: Vec<(&str, &str)> =
        vec![("a.p", OF_DBA), ("b.p", READS_DBB), ("c.p", WRITES_DBB)];
    files.extend(schema.iter().map(|&name| (name, COUNTED)));
    databases(config, &files)
}

/// The hover of `needle` in the document `df`, after a usage request.
fn hover_after_usage(session: &mut Session, df: &str, needle: &str) -> String {
    let asked = session.request(
        "oxabl/tableUsage",
        json!({"table": "acct", "database": "dba"}),
    );
    assert!(asked.get("error").is_none(), "{asked}");
    let answer = session.request(
        "textDocument/hover",
        json!({"textDocument": {"uri": df}, "position": position(COUNTED, needle, 0, 1)}),
    );
    answer["result"]["contents"]["value"]
        .as_str()
        .unwrap_or_else(|| panic!("no hover: {answer}"))
        .to_string()
}

#[test]
fn with_two_databases_a_df_document_counts_the_uses_of_its_database() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let (_dir, root, mut session) = counted_workspace(config, &["dba.df", "dbb.df"]);
    let df = open_df(&mut session, &root.join("dbb.df"), COUNTED);

    let hovered = hover_after_usage(&mut session, &df, "\"ka\"");
    assert!(
        hovered.ends_with("\n\nUsed in 2 units: 1 read, 1 write (last workspace pass)"),
        "{hovered}"
    );

    let titles = settled_titles(&mut session, &df, COUNTED);
    assert_eq!(
        title_of(&titles, "ADD TABLE \"acct\""),
        "used in 2 units, 1 writing"
    );
    assert_eq!(title_of(&titles, "ADD SEQUENCE \"seqx\""), "1 reference");
}

#[test]
fn a_df_file_of_two_databases_counts_each_of_them() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"shared.df\"]\n\
        [workspace.schema.database]\n\"shared.df\" = [\"dba\", \"dbb\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let (_dir, root, mut session) = counted_workspace(config, &["shared.df"]);
    let df = open_df(&mut session, &root.join("shared.df"), COUNTED);

    let hovered = hover_after_usage(&mut session, &df, "\"acct\"");
    assert!(
        hovered.ends_with(
            "`dba`: Used in 1 unit: 1 read, 0 write (last workspace pass)\n\n\
             `dbb`: Used in 2 units: 2 read, 1 write (last workspace pass)"
        ),
        "{hovered}"
    );

    let titles = settled_titles(&mut session, &df, COUNTED);
    assert_eq!(
        title_of(&titles, "ADD TABLE \"acct\""),
        "dba: used in 1 unit, 0 writing; dbb: used in 2 units, 1 writing"
    );
}

#[test]
fn the_reference_lens_of_a_file_that_uses_two_databases_counts_without_a_gap() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let both = "PROCEDURE show:\n  FIND FIRST dba.acct NO-LOCK.\n  FIND FIRST dbb.acct NO-LOCK.\n\
        END PROCEDURE.\nRUN show.\n";
    let (_dir, root, mut session) = databases(
        config,
        &[("dba.df", ACCT), ("dbb.df", ACCT), ("both.p", both)],
    );
    let uri = file_uri(&root.join("both.p"));
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "abl", "version": 1, "text": both}}
    }));
    let titles = settled_titles(&mut session, &uri, both);
    // The program and the procedure both sit on line 0, and neither title says
    // that a name is not certain.
    let shown: Vec<&str> = titles.iter().map(|(_, title)| title.as_str()).collect();
    assert_eq!(
        shown,
        [
            "0 references · used by 0 files",
            "1+ references · incomplete: calls through a handle are not followed",
        ]
    );
}

/// `audit` has no schema file, so it may hold any name.
#[test]
fn a_name_that_a_database_with_no_file_leaves_open_is_still_a_reference() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\", \"audit\"]\n";
    let other = "ADD TABLE \"other\"\n\nADD FIELD \"kz\" OF \"other\" AS integer\n  ORDER 10\n\n";
    let (_dir, root, mut session) = databases(
        config,
        &[
            ("dba.df", ACCT),
            ("dbb.df", other),
            ("a.p", "FIND FIRST acct NO-LOCK.\nDISPLAY acct.ka.\n"),
        ],
    );
    let df = open_df(&mut session, &root.join("dba.df"), ACCT);

    for needle in ["\"acct\"", "\"ka\""] {
        let at = position(ACCT, needle, 0, 1);
        let (found, logged) = references(&mut session, &root, &df, at, false);
        let line = u64::from(needle == "\"ka\"");
        assert!(
            found.contains(&pair("a.p", line)),
            "{needle}: the use of the known table is a place: {found:?}"
        );
        assert!(
            logged.iter().any(|line| line.contains("not certain")),
            "{needle}: {logged:?}"
        );
    }
}

#[test]
fn a_variable_after_an_uncertain_record_name_is_no_use_of_its_field() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\", \"audit\"]\n";
    let other = "ADD TABLE \"other\"\n\nADD FIELD \"kz\" OF \"other\" AS integer\n  ORDER 10\n\n";
    let program = "DEFINE VARIABLE ka AS CHARACTER NO-UNDO.\nDISPLAY acct ka.\n";
    let (_dir, root, mut session) = databases(
        config,
        &[("dba.df", ACCT), ("dbb.df", other), ("a.p", program)],
    );
    let df = open_df(&mut session, &root.join("dba.df"), ACCT);
    let at = position(ACCT, "\"ka\"", 0, 1);
    let (found, _) = references(&mut session, &root, &df, at, false);
    assert_eq!(only_code(&found), [], "the variable of line 2 is no field");
}

/// One place of an include is a name that two databases hold in the first
/// expansion, and `dba.acct` in the second.
#[test]
fn a_place_that_one_expansion_leaves_uncertain_stays_uncertain() {
    let config = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let (_dir, root, mut session) = databases(
        config,
        &[
            ("dba.df", ACCT),
            ("dbb.df", ACCT),
            ("f.i", "FIND FIRST {1}acct NO-LOCK.\n"),
            ("a.p", "{f.i}\n{f.i dba.}\n"),
        ],
    );
    let df = open_df(&mut session, &root.join("dba.df"), ACCT);
    let at = position(ACCT, "\"acct\"", 0, 1);
    let (found, logged) = references(&mut session, &root, &df, at, false);
    assert_eq!(only_code(&found), [pair("f.i", 0)]);
    assert!(
        logged.iter().any(|line| line.contains("not certain")),
        "{logged:?}"
    );
}

/// The last count of `event` that the server reported for work whose label
/// starts with `work`.
fn tally(session: &Session, event: &str, work: &str) -> usize {
    let prefix = format!("oxabl-test: tally {event} ");
    session
        .stderr()
        .lines()
        .filter_map(|line| line.strip_prefix(&prefix))
        .filter_map(|rest| rest.split_once(' '))
        .filter(|(_, label)| label.starts_with(work))
        .map(|(count, _)| count.parse().unwrap())
        .next_back()
        .unwrap_or(0)
}

const TWO_DATABASES: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\n\
    include_paths = [\".\"]\n[workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
    [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";

/// Only the search of a schema object looks for the names that the databases
/// leave open.
#[test]
fn the_references_of_a_variable_do_not_walk_the_record_names() {
    let program = "DEFINE VARIABLE n AS INTEGER NO-UNDO.\nFIND FIRST dba.acct NO-LOCK.\n\
        n = dba.acct.ka.\n";
    let (_dir, root, mut session) = databases(
        TWO_DATABASES,
        &[("dba.df", ACCT), ("dbb.df", ACCT), ("a.p", program)],
    );
    let path = root.join("a.p");
    session.open(&path, program);
    let uri = file_uri(&path);
    let at = position(program, "n AS", 0, 0);
    let (found, _) = references(&mut session, &root, &uri, at, false);
    assert_eq!(found, [pair("a.p", 2)]);
    assert_eq!(tally(&session, "references.unsettled", "references "), 0);
    // The control: a field is a schema object.
    let at = position(program, "ka.", 0, 0);
    references(&mut session, &root, &uri, at, false);
    assert!(tally(&session, "references.unsettled", "references ") > 0);
}

#[test]
fn the_databases_of_a_df_document_are_looked_up_once_for_its_lenses() {
    let (_dir, root, mut session) = databases(
        TWO_DATABASES,
        &[("dba.df", ACCT), ("dbb.df", ACCT), ("a.p", OF_DBA)],
    );
    let df = open_df(&mut session, &root.join("dba.df"), ACCT);
    let titles = settled_titles(&mut session, &df, ACCT);
    assert!(titles.len() > 1, "{titles:?}");
    assert_eq!(tally(&session, "schema.document-databases", "df-lens "), 1);
}
