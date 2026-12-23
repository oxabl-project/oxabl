//! `textDocument/prepareRename` and `textDocument/rename` of a database table or
//! field through the real `oxabl lsp` (`docs/design/rename.md`, "Database tables
//! and fields"): from a name in a `.df` document and from a use in code, the
//! edit of the `.df` (in place, or one `RENAME` directive in the delta file), the
//! places in code (an abbreviated use gets the whole new name), the places that
//! are listed and not changed, and each reason that makes the rename refuse. A
//! rename that refuses must make no edit.
//!
//! All fixtures are synthetic.

use crate::session;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Session, file_uri};

const CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n";
/// The same schema with a delta file that is loaded after it.
const DELTA_CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\", \"db/delta.df\"]\ndelta = \"db/delta.df\"\n";

const SHOP: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  LABEL \"Name\"\n  ORDER 20\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  LABEL \"Region\"\n  ORDER 30\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n\
    ADD INDEX \"CustName\" ON \"customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"CustName\" ASCENDING\n\n\
    ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n.\n\
    PSC\ncpstream=UTF-8\n.\n0000000100\n";
const DELTA: &str =
    "RENAME TABLE \"oldname\" TO \"ordhead2\"\n\n.\nPSC\ncpstream=UTF-8\n.\n0000000050\n";

/// Reads `CustName` in full and by an abbreviation, `CustNum` by an
/// abbreviation, and the table in a loop.
const READS: &str = "FIND FIRST customer NO-LOCK.\n\
    DISPLAY customer.CustName.\n\
    DISPLAY customer.CustNa.\n\
    DISPLAY customer.CustNu.\n\
    FOR EACH customer NO-LOCK:\nEND.\n";
/// The table by an abbreviation.
const ABBREVIATED: &str = "FOR EACH cust NO-LOCK:\nEND.\n";
const USES_INCLUDE: &str = "{inc/name.i}\n";
const NAME_I: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
const OTHER: &str = "FOR EACH ordhead NO-LOCK:\nEND.\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new(extra: &[(&str, &str)]) -> Workspace {
        Workspace::configured(CONFIG, extra)
    }

    fn configured(config: &str, extra: &[(&str, &str)]) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path()).unwrap();
        let base: &[(&str, &str)] = &[
            ("oxabl.toml", config),
            ("db/shop.df", SHOP),
            ("reads.p", READS),
            ("uses-include.p", USES_INCLUDE),
            ("inc/name.i", NAME_I),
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

    fn read(&self, name: &str) -> String {
        std::fs::read_to_string(self.path(name)).unwrap()
    }
}

/// A client that takes `documentChanges` and change annotations.
fn capabilities() -> Value {
    json!({"workspace": {"workspaceEdit": {
        "documentChanges": true,
        "changeAnnotationSupport": {"groupsOnLabel": false}
    }}})
}

fn start(ws: &Workspace) -> Session {
    Session::start_with(&ws.root, capabilities())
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
#[track_caller]
fn position(text: &str, needle: &str, n: usize, shift: usize) -> Value {
    let start = text
        .match_indices(needle)
        .nth(n)
        .unwrap_or_else(|| panic!("no {needle:?} number {n}"))
        .0
        + shift;
    let line = text[..start].matches('\n').count();
    let column = text[..start].rsplit('\n').next().unwrap().chars().count();
    json!({"line": line, "character": column})
}

/// What a rename request got: the answer, the messages that came before it.
struct Answered {
    answer: Value,
    messages: Vec<Value>,
}

impl Answered {
    /// The text of the messages the server sent, in order.
    fn log(&self) -> String {
        self.messages
            .iter()
            .filter_map(|m| m["params"]["message"].as_str())
            .collect::<Vec<_>>()
            .join("\n")
    }
}

fn ask(session: &mut Session, method: &str, params: Value) -> Answered {
    let id = session.next_request_id();
    session.send(json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params}));
    let mut messages = Vec::new();
    loop {
        let message = session.wait_for(|_| true);
        if message["id"] == json!(id) && message.get("method").is_none() {
            return Answered {
                answer: message,
                messages,
            };
        }
        if matches!(
            message["method"].as_str(),
            Some("window/logMessage" | "window/showMessage")
        ) {
            messages.push(message);
        }
    }
}

/// `textDocument/rename` of the name at `position` of `uri`.
fn rename(session: &mut Session, uri: &str, position: Value, new_name: &str) -> Answered {
    ask(
        session,
        "textDocument/rename",
        json!({"textDocument": {"uri": uri}, "position": position, "newName": new_name}),
    )
}

/// The edits of a rename answer, applied to the files they name. Returns the
/// text of each file and the count of edits.
#[track_caller]
fn apply(answer: &Value) -> (BTreeMap<PathBuf, String>, usize) {
    assert!(
        answer.get("error").is_none(),
        "the rename was refused: {}",
        answer["error"]["message"]
    );
    let result = &answer["result"];
    let mut by_file: Vec<(PathBuf, Vec<Value>)> = Vec::new();
    if let Some(changes) = result["changes"].as_object() {
        for (uri, edits) in changes {
            by_file.push((session::uri_path(uri), edits.as_array().unwrap().clone()));
        }
    }
    if let Some(changes) = result["documentChanges"].as_array() {
        for change in changes {
            by_file.push((
                session::uri_path(change["textDocument"]["uri"].as_str().unwrap()),
                change["edits"].as_array().unwrap().clone(),
            ));
        }
    }
    let mut files = BTreeMap::new();
    let mut count = 0;
    for (path, mut edits) in by_file {
        let text = std::fs::read_to_string(&path).unwrap();
        let at = |position: &Value| {
            byte_at(
                &text,
                position["line"].as_u64().unwrap(),
                position["character"].as_u64().unwrap(),
            )
        };
        edits.sort_by_key(|edit| std::cmp::Reverse(at(&edit["range"]["start"])));
        let mut out = text.clone();
        for edit in &edits {
            let (start, end) = (at(&edit["range"]["start"]), at(&edit["range"]["end"]));
            out.replace_range(start..end, edit["newText"].as_str().unwrap());
            count += 1;
        }
        files.insert(path, out);
    }
    (files, count)
}

fn byte_at(text: &str, line: u64, character: u64) -> usize {
    let mut start = 0;
    for _ in 0..line {
        start += text[start..].find('\n').expect("a line") + 1;
    }
    let mut units = 0;
    for (at, c) in text[start..].char_indices() {
        if units >= character {
            return start + at;
        }
        units += c.len_utf16() as u64;
    }
    text.len()
}

/// The message of a refusal. Fails when the rename was not refused.
#[track_caller]
fn refusal(answered: &Answered) -> String {
    assert!(
        answered.answer.get("error").is_some(),
        "the rename must be refused, and gave {}",
        answered.answer["result"]
    );
    answered.answer["error"]["message"]
        .as_str()
        .unwrap()
        .to_string()
}

/// The text of the file `name` of `files`, which `apply` made.
#[track_caller]
fn text_of<'a>(ws: &Workspace, files: &'a BTreeMap<PathBuf, String>, name: &str) -> &'a str {
    files
        .get(&ws.path(name))
        .unwrap_or_else(|| panic!("{name} has no edit: {:?}", files.keys().collect::<Vec<_>>()))
}

#[test]
fn a_field_is_renamed_from_its_df_name_in_the_df_and_in_code() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"CustName\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "ClientName");
    let (files, _) = apply(&answered.answer);

    // The `ADD`, and the index fields of the table; the index of the same name
    // is another object and keeps it.
    let df = text_of(&ws, &files, "db/shop.df");
    assert!(
        df.contains("ADD FIELD \"ClientName\" OF \"customer\""),
        "{df}"
    );
    assert!(df.contains("INDEX-FIELD \"ClientName\" ASCENDING"), "{df}");
    assert!(
        df.contains("ADD INDEX \"CustName\" ON \"customer\""),
        "{df}"
    );
    assert!(!df.contains("ADD FIELD \"CustName\""), "{df}");

    // In code: in full, by an abbreviation (the whole name), in an include.
    assert_eq!(
        text_of(&ws, &files, "reads.p"),
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.ClientName.\n\
         DISPLAY customer.ClientName.\nDISPLAY customer.CustNu.\nFOR EACH customer NO-LOCK:\nEND.\n"
    );
    assert_eq!(
        text_of(&ws, &files, "inc/name.i"),
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.ClientName.\n"
    );
    assert!(!files.contains_key(&ws.path("other.p")), "another table");
    assert!(
        !files.contains_key(&ws.path("uses-include.p")),
        "the include is edited once"
    );

    // The label of the edit says that the ADD directives were edited in place,
    // and the edit of the `.df` carries it as an annotation.
    let annotation = &answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"];
    let label = annotation["label"].as_str().unwrap();
    assert!(
        label.contains("in place") && label.contains("ClientName"),
        "{label}"
    );
    assert_eq!(
        annotation["needsConfirmation"],
        json!(false),
        "{annotation}"
    );
}

#[test]
fn a_table_is_renamed_from_its_df_name_in_the_df_and_in_code() {
    let ws = Workspace::new(&[("abbrev.p", ABBREVIATED)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"customer\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "client");
    let (files, _) = apply(&answered.answer);

    let df = text_of(&ws, &files, "db/shop.df");
    assert!(df.starts_with("ADD TABLE \"client\""), "{df}");
    assert_eq!(df.matches("OF \"client\"").count(), 3, "{df}");
    assert_eq!(df.matches("ON \"client\"").count(), 2, "{df}");
    assert!(!df.contains("\"customer\""), "{df}");
    assert!(df.contains("ADD TABLE \"ordhead\""));

    // Each statement and each qualifier, the abbreviated table with the whole
    // new name, and the include.
    assert_eq!(
        text_of(&ws, &files, "reads.p"),
        "FIND FIRST client NO-LOCK.\nDISPLAY client.CustName.\nDISPLAY client.CustNa.\n\
         DISPLAY client.CustNu.\nFOR EACH client NO-LOCK:\nEND.\n"
    );
    assert_eq!(
        text_of(&ws, &files, "abbrev.p"),
        "FOR EACH client NO-LOCK:\nEND.\n",
        "the written start of the name gives way to the whole new name"
    );
    assert_eq!(
        text_of(&ws, &files, "inc/name.i"),
        "FIND FIRST client NO-LOCK.\nDISPLAY client.CustName.\n"
    );
    // The `ADD TABLE` sets no dump name, so the loader takes the table name for
    // it: the dump name follows the rename, and the label says so.
    let label = answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"]["label"]
        .as_str()
        .unwrap();
    assert!(
        label.contains("dump name")
            && label.contains("becomes `client`")
            && !label.contains("stays"),
        "{label}"
    );
}

#[test]
fn the_label_says_that_the_dump_name_stays_when_the_add_sets_one_and_in_the_delta_file() {
    // An `ADD TABLE` with its own `DUMP-NAME` keeps it.
    let df = SHOP.replace(
        "ADD TABLE \"customer\"\n  AREA \"Data\"\n",
        "ADD TABLE \"customer\"\n  AREA \"Data\"\n  DUMP-NAME \"customer\"\n",
    );
    let ws = Workspace::new(&[("db/shop.df", &df)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), &df);
    let at = position(&df, "\"customer\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "client");
    let label = answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"]["label"]
        .as_str()
        .unwrap()
        .to_string();
    apply(&answered.answer);
    assert!(label.contains("stays `customer`"), "{label}");

    // A `RENAME` directive in the delta file keeps it, whatever the `ADD` says.
    let ws = Workspace::configured(DELTA_CONFIG, &[("db/delta.df", DELTA)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"customer\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "client");
    let label = answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"]["label"]
        .as_str()
        .unwrap()
        .to_string();
    apply(&answered.answer);
    assert!(label.contains("stays `customer`"), "{label}");
}

#[test]
fn a_use_in_code_starts_the_same_rename() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let reads = ws.path("reads.p");
    session.open(&reads, READS);
    // The abbreviated use of the field.
    let answered = ask(
        &mut session,
        "textDocument/rename",
        json!({"textDocument": {"uri": file_uri(&reads)},
               "position": position(READS, "CustNa.", 0, 2), "newName": "ClientName"}),
    );
    let (files, _) = apply(&answered.answer);
    assert!(
        text_of(&ws, &files, "db/shop.df").contains("ADD FIELD \"ClientName\""),
        "the .df is edited from a use in code"
    );
    assert_eq!(
        text_of(&ws, &files, "reads.p")
            .matches("customer.ClientName")
            .count(),
        2
    );
    // The table, from the loop.
    let answered = ask(
        &mut session,
        "textDocument/rename",
        json!({"textDocument": {"uri": file_uri(&reads)},
               "position": position(READS, "customer NO-LOCK:", 0, 2), "newName": "client"}),
    );
    let (files, _) = apply(&answered.answer);
    assert!(text_of(&ws, &files, "db/shop.df").starts_with("ADD TABLE \"client\""));
}

#[test]
fn prepare_rename_gives_the_name_without_its_quotes_for_a_table_or_a_field_only() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let answer = session.request(
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": uri}, "position": position(SHOP, "\"CustName\"", 0, 2)}),
    );
    assert_eq!(
        answer["result"]["placeholder"],
        json!("CustName"),
        "{answer}"
    );
    let start = answer["result"]["range"]["start"]["character"]
        .as_u64()
        .unwrap();
    let end = answer["result"]["range"]["end"]["character"]
        .as_u64()
        .unwrap();
    assert_eq!(end - start, "CustName".len() as u64);
    // An index has no rename.
    let answer = session.request(
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": uri},
               "position": position(SHOP, "ADD INDEX \"CustName\"", 0, 14)}),
    );
    assert_eq!(answer["result"], Value::Null, "{answer}");
}

#[test]
fn prepare_rename_of_a_table_or_field_in_code_waits_for_no_workspace_pass() {
    // The build of the usage index is held, past the wait for an answer: only the
    // rename itself needs it, and the editor shows its rename box before that.
    let ws = Workspace::new(&[(
        "oxabl-relations.toml",
        "# OXABL-TEST-HOLD:daemon.usage-index@600000\n",
    )]);
    let mut session = start(&ws);
    let uri = file_uri(&ws.path("reads.p"));
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {"uri": uri, "languageId": "abl", "version": 1, "text": READS}}
    }));
    for (needle, shift, placeholder) in [
        ("customer NO-LOCK", 2, "customer"),
        ("customer.CustName", 11, "CustName"),
        ("customer.CustNa.", 11, "CustNa"),
    ] {
        let answer = session.request(
            "textDocument/prepareRename",
            json!({"textDocument": {"uri": uri}, "position": position(READS, needle, 0, shift)}),
        );
        assert_eq!(
            answer["result"]["placeholder"],
            json!(placeholder),
            "{answer}"
        );
    }
    // A name that is no table or field of the schema is no rename of one.
    let answer = session.request(
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": uri}, "position": position(READS, "NO-LOCK", 0, 2)}),
    );
    assert_eq!(answer["result"], Value::Null, "{answer}");
}

#[test]
fn a_df_file_that_no_configuration_names_is_not_renamed_from() {
    // A copy of the schema that `oxabl.toml` does not name: renaming from it
    // would change the configured file and leave the one the person pointed at.
    let ws = Workspace::new(&[("other.df", SHOP)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("other.df"), SHOP);
    let at = position(SHOP, "\"CustName\"", 0, 2);
    let answer = session.request(
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": uri}, "position": at.clone()}),
    );
    assert_eq!(answer["result"], Value::Null, "{answer}");
    let message = refusal(&rename(&mut session, &uri, at.clone(), "ClientName"));
    assert!(
        message.contains("not a configured schema file"),
        "{message}"
    );

    // The control: the configured file.
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let answer = session.request(
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": uri}, "position": at.clone()}),
    );
    assert_eq!(
        answer["result"]["placeholder"],
        json!("CustName"),
        "{answer}"
    );
    apply(&rename(&mut session, &uri, at, "ClientName").answer);
}

#[test]
fn a_dynamic_use_is_listed_and_not_changed() {
    const DYNAMIC: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nFIND FIRST customer NO-LOCK.\n\
        h = BUFFER customer:HANDLE.\nDISPLAY h:BUFFER-FIELD(\"CustName\"):BUFFER-VALUE.\n";
    const QUERY: &str = "DEFINE VARIABLE q AS HANDLE NO-UNDO.\nCREATE QUERY q.\n\
        q:QUERY-PREPARE(\"FOR EACH customer WHERE CustName > 'a'\").\n";
    let ws = Workspace::new(&[("dynamic.p", DYNAMIC), ("query.p", QUERY)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"CustName\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "ClientName");
    let (files, _) = apply(&answered.answer);
    assert!(
        !files.contains_key(&ws.path("dynamic.p")),
        "a dynamic use is not changed"
    );
    assert!(
        !files.contains_key(&ws.path("query.p")),
        "a query string is not changed"
    );
    assert!(text_of(&ws, &files, "db/shop.df").contains("ADD FIELD \"ClientName\""));

    let annotation = &answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"];
    assert_eq!(annotation["needsConfirmation"], json!(true), "{annotation}");
    let description = annotation["description"].as_str().unwrap();
    assert!(
        description.contains("dynamic.p:4") && description.contains("query.p:2"),
        "{description}"
    );
    let log = answered.log();
    assert!(
        log.contains("can name it at run time and are not changed"),
        "{log}"
    );
}

#[test]
fn a_name_that_cannot_be_the_field_is_not_a_dynamic_use() {
    // A string with another name, and no dynamic access at all.
    const STRINGS: &str = "FIND FIRST customer NO-LOCK.\nMESSAGE \"CustNum\" \"Customers\".\n";
    let ws = Workspace::new(&[("strings.p", STRINGS)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"CustName\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "ClientName");
    apply(&answered.answer);
    let annotation = &answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"];
    assert_eq!(
        annotation["needsConfirmation"],
        json!(false),
        "{annotation}"
    );
    assert!(annotation["description"].is_null(), "{annotation}");
}

#[test]
fn a_string_that_holds_the_name_is_listed_by_itself() {
    // No dynamic access: the string alone makes the place.
    const STRING: &str = "FIND FIRST customer NO-LOCK.\nMESSAGE \"sort by CustName\".\n";
    let ws = Workspace::new(&[("string.p", STRING)]);
    let answered = rename_field(&ws, SHOP, "ClientName");
    let (files, _) = apply(&answered.answer);
    assert!(!files.contains_key(&ws.path("string.p")));
    let annotation = &answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"];
    assert_eq!(annotation["needsConfirmation"], json!(true), "{annotation}");
    let description = annotation["description"].as_str().unwrap();
    assert!(
        description.contains("string.p:2") && description.contains("a string holds"),
        "{description}"
    );
    assert!(!description.contains("run time:"), "{description}");
}

#[test]
fn a_field_named_at_run_time_is_listed_by_itself() {
    // No string holds the name: the access with a computed name is the place.
    const COMPUTED: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
        FIND FIRST customer NO-LOCK.\nh = BUFFER customer:HANDLE.\n\
        DISPLAY h:BUFFER-FIELD(c):BUFFER-VALUE.\n";
    let ws = Workspace::new(&[("computed.p", COMPUTED)]);
    let answered = rename_field(&ws, SHOP, "ClientName");
    let (files, _) = apply(&answered.answer);
    assert!(!files.contains_key(&ws.path("computed.p")));
    let annotation = &answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"];
    assert_eq!(annotation["needsConfirmation"], json!(true), "{annotation}");
    let description = annotation["description"].as_str().unwrap();
    assert!(
        description.contains("computed.p:5")
            && description.contains("a field is named at run time"),
        "{description}"
    );
    assert!(!description.contains("a string holds"), "{description}");
}

#[test]
fn with_a_delta_file_the_rename_appends_a_directive_and_edits_no_base_file() {
    let ws = Workspace::configured(DELTA_CONFIG, &[("db/delta.df", DELTA)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"CustName\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "ClientName");
    let (files, _) = apply(&answered.answer);
    assert!(
        !files.contains_key(&ws.path("db/shop.df")),
        "the base file keeps its ADD directives"
    );
    let delta = text_of(&ws, &files, "db/delta.df");
    assert!(
        delta.contains("RENAME FIELD \"CustName\" OF \"customer\" TO \"ClientName\""),
        "{delta}"
    );
    assert!(
        delta.contains("RENAME TABLE \"oldname\""),
        "the old directive stays: {delta}"
    );
    // The directive goes before the trailer.
    assert!(
        delta.find("RENAME FIELD").unwrap() < delta.find("PSC").unwrap(),
        "{delta}"
    );
    assert_eq!(
        text_of(&ws, &files, "reads.p")
            .matches("customer.ClientName")
            .count(),
        2
    );
    let label = answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"]["label"]
        .as_str()
        .unwrap();
    assert!(
        label.contains("delta file") && label.contains("delta.df"),
        "{label}"
    );
}

/// Rename the field `CustName` of `SHOP` (or of `df`) and give the answer.
fn rename_field(ws: &Workspace, df: &str, new_name: &str) -> Answered {
    let mut session = start(ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), df);
    let at = position(df, "ADD FIELD \"CustName\"", 0, 12);
    rename(&mut session, &uri, at, new_name)
}

/// Rename the table `customer` of `SHOP` and give the answer.
fn rename_table(ws: &Workspace, new_name: &str) -> Answered {
    let mut session = start(ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "ADD TABLE \"customer\"", 0, 12);
    rename(&mut session, &uri, at, new_name)
}

#[test]
fn a_new_name_that_is_not_a_schema_name_or_is_reserved_is_refused() {
    let ws = Workspace::new(&[]);
    for (name, why) in [
        ("1abc", "not a schema name"),
        ("a b", "not a schema name"),
        ("", "empty"),
        ("for", "reserved"),
        (
            "a_name_that_is_longer_than_thirty_two_characters",
            "at most 32",
        ),
    ] {
        let message = refusal(&rename_field(&ws, SHOP, name));
        assert!(message.contains(why), "{name:?}: {message}");
    }
    // The control: a name that is none of these goes through.
    let answered = rename_field(&ws, SHOP, "ClientName");
    apply(&answered.answer);
}

#[test]
fn a_name_that_the_schema_has_is_refused_and_a_change_of_case_is_a_rename() {
    let ws = Workspace::new(&[]);
    let message = refusal(&rename_field(&ws, SHOP, "CUSTNUM"));
    assert!(
        message.contains("already the name of a field of `customer`"),
        "{message}"
    );
    let message = refusal(&rename_table(&ws, "Ordhead"));
    assert!(message.contains("already the name of a table"), "{message}");
    // A field of another table can have the name.
    let answered = rename_field(&ws, SHOP, "OrdNum");
    apply(&answered.answer);
    // And a change of case alone is a rename.
    let answered = rename_field(&ws, SHOP, "custname");
    let (files, _) = apply(&answered.answer);
    assert!(text_of(&ws, &files, "db/shop.df").contains("ADD FIELD \"custname\" OF"));
}

#[test]
fn a_change_of_case_alone_is_not_appended_to_the_delta_file() {
    // pending OpenEdge confirmation (step DL12): whether OpenEdge loads a
    // `RENAME` to a name that differs only in case. Until a run says so, the
    // rename does not write that directive.
    let ws = Workspace::configured(DELTA_CONFIG, &[("db/delta.df", DELTA)]);
    let message = refusal(&rename_field(&ws, SHOP, "custname"));
    assert!(
        message.contains("only the case") && message.contains("[workspace.schema].delta"),
        "{message}"
    );
    let message = refusal(&rename_table(&ws, "Customer"));
    assert!(message.contains("only the case"), "{message}");
    // The control: another name is appended as before.
    let (files, _) = apply(&rename_field(&ws, SHOP, "ClientName").answer);
    assert!(text_of(&ws, &files, "db/delta.df").contains("RENAME FIELD"));
}

#[test]
fn a_new_name_that_makes_a_short_use_ambiguous_is_refused() {
    // `Reg` is a start of `Region` only. `Regional` would make it a start of two
    // fields, and a use that is written in full would not mind.
    const SHORT: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Reg.\n";
    const FULL: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Region.\n";
    let ws = Workspace::new(&[("short.p", SHORT)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "ADD FIELD \"CustNum\"", 0, 12);
    let message = refusal(&rename(&mut session, &uri, at.clone(), "Regional"));
    assert!(
        message.contains("short.p:2") && message.contains("ambiguous"),
        "{message}"
    );
    // The new name that a short use is written as is no ambiguity: the use means
    // the new field.
    let message = refusal(&rename(&mut session, &uri, at, "Reg"));
    assert!(
        message.contains("short.p:2") && message.contains("new name"),
        "{message}"
    );

    // The control: the same new name, and a use written in full.
    let ws = Workspace::new(&[("full.p", FULL)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "ADD FIELD \"CustNum\"", 0, 12);
    apply(&rename(&mut session, &uri, at, "Regional").answer);
}

#[test]
fn a_table_name_that_makes_a_short_table_use_ambiguous_is_refused() {
    const SHORT: &str = "FOR EACH ord NO-LOCK:\nEND.\n";
    let ws = Workspace::new(&[("short.p", SHORT)]);
    let message = refusal(&rename_table(&ws, "order1"));
    assert!(
        message.contains("short.p:1") && message.contains("ambiguous"),
        "{message}"
    );
    // A name that shares no start with the short use.
    apply(&rename_table(&ws, "client").answer);
}

#[test]
fn a_temp_table_like_the_table_with_a_use_of_the_copy_is_refused() {
    const COPY: &str = "DEFINE TEMP-TABLE tt LIKE customer.\nCREATE tt.\ntt.CustName = \"x\".\n";
    const OTHER_FIELD: &str = "DEFINE TEMP-TABLE tt LIKE customer.\nCREATE tt.\ntt.CustNum = 1.\n";
    let ws = Workspace::new(&[("copy.p", COPY)]);
    let message = refusal(&rename_field(&ws, SHOP, "ClientName"));
    assert!(
        message.contains("LIKE") && message.contains("copy"),
        "{message}"
    );

    // The control: the copy has a use of another field only.
    let ws = Workspace::new(&[("copy.p", OTHER_FIELD)]);
    apply(&rename_field(&ws, SHOP, "ClientName").answer);
}

#[test]
fn a_buffer_copy_of_the_table_refuses_a_field_and_not_a_table() {
    const COPY: &str = "DEFINE TEMP-TABLE tt LIKE customer.\nFIND FIRST customer NO-LOCK.\n\
        CREATE tt.\nBUFFER-COPY customer TO tt.\n";
    const AWAY: &str = "DEFINE TEMP-TABLE tt LIKE ordhead.\nFIND FIRST ordhead NO-LOCK.\n\
        CREATE tt.\nBUFFER-COPY ordhead TO tt.\n";
    let ws = Workspace::new(&[("copy.p", COPY)]);
    let message = refusal(&rename_field(&ws, SHOP, "ClientName"));
    assert!(
        message.contains("BUFFER-COPY") && message.contains("by name"),
        "{message}"
    );
    // A table is named in the statement and no name that it matches changes.
    let answered = rename_table(&ws, "client");
    let (files, _) = apply(&answered.answer);
    assert!(text_of(&ws, &files, "copy.p").contains("BUFFER-COPY client TO tt"));

    // The control: a copy of another table does not stop the field.
    let ws = Workspace::new(&[("copy.p", AWAY)]);
    apply(&rename_field(&ws, SHOP, "ClientName").answer);
}

#[test]
fn a_file_that_oxabl_cannot_follow_refuses_the_rename() {
    const BROKEN: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName +++ ((.\n";
    let ws = Workspace::new(&[("broken.p", BROKEN)]);
    let message = refusal(&rename_field(&ws, SHOP, "ClientName"));
    assert!(message.contains("broken.p"), "{message}");
    let message = refusal(&rename_table(&ws, "client"));
    assert!(message.contains("broken.p"), "{message}");
}

#[test]
fn a_refusal_for_a_gap_of_the_usage_rows_names_the_files_that_have_it() {
    const LOST: &str = "{missing.i}\nDISPLAY 1.\n";
    let ws = Workspace::new(&[("lost-one.p", LOST), ("lost-two.p", LOST)]);
    let answered = rename_field(&ws, SHOP, "ClientName");
    let message = refusal(&answered);
    assert!(
        message.contains("an include did not expand")
            && message.contains("lost-one.p")
            && message.contains("lost-two.p"),
        "{message}"
    );
    // The full list is in the log.
    assert!(answered.log().contains("lost-one.p"), "{}", answered.log());
}

#[test]
fn a_preprocessor_definition_that_holds_the_name_refuses_the_rename() {
    const DEFINED: &str = "&SCOPED-DEFINE tbl customer\nFIND FIRST {&tbl} NO-LOCK.\n";
    const UNRELATED: &str =
        "&SCOPED-DEFINE flag yes\nFIND FIRST ordhead NO-LOCK.\nMESSAGE \"{&flag}\".\n";
    let ws = Workspace::new(&[("pp.p", DEFINED)]);
    let message = refusal(&rename_table(&ws, "client"));
    assert!(message.contains("preprocessor"), "{message}");
    // The control: a definition that holds no name of the table does not.
    let ws = Workspace::new(&[("pp.p", UNRELATED)]);
    apply(&rename_table(&ws, "client").answer);
}

/// `SHOP` with a validation on `Region` that is `valexp` and a message `valmsg`.
fn shop_with_validation(valexp: &str, valmsg: &str) -> String {
    SHOP.replace(
        "ADD FIELD \"Region\" OF \"customer\" AS character\n",
        &format!(
            "ADD FIELD \"Region\" OF \"customer\" AS character\n  VALEXP \"{valexp}\"\n  VALMSG \"{valmsg}\"\n"
        ),
    )
}

#[test]
fn a_validation_expression_that_names_the_field_refuses_and_a_message_is_listed() {
    let ws = Workspace::new(&[(
        "db/shop.df",
        &shop_with_validation("CustName <> 'x'", "Region is required"),
    )]);
    let df = ws.read("db/shop.df");
    let message = refusal(&rename_field(&ws, &df, "ClientName"));
    assert!(message.contains("validation expression"), "{message}");

    // A message is text that the rename leaves: it is listed.
    let ws = Workspace::new(&[(
        "db/shop.df",
        &shop_with_validation("Region <> 'x'", "CustName is required"),
    )]);
    let df = ws.read("db/shop.df");
    let answered = rename_field(&ws, &df, "ClientName");
    apply(&answered.answer);
    let description =
        answered.answer["result"]["changeAnnotations"]["oxabl.schema-rename"]["description"]
            .as_str()
            .unwrap();
    assert!(
        description.contains("not changed:") && description.contains("CustName is required"),
        "{description}"
    );
}

/// The schema of two files: `db/inv.df` holds a table of its own, whose field
/// has the validation expression `valexp`.
fn two_files(valexp_line: &str) -> Workspace {
    let config = CONFIG.replace(
        "files = [\"db/shop.df\"]",
        "files = [\"db/shop.df\", \"db/inv.df\"]",
    );
    let invoice = format!(
        "ADD TABLE \"invoice\"\n  AREA \"Data\"\n\n\
         ADD FIELD \"InvNum\" OF \"invoice\" AS integer\n{valexp_line}  ORDER 10\n\n.\n\
         PSC\ncpstream=UTF-8\n.\n0000000050\n"
    );
    Workspace::configured(&config, &[("db/inv.df", &invoice)])
}

#[test]
fn a_validation_expression_in_another_file_that_names_the_field_refuses() {
    let named = "  VALEXP \"CAN-FIND(FIRST customer WHERE customer.CustName = 'x')\"\n";
    let message = refusal(&rename_field(&two_files(named), SHOP, "ClientName"));
    assert!(
        message.contains("validation expression") && message.contains("db/inv.df"),
        "{message}"
    );

    // The control: the same expression without the name of the field.
    let away = "  VALEXP \"CAN-FIND(FIRST customer WHERE customer.Region = 'x')\"\n";
    apply(&rename_field(&two_files(away), SHOP, "ClientName").answer);

    // A table rename reads the same text.
    let named = "  VALEXP \"CAN-FIND(FIRST customer)\"\n";
    let message = refusal(&rename_table(&two_files(named), "client"));
    assert!(message.contains("validation expression"), "{message}");
    apply(&rename_table(&two_files(""), "client").answer);
}

#[test]
fn a_validation_expression_that_abbreviates_the_name_refuses() {
    let abbreviated = "  VALEXP \"CAN-FIND(FIRST customer WHERE customer.CustNa = 'x')\"\n";
    let message = refusal(&rename_field(&two_files(abbreviated), SHOP, "ClientName"));
    assert!(message.contains("validation expression"), "{message}");

    // The same file, with the expression in the file of the field.
    let df = shop_with_validation("customer.CustNa = 'x'", "ok");
    let ws = Workspace::new(&[("db/shop.df", &df)]);
    let message = refusal(&rename_field(&ws, &df, "ClientName"));
    assert!(message.contains("validation expression"), "{message}");

    // The control: a word that is not the start of the name.
    let other = "  VALEXP \"CAN-FIND(FIRST customer WHERE customer.Cx = 'x')\"\n";
    apply(&rename_field(&two_files(other), SHOP, "ClientName").answer);
}

#[test]
fn a_validation_expression_that_starts_on_the_next_line_refuses() {
    let df = SHOP.replace(
        "ADD FIELD \"Region\" OF \"customer\" AS character\n",
        "ADD FIELD \"Region\" OF \"customer\" AS character\n  VALEXP\n    \"CustName <> 'x'\"\n",
    );
    let ws = Workspace::new(&[("db/shop.df", &df)]);
    let message = refusal(&rename_field(&ws, &df, "ClientName"));
    assert!(message.contains("validation expression"), "{message}");

    // The control: a message on the next line is listed, not a refusal.
    let df = SHOP.replace(
        "ADD FIELD \"Region\" OF \"customer\" AS character\n",
        "ADD FIELD \"Region\" OF \"customer\" AS character\n  VALMSG\n    \"CustName is required\"\n",
    );
    let ws = Workspace::new(&[("db/shop.df", &df)]);
    apply(&rename_field(&ws, &df, "ClientName").answer);
}

#[test]
fn the_delta_file_must_be_a_schema_file_and_load_after_the_files_that_name_the_object() {
    // Not one of `files`.
    let config = DELTA_CONFIG.replace(
        "files = [\"db/shop.df\", \"db/delta.df\"]",
        "files = [\"db/shop.df\"]",
    );
    let ws = Workspace::configured(&config, &[("db/delta.df", DELTA)]);
    let message = refusal(&rename_field(&ws, SHOP, "ClientName"));
    assert!(message.contains("not one of the schema files"), "{message}");

    // Loaded before the file that holds the `ADD`.
    let config = DELTA_CONFIG.replace(
        "files = [\"db/shop.df\", \"db/delta.df\"]",
        "files = [\"db/delta.df\", \"db/shop.df\"]",
    );
    let ws = Workspace::configured(&config, &[("db/delta.df", DELTA)]);
    let message = refusal(&rename_field(&ws, SHOP, "ClientName"));
    assert!(message.contains("loads after the delta file"), "{message}");
}

#[test]
fn a_configuration_that_cannot_be_read_at_rename_time_refuses_and_edits_no_base_file() {
    let ws = Workspace::configured(DELTA_CONFIG, &[("db/delta.df", DELTA)]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    // A person is editing `oxabl.toml`: it does not parse for a moment.
    std::fs::write(ws.path("oxabl.toml"), "[workspace\nname = ").unwrap();
    let at = position(SHOP, "\"CustName\"", 0, 1);
    let message = refusal(&rename(&mut session, &uri, at, "ClientName"));
    assert!(message.contains("oxabl.toml cannot be read"), "{message}");
    assert_eq!(ws.read("db/shop.df"), SHOP, "no base file is edited");
}

#[test]
fn in_place_a_file_that_names_the_object_with_no_add_refuses_and_points_to_the_delta() {
    const MORE: &str = "UPDATE FIELD \"CustName\" OF \"customer\"\n  LABEL \"Customer name\"\n\n\
        .\nPSC\ncpstream=UTF-8\n.\n0000000050\n";
    let config = DELTA_CONFIG.replace("delta = \"db/delta.df\"\n", "");
    let ws = Workspace::configured(&config, &[("db/delta.df", MORE)]);
    let message = refusal(&rename_field(&ws, SHOP, "ClientName"));
    assert!(
        message.contains("no `ADD`") && message.contains("[workspace.schema].delta"),
        "{message}"
    );
    // With the delta key the same workspace renames: the directive is appended.
    let ws = Workspace::configured(DELTA_CONFIG, &[("db/delta.df", MORE)]);
    let answered = rename_field(&ws, SHOP, "ClientName");
    let (files, _) = apply(&answered.answer);
    assert!(text_of(&ws, &files, "db/delta.df").contains("RENAME FIELD \"CustName\""));
}

#[test]
fn a_df_with_unsaved_changes_refuses_the_rename() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let edited = format!("# a comment that is not saved\n{SHOP}");
    let uri = open_df(&mut session, &ws.path("db/shop.df"), &edited);
    let at = position(&edited, "ADD FIELD \"CustName\"", 0, 12);
    let message = refusal(&rename(&mut session, &uri, at, "ClientName"));
    assert!(message.contains("not saved"), "{message}");
}

#[test]
fn an_index_or_a_sequence_is_not_renamed() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "ADD INDEX \"CustName\"", 0, 14);
    let answered = rename(&mut session, &uri, at, "ByName");
    assert_eq!(
        answered.answer["result"],
        Value::Null,
        "{}",
        answered.answer
    );
}

#[test]
fn an_unqualified_abbreviation_that_the_search_does_not_place_refuses_the_rename() {
    // `CustNa` before any record is in scope is a start of `CustName` that no
    // search resolves: a rename would leave it behind.
    const WHERE_SHORT: &str = "DISPLAY CustNa.\nFIND FIRST customer NO-LOCK.\n";
    // A name that is no start of `CustName` makes no such reason.
    const WHERE_OTHER: &str = "FIND FIRST customer NO-LOCK WHERE CustNum = 1.\n";
    let ws = Workspace::new(&[("where.p", WHERE_SHORT)]);
    let message = refusal(&rename_field(&ws, SHOP, "ClientName"));
    assert!(
        message.contains("`CustNa` looks like an abbreviation of `custname`"),
        "{message}"
    );
    let ws = Workspace::new(&[("where.p", WHERE_OTHER)]);
    let answered = rename_field(&ws, SHOP, "ClientName");
    let message = answered.answer["error"]["message"]
        .as_str()
        .unwrap_or_default();
    assert!(!message.contains("abbreviation"), "{message}");
}

#[test]
fn a_client_without_document_changes_gets_the_changes_form_and_the_summary_in_a_message() {
    let ws = Workspace::new(&[]);
    let mut session = Session::start(&ws.root);
    let uri = open_df(&mut session, &ws.path("db/shop.df"), SHOP);
    let at = position(SHOP, "\"CustName\"", 0, 1);
    let answered = rename(&mut session, &uri, at, "ClientName");
    let (files, _) = apply(&answered.answer);
    assert!(text_of(&ws, &files, "db/shop.df").contains("ADD FIELD \"ClientName\""));
    assert!(answered.answer["result"]["changes"].is_object());
    assert!(answered.answer["result"]["changeAnnotations"].is_null());
    let log = answered.log();
    assert!(log.contains("edited the ADD directives in place"), "{log}");
}

#[test]
fn a_field_rename_edits_the_name_that_a_trigger_statement_writes() {
    for trigger in [
        "ON ASSIGN OF shop.customer.CustName DO: END.\n",
        "ON LEAVE OF customer.CustName DO: END.\n",
    ] {
        let ws = Workspace::new(&[("trigger.p", trigger)]);
        let (files, _) = apply(&rename_field(&ws, SHOP, "ClientName").answer);
        assert_eq!(
            text_of(&ws, &files, "trigger.p"),
            trigger.replace("CustName", "ClientName"),
            "{trigger}"
        );
    }
}

/// A bare field of the record that a `FIND` or a join puts in scope is a use of
/// the field, so the rename changes it.
#[test]
fn a_bare_field_is_renamed_with_its_field() {
    let bare = "FIND FIRST customer NO-LOCK WHERE CustNa = \"x\".\nDISPLAY CustName.\n\
        FOR EACH ordhead NO-LOCK, EACH customer NO-LOCK:\nEND.\nDISPLAY CustName.\n";
    let ws = Workspace::new(&[("bare.p", bare)]);
    let mut session = start(&ws);
    let path = ws.path("bare.p");
    session.open(&path, bare);

    let at = position(bare, "CustName", 0, 1);
    // The abbreviated use gets the whole new name.
    let renamed = bare.replace("CustNa =", "FullName =");
    let answered = rename(&mut session, &file_uri(&path), at, "FullName");
    let (files, _) = apply(&answered.answer);
    assert_eq!(files[&path], renamed.replace("CustName", "FullName"));
}

/// A workspace of `dba` and `dbb`, each with its own `acct`, and a session of it.
fn two_databases() -> (Workspace, Session) {
    let config = "[workspace]\nname = \"shop\"\n\
        [workspace.sources]\ninclude_paths = [\".\"]\n\
        [workspace.schema]\nfiles = [\"db/dba.df\", \"db/dbb.df\"]\n\
        [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";
    let ws = Workspace::configured(
        config,
        &[
            ("db/dba.df", TWIN),
            ("db/dbb.df", TWIN),
            ("reads.p", OF_DBA),
            ("uses-include.p", OF_DBB),
            ("inc/name.i", ""),
            ("other.p", ""),
        ],
    );
    let params = json!({"capabilities": capabilities()});
    let (session, _) = Session::launch_with(&ws.root, params, session::Launch::default(), |_| {})
        .await_initialize();
    (ws, session)
}

const TWIN: &str = "ADD TABLE \"acct\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"code\" OF \"acct\" AS character\n  ORDER 10\n\n.\n\
    PSC\ncpstream=UTF-8\n.\n0000000100\n";
const OF_DBA: &str = "FIND FIRST dba.acct NO-LOCK.\nDISPLAY dba.acct.code.\n";
const OF_DBB: &str = "FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.code.\n";

#[test]
fn a_rename_from_the_df_of_one_database_leaves_the_other_database() {
    let (ws, mut session) = two_databases();
    let df = open_df(&mut session, &ws.path("db/dbb.df"), TWIN);
    let at = position(TWIN, "\"code\"", 0, 1);
    let answered = rename(&mut session, &df, at, "kind");
    let (files, edits) = apply(&answered.answer);
    assert_eq!(edits, 2, "{files:?}");
    assert_eq!(
        text_of(&ws, &files, "uses-include.p"),
        OF_DBB.replace("code", "kind")
    );
    assert_eq!(
        text_of(&ws, &files, "db/dbb.df"),
        TWIN.replace("\"code\"", "\"kind\"")
    );
}

#[test]
fn a_use_in_code_prepares_and_renames_the_table_of_its_database() {
    let (ws, mut session) = two_databases();
    session.open(&ws.path("reads.p"), OF_DBA);
    let uri = file_uri(&ws.path("reads.p"));
    let at = position(OF_DBA, "acct", 0, 1);
    let prepared = ask(
        &mut session,
        "textDocument/prepareRename",
        json!({"textDocument": {"uri": uri}, "position": at.clone()}),
    );
    assert_eq!(
        prepared.answer["result"]["placeholder"],
        json!("acct"),
        "{}",
        prepared.answer
    );
    let answered = rename(&mut session, &uri, at, "ledger");
    let (files, _) = apply(&answered.answer);
    assert_eq!(
        text_of(&ws, &files, "reads.p"),
        OF_DBA.replace("acct", "ledger")
    );
    assert_eq!(
        text_of(&ws, &files, "db/dba.df"),
        TWIN.replace("\"acct\"", "\"ledger\"")
    );
    assert!(
        !files.contains_key(&ws.path("db/dbb.df"))
            && !files.contains_key(&ws.path("uses-include.p")),
        "{files:?}"
    );
}

// The workspace pass reads the files of the workspace. A buffer that was never
// saved is none of them, so it gets no edit.
#[test]
fn a_rename_refuses_for_a_buffer_that_is_not_on_disk_and_reads_the_object() {
    let ws = Workspace::new(&[]);
    let mut session = start(&ws);
    // Both names in short, as ABL takes them.
    let fresh = "FOR EACH custom NO-LOCK:\n    DISPLAY CustNa.\nEND.\n";
    session.open(&ws.path("fresh.p"), fresh);
    let reads = ws.path("reads.p");
    session.open(&reads, READS);
    for (line, character, new_name) in [(0, 13, "client"), (1, 19, "FullName")] {
        let answer = session.request(
            "textDocument/rename",
            json!({
                "textDocument": {"uri": file_uri(&reads)},
                "position": {"line": line, "character": character},
                "newName": new_name,
            }),
        );
        let message = answer["error"]["message"]
            .as_str()
            .unwrap_or_else(|| panic!("{new_name} was not refused: {answer}"));
        assert!(
            message.contains("fresh.p is open in the editor and is not on disk"),
            "{message}"
        );
    }
}
