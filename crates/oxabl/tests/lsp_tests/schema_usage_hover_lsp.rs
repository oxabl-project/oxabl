//! The hover of a table or a field shows how the last workspace pass uses it,
//! in ABL code and in a `.df` document (`docs/design/schema-usage.md`, "In the
//! editor"). The line comes from the usage that a client asked for: a session
//! that never asked has no line.
//!
//! All fixtures are synthetic.

use crate::session;

use std::path::{Path, PathBuf};

use serde_json::{Value, json};
use session::{Launch, Session, file_uri};

const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 30\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n.\n";

const CONFIG: &str = "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n";

const READER: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
const WRITER: &str = "FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustName = \"x\".\n";

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

fn workspace() -> Workspace {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    for (name, text) in [
        ("oxabl.toml", CONFIG),
        ("schema.df", DF),
        ("reader.p", READER),
        ("writer.p", WRITER),
    ] {
        std::fs::write(root.join(name), text).unwrap();
    }
    Workspace { _dir: dir, root }
}

fn open(session: &mut Session, path: &Path, language: &str, text: &str) -> String {
    let uri = file_uri(path);
    session.send(json!({
        "jsonrpc": "2.0", "method": "textDocument/didOpen",
        "params": {"textDocument": {
            "uri": uri, "languageId": language, "version": 1, "text": text
        }}
    }));
    uri
}

/// The position `shift` columns into the first `needle` of `text`.
fn position(text: &str, needle: &str, shift: usize) -> Value {
    let start = text.find(needle).unwrap_or_else(|| panic!("no {needle:?}"));
    let line = text[..start].matches('\n').count();
    let column = text[..start].rsplit('\n').next().unwrap().chars().count() + shift;
    json!({"line": line, "character": column})
}

fn hover(session: &mut Session, uri: &str, at: Value) -> String {
    let answer = session.request(
        "textDocument/hover",
        json!({"textDocument": {"uri": uri}, "position": at}),
    );
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"]["contents"]["value"]
        .as_str()
        .unwrap_or_else(|| panic!("no hover: {answer}"))
        .to_string()
}

fn ask_usage(session: &mut Session) {
    let answer = session.request("oxabl/tableUsage", json!({"table": "customer"}));
    assert!(answer.get("error").is_none(), "{answer}");
}

const FIELD_LINE: &str = "Used in 2 units: 1 read, 1 write (last workspace pass)";

#[test]
fn a_field_has_no_usage_line_until_a_client_asked_for_the_usage() {
    let ws = workspace();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws.root.join("reader.p"), "abl", READER);
    let at = position(READER, "CustName", 2);
    let before = hover(&mut session, &uri, at.clone());
    assert!(before.contains("FIELD customer.CustName"), "{before}");
    assert!(!before.contains("Used in"), "{before}");
    assert!(!before.contains("workspace pass"), "{before}");

    ask_usage(&mut session);
    let after = hover(&mut session, &uri, at);
    assert!(after.contains("FIELD customer.CustName"), "{after}");
    assert!(after.ends_with(FIELD_LINE), "{after}");
}

#[test]
fn a_table_has_the_units_that_touch_it() {
    let ws = workspace();
    let mut session = Session::start(&ws.root);
    ask_usage(&mut session);
    let uri = open(&mut session, &ws.root.join("reader.p"), "abl", READER);
    let text = hover(&mut session, &uri, position(READER, "customer", 2));
    assert!(text.contains("TABLE customer"), "{text}");
    // Both units read the table, and one of them writes a field.
    assert!(
        text.ends_with("Used in 2 units: 2 read, 1 write (last workspace pass)"),
        "{text}"
    );
}

#[test]
fn a_field_that_no_unit_names_says_so() {
    let ws = workspace();
    let mut session = Session::start(&ws.root);
    ask_usage(&mut session);
    let uri = open(
        &mut session,
        &ws.root.join("reader.p"),
        "abl",
        "DISPLAY customer.Region.\n",
    );
    let text = hover(
        &mut session,
        &uri,
        position("DISPLAY customer.Region.\n", "Region", 2),
    );
    assert!(
        text.ends_with("No use found in the last workspace pass"),
        "{text}"
    );
}

#[test]
fn the_hover_of_a_name_in_a_df_document_has_the_same_line() {
    let ws = workspace();
    let mut session = Session::start(&ws.root);
    ask_usage(&mut session);
    let uri = open(&mut session, &ws.root.join("schema.df"), "df", DF);
    // The first publication says the lint of the document ended.
    session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == json!(uri)
    });
    let field = hover(&mut session, &uri, position(DF, "\"CustName\"", 2));
    assert!(field.contains("FIELD customer.CustName"), "{field}");
    assert!(field.ends_with(FIELD_LINE), "{field}");
    let table = hover(&mut session, &uri, position(DF, "\"customer\"", 2));
    assert!(
        table.ends_with("Used in 2 units: 2 read, 1 write (last workspace pass)"),
        "{table}"
    );
    // An index has no such line.
    let index = hover(
        &mut session,
        &uri,
        position(DF, "ADD INDEX \"CustNum\"", 12),
    );
    assert!(!index.contains("workspace pass"), "{index}");
}

#[test]
fn a_hover_never_waits_for_the_build_of_the_usage_index() {
    // The build of the index of a pass is held for 6 s. The hover of ABL code
    // answers at once while it runs, with no usage line, and a hover after the
    // build has the line.
    let ws = workspace();
    std::fs::write(
        ws.root.join("oxabl-relations.toml"),
        "# OXABL-TEST-HOLD:daemon.usage-index@6000\n",
    )
    .unwrap();
    let mut session = Session::start(&ws.root);
    let uri = open(&mut session, &ws.root.join("reader.p"), "abl", READER);
    let at = position(READER, "CustName", 2);
    // The first usage request makes the pass keep its rows; the answer comes
    // after the held build, and the test does not wait for it.
    let id = session.next_request_id();
    session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "oxabl/tableUsage",
        "params": {"table": "customer"}
    }));
    // Hover while the pass ends and the build starts: no hover may wait.
    let started = std::time::Instant::now();
    let mut hovers = 0;
    while started.elapsed() < std::time::Duration::from_millis(2500) {
        let asked = std::time::Instant::now();
        let text = hover(&mut session, &uri, at.clone());
        let took = asked.elapsed();
        assert!(
            took < std::time::Duration::from_millis(2000),
            "a hover waited {took:?} for the build of the index"
        );
        assert!(text.contains("FIELD customer.CustName"), "{text}");
        hovers += 1;
        std::thread::sleep(std::time::Duration::from_millis(20));
    }
    assert!(hovers > 5, "{hovers}");
    // After the build, the line is there.
    let limit = std::time::Instant::now() + std::time::Duration::from_secs(30);
    loop {
        let text = hover(&mut session, &uri, at.clone());
        if text.ends_with(FIELD_LINE) {
            break;
        }
        assert!(std::time::Instant::now() < limit, "no usage line: {text}");
        std::thread::sleep(std::time::Duration::from_millis(100));
    }
}

#[test]
fn a_hover_of_a_df_document_never_waits_for_the_build_of_the_usage_index() {
    // The build of the index is held. The `.df` hover runs on the loop of the
    // server: it must answer, with no usage line, before the usage request
    // that the held build keeps waiting has an answer, and so must a request
    // of an ABL document.
    let ws = workspace();
    std::fs::write(
        ws.root.join("oxabl-relations.toml"),
        "# OXABL-TEST-HOLD:daemon.usage-index@6000\n",
    )
    .unwrap();
    let mut session = Session::start(&ws.root);
    let df_uri = open(&mut session, &ws.root.join("schema.df"), "df", DF);
    let abl_uri = open(&mut session, &ws.root.join("reader.p"), "abl", READER);
    session.wait_for(|m| {
        m["method"] == "textDocument/publishDiagnostics" && m["params"]["uri"] == json!(df_uri)
    });
    let usage_id = session.next_request_id();
    session.send(json!({
        "jsonrpc": "2.0", "id": usage_id, "method": "oxabl/tableUsage",
        "params": {"table": "customer"}
    }));
    // The build of the index is on, and the hold has not ended.
    let limit = std::time::Instant::now() + std::time::Duration::from_secs(30);
    while !session.stderr().contains("usage index build held") {
        assert!(std::time::Instant::now() < limit, "no build started");
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    let mut usage_answered = false;
    for (uri, at, wanted) in [
        (
            &df_uri,
            position(DF, "\"CustName\"", 2),
            "FIELD customer.CustName",
        ),
        (&df_uri, position(DF, "\"customer\"", 2), "customer"),
        (
            &abl_uri,
            position(READER, "CustName", 2),
            "FIELD customer.CustName",
        ),
    ] {
        let id = session.next_request_id();
        session.send(json!({
            "jsonrpc": "2.0", "id": id, "method": "textDocument/hover",
            "params": {"textDocument": {"uri": uri}, "position": at}
        }));
        let answer = session.wait_for(|m| {
            usage_answered |= m["id"] == json!(usage_id);
            m["id"] == json!(id)
        });
        let text = answer["result"]["contents"]["value"].as_str().unwrap_or("");
        assert!(text.contains(wanted), "{answer}");
        assert!(!text.contains("Used in"), "{text}");
        assert!(
            !usage_answered,
            "a hover answered only after the held build of the index ended"
        );
    }
    // The answer of the held request comes when the build ends, and the line
    // is there after it.
    let answer = session.wait_for(|m| m["id"] == json!(usage_id));
    assert!(answer.get("error").is_none(), "{answer}");
    let text = hover(&mut session, &df_uri, position(DF, "\"CustName\"", 2));
    assert!(text.ends_with(FIELD_LINE), "{text}");
}

/// `acct` is in `dba` and in `dbb`, `onlya` in `dba` only, and `dba` has a
/// table with the name of the other database.
const TWO_CONFIG: &str = "[workspace]\nname = \"p\"\n\
    [workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"db/dba.df\", \"db/dbb.df\"]\n\
    [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n";

const TWO_DBA: &str = "ADD TABLE \"acct\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"kb\" OF \"acct\" AS integer\n\n\
    ADD TABLE \"onlya\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"ka\" OF \"onlya\" AS integer\n\n\
    ADD TABLE \"dbb\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"acct\" OF \"dbb\" AS integer\n\n";

const TWO_DBB: &str = "ADD TABLE \"acct\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"kb\" OF \"acct\" AS integer\n\n";

/// One unit reads `dba.acct`, and two units use `dbb.acct`.
const IN_DBA: &str = "DEFINE BUFFER bOne FOR dba.acct.\n\
    FIND FIRST dba.acct NO-LOCK.\nDISPLAY dba.acct.kb bOne.kb.\n";
const IN_DBB: &str = "DEFINE BUFFER bTwo FOR dbb.acct.\n\
    FIND FIRST dbb.acct NO-LOCK.\nDISPLAY dbb.acct.kb bTwo.kb.\n";
const WRITES_DBB: &str = "FIND FIRST dbb.acct EXCLUSIVE-LOCK.\ndbb.acct.kb = 1.\n";

fn two_databases(config: &str, units: &[(&str, &str)]) -> (Session, Workspace) {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let files = [
        ("oxabl.toml", config),
        ("db/dba.df", TWO_DBA),
        ("db/dbb.df", TWO_DBB),
    ];
    for (name, text) in files.iter().chain(units) {
        let path = root.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    let launch = Launch {
        env: &[("OXABL_TEST_MULTI_DATABASE", "1")],
        ..Launch::default()
    };
    let params = json!({"capabilities": {}});
    let (session, _) = Session::launch_with(&root, params, launch, |_| {}).await_initialize();
    (session, Workspace { _dir: dir, root })
}

/// The hover `shift` columns into the first `needle` of the unit `name`.
fn hover_in(
    session: &mut Session,
    ws: &Workspace,
    name: &str,
    text: &str,
    needle: &str,
    shift: usize,
) -> String {
    let uri = open(session, &ws.root.join(name), "abl", text);
    hover(session, &uri, position(text, needle, shift))
}

#[test]
fn a_hover_counts_the_use_of_the_table_of_its_database() {
    let units = [("a.p", IN_DBA), ("b.p", IN_DBB), ("c.p", WRITES_DBB)];
    let (mut session, ws) = two_databases(TWO_CONFIG, &units);
    let answer = session.request("oxabl/tableUsage", json!({"table": "dbb.acct"}));
    assert!(answer.get("error").is_none(), "{answer}");

    // The field, through the table and through a buffer of it.
    for (needle, shift) in [("dbb.acct.kb", 9), ("bTwo.kb", 5)] {
        let text = hover_in(&mut session, &ws, "b.p", IN_DBB, needle, shift);
        assert!(text.contains("FIELD dbb.acct.kb"), "`{needle}`: {text}");
        assert!(
            text.ends_with("Used in 2 units: 1 read, 1 write (last workspace pass)"),
            "`{needle}`: {text}"
        );
    }
    let text = hover_in(&mut session, &ws, "b.p", IN_DBB, "dbb.acct NO-LOCK", 4);
    assert!(text.contains("TABLE dbb.acct"), "{text}");
    assert!(text.contains("Database table, dbb"), "{text}");
    assert!(
        text.ends_with("Used in 2 units: 2 read, 1 write (last workspace pass)"),
        "{text}"
    );

    for (needle, shift, title) in [
        ("dba.acct NO-LOCK", 4, "TABLE dba.acct"),
        ("dba.acct.kb", 9, "FIELD dba.acct.kb"),
    ] {
        let text = hover_in(&mut session, &ws, "a.p", IN_DBA, needle, shift);
        assert!(text.contains(title), "`{needle}`: {text}");
        assert!(
            text.ends_with("Used in 1 unit: 1 read, 0 write (last workspace pass)"),
            "`{needle}`: {text}"
        );
    }
}

#[test]
fn a_hover_of_an_ambiguous_name_shows_each_candidate() {
    let text = "FIND FIRST acct NO-LOCK.\nDISPLAY acct.kb.\n";
    let (mut session, ws) = two_databases(TWO_CONFIG, &[("both.p", text)]);
    let table = hover_in(&mut session, &ws, "both.p", text, "acct", 1);
    let field = hover_in(&mut session, &ws, "both.p", text, "kb", 0);
    for (found, titles) in [
        (&table, ["TABLE dba.acct", "TABLE dbb.acct"]),
        (&field, ["FIELD dba.acct.kb", "FIELD dbb.acct.kb"]),
    ] {
        for title in titles {
            assert!(found.contains(title), "no {title}: {found}");
        }
        assert!(found.ends_with("ambiguous: compile error 425"), "{found}");
    }
}

#[test]
fn a_hover_of_a_name_that_an_unknown_database_could_hold_says_so() {
    let text = "FIND FIRST onlya NO-LOCK.\nDISPLAY onlya.ka.\n";
    let config = TWO_CONFIG.replace("\"dbb\"]\n", "\"dbb\", \"audit\"]\n");
    let (mut session, ws) = two_databases(&config, &[("one.p", text)]);
    for (needle, shift, title) in [
        ("onlya", 1, "TABLE dba.onlya"),
        ("ka", 0, "FIELD dba.onlya.ka"),
    ] {
        let found = hover_in(&mut session, &ws, "one.p", text, needle, shift);
        assert!(found.contains(title), "`{needle}`: {found}");
        assert!(found.contains("Not certain"), "`{needle}`: {found}");
    }
}

/// A name after a colon is a member of the handle of the record, also when it
/// is the name of a field of each table that the record name could mean.
#[test]
fn a_member_after_a_colon_of_an_ambiguous_name_is_no_field() {
    let text = "DISPLAY acct:kb.\nDISPLAY acct.kb.\n";
    let (mut session, ws) = two_databases(TWO_CONFIG, &[("member.p", text)]);
    let uri = open(&mut session, &ws.root.join("member.p"), "abl", text);
    for (needle, shift, is_field) in [("acct:kb", 5, false), ("acct.kb", 5, true)] {
        let at = position(text, needle, shift);
        let shown = session.request(
            "textDocument/hover",
            json!({"textDocument": {"uri": uri}, "position": at}),
        );
        let found = shown["result"]["contents"]["value"].as_str().unwrap_or("");
        assert_eq!(
            found.contains("FIELD dba.acct.kb"),
            is_field,
            "`{needle}`: {found}"
        );
        let answer = session.request(
            "textDocument/definition",
            json!({"textDocument": {"uri": uri}, "position": at}),
        );
        let places = answer["result"].as_array().map_or(0, Vec::len);
        assert_eq!(places > 0, is_field, "`{needle}`: {answer}");
    }
}
