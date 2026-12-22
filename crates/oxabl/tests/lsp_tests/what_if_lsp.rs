//! `oxabl/whatIf` through the real `oxabl lsp`: the findings of the code under
//! a proposed schema, with each file as a URI and each finding as a range in
//! the position encoding of the session.
//!
//! All fixtures are synthetic.

use crate::session;

use serde_json::{Value, json};
use session::{Launch, Session};

const CUSTOMER: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n";

const ORDHEAD: &str = "ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n";

const CONFIG: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n";

/// Reads `CustName`, after a line that the editor can move it by.
const READS_NAME: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
/// Reads the field in an include.
const INCLUDER: &str = "{inc/name.i}\n";
const NAME_I: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
const READS_ORDER: &str = "FIND FIRST ordhead NO-LOCK.\nDISPLAY ordhead.OrdNum.\n";

fn df(parts: &[&str]) -> String {
    format!("{}.\n", parts.concat())
}

fn without_name() -> String {
    CUSTOMER.replace(
        "ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n",
        "",
    )
}

fn started() -> (tempfile::TempDir, Session) {
    let dir = tempfile::Builder::new().prefix("wi-").tempdir().unwrap();
    let write = |name: &str, text: &str| {
        let path = dir.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    };
    write("oxabl.toml", CONFIG);
    write("schema.df", &df(&[CUSTOMER, ORDHEAD]));
    write("src/name.p", READS_NAME);
    write("src/via.p", INCLUDER);
    write("inc/name.i", NAME_I);
    write("src/order.p", READS_ORDER);
    // The session root is canonical; a request names the same spelling.
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let session = Session::start(&root);
    (dir, session)
}

fn dropped_field_request(dir: &tempfile::TempDir) -> Value {
    json!({"files": [{
        "path": oxabl_common::canonical_path(dir.path()).unwrap().join("schema.df").to_string_lossy(),
        "text": df(&[&without_name(), ORDHEAD]),
    }]})
}

fn file_name(uri: &Value) -> String {
    let text = uri.as_str().unwrap_or_else(|| panic!("not a URI: {uri}"));
    text.rsplit('/').next().unwrap().to_string()
}

fn send(session: &mut Session, params: Value) -> u64 {
    let id = session.next_request_id();
    session.send(json!({"jsonrpc": "2.0", "id": id, "method": "oxabl/whatIf", "params": params}));
    id
}

/// A request that holds for `ms` before it asks for the pass: the marker is
/// read from the text of the request, in test builds only.
fn held(ms: u32) -> Value {
    json!({"delta": format!("OXABL-TEST-HOLD:daemon.what-if@{ms}")})
}

#[test]
fn a_dropped_field_answers_with_locations_of_the_new_findings() {
    let (dir, mut session) = started();
    let answer = session.request("oxabl/whatIf", dropped_field_request(&dir));
    assert!(answer.get("error").is_none(), "{answer}");
    let result = &answer["result"];

    let files: Vec<String> = result["files"]
        .as_array()
        .unwrap()
        .iter()
        .map(|file| file_name(&file["uri"]))
        .collect();
    // The two readers of the field are analysed; the other table's is not.
    assert!(files.contains(&"name.p".to_string()), "{result:#}");
    assert!(files.contains(&"via.p".to_string()), "{result:#}");
    assert!(!files.contains(&"order.p".to_string()), "{result:#}");

    let name = result["files"]
        .as_array()
        .unwrap()
        .iter()
        .find(|file| file_name(&file["uri"]) == "name.p")
        .unwrap();
    let finding = &name["added"][0];
    assert_eq!(finding["code"], json!("LINT0003"), "{name:#}");
    assert!(finding.get("span").is_none(), "{finding}");
    // The finding is on the second line, at the field name.
    assert_eq!(finding["range"]["start"]["line"], json!(1), "{finding}");
    assert!(
        finding.get("uri").is_none(),
        "a finding in the root has no uri"
    );

    // The reader through an include has its finding in the include's text.
    let via = result["files"]
        .as_array()
        .unwrap()
        .iter()
        .find(|file| file_name(&file["uri"]) == "via.p")
        .unwrap();
    let in_include = via["added"]
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row.get("uri").is_some())
        .unwrap_or_else(|| panic!("a finding in the include: {via:#}"));
    assert_eq!(file_name(&in_include["uri"]), "name.i");
    assert_eq!(in_include["range"]["start"]["line"], json!(1));

    // The schema of the answer is the current one.
    assert_eq!(result["schema"]["loaded"], json!(true));
    assert_eq!(result["schema"]["table_count"], json!(2));
    assert!(result["notAnalysed"].as_array().unwrap().is_empty());
}

#[test]
fn a_workspace_with_no_schema_answers_an_error_that_says_so() {
    let dir = tempfile::Builder::new().prefix("wi-").tempdir().unwrap();
    std::fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    )
    .unwrap();
    std::fs::write(dir.path().join("a.p"), "MESSAGE \"x\".\n").unwrap();
    let mut session = Session::start(dir.path());
    let answer = session.request("oxabl/whatIf", json!({}));
    assert_eq!(answer["error"]["code"], json!(-32803), "{answer}");
    assert!(
        answer["error"]["message"]
            .as_str()
            .unwrap()
            .contains("no schema is loaded"),
        "{answer}"
    );
}

#[test]
fn a_second_request_while_one_runs_is_refused_and_the_first_is_not_hurt() {
    let (dir, mut session) = started();
    let first = send(&mut session, held(2000));
    let second = send(&mut session, dropped_field_request(&dir));
    let refused = session.wait_for(|m| m["id"] == json!(second));
    assert_eq!(refused["error"]["code"], json!(-32803), "{refused}");
    assert!(
        refused["error"]["message"]
            .as_str()
            .unwrap()
            .contains("what-if request already"),
        "{refused}"
    );
    // The held request ends on its own, on its text: that is no schema, which
    // is another failure than the refusal.
    let ended = session.wait_for(|m| m["id"] == json!(first));
    let message = ended["error"]["message"].as_str().unwrap();
    assert!(message.contains("does not load"), "{ended}");

    // The place is free again.
    let after = session.request("oxabl/whatIf", dropped_field_request(&dir));
    assert!(after.get("error").is_none(), "{after}");
}

#[test]
fn a_cancelled_request_answers_request_cancelled() {
    let (_dir, mut session) = started();
    let id = send(&mut session, held(2000));
    std::thread::sleep(std::time::Duration::from_millis(300));
    session.send(json!({"jsonrpc": "2.0", "method": "$/cancelRequest", "params": {"id": id}}));
    let answer = session.wait_for(|m| m["id"] == json!(id));
    assert_eq!(answer["error"]["code"], json!(-32800), "{answer}");
}

#[test]
fn a_bad_request_is_invalid_params() {
    let (_dir, mut session) = started();
    let answer = session.request("oxabl/whatIf", json!({"files": [{"path": 3}]}));
    assert_eq!(answer["error"]["code"], json!(-32602), "{answer}");
}

// Two databases.

/// A table with the integer field `field`.
fn one_field(table: &str, field: &str) -> String {
    format!("ADD TABLE \"{table}\"\n\nADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n")
}

const SEQAB: &str = "ADD SEQUENCE \"seqab\"\n  INITIAL 1\n  INCREMENT 1\n\n";

fn dba_text() -> String {
    let tables = [one_field("acct", "ka"), one_field("custx", "a")].concat();
    format!("{SEQAB}{tables}")
}

fn dbb_text() -> String {
    [one_field("acct", "kb"), one_field("custy", "b")].concat()
}

/// Two databases that both hold `acct`, with one program for each name.
fn started_two() -> (tempfile::TempDir, Session) {
    let dir = tempfile::Builder::new().prefix("wi-").tempdir().unwrap();
    let write = |name: &str, text: &str| {
        std::fs::write(dir.path().join(name), text).unwrap();
    };
    write(
        "oxabl.toml",
        "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
         [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n",
    );
    write("dba.df", &dba_text());
    write("dbb.df", &dbb_text());
    write("ka.p", "FIND FIRST dba.acct.\nDISPLAY dba.acct.ka.\n");
    write("kb.p", "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.kb.\n");
    write("custa.p", "FIND FIRST dba.cust.\n");
    write("custb.p", "FIND FIRST dbb.cust.\n");
    write("seq.p", "MESSAGE NEXT-VALUE(seqab).\n");
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let launch = Launch {
        env: &[("OXABL_TEST_MULTI_DATABASE", "1")],
        ..Launch::default()
    };
    let capabilities = json!({"capabilities": {}});
    let (session, _) = Session::launch_with(&root, capabilities, launch, |_| {}).await_initialize();
    (dir, session)
}

/// The names of the files that were compared, sorted.
fn compared_of(result: &Value) -> Vec<String> {
    let files = result["files"].as_array().unwrap().iter();
    let mut names: Vec<String> = files.map(|file| file_name(&file["uri"])).collect();
    names.sort();
    names
}

fn changes(result: &Value) -> Vec<(String, String)> {
    let text = |value: &Value| value.as_str().unwrap().to_string();
    let rows = result["changes"].as_array().unwrap().iter();
    rows.map(|row| (text(&row["name"]), text(&row["change"])))
        .collect()
}

fn answered(session: &mut Session, params: Value) -> Value {
    let answer = session.request("oxabl/whatIf", params);
    assert!(answer.get("error").is_none(), "{answer}");
    answer["result"].clone()
}

#[test]
fn a_delta_changes_the_databases_that_it_names_and_no_other() {
    let (_dir, mut session) = started_two();
    // A diff of the joined schemas would pair `dba.acct` with `dbb.acct`.
    let result = answered(
        &mut session,
        json!({"delta": "DROP FIELD \"kb\" OF \"acct\"\n", "deltaDatabases": ["DBB"]}),
    );
    let dropped = ("dbb.acct.kb".to_string(), "removed".to_string());
    assert_eq!(changes(&result), [dropped], "{result:#}");
    let compared = compared_of(&result);
    assert!(compared.contains(&"kb.p".to_string()), "{result:#}");
    assert!(!compared.contains(&"ka.p".to_string()), "{result:#}");

    // A table that only the uses of `dbb`'s name can mean.
    let result = answered(
        &mut session,
        json!({"delta": one_field("custz", "z"), "deltaDatabases": ["dbb"]}),
    );
    assert_eq!(compared_of(&result), ["custb.p"], "{result:#}");

    // `seqab` of `dbb` makes the unqualified name of `dba` ambiguous.
    let result = answered(
        &mut session,
        json!({"delta": SEQAB, "deltaDatabases": ["dbb"]}),
    );
    assert_eq!(compared_of(&result), ["seq.p"], "{result:#}");
    let added = &result["files"][0]["added"];
    assert!(!added.as_array().unwrap().is_empty(), "{result:#}");
}

#[test]
fn a_new_text_of_a_configured_file_needs_no_database_and_a_delta_does() {
    let (dir, mut session) = started_two();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let result = answered(
        &mut session,
        json!({"files": [{
            "path": root.join("dbb.df").to_string_lossy(),
            "text": one_field("custy", "b"),
        }]}),
    );
    assert!(
        changes(&result).contains(&("dbb.acct".to_string(), "removed".to_string())),
        "{result:#}"
    );
    assert!(compared_of(&result).contains(&"kb.p".to_string()));
    assert!(!compared_of(&result).contains(&"ka.p".to_string()));

    for (params, message) in [
        (json!({"delta": SEQAB}), "name the databases"),
        (
            json!({"delta": SEQAB, "deltaDatabases": ["dbc"]}),
            "no database `dbc`",
        ),
    ] {
        let answer = session.request("oxabl/whatIf", params);
        assert_eq!(answer["error"]["code"], json!(-32602), "{answer}");
        let got = answer["error"]["message"].as_str().unwrap();
        assert!(got.contains(message), "{answer}");
    }
}

#[test]
fn a_change_of_a_shared_file_reaches_the_uses_of_each_of_its_databases() {
    let dir = tempfile::Builder::new().prefix("wi-").tempdir().unwrap();
    let write = |name: &str, text: &str| {
        std::fs::write(dir.path().join(name), text).unwrap();
    };
    write(
        "oxabl.toml",
        "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
         [workspace.schema]\nfiles = [\"app.df\"]\n\
         [workspace.schema.database]\n\"app.df\" = [\"live\", \"archive\"]\n\
         [workspace.preprocessor]\ndatabases = [\"live\", \"archive\"]\n",
    );
    write("app.df", &one_field("acct", "ka"));
    write("live.p", "FIND FIRST live.acct.\nDISPLAY live.acct.ka.\n");
    write(
        "arch.p",
        "FIND FIRST archive.acct.\nDISPLAY archive.acct.ka.\n",
    );
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let launch = Launch {
        env: &[("OXABL_TEST_MULTI_DATABASE", "1")],
        ..Launch::default()
    };
    let capabilities = json!({"capabilities": {}});
    let (mut session, _) =
        Session::launch_with(&root, capabilities, launch, |_| {}).await_initialize();
    for params in [
        json!({"files": [{
            "path": root.join("app.df").to_string_lossy(),
            "text": one_field("acct", "kz"),
        }]}),
        json!({
            "delta": "DROP FIELD \"ka\" OF \"acct\"\n",
            "deltaDatabases": ["live", "archive"],
        }),
    ] {
        let result = answered(&mut session, params);
        let changed = changes(&result);
        for name in ["live.acct.ka", "archive.acct.ka"] {
            let dropped = (name.to_string(), "removed".to_string());
            assert!(changed.contains(&dropped), "{result:#}");
        }
        assert_eq!(compared_of(&result), ["arch.p", "live.p"], "{result:#}");
    }
}
