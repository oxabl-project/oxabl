//! `oxabl/whatIf` through the real `oxabl lsp`: the findings of the code under
//! a proposed schema, with each file as a URI and each finding as a range in
//! the position encoding of the session.
//!
//! All fixtures are synthetic.

use crate::session;

use serde_json::{Value, json};
use session::Session;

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
