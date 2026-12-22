//! `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage` through the
//! real `oxabl lsp`: where the workspace reads and writes a table, a field and
//! the indexes of a table, with each place as a location in the position
//! encoding of the session.
//!
//! All fixtures are synthetic.

use crate::session;

use serde_json::{Value, json};
use session::{Launch, Session, file_uri};

const DF: &str = "ADD TABLE \"customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"CustName\" OF \"customer\" AS character\n  ORDER 20\n\n\
    ADD FIELD \"Region\" OF \"customer\" AS character\n  ORDER 30\n\n\
    ADD INDEX \"CustNum\" ON \"customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n\
    ADD INDEX \"Region\" ON \"customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD INDEX \"CustNumRegion\" ON \"customer\"\n  AREA \"Data\"\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n  INDEX-FIELD \"Region\" ASCENDING\n\n\
    ADD TABLE \"ordhead\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrdNum\" ON \"ordhead\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrdNum\" ASCENDING\n\n.\n";

const CONFIG: &str = "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
    [workspace.schema]\nfiles = [\"schema.df\"]\n";

const A: &str = "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n\
    FOR EACH customer NO-LOCK BY customer.Region:\nEND.\n\
    FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustNa = \"x\".\n";
const B: &str = "{inc/rd.i}\n";
const RD: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Region.\n";
const C: &str = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
    h:QUERY-PREPARE(\"FOR EACH customer\").\n";
const D: &str = "FOR EACH customer NO-LOCK:\nEND.\n";

fn workspace(prefix: &str, with_schema: bool) -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix(prefix).tempdir().unwrap();
    let write = |name: &str, text: &str| {
        let path = dir.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    };
    write(
        "oxabl.toml",
        if with_schema {
            CONFIG
        } else {
            "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n"
        },
    );
    if with_schema {
        write("schema.df", DF);
    }
    write("src/a.p", A);
    write("src/b.p", B);
    write("inc/rd.i", RD);
    write("src/c.p", C);
    write("src/d.p", D);
    dir
}

fn started() -> (tempfile::TempDir, Session) {
    let dir = workspace("us-", true);
    let session = Session::start(dir.path());
    (dir, session)
}

#[track_caller]
fn ok(session: &mut Session, method: &str, params: Value) -> Value {
    let answer = session.request(method, params);
    assert!(answer.get("error").is_none(), "{method}: {answer}");
    answer["result"].clone()
}

/// The file name of a `file:` URI.
fn file_name(uri: &Value) -> String {
    let text = uri.as_str().unwrap_or_else(|| panic!("not a URI: {uri}"));
    text.rsplit('/').next().unwrap().to_string()
}

fn unit_files(answer: &Value) -> Vec<String> {
    answer["units"]
        .as_array()
        .unwrap()
        .iter()
        .map(|unit| file_name(&unit["rootUri"]))
        .collect()
}

#[test]
fn the_server_says_that_it_answers_usage_requests() {
    let (_dir, session) = started();
    let experimental = &session.initialized["result"]["capabilities"]["experimental"];
    assert_eq!(experimental["schemaUsage"], json!(true), "{experimental}");
    // The other experimental capabilities are still there.
    assert_eq!(experimental["dfDocuments"], json!(true), "{experimental}");
}

#[test]
fn the_table_answer_names_each_unit_with_its_statements_and_places() {
    let (dir, mut session) = started();
    let answer = ok(
        &mut session,
        "oxabl/tableUsage",
        json!({"table": "customer"}),
    );
    assert_eq!(answer["table"], json!("customer"), "{answer:#}");
    assert_eq!(unit_files(&answer), ["a.p", "b.p", "d.p"], "{answer:#}");

    let a = &answer["units"][0];
    assert_eq!(a["unit"], json!("main"));
    let first = &a["effects"][0];
    assert_eq!(first["operation"], json!("read"));
    assert_eq!(first["lock"], json!("no-lock"));
    assert_eq!(first["read"], json!("find"));
    assert_eq!(first["shape"], json!("once"));
    assert_eq!(first["access"]["index"], json!("CustNum"));
    assert_eq!(first["access"]["reason"], json!("unique-equality"));
    assert_eq!(
        first["location"]["uri"],
        json!(file_uri(&dir.path().join("src/a.p")))
    );
    assert_eq!(
        first["location"]["range"]["start"],
        json!({"line": 0, "character": 0})
    );
    assert_eq!(first["include"], json!(false));

    // The statement of `b.p` is written in the include file.
    let b = &answer["units"][1]["effects"][0];
    assert_eq!(b["include"], json!(true), "{b:#}");
    assert_eq!(
        b["location"]["uri"],
        json!(file_uri(&dir.path().join("inc/rd.i")))
    );

    // The dynamic query of `c.p` is no use: it is a gap.
    let unknown = answer["unknowns"].as_array().unwrap();
    assert_eq!(unknown.len(), 1, "{answer:#}");
    assert_eq!(file_name(&unknown[0]["rootUri"]), "c.p");
    assert_eq!(unknown[0]["reason"], json!("dynamic"));
}

#[test]
fn a_table_name_resolves_as_the_schema_does() {
    let (_dir, mut session) = started();
    let prefix = ok(&mut session, "oxabl/tableUsage", json!({"table": "CUST"}));
    assert_eq!(prefix["table"], json!("customer"));
    let none = ok(&mut session, "oxabl/tableUsage", json!({"table": "nosuch"}));
    assert_eq!(none["table"], Value::Null);
    assert_eq!(none["units"], json!([]));
}

#[test]
fn a_page_has_a_cursor_that_a_new_pass_makes_stale() {
    let (dir, mut session) = started();
    let first = ok(
        &mut session,
        "oxabl/tableUsage",
        json!({"table": "customer", "limit": 1}),
    );
    assert_eq!(unit_files(&first), ["a.p"]);
    let cursor = first["next"]
        .as_str()
        .expect("more units follow")
        .to_string();
    let second = ok(
        &mut session,
        "oxabl/tableUsage",
        json!({"table": "customer", "limit": 1, "cursor": cursor}),
    );
    assert_eq!(unit_files(&second), ["b.p"], "{second:#}");

    // An edit of `a.p`, saved: the pass is another one.
    let a = dir.path().join("src/a.p");
    std::fs::write(&a, "FIND FIRST customer NO-LOCK.\n").unwrap();
    session.open(&a, "FIND FIRST customer NO-LOCK.\n");
    session.send(json!({
        "jsonrpc": "2.0", "method": "workspace/didChangeWatchedFiles",
        "params": {"changes": [{"uri": file_uri(&a), "type": 2}]}
    }));
    let stale = session.request(
        "oxabl/tableUsage",
        json!({"table": "customer", "limit": 1, "cursor": cursor}),
    );
    assert_eq!(stale["error"]["code"], json!(-32801), "{stale}");
    let again = ok(
        &mut session,
        "oxabl/tableUsage",
        json!({"table": "customer", "limit": 1}),
    );
    assert!(again["next"].is_string(), "{again:#}");
}

#[test]
fn the_field_answer_has_the_abbreviated_write_and_the_use_in_the_include() {
    let (dir, mut session) = started();
    let name = ok(
        &mut session,
        "oxabl/fieldUsage",
        json!({"table": "customer", "field": "CustName"}),
    );
    assert_eq!(name["field"], json!("CustName"));
    let rows = name["rows"].as_array().unwrap();
    assert_eq!(rows.len(), 1, "{name:#}");
    assert_eq!(rows[0]["abbreviated"], json!(true));
    assert_eq!(rows[0]["written"], json!("CustNa"));
    assert_eq!(rows[0]["write"], json!(true));
    // `customer.CustNa` is on line 5 of `a.p`, after `customer.`.
    assert_eq!(
        rows[0]["location"]["range"]["start"],
        json!({"line": 4, "character": 9})
    );
    assert_eq!(
        rows[0]["location"]["range"]["end"],
        json!({"line": 4, "character": 15})
    );

    let region = ok(
        &mut session,
        "oxabl/fieldUsage",
        json!({"table": "customer", "field": "Region"}),
    );
    let rows = region["rows"].as_array().unwrap();
    assert_eq!(rows.len(), 2, "{region:#}");
    assert_eq!(rows[1]["include"], json!(true));
    assert_eq!(
        rows[1]["location"]["uri"],
        json!(file_uri(&dir.path().join("inc/rd.i")))
    );
    // A dynamic query can use any field: the gap names `c.p`.
    let gaps = region["gaps"].as_array().unwrap();
    assert!(
        gaps.iter().any(|gap| gap.as_str().unwrap().contains("c.p")),
        "{region:#}"
    );
}

#[test]
fn the_index_answer_counts_searches_and_lists_the_unknown_ones_apart() {
    let (_dir, mut session) = started();
    let answer = ok(
        &mut session,
        "oxabl/indexUsage",
        json!({"table": "customer"}),
    );
    let indexes = answer["indexes"].as_array().unwrap();
    let row = |name: &str| {
        indexes
            .iter()
            .find(|row| row["name"] == json!(name))
            .unwrap_or_else(|| panic!("no index {name}: {answer:#}"))
    };
    assert_eq!(row("CustNum")["searches"], json!(4), "{answer:#}");
    assert_eq!(row("Region")["searches"], json!(1));
    // `c.p` holds a dynamic query that can have chosen it: not known unused.
    assert_eq!(row("CustNumRegion")["unused"], json!(false));
    assert_eq!(row("CustNumRegion")["useUnknown"], json!(true));
    assert_eq!(row("CustNum")["useUnknown"], json!(false));
    // `CustNum` is unique and a prefix of `CustNumRegion`: DF008 keeps both.
    assert!(indexes.iter().all(|row| row["redundantTo"].is_null()));
    let whole_in_d = answer["searches"].as_array().unwrap().iter().any(|search| {
        file_name(&search["rootUri"]) == "d.p" && search["access"]["whole"] == json!(true)
    });
    assert!(whole_in_d, "{answer:#}");
    let unknown = answer["unknown"].as_array().unwrap();
    assert!(
        unknown
            .iter()
            .any(|search| file_name(&search["rootUri"]) == "c.p"),
        "{answer:#}"
    );
}

#[test]
fn a_workspace_with_no_schema_answers_an_error_that_says_so() {
    let dir = workspace("us-", false);
    let mut session = Session::start(dir.path());
    let answer = session.request("oxabl/tableUsage", json!({"table": "customer"}));
    assert_eq!(answer["error"]["code"], json!(-32803), "{answer}");
    let message = answer["error"]["message"].as_str().unwrap();
    assert!(message.contains("no schema is loaded"), "{answer}");
}

#[test]
fn a_bad_request_is_invalid_params() {
    let (_dir, mut session) = started();
    let answer = session.request("oxabl/fieldUsage", json!({"table": "customer"}));
    assert_eq!(answer["error"]["code"], json!(-32602), "{answer}");
}

/// A request that holds for `ms` before it asks for the pass: the marker is
/// read from the text of the request, in test builds only. The request then
/// fails on its cursor.
fn held(ms: u32) -> Value {
    json!({"table": "customer", "cursor": format!("OXABL-TEST-HOLD:daemon.usage@{ms}")})
}

fn send(session: &mut Session, params: Value) -> u64 {
    let id = session.next_request_id();
    session
        .send(json!({"jsonrpc": "2.0", "id": id, "method": "oxabl/tableUsage", "params": params}));
    id
}

/// The answers to the requests `ids`, whatever the order they come in.
fn answers(session: &mut Session, ids: &[u64]) -> Vec<Value> {
    let mut waiting: Vec<u64> = ids.to_vec();
    let mut found = Vec::new();
    while !waiting.is_empty() {
        let answer = session.wait_for(|m| {
            m.get("method").is_none() && m["id"].as_u64().is_some_and(|id| waiting.contains(&id))
        });
        waiting.retain(|id| Some(*id) != answer["id"].as_u64());
        found.push(answer);
    }
    found
}

#[test]
fn a_fifth_request_while_four_are_held_is_refused_and_the_others_are_not_hurt() {
    let (_dir, mut session) = started();
    let held_ids: Vec<u64> = (0..4).map(|_| send(&mut session, held(2000))).collect();
    std::thread::sleep(std::time::Duration::from_millis(300));
    let fifth = send(&mut session, json!({"table": "customer"}));
    let mut every = held_ids.clone();
    every.push(fifth);
    let found = answers(&mut session, &every);
    let refused = found.iter().find(|a| a["id"] == json!(fifth)).unwrap();
    assert_eq!(refused["error"]["code"], json!(-32803), "{refused}");
    assert!(
        refused["error"]["message"]
            .as_str()
            .unwrap()
            .contains("at the same time"),
        "{refused}"
    );
    for done in found.iter().filter(|a| a["id"] != json!(fifth)) {
        // A held request ends on its cursor, not on the limit.
        assert_eq!(done["error"]["code"], json!(-32602), "{done}");
    }
    let after = ok(
        &mut session,
        "oxabl/tableUsage",
        json!({"table": "customer"}),
    );
    assert_eq!(
        after["table"],
        json!("customer"),
        "the places are free again"
    );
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
fn a_path_outside_the_overlay_is_read_from_disk_and_an_open_buffer_from_the_editor() {
    let (dir, mut session) = started();
    // The editor holds `src/d.p` open with a line before the loop: the row is
    // placed in the text of the buffer, not in the text on disk.
    let d = dir.path().join("src/d.p");
    session.open(&d, "MESSAGE \"x\".\nFOR EACH customer NO-LOCK:\nEND.\n");
    let answer = ok(
        &mut session,
        "oxabl/tableUsage",
        json!({"table": "customer"}),
    );
    let unit = answer["units"]
        .as_array()
        .unwrap()
        .iter()
        .find(|unit| file_name(&unit["rootUri"]) == "d.p")
        .expect("d.p reads the table");
    assert_eq!(
        unit["effects"][0]["location"]["range"]["start"],
        json!({"line": 1, "character": 0}),
        "{unit:#}"
    );
}

#[test]
fn with_two_databases_a_request_names_the_database_of_its_table() {
    let dir = tempfile::Builder::new().prefix("us-2-").tempdir().unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    let df = |field: &str| {
        format!(
            "ADD TABLE \"customer\"\n\nADD FIELD \"{field}\" OF \"customer\" AS integer\n\n\
             ADD INDEX \"by{field}\" ON \"customer\"\n  INDEX-FIELD \"{field}\" ASCENDING\n\n"
        )
    };
    write(
        "oxabl.toml",
        "[workspace]\nname = \"p\"\n[workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n",
    );
    write("dba.df", &df("a"));
    write("dbb.df", &df("b"));
    write(
        "p.p",
        "FIND FIRST dbb.customer NO-LOCK.\nDISPLAY dbb.customer.b.\n",
    );
    let launch = Launch {
        env: &[("OXABL_TEST_MULTI_DATABASE", "1")],
        ..Launch::default()
    };
    let capabilities = json!({"capabilities": {}});
    let (mut session, _) =
        Session::launch_with(dir.path(), capabilities, launch, |_| {}).await_initialize();

    for request in [
        json!({"table": "customer", "database": "dbb"}),
        json!({"table": "dbb.customer"}),
        json!({"table": "CUST", "database": "DBB"}),
    ] {
        let answer = ok(&mut session, "oxabl/tableUsage", request.clone());
        assert_eq!(answer["table"], json!("dbb.customer"), "{request}");
        assert_eq!(unit_files(&answer), ["p.p"], "{request}: {answer:#}");
    }
    let other = ok(
        &mut session,
        "oxabl/tableUsage",
        json!({"table": "customer", "database": "dba"}),
    );
    assert_eq!(other["table"], json!("dba.customer"));
    assert_eq!(other["units"], json!([]));
    // Two databases hold the name, and no database holds the other.
    for request in [
        json!({"table": "customer"}),
        json!({"table": "customer", "database": "xx"}),
    ] {
        let answer = ok(&mut session, "oxabl/tableUsage", request.clone());
        assert_eq!(answer["table"], Value::Null, "{request}");
    }

    let field = ok(
        &mut session,
        "oxabl/fieldUsage",
        json!({"table": "customer", "database": "dbb", "field": "b"}),
    );
    assert_eq!(field["table"], json!("dbb.customer"), "{field:#}");
    assert!(!field["rows"].as_array().unwrap().is_empty(), "{field:#}");
    let index = ok(
        &mut session,
        "oxabl/indexUsage",
        json!({"table": "customer", "database": "dbb"}),
    );
    assert_eq!(index["table"], json!("dbb.customer"), "{index:#}");
}
