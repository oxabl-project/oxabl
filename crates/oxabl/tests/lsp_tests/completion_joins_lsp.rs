//! `textDocument/completion` of joins through the real `oxabl lsp`: the
//! condition that joins two records right after `WHERE`, and the `OF` phrase
//! right after a record name. The relations come from the unique keys of the
//! schema and, once a client asked for usage, from the joins of the workspace.
//!
//! All fixtures are synthetic ABL.

use crate::completion;

use std::time::{Duration, Instant};

use completion::{Answer, Case, Files, SNIPPET, Ws, label};
use serde_json::{Value, json};

const DF: &str = "ADD TABLE \"customer\"
  AREA \"Data\"

ADD FIELD \"CustNum\" OF \"customer\" AS integer

ADD FIELD \"Name\" OF \"customer\" AS character

ADD INDEX \"CustNum\" ON \"customer\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"CustNum\" ASCENDING

ADD TABLE \"ordhead\"
  AREA \"Data\"

ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer

ADD FIELD \"CustNum\" OF \"ordhead\" AS integer

ADD FIELD \"Ref\" OF \"ordhead\" AS integer

ADD INDEX \"OrdNum\" ON \"ordhead\"
  AREA \"Data\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"OrdNum\" ASCENDING

ADD TABLE \"region\"
  AREA \"Data\"

ADD FIELD \"Code\" OF \"region\" AS character

ADD FIELD \"Descr\" OF \"region\" AS character

.
";

const OF_JOIN: &str = "FOR EACH customer NO-LOCK, EACH ordhead OF customer NO-LOCK: END.\n";
const WHERE: &str = "FOR EACH customer NO-LOCK, EACH ordhead WHERE |";
const NAME_MATCH: &str = "ordhead.CustNum = customer.CustNum";

fn files() -> Files {
    Files::config_a(Case::Upper).file("db/shop.df", DF)
}

fn join_labels(answer: &Answer) -> Vec<String> {
    answer
        .list()
        .items
        .iter()
        .filter(|item| item["kind"] == json!(SNIPPET) && label(item).contains(" = "))
        .map(|item| label(item).to_string())
        .collect()
}

fn detail(answer: &Answer, wanted: &str) -> String {
    answer.list().item(SNIPPET, wanted)["detail"]
        .as_str()
        .unwrap_or_default()
        .to_string()
}

#[test]
fn a_where_after_a_record_offers_the_join_of_a_name_match_first() {
    let answer = files().start().complete("main.p", WHERE);
    let list = answer.list();
    assert_eq!(join_labels(&answer), [NAME_MATCH]);
    assert_eq!(detail(&answer, NAME_MATCH), "relation 50%: name match");
    // Before every field, variable and keyword of the place.
    assert_eq!(list.rank(NAME_MATCH), 0, "{}", list.summary());
    // The fields are still offered.
    list.contains(completion::FIELD, &["OrdNum"]);
}

#[test]
fn a_join_item_is_only_right_after_where() {
    let mut ws = files().start();
    let answer = ws.complete(
        "main.p",
        "FOR EACH customer NO-LOCK, EACH ordhead WHERE ordhead.OrdNum = |",
    );
    assert!(join_labels(&answer).is_empty(), "{}", answer.summary());
    let answer = ws.complete(
        "main.p",
        "FOR EACH customer NO-LOCK, EACH ordhead WHERE ordhead.OrdNum = 1 AND |",
    );
    assert!(join_labels(&answer).is_empty(), "{}", answer.summary());
    // A word typed after `WHERE` still gets the item that starts with it.
    let answer = ws.complete(
        "main.p",
        "FOR EACH customer NO-LOCK, EACH ordhead WHERE ord|",
    );
    assert_eq!(join_labels(&answer), [NAME_MATCH]);
}

#[test]
fn a_find_joins_with_a_buffer_of_an_enclosing_block() {
    let answer = files().start().complete(
        "main.p",
        "FOR EACH customer NO-LOCK:\n    FIND FIRST ordhead WHERE |",
    );
    assert_eq!(join_labels(&answer), [NAME_MATCH]);
}

#[test]
fn the_join_uses_the_names_the_statement_writes() {
    let answer = files().start().complete(
        "main.p",
        "DEFINE BUFFER bCust FOR customer.\nFOR EACH bCust NO-LOCK, EACH ordhead WHERE |",
    );
    assert_eq!(join_labels(&answer), ["ordhead.CustNum = bCust.CustNum"]);
}

#[test]
fn a_pair_of_tables_with_no_relation_offers_no_join() {
    let mut ws = files().start();
    let answer = ws.complete("main.p", "FOR EACH customer NO-LOCK, EACH region WHERE |");
    assert!(join_labels(&answer).is_empty(), "{}", answer.summary());
    ws.complete("main.p", "FOR EACH customer NO-LOCK, EACH region |")
        .assert_null();
}

#[test]
fn a_phrase_after_a_record_offers_the_of_join() {
    let mut ws = files().start();
    let answer = ws.complete("main.p", "FOR EACH customer NO-LOCK, EACH ordhead |");
    let list = answer.list();
    assert_eq!(list.items.len(), 1, "{}", list.summary());
    assert_eq!(label(&list.items[0]), "OF customer");
    assert_eq!(
        detail(&answer, "OF customer"),
        "join on CustNum; relation 50%: name match"
    );
    // `OF` does not join a table with itself or one that has no common key.
    ws.complete("main.p", "FOR EACH customer NO-LOCK, EACH region |")
        .assert_null();
    ws.complete("main.p", "FOR EACH ordhead NO-LOCK, EACH customer |")
        .list()
        .item(SNIPPET, "OF ordhead");
}

#[test]
fn the_keyword_of_an_of_item_follows_the_case_of_the_project() {
    let lower = Files::config_a(Case::Lower)
        .file("db/shop.df", DF)
        .start()
        .complete("main.p", "for each customer no-lock, each ordhead |");
    lower.list().item(SNIPPET, "of customer");
}

#[test]
fn the_usage_of_the_workspace_adds_its_evidence_to_the_item() {
    let mut ws = files().file("src/of.p", OF_JOIN).start();
    // Before any request for usage the relation rests on the names.
    let before = ws.complete("main.p", WHERE);
    assert_eq!(detail(&before, NAME_MATCH), "relation 50%: name match");
    // The first request for usage makes the pass keep the joins.
    ask_usage(&mut ws);
    let after = complete_until_usage(&mut ws);
    assert_eq!(detail(&after, NAME_MATCH), "relation 80%: 1 OF, name match");
    let of = ws.complete("main.p", "FOR EACH customer NO-LOCK, EACH ordhead |");
    assert_eq!(
        detail(&of, "OF customer"),
        "join on CustNum; relation 80%: 1 OF, name match"
    );
}

fn ask_usage(ws: &mut Ws) {
    let answer = ws
        .session
        .request("oxabl/tableUsage", json!({"table": "customer"}));
    assert!(answer.get("error").is_none(), "{answer}");
}

#[test]
fn the_joins_of_a_where_make_a_relation_with_no_name_match() {
    let join = "FOR EACH customer NO-LOCK, EACH ordhead NO-LOCK WHERE ordhead.Ref = customer.CustNum: END.\n";
    let mut ws = files().file("src/a.p", join).file("src/b.p", join).start();
    ask_usage(&mut ws);
    let answer = complete_until(&mut ws, WHERE, |answer| join_labels(answer).len() == 2);
    let by_label: Vec<(String, String)> = answer
        .list()
        .items
        .iter()
        .filter(|item| label(item).contains(" = "))
        .map(|item| {
            (
                label(item).to_string(),
                item["detail"].as_str().unwrap().to_string(),
            )
        })
        .collect();
    assert_eq!(
        by_label,
        [
            (
                "ordhead.Ref = customer.CustNum".to_string(),
                "relation 51%: 2 joins".to_string()
            ),
            (
                NAME_MATCH.to_string(),
                "relation 50%: name match".to_string()
            ),
        ],
        "most confident first"
    );
}

#[test]
fn a_rejected_relation_is_never_offered() {
    let reject = "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n";
    let mut ws = files().file("oxabl-relations.toml", reject).start();
    let answer = ws.complete("main.p", WHERE);
    assert!(join_labels(&answer).is_empty(), "{}", answer.summary());
    // The `OF` phrase joins on the same key, so it is hidden too.
    ws.complete("main.p", "FOR EACH customer NO-LOCK, EACH ordhead |")
        .assert_null();
}

#[test]
fn a_change_of_the_overrides_file_changes_the_next_answer() {
    let mut ws = files().start();
    let before = ws.complete("main.p", WHERE);
    assert_eq!(join_labels(&before), [NAME_MATCH]);
    std::fs::write(
        ws.path("oxabl-relations.toml"),
        "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n",
    )
    .unwrap();
    let rejected = ws.complete("main.p", WHERE);
    assert!(join_labels(&rejected).is_empty(), "{}", rejected.summary());
    std::fs::write(
        ws.path("oxabl-relations.toml"),
        "[[confirm]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"Ref\", \"CustNum\"]]\n",
    )
    .unwrap();
    let confirmed = ws.complete("main.p", WHERE);
    assert_eq!(
        join_labels(&confirmed),
        ["ordhead.Ref = customer.CustNum", NAME_MATCH],
        "a confirmed relation is 100%"
    );
    assert_eq!(
        detail(&confirmed, "ordhead.Ref = customer.CustNum"),
        "confirmed relation 100%"
    );
}

#[test]
fn a_request_does_not_wait_for_a_pass_that_is_held() {
    let slow =
        "/* OXABL-TEST-HOLD:daemon.pass-file@4000 */\nDEFINE VARIABLE iHeld AS INTEGER NO-UNDO.\n";
    let mut ws = files().file("src/slow.p", slow).start();
    // The usage request starts a pass, and the pass waits at `slow.p`.
    let id = ws.session.next_request_id();
    ws.session.send(json!({
        "jsonrpc": "2.0", "id": id, "method": "oxabl/tableUsage",
        "params": {"table": "customer"}
    }));
    let started = Instant::now();
    let answer = ws.complete("main.p", WHERE);
    let took = started.elapsed();
    assert_eq!(join_labels(&answer), [NAME_MATCH]);
    assert!(
        took < Duration::from_millis(2500),
        "the request waited for the pass: {took:?}"
    );
    // The pass is still held: the usage request has not answered.
    assert!(
        ws.session
            .try_next(Duration::from_millis(50))
            .is_none_or(|message| message["id"] != json!(id)),
        "the pass ended before the request"
    );
    let _: Value = ws.session.wait_for(|m| m["id"] == json!(id));
}

#[test]
fn the_detail_counts_the_of_phrases_that_the_relation_does_not_keep() {
    // 25 units each write the `OF` join: the relation keeps 20 of them and
    // counts all 25, and every one of them is an `OF`, no join of a `WHERE`.
    let mut files = files();
    for n in 0..25 {
        files = files.file(&format!("src/of{n}.p"), OF_JOIN);
    }
    let mut ws = files.start();
    ask_usage(&mut ws);
    let answer = complete_until_usage(&mut ws);
    assert_eq!(
        detail(&answer, NAME_MATCH),
        "relation 99%: 25 OF, name match"
    );
}

/// Ask for the completion at `marked` until `ready` holds for the answer. The
/// relations of a pass are made by a job in the background and a request reads
/// what is built, so an answer that needs the evidence of a pass comes a
/// moment after the pass. A bound for a failure, not a measure.
fn complete_until(ws: &mut Ws, marked: &str, ready: impl Fn(&Answer) -> bool) -> Answer {
    let limit = Instant::now() + Duration::from_secs(30);
    loop {
        let answer = ws.complete("main.p", marked);
        if ready(&answer) || Instant::now() > limit {
            return answer;
        }
        std::thread::sleep(Duration::from_millis(50));
    }
}

/// The completion of `WHERE` once the evidence of the workspace is in it.
fn complete_until_usage(ws: &mut Ws) -> Answer {
    complete_until(ws, WHERE, |answer| {
        detail(answer, NAME_MATCH) != "relation 50%: name match"
    })
}

#[test]
fn a_completion_does_not_wait_for_the_relations_of_a_pass_that_a_job_builds() {
    // The build of the relations of each pass waits 4 s: no request may.
    let held = "# OXABL-TEST-HOLD:daemon.relations@4000\n";
    let mut ws = files()
        .file("oxabl-relations.toml", held)
        .file("src/of.p", OF_JOIN)
        .start();
    ask_usage(&mut ws);
    // A request that reads no relations makes the base of the document.
    ws.complete("main.p", "DISPLAY 1.\nFI|");
    // The first request for the join items is as fast as the next ones: the
    // build holds for 4 s, and none of them may wait for it.
    let started = Instant::now();
    let answer = ws.complete("main.p", WHERE);
    let first = started.elapsed();
    assert!(!join_labels(&answer).is_empty(), "{}", answer.summary());
    assert!(
        first < Duration::from_millis(1500),
        "the first completion waited for the relations: {first:?}"
    );
    // The answer rests on the names while the relations are built.
    let answer = ws.complete("main.p", WHERE);
    assert_eq!(detail(&answer, NAME_MATCH), "relation 50%: name match");
    // A later request has them.
    let answer = complete_until_usage(&mut ws);
    assert_eq!(
        detail(&answer, NAME_MATCH),
        "relation 80%: 1 OF, name match"
    );
}

#[test]
fn a_change_of_the_overrides_file_reaches_the_relations_of_a_pass_with_usage() {
    let mut ws = files().file("src/of.p", OF_JOIN).start();
    ask_usage(&mut ws);
    let before = complete_until_usage(&mut ws);
    assert_eq!(
        detail(&before, NAME_MATCH),
        "relation 80%: 1 OF, name match"
    );
    std::fs::write(
        ws.path("oxabl-relations.toml"),
        "[[reject]]\nfrom = \"ordhead\"\nto = \"customer\"\nfields = [[\"CustNum\", \"CustNum\"]]\n",
    )
    .unwrap();
    // The relations of the pass are read again in the background.
    let rejected = complete_until(&mut ws, WHERE, |answer| join_labels(answer).is_empty());
    assert!(join_labels(&rejected).is_empty(), "{}", rejected.summary());
}

/// The `customer` and `ordhead` of [`DF`] in two databases each.
fn two_databases() -> Files {
    Files::config_a(Case::Upper)
        .file(
            "oxabl.toml",
            "[workspace]\nname = \"complete\"\n\
             [workspace.sources]\ninclude_paths = [\".\"]\n\
             [workspace.schema]\nfiles = [\"db/shop.df\", \"db/crm.df\"]\n\
             [workspace.preprocessor]\ndatabases = [\"shop\", \"crm\"]\n\
             [workspace.style]\nkeyword_case = \"Uppercase\"\n",
        )
        .file("db/shop.df", DF)
        .file("db/crm.df", DF)
}

#[test]
fn a_join_writes_the_record_names_as_the_statement_wrote_them() {
    let ws = &mut two_databases().start_multi();
    let answer = ws.complete(
        "main.p",
        "FOR EACH shop.customer NO-LOCK, EACH shop.ordhead WHERE |",
    );
    assert_eq!(
        join_labels(&answer),
        vec!["shop.ordhead.CustNum = shop.customer.CustNum"]
    );

    let answer = ws.complete("of.p", "FOR EACH crm.customer NO-LOCK, EACH crm.ordhead |");
    answer.list().contains(SNIPPET, &["OF crm.customer"]);

    // A record of a `FOR` block is a partner under its written name, once.
    let answer = ws.complete(
        "block.p",
        "FOR EACH shop.customer NO-LOCK:\n    FOR EACH shop.ordhead WHERE |",
    );
    assert_eq!(
        join_labels(&answer),
        vec!["shop.ordhead.CustNum = shop.customer.CustNum"]
    );
}
