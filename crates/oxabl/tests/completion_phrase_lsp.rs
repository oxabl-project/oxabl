//! `textDocument/completion` after a complete `WHERE` condition through the
//! real `oxabl lsp`: the options of the record phrase, the words a phrase
//! already holds, and the fields that an open condition still gets.
//!
//! All fixtures are synthetic ABL.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

#[path = "lsp/completion.rs"]
mod completion;

use completion::{Case, FIELD, Files, KEYWORD, List};

fn ask(marked: &str) -> completion::Answer {
    Files::config_a(Case::Upper)
        .start()
        .complete("main.p", marked)
}

#[track_caller]
fn list_of(marked: &str) -> List {
    match ask(marked) {
        completion::Answer::List(list) => list,
        completion::Answer::Null => panic!("a list expected for {marked:?}, got `null`"),
    }
}

#[test]
fn find_after_a_condition_offers_the_phrase_and_statement_options() {
    let list = list_of("FIND FIRST Customer WHERE Customer.CustNum = 1 |");
    list.contains(
        KEYWORD,
        &[
            "AND",
            "OR",
            "NO-LOCK",
            "SHARE-LOCK",
            "EXCLUSIVE-LOCK",
            "NO-WAIT",
            "USE-INDEX",
            "NO-PREFETCH",
            "OF",
            "NO-ERROR",
        ],
    );
    list.has_no_kind(FIELD);
    list.lacks(&["BY", "OUTER-JOIN", "MAX-ROWS"]);
}

#[test]
fn for_each_after_a_condition_offers_the_query_and_block_options() {
    let list = list_of("FOR EACH Customer WHERE Customer.Balance > 10 |");
    list.contains(
        KEYWORD,
        &[
            "AND",
            "NO-LOCK",
            "USE-INDEX",
            "BY",
            "BREAK BY",
            "TRANSACTION",
            "ON ERROR",
        ],
    );
    list.has_no_kind(FIELD);
    list.lacks(&["NO-ERROR", "OUTER-JOIN", "MAX-ROWS"]);
}

#[test]
fn only_an_open_query_offers_an_outer_join_and_it_takes_its_own_words() {
    let list = list_of("FOR EACH Customer NO-LOCK, EACH Order WHERE Order.CustNum = 1 |");
    list.contains(KEYWORD, &["NO-LOCK"]);
    list.lacks(&["OUTER-JOIN"]);
    let list =
        list_of("OPEN QUERY q FOR EACH Customer NO-LOCK, EACH Order WHERE Order.CustNum = 1 |");
    list.contains(KEYWORD, &["OUTER-JOIN", "NO-LOCK"]);
    let list = list_of("OPEN QUERY q FOR EACH Customer WHERE Customer.CustNum = 1 |");
    list.lacks(&["OUTER-JOIN"]);
    list.contains(KEYWORD, &["BY", "INDEXED-REPOSITION", "MAX-ROWS"]);
    list.lacks(&["NO-ERROR", "BREAK BY"]);
}

#[test]
fn a_phrase_that_holds_a_lock_offers_no_second_lock() {
    let list = list_of("FIND FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK |");
    list.lacks(&["NO-LOCK", "SHARE-LOCK", "EXCLUSIVE-LOCK", "AND", "OR"]);
    list.contains(KEYWORD, &["NO-WAIT", "NO-ERROR", "USE-INDEX"]);
    let list = list_of("FIND FIRST Customer EXCLUSIVE-LOCK WHERE Customer.CustNum = 1 NO-ERROR |");
    list.lacks(&["NO-LOCK", "SHARE-LOCK", "EXCLUSIVE-LOCK", "NO-ERROR"]);
    list.contains(KEYWORD, &["NO-WAIT"]);
}

#[test]
fn an_open_condition_still_offers_fields() {
    let list = list_of("FIND FIRST Customer WHERE Customer.CustNum = |");
    list.contains(FIELD, &["CustNum", "Name"]);
    list.lacks(&["NO-LOCK", "NO-ERROR"]);
    let list = list_of("FIND FIRST Customer WHERE Customer.CustNum = 1 AND |");
    list.contains(FIELD, &["CustNum", "Name"]);
}

#[test]
fn do_for_takes_no_where_so_it_offers_no_options() {
    ask("DO FOR Customer WHERE Customer.CustNum = 1 |").assert_null();
}
