//! `textDocument/completion` of records and fields through the real
//! `oxabl lsp`: the tables, buffers and temp-tables after the record
//! keywords, the fields after `table.`, the fields first in a `WHERE`, the
//! database names, the resolve of a table and a field, and the table choice of
//! the server snippets.
//!
//! All fixtures are synthetic ABL.

use crate::completion;

use std::collections::BTreeSet;

use completion::{
    Answer, Case, FIELD, Files, List, MODULE, SHOP_DF, SNIPPET, STRUCT, VARIABLE, documentation,
    new_text,
};
use serde_json::{Value, json};

const PRELUDE: &str = "DEFINE BUFFER bCust FOR Customer.
DEFINE TEMP-TABLE ttLine NO-UNDO FIELD LineNo AS INTEGER.
";

const HR_DF: &str = "ADD TABLE \"Employee\"
  AREA \"Data\"

ADD FIELD \"EmpNum\" OF \"Employee\" AS integer

ADD FIELD \"LastName\" OF \"Employee\" AS character
  FORMAT \"x(20)\"

ADD TABLE \"Dept\"
  AREA \"Data\"

ADD FIELD \"DeptCode\" OF \"Dept\" AS character

";

/// Config B: config A with a second database.
fn config_b(case: Case) -> Files {
    let style = match case {
        Case::Upper => "[workspace.style]\nkeyword_case = \"Uppercase\"\n",
        _ => "",
    };
    Files::config_n(case)
        .file(
            "oxabl.toml",
            &format!(
                "[workspace]\nname = \"complete\"\n\
                 [workspace.sources]\ninclude_paths = [\".\", \"lib\"]\n\
                 [workspace.schema]\nfiles = [\"db/shop.df\", \"db/hr.df\"]\n{style}"
            ),
        )
        .file("db/shop.df", SHOP_DF)
        .file("db/hr.df", HR_DF)
}

fn ask(files: Files, marked: &str) -> Answer {
    files.start().complete("main.p", marked)
}

fn ask_trigger(files: Files, marked: &str, trigger: &str) -> Answer {
    files.start().complete_trigger("main.p", marked, trigger)
}

/// The set of `(kind, label)` pairs is exactly `wanted`, with no duplicate.
#[track_caller]
fn exactly(list: &List, wanted: &[(u64, &str)]) {
    let got: BTreeSet<(u64, String)> = list
        .items
        .iter()
        .map(|i| {
            (
                i["kind"].as_u64().unwrap(),
                completion::label(i).to_string(),
            )
        })
        .collect();
    let want: BTreeSet<(u64, String)> = wanted.iter().map(|(k, l)| (*k, l.to_string())).collect();
    assert_eq!(got, want, "the items of {}", list.summary());
    assert_eq!(
        list.items.len(),
        want.len(),
        "an item is listed twice in {}",
        list.summary()
    );
}

#[track_caller]
fn detail(list: &List, kind: u64, label: &str) -> String {
    list.item(kind, label)["detail"]
        .as_str()
        .unwrap_or_else(|| panic!("`{label}` has no detail in {}", list.summary()))
        .to_string()
}

fn range(line: u32, from: u32, to: u32) -> Value {
    json!({"start": {"line": line, "character": from}, "end": {"line": line, "character": to}})
}

/// R1.
#[test]
fn records_after_find_first_are_the_buffers_temp_tables_and_tables() {
    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{PRELUDE}FIND FIRST |"),
    );
    let list = answer.list();
    assert!(!list.incomplete, "{}", list.summary());
    exactly(
        list,
        &[
            (STRUCT, "bCust"),
            (STRUCT, "ttLine"),
            (STRUCT, "Customer"),
            (STRUCT, "Order"),
            (STRUCT, "Item"),
        ],
    );
    assert_eq!(detail(list, STRUCT, "Customer"), "Database table");
    assert_eq!(detail(list, STRUCT, "ttLine"), "Temp-table");
    assert_eq!(detail(list, STRUCT, "bCust"), "Buffer for Customer");
}

/// R2.
#[test]
fn the_word_filters_the_records_by_part_starts() {
    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{PRELUDE}FOR EACH Cu|"),
    );
    exactly(answer.list(), &[(STRUCT, "Customer"), (STRUCT, "bCust")]);
}

/// R3.
#[test]
fn define_buffer_for_offers_tables_and_temp_tables_but_no_buffer() {
    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{PRELUDE}DEFINE BUFFER bX FOR |"),
    );
    exactly(
        answer.list(),
        &[
            (STRUCT, "Customer"),
            (STRUCT, "Order"),
            (STRUCT, "Item"),
            (STRUCT, "ttLine"),
        ],
    );

    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{PRELUDE}DEFINE BUFFER bX FOR TEMP-TABLE |"),
    );
    exactly(answer.list(), &[(STRUCT, "ttLine")]);
}

/// R4.
#[test]
fn other_record_positions_offer_the_records() {
    for last in [
        "FOR EACH Order NO-LOCK, EACH |",
        "IF CAN-FIND(FIRST |",
        "CREATE |",
        "RELEASE |",
    ] {
        let answer = ask(Files::config_a(Case::Upper), &format!("{PRELUDE}{last}"));
        let list = answer.list();
        list.contains(STRUCT, &["Customer", "ttLine"]);
    }
    let answer = ask(
        Files::config_a(Case::Lower),
        &format!("{PRELUDE}find first |"),
    );
    answer.list().contains(STRUCT, &["Customer", "ttLine"]);
}

/// R5.
#[test]
fn metaschema_tables_are_offered_only_after_an_underscore() {
    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{PRELUDE}FIND FIRST |"),
    );
    for item in &answer.list().items {
        assert!(
            !completion::label(item).starts_with('_'),
            "no metaschema table without `_`: {item}"
        );
    }

    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{PRELUDE}FIND FIRST _Fi|"),
    );
    let list = answer.list();
    assert!(
        list.items
            .iter()
            .any(|i| i["kind"] == json!(STRUCT)
                && completion::label(i).eq_ignore_ascii_case("_File")),
        "a Struct `_File` in {}",
        list.summary()
    );
}

/// R6.
#[test]
fn the_fields_of_a_table_carry_their_type_and_format() {
    let answer = ask(Files::config_a(Case::Upper), "DISPLAY Customer.|");
    let list = answer.list();
    exactly(
        list,
        &[
            (FIELD, "CustNum"),
            (FIELD, "Name"),
            (FIELD, "Balance"),
            (FIELD, "Phone"),
        ],
    );
    assert_eq!(detail(list, FIELD, "CustNum"), "INTEGER FORMAT \">>>>9\"");
    assert_eq!(detail(list, FIELD, "Name"), "CHARACTER FORMAT \"x(30)\"");
    assert_eq!(
        detail(list, FIELD, "Balance"),
        "DECIMAL FORMAT \"->>,>>9.99\""
    );
    assert_eq!(detail(list, FIELD, "Phone"), "CHARACTER");
}

/// R7.
#[test]
fn the_fields_through_a_buffer_replace_only_the_word_after_the_dot() {
    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{PRELUDE}DISPLAY bCust.Na|"),
    );
    let list = answer.list();
    exactly(list, &[(FIELD, "Name")]);
    let edit = &list.item(FIELD, "Name")["textEdit"];
    assert_eq!(edit["newText"], json!("Name"), "{edit}");
    assert_eq!(edit["replace"], range(2, 14, 16), "{edit}");
    assert_eq!(edit["insert"], range(2, 14, 16), "{edit}");
}

/// R8.
#[test]
fn temp_table_fields_include_the_fields_of_the_like_table() {
    let text = "DEFINE TEMP-TABLE ttLine NO-UNDO
    FIELD LineNo AS INTEGER
    FIELD Note AS CHARACTER.
DEFINE TEMP-TABLE ttCust NO-UNDO LIKE Customer
    FIELD Extra AS LOGICAL.
";
    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{text}DISPLAY ttLine.|"),
    );
    let list = answer.list();
    exactly(list, &[(FIELD, "LineNo"), (FIELD, "Note")]);
    assert_eq!(detail(list, FIELD, "LineNo"), "INTEGER");
    assert_eq!(detail(list, FIELD, "Note"), "CHARACTER");

    let answer = ask(
        Files::config_a(Case::Upper),
        &format!("{text}DISPLAY ttCust.|"),
    );
    exactly(
        answer.list(),
        &[
            (FIELD, "CustNum"),
            (FIELD, "Name"),
            (FIELD, "Balance"),
            (FIELD, "Phone"),
            (FIELD, "Extra"),
        ],
    );
}

/// R9.
#[test]
fn a_like_that_oxabl_cannot_follow_gives_an_incomplete_list() {
    let answer = ask(
        Files::config_a(Case::Upper),
        "DEFINE TEMP-TABLE ttX NO-UNDO LIKE NoSuchTable
    FIELD Own AS INTEGER.
DISPLAY ttX.|",
    );
    let list = answer.list();
    assert!(list.incomplete, "{}", list.summary());
    list.contains(FIELD, &["Own"]);
}

/// R10.
#[test]
fn where_oxabl_does_not_know_the_record_there_is_no_list() {
    ask(Files::config_a(Case::Upper), "DISPLAY nothing.|").assert_null();
    ask_trigger(Files::config_a(Case::Upper), "RELEASE Customer.|", ".").assert_null();
    ask_trigger(
        Files::config_a(Case::Upper),
        "FIND FIRST Customer NO-LOCK.|",
        ".",
    )
    .assert_null();
}

/// R11.
#[test]
fn the_fields_of_the_named_records_come_first_in_a_where() {
    let answer = ask(
        Files::config_a(Case::Upper),
        "DEFINE VARIABLE iMin AS INTEGER NO-UNDO.
FOR EACH Customer NO-LOCK WHERE |",
    );
    let list = answer.list();
    list.contains(FIELD, &["CustNum", "Name", "Balance", "Phone"]);
    list.contains(VARIABLE, &["iMin"]);
    for field in ["CustNum", "Name", "Balance", "Phone"] {
        list.assert_before(field, "iMin");
    }
    assert_eq!(new_text(list.item(FIELD, "CustNum")), "CustNum");
}

/// R12.
#[test]
fn the_type_that_fits_comes_first_in_a_where() {
    let answer = ask(
        Files::config_a(Case::Upper),
        "DEFINE VARIABLE iMin AS INTEGER NO-UNDO.
DEFINE VARIABLE cName AS CHARACTER NO-UNDO.
FOR EACH Customer NO-LOCK WHERE Customer.CustNum > |",
    );
    answer.list().assert_before("iMin", "cName");
}

/// R13.
#[test]
fn with_no_schema_only_the_temp_tables_and_buffers_are_offered_incompletely() {
    let answer = ask(
        Files::config_n(Case::Upper),
        "DEFINE TEMP-TABLE ttLine NO-UNDO FIELD LineNo AS INTEGER.
FIND FIRST |",
    );
    let list = answer.list();
    assert!(list.incomplete, "{}", list.summary());
    exactly(list, &[(STRUCT, "ttLine")]);
}

/// R14.
#[test]
fn two_databases_name_the_database_and_qualify_the_tables() {
    let answer = ask(config_b(Case::Upper), "FIND FIRST |");
    let list = answer.list();
    assert_eq!(detail(list, STRUCT, "Customer"), "Database table, shop");
    assert_eq!(detail(list, STRUCT, "Employee"), "Database table, hr");

    for qualifier in ["hr", "HR"] {
        let answer = ask(config_b(Case::Upper), &format!("FIND FIRST {qualifier}.|"));
        exactly(answer.list(), &[(STRUCT, "Employee"), (STRUCT, "Dept")]);
    }

    let answer = ask(config_b(Case::Upper), "DISPLAY shop.Customer.|");
    exactly(
        answer.list(),
        &[
            (FIELD, "CustNum"),
            (FIELD, "Name"),
            (FIELD, "Balance"),
            (FIELD, "Phone"),
        ],
    );

    let answer = ask(Files::config_a(Case::Upper), "FIND FIRST |");
    assert_eq!(detail(answer.list(), STRUCT, "Customer"), "Database table");
}

/// R15.
#[test]
fn a_table_and_a_field_resolve_to_their_schema_text() {
    let mut ws = Files::config_a(Case::Upper).start();
    let answer = ws.complete("main.p", &format!("{PRELUDE}FIND FIRST |"));
    let item = answer.list().item(STRUCT, "Customer").clone();
    let text = documentation(&ws.resolve(&item));
    assert!(text.contains("TABLE Customer"), "{text}");
    assert!(text.contains("Fields: 4"), "{text}");

    let mut ws = Files::config_a(Case::Upper).start();
    let answer = ws.complete("main.p", "DISPLAY Customer.|");
    let item = answer.list().item(FIELD, "Name").clone();
    let text = documentation(&ws.resolve(&item));
    assert!(text.contains("FIELD Customer.Name AS CHARACTER"), "{text}");
}

/// R16.
#[test]
fn the_server_snippets_offer_the_tables_up_to_thirty() {
    let mut ws = Files::config_a(Case::Upper).start();
    let answer = ws.complete("main.p", "|");
    let text = new_text(answer.list().item(SNIPPET, "find")).to_string();
    assert!(text.contains("${1|Customer,Item,Order|}"), "{text}");

    let mut big = String::new();
    for n in 1..=31 {
        big.push_str(&format!(
            "ADD TABLE \"T{n:02}\"\n  AREA \"Data\"\n\nADD FIELD \"F\" OF \"T{n:02}\" AS integer\n\n"
        ));
    }
    let mut ws = Files::config_a(Case::Upper)
        .file("db/shop.df", &big)
        .start();
    let answer = ws.complete("main.p", "|");
    let text = new_text(answer.list().item(SNIPPET, "find")).to_string();
    assert!(text.contains("${1:Customer}"), "{text}");
    assert!(!text.contains("${1|"), "{text}");
}

const CRM_DF: &str = "ADD TABLE \"Customer\"
  AREA \"Data\"

ADD FIELD \"Segment\" OF \"Customer\" AS character

ADD TABLE \"Lead\"
  AREA \"Data\"

ADD FIELD \"LeadNum\" OF \"Lead\" AS integer

";

/// Two databases that both have a table `Customer`.
fn two_copies() -> Files {
    Files::config_a(Case::Upper)
        .file(
            "oxabl.toml",
            "[workspace]\nname = \"complete\"\n\
             [workspace.sources]\ninclude_paths = [\".\"]\n\
             [workspace.schema]\nfiles = [\"db/shop.df\", \"db/crm.df\"]\n\
             [workspace.preprocessor]\ndatabases = [\"shop\", \"crm\"]\n\
             [workspace.style]\nkeyword_case = \"Uppercase\"\n",
        )
        .file("db/crm.df", CRM_DF)
}

fn ask_multi(marked: &str) -> Answer {
    two_copies().start_multi().complete("main.p", marked)
}

/// The `(detail, inserted text)` of each table item named `label`.
fn tables_named(list: &List, label: &str) -> BTreeSet<(String, String)> {
    list.items
        .iter()
        .filter(|i| i["kind"].as_u64() == Some(STRUCT) && completion::label(i) == label)
        .map(|i| {
            let detail = i["detail"].as_str().unwrap_or_default().to_string();
            (detail, new_text(i).to_string())
        })
        .collect()
}

fn pairs(wanted: &[(&str, &str)]) -> BTreeSet<(String, String)> {
    wanted
        .iter()
        .map(|(detail, insert)| (detail.to_string(), insert.to_string()))
        .collect()
}

#[test]
fn a_table_name_of_two_databases_is_two_items_that_insert_the_qualified_name() {
    let answer = ask_multi("FIND FIRST |");
    let list = answer.list();
    assert_eq!(
        tables_named(list, "Customer"),
        pairs(&[
            ("Database table, shop", "shop.Customer"),
            ("Database table, crm", "crm.Customer"),
        ])
    );
    assert_eq!(
        tables_named(list, "Lead"),
        pairs(&[("Database table, crm", "Lead")])
    );
    list.contains(MODULE, &["shop", "crm"]);
}

#[test]
fn a_bound_table_name_is_inserted_plain_for_the_table_it_means() {
    let answer = ask_multi("FIND FIRST crm.Customer.\nFIND NEXT |");
    assert_eq!(
        tables_named(answer.list(), "Customer"),
        pairs(&[
            ("Database table, shop", "shop.Customer"),
            ("Database table, crm", "Customer"),
        ])
    );

    let answer = ask_multi("FIND FIRST crm.Customer.\nDISPLAY Customer.|");
    exactly(answer.list(), &[(FIELD, "Segment")]);

    // The statement is after the cursor: the name is not bound yet.
    let answer = ask_multi("FIND NEXT |.\nFIND FIRST crm.Customer.");
    assert_eq!(
        tables_named(answer.list(), "Customer"),
        pairs(&[
            ("Database table, shop", "shop.Customer"),
            ("Database table, crm", "crm.Customer"),
        ])
    );
}

#[test]
fn a_temp_table_of_the_name_makes_the_table_name_qualified() {
    let answer = ask_multi("DEFINE TEMP-TABLE Lead FIELD n AS INTEGER.\nDEFINE BUFFER b FOR |");
    assert_eq!(
        tables_named(answer.list(), "Lead")
            .into_iter()
            .filter(|(detail, _)| detail.starts_with("Database"))
            .collect::<BTreeSet<_>>(),
        pairs(&[("Database table, crm", "crm.Lead")])
    );
}

#[test]
fn the_fields_after_a_table_name_of_two_databases() {
    let answer = ask_multi("DISPLAY crm.Customer.|");
    exactly(answer.list(), &[(FIELD, "Segment")]);

    let answer = ask_multi("FIND FIRST crm.|");
    exactly(answer.list(), &[(STRUCT, "Customer"), (STRUCT, "Lead")]);

    // The plain name is ambiguous: it has no fields.
    ask_multi("DISPLAY Customer.|").assert_null();
}

#[test]
fn the_server_snippets_write_an_ambiguous_table_qualified() {
    let answer = ask_multi("|");
    let text = new_text(answer.list().item(SNIPPET, "find")).to_string();
    assert!(
        text.contains("${1|crm.Customer,Item,Lead,Order,shop.Customer|}"),
        "{text}"
    );
}

/// An unqualified metaschema name is the table of `DICTDB`, so it is never
/// ambiguous.
#[test]
fn a_metaschema_table_of_two_databases_is_one_item_with_the_plain_name() {
    let answer = ask_multi("FIND FIRST _Fil|");
    assert_eq!(
        tables_named(answer.list(), "_File"),
        pairs(&[("Database table", "_File")])
    );

    let answer = ask_multi("DISPLAY crm._File.|");
    assert!(answer.list().find(FIELD, "_File-Name").is_some());
}

/// Both databases' `Customer` in the default buffers of one procedure.
const TWO_BUFFERS: &str = "PROCEDURE p:
    FIND FIRST shop.Customer.
    FIND FIRST crm.Customer.
";

#[test]
fn two_default_buffers_of_one_name_are_two_items() {
    for statement in ["FIND NEXT |.", "DISPLAY Cus|."] {
        let answer = ask_multi(&format!("{TWO_BUFFERS}    {statement}\nEND PROCEDURE."));
        assert_eq!(
            tables_named(answer.list(), "Customer"),
            pairs(&[
                ("Database table, shop", "shop.Customer"),
                ("Database table, crm", "crm.Customer"),
                ("Buffer for shop.Customer", "shop.Customer"),
                ("Buffer for crm.Customer", "crm.Customer"),
            ]),
            "{statement}"
        );
    }

    // A `DEFINE BUFFER ... FOR` names a table, never a default buffer.
    let answer = ask_multi(&format!(
        "{TWO_BUFFERS}    DEFINE BUFFER b FOR |\nEND PROCEDURE."
    ));
    assert_eq!(
        tables_named(answer.list(), "Customer")
            .iter()
            .filter(|(detail, _)| detail.starts_with("Buffer"))
            .count(),
        0
    );
}

#[test]
fn a_buffer_item_names_the_database_of_its_table() {
    let answer = ask_multi("DEFINE BUFFER bSeg FOR crm.Customer.\nFIND FIRST |");
    let list = answer.list();
    assert_eq!(
        tables_named(list, "bSeg"),
        pairs(&[("Buffer for crm.Customer", "bSeg")])
    );

    // The record of a `FOR` block completes plain inside it.
    let answer = ask_multi("FOR EACH crm.Customer:\n    FIND NEXT |.\nEND.");
    let buffers: BTreeSet<(String, String)> = answer
        .list()
        .items
        .iter()
        .filter(|i| {
            i["detail"]
                .as_str()
                .is_some_and(|d| d.starts_with("Buffer"))
        })
        .map(|i| (completion::label(i).to_string(), new_text(i).to_string()))
        .collect();
    assert_eq!(buffers, pairs(&[("Customer", "Customer")]));
}

#[test]
fn a_table_name_that_starts_like_another_table_is_still_qualified() {
    let table = |name: &str| format!("ADD TABLE \"{name}\"\n  AREA \"Data\"\n\n");
    let answer = two_copies()
        .file("db/shop.df", &(table("wzc") + &table("wzd")))
        .file("db/crm.df", &table("wzc"))
        .start_multi()
        .complete("main.p", "FIND FIRST wz|");
    assert_eq!(
        tables_named(answer.list(), "wzc"),
        pairs(&[
            ("Database table, shop", "shop.wzc"),
            ("Database table, crm", "crm.wzc"),
        ])
    );
    assert_eq!(
        tables_named(answer.list(), "wzd"),
        pairs(&[("Database table, shop", "wzd")])
    );
}

/// A database with no file could hold any name, so no plain name is certain.
#[test]
fn a_database_with_no_file_makes_every_table_name_qualified() {
    let answer = two_copies()
        .file(
            "oxabl.toml",
            "[workspace]\nname = \"complete\"\n\
             [workspace.sources]\ninclude_paths = [\".\"]\n\
             [workspace.schema]\nfiles = [\"db/shop.df\", \"db/crm.df\"]\n\
             [workspace.preprocessor]\ndatabases = [\"shop\", \"crm\", \"audit\"]\n",
        )
        .start_multi()
        .complete("main.p", "FIND FIRST Lea|");
    assert_eq!(
        tables_named(answer.list(), "Lead"),
        pairs(&[("Database table, crm", "crm.Lead")])
    );
}

/// The base binds `Customer` to the table of `crm`, and an edit before the
/// cursor binds it to the other one before a new analysis: the plain name
/// would mean the other table.
#[test]
fn an_edit_before_the_cursor_of_a_stale_base_keeps_the_database_of_a_name() {
    let mut ws = two_copies().start_multi();
    let cursor = ws.open_marked(
        "main.p",
        "/* OXABL-TEST-HOLD:completion.refresh */\n\
         FIND FIRST crm.Customer.\n\
         FIND NEXT |.\n",
    );
    let first = ws.complete_at("main.p", cursor, None);
    assert_eq!(
        tables_named(first.list(), "Customer"),
        pairs(&[
            ("Database table, shop", "shop.Customer"),
            ("Database table, crm", "Customer"),
        ])
    );

    // `crm` becomes `shop` on the line before the cursor.
    ws.change("main.p", 2, (1, 11), (1, 14), "shop");
    let stale = ws.complete_at("main.p", cursor, None);
    assert!(stale.list().incomplete, "{}", stale.list().summary());
    assert_eq!(
        tables_named(stale.list(), "Customer"),
        pairs(&[
            ("Database table, shop", "shop.Customer"),
            ("Database table, crm", "crm.Customer"),
        ])
    );
    assert_eq!(
        tables_named(stale.list(), "Lead"),
        pairs(&[("Database table, crm", "Lead")])
    );

    // An edit after the cursor alone changes no binding at it.
    ws.change("main.p", 3, (1, 11), (1, 15), "crm");
    ws.change("main.p", 4, (3, 0), (3, 0), "MESSAGE 1.\n");
    let after = ws.complete_at("main.p", cursor, None);
    assert!(after.list().incomplete, "{}", after.list().summary());
    assert_eq!(
        tables_named(after.list(), "Customer"),
        tables_named(first.list(), "Customer")
    );
}

/// `cust` abbreviates one table of `dbb` and two of `dba`, so the analysis of
/// the partial word binds the table of `dbb`. The word does not bind for its
/// own spelling: with the whole name written, `Customer` is of two databases.
#[test]
fn the_word_under_the_cursor_binds_no_table_for_its_own_spelling() {
    const DBA: &str = "ADD TABLE \"Customer\"\nADD FIELD \"a\" OF \"Customer\" AS integer\n\
                       ADD TABLE \"CustOrder\"\nADD FIELD \"a\" OF \"CustOrder\" AS integer\n";
    const DBB: &str = "ADD TABLE \"Customer\"\nADD FIELD \"b\" OF \"Customer\" AS integer\n";
    let files = || {
        Files::config_a(Case::Upper)
            .file(
                "oxabl.toml",
                "[workspace]\nname = \"complete\"\n\
                 [workspace.sources]\ninclude_paths = [\".\"]\n\
                 [workspace.schema]\nfiles = [\"db/dba.df\", \"db/dbb.df\"]\n\
                 [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n\
                 [workspace.style]\nkeyword_case = \"Uppercase\"\n",
            )
            .file("db/dba.df", DBA)
            .file("db/dbb.df", DBB)
    };
    let both = pairs(&[
        ("Database table, dba", "dba.Customer"),
        ("Database table, dbb", "dbb.Customer"),
    ]);
    for marked in [
        "FIND FIRST cust|.\n",
        "FIND FIRST cu|st.\n",
        "FOR EACH cust|:\nEND.\n",
    ] {
        let answer = files().start_multi().complete("main.p", marked);
        // A `FOR` header also lists the buffer that it declares.
        let (tables, buffers): (BTreeSet<_>, BTreeSet<_>) = tables_named(answer.list(), "Customer")
            .into_iter()
            .partition(|(detail, _)| detail.starts_with("Database table"));
        assert_eq!(tables, both, "{marked}");
        assert!(
            buffers.iter().all(|(_, insert)| insert != "Customer"),
            "{marked}: {buffers:?}"
        );
    }

    // An earlier statement does bind it.
    let answer = files()
        .start_multi()
        .complete("main.p", "FIND FIRST cust.\nFIND NEXT cust|.\n");
    assert_eq!(
        tables_named(answer.list(), "Customer"),
        pairs(&[
            ("Database table, dba", "dba.Customer"),
            ("Database table, dbb", "Customer"),
        ])
    );
}

/// `Cust` abbreviates a table of each database. The default buffer that the
/// first statement binds decides it, for every definition that names it.
#[test]
fn an_abbreviation_after_a_default_buffer_names_one_table_in_each_definition() {
    let cases = [
        "DEFINE BUFFER b FOR Cust.\nDISPLAY b.|\n",
        "DEFINE TEMP-TABLE tt LIKE Cust.\nDISPLAY tt.|\n",
        "PROCEDURE p:\nFIND FIRST crm.Customer.\n\
         DEFINE PARAMETER BUFFER pb FOR Cust.\nDISPLAY pb.|\nEND PROCEDURE.\n",
    ];
    for case in cases {
        let marked = match case.starts_with("PROCEDURE") {
            true => case.to_string(),
            false => format!("FIND FIRST crm.Customer.\n{case}"),
        };
        let answer = two_copies()
            .file(
                "db/shop.df",
                "ADD TABLE \"Customer\"\nADD FIELD \"ShopOnly\" OF \"Customer\" AS integer\n",
            )
            .file(
                "db/crm.df",
                "ADD TABLE \"Customer\"\nADD FIELD \"CrmOnly\" OF \"Customer\" AS integer\n",
            )
            .start_multi()
            .complete("main.p", &marked);
        let list = answer.list();
        list.contains(FIELD, &["CrmOnly"]);
        list.lacks(&["ShopOnly"]);
    }
}
