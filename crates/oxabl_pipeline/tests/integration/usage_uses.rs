//! What a client shows beside a table or a field from the last workspace pass:
//! the counts of a hover and the answers that the `.df` rules ask for.

use std::path::Path;
use std::sync::Arc;

use oxabl_pipeline::schema_lint::SchemaUses;
use oxabl_pipeline::usage::{GAP_STEP, SEARCH_STEP, UsageUses, usage_line};

use crate::usage_index::Workspace;

const READ: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
const WRITE: &str = "FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustName = \"x\".\n";

#[test]
fn a_field_and_a_table_are_counted_by_the_units_that_name_them() {
    let ws = Workspace::new(&[("a.p", READ), ("b.p", WRITE)], &[]);
    let index = ws.index();
    let line = |table: &str, field: Option<&str>| usage_line(&index, &ws.schema, table, field);
    assert_eq!(
        line("customer", Some("CustName")).as_deref(),
        Some("Used in 2 units: 1 read, 1 write (last workspace pass)")
    );
    assert_eq!(
        line("customer", None).as_deref(),
        Some("Used in 2 units: 2 read, 1 write (last workspace pass)")
    );
    // A hover title holds the full name, so a prefix is another name: a
    // `.df` document that adds `CustNa` or `cust` must not get the counts of
    // `CustName` or `customer`.
    assert_eq!(line("cust", Some("CustName")), None);
    assert_eq!(line("cust", None), None);
    assert_eq!(line("customer", Some("CustNa")), None);
    assert_eq!(
        line("CUSTOMER", Some("custname")),
        line("customer", Some("CustName"))
    );
    assert_eq!(
        line("customer", Some("Balance")).as_deref(),
        Some("No use found in the last workspace pass")
    );
    assert_eq!(line("nosuch", None), None);
    assert_eq!(line("customer", Some("nosuch")), None);
}

/// A field that only a whole-record statement covers is used: the hover and
/// the `fieldUsage` answer count the same statements.
#[test]
fn a_field_that_only_a_record_statement_covers_is_used() {
    let export = "FIND FIRST customer NO-LOCK.\nEXPORT customer EXCEPT Balance.\n";
    let import = "FIND FIRST customer EXCLUSIVE-LOCK.\nIMPORT customer.\n";
    let ws = Workspace::new(&[("a.p", export), ("b.p", import)], &[]);
    let index = ws.index();
    let customer = ws.table("customer");
    let counts = |field: usize| index.field_counts(customer, field);
    // `Region` (position 1): read by `EXPORT`, written by `IMPORT`.
    let region = counts(1);
    assert_eq!((region.units, region.read, region.write), (2, 1, 1));
    // `Balance` (position 2): `EXCEPT` leaves it out of `EXPORT`.
    let balance = counts(2);
    assert_eq!((balance.units, balance.read, balance.write), (1, 0, 1));
    assert_eq!(
        usage_line(&index, &ws.schema, "customer", Some("Region")).as_deref(),
        Some("Used in 2 units: 1 read, 1 write (last workspace pass)")
    );
    let window = oxabl_pipeline::usage::Window {
        offset: 0,
        limit: 10,
    };
    let listed = index
        .field_usage(&ws.schema, (customer, 1), window)
        .unwrap();
    assert_eq!(
        listed.rows.total, 2,
        "the request lists the same statements"
    );
}

/// A unit that names a field and also covers it in a record statement is one
/// unit.
#[test]
fn a_unit_that_names_a_field_and_covers_it_is_counted_once() {
    let both = "FIND FIRST customer EXCLUSIVE-LOCK.\nDISPLAY customer.Region.\n\
                EXPORT customer.\n";
    let ws = Workspace::new(&[("a.p", both)], &[]);
    let index = ws.index();
    let counts = index.field_counts(ws.table("customer"), 1);
    assert_eq!((counts.units, counts.read, counts.write), (1, 1, 0));
}

#[test]
fn one_unit_is_one_unit_however_many_times_it_names_a_field() {
    let twice = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName customer.CustName.\n\
                 customer.CustName = \"x\".\n";
    let ws = Workspace::new(&[("a.p", twice)], &[]);
    let index = ws.index();
    let counts = index.field_counts(ws.table("customer"), 0);
    assert_eq!((counts.units, counts.read, counts.write), (1, 1, 1));
}

#[test]
fn a_gap_says_that_the_absence_of_a_use_is_not_proof() {
    let dynamic = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
                   h:QUERY-PREPARE(\"FOR EACH customer\").\n";
    let ws = Workspace::new(&[("a.p", READ), ("c.p", dynamic)], &[]);
    let index = ws.index();
    // Every file was read: the reason is the code, not a file.
    assert_eq!(
        usage_line(&index, &ws.schema, "customer", Some("Balance")).as_deref(),
        Some("No use found in the last workspace pass, and some code cannot be analysed")
    );
}

#[test]
fn a_file_that_the_pass_could_not_read_is_named_as_such() {
    let ws = Workspace::new(&[("a.p", READ)], &[]);
    let index = oxabl_pipeline::usage::UsageIndex::build(
        ws.parts.clone(),
        vec![(
            std::path::PathBuf::from("/w/gone.p"),
            "unreadable".to_string(),
        )],
    );
    assert_eq!(
        usage_line(&index, &ws.schema, "customer", Some("Balance")).as_deref(),
        Some("No use found in the last workspace pass, and some files could not be read")
    );
}

fn uses_of<'a>(
    ws: &'a Workspace,
    index: &'a oxabl_pipeline::usage::UsageIndex,
    read: &'a dyn Fn(&Path) -> Option<Arc<str>>,
) -> UsageUses<'a> {
    let root = ws.parts[0].root().and_then(Path::parent).unwrap();
    UsageUses::new(index, &ws.schema, root, read)
}

fn read_file(path: &Path) -> Option<Arc<str>> {
    std::fs::read_to_string(path).ok().map(Arc::from)
}

#[test]
fn the_uses_that_a_new_field_breaks_are_shown_as_path_and_line() {
    let a = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\nDISPLAY customer.CustNa.\n";
    let b = "DISPLAY customer.CustN.\n";
    let ws = Workspace::new(&[("a.p", a), ("b.p", b)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    // `customer.CustNa` would mean the new field; `customer.CustN` is a prefix
    // of both names and the compiler refuses it.
    let (shown, count) = uses.breaking_uses("customer", "CustNa", true, 3);
    assert_eq!(shown, ["a.p:3", "b.p:1"]);
    assert_eq!(count, 2);
    // A field of a new table `cust` is judged against no table of the pass.
    assert_eq!(uses.breaking_uses("cust", "CustNa", true, 3), (vec![], 0));
    // The count is of all the uses, the list of at most `limit`.
    let (shown, count) = uses.breaking_uses("customer", "CustNa", true, 1);
    assert_eq!((shown.len(), count), (1, 2));
    // A name that no use is a prefix of breaks nothing.
    assert_eq!(uses.breaking_uses("customer", "Zip", true, 3), (vec![], 0));
}

#[test]
fn the_uses_that_a_new_table_breaks_are_those_written_as_a_prefix_of_its_name() {
    let a = "FIND FIRST cust NO-LOCK.\n";
    let ws = Workspace::new(&[("a.p", a)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    // The table `cust` that a document adds is the exact name of what the
    // program wrote as an abbreviation.
    assert_eq!(
        uses.breaking_uses("", "cust", false, 3),
        (vec!["a.p:1".to_string()], 1)
    );
    assert_eq!(uses.breaking_uses("", "ordx", false, 3), (vec![], 0));
}

#[test]
fn a_file_that_cannot_be_read_shows_no_line() {
    let a = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\n";
    let ws = Workspace::new(&[("a.p", a)], &[]);
    let index = ws.index();
    let unreadable = |_: &Path| None;
    let uses = uses_of(&ws, &index, &unreadable);
    assert_eq!(uses.breaking_uses("customer", "CustNa", true, 3).0, ["a.p"]);
}

#[test]
fn an_index_is_chosen_unchosen_or_not_known() {
    let by_region = "FOR EACH customer NO-LOCK BY customer.Region:\nEND.\n";
    let ws = Workspace::new(&[("a.p", by_region)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    assert_eq!(uses.index_chosen("customer", "Region"), Some(true));
    assert_eq!(uses.index_chosen("customer", "RegionName"), Some(false));
    assert_eq!(uses.index_chosen("customer", "nosuch"), None);
    assert_eq!(uses.index_chosen("nosuch", "Region"), None);
    // The name of a table that a document adds is no abbreviation of `customer`.
    assert_eq!(uses.index_chosen("cust", "Region"), None);

    // A dynamic query can choose any index: nothing is known to be unchosen.
    let dynamic = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
                   h:QUERY-PREPARE(\"FOR EACH customer\").\n";
    let ws = Workspace::new(&[("a.p", by_region), ("c.p", dynamic)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    assert_eq!(uses.index_chosen("customer", "Region"), Some(true));
    assert_eq!(uses.index_chosen("customer", "RegionName"), None);
}

#[test]
fn a_use_that_the_compiler_may_read_either_way_is_no_use_that_breaks() {
    // The new field takes the name of a field that the unit uses unqualified
    // from another table: the compiler's answer is not known.
    let c = "FIND FIRST customer NO-LOCK.\nFIND FIRST ordhead NO-LOCK.\nDISPLAY OrdNum.\n";
    let ws = Workspace::new(&[("c.p", c)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    assert_eq!(
        uses.breaking_uses("customer", "OrdNum", true, 3),
        (vec![], 0)
    );
}

fn steps(label: &str, event: &str) -> usize {
    oxabl_common::test_tally::counts()
        .expect("the test-panics feature is on")
        .into_iter()
        .filter(|(held, name, _)| held == label && *name == event)
        .map(|(_, _, n)| n)
        .sum()
}

#[test]
fn asking_for_the_index_of_a_finding_builds_no_search_row_and_one_gap_list() {
    // 30 searches of `customer` that choose the `Region` index, and a dynamic
    // query: a rule that asks about 20 indexes reads the rows of the table and
    // never makes a `SearchUsage` of each search, and the gap is made once.
    let searches = "FIND FIRST customer WHERE customer.Region = \"x\" NO-LOCK.\n".repeat(30);
    let dynamic = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
                   h:QUERY-PREPARE(\"FOR EACH customer\").\n";
    let ws = Workspace::new(&[("a.p", &searches), ("c.p", dynamic)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    let answers = oxabl_common::test_tally::within(
        || "choice".to_string(),
        || {
            (0..20)
                .map(|_| uses.index_chosen("customer", "Region"))
                .chain((0..20).map(|_| uses.index_chosen("customer", "RegionName")))
                .collect::<Vec<_>>()
        },
    );
    assert_eq!(answers[0], Some(true));
    assert_eq!(answers[20], None, "the dynamic query can choose any index");
    assert_eq!(steps("choice", SEARCH_STEP), 0);
    assert_eq!(steps("choice", GAP_STEP), 1);
}
