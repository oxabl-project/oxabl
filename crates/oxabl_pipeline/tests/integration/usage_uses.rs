//! What a client shows beside a table or a field from the last workspace pass:
//! the counts of a hover and the answers that the `.df` rules ask for.

use std::path::Path;
use std::sync::Arc;

use oxabl_pipeline::schema_lint::SchemaUses;
use oxabl_pipeline::usage::{
    GAP_STEP, SEARCH_STEP, UsageUses, add_usage_line, resolve_table_name, usage_line,
};

use oxabl_schema::TableId;

use crate::usage_index::Workspace;

const READ: &str = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
const WRITE: &str = "FIND FIRST customer EXCLUSIVE-LOCK.\ncustomer.CustName = \"x\".\n";

fn customer_id(ws: &Workspace) -> TableId {
    resolve_table_name(&ws.schema, None, "customer").expect("the schema has it")
}

#[test]
fn a_field_and_a_table_are_counted_by_the_units_that_name_them() {
    let ws = Workspace::new(&[("a.p", READ), ("b.p", WRITE)], &[]);
    let index = ws.index();
    // The line that a hover with that title gets.
    let line = |table: &str, field: Option<&str>| {
        let title = match field {
            Some(field) => format!("FIELD {table}.{field} AS CHARACTER"),
            None => format!("TABLE {table}"),
        };
        let mut hover = format!("```abl\n{title}\n```");
        let before = hover.len();
        add_usage_line(&mut hover, &index, &ws.schema);
        hover.get(before + 2..).map(str::to_string)
    };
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
        usage_line(&index, &ws.schema, customer_id(&ws), Some("Region")).as_deref(),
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

/// A temp-table that copies a field is no access of the database field: the
/// hover and the `fieldUsage` answer do not count a name of the copy.
#[test]
fn a_name_of_a_temp_table_copy_is_no_use_of_the_database_field() {
    let copy = "DEFINE TEMP-TABLE tt LIKE customer.\nFIND FIRST tt.\nDISPLAY tt.Region.\n";
    let ws = Workspace::new(&[("a.p", copy)], &[]);
    let index = ws.index();
    let customer = ws.table("customer");
    let counts = index.field_counts(customer, 1);
    assert_eq!((counts.units, counts.read, counts.write), (0, 0, 0));
    let window = oxabl_pipeline::usage::Window {
        offset: 0,
        limit: 10,
    };
    let listed = index
        .field_usage(&ws.schema, (customer, 1), window)
        .unwrap();
    assert_eq!(listed.rows.total, 0);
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
        usage_line(&index, &ws.schema, customer_id(&ws), Some("Balance")).as_deref(),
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
        usage_line(&index, &ws.schema, customer_id(&ws), Some("Balance")).as_deref(),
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
    let (shown, count) = uses.breaking_uses(None, &new_field("customer", "CustNa"), 3);
    assert_eq!(shown, ["a.p:3", "b.p:1"]);
    assert_eq!(count, 2);
    // A field of a new table `cust` is judged against no table of the pass.
    assert_eq!(
        uses.breaking_uses(None, &new_field("cust", "CustNa"), 3),
        (vec![], 0)
    );
    // The count is of all the uses, the list of at most `limit`.
    let (shown, count) = uses.breaking_uses(None, &new_field("customer", "CustNa"), 1);
    assert_eq!((shown.len(), count), (1, 2));
    // A name that no use is a prefix of breaks nothing.
    assert_eq!(
        uses.breaking_uses(None, &new_field("customer", "Zip"), 3),
        (vec![], 0)
    );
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
        uses.breaking_uses(None, &SchemaObject::Table("cust"), 3),
        (vec!["a.p:1".to_string()], 1)
    );
    assert_eq!(
        uses.breaking_uses(None, &SchemaObject::Table("ordx"), 3),
        (vec![], 0)
    );
}

#[test]
fn a_file_that_cannot_be_read_shows_no_line() {
    let a = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\n";
    let ws = Workspace::new(&[("a.p", a)], &[]);
    let index = ws.index();
    let unreadable = |_: &Path| None;
    let uses = uses_of(&ws, &index, &unreadable);
    assert_eq!(
        uses.breaking_uses(None, &new_field("customer", "CustNa"), 3)
            .0,
        ["a.p"]
    );
}

#[test]
fn an_index_is_chosen_unchosen_or_not_known() {
    let by_region = "FOR EACH customer NO-LOCK BY customer.Region:\nEND.\n";
    let ws = Workspace::new(&[("a.p", by_region)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    assert_eq!(uses.index_chosen(None, "customer", "Region"), Some(true));
    assert_eq!(
        uses.index_chosen(None, "customer", "RegionName"),
        Some(false)
    );
    assert_eq!(uses.index_chosen(None, "customer", "nosuch"), None);
    assert_eq!(uses.index_chosen(None, "nosuch", "Region"), None);
    // The name of a table that a document adds is no abbreviation of `customer`.
    assert_eq!(uses.index_chosen(None, "cust", "Region"), None);

    // A dynamic query can choose any index: nothing is known to be unchosen.
    let dynamic = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
                   h:QUERY-PREPARE(\"FOR EACH customer\").\n";
    let ws = Workspace::new(&[("a.p", by_region), ("c.p", dynamic)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    assert_eq!(uses.index_chosen(None, "customer", "Region"), Some(true));
    assert_eq!(uses.index_chosen(None, "customer", "RegionName"), None);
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
        uses.breaking_uses(None, &new_field("customer", "OrdNum"), 3),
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
                .map(|_| uses.index_chosen(None, "customer", "Region"))
                .chain((0..20).map(|_| uses.index_chosen(None, "customer", "RegionName")))
                .collect::<Vec<_>>()
        },
    );
    assert_eq!(answers[0], Some(true));
    assert_eq!(answers[20], None, "the dynamic query can choose any index");
    assert_eq!(steps("choice", SEARCH_STEP), 0);
    assert_eq!(steps("choice", GAP_STEP), 1);
}

// `object_uses`: the places that use one table, field, index or sequence, for
// the rule that reports a `DROP` or a `RENAME` of it (DF013).

use oxabl_lint::SchemaObject;
use oxabl_pipeline::usage::ROW_STEP;

fn field(name: &'static str) -> SchemaObject<'static> {
    SchemaObject::Field {
        table: "customer",
        name,
    }
}

fn index(name: &'static str) -> SchemaObject<'static> {
    SchemaObject::Index {
        table: "customer",
        name,
    }
}

/// The places of `object` as `path:line`, and the count.
/// A field that a change adds.
fn new_field<'a>(table: &'a str, name: &'a str) -> SchemaObject<'a> {
    SchemaObject::Field { table, name }
}

/// The answer for one object alone.
fn object_uses(
    uses: &UsageUses<'_>,
    object: &SchemaObject<'_>,
    limit: usize,
) -> Option<(Vec<String>, usize)> {
    uses.object_uses(None, std::slice::from_ref(object), limit)
        .pop()
        .flatten()
}

fn places(uses: &UsageUses<'_>, object: &SchemaObject<'_>, limit: usize) -> (Vec<String>, usize) {
    object_uses(uses, object, limit).expect("the pass has it")
}

#[test]
fn a_field_is_used_where_it_is_named_or_covered_as_part_of_a_record() {
    let named = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.Region.\n";
    let other = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
    let record = "FIND FIRST customer NO-LOCK.\nEXPORT customer.\n";
    let ws = Workspace::new(&[("a.p", named), ("b.p", other), ("c.p", record)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    // The named reference and the record statement; the use of `CustName` is
    // another field's.
    assert_eq!(
        places(&uses, &field("Region"), 10),
        (vec!["a.p:2".to_string(), "c.p:2".to_string()], 2)
    );
    // A spelling in any case is the same field.
    assert_eq!(places(&uses, &field("REGION"), 10).1, 2);
    // The count is of all the places, the list of at most `limit`.
    assert_eq!(places(&uses, &field("Region"), 1).0.len(), 1);
    assert_eq!(places(&uses, &field("Region"), 1).1, 2);
    // A field no unit names: only the record statement covers it. Control: the
    // count is not "every use of the table".
    assert_eq!(places(&uses, &field("Balance"), 10).1, 1);
}

#[test]
fn a_table_is_used_by_every_kind_of_row_that_names_it() {
    let a = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n";
    let buffer = "DEFINE BUFFER b FOR customer.\n";
    let other = "FIND FIRST ordhead NO-LOCK.\n";
    let ws = Workspace::new(&[("a.p", a), ("buf.p", buffer), ("o.p", other)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    let (shown, count) = places(&uses, &SchemaObject::Table("CUSTOMER"), 10);
    // The statement, the field and the buffer's table name; `o.p` is another
    // table's.
    assert!(count >= 3, "{shown:?}");
    assert!(shown.iter().any(|p| p.starts_with("a.p:")), "{shown:?}");
    assert!(shown.iter().any(|p| p.starts_with("buf.p:")), "{shown:?}");
    assert!(!shown.iter().any(|p| p.starts_with("o.p:")), "{shown:?}");
}

#[test]
fn an_index_is_used_where_a_search_chooses_it() {
    let chosen = "FOR EACH customer NO-LOCK USE-INDEX Region:\nEND.\n";
    let other = "FOR EACH customer NO-LOCK USE-INDEX CustName:\nEND.\n";
    let ws = Workspace::new(&[("a.p", chosen), ("b.p", other)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    assert_eq!(
        places(&uses, &self::index("Region"), 10),
        (vec!["a.p:1".to_string()], 1)
    );
    // Control: an index that no search chose has a count of 0, not "not known".
    assert_eq!(places(&uses, &self::index("RegionName"), 10), (vec![], 0));
}

#[test]
fn an_object_that_the_pass_does_not_have_is_not_known() {
    let ws = Workspace::new(&[("a.p", READ)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    for object in [
        SchemaObject::Table("nosuch"),
        field("nosuch"),
        index_named("nosuch"),
        SchemaObject::Field {
            table: "nosuch",
            name: "CustName",
        },
        SchemaObject::Sequence("nosuch"),
    ] {
        assert_eq!(object_uses(&uses, &object, 3), None, "{object:?}");
    }
    // Control: a name the pass has answers.
    assert!(object_uses(&uses, &field("CustName"), 3).is_some());
}

fn index_named(name: &'static str) -> SchemaObject<'static> {
    index(name)
}

#[test]
fn a_gap_adds_no_use_and_a_use_in_text_no_file_wrote_has_no_place() {
    // A dynamic query can use any field. The count stays at the uses that the
    // rows show, and a count of 0 stays 0.
    let dynamic = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
                   h:QUERY-PREPARE(\"FOR EACH customer\").\n";
    let ws = Workspace::new(&[("a.p", READ), ("c.p", dynamic)], &[]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    assert_eq!(places(&uses, &field("CustName"), 10).1, 1);
    assert_eq!(places(&uses, &field("Balance"), 10), (vec![], 0));
}

#[test]
fn a_use_in_an_include_that_two_roots_expand_is_one_place() {
    let include = "DISPLAY customer.Region.\n";
    let a = "FIND FIRST customer NO-LOCK.\n{shared.i}\n";
    let b = "FIND FIRST customer NO-LOCK.\n{shared.i}\n";
    let ws = Workspace::new(&[("a.p", a), ("b.p", b)], &[("shared.i", include)]);
    let index = ws.index();
    let uses = uses_of(&ws, &index, &read_file);
    let (shown, count) = places(&uses, &field("Region"), 10);
    assert_eq!((shown.len(), count), (1, 1), "{shown:?}");
    assert!(shown[0].starts_with("shared.i:"), "{shown:?}");
}

#[test]
fn the_work_is_the_rows_of_the_one_table() {
    // A workspace with many uses of another table adds no step: the walk reads
    // the rows of the asked table. The second input has one field name shared
    // by the two tables.
    let ordhead = "FIND FIRST ordhead NO-LOCK.\nDISPLAY ordhead.OrdNum.\n".repeat(50);
    let small = Workspace::new(&[("a.p", READ)], &[]);
    let large = Workspace::new(&[("a.p", READ), ("o.p", &ordhead)], &[]);
    let rows_read = |ws: &Workspace, label: &'static str| {
        let index = ws.index();
        let uses = uses_of(ws, &index, &read_file);
        oxabl_common::test_tally::within(
            || label.to_string(),
            || object_uses(&uses, &field("CustName"), 3),
        );
        steps(label, ROW_STEP)
    };
    let (small_steps, large_steps) = (
        rows_read(&small, "object-small"),
        rows_read(&large, "object-large"),
    );
    assert!(small_steps > 0, "the walk reads rows");
    assert_eq!(small_steps, large_steps);
}

#[test]
fn a_sequence_is_used_where_the_graph_has_an_edge_of_its_name() {
    use oxabl_pipeline::{LintPipeline, PipelineConfig, ReverseGraph};
    use oxabl_schema::test_support::schema_from_df;
    use oxabl_workspace::InMemoryFileSystem;

    let head = "DEFINE VARIABLE i AS INT64 NO-UNDO.\n";
    let mut fs = InMemoryFileSystem::new();
    let mut files = Vec::new();
    for (name, text) in [
        ("cust.p", format!("{head}i = NEXT-VALUE(Cust-Seq).\n")),
        ("other.p", format!("{head}i = NEXT-VALUE(Order-Seq).\n")),
        (
            "dyn.p",
            format!(
                "DEFINE VARIABLE n AS CHARACTER NO-UNDO.\n{head}i = DYNAMIC-NEXT-VALUE(n, \"db\").\n"
            ),
        ),
    ] {
        let path = std::path::PathBuf::from(format!("/proj/{name}"));
        fs.insert(path.clone(), text);
        files.push(path);
    }
    let config = PipelineConfig {
        include_paths: vec![std::path::PathBuf::from("/proj")],
        schema: schema_from_df(
            "ADD SEQUENCE \"Cust-Seq\"\n  INITIAL 1\n\nADD SEQUENCE \"Order-Seq\"\n  INITIAL 1\n",
        ),
        schema_loaded: true,
        ..PipelineConfig::default()
    };
    let pipeline = LintPipeline::new(&config, &fs).with_known_files(&files);
    let graph = ReverseGraph::build(&pipeline, &files);
    let index = oxabl_pipeline::usage::UsageIndex::build(Vec::new(), Vec::new());
    let root = std::path::Path::new("/proj");
    let read = |path: &Path| fs_text(&fs, path);
    let uses = UsageUses::new(&index, &config.schema, root, &read).with_graph(&graph);
    // `Cust-Seq` is named by one file; the dynamic call can read any sequence
    // and is not counted.
    let seq = SchemaObject::Sequence("CUST-SEQ");
    let (shown, count) = object_uses(&uses, &seq, 3).expect("known");
    assert_eq!((shown, count), (vec!["cust.p:2".to_string()], 1));
    // Control: the other sequence has its own file, and a sequence the schema
    // lacks is not known.
    assert_eq!(
        object_uses(&uses, &SchemaObject::Sequence("Order-Seq"), 3).map(|(_, n)| n),
        Some(1)
    );
    assert_eq!(object_uses(&uses, &SchemaObject::Sequence("Nope"), 3), None);
    // With no graph the answer is "not known", not "no use".
    let plain = UsageUses::new(&index, &config.schema, root, &read);
    assert_eq!(object_uses(&plain, &seq, 3), None);
}

fn fs_text(fs: &oxabl_workspace::InMemoryFileSystem, path: &Path) -> Option<Arc<str>> {
    use oxabl_workspace::FileSystem;
    fs.read(path).ok()
}
