//! The counts of the lenses of a `.df` document (`object_use`), asked of the
//! daemon in the process. A lens and a references answer for one object read
//! one fact, so each test puts the two side by side.

use oxabl_daemon_protocol::method;
use oxabl_pipeline::schema_document::{GapSummary, ObjectUse, SchemaObject, object_use};
use serde_json::json;

use super::df_references::{
    DYNAMIC_FIELD, Daemon, NOT_A_TABLE, code_places, field, index, table, workspace,
};

impl Daemon {
    /// What the last workspace pass says of `object`, as a lens shows it.
    fn lens(&self, object: &SchemaObject) -> ObjectUse {
        oxabl_daemon::usage::wait_for_index(&self.host, &self.root, &|| false)
            .expect("the pass has usage");
        let latest = oxabl_daemon::usage::latest(&self.host, &self.root).expect("a pass");
        let gaps = GapSummary::of(latest.index());
        object_use(latest.index(), latest.schema(), &gaps, object).expect("the pass has it")
    }
}

impl Daemon {
    /// Every row of the field in the usage index, the statements that cover it
    /// as a record too.
    fn lens_rows(&self, object: &SchemaObject) -> Option<Vec<oxabl_pipeline::usage::FieldUseRow>> {
        let SchemaObject::Field { table, field } = object else {
            return None;
        };
        let latest = oxabl_daemon::usage::latest(&self.host, &self.root)?;
        let schema = latest.schema();
        let id = schema.table_id(&oxabl_schema::fold_atom(table))?;
        let def = schema.get_by_id(id)?;
        let position = def
            .fields
            .iter()
            .position(|f| f.display_name.eq_ignore_ascii_case(field))?;
        let window = oxabl_pipeline::usage::Window {
            offset: 0,
            limit: 1_000,
        };
        Some(
            latest
                .index()
                .field_usage(schema, (id, position), window)?
                .rows
                .rows,
        )
    }
}

fn lens_places(found: &ObjectUse) -> Vec<(std::path::PathBuf, u32, u32)> {
    let mut places: Vec<(std::path::PathBuf, u32, u32)> = found
        .places
        .iter()
        .map(|place| (place.path.clone(), place.start, place.end))
        .collect();
    places.sort();
    places
}

/// Statements that cover every field of the table as a record and name none:
/// find references does not list them, and neither does a lens.
const WHOLE_RECORD: &str = "DEFINE TEMP-TABLE tt LIKE customer.\nFIND FIRST customer NO-LOCK.\n\
    EXPORT customer.\nCREATE tt.\nBUFFER-COPY customer TO tt.\nDISPLAY customer.CustNum.\n";

#[test]
fn the_places_of_a_field_from_a_df_are_those_of_its_lens() {
    let dir = workspace(&[("src/whole.p", WHOLE_RECORD)]);
    let daemon = Daemon::start(dir.path());
    for name in ["CustNum", "CustName"] {
        let from_df = code_places(&daemon.query(field(name), false));
        let found = daemon.lens(&field(name));
        assert_eq!(lens_places(&found), from_df, "{name}");
        assert_eq!(
            usize::try_from(found.count).unwrap(),
            from_df.len(),
            "{name}"
        );
        assert!(found.incomplete.is_empty(), "{:?}", found.incomplete);
    }
    // The control: the statements are rows of the field, so a lens that counted
    // every row would not agree with the places above.
    let rows = daemon
        .lens_rows(&field("CustName"))
        .expect("the pass has the field");
    assert!(rows.iter().any(|row| row.whole_record), "{rows:?}");
}

#[test]
fn the_lens_of_a_table_counts_the_units_that_the_table_usage_answer_lists() {
    let dir = workspace(&[]);
    let mut daemon = Daemon::start(dir.path());
    let found = daemon.lens(&table());
    let answer = daemon
        .dispatch
        .call(
            &daemon.host,
            &mut daemon.client,
            method::TABLE_USAGE,
            json!({"table": "customer"}),
        )
        .unwrap();
    let units = answer["value"]["totalUnits"].as_u64().unwrap();
    assert_eq!(u64::from(found.count), units, "{answer}");
    assert_eq!(
        found.count, 2,
        "a.p and b.p (through rd.i); d.p reads another table"
    );
    assert!(found.incomplete.is_empty());
    // Only `a.p` writes.
    assert_eq!(found.writers, 1);
}

#[test]
fn the_lens_of_an_index_counts_the_searches_that_chose_it_named_or_not() {
    let dir = workspace(&[]);
    let daemon = Daemon::start(dir.path());
    let found = daemon.lens(&index("Region"));
    assert_eq!(found.count, 1, "the one search that USE-INDEX names it");
    assert!(found.incomplete.is_empty(), "{:?}", found.incomplete);
    // `CustNum` is chosen by the equality of the first search, not named.
    let found = daemon.lens(&index("CustNum"));
    assert!(found.count >= 1, "a search chose it without naming it");
}

#[test]
fn a_field_named_at_run_time_marks_the_counts() {
    let dir = workspace(&[("src/dyn.p", DYNAMIC_FIELD)]);
    let daemon = Daemon::start(dir.path());
    for object in [table(), field("CustNum")] {
        let found = daemon.lens(&object);
        assert!(
            found
                .incomplete
                .contains(&"a field is named at run time".to_string()),
            "{object:?}: {:?}",
            found.incomplete
        );
    }
}

#[test]
fn a_name_that_cannot_be_a_table_leaves_the_counts_exact() {
    let dir = workspace(&[("src/widget.p", NOT_A_TABLE)]);
    let daemon = Daemon::start(dir.path());
    for object in [table(), field("CustNum")] {
        let found = daemon.lens(&object);
        assert!(
            found.incomplete.is_empty(),
            "{object:?}: {:?}",
            found.incomplete
        );
    }
}

#[test]
fn an_abbreviated_use_is_one_place_in_the_lens_as_in_the_references() {
    let reads = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\n";
    let dir = workspace(&[("src/short.p", reads)]);
    let daemon = Daemon::start(dir.path());
    let places = code_places(&daemon.query(field("CustName"), false));
    let found = daemon.lens(&field("CustName"));
    assert_eq!(lens_places(&found), places);
}

#[test]
fn a_search_whose_use_index_cannot_be_placed_is_still_counted_by_the_lens() {
    let filler = "customer.CustNum = 1 AND ".repeat(400);
    let long = format!(
        "FIND FIRST customer WHERE {filler}customer.CustNum = 2 USE-INDEX Region NO-LOCK.\n"
    );
    let dir = workspace(&[("src/long.p", &long)]);
    let daemon = Daemon::start(dir.path());
    // Both searches choose the index; only the one of `a.p` has a place.
    assert_eq!(daemon.lens(&index("Region")).count, 2);
    assert_eq!(code_places(&daemon.query(index("Region"), false)).len(), 1);
}
