//! The load of a `.df` whose records of one table are not together. The merge
//! reserves for a run of records of a table, and a run of one record must not
//! copy the vector of the table for each record.

use std::fmt::Write as _;
use std::path::PathBuf;

use oxabl_bench::alloc::{Counting, measure_here};
use oxabl_schema::SchemaLoader;
use oxabl_workspace::InMemoryFileSystem;

#[global_allocator]
static ALLOCATOR: Counting = Counting;

const FIELDS: usize = 1_000;

/// The bytes that the load of two tables asks for. `grouped` gives each table
/// its fields together, else the fields of the two take turns.
fn bytes_of_load(grouped: bool) -> u64 {
    let mut text = String::from("ADD TABLE \"a\"\n\nADD TABLE \"b\"\n\n");
    for at in 0..2 * FIELDS {
        let (table, field) = if grouped {
            (["a", "b"][at / FIELDS], at % FIELDS)
        } else {
            (["a", "b"][at % 2], at / 2)
        };
        write!(text, "ADD FIELD \"f{field}\" OF \"{table}\" AS integer\n\n").expect("a String");
    }
    let path = PathBuf::from("/a.df");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(path.clone(), text);
    let ((schema, diagnostics), usage) =
        measure_here(|| SchemaLoader::load_files(std::slice::from_ref(&path), &fs));
    assert_eq!(diagnostics, []);
    for (_, table) in schema.tables() {
        assert_eq!(table.fields.len(), FIELDS);
        assert_eq!(table.fields.capacity(), FIELDS);
    }
    usage.bytes
}

#[test]
fn records_that_take_turns_cost_no_copy_for_each_record() {
    let grouped = bytes_of_load(true);
    let turns = bytes_of_load(false);
    let shown = format!("grouped {grouped} bytes, in turns {turns} bytes");
    assert!(turns < grouped * 2, "{shown}");
    // Records that are together take their vector once, at its final size.
    assert!(grouped * 4 < turns * 3, "{shown}");
}
