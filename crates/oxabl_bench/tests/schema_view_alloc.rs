//! The schema view costs time in proportion to the number of `.df` files.
//!
//! A layout with one `.df` file for each table is common. A view that copied
//! the schema of the files before it for each file would allocate in proportion
//! to the square of the number of files. This test builds a workspace of one
//! table for each file, takes the view of it for `FEW` files and for `MANY`
//! files, and fails when the second one allocates much more than `MANY / FEW`
//! times the first. All input is synthetic.

use std::path::{Path, PathBuf};

use oxabl_bench::alloc::{Counting, measure_here};
use oxabl_pipeline::{ConfigOverrides, schema_view};

#[global_allocator]
static ALLOCATOR: Counting = Counting;

const FEW: usize = 100;
const MANY: usize = 200;
const FIELDS: usize = 20;

/// Linear growth gives 2.0 for `MANY / FEW` = 2 and quadratic growth about 4.
const MAX_GROWTH: f64 = 2.6;

fn table_file(at: usize) -> String {
    let mut text = format!("ADD TABLE \"t{at}\"\n  AREA \"Data\"\n\n");
    for field in 0..FIELDS {
        text.push_str(&format!(
            "ADD FIELD \"f{field}\" OF \"t{at}\" AS character\n  FORMAT \"x(8)\"\n  LABEL \"Field {field}\"\n\n"
        ));
    }
    text.push_str(&format!(
        "ADD INDEX \"i\" ON \"t{at}\"\n  UNIQUE\n  PRIMARY\n  INDEX-FIELD \"f0\" ASCENDING\n\n.\n"
    ));
    text
}

fn workspace(files: usize) -> PathBuf {
    let dir = std::env::temp_dir().join(format!(
        "oxabl-schema-view-alloc-{}-{files}",
        std::process::id()
    ));
    std::fs::create_dir_all(&dir).unwrap();
    let names: Vec<String> = (0..files).map(|at| format!("\"t{at}.df\"")).collect();
    std::fs::write(
        dir.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"w\"\n[workspace.schema]\nfiles = [{}]\n",
            names.join(", ")
        ),
    )
    .unwrap();
    for at in 0..files {
        std::fs::write(dir.join(format!("t{at}.df")), table_file(at)).unwrap();
    }
    dir
}

/// The bytes that one view of `files` files requested.
fn view_bytes(root: &Path, files: usize) -> u64 {
    let anchor = root.join("a.p");
    // One view first, so the lazy statics are not counted.
    let overrides = ConfigOverrides::default();
    let _ = schema_view(&anchor, &overrides);
    let (view, usage) = measure_here(|| schema_view(&anchor, &overrides));
    assert_eq!(view.databases.len(), files, "the view lost files");
    assert!(
        view.databases
            .iter()
            .all(|d| d.complete && d.tables.len() == 1),
        "each file declares one table"
    );
    usage.bytes
}

#[test]
fn the_schema_view_allocates_in_proportion_to_the_number_of_files() {
    let few_root = workspace(FEW);
    let many_root = workspace(MANY);
    let few = view_bytes(&few_root, FEW);
    let many = view_bytes(&many_root, MANY);
    std::fs::remove_dir_all(&few_root).unwrap();
    std::fs::remove_dir_all(&many_root).unwrap();
    let growth = many as f64 / few as f64;
    eprintln!("{few} bytes for {FEW} files, {many} for {MANY}: {growth:.2} times");
    assert!(
        growth <= MAX_GROWTH,
        "{growth:.2} times the bytes for {} times the files, over {MAX_GROWTH}",
        MANY / FEW
    );
}
