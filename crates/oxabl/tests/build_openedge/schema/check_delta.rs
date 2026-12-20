//! `oxabl build --check-delta` on a real AVM: the delta loads into a scratch
//! database and the affected roots compile against it, so the message is the
//! compiler's own.
//!
//! The scratch tests need `OXABL_OPENEDGE_SCRATCH_CREATE` and
//! `OXABL_OPENEDGE_SCRATCH_COMMAND` (see `schema/mod.rs`). One test runs each
//! row of step WI that has a result: the delta, and the programs that the
//! compiler refuses. WI03 (a changed data type) and WI04 (a new field that
//! makes an abbreviation ambiguous) are not run here: the first needs the index
//! of the field dropped and added again, and the second has no result yet.

use serde_json::Value;

use crate::common::openedge::compile::{Compile, Options, compile_workspace_with};
use crate::schema::workers::json_list;
use crate::setup;

/// `customer` with two indexes and a sequence, as step WI describes its base: a
/// database refuses to drop the last index of a table, so the drop of `CustName`
/// needs another one.
const WI_DF: &str = "ADD SEQUENCE \"NextCust\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n\nADD TABLE \"customer\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"customer\"\n\nADD FIELD \"CustName\" OF \"customer\" AS character\n  FORMAT \"x(30)\"\n  INITIAL \"\"\n  POSITION 2\n  ORDER 10\n\nADD FIELD \"Region\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n  INITIAL \"\"\n  POSITION 3\n  ORDER 20\n\nADD INDEX \"CustName\" ON \"customer\"\n  AREA \"Schema Area\"\n  PRIMARY\n  INDEX-FIELD \"CustName\" ASCENDING\n\nADD INDEX \"Spare\" ON \"customer\"\n  AREA \"Schema Area\"\n  INDEX-FIELD \"CustName\" DESCENDING\n\n";

/// The programs of step WI, by file name.
const PROGRAMS: [(&str, &str); 5] = [
    (
        "a.p",
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName customer.Region.\n",
    ),
    (
        "b.p",
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNam.\n",
    ),
    ("c.p", "DISPLAY NEXT-VALUE(NextCust).\n"),
    (
        "d.p",
        "FOR EACH customer USE-INDEX CustName NO-LOCK:\n  DISPLAY customer.CustName.\nEND.\n",
    ),
    (
        "e.p",
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName + \"x\".\n",
    ),
];

/// A row of step WI: the delta, and the programs that the compiler refuses.
struct Row {
    id: &'static str,
    delta: &'static str,
    refused: &'static [&'static str],
}

const ROWS: [Row; 5] = [
    Row {
        id: "WI01 drop a field that a program reads",
        delta: "DROP FIELD \"Region\" OF \"customer\"\n",
        refused: &["src/a.p"],
    },
    Row {
        id: "WI02 rename a table that programs name",
        delta: "RENAME TABLE \"customer\" TO \"client\"\n",
        refused: &["src/a.p", "src/b.p", "src/d.p", "src/e.p"],
    },
    Row {
        id: "WI05 drop a sequence that a program reads",
        delta: "DROP SEQUENCE \"NextCust\"\n",
        refused: &["src/c.p"],
    },
    Row {
        id: "WI06 drop an index that USE-INDEX names",
        delta: "DROP INDEX \"CustName\" ON \"customer\"\n",
        refused: &["src/d.p"],
    },
    Row {
        id: "WI07 change a format and a label",
        delta: "UPDATE FIELD \"Region\" OF \"customer\"\n  FORMAT \"x(12)\"\n  LABEL \"Area\"\n",
        refused: &[],
    },
];

fn workspace() -> Compile {
    let quote = |items: Vec<String>| {
        items
            .iter()
            .map(|item| format!("{item:?}"))
            .collect::<Vec<_>>()
            .join(", ")
    };
    let extra = format!(
        "[workspace.schema]\nfiles = [\"schema/wi.df\"]\n\n[build.scratch]\ncreate = [{}]\ncommand = [{}]\n",
        quote(json_list("OXABL_OPENEDGE_SCRATCH_CREATE")),
        quote(json_list("OXABL_OPENEDGE_SCRATCH_COMMAND")),
    );
    // The project of these tests has one database, the one the scratch worker
    // connects as `db`: `--check-delta` refuses a project whose declared
    // database is another one.
    let mut target = setup();
    target.databases = vec!["db".to_string()];
    let workspace = compile_workspace_with(
        &target,
        Options {
            extra,
            workers: 1,
            ..Options::default()
        },
    );
    workspace.write("schema/wi.df", WI_DF);
    for (name, text) in PROGRAMS {
        workspace.write(&format!("src/{name}"), text);
    }
    workspace
}

/// The units that the report says have an error, sorted.
fn refused(report: &Value) -> Vec<String> {
    let mut units: Vec<String> = report["roots"]
        .as_array()
        .expect("a list of roots")
        .iter()
        .filter(|root| root["ok"] == false)
        .map(|root| root["unit"].as_str().expect("a unit").to_string())
        .collect();
    units.sort();
    units
}

/// Each row's delta loads into a database made for the run, and the compiler
/// refuses exactly the programs that the results of step WI name.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn the_compiler_refuses_what_a_delta_breaks_and_nothing_else() {
    let workspace = workspace();
    for row in &ROWS {
        workspace.write("delta.df", row.delta);
        let code = i32::from(!row.refused.is_empty());
        let output = workspace.build(&["--check-delta", "delta.df", "--json"], code);
        let report: Value = serde_json::from_slice(&output.stdout).expect("one JSON document");
        eprintln!("EVIDENCE {}: {report}", row.id);
        assert_eq!(refused(&report), row.refused, "{}", row.id);
    }
}

/// A delta that OpenEdge refuses to load is exit 1 with the text of the error
/// file, and nothing compiles.
#[test]
#[ignore = "needs a real AVM; see the module docs"]
fn a_delta_that_does_not_load_is_reported_with_the_error_text() {
    let workspace = workspace();
    // The model accepts an index in an area it has never heard of; the
    // database does not.
    workspace.write(
        "delta.df",
        "ADD INDEX \"ByRegion\" ON \"customer\"\n  AREA \"No Such Area\"\n  INDEX-FIELD \"Region\" ASCENDING\n",
    );

    let output = workspace.build(&["--check-delta", "delta.df", "--json"], 1);

    let report: Value = serde_json::from_slice(&output.stdout).expect("one JSON document");
    eprintln!("EVIDENCE load error: {report}");
    assert!(
        report["load"]["error"]
            .as_str()
            .is_some_and(|text| !text.trim().is_empty()),
        "{report}"
    );
}
