//! `oxabl check` with the `strict.integrity` group on: a `CREATE` that leaves
//! a mandatory field at `?` is reported (IG001), through the binary.
//!
//! The field facts of the database effects are computed only when an enabled
//! rule reads them. IG001 treats a field with no write as not assigned, so a
//! run that left them out would report every `CREATE`. These tests show the
//! rule fires when it is on, stays silent when the program assigns the field,
//! and that a run with only a table-level effects rule on makes no IG001
//! finding. All input is synthetic.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

const SCHEMA: &str = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n\
                      ADD FIELD \"f\" OF \"t\" AS character\n  FORMAT \"x(8)\"\n  INITIAL ?\n  \
                      MANDATORY\n  POSITION 2\n  ORDER 10\n\n\
                      ADD FIELD \"g\" OF \"t\" AS integer\n  FORMAT \">>9\"\n  INITIAL \"0\"\n  \
                      POSITION 3\n  ORDER 20\n\n\
                      ADD INDEX \"k\" ON \"t\"\n  AREA \"Schema Area\"\n  UNIQUE\n  PRIMARY\n  \
                      INDEX-FIELD \"g\" ASCENDING\n\n.\n";

const MISSES: &str = "DO TRANSACTION:\n    CREATE t.\n    t.g = 1.\nEND.\n";
/// Assigns the mandatory field and leaves the unique key at its initial value.
const KEY_MISSED: &str = "DO TRANSACTION:\n    CREATE t.\n    t.f = \"x\".\nEND.\n";
const ASSIGNS: &str = "DO TRANSACTION:\n    CREATE t.\n    t.f = \"x\".\n    t.g = 1.\nEND.\n";

/// `lint` is the body of the `[workspace.lint]` table.
fn workspace(lint: &str, program: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n\n\
             [workspace.lint]\n{lint}\n"
        ),
    )
    .unwrap();
    fs::write(root.join("schema.df"), SCHEMA).unwrap();
    fs::write(root.join("a.p"), program).unwrap();
    dir
}

/// The codes of `oxabl check --json` over `dir`, with its exit code. A run
/// that failed on a file (a rule that panicked) fails the test.
fn check(dir: &Path) -> (Option<i32>, Vec<String>) {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .args(["check", "--no-format", "--json", "."])
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let report: serde_json::Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("{e}\nstdout:\n{stdout}\nstderr:\n{stderr}"));
    assert!(
        report["failures"].as_array().is_none_or(|f| f.is_empty()),
        "{stdout}\n{stderr}"
    );
    let codes = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| d["code"].as_str().unwrap().to_string())
        .collect();
    (output.status.code(), codes)
}

#[test]
fn a_create_that_leaves_a_mandatory_field_unassigned_is_reported() {
    let dir = workspace("enable = [\"strict.integrity\"]", MISSES);
    let (_, codes) = check(dir.path());
    assert_eq!(codes, ["IG001"]);
}

#[test]
fn a_create_that_assigns_the_field_is_not_reported() {
    let dir = workspace("enable = [\"strict.integrity\"]", ASSIGNS);
    let (_, codes) = check(dir.path());
    assert!(!codes.iter().any(|c| c == "IG001"), "{codes:?}");
}

/// A rule over table-level effects (`strict.access`) does not read the field
/// facts, and no integrity rule is on: nothing reports the `CREATE`.
#[test]
fn a_run_with_only_a_table_level_effects_rule_on_makes_no_integrity_finding() {
    let dir = workspace("enable = [\"strict.access\"]", MISSES);
    let (code, codes) = check(dir.path());
    assert!(!codes.iter().any(|c| c.starts_with("IG")), "{codes:?}");
    assert!(code.is_some_and(|c| c <= 1), "{code:?}");
}

/// Both groups on: the table-level rule and the integrity rule share one
/// analysis of the file, and it has the field facts.
#[test]
fn the_integrity_rule_still_fires_beside_a_table_level_rule() {
    let dir = workspace("enable = [\"strict.access\", \"strict.integrity\"]", MISSES);
    let (_, codes) = check(dir.path());
    assert!(codes.iter().any(|c| c == "IG001"), "{codes:?}");
}

/// One rule on by its code, with no other rule that reads the field facts: the
/// rule must ask for them itself, or its first read of a field fails the run.
#[test]
fn each_rule_that_reads_field_facts_gets_them_when_it_is_the_only_one_on() {
    for (rule, program, finds) in [
        ("IG001", MISSES, "IG001"),
        ("IG002", KEY_MISSED, "IG002"),
        ("IG003", MISSES, ""),
        ("ST001", "FIND FIRST t NO-LOCK NO-ERROR.\n", ""),
    ] {
        let dir = workspace(&format!("{rule} = \"warning\""), program);
        let (_, codes) = check(dir.path());
        if !finds.is_empty() {
            assert!(codes.iter().any(|c| c == finds), "{rule}: {codes:?}");
        }
    }
}

/// An include that cannot be found may hold the assignment: no integrity rule
/// reports a statement of the file around it. The same program with the
/// include in place assigns the field, and the same program with no include
/// reference is the case the rules report.
#[test]
fn an_include_that_is_not_found_leaves_the_file_unjudged() {
    let enable = "enable = [\"strict.integrity\"]";
    let program = |include: &str| {
        format!("DO TRANSACTION:\n    CREATE t.\n    {include}\n    t.g = 1.\nEND.\n")
    };
    let reported = workspace(enable, &program(""));
    assert_eq!(check(reported.path()).1, ["IG001"]);
    let lost = workspace(enable, &program("{setf.i}"));
    let (_, codes) = check(lost.path());
    assert!(!codes.iter().any(|c| c.starts_with("IG")), "{codes:?}");
    let found = workspace(enable, &program("{setf.i}"));
    fs::write(found.path().join("setf.i"), "t.f = \"x\".\n").unwrap();
    let (_, codes) = check(found.path());
    assert!(!codes.iter().any(|c| c.starts_with("IG")), "{codes:?}");
}

/// A project with the tables `customer` and `custtype` (so that `custo` is a
/// unique abbreviation and `cust` is ambiguous) and the rules on.
fn abbreviation_project(lint: &str, program: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path();
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"p\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n\n\
             [workspace.lint]\n{lint}\n"
        ),
    )
    .unwrap();
    fs::write(
        root.join("schema.df"),
        "ADD TABLE \"customer\"\n  AREA \"Schema Area\"\n\n\
         ADD FIELD \"CustName\" OF \"customer\" AS character\n  FORMAT \"x(8)\"\n  INITIAL \"\"\n  \
         POSITION 2\n  ORDER 10\n\n\
         ADD TABLE \"custtype\"\n  AREA \"Schema Area\"\n\n\
         ADD FIELD \"Code\" OF \"custtype\" AS character\n  FORMAT \"x(8)\"\n  INITIAL \"\"\n  \
         POSITION 2\n  ORDER 10\n\n.\n",
    )
    .unwrap();
    fs::write(root.join("a.p"), program).unwrap();
    dir
}

/// `oxabl check --fix` must not turn a buffer of a temp-table into a buffer of
/// the database table that the temp-table name abbreviates.
#[test]
fn check_fix_leaves_a_buffer_of_a_temp_table_alone() {
    let program = "DEFINE TEMP-TABLE custo NO-UNDO FIELD x AS CHARACTER.\n\
                   DEFINE BUFFER bc FOR custo.\nFIND FIRST bc NO-LOCK NO-ERROR.\n";
    let dir = abbreviation_project("enable = [\"style\"]", program);
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--fix", "--no-format", "a.p"])
        .output()
        .unwrap();
    let after = fs::read_to_string(dir.path().join("a.p")).unwrap();
    assert_eq!(after, program, "{output:?}");
    let (_, codes) = check(dir.path());
    assert!(!codes.iter().any(|c| c == "ST001"), "{codes:?}");
}

/// The same program with a name that is a database table: the fix applies.
#[test]
fn check_fix_writes_the_full_name_of_an_abbreviated_database_table() {
    let program = "DEFINE BUFFER bc FOR custo.\nFIND FIRST bc NO-LOCK NO-ERROR.\n";
    let dir = abbreviation_project("enable = [\"style\"]", program);
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--fix", "--no-format", "a.p"])
        .output()
        .unwrap();
    let after = fs::read_to_string(dir.path().join("a.p")).unwrap();
    assert_eq!(
        after, "DEFINE BUFFER bc FOR customer.\nFIND FIRST bc NO-LOCK NO-ERROR.\n",
        "{output:?}"
    );
}

/// An include that did not arrive may define the name as a temp-table, so
/// `oxabl check --fix` must leave the file as it is, and ST001 stays silent.
#[test]
fn check_fix_leaves_a_name_alone_when_an_include_did_not_arrive() {
    let program = "{ttdefs.i}\nFIND FIRST custo NO-ERROR.\nDISPLAY custo.CustName.\n";
    let dir = abbreviation_project("enable = [\"style\"]", program);
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--fix", "--no-format", "a.p"])
        .output()
        .unwrap();
    let after = fs::read_to_string(dir.path().join("a.p")).unwrap();
    assert_eq!(after, program, "{output:?}");
    let (_, codes) = check(dir.path());
    assert!(!codes.iter().any(|c| c == "ST001"), "{codes:?}");
}

/// An include that is not on the path may define a temp-table `custo`:
/// `oxabl check --fix` must not write the name of the database table.
#[test]
fn check_fix_leaves_an_abbreviated_name_alone_when_an_include_did_not_arrive() {
    let program = "{ttdefs.i}\nFIND FIRST custo NO-ERROR.\nDISPLAY custo.CustName.\n";
    let dir = abbreviation_project("enable = [\"style\"]", program);
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--fix", "--no-format", "a.p"])
        .output()
        .unwrap();
    let after = fs::read_to_string(dir.path().join("a.p")).unwrap();
    assert_eq!(after, program, "{output:?}");
    let (_, codes) = check(dir.path());
    assert!(!codes.iter().any(|c| c == "ST001"), "{codes:?}");
    // Control: with the include read and no table of that name in it, the
    // name is reported.
    let config = dir.path().join("oxabl.toml");
    let mut text = fs::read_to_string(&config).unwrap();
    text.push_str("\n[workspace.sources]\ninclude_paths = [\".\"]\n");
    fs::write(&config, text).unwrap();
    fs::write(
        dir.path().join("ttdefs.i"),
        "DEFINE VARIABLE v AS INTEGER NO-UNDO.\n",
    )
    .unwrap();
    let (_, codes) = check(dir.path());
    assert!(codes.iter().any(|c| c == "ST001"), "{codes:?}");
}
