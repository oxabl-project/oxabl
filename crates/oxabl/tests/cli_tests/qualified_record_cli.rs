//! `database.table` as the operand of a function that takes a record, such as
//! `AVAILABLE sports.customer`. It has the shape of `table.field`.

use std::process::Command;

const OXABL_BIN: &str = env!("CARGO_BIN_EXE_oxabl");

const CONFIG: &str = "[workspace]\nname = \"records\"\n[workspace.schema]\nfiles = [\"s.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"acct\"\nADD FIELD \"ka\" OF \"acct\" AS character\n\
    ADD TABLE \"other\"\nADD FIELD \"kb\" OF \"other\" AS character\n";

/// The findings of `oxabl check` for `source`, as `line:column code name`.
#[track_caller]
fn findings(source: &str) -> Vec<String> {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("s.df", SCHEMA), ("t.p", source)] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let output = Command::new(OXABL_BIN)
        .args(["check", "--no-format", "t.p"])
        .current_dir(dir.path())
        .output()
        .unwrap();
    assert!(
        matches!(output.status.code(), Some(0 | 1)),
        "{:?}: {}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    text.lines()
        .filter_map(|line| {
            let line = line.strip_prefix("t.p:")?;
            let (at, rest) = line.split_once(": ")?;
            let code = rest.split_once('[')?.1.split_once(']')?.0;
            let name = rest.split('`').nth(1).unwrap_or("");
            Some(format!("{at} {code} {name}"))
        })
        .collect()
}

/// `statement` at the top of a program and in the body of a trigger.
fn in_both_places(statement: &str) -> [String; 2] {
    [
        statement.to_string(),
        format!("ON FIND OF s.acct DO:\n{statement}END.\n"),
    ]
}

#[test]
fn a_record_function_takes_a_table_with_its_database() {
    for condition in [
        "AVAILABLE s.acct",
        "NOT AVAILABLE(s.acct)",
        "AVAIL s.acct",
        "AMBIGUOUS s.acct",
        "LOCKED s.acct",
        "LOCKED(s.acct)",
        "LOCKED s.acct OR AVAILABLE s.acct",
        "NEW(s.acct)",
        "CURRENT-CHANGED s.acct",
        "ERROR(s.acct)",
        "ROWID(s.acct) = ?",
        "RECID(s.acct) = ?",
        "RECORD-LENGTH(s.acct) > 0",
        "AVAILABLE s._file",
        "CAN-FIND(FIRST other WHERE RECID(other) = RECID(s.acct))",
    ] {
        for source in in_both_places(&format!("IF {condition} THEN MESSAGE \"x\".\n")) {
            assert_eq!(findings(&source), Vec::<String>::new(), "{source}");
        }
    }
}

#[test]
fn a_table_that_the_database_does_not_have_is_reported() {
    for source in in_both_places("IF AVAILABLE s.nope THEN MESSAGE \"x\".\n") {
        let found = findings(&source);
        assert!(
            found
                .iter()
                .any(|finding| finding.ends_with("LINT0003 nope")),
            "{found:?}"
        );
    }
}

#[test]
fn a_function_that_takes_a_value_still_reads_a_field() {
    assert_eq!(
        findings("FIND FIRST acct NO-LOCK NO-ERROR.\nMESSAGE LENGTH(acct.other).\n"),
        ["2:21 LINT0003 other"]
    );
}

/// The `direct:` rows of `oxabl explain` for `source`.
#[track_caller]
fn direct_effects(source: &str) -> Vec<String> {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("s.df", SCHEMA), ("t.p", source)] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let output = Command::new(OXABL_BIN)
        .args(["explain", "t.p"])
        .current_dir(dir.path())
        .output()
        .unwrap();
    assert!(output.status.success(), "{source}");
    String::from_utf8_lossy(&output.stdout)
        .lines()
        .filter_map(|line| line.trim().strip_prefix("direct: "))
        .map(|line| line.split(" once").next().unwrap_or(line).to_string())
        .collect()
}

#[test]
fn a_period_before_white_space_ends_a_record_statement_on_the_same_line() {
    let read = "read acct share-lock(default)";
    for (source, rows) in [
        (
            "FIND FIRST acct. ASSIGN acct.ka = \"a\".\n",
            &[read, "update acct n/a"][..],
        ),
        ("FIND FIRST acct. MESSAGE \"x\".\n", &[read]),
        (
            "FIND FIRST acct. DELETE acct.\n",
            &[read, "delete acct n/a"],
        ),
        ("FIND FIRST s.acct. MESSAGE \"x\".\n", &[read]),
        ("FOR EACH acct. MESSAGE \"x\". END.\n", &[read]),
        ("IF CAN-FIND(FIRST acct) THEN. MESSAGE \"x\".\n", &[read]),
        ("RELEASE acct. MESSAGE \"x\".\n", &["none"]),
        ("CREATE acct. MESSAGE \"x\".\n", &["create acct n/a"]),
    ] {
        assert_eq!(direct_effects(source), rows, "{source}");
    }
}

#[test]
fn a_period_before_white_space_ends_a_statement_that_names_a_type_or_a_field() {
    for source in [
        "DEFINE VARIABLE v LIKE acct.ka. MESSAGE v.\n",
        "DEFINE VARIABLE v AS CLASS Progress.Lang.Object. MESSAGE v.\n",
        "DEFINE VARIABLE v AS Progress.Lang.Object. MESSAGE v.\n",
        "USING Progress.Lang.Object. MESSAGE \"x\".\n",
        "PROCEDURE Dataset. MESSAGE \"x\". END.\n",
    ] {
        assert_eq!(findings(source), Vec::<String>::new(), "{source}");
    }
}
