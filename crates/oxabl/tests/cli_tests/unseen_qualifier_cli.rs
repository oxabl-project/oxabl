//! `held.plain` where the file does not show what `held` is, such as after an
//! include that did not expand. `held` can be a record with a field `plain`, so
//! the name is the table `plain` only when `held` is a database.

use std::path::Path;
use std::process::Command;

const OXABL_BIN: &str = env!("CARGO_BIN_EXE_oxabl");

const CONFIG: &str = "[workspace]\nname = \"unseen\"\n[workspace.schema]\nfiles = [\"s.df\"]\n";

/// A search path, so the project can tell that a superclass is missing.
const SEARCHED: &str = "[workspace.sources]\ninclude_paths = [\".\"]\n";

const STATED: &str = "[workspace.preprocessor]\ndatabases = [\"ledger\"]\n";

const BASE: &str = "ADD TABLE \"plain\"\nADD FIELD \"f\" OF \"plain\" AS character\n\
    ADD TABLE \"other\"\nADD FIELD \"o\" OF \"other\" AS character\n";

/// The base schema without `plain`.
const SCHEMA: &str = "ADD TABLE \"other\"\nADD FIELD \"o\" OF \"other\" AS character\n";

fn run(dir: &Path, args: &[&str]) -> String {
    let output = Command::new(OXABL_BIN)
        .args(args)
        .current_dir(dir)
        .output()
        .unwrap();
    assert!(
        matches!(output.status.code(), Some(0 | 1)),
        "{:?}: {}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8_lossy(&output.stdout).into_owned()
}

fn workspace(config: &str, schema: &str, file: &str, source: &str) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let base = dir.path().join("base");
    std::fs::create_dir(&base).unwrap();
    for (path, text) in [
        (dir.path().join("oxabl.toml"), config),
        (dir.path().join("s.df"), schema),
        (base.join("s.df"), BASE),
        (dir.path().join(file), source),
    ] {
        std::fs::write(path, text).unwrap();
    }
    dir
}

/// Whether `db check` reports the drop of `plain` as a use of it.
fn uses_plain(config: &str, source: &str) -> bool {
    let dir = workspace(config, SCHEMA, "t.p", source);
    run(dir.path(), &["db", "check", "--against", "base/s.df"])
        .contains("table plain (dropped): used")
}

/// The `direct` and `unknown` lines of `oxabl explain` for `file`.
fn explain(file: &str, source: &str) -> (Vec<String>, Vec<String>) {
    let dir = workspace(&format!("{CONFIG}{SEARCHED}"), BASE, file, source);
    let text = run(dir.path(), &["explain", file]);
    let lines = |prefix: &str| -> Vec<String> {
        text.lines()
            .filter_map(|line| line.trim().strip_prefix(prefix))
            .map(str::to_string)
            .collect()
    };
    (lines("direct: "), lines("unknown: "))
}

#[test]
fn an_unknown_qualifier_after_a_lost_include_is_not_a_database() {
    for statement in [
        "MESSAGE held.plain.",
        "IF held.plain > \"\" THEN MESSAGE \"x\".",
        "DISPLAY held.plain.",
        "ASSIGN held.plain = \"a\".",
        "UPDATE held.plain.",
    ] {
        let source = format!("{{held.i}}\n{statement}\n");
        assert!(!uses_plain(CONFIG, &source), "{source}");
        let (direct, _) = explain("t.p", &source);
        assert_eq!(direct, ["none"], "{source}");
    }
}

#[test]
fn a_position_that_takes_only_a_record_still_names_the_table() {
    for statement in [
        "FIND FIRST held.plain NO-LOCK.",
        "IF AVAILABLE held.plain THEN MESSAGE \"x\".",
        "MESSAGE BUFFER held.plain:HANDLE.",
        "BUFFER held.plain:EMPTY-TEMP-TABLE().",
        "MESSAGE held.plain.f.",
    ] {
        let source = format!("{{held.i}}\n{statement}\n");
        assert!(uses_plain(CONFIG, &source), "{source}");
    }
}

#[test]
fn a_database_of_the_schema_files_or_of_the_config_is_a_database() {
    assert!(uses_plain(CONFIG, "{held.i}\nMESSAGE s.plain.\n"));
    assert!(uses_plain(CONFIG, "{held.i}\nMESSAGE DICTDB.plain.\n"));
    let stated = format!("{CONFIG}{STATED}");
    assert!(uses_plain(&stated, "{held.i}\nMESSAGE Ledger.plain.\n"));
    // The stated list is complete, so the file name names no database.
    assert!(!uses_plain(&stated, "{held.i}\nMESSAGE s.plain.\n"));
}

#[test]
fn a_file_that_hides_nothing_needs_no_database_name() {
    assert!(uses_plain(CONFIG, "MESSAGE elsewhere.plain.\n"));
}

#[test]
fn a_write_in_a_file_that_can_hide_the_qualifier_is_not_known() {
    for (file, source) in [
        ("t.i", "ASSIGN held.plain = \"a\".\n"),
        (
            "t.cls",
            "CLASS t INHERITS gone.Base:\n  METHOD PUBLIC VOID m():\n    ASSIGN held.plain = \"a\".\n  END METHOD.\nEND CLASS.\n",
        ),
        (
            "t.p",
            "DEFINE TEMP-TABLE ;;; held.\nASSIGN held.plain = \"a\".\n",
        ),
    ] {
        let (direct, unknown) = explain(file, source);
        assert!(direct.iter().all(|d| d == "none"), "{source}: {direct:?}");
        assert!(
            unknown.iter().any(|u| u.ends_with(":unplaced-table")),
            "{source}: {unknown:?}"
        );
    }
}

#[test]
fn db_check_does_not_call_a_table_unused_after_a_hidden_qualifier() {
    let class = |statement: &str| {
        format!(
            "CLASS t INHERITS gone.Base:\n  METHOD PUBLIC VOID m():\n    {statement}\n  END METHOD.\nEND CLASS.\n"
        )
    };
    for (file, source) in [
        ("t.cls", class("MESSAGE held.plain.")),
        ("t.cls", class("ASSIGN held.plain = \"a\".")),
        ("t.p", "{held.i}\nMESSAGE held.plain.\n".to_string()),
        (
            "t.p",
            "DEFINE TEMP-TABLE ;;; held.\nMESSAGE held.plain.\n".to_string(),
        ),
    ] {
        let config = format!("{CONFIG}{SEARCHED}");
        let dir = workspace(&config, SCHEMA, file, &source);
        let text = run(dir.path(), &["db", "check", "--against", "base/s.df"]);
        assert!(
            text.contains("table plain (dropped): no use found, and some code cannot be analysed"),
            "{source}: {text}"
        );
    }
}

#[test]
fn a_base_with_another_file_name_keeps_the_databases_of_the_project() {
    let dir = workspace(CONFIG, SCHEMA, "t.p", "{held.i}\nMESSAGE s.plain.\n");
    std::fs::write(dir.path().join("base/before.df"), BASE).unwrap();
    let text = run(dir.path(), &["db", "check", "--against", "base/before.df"]);
    assert!(text.contains("table plain (dropped): used"), "{text}");
}
