//! `oxabl check` over a schema that a full `.df` and its delta describe: the
//! delta's `UPDATE`, `RENAME` and `DROP` directives are applied, so the
//! analysis sees the folded schema. A directive that cannot apply is a schema
//! warning on stderr that changes nothing else.
//!
//! All fixtures are synthetic.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

const BASE: &str = "ADD TABLE \"Customer\"\n  AREA \"Data\"\n\n\
                    ADD FIELD \"Name\" OF \"Customer\" AS character\n\
                    ADD FIELD \"Old\" OF \"Customer\" AS integer\n";
const MAIN: &str = "FIND FIRST Client NO-LOCK NO-ERROR.\n\
                    MESSAGE Client.Title Client.Old.\n";

fn write(path: &Path, text: &str) {
    fs::create_dir_all(path.parent().unwrap()).unwrap();
    fs::write(path, text).unwrap();
}

fn project(delta: &str) -> TempDir {
    let dir = TempDir::new().unwrap();
    write(
        &dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"delta\"\n[workspace.schema]\nfiles = [\"db/base.df\", \"db/delta.df\"]\n",
    );
    write(&dir.path().join("db/base.df"), BASE);
    write(&dir.path().join("db/delta.df"), delta);
    write(&dir.path().join("main.p"), MAIN);
    dir
}

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

fn check(dir: &Path) -> Run {
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .args(["check", "--no-format", "main.p"])
        .output()
        .unwrap();
    Run {
        code: out.status.code(),
        stdout: String::from_utf8_lossy(&out.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&out.stderr).into_owned(),
    }
}

#[test]
fn a_delta_that_applies_gives_the_folded_schema() {
    // `Client` is the renamed table, `Title` the renamed field, and `Old` is
    // dropped, so the analysis reports `Old` and nothing else.
    let dir = project(
        "RENAME TABLE \"Customer\" TO \"Client\"\n\
         RENAME FIELD \"Name\" OF \"Client\" TO \"Title\"\n\
         DROP FIELD \"Old\" OF \"Client\"\n",
    );
    let run = check(dir.path());
    assert!(
        !run.stderr.contains("SCHEMA0020"),
        "stderr:\n{}",
        run.stderr
    );
    assert!(
        run.stdout.contains("unknown field `Old`"),
        "stdout:\n{}",
        run.stdout
    );
    assert!(
        !run.stdout.contains("unknown field `Title`"),
        "{}",
        run.stdout
    );
    assert!(!run.stdout.contains("unknown table"), "{}", run.stdout);
}

#[test]
fn a_directive_that_cannot_apply_is_a_schema_warning_and_changes_nothing() {
    // The rename of a table that is not there leaves `Client` unknown.
    let dir = project("RENAME TABLE \"Nothere\" TO \"Client\"\n");
    let run = check(dir.path());
    assert!(
        run.stderr.contains(
            "warning: schema: [SCHEMA0020] `RENAME` of table `Nothere` not applied: no such table"
        ),
        "stderr:\n{}",
        run.stderr
    );
    assert!(run.stdout.contains("LINT0003"), "stdout:\n{}", run.stdout);
    assert_ne!(run.code, Some(0), "an unknown table is a finding");
}

#[test]
fn a_directive_that_cannot_apply_alone_does_not_fail_a_clean_run() {
    let dir = TempDir::new().unwrap();
    write(
        &dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"delta\"\n[workspace.schema]\nfiles = [\"db/base.df\", \"db/delta.df\"]\n",
    );
    write(&dir.path().join("db/base.df"), BASE);
    write(&dir.path().join("db/delta.df"), "DROP TABLE \"Nothere\"\n");
    write(
        &dir.path().join("main.p"),
        "FIND FIRST Customer NO-LOCK NO-ERROR.\nMESSAGE Customer.Name.\n",
    );
    let run = check(dir.path());
    assert!(
        run.stderr.contains("[SCHEMA0020]"),
        "stderr:\n{}",
        run.stderr
    );
    assert_eq!(run.code, Some(0), "stderr:\n{}", run.stderr);
}
