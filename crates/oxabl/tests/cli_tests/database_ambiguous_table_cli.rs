//! `database-ambiguous-table` through `oxabl check` on a project with two
//! databases, and the names of that project after `oxabl check --fix`.

use serde_json::Value;
use std::path::Path;
use tempfile::TempDir;

use crate::common::parity::isolated;

const DBA: &str = "ADD TABLE \"acct\"\nADD FIELD \"k\" OF \"acct\" AS integer\n\
    ADD TABLE \"onlya\"\nADD FIELD \"x\" OF \"onlya\" AS integer\n\
    ADD TABLE \"invoice\"\nADD FIELD \"kind\" OF \"invoice\" AS integer\n\
    ADD TABLE \"wzc\"\nADD FIELD \"k\" OF \"wzc\" AS integer\n\
    ADD TABLE \"wzd\"\nADD FIELD \"k\" OF \"wzd\" AS integer\n\
    ADD SEQUENCE \"seqab\"\n";
const DBB: &str = "ADD TABLE \"acct\"\nADD FIELD \"k\" OF \"acct\" AS integer\n\
    ADD TABLE \"onlyb\"\nADD FIELD \"y\" OF \"onlyb\" AS integer\n\
    ADD TABLE \"wzc\"\nADD FIELD \"k\" OF \"wzc\" AS integer\n\
    ADD SEQUENCE \"seqab\"\n";

const CONFIG: &str = "[workspace]\nname = \"two\"\n\n\
    [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n\n\
    [workspace.schema]\nfiles = [\"schema/dba.df\", \"schema/dbb.df\"]\n\n\
    [workspace.lint]\nenable = [\"strict\", \"style\"]\n";

/// Ambiguous names, and abbreviations that `--fix` writes in full: `wz` is
/// `dbb.wzc`, and the plain name `wzc` is in both databases.
const MAIN: &str = "FIND FIRST acc NO-LOCK.\n\
    FIND FIRST onl NO-LOCK.\n\
    DISPLAY NEXT-VALUE(seqab).\n\
    FIND FIRST wz NO-LOCK.\n\
    DISPLAY wz.k.\n\
    FIND FIRST dbb.onl NO-LOCK.\n\
    DISPLAY onlyb.y.\n\
    FIND FIRST invo NO-LOCK.\n\
    DISPLAY invo.kin.\n\
    FIND FIRST dba.acc NO-LOCK.\n\
    DISPLAY acc.k.\n";
const FIXED: &str = "FIND FIRST acc NO-LOCK.\n\
    FIND FIRST onl NO-LOCK.\n\
    DISPLAY NEXT-VALUE(seqab).\n\
    FIND FIRST dbb.wzc NO-LOCK.\n\
    DISPLAY wzc.k.\n\
    FIND FIRST dbb.onlyb NO-LOCK.\n\
    DISPLAY onlyb.y.\n\
    FIND FIRST invoice NO-LOCK.\n\
    DISPLAY invoice.kind.\n\
    FIND FIRST dba.acct NO-LOCK.\n\
    DISPLAY acct.k.\n";
const OTHER: &str = "FIND FIRST acct NO-LOCK.\n\
    DISPLAY acct.k.\n\
    FIND FIRST dba.acct NO-LOCK.\n\
    FIND FIRST dbb.acct NO-LOCK.\n\
    DISPLAY acct.k.\n";

struct Project {
    dir: TempDir,
    home: TempDir,
}

impl Project {
    fn new() -> Project {
        let project = Project {
            dir: TempDir::new().expect("a temporary directory"),
            home: TempDir::new().expect("a temporary directory"),
        };
        std::fs::create_dir(project.root().join("schema")).expect("a folder");
        for (name, text) in [
            ("oxabl.toml", CONFIG),
            ("schema/dba.df", DBA),
            ("schema/dbb.df", DBB),
            ("main.p", MAIN),
            ("other.p", OTHER),
        ] {
            std::fs::write(project.root().join(name), text).expect("a file");
        }
        project
    }

    fn root(&self) -> &Path {
        self.dir.path()
    }

    fn read(&self, name: &str) -> String {
        std::fs::read_to_string(self.root().join(name)).expect("a file")
    }

    fn json(&self, args: &[&str]) -> Value {
        let output = isolated(env!("CARGO_BIN_EXE_oxabl"), self.root(), self.home.path())
            .args(args)
            .output()
            .expect("oxabl runs");
        serde_json::from_slice(&output.stdout).unwrap_or_else(|error| {
            panic!(
                "{args:?}: {error}\n{}",
                String::from_utf8_lossy(&output.stderr)
            )
        })
    }

    /// The LINT0011 rows of a run of `check`.
    fn ambiguous(&self) -> Vec<Value> {
        let report = self.json(&["check", "--json", "--no-format", "."]);
        report["diagnostics"]
            .as_array()
            .expect("the diagnostics")
            .iter()
            .filter(|row| row["code"] == "LINT0011")
            .cloned()
            .collect()
    }
}

#[test]
fn check_json_gives_the_finding_and_a_fix_for_each_database() {
    let project = Project::new();
    let found: Vec<_> = project
        .ambiguous()
        .iter()
        .map(|row| {
            let titles: Vec<_> = row["fixes"]
                .as_array()
                .expect("fixes")
                .iter()
                .map(|fix| {
                    assert_eq!(fix["preferred"], false, "{fix}");
                    fix["title"].as_str().expect("a title").to_owned()
                })
                .collect();
            let path = row["path"]
                .as_str()
                .expect("a path")
                .trim_start_matches("./");
            let start = row["start"].as_u64().or(row["span"]["start"].as_u64());
            let start = usize::try_from(start.expect("an offset")).expect("short");
            let line = project.read(path)[..start].matches('\n').count() + 1;
            format!("{path}:{line}: {}", titles.join(", "))
        })
        .collect();
    assert_eq!(
        found,
        [
            "main.p:1: Write dba.acct, Write dbb.acct",
            "main.p:2: Write dba.onlya, Write dbb.onlyb",
            "main.p:3: Write NEXT-VALUE(seqab, dba), Write NEXT-VALUE(seqab, dbb)",
            "other.p:1: Write dba.acct, Write dbb.acct",
            "other.p:2: Write dba.acct, Write dbb.acct",
            "other.p:5: Write dba.acct, Write dbb.acct",
        ]
    );
}

/// The table and the fields of every record effect of `file`.
fn effects(project: &Project, file: &str) -> Vec<String> {
    let report = project.json(&["explain", "--json", file]);
    report["units"]
        .as_array()
        .expect("the units")
        .iter()
        .flat_map(|unit| unit["effects"].as_array().expect("the effects"))
        .map(|effect| {
            format!(
                "{} {} {} {}",
                effect["line"], effect["operation"], effect["table"], effect["fields"]["read"]
            )
        })
        .collect()
}

#[test]
fn check_fix_leaves_the_table_of_every_name_unchanged() {
    let project = Project::new();
    let files = ["main.p", "other.p"];
    let before = files.map(|file| effects(&project, file));
    let ambiguous = project.ambiguous().len();
    project.json(&["check", "--fix", "--json", "--no-format", "."]);
    assert_eq!(project.read("main.p"), FIXED);
    assert_eq!(project.read("other.p"), OTHER);
    assert_eq!(files.map(|file| effects(&project, file)), before);
    // The choice of a database is the person's.
    assert_eq!(project.ambiguous().len(), ambiguous);
}

/// `dbb.f` in a frame trigger is the field `fa` of the table `dbb`, while
/// `dbb.fa` names a table of the database `dbb`: the abbreviation has no fix.
#[test]
fn a_field_fix_that_would_name_a_table_is_not_given() {
    const PROGRAM: &str = "DEFINE FRAME fr WITH 5 DOWN.\n\
                           FIND FIRST dba.dbb NO-LOCK.\n\
                           ON LEAVE OF dbb.f IN FRAME fr DO: END.\n";
    let project = Project::new();
    for (name, text) in [
        (
            "schema/dba.df",
            "ADD TABLE \"dbb\"\nADD FIELD \"fa\" OF \"dbb\" AS integer\n",
        ),
        (
            "schema/dbb.df",
            "ADD TABLE \"fa\"\nADD FIELD \"a\" OF \"fa\" AS integer\n\
             ADD TABLE \"fb\"\nADD FIELD \"b\" OF \"fb\" AS integer\n",
        ),
        ("main.p", PROGRAM),
        ("other.p", ""),
    ] {
        std::fs::write(project.root().join(name), text).expect("a file");
    }
    let report = project.json(&["check", "--fix", "--json", "--no-format", "."]);
    let rows = report["diagnostics"].as_array().expect("the diagnostics");
    let found = rows.iter().find(|row| row["code"] == "ST001");
    let found = found.unwrap_or_else(|| panic!("no ST001: {report}"));
    assert!(
        found["fixes"].as_array().is_none_or(Vec::is_empty),
        "{found}"
    );
    assert_eq!(project.read("main.p"), PROGRAM);
}

/// `UNDO, LEAVE` names no table, also where `leave-rate` is the only table that
/// starts with the word (ST001) and where each database has one (LINT0011).
#[test]
fn the_action_of_an_undo_is_no_table_name() {
    let project = Project::new();
    let table =
        |name: &str| format!("ADD TABLE \"{name}\"\nADD FIELD \"k\" OF \"{name}\" AS integer\n");
    let both = |a: &str, b: &str| {
        std::fs::write(project.root().join("schema/dba.df"), table(a)).expect("a file");
        std::fs::write(project.root().join("schema/dbb.df"), table(b)).expect("a file");
    };
    let action = "DO ON ERROR UNDO, LEAVE:\n    MESSAGE \"a\".\nEND.\n";
    std::fs::write(
        project.root().join("main.p"),
        format!("{action}FIND FIRST leav NO-LOCK.\n"),
    )
    .expect("a file");
    std::fs::write(project.root().join("other.p"), "").expect("a file");
    let find = action.len() as u64 + "FIND FIRST ".len() as u64;
    let starts = |code: &str| -> Vec<u64> {
        project.json(&["check", "--json", "--no-format", "main.p"])["diagnostics"]
            .as_array()
            .expect("the diagnostics")
            .iter()
            .filter(|row| row["code"] == code)
            .map(|row| {
                let start = row["start"].as_u64().or(row["span"]["start"].as_u64());
                start.expect("an offset")
            })
            .collect()
    };
    both("leave-rate", "other");
    assert_eq!(starts("ST001"), [find], "only the FIND names the table");
    both("leave-rate", "leave-type");
    assert_eq!(starts("LINT0011"), [find], "only the FIND names the tables");
}
