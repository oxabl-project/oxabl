//! The databases that a project declares, through `oxabl check --json`
//! (`docs/design/multi-database.md`, "The configuration").

use std::process::Command;

use serde_json::Value;

struct Workspace {
    dir: tempfile::TempDir,
}

/// The answer of one `oxabl check --json` run.
struct Run {
    json: Value,
    stderr: String,
}

impl Run {
    /// The `SCHEMA` codes of the warnings, in the order they are printed.
    fn schema_codes(&self) -> Vec<&str> {
        self.stderr
            .lines()
            .filter_map(|line| line.split_once("warning: schema: [")?.1.split_once(']'))
            .map(|(code, _)| code)
            .collect()
    }

    /// The messages of the findings.
    fn messages(&self) -> String {
        self.json["diagnostics"].to_string()
    }
}

impl Workspace {
    fn new(config: &str, files: &[(&str, &str)]) -> Workspace {
        let workspace = Workspace {
            dir: tempfile::tempdir().unwrap(),
        };
        workspace.write(
            "oxabl.toml",
            &format!("[workspace]\nname = \"p\"\n{config}"),
        );
        for (name, text) in files {
            workspace.write(name, text);
        }
        workspace
    }

    fn write(&self, name: &str, text: &str) {
        let path = self.dir.path().join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }

    fn check(&self) -> Run {
        let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .args(["check", "--json", "."])
            .current_dir(self.dir.path())
            .output()
            .unwrap();
        let stderr = String::from_utf8(output.stderr).unwrap();
        let json = serde_json::from_slice(&output.stdout)
            .unwrap_or_else(|error| panic!("{error}: {stderr}"));
        Run { json, stderr }
    }
}

const PROGRAM: (&str, &str) = ("a.p", "MESSAGE \"a\".\n");

fn preprocessor(keys: &str) -> String {
    format!("[workspace.preprocessor]\n{keys}\n")
}

#[test]
fn a_name_that_openedge_refuses_is_reported_and_dropped() {
    let long = "a".repeat(33);
    for name in ["a/b", "../x", "1ab", "a{b", "a}b", &long] {
        let keys = format!("databases = [\"{name}\", \"dbb\"]");
        let run = Workspace::new(&preprocessor(&keys), &[PROGRAM]).check();
        assert_eq!(run.schema_codes(), ["SCHEMA0044"], "{name}: {}", run.stderr);
        assert!(run.stderr.contains(name), "{name}: {}", run.stderr);
    }
}

#[test]
fn a_name_that_openedge_connects_gives_no_message() {
    let longest = "a".repeat(32);
    for name in ["a#b", "a$b", "Ledger", &longest] {
        let keys = format!("databases = [\"{name}\", \"dbb\"]");
        let run = Workspace::new(&preprocessor(&keys), &[PROGRAM]).check();
        assert_eq!(run.schema_codes(), [""; 0], "{name}: {}", run.stderr);
    }
}

#[test]
fn a_second_name_and_a_bad_alias_are_reported() {
    for keys in [
        "databases = [\"ledger\", \"LEDGER\"]",
        "databases = [\"ledger\"]\naliases = { Ledger = \"ledger\" }",
        "databases = [\"ledger\"]\naliases = { app = \"zz\" }",
        "aliases = { app = \"ledger\" }",
    ] {
        let run = Workspace::new(&preprocessor(keys), &[PROGRAM]).check();
        assert_eq!(run.schema_codes(), ["SCHEMA0045"], "{keys}: {}", run.stderr);
    }
}

#[test]
fn an_alias_decides_a_branch_of_the_preprocessor() {
    let program = (
        "a.p",
        "&IF CONNECTED(\"app\") &THEN\nMESSAGE inTheBranch.\n&ENDIF\n",
    );
    let without = Workspace::new(&preprocessor("databases = [\"dba\"]"), &[program]).check();
    assert!(
        !without.messages().contains("inTheBranch"),
        "{}",
        without.json
    );

    let keys = "databases = [\"dba\"]\naliases = { app = \"dba\" }";
    let with = Workspace::new(&preprocessor(keys), &[program]).check();
    assert!(with.messages().contains("inTheBranch"), "{}", with.json);
    assert_eq!(with.schema_codes(), [""; 0], "{}", with.stderr);
}
