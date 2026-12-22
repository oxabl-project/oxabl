//! A temporary project and the `oxabl check` runs that the quick fix tests
//! share. Synthetic ABL only.

#![allow(dead_code)]

use std::fs;
use std::path::Path;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

pub const SCHEMA_DF: &str = "ADD TABLE \"Customer\"\nADD FIELD \"CustNum\" OF \"Customer\" AS integer\nADD FIELD \"Name\" OF \"Customer\" AS character\nADD TABLE \"Order\"\nADD FIELD \"OrderNum\" OF \"Order\" AS integer\nADD FIELD \"CustNum\" OF \"Order\" AS integer\n";

pub const CONF_LK: &str = "[workspace]\nname = \"fixes\"\n\n[workspace.schema]\nfiles = [\"schema.df\"]\n\n[workspace.lint]\nenable = [\"strict.locks\"]\n";
pub const CONF_DEFAULT: &str = "[workspace]\nname = \"fixes\"\n";
pub const CONF_USING: &str =
    "[workspace]\nname = \"fixes\"\n\n[workspace.sources]\ninclude_paths = [\"src\"]\n";

pub struct Run {
    pub exit: Option<i32>,
    pub stdout: String,
    pub stderr: String,
}

impl Run {
    pub fn json(&self) -> Value {
        serde_json::from_str(&self.stdout)
            .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{}", self.stdout))
    }

    pub fn no_fix_lines(&self) {
        assert!(
            !self
                .stderr
                .lines()
                .any(|l| l.starts_with("fixed ") || l.starts_with("not fixed ")),
            "unexpected fix lines in:\n{}",
            self.stderr
        );
    }
}

pub struct Project {
    pub dir: TempDir,
}

impl Project {
    pub fn new(config: &str) -> Self {
        Project::in_dir(TempDir::new().unwrap(), config)
    }

    /// A project in a directory whose name starts with `prefix`.
    pub fn new_under(prefix: &str, config: &str) -> Self {
        let dir = tempfile::Builder::new().prefix(prefix).tempdir().unwrap();
        Project::in_dir(dir, config)
    }

    fn in_dir(dir: TempDir, config: &str) -> Self {
        let project = Project { dir };
        project.write("oxabl.toml", config);
        project
    }

    /// A project with `schema.df`.
    pub fn with_schema(config: &str) -> Self {
        let project = Project::new(config);
        project.write("schema.df", SCHEMA_DF);
        project
    }

    pub fn root(&self) -> &Path {
        self.dir.path()
    }

    pub fn write(&self, rel: &str, bytes: impl AsRef<[u8]>) {
        let path = self.root().join(rel);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, bytes).unwrap();
    }

    pub fn read(&self, rel: &str) -> String {
        fs::read_to_string(self.root().join(rel)).unwrap()
    }

    pub fn run(&self, args: &[&str]) -> Run {
        let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .current_dir(self.root())
            .arg("check")
            .args(args)
            .output()
            .unwrap();
        Run {
            exit: output.status.code(),
            stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
            stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        }
    }

    /// The JSON report of `oxabl check --json --no-format <args>`.
    pub fn report(&self, args: &[&str]) -> Value {
        let mut all = vec!["--json", "--no-format"];
        all.extend_from_slice(args);
        let run = self.run(&all);
        assert!(
            matches!(run.exit, Some(0) | Some(1)),
            "exit {:?}\n{}\n{}",
            run.exit,
            run.stdout,
            run.stderr
        );
        run.json()
    }
}

/// The rows of `diagnostics` with `code`.
pub fn rows<'a>(report: &'a Value, code: &str) -> Vec<&'a Value> {
    report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|row| row["code"] == code)
        .collect()
}

/// The codes of every finding of the report, sorted.
pub fn codes(report: &Value) -> Vec<String> {
    let mut codes: Vec<String> = report["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| row["code"].as_str().unwrap().to_string())
        .collect();
    codes.sort();
    codes
}

/// The `(title, preferred)` of each fix of a row, in order.
pub fn fix_titles(row: &Value) -> Vec<(&str, bool)> {
    row["fixes"]
        .as_array()
        .map(|fixes| {
            fixes
                .iter()
                .map(|fix| {
                    (
                        fix["title"].as_str().unwrap(),
                        fix["preferred"].as_bool().unwrap(),
                    )
                })
                .collect()
        })
        .unwrap_or_default()
}

/// `text` with the edits of one fix applied.
pub fn apply_fix(text: &str, fix: &Value) -> String {
    let mut edits: Vec<(usize, usize, &str)> = fix["edits"]
        .as_array()
        .unwrap()
        .iter()
        .map(|edit| {
            (
                edit["span"]["start"].as_u64().unwrap() as usize,
                edit["span"]["end"].as_u64().unwrap() as usize,
                edit["new_text"].as_str().unwrap(),
            )
        })
        .collect();
    edits.sort_by_key(|edit| std::cmp::Reverse((edit.0, edit.1)));
    let mut out = text.to_string();
    for (start, end, new_text) in edits {
        out.replace_range(start..end, new_text);
    }
    out
}

/// Fix `main.p` with `--fix`, and check that no finding of `code` is left and
/// no finding is new: each code of the fixed file is a code of the old file.
#[track_caller]
pub fn fix_and_recheck(project: &Project, code: &str) -> Run {
    let before = codes(&project.report(&["main.p"]));
    let run = project.run(&["--fix", "--no-format", "main.p"]);
    let after_report = project.report(&["main.p"]);
    assert!(
        rows(&after_report, code).is_empty(),
        "a {code} finding is left:\n{after_report}\n{}",
        project.read("main.p")
    );
    let after = codes(&after_report);
    for code in &after {
        assert!(
            before.contains(code),
            "a new `{code}` finding after the fix:\n{after_report}\n{}",
            project.read("main.p")
        );
    }
    run
}
