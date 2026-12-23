//! The fixture, the configurations and the goldens of the one-database parity
//! tests: a project with one database gives the same output, byte for byte,
//! whatever oxabl learns about more than one database.
//!
//! A configuration has a golden of its own only for an output that differs from
//! the one it shares ([`shared_with`]).
//!
//! `OXABL_PARITY_BLESS=1` writes the goldens in place of comparing them.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use serde_json::{Map, Value};
use tempfile::TempDir;

/// One way of configuring the fixture's one database.
#[derive(Clone, Copy)]
pub struct Config {
    pub name: &'static str,
    /// `[workspace.preprocessor] databases`; empty leaves the key out.
    pub databases: &'static [&'static str],
    /// `[workspace.schema] files`.
    pub files: &'static [&'static str],
}

const TWO_STEMS: &[&str] = &["schema/base.df", "schema/changes.df"];
/// `base.df` and `changes.df` as one file, which the test writes.
const ONE_FILE: &[&str] = &["schema/ledger.df"];

pub const TWO_FILES: Config = Config {
    name: "two-files",
    databases: &[],
    files: TWO_STEMS,
};
pub const ONE_NAME: Config = Config {
    name: "one-name",
    databases: &["ledger"],
    files: ONE_FILE,
};
pub const TWO_NAMES_ONE_FILE: Config = Config {
    name: "two-names-one-file",
    databases: &["ledger", "audit"],
    files: ONE_FILE,
};
pub const TWO_NAMES_TWO_STEMS: Config = Config {
    name: "two-names-two-stems",
    databases: &["ledger", "audit"],
    files: TWO_STEMS,
};

/// The ABL sources of the fixture.
pub const SOURCES: &[&str] = &[
    "src/names.p",
    "src/post.p",
    "src/report.p",
    "src/rename.p",
    "app/Orders.cls",
    "inc/defs.i",
];

const COPIED: &[&str] = &[
    "schema/base.df",
    "schema/changes.df",
    "delta/change.df",
    "delta/renames.txt",
];

/// The configuration whose goldens `config` uses where it has none of its own.
/// Two of the four load the same schema files, and so do the other two.
fn shared_with(config: &str) -> Option<&'static str> {
    match config {
        "two-files" => None,
        "two-names-one-file" => Some("one-name"),
        _ => Some("two-files"),
    }
}

fn fixture() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/one-database")
}

/// A copy of the fixture in one configuration, and the goldens that differ.
pub struct Project {
    pub config: Config,
    root: PathBuf,
    differences: Vec<String>,
    _dir: TempDir,
}

impl Project {
    pub fn new(config: Config) -> Project {
        let dir = TempDir::new().expect("a temporary directory");
        let root = oxabl_common::canonical_path(dir.path())
            .expect("the directory exists")
            .join("ws");
        let project = Project {
            config,
            root,
            differences: Vec::new(),
            _dir: dir,
        };
        let sources = fixture().join("workspace");
        for name in SOURCES.iter().chain(COPIED) {
            let text = fs::read_to_string(sources.join(name))
                .unwrap_or_else(|e| panic!("cannot read the fixture {name}: {e}"));
            project.write(name, &text);
        }
        if config.files == ONE_FILE {
            let text = format!(
                "{}\n{}",
                project.read(TWO_STEMS[0]),
                project.read(TWO_STEMS[1])
            );
            project.write(ONE_FILE[0], &text);
        }
        let mut toml = fs::read_to_string(sources.join("oxabl.toml")).unwrap();
        // The defaults of `opsys` and `window-system` follow the platform.
        toml.push_str(
            "\n[workspace.preprocessor]\nproversion = \"12.8\"\n\
             opsys = \"UNIX\"\nwindow-system = \"TTY\"\n",
        );
        if !config.databases.is_empty() {
            toml.push_str(&format!("databases = {:?}\n", config.databases));
        }
        toml.push_str(&format!(
            "\n[workspace.schema]\nfiles = {:?}\n",
            config.files
        ));
        project.write("oxabl.toml", &toml);
        project
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    /// The path of `name`, written with `/`, in the form of the system.
    pub fn path(&self, name: &str) -> PathBuf {
        name.split('/')
            .fold(self.root.clone(), |path, part| path.join(part))
    }

    pub fn read(&self, name: &str) -> String {
        fs::read_to_string(self.path(name)).unwrap_or_else(|e| panic!("cannot read {name}: {e}"))
    }

    pub fn write(&self, name: &str, text: &str) {
        let path = self.path(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }

    /// The text of the fixture's delta.
    pub fn delta(&self) -> String {
        self.read("delta/change.df")
    }

    /// `text` with the temporary root replaced, `/` in the paths below it, and
    /// the version of the build replaced.
    pub fn normalize(&self, text: &str) -> String {
        let native = self.root.display().to_string();
        let slashed = native.replace('\\', "/");
        let escaped = native.replace('\\', "\\\\");
        let mut text = text.to_string();
        for uri in [
            format!("file://{}", slashed.replace(' ', "%20")),
            format!("file:///{}", slashed.replace(' ', "%20")),
        ] {
            text = text.replace(&uri, "file://{root}");
        }
        for path in [&escaped, &native, &slashed] {
            text = text.replace(path.as_str(), "{root}");
        }
        if cfg!(windows) {
            text = slash_paths(&text);
        }
        text.replace(env!("CARGO_PKG_VERSION"), "{version}")
    }

    /// Compare `actual` with the golden `name` of this configuration.
    pub fn golden(&mut self, name: &str, actual: &str) {
        let actual = self.normalize(actual);
        if std::env::var_os("OXABL_PARITY_BLESS").is_some() {
            return bless(self.config.name, name, &actual);
        }
        let expected = golden_of(self.config.name, name);
        if actual != expected {
            self.differences.push(difference(name, &expected, &actual));
        }
    }

    /// Fail with every golden that differs.
    #[track_caller]
    pub fn finish(self) {
        assert!(
            self.differences.is_empty(),
            "the output of the {} project changed (OXABL_PARITY_BLESS=1 rewrites the goldens):\n{}",
            self.config.name,
            self.differences.join("\n")
        );
    }
}

fn golden_path(config: &str, name: &str) -> PathBuf {
    fixture().join("golden").join(config).join(name)
}

/// The golden `name` of `config`: its own, or the one that it shares.
fn golden_of(config: &str, name: &str) -> String {
    let own = fs::read_to_string(golden_path(config, name)).ok();
    own.or_else(|| shared_with(config).map(|shared| golden_of(shared, name)))
        .unwrap_or_default()
}

/// Write a golden. The configurations run at the same time, so one can compare
/// with a shared golden that is not written yet: run it twice.
fn bless(config: &str, name: &str, actual: &str) {
    let own = golden_path(config, name);
    if shared_with(config).is_some_and(|shared| golden_of(shared, name) == actual) {
        if own.exists() {
            fs::remove_file(&own).unwrap();
        }
        return;
    }
    fs::create_dir_all(own.parent().unwrap()).unwrap();
    fs::write(&own, actual).unwrap();
}

/// Where `actual` first differs from `expected`.
fn difference(name: &str, expected: &str, actual: &str) -> String {
    let at = expected
        .lines()
        .zip(actual.lines())
        .take_while(|(left, right)| left == right)
        .count();
    let around = |text: &str| {
        text.lines()
            .skip(at.saturating_sub(2))
            .take(8)
            .collect::<Vec<_>>()
            .join("\n")
    };
    format!(
        "== {name}, first difference at line {}\n-- golden\n{}\n-- actual\n{}",
        at + 1,
        around(expected),
        around(actual)
    )
}

/// `/` in place of `\` inside path values only, because a blind replacement would
/// change the JSON escapes: in the paths of the fixture, and in the text that
/// follows the root up to the next space or quote.
pub fn slash_paths(text: &str) -> String {
    let mut text = text.to_string();
    let diffed = ["diff/before", "diff/after"].iter().flat_map(|folder| {
        ["base.df", "changes.df", "ledger.df"].map(|file| format!("{folder}/{file}"))
    });
    let names: Vec<String> = SOURCES
        .iter()
        .chain(COPIED)
        .chain(ONE_FILE)
        .map(|name| name.to_string())
        .chain(diffed)
        .collect();
    for name in &names {
        let (folder, _) = name.split_once('/').unwrap();
        for separator in ["\\\\", "\\"] {
            // From the left, because a command joins `\` and a file name to a
            // folder that was written with `/`.
            for (at, _) in name.match_indices('/') {
                let (above, below) = (&name[..at], &name[at + 1..]);
                let part = below.split('/').next().unwrap();
                text = text.replace(
                    &format!("{above}{separator}{part}"),
                    &format!("{above}/{part}"),
                );
            }
            text = text.replace(&format!(".{separator}{folder}/"), &format!("./{folder}/"));
        }
    }
    let mut parts = text.split("{root}");
    let mut slashed = parts.next().unwrap_or_default().to_string();
    for part in parts {
        let end = part
            .find(|c: char| c.is_whitespace() || c == '"')
            .unwrap_or(part.len());
        slashed.push_str("{root}");
        slashed.push_str(&part[..end].replace("\\\\", "/").replace('\\', "/"));
        slashed.push_str(&part[end..]);
    }
    slashed
}

/// `value` with its object keys sorted and each volatile field replaced.
pub fn stable(value: &Value) -> Value {
    match value {
        Value::Object(map) => {
            let mut keys: Vec<&String> = map.keys().collect();
            keys.sort();
            let mut sorted = Map::new();
            for key in keys {
                let volatile = matches!(
                    key.as_str(),
                    "freshness" | "provenance" | "elapsed_secs" | "files_per_sec" | "query_millis"
                );
                let item = if volatile {
                    Value::from("{volatile}")
                } else {
                    stable(&map[key])
                };
                sorted.insert(key.clone(), item);
            }
            Value::Object(sorted)
        }
        Value::Array(items) => Value::Array(items.iter().map(stable).collect()),
        other => other.clone(),
    }
}

/// `text` with the number after each `"key":` of `keys` replaced by 0.
pub fn mask_numbers(text: &str, keys: &[&str]) -> String {
    let mut text = text.to_string();
    for key in keys {
        let marker = format!("\"{key}\":");
        let mut masked = String::new();
        let mut rest = text.as_str();
        while let Some(at) = rest.find(&marker) {
            let after = &rest[at + marker.len()..];
            let value = after.trim_start_matches(' ');
            let end = value
                .find(|c: char| !(c.is_ascii_digit() || matches!(c, '.' | '-' | '+' | 'e')))
                .unwrap_or(value.len());
            masked.push_str(&rest[..at + marker.len()]);
            masked.push_str(" 0");
            rest = &value[end..];
        }
        masked.push_str(rest);
        text = masked;
    }
    text
}

/// `program` in `root`, with no setting of the person's shell and a home of its own.
pub fn isolated(program: &str, root: &Path, home: &Path) -> Command {
    let mut command = Command::new(program);
    for (name, _) in std::env::vars_os() {
        let name = name.to_string_lossy();
        if name.starts_with("OXABL_") && name != "OXABL_PARITY_BLESS" || name.starts_with("GIT_") {
            command.env_remove(name.as_ref());
        }
    }
    for name in ["CI", "GITHUB_ACTIONS", "DLC", "PROPATH"] {
        command.env_remove(name);
    }
    for name in [
        "HOME",
        "USERPROFILE",
        "LOCALAPPDATA",
        "XDG_CACHE_HOME",
        "XDG_CONFIG_HOME",
        "XDG_RUNTIME_DIR",
    ] {
        command.env(name, home);
    }
    command.current_dir(root);
    command
}

/// One run as a golden holds it.
pub fn transcript(args: &[&str], output: &Output, stderr: &str) -> String {
    format!(
        "$ oxabl {}\nexit: {}\n--- stdout\n{}\n--- stderr\n{}\n",
        args.join(" "),
        output
            .status
            .code()
            .map_or_else(|| "none".to_string(), |code| code.to_string()),
        String::from_utf8_lossy(&output.stdout),
        stderr
    )
}
