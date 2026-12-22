//! A project with one database gives the same command line output in each way
//! of configuring it (`docs/design/multi-database.md`, "One database: the same
//! output"). The goldens are in `tests/fixtures/one-database/golden`.

use std::process::Command;

use serde_json::{Value, json};
use tempfile::TempDir;

use crate::common::fake_avm;
use crate::common::parity::{
    Config, MULTI_DATABASE, ONE_NAME, Project, SOURCES, TWO_FILES, TWO_NAMES_ONE_FILE,
    TWO_NAMES_TWO_STEMS, isolated, mask_numbers, transcript,
};

const PARSES: &str = "oxabl-test: schema files parsed: ";

/// The dump of a second connected database, which no `.df` file describes.
const AUDIT: &str = "ADD TABLE \"auditlog\"\n  AREA \"Data\"\n\n\
                     ADD FIELD \"Id\" OF \"auditlog\" AS integer\n  FORMAT \"9\"\n";

struct Cli {
    project: Project,
    home: TempDir,
}

impl Cli {
    fn new(config: Config) -> Cli {
        Cli {
            project: Project::new(config),
            home: TempDir::new().expect("a temporary directory"),
        }
    }

    fn command(&self, program: &str) -> Command {
        let mut command = isolated(program, self.project.root(), self.home.path());
        if self.project.config.multi_database {
            command.env(MULTI_DATABASE, "1");
        }
        command
    }

    fn oxabl(&self, args: &[&str]) -> String {
        let mut command = self.command(env!("CARGO_BIN_EXE_oxabl"));
        let output = command.args(args).output().expect("oxabl runs");
        transcript(args, &output, &String::from_utf8_lossy(&output.stderr))
    }

    /// `oxabl check` with the schema cache in the home, and the count of the
    /// `.df` files that it parsed.
    fn check(&self, args: &[&str]) -> (String, usize) {
        let mut command = self.command(env!("CARGO_BIN_EXE_oxabl"));
        let output = command
            .env(
                "OXABL_SCHEMA_CACHE_DIR",
                self.home.path().join("schema-cache"),
            )
            .env("OXABL_TEST_SCHEMA_PARSES", "1")
            .args(args)
            .output()
            .expect("oxabl runs");
        let stderr = String::from_utf8_lossy(&output.stderr).into_owned();
        let parsed = stderr
            .lines()
            .find_map(|line| line.strip_prefix(PARSES))
            .unwrap_or_else(|| panic!("the test build printed no count:\n{stderr}"))
            .parse()
            .expect("a count");
        let stderr: Vec<&str> = stderr
            .lines()
            .filter(|line| !line.starts_with(PARSES))
            .collect();
        let text = transcript(args, &output, &stderr.join("\n"));
        (
            mask_numbers(&text, &["elapsed_secs", "files_per_sec"]),
            parsed,
        )
    }

    fn outputs(&self, runs: &[&[&str]]) -> String {
        runs.iter().map(|args| self.oxabl(args)).collect()
    }

    /// The configured schema files, the last one with the delta after it.
    fn schema_after_the_delta(&self) -> Vec<(&'static str, String)> {
        let files = self.project.config.files;
        files
            .iter()
            .enumerate()
            .map(|(at, name)| {
                let mut text = self.project.read(name);
                if at + 1 == files.len() {
                    text = format!("{text}\n{}", self.project.delta());
                }
                (*name, text)
            })
            .collect()
    }

    fn git(&self, args: &[&str]) {
        let output = self
            .command("git")
            .env("GIT_CONFIG_NOSYSTEM", "1")
            .args([
                "-c",
                "user.name=test",
                "-c",
                "user.email=test@example.com",
                "-c",
                "commit.gpgsign=false",
                "-c",
                "core.autocrlf=false",
            ])
            .args(args)
            .output()
            .expect("git runs");
        assert!(
            output.status.success(),
            "git {args:?}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    /// `build.toml`, which gives the workers and the scratch database of the
    /// fake AVM, and the dumps that the fake gives.
    fn configure_build(&self) {
        let fake = fake_avm().to_string_lossy().into_owned();
        let quoted = |argv: &[&str]| {
            argv.iter()
                .map(|arg| format!("{arg:?}"))
                .collect::<Vec<_>>()
                .join(", ")
        };
        let workers = quoted(&[&fake, "{program}", "--env", "{root}/env.json"]);
        let create = quoted(&[&fake, "--create-db", "{db}"]);
        let mut scratch = vec![
            &fake,
            "{program}",
            "--env",
            "{root}/env.json",
            "--db",
            "{db}",
        ];
        // The scratch database takes the logical name of a project that names one.
        if let [name] = self.project.config.databases {
            scratch.extend(["--ld", name]);
        }
        let scratch = quoted(&scratch);
        self.project.write(
            "build.toml",
            &format!(
                "[build.workers]\ncommand = [{workers}]\ncount = 1\n\
                 env = {{ FAKE_AVM_LOG = \"fake-avm.log\" }}\n\n\
                 [build.scratch]\ncreate = [{create}]\ncommand = [{scratch}]\n"
            ),
        );
        self.project
            .write("env.json", &self.connected().to_string());
    }

    /// The databases of the fake worker and their dumps. The first one has the
    /// configured schema with the delta after it, so that `--schema-drift` has a
    /// difference to show. With no `databases` the names are the file stems, as
    /// the analysis has them.
    fn connected(&self) -> Value {
        let config = self.project.config;
        let names: Vec<&str> = if config.databases.is_empty() {
            config
                .files
                .iter()
                .map(|name| name.trim_start_matches("schema/").trim_end_matches(".df"))
                .collect()
        } else {
            config.databases.to_vec()
        };
        let drifted: Vec<String> = self
            .schema_after_the_delta()
            .into_iter()
            .map(|(_, text)| text)
            .collect();
        let mut each = vec![json!({"ldb": names[0], "df": drifted.join("\n")})];
        each.extend(
            names[1..]
                .iter()
                .map(|name| json!({"ldb": name, "df": AUDIT})),
        );
        json!({ "databases": each })
    }

    /// `text` with the path of the fake AVM replaced.
    fn without_fake(text: String) -> String {
        let native = fake_avm().to_string_lossy().into_owned();
        let escaped = native.replace('\\', "\\\\");
        text.replace(&escaped, "{fake-avm}")
            .replace(&native, "{fake-avm}")
    }
}

fn check(cli: &mut Cli) {
    let json = ["check", "--json", "."];
    let (cold, parsed_cold) = cli.check(&json);
    let (warm, parsed_warm) = cli.check(&json);
    assert!(parsed_cold > 0, "the first run fills the schema cache");
    assert_eq!(parsed_warm, 0, "the second run reads the schema cache");
    cli.project.golden("check.txt", &cold);
    cli.project.golden("check.txt", &warm);
    let (text, _) = cli.check(&["check", "."]);
    cli.project.golden("check-text.txt", &text);
}

fn reports(cli: &mut Cli) {
    let effects = cli.outputs(&[
        &["effects", "--index-report", "."],
        &["effects", "--index-report", "--json", "."],
        &["effects", "--index-report", "--table", "cust", "."],
        &["effects", "--index-report", "--table", "inv", "."],
        &["effects", "--relations", "."],
        &["effects", "--relations", "--json", "."],
    ]);
    cli.project.golden("effects.txt", &effects);
    let explain: String = SOURCES
        .iter()
        .filter(|name| !name.ends_with(".i"))
        .map(|source| cli.outputs(&[&["explain", "--json", source], &["explain", source]]))
        .collect();
    cli.project.golden("explain.txt", &explain);
    let analyze = cli.outputs(&[
        &["analyze", "--preprocess", "src/names.p"],
        &["analyze", "--preprocess", "src/post.p"],
    ]);
    cli.project.golden("analyze.txt", &analyze);
    let rename = cli.outputs(&[
        &["rename", "--check", "src/rename.p:1:17", "cust"],
        &["rename", "--check", "src/rename.p:1:17", "inv"],
        &["rename", "--check", "src/rename.p:1:17", "customer"],
    ]);
    cli.project.golden("rename.txt", &rename);
}

fn schema_changes(cli: &mut Cli) {
    for (name, text) in cli.schema_after_the_delta() {
        let file = name.rsplit('/').next().unwrap();
        cli.project
            .write(&format!("diff/before/{file}"), &cli.project.read(name));
        cli.project.write(&format!("diff/after/{file}"), &text);
    }
    let diff = cli.outputs(&[
        &["db", "diff", "diff/before", "diff/after"],
        &[
            "db",
            "diff",
            "--format",
            "json",
            "diff/before",
            "diff/after",
        ],
        &["db", "diff", "--format", "df", "diff/before", "diff/after"],
        &[
            "db",
            "diff",
            "--renames",
            "delta/renames.txt",
            "diff/before",
            "diff/after",
        ],
    ]);
    cli.project.golden("db-diff.txt", &diff);

    cli.git(&["init", "--quiet"]);
    cli.git(&["add", "oxabl.toml", "src", "app", "inc", "schema", "delta"]);
    cli.git(&["commit", "--quiet", "-m", "base"]);
    let before: Vec<(&str, String)> = cli
        .project
        .config
        .files
        .iter()
        .map(|name| (*name, cli.project.read(name)))
        .collect();
    for (name, text) in cli.schema_after_the_delta() {
        cli.project.write(name, &text);
    }
    let check = cli.outputs(&[
        &["db", "check", "--against", "HEAD"],
        &[
            "db",
            "check",
            "--against",
            "HEAD",
            "--renames",
            "delta/renames.txt",
            "--json",
        ],
    ]);
    cli.project.golden("db-check.txt", &check);
    for (name, text) in before {
        cli.project.write(name, &text);
    }
}

fn build(cli: &mut Cli) {
    cli.configure_build();
    let config = cli.outputs(&[
        &["build", "--print-config", "--json"],
        &[
            "build",
            "--config-overlay",
            "build.toml",
            "--print-config",
            "--json",
        ],
    ]);
    cli.project
        .golden("print-config.txt", &Cli::without_fake(config));
    let drift = cli.outputs(&[
        &["build", "--config-overlay", "build.toml", "--schema-drift"],
        &[
            "build",
            "--config-overlay",
            "build.toml",
            "--schema-drift",
            "--json",
        ],
    ]);
    cli.project
        .golden("schema-drift.txt", &Cli::without_fake(drift));
    check_delta(cli);
}

/// The scratch databases are for Unix only.
#[cfg(unix)]
fn check_delta(cli: &mut Cli) {
    let mut text = cli.oxabl(&[
        "build",
        "--config-overlay",
        "build.toml",
        "--check-delta",
        "delta/change.df",
    ]);
    // What the fake loaded and compiled, without the process id of each line.
    let log = std::fs::read_to_string(cli.project.path("fake-avm.log")).unwrap_or_default();
    let mut work: Vec<&str> = log
        .lines()
        .filter_map(|line| line.split_once(' ').map(|(_, rest)| rest))
        .filter(|line| line.starts_with("view ") || line.starts_with("load "))
        .collect();
    work.sort_unstable();
    text.push_str("--- fake AVM\n");
    text.push_str(&work.join("\n"));
    text.push('\n');
    cli.project
        .golden("check-delta.txt", &Cli::without_fake(text));
}

#[cfg(not(unix))]
fn check_delta(_: &mut Cli) {}

fn every_output(config: Config) {
    let mut cli = Cli::new(config);
    check(&mut cli);
    reports(&mut cli);
    schema_changes(&mut cli);
    build(&mut cli);
    cli.project.finish();
}

#[test]
fn two_schema_files_and_no_database_name() {
    every_output(TWO_FILES);
}

#[test]
fn one_database_name_and_its_file() {
    every_output(ONE_NAME);
}

#[test]
fn two_database_names_and_the_file_of_one() {
    every_output(TWO_NAMES_ONE_FILE);
}

#[test]
fn two_database_names_and_two_files_that_name_neither() {
    every_output(TWO_NAMES_TWO_STEMS);
}

#[test]
fn two_schema_files_and_no_database_name_with_the_mode_allowed() {
    every_output(TWO_FILES.with_multi_database());
}

#[test]
fn one_database_name_and_its_file_with_the_mode_allowed() {
    every_output(ONE_NAME.with_multi_database());
}

#[test]
fn two_database_names_and_the_file_of_one_with_the_mode_allowed() {
    every_output(TWO_NAMES_ONE_FILE.with_multi_database());
}

#[test]
fn two_database_names_and_two_files_that_name_neither_with_the_mode_allowed() {
    every_output(TWO_NAMES_TWO_STEMS.with_multi_database());
}
