//! Mutation testing wrapper around `cargo-mutants` (`.cargo/mutants.toml`).
//!
//! Supports diff-scoped runs (`cargo xtask mutants --diff`) and targeted crate or file runs
//! (`cargo xtask mutants -p oxabl_lsp -f crates/oxabl_lsp/src/watch_scope.rs`), and compares
//! the survivors of a run with the baseline (`cargo xtask mutants --check-baseline mutants.out`).

mod baseline;

use crate::tools::Need;
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};

pub const USAGE: &str = "\
usage: cargo xtask mutants --diff [--base <ref>] [cargo-mutants args...]
       cargo xtask mutants <cargo-mutants args...>
       cargo xtask mutants --check-baseline <mutants.out> [--baseline <file>]

examples:
  cargo xtask mutants --diff
  cargo xtask mutants --diff --base origin/master --list
  cargo xtask mutants -p oxabl_lsp -f crates/oxabl_lsp/src/watch_scope.rs
  cargo xtask mutants -p oxabl_preprocessor -f crates/oxabl_preprocessor/src/scan.rs
  cargo xtask mutants -p oxabl_schema
  cargo xtask mutants --check-baseline mutants.out";

const DEFAULT_BASE: &str = "origin/master";
/// The longest that one `cargo build` of a mutant may run, in seconds. A mutant
/// can make the compiler loop for ever (a loop in a `const` block whose counter
/// no longer counts), and cargo-mutants applies its test timeout to tests only.
const BUILD_TIMEOUT_SECONDS: &str = "600";
/// The most processor time that one process of a run may use, in seconds: more
/// than any build or test needs. A mutant can make a program that a test starts
/// loop for ever, and that program outlives the test that the timeout ends.
const PROCESS_CPU_SECONDS: u32 = 1800;
const DIFF_OUTPUT_RELATIVE: &str = "target/xtask-mutants/branch.diff";
const CARGO_MUTANTS: Need = Need::Tool {
    name: "cargo-mutants",
    hint: "Install it with `cargo install --locked cargo-mutants`.",
};

#[derive(Debug, PartialEq, Eq)]
enum Parsed {
    Help,
    Run(Request),
    CheckBaseline {
        output: PathBuf,
        baseline: Option<PathBuf>,
    },
}

#[derive(Debug, PartialEq, Eq)]
struct Request {
    diff: bool,
    base: String,
    forwarded: Vec<String>,
}

/// CLI entry point for `cargo xtask mutants`.
pub fn run(arguments: &[String]) -> ExitCode {
    let request = match parse(arguments) {
        Ok(Parsed::Help) => {
            println!("{USAGE}");
            return ExitCode::SUCCESS;
        }
        Ok(Parsed::Run(request)) => request,
        Ok(Parsed::CheckBaseline { output, baseline }) => {
            let baseline =
                baseline.unwrap_or_else(|| workspace_root().join(baseline::BASELINE_RELATIVE));
            return baseline::run(&output, &baseline);
        }
        Err(message) => {
            eprintln!("{message}\n\n{USAGE}");
            return ExitCode::from(2);
        }
    };
    if let Err(message) = CARGO_MUTANTS.check() {
        eprintln!("mutants: {message}");
        return ExitCode::FAILURE;
    }
    let root = workspace_root();
    let diff_path = if request.diff {
        match write_branch_diff(&root, &request.base) {
            Ok(Some(path)) => Some(path),
            Ok(None) => {
                println!(
                    "No tracked changes since {}; skipping cargo-mutants.",
                    request.base
                );
                return ExitCode::SUCCESS;
            }
            Err(message) => {
                eprintln!("mutants: {message}");
                return ExitCode::FAILURE;
            }
        }
    } else {
        None
    };
    execute_cargo_mutants(&root, diff_path.as_deref(), &request.forwarded)
}

fn parse(arguments: &[String]) -> Result<Parsed, String> {
    let Some(first) = arguments.first() else {
        return Err(
            "pass --diff or at least one cargo-mutants argument (such as -p <crate>)".into(),
        );
    };
    if first == "-h" || first == "--help" {
        return Ok(Parsed::Help);
    }
    if first == "--check-baseline" {
        return parse_check_baseline(&arguments[1..]);
    }
    let mut diff = false;
    let mut base = DEFAULT_BASE.to_owned();
    let mut base_given = false;
    let mut forwarded = Vec::new();
    let mut iterator = arguments.iter();
    while let Some(argument) = iterator.next() {
        match argument.as_str() {
            "--" => {
                forwarded.push(argument.clone());
                forwarded.extend(iterator.cloned());
                break;
            }
            "--diff" => diff = true,
            "--base" => {
                base = iterator.next().ok_or("--base needs a ref")?.clone();
                base_given = true;
            }
            _ => forwarded.push(argument.clone()),
        }
    }
    if !diff && base_given {
        return Err("--base needs --diff".into());
    }
    if diff && has_in_diff(&forwarded) {
        return Err("--diff cannot be combined with --in-diff".into());
    }
    Ok(Parsed::Run(Request {
        diff,
        base,
        forwarded,
    }))
}

fn parse_check_baseline(arguments: &[String]) -> Result<Parsed, String> {
    match arguments {
        [output] => Ok(Parsed::CheckBaseline {
            output: PathBuf::from(output),
            baseline: None,
        }),
        [output, flag, baseline] if flag == "--baseline" => Ok(Parsed::CheckBaseline {
            output: PathBuf::from(output),
            baseline: Some(PathBuf::from(baseline)),
        }),
        _ => {
            Err("--check-baseline takes <mutants.out> [--baseline <file>] and nothing else".into())
        }
    }
}

fn has_in_diff(arguments: &[String]) -> bool {
    arguments
        .iter()
        .any(|arg| arg == "--in-diff" || arg.starts_with("--in-diff="))
}

fn build_cargo_args(diff_path: Option<&Path>, forwarded: &[String]) -> Vec<String> {
    let mut args = Vec::with_capacity(forwarded.len() + 3);
    args.push("mutants".to_owned());
    if let Some(path) = diff_path {
        args.push("--in-diff".to_owned());
        args.push(path.to_string_lossy().into_owned());
    }
    if !has_build_timeout(forwarded) {
        args.push("--build-timeout".to_owned());
        args.push(BUILD_TIMEOUT_SECONDS.to_owned());
    }
    args.extend(forwarded.iter().cloned());
    args
}

fn has_build_timeout(arguments: &[String]) -> bool {
    arguments.iter().any(|arg| {
        arg == "--build-timeout"
            || arg.starts_with("--build-timeout=")
            || arg == "--build-timeout-multiplier"
            || arg.starts_with("--build-timeout-multiplier=")
    })
}

fn workspace_root() -> PathBuf {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("..");
    root.canonicalize().unwrap_or(root)
}

fn write_branch_diff(root: &Path, base: &str) -> Result<Option<PathBuf>, String> {
    assert!(!base.is_empty(), "base ref must not be empty");
    let merge_base = git(root, &["merge-base", base, "HEAD"])?;
    let merge_base = merge_base.trim();
    if merge_base.is_empty() {
        return Err(format!("no merge base of {base} and HEAD"));
    }
    let diff = git(
        root,
        &[
            "diff",
            "--no-color",
            "--no-ext-diff",
            "--src-prefix=a/",
            "--dst-prefix=b/",
            merge_base,
        ],
    )?;
    if diff.trim().is_empty() {
        return Ok(None);
    }
    let output_path = root.join(DIFF_OUTPUT_RELATIVE);
    if let Some(parent) = output_path.parent() {
        std::fs::create_dir_all(parent)
            .map_err(|error| format!("cannot create {}: {error}", parent.display()))?;
    }
    std::fs::write(&output_path, diff)
        .map_err(|error| format!("cannot write {}: {error}", output_path.display()))?;
    Ok(Some(output_path))
}

fn git(root: &Path, arguments: &[&str]) -> Result<String, String> {
    let output = Command::new("git")
        .args(arguments)
        .current_dir(root)
        .output()
        .map_err(|error| format!("cannot run git: {error}"))?;
    if !output.status.success() {
        return Err(format!(
            "git {} failed: {}",
            arguments.join(" "),
            String::from_utf8_lossy(&output.stderr).trim()
        ));
    }
    Ok(String::from_utf8_lossy(&output.stdout).into_owned())
}

fn execute_cargo_mutants(root: &Path, diff_path: Option<&Path>, forwarded: &[String]) -> ExitCode {
    let args = build_cargo_args(diff_path, forwarded);
    let mut command = cpu_limited("cargo", PROCESS_CPU_SECONDS);
    let status = match command.args(&args).current_dir(root).status() {
        Ok(status) => status,
        Err(error) => {
            eprintln!("mutants: cannot run cargo mutants: {error}");
            return ExitCode::FAILURE;
        }
    };
    match status.code().and_then(|code| u8::try_from(code).ok()) {
        Some(code) => ExitCode::from(code),
        None => ExitCode::FAILURE,
    }
}

/// A command that runs `program` with a limit of processor time, which each
/// process that it starts has too.
#[cfg(unix)]
fn cpu_limited(program: &str, seconds: u32) -> Command {
    let mut command = Command::new("sh");
    let script = format!("ulimit -t {seconds} && exec \"$@\"");
    command.args(["-c", &script, "sh", program]);
    command
}

#[cfg(not(unix))]
fn cpu_limited(program: &str, _seconds: u32) -> Command {
    Command::new(program)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn a_program_that_a_run_starts_has_a_limit_of_processor_time() {
        let started_by_a_child = ["-c", "sh -c 'ulimit -t'; exit 3"];
        let output = cpu_limited("sh", 1234)
            .args(started_by_a_child)
            .output()
            .expect("sh runs");
        assert_eq!(output.stdout, b"1234\n");
        assert_eq!(output.status.code(), Some(3));
    }

    fn strings(items: &[&str]) -> Vec<String> {
        items.iter().map(|s| (*s).to_owned()).collect()
    }

    /// cargo-mutants reads the paths behind `a/` and `b/` only. With another
    /// prefix it finds no mutant and the run looks like a pass.
    #[test]
    fn the_branch_diff_has_the_prefixes_that_cargo_mutants_reads() {
        let root = std::env::temp_dir().join(format!("xtask-mutants-{}", std::process::id()));
        std::fs::create_dir_all(&root).expect("create the repository");
        let run = |arguments: &[&str]| git(&root, arguments).expect("git runs");
        run(&["init", "-q", "-b", "master"]);
        for (key, value) in [
            ("user.email", "t@example.com"),
            ("user.name", "t"),
            ("commit.gpgsign", "false"),
            ("diff.mnemonicPrefix", "true"),
        ] {
            run(&["config", key, value]);
        }
        let file = root.join("lib.rs");
        std::fs::write(&file, "fn one() {}\n").expect("write the file");
        run(&["add", "lib.rs"]);
        run(&["commit", "-q", "-m", "one"]);
        std::fs::write(&file, "fn two() {}\n").expect("write the file");

        let path = write_branch_diff(&root, "HEAD").expect("the diff is written");
        let diff = std::fs::read_to_string(path.expect("the diff is not empty"));
        std::fs::remove_dir_all(&root).expect("remove the repository");
        let diff = diff.expect("the diff is readable");
        assert!(diff.contains("\n--- a/lib.rs\n+++ b/lib.rs\n"), "{diff}");
    }

    #[test]
    fn empty_arguments_fail_with_error() {
        let error = parse(&[]).expect_err("empty args must fail");
        assert!(error.contains("--diff"));
    }

    #[test]
    fn help_flag_returns_help() {
        assert_eq!(parse(&strings(&["--help"])), Ok(Parsed::Help));
        assert_eq!(parse(&strings(&["-h"])), Ok(Parsed::Help));
    }

    #[test]
    fn parses_diff_with_default_and_custom_base() {
        assert_eq!(
            parse(&strings(&["--diff", "--list"])),
            Ok(Parsed::Run(Request {
                diff: true,
                base: DEFAULT_BASE.to_owned(),
                forwarded: strings(&["--list"]),
            }))
        );
        assert_eq!(
            parse(&strings(&["--diff", "--base", "main", "-j", "4"])),
            Ok(Parsed::Run(Request {
                diff: true,
                base: "main".to_owned(),
                forwarded: strings(&["-j", "4"]),
            }))
        );
    }

    #[test]
    fn rejects_invalid_flag_combinations() {
        assert!(parse(&strings(&["--base", "main"])).is_err());
        assert!(parse(&strings(&["--diff", "--base"])).is_err());
        assert!(parse(&strings(&["--diff", "--in-diff", "a.patch"])).is_err());
        assert!(parse(&strings(&["--diff", "--in-diff=a.patch"])).is_err());
        assert!(parse(&strings(&["--check-baseline"])).is_err());
        assert!(parse(&strings(&["--check-baseline", "out", "-p", "x"])).is_err());
    }

    /// A shard that the matrix leaves out is a part of the crate that no job runs.
    #[test]
    fn the_nightly_matrix_runs_every_shard_of_its_count() {
        let path = workspace_root().join(".github/workflows/mutants.yml");
        let workflow = std::fs::read_to_string(path).expect("the workflow exists");
        let list = workflow
            .lines()
            .find_map(|line| line.trim().strip_prefix("shard: ["))
            .and_then(|line| line.strip_suffix(']'))
            .expect("the shard matrix");
        let shards: Vec<usize> = list
            .split(", ")
            .map(|shard| shard.parse().expect("a shard number"))
            .collect();
        let count = shards.len();
        assert_eq!(shards, (0..count).collect::<Vec<_>>());
        // Round-robin spreads the slow files over all shards, so none runs long.
        let call = format!("--shard \"$SHARD/{count}\" --sharding round-robin ");
        assert!(workflow.contains(&call), "{call}");
        // The job name and the job summary state the same count.
        assert_eq!(workflow.matches(&format!("/{count}")).count(), 3);
    }

    #[test]
    fn forwards_crate_file_and_cargo_test_arguments() {
        assert_eq!(
            parse(&strings(&[
                "-p",
                "oxabl_lsp",
                "-f",
                "crates/oxabl_lsp/src/watch_scope.rs",
                "--",
                "watch_scope",
            ])),
            Ok(Parsed::Run(Request {
                diff: false,
                base: DEFAULT_BASE.to_owned(),
                forwarded: strings(&[
                    "-p",
                    "oxabl_lsp",
                    "-f",
                    "crates/oxabl_lsp/src/watch_scope.rs",
                    "--",
                    "watch_scope",
                ]),
            }))
        );
    }

    #[test]
    fn builds_cargo_args_with_and_without_diff() {
        assert_eq!(
            build_cargo_args(None, &strings(&["-p", "oxabl_schema"])),
            strings(&[
                "mutants",
                "--build-timeout",
                BUILD_TIMEOUT_SECONDS,
                "-p",
                "oxabl_schema"
            ])
        );
        assert_eq!(
            build_cargo_args(Some(Path::new("/tmp/branch.diff")), &strings(&["--list"])),
            strings(&[
                "mutants",
                "--in-diff",
                "/tmp/branch.diff",
                "--build-timeout",
                BUILD_TIMEOUT_SECONDS,
                "--list"
            ])
        );
    }

    #[test]
    fn a_hung_build_ends_unless_the_caller_names_its_own_limit() {
        let args = build_cargo_args(None, &strings(&["-p", "oxabl_schema"]));
        assert!(args.contains(&"--build-timeout".to_owned()));
        for own in [
            &["--build-timeout", "30"][..],
            &["--build-timeout=30"],
            &["--build-timeout-multiplier", "4"],
            &["--build-timeout-multiplier=4"],
        ] {
            let args = build_cargo_args(None, &strings(own));
            assert_eq!(args.len(), own.len() + 1, "{own:?}");
        }
    }
}
