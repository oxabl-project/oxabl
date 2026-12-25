//! The jobs of `.github/workflows/ci.yml`, in the order of that file. A job is a list of steps
//! that stops at its first failure. The runner setup (checkout, toolchain, caches, node) stays
//! in the workflow; everything else is here.

use crate::Context;
use crate::changed::{CLI_TARGET, Tests, Umbrella, UmbrellaTests};
use crate::checks::{self, Outcome};
use crate::tools::{Need, find_on_path};
use std::path::PathBuf;

pub struct Job {
    pub name: &'static str,
    pub steps: Vec<Step>,
    /// Files and directories that the job rewrites. The runner puts them back afterwards.
    pub restore: Vec<PathBuf>,
}

pub struct Step {
    pub name: &'static str,
    pub needs: Vec<Need>,
    pub action: Action,
}

pub enum Action {
    Run(Command),
    Check(fn(&Context) -> Outcome),
}

/// One program run. Paths are relative to the checkout unless they are absolute.
pub struct Command {
    pub program: &'static str,
    pub args: Vec<String>,
    pub directory: PathBuf,
    pub env: Vec<(&'static str, String)>,
    /// Write standard output to this file instead of the log.
    pub stdout_to: Option<PathBuf>,
    /// Directories to create before the run.
    pub make_directories: Vec<PathBuf>,
    /// Directories to create before the run that only the current user can use, as the user's own
    /// temporary directory is. On Windows a directory below the checkout inherits an access list
    /// that lets other users in, and the tools refuse such a directory for their private files.
    pub private_directories: Vec<PathBuf>,
}

impl Command {
    fn new(program: &'static str, args: &[&str]) -> Command {
        assert!(!program.is_empty(), "a command names a program");
        Command {
            program,
            args: args.iter().map(|&a| a.to_owned()).collect(),
            directory: PathBuf::new(),
            env: Vec::new(),
            stdout_to: None,
            make_directories: Vec::new(),
            private_directories: Vec::new(),
        }
    }

    fn cargo(args: &[&str]) -> Command {
        Command::new("cargo", args)
    }

    fn in_directory(mut self, directory: &str) -> Command {
        self.directory = PathBuf::from(directory);
        self
    }

    fn with_env(mut self, name: &'static str, value: impl Into<String>) -> Command {
        self.env.push((name, value.into()));
        self
    }

    fn writing_to(mut self, file: &str) -> Command {
        self.stdout_to = Some(PathBuf::from(file));
        self
    }
}

fn step(name: &'static str, command: Command) -> Step {
    Step {
        name,
        needs: Vec::new(),
        action: Action::Run(command),
    }
}

fn check(name: &'static str, run: fn(&Context) -> Outcome) -> Step {
    Step {
        name,
        needs: Vec::new(),
        action: Action::Check(run),
    }
}

impl Step {
    fn needing(mut self, need: Need) -> Step {
        self.needs.push(need);
        self
    }
}

fn job(name: &'static str, steps: Vec<Step>) -> Job {
    assert!(!steps.is_empty(), "a job has a step");
    Job {
        name,
        steps,
        restore: Vec::new(),
    }
}

impl Job {
    fn restoring(mut self, paths: &[&str]) -> Job {
        self.restore = paths.iter().map(PathBuf::from).collect();
        self
    }
}

const SHELLCHECK: Need = Need::Tool {
    name: "shellcheck",
    hint: "Install it (`apt install shellcheck`) or run inside `mise x shellcheck@0.11.0 --`.",
};
const DASH: Need = Need::Tool {
    name: "dash",
    hint: "Install dash (`apt install dash`) or put it on PATH.",
};
const DOCKER: Need = Need::Tool {
    name: "docker",
    hint: "Install Docker and start its daemon.",
};
const XVFB: Need = Need::Tool {
    name: "xvfb-run",
    hint: "Install it (`apt install xvfb`).",
};
const PNPM: Need = Need::Tool {
    name: "pnpm",
    hint: "Install pnpm 11 on Node 22 (`mise use node@22 pnpm@11`).",
};
const PNPM_CMD: Need = Need::Tool {
    name: "pnpm.cmd",
    hint: "Install pnpm 11 on Node 22; on Windows pnpm is `pnpm.cmd`.",
};
const NODE: Need = Need::Tool {
    name: "node",
    hint: "Install Node 22 (`mise use node@22`).",
};
const BASH: Need = Need::Tool {
    name: "bash",
    hint: "Install bash.",
};
const PWSH: Need = Need::Tool {
    name: "pwsh",
    hint: "Install PowerShell 7 (`apt install powershell`, or from github.com/PowerShell/PowerShell).",
};
const CLIPPY: Need = Need::Tool {
    name: "cargo-clippy",
    hint: "Run `rustup component add clippy`.",
};
const RUSTFMT: Need = Need::Tool {
    name: "cargo-fmt",
    hint: "Run `rustup component add rustfmt`.",
};
const GIT: Need = Need::Tool {
    name: "git",
    hint: "Install git.",
};
/// The hint names the version that `ci.yml` and `audit.yml` install; a test holds the three in step.
const CARGO_AUDIT: Need = Need::Tool {
    name: "cargo-audit",
    hint: "Install it (`cargo install --locked cargo-audit@0.23.0`) or put `cargo-audit` on PATH.",
};
const NEXTEST: Need = Need::Tool {
    name: "cargo-nextest",
    hint: "Install it (`cargo install --locked cargo-nextest`) or put `cargo-nextest` on PATH.",
};

/// The names of the jobs, in the order of `ci.yml`.
pub const JOB_NAMES: [&str; 20] = [
    "check",
    "test",
    "remote-cache",
    "self-update",
    "install-script",
    "musl-binary",
    "windows-binary",
    "windows-lsp",
    "windows-build",
    "fmt",
    "clippy",
    "fuzz-targets",
    "audit",
    "wasm",
    "benches",
    "schema-drift",
    "grammar-drift",
    "vscode-client",
    "vscode-e2e",
    "vscode-e2e-windows",
];

/// Every job. The `test` job runs what `tests` selects.
pub fn all(context: &Context, tests: &Tests) -> Vec<Job> {
    let jobs = vec![
        check_job(),
        test_job(tests),
        remote_cache(context),
        self_update(),
        install_script(),
        musl_binary(context),
        windows_binary(context),
        windows_lsp(context),
        windows_build(context),
        job(
            "fmt",
            vec![
                step(
                    "cargo fmt --check",
                    Command::cargo(&["fmt", "--all", "--", "--check"]),
                )
                .needing(RUSTFMT),
            ],
        ),
        job(
            "clippy",
            vec![
                step(
                    "cargo clippy",
                    Command::cargo(&[
                        "clippy",
                        "--workspace",
                        "--all-targets",
                        "--",
                        "-D",
                        "warnings",
                    ]),
                )
                .needing(CLIPPY),
                check("tigerstyle ratchet", crate::tigerstyle::check_ratchet).needing(CLIPPY),
                check("test timing ratchet", crate::test_timing::check_ratchet),
            ],
        ),
        fuzz_targets(),
        audit(),
        wasm(),
        benches(),
        schema_drift(),
        grammar_drift(),
        vscode_client(),
        vscode_e2e(context),
        vscode_e2e_windows(context),
    ];
    assert!(
        jobs.iter().all(|j| !j.steps.is_empty()),
        "every job has a step"
    );
    jobs
}

fn non_empty_env(name: &str) -> Option<String> {
    std::env::var(name).ok().filter(|value| !value.is_empty())
}

fn use_nextest() -> bool {
    std::env::var_os("GITHUB_ACTIONS").is_some()
        || non_empty_env("OXABL_NEXTEST_PARTITION").is_some()
        || find_on_path("cargo-nextest").is_some()
}

fn nextest_run_args(extra: &[String]) -> Vec<String> {
    let mut args = vec!["nextest".to_owned(), "run".to_owned()];
    if std::env::var_os("GITHUB_ACTIONS").is_some() {
        args.push("--profile".into());
        args.push("ci".into());
    }
    args.push("--no-tests=pass".into());
    args.extend(extra.iter().cloned());
    if let Some(partition) = non_empty_env("OXABL_NEXTEST_PARTITION") {
        args.push("--partition".into());
        args.push(partition);
    }
    args
}

fn test_job_archive_build(archive: &str) -> Vec<Step> {
    assert!(!archive.is_empty(), "an archive path is non-empty");
    let archive_args = vec![
        "nextest".to_owned(),
        "archive".to_owned(),
        "--profile".to_owned(),
        "ci".to_owned(),
        "--workspace".to_owned(),
        "--archive-file".to_owned(),
        archive.to_owned(),
    ];
    vec![
        step(
            "build oxabl_fake_avm",
            Command::cargo(&["build", "-p", "oxabl_fake_avm"]),
        ),
        step("archive workspace tests", cargo_owned(archive_args)).needing(NEXTEST),
        step(
            "cargo test --workspace --doc",
            Command::cargo(&["test", "--workspace", "--doc"]),
        ),
    ]
}

fn test_job_archive_run(archive: &str) -> Vec<Step> {
    assert!(!archive.is_empty(), "an archive path is non-empty");
    let extra = vec![
        "--archive-file".to_owned(),
        archive.to_owned(),
        "--extract-to".to_owned(),
        ".".to_owned(),
        "--extract-overwrite".to_owned(),
        "--workspace-remap".to_owned(),
        ".".to_owned(),
    ];
    let command = cargo_owned(nextest_run_args(&extra)).with_env("OXABL_FAKE_AVM_PREBUILT", "1");
    vec![step("cargo nextest run (archive)", command).needing(NEXTEST)]
}

fn test_job_nextest_scoped(
    packages: &std::collections::BTreeSet<String>,
    umbrella: &Umbrella,
) -> Vec<Step> {
    let mut steps = Vec::new();
    if !packages.is_empty() {
        let mut pkg_args = Vec::with_capacity(packages.len() * 2);
        for package in packages {
            pkg_args.push("-p".into());
            pkg_args.push(package.clone());
        }
        steps.push(
            step(
                "cargo nextest run (changed crates)",
                cargo_owned(nextest_run_args(&pkg_args)),
            )
            .needing(NEXTEST),
        );
        let mut doc_args = vec!["test".to_owned(), "--doc".to_owned()];
        doc_args.extend(pkg_args);
        steps.push(step(
            "cargo test --doc (changed crates)",
            cargo_owned(doc_args),
        ));
    }
    match umbrella {
        Umbrella::None => {}
        Umbrella::All => {
            steps.push(
                step(
                    "cargo nextest run -p oxabl",
                    cargo_owned(nextest_run_args(&["-p".into(), "oxabl".into()])),
                )
                .needing(NEXTEST),
            );
            steps.push(step(
                "cargo test --doc -p oxabl",
                Command::cargo(&["test", "--doc", "-p", "oxabl"]),
            ));
        }
        Umbrella::Targets(targets) => {
            let mut extra: Vec<String> = ["-p", "oxabl"].map(str::to_owned).into();
            for target in targets {
                extra.push("--test".into());
                extra.push(target.clone());
            }
            steps.push(
                step(
                    "cargo nextest run -p oxabl (selected tests)",
                    cargo_owned(nextest_run_args(&extra)),
                )
                .needing(NEXTEST),
            );
        }
    }
    assert!(!steps.is_empty(), "a scoped selection has a test");
    steps
}

fn test_job_nextest(tests: &Tests) -> Vec<Step> {
    match tests {
        Tests::Full => {
            let mut steps = vec![
                step(
                    "cargo nextest run --workspace",
                    cargo_owned(nextest_run_args(&["--workspace".to_owned()])),
                )
                .needing(NEXTEST),
            ];
            let first_or_unsharded = non_empty_env("OXABL_NEXTEST_PARTITION")
                .is_none_or(|p| p.starts_with("count:1/") || p.starts_with("hash:1/"));
            if first_or_unsharded {
                steps.push(step(
                    "cargo test --workspace --doc",
                    Command::cargo(&["test", "--workspace", "--doc"]),
                ));
            }
            steps
        }
        Tests::Nothing => vec![step("no test is selected", Command::new("true", &[]))],
        Tests::Scoped { packages, umbrella } => test_job_nextest_scoped(packages, umbrella),
    }
}

fn test_job_cargo(tests: &Tests) -> Vec<Step> {
    match tests {
        Tests::Full => vec![step(
            "cargo test --workspace",
            Command::cargo(&["test", "--workspace"]),
        )],
        Tests::Nothing => vec![step("no test is selected", Command::new("true", &[]))],
        Tests::Scoped { packages, umbrella } => {
            let mut steps = Vec::new();
            if !packages.is_empty() {
                let mut args = vec!["test".to_owned()];
                for package in packages {
                    args.push("-p".into());
                    args.push(package.clone());
                }
                steps.push(step("cargo test (changed crates)", cargo_owned(args)));
            }
            match umbrella {
                Umbrella::None => {}
                Umbrella::All => steps.push(step(
                    "cargo test -p oxabl",
                    Command::cargo(&["test", "-p", "oxabl"]),
                )),
                Umbrella::Targets(targets) => {
                    let mut args: Vec<String> = ["test", "-p", "oxabl"].map(str::to_owned).into();
                    for target in targets {
                        args.push("--test".into());
                        args.push(target.clone());
                    }
                    steps.push(step(
                        "cargo test -p oxabl (selected tests)",
                        cargo_owned(args),
                    ));
                }
            }
            assert!(!steps.is_empty(), "a scoped selection has a test");
            steps
        }
    }
}

/// The steps of the `test` job. With nothing selected the job has one step that says so: a
/// job never has no step.
fn test_job(tests: &Tests) -> Job {
    let steps = if let Some(archive) = non_empty_env("OXABL_NEXTEST_BUILD_ARCHIVE") {
        test_job_archive_build(&archive)
    } else if let Some(archive) = non_empty_env("OXABL_NEXTEST_ARCHIVE") {
        test_job_archive_run(&archive)
    } else if use_nextest() {
        test_job_nextest(tests)
    } else {
        test_job_cargo(tests)
    };
    job(
        "test",
        steps.into_iter().map(without_dlc_environment).collect(),
    )
}

/// A path that no machine has. A library reads no environment: only a client's `main` does, and
/// passes the value in. With the variable set to this path, a library that reads it again gets a
/// directory that does not exist, and a test of the include paths fails. It also replaces the
/// value of a developer's own shell, which would fail the same tests for the same cause.
const ABSENT_DLC_SOURCES: &str = "/nonexistent/oxabl-dlc-sources";

fn runs_tests(command: &Command) -> bool {
    match command.args.as_slice() {
        [first, ..] if first == "test" => true,
        [first, second, ..] => first == "nextest" && second == "run",
        _ => false,
    }
}

/// Set `OXABL_DLC_SOURCES` to `ABSENT_DLC_SOURCES` for each step that runs tests. A test that
/// needs another value, or none, sets it or removes it on its own child process.
fn without_dlc_environment(mut step: Step) -> Step {
    if let Action::Run(command) = &mut step.action
        && runs_tests(command)
    {
        command
            .env
            .push(("OXABL_DLC_SOURCES", ABSENT_DLC_SOURCES.to_owned()));
    }
    step
}

fn cargo_owned(args: Vec<String>) -> Command {
    assert!(!args.is_empty(), "cargo needs a subcommand");
    let mut command = Command::cargo(&[]);
    command.args = args;
    command
}

fn check_job() -> Job {
    job(
        "check",
        vec![
            step(
                "cargo check --workspace --locked",
                Command::cargo(&["check", "--workspace", "--locked"]),
            ),
            check(
                "workflows use only allowed actions",
                checks::workflows_use_allowed_actions,
            ),
            check(
                "no conflict markers in tracked files",
                checks::no_conflict_markers,
            ),
            check(
                "API model depends on library crates only",
                checks::apimodel_depends_on_library_crates_only,
            ),
            check(
                "fake AVM depends on no oxabl crate",
                checks::fake_avm_has_no_oxabl_dependency,
            ),
            check(
                "only remote-cache reaches the cache client",
                checks::only_the_feature_reaches_the_cache_client,
            ),
            check(
                "no build turns on unicode_lines",
                checks::no_build_turns_on_unicode_lines,
            ),
            check(
                "only the features reach the network stack",
                checks::only_the_features_reach_the_network_stack,
            ),
        ],
    )
}

fn remote_cache(context: &Context) -> Job {
    let bin =
        std::env::var("OXABL_CACHE_BIN_DIR").unwrap_or_else(|_| match std::env::var("HOME") {
            Ok(home) => format!("{home}/oxabl-cache-bin"),
            Err(_) => context
                .root
                .join("target/xtask-ci/oxabl-cache-bin")
                .display()
                .to_string(),
        });
    let test = Command::cargo(&[
        "test",
        "-p",
        "oxabl",
        "--features",
        "remote-cache",
        "--locked",
        "--test",
        "build_remote_cache",
        "--test",
        "build_remote_faults",
        "--test",
        "build_remote_trust",
        "--test",
        "build_remote_fetch_volume",
        "--test",
        "build_remote_fetch_tree",
    ])
    .with_env(
        "OXABL_CACHE_SERVER_BIN",
        format!("{bin}/bin/oxabl-cache-server"),
    )
    .with_env(
        "OXABL_CACHE_ADMIN_BIN",
        format!("{bin}/bin/oxabl-cache-admin"),
    )
    .with_env("OXABL_CACHE_BIN", format!("{bin}/bin/oxabl-cache"));
    job(
        "remote-cache",
        vec![
            // The script builds them only when the directory lacks the pinned revision.
            step(
                "build the cache server, admin tool and member command line",
                Command::new("./scripts/remote-cache-binaries.sh", &[&bin]),
            ),
            step("test the remote cache", test),
        ],
    )
}

fn self_update() -> Job {
    job(
        "self-update",
        vec![
            step(
                "test self-update",
                Command::cargo(&[
                    "test",
                    "-p",
                    "oxabl",
                    "--features",
                    "self-update",
                    "--locked",
                    "--test",
                    "self_update",
                ]),
            ),
            // The unit tests of the install procedure, the zip reader and the record.
            step(
                "test the self-update units",
                Command::cargo(&[
                    "test",
                    "-p",
                    "oxabl",
                    "--features",
                    "self-update",
                    "--locked",
                    "--bin",
                    "oxabl",
                    "--",
                    "self_update::",
                ]),
            ),
            step(
                "clippy oxabl with both features",
                Command::cargo(&[
                    "clippy",
                    "-p",
                    "oxabl",
                    "--all-targets",
                    "--features",
                    "remote-cache,self-update",
                    "--locked",
                    "--",
                    "-D",
                    "warnings",
                ]),
            )
            .needing(CLIPPY),
        ],
    )
}

/// The path of a shell on `PATH`; a missing shell fails its step through its `Need`.
fn shell_path(name: &str) -> String {
    find_on_path(name).map_or_else(|| format!("/bin/{name}"), |path| path.display().to_string())
}

fn install_script() -> Job {
    let test = |shell: &str| {
        Command::cargo(&[
            "test",
            "-p",
            "oxabl",
            "--locked",
            "--test",
            "install_script",
        ])
        .with_env("OXABL_TEST_SH", shell)
    };
    job(
        "install-script",
        vec![
            step(
                "shellcheck",
                Command::new("shellcheck", &["scripts/install.sh"]),
            )
            .needing(SHELLCHECK),
            // dash is /bin/sh on Ubuntu, so this runs the script as a plain POSIX shell.
            step("run the script with dash", test(&shell_path("dash"))).needing(DASH),
            step("run the script with bash", test(&shell_path("bash"))).needing(BASH),
            // The PowerShell installer of Windows, run in PowerShell 7 here and in both
            // PowerShells on Windows (`windows-binary`). The tests are ignored in a plain
            // `cargo test`, which a machine with no PowerShell runs.
            step(
                "run the PowerShell script with pwsh",
                Command::cargo(&[
                    "test",
                    "-p",
                    "oxabl",
                    "--locked",
                    "--test",
                    "install_ps1",
                    "--",
                    "--ignored",
                ]),
            )
            .needing(PWSH),
        ],
    )
}

/// The system layer, the .NET catalog, the shared helpers and the wire types have tests that
/// only a Windows host runs: named events, job objects, the private directory and its DACL,
/// file ids, a UNC path.
fn windows_system_crates() -> Step {
    step(
        "test the system layer and the wire types",
        Command::cargo(&[
            "test",
            "--locked",
            "--no-fail-fast",
            "-p",
            "oxabl_sys",
            "-p",
            "oxabl_dotnet",
            "-p",
            "oxabl_common",
            "-p",
            "oxabl_daemon_protocol",
        ]),
    )
}

/// The whole workspace is linted on Windows too, so a lint in `#[cfg(windows)]` code fails
/// before a release. The remote cache is Unix-only (its client uses Unix file modes), so the
/// Windows job leaves that crate out.
fn windows_clippy() -> Step {
    let mut args = vec!["clippy", "--workspace", "--all-targets", "--locked"];
    if cfg!(windows) {
        args.push("--exclude");
        args.push("oxabl_build_remote");
    }
    args.extend(["--", "-D", "warnings"]);
    step("cargo clippy the workspace", Command::cargo(&args)).needing(CLIPPY)
}

fn windows_binary(context: &Context) -> Job {
    let dist = context
        .root
        .join("target")
        .join("xtask-ci")
        .join("dist-windows");
    let package = dist
        .join("oxabl-x86_64-pc-windows-msvc.zip")
        .display()
        .to_string();
    let dist = dist.display().to_string();
    let test = |what: &[&str]| {
        let mut args = vec![
            "test",
            "-p",
            "oxabl",
            "--release",
            "--features",
            "self-update",
            "--locked",
        ];
        args.extend_from_slice(what);
        Command::cargo(&args)
    };
    job(
        "windows-binary",
        vec![
            // The release workflow publishes this archive. A change that breaks the Windows
            // build fails here, before a release.
            step(
                "build the Windows binary and pack it",
                Command::new(
                    "pwsh",
                    &["-NoProfile", "-File", "scripts/build-windows.ps1", &dist],
                ),
            )
            .needing(PWSH),
            // The packed binary must start, link no Visual C++ runtime and check files by
            // Windows paths.
            step(
                "start the packed binary",
                Command::new(
                    "pwsh",
                    &["-NoProfile", "-File", "scripts/check-windows.ps1", &package],
                ),
            )
            .needing(PWSH),
            // Lints on Windows too: a `#[cfg(windows)]` lint fails here and not on Linux.
            windows_clippy(),
            windows_system_crates(),
            // One run for every test, so that one failure does not hide the others: the job
            // costs a quarter of an hour. The `install_ps1` tests are ignored in a plain run
            // and run here in `powershell` (5.1) and in `pwsh`.
            step(
                "test the Windows paths, the self-update, the installer and the units",
                test(&[
                    "--no-fail-fast",
                    "--bin",
                    "oxabl",
                    "--test",
                    "windows_paths",
                    "--test",
                    "self_update_windows",
                    "--test",
                    "check_cli",
                    "--test",
                    "check_parity_cli",
                    "--test",
                    "install_ps1",
                    "--",
                    "--include-ignored",
                ]),
            )
            .needing(PWSH),
        ],
    )
}

/// A directory for the temporary files of a Windows test run. The runner's own `%TEMP%` has
/// an 8.3 name (`RUNNER~1`) that the daemon never reads back, so two spellings of one root
/// would give two daemons. The checkout path is the long form. The directory is private to the
/// current user, as the runner's own `%TEMP%` is: the daemon, the build cache and the debug adapter
/// refuse a private directory that other users can use.
fn windows_temp(context: &Context, command: Command) -> Command {
    let directory = context.root.join("target").join("xtask-ci").join("tmp");
    let text = directory.display().to_string();
    let mut command = command.with_env("TEMP", text.clone()).with_env("TMP", text);
    command.private_directories.push(directory);
    command
}

/// The tests of the daemon, the language server and the MCP server on Windows: the crates, then
/// the binary driven through its stdio, its daemon registration and its named pipe.
fn windows_lsp(context: &Context) -> Job {
    let test = |what: &[&str]| {
        let mut args = vec!["test", "--locked", "--no-fail-fast"];
        args.extend_from_slice(what);
        windows_temp(context, Command::cargo(&args))
    };
    job(
        "windows-lsp",
        vec![
            step(
                "test the daemon and the language server crates",
                test(&["-p", "oxabl_daemon", "-p", "oxabl_lsp"]),
            ),
            // One binary holds the tests of the binary: they start `oxabl lsp`, `oxabl daemon`
            // and `oxabl mcp`, put each in a job object that ends its daemon, and talk to them
            // over the real named pipe. The feature tests of the language server are in it too.
            step(
                "test the binary: daemon, language server and MCP server",
                test(&["-p", "oxabl", "--test", "lsp_tests"]),
            ),
        ],
    )
}

/// Modules of `build_tests` that need a Unix shell, a signal or a script, and so do not run in
/// the `windows-build` job. The real-AVM tests are not in that binary: a plain `cargo test`
/// leaves them out.
const WINDOWS_BUILD_EXCLUDED: [&str; 2] = ["build_plan_parity", "build_wrapper"];
const BUILD_TARGET: &str = "build_tests";

/// The modules of one consolidated test target, sorted.
fn modules_of(tests: &UmbrellaTests, target: &str) -> Vec<String> {
    assert!(!target.is_empty(), "a target has a name");
    let mut names: Vec<String> = tests
        .modules
        .iter()
        .filter(|(_, home)| home.as_str() == target)
        .map(|(module, _)| module.clone())
        .collect();
    names.sort_unstable();
    names
}

/// The modules of the `cli_tests` target that the `windows-build` job runs: the debug adapter
/// on the fake AVM (`debug_*`) and the `.df` commands.
pub(crate) fn windows_cli_tests(tests: &UmbrellaTests) -> Vec<String> {
    let mut names = modules_of(tests, CLI_TARGET);
    names.retain(|name| tests.is_windows_cli_module(name));
    names
}

/// The modules of the `build_tests` target that the `windows-build` job runs: the fake-AVM
/// tests of `oxabl build`, `oxabl run` and the compile views. The remote cache has no Windows
/// build, so no `build_remote_*` module runs.
pub(crate) fn windows_build_tests(tests: &UmbrellaTests) -> Vec<String> {
    let mut names = modules_of(tests, BUILD_TARGET);
    names.retain(|name| {
        !name.starts_with("build_remote_") && !WINDOWS_BUILD_EXCLUDED.contains(&name.as_str())
    });
    names
}

fn no_build_tests(_: &Context) -> Outcome {
    Err("crates/oxabl/tests lists no test of the build tool, so none would run".into())
}

fn no_cli_tests(_: &Context) -> Outcome {
    Err("crates/oxabl/tests lists no test of the debug adapter or the .df commands, so none would run".into())
}

/// The tests of `oxabl build`, `oxabl run`, the compile views, the debug adapter and the `.df` commands on
/// Windows, with the fake AVM as the runtime. A real OpenEdge install runs the opt-in suite.
fn windows_build(context: &Context) -> Job {
    let tests = UmbrellaTests::load(&context.root).unwrap_or_default();
    // The `build_tests` binary, without the modules that the job leaves out. A skip and not a
    // list of filters: a module that is new runs with no change here.
    let build_names = windows_build_tests(&tests);
    let mut build: Vec<String> = ["-p", "oxabl", "--test", BUILD_TARGET, "--"]
        .map(str::to_owned)
        .into();
    for name in modules_of(&tests, BUILD_TARGET) {
        if !build_names.contains(&name) {
            build.push("--skip".into());
            build.push(format!("{name}::"));
        }
    }
    // The debug adapter and `.df` command modules of `cli_tests`, each by its module path.
    let cli_names = windows_cli_tests(&tests);
    let mut cli: Vec<String> = ["-p", "oxabl", "--test", CLI_TARGET, "--"]
        .map(str::to_owned)
        .into();
    cli.extend(cli_names.iter().map(|name| format!("{name}::")));
    let test = |what: &[&str]| {
        let mut args = vec!["test", "--locked", "--no-fail-fast"];
        args.extend_from_slice(what);
        windows_temp(context, Command::cargo(&args))
    };
    let test_owned = |what: &[String]| {
        let what: Vec<&str> = what.iter().map(String::as_str).collect();
        test(&what)
    };
    job(
        "windows-build",
        vec![
            step(
                "test the build, the debug adapter and the fake AVM crates",
                test(&[
                    "-p",
                    "oxabl_build",
                    "-p",
                    "oxabl_dap",
                    "-p",
                    "oxabl_debug",
                    "-p",
                    "oxabl_fake_avm",
                ]),
            ),
            // A list that is empty (the tests directory could not be read) is a failed step,
            // never a pass: a filter that names no module would run every test or none.
            if build_names.is_empty() {
                check("list the build tests", no_build_tests)
            } else {
                step("test the build and run commands", test_owned(&build))
            },
            if cli_names.is_empty() {
                check("list the debug adapter and .df command tests", no_cli_tests)
            } else {
                step(
                    "test the debug adapter and the .df commands",
                    test_owned(&cli),
                )
            },
        ],
    )
}

fn musl_binary(context: &Context) -> Job {
    let cache = std::env::var("OXABL_MUSL_CACHE").unwrap_or_else(|_| {
        context
            .root
            .join("target/xtask-ci/musl-cache")
            .display()
            .to_string()
    });
    let dist = context
        .root
        .join("target/xtask-ci/dist")
        .display()
        .to_string();
    // The `release` profile: it runs on every pull request, and the fat LTO link of the
    // release's `dist` profile would add minutes to each. The Windows job builds `dist`.
    let mut build = Command::new("./scripts/build-musl.sh", &[&dist])
        .with_env("OXABL_MUSL_CACHE", cache)
        .with_env("OXABL_PROFILE", "release");
    build.make_directories.push(PathBuf::from(&dist));
    let binary = format!("{dist}/oxabl-x86_64-unknown-linux-musl");
    job(
        "musl-binary",
        vec![
            // The release workflow publishes this binary. It must start in the usual OpenEdge
            // image (glibc 2.35) and must not need a shared library.
            step("build the static binary", build).needing(DOCKER),
            step(
                "start the binary in a plain image",
                Command::new("./scripts/check-musl.sh", &[&binary]),
            )
            .needing(DOCKER),
        ],
    )
}

fn fuzz_targets() -> Job {
    // The cargo-fuzz targets are outside the workspace; this keeps them compiling.
    job(
        "fuzz-targets",
        vec![
            step(
                "fmt",
                Command::cargo(&["fmt", "--manifest-path", "fuzz/Cargo.toml", "--", "--check"]),
            )
            .needing(RUSTFMT),
            step(
                "clippy",
                Command::cargo(&[
                    "clippy",
                    "--manifest-path",
                    "fuzz/Cargo.toml",
                    "--bins",
                    "--",
                    "-D",
                    "warnings",
                ]),
            )
            .needing(CLIPPY),
        ],
    )
    .restoring(&["fuzz/Cargo.lock"])
}

/// The RustSec advisories of both lock files: the fuzz crate is outside the workspace and has
/// its own. A vulnerability, an unsound crate and a yanked crate fail the job: cargo-audit
/// reports the last two only as warnings, and an unsound advisory can be a use-after-free.
/// `.cargo/audit.toml` names each advisory that is ignored and why.
fn audit() -> Job {
    job(
        "audit",
        vec![
            step(
                "cargo audit Cargo.lock",
                Command::cargo(&[
                    "audit",
                    "--file",
                    "Cargo.lock",
                    "--deny",
                    "yanked",
                    "--deny",
                    "unsound",
                ]),
            )
            .needing(CARGO_AUDIT),
            step(
                "cargo audit fuzz/Cargo.lock",
                Command::cargo(&[
                    "audit",
                    "--file",
                    "fuzz/Cargo.lock",
                    "--deny",
                    "yanked",
                    "--deny",
                    "unsound",
                ]),
            )
            .needing(CARGO_AUDIT),
        ],
    )
}

fn wasm() -> Job {
    job(
        "wasm",
        vec![
            step(
                "build oxabl_wasm",
                Command::cargo(&[
                    "build",
                    "-p",
                    "oxabl_wasm",
                    "--target",
                    "wasm32-unknown-unknown",
                    "--release",
                ]),
            )
            .needing(Need::RustTarget {
                name: "wasm32-unknown-unknown",
            }),
            check("the module is the size of its budget", wasm_size_in_budget),
            check(
                "the gzip size of the module is the size of its budget",
                wasm_gzip_in_budget,
            ),
        ],
    )
}

/// Each benchmark runs once and is not measured. CodSpeed measures them after the merge only,
/// where a panic in the setup of one bench stops the whole run.
fn benches() -> Job {
    job(
        "benches",
        vec![step(
            "run each benchmark once",
            Command::cargo(&["test", "--workspace", "--bench", "*"]),
        )],
    )
}

/// The module that the `build oxabl_wasm` step writes, below the target directory.
const WASM_MODULE: &str = "wasm32-unknown-unknown/release/oxabl_wasm.wasm";
/// The budget of the module, in bytes, one number on its own line after the comment lines.
const WASM_SIZE_BUDGET: &str = "crates/oxabl_wasm/size-budget.txt";
/// The same for the size of the module with `gzip -9`, the size that a browser downloads.
const WASM_GZIP_BUDGET: &str = "crates/oxabl_wasm/size-budget-gzip.txt";

/// A size that a budget file holds in a band, and the names that its messages use.
struct SizeBudget {
    what: &'static str,
    file: &'static str,
}

const WASM_RAW: SizeBudget = SizeBudget {
    what: "oxabl_wasm.wasm",
    file: WASM_SIZE_BUDGET,
};
const WASM_GZIP: SizeBudget = SizeBudget {
    what: "oxabl_wasm.wasm with gzip -9",
    file: WASM_GZIP_BUDGET,
};

fn wasm_module(context: &Context) -> std::path::PathBuf {
    let target = std::env::var_os("CARGO_TARGET_DIR")
        .map_or_else(|| context.root.join("target"), |dir| context.root.join(dir));
    target.join(WASM_MODULE)
}

fn read_budget(context: &Context, file: &str) -> Result<String, String> {
    let path = context.root.join(file);
    std::fs::read_to_string(&path)
        .map_err(|error| format!("cannot read {}: {error}", path.display()))
}

/// The module is at most 1% over its budget and at most 5% under it. A size under the budget by
/// more than 5% is a failure too: the pull request that made the module smaller writes the new
/// number, so the budget never drifts away from the build.
fn wasm_size_in_budget(context: &Context) -> Outcome {
    let module = wasm_module(context);
    let size = std::fs::metadata(&module)
        .map_err(|error| format!("cannot read the size of {}: {error}", module.display()))?
        .len();
    judge_wasm_size(size, &read_budget(context, WASM_SIZE_BUDGET)?)
}

/// The same band for the size of the module with `gzip -9`.
fn wasm_gzip_in_budget(context: &Context) -> Outcome {
    let size = gzip_size(&wasm_module(context))?;
    judge_wasm_gzip(size, &read_budget(context, WASM_GZIP_BUDGET)?)
}

/// The bytes of `gzip -9` of the file, as `gzip -9 < file | wc -c` counts them (no file name in
/// the header). The program is the `gzip` of the machine: the standard library has no deflate
/// and this crate has no dependency. A machine with no `gzip` fails the check.
fn gzip_size(path: &std::path::Path) -> Result<u64, String> {
    let input = std::fs::File::open(path)
        .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
    let output = std::process::Command::new("gzip")
        .args(["-9", "-c"])
        .stdin(std::process::Stdio::from(input))
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .output()
        .map_err(|error| format!("cannot run gzip (put it on PATH): {error}"))?;
    if !output.status.success() {
        return Err(format!(
            "gzip failed ({}): {}",
            output.status,
            String::from_utf8_lossy(&output.stderr)
        ));
    }
    u64::try_from(output.stdout.len()).map_err(|error| format!("gzip output too large: {error}"))
}

fn judge_wasm_size(size: u64, budget_file: &str) -> Outcome {
    judge_size(&WASM_RAW, size, budget_file)
}

fn judge_wasm_gzip(size: u64, budget_file: &str) -> Outcome {
    judge_size(&WASM_GZIP, size, budget_file)
}

fn judge_size(budget: &SizeBudget, size: u64, budget_file: &str) -> Outcome {
    let (what, file) = (budget.what, budget.file);
    let allowed: u64 = budget_file
        .lines()
        .map(str::trim)
        .find(|line| !line.is_empty() && !line.starts_with('#'))
        .ok_or_else(|| format!("{file} holds no number"))?
        .parse()
        .map_err(|error| format!("{file} does not start with a number: {error}"))?;
    if allowed == 0 {
        return Err(format!("{file} holds a budget of 0 bytes"));
    }
    let most = allowed + allowed / 100;
    let least = allowed - allowed / 20;
    if size > most {
        Err(format!(
            "{what} is {size} bytes, over its budget of {allowed} bytes by more than 1% \
             (at most {most} bytes). Make the module smaller, or raise {file} on purpose.\n"
        ))
    } else if size < least {
        Err(format!(
            "{what} is {size} bytes, under its budget of {allowed} bytes by more than \
             5% (at least {least} bytes). Write {size} in {file}.\n"
        ))
    } else {
        Ok(format!(
            "{what} is {size} bytes; its budget is {allowed} bytes\n"
        ))
    }
}

fn diff(name: &'static str, path: &str) -> Step {
    step(
        name,
        Command::new("git", &["diff", "--exit-code", "--", path]),
    )
    .needing(GIT)
}

fn schema_drift() -> Job {
    let file = "clients/vscode/schemas/oxabl.schema.json";
    job(
        "schema-drift",
        vec![
            // The JSON Schema of oxabl.toml comes from the Rust config structs.
            step(
                "regenerate the schema",
                Command::cargo(&["run", "-p", "oxabl", "--", "schema"]).writing_to(file),
            ),
            diff("assert no drift", file),
        ],
    )
    .restoring(&[file])
}

fn grammar_drift() -> Job {
    let grammar = "clients/vscode/syntaxes/";
    let docs = "crates/oxabl_pipeline/src/keyword_docs.rs";
    let snippets = "crates/oxabl_pipeline/src/completion/snippets.rs";
    let handles = "crates/oxabl_pipeline/src/handle_table.rs";
    let catalog = "crates/oxabl_semantic/src/builtin_catalog.bin";
    let join = "resources/progress_builtin_join.txt";
    let reserved = "crates/oxabl_lexer/src/reserved.rs";
    let generate = |what: &str| Command::cargo(&["run", "-p", "oxabl_codegen", "--", what]);
    job(
        "grammar-drift",
        vec![
            step("regenerate the grammar", generate("grammar")),
            diff("assert no grammar drift", grammar),
            step("regenerate the keyword docs", generate("keyword-docs")),
            diff("assert no keyword docs drift", docs),
            step("regenerate the completion snippets", generate("snippets")),
            diff("assert no completion snippets drift", snippets),
            step("regenerate the handle tables", generate("handle-table")),
            diff("assert no handle table drift", handles),
            step(
                "regenerate the built-in catalog blob and the join report",
                generate("builtin-catalog-table"),
            ),
            diff("assert no built-in catalog blob drift", catalog),
            diff("assert no built-in join report drift", join),
            step(
                "regenerate the reserved keyword table",
                generate("reserved"),
            ),
            diff("assert no reserved keyword table drift", reserved),
        ],
    )
    .restoring(&[grammar, docs, snippets, handles, catalog, join, reserved])
}

fn pnpm(name: &'static str, args: &[&str]) -> Step {
    step(
        name,
        Command::new("pnpm", args).in_directory("clients/vscode"),
    )
    .needing(NODE)
    .needing(PNPM)
}

fn vscode_client() -> Job {
    job(
        "vscode-client",
        vec![
            pnpm("install", &["install", "--frozen-lockfile"]),
            pnpm("typecheck", &["run", "check"]),
            pnpm("test", &["test"]),
            pnpm("grammar tests", &["run", "test:grammar"]),
            // The release workflow publishes the VSIX this script builds.
            step(
                "package",
                Command::new("bash", &["scripts/package-vsix.sh", "dist"])
                    .in_directory("clients/vscode"),
            )
            .needing(BASH)
            .needing(NODE)
            .needing(PNPM),
        ],
    )
}

/// The scenarios of the end-to-end suite that use the real language server and no POSIX shell,
/// `/proc` or fake program of a shell script. The others are not ported to Windows
/// (`clients/vscode/test/e2e/README.md`). The scenario `bundled` runs there without its sessions
/// that use a fake `oxabl` (a script with a shebang line).
const WINDOWS_E2E_SCENARIOS: &str = "highlight,markdown,outline,definition,references,hierarchy,\
folding,document-highlight,inactive-regions,semantic-tokens,snippets,schema,bundled";

/// The VS Code extension packaged and run on Windows, in a real VS Code. Windows needs no
/// display server, so the suite runs as it is.
fn vscode_e2e_windows(context: &Context) -> Job {
    let runtime = std::env::var("OXABL_E2E_RUNTIME")
        .unwrap_or_else(|_| std::env::temp_dir().join("oxrt").display().to_string());
    let binary = context
        .root
        .join("target/debug/oxabl.exe")
        .display()
        .to_string();
    let pnpm = |name: &'static str, args: &[&str]| {
        step(
            name,
            Command::new("pnpm.cmd", args).in_directory("clients/vscode"),
        )
        .needing(NODE)
        .needing(PNPM_CMD)
    };
    let mut run = Command::new("pnpm.cmd", &["run", "test:e2e"])
        .in_directory("clients/vscode")
        .with_env("OXABL_E2E_OXABL", binary)
        .with_env("OXABL_E2E_RUNTIME", runtime.clone())
        .with_env("OXABL_E2E_SCENARIOS", WINDOWS_E2E_SCENARIOS);
    run.make_directories.push(PathBuf::from(runtime));
    job(
        "vscode-e2e-windows",
        vec![
            // The test hooks are on in this binary, as in `vscode-e2e`.
            step(
                "build oxabl",
                Command::cargo(&[
                    "build",
                    "-p",
                    "oxabl",
                    "--locked",
                    "--features",
                    "oxabl_common/test-panics",
                ]),
            ),
            pnpm("install", &["install", "--frozen-lockfile"]),
            // The unit tests and the type check run here as well: the extension reads Windows
            // paths and the Windows install record.
            pnpm("typecheck", &["run", "check"]),
            step("test", unit_tests_with_rustc())
                .needing(NODE)
                .needing(PNPM_CMD),
            // The packaged VSIX in a real VS Code. The suite downloads the pinned VS Code.
            step("end-to-end suite", run)
                .needing(NODE)
                .needing(PNPM_CMD),
        ],
    )
}

/// `pnpm test` with the path of the toolchain's `rustc` in `OXABL_TEST_RUSTC`: on Windows the
/// stand-in programs of the tests are built with it (`clients/vscode/src/standIn.ts`), and a
/// runner image can start the tests with a `PATH` that has no `rustc`. Cargo names the `cargo` of
/// the toolchain that runs this program in `CARGO`; its `rustc` is beside it.
fn unit_tests_with_rustc() -> Command {
    let test = Command::new("pnpm.cmd", &["test"]).in_directory("clients/vscode");
    let Some(cargo) = std::env::var_os("CARGO") else {
        return test;
    };
    let rustc = PathBuf::from(cargo).with_file_name("rustc.exe");
    if !rustc.is_file() {
        return test;
    }
    test.with_env("OXABL_TEST_RUSTC", rustc.display().to_string())
}

fn vscode_e2e(context: &Context) -> Job {
    let build_oxabl = step(
        "build oxabl",
        Command::cargo(&[
            "build",
            "-p",
            "oxabl",
            "--locked",
            "--features",
            "oxabl_common/test-panics",
        ]),
    );
    if non_empty_env("OXABL_E2E_PREPARE_ONLY").is_some() {
        let package = step(
            "package",
            Command::new("bash", &["scripts/package-vsix.sh", "dist"])
                .in_directory("clients/vscode"),
        )
        .needing(BASH)
        .needing(NODE)
        .needing(PNPM);
        return job(
            "vscode-e2e",
            vec![
                build_oxabl,
                pnpm("install", &["install", "--frozen-lockfile"]),
                package,
            ],
        );
    }
    let runtime = non_empty_env("OXABL_E2E_RUNTIME")
        .unwrap_or_else(|| std::env::temp_dir().join("oxrt").display().to_string());
    let prebuilt_binary = non_empty_env("OXABL_E2E_OXABL");
    let binary = prebuilt_binary.clone().unwrap_or_else(|| {
        context
            .root
            .join("target/debug/oxabl")
            .display()
            .to_string()
    });
    let mut run = Command::new("xvfb-run", &["-a", "pnpm", "run", "test:e2e"])
        .in_directory("clients/vscode")
        .with_env("OXABL_E2E_OXABL", binary)
        .with_env("OXABL_E2E_RUNTIME", runtime.clone());
    run.make_directories.push(PathBuf::from(runtime));
    let mut steps = Vec::new();
    // Skip compiling oxabl when CI passed a prebuilt artifact from `vscode-e2e-build`.
    if prebuilt_binary.is_none() {
        steps.push(build_oxabl);
    }
    steps.push(pnpm("install", &["install", "--frozen-lockfile"]));
    // The update scenarios package a newer VSIX from the tree, which needs the bundle, also when
    // the VSIX under test was built by another job.
    steps.push(pnpm("build", &["run", "build"]));
    // The packaged VSIX in a real VS Code. The suite downloads the pinned VS Code.
    steps.push(
        step("end-to-end suite", run)
            .needing(XVFB)
            .needing(NODE)
            .needing(PNPM),
    );
    job("vscode-e2e", steps)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn context() -> Context {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("..");
        Context {
            log_dir: root.join("target/xtask-ci/logs"),
            root,
            verbose: false,
        }
    }

    #[test]
    fn jobs_come_in_the_order_of_the_workflow() {
        let names: Vec<&str> = all(&context(), &Tests::Full)
            .iter()
            .map(|j| j.name)
            .collect();
        assert_eq!(names, JOB_NAMES);
    }

    /// A test run holds `OXABL_DLC_SOURCES` at a path that does not exist, so that a library that
    /// reads the variable inside a resolution fails a test (a client reads it once, in `main`).
    #[test]
    fn test_runs_set_the_dlc_variable_to_an_absent_path() {
        let selections = [
            Tests::Full,
            Tests::Scoped {
                packages: ["oxabl_pipeline".to_owned()].into(),
                umbrella: Umbrella::All,
            },
        ];
        for tests in &selections {
            let job = test_job(tests);
            let mut test_steps = 0;
            for step in &job.steps {
                let Action::Run(command) = &step.action else {
                    continue;
                };
                if !runs_tests(command) {
                    continue;
                }
                test_steps += 1;
                assert!(
                    command
                        .env
                        .contains(&("OXABL_DLC_SOURCES", ABSENT_DLC_SOURCES.to_owned())),
                    "{} sets the variable",
                    step.name
                );
            }
            assert!(test_steps > 0, "the selection has a test step");
        }
    }

    fn workflow(name: &str) -> String {
        std::fs::read_to_string(context().root.join(format!(".github/workflows/{name}")))
            .expect("the workflow exists")
    }

    /// The lines of one job of a workflow: from its header to the next job.
    fn job_block<'a>(workflow: &'a str, name: &str) -> Vec<&'a str> {
        let header = format!("  {name}:");
        let block: Vec<&str> = workflow
            .lines()
            .skip_while(|line| *line != header)
            .skip(1)
            .take_while(|line| !line.starts_with("  ") || line.starts_with("   "))
            .collect();
        assert!(!block.is_empty(), "job {name} is in the workflow");
        block
    }

    /// A line that runs xtask: a comment does not.
    fn is_call(line: &str) -> bool {
        line.contains("cargo xtask ci") && !line.trim_start().starts_with('#')
    }

    fn xtask_calls<'a>(block: &[&'a str]) -> Vec<&'a str> {
        block.iter().copied().filter(|line| is_call(line)).collect()
    }

    /// Prep jobs that compile artifacts once before a sharded matrix job runs: `(workflow_id, xtask_job)`.
    const PREP_JOBS: [(&str, &str); 2] =
        [("test-archive", "test"), ("vscode-e2e-build", "vscode-e2e")];

    /// Each workflow job must run its xtask job, and no other, so that CI cannot drift from here.
    /// The `test` job has two calls: the scoped one of a pull request and the full one.
    #[test]
    fn every_workflow_job_calls_its_xtask_job() {
        let workflow = workflow("ci.yml");
        let mut counted = 0;
        for name in JOB_NAMES {
            let calls = xtask_calls(&job_block(&workflow, name));
            let expected = if name == "test" { 2 } else { 1 };
            assert_eq!(calls.len(), expected, "job {name}: {calls:?}");
            for call in &calls {
                assert!(
                    call.trim_end().ends_with(&format!("cargo xtask ci {name}"))
                        || call
                            .trim_end()
                            .ends_with(&format!("\"origin/$BASE\" {name}")),
                    "{name}: {call}"
                );
            }
            counted += calls.len();
        }
        for (workflow_id, xtask_name) in PREP_JOBS {
            let calls = xtask_calls(&job_block(&workflow, workflow_id));
            assert_eq!(calls.len(), 1, "prep job {workflow_id}: {calls:?}");
            assert!(
                calls[0]
                    .trim_end()
                    .ends_with(&format!("cargo xtask ci {xtask_name}")),
                "{workflow_id}: {}",
                calls[0]
            );
            counted += calls.len();
        }
        // The `changes` job only lists jobs.
        let selection = xtask_calls(&job_block(&workflow, "changes"));
        assert!(!selection.is_empty());
        assert!(
            selection
                .iter()
                .all(|call| call.contains("--list") || call.contains("--is-version-only")),
            "{selection:?}"
        );
        counted += selection.len();
        assert_eq!(workflow.lines().filter(|l| is_call(l)).count(), counted);
    }

    /// A job runs only when `changes` selected it (every job on a full run), and no job runs on `closed`.
    #[test]
    fn every_job_runs_only_when_selected_and_never_on_close() {
        let workflow = workflow("ci.yml");
        for name in JOB_NAMES {
            let block = job_block(&workflow, name).join("\n");
            assert!(
                block.contains("needs: changes") || block.contains("needs: [changes,"),
                "{name} needs changes"
            );
            assert!(
                block.contains("github.event.action != 'closed'"),
                "{name} skips a closed event"
            );
            assert!(
                block.contains(&format!(
                    "contains(fromJSON(needs.changes.outputs.jobs), '{name}')"
                )),
                "{name} runs only when selected: a full run selects every job"
            );
        }
        for (workflow_id, xtask_name) in PREP_JOBS {
            let block = job_block(&workflow, workflow_id).join("\n");
            assert!(
                block.contains("needs: changes"),
                "{workflow_id} needs changes"
            );
            assert!(
                block.contains("github.event.action != 'closed'"),
                "{workflow_id} skips a closed event"
            );
            assert!(
                block.contains(&format!(
                    "contains(fromJSON(needs.changes.outputs.jobs), '{xtask_name}')"
                )),
                "{workflow_id} runs only when {xtask_name} is selected"
            );
        }
        assert!(
            workflow.contains("\n  merge_group:\n"),
            "the merge queue runs CI"
        );
    }

    /// The required check `CI` waits for every job, and runs even when one fails or is skipped.
    #[test]
    fn the_ci_job_waits_for_every_job() {
        let workflow = workflow("ci.yml");
        let block = job_block(&workflow, "ci").join("\n");
        assert!(block.contains("name: CI\n"), "the check is named CI");
        assert!(block.contains("if: always()"), "CI runs after a failure");
        assert!(
            !block.contains("EVENT"),
            "CI judges a run by what `changes` selected, not by its event"
        );
        assert!(
            block.contains("($selected | length) > 0"),
            "an empty selection is not a pass"
        );
        let changes = job_block(&workflow, "changes").join("\n");
        assert!(
            changes.contains("cargo xtask ci --is-version-only --base \"$base\""),
            "the selection reads the content of the diff, not a branch name"
        );
        assert!(
            changes.contains("MERGE_BASE: ${{ github.event.merge_group.base_sha }}"),
            "the merge queue diff starts at the base of its group"
        );
        assert!(
            !changes.contains("release-please"),
            "no rule by branch name"
        );
        let needs = block
            .lines()
            .find(|line| line.trim_start().starts_with("needs:"))
            .expect("CI has needs");
        for name in JOB_NAMES
            .iter()
            .copied()
            .chain(PREP_JOBS.iter().map(|(id, _)| *id))
            .chain(["changes"])
        {
            assert!(
                needs.contains(&format!("{name},")) || needs.contains(&format!("{name}]")),
                "CI does not wait for {name}"
            );
        }
        let jobs_section = workflow.split("\njobs:\n").nth(1).expect("a jobs section");
        let ids = jobs_section
            .lines()
            .filter(|line| line.starts_with("  ") && !line.starts_with("   "))
            .filter_map(|line| line.trim().strip_suffix(':'))
            .filter(|id| !id.starts_with('#'))
            .count();
        // The jobs, the prep jobs, `changes` and `ci`.
        assert_eq!(ids, JOB_NAMES.len() + PREP_JOBS.len() + 2);
    }

    /// A full run (a merge group, `full-ci`) keeps `audit` only when the changed paths select it,
    /// so a new advisory does not stop a merge that changes no dependency. A run on request keeps it.
    #[test]
    fn a_full_run_keeps_the_advisory_check_only_for_a_dependency_change() {
        let workflow = workflow("ci.yml");
        let changes = job_block(&workflow, "changes").join("\n");
        let full = changes
            .split("list=$(cargo xtask ci --list)")
            .nth(1)
            .expect("the full branch lists every job");
        let guard = "if [ \"$EVENT\" != workflow_dispatch ]; then\n              changed=$(cargo xtask ci --changed --base \"$base\" --list)\n              if ! grep -qx audit <<<\"$changed\"; then list=$(grep -vx audit <<<\"$list\"); fi\n            fi";
        let end = full.find("\n          fi").expect("the full branch ends");
        assert!(full[..end].contains(guard), "{}", &full[..end]);
    }

    /// The version of cargo-audit that CI installs.
    const CARGO_AUDIT_VERSION: &str = "0.23.0";

    /// The three places that name the version of cargo-audit agree.
    #[test]
    fn the_cargo_audit_version_is_the_same_everywhere() {
        let wanted = format!("cargo-audit@{CARGO_AUDIT_VERSION}");
        let Need::Tool { hint, .. } = CARGO_AUDIT else {
            panic!("cargo-audit is a tool");
        };
        assert!(hint.contains(&wanted), "{hint}");
        for name in ["ci.yml", "audit.yml"] {
            let text = workflow(name);
            let pins: Vec<&str> = text
                .match_indices("cargo-audit@")
                .map(|(at, _)| text[at..].split_whitespace().next().unwrap_or(""))
                .collect();
            assert_eq!(pins, vec![wanted.as_str()], "{name}");
        }
    }

    /// Only a newer push to a pull request may cancel a CI run; master and merge groups keep theirs.
    #[test]
    fn only_a_pull_request_run_is_cancelled() {
        let workflow = workflow("ci.yml");
        assert!(
            workflow.contains("cancel-in-progress: ${{ github.event_name == 'pull_request' }}"),
            "a master or merge group run is never cancelled"
        );
        assert!(
            workflow.contains(
                "group: ci-${{ github.workflow }}-${{ github.event.pull_request.number && format('pr-{0}', github.event.pull_request.number) || github.ref }}"
            ),
            "a pull request's group is its number: a merged pull request's `closed` run has the base branch as its ref"
        );
    }

    /// A push to master runs no CI job: the merge group of that commit ran them all. The caches
    /// of master are saved by `cache.yml` alone, and no CI job saves a cache.
    #[test]
    fn a_push_to_master_saves_caches_and_runs_no_ci() {
        let ci = workflow("ci.yml");
        let triggers = ci.split("\njobs:\n").next().expect("a header");
        assert!(!triggers.contains("\n  push:"), "CI runs no job on a push");
        assert!(
            triggers.contains("\n  workflow_dispatch:"),
            "CI runs on request"
        );
        assert!(
            !ci.contains("save-registry"),
            "no CI job saves the registry"
        );
        assert!(
            !ci.contains("actions/cache/save"),
            "no CI job saves a cache"
        );

        let cache = workflow("cache.yml");
        assert!(
            cache.contains("on:\n  push:\n    branches: [master]\n"),
            "the caches are saved on a push to master"
        );
        assert!(
            !cache.contains("pull_request"),
            "a pull request saves no cache"
        );
        assert!(
            !cache.contains("merge_group"),
            "a merge group saves no cache"
        );
        let registry = job_block(&cache, "registry").join("\n");
        assert!(
            registry.contains("save-registry: true"),
            "the registry is saved"
        );
        let musl = job_block(&cache, "musl").join("\n");
        assert!(
            musl.contains("actions/cache/save"),
            "the musl cache is saved"
        );
        assert!(
            musl.contains("cargo xtask ci musl-binary"),
            "the musl cache holds what the musl-binary job builds"
        );
    }

    /// The Windows jobs run on a Windows runner with the time limits that their length needs, and
    /// no other job does.
    #[test]
    fn the_windows_jobs_run_on_windows_and_no_other_job_does() {
        let workflow = workflow("ci.yml");
        let limits = [
            ("windows-binary", 60),
            ("windows-lsp", 45),
            ("windows-build", 45),
            ("vscode-e2e-windows", 35),
        ];
        for name in JOB_NAMES {
            let block = job_block(&workflow, name).join("\n");
            let on_windows = block.contains("runs-on: windows-latest");
            let expected = limits.iter().find(|(job, _)| *job == name);
            assert_eq!(on_windows, expected.is_some(), "{name}");
            if let Some((_, minutes)) = expected {
                assert!(
                    block.contains(&format!("timeout-minutes: {minutes}\n")),
                    "{name} has a limit of {minutes} minutes"
                );
            }
        }
    }

    fn command_text(step: &Step) -> String {
        match &step.action {
            Action::Run(command) => format!("{} {}", command.program, command.args.join(" ")),
            Action::Check(_) => String::new(),
        }
    }

    fn job_by_name(name: &str) -> Job {
        all(&context(), &Tests::Full)
            .into_iter()
            .find(|job| job.name == name)
            .expect("the job exists")
    }

    /// The Windows binary job also tests the system layer, the .NET catalog, the shared helpers
    /// and the wire types, where the Windows-only tests are.
    #[test]
    fn the_windows_binary_job_tests_the_system_crates() {
        let job = job_by_name("windows-binary");
        let text: Vec<String> = job.steps.iter().map(command_text).collect();
        let crates = text
            .iter()
            .find(|line| line.contains("-p oxabl_sys"))
            .expect("a step tests the system layer");
        for name in [
            "oxabl_sys",
            "oxabl_dotnet",
            "oxabl_common",
            "oxabl_daemon_protocol",
        ] {
            assert!(crates.contains(&format!("-p {name}")), "{name}: {crates}");
        }
        assert!(crates.contains("--locked"), "{crates}");
    }

    /// The Windows binary job lints the whole workspace on Windows, so a lint in
    /// `#[cfg(windows)]` code fails before a release.
    #[test]
    fn the_windows_binary_job_runs_clippy_on_the_workspace() {
        let job = job_by_name("windows-binary");
        let clippy = job
            .steps
            .iter()
            .map(command_text)
            .find(|line| line.starts_with("cargo clippy "))
            .expect("a step runs cargo clippy");
        for part in ["--workspace", "--all-targets", "--locked", "-- -D warnings"] {
            assert!(clippy.contains(part), "{part}: {clippy}");
        }
    }

    /// The modules of a consolidated test target that its `main.rs` compiles on every system:
    /// a `mod` line with no `#[cfg(unix)]` before it.
    fn portable_modules(target: &str) -> Vec<String> {
        let path = context()
            .root
            .join("crates/oxabl/tests")
            .join(target)
            .join("main.rs");
        let text = std::fs::read_to_string(&path).expect("the target has a main.rs");
        let mut modules = Vec::new();
        let mut gated = false;
        for line in text.lines() {
            let line = line.trim();
            if line.starts_with("#[cfg(") {
                gated = true;
            } else if let Some(name) = line.strip_prefix("mod ") {
                if !gated {
                    modules.push(name.trim_end_matches(';').to_owned());
                }
                gated = false;
            } else if !line.starts_with("#[") {
                gated = false;
            }
        }
        modules
    }

    #[test]
    fn the_windows_lsp_job_runs_the_daemon_server_and_mcp_tests() {
        let job = job_by_name("windows-lsp");
        let text = job
            .steps
            .iter()
            .map(command_text)
            .collect::<Vec<_>>()
            .join("\n");
        for part in ["-p oxabl_daemon", "-p oxabl_lsp", "--test lsp_tests"] {
            assert!(text.contains(part), "{part}: {text}");
        }
        // The job runs the whole binary, so a module runs on Windows when `main.rs` does not
        // keep it for Unix.
        let portable = portable_modules("lsp_tests");
        for module in [
            "session",
            "daemon_cli_smoke",
            "lsp_stdio_smoke",
            "daemon_start_lsp",
            "daemon_exit_lsp",
            "connection_queue_daemon",
            "open_burst_lsp",
            "mcp_stdio",
            "definition_lsp",
            "hover_lsp",
        ] {
            assert!(
                portable.iter().any(|name| name == module),
                "{module} runs on Windows"
            );
        }
    }

    /// The build job runs the fake-AVM tests of the build tool and the adapter, and leaves out
    /// what needs a shell, a script or an OpenEdge install.
    #[test]
    fn the_windows_build_job_runs_the_fake_avm_tests_only() {
        let tests = UmbrellaTests::load(&context().root).expect("the tests directory is read");
        let mut names = windows_build_tests(&tests);
        names.extend(windows_cli_tests(&tests));
        for wanted in [
            "build_view_cli",
            "build_run_cli",
            "build_compile_basic",
            "debug_adapter_cli",
            "debug_paths_cli",
            "format_df_cli",
            "schema_check_cli",
            "schema_diff_cli",
            "schema_rename_cli",
        ] {
            assert!(names.iter().any(|n| n == wanted), "{wanted} is run");
        }
        for left_out in [
            "build_openedge",
            "build_openedge_scratch",
            "build_remote_cache",
            "build_remote_absent",
            "build_plan_parity",
            "build_wrapper",
            "debug_openedge",
            "windows_paths",
            "format_cli",
        ] {
            assert!(
                !names.iter().any(|n| n == left_out),
                "{left_out} is not run"
            );
        }
        let job = job_by_name("windows-build");
        let text = job
            .steps
            .iter()
            .map(command_text)
            .collect::<Vec<_>>()
            .join("\n");
        for part in [
            "-p oxabl_build",
            "-p oxabl_dap",
            "-p oxabl_fake_avm",
            "--test build_tests -- ",
            "--skip build_plan_parity::",
            "--skip build_wrapper::",
            "--skip build_remote_absent::",
            "--test cli_tests -- ",
            " debug_adapter_cli::",
            " debug_paths_cli::",
            " debug_variables_cli::",
            " format_df_cli::",
            " schema_check_cli::",
            " schema_diff_cli::",
            " schema_rename_cli::",
        ] {
            assert!(text.contains(part), "{part}: {text}");
        }
        // A module that the job runs is never skipped, and the adapter step names no other
        // module of `cli_tests`.
        assert!(!text.contains("--skip build_view_cli::"), "{text}");
        assert!(!text.contains("format_cli::"), "{text}");
        // The modules of the adapter run on Windows only when `main.rs` compiles them there.
        let portable = portable_modules("cli_tests");
        for module in windows_cli_tests(&tests) {
            assert!(portable.contains(&module), "{module} runs on Windows");
        }
        let portable = portable_modules("build_tests");
        for module in ["build_view_cli", "build_run_cli", "build_compile_basic"] {
            assert!(
                portable.iter().any(|name| name == module),
                "{module} runs on Windows"
            );
        }
    }

    /// The end-to-end job on Windows runs the Windows binary and names a scenario list that
    /// matches scenarios of the suite.
    #[test]
    fn the_windows_end_to_end_job_names_scenarios_of_the_suite() {
        let runner =
            std::fs::read_to_string(context().root.join("clients/vscode/test/e2e/run.mjs"))
                .expect("the e2e runner exists");
        for prefix in WINDOWS_E2E_SCENARIOS.split(',') {
            assert!(
                runner.contains(&format!("[\"{prefix}")),
                "no scenario starts with {prefix}"
            );
        }
        let job = job_by_name("vscode-e2e-windows");
        let run = job
            .steps
            .iter()
            .find_map(|step| match &step.action {
                Action::Run(command) if command.args.contains(&"test:e2e".to_owned()) => {
                    Some(command)
                }
                _ => None,
            })
            .expect("a step runs the suite");
        assert!(
            run.env.iter().any(|(name, value)| {
                *name == "OXABL_E2E_OXABL" && value.ends_with("oxabl.exe")
            })
        );
    }

    /// The check job fails on a conflict marker that a merge left in a tracked file.
    #[test]
    fn the_tree_has_no_conflict_markers() {
        let outcome = checks::no_conflict_markers(&context());
        assert!(outcome.is_ok(), "{outcome:?}");
    }

    /// The wasm job fails on a module over its budget, and on a module far under it.
    #[test]
    fn the_wasm_budget_holds_the_module_in_a_band() {
        let file = "# the budget\n\n1000000\n";
        assert!(judge_wasm_size(1_000_000, file).is_ok());
        assert!(
            judge_wasm_size(1_010_000, file).is_ok(),
            "1% over is the limit"
        );
        assert!(
            judge_wasm_size(950_000, file).is_ok(),
            "5% under is the limit"
        );
        let over = judge_wasm_size(1_010_001, file).expect_err("over the budget");
        assert!(over.contains("over its budget"), "{over}");
        let under = judge_wasm_size(949_999, file).expect_err("far under the budget");
        assert!(under.contains("Write 949999"), "{under}");
    }

    /// A budget file that holds no number, a word or a zero is not a pass.
    #[test]
    fn a_wasm_budget_file_that_is_not_a_number_fails() {
        for file in ["", "# only a comment\n", "big\n", "0\n"] {
            assert!(judge_wasm_size(1, file).is_err(), "{file:?}");
        }
    }

    /// The committed budget is a number that the job can read.
    #[test]
    fn the_committed_wasm_budget_is_a_number() {
        let text = std::fs::read_to_string(context().root.join(WASM_SIZE_BUDGET))
            .expect("the budget file exists");
        let budget = judge_wasm_size(0, &text).expect_err("a module of 0 bytes is under budget");
        assert!(budget.contains("under its budget"), "{budget}");
    }

    /// The gzip size has the same band as the raw size, and its message names the gzip budget.
    #[test]
    fn the_wasm_gzip_budget_holds_the_gzip_size_in_a_band() {
        let file = "# the budget\n\n1000000\n";
        assert!(judge_wasm_gzip(1_000_000, file).is_ok());
        assert!(
            judge_wasm_gzip(1_010_000, file).is_ok(),
            "1% over is the limit"
        );
        assert!(
            judge_wasm_gzip(950_000, file).is_ok(),
            "5% under is the limit"
        );
        let over = judge_wasm_gzip(1_010_001, file).expect_err("over the budget");
        assert!(over.contains("with gzip -9"), "{over}");
        assert!(over.contains("over its budget"), "{over}");
        assert!(over.contains(WASM_GZIP_BUDGET), "{over}");
        let under = judge_wasm_gzip(949_999, file).expect_err("far under the budget");
        assert!(
            under.contains(&format!("Write 949999 in {WASM_GZIP_BUDGET}")),
            "{under}"
        );
        for file in ["", "# only a comment\n", "big\n", "0\n"] {
            assert!(judge_wasm_gzip(1, file).is_err(), "{file:?}");
        }
    }

    /// The committed gzip budget is a number that the job can read.
    #[test]
    fn the_committed_wasm_gzip_budget_is_a_number() {
        let text = std::fs::read_to_string(context().root.join(WASM_GZIP_BUDGET))
            .expect("the gzip budget file exists");
        let budget =
            judge_wasm_gzip(0, &text).expect_err("a module of 0 bytes is under the budget");
        assert!(budget.contains("under its budget"), "{budget}");
    }

    /// `gzip_size` is the size that `gzip -9` gives for the bytes of a file: the shipped catalog
    /// compresses to about a quarter, and a file that does not exist is an error, not a size.
    #[test]
    fn the_gzip_size_is_the_compressed_size_of_the_file() {
        let blob = context()
            .root
            .join("crates/oxabl_semantic/src/builtin_catalog.bin");
        let raw = std::fs::metadata(&blob).expect("the shipped blob").len();
        let packed = gzip_size(&blob).expect("gzip is on the PATH");
        assert!(packed > raw / 8 && packed < raw / 2, "{packed} of {raw}");
        let missing = context().root.join("no/such/file");
        assert!(gzip_size(&missing).is_err());
    }

    #[test]
    fn codspeed_runs_on_master_and_on_request_only() {
        let workflow = workflow("codspeed.yml");
        assert!(
            !workflow.contains("pull_request"),
            "no benchmark on a pull request"
        );
        assert!(workflow.contains("workflow_dispatch"));
        assert!(
            workflow.contains("cancel-in-progress: false"),
            "a master run is never cancelled"
        );
    }

    /// The `vsix` job of the release workflow builds the platform VSIXs from the released binaries,
    /// so it must wait for both binary jobs (a skipped one still lets it run, a failed one does
    /// not), call `release-vsix.sh`, and upload the four VSIXs with their checksums.
    #[test]
    fn the_release_vsix_job_waits_for_the_binaries_and_uploads_the_four_vsixs() {
        let workflow = workflow("release.yml");
        let block = job_block(&workflow, "vsix").join("\n");

        let needs = block
            .lines()
            .find(|line| line.trim_start().starts_with("needs:"))
            .expect("the job has needs");
        for name in ["release-please", "binary", "windows-binary"] {
            assert!(
                needs.contains(&format!("{name},")) || needs.contains(&format!("{name}]")),
                "the vsix job does not wait for {name}"
            );
        }

        let condition = block
            .split("if: >-")
            .nth(1)
            .and_then(|rest| rest.split("runs-on:").next())
            .expect("the job has an if");
        assert!(
            condition.contains("!cancelled()"),
            "a skipped binary job would skip this job without !cancelled()"
        );
        for job in ["binary", "windows-binary"] {
            assert!(
                condition.contains(&format!("needs.{job}.result != 'failure'")),
                "a failed {job} must stop the vsix job"
            );
        }

        let run_lines: Vec<&str> = block
            .lines()
            .map(str::trim)
            .filter(|line| !line.starts_with('#'))
            .collect();
        assert!(
            run_lines
                .iter()
                .any(|line| line.contains("scripts/release-vsix.sh")),
            "the job does not call release-vsix.sh"
        );
        assert!(
            !run_lines
                .iter()
                .any(|line| line.contains("scripts/package-vsix.sh")),
            "the job packages by itself: it must use release-vsix.sh, which pins the binary"
        );

        let uploads: Vec<usize> = block
            .match_indices("gh release upload")
            .map(|(at, _)| at)
            .collect();
        assert_eq!(uploads.len(), 1, "one upload call for the four VSIXs");
        let upload = &block[uploads[0]..];
        for suffix in ["linux-x64", "alpine-x64", "win32-x64", "universal"] {
            for file in [
                format!("dist/oxabl-vscode-$version-{suffix}.vsix\""),
                format!("dist/oxabl-vscode-$version-{suffix}.vsix.sha256\""),
            ] {
                assert!(upload.contains(&file), "the upload lacks {file}");
            }
        }
        assert!(
            !block.contains("gh release delete-asset"),
            "no asset is withdrawn: no updater reads the order of the assets"
        );
    }

    /// The jobs that build or publish the assets of a release check out the release tag, on a
    /// push too, and stop before any other step when its commit is not on `master`. The
    /// environment rule of `stores` sees only the branch of the run, never `inputs.tag`, so a
    /// manual run with a tag on any commit would otherwise publish that commit.
    #[test]
    fn the_release_jobs_build_only_a_tag_on_master() {
        let workflow = workflow("release.yml");
        let jobs: Vec<&str> = workflow
            .lines()
            .skip_while(|line| *line != "jobs:")
            .filter_map(|line| line.strip_prefix("  ")?.strip_suffix(':'))
            .filter(|name| !name.starts_with(' ') && !name.contains(' '))
            .collect();
        let mut tagged = Vec::new();
        for job in jobs {
            let code: Vec<&str> = job_block(&workflow, job)
                .into_iter()
                .map(str::trim)
                .filter(|line| !line.starts_with('#'))
                .collect();
            let Some(reference) = code.iter().find(|line| line.starts_with("ref:")) else {
                continue;
            };
            tagged.push(job);
            let output = if job.contains("binary") {
                "oxabl_tag"
            } else {
                "vscode_tag"
            };
            assert_eq!(
                *reference,
                format!(
                    "ref: refs/tags/${{{{ inputs.tag || needs.release-please.outputs.{output} }}}}"
                ),
                "job {job} must check out the release tag, also on a push"
            );
            assert!(
                code.contains(&"fetch-depth: 0"),
                "job {job} needs the history of master to check the tag"
            );
            let check = "if ! git merge-base --is-ancestor HEAD origin/master; then";
            let at = code.iter().position(|line| *line == check);
            let at =
                at.unwrap_or_else(|| panic!("job {job} does not check that the tag is on master"));
            // A step's `run:` follows a `- ` or a `name:` line; `defaults: run:` has no value.
            let first_run = code.iter().position(|line| {
                let line = line.strip_prefix("- ").unwrap_or(line);
                line.starts_with("run: ")
            });
            assert_eq!(
                first_run.map(|run| run + 1),
                Some(at),
                "in job {job} the check of the tag must be the first run step"
            );
        }
        assert_eq!(
            tagged,
            ["binary", "windows-binary", "vsix", "stores"],
            "the jobs that check out a release tag"
        );
    }

    /// A new Rust release changes no check until a commit raises the version: the setup action
    /// has a full version as its default, and the container of the static binary names one of its
    /// own, because the official image comes some days after a release. Only the fuzz workflow
    /// names a toolchain, for nightly.
    #[test]
    fn the_rust_version_is_pinned() {
        let root = context().root;
        let read = |path: &str| std::fs::read_to_string(root.join(path)).expect("the file exists");
        let is_full = |version: &str| {
            let numbers = version.split('.').map(str::parse::<u32>);
            numbers.clone().count() == 3 && numbers.into_iter().all(|part| part.is_ok())
        };
        let action = read(".github/actions/setup-rust/action.yml");
        let version = action
            .lines()
            .skip_while(|line| line.trim() != "toolchain:")
            .find_map(|line| line.trim().strip_prefix("default: "))
            .expect("the toolchain has a default");
        assert!(is_full(version), "`{version}` is a full version");
        let script = read("scripts/build-musl.sh");
        let image = script
            .lines()
            .find_map(|line| {
                line.trim()
                    .strip_prefix("rust:")?
                    .strip_suffix("-alpine \\")
            })
            .expect("the script names its image");
        assert!(is_full(image), "`{image}` is a full version");
        let mut read_workflows = 0;
        for entry in std::fs::read_dir(root.join(".github/workflows")).expect("the workflows") {
            let path = entry.expect("an entry").path();
            let text = std::fs::read_to_string(&path).expect("the workflow is text");
            read_workflows += 1;
            let named = text
                .lines()
                .filter_map(|line| line.trim().strip_prefix("toolchain:"));
            for toolchain in named {
                let fuzz = path.file_name().is_some_and(|name| name == "fuzz.yml");
                assert!(
                    fuzz && toolchain.trim() == "nightly",
                    "{} names the toolchain{toolchain}",
                    path.display()
                );
            }
        }
        assert!(read_workflows > 5, "the test read the workflows");
    }

    /// The self-update of extension 0.16.0 and older installs the release asset
    /// `oxabl-vscode-<version>.vsix` of the newest `oxabl_vscode-v*` tag. Those installs must
    /// find no update on GitHub, so no workflow names an asset of that form.
    #[test]
    fn no_workflow_names_the_vsix_that_old_extensions_install() {
        for name in ["release.yml", "ci.yml"] {
            let workflow = workflow(name);
            for bare in ["oxabl-vscode-$version.vsix", "oxabl-vscode-${version}.vsix"] {
                assert!(
                    !workflow.contains(bare),
                    "{name} names {bare}: extension 0.16.0 would install it"
                );
            }
        }
    }

    /// The released Linux binary is the profile-guided one, and only when its output is that of
    /// the regular build: the `binary` job builds both and compares them before it uploads, and
    /// nothing lets it go on after a difference.
    #[test]
    fn the_release_publishes_the_profile_guided_binary_only_after_the_comparison() {
        let workflow = workflow("release.yml");
        let code: Vec<&str> = job_block(&workflow, "binary")
            .into_iter()
            .map(str::trim)
            .filter(|line| !line.starts_with('#'))
            .collect();
        let at = |wanted: &str| {
            code.iter()
                .position(|line| line.strip_prefix("- ").unwrap_or(line) == wanted)
                .unwrap_or_else(|| panic!("the job lacks `{wanted}`"))
        };
        let regular = at("run: ./scripts/build-musl.sh regular");
        let guided = at("run: ./scripts/build-musl.sh dist");
        assert_eq!(
            code.get(guided + 2),
            Some(&"OXABL_PGO: 1"),
            "the binary in dist is the profile-guided one"
        );
        let compare = at(
            "run: cargo xtask compare-binaries regular/oxabl-x86_64-unknown-linux-musl \
             dist/oxabl-x86_64-unknown-linux-musl",
        );
        let upload = at("gh release upload \"$TAG\" \\");
        assert!(
            regular < compare && guided < compare && compare < upload,
            "both builds, the comparison, then the upload"
        );
        for line in &code {
            assert!(
                !line.starts_with("continue-on-error") && !line.contains("|| true"),
                "a step of the job goes on after a failure: {line}"
            );
        }
        let after = &code[compare..upload];
        assert!(
            !after.iter().any(|line| line.starts_with("if:")),
            "a condition after the comparison can run a step when it failed"
        );
        // The profile is a build input: with it the released bytes can be made again.
        assert!(
            code[upload..].contains(&"dist/oxabl-x86_64-unknown-linux-musl.profdata \\"),
            "the release lacks the profile that made the binary"
        );
    }

    /// The `tomlValidation` entry of the extension names `oxabl.schema.json` of a crate release:
    /// the `binary` job uploads it, and Release Please keeps the version in the URL.
    #[test]
    fn the_release_uploads_the_schema_that_the_extension_names() {
        let workflow = workflow("release.yml");
        let code: Vec<&str> = job_block(&workflow, "binary")
            .into_iter()
            .map(str::trim)
            .filter(|line| !line.starts_with('#'))
            .collect();
        assert!(
            code.contains(
                &"- run: dist/oxabl-x86_64-unknown-linux-musl schema >dist/oxabl.schema.json"
            ),
            "the job writes the schema from the binary it uploads"
        );
        assert!(
            code.contains(&"dist/oxabl.schema.json \\"),
            "the upload lacks the schema"
        );

        let config = std::fs::read_to_string(context().root.join("release-please-config.json"))
            .expect("the config exists");
        let oxabl = config
            .split("\"crates/oxabl\":")
            .nth(1)
            .and_then(|rest| rest.split("\"crates/oxabl_lexer\":").next())
            .expect("the config has the oxabl crate");
        for text in [
            "/clients/vscode/package.json",
            "$.contributes.tomlValidation[0].url",
        ] {
            assert!(oxabl.contains(text), "crates/oxabl lacks {text}");
        }
    }

    /// The `stores` job publishes the four VSIXs of the release to the Visual Studio Marketplace
    /// and to Open VSX after the `vsix` job uploaded them, through Trusted Publishing only: an
    /// OIDC token in the environment `stores` that both registrations name, and no store token.
    #[test]
    fn the_release_publishes_the_vsixs_to_both_stores_with_trusted_publishing() {
        let workflow = workflow("release.yml");
        let block = job_block(&workflow, "stores").join("\n");
        let code: Vec<&str> = block
            .lines()
            .map(str::trim)
            .filter(|line| !line.starts_with('#'))
            .collect();
        let has = |text: &str| code.iter().any(|line| line.contains(text));

        let needs = code
            .iter()
            .find(|line| line.starts_with("needs:"))
            .expect("the job has needs");
        assert!(needs.contains("vsix"), "the publish waits for the upload");
        assert!(
            has("needs.vsix.result == 'success'"),
            "the publish runs only after a successful upload"
        );
        assert!(has("environment: stores"), "the registrations name stores");
        assert!(
            has("id-token: write"),
            "trusted publishing needs an ID token"
        );
        assert!(has("contents: read"), "the job only reads the release");
        assert!(!has("contents: write"), "the publish job writes no release");

        let vsce = code
            .iter()
            .find(|line| line.contains("vsce publish"))
            .expect("the job publishes to the Marketplace");
        for option in ["--oidc", "--skip-duplicate", "--packagePath"] {
            assert!(vsce.contains(option), "vsce publish lacks {option}");
        }
        let ovsx = code
            .iter()
            .find(|line| line.contains("ovsx publish"))
            .expect("the job publishes to Open VSX");
        for option in ["--trusted-publishing", "--skip-duplicate"] {
            assert!(ovsx.contains(option), "ovsx publish lacks {option}");
        }
        for suffix in ["linux-x64", "alpine-x64", "win32-x64", "universal"] {
            assert!(has(suffix), "the job does not download the {suffix} VSIX");
        }
        // `sha256sum --check` reads the file that the .sha256 names, which can be another VSIX.
        assert!(
            has(r#"if [[ "$listed" != "$name" ]]; then"#),
            "the job checks that each .sha256 names its own VSIX"
        );
        assert!(
            has(r#"actual="$(sha256sum "dist/$name" | cut -d' ' -f1)""#)
                && has(r#"if [[ "$actual" != "$expected" ]]; then"#),
            "the job checks each VSIX against the digest of its own .sha256"
        );
        assert!(
            !has("sha256sum --check"),
            "sha256sum --check reads the file that the .sha256 names"
        );

        // The job can ask for an ID token: it runs no install script and no action by a
        // mutable tag.
        let install = code
            .iter()
            .find(|line| line.contains("pnpm install"))
            .expect("the job installs the tools of the lockfile");
        for option in ["--frozen-lockfile", "--ignore-scripts"] {
            assert!(install.contains(option), "pnpm install lacks {option}");
        }
        for line in code.iter().filter(|line| line.contains("uses:")) {
            let action = checks::used_action(line).expect("a uses line names an action");
            if action.starts_with("actions/") {
                continue;
            }
            let reference = action.rsplit_once('@').map_or("", |(_, at)| at);
            assert!(
                reference.len() == 40 && reference.chars().all(|c| c.is_ascii_hexdigit()),
                "the publish job uses {action}: pin it by its full commit"
            );
        }

        // A store token would win over trusted publishing, or replace it.
        for line in workflow.lines().map(str::trim) {
            for token in ["VSCE_PAT", "OVSX_PAT"] {
                assert!(
                    !line.starts_with(&format!("{token}:"))
                        && !line.contains(&format!("secrets.{token}")),
                    "release.yml sets {token}: {line}"
                );
            }
        }
        // Only the publish job can ask GitHub for an ID token.
        assert_eq!(
            workflow.matches("id-token: write").count(),
            1,
            "another job can ask for an ID token"
        );
    }

    /// Both stores take the namespace from `publisher` with its exact case, and both
    /// registrations name `oxabl-project`.
    #[test]
    fn the_extension_publisher_is_the_store_namespace() {
        let manifest = std::fs::read_to_string(context().root.join("clients/vscode/package.json"))
            .expect("the extension manifest exists");
        let publishers: Vec<&str> = manifest
            .lines()
            .filter(|line| line.trim_start().starts_with("\"publisher\":"))
            .collect();
        assert_eq!(
            publishers,
            ["  \"publisher\": \"oxabl-project\","],
            "the publisher must be oxabl-project, in this case"
        );
    }
}
