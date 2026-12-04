//! The jobs of `.github/workflows/ci.yml`, in the order of that file. A job is a list of steps
//! that stops at its first failure. The runner setup (checkout, toolchain, caches, node) stays
//! in the workflow; everything else is here.

use crate::Context;
use crate::changed::{Tests, Umbrella};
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
const NEXTEST: Need = Need::Tool {
    name: "cargo-nextest",
    hint: "Install it (`cargo install --locked cargo-nextest`) or put `cargo-nextest` on PATH.",
};

/// The names of the jobs, in the order of `ci.yml`.
pub const JOB_NAMES: [&str; 15] = [
    "check",
    "test",
    "remote-cache",
    "self-update",
    "install-script",
    "musl-binary",
    "windows-binary",
    "fmt",
    "clippy",
    "fuzz-targets",
    "wasm",
    "schema-drift",
    "grammar-drift",
    "vscode-client",
    "vscode-e2e",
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
            ],
        ),
        fuzz_targets(),
        wasm(),
        schema_drift(),
        grammar_drift(),
        vscode_client(),
        vscode_e2e(context),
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
    job("test", steps)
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
                    "install_ps1",
                    "--",
                    "--include-ignored",
                ]),
            )
            .needing(PWSH),
            debugger_tests_build(),
        ],
    )
}

// The debugger crates have code for Unix only; their tests must still build on Windows.
fn debugger_tests_build() -> Step {
    step(
        "build the tests of the debugger crates",
        Command::cargo(&[
            "test",
            "-p",
            "oxabl_dap",
            "-p",
            "oxabl_debug",
            "--locked",
            "--no-run",
        ]),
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
    let mut build =
        Command::new("./scripts/build-musl.sh", &[&dist]).with_env("OXABL_MUSL_CACHE", cache);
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
        ],
    )
}

/// The module that the `build oxabl_wasm` step writes, below the target directory.
const WASM_MODULE: &str = "wasm32-unknown-unknown/release/oxabl_wasm.wasm";
/// The budget of the module, in bytes, one number on its own line after the comment lines.
const WASM_SIZE_BUDGET: &str = "crates/oxabl_wasm/size-budget.txt";

/// The module is at most 1% over its budget and at most 5% under it. A size under the budget by
/// more than 5% is a failure too: the pull request that made the module smaller writes the new
/// number, so the budget never drifts away from the build.
fn wasm_size_in_budget(context: &Context) -> Outcome {
    let target = std::env::var_os("CARGO_TARGET_DIR")
        .map_or_else(|| context.root.join("target"), |dir| context.root.join(dir));
    let module = target.join(WASM_MODULE);
    let size = std::fs::metadata(&module)
        .map_err(|error| format!("cannot read the size of {}: {error}", module.display()))?
        .len();
    let path = context.root.join(WASM_SIZE_BUDGET);
    let text = std::fs::read_to_string(&path)
        .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
    judge_wasm_size(size, &text)
}

fn judge_wasm_size(size: u64, budget_file: &str) -> Outcome {
    let budget: u64 = budget_file
        .lines()
        .map(str::trim)
        .find(|line| !line.is_empty() && !line.starts_with('#'))
        .ok_or_else(|| format!("{WASM_SIZE_BUDGET} holds no number"))?
        .parse()
        .map_err(|error| format!("{WASM_SIZE_BUDGET} does not start with a number: {error}"))?;
    if budget == 0 {
        return Err(format!("{WASM_SIZE_BUDGET} holds a budget of 0 bytes"));
    }
    let most = budget + budget / 100;
    let least = budget - budget / 20;
    if size > most {
        Err(format!(
            "oxabl_wasm.wasm is {size} bytes, over its budget of {budget} bytes by more than 1% \
             (at most {most} bytes). Make the module smaller, or raise {WASM_SIZE_BUDGET} on \
             purpose.\n"
        ))
    } else if size < least {
        Err(format!(
            "oxabl_wasm.wasm is {size} bytes, under its budget of {budget} bytes by more than \
             5% (at least {least} bytes). Write {size} in {WASM_SIZE_BUDGET}.\n"
        ))
    } else {
        Ok(format!(
            "oxabl_wasm.wasm is {size} bytes; its budget is {budget} bytes\n"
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
        ],
    )
    .restoring(&[grammar, docs, snippets, handles, catalog, join])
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
}
