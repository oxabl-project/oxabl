//! `cargo xtask ci --changed`: the jobs and the tests that the changed paths of a branch select.
//!
//! The selection is a pure function of the changed paths, the workspace manifests and the file
//! names of `crates/oxabl/tests/`. A path that no rule names selects every job: an unknown
//! path is never a pass. The rules are in `docs` terms in `docs/agents/ci-and-release.md`, "Run CI locally".
//!
//! - A path of a crate selects the crate and its direct reverse dependencies, without the
//!   umbrella crate `oxabl`.
//! - The umbrella crate holds most of the test time, so its test files belong to areas
//!   (`AREAS`). A crate selects an area when the area's anchor crates depend on it.
//! - `Cargo.lock`, the root `Cargo.toml`, `.github/`, `xtask/` and the toolchain files select
//!   every job. Documents select the format check only.
//! - The advisory check `audit` runs only for a change of a lock file, a manifest or
//!   `.cargo/audit.toml`: a full selection for any other path leaves it out, so a new advisory
//!   does not stop work that changes no dependency.

use crate::jobs::JOB_NAMES;
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;
use std::process::Command;

/// The RustSec check of the lock files (`ADVISORY_INPUTS`).
pub const ADVISORY_JOB: &str = "audit";
/// The files that decide the dependencies of a build, and the advisory ignores. A path that
/// ends in `/Cargo.toml` counts too.
const ADVISORY_INPUTS: [&str; 4] = [
    "Cargo.lock",
    "Cargo.toml",
    "fuzz/Cargo.lock",
    ".cargo/audit.toml",
];

fn is_advisory_input(path: &str) -> bool {
    ADVISORY_INPUTS.contains(&path) || path.ends_with("/Cargo.toml")
}

/// The jobs of the lint tier: what `--lint-only` keeps.
pub const LINT_JOBS: [&str; 3] = ["check", "fmt", "clippy"];
/// Crate files that the VS Code client tests read: a change of one selects `vscode-client`.
const CLIENT_READS_RUST: [&str; 2] = ["crates/oxabl/Cargo.toml", "crates/oxabl_dap/src/args.rs"];
/// The ABL file extensions that the grammar corpus and fuzz tests tokenize.
const CLIENT_ABL_EXTENSIONS: [&str; 6] = ["p", "w", "cls", "i", "v", "abl"];

/// The jobs that a local run leaves to CI.
pub const HEAVY_JOBS: [&str; 6] = [
    "musl-binary",
    "windows-binary",
    "windows-lsp",
    "windows-build",
    "vscode-e2e",
    "vscode-e2e-windows",
];

const UMBRELLA: &str = "oxabl";
const TESTS_DIRECTORY: &str = "crates/oxabl/tests";
const CRATES_DIRECTORY: &str = "crates/";
const FUZZ_CRATE: &str = "oxabl-fuzz";
const PATHS_MAX: usize = 100_000;

/// Crates whose reverse dependency, or the crate itself, a job builds on its own.
const NODE_JOBS: [(&str, &str); 3] = [
    ("oxabl_wasm", "wasm"),
    ("oxabl_build_remote", "remote-cache"),
    (FUZZ_CRATE, "fuzz-targets"),
];

/// Crates with code that differs by platform, or that the Windows binary needs a `cfg` for:
/// a change builds the Windows binary. The umbrella crate selects it through the release area.
const WINDOWS_CRATES: [&str; 13] = [
    "oxabl_sys",
    "oxabl_dotnet",
    "oxabl_common",
    "oxabl_build",
    "oxabl_build_remote",
    "oxabl_daemon",
    "oxabl_dap",
    "oxabl_debug",
    "oxabl_daemon_protocol",
    "oxabl_lsp",
    "oxabl_pipeline",
    "oxabl_preprocessor",
    "oxabl_workspace",
];

/// Tests of other areas that the Windows job also runs: a file has one area, so
/// the selection names them here.
const WINDOWS_TESTS: [&str; 2] = ["check_cli", "check_parity_cli"];

/// Crates whose code the `windows-lsp` job tests: the daemon and the language server with the
/// system layer and the paths under them. A change builds the job and runs its tests.
const WINDOWS_LSP_CRATES: [&str; 6] = [
    "oxabl_sys",
    "oxabl_common",
    "oxabl_daemon",
    "oxabl_daemon_protocol",
    "oxabl_lsp",
    "oxabl_pipeline",
];

/// Crates whose code the `windows-build` job tests: the build tool, the debug adapter and the
/// fake AVM that stands in for the runtime.
const WINDOWS_BUILD_CRATES: [&str; 7] = [
    "oxabl_sys",
    "oxabl_common",
    "oxabl_build",
    "oxabl_dap",
    "oxabl_debug",
    "oxabl_fake_avm",
    "oxabl_schema",
];

/// Modules of `cli_tests` besides the debug adapter ones (`debug_*`) that the `windows-build`
/// job runs: the `.df` commands, which read a CRLF file, run `git` for `--against` and write
/// delta text (the crate `oxabl_schema` is in [`WINDOWS_BUILD_CRATES`] for them), and the
/// one-database goldens, which hold paths.
const WINDOWS_CLI_MODULES: [&str; 6] = [
    "format_df_cli",
    "one_database_parity",
    "schema_check_cli",
    "schema_diff_cli",
    "schema_layout_cli",
    "schema_rename_cli",
];

/// The consolidated test target of the command line tests.
pub const CLI_TARGET: &str = "cli_tests";

/// Crates that derive the schema of `oxabl.toml`, and the crates that feed its rule list.
/// `oxabl_apimodel` derives the schema of its own model, which its tests compare; it is here
/// because every crate that derives a schema is.
const SCHEMA_CRATES: [&str; 6] = [
    UMBRELLA,
    "oxabl_apimodel",
    "oxabl_workspace",
    "oxabl_style",
    "oxabl_lint",
    "oxabl_common",
];

const GRAMMAR_CRATE: &str = "oxabl_codegen";
const GENERATED_FILES: [&str; 4] = [
    "crates/oxabl_pipeline/src/keyword_docs.rs",
    "crates/oxabl_pipeline/src/completion/snippets.rs",
    "crates/oxabl_pipeline/src/handle_table.rs",
    "crates/oxabl_semantic/src/builtin_catalog.bin",
];

/// Source files that the generated `.df` grammar reads: a change of one selects `grammar-drift`.
const GRAMMAR_SOURCES: [&str; 1] = ["crates/oxabl_schema/src/grammar.rs"];

/// A group of umbrella test files that one set of crates can change.
pub struct Area {
    pub name: &'static str,
    /// File stems and directory names. `*` stands at the start or at the end, or not at all.
    /// A pattern that starts with `!` takes a name out of the area.
    pub patterns: &'static [&'static str],
    /// Jobs that run the area's feature-gated tests, and the jobs the area needs.
    pub jobs: &'static [&'static str],
}

pub const AREAS: [Area; 4] = [
    Area {
        name: "build",
        patterns: &["build_*"],
        jobs: &["remote-cache"],
    },
    Area {
        name: "lsp",
        patterns: &[
            "*_lsp",
            "daemon_*",
            "connection_queue_daemon",
            "lsp_*",
            "lsp",
            "mcp_*",
        ],
        jobs: &[],
    },
    Area {
        name: "cli",
        patterns: &[
            "cli_tests",
            "*_cli",
            "!build_*",
            "check_*",
            "debug_openedge",
            "skill_*",
            "class_members_ws",
            "analyze_collector",
            "create_triggers",
            "deep_nesting",
            "exit_codes",
            "format_stability",
            "large_inputs",
            "preprocessor_limits",
            "public_api",
            "schema_cache",
            "substitution_includes",
            "undefined_macro_expansion",
            "unjudged_symbols_reporting",
            "include_path_config",
            "vscode_snippets",
            "vscode_lm_tools",
            "release_vsix_script",
        ],
        jobs: &[],
    },
    Area {
        name: "release",
        patterns: &[
            "self_update*",
            "install_script",
            "install_ps1",
            "windows_paths",
        ],
        jobs: &["self-update", "install-script", "windows-binary"],
    },
];

/// Entries of the umbrella's test directory that every area uses.
pub const SHARED: [&str; 3] = ["common", "fixtures", "scripts"];

/// Scripts and agent folders that no job reads.
const INERT_PREFIXES: [&str; 11] = [
    "scripts/bench/",
    "scripts/soak/",
    "scripts/gen-",
    "scripts/corpus-ab-gate",
    "scripts/lint-ab-diff",
    "scripts/extract-statements",
    "scripts/seeding-inventory",
    "scripts/publish-workspace",
    "scripts/dump-metaschema",
    ".claude/",
    ".grok/",
];
const INERT_FILES: [&str; 5] = [
    "LICENSE",
    ".gitignore",
    ".gitattributes",
    "release-please-config.json",
    ".release-please-manifest.json",
];
const EVERY_JOB_FILES: [&str; 9] = [
    "Cargo.lock",
    "Cargo.toml",
    "mise.toml",
    "rust-toolchain",
    "rust-toolchain.toml",
    "rustfmt.toml",
    ".rustfmt.toml",
    "clippy.toml",
    ".clippy.toml",
];
const EVERY_JOB_DIRECTORIES: [&str; 4] = [".github/", "xtask/", ".cargo/", ".config/"];

/// A crate of the workspace, or the fuzz crate that sits outside it.
#[derive(Debug, Clone)]
pub struct Crate {
    pub name: String,
    pub directory: String,
    /// Workspace crates in `[dependencies]` and `[build-dependencies]`.
    pub dependencies: BTreeSet<String>,
    /// Workspace crates in `[dev-dependencies]`.
    pub dev_dependencies: BTreeSet<String>,
}

#[derive(Debug, Clone)]
pub struct Workspace {
    pub crates: Vec<Crate>,
}

struct Manifest {
    name: String,
    dependencies: BTreeSet<String>,
    dev_dependencies: BTreeSet<String>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Section {
    Package,
    Dependencies,
    DevDependencies,
    Other,
}

enum Header {
    Table(Section),
    /// `[dependencies.name]`: one dependency with its own table.
    Dependency(Section, String),
}

fn header_of(line: &str) -> Header {
    let inner = line.trim().trim_matches(|c| c == '[' || c == ']').trim();
    if inner == "package" {
        return Header::Table(Section::Package);
    }
    for (prefix, section) in [
        ("dependencies.", Section::Dependencies),
        ("build-dependencies.", Section::Dependencies),
        ("dev-dependencies.", Section::DevDependencies),
    ] {
        if let Some(name) = inner.strip_prefix(prefix) {
            return Header::Dependency(section, name.to_owned());
        }
    }
    if inner.ends_with("dev-dependencies") {
        Header::Table(Section::DevDependencies)
    } else if inner.ends_with("dependencies") && !inner.starts_with("workspace.") {
        Header::Table(Section::Dependencies)
    } else {
        Header::Table(Section::Other)
    }
}

fn quoted_value(line: &str) -> Option<&str> {
    let (_, value) = line.split_once('=')?;
    value.trim().strip_prefix('"')?.split('"').next()
}

/// Read the package name and the dependency names of one manifest. A renamed dependency
/// (`package = "..."`) is not followed: no workspace manifest renames one.
fn parse_manifest(text: &str) -> Result<Manifest, String> {
    let mut manifest = Manifest {
        name: String::new(),
        dependencies: BTreeSet::new(),
        dev_dependencies: BTreeSet::new(),
    };
    let mut section = Section::Other;
    for line in text.lines() {
        if line.starts_with('[') {
            section = match header_of(line) {
                Header::Table(next) => next,
                Header::Dependency(kind, name) => {
                    if kind == Section::DevDependencies {
                        manifest.dev_dependencies.insert(name);
                    } else {
                        manifest.dependencies.insert(name);
                    }
                    Section::Other
                }
            };
            continue;
        }
        if line.starts_with(|c: char| c.is_whitespace() || c == '#' || c == ']' || c == '"') {
            continue;
        }
        let Some((key, _)) = line.split_once('=') else {
            continue;
        };
        let key = key.trim();
        match section {
            Section::Package if key == "name" => {
                manifest.name = quoted_value(line).unwrap_or_default().to_owned();
            }
            Section::Dependencies => {
                manifest.dependencies.insert(key.to_owned());
            }
            Section::DevDependencies => {
                manifest.dev_dependencies.insert(key.to_owned());
            }
            _ => {}
        }
    }
    if manifest.name.is_empty() {
        return Err("a manifest has no package name".into());
    }
    Ok(manifest)
}

/// The quoted strings of the `members = [...]` list of a workspace manifest.
fn members_of(text: &str) -> Vec<String> {
    let mut members = Vec::new();
    let mut inside = false;
    for line in text.lines() {
        if line.trim_start().starts_with("members") && line.contains('[') {
            inside = true;
        }
        if inside {
            members.extend(line.split('"').skip(1).step_by(2).map(str::to_owned));
            if line.contains(']') {
                break;
            }
        }
    }
    members
}

impl Workspace {
    /// Build the graph from the root manifest, the manifest of each member and the fuzz manifest.
    pub fn from_manifests(
        root_manifest: &str,
        read: &dyn Fn(&str) -> Result<String, String>,
    ) -> Result<Workspace, String> {
        let mut parsed: Vec<(String, Manifest)> = Vec::new();
        let mut directories = members_of(root_manifest);
        if directories.is_empty() {
            return Err("the root manifest lists no workspace member".into());
        }
        directories.push("fuzz".into());
        for directory in directories {
            let manifest = parse_manifest(&read(&format!("{directory}/Cargo.toml"))?)
                .map_err(|error| format!("{directory}: {error}"))?;
            parsed.push((directory, manifest));
        }
        let names: BTreeSet<String> = parsed.iter().map(|(_, m)| m.name.clone()).collect();
        let crates = parsed
            .into_iter()
            .map(|(directory, manifest)| Crate {
                name: if directory == "fuzz" {
                    FUZZ_CRATE.to_owned()
                } else {
                    manifest.name
                },
                directory,
                dependencies: manifest
                    .dependencies
                    .intersection(&names)
                    .cloned()
                    .collect(),
                dev_dependencies: manifest
                    .dev_dependencies
                    .intersection(&names)
                    .cloned()
                    .collect(),
            })
            .collect();
        Ok(Workspace { crates })
    }

    pub fn load(root: &Path) -> Result<Workspace, String> {
        let read = |relative: &str| {
            std::fs::read_to_string(root.join(relative))
                .map_err(|error| format!("cannot read {relative}: {error}"))
        };
        Workspace::from_manifests(&read("Cargo.toml")?, &read)
    }

    fn by_name(&self, name: &str) -> Option<&Crate> {
        self.crates.iter().find(|c| c.name == name)
    }

    fn by_directory(&self, directory: &str) -> Option<&Crate> {
        self.crates.iter().find(|c| c.directory == directory)
    }

    /// The crates that name `name` as a dependency, dev-dependencies included.
    pub fn reverse_dependencies(&self, name: &str) -> BTreeSet<String> {
        self.crates
            .iter()
            .filter(|c| c.dependencies.contains(name) || c.dev_dependencies.contains(name))
            .map(|c| c.name.clone())
            .collect()
    }

    /// The anchors and everything they depend on, through `[dependencies]` only.
    fn closure(&self, anchors: &BTreeSet<String>) -> BTreeSet<String> {
        let mut seen = anchors.clone();
        let mut pending: Vec<String> = anchors.iter().cloned().collect();
        while let Some(name) = pending.pop() {
            let Some(krate) = self.by_name(&name) else {
                continue;
            };
            for dependency in &krate.dependencies {
                if seen.insert(dependency.clone()) {
                    pending.push(dependency.clone());
                }
            }
        }
        assert!(
            seen.len() <= self.crates.len(),
            "a closure stays in the workspace"
        );
        seen
    }

    /// The crates whose change can change a test of the area.
    fn area_crates(&self, area: &Area) -> BTreeSet<String> {
        let anchors: BTreeSet<String> = match area.name {
            "build" => ["oxabl_build", "oxabl_fake_avm"].map(str::to_owned).into(),
            "lsp" => ["oxabl_lsp", "oxabl_daemon"].map(str::to_owned).into(),
            // The command line: the umbrella's own dependencies that no other area owns.
            "cli" => {
                let own = self.by_name(UMBRELLA).map(|c| c.dependencies.clone());
                let others = [
                    "oxabl_lsp",
                    "oxabl_daemon",
                    "oxabl_build",
                    "oxabl_build_remote",
                ];
                // The fake AVM is a dev-dependency of the umbrella, and `debug_adapter_cli` runs
                // on it: a change of the fake must select it.
                own.unwrap_or_default()
                    .into_iter()
                    .filter(|name| !others.contains(&name.as_str()))
                    .chain(std::iter::once("oxabl_fake_avm".to_owned()))
                    .collect()
            }
            _ => BTreeSet::new(),
        };
        self.closure(&anchors)
    }
}

/// Does `name` match `pattern`? One `*` at the start or at the end, or none.
pub fn matches(pattern: &str, name: &str) -> bool {
    assert!(
        pattern.matches('*').count() <= 1,
        "one star at most: {pattern}"
    );
    if let Some(suffix) = pattern.strip_prefix('*') {
        name.ends_with(suffix)
    } else if let Some(prefix) = pattern.strip_suffix('*') {
        name.starts_with(prefix)
    } else {
        assert!(!pattern.contains('*'), "a star stands at an end: {pattern}");
        name == pattern
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Home {
    Area(usize),
    Shared,
}

fn in_area(area: &Area, entry: &str) -> bool {
    let excluded = area
        .patterns
        .iter()
        .filter_map(|p| p.strip_prefix('!'))
        .any(|p| matches(p, entry));
    !excluded
        && area
            .patterns
            .iter()
            .filter(|p| !p.starts_with('!'))
            .any(|p| matches(p, entry))
}

/// The homes of an entry of the umbrella's test directory. A good entry has exactly one.
pub fn homes_of(entry: &str) -> Vec<Home> {
    let mut homes: Vec<Home> = AREAS
        .iter()
        .enumerate()
        .filter(|(_, area)| in_area(area, entry))
        .map(|(index, _)| Home::Area(index))
        .collect();
    if SHARED.contains(&entry) {
        homes.push(Home::Shared);
    }
    homes
}

/// The files and directories of `crates/oxabl/tests/`, and the tests that need a feature.
#[derive(Debug, Clone, Default)]
pub struct UmbrellaTests {
    /// Names of Cargo integration test targets: top-level `*.rs` stems and directories
    /// containing `main.rs` (such as `build_tests`, `lsp_tests`, `cli_tests`).
    pub files: BTreeSet<String>,
    /// Names of helper and fixture directories (those without `main.rs`).
    pub directories: BTreeSet<String>,
    /// Consolidated submodule stem to its integration test target name.
    pub modules: BTreeMap<String, String>,
    /// Entries that are neither a Rust file nor a directory.
    pub strays: BTreeSet<String>,
    /// Tests that `required-features` keeps out of a plain `cargo test`.
    pub gated: BTreeSet<String>,
}

fn gated_tests(manifest: &str) -> BTreeSet<String> {
    let mut gated = BTreeSet::new();
    let mut name = String::new();
    let mut in_test = false;
    let mut needs_feature = false;
    let flush = |name: &mut String, needs: &mut bool, gated: &mut BTreeSet<String>| {
        if *needs && !name.is_empty() {
            gated.insert(std::mem::take(name));
        }
        name.clear();
        *needs = false;
    };
    for line in manifest.lines() {
        if line.starts_with('[') {
            flush(&mut name, &mut needs_feature, &mut gated);
            in_test = line.trim() == "[[test]]";
        } else if in_test && line.starts_with("name") {
            name = quoted_value(line).unwrap_or_default().to_owned();
        } else if in_test && line.starts_with("required-features") {
            needs_feature = true;
        }
    }
    flush(&mut name, &mut needs_feature, &mut gated);
    gated
}

fn load_target_modules(
    target_directory: &Path,
    target_name: &str,
    modules: &mut BTreeMap<String, String>,
) -> Result<(), String> {
    assert!(!target_name.is_empty(), "a target has a name");
    let listing = std::fs::read_dir(target_directory)
        .map_err(|error| format!("cannot read {}: {error}", target_directory.display()))?;
    for entry in listing {
        let entry = entry.map_err(|error| format!("cannot list {target_name}: {error}"))?;
        let name = entry.file_name().to_string_lossy().into_owned();
        if name == "main.rs" {
            continue;
        }
        if let Some(stem) = name.strip_suffix(".rs") {
            let previous = modules.insert(stem.to_owned(), target_name.to_owned());
            assert!(
                previous.is_none(),
                "duplicate consolidated test module `{stem}`"
            );
        }
    }
    Ok(())
}

impl UmbrellaTests {
    /// A module of `cli_tests` that the `windows-build` job runs: the debug adapter on the fake
    /// AVM (`debug_*`) and the `.df` commands ([`WINDOWS_CLI_MODULES`]). The job and the
    /// selection both use this rule, so they cannot drift.
    pub fn is_windows_cli_module(&self, name: &str) -> bool {
        (name.starts_with("debug_") || WINDOWS_CLI_MODULES.contains(&name))
            && self.modules.get(name).map(String::as_str) == Some(CLI_TARGET)
    }

    pub fn load(root: &Path) -> Result<UmbrellaTests, String> {
        let directory = root.join(TESTS_DIRECTORY);
        let listing = std::fs::read_dir(&directory)
            .map_err(|error| format!("cannot read {}: {error}", directory.display()))?;
        let mut tests = UmbrellaTests::default();
        for entry in listing {
            let entry = entry.map_err(|error| format!("cannot list the tests: {error}"))?;
            let name = entry.file_name().to_string_lossy().into_owned();
            let kind = entry
                .file_type()
                .map_err(|error| format!("cannot stat {name}: {error}"))?;
            if kind.is_dir() {
                let path = entry.path();
                if path.join("main.rs").is_file() {
                    load_target_modules(&path, &name, &mut tests.modules)?;
                    tests.files.insert(name);
                } else {
                    tests.directories.insert(name);
                }
            } else if let Some(stem) = name.strip_suffix(".rs") {
                tests.files.insert(stem.to_owned());
            } else {
                tests.strays.insert(name);
            }
        }
        let manifest = std::fs::read_to_string(root.join("crates/oxabl/Cargo.toml"))
            .map_err(|error| format!("cannot read the umbrella manifest: {error}"))?;
        tests.gated = gated_tests(&manifest);
        Ok(tests)
    }

    /// The test targets of an area that a plain `cargo test` builds.
    fn in_area(&self, area: usize) -> BTreeSet<String> {
        self.files
            .iter()
            .filter(|stem| homes_of(stem) == [Home::Area(area)] && !self.gated.contains(*stem))
            .cloned()
            .collect()
    }
}

/// What `cargo test` runs for a selection.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Tests {
    Nothing,
    /// `cargo test --workspace`.
    Full,
    Scoped {
        /// Crates for `cargo test -p`, without the umbrella.
        packages: BTreeSet<String>,
        umbrella: Umbrella,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Umbrella {
    None,
    /// These test targets of the umbrella crate.
    Targets(BTreeSet<String>),
    /// The umbrella's source changed: all of its tests.
    All,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Selection {
    pub jobs: BTreeSet<&'static str>,
    pub tests: Tests,
}

impl Selection {
    /// Keep only the lint jobs: the release pull request takes the fast tier.
    pub fn lint_only(mut self) -> Selection {
        self.jobs.retain(|job| LINT_JOBS.contains(job));
        self.tests = Tests::Nothing;
        self
    }
}

#[derive(Default)]
struct Accumulator {
    any: bool,
    every_job: bool,
    /// A lock file, a manifest or the advisory ignores changed.
    advisories: bool,
    rust: bool,
    jobs: BTreeSet<&'static str>,
    crates: BTreeSet<String>,
    /// Areas that a crate selects: every test of the area runs.
    crate_areas: BTreeSet<usize>,
    umbrella_all: bool,
    umbrella_targets: BTreeSet<String>,
}

/// An ABL file below a `tests` directory of a crate: the grammar tests of the
/// VS Code client tokenize it. `inside` is the path within the crate.
fn is_grammar_corpus_file(inside: &str) -> bool {
    let mut parts: Vec<&str> = inside.split('/').collect();
    let Some(file) = parts.pop() else {
        return false;
    };
    let extension = file.rsplit_once('.').map_or("", |(_, e)| e);
    parts.contains(&"tests")
        && CLIENT_ABL_EXTENSIONS
            .iter()
            .any(|e| e.eq_ignore_ascii_case(extension))
}

/// A `.df` file of a crate: the `.df` grammar tests tokenize every one, in any
/// directory of the crate. `inside` is the path within the crate.
fn is_df_file(inside: &str) -> bool {
    let file = inside.rsplit('/').next().unwrap_or(inside);
    file.rsplit_once('.')
        .is_some_and(|(stem, extension)| !stem.is_empty() && extension.eq_ignore_ascii_case("df"))
}

fn static_job(name: &str) -> &'static str {
    match JOB_NAMES.iter().find(|job| **job == name) {
        Some(job) => job,
        None => panic!("`{name}` is not a job"),
    }
}

impl Accumulator {
    fn job(&mut self, name: &str) {
        self.jobs.insert(static_job(name));
    }

    fn area_jobs(&mut self, index: usize) {
        for job in AREAS[index].jobs {
            self.job(job);
        }
    }

    fn every_area(&mut self) {
        for index in 0..AREAS.len() {
            self.area_jobs(index);
            self.crate_areas.insert(index);
        }
    }

    fn krate(&mut self, workspace: &Workspace, name: &str) {
        self.rust = true;
        self.crates.insert(name.to_owned());
        for dependent in workspace.reverse_dependencies(name) {
            self.crates.insert(dependent);
        }
        for (index, area) in AREAS.iter().enumerate() {
            if name == UMBRELLA || workspace.area_crates(area).contains(name) {
                self.area_jobs(index);
                self.crate_areas.insert(index);
            }
        }
        if SCHEMA_CRATES.contains(&name) {
            self.job("schema-drift");
        }
        if WINDOWS_CRATES.contains(&name) {
            self.job("windows-binary");
        }
        if name == UMBRELLA || WINDOWS_LSP_CRATES.contains(&name) {
            self.job("windows-lsp");
        }
        if name == UMBRELLA || WINDOWS_BUILD_CRATES.contains(&name) {
            self.job("windows-build");
        }
        if name == GRAMMAR_CRATE {
            self.job("grammar-drift");
        }
    }

    /// A test of the umbrella crate, or a file it reads, changed.
    fn umbrella_test(&mut self, tests: &UmbrellaTests, entry: &str) {
        self.rust = true;
        if WINDOWS_TESTS.contains(&entry) {
            self.job("windows-binary");
        }
        if tests.is_windows_cli_module(entry) {
            self.job("windows-build");
        }
        let target = tests.modules.get(entry).map_or(entry, String::as_str);
        let homes = homes_of(target);
        if homes.is_empty() {
            self.every_job = true;
            return;
        }
        for home in homes {
            match home {
                Home::Shared => {
                    self.every_area();
                    self.job("windows-lsp");
                    self.job("windows-build");
                }
                Home::Area(index) => {
                    self.area_jobs(index);
                    match AREAS[index].name {
                        "lsp" => self.job("windows-lsp"),
                        "build" => self.job("windows-build"),
                        _ => {}
                    }
                    if tests.files.contains(target) || !tests.directories.contains(target) {
                        self.umbrella_targets.insert(target.to_owned());
                    } else {
                        let all = tests.in_area(index);
                        self.umbrella_targets.extend(all);
                    }
                }
            }
        }
    }

    /// A path of the umbrella crate: its tests by file, anything else as a whole.
    fn umbrella_path(&mut self, workspace: &Workspace, tests: &UmbrellaTests, rest: &str) {
        if let Some(entry) = rest.strip_prefix("tests/") {
            let mut parts = entry.split('/');
            let first = parts.next().unwrap_or(entry);
            let stem = first.strip_suffix(".rs").unwrap_or(first);
            // A module of a consolidated target goes by its own name, so that a job that names
            // modules (`UmbrellaTests::is_windows_cli_module`) sees it. `umbrella_test` finds its target.
            let file = parts.next();
            let module = file
                .and_then(|file| file.strip_suffix(".rs"))
                .filter(|module| tests.modules.get(*module).map(String::as_str) == Some(stem));
            self.umbrella_test(tests, module.unwrap_or(stem));
            // The `mod` lines of `cli_tests/main.rs` say which of those modules build on Windows.
            if stem == CLI_TARGET && file == Some("main.rs") {
                self.job("windows-build");
            }
        } else {
            self.krate(workspace, UMBRELLA);
            self.umbrella_all = true;
        }
    }

    fn crate_path(&mut self, workspace: &Workspace, tests: &UmbrellaTests, path: &str) {
        let Some(rest) = path.strip_prefix(CRATES_DIRECTORY) else {
            self.every_job = true;
            return;
        };
        let (directory, inside) = rest.split_once('/').unwrap_or((rest, ""));
        let Some(krate) = workspace.by_directory(&format!("{CRATES_DIRECTORY}{directory}")) else {
            self.every_job = true;
            return;
        };
        if inside == "CHANGELOG.md" {
            return;
        }
        if krate.name == UMBRELLA {
            self.umbrella_path(workspace, tests, inside);
        } else {
            self.krate(workspace, &krate.name);
        }
        if GENERATED_FILES.contains(&path) || GRAMMAR_SOURCES.contains(&path) {
            self.job("grammar-drift");
        }
        if CLIENT_READS_RUST.contains(&path) || is_grammar_corpus_file(inside) || is_df_file(inside)
        {
            self.job("vscode-client");
        }
        if inside.starts_with("benches/") {
            self.job("benches");
        }
    }

    fn vscode_path(&mut self, tests: &UmbrellaTests, rest: &str) {
        self.job("vscode-client");
        self.job("vscode-e2e");
        self.job("vscode-e2e-windows");
        if rest.starts_with("syntaxes/") || rest.starts_with("snippets/") {
            self.job("grammar-drift");
        }
        if rest.starts_with("schemas/") {
            self.job("schema-drift");
        }
        if rest.starts_with("snippets/") || rest == "test/keyword-case.json" {
            self.umbrella_test(tests, "vscode_snippets");
        }
        if rest == "scripts/package-vsix.sh" || rest == "scripts/release-vsix.sh" {
            self.umbrella_test(tests, "release_vsix_script");
        }
        if rest == "package.json" {
            self.umbrella_test(tests, "release_vsix_script");
            self.umbrella_test(tests, "semantic_tokens_lsp");
            self.umbrella_test(tests, "vscode_lm_tools");
        }
    }

    fn script_path(&mut self, tests: &UmbrellaTests, path: &str) {
        let name = path.strip_prefix("scripts/").unwrap_or(path);
        if INERT_PREFIXES.iter().any(|p| path.starts_with(p)) {
            return;
        }
        match name {
            "install.sh" => self.job("install-script"),
            "install.ps1" => {
                self.job("install-script");
                self.job("windows-binary");
            }
            "build-windows.ps1" | "check-windows.ps1" => self.job("windows-binary"),
            "remote-cache-binaries.sh" => self.job("remote-cache"),
            "plan-parity.sh" => self.umbrella_test(tests, "build_plan_parity"),
            "build-wasm.sh" => self.job("wasm"),
            _ if name.starts_with("parity/") => self.umbrella_test(tests, "build_plan_parity"),
            _ if name.contains("musl") => self.job("musl-binary"),
            _ => self.every_job = true,
        }
    }

    fn apply(&mut self, workspace: &Workspace, tests: &UmbrellaTests, path: &str) {
        self.any = true;
        if is_advisory_input(path) {
            self.advisories = true;
        }
        if EVERY_JOB_FILES.contains(&path)
            || EVERY_JOB_DIRECTORIES.iter().any(|d| path.starts_with(d))
        {
            self.every_job = true;
        } else if path.starts_with(CRATES_DIRECTORY) {
            self.crate_path(workspace, tests, path);
        } else if let Some(rest) = path.strip_prefix("clients/vscode/") {
            self.vscode_path(tests, rest);
        } else if path.starts_with("scripts/") {
            self.script_path(tests, path);
        } else if path.starts_with("fuzz/") {
            self.rust = true;
            self.job("fuzz-targets");
        } else if path.starts_with("resources/") {
            self.resource_path(workspace);
        } else if path.starts_with("docs/") || (path.ends_with(".md") && !path.contains('/')) {
            self.document_path(workspace, tests, path);
        } else if INERT_FILES.contains(&path) || INERT_PREFIXES.iter().any(|p| path.starts_with(p))
        {
            // The format check still runs for the change.
        } else {
            self.every_job = true;
        }
    }

    /// Files of `resources/` feed the code generator and the lexer, parser and grammar tests.
    fn resource_path(&mut self, workspace: &Workspace) {
        for name in [GRAMMAR_CRATE, "oxabl_lexer", "oxabl_parser", "oxabl_bench"] {
            self.krate(workspace, name);
        }
        self.job("grammar-drift");
        self.job("vscode-client");
    }

    /// A document selects the format check only, unless a test reads it.
    fn document_path(&mut self, workspace: &Workspace, tests: &UmbrellaTests, path: &str) {
        match path {
            "docs/build-wrapper.md" => self.umbrella_test(tests, "build_wrapper"),
            "docs/overview.md" => self.krate(workspace, "oxabl_lint"),
            _ => {}
        }
    }

    fn finish(mut self, workspace: &Workspace, tests: &UmbrellaTests) -> Selection {
        if self.every_job {
            let advisories = self.advisories;
            return Selection {
                jobs: JOB_NAMES
                    .iter()
                    .copied()
                    .filter(|job| advisories || *job != ADVISORY_JOB)
                    .collect(),
                tests: Tests::Full,
            };
        }
        if self.advisories {
            self.job(ADVISORY_JOB);
        }
        if self.any {
            self.job("fmt");
        }
        if self.rust {
            self.job("check");
            self.job("clippy");
        }
        let packages: BTreeSet<String> = self
            .crates
            .iter()
            .filter(|name| {
                name.as_str() != UMBRELLA
                    && workspace
                        .by_name(name)
                        .is_some_and(|c| c.directory.starts_with(CRATES_DIRECTORY))
            })
            .cloned()
            .collect();
        let umbrella = if self.umbrella_all {
            Umbrella::All
        } else {
            let mut targets = self.umbrella_targets.clone();
            for area in &self.crate_areas {
                targets.extend(tests.in_area(*area));
            }
            targets.retain(|t| tests.files.contains(t) && !tests.gated.contains(t));
            if targets.is_empty() {
                Umbrella::None
            } else {
                Umbrella::Targets(targets)
            }
        };
        let nothing = packages.is_empty() && umbrella == Umbrella::None;
        if !nothing {
            self.job("test");
        }
        for (node, job) in NODE_JOBS {
            if self.crates.contains(node) {
                self.job(job);
            }
        }
        let tests = if nothing {
            Tests::Nothing
        } else {
            Tests::Scoped { packages, umbrella }
        };
        Selection {
            jobs: self.jobs,
            tests,
        }
    }
}

/// The jobs and the tests that these changed paths select.
pub fn select(workspace: &Workspace, tests: &UmbrellaTests, paths: &[String]) -> Selection {
    assert!(paths.len() <= PATHS_MAX, "too many changed paths");
    let mut accumulator = Accumulator::default();
    for path in paths {
        accumulator.apply(workspace, tests, path);
    }
    accumulator.finish(workspace, tests)
}

/// The paths that the branch changed since its merge base with `base`, with the paths of
/// uncommitted and untracked files. Renames count as a delete and an add.
pub fn changed_paths(root: &Path, base: &str) -> Result<Vec<String>, String> {
    let git = |args: &[&str]| -> Result<String, String> {
        let output = Command::new("git")
            .args(args)
            .current_dir(root)
            .output()
            .map_err(|error| format!("cannot run git: {error}"))?;
        if !output.status.success() {
            return Err(format!(
                "git {} failed: {}",
                args.join(" "),
                String::from_utf8_lossy(&output.stderr).trim()
            ));
        }
        Ok(String::from_utf8_lossy(&output.stdout).into_owned())
    };
    let merge_base = git(&["merge-base", base, "HEAD"])?;
    let merge_base = merge_base.trim();
    if merge_base.is_empty() {
        return Err(format!("no merge base of {base} and HEAD"));
    }
    let diff = git(&["diff", "--name-only", "--no-renames", merge_base])?;
    let untracked = git(&["ls-files", "--others", "--exclude-standard"])?;
    let paths: BTreeSet<String> = diff
        .lines()
        .chain(untracked.lines())
        .filter(|line| !line.is_empty())
        .map(str::to_owned)
        .collect();
    Ok(paths.into_iter().collect())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::jobs;
    use std::path::PathBuf;

    fn root() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("..")
    }

    fn setup() -> (Workspace, UmbrellaTests) {
        let workspace = Workspace::load(&root()).expect("the workspace loads");
        let tests = UmbrellaTests::load(&root()).expect("the umbrella tests load");
        (workspace, tests)
    }

    fn select_paths(paths: &[&str]) -> Selection {
        let (workspace, tests) = setup();
        let paths: Vec<String> = paths.iter().map(|p| (*p).to_owned()).collect();
        select(&workspace, &tests, &paths)
    }

    fn selected(selection: &Selection) -> Vec<&'static str> {
        selection.jobs.iter().copied().collect()
    }

    fn sorted(names: &[&'static str]) -> Vec<&'static str> {
        let mut names = names.to_vec();
        names.sort_unstable();
        names
    }

    fn packages(selection: &Selection) -> Vec<String> {
        match &selection.tests {
            Tests::Scoped { packages, .. } => packages.iter().cloned().collect(),
            _ => Vec::new(),
        }
    }

    fn umbrella_targets(selection: &Selection) -> BTreeSet<String> {
        match &selection.tests {
            Tests::Scoped {
                umbrella: Umbrella::Targets(targets),
                ..
            } => targets.clone(),
            _ => BTreeSet::new(),
        }
    }

    fn files_of(area: &str, tests: &UmbrellaTests) -> BTreeSet<String> {
        let index = AREAS.iter().position(|a| a.name == area).expect("an area");
        tests.in_area(index)
    }

    #[test]
    fn a_daemon_change_selects_the_daemon_its_dependents_and_the_lsp_tests() {
        let (_, tests) = setup();
        let selection = select_paths(&["crates/oxabl_daemon/src/lib.rs"]);
        // The daemon has code of its own for Windows, so the Windows jobs run too. A fuzz
        // target reads its index store.
        assert_eq!(
            selected(&selection),
            sorted(&[
                "check",
                "clippy",
                "fmt",
                "fuzz-targets",
                "test",
                "windows-binary",
                "windows-lsp"
            ])
        );
        assert_eq!(packages(&selection), ["oxabl_daemon", "oxabl_lsp"]);
        assert_eq!(umbrella_targets(&selection), files_of("lsp", &tests));
        assert!(umbrella_targets(&selection).contains("lsp_tests"));
        assert!(!umbrella_targets(&selection).contains("build_tests"));
    }

    #[test]
    fn a_document_selects_the_format_check_only() {
        let selection = select_paths(&["docs/design/completion.md", "CLAUDE.md", "README.md"]);
        assert_eq!(selected(&selection), ["fmt"]);
        assert_eq!(selection.tests, Tests::Nothing);
    }

    #[test]
    fn a_document_that_a_test_reads_selects_that_test() {
        let selection = select_paths(&["docs/build-wrapper.md"]);
        assert!(umbrella_targets(&selection).contains("build_tests"));
        let selection = select_paths(&["docs/overview.md"]);
        assert!(packages(&selection).contains(&"oxabl_lint".to_owned()));
    }

    #[test]
    fn a_vscode_change_selects_the_client_jobs() {
        let selection = select_paths(&["clients/vscode/src/extension.ts"]);
        assert_eq!(
            selected(&selection),
            sorted(&["fmt", "vscode-client", "vscode-e2e", "vscode-e2e-windows"])
        );
        assert_eq!(selection.tests, Tests::Nothing);
    }

    #[test]
    fn a_change_of_the_adapter_arguments_selects_the_client_tests_that_read_them() {
        let selection = select_paths(&["crates/oxabl_dap/src/args.rs"]);
        assert!(selection.jobs.contains("vscode-client"));
        let selection = select_paths(&["crates/oxabl_dap/src/book.rs"]);
        assert!(!selection.jobs.contains("vscode-client"));
    }

    #[test]
    fn an_abl_fixture_of_a_crate_selects_the_client_grammar_tests() {
        for path in [
            "crates/oxabl_parser/tests/fixtures/a.p",
            "crates/oxabl/tests/fixtures/debug/deep/B.CLS",
            "crates/oxabl_lexer/tests/x.i",
            "crates/oxabl_lint/tests/x.abl",
        ] {
            assert!(
                select_paths(&[path]).jobs.contains("vscode-client"),
                "{path} is tokenized by the grammar corpus"
            );
        }
        for path in [
            "crates/oxabl_parser/tests/fixtures/a.txt",
            "crates/oxabl_parser/src/a.p",
            "crates/oxabl_parser/tests/p",
        ] {
            assert!(
                !select_paths(&[path]).jobs.contains("vscode-client"),
                "{path} is not read by the grammar tests"
            );
        }
    }

    #[test]
    fn a_df_file_of_a_crate_selects_the_client_grammar_tests() {
        for path in [
            "crates/oxabl_schema/fixtures/sp2k.df",
            "crates/oxabl_schema/resources/metaschema.df",
            "crates/oxabl/tests/fixtures/explain/schema.DF",
            "crates/oxabl_lint/tests/fixtures/df/a/b/c.df",
        ] {
            assert!(
                select_paths(&[path]).jobs.contains("vscode-client"),
                "{path} is tokenized by the df grammar corpus"
            );
        }
        for path in [
            "crates/oxabl_schema/fixtures/sp2k.df.txt",
            "crates/oxabl_schema/fixtures/df",
            "crates/oxabl_schema/src/df",
            "crates/oxabl_schema/fixtures/.df",
        ] {
            assert!(
                !select_paths(&[path]).jobs.contains("vscode-client"),
                "{path} is not a .df file"
            );
        }
    }

    #[test]
    fn a_change_of_the_schema_keyword_lists_selects_the_grammar_drift_job() {
        let selection = select_paths(&["crates/oxabl_schema/src/grammar.rs"]);
        assert!(selection.jobs.contains("grammar-drift"));
        let selection = select_paths(&["crates/oxabl_schema/src/parser.rs"]);
        assert!(
            !selection.jobs.contains("grammar-drift"),
            "only the keyword lists feed the grammar"
        );
    }

    #[test]
    fn a_snippet_change_also_selects_the_drift_job_and_its_test() {
        let selection = select_paths(&["clients/vscode/snippets/abl.json"]);
        assert!(selection.jobs.contains("grammar-drift"));
        assert_eq!(
            umbrella_targets(&selection),
            BTreeSet::from(["cli_tests".to_owned()])
        );
    }

    #[test]
    fn a_change_of_a_vsix_script_selects_the_test_that_runs_it() {
        for script in ["package-vsix.sh", "release-vsix.sh"] {
            let selection = select_paths(&[&format!("clients/vscode/scripts/{script}")]);
            assert_eq!(
                umbrella_targets(&selection),
                BTreeSet::from(["cli_tests".to_owned()]),
                "{script}"
            );
        }
    }

    #[test]
    fn a_manifest_change_selects_the_tests_that_read_the_manifest() {
        let selection = select_paths(&["clients/vscode/package.json"]);
        assert_eq!(
            umbrella_targets(&selection),
            BTreeSet::from(["cli_tests".to_owned(), "lsp_tests".to_owned()])
        );
    }

    #[test]
    fn a_lock_file_or_a_workflow_or_xtask_selects_every_job() {
        for path in ["Cargo.lock", "Cargo.toml", ".cargo/audit.toml"] {
            let selection = select_paths(&[path]);
            assert_eq!(selection.jobs.len(), jobs::JOB_NAMES.len(), "{path}");
            assert_eq!(selection.tests, Tests::Full, "{path}");
        }
        for path in [".github/workflows/ci.yml", "xtask/src/jobs.rs", "weird.txt"] {
            let selection = select_paths(&[path]);
            assert_eq!(selection.jobs.len(), jobs::JOB_NAMES.len() - 1, "{path}");
            assert!(!selection.jobs.contains(ADVISORY_JOB), "{path}");
            assert_eq!(selection.tests, Tests::Full, "{path}");
        }
    }

    /// A new advisory must not stop a change that touches no dependency.
    #[test]
    fn only_a_lock_file_or_a_manifest_selects_the_advisory_check() {
        for path in [
            "crates/oxabl_daemon/Cargo.toml",
            "fuzz/Cargo.lock",
            "fuzz/Cargo.toml",
        ] {
            assert!(select_paths(&[path]).jobs.contains(ADVISORY_JOB), "{path}");
        }
        for path in [
            "crates/oxabl_daemon/src/lib.rs",
            "fuzz/fuzz_targets/lex.rs",
            "clients/vscode/pnpm-lock.yaml",
            "docs/overview.md",
        ] {
            assert!(!select_paths(&[path]).jobs.contains(ADVISORY_JOB), "{path}");
        }
        let both = select_paths(&[".github/workflows/ci.yml", "fuzz/Cargo.lock"]);
        assert!(both.jobs.contains(ADVISORY_JOB));
    }

    #[test]
    fn a_path_that_no_rule_names_selects_every_job() {
        for path in [
            "weird.txt",
            "crates/unknown_crate/src/lib.rs",
            "scripts/unlisted.sh",
        ] {
            let selection = select_paths(&[path]);
            assert_eq!(selection.tests, Tests::Full, "{path}");
        }
    }

    #[test]
    fn a_file_of_a_test_suite_selects_the_suite_binary() {
        let selection = select_paths(&["crates/oxabl/tests/lsp_tests/hover_lsp.rs"]);
        assert_eq!(
            umbrella_targets(&selection),
            BTreeSet::from(["lsp_tests".to_owned()])
        );
        let selection = select_paths(&["crates/oxabl/tests/lsp/session.rs"]);
        assert!(umbrella_targets(&selection).contains("lsp_tests"));
    }

    #[test]
    fn one_umbrella_test_file_selects_that_file_only() {
        let selection = select_paths(&["crates/oxabl/tests/cli_tests/format_cli.rs"]);
        assert_eq!(
            umbrella_targets(&selection),
            BTreeSet::from(["cli_tests".to_owned()])
        );
        assert!(packages(&selection).is_empty());
        assert_eq!(
            selected(&selection),
            sorted(&["check", "clippy", "fmt", "test"])
        );
    }

    #[test]
    fn a_test_that_needs_a_feature_runs_in_its_job() {
        let selection = select_paths(&["crates/oxabl/tests/self_update.rs"]);
        assert!(selection.jobs.contains("self-update"));
        assert!(umbrella_targets(&selection).is_empty());
        let selection = select_paths(&["crates/oxabl/tests/build_remote_cache.rs"]);
        assert!(selection.jobs.contains("remote-cache"));
        assert!(umbrella_targets(&selection).is_empty());
    }

    #[test]
    fn the_shared_test_helpers_select_every_area() {
        let (_, tests) = setup();
        let selection = select_paths(&["crates/oxabl/tests/common/mod.rs"]);
        let everything: BTreeSet<String> = (0..AREAS.len())
            .flat_map(|index| tests.in_area(index))
            .collect();
        assert_eq!(umbrella_targets(&selection), everything);
    }

    #[test]
    fn a_source_change_of_the_umbrella_runs_all_its_tests() {
        let selection = select_paths(&["crates/oxabl/src/main.rs"]);
        let Tests::Scoped { umbrella, .. } = &selection.tests else {
            panic!("a scoped selection");
        };
        assert_eq!(*umbrella, Umbrella::All);
        for job in [
            "self-update",
            "install-script",
            "remote-cache",
            "schema-drift",
            "wasm",
        ] {
            assert!(selection.jobs.contains(job), "{job}");
        }
    }

    #[test]
    fn a_low_crate_selects_every_area_and_its_direct_dependents() {
        let (_, tests) = setup();
        let selection = select_paths(&["crates/oxabl_lexer/src/lib.rs"]);
        let packages = packages(&selection);
        assert!(packages.contains(&"oxabl_lexer".to_owned()));
        assert!(packages.contains(&"oxabl_parser".to_owned()));
        assert!(!packages.contains(&"oxabl".to_owned()));
        assert!(!packages.contains(&"oxabl_daemon".to_owned()));
        for area in ["build", "lsp", "cli"] {
            assert!(umbrella_targets(&selection).is_superset(&files_of(area, &tests)));
        }
        assert!(umbrella_targets(&selection).is_disjoint(&files_of("release", &tests)));
    }

    #[test]
    fn a_change_of_the_fake_avm_selects_the_debug_adapter_test_that_runs_on_it() {
        let selection = select_paths(&["crates/oxabl_fake_avm/src/debug/server.rs"]);
        assert!(umbrella_targets(&selection).contains("cli_tests"));
    }

    #[test]
    fn a_crate_that_a_job_builds_alone_selects_that_job() {
        assert!(
            select_paths(&["crates/oxabl_build_remote/src/lib.rs"])
                .jobs
                .contains("remote-cache")
        );
        assert!(
            select_paths(&["crates/oxabl_wasm/src/lib.rs"])
                .jobs
                .contains("wasm")
        );
        assert!(
            select_paths(&["crates/oxabl_semantic/benches/semantic_bench.rs"])
                .jobs
                .contains("benches")
        );
        assert!(
            select_paths(&["fuzz/fuzz_targets/lex.rs"])
                .jobs
                .contains("fuzz-targets")
        );
        assert!(
            select_paths(&["crates/oxabl_codegen/src/main.rs"])
                .jobs
                .contains("grammar-drift")
        );
        assert!(
            select_paths(&["scripts/install.sh"])
                .jobs
                .contains("install-script")
        );
        assert!(
            select_paths(&["scripts/build-musl.sh"])
                .jobs
                .contains("musl-binary")
        );
        // The build crate's dependents include the remote cache.
        assert!(
            select_paths(&["crates/oxabl_build/src/lib.rs"])
                .jobs
                .contains("remote-cache")
        );
    }

    #[test]
    fn the_windows_binary_builds_for_the_release_path_and_the_platform_code() {
        for path in [
            "scripts/install.ps1",
            "scripts/build-windows.ps1",
            "scripts/check-windows.ps1",
            "crates/oxabl/src/self_update/install.rs",
            "crates/oxabl/tests/install_ps1.rs",
            "crates/oxabl/tests/windows_paths.rs",
            "crates/oxabl_daemon/src/registry.rs",
            "crates/oxabl_common/src/lock.rs",
            "crates/oxabl_build/src/lib.rs",
            "crates/oxabl/tests/check_cli.rs",
            "crates/oxabl_preprocessor/src/lib.rs",
            "crates/oxabl_dap/src/ports.rs",
            "crates/oxabl_debug/src/lib.rs",
        ] {
            assert!(
                select_paths(&[path]).jobs.contains("windows-binary"),
                "{path}"
            );
        }
        for path in [
            "crates/oxabl_lexer/src/lib.rs",
            "scripts/install.sh",
            "docs/overview.md",
        ] {
            assert!(
                !select_paths(&[path]).jobs.contains("windows-binary"),
                "{path}"
            );
        }
    }

    #[test]
    fn the_windows_lsp_job_follows_the_daemon_the_server_and_their_tests() {
        for path in [
            "crates/oxabl_sys/src/process.rs",
            "crates/oxabl_common/src/lock.rs",
            "crates/oxabl_daemon/src/registry.rs",
            "crates/oxabl_daemon_protocol/src/lib.rs",
            "crates/oxabl_lsp/src/uri.rs",
            "crates/oxabl_pipeline/src/lib.rs",
            "crates/oxabl/src/mcp.rs",
            "crates/oxabl/tests/lsp_tests/mcp_stdio.rs",
            "crates/oxabl/tests/lsp_tests/daemon_cli_smoke.rs",
            "crates/oxabl/tests/lsp_tests/definition_lsp.rs",
            "crates/oxabl/tests/lsp/session.rs",
            "crates/oxabl/tests/common/mod.rs",
        ] {
            assert!(select_paths(&[path]).jobs.contains("windows-lsp"), "{path}");
        }
        for path in [
            "crates/oxabl_lexer/src/lib.rs",
            "crates/oxabl_build/src/lib.rs",
            "crates/oxabl/tests/build_tests/build_compile_basic.rs",
            "crates/oxabl/tests/cli_tests/debug_adapter_cli.rs",
            "scripts/install.sh",
            "docs/overview.md",
        ] {
            assert!(
                !select_paths(&[path]).jobs.contains("windows-lsp"),
                "{path}"
            );
        }
    }

    #[test]
    fn the_windows_build_job_follows_the_build_tool_the_adapter_and_their_tests() {
        for path in [
            "crates/oxabl_sys/src/job.rs",
            "crates/oxabl_build/src/lib.rs",
            "crates/oxabl_dap/src/book.rs",
            "crates/oxabl_debug/src/lib.rs",
            "crates/oxabl_fake_avm/src/main.rs",
            "crates/oxabl/src/build_cmd.rs",
            "crates/oxabl/tests/build_tests/build_compile_basic.rs",
            "crates/oxabl/tests/cli_tests/debug_adapter_cli.rs",
            "crates/oxabl/tests/cli_tests/debug_variables_cli.rs",
            "crates/oxabl/tests/cli_tests/format_df_cli.rs",
            "crates/oxabl/tests/cli_tests/schema_check_cli.rs",
            "crates/oxabl/tests/cli_tests/schema_diff_cli.rs",
            "crates/oxabl/tests/cli_tests/schema_rename_cli.rs",
            "crates/oxabl_schema/src/format.rs",
            "crates/oxabl/tests/common/built.rs",
        ] {
            assert!(
                select_paths(&[path]).jobs.contains("windows-build"),
                "{path}"
            );
        }
        for path in [
            "crates/oxabl_lexer/src/lib.rs",
            "crates/oxabl_daemon/src/lib.rs",
            "crates/oxabl/tests/lsp_tests/definition_lsp.rs",
            "crates/oxabl/tests/cli_tests/format_cli.rs",
            "crates/oxabl/tests/cli_tests/schema_rules_cli.rs",
            "docs/overview.md",
        ] {
            assert!(
                !select_paths(&[path]).jobs.contains("windows-build"),
                "{path}"
            );
        }
    }

    #[test]
    fn a_change_of_any_module_that_the_windows_build_job_runs_selects_it() {
        let (_, tests) = setup();
        let mut modules = jobs::windows_cli_tests(&tests);
        modules.extend(jobs::windows_build_tests(&tests));
        assert!(
            modules.len() >= 6,
            "the job runs the six debug modules and the build modules: {modules:?}"
        );
        for module in &modules {
            let target = &tests.modules[module];
            let path = format!("crates/oxabl/tests/{target}/{module}.rs");
            assert!(
                select_paths(&[&path]).jobs.contains("windows-build"),
                "{path}"
            );
        }
    }

    #[test]
    fn a_change_of_the_module_list_of_the_cli_tests_selects_the_windows_build_job() {
        let selection = select_paths(&["crates/oxabl/tests/cli_tests/main.rs"]);
        assert!(
            selection.jobs.contains("windows-build"),
            "{:?}",
            selection.jobs
        );
    }

    #[test]
    fn the_system_layer_and_the_dotnet_catalog_build_the_windows_binary() {
        for path in [
            "crates/oxabl_sys/src/lib.rs",
            "crates/oxabl_dotnet/src/lib.rs",
            "crates/oxabl/tests/check_parity_cli.rs",
        ] {
            assert!(
                select_paths(&[path]).jobs.contains("windows-binary"),
                "{path}"
            );
        }
    }

    #[test]
    fn a_change_log_selects_no_test() {
        let selection = select_paths(&["crates/oxabl_lexer/CHANGELOG.md"]);
        assert_eq!(selected(&selection), ["fmt"]);
    }

    #[test]
    fn the_lint_tier_keeps_only_the_lint_jobs() {
        let selection = select_paths(&["Cargo.lock"]).lint_only();
        assert_eq!(selected(&selection), sorted(&LINT_JOBS));
        assert_eq!(selection.tests, Tests::Nothing);
    }

    #[test]
    fn no_changed_path_selects_nothing() {
        let selection = select_paths(&[]);
        assert!(selection.jobs.is_empty());
        assert_eq!(selection.tests, Tests::Nothing);
    }

    #[test]
    fn every_entry_of_the_umbrella_tests_has_exactly_one_home() {
        let (_, tests) = setup();
        assert!(tests.strays.is_empty(), "stray entries: {:?}", tests.strays);
        for entry in tests.files.iter().chain(&tests.directories) {
            let homes = homes_of(entry);
            assert_eq!(
                homes.len(),
                1,
                "crates/oxabl/tests/{entry} needs exactly one area in xtask/src/changed.rs, has {homes:?}"
            );
        }
    }

    #[test]
    fn the_home_check_sees_a_missing_and_a_double_home() {
        assert!(homes_of("brand_new_test").is_empty());
        // A name that two areas claim.
        assert_eq!(homes_of("build_cache_lsp").len(), 2);
        // An exclusion keeps a build test out of the command-line area.
        assert_eq!(homes_of("build_probe_cli"), [Home::Area(0)]);
    }

    #[test]
    fn every_area_owns_a_file_and_every_gated_test_exists() {
        let (_, tests) = setup();
        for (index, area) in AREAS.iter().enumerate() {
            assert!(
                !tests.in_area(index).is_empty(),
                "area {} owns no test",
                area.name
            );
        }
        assert!(tests.gated.len() >= 6, "gated: {:?}", tests.gated);
        for name in &tests.gated {
            assert!(
                tests.files.contains(name),
                "{name} is gated and has no file"
            );
        }
    }

    #[test]
    fn the_job_names_of_the_rules_are_jobs() {
        for job in LINT_JOBS.iter().chain(&HEAVY_JOBS) {
            assert!(jobs::JOB_NAMES.contains(job), "{job}");
        }
        for (_, job) in NODE_JOBS {
            assert!(jobs::JOB_NAMES.contains(&job), "{job}");
        }
        for area in &AREAS {
            for job in area.jobs {
                assert!(jobs::JOB_NAMES.contains(job), "{job}");
            }
        }
    }

    #[test]
    fn the_workspace_graph_holds_every_member_and_the_fuzz_crate() {
        let (workspace, _) = setup();
        for name in [UMBRELLA, "oxabl_lexer", "oxabl_wasm", FUZZ_CRATE, "xtask"] {
            assert!(workspace.by_name(name).is_some(), "{name}");
        }
        let lexer_dependents = workspace.reverse_dependencies("oxabl_lexer");
        assert!(lexer_dependents.contains("oxabl_parser"));
        assert!(!lexer_dependents.contains("oxabl_lexer"));
        // A dependency with its own table is read too.
        let manifest = parse_manifest(
            "[package]\nname = \"p\"\n[dependencies.oxabl_a]\npath = \"x\"\n\
             [dev-dependencies.oxabl_b]\npath = \"y\"\n\
             [target.'cfg(unix)'.dependencies]\noxabl_c = { path = \"z\" }\n",
        )
        .expect("a manifest");
        assert_eq!(manifest.name, "p");
        assert!(manifest.dependencies.contains("oxabl_a"));
        assert!(manifest.dependencies.contains("oxabl_c"));
        assert!(manifest.dev_dependencies.contains("oxabl_b"));
    }

    #[test]
    fn every_crate_directory_is_a_package_of_the_same_name() {
        let (workspace, _) = setup();
        for krate in &workspace.crates {
            if krate.directory.starts_with(CRATES_DIRECTORY) {
                assert_eq!(
                    krate.directory,
                    format!("{CRATES_DIRECTORY}{}", krate.name),
                    "a crate path names its package"
                );
            }
        }
    }

    /// Every crate that derives the schema of `oxabl.toml` is a schema crate.
    #[test]
    fn a_word_match_skips_longer_identifiers() {
        assert!(contains_word("#[derive(JsonSchema)]", "JsonSchema"));
        assert!(contains_word("schemars::JsonSchema;", "JsonSchema"));
        assert!(!contains_word("METHOD GetJsonSchema(x)", "JsonSchema"));
        assert!(!contains_word("PROPERTY JsonSchemas AS", "JsonSchema"));
    }

    #[test]
    fn the_crates_that_derive_a_json_schema_select_the_schema_job() {
        let (workspace, _) = setup();
        for krate in crates_of(&workspace) {
            let directory = root().join(&krate.directory).join("src");
            if sources_contain(&directory, "JsonSchema") {
                assert!(
                    SCHEMA_CRATES.contains(&krate.name.as_str()),
                    "{} derives JsonSchema: add it to SCHEMA_CRATES",
                    krate.name
                );
            }
        }
    }

    /// A Rust file that reads a file of the repository's `resources/` must select its crate when
    /// that file changes. A path literal counts when, from the crate or from the file, it
    /// leads into `resources/` of the repository.
    #[test]
    fn the_crates_that_read_the_repository_resources_are_selected() {
        let (workspace, _) = setup();
        let selected = packages(&select_paths(&["resources/abl_keyword_index.json"]));
        let mut readers = BTreeSet::new();
        for krate in crates_of(&workspace) {
            let crate_directory = root().join(&krate.directory);
            for folder in ["tests", "src"] {
                let mut files = Vec::new();
                rust_files(&crate_directory.join(folder), &mut files);
                for file in files {
                    if reads_root_resources(&file, &crate_directory) {
                        readers.insert(krate.name.clone());
                    }
                }
            }
        }
        assert!(
            readers.contains("oxabl_parser"),
            "the scan finds a known reader"
        );
        assert!(
            !readers.contains("oxabl_build"),
            "its resources/ is its own"
        );
        for name in readers {
            assert!(
                selected.contains(&name) || name == UMBRELLA,
                "{name} reads resources/ and a change of it does not select it"
            );
        }
    }

    fn normalized(path: &Path) -> PathBuf {
        let mut out = PathBuf::new();
        for part in path.components() {
            match part {
                std::path::Component::ParentDir => {
                    out.pop();
                }
                other => out.push(other),
            }
        }
        out
    }

    fn reads_root_resources(file: &Path, crate_directory: &Path) -> bool {
        let Ok(text) = std::fs::read_to_string(file) else {
            return false;
        };
        let resources = normalized(&root().join("resources"));
        let file_directory = file.parent().unwrap_or(crate_directory);
        text.lines()
            .filter(|line| !line.trim_start().starts_with("//"))
            .any(|line| {
                // `include_str!` reads from the file's folder, a manifest-dir path from the crate's.
                let base = if line.contains("include_") {
                    file_directory
                } else {
                    crate_directory
                };
                line.split('"')
                    .skip(1)
                    .step_by(2)
                    .filter(|literal| literal.contains("resources"))
                    .any(|literal| {
                        let literal = literal.trim_start_matches('/');
                        normalized(&base.join(literal)).starts_with(&resources)
                    })
            })
    }

    /// A document that a test reads must not select the format check only.
    #[test]
    fn the_documents_that_a_rust_file_reads_are_known_inputs() {
        let (workspace, _) = setup();
        let mut found = BTreeSet::new();
        for krate in crates_of(&workspace) {
            for folder in ["tests", "src"] {
                collect_doc_reads(&root().join(&krate.directory).join(folder), &mut found);
            }
        }
        assert!(!found.is_empty(), "the scan finds the known readers");
        for document in found {
            let selection = select_paths(&[&document]);
            assert!(
                selection.tests != Tests::Nothing,
                "{document} is read by Rust code and selects no test"
            );
        }
    }

    /// The paths into `crates/` that the code of a client script names, also as a
    /// `path.join` list of strings. The JSON fixtures are data: they name Rust
    /// counterparts in a comment.
    fn client_crate_paths(directory: &Path, found: &mut BTreeSet<String>) {
        let Ok(listing) = std::fs::read_dir(directory) else {
            return;
        };
        for entry in listing.flatten() {
            let path = entry.path();
            if path.is_dir() {
                if entry.file_name() != "node_modules" {
                    client_crate_paths(&path, found);
                }
                continue;
            }
            let known = ["ts", "mjs", "js"];
            if !path
                .extension()
                .is_some_and(|e| known.iter().any(|k| e == *k))
            {
                continue;
            }
            let Ok(text) = std::fs::read_to_string(&path) else {
                continue;
            };
            // A comment may name a Rust counterpart that the test never reads.
            let code: Vec<&str> = text
                .lines()
                .filter(|l| {
                    let l = l.trim_start();
                    !(l.starts_with("//") || l.starts_with('*') || l.starts_with("/*"))
                })
                .collect();
            let text = code.join("\n").replace("\", \"", "/").replace("\",\"", "/");
            for (at, _) in text.match_indices("crates/") {
                let name: String = text[at..]
                    .chars()
                    .take_while(|c| c.is_ascii_alphanumeric() || "-_./".contains(*c))
                    .collect();
                let name = name.trim_end_matches(['.', '/']);
                let file = name.rsplit('/').next().unwrap_or("");
                if name.matches('/').count() >= 2 && file.contains('.') {
                    found.insert(name.to_string());
                }
            }
        }
    }

    /// A path into `crates/` in a client file is a file that its tests may read:
    /// it must select the client tests when it changes.
    #[test]
    fn the_crate_files_that_the_client_names_select_the_client_tests() {
        let mut found = BTreeSet::new();
        for folder in ["src", "test"] {
            client_crate_paths(&root().join("clients/vscode").join(folder), &mut found);
        }
        assert!(
            found.contains("crates/oxabl_dap/src/args.rs"),
            "the scan finds the known reader"
        );
        for path in found {
            assert!(
                CLIENT_READS_RUST.contains(&path.as_str()),
                "{path} is named by a client file and is not in CLIENT_READS_RUST"
            );
        }
    }

    /// The crates under `crates/`: the scans read their sources.
    fn crates_of(workspace: &Workspace) -> impl Iterator<Item = &Crate> {
        workspace
            .crates
            .iter()
            .filter(|c| c.directory.starts_with(CRATES_DIRECTORY))
    }

    fn rust_files(directory: &Path, out: &mut Vec<PathBuf>) {
        let Ok(listing) = std::fs::read_dir(directory) else {
            return;
        };
        for entry in listing.flatten() {
            let path = entry.path();
            if path.is_dir() {
                rust_files(&path, out);
            } else if path.extension().is_some_and(|e| e == "rs") {
                out.push(path);
            }
        }
    }

    /// Whether a Rust file under `directory` holds `word` as a whole identifier. A longer
    /// identifier that contains it (`GetJsonSchema` in a generated table) does not count.
    fn sources_contain(directory: &Path, word: &str) -> bool {
        let mut files = Vec::new();
        rust_files(directory, &mut files);
        files
            .iter()
            .filter_map(|file| std::fs::read_to_string(file).ok())
            .any(|text| contains_word(&text, word))
    }

    fn contains_word(text: &str, word: &str) -> bool {
        let is_ident = |c: char| c.is_ascii_alphanumeric() || c == '_';
        text.match_indices(word).any(|(start, _)| {
            let before = text[..start].chars().next_back();
            let after = text[start + word.len()..].chars().next();
            !before.is_some_and(is_ident) && !after.is_some_and(is_ident)
        })
    }

    fn collect_doc_reads(directory: &Path, found: &mut BTreeSet<String>) {
        let mut files = Vec::new();
        rust_files(directory, &mut files);
        for file in files {
            let Ok(text) = std::fs::read_to_string(&file) else {
                continue;
            };
            for line in text.lines().filter(|l| !l.trim_start().starts_with("//")) {
                if let Some((_, rest)) = line.split_once("../docs/") {
                    let name: String = rest
                        .chars()
                        .take_while(|c| c.is_ascii_alphanumeric() || "-_./".contains(*c))
                        .collect();
                    found.insert(format!("docs/{name}"));
                }
            }
        }
    }
}
