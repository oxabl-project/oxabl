//! `cargo xtask build-pgo`: a profile-guided build of the `oxabl` binary (`docs/performance.md`,
//! "Profile-guided build").
//!
//! The steps are an instrumented `dist` build, a training run of the commands in [`TRAINING`] and
//! one language server session, a weighted `llvm-profdata merge`, and a second `dist` build that
//! uses the merged profile. The release workflow runs it for the released Linux
//! binary (`scripts/build-musl.sh`, `OXABL_PGO=1`) and publishes that binary only when
//! `compare-binaries` finds no difference from the regular build.

use crate::corpus::{copy_fixtures, copy_parser_inputs, enable_lints};
use crate::tools::find_on_path;
use std::ffi::OsString;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode, Stdio};

pub const USAGE: &str = "\
usage: cargo xtask build-pgo [--out <dir>] [--features <list>] [--preset ci|medium|erp]
                             [--use-profile <file>]

Builds target/pgo/oxabl-pgo: an instrumented dist build, a training run, llvm-profdata merge
and a dist build that uses the profile. --out changes the work directory (default target/pgo; it must be new, empty or made by an
earlier run, which leaves a .build-pgo file in it, because a run removes raw/ and work/ in it),
--features the features of the `oxabl` crate (default remote-cache,self-update, as the
release binary), --preset the generated workspace that trains the binary (default ci).
--use-profile builds with the merged.profdata of an earlier run and trains nothing: the same
profile, compiler and paths give the same bytes.
LLVM_PROFDATA names the llvm-profdata to use; its LLVM major version must be the one of rustc.";

const DEFAULT_FEATURES: &str = "remote-cache,self-update";
const DEFAULT_PRESET: &str = "ci";
/// Most findings in the second workspace: it makes `check` print and sort findings.
const INCLUDE_FINDINGS: &str = "100";

/// Where a training command runs.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Where {
    /// The generated workspace without findings.
    Clean,
    /// The generated workspace with findings in its hot includes.
    Findings,
    /// The generated workspace with a `[build]` table that names the fake AVM.
    Build,
    /// The checkout: `resources/lsp_bench.p` and its includes.
    Checkout,
    /// [`Where::Clean`] with the `strict` and `schema` rules.
    StrictClean,
    /// [`Where::Findings`] with the `strict` and `schema` rules.
    StrictFindings,
    /// The ABL fixtures of the repository.
    Fixtures,
    /// [`Where::Fixtures`] with the `strict` and `schema` rules.
    StrictFixtures,
    /// The benchmark inputs of `resources`.
    Parser,
    /// [`Where::Parser`] with the `strict` rules.
    StrictParser,
}

/// The weight of the profiles of the small inputs with varied code. The generated workspaces
/// repeat a few forms many times: without a weight, code that real programs run often counts as
/// cold beside them.
const VARIED_WEIGHT: u32 = 10;
const WEIGHTS: [u32; 2] = [1, VARIED_WEIGHT];

impl Where {
    fn weight(self) -> u32 {
        match self {
            Where::Fixtures | Where::StrictFixtures | Where::Parser | Where::StrictParser => {
                VARIED_WEIGHT
            }
            _ => 1,
        }
    }

    /// The directory of the workspace below `work`. `scripts/bench/pgo-compare.py` names `clean`,
    /// `findings` and `build`.
    fn directory_name(self) -> &'static str {
        match self {
            Where::Clean => "clean",
            Where::Findings => "findings",
            Where::Build => "build",
            Where::Checkout => "checkout",
            Where::StrictClean => "strict-clean",
            Where::StrictFindings => "strict-findings",
            Where::Fixtures => "fixtures",
            Where::StrictFixtures => "strict-fixtures",
            Where::Parser => "parser",
            Where::StrictParser => "strict-parser",
        }
    }
}

/// One training command: what it runs, and the code paths it covers.
struct Training {
    name: &'static str,
    place: Where,
    args: &'static [&'static str],
    /// The exit statuses that are a good run (`check` gives 1 for findings).
    statuses: &'static [i32],
}

const fn training(
    name: &'static str,
    place: Where,
    args: &'static [&'static str],
    statuses: &'static [i32],
) -> Training {
    Training {
        name,
        place,
        args,
        statuses,
    }
}

const CLEAN: &[i32] = &[0];
const FINDINGS: &[i32] = &[1];
const ANY_RESULT: &[i32] = &[0, 1];

/// The commands of a training run. `docs/performance.md` lists the same paths: change both.
#[rustfmt::skip]
const TRAINING: &[Training] = &[
    training("check-j1", Where::Clean, &["check", "-j", "1", "src"], CLEAN),
    training("check-threads", Where::Clean, &["check", "src"], CLEAN),
    training("check-findings-j1", Where::Findings, &["check", "-j", "1", "--include-findings", "src"], FINDINGS),
    training("check-findings-threads", Where::Findings, &["check", "--include-findings", "src"], FINDINGS),
    training("check-file", Where::Checkout, &["check", "resources/lsp_bench.p", "-I", "resources"], ANY_RESULT),
    training("format-check-j1", Where::Clean, &["format", "--check", "-j", "1", "src"], CLEAN),
    training("format-check-threads", Where::Clean, &["format", "--check", "src"], CLEAN),
    training("format-check-file", Where::Checkout, &["format", "--check", "resources/lsp_bench.p"], ANY_RESULT),
    training("build-plan", Where::Build, &["build", "--plan", "--probe", "--json", "--all"], CLEAN),
    training("check-strict-j1", Where::StrictClean, &["check", "-j", "1", "src"], ANY_RESULT),
    training("check-strict-json", Where::StrictClean, &["check", "--json", "src"], ANY_RESULT),
    training("check-strict-findings-json-j1", Where::StrictFindings, &["check", "--json", "-j", "1", "src"], ANY_RESULT),
    training("check-strict-findings", Where::StrictFindings, &["check", "src"], ANY_RESULT),
    training("check-fixtures-j1", Where::Fixtures, &["check", "-j", "1", "."], ANY_RESULT),
    training("check-fixtures-json", Where::Fixtures, &["check", "--json", "."], ANY_RESULT),
    training("check-fixtures-strict-json-j1", Where::StrictFixtures, &["check", "--json", "-j", "1", "."], ANY_RESULT),
    training("check-fixtures-strict", Where::StrictFixtures, &["check", "."], ANY_RESULT),
    training("check-parser-j1", Where::Parser, &["check", "-j", "1", "."], ANY_RESULT),
    training("check-parser-json", Where::Parser, &["check", "--json", "."], ANY_RESULT),
    training("check-parser-strict-json-j1", Where::StrictParser, &["check", "--json", "-j", "1", "."], ANY_RESULT),
    training("check-parser-strict", Where::StrictParser, &["check", "."], ANY_RESULT),
];

struct Options {
    out: PathBuf,
    features: String,
    preset: String,
    use_profile: Option<PathBuf>,
}

pub fn run(arguments: &[String]) -> ExitCode {
    let root = workspace_root();
    let options = match parse(arguments, &root) {
        Ok(Some(options)) => options,
        Ok(None) => {
            println!("{USAGE}");
            return ExitCode::SUCCESS;
        }
        Err(message) => {
            eprintln!("{message}\n\n{USAGE}");
            return ExitCode::from(2);
        }
    };
    match build(&root, &options) {
        Ok(binary) => {
            println!("build-pgo: wrote {}", binary.display());
            ExitCode::SUCCESS
        }
        Err(message) => {
            eprintln!("build-pgo: {message}");
            ExitCode::FAILURE
        }
    }
}

fn parse(arguments: &[String], root: &Path) -> Result<Option<Options>, String> {
    let mut options = Options {
        out: root.join("target/pgo"),
        features: DEFAULT_FEATURES.to_owned(),
        preset: DEFAULT_PRESET.to_owned(),
        use_profile: None,
    };
    let mut iterator = arguments.iter();
    while let Some(argument) = iterator.next() {
        let mut value = |flag: &str| {
            iterator
                .next()
                .cloned()
                .ok_or_else(|| format!("{flag} needs a value"))
        };
        match argument.as_str() {
            "-h" | "--help" => return Ok(None),
            "--out" => options.out = root.join(value("--out")?),
            "--features" => options.features = value("--features")?,
            "--preset" => options.preset = value("--preset")?,
            "--use-profile" => {
                options.use_profile = Some(root.join(value("--use-profile")?));
            }
            other => return Err(format!("unknown argument {other}")),
        }
    }
    if !["ci", "medium", "erp"].contains(&options.preset.as_str()) {
        return Err(format!("unknown preset {}", options.preset));
    }
    Ok(Some(options))
}

fn workspace_root() -> PathBuf {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("..");
    root.canonicalize().unwrap_or(root)
}

fn build(root: &Path, options: &Options) -> Result<PathBuf, String> {
    let out = &options.out;
    claim_out(out)?;
    let merged = out.join("merged.profdata");
    match &options.use_profile {
        Some(profile) => copy_profile(profile, &merged)?,
        None => train_profile(root, options, &merged)?,
    }
    let used = cargo_oxabl(
        root,
        &out.join("target-use"),
        &options.features,
        &format!(
            "-Cprofile-use={} -Cllvm-args=-pgo-warn-missing-function",
            merged.display()
        ),
    )?;
    let binary = out.join("oxabl-pgo");
    fs::copy(&used, &binary).map_err(|error| format!("cannot copy {}: {error}", used.display()))?;
    Ok(binary)
}

/// An instrumented build and a training run, merged into `merged`.
fn train_profile(root: &Path, options: &Options, merged: &Path) -> Result<(), String> {
    let profdata = find_profdata()?;
    println!("build-pgo: llvm-profdata {}", profdata.display());
    let out = &options.out;
    let raw = out.join("raw");
    // A profile left by an earlier run would train the binary on another commit.
    remove_dir(&raw)?;
    remove_dir(&out.join("work"))?;
    for directory in [&raw, &out.join("work")] {
        fs::create_dir_all(directory)
            .map_err(|error| format!("cannot create {}: {error}", directory.display()))?;
    }
    let tools = out.join("target-tools");
    let generator = tool_binary(root, &tools, "oxabl_bench", Some("gen-workspace"))?;
    let fake_avm = tool_binary(root, &tools, "oxabl_fake_avm", None)?;
    let places = Places::make(root, out, &options.preset, &generator, &fake_avm)?;

    let instrumented = cargo_oxabl(
        root,
        &out.join("target-generate"),
        &options.features,
        &format!("-Cprofile-generate={}", raw.display()),
    )?;
    train(&instrumented, &places, &raw)?;
    merge(&profdata, &raw, merged)
}

/// Read and write, not `fs::copy`: the file can be `merged` itself, which a copy would empty.
fn copy_profile(profile: &Path, merged: &Path) -> Result<(), String> {
    let bytes =
        fs::read(profile).map_err(|error| format!("cannot read {}: {error}", profile.display()))?;
    fs::write(merged, bytes).map_err(|error| format!("cannot write {}: {error}", merged.display()))
}

/// The file that `build-pgo` writes in its work directory. A run removes `raw` and `work` below
/// the directory, so it works only in a directory that it made, or in an empty one.
const MARKER: &str = ".build-pgo";

pub(crate) fn claim_out(out: &Path) -> Result<(), String> {
    if !out.join(MARKER).exists() {
        let empty = match fs::read_dir(out) {
            Ok(mut entries) => entries.next().is_none(),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => true,
            Err(error) => return Err(format!("cannot read {}: {error}", out.display())),
        };
        if !empty {
            return Err(format!(
                "{} exists and has no {MARKER} file, so build-pgo did not make it and will not \
                 remove anything in it; name a new or an empty directory with --out",
                out.display()
            ));
        }
    }
    fs::create_dir_all(out).map_err(|error| format!("cannot create {}: {error}", out.display()))?;
    fs::write(out.join(MARKER), "written by cargo xtask build-pgo\n")
        .map_err(|error| format!("cannot write {MARKER} in {}: {error}", out.display()))
}

pub(crate) fn remove_dir(path: &Path) -> Result<(), String> {
    match fs::remove_dir_all(path) {
        Ok(()) => Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(()),
        Err(error) => Err(format!("cannot remove {}: {error}", path.display())),
    }
}

/// The `llvm-profdata` whose LLVM major version is the one of `rustc`: a profile of another
/// major version is refused by the compiler at the second build, after the whole training run.
fn find_profdata() -> Result<PathBuf, String> {
    let wanted = rustc_llvm_major()?;
    let mut candidates: Vec<PathBuf> = Vec::new();
    if let Some(path) = std::env::var_os("LLVM_PROFDATA") {
        candidates.push(PathBuf::from(path));
    }
    if let Some(sysroot) = command_output("rustc", &["--print", "sysroot"]) {
        let host = rustc_field("host: ")?;
        candidates.push(
            Path::new(sysroot.trim())
                .join("lib/rustlib")
                .join(host)
                .join("bin/llvm-profdata"),
        );
    }
    candidates.extend(find_on_path("llvm-profdata"));
    let mut seen = Vec::new();
    for candidate in candidates {
        if !candidate.is_file() {
            continue;
        }
        let Some(version) = command_output(&candidate.to_string_lossy(), &["--version"]) else {
            continue;
        };
        let major = version
            .lines()
            .find_map(|line| line.trim().strip_prefix("LLVM version "))
            .and_then(|rest| rest.split('.').next())
            .map(str::to_owned);
        if major.as_deref() == Some(wanted.as_str()) {
            return Ok(candidate);
        }
        seen.push(format!(
            "{} (LLVM {})",
            candidate.display(),
            major.unwrap_or_else(|| "unknown".to_owned())
        ));
    }
    Err(format!(
        "no llvm-profdata of LLVM {wanted}, the version of rustc. Run `rustup component add \
         llvm-tools` or set LLVM_PROFDATA. Found: {}",
        if seen.is_empty() {
            "none".to_owned()
        } else {
            seen.join(", ")
        }
    ))
}

fn rustc_field(prefix: &str) -> Result<String, String> {
    let version = command_output("rustc", &["-vV"]).ok_or("cannot run `rustc -vV`")?;
    version
        .lines()
        .find_map(|line| line.strip_prefix(prefix))
        .map(|rest| rest.trim().to_owned())
        .ok_or_else(|| format!("`rustc -vV` has no `{prefix}` line"))
}

fn rustc_llvm_major() -> Result<String, String> {
    let version = rustc_field("LLVM version: ")?;
    version
        .split('.')
        .next()
        .map(str::to_owned)
        .ok_or_else(|| format!("cannot read the LLVM version {version}"))
}

fn command_output(program: &str, arguments: &[&str]) -> Option<String> {
    let output = Command::new(program).args(arguments).output().ok()?;
    output
        .status
        .success()
        .then(|| String::from_utf8_lossy(&output.stdout).into_owned())
}

/// Run `command`, and name it in the error when it fails.
pub(crate) fn run_checked(command: &mut Command, what: &str) -> Result<(), String> {
    println!("build-pgo: {what}");
    let status = command
        .status()
        .map_err(|error| format!("{what}: cannot start: {error}"))?;
    if status.success() {
        Ok(())
    } else {
        Err(format!("{what}: {status}"))
    }
}

/// Build one tool of the checkout in the `release` profile and give the path of its binary.
pub(crate) fn tool_binary(
    root: &Path,
    target: &Path,
    package: &str,
    bin: Option<&str>,
) -> Result<PathBuf, String> {
    let mut command = Command::new("cargo");
    command
        .current_dir(root)
        .env("CARGO_TARGET_DIR", target)
        .env_remove("RUSTFLAGS")
        .args(["build", "--release", "--locked", "-p", package]);
    if let Some(bin) = bin {
        command.args(["--bin", bin]);
    }
    run_checked(&mut command, &format!("cargo build --release -p {package}"))?;
    let name = bin.unwrap_or(package);
    let path = target.join("release").join(name);
    if path.is_file() {
        Ok(path)
    } else {
        Err(format!("cargo wrote no {}", path.display()))
    }
}

/// Build `oxabl` with the `dist` profile and the extra rustc flags, and give its path.
///
/// `--target <host>` makes cargo give the flags to the target crates only. Without it they reach
/// the build scripts and procedural macros too, which would write a profile of their own.
fn cargo_oxabl(root: &Path, target: &Path, features: &str, flags: &str) -> Result<PathBuf, String> {
    let mut rustflags = std::env::var("RUSTFLAGS").unwrap_or_default();
    if !rustflags.is_empty() {
        rustflags.push(' ');
    }
    rustflags.push_str(flags);
    let host = rustc_field("host: ")?;
    let mut command = Command::new("cargo");
    command
        .current_dir(root)
        .env("CARGO_TARGET_DIR", target)
        .env("RUSTFLAGS", rustflags)
        .args([
            "build",
            "--target",
            &host,
            "--profile",
            "dist",
            "--locked",
            "-p",
            "oxabl",
            "--bin",
            "oxabl",
            "--features",
            features,
        ]);
    run_checked(
        &mut command,
        &format!("cargo build --profile dist ({flags})"),
    )?;
    let path = target.join(&host).join("dist/oxabl");
    if path.is_file() {
        Ok(path)
    } else {
        Err(format!("cargo wrote no {}", path.display()))
    }
}

/// The directories that training commands run in.
struct Places {
    root: PathBuf,
    work: PathBuf,
}

impl Places {
    fn make(
        root: &Path,
        out: &Path,
        preset: &str,
        generator: &Path,
        fake_avm: &Path,
    ) -> Result<Places, String> {
        let places = Places {
            root: root.to_owned(),
            work: out.join("work"),
        };
        for (place, findings) in [
            (Where::Clean, false),
            (Where::Findings, true),
            (Where::Build, false),
            (Where::StrictClean, false),
            (Where::StrictFindings, true),
        ] {
            let directory = places.directory(place);
            let mut command = Command::new(generator);
            command.args(["--preset", preset]);
            if findings {
                command.args(["--include-findings", INCLUDE_FINDINGS]);
            }
            command.arg(&directory).stdout(Stdio::null());
            run_checked(
                &mut command,
                &format!("gen-workspace {}", directory.display()),
            )?;
        }
        write_build_config(&places.directory(Where::Build), fake_avm)?;
        for place in [Where::Fixtures, Where::StrictFixtures] {
            copy_fixtures(root, &places.directory(place))?;
        }
        for place in [Where::Parser, Where::StrictParser] {
            copy_parser_inputs(root, &places.directory(place))?;
        }
        for place in [
            Where::StrictClean,
            Where::StrictFindings,
            Where::StrictFixtures,
        ] {
            enable_lints(&places.directory(place), &["strict", "schema"])?;
        }
        enable_lints(&places.directory(Where::StrictParser), &["strict"])?;
        Ok(places)
    }

    fn directory(&self, place: Where) -> PathBuf {
        match place {
            Where::Checkout => self.root.clone(),
            _ => self.work.join(place.directory_name()),
        }
    }
}

/// An `oxabl.toml` for `oxabl build --plan --probe` with the fake AVM as the worker.
pub(crate) fn write_build_config(workspace: &Path, fake_avm: &Path) -> Result<(), String> {
    let path = workspace.join("oxabl.toml");
    let existing = fs::read_to_string(&path).unwrap_or_default();
    if existing.contains("[build") {
        return Err(format!(
            "{} has a [build] table already: the generator changed, update xtask/src/pgo.rs",
            path.display()
        ));
    }
    // The fake worker connects no database, and the plan refuses a schema it does not know.
    let existing = without_table(&existing, "[workspace.schema]");
    let state = workspace.join(".fake-avm");
    fs::create_dir_all(&state)
        .map_err(|error| format!("cannot create {}: {error}", state.display()))?;
    fs::write(state.join("env.json"), "{}")
        .map_err(|error| format!("cannot write the fake environment: {error}"))?;
    let config = format!(
        "{existing}\n[workspace.preprocessor]\nproversion = \"12.8\"\n\n[build]\noutput = \"build/r\"\n\n[build.workers]\n\
         command = [{avm:?}, \"{{program}}\", \"--env\", {env:?}]\n\
         env = {{ FAKE_AVM_LOG = {log:?}, FAKE_AVM_STATE = {state:?}, FAKE_AVM_COMPILED_AT = \"0\" }}\n",
        avm = fake_avm.to_string_lossy(),
        env = state.join("env.json").to_string_lossy(),
        log = state.join("log").to_string_lossy(),
        state = state.to_string_lossy(),
    );
    fs::write(&path, config).map_err(|error| format!("cannot write {}: {error}", path.display()))
}

/// `text` without the table that starts at the line `header` and ends at the next blank line.
fn without_table(text: &str, header: &str) -> String {
    let mut kept = String::new();
    let mut inside = false;
    for line in text.lines() {
        if line.trim() == header {
            inside = true;
        } else if inside && line.trim().is_empty() {
            inside = false;
        } else if !inside {
            kept.push_str(line);
            kept.push('\n');
        }
    }
    kept
}

/// Run every training command and the language server session with the instrumented binary.
fn train(binary: &Path, places: &Places, raw: &Path) -> Result<(), String> {
    for training in TRAINING {
        let directory = places.directory(training.place);
        let mut command = Command::new(binary);
        command
            .current_dir(directory)
            .env(
                "LLVM_PROFILE_FILE",
                profile_file(raw, training.place.weight()),
            )
            .env("OXABL_SCHEMA_CACHE", "off")
            .args(training.args)
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        println!(
            "build-pgo: train {}: oxabl {}",
            training.name,
            training.args.join(" ")
        );
        let status = command
            .status()
            .map_err(|error| format!("train {}: cannot start: {error}", training.name))?;
        match status.code() {
            Some(code) if training.statuses.contains(&code) => {}
            _ => {
                return Err(format!(
                    "train {}: exited with {status}, wanted one of {:?}",
                    training.name, training.statuses
                ));
            }
        }
    }
    let runtime = raw.parent().unwrap_or(raw).join("run");
    remove_dir(&runtime)?;
    fs::create_dir_all(&runtime)
        .map_err(|error| format!("cannot create {}: {error}", runtime.display()))?;
    let mut command = Command::new("python3");
    command
        .current_dir(&places.root)
        .env("LLVM_PROFILE_FILE", profile_file(raw, 1))
        .env("OXABL_SCHEMA_CACHE", "off")
        .args(["-I", "scripts/bench/pgo-train-lsp.py"])
        .arg(binary)
        .arg(places.directory(Where::Clean))
        .arg(&runtime);
    run_checked(&mut command, "train lsp: scripts/bench/pgo-train-lsp.py")?;
    let count = weighted_profiles(raw)?.len();
    // One file for each training command, and two for the session: `oxabl lsp` and its daemon.
    if count < TRAINING.len() + 2 {
        return Err(format!(
            "only {count} profile files in {}: a training run wrote none",
            raw.display()
        ));
    }
    Ok(())
}

/// `LLVM_PROFILE_FILE` of a run with this weight: one directory below `raw` for each weight.
fn profile_file(raw: &Path, weight: u32) -> OsString {
    raw.join(format!("weight-{weight}/oxabl-%p-%m.profraw"))
        .into()
}

/// The raw profiles below `raw`, each with its weight.
fn weighted_profiles(raw: &Path) -> Result<Vec<(u32, PathBuf)>, String> {
    let mut profiles = Vec::new();
    for weight in WEIGHTS {
        let directory = raw.join(format!("weight-{weight}"));
        let failed = |error| format!("cannot read {}: {error}", directory.display());
        for entry in fs::read_dir(&directory).map_err(failed)? {
            profiles.push((weight, entry.map_err(failed)?.path()));
        }
    }
    Ok(profiles)
}

fn merge(profdata: &Path, raw: &Path, merged: &Path) -> Result<(), String> {
    let mut command = Command::new(profdata);
    command.arg("merge").arg("-o").arg(merged);
    for (weight, profile) in weighted_profiles(raw)? {
        let mut input = OsString::from(format!("--weighted-input={weight},"));
        input.push(profile);
        command.arg(input);
    }
    run_checked(&mut command, "llvm-profdata merge")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn arguments(list: &[&str]) -> Vec<String> {
        list.iter().map(|word| (*word).to_owned()).collect()
    }

    #[test]
    fn parse_takes_the_documented_flags() {
        let options = parse(
            &arguments(&["--out", "x", "--features", "self-update", "--preset", "erp"]),
            Path::new("/r"),
        )
        .unwrap()
        .unwrap();
        assert_eq!(options.out, Path::new("/r/x"));
        assert_eq!(options.features, "self-update");
        assert_eq!(options.preset, "erp");
    }

    /// A released profile is used again: no training, and the path that the release built with,
    /// because the path of the profile is in the flags that the compiler sees.
    #[test]
    fn a_given_profile_goes_where_the_training_writes_its_own() {
        let out = scratch("given");
        let given = scratch("given-profile");
        fs::create_dir_all(&out).unwrap();
        fs::write(&given, b"profile").unwrap();
        let merged = out.join("merged.profdata");
        copy_profile(&given, &merged).unwrap();
        assert_eq!(fs::read(&merged).unwrap(), b"profile");
        // The file of an earlier run can be given itself.
        copy_profile(&merged, &merged).unwrap();
        assert_eq!(fs::read(&merged).unwrap(), b"profile");
        let missing = out.join("none.profdata");
        let message = copy_profile(&missing, &merged).unwrap_err();
        assert!(message.contains("none.profdata"), "{message}");
        fs::remove_dir_all(&out).unwrap();
        fs::remove_file(&given).unwrap();
    }

    #[test]
    fn parse_refuses_what_it_does_not_know() {
        assert!(parse(&arguments(&["--preset", "huge"]), Path::new("/r")).is_err());
        assert!(parse(&arguments(&["--bogus"]), Path::new("/r")).is_err());
        assert!(parse(&arguments(&["--out"]), Path::new("/r")).is_err());
    }

    fn scratch(name: &str) -> PathBuf {
        let path = std::env::temp_dir().join(format!("xtask-pgo-{name}-{}", std::process::id()));
        remove_dir(&path).unwrap();
        path
    }

    #[test]
    fn a_directory_that_build_pgo_did_not_make_is_refused() {
        let out = scratch("foreign");
        fs::create_dir_all(out.join("work")).unwrap();
        fs::write(out.join("work/keep.txt"), "mine").unwrap();
        let message = claim_out(&out).unwrap_err();
        assert!(message.contains(MARKER), "{message}");
        assert!(out.join("work/keep.txt").exists());
        fs::remove_dir_all(&out).unwrap();
    }

    #[test]
    fn a_new_an_empty_or_a_marked_directory_is_taken() {
        let out = scratch("claimed");
        claim_out(&out).unwrap();
        // The marker makes the second run take the directory with its old work.
        fs::create_dir_all(out.join("work")).unwrap();
        claim_out(&out).unwrap();
        fs::remove_dir_all(&out).unwrap();
        fs::create_dir_all(&out).unwrap();
        claim_out(&out).unwrap();
        assert!(out.join(MARKER).exists());
        fs::remove_dir_all(&out).unwrap();
    }

    #[test]
    fn without_table_drops_only_the_named_table() {
        let text = "[a]\nx = 1\n\n[workspace.schema]\nfiles = [\"s.df\"]\n\n[b]\ny = 2\n";
        let kept = without_table(text, "[workspace.schema]");
        assert!(!kept.contains("schema") && !kept.contains("s.df"));
        assert!(kept.contains("[a]") && kept.contains("[b]") && kept.contains("y = 2"));
    }

    #[test]
    fn training_covers_one_thread_many_threads_and_each_mode() {
        let has = |name: &str| TRAINING.iter().any(|training| training.name == name);
        for name in [
            "check-j1",
            "check-threads",
            "check-findings-j1",
            "check-findings-threads",
            "format-check-j1",
            "format-check-threads",
            "build-plan",
        ] {
            assert!(has(name), "training lacks {name}");
        }
        // The `ci` workspace alone gave a binary that was slower on real code than the regular
        // one: it takes the other inputs, with and without `strict`.
        for place in [
            Where::StrictClean,
            Where::StrictFindings,
            Where::Fixtures,
            Where::StrictFixtures,
            Where::Parser,
            Where::StrictParser,
        ] {
            assert!(
                TRAINING.iter().any(|training| training.place == place),
                "training lacks {place:?}"
            );
        }
    }

    #[test]
    fn each_raw_profile_keeps_the_weight_of_its_run() {
        let raw = scratch("weights");
        for weight in WEIGHTS {
            let file = PathBuf::from(profile_file(&raw, weight));
            let directory = file.parent().unwrap();
            fs::create_dir_all(directory).unwrap();
            fs::write(directory.join(format!("{weight}.profraw")), "").unwrap();
        }
        let profiles = weighted_profiles(&raw).unwrap();
        assert_eq!(profiles.len(), WEIGHTS.len());
        for (weight, file) in profiles {
            assert!(file.ends_with(format!("{weight}.profraw")), "{file:?}");
        }
        assert_eq!(Where::Fixtures.weight(), VARIED_WEIGHT);
        assert_eq!(Where::Clean.weight(), 1);
        fs::remove_dir_all(&raw).unwrap();
    }
}
