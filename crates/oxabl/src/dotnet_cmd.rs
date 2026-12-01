//! `oxabl dotnet-catalog`: write the catalog of the .NET types of some
//! assemblies, read in pure Rust from their metadata, so the language
//! features can resolve .NET classes with no .NET runtime and no OpenEdge
//! installation on the machine.
//!
//! The inputs are an OpenEdge `assemblies.xml` and directories of `.dll`
//! files, from flags or from `[dotnet]` of `oxabl.toml`. The command fails
//! closed: when no assembly could be read it writes nothing, so a good catalog
//! is never replaced by an empty one. A file is written next to its place first
//! and renamed, so a reader never sees half a catalog.

use std::io::Write as _;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_dotnet::{CatalogReport, generate_catalog_with_report};
use oxabl_workspace::WorkspaceConfig;

pub(crate) struct Options<'a> {
    /// `--assemblies`: the `assemblies.xml` to read.
    pub assemblies: Option<&'a Path>,
    /// `--assembly-dir`, in the order given.
    pub assembly_dirs: &'a [PathBuf],
    /// `--output`: the file to write; `-` is standard output.
    pub output: Option<&'a Path>,
    /// `--root`: the directory of the `oxabl.toml` whose `[dotnet]` supplies
    /// what the flags leave out.
    pub root: Option<&'a Path>,
}

/// The inputs and the output once the flags and `[dotnet]` are merged.
struct Plan {
    assemblies: Option<PathBuf>,
    dirs: Vec<PathBuf>,
    /// `None` is standard output.
    output: Option<PathBuf>,
}

pub(crate) fn run(options: &Options<'_>) -> ExitCode {
    let plan = match plan(options) {
        Ok(plan) => plan,
        Err(message) => {
            eprintln!("error: {message}");
            return ExitCode::from(2);
        }
    };
    let report = match generate_catalog_with_report(plan.assemblies.as_deref(), &plan.dirs) {
        Ok(report) => report,
        Err(error) => {
            eprintln!("error: {error}");
            return ExitCode::from(2);
        }
    };
    show_problems(&report);
    if report.catalog.assemblies().is_empty() {
        eprintln!("error: no assembly could be read: nothing was written");
        return ExitCode::from(1);
    }
    let text = match report.catalog.to_json() {
        Ok(text) => text,
        Err(error) => {
            eprintln!("error: {error}");
            return ExitCode::from(2);
        }
    };
    if let Err(error) = write_output(plan.output.as_deref(), &text) {
        eprintln!("error: {error}");
        return ExitCode::from(2);
    }
    eprintln!(
        "{} types from {} assemblies{}",
        report.catalog.types().len(),
        report.catalog.assemblies().len(),
        plan.output
            .as_ref()
            .map(|path| format!(" written to {}", path.display()))
            .unwrap_or_default()
    );
    ExitCode::SUCCESS
}

/// Merge the flags over `[dotnet]`. A flag wins: `--assemblies` replaces the
/// configured file, `--assembly-dir` directories come before the configured
/// ones, and `--output` replaces the configured catalog path.
fn plan(options: &Options<'_>) -> Result<Plan, String> {
    let mut plan = Plan {
        assemblies: options.assemblies.map(Path::to_path_buf),
        dirs: options.assembly_dirs.to_vec(),
        output: None,
    };
    if let Some(root) = options.root {
        let config = WorkspaceConfig::from_path(root)?;
        let anchored = |path: &Path| {
            if path.is_absolute() {
                path.to_path_buf()
            } else {
                root.join(path)
            }
        };
        if plan.assemblies.is_none() {
            plan.assemblies = config.dotnet.assemblies.as_deref().map(anchored);
        }
        plan.dirs
            .extend(config.dotnet.assembly_dirs.iter().map(|dir| anchored(dir)));
        // With a root and no `--output`, the catalog goes where `[dotnet]` says
        // the language features read it.
        if options.output.is_none() {
            plan.output = config.dotnet.catalog.as_deref().map(anchored);
        }
    }
    match options.output {
        Some(path) if path == Path::new("-") => plan.output = None,
        Some(path) => plan.output = Some(path.to_path_buf()),
        None => {}
    }
    if plan.assemblies.is_none() && plan.dirs.is_empty() {
        return Err(
            "nothing to read: give --assemblies or --assembly-dir, or --root with a [dotnet] \
             table that names them"
                .to_string(),
        );
    }
    Ok(plan)
}

/// The references and files the build could not use, as warnings.
fn show_problems(report: &CatalogReport) {
    for name in &report.missing {
        eprintln!("warning: assembly `{name}` was not found in any directory");
    }
    for skipped in &report.skipped {
        eprintln!(
            "warning: skipped {}: {}",
            skipped.path.display(),
            skipped.reason
        );
    }
}

/// Write `text` to `path` through a file next to it and one rename, or to
/// standard output when there is no path.
fn write_output(path: Option<&Path>, text: &str) -> Result<(), String> {
    let Some(path) = path else {
        return std::io::stdout()
            .write_all(text.as_bytes())
            .map_err(|error| format!("cannot write standard output: {error}"));
    };
    let directory = match path.parent() {
        Some(parent) if !parent.as_os_str().is_empty() => parent,
        _ => Path::new("."),
    };
    std::fs::create_dir_all(directory)
        .map_err(|error| format!("cannot create {}: {error}", directory.display()))?;
    let name = path
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .ok_or_else(|| format!("{} names no file", path.display()))?;
    let staging = directory.join(format!(".{name}.oxabl-{}.tmp", std::process::id()));
    let staged = std::fs::write(&staging, text.as_bytes());
    let placed = staged.and_then(|()| std::fs::rename(&staging, path));
    if let Err(error) = placed {
        drop(std::fs::remove_file(&staging));
        return Err(format!("cannot write {}: {error}", path.display()));
    }
    Ok(())
}
