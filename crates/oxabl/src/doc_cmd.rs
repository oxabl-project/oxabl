//! `oxabl doc --json`: the API model of the workspace (`oxabl_apimodel`).

use std::io::{BufWriter, Write as _};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use clap::Args;
use oxabl_apimodel::{ApiModel, Input, ParseState, RouteProblemKind, RouteSearch};
use oxabl_pipeline::{ConfigInputs, ConfigOverrides, PipelineConfig};
use oxabl_workspace::{discover_path_in_excluding, walk_include_fragments_excluding};

#[derive(Debug, Args)]
pub struct DocArgs {
    /// ABL files or directories to read (default: the current directory).
    #[arg(default_value = ".")]
    paths: Vec<PathBuf>,
    /// Write the model as JSON. The only form that is built.
    #[arg(long, required = true)]
    json: bool,
    /// Write the model to FILE and not to standard output.
    #[arg(long, value_name = "FILE")]
    out: Option<PathBuf>,
    /// Include search path (repeatable).
    #[arg(long = "include-path", short = 'I')]
    include_paths: Vec<PathBuf>,
    /// A `.df` schema file, or a directory of them, in place of the ones that
    /// oxabl.toml names.
    #[arg(long)]
    schema: Option<PathBuf>,
    /// Threads that read the files (default: one for each core).
    #[arg(long, short = 'j')]
    jobs: Option<u32>,
}

/// Exit 0 with the whole model, 1 when a file of it or a route file could not be
/// read, 2 for a usage, configuration or output error.
pub fn run(args: &DocArgs) -> ExitCode {
    assert!(args.json, "clap requires --json");
    match model(args).and_then(|model| write(&model, args.out.as_deref()).map(|()| model)) {
        Ok(model) => {
            let unread = model
                .units
                .iter()
                .filter(|u| matches!(u.parse, ParseState::Unreadable | ParseState::Failed));
            let mut code = ExitCode::SUCCESS;
            for unit in unread {
                eprintln!("error: {}: the file is not in the model", unit.path);
                code = ExitCode::from(1);
            }
            for problem in model.route_problems.iter().filter(|p| {
                matches!(
                    p.kind,
                    RouteProblemKind::Unreadable
                        | RouteProblemKind::NotUtf8
                        | RouteProblemKind::NotJson
                        | RouteProblemKind::UnsupportedVersion
                )
            }) {
                eprintln!(
                    "error: {}: its routes are not in the model",
                    problem.place.file
                );
                code = ExitCode::from(1);
            }
            code
        }
        Err(error) => {
            eprintln!("error: {error}");
            ExitCode::from(2)
        }
    }
}

fn model(args: &DocArgs) -> Result<ApiModel, String> {
    let anchor = args.paths.first().map_or(Path::new("."), PathBuf::as_path);
    let overrides = ConfigOverrides {
        include_paths: args.include_paths.clone(),
        schema_path: args.schema.clone(),
        style: None,
        ..ConfigOverrides::from_environment()
    };
    let (config, warnings) = PipelineConfig::resolve(anchor, &overrides);
    if let Some(message) = crate::config_error(&warnings) {
        return Err(message.to_string());
    }
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    let root = root_of(anchor)?;
    let files = files(&args.paths, &config)?;
    let fs = config.file_system();
    let walked = args
        .paths
        .iter()
        .map(std::path::absolute)
        .collect::<Result<Vec<_>, _>>()
        .map_err(|error| error.to_string())?;
    let route_files = oxabl_apimodel::route_files(&RouteSearch {
        routes: &config.routes,
        config_dir: config.exclude_root(&root),
        walked: &walked,
        excludes: &config.source_excludes,
    });
    Ok(oxabl_apimodel::build(&Input {
        root: &root,
        files: &files,
        fs: &fs,
        include_paths: &config.include_paths,
        root_relative_paths: &config.root_relative_include_paths,
        predefined: &config.preprocessor,
        schema: &config.schema,
        case_insensitive_lookup: config.case_insensitive_lookup,
        threads: crate::job_count(args.jobs),
        route_files: &route_files,
        route_conventions: &config.routes.convention,
    }))
}

/// The directory that the paths of the model are relative to: the workspace
/// root, or else the directory that `anchor` names.
fn root_of(anchor: &Path) -> Result<PathBuf, String> {
    let root = ConfigInputs::discover_root(anchor).unwrap_or_else(|| {
        match (anchor.is_file(), anchor.parent()) {
            (true, Some(parent)) if !parent.as_os_str().is_empty() => parent.to_path_buf(),
            (true, _) => PathBuf::from("."),
            (false, _) => anchor.to_path_buf(),
        }
    });
    std::path::absolute(&root).map_err(|error| format!("{}: {error}", root.display()))
}

/// The ABL files and include files under `paths`, each once.
fn files(paths: &[PathBuf], config: &PipelineConfig) -> Result<Vec<PathBuf>, String> {
    let mut files = Vec::new();
    for path in paths {
        let root = config.exclude_root(path);
        let found = discover_path_in_excluding(
            path,
            &config.root_extensions,
            root,
            &config.source_excludes,
        )?;
        files.extend(found);
        if path.is_dir() {
            files.extend(walk_include_fragments_excluding(
                path,
                root,
                &config.source_excludes,
            ));
        }
    }
    for file in &mut files {
        *file =
            std::path::absolute(&*file).map_err(|error| format!("{}: {error}", file.display()))?;
    }
    files.sort_unstable();
    files.dedup();
    if files.is_empty() {
        return Err("no ABL files found".to_string());
    }
    Ok(files)
}

fn write(model: &ApiModel, out: Option<&Path>) -> Result<(), String> {
    let Some(path) = out else {
        return print(model).map_err(|error| format!("standard output: {error}"));
    };
    let written = if path.exists() {
        crate::stage_atomic_with(path, |file| write_buffered(model, file))
            .and_then(crate::Staged::commit)
    } else {
        create_atomic(path, model)
    };
    written.map_err(|error| format!("{}: {error}", path.display()))
}

fn write_buffered(model: &ApiModel, out: impl std::io::Write) -> std::io::Result<()> {
    let mut out = BufWriter::new(out);
    model.write_json(&mut out)?;
    out.flush()
}

/// Write the model to standard output. A reader that stops early is not an
/// error.
fn print(model: &ApiModel) -> std::io::Result<()> {
    match write_buffered(model, std::io::stdout().lock()) {
        Err(error) if error.kind() != std::io::ErrorKind::BrokenPipe => Err(error),
        _ => Ok(()),
    }
}

/// [`crate::write_atomic`] for a file that does not exist yet.
fn create_atomic(path: &Path, model: &ApiModel) -> std::io::Result<()> {
    let name = path.file_name().map(|n| n.to_string_lossy().into_owned());
    let tmp = path.with_file_name(format!(
        ".{}.oxabl-{}.tmp",
        name.unwrap_or_default(),
        std::process::id()
    ));
    let written = std::fs::File::create(&tmp)
        .and_then(|file| write_buffered(model, file))
        .and_then(|()| std::fs::rename(&tmp, path));
    if written.is_err() && tmp.exists() {
        std::fs::remove_file(&tmp)?;
    }
    written
}
