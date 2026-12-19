//! `oxabl effects`: reports built from the database effects of every file of a
//! workspace (`docs/design/schema-usage.md`).
//!
//! `--index-report` lists, for each table that a statement touches, the indexes
//! that no known search chose, the indexes that DF008 calls redundant, and the
//! searches that read a whole index. A search that oxabl cannot place (a
//! dynamic query, a statement it skips) is listed apart and never counts as a
//! use. `--relations` lists the relations between tables that the joins of the
//! workspace and the schema show, with their evidence. A report is not a
//! finding: the exit code is 0 for a report, 2 for a configuration error, no
//! schema or a table the schema does not have.

use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::Arc;

use oxabl_pipeline::relations::{Relations, read_overrides};
use oxabl_pipeline::usage::{FileUsage, PlaceLines, UsageIndex, index_report};
use oxabl_pipeline::{
    ConfigInputs, ConfigOverrides, LintPipeline, PipelineConfig, ReverseGraph, SharedFacts,
};
use oxabl_workspace::{FileSystem, RealFileSystem, discover_path_in_excluding};

/// The arguments of `oxabl effects`. A struct of their own, not the fields of
/// the variant: clap builds a variant's arguments inside the one function that
/// builds every subcommand, and a debug build gives that function a frame the
/// size of all of them together, which a 1 MiB stack cannot hold for much longer.
#[derive(clap::Args)]
pub struct EffectsArgs {
    /// ABL file or directory to read (default: the current directory).
    #[arg(default_value = ".")]
    path: PathBuf,
    /// Report on the indexes of each table: unused, redundant, whole-index.
    #[arg(long)]
    index_report: bool,
    /// Report the relations between tables, with their evidence.
    #[arg(long, conflicts_with = "index_report")]
    relations: bool,
    /// Only this table (its name as the schema resolves it).
    #[arg(long)]
    table: Option<String>,
    /// Output JSON.
    #[arg(long)]
    json: bool,
    /// Include search path (repeatable).
    #[arg(long = "include-path", short = 'I')]
    include_paths: Vec<PathBuf>,
    /// Schema file or directory.
    #[arg(long = "schema")]
    schema: Option<PathBuf>,
    /// Number of parallel jobs (default: available cores).
    #[arg(long, short = 'j')]
    jobs: Option<u32>,
}

const USAGE: &str =
    "usage: oxabl effects (--index-report | --relations) [--table T] [--json] [PATH]";

pub fn run(options: &EffectsArgs) -> ExitCode {
    if !options.index_report && !options.relations {
        eprintln!("error: say which report to make\n{USAGE}");
        return ExitCode::from(2);
    }
    let overrides = ConfigOverrides {
        include_paths: options.include_paths.clone(),
        schema_path: options.schema.clone(),
        style: None,
        ..ConfigOverrides::from_environment()
    };
    let (config, warnings) = PipelineConfig::resolve(&options.path, &overrides);
    if let Some(message) = crate::config_error(&warnings) {
        eprintln!("error: {message}");
        return ExitCode::from(2);
    }
    for warning in &warnings {
        eprintln!("warning: {warning}");
    }
    if !config.schema_loaded {
        eprintln!(
            "error: no schema is loaded: name `.df` files under [workspace.schema] in oxabl.toml \
             or pass --schema"
        );
        return ExitCode::from(2);
    }
    let files = match discover_path_in_excluding(
        &options.path,
        &config.root_extensions,
        config.exclude_root(&options.path),
        &config.source_excludes,
    ) {
        Ok(files) => files,
        Err(error) => {
            eprintln!("error: {error}");
            return ExitCode::from(2);
        }
    };
    if files.is_empty() {
        eprintln!("error: no ABL files found in {}", options.path.display());
        return ExitCode::from(2);
    }
    let index = build_index(&config, &files, crate::job_count(options.jobs));
    if options.relations {
        return relations_report(options, &config, &index);
    }
    let Some(mut report) = index_report(&index, &config.schema, options.table.as_deref()) else {
        eprintln!(
            "error: the schema has no table `{}`",
            options.table.as_deref().unwrap_or_default()
        );
        return ExitCode::from(2);
    };
    report.partial = reads_part_of_workspace(&options.path);
    if options.json {
        match serde_json::to_string_pretty(&report.to_json()) {
            Ok(text) => println!("{text}"),
            Err(error) => {
                eprintln!("error: json serialize: {error}");
                return ExitCode::from(2);
            }
        }
    } else {
        let fs = config.file_system();
        let read = |path: &Path| fs.read(path).ok();
        print!("{}", report.render_text(&PlaceLines::new(&read)));
    }
    ExitCode::SUCCESS
}

/// Whether `path` is a folder or a file inside the workspace, not its root: the
/// files read are then a part of what the workspace searches.
fn reads_part_of_workspace(path: &Path) -> bool {
    let Some(root) = ConfigInputs::discover_root(path) else {
        return false;
    };
    match (
        oxabl_common::canonical_path(path),
        oxabl_common::canonical_path(&root),
    ) {
        (Ok(path), Ok(root)) => path != root,
        _ => false,
    }
}

/// The usage index of `files`: each file is analysed once, on `jobs` threads,
/// and a file that gave no rows is a gap of every table.
fn build_index(config: &PipelineConfig, files: &[PathBuf], jobs: usize) -> UsageIndex {
    let indexed: Vec<PathBuf> = files
        .iter()
        .map(|file| std::path::absolute(file).unwrap_or_else(|_| file.clone()))
        .collect();
    let fs = config.file_system();
    let producers = LintPipeline::new(config, &fs).deferred_producers(&indexed, jobs);
    let facts = SharedFacts::default();
    let analysed = ReverseGraph::analyse_parts(
        &indexed,
        jobs,
        || {
            LintPipeline::new(config, &fs)
                .with_deferred_producers(&producers)
                .with_shared_facts(&facts)
                .with_usage(true)
        },
        |_, _, result| result.usage().cloned(),
    );
    let mut parts: Vec<Arc<FileUsage>> = Vec::with_capacity(analysed.len());
    let mut unanalysed = Vec::new();
    for (path, analysed) in indexed.iter().zip(analysed) {
        match analysed.inspected.flatten() {
            Some(usage) => parts.push(usage),
            None => unanalysed.push((path.clone(), "the file could not be analysed".to_string())),
        }
    }
    UsageIndex::build(parts, unanalysed)
}

/// `--relations`: the relations of the index, under the overrides file beside
/// `oxabl.toml`.
fn relations_report(
    options: &EffectsArgs,
    config: &PipelineConfig,
    index: &UsageIndex,
) -> ExitCode {
    let (overrides, warnings) = match ConfigInputs::discover_root(&options.path) {
        Some(root) => read_overrides(&RealFileSystem, &root),
        None => Default::default(),
    };
    let relations =
        Relations::infer(&config.schema, index.join_evidence(), &overrides).with_warnings(warnings);
    let Some(view) = relations.view(&config.schema, options.table.as_deref()) else {
        eprintln!(
            "error: the schema has no table `{}`",
            options.table.as_deref().unwrap_or_default()
        );
        return ExitCode::from(2);
    };
    if options.json {
        match serde_json::to_string_pretty(&view.to_json()) {
            Ok(text) => println!("{text}"),
            Err(error) => {
                eprintln!("error: json serialize: {error}");
                return ExitCode::from(2);
            }
        }
    } else {
        let fs = config.file_system();
        let read = |path: &Path| fs.read(path).ok();
        print!("{}", view.render_text(&PlaceLines::new(&read)));
    }
    ExitCode::SUCCESS
}
