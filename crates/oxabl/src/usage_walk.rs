//! The walk that `oxabl effects` and `oxabl db check` share: analyse each file
//! of a workspace once and join the usage rows of the files into one
//! [`UsageIndex`].

use std::path::PathBuf;
use std::sync::Arc;

use oxabl_pipeline::usage::{FileUsage, UsageIndex};
use oxabl_pipeline::{AnalysedPart, LintPipeline, PipelineConfig, ReverseGraph, SharedFacts};
use oxabl_workspace::{CachedFileSystem, FileSystem};

/// What a walk gives: the usage rows, and the dependency graph of the same
/// analyses (the sequence edges and the dependents of each table).
pub struct Walk {
    pub index: UsageIndex,
    pub graph: ReverseGraph,
}

/// The analyses of a walk, with the absolute paths they were made for.
struct Analysed {
    files: Vec<PathBuf>,
    parts: Vec<AnalysedPart<Option<Arc<FileUsage>>>>,
}

/// The usage index of `files`: each file is analysed once, on `jobs` threads,
/// and a file that gave no rows is a gap of every table.
pub fn build_index(config: &PipelineConfig, files: &[PathBuf], jobs: usize) -> UsageIndex {
    let fs = CachedFileSystem::new(config.file_system());
    index_of(&analyse(config, &fs, files, jobs))
}

/// [`build_index`], and the dependency graph of the same analyses.
pub fn build_walk(config: &PipelineConfig, files: &[PathBuf], jobs: usize) -> Walk {
    let fs = CachedFileSystem::new(config.file_system());
    let analysed = analyse(config, &fs, files, jobs);
    let graph = ReverseGraph::from_parts(
        &LintPipeline::new(config, &fs),
        &analysed.files,
        analysed.parts.iter().map(|analysed| &analysed.part),
    );
    Walk {
        index: index_of(&analysed),
        graph,
    }
}

fn analyse(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    files: &[PathBuf],
    jobs: usize,
) -> Analysed {
    let files: Vec<PathBuf> = files
        .iter()
        .map(|file| std::path::absolute(file).unwrap_or_else(|_| file.clone()))
        .collect();
    let producers = LintPipeline::new(config, fs).deferred_producers(&files, jobs);
    let facts = SharedFacts::default();
    let parts = ReverseGraph::analyse_parts(
        &files,
        jobs,
        || {
            LintPipeline::new(config, fs)
                .with_deferred_producers(&producers)
                .with_shared_facts(&facts)
                .with_usage(true)
        },
        |_, _, result| result.usage().cloned(),
    );
    Analysed { files, parts }
}

fn index_of(analysed: &Analysed) -> UsageIndex {
    let mut parts: Vec<Arc<FileUsage>> = Vec::with_capacity(analysed.parts.len());
    let mut unanalysed = Vec::new();
    for (path, part) in analysed.files.iter().zip(&analysed.parts) {
        match part.inspected.clone().flatten() {
            Some(usage) => parts.push(usage),
            None => unanalysed.push((path.clone(), "the file could not be analysed".to_string())),
        }
    }
    UsageIndex::build(parts, unanalysed)
}
