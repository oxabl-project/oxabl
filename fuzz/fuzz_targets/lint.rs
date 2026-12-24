#![no_main]

use std::path::PathBuf;
use std::sync::LazyLock;

use libfuzzer_sys::fuzz_target;
use oxabl_pipeline::{LintPipeline, PipelineConfig};
use oxabl_schema::SchemaLoader;
use oxabl_workspace::InMemoryFileSystem;

/// Tables that the seeds name, for the rules and the passes that need a schema.
const SCHEMA: &str = include_str!("../../crates/oxabl_effects/tests/fixtures/schema.df");

/// The default rules with no schema, and every strict rule with one. The length of an input
/// picks one of them.
static CONFIGS: LazyLock<[PipelineConfig; 2]> = LazyLock::new(|| {
    let df = PathBuf::from("/work/schema.df");
    let mut fs = InMemoryFileSystem::new();
    fs.insert(df.clone(), SCHEMA);
    let (schema, _) = SchemaLoader::load_files(std::slice::from_ref(&df), &fs);
    let mut strict = PipelineConfig {
        schema,
        schema_files: vec![df],
        schema_loaded: true,
        ..PipelineConfig::default()
    };
    strict.lint_severities.base_mut().enable_group("strict");
    [PipelineConfig::default(), strict]
});

// The whole lint pipeline on one file (preprocess, parse, analyse, every rule) never panics.
fuzz_target!(|data: &[u8]| {
    oxabl_fuzz::on_analysis_stack(data, check);
});

fn check(data: &[u8]) {
    let source = String::from_utf8_lossy(data);
    let mut fs = InMemoryFileSystem::new();
    fs.insert(
        PathBuf::from("/inc/a.i"),
        "DEFINE VARIABLE a AS INTEGER NO-UNDO.\n",
    );
    // One configuration for each input: both would double the time that an input may take.
    let run = LintPipeline::new(&CONFIGS[data.len() % CONFIGS.len()], &fs);
    let result = run.with_file("/work/fuzz.p").run(&source);
    assert!(
        !result.failed_run(),
        "the pipeline contained a panic: {:?}",
        result.failure()
    );
}
