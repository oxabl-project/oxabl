use criterion::{Criterion, Throughput, black_box, criterion_group, criterion_main};
use oxabl_common::FileId;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::{FileSystem, InMemoryFileSystem, RealFileSystem};
use std::fs;
use std::path::{Path, PathBuf};

/// Resolve the workspace `resources/` directory.
fn resources_dir() -> PathBuf {
    let Some(root) = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
    else {
        panic!("CARGO_MANIFEST_DIR must have two parent directories");
    };
    root.join("resources")
}

/// Load a fixture file from the workspace resources/ directory.
fn load_fixture(name: &str) -> String {
    let path = resources_dir().join(name);
    match fs::read_to_string(&path) {
        Ok(text) => text,
        Err(err) => panic!("failed to read fixture {}: {err}", path.display()),
    }
}

/// Bench the full pipeline (preprocess → tokenize → parse) on a fixture
/// whose `{include.i}` references are resolved from the workspace
/// `resources/` directory via [`RealFileSystem`]. Mirrors the corpus run
/// where include resolution is the dominant cost.
fn bench_pipeline_with_includes(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    fixture: &str,
) {
    bench_pipeline_on(group, name, fixture, &RealFileSystem, resources_dir());
}

/// [`bench_pipeline_with_includes`] with the includes in memory: the CPU cost
/// alone, with no system call, which the Simulation instrument does not count.
fn bench_pipeline_with_includes_in_memory(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    fixture: &str,
) {
    let dir = PathBuf::from("/bench/resources");
    let mut fs = InMemoryFileSystem::new();
    let entries = match fs::read_dir(resources_dir()) {
        Ok(entries) => entries,
        Err(err) => panic!("failed to read resources dir: {err}"),
    };
    for entry in entries {
        let entry = match entry {
            Ok(e) => e,
            Err(err) => panic!("failed to read resources entry: {err}"),
        };
        let file = entry.file_name().to_string_lossy().into_owned();
        if file.starts_with("bench_preprocessor_") {
            fs.insert(dir.join(&file), load_fixture(&file));
        }
    }
    // The same expansion as from disk, so the two benches measure one input.
    let source = load_fixture(fixture);
    let expand = |fs: &dyn FileSystem, dir: PathBuf| {
        let paths = vec![dir];
        match Preprocessor::new(fs, &paths).process(FileId::new(1), &source) {
            Ok(preprocessed) => preprocessed.to_text(),
            Err(err) => panic!("preprocessing failed for {fixture}: {err:?}"),
        }
    };
    assert_eq!(
        expand(&fs, dir.clone()),
        expand(&RealFileSystem, resources_dir())
    );
    bench_pipeline_on(group, name, fixture, &fs, dir);
}

fn bench_pipeline_on(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    fixture: &str,
    fs: &dyn FileSystem,
    include_dir: PathBuf,
) {
    let source = load_fixture(fixture);
    let include_paths = vec![include_dir];

    group.throughput(Throughput::Bytes(source.len() as u64));
    group.bench_function(name, |b| {
        b.iter(|| {
            let pp = Preprocessor::new(fs, &include_paths);
            let preprocessed = match pp.process(FileId::new(1), black_box(&source)) {
                Ok(p) => p,
                Err(err) => panic!("preprocessing failed for {fixture}: {err:?}"),
            };
            let expanded = preprocessed.to_text();
            let tokens = tokenize(&expanded);
            let mut parser = Parser::new(&tokens, &expanded);
            parser.parse_program()
        })
    });
}

/// Benchmark a single fixture: tokenize + parse end-to-end.
fn bench_fixture(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    fixture: &str,
) {
    let source = load_fixture(fixture);
    group.throughput(Throughput::Bytes(source.len() as u64));
    group.bench_function(name, |b| {
        b.iter(|| {
            let tokens = tokenize(black_box(&source));
            let mut parser = Parser::new(&tokens, &source);
            parser.parse_program()
        })
    });
}

fn parser_benchmarks(c: &mut Criterion) {
    let mut group = c.benchmark_group("parser");

    bench_fixture(&mut group, "full_program", "bench_keywords.abl");
    bench_fixture(&mut group, "expressions", "bench_parser_expressions.abl");
    bench_fixture(&mut group, "declarations", "bench_parser_declarations.abl");
    bench_fixture(&mut group, "control_flow", "bench_parser_control_flow.abl");
    bench_fixture(&mut group, "oo_abl", "bench_parser_oo_abl.abl");
    bench_fixture(&mut group, "temp_tables", "bench_parser_temp_tables.abl");
    // `temp_tables` names a field `status`, a reserved keyword, so it measures
    // the error recovery. Its input stays for the history of the bench; this
    // copy names the field `order-status` and parses with no error.
    bench_fixture(
        &mut group,
        "temp_tables_v2",
        "bench_parser_temp_tables_v2.abl",
    );
    bench_fixture(&mut group, "procs_funcs", "bench_parser_procs_funcs.abl");
    bench_fixture(&mut group, "datasets", "bench_parser_datasets.abl");
    bench_fixture(
        &mut group,
        "compiler_forms",
        "bench_parser_compiler_forms.abl",
    );
    bench_fixture(
        &mut group,
        "type_spellings",
        "bench_parser_type_spellings.abl",
    );
    bench_fixture(&mut group, "name_forms", "bench_parser_name_forms.abl");
    // Recognized-but-unmodelled forms (PUT / EXPORT / ENABLE / UPDATE / SET /
    // APPLY / WAIT-FOR …). No other bench_parser_* fixture contains any of
    // them, so without this target the skip + harvest path scores zero.
    bench_fixture(
        &mut group,
        "skipped_forms",
        "bench_parser_skipped_forms.abl",
    );

    // PROMPT-FOR / COPY-LOB / REPOSITION / CLEAR / ACCUMULATE / COLOR / GET /
    // CLOSE: head-parsed forms, kept out of the fixture above so that bench
    // keeps its input.
    bench_fixture(
        &mut group,
        "query_lob_forms",
        "bench_parser_query_lob_forms.abl",
    );

    bench_fixture(&mut group, "open_query", "bench_parser_open_query.abl");

    bench_pipeline_with_includes(
        &mut group,
        "pipeline_with_includes",
        "bench_preprocessor_pipeline.abl",
    );
    bench_pipeline_with_includes_in_memory(
        &mut group,
        "pipeline_with_includes_in_memory",
        "bench_preprocessor_pipeline.abl",
    );

    group.finish();
}

criterion_group!(benches, parser_benchmarks);
criterion_main!(benches);
