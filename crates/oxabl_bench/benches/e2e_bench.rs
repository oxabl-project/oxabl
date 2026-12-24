//! End-to-end runs of the pipeline, as the command line and the language
//! server call it. Every file is in an in-memory file system, so no bench is
//! dominated by system calls.
//!
//! - `check/file`: `oxabl check` of `resources/lsp_bench.p` with its includes:
//!   the lint run and then the format check, the calls of `CheckPass`, on a
//!   new pipeline (an empty cross-file index), as each `oxabl check` starts.
//! - `check/identity_root`: a root of about 100 KB that expands to itself (the
//!   parser fixtures with no directive), so the analysis and the format check
//!   share one lex and one parse.
//! - `check/workspace`: the same over the 300 roots of the generated `ci`
//!   workspace (`oxabl_bench::generate`), with one pipeline for the walk. The
//!   roots have no finding and no drift.
//! - `check/workspace_include_findings`: the same workspace with 100 unused
//!   variables in each hot include, so each root that reads one folds the
//!   findings of the include (`IncludeRows` in `oxabl_analyze`).
//! - `check/include_findings_repeated`: one root that includes a file of 100
//!   unused variables in each of 60 procedures, so 100 rows have 60 expansions
//!   each and the fold of include findings is a large share of the run.
//! - `producers/scan`: the scan for `NEW SHARED` producers, as the first
//!   `SHARED` question of a run makes it, over 600 files of six kinds
//!   (`fixtures::shared_producers`): written definitions, one with a `TRIGGERS`
//!   phrase, a file of an include, consumers, classes and files not read.
//! - `format/file_end_to_end`: `FormatPipeline::format` from the source text
//!   of `lsp_bench.p`, as `oxabl format` and Format Document call it.
//! - `apimodel/workspace`: the API model of the generated `ci` workspace, on
//!   one thread so that the measured work does not depend on the machine.
//! - `navigation/definitions`: one go to definition request on `lsp_bench.p`:
//!   the expansion, the navigation analysis and the definitions of one name.
//! - `navigation/links`: one document links request on the generated root with
//!   the most includes, whose `RUN` targets and classes the index resolves.
//!
//! Each bench reports the allocations of one iteration (see `oxabl_bench::bench`).

use std::path::{Path, PathBuf};

use criterion::{Criterion, criterion_group, criterion_main};
use oxabl_apimodel::{Input, build};
use oxabl_bench::alloc::Counting;
use oxabl_bench::generate::{GenFile, Knobs, Preset, generate};
use oxabl_bench::{bench, fixtures};
use oxabl_pipeline::{
    FormatPipeline, IncluderPools, LazyRawUnit, LintPipeline, PipelineConfig, SharedFacts,
};
use oxabl_workspace::{FileSystem, InMemoryFileSystem};

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// What `CheckPass::root` does with one root: lint, then the format check.
/// Returns the findings, with those in its includes, and whether the file
/// drifted.
fn check_root(
    lint: &LintPipeline<'_>,
    format: &FormatPipeline,
    path: &Path,
    source: &str,
) -> (usize, bool) {
    let raw = LazyRawUnit::new(source);
    let result = lint.with_file(path).run_with_unit(&raw).0;
    assert!(result.failure().is_none(), "{}", path.display());
    let outcome = format.format_lazy(&raw);
    assert!(
        outcome.not_formatted().is_none(),
        "{} formats",
        path.display()
    );
    let findings = result.all().count() + result.include_origin().len();
    (findings, outcome.changed())
}

fn check_walk(
    config: &PipelineConfig,
    fs: &dyn FileSystem,
    format: &FormatPipeline,
    roots: &[(PathBuf, String)],
) -> usize {
    let paths: Vec<PathBuf> = roots.iter().map(|(path, _)| path.clone()).collect();
    let producers = LintPipeline::new(config, fs).deferred_producers(&paths, 1);
    let lint = LintPipeline::new(config, fs).with_deferred_producers(&producers);
    roots
        .iter()
        .map(|(path, source)| check_root(&lint, format, path, source).0)
        .sum()
}

/// The files of a generated workspace in memory.
struct Generated {
    fs: InMemoryFileSystem,
    config: PipelineConfig,
    roots: Vec<(PathBuf, String)>,
    includes: Vec<(PathBuf, String)>,
}

/// A workspace that is small enough to check with the strict rules in a bench.
fn strict_workspace(dir: &Path) -> Generated {
    let workspace = generate(&Knobs {
        programs: 10,
        classes: 2,
        ..Preset::Ci.knobs()
    });
    let (fs, mut config) = fixtures::in_memory(&workspace, dir);
    config.lint_severities.base_mut().enable_group("strict");
    let text = |file: &GenFile| (dir.join(&file.path), file.text.clone());
    let roots = workspace.roots().map(text).collect();
    let includes: Vec<(PathBuf, String)> = workspace
        .files
        .iter()
        .filter(|file| file.path.ends_with(".i"))
        .map(text)
        .collect();
    assert!(!includes.is_empty());
    Generated {
        fs,
        config,
        roots,
        includes,
    }
}

/// What `oxabl check` of a directory does with the strict rules: each root with
/// the facts shared between them, then each include file alone, judged against
/// its includers. The includer analysis runs on a thread of its own, which
/// CodSpeed does not count.
fn check_strict(dir: &Path, workspace: &Generated, format: &FormatPipeline) -> usize {
    let Generated {
        fs,
        config,
        roots,
        includes,
    } = workspace;
    let paths: Vec<PathBuf> = roots.iter().map(|(path, _)| path.clone()).collect();
    let fragments: Vec<PathBuf> = includes.iter().map(|(path, _)| path.clone()).collect();
    let producers = LintPipeline::new(config, fs).deferred_producers(&paths, 1);
    let facts = SharedFacts::default();
    let pipeline = || {
        LintPipeline::new(config, fs)
            .with_deferred_producers(&producers)
            .with_shared_facts(&facts)
    };
    let lint = pipeline();
    let in_roots: usize = roots
        .iter()
        .map(|(path, source)| check_root(&lint, format, path, source).0)
        .sum();
    let pools = IncluderPools::new(
        &paths,
        &fragments,
        1,
        Some(dir.to_path_buf()),
        &[],
        pipeline,
    );
    pools.prepare();
    let in_includes: usize = includes
        .iter()
        .map(|(path, source)| {
            let result = lint.with_file(path).run_context_free(source);
            let result = pools.judge(path, result);
            assert!(result.failure().is_none(), "{}", path.display());
            result.all().count()
        })
        .sum();
    in_roots + in_includes
}

/// The parser fixtures that expand to themselves and format, repeated, as one
/// root of about 100 KB with no include and no directive: the root that the
/// raw unit serves, so `oxabl check` lexes and parses it once.
fn identity_root() -> (InMemoryFileSystem, PipelineConfig, PathBuf, String) {
    let fs = InMemoryFileSystem::new();
    let config = PipelineConfig::default();
    let path = PathBuf::from("/bench/identity.p");
    let format = FormatPipeline::new(config.style.clone());
    let lint = LintPipeline::new(&config, &fs);
    let mut source = String::new();
    for name in fixtures::MIXED_PARTS {
        let part = fixtures::resource(name);
        let identity = lint
            .with_file(&path)
            .expand(&part)
            .expanded()
            .is_some_and(|expanded| expanded.is_identity());
        if identity && format.format(&part).not_formatted().is_none() {
            source.push_str(&part);
        }
    }
    let source = source.repeat(4);
    assert!(
        source.len() > 50_000,
        "{} bytes of identity fixtures",
        source.len()
    );
    // Each part is an identity root, but the bench runs the joined text: it
    // must be one too, and the analysis must make the unit for it, or the
    // bench would measure the old path.
    assert!(
        lint.with_file(&path)
            .expand(&source)
            .expanded()
            .is_some_and(|expanded| expanded.is_identity()),
        "the joined fixtures expand to themselves"
    );
    let raw = LazyRawUnit::new(&source);
    let result = lint.with_file(&path).run_with_unit(&raw).0;
    assert!(result.failure().is_none(), "the joined fixtures analyse");
    assert!(
        matches!(raw.made(), Some(Ok(_))),
        "the analysis makes the unit of the joined fixtures"
    );
    (fs, config, path, source)
}

fn bench_check_and_format(c: &mut Criterion) {
    let (fs, config, path, source) = fixtures::lsp_bench();
    let format = FormatPipeline::new(config.style.clone());
    let one = [(path.clone(), source.clone())];

    let mut group = c.benchmark_group("check");
    group.sample_size(10);
    bench(&mut group, "check", "file", || {
        check_walk(&config, &fs, &format, &one)
    });

    let (id_fs, id_config, id_path, id_source) = identity_root();
    let id_format = FormatPipeline::new(id_config.style.clone());
    let id_root = [(id_path, id_source)];
    bench(&mut group, "check", "identity_root", || {
        check_walk(&id_config, &id_fs, &id_format, &id_root)
    });

    for (name, include_findings) in [("workspace", 0), ("workspace_include_findings", 100)] {
        let knobs = Knobs {
            include_findings,
            ..Preset::Ci.knobs()
        };
        let workspace = generate(&knobs);
        let dir = Path::new("/gen");
        let (ws_fs, ws_config) = fixtures::in_memory(&workspace, dir);
        let roots: Vec<(PathBuf, String)> = workspace
            .roots()
            .map(|root| (dir.join(&root.path), root.text.clone()))
            .collect();
        assert_eq!(roots.len(), 300);
        let ws_format = FormatPipeline::new(ws_config.style.clone());
        let findings = check_walk(&ws_config, &ws_fs, &ws_format, &roots);
        // The clean workspace has none; the other has one row for each finding
        // of a hot include in each root that reads it.
        assert_eq!(
            findings == 0,
            include_findings == 0,
            "{name}: {findings} findings"
        );
        bench(&mut group, "check", name, || {
            check_walk(&ws_config, &ws_fs, &ws_format, &roots)
        });
    }

    let dir = Path::new("/gen");
    let strict = strict_workspace(dir);
    let strict_format = FormatPipeline::new(strict.config.style.clone());
    assert!(check_strict(dir, &strict, &strict_format) > 0);
    bench(&mut group, "check", "workspace_strict", || {
        check_strict(dir, &strict, &strict_format)
    });

    let (rep_fs, rep_config, rep_path, rep_source) = fixtures::repeated_include(60, 100);
    let rep = [(rep_path, rep_source)];
    assert_eq!(
        check_walk(&rep_config, &rep_fs, &format, &rep),
        100,
        "one row for each unused variable"
    );
    bench(&mut group, "check", "include_findings_repeated", || {
        check_walk(&rep_config, &rep_fs, &format, &rep)
    });
    group.finish();

    let mut group = c.benchmark_group("format");
    group.sample_size(10);
    bench(&mut group, "format", "file_end_to_end", || {
        format.format(&source).changed()
    });
    group.finish();
}

fn bench_producer_scan(c: &mut Criterion) {
    let mut group = c.benchmark_group("producers");
    group.sample_size(10);
    let (fs, config, paths) = fixtures::shared_producers(600);
    let scan = || LintPipeline::new(&config, &fs).shared_producers(&paths);
    let map = scan();
    // 100 files of each of two written kinds, and 100 of an include.
    assert_eq!(
        map.producers_of(&oxabl_semantic::IndexName::new("sp-trig1")),
        [PathBuf::from("/sp/t1.p")]
    );
    assert_eq!(
        map.producers_of(&oxabl_semantic::IndexName::new("sp-included"))
            .len(),
        100
    );
    assert_eq!(map.len(), 100 * 2 + 100 + 2, "{map:?}");
    bench(&mut group, "producers", "scan", || scan().len());
    group.finish();
}

fn bench_navigation(c: &mut Criterion) {
    let mut group = c.benchmark_group("navigation");
    group.sample_size(10);

    let (fs, config, path, source) = fixtures::lsp_bench();
    // A use of a global variable near the end of the file.
    let offset = source.rfind("gv-count").expect("a use of gv-count") as u32;
    let none = |_| None;
    let definitions = || {
        let run = LintPipeline::new(&config, &fs);
        let handle = run.with_file(&path);
        let expansion = handle.expand(&source);
        let navigation = handle
            .navigation(&expansion, &none)
            .expect("lsp_bench.p preprocesses");
        navigation.definitions(&path, offset).len()
    };
    assert_eq!(definitions(), 1, "gv-count has one definition");
    bench(&mut group, "navigation", "definitions", definitions);

    let workspace = generate(&Preset::Ci.knobs());
    let dir = Path::new("/gen");
    let (ws_fs, ws_config) = fixtures::in_memory(&workspace, dir);
    let root = workspace
        .roots()
        .max_by_key(|root| root.includes.len())
        .expect("a root");
    let root_path = dir.join(&root.path);
    let links = || {
        let run = LintPipeline::new(&ws_config, &ws_fs);
        let handle = run.with_file(&root_path);
        let expansion = handle.expand(&root.text);
        let navigation = handle
            .navigation(&expansion, &none)
            .expect("the root preprocesses");
        navigation.links()
    };
    let found = links();
    let runs = root.text.matches("\nRUN app/").count();
    assert!(runs > 0, "the root runs other programs");
    assert!(
        found.len() >= root.includes.len() + runs,
        "{} links for {} includes and {runs} RUN statements",
        found.len(),
        root.includes.len()
    );
    bench(&mut group, "navigation", "links", || links().len());
    group.finish();
}

fn bench_api_model(c: &mut Criterion) {
    let dir = PathBuf::from("/model");
    let workspace = generate(&Preset::Ci.knobs());
    let (fs, config) = fixtures::in_memory(&workspace, &dir);
    let mut files: Vec<PathBuf> = workspace
        .files
        .iter()
        .map(|file| dir.join(&file.path))
        .filter(|path| {
            path.extension()
                .is_some_and(|e| ["p", "w", "cls", "i"].iter().any(|abl| e == *abl))
        })
        .collect();
    files.sort_unstable();
    let input = Input {
        root: &dir,
        files: &files,
        fs: &fs,
        include_paths: &config.include_paths,
        root_relative_paths: &[],
        predefined: &config.preprocessor,
        schema: &config.schema,
        case_insensitive_lookup: false,
        threads: 1,
        route_files: &[],
        route_conventions: &[],
    };
    let model = build(&input);
    assert_eq!(model.units.len(), files.len());
    assert!(!model.types.is_empty() && !model.programs.is_empty());
    let mut group = c.benchmark_group("apimodel");
    bench(&mut group, "apimodel", "workspace", || {
        build(&input).units.len()
    });
    group.finish();
}

criterion_group!(
    benches,
    bench_check_and_format,
    bench_producer_scan,
    bench_navigation,
    bench_api_model
);
criterion_main!(benches);
