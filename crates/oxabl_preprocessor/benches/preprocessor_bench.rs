use criterion::{Criterion, Throughput, black_box, criterion_group, criterion_main};
use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::{FileSystem, InMemoryFileSystem};
use std::fs;
use std::path::{Path, PathBuf};

/// Load a fixture file from the workspace `resources/` directory.
fn load_fixture(name: &str) -> String {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .unwrap()
        .parent()
        .unwrap()
        .join("resources")
        .join(name);
    fs::read_to_string(path).unwrap()
}

/// Bench the preprocessor on a self-contained fixture (no includes).
///
/// Driven by an empty in-memory FS so the measurement is preprocessor work
/// alone — no disk I/O and no include resolution.
fn bench_no_include(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    fixture: &str,
) {
    bench_no_include_tracking(group, name, fixture, false);
}

/// [`bench_no_include`] with the branch tracking of the language server on or
/// off.
fn bench_no_include_tracking(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    fixture: &str,
    track: bool,
) {
    let source = load_fixture(fixture);
    let fs = InMemoryFileSystem::new();
    let include_paths: Vec<PathBuf> = Vec::new();

    group.throughput(Throughput::Bytes(source.len() as u64));
    group.bench_function(name, |b| {
        b.iter(|| {
            let pp = Preprocessor::new(&fs as &dyn FileSystem, &include_paths)
                .with_branch_tracking(track);
            pp.process(FileId::new(1), black_box(&source))
        })
    });
}

/// Bench the preprocessor on a fixture that pulls in include files served
/// from an in-memory FS. Measures preprocessor work plus include resolution
/// against an in-memory map (no disk).
fn bench_isolation(group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>) {
    let source = load_fixture("bench_preprocessor_isolation.abl");

    let mut fs = InMemoryFileSystem::new();
    let inc_root = PathBuf::from("/inc");
    fs.insert(
        inc_root.join("shared/header.i"),
        "/* shared header */\n\
         &scoped-define HEADER-LOADED yes\n\
         define variable lv-header as character no-undo initial \"hdr\".\n",
    );
    fs.insert(
        inc_root.join("shared/types.i"),
        "/* shared types */\n\
         &scoped-define TYPE-COUNT 3\n\
         define variable lv-row as character no-undo.\n\
         define variable lv-total as integer no-undo.\n",
    );
    fs.insert(
        inc_root.join("shared/footer.i"),
        "/* shared footer */\n\
         &scoped-define FOOTER-LOADED yes\n\
         define variable lv-footer as character no-undo initial \"ftr\".\n",
    );
    let include_paths = vec![inc_root];

    group.throughput(Throughput::Bytes(source.len() as u64));
    group.bench_function("isolation", |b| {
        b.iter(|| {
            let pp = Preprocessor::new(&fs as &dyn FileSystem, &include_paths);
            pp.process(FileId::new(1), black_box(&source))
        })
    });
}

/// Bench include resolution against a deep PROPATH.
///
/// Configures 8 search dirs (`/inc0`..`/inc7`) with every include present only
/// in `/inc5`, so each `resolve_include` call iterates ~5 `exists()` misses
/// before the hit. This is the regression guard for the include-path feature:
/// it measures the cost of ordered path iteration + repeated `exists()` stats,
/// which is exactly what grows as users add PROPATH entries.
///
/// The in-memory FS makes each `exists()` a cheap `HashMap` lookup — the real
/// disk-stat cost of `RealFileSystem` is not modeled here. This bench's job is
/// to catch *algorithmic* regressions (e.g. accidental O(N²) path handling),
/// not disk latency. A future `resolve_include` result cache (keyed by name)
/// would cut repeat stats; none is added today (single-pass preprocessor).
fn bench_multi_path_resolution(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
) {
    let mut fs = InMemoryFileSystem::new();
    let hit_dir = PathBuf::from("/inc5");
    let mut source = String::new();
    for i in 0..6 {
        fs.insert(
            hit_dir.join(format!("mod{i}.i")),
            format!("define variable lv{i} as integer no-undo.\n"),
        );
        source.push_str(&format!("{{mod{i}.i}}\n"));
    }
    let include_paths: Vec<PathBuf> = (0..8).map(|i| PathBuf::from(format!("/inc{i}"))).collect();

    group.throughput(Throughput::Bytes(source.len() as u64));
    group.bench_function("multi_path_resolution", |b| {
        b.iter(|| {
            let pp = Preprocessor::new(&fs as &dyn FileSystem, &include_paths);
            pp.process(FileId::new(1), black_box(&source))
        })
    });
}

/// Branch tracking in a chain of includes that each pass many named arguments.
/// Its cost grows with the arguments, not with their square or the square of
/// the depth.
fn bench_include_arguments(
    group: &mut criterion::BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    (depth, arguments): (usize, usize),
    includer_unknown: bool,
) {
    let mut fs = InMemoryFileSystem::new();
    for level in 0..depth {
        let text = if level + 1 == depth {
            "&IF \"{&a0_0}\" = \"1\" &THEN\nA\n&ENDIF\n".to_string()
        } else {
            let arguments: String = (0..arguments)
                .map(|n| format!(" &a{}_{n}=1", level + 1))
                .collect();
            format!("{{f{}.i{arguments}}}\n", level + 1)
        };
        fs.insert(PathBuf::from(format!("/inc/f{level}.i")), text);
    }
    let source = "{f0.i}\n".repeat(2);
    let include_paths = vec![PathBuf::from("/inc")];
    group.throughput(Throughput::Elements((2 * depth * arguments) as u64));
    group.bench_function(name, |b| {
        b.iter(|| {
            Preprocessor::new(&fs as &dyn FileSystem, &include_paths)
                .with_branch_tracking(true)
                .with_includer_unknown(includer_unknown)
                .process(FileId::new(1), black_box(&source))
                .unwrap()
        })
    });
}

fn preprocessor_benchmarks(c: &mut Criterion) {
    let mut group = c.benchmark_group("preprocessor");

    bench_isolation(&mut group);
    bench_multi_path_resolution(&mut group);

    bench_no_include(
        &mut group,
        "micro/scoped_define",
        "bench_preprocessor_micro_scoped_define.abl",
    );
    bench_no_include(
        &mut group,
        "micro/var_substitution",
        "bench_preprocessor_micro_var_substitution.abl",
    );
    bench_no_include(
        &mut group,
        "micro/if_eval",
        "bench_preprocessor_micro_if_eval.abl",
    );
    // What the language server pays to dim inactive branches.
    bench_no_include_tracking(
        &mut group,
        "tracked/if_eval",
        "bench_preprocessor_micro_if_eval.abl",
        true,
    );
    bench_include_arguments(
        &mut group,
        "tracked/include_arguments_deep",
        (30, 200),
        false,
    );
    bench_include_arguments(
        &mut group,
        "tracked/include_arguments_wide",
        (10, 1500),
        true,
    );

    group.finish();
}

criterion_group!(benches, preprocessor_benchmarks);
criterion_main!(benches);
