//! Per-pass benchmarks for `oxabl_semantic`.
//!
//! Splits the three passes (declare, resolve, check) plus the end-to-end
//! `analyze_file` wrapper into separate criterion groups so regressions in
//! any single pass are caught without aggregate numbers hiding them. See
//! plan §"Bench granularity" — the split is deliberate.

use criterion::{
    BenchmarkGroup, Criterion, Throughput, black_box, criterion_group, criterion_main,
};
use oxabl_common::FileId;
use oxabl_schema::Schema;

use oxabl_semantic::{
    AnalysisContext, SymbolFlags, WorkspaceIndex, analyze_file, check_pass, declare_pass,
    resolve_pass,
};

mod semantic_fixtures;
use semantic_fixtures::{Environment, Fixture, fixtures, parse_program};

fn bench_fixture_with(
    group: &mut BenchmarkGroup<'_, criterion::measurement::WallTime>,
    name: &str,
    source: &str,
    index: Option<&dyn WorkspaceIndex>,
) {
    let parsed = parse_program(source);
    let program = parsed.statements;
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::new(1), source, &schema, &parsed.pools);
    let ctx = match index {
        Some(index) => ctx.with_index(index),
        None => ctx,
    };
    if index.is_some() {
        // The fixture measures the surface walk only if the stub answers.
        let sem = analyze_file(program, &ctx);
        assert!(
            sem.symbols
                .iter()
                .any(|(_, s)| s.flags.contains(SymbolFlags::INHERITED)),
            "{name}: no member came from the index"
        );
    }

    group.throughput(Throughput::Bytes(source.len() as u64));

    // Declare pass in isolation.
    group.bench_function(format!("{name}/declare"), |b| {
        b.iter(|| {
            let (tree, symbols, diags, rev) = declare_pass(black_box(program), black_box(&ctx));
            black_box((tree, symbols, diags, rev));
        })
    });

    // Resolve pass — needs declare output. Pre-run declare once per sample
    // so the measurement captures resolve in isolation.
    group.bench_function(format!("{name}/resolve"), |b| {
        b.iter_batched(
            || declare_pass(program, &ctx),
            |(tree, mut symbols, _diags, rev)| {
                let (refs, types, rd, lookups) = resolve_pass(
                    black_box(program),
                    black_box(&ctx),
                    &tree,
                    &mut symbols,
                    rev,
                );
                black_box((tree, symbols, refs, types, rd, lookups));
            },
            criterion::BatchSize::SmallInput,
        )
    });

    // Check pass — needs declare + resolve output.
    group.bench_function(format!("{name}/check"), |b| {
        b.iter_batched(
            || {
                let (tree, mut symbols, _d, rev) = declare_pass(program, &ctx);
                let (refs, types, _rd, _lookups) =
                    resolve_pass(program, &ctx, &tree, &mut symbols, rev);
                (tree, symbols, refs, types)
            },
            |(tree, symbols, refs, mut types)| {
                let diags = check_pass(
                    black_box(program),
                    black_box(&ctx),
                    &tree,
                    &symbols,
                    &refs,
                    &mut types,
                );
                black_box((tree, symbols, refs, types, diags));
            },
            criterion::BatchSize::SmallInput,
        )
    });

    // End-to-end `analyze_file` — the user-visible entry point.
    group.bench_function(format!("{name}/analyze_file"), |b| {
        b.iter(|| {
            let sem = analyze_file(black_box(program), black_box(&ctx));
            black_box(sem);
        })
    });
}

fn semantic_benchmarks(c: &mut Criterion) {
    let mut group = c.benchmark_group("semantic");
    let all = fixtures();
    for fixture in all.iter().filter(|f| f.group == "semantic") {
        bench_fixture_with(
            &mut group,
            fixture.name,
            &fixture.source,
            fixture.environment.index(),
        );
        // A twin that the index does not serve would measure the unresolved names, not the
        // surface walk. `bench_fixture_with` checked that a member was inherited; this checks
        // that the index was the one that gave it.
        if let Environment::Twin(index) = &fixture.environment {
            assert!(
                index.member_calls() > 0,
                "{}: the index gave no member",
                fixture.name
            );
        }
    }
    group.finish();

    // Schema-loaded resolve bench: exercises the field-lookup hot path
    // (`Schema::get_by_id` + `Table::get_field` + synth-cache probe per
    // field access), which the `Schema::empty()` fixtures above never hit.
    let mut schema_group = c.benchmark_group("schema_resolve");
    for fixture in all.iter().filter(|f| f.group == "schema_resolve") {
        bench_schema_heavy(&mut schema_group, fixture);
    }
    schema_group.finish();
}

fn bench_schema_heavy(
    group: &mut BenchmarkGroup<'_, criterion::measurement::WallTime>,
    fixture: &Fixture,
) {
    let source = &fixture.source;
    let parsed = parse_program(source);
    let program = parsed.statements;

    let schema = oxabl_schema::test_support::schema_from_df(&semantic_fixtures::bench_df());
    let ctx = AnalysisContext::new(FileId::new(1), source, &schema, &parsed.pools);

    group.throughput(Throughput::Bytes(source.len() as u64));

    group.bench_function("schema_heavy/declare", |b| {
        b.iter(|| {
            let (tree, symbols, diags, rev) = declare_pass(black_box(program), black_box(&ctx));
            black_box((tree, symbols, diags, rev));
        })
    });

    group.bench_function("schema_heavy/resolve", |b| {
        b.iter_batched(
            || declare_pass(program, &ctx),
            |(tree, mut symbols, _diags, rev)| {
                let (refs, types, rd, lookups) = resolve_pass(
                    black_box(program),
                    black_box(&ctx),
                    &tree,
                    &mut symbols,
                    rev,
                );
                black_box((tree, symbols, refs, types, rd, lookups));
            },
            criterion::BatchSize::SmallInput,
        )
    });
}

criterion_group!(benches, semantic_benchmarks);
criterion_main!(benches);
