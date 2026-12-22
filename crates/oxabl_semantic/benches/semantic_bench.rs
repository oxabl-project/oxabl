//! Per-pass benchmarks for `oxabl_semantic`.
//!
//! Splits the three passes (declare, resolve, check) plus the end-to-end
//! `analyze_file` wrapper into separate criterion groups so regressions in
//! any single pass are caught without aggregate numbers hiding them. See
//! plan §"Bench granularity" — the split is deliberate.

use criterion::{
    BenchmarkGroup, Criterion, Throughput, black_box, criterion_group, criterion_main,
};
use oxabl_ast::AccessModifier;
use oxabl_common::FileId;
use oxabl_schema::Schema;

use oxabl_semantic::{
    AnalysisContext, ClassDescriptor, ClassKind, ClassMembers, IndexAnswer, IndexName,
    IndexRevision, IndexedFileId, MemberDescriptor, MemberRecord, MemberType, SymbolFlags,
    SymbolKind, WorkspaceIndex, analyze_file, check_pass, declare_pass, inherited_records,
    resolve_pass,
};
use std::collections::HashMap;
use std::sync::Arc;

mod semantic_fixtures;
use semantic_fixtures::{Environment, Fixture, fixtures, parse_program};

fn bench_fixture_with(
    group: &mut BenchmarkGroup<'_, criterion::measurement::WallTime>,
    fixture: &Fixture,
) {
    let (name, source) = (fixture.name, fixture.source.as_str());
    let parsed = parse_program(source);
    let program = parsed.statements;
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::new(1), source, &schema, &parsed.pools);
    let ctx = match fixture.environment.index() {
        Some(index) => ctx.with_index(index),
        None => ctx,
    };
    if matches!(
        fixture.environment,
        Environment::Bench(_) | Environment::Twin(_)
    ) {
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

/// A chain of classes where each level declares temp-tables and buffers, and the
/// index that answers for it.
struct Chain(HashMap<String, (Option<String>, Vec<MemberDescriptor>)>);

impl Chain {
    fn new(levels: usize, per_level: usize) -> Self {
        let member = |name: String, kind, record| MemberDescriptor {
            name: IndexName::new(&name),
            params: None,
            kind,
            ty: MemberType::Untyped,
            access: AccessModifier::Protected,
            is_static: false,
            is_abstract: false,
            is_final: false,
            record,
        };
        let classes = (1..=levels).map(|level| {
            let members = (0..per_level).flat_map(|n| {
                let record = MemberRecord {
                    table: IndexName::new("customer"),
                    temp_table: false,
                };
                [
                    member(format!("tt{level}_{n}"), SymbolKind::TempTable, None),
                    member(format!("b{level}_{n}"), SymbolKind::Buffer, Some(record)),
                ]
            });
            let parent = (level < levels).then(|| format!("pkg.l{}", level + 1));
            (format!("pkg.l{level}"), (parent, members.collect()))
        });
        Chain(classes.collect())
    }
}

impl WorkspaceIndex for Chain {
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        match self.0.get(name.as_atom().as_str()) {
            None => IndexAnswer::NotFound,
            Some((parent, _)) => IndexAnswer::Found(Arc::new(ClassDescriptor {
                name: name.clone(),
                members_complete: true,
                other_names: Vec::new(),
                is_abstract: false,
                file: IndexedFileId::new(1),
                kind: ClassKind::Class,
                inherits: parent.as_deref().map(IndexName::new),
                implements: Vec::new(),
                imports: Default::default(),
            })),
        }
    }

    fn class_members(&self, class: &IndexName) -> IndexAnswer<Arc<ClassMembers>> {
        match self.0.get(class.as_atom().as_str()) {
            None => IndexAnswer::NotFound,
            Some((_, members)) => IndexAnswer::Found(ClassMembers::shared(members.clone())),
        }
    }

    fn program(&self, _target: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }

    fn shared_producer(&self, _name: &IndexName) -> IndexAnswer<IndexedFileId> {
        IndexAnswer::NotFound
    }

    fn revision(&self) -> IndexRevision {
        IndexRevision::new(1)
    }
}

/// The records that a class inherits from a chain: the cost grows with the
/// members, not with their square.
fn bench_inherited_records(group: &mut BenchmarkGroup<'_, criterion::measurement::WallTime>) {
    let chain = Chain::new(5, 500);
    let source = "CLASS app.sub INHERITS pkg.l1:\nEND CLASS.\n";
    let parsed = parse_program(source);
    group.throughput(Throughput::Elements(5 * 500 * 2));
    group.bench_function("inherited_records/deep_chain", |b| {
        b.iter(|| inherited_records(black_box(parsed.statements), &parsed.pools, &chain))
    });
}

fn semantic_benchmarks(c: &mut Criterion) {
    let mut group = c.benchmark_group("semantic");
    let all = fixtures();
    for fixture in all.iter().filter(|f| f.group == "semantic") {
        bench_fixture_with(&mut group, fixture);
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
    bench_inherited_records(&mut group);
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
