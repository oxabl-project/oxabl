//! What a unit past the work budget of `oxabl_nulls` costs: the lex, the parse, the flow
//! and scope analyses, and the solve until the budget ends it. `tests/budget.rs` checks
//! that these units come out Unknown.

#[path = "../tests/common/budget.rs"]
mod sources;

use criterion::{Criterion, black_box, criterion_group, criterion_main};
use sources::{analyse_fields, analyse_finds, fields, finds, run, wide};

fn bench_budget(c: &mut Criterion) {
    let wide = wide(250, 3000, true);
    let finds = finds(150, 4000);
    let fields = fields(120, 3000);
    let mut group = c.benchmark_group("nulls_budget");
    group.sample_size(10);
    group.bench_function("wide_loop", |b| b.iter(|| run(black_box(&wide))));
    group.bench_function("failed_finds", |b| {
        b.iter(|| analyse_finds(black_box(&finds)))
    });
    group.bench_function("fields", |b| b.iter(|| analyse_fields(black_box(&fields))));
    group.finish();
}

criterion_group!(benches, bench_budget);
criterion_main!(benches);
