//! The reads of the shipped built-in catalog (`docs/design/builtin-data-layout.md`, "Cost"):
//! the candidates of a name on a type, a type by its name, a member name to its id, the structure
//! checks of the first read and the decode of the blob with every check. The pairs are drawn from
//! the surfaces with a fixed seed, as the probe of the design did, so a run reads the same names
//! each time. One thread.

use criterion::{Criterion, black_box, criterion_group, criterion_main};
use oxabl_semantic::builtin::{BuiltinNameId, BuiltinTypeId, Catalog, shipped_bytes};

const PAIRS: usize = 2_000;
const SEED: u64 = 0x5EED_CA7A_1065_0001;

/// A xorshift generator: the same seed gives the same draws on every machine.
struct Draw(u64);

impl Draw {
    fn next(&mut self, below: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        usize::try_from(self.0 % u64::try_from(below).unwrap_or(u64::MAX)).unwrap_or(0)
    }
}

/// `PAIRS` (type, name) pairs: a type with a surface, and the name of one of its entries.
fn pairs(catalog: &Catalog<'_>) -> Vec<(BuiltinTypeId, BuiltinNameId)> {
    let types: Vec<BuiltinTypeId> = catalog
        .types()
        .filter(|&ty| !catalog.surface(ty).is_empty())
        .collect();
    let mut draw = Draw(SEED);
    let mut out = Vec::with_capacity(PAIRS);
    while out.len() < PAIRS {
        let ty = types[draw.next(types.len())];
        let surface = catalog.surface(ty);
        let position = u32::try_from(draw.next(surface.len() as usize)).unwrap_or(0);
        if let Some(member) = surface.get(position) {
            out.push((ty, catalog.member(member).name_id()));
        }
    }
    out
}

fn catalog_benchmarks(c: &mut Criterion) {
    let catalog = Catalog::shipped();
    let pairs = pairs(catalog);
    let names: Vec<String> = pairs
        .iter()
        .map(|&(_, name)| catalog.name_text(name).to_string())
        .collect();
    let types: Vec<String> = pairs
        .iter()
        .map(|&(ty, _)| catalog.ty(ty).name().to_string())
        .collect();
    let mut group = c.benchmark_group("builtin_catalog");
    group.bench_function("members_named", |b| {
        b.iter(|| {
            let mut found = 0u32;
            for &(ty, name) in &pairs {
                found += catalog.members_named(black_box(ty), black_box(name)).len();
            }
            black_box(found)
        })
    });
    group.bench_function("type_named", |b| {
        b.iter(|| {
            let mut found = 0u32;
            for name in &types {
                let (prefix, simple) = name.rsplit_once('.').unwrap_or(("", name));
                found += u32::from(
                    catalog
                        .type_named(black_box(prefix), black_box(simple))
                        .is_some(),
                );
            }
            black_box(found)
        })
    });
    group.bench_function("member_name", |b| {
        b.iter(|| {
            let mut found = 0u32;
            for name in &names {
                found += u32::from(catalog.member_name(black_box(name)).is_some());
            }
            black_box(found)
        })
    });
    // The checks that the first read of `Catalog::shipped()` runs: no pool and no column is read.
    group.bench_function("decode_trusted", |b| {
        b.iter(|| black_box(Catalog::decode_trusted(black_box(shipped_bytes())).is_some()))
    });
    group.bench_function("decode", |b| {
        b.iter(|| black_box(Catalog::decode(black_box(shipped_bytes())).is_some()))
    });
    group.finish();
}

criterion_group!(benches, catalog_benchmarks);
criterion_main!(benches);
