//! The warm, isolated measure of the reads of the shipped built-in catalog: `PAIRS` calls of one
//! read, inside `probe_catalog`, after one warm-up outside it, so callgrind can collect them
//! alone and divide by the count
//! (`docs/design/builtin-data-layout.md`, "Cost"). The pairs are those of `builtin_catalog_bench`:
//! the same seed and the same draws.
//!
//! ```text
//! valgrind --tool=callgrind --toggle-collect='*probe_catalog*' semantic-probe --catalog type_named
//! ```

use std::hint::black_box;
use std::process::ExitCode;

use oxabl_bench::alloc::measure;
use oxabl_semantic::builtin::{BuiltinMemberId, BuiltinNameId, BuiltinTypeId, Catalog};

/// The count of reads of one measure: the count of `builtin_catalog_bench`.
pub const PAIRS: usize = 2_000;
const SEED: u64 = 0x5EED_CA7A_1065_0001;

/// The reads that the probe can measure. `type_ref` reads the type of a member row, and
/// `params` reads each parameter of a member row: a row has about 1.4 of them, so the count of a
/// `params` measure is printed with it.
pub const READS: [&str; 5] = [
    "members_named",
    "type_named",
    "member_name",
    "type_ref",
    "params",
];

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

/// `PAIRS` (type, member row) pairs: a type with a surface, and one of its entries.
fn pairs(catalog: &Catalog<'_>) -> Vec<(BuiltinTypeId, BuiltinMemberId)> {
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
            out.push((ty, member));
        }
    }
    out
}

/// The inputs of every read, made before the measure.
struct Inputs {
    pairs: Vec<(BuiltinTypeId, BuiltinMemberId)>,
    names: Vec<(BuiltinTypeId, BuiltinNameId)>,
    name_texts: Vec<String>,
    type_names: Vec<(String, String)>,
}

fn inputs(catalog: &Catalog<'_>) -> Inputs {
    let pairs = pairs(catalog);
    let names = pairs
        .iter()
        .map(|&(ty, member)| (ty, catalog.member(member).name_id()))
        .collect::<Vec<_>>();
    let name_texts = names
        .iter()
        .map(|&(_, name)| catalog.name_text(name).to_string())
        .collect();
    let type_names = pairs
        .iter()
        .map(|&(ty, _)| {
            let name = catalog.ty(ty).name();
            let (prefix, simple) = name.rsplit_once('.').unwrap_or(("", name));
            (prefix.to_string(), simple.to_string())
        })
        .collect();
    Inputs {
        pairs,
        names,
        name_texts,
        type_names,
    }
}

/// Measure `PAIRS` calls of the read `read`, and print the count of calls and the allocations.
pub fn run(read: &str) -> ExitCode {
    if !READS.contains(&read) {
        eprintln!("semantic-probe: no catalog read named {read}");
        return ExitCode::from(2);
    }
    let catalog = Catalog::shipped();
    let inputs = inputs(catalog);
    // Once before the measure and outside `probe_catalog`, so the first read of the catalog and
    // the tables that a first lookup makes are not counted.
    black_box(reads(catalog, &inputs, read));
    let (calls, used) = measure(|| probe_catalog(catalog, &inputs, read));
    println!(
        "catalog {read} calls={calls} allocations={} bytes={}",
        used.allocations, used.bytes
    );
    ExitCode::SUCCESS
}

/// The measured reads: the count of calls.
#[inline(never)]
fn probe_catalog(catalog: &Catalog<'_>, inputs: &Inputs, read: &str) -> u32 {
    reads(catalog, inputs, read)
}

/// The reads of one measure: the count of calls.
fn reads(catalog: &Catalog<'_>, inputs: &Inputs, read: &str) -> u32 {
    let mut calls = 0u32;
    let mut found = 0u32;
    match read {
        "members_named" => {
            for &(ty, name) in &inputs.names {
                found += catalog.members_named(black_box(ty), black_box(name)).len();
                calls += 1;
            }
        }
        "type_named" => {
            for (prefix, simple) in &inputs.type_names {
                let id = catalog.type_named(black_box(prefix), black_box(simple));
                found += u32::from(id.is_some());
                calls += 1;
            }
        }
        "member_name" => {
            for text in &inputs.name_texts {
                found += u32::from(catalog.member_name(black_box(text)).is_some());
                calls += 1;
            }
        }
        "type_ref" => {
            for &(_, member) in &inputs.pairs {
                black_box(catalog.member(black_box(member)).ty());
                calls += 1;
            }
        }
        _ => {
            for &(_, member) in &inputs.pairs {
                for param in catalog.member(black_box(member)).params() {
                    black_box(param);
                    calls += 1;
                }
            }
        }
    }
    black_box(found);
    calls
}
