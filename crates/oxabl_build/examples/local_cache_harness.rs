//! Times the local cache: store, batch fetch and eviction of N entries.
//!
//! `cargo run --release -p oxabl_build --example local_cache_harness -- <dir> <n> [r-bytes] [xref-bytes] [scenario]`
//!
//! `<dir>` must not exist. The harness writes the outputs, the cache and the
//! stages below it and leaves them for inspection.
//!
//! The scenario `all` (the default) stores, fetches and stores one set over and under the
//! limit. The scenario `evict` times eviction alone: an uploader that stores nothing still
//! evicts when it finishes, so the time has no `syncfs` in it. The scenario `fill` only
//! stores. The scenario `evict:<percent>` takes the cache that `fill` made, which must hold
//! `<n>` sets, and evicts once with a limit of that share of its total, so that a tool can
//! time one eviction in a process of its own.

use std::fs;
use std::path::{Path, PathBuf};
use std::time::Instant;

use oxabl_build::cache::LocalCache;
use oxabl_build::cache::seam::{
    ArtifactCache, ArtifactFileRef, ArtifactPath, ArtifactSetRef, CompileKey, FetchOutcome,
    FetchRequest, StoreOutcome,
};

fn bytes_of(seed: u64, size: usize) -> Vec<u8> {
    let mut state = seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1;
    (0..size)
        .map(|_| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state.to_le_bytes()[0]
        })
        .collect()
}

fn file(out: &Path, path: &str, bytes: &[u8]) -> ArtifactFileRef {
    let disk_path = out.join(path);
    fs::create_dir_all(disk_path.parent().expect("a parent")).expect("create the output dir");
    fs::write(&disk_path, bytes).expect("write an output");
    ArtifactFileRef {
        path: ArtifactPath(path.to_string()),
        disk_path,
        size: bytes.len() as u64,
        blake3: *blake3::hash(bytes).as_bytes(),
    }
}

fn set(out: &Path, at: u64, r_bytes: usize, xref_bytes: usize) -> ArtifactSetRef {
    let key = CompileKey(*blake3::hash(&at.to_le_bytes()).as_bytes());
    let group = at % 64;
    ArtifactSetRef {
        key,
        files: vec![
            file(
                out,
                &format!("r/app/g{group}/u{at}.r"),
                &bytes_of(at, r_bytes),
            ),
            file(
                out,
                &format!("xref/app/g{group}/u{at}.xref"),
                &bytes_of(at ^ 0xFF, xref_bytes),
            ),
        ],
    }
}

fn store(cache: &LocalCache, sets: &[ArtifactSetRef]) -> (f64, usize) {
    let started = Instant::now();
    let mut uploader = cache.uploader();
    for set in sets {
        uploader.push(set.clone());
    }
    let done = uploader.finish();
    let stored = done
        .iter()
        .filter(|(_, outcome)| *outcome == StoreOutcome::Stored)
        .count();
    (started.elapsed().as_secs_f64() * 1e3, stored)
}

fn fetch(cache: &LocalCache, sets: &[ArtifactSetRef], stage: &Path) -> (f64, usize) {
    let requests = sets
        .iter()
        .map(|set| FetchRequest {
            key: set.key,
            expect: set.files.iter().map(|file| file.path.clone()).collect(),
        })
        .collect();
    let started = Instant::now();
    let mut installed = 0;
    cache.fetch(requests, stage, &mut |outcome| {
        if matches!(outcome, FetchOutcome::Installed { .. }) {
            installed += 1;
        }
    });
    (started.elapsed().as_secs_f64() * 1e3, installed)
}

/// The number of entry directories of the cache, counted from outside.
fn entry_count(cache_dir: &Path) -> usize {
    let Ok(groups) = fs::read_dir(cache_dir.join("v1/entries")) else {
        return 0;
    };
    groups
        .flatten()
        .filter_map(|group| fs::read_dir(group.path()).ok())
        .map(|inside| inside.count())
        .sum()
}

/// One eviction with `limit` and no store: the time and, when `count` is set, the entries it
/// left. A tool that times the whole process sets `count` to false.
fn evict(cache_dir: &Path, limit: u64, label: &str, count: bool) {
    let cache = LocalCache::open(cache_dir, limit).expect("open the cache");
    let started = Instant::now();
    cache.uploader().finish();
    let ms = started.elapsed().as_secs_f64() * 1e3;
    match count {
        true => println!(
            "{label}: {} entries left, {ms:.1} ms",
            entry_count(cache_dir)
        ),
        false => println!("{label}: {ms:.1} ms"),
    }
}

fn evictions(cache_dir: &Path, total: u64) {
    evict(cache_dir, total, "evict, under the limit", true);
    evict(
        cache_dir,
        total / 100 * 95,
        "evict to 85.5% of the total",
        true,
    );
    evict(cache_dir, total / 2, "evict to 45% of the total", true);
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let dir = PathBuf::from(args.get(1).expect("a directory"));
    let n: u64 = args.get(2).expect("a count").parse().expect("a number");
    let r_bytes: usize = args.get(3).map_or(12_000, |v| v.parse().expect("a size"));
    let xref_bytes: usize = args.get(4).map_or(4_000, |v| v.parse().expect("a size"));
    let scenario = args.get(5).map_or("all", String::as_str);
    let one = scenario.strip_prefix("evict:");
    let known = ["all", "evict", "fill"].contains(&scenario) || one.is_some();
    assert!(known, "scenario {scenario}");
    if let Some(percent) = one {
        let percent: u64 = percent.parse().expect("a percent");
        let total = n * (r_bytes + xref_bytes) as u64;
        evict(&dir.join("cache"), total / 100 * percent, "evict", false);
        return;
    }
    assert!(!dir.exists(), "{} exists", dir.display());
    let out = dir.join("out");
    let cache_dir = dir.join("cache");

    let started = Instant::now();
    let sets: Vec<ArtifactSetRef> = (0..n)
        .map(|at| set(&out, at, r_bytes, xref_bytes))
        .collect();
    println!(
        "outputs: {n} sets in {:.0} ms",
        started.elapsed().as_secs_f64() * 1e3
    );

    let cache = LocalCache::open(&cache_dir, u64::MAX).expect("open the cache");
    let (ms, stored) = store(&cache, &sets);
    println!("store: {stored} stored in {ms:.0} ms");
    if scenario == "fill" {
        return;
    }
    let (ms, stored) = store(&cache, &sets);
    println!("store again: {stored} stored in {ms:.0} ms (all present)");

    for round in 0..2 {
        let stage = dir.join(format!("stage-{round}"));
        fs::create_dir_all(&stage).expect("create the stage");
        let (ms, installed) = fetch(&cache, &sets, &stage);
        println!("fetch {round}: {installed} installed in {ms:.0} ms");
    }
    let one = &sets[..1];
    let stage = dir.join("stage-one");
    fs::create_dir_all(&stage).expect("create the stage");
    let (ms, installed) = fetch(&cache, one, &stage);
    println!("fetch one: {installed} installed in {ms:.2} ms");
    let started = Instant::now();
    for _ in 0..200 {
        fetch(&cache, one, &stage);
    }
    println!(
        "fetch one, mean of 200: {:.3} ms",
        started.elapsed().as_secs_f64() * 1e3 / 200.0
    );

    let total = n * (r_bytes + xref_bytes) as u64;
    if scenario == "evict" {
        evictions(&cache_dir, total);
        return;
    }
    let small = LocalCache::open(&cache_dir, total / 2).expect("open the cache");
    let extra = vec![set(&out, n, r_bytes, xref_bytes)];
    let (ms, stored) = store(&small, &extra);
    println!("store one over the limit (evicts to 45%): {stored} stored in {ms:.0} ms");
    let extra = vec![set(&out, n + 1, r_bytes, xref_bytes)];
    let (ms, stored) = store(&small, &extra);
    println!("store one under the limit: {stored} stored in {ms:.1} ms");
}
