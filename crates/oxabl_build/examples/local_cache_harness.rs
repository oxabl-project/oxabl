//! Times the local cache: store, batch fetch and eviction of N entries.
//!
//! `cargo run --release -p oxabl_build --example local_cache_harness -- <dir> <n> [r-bytes] [xref-bytes]`
//!
//! `<dir>` must not exist. The harness writes the outputs, the cache and the
//! stages below it and leaves them for inspection.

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

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let dir = PathBuf::from(args.get(1).expect("a directory"));
    let n: u64 = args.get(2).expect("a count").parse().expect("a number");
    let r_bytes: usize = args.get(3).map_or(12_000, |v| v.parse().expect("a size"));
    let xref_bytes: usize = args.get(4).map_or(4_000, |v| v.parse().expect("a size"));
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

    let total = n * (r_bytes + xref_bytes) as u64;
    let small = LocalCache::open(&cache_dir, total / 2).expect("open the cache");
    let extra = vec![set(&out, n, r_bytes, xref_bytes)];
    let (ms, stored) = store(&small, &extra);
    println!("store one over the limit (evicts to 45%): {stored} stored in {ms:.0} ms");
    let extra = vec![set(&out, n + 1, r_bytes, xref_bytes)];
    let (ms, stored) = store(&small, &extra);
    println!("store one under the limit: {stored} stored in {ms:.1} ms");
}
