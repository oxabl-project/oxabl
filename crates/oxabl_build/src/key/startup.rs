//! The files the startup program reads, as part of the environment.
//!
//! A worker hashes the startup program itself ([`super::Startup`]). The
//! includes it expands are known only to the refresh, so the plan adds them
//! here, after the refresh and before any key.

use std::path::Path;

use sha2::{Digest, Sha256};

use super::digest::FileDigest;
use super::encode::{ENVIRONMENT_CONTEXT, Encoder, derive};
use super::environment::Environment;
use crate::graph::Scratch;
use crate::kinds::EdgeKind;
use crate::paths::PathMap;
use crate::paths::windows::is_library_or_absolute;
use crate::refresh::{Content, Outcome};

/// The startup program and the files it reads, each with its BLAKE3 hash.
#[derive(Debug, Default)]
pub struct StartupReads {
    /// Canonical paths, sorted, with the hash of their bytes.
    pub files: Vec<(String, [u8; 32])>,
    /// Why keys cannot rest on the environment.
    pub unknown: Vec<String>,
}

impl StartupReads {
    /// The identity of `environment` with these files in it. With no startup
    /// program it is `identity` itself, so no key of another project moves.
    pub fn fold(&self, identity: blake3::Hash) -> blake3::Hash {
        if self.files.is_empty() {
            return identity;
        }
        let mut e = Encoder::new();
        e.section("environment").hash(&identity);
        e.section("startup-reads").u64(self.files.len() as u64);
        for (path, hash) in &self.files {
            e.str(path).bytes(hash);
        }
        derive(ENVIRONMENT_CONTEXT, &e.finish())
    }

    /// The fields the stored environment record shows.
    pub fn record_fields(&self) -> Vec<(String, String)> {
        self.files
            .iter()
            .map(|(path, hash)| {
                (
                    format!("startup reads: {path}"),
                    blake3::Hash::from_bytes(*hash).to_hex().to_string(),
                )
            })
            .collect()
    }
}

/// What the plan reads of the startup program on the host: its size and
/// SHA-256, `None` when no file of that canonical path is below the root.
fn host_digest(paths: &PathMap, canonical: &str) -> Option<Result<(u64, String), String>> {
    if is_library_or_absolute(canonical) {
        return None;
    }
    let file = paths.absolute(canonical);
    if !file.is_file() {
        return None;
    }
    Some(match std::fs::read(&file) {
        Ok(bytes) => Ok((bytes.len() as u64, format!("{:x}", Sha256::digest(&bytes)))),
        Err(error) => Err(error.to_string()),
    })
}

/// Why the plan cannot see everything the startup program runs, or `None`.
/// The analysis covers the program with its includes expanded: a `RUN` of a
/// program file (a literal that resolved, one that did not, or a computed
/// one) runs a program that the key does not hold, and a program that oxabl
/// could not read whole may hide such a `RUN`.
fn hidden_runs(outcome: &Outcome, id: u32) -> Option<&'static str> {
    let Some(analysis) = outcome.analyses.get(id) else {
        return Some("has no analysis, so what it runs is unknown");
    };
    let run = |kind: EdgeKind| matches!(kind, EdgeKind::Program | EdgeKind::ConditionalProgram);
    if analysis.edges.iter().any(|edge| run(edge.kind))
        || analysis.unresolved.iter().any(|row| run(row.kind))
    {
        return Some("runs a program file, which the key does not hold and whose r-code may run");
    }
    (!analysis.completeness.is_empty())
        .then_some("is not read whole by oxabl, so a program it runs may be hidden")
}

/// Says why the key cannot rest on the bytes the worker ran, or `None`: the
/// worker's SHA-256 must be the SHA-256 of the file the plan hashes.
fn changed_since_the_worker_read(
    paths: &PathMap,
    canonical: &str,
    environment: &Environment,
) -> Option<String> {
    let startup = environment.startup.as_ref()?;
    let host = host_digest(paths, canonical)?;
    let (size, sha256) = match host {
        Ok(digest) => digest,
        Err(error) => {
            return Some(format!("unreadable-startup-read: {canonical}: {error}"));
        }
    };
    match &startup.digest {
        FileDigest::File {
            size: worker_size,
            sha256: worker_sha256,
        } if *worker_size == size && *worker_sha256 == sha256 => None,
        _ => Some(format!(
            "startup-changed: {canonical} is not the file the worker ran, so the files it includes may not be the ones the key holds"
        )),
    }
}

/// Finds the startup program in the refreshed graph and lists it with its
/// closure. A `.p` the build does not track is unknown: its includes cannot
/// be hashed, and a key that ignores them could be wrong. So is a `.p` that
/// has a `RUN` of a program file (see [`hidden_runs`]). R-code reads no
/// include, and the key does not follow what it runs. A file that changed between the worker's read and the plan's is
/// unknown too.
pub fn reads(outcome: &Outcome, paths: &PathMap, environment: &Environment) -> StartupReads {
    let Some(startup) = &environment.startup else {
        return StartupReads::default();
    };
    let written = Path::new(&startup.path);
    let canonical = match written.is_absolute() {
        true => paths.canonical(written),
        false => paths.canonical(&paths.root().join(written)),
    };
    let mut reads = StartupReads::default();
    reads.unknown.extend(changed_since_the_worker_read(
        paths,
        &canonical,
        environment,
    ));
    let Some(id) = outcome.id_of(&canonical) else {
        if !startup.path.to_ascii_lowercase().ends_with(".r") {
            reads.unknown.push(format!(
                "startup-untracked: {} is not a source file of the workspace, so the files it includes cannot be hashed",
                startup.path
            ));
        }
        return reads;
    };
    if let Some(why) = hidden_runs(outcome, id) {
        reads
            .unknown
            .push(format!("startup-untracked: {} {why}", startup.path));
    }
    let mut scratch = Scratch::new(outcome.names.len());
    let mut ids = outcome.after.closure(id, &mut scratch);
    ids.push(id);
    ids.sort_unstable_by(|a, b| outcome.name(*a).cmp(outcome.name(*b)));
    for id in ids {
        match outcome.content_of(id) {
            Content::Hash(hash) => reads.files.push((outcome.name(id).to_string(), hash)),
            _ => reads
                .unknown
                .push(format!("unreadable-startup-read: {}", outcome.name(id))),
        }
    }
    reads
}
