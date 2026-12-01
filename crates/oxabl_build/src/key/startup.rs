//! The files the startup program reads, as part of the environment.
//!
//! A worker hashes the startup program itself ([`super::Startup`]). The
//! includes it expands are known only to the refresh, so the plan adds them
//! here, after the refresh and before any key.

use std::path::Path;

use super::encode::{ENVIRONMENT_CONTEXT, Encoder, derive};
use super::environment::Environment;
use crate::graph::Scratch;
use crate::paths::PathMap;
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

/// Finds the startup program in the refreshed graph and lists it with its
/// closure. A `.p` the build does not track is unknown: its includes cannot
/// be hashed, and a key that ignores them could be wrong. R-code reads none.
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
    let Some(id) = outcome.id_of(&canonical) else {
        if !startup.path.to_ascii_lowercase().ends_with(".r") {
            reads.unknown.push(format!(
                "startup-untracked: {} is not a source file of the workspace, so the files it includes cannot be hashed",
                startup.path
            ));
        }
        return reads;
    };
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
