//! The rows of the store, as the refresh and the planner see them.

use crate::kinds::{EdgeKind, ObservationKind};
use crate::signature::ClassSignature;

/// One edge of an analysed node. `name` is the class name that reached the
/// target, for class edges, and the include name as written, for include
/// edges, when the analysis knows it.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Edge {
    pub kind: EdgeKind,
    pub target: u32,
    pub name: Option<String>,
}

/// One reference that resolved to nothing usable.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Unresolved {
    pub kind: EdgeKind,
    pub name: String,
    pub reason: u8,
}

/// One thing an analysis observed: a path it read, found absent or listed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Observation {
    pub kind: ObservationKind,
    pub path: u32,
}

/// The state of one tracked path when the store last saw it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileRow {
    pub present: bool,
    pub size: u64,
    pub mtime_ns: i64,
    pub ctime_ns: i64,
    pub ino: u64,
    /// The high half of a 128-bit file id (NTFS, ReFS); 0 where the file id has 64 bits.
    pub ino_high: u64,
    pub dev: u64,
    pub hash: Option<[u8; 32]>,
    /// The token hash of the text (`oxabl_pipeline::tokens`); `None` for an absent
    /// file and for a text whose analysis may depend on more than its tokens.
    pub tokens: Option<[u8; 32]>,
    pub observed_ns: i64,
    pub changed_gen: u64,
    pub tracked_by: u8,
}

/// The hash of the running executable, with the stat it was taken at, so that
/// an unchanged executable is not read again.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BinaryRow {
    pub path: String,
    pub size: u64,
    pub mtime_ns: i64,
    pub ctime_ns: i64,
    pub ino: u64,
    pub ino_high: u64,
    pub dev: u64,
    pub observed_ns: i64,
    pub hash: [u8; 32],
}

/// The bytes of an encoded [`BinaryRow`] before its path: seven 8-byte fields and the hash.
const BINARY_FIXED: usize = 7 * 8 + 32;

impl BinaryRow {
    /// Seven 8-byte fields, the hash, then the path.
    pub fn encode(&self) -> Vec<u8> {
        let mut out = Vec::with_capacity(BINARY_FIXED + self.path.len());
        out.extend_from_slice(&self.size.to_le_bytes());
        out.extend_from_slice(&self.mtime_ns.to_le_bytes());
        out.extend_from_slice(&self.ctime_ns.to_le_bytes());
        out.extend_from_slice(&self.ino.to_le_bytes());
        out.extend_from_slice(&self.ino_high.to_le_bytes());
        out.extend_from_slice(&self.dev.to_le_bytes());
        out.extend_from_slice(&self.observed_ns.to_le_bytes());
        out.extend_from_slice(&self.hash);
        out.extend_from_slice(self.path.as_bytes());
        out
    }

    /// `None` for bytes that are not an encoded row.
    pub fn decode(bytes: &[u8]) -> Option<Self> {
        if bytes.len() < BINARY_FIXED {
            return None;
        }
        let word = |at: usize| <[u8; 8]>::try_from(&bytes[at..at + 8]).ok();
        Some(BinaryRow {
            size: u64::from_le_bytes(word(0)?),
            mtime_ns: i64::from_le_bytes(word(8)?),
            ctime_ns: i64::from_le_bytes(word(16)?),
            ino: u64::from_le_bytes(word(24)?),
            ino_high: u64::from_le_bytes(word(32)?),
            dev: u64::from_le_bytes(word(40)?),
            observed_ns: i64::from_le_bytes(word(48)?),
            hash: <[u8; 32]>::try_from(&bytes[56..BINARY_FIXED]).ok()?,
            path: String::from_utf8(bytes[BINARY_FIXED..].to_vec()).ok()?,
        })
    }
}

/// `tracked_by` bits.
pub mod tracked {
    /// A unit found by the walk.
    pub const UNIT: u8 = 1;
    /// A file an analysis read.
    pub const READ: u8 = 2;
    /// A path an analysis found absent.
    pub const ABSENT: u8 = 4;
    /// A file or an absent path of an observed closure.
    pub const OBSERVED: u8 = 8;
}

/// The files a compile of a unit read, as its cross-reference named them, the
/// paths that must stay absent so that each include resolves to the same
/// file, and the class sources the compile could read. Canonical paths,
/// sorted, without the unit itself.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ObservedClosure {
    pub files: Vec<String>,
    pub absent: Vec<String>,
    pub classes: Vec<String>,
}

/// A directory that a case-insensitive lookup listed.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ListingRow {
    pub mtime_ns: i64,
    pub ctime_ns: i64,
    pub ino: u64,
    pub ino_high: u64,
    pub observed_ns: i64,
    pub digest: [u8; 32],
    pub changed_gen: u64,
}

/// One place an unmodelled statement may name a class the analysis could not
/// attribute: the canonical path of the file that wrote the name and its 1-based
/// line and column.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct UnmodelledPlace {
    pub path: String,
    pub line: u32,
    pub column: u32,
}

/// What one analysis found, and what it depended on.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Analysis {
    pub analysed_gen: u64,
    pub content_hash: [u8; 32],
    pub completeness: Vec<u8>,
    pub unmodelled_sites: Vec<UnmodelledPlace>,
    pub edges: Vec<Edge>,
    pub unresolved: Vec<Unresolved>,
    pub observations: Vec<Observation>,
    /// Of a class source that preprocessed; `None` for every other file.
    pub signature: Option<ClassSignature>,
    /// The words of the signature text, encoded ([`super::encode_words`]); of
    /// each class that has a signature.
    pub signature_words: Option<Vec<u8>>,
}

/// An analysis as stored: the blobs, not yet decoded.
#[derive(Debug, Clone)]
pub struct StoredAnalysis {
    pub analysed_gen: u64,
    pub content_hash: [u8; 32],
    pub completeness: Vec<u8>,
    pub unmodelled_sites: Vec<u8>,
    pub edges: Vec<u8>,
    pub unresolved: Vec<u8>,
    pub observations: Vec<u8>,
    pub signature: Option<Vec<u8>>,
    pub signature_words: Option<Vec<u8>>,
}
