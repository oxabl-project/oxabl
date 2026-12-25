//! The compile key of one unit.

use super::encode::{Encoder, KEY_CONTEXT, derive};
use super::options::CompileSettings;
use crate::paths::propath::CompileMode;
use crate::store::{Components, SECTIONS};

/// Room for what is not the closure: the unit, the PROPATH and the settings.
const FIXED_BYTES: usize = 1024;

/// Where the environment identity sits among the sections.
pub const ENVIRONMENT_SECTION: usize = 3;

/// What a PROPATH entry contributes to the key besides its name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EntryDigest {
    /// A directory: its source files enter the key through the closure.
    Dir,
    /// A procedure library, by the lower-case hex SHA-256 of its bytes.
    Library(String),
    /// Nothing is there.
    Absent,
}

impl EntryDigest {
    /// The digest as the key encodes it.
    pub fn text(&self) -> String {
        match self {
            EntryDigest::Dir => "dir".to_string(),
            EntryDigest::Library(sha256) => format!("sha256:{sha256}"),
            EntryDigest::Absent => "absent".to_string(),
        }
    }
}

/// The hash a closure file is known by.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Algorithm {
    /// BLAKE3 of the bytes oxabl read.
    Blake3,
    /// SHA-256 of the bytes a worker read, for a file under `$DLC`.
    Sha256,
    /// The digest of the signature of a class that the unit only uses.
    Signature,
}

impl Algorithm {
    fn name(self) -> &'static str {
        match self {
            Algorithm::Blake3 => "blake3",
            Algorithm::Sha256 => "sha256",
            Algorithm::Signature => "signature",
        }
    }
}

/// One file of a closure.
#[derive(Debug, Clone, Copy)]
pub struct ClosureFile<'a> {
    pub path: &'a str,
    pub algorithm: Algorithm,
    pub hash: [u8; 32],
}

/// The files below one PROPATH entry, as a key holds them: their number and
/// one digest over their paths and hashes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TreePart<'a> {
    pub entry: &'a str,
    pub files: u64,
    pub digest: [u8; 32],
}

/// Where the closure of a key comes from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ClosureSource<'a> {
    /// The analysis of the source: section `closure`.
    Parsed,
    /// The files the compiler read at the last compile: section
    /// `observed-closure`, so the two kinds of key are never equal.
    Observed,
    /// Every file below the workspace entries of the PROPATH, for a unit that
    /// reaches encrypted source: section `propath-tree`.
    Tree(&'a [TreePart<'a>]),
    /// The files that `[build].encrypted_reads` names: section
    /// `declared-reads`.
    Declared,
}

/// Everything one compile key is made of. `closure` is sorted by path bytes.
pub struct Material<'a> {
    pub unit_path: &'a str,
    pub compile_name: &'a str,
    pub mode: CompileMode,
    pub unit_content: [u8; 32],
    pub closure: &'a [ClosureFile<'a>],
    pub source: ClosureSource<'a>,
    pub propath: &'a [(String, EntryDigest)],
    pub environment: blake3::Hash,
    /// The identity of the record of the environment, which the stored
    /// component of the environment holds; the key does not hold it.
    pub record: blake3::Hash,
    /// The encoded section `schema` or `schema-whole`.
    pub schema: &'a [u8],
    pub settings: &'a CompileSettings,
    pub worker: blake3::Hash,
}

/// The encoded sections of the key, one after the other, and where each ends.
/// One buffer of about the final size: this runs for every unit.
fn sections(material: &Material<'_>) -> (Vec<u8>, [usize; SECTIONS]) {
    let closure_bytes: usize = material
        .closure
        .iter()
        .map(|file| file.path.len() + file.algorithm.name().len() + 48)
        .sum();
    let mut bytes = Encoder::with_capacity(closure_bytes + FIXED_BYTES);
    let mut ends = [0; SECTIONS];
    // The mode changes what the output name is, which the key does not hold,
    // so a unit that compiles from its own directory has a section of its own.
    let unit_name = match material.mode {
        CompileMode::Propath => "unit",
        CompileMode::OwnDirectory => "unit-own-directory",
    };
    bytes
        .section(unit_name)
        .str(material.unit_path)
        .str(material.compile_name)
        .hash(&blake3::Hash::from_bytes(material.unit_content));
    ends[0] = bytes.len();
    let name = match material.source {
        ClosureSource::Parsed => "closure",
        ClosureSource::Observed => "observed-closure",
        ClosureSource::Tree(_) => "propath-tree",
        ClosureSource::Declared => "declared-reads",
    };
    bytes.section(name).u64(material.closure.len() as u64);
    for file in material.closure {
        bytes
            .str(file.path)
            .str(file.algorithm.name())
            .hash(&blake3::Hash::from_bytes(file.hash));
    }
    if let ClosureSource::Tree(parts) = material.source {
        bytes.u64(parts.len() as u64);
        for part in parts {
            bytes
                .str(part.entry)
                .u64(part.files)
                .hash(&blake3::Hash::from_bytes(part.digest));
        }
    }
    ends[1] = bytes.len();
    bytes.section("propath").u64(material.propath.len() as u64);
    for (entry, digest) in material.propath {
        bytes.str(entry).str(&digest.text());
    }
    ends[2] = bytes.len();
    bytes.section("environment").hash(&material.environment);
    ends[3] = bytes.len();
    let pairs = material.settings.pairs();
    bytes.section("options").u64(pairs.len() as u64);
    for (name, value) in pairs {
        bytes.str(name).str(value);
    }
    ends[4] = bytes.len();
    let outputs = material.settings.outputs();
    bytes.section("outputs").u64(outputs.len() as u64);
    for kind in outputs {
        bytes.str(kind);
    }
    ends[5] = bytes.len();
    bytes.raw(material.schema);
    ends[6] = bytes.len();
    bytes.section("worker").hash(&material.worker);
    ends[7] = bytes.len();
    (bytes.finish(), ends)
}

/// The compile key of `material`, and the digest of each of its sections,
/// which the planner compares to name what changed. The component of the
/// environment is the identity of its record, which names the record.
pub fn identity(material: &Material<'_>) -> (blake3::Hash, Components) {
    let (bytes, ends) = sections(material);
    let mut digests = [[0u8; 32]; SECTIONS];
    let mut start = 0;
    for (digest, end) in digests.iter_mut().zip(ends) {
        *digest = *blake3::hash(&bytes[start..end]).as_bytes();
        start = end;
    }
    assert_eq!(start, bytes.len());
    digests[ENVIRONMENT_SECTION] = *material.record.as_bytes();
    (derive(KEY_CONTEXT, &bytes), digests)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Stores keep these bytes: a change rebuilds every unit, so it needs a
    /// new `KEY_CONTEXT` on purpose.
    #[test]
    fn the_key_and_the_section_digests_of_a_material_are_stable() {
        let closure = [
            ClosureFile {
                path: "inc/a.i",
                algorithm: Algorithm::Blake3,
                hash: [1; 32],
            },
            ClosureFile {
                path: "src/cls/b.cls",
                algorithm: Algorithm::Signature,
                hash: [2; 32],
            },
        ];
        let tree = [TreePart {
            entry: "src",
            files: 2,
            digest: [3; 32],
        }];
        let propath = [
            ("src".to_string(), EntryDigest::Dir),
            ("lib.pl".to_string(), EntryDigest::Library("ab".to_string())),
        ];
        let settings = CompileSettings::lower(&Default::default());
        let material = Material {
            unit_path: "src/u.p",
            compile_name: "u.p",
            mode: CompileMode::OwnDirectory,
            unit_content: [4; 32],
            closure: &closure,
            source: ClosureSource::Tree(&tree),
            propath: &propath,
            environment: blake3::Hash::from_bytes([5; 32]),
            record: blake3::Hash::from_bytes([7; 32]),
            schema: b"schema",
            settings: &settings,
            worker: blake3::Hash::from_bytes([6; 32]),
        };
        let (key, components) = identity(&material);
        let digests = components.map(|digest| blake3::Hash::from_bytes(digest).to_hex());
        assert_eq!(
            key.to_hex().as_str(),
            "939ce8ef56a8a0c0533e4ea55fd8f98b17d18693d703bba96890576b9577348a"
        );
        assert_eq!(
            digests.map(|hex| hex[..16].to_string()),
            [
                "e869969f8077ed5e",
                "a46c4f772848b1e9",
                "7e1a603887870716",
                "0707070707070707",
                "f51eaa0c6844141c",
                "47205245b8fef67e",
                "20fdd34e632861ac",
                "d60253dc3e806068",
            ]
        );
    }
}
