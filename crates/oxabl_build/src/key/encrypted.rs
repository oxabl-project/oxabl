//! Units that reach encrypted source, and the files their keys hold.
//!
//! The compiler reports no `INCLUDE` for an include made inside encrypted
//! source, so no closure can be read for such a unit. Its key holds every
//! file that an include name can reach on its PROPATH ([`super::tree`]), or,
//! when `[build].encrypted_reads` names the files each encrypted file reads,
//! only those files.

use std::collections::BTreeMap;
use std::path::PathBuf;

use rustc_hash::FxHashMap;

use super::compile_key::{Algorithm, ClosureFile, ClosureSource, EntryDigest, TreePart};
use super::compute::{ClassPart, KeyBase};
use super::tree::{Places, ReadSet, ReadsKind, Scanner, Verifier, walked_entries};
use crate::config::BuildWorkspace;
use crate::observe::looks_encrypted;
use crate::output::OutputLayout;
use crate::paths::PathMap;
use crate::refresh::{Content, Outcome};
use crate::store::Components;

/// How the key of a unit that reaches encrypted source is made.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Route {
    /// Every file on the PROPATH.
    Tree,
    /// The files that the configuration declares, sorted.
    Declared(Vec<String>),
}

/// The route of a unit, from the encrypted files among the unit and its
/// closure. `None` when no file looks encrypted. Every encrypted file must be
/// declared for a [`Route::Declared`]; one that is not gives the tree.
fn route_of(encrypted: &[&str], declared: &BTreeMap<String, Vec<String>>) -> Option<Route> {
    if encrypted.is_empty() {
        return None;
    }
    let mut reads: Vec<String> = Vec::new();
    for path in encrypted {
        match declared.get(*path) {
            Some(files) => reads.extend(files.iter().cloned()),
            None => return Some(Route::Tree),
        }
    }
    reads.sort();
    reads.dedup();
    Some(Route::Declared(reads))
}

/// The route of each of `units`, in order, for the units that `wanted` marks.
/// `closures` are the closures of `units`.
pub fn routes(
    outcome: &Outcome,
    paths: &PathMap,
    declared: &BTreeMap<String, Vec<String>>,
    (units, closures): (&[u32], &[Vec<u32>]),
    wanted: &[bool],
) -> Vec<Option<Route>> {
    let mut known: FxHashMap<u32, bool> = FxHashMap::default();
    let mut looks = |id: u32| {
        *known.entry(id).or_insert_with(|| {
            let path = outcome.name(id);
            !path.starts_with('$') && looks_encrypted(&paths.absolute(path))
        })
    };
    units
        .iter()
        .zip(closures)
        .zip(wanted)
        .map(|((unit, closure), wanted)| {
            if !wanted {
                return None;
            }
            let encrypted: Vec<&str> = std::iter::once(unit)
                .chain(closure)
                .filter(|id| looks(**id))
                .map(|id| outcome.name(*id))
                .collect();
            route_of(&encrypted, declared)
        })
        .collect()
}

/// The read sets of a plan, and for each routed unit its set or the reason it
/// has none.
#[derive(Debug, Default)]
pub struct ReadSets {
    pub sets: Vec<ReadSet>,
    /// The scanner that made the sets, for the check after a compile.
    pub verifier: Option<std::sync::Arc<Verifier>>,
}

/// The directories that the build writes, absolute: a file below them is
/// never an include.
fn build_directories(workspace: &BuildWorkspace) -> Vec<PathBuf> {
    let settings = &workspace.settings;
    let mut skip = vec![settings.state_dir.clone(), settings.store_dir.clone()];
    if let Ok(layout) = OutputLayout::lower(&workspace.config, &settings.root) {
        skip.extend(
            layout
                .directories()
                .iter()
                .map(|directory| settings.root.join(directory)),
        );
    }
    skip
}

/// The set that each routed unit's key holds: its index in
/// [`ReadSets::sets`], or why the unit has no key. `propaths` gives the PROPATH
/// of each unit by position, as an index into `base`.
pub fn read_sets(
    workspace: &BuildWorkspace,
    base: &[Vec<(String, EntryDigest)>],
    routed: &[(Option<Route>, Option<usize>)],
) -> (ReadSets, Vec<Option<Result<usize, String>>>) {
    if routed.iter().all(|(route, _)| route.is_none()) {
        return (ReadSets::default(), vec![None; routed.len()]);
    }
    let settings = &workspace.settings;
    let mut scanner = Scanner::new(Places {
        root: settings.root.clone(),
        dlc: settings.dlc.clone(),
        skip: build_directories(workspace),
        cache: settings.state_dir.join(super::tree::FILE),
    });
    let mut sets: Vec<ReadSet> = Vec::new();
    let mut trees: FxHashMap<usize, Result<usize, String>> = FxHashMap::default();
    let mut declared: BTreeMap<Vec<String>, Result<usize, String>> = BTreeMap::new();
    let mut of_unit = Vec::with_capacity(routed.len());
    for (route, propath) in routed {
        let made = match (route, propath) {
            (None, _) | (_, None) => None,
            (Some(Route::Tree), Some(propath)) => Some(
                trees
                    .entry(*propath)
                    .or_insert_with(|| tree_set(&mut scanner, &mut sets, &base[*propath]))
                    .clone(),
            ),
            (Some(Route::Declared(reads)), Some(_)) => Some(
                declared
                    .entry(reads.clone())
                    .or_insert_with(|| declared_set(&mut scanner, &mut sets, reads))
                    .clone(),
            ),
        };
        of_unit.push(made);
    }
    scanner.save();
    let verifier = Some(std::sync::Arc::new(Verifier::new(scanner)));
    (ReadSets { sets, verifier }, of_unit)
}

fn tree_set(
    scanner: &mut Scanner,
    sets: &mut Vec<ReadSet>,
    propath: &[(String, EntryDigest)],
) -> Result<usize, String> {
    let fail = |why: String| format!("encrypted-propath: {why}");
    let walked = walked_entries(propath).map_err(fail)?;
    let mut entries = Vec::with_capacity(walked.len());
    for entry in &walked {
        entries.push(scanner.entry(entry).map_err(fail)?);
    }
    sets.push(ReadSet {
        kind: ReadsKind::Tree,
        entries,
    });
    Ok(sets.len() - 1)
}

fn declared_set(
    scanner: &mut Scanner,
    sets: &mut Vec<ReadSet>,
    reads: &[String],
) -> Result<usize, String> {
    let entry = scanner
        .files(reads)
        .map_err(|why| format!("encrypted-reads: {why}"))?;
    sets.push(ReadSet {
        kind: ReadsKind::Declared,
        entries: vec![entry],
    });
    Ok(sets.len() - 1)
}

/// Whether a reason that a listed class has no key is one that the tree of the
/// key covers: the class source and every file it could include are in the
/// tree, so that oxabl cannot read an include of the class changes nothing.
fn covered_by_tree(reason: &str) -> bool {
    let Some((_, rule)) = reason
        .strip_prefix("observed-class: ")
        .and_then(|rest| rest.split_once(": "))
    else {
        return false;
    };
    rule.starts_with("unresolved-include: ")
        || (rule.starts_with("degraded: ")
            && (rule.ends_with(": analysis-failed") || rule.ends_with(": unreadable-include")))
}

/// What the key of a unit that reaches encrypted source is made from.
pub struct Inputs<'a> {
    pub outcome: &'a Outcome,
    /// The SHA-256 of each `$DLC/...` file as the workers hashed it.
    pub dlc_sha: &'a FxHashMap<String, [u8; 32]>,
    pub base: &'a KeyBase,
    pub sets: &'a ReadSets,
}

/// The key of a unit and its sections, with the ids of the closure it holds.
type Made = (([u8; 32], Components), Vec<u32>);

impl Inputs<'_> {
    /// The files that a key holds besides the set: the closure oxabl read and,
    /// for a tree, the class sources that the compile could read.
    fn closure_files(
        &self,
        closure: &[u32],
        part: Option<&ClassPart>,
        kind: ReadsKind,
    ) -> Result<(Vec<ClosureFile<'_>>, Vec<u32>), Vec<String>> {
        let mut ids: Vec<u32> = closure.to_vec();
        if kind == ReadsKind::Tree {
            let part = part.ok_or_else(|| vec!["encrypted-classes: not listed".to_string()])?;
            let blocking: Vec<String> = part
                .reasons
                .iter()
                .filter(|reason| !covered_by_tree(reason))
                .cloned()
                .collect();
            if !blocking.is_empty() {
                return Err(blocking);
            }
            ids.extend(&part.files);
        }
        ids.sort_unstable();
        ids.dedup();
        let mut files = Vec::with_capacity(ids.len());
        for id in &ids {
            let path = self.outcome.name(*id);
            let (algorithm, hash) = match self.dlc_sha.get(path) {
                Some(sha) => (Algorithm::Sha256, *sha),
                None => match self.outcome.content_of(*id) {
                    Content::Hash(hash) => (Algorithm::Blake3, hash),
                    _ => return Err(vec![format!("unreadable: {path}")]),
                },
            };
            files.push(ClosureFile {
                path,
                algorithm,
                hash,
            });
        }
        Ok((files, ids))
    }

    /// The key of `unit` (its path, compile name and content hash) under the
    /// read set `index`, with its closure and class part, and the ids of the
    /// files the key holds.
    pub fn key(
        &self,
        unit: (&str, &str, [u8; 32]),
        (closure, part): (&[u32], Option<&ClassPart>),
        index: usize,
        propath: usize,
    ) -> Result<Made, Vec<String>> {
        let set = &self.sets.sets[index];
        let (mut files, ids) = self.closure_files(closure, part, set.kind)?;
        let parts: Vec<TreePart<'_>> = set
            .entries
            .iter()
            .map(|entry| TreePart {
                entry: &entry.entry,
                files: u64::try_from(entry.files.len()).unwrap_or(u64::MAX),
                digest: entry.digest,
            })
            .collect();
        let source = match set.kind {
            ReadsKind::Tree => ClosureSource::Tree(&parts),
            ReadsKind::Declared => {
                for entry in &set.entries {
                    files.extend(entry.files.iter().map(|(path, hash)| ClosureFile {
                        path,
                        algorithm: Algorithm::Blake3,
                        hash: *hash,
                    }));
                }
                ClosureSource::Declared
            }
        };
        files.sort_by(|a, b| a.path.cmp(b.path));
        files.dedup_by(|a, b| a.path == b.path);
        Ok((self.base.key(unit, &files, source, propath), ids))
    }
}
