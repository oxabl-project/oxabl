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
use super::declared_closure;
use super::dlc_tree::Trees;
use super::keyability::include_stays_in_tree;
use super::tree::{Places, ROOT, ReadSet, ReadsKind, Scanner, Verifier, walked_entries};
use crate::config::BuildWorkspace;
use crate::observe::looks_encrypted;
use crate::output::OutputLayout;
use crate::output::in_place::rcode_path;
use crate::output::manifest::Manifest;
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

/// What the route of a unit asks about files.
struct Probe<'a> {
    /// Whether a file looks encrypted.
    looks: &'a mut dyn FnMut(&str) -> bool,
    /// The files that a file that is not encrypted reads through includes
    /// ([`super::declared_closure::closure`]), or why oxabl cannot say.
    reads: &'a mut dyn FnMut(&str) -> Result<Vec<String>, String>,
}

/// The route of a unit, from the encrypted files among the unit and its
/// closure. `None` when no file looks encrypted. Every encrypted file must be
/// declared for a [`Route::Declared`], and so must every encrypted file that a
/// declaration names, or that a declared file that is not encrypted includes,
/// down the chain: a declared file that is itself encrypted reads files that
/// only its own declaration lists. One that is not declared gives the tree,
/// and so does a declared file whose includes oxabl cannot read.
fn route_of(
    encrypted: &[&str],
    declared: &BTreeMap<String, Vec<String>>,
    probe: &mut Probe<'_>,
) -> Option<Route> {
    if encrypted.is_empty() {
        return None;
    }
    let mut reads: Vec<String> = Vec::new();
    let mut pending: Vec<String> = encrypted.iter().map(|path| path.to_string()).collect();
    let mut seen: std::collections::BTreeSet<String> = pending.iter().cloned().collect();
    while let Some(path) = pending.pop() {
        let Some(files) = declared.get(&path) else {
            return Some(Route::Tree);
        };
        for file in files {
            reads.push(file.clone());
            if !seen.insert(file.clone()) {
                continue;
            }
            if (probe.looks)(file) {
                pending.push(file.clone());
                continue;
            }
            let Ok(below) = (probe.reads)(file) else {
                return Some(Route::Tree);
            };
            for found in below {
                reads.push(found.clone());
                if seen.insert(found.clone()) && (probe.looks)(&found) {
                    pending.push(found);
                }
            }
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
    (wanted, propaths): (&[bool], &[&[String]]),
) -> Vec<Option<Route>> {
    let mut known: FxHashMap<String, bool> = FxHashMap::default();
    let mut looks_path = |path: &str| {
        *known
            .entry(path.to_string())
            .or_insert_with(|| !path.starts_with('$') && looks_encrypted(&paths.absolute(path)))
    };
    // Keyed by the address of the PROPATH: units share one slice for each
    // distinct PROPATH.
    let mut below: FxHashMap<(usize, String), Result<Vec<String>, String>> = FxHashMap::default();
    units
        .iter()
        .zip(closures)
        .zip(wanted.iter().zip(propaths))
        .map(|((unit, closure), (wanted, propath))| {
            if !wanted {
                return None;
            }
            let encrypted: Vec<&str> = std::iter::once(unit)
                .chain(closure)
                .map(|id| outcome.name(*id))
                .filter(|path| looks_path(path))
                .collect();
            // A declared file that is not there gives its own reason when the
            // set is made: it is no encrypted file that lacks a declaration.
            let mut looks_declared =
                |path: &str| paths.absolute(path).is_file() && looks_path(path);
            let mut reads = |path: &str| {
                below
                    .entry((propath.as_ptr() as usize, path.to_string()))
                    .or_insert_with(|| {
                        declared_closure::closure(paths, propath, path, &mut |file| {
                            !file.starts_with('$') && looks_encrypted(&paths.absolute(file))
                        })
                    })
                    .clone()
            };
            let mut probe = Probe {
                looks: &mut looks_declared,
                reads: &mut reads,
            };
            route_of(&encrypted, declared, &mut probe)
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

/// The r-code that the build writes beside the sources (root-relative): the
/// r-code of each unit, and what the manifest of installed files holds.
fn owned_rcode(workspace: &BuildWorkspace, units: &[&str]) -> std::collections::BTreeSet<String> {
    let settings = &workspace.settings;
    let beside = OutputLayout::lower(&workspace.config, &settings.root)
        .is_ok_and(|layout| layout.beside_source());
    if !beside {
        return std::collections::BTreeSet::new();
    }
    let mut owned: std::collections::BTreeSet<String> =
        units.iter().map(|unit| rcode_path(unit)).collect();
    if let Ok(manifest) = Manifest::read(&settings.state_dir) {
        owned.extend(manifest.lines.into_keys());
    }
    owned
}

/// The directories of a PROPATH below the workspace root, as written.
fn local_directories(propath: &[(String, EntryDigest)]) -> Vec<&str> {
    propath
        .iter()
        .filter(|(entry, digest)| {
            *digest == EntryDigest::Dir && !crate::paths::windows::is_library_or_absolute(entry)
        })
        .map(|(entry, _)| entry.as_str())
        .collect()
}

/// The `$DLC` directories that the key of a unit on `propath` holds, as
/// [`walked_entries`] lists them.
pub fn dlc_directories(propath: &[(String, EntryDigest)]) -> Vec<String> {
    walked_entries(propath)
        .map(|walked| walked.into_iter().filter(|entry| entry != ROOT).collect())
        .unwrap_or_default()
}

/// What the sets are made from: the PROPATHs of the units, the paths of the
/// units of the build, and the trees of the `$DLC` directories.
pub type SetInputs<'a> = (&'a [Vec<(String, EntryDigest)>], &'a [&'a str], &'a Trees);

/// The set that each routed unit's key holds: its index in
/// [`ReadSets::sets`], or why the unit has no key. `routed` gives the route
/// and the PROPATH of each unit by position, as an index into `base`.
/// `units` are the paths of the units of the build and `dlc` the trees of the
/// `$DLC` directories on the PROPATHs.
pub fn read_sets(
    workspace: &BuildWorkspace,
    (base, units, dlc): SetInputs<'_>,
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
        owned: owned_rcode(workspace, units),
        cache: settings.state_dir.join(super::tree::FILE),
    });
    let mut sets: Vec<ReadSet> = Vec::new();
    let mut trees: FxHashMap<usize, Result<usize, String>> = FxHashMap::default();
    let mut declared: BTreeMap<(Vec<String>, usize), Result<usize, String>> = BTreeMap::new();
    let mut of_unit = Vec::with_capacity(routed.len());
    for (route, propath) in routed {
        let made = match (route, propath) {
            (None, _) | (_, None) => None,
            (Some(Route::Tree), Some(propath)) => Some(
                trees
                    .entry(*propath)
                    .or_insert_with(|| tree_set(&mut scanner, &mut sets, &base[*propath], dlc))
                    .clone(),
            ),
            (Some(Route::Declared(reads)), Some(propath)) => Some(
                declared
                    .entry((reads.clone(), *propath))
                    .or_insert_with(|| {
                        let directories = local_directories(&base[*propath]);
                        declared_set(&mut scanner, &mut sets, (reads, &directories))
                    })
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
    dlc: &Trees,
) -> Result<usize, String> {
    let fail = |why: String| format!("encrypted-propath: {why}");
    let walked = walked_entries(propath).map_err(fail)?;
    for entry in local_directories(propath) {
        if let Some(why) = scanner.skipped_entry(entry) {
            return Err(fail(why));
        }
    }
    let mut entries = Vec::with_capacity(walked.len());
    for entry in &walked {
        let tree = match dlc.get(entry) {
            Some(tree) => tree.clone(),
            None => scanner.entry(entry),
        };
        entries.push(tree.map_err(fail)?);
    }
    sets.push(ReadSet {
        kind: ReadsKind::Tree,
        entries,
    });
    Ok(sets.len() - 1)
}

/// The set of a declared route: the declared files, and the r-code that the
/// build does not own below the workspace directories of the PROPATH
/// (`directories`), because a declaration cannot name the r-code that
/// encrypted source binds.
fn declared_set(
    scanner: &mut Scanner,
    sets: &mut Vec<ReadSet>,
    (reads, directories): (&[String], &[&str]),
) -> Result<usize, String> {
    let fail = |why: String| format!("encrypted-reads: {why}");
    for directory in directories {
        if let Some(why) = scanner.skipped_entry(directory) {
            return Err(fail(why));
        }
    }
    let mut files: Vec<String> = reads.to_vec();
    files.extend(scanner.rcode_files(directories).map_err(fail)?);
    files.sort();
    files.dedup();
    let entry = scanner.files(&files).map_err(fail)?;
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
    rule.strip_prefix("unresolved-include: ")
        .is_some_and(include_stays_in_tree)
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
        // The classes that encrypted source names are bound by the compiler
        // whichever way the key lists the other files, and a declaration
        // cannot name them: the class part is part of both kinds of key. Only
        // the tree covers what an include of a class changes.
        let part = part.ok_or_else(|| vec!["encrypted-classes: not listed".to_string()])?;
        let blocking: Vec<String> = part
            .reasons
            .iter()
            .filter(|reason| kind == ReadsKind::Declared || !covered_by_tree(reason))
            .cloned()
            .collect();
        if !blocking.is_empty() {
            return Err(blocking);
        }
        ids.extend(&part.files);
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

#[cfg(test)]
mod tests {
    use super::*;

    fn declared(pairs: &[(&str, &[&str])]) -> BTreeMap<String, Vec<String>> {
        pairs
            .iter()
            .map(|(file, reads)| {
                (
                    file.to_string(),
                    reads.iter().map(|read| read.to_string()).collect(),
                )
            })
            .collect()
    }

    #[test]
    fn a_declared_file_that_is_encrypted_needs_a_declaration_down_the_chain() {
        let encrypted = |path: &str| path.ends_with("enc.i");
        let mut looks = |path: &str| encrypted(path);
        let mut reads = |_: &str| Ok(Vec::new());
        let mut probe = Probe {
            looks: &mut looks,
            reads: &mut reads,
        };
        let first = declared(&[("a.p", &["inc/enc.i", "inc/x.i"])]);
        assert_eq!(route_of(&["a.p"], &first, &mut probe), Some(Route::Tree));

        let chain = declared(&[
            ("a.p", &["inc/enc.i", "inc/x.i"]),
            ("inc/enc.i", &["inc/y.i", "a.p"]),
        ]);
        assert_eq!(
            route_of(&["a.p"], &chain, &mut probe),
            Some(Route::Declared(
                ["a.p", "inc/enc.i", "inc/x.i", "inc/y.i"]
                    .map(String::from)
                    .to_vec()
            )),
            "a cycle of declarations ends"
        );
        assert_eq!(route_of(&[], &chain, &mut probe), None);
    }

    #[test]
    fn a_unit_with_an_encrypted_file_that_is_not_declared_takes_the_tree() {
        let mut looks = |_: &str| false;
        let mut reads = |_: &str| Ok(Vec::new());
        let mut probe = Probe {
            looks: &mut looks,
            reads: &mut reads,
        };
        let some = declared(&[("a.p", &[])]);
        assert_eq!(route_of(&["b.p"], &some, &mut probe), Some(Route::Tree));
        assert_eq!(
            route_of(&["a.p"], &some, &mut probe),
            Some(Route::Declared(Vec::new()))
        );
    }

    #[test]
    fn a_listed_class_that_an_include_below_the_root_could_mend_is_covered_and_one_that_leaves_it_is_not()
     {
        let reason = |name: &str| {
            format!("observed-class: src/pkg/A.cls: unresolved-include: {name} in src/pkg/A.cls")
        };
        assert!(covered_by_tree(&reason("inc/x.i")));
        for name in [
            "/abs/x.i",
            "../x.i",
            "a/../../x.i",
            "~/x.i",
            "$DLC/x.i",
            "C:x.i",
        ] {
            assert!(!covered_by_tree(&reason(name)), "{name}");
        }
        assert!(covered_by_tree(
            "observed-class: src/pkg/A.cls: degraded: src/pkg/A.cls: unreadable-include"
        ));
        assert!(!covered_by_tree(
            "observed-class: src/pkg/A.cls: degraded: src/pkg/A.cls: parse-recovered"
        ));
    }
}
