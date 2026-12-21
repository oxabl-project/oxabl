//! What the include a not-taken branch names would read if the branch were
//! taken.

use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};

use oxabl_common::FileId;
use oxabl_preprocessor::{MAX_INCLUDE_DEPTH, Preprocessor};
use oxabl_workspace::Observed;
use rustc_hash::{FxHashMap, FxHashSet};

use crate::deps::{ClosureReference, ConditionalIncludeClosure};
use crate::search::normalize_lexically;
use crate::{IncludeContext, included_paths};

/// The identity a target is expanded under; nothing outside this module sees it.
const TARGET_FILE: FileId = FileId::new(1);

/// One conditional include to expand: its name as written and whether the name
/// holds a `{...}` reference.
#[derive(Debug, Clone, Copy)]
pub struct ConditionalIncludeName<'a> {
    pub name: &'a str,
    pub computed_name: bool,
    /// Every enclosing condition of the reference was decided
    /// ([`ConditionalInclude::decided`](crate::ConditionalInclude::decided)).
    pub decided: bool,
}

/// What one target read.
struct Expanded {
    read: Arc<Read>,
    references: Vec<ClosureReference>,
}

/// What one target read on its own, whichever file names it.
struct Read {
    source: Arc<str>,
    reaches: Vec<PathBuf>,
    unresolved: Vec<String>,
    complete: bool,
    /// The target's own conditional includes.
    skipped: Vec<(String, bool)>,
}

/// What conditional include targets read, kept across the files of one run so
/// a target many files name conditionally is read and expanded once per
/// search path. See [`conditional_include_closure_cached`].
///
/// An entry is keyed by the target, the name it is included by and the search
/// path only. Every call that shares one value must therefore pass the same
/// filesystem and the same predefined names, and no file may change while the
/// value lives. `Sync`: the threads of a run share one.
///
/// Hidden: the pipeline's `SharedRun` is the client that keeps those fixed.
#[doc(hidden)]
#[derive(Default)]
pub struct ClosureExpansions {
    entries: Mutex<FxHashMap<ExpansionKey, ExpansionSlot>>,
}

/// A target file, the name it is included by and the search path.
type ExpansionKey = (PathBuf, String, Vec<PathBuf>);

/// What a target read, once one call has read it; `None` when it could not.
type ExpansionSlot = Arc<OnceLock<Observed<Option<Arc<Read>>>>>;

/// The closure of each of `names`, expanded on its own through `includes`.
///
/// The includes a target writes in its own not-taken branches are expanded too,
/// as entries whose `via` names the target. A name is expanded once, and a file
/// once however many names reach it. A chain of such branches deeper than the
/// preprocessor's include depth limit is cut there, and the entry that names the
/// next level is marked incomplete.
pub fn conditional_include_closure(
    names: &[ConditionalIncludeName<'_>],
    includes: &IncludeContext<'_>,
) -> Vec<ConditionalIncludeClosure> {
    conditional_include_closure_with(names, includes, &mut |_| Vec::new())
}

/// One target [`conditional_include_closure_with`] asks the caller to analyse.
#[derive(Debug, Clone, Copy)]
pub struct ClosureTarget<'a> {
    /// The file the name resolved to.
    pub path: &'a Path,
    /// The include name as written.
    pub name: &'a str,
    /// The target's text.
    pub source: &'a str,
}

/// [`conditional_include_closure`], with each entry's
/// [`references`](ConditionalIncludeClosure::references) from `references`.
///
/// This crate cannot analyse a file, so the caller does: `references` is called
/// once per target file that was read and expanded, and its answer is shared by
/// every name that reaches the file. It is sorted and deduplicated here.
pub fn conditional_include_closure_with(
    names: &[ConditionalIncludeName<'_>],
    includes: &IncludeContext<'_>,
    references: &mut dyn FnMut(ClosureTarget<'_>) -> Vec<ClosureReference>,
) -> Vec<ConditionalIncludeClosure> {
    closure(names, includes, None, references)
}

/// [`conditional_include_closure_with`], reading and expanding each target
/// once for every call that shares `expansions` and the include paths.
/// `references` is still called once per target per call. Every call that
/// shares `expansions` must pass the same filesystem and predefined names (see
/// [`ClosureExpansions`]).
#[doc(hidden)]
pub fn conditional_include_closure_cached(
    names: &[ConditionalIncludeName<'_>],
    includes: &IncludeContext<'_>,
    expansions: &ClosureExpansions,
    references: &mut dyn FnMut(ClosureTarget<'_>) -> Vec<ClosureReference>,
) -> Vec<ConditionalIncludeClosure> {
    closure(names, includes, Some(expansions), references)
}

fn closure(
    names: &[ConditionalIncludeName<'_>],
    includes: &IncludeContext<'_>,
    expansions: Option<&ClosureExpansions>,
    references: &mut dyn FnMut(ClosureTarget<'_>) -> Vec<ClosureReference>,
) -> Vec<ConditionalIncludeClosure> {
    let mut out = Vec::new();
    let mut seen: FxHashSet<String> = FxHashSet::default();
    let mut by_path: FxHashMap<PathBuf, Option<Expanded>> = FxHashMap::default();
    let mut work: Vec<(String, bool, Option<String>, usize)> = names
        .iter()
        .rev()
        .map(|n| (n.name.to_string(), n.computed_name, None, 0))
        .collect();
    // One entry stands for every reference of a name, so it is decided only
    // when each of them is.
    let undecided: FxHashSet<&str> = names
        .iter()
        .filter(|n| !n.decided)
        .map(|n| n.name)
        .collect();

    while let Some((name, computed, via, depth)) = work.pop() {
        if !seen.insert(name.clone()) {
            continue;
        }
        let decided = via.is_none() && !undecided.contains(name.as_str());
        let path = (!computed)
            .then(|| includes.fs.resolve_include(includes.include_paths, &name))
            .flatten();
        let Some(path) = path else {
            out.push(ConditionalIncludeClosure::unread(name, via, decided, None));
            continue;
        };
        let key = normalize_lexically(&path);
        let expanded = by_path
            .entry(key.clone())
            .or_insert_with(|| expand(&path, &key, &name, includes, expansions, references));
        let Some(expanded) = expanded else {
            out.push(ConditionalIncludeClosure::unread(
                name,
                via,
                decided,
                Some(key),
            ));
            continue;
        };
        let read = &expanded.read;
        let too_deep = depth >= MAX_INCLUDE_DEPTH && !read.skipped.is_empty();
        if !too_deep {
            for (next, computed) in read.skipped.iter().rev() {
                work.push((next.clone(), *computed, Some(name.clone()), depth + 1));
            }
        }
        out.push(ConditionalIncludeClosure {
            via,
            decided,
            path: Some(key.clone()),
            reaches: read
                .reaches
                .iter()
                .filter(|reached| **reached != key)
                .cloned()
                .collect(),
            unresolved: read.unresolved.clone(),
            complete: read.complete && !too_deep,
            references: expanded.references.clone(),
            name,
        });
    }
    out
}

/// Expand the target at `path` (normalized: `key`) on its own, through
/// `expansions` when given; `None` when it cannot be read or the preprocessor
/// fails outright.
fn expand(
    path: &Path,
    key: &Path,
    name: &str,
    includes: &IncludeContext<'_>,
    expansions: Option<&ClosureExpansions>,
    references: &mut dyn FnMut(ClosureTarget<'_>) -> Vec<ClosureReference>,
) -> Option<Expanded> {
    let read = match expansions {
        Some(expansions) => {
            let key = (
                key.to_path_buf(),
                name.to_string(),
                includes.include_paths.to_vec(),
            );
            let slot = Arc::clone(
                expansions
                    .entries
                    .lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .entry(key)
                    .or_default(),
            );
            slot.get_or_init(|| {
                Observed::capture(includes.fs, || read(path, name, includes).map(Arc::new))
            })
            .attributed(includes.fs)
            .clone()?
        }
        None => Arc::new(read(path, name, includes)?),
    };
    let mut references = references(ClosureTarget {
        path,
        name,
        source: &read.source,
    });
    references
        .sort_by(|a, b| (a.kind, a.conditional, &a.name).cmp(&(b.kind, b.conditional, &b.name)));
    references.dedup();
    Some(Expanded { read, references })
}

/// Read and expand the target at `path` on its own.
fn read(path: &Path, name: &str, includes: &IncludeContext<'_>) -> Option<Read> {
    let source = includes.fs.read(path).ok()?;
    let processed = Preprocessor::new(includes.fs, includes.include_paths)
        .with_predefined(includes.predefined)
        .process_named(TARGET_FILE, name, &source)
        .ok()?;
    let mut unresolved: Vec<String> = processed
        .unresolved_includes
        .iter()
        .map(|include| include.name.clone())
        .chain(
            processed
                .unreadable_includes
                .iter()
                .map(|include| include.name.clone()),
        )
        .collect();
    unresolved.sort();
    unresolved.dedup();
    Some(Read {
        reaches: included_paths(&processed),
        complete: unresolved.is_empty() && processed.text_losses.is_empty(),
        unresolved,
        skipped: processed
            .skipped_includes
            .iter()
            .map(|skipped| (skipped.name.clone(), skipped.computed_name))
            .collect(),
        source,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_workspace::{FileSystem, InMemoryFileSystem, PreprocessorConfig};
    use std::io;

    /// Counts the reads of each path.
    struct Counting {
        inner: InMemoryFileSystem,
        reads: Mutex<FxHashMap<PathBuf, usize>>,
    }

    impl FileSystem for Counting {
        fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
            *self
                .reads
                .lock()
                .unwrap()
                .entry(path.to_path_buf())
                .or_default() += 1;
            self.inner.read(path)
        }

        fn exists(&self, path: &Path) -> bool {
            self.inner.exists(path)
        }
    }

    #[test]
    fn an_expansion_is_kept_per_search_path() {
        let mut inner = InMemoryFileSystem::new();
        inner.insert(PathBuf::from("/src/t.i"), "{inner.i}");
        inner.insert(PathBuf::from("/a/inner.i"), "/* a */");
        inner.insert(PathBuf::from("/b/inner.i"), "/* b */");
        let fs = Counting {
            inner,
            reads: Mutex::default(),
        };
        let predefined = PreprocessorConfig::default();
        let expansions = ClosureExpansions::default();
        let reaches = |dirs: &[&str]| {
            let paths: Vec<PathBuf> = dirs.iter().map(PathBuf::from).collect();
            let includes = IncludeContext {
                fs: &fs,
                include_paths: &paths,
                root_relative_paths: &[],
                predefined: &predefined,
            };
            let names = [ConditionalIncludeName {
                name: "t.i",
                computed_name: false,
                decided: false,
            }];
            let closure =
                conditional_include_closure_cached(&names, &includes, &expansions, &mut |_| {
                    Vec::new()
                });
            closure[0].reaches.clone()
        };
        // The target resolves to one file on both paths; what it includes does not.
        assert_eq!(reaches(&["/src", "/a"]), [PathBuf::from("/a/inner.i")]);
        assert_eq!(reaches(&["/src", "/b"]), [PathBuf::from("/b/inner.i")]);
        assert_eq!(reaches(&["/src", "/a"]), [PathBuf::from("/a/inner.i")]);
        let reads = fs.reads.lock().unwrap();
        assert_eq!(reads[Path::new("/src/t.i")], 2, "one read per search path");
    }

    /// The entries of the closure of `names`, as `(name, via, decided)`.
    fn decided(files: &[(&str, &str)], names: &[(&str, bool)]) -> Vec<(String, bool, bool)> {
        let mut fs = InMemoryFileSystem::new();
        for (path, text) in files {
            fs.insert(PathBuf::from(*path), *text);
        }
        let paths = vec![PathBuf::from("/src")];
        let predefined = PreprocessorConfig::default();
        let includes = IncludeContext {
            fs: &fs,
            include_paths: &paths,
            root_relative_paths: &[],
            predefined: &predefined,
        };
        let names: Vec<ConditionalIncludeName<'_>> = names
            .iter()
            .map(|(name, decided)| ConditionalIncludeName {
                name,
                computed_name: false,
                decided: *decided,
            })
            .collect();
        conditional_include_closure(&names, &includes)
            .into_iter()
            .map(|c| (c.name, c.via.is_some(), c.decided))
            .collect()
    }

    #[test]
    fn a_name_is_decided_when_every_reference_of_it_is() {
        assert_eq!(
            decided(&[], &[("a.i", true), ("b.i", false)]),
            [("a.i".into(), false, true), ("b.i".into(), false, false)]
        );
        assert_eq!(
            decided(&[], &[("a.i", true), ("a.i", false)]),
            [("a.i".into(), false, false)]
        );
        assert_eq!(
            decided(&[], &[("a.i", true), ("a.i", true)]),
            [("a.i".into(), false, true)]
        );
    }

    #[test]
    fn an_include_that_a_target_skips_is_never_decided() {
        let files = [("/src/t.i", "&IF FALSE &THEN\n{deep.i}\n&ENDIF\n")];
        assert_eq!(
            decided(&files, &[("t.i", true)]),
            [("t.i".into(), false, true), ("deep.i".into(), true, false)]
        );
    }
}
