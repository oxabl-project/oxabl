//! The sites that name a deprecated declaration, for the semantic tokens and
//! the lint rule `deprecated-use`.

use std::cell::RefCell;
use std::cmp::Reverse;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, PoisonError};

use oxabl_apimodel::{Deprecation, DocFile, DocReader};
use oxabl_ast::{Span, StatementKind};
use oxabl_common::VirtualSpan;
use oxabl_lint::{DeprecatedUse, DeprecatedUses};
use oxabl_semantic::IndexedFileId;
use rustc_hash::{FxHashMap, FxHashSet};

use super::Navigation;
use super::comments::DocSubject;
use super::doc_inherit::Text;
use crate::lint::{Expansion, LintPipeline};

/// The file behind an id of a supplied index.
pub type FileOf<'a> = &'a dyn Fn(IndexedFileId) -> Option<PathBuf>;

/// Reads the uses of deprecated declarations for the rule `deprecated-use`.
pub(crate) type ReadUses =
    fn(&LintPipeline<'_>, &Expansion, FileOf<'_>) -> (Vec<DeprecatedUse>, Vec<PathBuf>);

pub(crate) fn read_uses(
    run: &LintPipeline<'_>,
    expansion: &Expansion,
    file_of: FileOf<'_>,
) -> (Vec<DeprecatedUse>, Vec<PathBuf>) {
    let mut read = Vec::new();
    let uses = run
        .navigation(expansion, file_of)
        .map(|navigation| navigation.deprecated_uses(&mut read))
        .unwrap_or_default();
    (uses, read)
}

/// The uses of one lint run, read when the rule asks for them.
pub(crate) struct LazyUses<'r, 'a> {
    pub run: &'r LintPipeline<'a>,
    pub expansion: &'r Expansion,
    pub read: ReadUses,
    /// `None` when the run's own index names its files.
    pub file_of: Option<FileOf<'a>>,
    /// The files that were read for a comment.
    pub files: RefCell<Vec<PathBuf>>,
}

impl DeprecatedUses for LazyUses<'_, '_> {
    fn deprecated_uses(&self) -> Vec<DeprecatedUse> {
        let own = |id| self.run.indexed_path(id);
        let file_of: FileOf<'_> = match self.file_of {
            Some(file_of) => file_of,
            None => &own,
        };
        let (uses, files) = (self.read)(self.run, self.expansion, file_of);
        *self.files.borrow_mut() = files;
        uses
    }
}

/// The files that say nothing of deprecation, so that the handles of one run
/// read each of them once.
#[derive(Clone, Default)]
pub(crate) struct SilentFiles(Arc<Mutex<FxHashSet<PathBuf>>>);

impl SilentFiles {
    fn holds(&self, path: &Path) -> bool {
        let files = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        files.contains(path)
    }

    fn add(&self, path: &Path) {
        let mut files = self.0.lock().unwrap_or_else(PoisonError::into_inner);
        files.insert(path.to_path_buf());
    }
}

/// A site that names a deprecated declaration.
pub(super) struct DeprecatedSite {
    pub span: VirtualSpan,
    /// The declaration is in the analysed file.
    own: bool,
    deprecation: Deprecation,
}

/// Whether `text` holds the word of `@deprecated` and `@Deprecated`.
fn may_deprecate(text: &str) -> bool {
    const WORD: &[u8] = b"deprecated";
    // The first byte is compared alone first: this runs over the whole unit.
    text.as_bytes()
        .windows(WORD.len())
        .any(|part| part[0] | 0x20 == WORD[0] && part.eq_ignore_ascii_case(WORD))
}

impl Navigation<'_, '_> {
    /// Each site that names a deprecated declaration. A comment is read only of
    /// a text that holds the word, and each file is read once. `read` takes the
    /// paths that were read.
    pub(super) fn deprecated_sites(&self, read: &mut Vec<PathBuf>) -> Vec<DeprecatedSite> {
        let unit_may = may_deprecate(&self.expanded.text);
        let symbols = &self.model.semantic.symbols;
        // Most units say nothing and name no other file: no site is looked at.
        let elsewhere = symbols.iter().any(|(sym, _)| {
            symbols.program_file(sym).is_some()
                || symbols.class_file(sym).is_some()
                || symbols.member_file(sym).is_some()
        });
        if !unit_may && !elsewhere {
            return Vec::new();
        }
        let sites: Vec<(VirtualSpan, DocSubject)> = self
            .model
            .semantic
            .symbols
            .sites()
            .iter()
            .filter_map(|site| {
                let subject = self.site_doc(&site.target, site.span)?;
                match subject {
                    DocSubject::Local(_) if !unit_may => None,
                    subject => Some((site.span, subject)),
                }
            })
            .collect();
        let mut files: FxHashMap<Option<&Path>, FxHashSet<&DocSubject>> = FxHashMap::default();
        for (_, subject) in &sites {
            files.entry(subject.path()).or_default().insert(subject);
        }
        let mut found: FxHashMap<&DocSubject, Deprecation> = FxHashMap::default();
        for (path, subjects) in files {
            self.deprecations_of(path, &subjects, read, &mut found);
        }
        let root = self.root_path();
        sites
            .iter()
            .filter_map(|(span, subject)| {
                let own = subject.path().is_none_or(|path| {
                    root.as_deref()
                        .is_some_and(|root| super::search::normalize_lexically(root) == path)
                });
                Some(DeprecatedSite {
                    span: *span,
                    own,
                    deprecation: found.get(subject)?.clone(),
                })
            })
            .collect()
    }

    /// The sites that are findings of `deprecated-use`: not a use of a member
    /// inside its class, nor a use in what is itself deprecated.
    fn deprecated_uses(&self, read: &mut Vec<PathBuf>) -> Vec<DeprecatedUse> {
        let mut sites = self.deprecated_sites(read);
        let parsed = self.parsed();
        let is_type = parsed
            .program
            .pools
            .stmts(parsed.program.statements)
            .iter()
            .any(|&id| {
                matches!(
                    parsed.program.pools.stmt(id).kind,
                    StatementKind::Class { .. } | StatementKind::Interface { .. }
                )
            });
        sites.retain(|site| !(is_type && site.own));
        keep_names(&mut sites);
        if !sites.is_empty() && may_deprecate(&self.expanded.text) {
            self.with_unit_reader(|reader, _| {
                if reader
                    .program_doc()
                    .is_some_and(|doc| doc.deprecated.is_some())
                {
                    sites.clear();
                }
                sites.retain(|site| !reader.in_deprecated(site.span.start));
            });
        }
        sites
            .into_iter()
            .filter_map(|site| {
                let name = self.text(site.span)?.trim().trim_matches(['"', '\'']);
                Some(DeprecatedUse {
                    span: Span {
                        start: site.span.start,
                        end: site.span.end,
                    },
                    name: name.to_string(),
                    since: site.deprecation.since,
                    message: site.deprecation.message,
                })
            })
            .collect()
    }

    /// Add to `found` each of `subjects`, all of the file at `path`, that is
    /// deprecated.
    fn deprecations_of<'s>(
        &self,
        path: Option<&Path>,
        subjects: &FxHashSet<&'s DocSubject>,
        read: &mut Vec<PathBuf>,
        found: &mut FxHashMap<&'s DocSubject, Deprecation>,
    ) {
        let root = self.root_path();
        let other = path.filter(|&path| {
            root.as_deref()
                .is_none_or(|root| super::search::normalize_lexically(root) != path)
        });
        let Some(path) = other else {
            if may_deprecate(&self.expanded.text) {
                self.with_unit_reader(|reader, file| {
                    for &subject in subjects {
                        add_deprecation(reader, &file, subject, found);
                    }
                });
            }
            return;
        };
        read.push(path.to_path_buf());
        let silent = self.run.silent_files();
        if silent.is_some_and(|files| files.holds(path)) {
            return;
        }
        let Ok(text) = self.run.file_system().read(path) else {
            return;
        };
        // An include of the file can hold the comment.
        let file = (may_deprecate(&text) || text.contains('{'))
            .then(|| DocFile::read(path, &text, &self.run.index_includes()))
            .filter(|file| may_deprecate(file.text()));
        let Some(file) = file else {
            if let Some(files) = silent {
                files.add(path);
            }
            return;
        };
        let parsed = Text {
            text: file.text(),
            tokens: file.tokens(),
            program: file.program(),
        };
        let reader = file.reader();
        for &subject in subjects {
            add_deprecation(&reader, &parsed, subject, found);
        }
    }
}

/// A call has a site of its name and one that holds its receiver and its
/// arguments: keep the name.
fn keep_names(sites: &mut Vec<DeprecatedSite>) {
    sites.sort_by_key(|site| (site.span.start, Reverse(site.span.end)));
    let holds_another: Vec<bool> = sites
        .iter()
        .enumerate()
        .map(|(index, outer)| {
            sites[index + 1..]
                .iter()
                .take_while(|inner| inner.span.start < outer.span.end)
                .any(|inner| {
                    inner.span.end <= outer.span.end && inner.deprecation == outer.deprecation
                })
        })
        .collect();
    let mut holds_another = holds_another.into_iter();
    sites.retain(|_| !holds_another.next().unwrap_or_default());
    sites.dedup_by_key(|site| site.span);
}

/// Add `subject`, declared in `file`, to `found` if it is deprecated.
fn add_deprecation<'s>(
    reader: &DocReader<'_>,
    file: &Text<'_>,
    subject: &'s DocSubject,
    found: &mut FxHashMap<&'s DocSubject, Deprecation>,
) {
    let deprecation = match subject {
        // Only what a declaration says itself counts, so no member is sought.
        DocSubject::Local(name) => reader
            .declaration(Span {
                start: name.start,
                end: name.end,
            })
            .and_then(|doc| doc.deprecated),
        _ => subject.read(reader, file).deprecation().cloned(),
    };
    if let Some(deprecation) = deprecation {
        found.insert(subject, deprecation);
    }
}
