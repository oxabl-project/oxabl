//! The sites that name a deprecated declaration, for the semantic tokens and
//! the lint rule `deprecated-use`.

use std::path::{Path, PathBuf};

use oxabl_apimodel::{Deprecation, DocFile, DocReader};
use oxabl_ast::Span;
use oxabl_common::VirtualSpan;
use rustc_hash::{FxHashMap, FxHashSet};

use super::Navigation;
use super::comments::DocSubject;
use super::doc_inherit::Text;

/// Whether `text` holds the word of `@deprecated` and `@Deprecated`.
fn may_deprecate(text: &str) -> bool {
    const WORD: &[u8] = b"deprecated";
    // The first byte is compared alone first: this runs over the whole unit.
    text.as_bytes()
        .windows(WORD.len())
        .any(|part| part[0] | 0x20 == WORD[0] && part.eq_ignore_ascii_case(WORD))
}

impl Navigation<'_, '_> {
    /// The span of each site that names a deprecated declaration. A comment is read only of
    /// a text that holds the word, and each file is read once. `read` takes the
    /// paths that were read.
    pub(super) fn deprecated_sites(&self, read: &mut Vec<PathBuf>) -> Vec<VirtualSpan> {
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
        sites
            .iter()
            .filter(|(_, subject)| found.contains_key(subject))
            .map(|(span, _)| *span)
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
        let Ok(text) = self.run.file_system().read(path) else {
            return;
        };
        // An include of the file can hold the comment.
        if !may_deprecate(&text) && !text.contains('{') {
            return;
        }
        let file = DocFile::read(path, &text, &self.run.index_includes());
        if !may_deprecate(file.text()) {
            return;
        }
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
