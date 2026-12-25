//! The doc comment of what a name means, read when a client asks for it.
//!
//! The reader is the one of `oxabl doc --json`. A declaration of the open unit
//! is read from the tokens and the tree that the unit has; a declaration of
//! another file is read from that file as the model reads it.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_analyze::ExpandedFile;
use oxabl_apimodel::{Deprecation, Doc, DocFile, DocReader, Origin, first_enum};
use oxabl_ast::{Span, Statement, StatementKind, declared_name};
use oxabl_common::VirtualSpan;
use oxabl_semantic::SymbolKind;

use super::doc_inherit::{Member, Text};
use super::doc_links::{Declaring, Places};
use super::hover::{Hover, member_named};
use super::{Navigation, search};
use crate::doc_render;

/// Where the doc of a name is.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(crate) enum DocSubject {
    /// A declaration of the unit, by the span of its name in the expanded text.
    Local(VirtualSpan),
    /// Each member of the name in the class of a file.
    Member {
        path: PathBuf,
        kind: SymbolKind,
        name: String,
    },
    /// The class or interface of a file.
    Class(PathBuf),
    /// The program of a procedure file.
    Program(PathBuf),
    /// An internal procedure of another file.
    Procedure { path: PathBuf, name: String },
}

impl DocSubject {
    /// The file of the declaration; `None` for one of the unit.
    pub(super) fn path(&self) -> Option<&Path> {
        match self {
            DocSubject::Local(_) => None,
            DocSubject::Member { path, .. }
            | DocSubject::Class(path)
            | DocSubject::Program(path)
            | DocSubject::Procedure { path, .. } => Some(path),
        }
    }

    /// The docs of the subject, read from the text `file` that declares it.
    pub(super) fn read(&self, reader: &DocReader<'_>, file: &Text<'_>) -> Read {
        match self {
            DocSubject::Local(name) => {
                let name = Span {
                    start: name.start,
                    end: name.end,
                };
                let member = file.class().and_then(|(_, body)| {
                    file.program.pools.stmt_iter(body).find(|statement| {
                        declared_name(&statement.kind).is_some_and(|own| own.span == name)
                    })
                });
                let mut read = Read::default();
                read.declaration(reader, file, name, member);
                read
            }
            DocSubject::Member { kind, name, .. } => member_read(reader, file, *kind, name),
            DocSubject::Class(_) => {
                let name = file
                    .class()
                    .and_then(|(statement, _)| declared_name(&statement.kind))
                    .map(|name| name.span)
                    .or_else(|| Some(first_enum(file.text, file.tokens)?.name));
                Read::one(name.and_then(|name| reader.declaration(name)))
            }
            DocSubject::Program(_) => Read::one(reader.program_doc()),
            DocSubject::Procedure { name, .. } => {
                let source = file.source();
                let found = file.program.top_level().find_map(|statement| {
                    let StatementKind::Procedure { name: own, .. } = &statement.kind else {
                        return None;
                    };
                    source.name(own).eq_ignore_ascii_case(name).then_some(own)
                });
                Read::one(found.and_then(|own| reader.declaration(own.span)))
            }
        }
    }
}

/// The docs of the members `name` of the class or enum of `file`.
fn member_read(reader: &DocReader<'_>, file: &Text<'_>, kind: SymbolKind, name: &str) -> Read {
    let Some((_, body)) = file.class() else {
        let value = first_enum(file.text, file.tokens).and_then(|found| {
            found
                .values
                .into_iter()
                .find(|v| file.text[v.start as usize..v.end as usize].eq_ignore_ascii_case(name))
        });
        return Read::one(value.and_then(|value| reader.declaration(value)));
    };
    let source = file.source();
    let mut read = Read::default();
    for member in file.program.pools.stmt_iter(body) {
        if member_named(&source, member, kind, name)
            && let Some(own) = declared_name(&member.kind)
        {
            read.declaration(reader, file, own.span, Some(member));
        }
    }
    read
}

/// The files that the bytes of the expanded unit are of.
struct Expanded<'a> {
    expanded: &'a ExpandedFile,
    /// The text of the file that was expanded, as written.
    root: Option<Arc<str>>,
}

impl Origin for Expanded<'_> {
    fn same_file(&self, first: u32, second: u32) -> bool {
        let file = |at| self.expanded.resolve_offset(at).map(|(file, _)| file);
        file(first) == file(second)
    }

    fn written_between(&self, said: u32, at: u32) -> Option<&str> {
        let (first, from) = self.expanded.resolve_offset(said.checked_sub(1)?)?;
        let (second, to) = self.expanded.resolve_offset(at)?;
        if first != second {
            return None;
        }
        let text = if first == self.expanded.root_file() {
            self.root.as_ref()?
        } else {
            self.expanded.file_text(first)?
        };
        text.get(from as usize + 1..to as usize)
    }

    fn is_root(&self, offset: u32) -> bool {
        let root = self.expanded.root_file();
        self.expanded
            .resolve_offset(offset)
            .is_some_and(|(file, _)| file == root)
    }
}

/// The doc of one declaration as it is shown.
pub(super) struct Shown {
    pub doc: Doc,
    pub places: Places,
    /// The type that the doc is taken from, when it is not the declaration's.
    pub from: Option<String>,
    /// The doc is the declaration's own and says that it is deprecated, as do
    /// those of the other declarations of the name.
    pub deprecated: bool,
}

impl Shown {
    fn own(doc: Doc, places: Places, deprecated: bool) -> Shown {
        Shown {
            doc,
            places,
            from: None,
            deprecated,
        }
    }
}

/// The docs of the declarations of one text, and each member of it that has
/// none and can take that of a supertype.
#[derive(Default)]
pub(super) struct Read {
    docs: Vec<Doc>,
    /// The doc of each parameter of a routine that has one, by its name.
    pub params: Vec<(String, Doc)>,
    bare: Vec<Member>,
    /// A declaration of the name has no doc of its own.
    partial: bool,
}

impl Read {
    /// What `@deprecated` says, when each declaration of the name says it.
    pub(super) fn deprecation(&self) -> Option<&Deprecation> {
        if self.partial || !self.docs.iter().all(|doc| doc.deprecated.is_some()) {
            return None;
        }
        self.docs.first()?.deprecated.as_ref()
    }

    pub(super) fn one(doc: Option<Doc>) -> Read {
        Read {
            docs: doc.into_iter().collect(),
            ..Read::default()
        }
    }

    /// The doc of the declaration `statement` of `text`, whose name is `name`.
    pub(super) fn declaration(
        &mut self,
        reader: &DocReader<'_>,
        text: &Text<'_>,
        name: Span,
        statement: Option<&Statement>,
    ) {
        match reader.declaration(name) {
            Some(doc) => self.docs.push(doc),
            None => {
                self.partial = true;
                self.bare
                    .extend(statement.and_then(|statement| Member::of(text, statement)));
            }
        }
    }
}
/// The docs that one subject has, as they are shown.
#[derive(Default)]
pub(super) struct Docs {
    pub docs: Vec<Shown>,
    pub params: Vec<(String, Shown)>,
}

/// `docs` as Markdown, each with the type that it is taken from.
pub(super) fn markdown_of(docs: &[Shown]) -> Option<String> {
    let shown: Vec<String> = docs
        .iter()
        .filter_map(|shown| {
            let doc = doc_render::markdown(&shown.doc, &shown.places)?;
            Some(match &shown.from {
                Some(from) => doc_render::from_type(from, &doc),
                None => doc,
            })
        })
        .collect();
    (!shown.is_empty()).then(|| shown.join("\n\n---\n\n"))
}

impl Navigation<'_, '_> {
    /// Add the doc comment of what `hover` is about. A comment is read here
    /// only, so a client that does not call this reads none.
    pub fn add_doc(&self, hover: &mut Hover) {
        if let Some(subject) = &hover.doc
            && let Some(doc) = self.doc_markdown_of(subject)
        {
            hover.contents.push_str("\n\n---\n\n");
            hover.contents.push_str(&doc);
        }
    }

    /// The docs of `subject` as Markdown, one for each declaration that has
    /// one.
    pub(crate) fn doc_markdown_of(&self, subject: &DocSubject) -> Option<String> {
        markdown_of(&self.docs_of(subject))
    }

    pub(super) fn docs_of(&self, subject: &DocSubject) -> Vec<Shown> {
        let read = |reader: &DocReader<'_>, file: Text<'_>| subject.read(reader, &file);
        let found = match subject.path() {
            Some(path) => self.in_file(path, read),
            None => self.in_unit(read),
        };
        found.docs
    }

    /// `docs` with the places of their links; or, when the declarations have no
    /// doc, those that the members of them take from a supertype.
    fn shown(&self, read: Read, declaring: &Declaring<'_>) -> Docs {
        let params = read
            .params
            .into_iter()
            .filter_map(|(name, doc)| {
                let (doc, places) = self.placed(vec![doc], declaring).pop()?;
                Some((name, Shown::own(doc, places, false)))
            })
            .collect();
        if !read.docs.is_empty() {
            let deprecated = !read.partial && read.docs.iter().all(|doc| doc.deprecated.is_some());
            let docs = self
                .placed(read.docs, declaring)
                .into_iter()
                .map(|(doc, places)| Shown::own(doc, places, deprecated))
                .collect();
            return Docs { docs, params };
        }
        let mut taken: Vec<Shown> = Vec::new();
        for member in &read.bare {
            if let Some(found) = self.inherited_doc(member)
                && !taken.iter().any(|other| other.doc == found.doc)
            {
                taken.push(found);
            }
        }
        Docs {
            docs: taken,
            params,
        }
    }

    /// `read` of the open unit, whose tokens and tree are read again for
    /// nothing.
    pub(super) fn in_unit(&self, read: impl FnOnce(&DocReader<'_>, Text<'_>) -> Read) -> Docs {
        let (docs, parsed) = self.with_unit_reader(|reader, file| {
            let program = file.program;
            (read(reader, file), program)
        });
        let declaring = Declaring {
            path: self.root_path().unwrap_or_default(),
            statements: parsed.statements,
            pools: &parsed.pools,
        };
        self.shown(docs, &declaring)
    }

    /// `read` with the reader of the expanded unit.
    pub(super) fn with_unit_reader<'s, T>(
        &'s self,
        read: impl FnOnce(&DocReader<'_>, Text<'s>) -> T,
    ) -> T {
        let origin = Expanded {
            expanded: self.expanded,
            root: self
                .root_path()
                .and_then(|path| self.run.file_system().read(&path).ok()),
        };
        let parsed = self.parsed();
        let file = Text {
            text: &self.expanded.text,
            tokens: parsed.tokens,
            program: parsed.program,
        };
        let reader = DocReader::new(file.text, file.tokens, file.program, Some(&origin));
        read(&reader, file)
    }

    /// `read` of the file at `path` as the model reads it.
    pub(super) fn in_file(
        &self,
        path: &Path,
        read: impl FnOnce(&DocReader<'_>, Text<'_>) -> Read,
    ) -> Docs {
        if self
            .root_path()
            .is_some_and(|root| search::normalize_lexically(&root) == path)
        {
            return self.in_unit(read);
        }
        let Ok(text) = self.run.file_system().read(path) else {
            return Docs::default();
        };
        let file = DocFile::read(path, &text, &self.run.index_includes());
        let parsed = Text {
            text: file.text(),
            tokens: file.tokens(),
            program: file.program(),
        };
        let docs = read(&file.reader(), parsed);
        let declaring = Declaring {
            path: path.to_path_buf(),
            statements: file.program().statements,
            pools: &file.program().pools,
        };
        self.shown(docs, &declaring)
    }
}
