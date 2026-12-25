//! The doc comment of what a name means, read when a client asks for it.
//!
//! The reader is the one of `oxabl doc --json`. A declaration of the open unit
//! is read from the tokens and the tree that the unit has; a declaration of
//! another file is read from that file as the model reads it.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_analyze::ExpandedFile;
use oxabl_apimodel::{Doc, DocFile, DocReader, Origin, first_enum};
use oxabl_ast::{Span, StatementKind, declared_name};
use oxabl_common::VirtualSpan;
use oxabl_lexer::Token;
use oxabl_parser::Program;
use oxabl_semantic::SymbolKind;

use super::doc_links::{Declaring, Places};
use super::hover::{Hover, Source, member_named};
use super::{Navigation, search};
use crate::doc_render;

/// Where the doc of a name is.
#[derive(Debug, Clone, PartialEq, Eq)]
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

/// A text as the reader of docs takes it.
struct Text<'t> {
    text: &'t str,
    tokens: &'t [Token],
    program: &'t Program,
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
        let docs = self.docs_of(subject);
        let shown: Vec<String> = docs
            .iter()
            .filter_map(|(doc, places)| doc_render::markdown(doc, places))
            .collect();
        (!shown.is_empty()).then(|| shown.join("\n\n---\n\n"))
    }

    fn docs_of(&self, subject: &DocSubject) -> Vec<(Doc, Places)> {
        match subject {
            DocSubject::Local(name) => {
                let name = Span {
                    start: name.start,
                    end: name.end,
                };
                self.in_unit(|reader, _| reader.declaration(name).into_iter().collect())
            }
            DocSubject::Member { path, kind, name } => self.member_docs(path, *kind, name),
            DocSubject::Class(path) => self.in_file(path, |reader, file| {
                let name = file.program.top_level().find_map(|statement| {
                    matches!(
                        statement.kind,
                        StatementKind::Class { .. } | StatementKind::Interface { .. }
                    )
                    .then(|| declared_name(&statement.kind))?
                });
                name.map(|name| name.span)
                    .or_else(|| Some(first_enum(file.text, file.tokens)?.name))
                    .and_then(|name| reader.declaration(name))
                    .into_iter()
                    .collect()
            }),
            DocSubject::Program(path) => {
                self.in_file(path, |reader, _| reader.program_doc().into_iter().collect())
            }
            DocSubject::Procedure { path, name } => self.in_file(path, |reader, file| {
                let source = Source::new(file.text, file.tokens, &file.program.pools);
                let found = file.program.top_level().find_map(|statement| {
                    let StatementKind::Procedure { name: own, .. } = &statement.kind else {
                        return None;
                    };
                    source.name(own).eq_ignore_ascii_case(name).then_some(own)
                });
                found
                    .and_then(|own| reader.declaration(own.span))
                    .into_iter()
                    .collect()
            }),
        }
    }

    fn member_docs(&self, path: &Path, kind: SymbolKind, name: &str) -> Vec<(Doc, Places)> {
        self.in_file(path, |reader, file| {
            let source = Source::new(file.text, file.tokens, &file.program.pools);
            let body =
                file.program
                    .top_level()
                    .find_map(|statement| match statement.kind {
                        StatementKind::Class { body, .. }
                        | StatementKind::Interface { body, .. } => Some(body),
                        _ => None,
                    });
            let Some(body) = body else {
                let value = first_enum(file.text, file.tokens).and_then(|found| {
                    found.values.into_iter().find(|v| {
                        file.text[v.start as usize..v.end as usize].eq_ignore_ascii_case(name)
                    })
                });
                return value
                    .and_then(|value| reader.declaration(value))
                    .into_iter()
                    .collect();
            };
            file.program
                .pools
                .stmt_iter(body)
                .filter(|member| member_named(&source, member, kind, name))
                .filter_map(|member| declared_name(&member.kind))
                .filter_map(|own| reader.declaration(own.span))
                .collect()
        })
    }

    /// `read` of the open unit, whose tokens and tree are read again for
    /// nothing.
    fn in_unit(
        &self,
        read: impl FnOnce(&DocReader<'_>, Text<'_>) -> Vec<Doc>,
    ) -> Vec<(Doc, Places)> {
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
        let docs = read(&reader, file);
        let declaring = Declaring {
            path: self.root_path().unwrap_or_default(),
            statements: parsed.program.statements,
            pools: &parsed.program.pools,
        };
        self.placed(docs, &declaring)
    }

    /// `read` of the file at `path` as the model reads it.
    fn in_file(
        &self,
        path: &Path,
        read: impl FnOnce(&DocReader<'_>, Text<'_>) -> Vec<Doc>,
    ) -> Vec<(Doc, Places)> {
        if self
            .root_path()
            .is_some_and(|root| search::normalize_lexically(&root) == path)
        {
            return self.in_unit(read);
        }
        let Ok(text) = self.run.file_system().read(path) else {
            return Vec::new();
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
        self.placed(docs, &declaring)
    }
}
