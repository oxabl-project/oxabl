//! The documentation entry of the name at a position: which page of the
//! Progress documentation explains a keyword, a built-in function, a system
//! handle, an attribute or method of a handle, a built-in class, or a member
//! of a built-in class.
//!
//! The answer names a page and carries no text of it. A client fetches the
//! page when a person asks for it. The rules for what a name means are those
//! of [`hover`](super::hover): the same resolution, and a name that resolves
//! to the workspace's own code has no entry.

use std::path::Path;

use oxabl_common::VirtualSpan;
use oxabl_lexer::Kind;
use oxabl_semantic::{
    BuiltinClass, BuiltinMemberKind, Resolution, SiteTarget, SymbolKind, builtin_surface,
};

use super::hover::find_doc;
use super::{Navigation, search};
use crate::handle_table::{HANDLE_ATTRIBUTES, HANDLE_METHODS};
use crate::keyword_docs::{DocKind, KeywordDoc};

/// What a documentation entry describes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DocEntryKind {
    Statement,
    Function,
    SystemHandle,
    /// An attribute of a handle.
    Attribute,
    /// A method of a handle.
    Method,
    Class,
    /// A method, property or event of a built-in class.
    Member,
}

/// Which documentation bundle of a version holds the page.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DocBundle {
    /// The ABL Reference.
    Reference,
    /// The API reference, which documents the `OpenEdge.*` classes.
    ApiReference,
}

/// What a member of a built-in class is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DocMemberKind {
    Method,
    Property,
    Event,
}

/// A member of a built-in class that an entry names. The entry's page is the
/// page of the class; the page of the member is found from it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DocMember {
    pub name: String,
    pub kind: DocMemberKind,
}

/// The page that explains the name at a position.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DocEntry {
    pub kind: DocEntryKind,
    pub title: String,
    pub bundle: DocBundle,
    /// The file name of the page, as the documentation site names it.
    pub page: String,
    pub member: Option<DocMember>,
}

/// What stands before the `:` of a member access.
enum Receiver {
    /// A variable or a type name of a built-in class.
    Class(&'static BuiltinClass),
    /// A variable whose declared type is a class that has no built-in page: an
    /// object, never a handle, whether or not the class resolves.
    Declared,
    /// Anything else: a handle, a variable of unknown type, a call.
    Other,
}

impl Navigation<'_, '_> {
    /// The documentation entry of the name at byte `offset` of `file`, which
    /// is the root or an include its expansion reads. `None` when the name
    /// has no page: a name of the workspace's own code, a name that does not
    /// resolve, or nothing at the position.
    pub fn doc_entry(&self, file: &Path, offset: u32) -> Option<DocEntry> {
        let file = search::normalize_lexically(file);
        if self.include_at(&file, offset).is_some() {
            return None;
        }
        let ids = self.file_ids(&file);
        // A cursor just after a name, as a click at its end gives, still means it.
        for at in [Some(offset), offset.checked_sub(1)].into_iter().flatten() {
            let Some(virt) = ids
                .iter()
                .find_map(|id| self.expanded.expanded_offset(*id, at))
            else {
                continue;
            };
            if let Some(entry) = self.member_doc(&file, at, virt) {
                return Some(entry);
            }
            if let Some(doc) = self.keyword_doc_at(virt) {
                return Some(keyword_entry(doc));
            }
            if let Some((name, _)) = self.builtin_type_at(&file, at)
                && let Some(entry) = oxabl_semantic::builtin_class(name).map(class_entry)
            {
                return Some(entry);
            }
        }
        None
    }

    /// The statement, built-in function or system handle at `virt`.
    fn keyword_doc_at(&self, virt: u32) -> Option<&'static KeywordDoc> {
        let symbols = &self.model.semantic.symbols;
        let references = &self.model.semantic.references;
        let by_symbol = |sym| {
            (symbols.get(sym).kind == SymbolKind::BuiltIn)
                .then(|| find_doc(DocKind::SystemHandle, symbols.get(sym).name.as_ref()))
                .flatten()
        };
        let found = self.innermost(
            virt,
            &by_symbol,
            &|target, span| match target {
                SiteTarget::Reference(node) => match references.get(*node)? {
                    Resolution::Resolved(sym) => Some(by_symbol(*sym)),
                    Resolution::Unresolved {
                        name,
                        reason: oxabl_semantic::UnresolvedReason::External,
                    } => Some(self.builtin_function_doc(*node, name.as_ref(), span, virt)),
                    Resolution::Unresolved { .. } => None,
                },
                _ => None,
            },
            &Option::is_some,
            || None,
        );
        found.flatten().or_else(|| self.statement_doc(virt))
    }

    /// The attribute or method of a handle, or the member of a built-in
    /// class, that the word at `virt` names after a `:`.
    fn member_doc(&self, file: &Path, at: u32, virt: u32) -> Option<DocEntry> {
        let tokens = self.parsed().tokens;
        let words: Vec<_> = tokens.iter().filter(|t| t.kind != Kind::Comment).collect();
        let here = words.iter().position(|t| t.start <= virt && virt < t.end)?;
        let name = self.text(VirtualSpan::new(words[here].start, words[here].end))?;
        if !is_word(name) {
            return None;
        }
        let colon = here.checked_sub(1)?;
        if !matches!(words[colon].kind, Kind::Colon | Kind::DoubleColon) {
            return None;
        }
        // A member that the workspace's own code declares has its own hover.
        if self.member_resolves(virt) {
            return None;
        }
        let called = words
            .get(here + 1)
            .is_some_and(|t| t.kind == Kind::LeftParen);
        let receiver = colon.checked_sub(1).and_then(|before| {
            self.receiver(
                file,
                at,
                virt,
                VirtualSpan::new(words[before].start, words[before].end),
            )
        });
        match receiver {
            Some(Receiver::Class(class)) => class_member_entry(class, name, called),
            Some(Receiver::Declared) => None,
            _ => handle_member_entry(name, called),
        }
    }

    /// Whether the member name at `virt` resolves to a declaration.
    fn member_resolves(&self, virt: u32) -> bool {
        let references = &self.model.semantic.references;
        self.innermost(
            virt,
            &|_| true,
            &|target, _| match target {
                SiteTarget::Reference(node) => {
                    Some(matches!(references.get(*node)?, Resolution::Resolved(_)))
                }
                _ => None,
            },
            &|resolved| *resolved,
            || false,
        )
        .unwrap_or(false)
    }

    /// What the word `[start, end)` before a `:` is, when it is the name of a
    /// variable or a type of a built-in class.
    fn receiver(&self, file: &Path, at: u32, virt: u32, word: VirtualSpan) -> Option<Receiver> {
        let symbols = &self.model.semantic.symbols;
        let by_symbol = |sym| match symbols.builtin_type(sym) {
            Some(class) => Receiver::Class(class),
            None if declares_class(symbols.get(sym)) => Receiver::Declared,
            None => Receiver::Other,
        };
        let is_class = |receiver: &Receiver| !matches!(receiver, Receiver::Other);
        let found = self.innermost(
            word.start,
            &by_symbol,
            &|target, _| match target {
                SiteTarget::Reference(node) => match self.model.semantic.references.get(*node)? {
                    Resolution::Resolved(sym) => Some(by_symbol(*sym)),
                    Resolution::Unresolved { .. } => None,
                },
                _ => None,
            },
            &is_class,
            || Receiver::Other,
        );
        if let Some(receiver @ (Receiver::Class(_) | Receiver::Declared)) = found {
            return Some(receiver);
        }
        // A type name: `OpenEdge.Core.String:Method`. The word lies before the
        // cursor in the same text, so the offsets keep their distance.
        let back = at.checked_sub(virt.checked_sub(word.end.checked_sub(1)?)?)?;
        let (name, _) = self.builtin_type_at(file, back)?;
        oxabl_semantic::builtin_class(name).map(Receiver::Class)
    }
}

/// Whether the declaration of `symbol` names a class as its type. A class
/// that the workspace cannot find leaves the type `Unknown`, and no handle
/// variable has that type: the declared type of a handle is `Handle`.
fn declares_class(symbol: &oxabl_semantic::Symbol) -> bool {
    use oxabl_semantic::{ResolvedType, SymbolKind};
    match symbol.data_type {
        Some(ResolvedType::Class(_)) => true,
        Some(ResolvedType::Unknown) => matches!(
            symbol.kind,
            SymbolKind::Variable | SymbolKind::Parameter | SymbolKind::Property
        ),
        _ => false,
    }
}

fn keyword_entry(doc: &'static KeywordDoc) -> DocEntry {
    let (_, page) = split_url(doc.url);
    DocEntry {
        kind: match doc.kind {
            DocKind::Statement => DocEntryKind::Statement,
            DocKind::Function => DocEntryKind::Function,
            DocKind::SystemHandle => DocEntryKind::SystemHandle,
        },
        title: doc.title.to_owned(),
        bundle: DocBundle::Reference,
        page: page.to_owned(),
        member: None,
    }
}

fn class_entry(class: &'static BuiltinClass) -> DocEntry {
    let url = class.url();
    let (bundle, page) = split_url(&url);
    DocEntry {
        kind: DocEntryKind::Class,
        title: class.name.to_owned(),
        bundle: bundle_of(bundle),
        page: page.to_owned(),
        member: None,
    }
}

fn class_member_entry(class: &'static BuiltinClass, name: &str, called: bool) -> Option<DocEntry> {
    let (members, _) = builtin_surface(class);
    let wanted = |kind: BuiltinMemberKind| (kind == BuiltinMemberKind::Method) == called;
    let (owner, member) = members
        .iter()
        .filter(|(_, member)| member.name.eq_ignore_ascii_case(name))
        .min_by_key(|(_, member)| !wanted(member.kind))?;
    let mut entry = class_entry(owner);
    entry.kind = DocEntryKind::Member;
    entry.title = format!("{}:{}", owner.name, member.name);
    entry.member = Some(DocMember {
        name: member.name.to_owned(),
        kind: match member.kind {
            BuiltinMemberKind::Method => DocMemberKind::Method,
            BuiltinMemberKind::Property => DocMemberKind::Property,
            BuiltinMemberKind::Event => DocMemberKind::Event,
        },
    });
    Some(entry)
}

fn handle_member_entry(name: &str, called: bool) -> Option<DocEntry> {
    let attribute = HANDLE_ATTRIBUTES
        .iter()
        .find(|a| a.name.eq_ignore_ascii_case(name));
    let method = HANDLE_METHODS
        .iter()
        .find(|m| m.name.eq_ignore_ascii_case(name));
    let (kind, key, title) = match (attribute, method) {
        (Some(a), Some(_)) if !called => (DocEntryKind::Attribute, a.key, a.name),
        (Some(_), Some(m)) | (None, Some(m)) => (DocEntryKind::Method, m.key, m.name),
        (Some(a), None) => (DocEntryKind::Attribute, a.key, a.name),
        (None, None) => return None,
    };
    let noun = if kind == DocEntryKind::Method {
        "method"
    } else {
        "attribute"
    };
    Some(DocEntry {
        kind,
        title: format!("{title} {noun}"),
        bundle: DocBundle::Reference,
        page: format!("{key}.html"),
        member: None,
    })
}

fn is_word(text: &str) -> bool {
    !text.is_empty()
        && text
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_'))
}

/// The bundle and the page file name of a documentation URL
/// (`https://host/bundle/<bundle>/page/<page>`).
fn split_url(url: &str) -> (&str, &str) {
    let rest = url.split_once("/bundle/").map_or("", |(_, rest)| rest);
    rest.split_once("/page/").unwrap_or(("", ""))
}

fn bundle_of(bundle: &str) -> DocBundle {
    if bundle.contains("api-reference") {
        DocBundle::ApiReference
    } else {
        DocBundle::Reference
    }
}
