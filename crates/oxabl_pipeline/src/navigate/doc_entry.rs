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
use oxabl_semantic::builtin::{
    BuiltinMemberId, BuiltinMemberKind, BuiltinTypeId, Catalog, MemberView, Tail, TypeView,
};
use oxabl_semantic::{Resolution, SiteTarget, SymbolKind};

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
    Class(BuiltinTypeId),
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
            if let Some((class, _)) = self.builtin_type_id_at(&file, at) {
                return Some(class_entry(&Catalog::shipped().ty(class)));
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

    /// Whether the member name at `virt` resolves to a declaration of the workspace. A member
    /// of a built-in class resolves to a row of the catalog, which has the page that the
    /// receiver names.
    fn member_resolves(&self, virt: u32) -> bool {
        let references = &self.model.semantic.references;
        let symbols = &self.model.semantic.symbols;
        self.innermost(
            virt,
            &|_| true,
            &|target, _| match target {
                SiteTarget::Reference(node) => Some(matches!(
                    references.get(*node)?,
                    Resolution::Resolved(sym) if symbols.builtin_member(*sym).is_none()
                )),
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
        let (class, _) = self.builtin_type_id_at(file, back)?;
        Some(Receiver::Class(class))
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

/// The bundle and the file name of the page of `class`.
fn class_page(class: &TypeView<'_>) -> (DocBundle, String) {
    let bundle = if class.in_abl_reference() {
        DocBundle::Reference
    } else {
        DocBundle::ApiReference
    };
    let mut page = String::new();
    class.write_page(&mut page);
    (bundle, page)
}

/// The URL of the page of `class` in the Progress documentation.
pub(crate) fn class_page_url(class: &TypeView<'_>) -> String {
    let (bundle, page) = class_page(class);
    let bundle = match bundle {
        DocBundle::Reference => "abl-reference",
        DocBundle::ApiReference => "openedge-abl-api-reference-128",
    };
    format!("https://docs-be.progress.com/bundle/{bundle}/page/{page}")
}

fn class_entry(class: &TypeView<'_>) -> DocEntry {
    let (bundle, page) = class_page(class);
    DocEntry {
        kind: DocEntryKind::Class,
        title: class.name().to_owned(),
        bundle,
        page,
        member: None,
    }
}

/// The member `name` of the class `id` and of its supertypes, nearest first.
/// A row of the kind that the source asks for (`called`) comes before another.
fn class_member_entry(id: BuiltinTypeId, name: &str, called: bool) -> Option<DocEntry> {
    let catalog = Catalog::shipped();
    let name_id = catalog.member_name(name)?;
    let class = catalog.ty(id);
    let tails = [Tail::FlagsEnum, Tail::Enum, Tail::Object]
        .into_iter()
        .filter(|tail| match tail {
            Tail::Object => true,
            Tail::Enum => enum_like(catalog, &class, "Progress.Lang.Enum"),
            Tail::FlagsEnum => enum_like(catalog, &class, "Progress.Lang.FlagsEnum"),
        })
        .flat_map(|tail| catalog.tail_named(tail, name_id));
    let wanted = |row: &MemberView<'_>| (row.kind() == BuiltinMemberKind::Method) == called;
    let member = catalog
        .members_named(id, name_id)
        .into_iter()
        .chain(tails)
        .map(|row| catalog.member(row))
        .min_by_key(|row| !wanted(row))?;
    Some(member_entry(&member, catalog))
}

/// The entry of one member row of the catalog: the page of its declaring type
/// and the member in it.
pub fn member_doc_entry(id: BuiltinMemberId) -> DocEntry {
    let catalog = Catalog::shipped();
    member_entry(&catalog.member(id), catalog)
}

fn member_entry(member: &MemberView<'_>, catalog: &Catalog<'_>) -> DocEntry {
    let owner = catalog.ty(member.owner());
    let mut entry = class_entry(&owner);
    entry.kind = DocEntryKind::Member;
    entry.title = format!("{}:{}", owner.name(), member.name());
    entry.member = Some(DocMember {
        name: member.name().to_owned(),
        kind: match member.kind() {
            BuiltinMemberKind::Method | BuiltinMemberKind::Constructor => DocMemberKind::Method,
            BuiltinMemberKind::Event => DocMemberKind::Event,
            BuiltinMemberKind::Property
            | BuiltinMemberKind::Variable
            | BuiltinMemberKind::EnumValue => DocMemberKind::Property,
        },
    });
    entry
}

/// Whether `class` is, or inherits from, the type named `name`.
fn enum_like(catalog: &Catalog<'_>, class: &TypeView<'_>, name: &str) -> bool {
    catalog
        .type_named("", name)
        .is_some_and(|other| class.is_subtype_of(other))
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

#[cfg(test)]
mod tests {
    use super::*;

    /// The pages of the crawl (`resources/progress_builtin_classes.json`) are the pages that the
    /// catalog writes, and each page is in the bundle that its suffix says: a page of the ABL
    /// Reference ends in the kind of the type, and a page of the API reference does not.
    #[test]
    fn the_catalog_writes_the_page_and_the_bundle_of_each_documented_type() {
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../resources/progress_builtin_classes.json"
        );
        let text = std::fs::read_to_string(path).expect("the crawl is in the repository");
        let crawl: serde_json::Value = serde_json::from_str(&text).expect("the crawl is JSON");
        let types = crawl["types"].as_object().expect("the crawl has types");
        assert!(types.len() > 1000, "{} types", types.len());
        let catalog = Catalog::shipped();
        let (mut reference, mut api) = (0, 0);
        for (name, entry) in types {
            let id = catalog
                .type_named("", name)
                .unwrap_or_else(|| panic!("{name} is documented and not in the catalog"));
            let class = catalog.ty(id);
            let page = entry["page"].as_str().expect("a page");
            let (bundle, written) = class_page(&class);
            assert_eq!(written, page, "{name}");
            let stem = page.trim_end_matches(".html");
            let in_reference = ["-class", "-interface", "-enumeration"]
                .iter()
                .any(|kind| stem.ends_with(kind));
            let expected = if in_reference {
                reference += 1;
                DocBundle::Reference
            } else {
                api += 1;
                DocBundle::ApiReference
            };
            assert_eq!(bundle, expected, "{name}: {page}");
        }
        assert!(reference > 100 && api > 100, "{reference} and {api} pages");
    }

    #[test]
    fn the_url_of_a_page_names_its_bundle() {
        let catalog = Catalog::shipped();
        let url = |name: &str| {
            let id = catalog.type_named("", name).expect("a type of the catalog");
            class_page_url(&catalog.ty(id))
        };
        assert_eq!(
            url("Progress.Lang.AppError"),
            "https://docs-be.progress.com/bundle/abl-reference/page/Progress.Lang.AppError-class.html"
        );
        assert_eq!(
            url("OpenEdge.Core.String"),
            "https://docs-be.progress.com/bundle/openedge-abl-api-reference-128/page/OpenEdge.Core.String.html"
        );
    }
}
