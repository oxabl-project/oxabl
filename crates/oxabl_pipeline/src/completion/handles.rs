//! The members after a system handle, a handle and a value of a documented
//! built-in class. See `docs/design/handle-completion.md`.
//!
//! The receiver is read from the tokens of the current text, as in
//! [`super::members`]. The type a handle holds comes from the statements of
//! the base that store into the variable (`CREATE BUFFER h`, `h = BUFFER
//! b:HANDLE`). The handle tables are static ([`crate::handle_table`]); the
//! built-in classes are read from the catalog of `oxabl_semantic`
//! (`oxabl_semantic::builtin::Catalog`).

use std::collections::HashMap;
use std::sync::Arc;

use oxabl_common::VirtualSpan;
use oxabl_lexer::Kind;
use oxabl_semantic::builtin::{
    AccessModifier, BuiltinMemberId, BuiltinMemberKind, BuiltinNameId, BuiltinShape, BuiltinType,
    BuiltinTypeId, Catalog, Extent, MemberView, TypeView,
};
use oxabl_semantic::{
    ClassResolution, NamespaceId, PrimitiveTy, Resolution, ResolvedType, ScopeId, SiteTarget,
    SymbolId, SymbolKind,
};

use super::context::is_word_byte;
use super::rank::{fit, nearness};
use super::{Candidate, CompletionBase, Engine, ItemData, ItemKind};
use crate::handle_table::{
    HANDLE_ATTRIBUTES, HANDLE_METHODS, HANDLE_TYPES, HandleAttribute, HandleGroup, HandleMethod,
    HandleType,
};

/// How many handle variables one inference follows through `h = h2`.
const MAX_COPY_DEPTH: u8 = 4;
/// The most tokens of a value that `h = <value>` reads; a longer value is not
/// a form that oxabl types.
const MAX_VALUE_TOKENS: usize = 24;
/// How many `same_as` links one handle type follows.
const MAX_SAME_AS: usize = 4;
/// The most classes one walk up the `INHERITS` chain of the class of the file
/// reads, to find its built-in parent.
const MAX_PARENTS: usize = 32;

/// The event that a test counts: one read of the statement at a site.
pub const STORED_AT: &str = "handles.stored_at";

/// What a receiver that is no class of the workspace is.
#[derive(Clone, Copy)]
enum Special {
    /// A handle whose type the code shows.
    Handle(&'static HandleType),
    /// A handle whose type is not known.
    AnyHandle,
    /// A value of a built-in class (`statics: false`), or its type name.
    Builtin { class: BuiltinTypeId, statics: bool },
}

/// The attributes and methods whose value is a handle of a known type, for
/// a chain (`h:DEFAULT-BUFFER-HANDLE:`) and an assignment. The reference
/// pages give their type as `HANDLE` only.
const HANDLE_RESULTS: &[(&str, &str)] = &[
    ("BUFFER-FIELD", "BUFFER-FIELD"),
    ("DEFAULT-BUFFER-HANDLE", "BUFFER"),
    ("FIRST-BUFFER", "BUFFER"),
    ("FIRST-DATASET", "PRODATASET"),
    ("FIRST-DATA-SOURCE", "DATA-SOURCE"),
    ("FIRST-PROCEDURE", "PROCEDURE"),
    ("FIRST-QUERY", "QUERY"),
    ("FIRST-SERVER", "SERVER"),
    ("FIRST-SERVER-SOCKET", "SERVER-SOCKET"),
    ("FIRST-SOCKET", "SOCKET"),
    ("GET-BUFFER-HANDLE", "BUFFER"),
    ("GET-RELATION", "DATA-RELATION"),
    ("GET-TOP-BUFFER", "BUFFER"),
    ("LAST-PROCEDURE", "PROCEDURE"),
    ("QUERY", "QUERY"),
    ("TABLE-HANDLE", "TEMP-TABLE"),
];

/// The keywords that name a static object before its name, as in `BUFFER
/// b:HANDLE`, and the handle type of the object.
const STATIC_OBJECTS: &[(&str, &str)] = &[
    ("BROWSE", "BROWSE"),
    ("BUFFER", "BUFFER"),
    ("DATA-SOURCE", "DATA-SOURCE"),
    ("DATASET", "PRODATASET"),
    ("FRAME", "FRAME"),
    ("MENU", "MENU"),
    ("MENU-ITEM", "MENU-ITEM"),
    ("QUERY", "QUERY"),
    ("STREAM", "STREAM"),
    ("SUB-MENU", "SUB-MENU"),
    ("TEMP-TABLE", "TEMP-TABLE"),
];

/// The handle type named `name` (upper case, as the table writes it).
fn handle_type(name: &str) -> Option<&'static HandleType> {
    HANDLE_TYPES
        .binary_search_by(|t| t.name.cmp(name))
        .ok()
        .map(|at| &HANDLE_TYPES[at])
}

fn attribute(key: &str) -> Option<(usize, &'static HandleAttribute)> {
    let at = HANDLE_ATTRIBUTES
        .binary_search_by(|a| a.key.cmp(key))
        .ok()?;
    Some((at, &HANDLE_ATTRIBUTES[at]))
}

fn method(key: &str) -> Option<(usize, &'static HandleMethod)> {
    let at = HANDLE_METHODS.binary_search_by(|m| m.key.cmp(key)).ok()?;
    Some((at, &HANDLE_METHODS[at]))
}

/// The handle type of a word that the table names, after `CREATE` or
/// before a static object's name: `DATASET` is the ProDataSet object.
fn handle_type_of_word(word: &str) -> Option<&'static HandleType> {
    let upper = word.to_ascii_uppercase();
    let name = STATIC_OBJECTS
        .iter()
        .find(|(keyword, _)| *keyword == upper)
        .map_or(upper.as_str(), |(_, name)| *name);
    handle_type(name).filter(|t| t.group != HandleGroup::System)
}

/// The system handles whose page names an abbreviation, and the full name.
const FULL_NAMES: &[(&str, &str)] = &[("FILE-INFO", "FILE-INFORMATION")];

/// Whether `text` is the name of the system handle `handle`, or a spelling
/// of its full name that is at least as long as the page's name.
fn spells(handle: &HandleType, text: &str) -> bool {
    handle.name.eq_ignore_ascii_case(text)
        || FULL_NAMES.iter().any(|(short, full)| {
            *short == handle.name
                && text.len() >= short.len()
                && full
                    .get(..text.len())
                    .is_some_and(|head| head.eq_ignore_ascii_case(text))
        })
}

/// Whether the token `kind` with the text `text` names a system handle, also
/// by an abbreviation the lexer reads as that keyword.
pub(super) fn system_handle(text: &str, kind: Kind) -> Option<&'static HandleType> {
    HANDLE_TYPES
        .iter()
        .filter(|t| t.group == HandleGroup::System)
        .find(|t| {
            spells(t, text)
                || kind != Kind::Identifier
                    && oxabl_lexer::tokenize(t.name)
                        .first()
                        .is_some_and(|token| token.kind == kind)
        })
}

/// The type whose members `handle` has: itself, or the type its page names.
/// `None` when the members depend on the object (`SELF`).
fn members_type(handle: &'static HandleType) -> Option<&'static HandleType> {
    let mut current = handle;
    for _ in 0..MAX_SAME_AS {
        if current.any_type {
            return None;
        }
        match current.same_as.and_then(handle_type) {
            Some(next) => current = next,
            None => return Some(current),
        }
    }
    None
}

/// What a request reads to type a handle receiver.
struct HandleTyping<'a, 'e, 'b, 's, 'ba> {
    engine: &'a Engine<'e, 'b, 's, 'ba>,
    base: &'a CompletionBase<'b, 's, 'ba>,
    scope: ScopeId,
    /// The expanded byte of the cursor.
    place: u32,
    /// The sites of the base that reference each symbol, as indexes of
    /// `SymbolTable::sites`, made on first use.
    sites_of: std::cell::OnceCell<HashMap<SymbolId, Vec<usize>>>,
    /// The symbol that each site names, by the start of the site.
    symbol_at: std::cell::OnceCell<HashMap<u32, SymbolId>>,
    /// The inference of a variable at a copy depth: a request reads each
    /// variable at most `MAX_COPY_DEPTH + 1` times.
    memo: std::cell::RefCell<HashMap<(SymbolId, u8), Special>>,
}

/// What a statement of the base stores into a handle variable.
enum Stored {
    /// The statement does not store into it, or stores the Unknown value.
    Nothing,
    Type(&'static HandleType),
    /// It stores a handle whose type oxabl cannot read.
    Unknown,
}

impl HandleTyping<'_, '_, '_, '_, '_> {
    fn text(&self, token: usize) -> &str {
        self.engine.tokens[token].slice(self.engine.request.text)
    }

    fn kind(&self, token: usize) -> Kind {
        self.engine.tokens[token].kind
    }

    fn joined(&self, a: usize, b: usize) -> bool {
        self.engine.tokens[a].end == self.engine.tokens[b].start
    }

    fn is_name(&self, token: usize) -> bool {
        let text = self.text(token);
        !text.is_empty()
            && text.bytes().all(is_word_byte)
            && text.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
    }

    /// The first token of the dotted name that ends at `end`.
    fn dotted_start(&self, end: usize) -> usize {
        let mut start = end;
        while start >= 2
            && self.kind(start - 1) == Kind::Period
            && self.is_name(start - 2)
            && self.joined(start - 2, start - 1)
            && self.joined(start - 1, start)
        {
            start -= 2;
        }
        start
    }

    /// What the receiver whose last token is `end` is. `depth` counts the
    /// links of a chain.
    fn receiver(&self, end: usize, depth: u8) -> Option<Special> {
        if depth > MAX_COPY_DEPTH {
            return None;
        }
        if self.kind(end) == Kind::RightParen {
            return self.call_link(end, depth);
        }
        if !self.is_name(end) {
            return None;
        }
        if end >= 2
            && self.kind(end - 1) == Kind::Colon
            && self.joined(end - 2, end - 1)
            && self.joined(end - 1, end)
        {
            return self.link(end - 2, end, depth);
        }
        let start = self.dotted_start(end);
        let tokens = self.engine.tokens;
        let raw = &self.engine.request.text[tokens[start].start as usize..tokens[end].end as usize];
        if start != end {
            return self.builtin_type_name(raw);
        }
        if end >= 1 && !self.joined(end - 1, end) {
            let before = self.text(end - 1).to_ascii_uppercase();
            if let Some((_, name)) = STATIC_OBJECTS.iter().find(|(k, _)| *k == before) {
                // `DO WITH FRAME f:` and `FOR EACH c WITH FRAME f:` end a
                // block header; the colon starts no member.
                if super::context::in_block_header(
                    self.engine.request.text,
                    self.engine.tokens,
                    end - 1,
                ) {
                    return None;
                }
                return handle_type(name).map(Special::Handle);
            }
        }
        let tree = &self.base.navigation.model.semantic.scope_tree;
        let declared = tree
            .resolve_name(self.scope, NamespaceId::Values, raw)
            .filter(|sym| self.symbols().get(*sym).declaration != oxabl_ast::NodeId::DUMMY);
        match declared {
            Some(sym) => self.value(sym),
            None => match system_handle(raw, self.kind(end)) {
                Some(handle) => Some(Special::Handle(handle)),
                None => self.builtin_type_name(raw),
            },
        }
    }

    fn symbols(&self) -> &oxabl_semantic::SymbolTable {
        &self.base.navigation.model.semantic.symbols
    }

    /// A variable, parameter or property that the cursor sees.
    fn value(&self, sym: SymbolId) -> Option<Special> {
        let symbol = self.symbols().get(sym);
        let semantic = &self.base.navigation.model.semantic;
        let in_class =
            semantic.scope_tree.get(symbol.declared_in).kind() == oxabl_semantic::ScopeKind::Class;
        if !(in_class || symbol.name_span.end <= self.place)
            || self
                .engine
                .mapped
                .is_some_and(|m| m.in_changed(self.base, symbol.name_span.start))
        {
            return None;
        }
        if let Some(class) = self.symbols().builtin_type(sym) {
            return Some(Special::Builtin {
                class,
                statics: false,
            });
        }
        match symbol.data_type {
            Some(ResolvedType::Primitive(PrimitiveTy::Handle)) => Some(self.inferred(sym, 0)),
            _ => None,
        }
    }

    /// A built-in type name as a receiver of static members.
    fn builtin_type_name(&self, raw: &str) -> Option<Special> {
        let imports = self.symbols().imports().cloned().unwrap_or_default();
        let class = imports.builtin_type(raw)?;
        Some(Special::Builtin {
            class,
            statics: true,
        })
    }

    /// `recv:member(...)` as a receiver.
    fn call_link(&self, close: usize, depth: u8) -> Option<Special> {
        let mut open = close;
        let mut nested = 0u32;
        loop {
            match self.kind(open) {
                Kind::RightParen => nested += 1,
                Kind::LeftParen => {
                    nested -= 1;
                    if nested == 0 {
                        break;
                    }
                }
                _ => {}
            }
            open = open.checked_sub(1)?;
        }
        let name = open.checked_sub(1)?;
        if !(name >= 2
            && self.is_name(name)
            && self.joined(name, open)
            && self.kind(name - 1) == Kind::Colon
            && self.joined(name - 2, name - 1)
            && self.joined(name - 1, name))
        {
            return None;
        }
        self.link(name - 2, name, depth)
    }

    /// `recv:member` as a receiver: a handle when the member's value is one.
    fn link(&self, recv: usize, member: usize, depth: u8) -> Option<Special> {
        let owner = match self.receiver(recv, depth + 1)? {
            Special::Handle(handle) => members_type(handle),
            Special::AnyHandle => None,
            Special::Builtin { .. } => return None,
        };
        let name = self.text(member).to_ascii_uppercase();
        let data_type = member_type(owner, &name)?;
        // A COM-HANDLE is a COM object, not an ABL handle.
        if !["HANDLE", "WIDGET-HANDLE"]
            .iter()
            .any(|ty| data_type.trim().eq_ignore_ascii_case(ty))
        {
            return None;
        }
        Some(result_of(&name).map_or(Special::AnyHandle, Special::Handle))
    }
}

/// The data type of the attribute or method `name` of `owner`, or of any
/// handle type when `owner` is not known.
fn member_type(owner: Option<&'static HandleType>, name: &str) -> Option<&'static str> {
    let attributes: Box<dyn Iterator<Item = &'static HandleAttribute>> = match owner {
        Some(t) => Box::new(
            t.attributes
                .iter()
                .filter_map(|k| attribute(k).map(|a| a.1)),
        ),
        None => Box::new(HANDLE_ATTRIBUTES.iter()),
    };
    let methods: Box<dyn Iterator<Item = &'static HandleMethod>> = match owner {
        Some(t) => Box::new(t.methods.iter().filter_map(|k| method(k).map(|m| m.1))),
        None => Box::new(HANDLE_METHODS.iter()),
    };
    attributes
        .map(|a| (a.name, a.data_type))
        .chain(methods.map(|m| (m.name, m.returns)))
        .find(|(n, _)| n.eq_ignore_ascii_case(name))
        .map(|(_, ty)| ty)
}

/// The handle type that the attribute or method `name` gives.
fn result_of(name: &str) -> Option<&'static HandleType> {
    HANDLE_RESULTS
        .iter()
        .find(|(member, _)| member.eq_ignore_ascii_case(name))
        .and_then(|(_, ty)| handle_type(ty))
}

/// The expanded tokens of the base, with the text they are of.
struct Expanded<'t> {
    tokens: &'t [oxabl_lexer::Token],
    text: &'t str,
}

impl Expanded<'_> {
    fn text(&self, at: usize) -> &str {
        self.tokens[at].slice(self.text)
    }

    /// The token before `at` that is no comment.
    fn before(&self, at: usize) -> Option<usize> {
        (0..at)
            .rev()
            .find(|i| self.tokens[*i].kind != Kind::Comment)
    }

    /// The token after `at` that is no comment.
    fn after(&self, at: usize) -> Option<usize> {
        (at + 1..self.tokens.len()).find(|i| self.tokens[*i].kind != Kind::Comment)
    }
}

impl HandleTyping<'_, '_, '_, '_, '_> {
    /// The type of the handle variable `sym`, from every statement of the base
    /// that stores into it: the type when they all store one type, else any.
    fn inferred(&self, sym: SymbolId, depth: u8) -> Special {
        let navigation = self.base.navigation;
        let semantic = &navigation.model.semantic;
        let expanded = Expanded {
            tokens: navigation.parsed().tokens,
            text: &navigation.expanded.text,
        };
        if let Some(known) = self.memo.borrow().get(&(sym, depth)) {
            return *known;
        }
        let sites = semantic.symbols.sites();
        let mut found: Option<&'static HandleType> = None;
        let mut answer = None;
        let indexes = self.sites_of();
        for at in indexes.get(&sym).map_or(&[][..], Vec::as_slice) {
            let site = &sites[*at];
            let stored = match self.stored_at(&expanded, site.span, site.write, depth) {
                Stored::Nothing => continue,
                Stored::Type(handle) => members_type(handle),
                Stored::Unknown => None,
            };
            match (stored, found) {
                (Some(t), None) => found = Some(t),
                (Some(t), Some(f)) if std::ptr::eq(t, f) => {}
                _ => {
                    answer = Some(Special::AnyHandle);
                    break;
                }
            }
        }
        let answer = answer.unwrap_or_else(|| found.map_or(Special::AnyHandle, Special::Handle));
        self.memo.borrow_mut().insert((sym, depth), answer);
        answer
    }

    /// The sites that reference each symbol, in the order of the sites.
    fn sites_of(&self) -> &HashMap<SymbolId, Vec<usize>> {
        self.sites_of.get_or_init(|| {
            let semantic = &self.base.navigation.model.semantic;
            let mut map: HashMap<SymbolId, Vec<usize>> = HashMap::new();
            for (at, site) in semantic.symbols.sites().iter().enumerate() {
                if let SiteTarget::Reference(node) = site.target
                    && let Some(Resolution::Resolved(sym)) = semantic.references.get(node)
                {
                    map.entry(*sym).or_default().push(at);
                }
            }
            map
        })
    }

    /// What the statement at the name `span` stores into the variable.
    fn stored_at(&self, e: &Expanded<'_>, span: VirtualSpan, write: bool, depth: u8) -> Stored {
        oxabl_common::test_tally::count(STORED_AT);
        let at = e.tokens.partition_point(|t| t.start < span.start);
        if e.tokens.get(at).is_none_or(|t| t.start != span.start) {
            return Stored::Nothing;
        }
        let prev = e.before(at);
        let prev2 = prev.and_then(|p| e.before(p));
        let kind = |i: Option<usize>| i.map(|i| e.tokens[i].kind);
        if kind(prev2) == Some(Kind::Create) {
            let word = prev.map_or("", |p| e.text(p));
            return handle_type_of_word(word).map_or(Stored::Unknown, Stored::Type);
        }
        if kind(prev) == Some(Kind::Set) {
            let name = match kind(prev2) {
                Some(Kind::Persistent) => "PROCEDURE",
                Some(Kind::Asynchronous) => "ASYNCHRONOUS-REQUEST",
                _ => return Stored::Unknown,
            };
            return handle_type(name).map_or(Stored::Unknown, Stored::Type);
        }
        if kind(prev2) == Some(Kind::Delete) {
            return Stored::Nothing;
        }
        if !write {
            return Stored::Nothing;
        }
        match e.after(at) {
            Some(eq) if e.tokens[eq].kind == Kind::Equals => self.assigned(e, eq, depth),
            _ => Stored::Unknown,
        }
    }

    /// What `h = <value>` stores, the `=` being token `eq`. The value is read
    /// whole: a form is typed only when the value ends where the form does,
    /// so `BUFFER b:HANDLE:BUFFER-FIELD(1)` is not a buffer.
    fn assigned(&self, e: &Expanded<'_>, eq: usize, depth: u8) -> Stored {
        let mut value: Vec<usize> = Vec::new();
        let mut next = e.after(eq);
        while let Some(at) = next {
            let kind = e.tokens[at].kind;
            if kind == Kind::Period {
                let touches_name = e
                    .after(at)
                    .is_some_and(|after| e.tokens[after].start == e.tokens[at].end);
                if touches_name {
                    return Stored::Unknown;
                }
                break;
            }
            let starts_next_pair = !value.is_empty()
                && e.after(at)
                    .is_some_and(|after| e.tokens[after].kind == Kind::Equals);
            if kind == Kind::NoError || starts_next_pair {
                break;
            }
            if value.len() == MAX_VALUE_TOKENS {
                return Stored::Unknown;
            }
            value.push(at);
            next = e.after(at);
        }
        let word = |i: usize| value.get(i).map(|at| e.text(*at).to_ascii_uppercase());
        let colon = |i: usize| {
            value
                .get(i)
                .is_some_and(|at| e.tokens[*at].kind == Kind::Colon)
        };
        match value.len() {
            0 => Stored::Unknown,
            1 if word(0).as_deref() == Some("?") => Stored::Nothing,
            1 => self.copied(e, value[0], depth),
            4 if colon(2) && word(3).as_deref() == Some("HANDLE") => {
                match STATIC_OBJECTS
                    .iter()
                    .find(|(k, _)| Some(*k) == word(0).as_deref())
                {
                    Some((_, name)) => handle_type(name).map_or(Stored::Unknown, Stored::Type),
                    None => Stored::Unknown,
                }
            }
            3 if colon(1) && word(2).as_deref() == Some("HANDLE") => {
                self.object_handle(e.tokens[value[0]].start)
            }
            _ if colon(1) && value.len() >= 3 && ends_after_call(e, &value, 3) => word(2)
                .and_then(|name| result_of(&name))
                .map_or(Stored::Unknown, Stored::Type),
            _ => Stored::Unknown,
        }
    }

    /// `h = name`: a system handle, or another handle variable.
    fn copied(&self, e: &Expanded<'_>, at: usize, depth: u8) -> Stored {
        let token = &e.tokens[at];
        match self.symbol_at(token.start) {
            Some(other) if depth < MAX_COPY_DEPTH => {
                let symbol = self.symbols().get(other);
                if symbol.declaration == oxabl_ast::NodeId::DUMMY {
                    return system_handle(e.text(at), token.kind)
                        .map_or(Stored::Unknown, Stored::Type);
                }
                match self.inferred(other, depth + 1) {
                    Special::Handle(handle) => Stored::Type(handle),
                    Special::AnyHandle | Special::Builtin { .. } => Stored::Unknown,
                }
            }
            _ => system_handle(e.text(at), token.kind).map_or(Stored::Unknown, Stored::Type),
        }
    }

    /// `name:HANDLE` of a buffer, a query, a dataset or another static object.
    fn object_handle(&self, start: u32) -> Stored {
        let Some(sym) = self.symbol_at(start) else {
            return Stored::Unknown;
        };
        let name = match self.symbols().get(sym).kind {
            SymbolKind::Buffer | SymbolKind::TempTable => "BUFFER",
            SymbolKind::Dataset => "PRODATASET",
            SymbolKind::DataSource => "DATA-SOURCE",
            SymbolKind::Frame => "FRAME",
            SymbolKind::Stream => "STREAM",
            _ => return Stored::Unknown,
        };
        handle_type(name).map_or(Stored::Unknown, Stored::Type)
    }

    /// The symbol the name that starts at expanded byte `start` resolves to.
    fn symbol_at(&self, start: u32) -> Option<SymbolId> {
        let map = self.symbol_at.get_or_init(|| {
            let semantic = &self.base.navigation.model.semantic;
            let mut map = HashMap::new();
            for site in semantic.symbols.sites() {
                let sym = match site.target {
                    SiteTarget::Reference(node) => match semantic.references.get(node) {
                        Some(Resolution::Resolved(sym)) => Some(*sym),
                        _ => None,
                    },
                    SiteTarget::Symbol(sym) => Some(sym),
                    _ => None,
                };
                if let Some(sym) = sym {
                    map.entry(site.span.start).or_insert(sym);
                }
            }
            map
        });
        map.get(&start).copied()
    }
}

/// Whether the tokens `value` end after the member name that is at index 2,
/// with or without a parenthesized argument list that starts at `open`.
fn ends_after_call(e: &Expanded<'_>, value: &[usize], open: usize) -> bool {
    if value.len() == open {
        return true;
    }
    if e.tokens[value[open]].kind != Kind::LeftParen {
        return false;
    }
    let mut nested = 0u32;
    for (i, at) in value.iter().enumerate().skip(open) {
        match e.tokens[*at].kind {
            Kind::LeftParen => nested += 1,
            Kind::RightParen => {
                nested -= 1;
                if nested == 0 {
                    return i == value.len() - 1;
                }
            }
            _ => {}
        }
    }
    false
}

impl Engine<'_, '_, '_, '_> {
    /// The members of a receiver that is a system handle, a handle or a value
    /// or type name of a built-in class. `None` for any other receiver.
    pub(super) fn special_members(
        &self,
        base: &CompletionBase<'_, '_, '_>,
        receiver: usize,
        scope: ScopeId,
        place: u32,
    ) -> Option<(Vec<Candidate>, bool)> {
        let typing = HandleTyping {
            engine: self,
            base,
            scope,
            place,
            sites_of: Default::default(),
            symbol_at: Default::default(),
            memo: Default::default(),
        };
        let incomplete = self.base_incomplete();
        match typing.receiver(receiver, 0)? {
            Special::Handle(handle) => match members_type(handle) {
                Some(owner) if owner.attributes.is_empty() && owner.methods.is_empty() => None,
                Some(owner) => Some((self.handle_items(owner), incomplete)),
                None => Some((self.any_handle_items(), true)),
            },
            Special::AnyHandle => Some((self.any_handle_items(), true)),
            Special::Builtin { class, statics } => {
                let parents = builtin_parents(base, scope);
                let (items, complete) = self.builtin_items(class, statics, &parents);
                Some((items, incomplete || !complete))
            }
        }
    }

    /// The attributes and methods of the handle type `owner`.
    fn handle_items(&self, owner: &'static HandleType) -> Vec<Candidate> {
        let attributes = owner.attributes.iter().filter_map(|key| attribute(key));
        let methods = owner.methods.iter().filter_map(|key| method(key));
        self.handle_candidates(attributes.map(|a| a.1), methods.map(|m| m.1))
    }

    /// The attributes and methods of every handle type, for a handle whose
    /// type is not known.
    fn any_handle_items(&self) -> Vec<Candidate> {
        self.handle_candidates(HANDLE_ATTRIBUTES.iter(), HANDLE_METHODS.iter())
    }

    fn handle_candidates(
        &self,
        attributes: impl Iterator<Item = &'static HandleAttribute>,
        methods: impl Iterator<Item = &'static HandleMethod>,
    ) -> Vec<Candidate> {
        let mut seen: std::collections::HashSet<(ItemKind, &str)> = Default::default();
        let mut items = Vec::new();
        for a in attributes {
            if seen.insert((ItemKind::Property, a.name)) {
                let mut detail = a.data_type.to_string();
                if a.read_only {
                    detail.push_str(", read-only");
                }
                let data = format!("attribute:{}", a.key);
                items.push(self.static_item(a.name, ItemKind::Property, detail, data));
            }
        }
        for m in methods {
            if seen.insert((ItemKind::Method, m.name)) {
                let returns = if m.returns.is_empty() { "?" } else { m.returns };
                let detail = format!("METHOD {returns}");
                let data = format!("method:{}", m.key);
                items.push(self.static_item(m.name, ItemKind::Method, detail, data));
            }
        }
        items
    }

    /// One item of an attribute or method, in the keyword case of the file;
    /// `reference` is the key of its documentation.
    fn static_item(
        &self,
        name: &str,
        kind: ItemKind,
        detail: String,
        reference: String,
    ) -> Candidate {
        let label = self.case.apply(name);
        Candidate {
            insert: label.clone(),
            label,
            kind,
            detail: (!detail.is_empty()).then_some(detail),
            snippet: false,
            data: ItemData::Reference(reference),
            fit: fit::OTHER,
            nearness: nearness::SCOPE,
        }
    }

    /// The members of the built-in class `class` that a value reaches
    /// (`statics` false) or that its type name reaches (`statics` true), one
    /// item for each name, and whether the catalog holds every member the
    /// class has. A `PROTECTED` member is listed only when the class of the
    /// file inherits from the class that declares it (`parents` are the
    /// built-in classes it inherits from).
    fn builtin_items(
        &self,
        class: BuiltinTypeId,
        statics: bool,
        parents: &[BuiltinTypeId],
    ) -> (Vec<Candidate>, bool) {
        let catalog = Catalog::shipped();
        let reaches = |row: &MemberView<'_>| {
            row.is_static() == statics
                && (row.access() == AccessModifier::Public
                    || parents
                        .iter()
                        .any(|parent| catalog.ty(*parent).is_subtype_of(row.owner())))
        };
        let mut names: Vec<BuiltinNameId> = Vec::new();
        let mut by_name: HashMap<BuiltinNameId, Vec<BuiltinMemberId>> = HashMap::new();
        let surface = catalog.surface(class).into_iter();
        for id in surface.chain(tail_rows(catalog, class)) {
            let row = catalog.member(id);
            if !reaches(&row) {
                continue;
            }
            let rows = by_name.entry(row.name_id()).or_default();
            if rows.is_empty() {
                names.push(row.name_id());
            }
            rows.push(id);
        }
        let items = names
            .iter()
            .map(|name| builtin_item(catalog, &by_name[name]))
            .collect();
        (items, catalog.ty(class).is_complete())
    }
}

/// The built-in classes that the class around `scope` inherits from: the
/// built-in class that its `INHERITS` chain reaches, through the classes of
/// the workspace. Empty outside a class, and when the chain is cut.
fn builtin_parents(base: &CompletionBase<'_, '_, '_>, scope: ScopeId) -> Vec<BuiltinTypeId> {
    let semantic = &base.navigation.model.semantic;
    let symbols = &semantic.symbols;
    let Some(current) = super::members::current_class(semantic, scope) else {
        return Vec::new();
    };
    let Some(parent) = symbols
        .supertypes(current)
        .and_then(|supertypes| supertypes.inherits.as_ref())
    else {
        return Vec::new();
    };
    let mut raw = parent.name.as_written().to_string();
    let mut imports = symbols.imports().cloned().unwrap_or_default();
    base.navigation.run.with_run_index(|index| {
        for _ in 0..MAX_PARENTS {
            match imports.resolve_class(&raw, index) {
                ClassResolution::Builtin(found) => return vec![found],
                ClassResolution::Class(parent) => {
                    let Some(next) = &parent.inherits else {
                        break;
                    };
                    raw = next.as_written().to_string();
                    imports = Arc::clone(&parent.imports);
                }
                _ => break,
            }
        }
        Vec::new()
    })
}

/// The rows that a surface does not hold and every type of its kind reaches
/// after a miss: the members of `Progress.Lang.Object`, and the implicit
/// methods of an enum and of a flags enum. The catalog names the tails by
/// name only (`Catalog::tail_named`), so the rows come from the types that own
/// them; a test compares both ways.
fn tail_rows(catalog: &Catalog<'_>, class: BuiltinTypeId) -> Vec<BuiltinMemberId> {
    let ty = catalog.ty(class);
    let owned = |name: &str, implicit: bool| -> Vec<BuiltinMemberId> {
        let Some(owner) = catalog.type_named("", name) else {
            return Vec::new();
        };
        catalog
            .ty(owner)
            .own_members()
            .into_iter()
            .filter(|id| {
                let row = catalog.member(*id);
                row.is_implicit() == implicit
                    && (implicit || row.kind() != BuiltinMemberKind::Constructor)
            })
            .collect()
    };
    let is = |name: &str| {
        catalog
            .type_named("", name)
            .is_some_and(|other| ty.is_subtype_of(other))
    };
    let mut rows = owned("Progress.Lang.Object", false);
    if is("Progress.Lang.Enum") {
        rows.extend(owned("Progress.Lang.Enum", true));
    }
    if is("Progress.Lang.FlagsEnum") {
        rows.extend(owned("Progress.Lang.FlagsEnum", true));
    }
    rows
}

/// The item of the member whose rows are `rows`, the nearest first: its
/// declaration of the name, and the overloads that share it.
fn builtin_item(catalog: &Catalog<'_>, rows: &[BuiltinMemberId]) -> Candidate {
    let member = catalog.member(rows[0]);
    let owner = catalog.ty(member.owner());
    let overloads = rows
        .iter()
        .filter(|id| catalog.member(**id).kind() == member.kind())
        .count();
    let statik = if member.is_static() { "STATIC " } else { "" };
    let (kind, mut detail) = match member.kind() {
        BuiltinMemberKind::Method => {
            let params = member
                .params()
                .map(|param| type_text(catalog, &owner, param.ty))
                .collect::<Vec<_>>()
                .join(", ");
            let more = match overloads.saturating_sub(1) {
                0 => String::new(),
                1 => " (+1 overload)".to_string(),
                n => format!(" (+{n} overloads)"),
            };
            let params = if params.is_empty() {
                String::new()
            } else {
                format!(" ({params})")
            };
            (
                ItemKind::Method,
                format!(
                    "METHOD {statik}{}{params}{more}",
                    type_text(catalog, &owner, member.ty())
                ),
            )
        }
        BuiltinMemberKind::EnumValue => (ItemKind::EnumMember, owner.name().to_string()),
        BuiltinMemberKind::Property => {
            (ItemKind::Property, type_text(catalog, &owner, member.ty()))
        }
        BuiltinMemberKind::Variable => {
            (ItemKind::Variable, type_text(catalog, &owner, member.ty()))
        }
        BuiltinMemberKind::Event => (ItemKind::Event, "EVENT".to_string()),
        // A constructor is no member of a surface.
        BuiltinMemberKind::Constructor => (ItemKind::Method, "CONSTRUCTOR".to_string()),
    };
    if member.is_docs_only() {
        detail.push_str(" (documentation only)");
    }
    Candidate {
        insert: member.name().to_string(),
        label: member.name().to_string(),
        kind,
        detail: Some(detail),
        snippet: false,
        data: ItemData::Reference(format!("member:{}", member.id().index())),
        fit: fit::OTHER,
        nearness: nearness::SCOPE,
    }
}

/// A type as the detail of an item writes it: the ABL name, with `EXTENT`
/// after an array.
fn type_text(catalog: &Catalog<'_>, owner: &TypeView<'_>, ty: BuiltinType) -> String {
    let extent = |extent: Extent| match extent {
        Extent::Scalar => String::new(),
        Extent::Indeterminate => " EXTENT".to_string(),
        Extent::Fixed(count) => format!(" EXTENT {count}"),
    };
    match ty {
        BuiltinType::Void => "VOID".to_string(),
        BuiltinType::Primitive(primitive, e) => format!("{}{}", primitive.abl_keyword(), extent(e)),
        BuiltinType::Class(id, e) => format!("{}{}", catalog.ty(id).name(), extent(e)),
        BuiltinType::GenericInstance(id, e) => {
            let args = catalog
                .generic_args(id)
                .map(|arg| type_text(catalog, owner, arg))
                .collect::<Vec<_>>()
                .join(", ");
            format!(
                "{}<{args}>{}",
                catalog.ty(catalog.generic_base(id)).name(),
                extent(e)
            )
        }
        BuiltinType::TypeParam(index, e) => {
            let name = owner
                .type_params()
                .nth(usize::from(index))
                .unwrap_or("T")
                .to_string();
            format!("{name}{}", extent(e))
        }
        BuiltinType::External(name, e) => format!("{}{}", catalog.str(name), extent(e)),
        BuiltinType::Shape(shape) => match shape {
            BuiltinShape::Buffer => "BUFFER",
            BuiltinShape::Table => "TABLE",
            BuiltinShape::TableHandle => "TABLE-HANDLE",
            BuiltinShape::Dataset => "DATASET",
            BuiltinShape::DatasetHandle => "DATASET-HANDLE",
        }
        .to_string(),
        BuiltinType::Any => "ANY".to_string(),
        BuiltinType::SelfType => "Self".to_string(),
        BuiltinType::Unknown => "?".to_string(),
    }
}

/// The documentation of an item of [`ItemData::Reference`]: an attribute
/// or a method of a handle type, or a member of a built-in class.
pub fn reference_documentation(key: &str) -> Option<String> {
    let (group, rest) = key.split_once(':')?;
    match group {
        "attribute" => attribute(rest).map(|(_, a)| attribute_doc(a)),
        "method" => method(rest).map(|(_, m)| method_doc(m)),
        "member" => {
            let index: usize = rest.parse().ok()?;
            let catalog = Catalog::shipped();
            member_doc(catalog, catalog.members().nth(index)?)
        }
        _ => None,
    }
}

/// The handle types that list the attribute or method page `key`.
fn applies_to(key: &str, methods: bool) -> String {
    HANDLE_TYPES
        .iter()
        .filter(|t| {
            let keys = if methods { t.methods } else { t.attributes };
            keys.contains(&key)
        })
        .map(|t| t.title)
        .collect::<Vec<_>>()
        .join(", ")
}

fn attribute_doc(a: &HandleAttribute) -> String {
    let mut doc = format!("**{} attribute**\n\n{}\n\n", a.name, a.summary);
    if !a.data_type.is_empty() {
        doc.push_str(&format!("Data type: {}\n\n", a.data_type));
    }
    if !a.access.is_empty() {
        doc.push_str(&format!("Access: {}\n\n", a.access));
    }
    doc.push_str(&format!(
        "Applies to: {}\n\n[ABL Reference]({})",
        applies_to(a.key, false),
        a.url()
    ));
    doc
}

fn method_doc(m: &HandleMethod) -> String {
    let mut doc = String::new();
    if !m.syntax.is_empty() {
        doc.push_str(&format!("```abl\n{}\n```\n\n", m.syntax));
    }
    doc.push_str(&format!("**{}( ) method**\n\n{}\n\n", m.name, m.summary));
    if !m.returns.is_empty() {
        doc.push_str(&format!("Return type: {}\n\n", m.returns));
    }
    doc.push_str(&format!(
        "Applies to: {}\n\n[ABL Reference]({})",
        applies_to(m.key, true),
        m.url()
    ));
    doc
}

/// Every declaration of the name of `member` in its class, and the class page.
fn member_doc(catalog: &Catalog<'_>, member: BuiltinMemberId) -> Option<String> {
    let member = catalog.member(member);
    let owner = catalog.ty(member.owner());
    let mut signatures = String::new();
    let mut docs_only = false;
    for id in owner.own_members() {
        let row = catalog.member(id);
        if row.name_id() != member.name_id() || row.kind() != member.kind() {
            continue;
        }
        if !signatures.is_empty() {
            signatures.push('\n');
        }
        row.write_signature(&mut signatures);
        docs_only |= row.is_docs_only();
    }
    let note = if docs_only {
        "From the documentation only: oxabl has no runtime signature for it.\n\n"
    } else {
        ""
    };
    Some(format!(
        "```abl\n{signatures}\n```\n\n{note}In the built-in class `{}`\n\n[Reference]({})",
        owner.name(),
        crate::navigate::class_page_url(&owner)
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_semantic::builtin::Tail;

    fn sorted<T>(items: &[T], key: impl Fn(&T) -> &str) -> bool {
        items.windows(2).all(|w| key(&w[0]) < key(&w[1]))
    }

    /// The rows that `tail_rows` reads from the owners of the tails are the rows that the
    /// catalog calls its tails: for each member name, `Catalog::tail_named` gives the same rows.
    #[test]
    fn the_tail_rows_are_the_rows_of_the_catalog_tails() {
        let catalog = Catalog::shipped();
        let ids = |name: &str| catalog.type_named("", name).expect("a type of the catalog");
        let of = |class: &str| tail_rows(catalog, ids(class));
        let object = of("Progress.Lang.Object");
        let enum_rows = of("Progress.Lang.Enum");
        let flags_rows = of("Progress.Lang.FlagsEnum");
        assert_eq!(object.len(), 6, "the six members of Progress.Lang.Object");
        let mut names: Vec<_> = catalog
            .members()
            .map(|id| catalog.member(id).name_id())
            .collect();
        names.sort();
        names.dedup();
        let named = |tail: Tail, name| -> Vec<BuiltinMemberId> {
            catalog.tail_named(tail, name).into_iter().collect()
        };
        let mut seen = [0usize; 3];
        for name in names {
            let by_name = |rows: &[BuiltinMemberId]| -> Vec<BuiltinMemberId> {
                rows.iter()
                    .copied()
                    .filter(|id| catalog.member(*id).name_id() == name)
                    .collect()
            };
            // A type that is an enum and a flags enum reads all three tails.
            let flags_only: Vec<_> = by_name(&flags_rows)
                .into_iter()
                .filter(|id| !object.contains(id) && !enum_rows.contains(id))
                .collect();
            let enum_only: Vec<_> = by_name(&enum_rows)
                .into_iter()
                .filter(|id| !object.contains(id))
                .collect();
            let object_only = by_name(&object);
            assert_eq!(named(Tail::Object, name), object_only);
            seen[0] += object_only.len();
            assert_eq!(named(Tail::Enum, name), enum_only);
            seen[1] += enum_only.len();
            assert_eq!(named(Tail::FlagsEnum, name), flags_only);
            seen[2] += flags_only.len();
        }
        // Every row of each tail was compared: 6 of the object, the 2 `GetEnum` rows of an enum
        // and the 3 flag methods of a flags enum.
        assert_eq!(seen, [6, 2, 3]);
    }

    #[test]
    fn the_tables_are_sorted_by_the_key_that_is_searched() {
        assert!(sorted(HANDLE_TYPES, |t| t.name));
        assert!(sorted(HANDLE_ATTRIBUTES, |a| a.key));
        assert!(sorted(HANDLE_METHODS, |m| m.key));
    }

    #[test]
    fn every_key_and_link_of_a_handle_type_resolves() {
        for handle in HANDLE_TYPES {
            for key in handle.attributes {
                assert!(attribute(key).is_some(), "{}: attribute {key}", handle.name);
            }
            for key in handle.methods {
                assert!(method(key).is_some(), "{}: method {key}", handle.name);
            }
            if let Some(other) = handle.same_as {
                assert!(handle_type(other).is_some(), "{}: {other}", handle.name);
            }
        }
    }

    #[test]
    fn the_typing_tables_name_handle_types_that_exist() {
        for (member, ty) in HANDLE_RESULTS {
            assert!(handle_type(ty).is_some(), "{member} gives {ty}");
        }
        for (keyword, ty) in STATIC_OBJECTS {
            assert!(handle_type(ty).is_some(), "{keyword} is a {ty}");
        }
    }

    #[test]
    fn a_handle_type_lists_no_name_as_an_attribute_and_as_a_method() {
        for handle in HANDLE_TYPES {
            let names = |keys: &[&str], attributes: bool| -> Vec<&'static str> {
                keys.iter()
                    .filter_map(|k| {
                        if attributes {
                            attribute(k).map(|a| a.1.name)
                        } else {
                            method(k).map(|m| m.1.name)
                        }
                    })
                    .collect()
            };
            let attributes = names(handle.attributes, true);
            for name in names(handle.methods, false) {
                assert!(
                    !attributes.contains(&name),
                    "{}: {name} is both an attribute and a method",
                    handle.name
                );
            }
        }
    }

    #[test]
    fn the_name_of_a_system_handle_has_a_full_spelling() {
        let info = handle_type("FILE-INFO").unwrap();
        assert!(spells(info, "FILE-INFO"));
        assert!(spells(info, "file-information"));
        assert!(spells(info, "FILE-INFORM"));
        assert!(!spells(info, "FILE-INFORMATIONS"));
        assert!(!spells(info, "FILE-INFOX"));
        assert!(!spells(info, "FILE"));
    }
}
