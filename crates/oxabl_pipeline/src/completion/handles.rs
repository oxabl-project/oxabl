//! The members after a system handle, a handle and a value of a documented
//! built-in class. See `docs/design/handle-completion.md`.
//!
//! The receiver is read from the tokens of the current text, as in
//! [`super::members`]. The type a handle holds comes from the statements of
//! the base that store into the variable (`CREATE BUFFER h`, `h = BUFFER
//! b:HANDLE`). The tables are static ([`crate::handle_table`] and the
//! built-in class table of `oxabl_semantic`), read only here.

use oxabl_common::VirtualSpan;
use oxabl_lexer::Kind;
use oxabl_semantic::{
    BuiltinClass, BuiltinMember, BuiltinMemberKind, ClassKind, NamespaceId, PrimitiveTy,
    Resolution, ResolvedType, ScopeId, SiteTarget, SymbolId, SymbolKind, builtin_class,
    builtin_class_named, builtin_surface,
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
/// How many `same_as` links one handle type follows.
const MAX_SAME_AS: usize = 4;

/// What a receiver that is no class of the workspace is.
enum Special {
    /// A handle whose type the code shows.
    Handle(&'static HandleType),
    /// A handle whose type is not known.
    AnyHandle,
    /// A value of a built-in class (`statics: false`), or its type name.
    Builtin {
        class: &'static BuiltinClass,
        statics: bool,
    },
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

/// Whether the token `kind` with the text `text` names a system handle, also
/// by an abbreviation the lexer reads as that keyword.
pub(super) fn system_handle(text: &str, kind: Kind) -> Option<&'static HandleType> {
    HANDLE_TYPES
        .iter()
        .filter(|t| t.group == HandleGroup::System)
        .find(|t| {
            t.name.eq_ignore_ascii_case(text)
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
        let class = builtin_class_named(&imports, raw)?;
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
        if !data_type.to_ascii_uppercase().contains("HANDLE") {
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
        let mut found: Option<&'static HandleType> = None;
        for site in semantic.symbols.sites() {
            let SiteTarget::Reference(node) = site.target else {
                continue;
            };
            if semantic.references.get(node) != Some(&Resolution::Resolved(sym)) {
                continue;
            }
            let stored = match self.stored_at(&expanded, site.span, site.write, depth) {
                Stored::Nothing => continue,
                Stored::Type(handle) => members_type(handle),
                Stored::Unknown => None,
            };
            match (stored, found) {
                (Some(t), None) => found = Some(t),
                (Some(t), Some(f)) if std::ptr::eq(t, f) => {}
                _ => return Special::AnyHandle,
            }
        }
        found.map_or(Special::AnyHandle, Special::Handle)
    }

    /// What the statement at the name `span` stores into the variable.
    fn stored_at(&self, e: &Expanded<'_>, span: VirtualSpan, write: bool, depth: u8) -> Stored {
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

    /// What `h = <value>` stores, the `=` being token `eq`.
    fn assigned(&self, e: &Expanded<'_>, eq: usize, depth: u8) -> Stored {
        let mut value: Vec<usize> = Vec::new();
        let mut next = e.after(eq);
        while let Some(at) = next {
            if e.tokens[at].kind == Kind::Period || value.len() == 4 {
                break;
            }
            value.push(at);
            next = e.after(at);
        }
        let ends = |len: usize| value.len() == len || value.len() > len && ends_pair(e, value[len]);
        let word = |i: usize| value.get(i).map(|at| e.text(*at).to_ascii_uppercase());
        let colon = |i: usize| {
            value
                .get(i)
                .is_some_and(|at| e.tokens[*at].kind == Kind::Colon)
        };
        match value.len() {
            0 => Stored::Unknown,
            _ if word(0).as_deref() == Some("?") && ends(1) => Stored::Nothing,
            _ if colon(2) && word(3).as_deref() == Some("HANDLE") => {
                match STATIC_OBJECTS
                    .iter()
                    .find(|(k, _)| Some(*k) == word(0).as_deref())
                {
                    Some((_, name)) => handle_type(name).map_or(Stored::Unknown, Stored::Type),
                    None => Stored::Unknown,
                }
            }
            _ if colon(1) && word(2).as_deref() == Some("HANDLE") => {
                self.object_handle(e.tokens[value[0]].start)
            }
            _ if colon(1) => word(2)
                .and_then(|name| result_of(&name))
                .map_or(Stored::Unknown, Stored::Type),
            _ if ends(1) => self.copied(e, value[0], depth),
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
        let semantic = &self.base.navigation.model.semantic;
        semantic
            .symbols
            .sites()
            .iter()
            .filter(|site| site.span.start == start)
            .find_map(|site| match site.target {
                SiteTarget::Reference(node) => match semantic.references.get(node)? {
                    Resolution::Resolved(sym) => Some(*sym),
                    Resolution::Unresolved { .. } => None,
                },
                SiteTarget::Symbol(sym) => Some(sym),
                _ => None,
            })
    }
}

/// Whether the token `at` starts the next pair of an `ASSIGN`, or a phrase
/// that ends the value (`NO-ERROR`).
fn ends_pair(e: &Expanded<'_>, at: usize) -> bool {
    e.tokens[at].kind == Kind::NoError
        || e.after(at)
            .is_some_and(|next| e.tokens[next].kind == Kind::Equals)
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
                let (items, complete) = self.builtin_items(class, statics);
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
    /// item for each name, and whether the walk of its supertypes read them
    /// all.
    fn builtin_items(&self, class: &'static BuiltinClass, statics: bool) -> (Vec<Candidate>, bool) {
        let (members, complete) = builtin_surface(class);
        let reached: Vec<&(&'static BuiltinClass, BuiltinMember)> = members
            .iter()
            .filter(|(_, m)| m.is_static == statics)
            .collect();
        let mut items: Vec<Candidate> = Vec::new();
        let mut names: Vec<&str> = Vec::new();
        for (owner, member) in &reached {
            if names.iter().any(|n| n.eq_ignore_ascii_case(member.name)) {
                continue;
            }
            names.push(member.name);
            let overloads = reached
                .iter()
                .filter(|(_, m)| m.kind == member.kind && m.name.eq_ignore_ascii_case(member.name))
                .count();
            items.push(builtin_item(owner, member, overloads));
        }
        (items, complete)
    }
}

/// The item of the member `member` of `owner`, which has `overloads`
/// declarations of its name.
fn builtin_item(
    owner: &'static BuiltinClass,
    member: &BuiltinMember,
    overloads: usize,
) -> Candidate {
    let statik = if member.is_static { "STATIC " } else { "" };
    let (kind, detail) = match member.kind {
        BuiltinMemberKind::Method => {
            let params = member
                .param_types()
                .split(", ")
                .filter(|t| !t.is_empty())
                .map(|t| format!("INPUT {t}"))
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
                format!("METHOD {statik}{}{params}{more}", member.ty),
            )
        }
        BuiltinMemberKind::Property if owner.kind == ClassKind::Enum && member.is_static => {
            (ItemKind::EnumMember, owner.name.to_string())
        }
        BuiltinMemberKind::Property => (ItemKind::Property, member.ty.to_string()),
        BuiltinMemberKind::Event => (ItemKind::Event, "EVENT".to_string()),
    };
    let line = owner
        .member_lines()
        .iter()
        .position(|l| std::ptr::eq(*l, member.line))
        .unwrap_or(0);
    Candidate {
        insert: member.name.to_string(),
        label: member.name.to_string(),
        kind,
        detail: Some(detail),
        snippet: false,
        data: ItemData::Reference(format!("member:{}:{line}", owner.name)),
        fit: fit::OTHER,
        nearness: nearness::SCOPE,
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
            let (class, line) = rest.rsplit_once(':')?;
            let class = builtin_class(class)?;
            let line: usize = line.parse().ok()?;
            member_doc(class, class.member_lines().get(line)?)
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
        a.url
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
        m.url
    ));
    doc
}

/// Every declaration of the name of `line` in `class`, and the class page.
fn member_doc(class: &'static BuiltinClass, line: &'static str) -> Option<String> {
    let member = BuiltinMember::parse(line)?;
    let overloads: Vec<&str> = class
        .member_lines()
        .iter()
        .filter_map(|l| BuiltinMember::parse(l))
        .filter(|m| m.kind == member.kind && m.name.eq_ignore_ascii_case(member.name))
        .map(|m| m.line)
        .collect();
    Some(format!(
        "```abl\n{}\n```\n\nIn the built-in class `{}`\n\n[Reference]({})",
        overloads.join("\n"),
        class.name,
        class.url
    ))
}
