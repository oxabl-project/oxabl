//! The index of a tree that the edits read: which directive holds each object,
//! every place that names an object, and every place that holds a name in text
//! the engine does not edit. It is built in one pass over the directives, so a
//! plan of many edits costs no scan for each edit.

use oxabl_ast::Span;
use rustc_hash::FxHashMap;

use super::{ObjectRef, Untouched};
use crate::token::quoted_contents;
use crate::tree::{AttributeValue, DfTree, Directive, ObjectKind, Verb};

/// The reason of a place in the value of a `VALEXP`: an expression that the
/// schema evaluates, so a name in it that is not changed breaks it.
pub const VALEXP_REASON: &str = "a validation expression holds it";

/// The reason of a place in the value of a `VALMSG` or a `VALMSG-SA`.
pub const VALMSG_REASON: &str = "a validation message holds it";

/// An object by folded names: its kind, its table (empty for a table and a
/// sequence) and its name.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) struct Key {
    pub kind: ObjectKind,
    pub table: String,
    pub name: String,
}

impl Key {
    /// The key of an object reference. `None` for a kind that no edit names,
    /// and for a field or an index with no table.
    pub fn of(object: &ObjectRef) -> Option<Key> {
        let table = match object.kind {
            ObjectKind::Table | ObjectKind::Sequence => String::new(),
            ObjectKind::Field | ObjectKind::Index => fold(object.table.as_deref()?),
            ObjectKind::Database | ObjectKind::Constraint | ObjectKind::Unknown => return None,
        };
        Some(Key {
            kind: object.kind,
            table,
            name: fold(&object.name),
        })
    }
}

/// A place that names an object: a quoted name of a header, or the field of an
/// `INDEX-FIELD`.
#[derive(Debug, Clone, Copy)]
pub(super) struct Occurrence {
    /// The index of the quoted token.
    pub token: u32,
    pub directive: u32,
}

/// Which object a quoted name of a header names.
struct Role {
    kind: ObjectKind,
    /// The position of the name in `Directive::names`.
    name: usize,
    /// The position of the name of its table.
    table: Option<usize>,
}

const fn role(kind: ObjectKind, name: usize, table: Option<usize>) -> Role {
    Role { kind, name, table }
}

use ObjectKind::{Constraint, Field, Index as IndexKind, Sequence, Table};

const TABLE_HEADER: &[Role] = &[role(Table, 0, None)];
const FIELD_HEADER: &[Role] = &[role(Field, 0, Some(1)), role(Table, 1, None)];
const INDEX_HEADER: &[Role] = &[role(IndexKind, 0, Some(1)), role(Table, 1, None)];
const SEQUENCE_HEADER: &[Role] = &[role(Sequence, 0, None)];
const CONSTRAINT_HEADER: &[Role] = &[role(Table, 1, None)];
const RENAME_TABLE: &[Role] = &[role(Table, 0, None), role(Table, 1, None)];
const RENAME_FIELD: &[Role] = &[
    role(Field, 0, Some(1)),
    role(Table, 1, None),
    role(Field, 2, Some(1)),
];
const RENAME_INDEX: &[Role] = &[
    role(IndexKind, 0, Some(2)),
    role(IndexKind, 1, Some(2)),
    role(Table, 2, None),
];
const RENAME_SEQUENCE: &[Role] = &[role(Sequence, 0, None), role(Sequence, 1, None)];

/// The names of the header of a directive, by the verb and the object: the one
/// table of the places that a name can be in. A form that it does not list
/// (`CHANGE`, `ADD DATABASE`) names no object that an edit changes; its names
/// are kept in the words of text the engine does not edit.
fn roles(verb: Verb, object: ObjectKind) -> &'static [Role] {
    match (verb, object) {
        (Verb::Add | Verb::Update | Verb::Drop, ObjectKind::Table) => TABLE_HEADER,
        (Verb::Add | Verb::Update | Verb::Drop, ObjectKind::Field) => FIELD_HEADER,
        (Verb::Add | Verb::Update | Verb::Drop, ObjectKind::Index) => INDEX_HEADER,
        (Verb::Add | Verb::Update | Verb::Drop, ObjectKind::Sequence) => SEQUENCE_HEADER,
        (Verb::Add | Verb::Update | Verb::Drop, Constraint) => CONSTRAINT_HEADER,
        (Verb::Rename, ObjectKind::Table) => RENAME_TABLE,
        (Verb::Rename, ObjectKind::Field) => RENAME_FIELD,
        (Verb::Rename, ObjectKind::Index) => RENAME_INDEX,
        (Verb::Rename, ObjectKind::Sequence) => RENAME_SEQUENCE,
        _ => &[],
    }
}

/// The tree's objects, places and words.
pub(super) struct ObjectIndex<'t> {
    tree: &'t DfTree,
    /// Each directive that is about an object (`ADD`, `UPDATE`, `DROP`) by the
    /// object, in file order.
    subjects: FxHashMap<Key, Vec<u32>>,
    occurrences: FxHashMap<Key, Vec<Occurrence>>,
    /// The directives about a field or an index of a table, by folded table.
    children: FxHashMap<String, Vec<u32>>,
    /// The folded words of the text that no edit changes, by word.
    words: FxHashMap<String, Vec<Untouched>>,
}

/// The text of the quoted token at `index`, decoded.
fn name_at(tree: &DfTree, index: u32) -> String {
    quoted_contents(tree.token_text(index)).into_owned()
}

pub(super) fn fold(name: &str) -> String {
    name.to_ascii_lowercase()
}

impl<'t> ObjectIndex<'t> {
    pub fn build(tree: &'t DfTree) -> Self {
        let mut index = ObjectIndex {
            tree,
            subjects: FxHashMap::default(),
            occurrences: FxHashMap::default(),
            children: FxHashMap::default(),
            words: FxHashMap::default(),
        };
        for (at, directive) in tree.directives().iter().enumerate() {
            let at = u32::try_from(at).unwrap_or(u32::MAX);
            index.directive(at, directive);
        }
        index
    }

    fn directive(&mut self, at: u32, directive: &Directive) {
        if directive.verb == Verb::Annotation {
            let text =
                &self.tree.text()[directive.span.start as usize..directive.span.end as usize];
            self.add_words(text, directive.span, "an annotation names it");
            return;
        }
        let roles = roles(directive.verb, directive.object);
        if roles.is_empty() {
            for &name in &directive.names {
                let span = self.tree.tokens()[name as usize].span;
                let text = name_at(self.tree, name);
                self.add_words(
                    &text,
                    span,
                    "a directive that the engine does not edit names it",
                );
            }
            return;
        }
        self.header(at, directive, roles);
        if matches!(directive.verb, Verb::Add | Verb::Update) {
            self.attributes(at, directive);
        }
    }

    fn header(&mut self, at: u32, directive: &Directive, roles: &[Role]) {
        let tree = self.tree;
        let name_of = |position: usize| directive.names.get(position).copied();
        for (n, role) in roles.iter().enumerate() {
            let Some(token) = name_of(role.name) else {
                continue;
            };
            let table = match role.table {
                None => String::new(),
                Some(position) => match name_of(position) {
                    Some(table) => fold(&name_at(tree, table)),
                    None => continue,
                },
            };
            let key = Key {
                kind: role.kind,
                table: table.clone(),
                name: fold(&name_at(tree, token)),
            };
            // A constraint names its table and is not a directive about it.
            if n == 0
                && role.kind == directive.object
                && matches!(directive.verb, Verb::Add | Verb::Update | Verb::Drop)
            {
                self.subjects.entry(key.clone()).or_default().push(at);
                if matches!(role.kind, Field | IndexKind) {
                    self.children.entry(table).or_default().push(at);
                }
            }
            self.occurrences.entry(key).or_default().push(Occurrence {
                token,
                directive: at,
            });
        }
    }

    /// The attributes that name an object (`INDEX-FIELD`) or hold text with
    /// names that the engine cannot tell from other words.
    fn attributes(&mut self, at: u32, directive: &Directive) {
        let tree = self.tree;
        for attribute in &directive.attributes {
            let keyword = attribute.name(tree);
            match attribute.value {
                AttributeValue::IndexField(field)
                    if directive.object == ObjectKind::Index && directive.names.len() >= 2 =>
                {
                    let Some(token) = field.field else { continue };
                    let key = Key {
                        kind: Field,
                        table: fold(&name_at(tree, directive.names[1])),
                        name: fold(&name_at(tree, token)),
                    };
                    self.occurrences.entry(key).or_default().push(Occurrence {
                        token,
                        directive: at,
                    });
                }
                AttributeValue::Trigger(trigger) => {
                    if let Some(procedure) = trigger.procedure {
                        let span = tree.tokens()[procedure as usize].span;
                        let text = name_at(tree, procedure);
                        self.add_words(&text, span, "a trigger procedure name holds it");
                    }
                }
                _ if keyword.eq_ignore_ascii_case("VALEXP") => {
                    self.expression(attribute.span, attribute.tokens.start, VALEXP_REASON)
                }
                _ if is_message_keyword(keyword) => {
                    self.expression(attribute.span, attribute.tokens.start, VALMSG_REASON)
                }
                _ => {}
            }
        }
    }

    /// The words of the value of a `VALEXP` or a `VALMSG`: the text from the
    /// first token after the keyword to the end of the attribute.
    fn expression(&mut self, span: Span, keyword: u32, reason: &'static str) {
        let tree = self.tree;
        let value = tree.tokens()[keyword as usize + 1..]
            .iter()
            .find(|token| !token.kind.is_trivia())
            .map_or(span.end, |token| token.span.start)
            .min(span.end);
        let text = &tree.text()[value as usize..span.end as usize];
        self.add_words(
            text,
            Span {
                start: value,
                end: span.end,
            },
            reason,
        );
    }

    fn add_words(&mut self, text: &str, span: Span, reason: &'static str) {
        let place = Untouched { span, reason };
        for word in text
            .split(|ch: char| !is_word_char(ch))
            .filter(|w| !w.is_empty())
        {
            let places = self.words.entry(fold(word)).or_default();
            if places.last() != Some(&place) {
                places.push(place);
            }
        }
    }

    /// The directives that are about the object, in file order.
    pub fn subjects(&self, key: &Key) -> &[u32] {
        self.subjects.get(key).map_or(&[], Vec::as_slice)
    }

    /// The `ADD` directives of the object.
    pub fn adds(&self, key: &Key) -> Vec<u32> {
        let directives = self.tree.directives();
        self.subjects(key)
            .iter()
            .copied()
            .filter(|&at| directives[at as usize].verb == Verb::Add)
            .collect()
    }

    pub fn occurrences(&self, key: &Key) -> &[Occurrence] {
        self.occurrences.get(key).map_or(&[], Vec::as_slice)
    }

    /// The directives about a field or an index of the folded table.
    pub fn children(&self, table: &str) -> &[u32] {
        self.children.get(table).map_or(&[], Vec::as_slice)
    }

    /// The places of text the engine does not edit that hold the folded word.
    pub fn words(&self, word: &str) -> &[Untouched] {
        self.words.get(word).map_or(&[], Vec::as_slice)
    }

    /// The places of text the engine does not edit that can name the folded
    /// name: those that hold it as a word, and the `VALEXP` places that hold a
    /// proper start of it, because an expression is ABL and ABL takes an
    /// abbreviated field or table name.
    pub fn names(&self, name: &str) -> Vec<Untouched> {
        let mut places = self.words(name).to_vec();
        for (at, _) in name.char_indices().skip(1) {
            places.extend(
                self.words(&name[..at])
                    .iter()
                    .filter(|place| place.reason == VALEXP_REASON),
            );
        }
        places
    }
}

fn is_message_keyword(keyword: &str) -> bool {
    ["VALMSG", "VALMSG-SA"]
        .iter()
        .any(|known| keyword.eq_ignore_ascii_case(known))
}

fn is_word_char(ch: char) -> bool {
    ch.is_ascii_alphanumeric() || matches!(ch, '_' | '-' | '#' | '$' | '%' | '&')
}
