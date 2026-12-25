//! Classes and interfaces from the tree, and enums from the tokens: the parser
//! keeps no node for an enum.

use std::collections::BTreeSet;

use oxabl_ast::{Annotation, Identifier, Span, Statement, StatementKind, StmtList};
use oxabl_lexer::{Kind, Token};
use oxabl_schema::Schema;

use crate::comment::{Comments, finish, pick};
use crate::declaration::Tree;
use crate::members::members;
use crate::model::{EnumValue, Reason, SuperType, TypeItem, TypeKind};
use crate::reader::{annotations_before, type_doc, value_doc};
use crate::tables::Scope;

/// What every item of one file takes from the file.
#[derive(Clone, Copy)]
struct File<'a> {
    path: &'a str,
    schema: &'a Schema,
    /// The reasons that hold for every item of the file.
    reasons: &'a BTreeSet<Reason>,
}

/// An item of `file` named `name`, with nothing else. `header` gives the
/// reasons of the item itself.
fn blank(
    tree: Tree<'_>,
    kind: TypeKind,
    name: String,
    header: (u32, Span),
    file: File<'_>,
) -> TypeItem {
    let (at, header) = header;
    let mut reasons = tree.reasons(header);
    reasons.extend(file.reasons);
    TypeItem {
        kind,
        name,
        unit: file.path.to_string(),
        place: tree.view.place(at),
        doc: None,
        is_abstract: false,
        is_final: false,
        is_serializable: false,
        is_flags: false,
        inherits: Vec::new(),
        implements: Vec::new(),
        annotations: Vec::new(),
        values: Vec::new(),
        members: Vec::new(),
        complete: reasons.is_empty(),
        incomplete: reasons.into_iter().collect(),
    }
}

/// The classes, interfaces and enums of the view. `unit_reasons` are the
/// reasons that hold for every item of the file.
pub(crate) fn types(
    tree: Tree<'_>,
    schema: &Schema,
    unit: &str,
    unit_reasons: &BTreeSet<Reason>,
) -> Vec<TypeItem> {
    let file = File {
        path: unit,
        schema,
        reasons: unit_reasons,
    };
    let mut out = Vec::new();
    class_items(tree, tree.view.program.statements, file, &mut out);
    enum_items(tree, file, &mut out);
    // The comment of the file is about its type when the type has none.
    if let Some(first) = out.first_mut() {
        let header = tree.view.header.as_ref().and_then(|(_, doc)| doc.clone());
        let own = first.doc.take().map(|d| *d);
        first.doc = finish(pick(own, header), &first.annotations, Some(&[]), false);
    }
    out
}

/// Recursion is bounded by the nesting limit of the parser.
fn class_items(tree: Tree<'_>, list: StmtList, file: File<'_>, out: &mut Vec<TypeItem>) {
    let annotated = tree.annotations_of(list);
    for stmt in tree.pools.stmt_iter(list) {
        if let StatementKind::PreprocIf(branches) = &stmt.kind {
            let lists = std::iter::once(branches.then_branch)
                .chain(branches.elseif_branches.iter().map(|(_, b)| *b))
                .chain(branches.else_branch);
            for list in lists {
                class_items(tree, list, file, out);
            }
            continue;
        }
        let annotations = annotated.get(&stmt.id).map_or(&[][..], Vec::as_slice);
        if let Some(item) = class_item(tree, stmt, annotations, file) {
            out.push(item);
        }
    }
}

fn class_item(
    tree: Tree<'_>,
    stmt: &Statement,
    annotations: &[&Annotation],
    file: File<'_>,
) -> Option<TypeItem> {
    let (kind, name, body) = match &stmt.kind {
        StatementKind::Class { name, body, .. } => (TypeKind::Class, *name, *body),
        StatementKind::Interface { name, body, .. } => (TypeKind::Interface, *name, *body),
        _ => return None,
    };
    let header = tree.header(stmt, name.span.end);
    let declared = tree.name(name);
    let at = (name.span.start, header);
    let mut item = blank(tree, kind, declared.clone(), at, file);
    let supers = |names: &[Identifier]| -> Vec<SuperType> {
        names
            .iter()
            .map(|n| SuperType {
                name: tree.name(*n),
                resolved: None,
            })
            .collect()
    };
    match &stmt.kind {
        StatementKind::Class {
            inherits,
            implements,
            is_abstract,
            is_final,
            ..
        } => {
            item.inherits = supers(inherits.as_slice());
            item.implements = supers(implements);
            item.is_abstract = *is_abstract;
            item.is_final = *is_final;
            item.is_serializable = tree.has_word(header, Kind::Serializable);
        }
        StatementKind::Interface { inherits, .. } => item.inherits = supers(inherits),
        _ => {}
    }
    item.annotations = tree.annotations(annotations);
    let above = type_doc(tree.comments(), annotations, stmt.span.start);
    item.doc = finish(above, &item.annotations, Some(&[]), false);
    let mut scope = Scope::new(tree, file.schema, !item.inherits.is_empty());
    item.members = members(tree, body, &declared, &mut scope);
    Some(item)
}

fn enum_items(tree: Tree<'_>, file: File<'_>, out: &mut Vec<TypeItem>) {
    let found = enums(tree.comments());
    out.extend(found.iter().map(|words| enum_item(tree, words, file)));
}

/// The words of one `ENUM`, which the parser keeps no node for.
pub(crate) struct EnumWords {
    /// The `ENUM` word to the `:`.
    pub header: Span,
    pub name: Span,
    /// The words between the name and the `:`.
    modifiers: Vec<Span>,
    pub values: Vec<ValueWords>,
}

pub(crate) struct ValueWords {
    pub name: Span,
    value: Option<Span>,
    /// No other value follows on the line, so a comment at its end is its own.
    pub alone: bool,
}

/// Each `ENUM` of the text.
pub(crate) fn enums(comments: Comments<'_>) -> Vec<EnumWords> {
    let tokens: Vec<&Token> = comments
        .tokens
        .iter()
        .filter(|t| t.kind != Kind::Comment && t.kind != Kind::Eof)
        .collect();
    let mut out = Vec::new();
    for (i, token) in tokens.iter().enumerate() {
        let starts_statement = i == 0 || matches!(tokens[i - 1].kind, Kind::Period | Kind::Colon);
        if token.kind == Kind::KwEnum
            && starts_statement
            && let Some(words) = enum_words(comments.text, &tokens[i..])
        {
            out.push(words);
        }
    }
    out
}

/// The enum whose `ENUM` word is the first of `tokens`.
fn enum_words(text: &str, tokens: &[&Token]) -> Option<EnumWords> {
    let (first, name) = (tokens.first()?, tokens.get(1)?);
    // `acme.Color` is several tokens with nothing between them.
    let name_tokens = 1 + tokens[2..]
        .iter()
        .zip(&tokens[1..])
        .take_while(|(next, before)| next.start == before.end && next.kind != Kind::Colon)
        .count();
    let colon = tokens.iter().position(|t| t.kind == Kind::Colon)?;
    let span = |token: &Token| Span {
        start: token.start,
        end: token.end,
    };
    let words = &tokens[(1 + name_tokens).min(colon)..colon];
    Some(EnumWords {
        header: Span {
            start: first.start,
            end: tokens[colon].end,
        },
        name: Span {
            start: name.start,
            end: tokens[name_tokens].end,
        },
        modifiers: words.iter().map(|t| span(t)).collect(),
        values: value_words(text, &tokens[colon + 1..]),
    })
}

/// The values of the `DEFINE ENUM` statements at the start of `tokens`.
fn value_words(text: &str, tokens: &[&Token]) -> Vec<ValueWords> {
    let slice = |start: u32, end: u32| &text[start as usize..end as usize];
    let is = |token: &Token, word: &str| token.slice(text).eq_ignore_ascii_case(word);
    let mut values = Vec::new();
    let mut i = 0;
    while i + 1 < tokens.len() && tokens[i + 1].kind == Kind::KwEnum {
        i += 2;
        while i < tokens.len() && tokens[i].kind != Kind::Period {
            let name = tokens[i];
            i += 1;
            let mut value = None;
            if tokens.get(i).is_some_and(|t| t.kind == Kind::Equals) {
                let from = i + 1;
                let mut to = from;
                // `-1`, `7` or `Read, Write`: a sign or a comma takes one more.
                while to < tokens.len() {
                    let joins = is(tokens[to], "-") || is(tokens[to], ",");
                    let joined = to > from && is(tokens[to - 1], ",");
                    if to == from || joins || joined || is(tokens[to - 1], "-") {
                        to += 1;
                    } else {
                        break;
                    }
                }
                if to > from {
                    value = Some(Span {
                        start: tokens[from].start,
                        end: tokens[to - 1].end,
                    });
                }
                i = to;
            }
            let alone = tokens.get(i).is_none_or(|next| {
                next.kind == Kind::Period || slice(name.end, next.start).contains('\n')
            });
            values.push(ValueWords {
                name: Span {
                    start: name.start,
                    end: name.end,
                },
                value,
                alone,
            });
        }
        i += 1;
    }
    values
}

fn enum_item(tree: Tree<'_>, words: &EnumWords, file: File<'_>) -> TypeItem {
    let declared = tree.text(words.name).to_string();
    let at = (words.name.start, words.header);
    let mut item = blank(tree, TypeKind::Enum, declared, at, file);
    item.is_flags = words
        .modifiers
        .iter()
        .any(|m| tree.text(*m).eq_ignore_ascii_case("flags"));
    let annotations = annotations_before(tree.view.program.top_level(), words.header.start);
    item.annotations = tree.annotations(&annotations);
    let above = type_doc(tree.comments(), &annotations, words.header.start);
    item.doc = finish(above, &item.annotations, Some(&[]), false);
    item.values = words
        .values
        .iter()
        .map(|value| EnumValue {
            name: tree.text(value.name).to_string(),
            value: value.value.map(|v| tree.text(v).to_string()),
            doc: finish(value_doc(tree.comments(), value), &[], None, false),
            place: tree.view.place(value.name.start),
        })
        .collect();
    item
}
