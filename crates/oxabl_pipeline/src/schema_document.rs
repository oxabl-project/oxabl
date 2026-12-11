//! What an editor shows of one open `.df` document: the outline, the folds, the
//! hover, the completions and the semantic tokens (`docs/design/df-documents.md`).
//!
//! Every function reads the lossless tree of the text that the editor holds, and
//! returns byte offsets of that text. The outline, the folds, the completions and
//! the tokens read the tree alone: they need no earlier file, so they answer for a
//! file that extends another one. Only [`hover`] reads a [`Schema`], the fold of
//! the configured files before the document and the document itself.

use std::collections::HashMap;

use oxabl_ast::Span;
use oxabl_schema::{
    AttributeValue, Directive, Index, ObjectKind, Schema, Sequence, Table, TreeTokenKind, Verb,
    attribute_keywords, fold_atom,
};

use crate::navigate::{SemanticKind, SemanticModifiers, SemanticToken};
use crate::outline_marker::LIMIT_REACHED;
use crate::schema_hover::{code, field_markdown, inline, table_markdown};
use crate::{MAX_INCLUDED_SYMBOLS, ROOT_FILE_ID};

pub use oxabl_schema::DfTree;

/// Read the text of a `.df` document into the tree that the functions of this
/// module take. Its spans are in [`ROOT_FILE_ID`].
#[must_use]
pub fn parse(text: &str) -> DfTree {
    oxabl_schema::parse_df_tree(text, ROOT_FILE_ID)
}

/// The kind of an outline entry.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DfSymbolKind {
    Table,
    Field,
    Index,
    Sequence,
    /// A directive that adds no object: `UPDATE FIELD t.f`, `DROP TABLE t`.
    Directive,
    /// A table of an earlier file that this file adds fields or indexes to.
    Container,
}

/// One entry of the outline.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DfSymbol {
    pub name: String,
    pub detail: Option<String>,
    pub kind: DfSymbolKind,
    /// The directive. A table also covers the directives of its fields and
    /// indexes, so a cursor in one of them is inside the table.
    pub range: Span,
    /// The name token, inside `range`.
    pub selection: Span,
    pub children: Vec<DfSymbol>,
}

/// The detail of the entry of a table that the file does not declare.
pub const ANOTHER_FILE: &str = "declared in another file";

/// The most entries an outline holds, children included: the limit of the ABL
/// outline for the declarations of includes. A schema dump of a large database
/// has hundreds of thousands of them, and an editor asks again after each edit.
pub const MAX_OUTLINE_SYMBOLS: usize = MAX_INCLUDED_SYMBOLS;

/// The outline: a table with the fields and indexes that the file adds to it, a
/// container for a table of another file, a sequence, and one entry for every
/// other directive.
///
/// An outline of more than [`MAX_OUTLINE_SYMBOLS`] entries has no children: each
/// table that had some says so in its detail (`outline limit reached`, the marker
/// of the ABL outline). When the top level alone is over the limit, the list is
/// cut and its last entry is that marker, with the number of entries it stands
/// for.
#[must_use]
pub fn outline(tree: &DfTree) -> Vec<DfSymbol> {
    bounded(unbounded_outline(tree))
}

fn bounded(mut top: Vec<DfSymbol>) -> Vec<DfSymbol> {
    let count = |symbols: &[DfSymbol]| -> usize {
        symbols.iter().map(|symbol| 1 + symbol.children.len()).sum()
    };
    if count(&top) <= MAX_OUTLINE_SYMBOLS {
        return top;
    }
    for symbol in &mut top {
        if symbol.children.is_empty() {
            continue;
        }
        symbol.children.clear();
        symbol.detail = Some(match symbol.detail.take() {
            Some(detail) => format!("{detail}, {LIMIT_REACHED}"),
            None => LIMIT_REACHED.to_string(),
        });
    }
    if top.len() > MAX_OUTLINE_SYMBOLS {
        let cut = top.split_off(MAX_OUTLINE_SYMBOLS - 1);
        let first = &cut[0];
        let end = cut.iter().map(|symbol| symbol.range.end).max();
        top.push(DfSymbol {
            name: LIMIT_REACHED.to_string(),
            detail: Some(format!("{} more", cut.len())),
            kind: DfSymbolKind::Directive,
            range: Span {
                start: first.range.start,
                end: end.unwrap_or(first.range.end),
            },
            selection: first.selection,
            children: Vec::new(),
        });
    }
    top
}

fn unbounded_outline(tree: &DfTree) -> Vec<DfSymbol> {
    let mut top: Vec<DfSymbol> = Vec::new();
    // The entry of each table of the file, by its name in lower case.
    let mut tables: HashMap<String, usize> = HashMap::new();
    for directive in tree.directives() {
        if matches!(directive.verb, Verb::Annotation | Verb::Unknown) {
            continue;
        }
        let first = directive.names.first().map(|&at| name_of(tree, at));
        match (directive.verb, directive.object, first) {
            (Verb::Add, ObjectKind::Table, Some(name)) => {
                tables.insert(name.to_lowercase(), top.len());
                top.push(symbol(tree, directive, DfSymbolKind::Table, name, None));
            }
            (Verb::Add, ObjectKind::Sequence, Some(name)) => {
                top.push(symbol(tree, directive, DfSymbolKind::Sequence, name, None));
            }
            (Verb::Add, ObjectKind::Field | ObjectKind::Index, Some(name))
                if directive.names.len() >= 2 =>
            {
                let (kind, detail) = if directive.object == ObjectKind::Field {
                    (DfSymbolKind::Field, type_of(tree, directive))
                } else {
                    (DfSymbolKind::Index, index_flags(tree, directive))
                };
                let child = symbol(tree, directive, kind, name, detail);
                let table = name_of(tree, directive.names[1]);
                let at = *tables.entry(table.to_lowercase()).or_insert_with(|| {
                    top.push(container(tree, directive, table));
                    top.len() - 1
                });
                let parent = &mut top[at];
                parent.range.end = parent.range.end.max(child.range.end);
                parent.children.push(child);
            }
            _ => top.push(plain(tree, directive)),
        }
    }
    top
}

fn symbol(
    tree: &DfTree,
    directive: &Directive,
    kind: DfSymbolKind,
    name: String,
    detail: Option<String>,
) -> DfSymbol {
    DfSymbol {
        name: shown(name),
        detail,
        kind,
        range: directive.span,
        selection: directive
            .names
            .first()
            .map_or(directive.span, |&at| tree.tokens()[at as usize].span),
        children: Vec::new(),
    }
}

fn container(tree: &DfTree, first: &Directive, table: String) -> DfSymbol {
    DfSymbol {
        name: shown(table),
        detail: Some(ANOTHER_FILE.to_string()),
        kind: DfSymbolKind::Container,
        range: first.span,
        selection: tree.tokens()[first.names[1] as usize].span,
        children: Vec::new(),
    }
}

/// An entry for a directive that adds no object: the keywords and the names, as
/// `UPDATE FIELD t.f` and `RENAME FIELD t.a TO b`.
fn plain(tree: &DfTree, directive: &Directive) -> DfSymbol {
    let header_end = directive.names.first().copied().unwrap_or_else(|| {
        directive
            .attributes
            .first()
            .map_or(directive.tokens.end, |a| a.tokens.start)
    });
    let words: Vec<String> = (directive.tokens.start..header_end)
        .filter(|&at| tree.tokens()[at as usize].kind == TreeTokenKind::Word)
        .take(4)
        .map(|at| tree.token_text(at).to_ascii_uppercase())
        .collect();
    let names: Vec<String> = directive
        .names
        .iter()
        .map(|&at| name_of(tree, at))
        .collect();
    let mut label = words.join(" ");
    if let Some(first) = names.first() {
        label.push(' ');
        match (directive.object, names.get(table_place(directive))) {
            (ObjectKind::Field | ObjectKind::Index, Some(table)) => {
                label.push_str(&format!("{table}.{first}"));
            }
            _ => label.push_str(first),
        }
    }
    if directive.verb == Verb::Rename
        && let Some(new_name) = names.get(new_name_place(directive))
    {
        label.push_str(" TO ");
        label.push_str(new_name);
    }
    DfSymbol {
        name: shown(label),
        detail: None,
        kind: DfSymbolKind::Directive,
        range: directive.span,
        selection: tree.tokens()[directive
            .names
            .first()
            .copied()
            .unwrap_or(directive.tokens.start) as usize]
            .span,
        children: Vec::new(),
    }
}

/// An outline name is never empty: an editor refuses an empty name.
fn shown(name: String) -> String {
    if name.is_empty() {
        "\"\"".to_string()
    } else {
        name
    }
}

/// The data type of an `ADD FIELD`: the word after its `AS`.
fn type_of(tree: &DfTree, directive: &Directive) -> Option<String> {
    let end = directive
        .attributes
        .first()
        .map_or(directive.tokens.end, |a| a.tokens.start);
    let mut words = (directive.tokens.start..end)
        .filter(|&at| tree.tokens()[at as usize].kind == TreeTokenKind::Word);
    words.find(|&at| tree.token_text(at).eq_ignore_ascii_case("AS"))?;
    words.next().map(|at| tree.token_text(at).to_string())
}

fn index_flags(tree: &DfTree, directive: &Directive) -> Option<String> {
    let mut flags = Vec::new();
    for attribute in &directive.attributes {
        let name = attribute.name(tree);
        for flag in ["PRIMARY", "UNIQUE", "WORD", "INACTIVE"] {
            if name.eq_ignore_ascii_case(flag) {
                flags.push(flag.to_ascii_lowercase());
            }
        }
    }
    (!flags.is_empty()).then(|| flags.join(", "))
}

/// The name in the quoted token `at`, without its quotes, a doubled quote read
/// as one.
fn name_of(tree: &DfTree, at: u32) -> String {
    let raw = tree.token_text(at);
    let inner = raw.strip_prefix('"').unwrap_or(raw);
    let inner = if raw.len() >= 2 && raw.ends_with('"') {
        &inner[..inner.len() - 1]
    } else {
        inner
    };
    inner.replace("\"\"", "\"")
}

/// The span of each directive that covers more than one line, and of the footer
/// when it does. A client folds from the first line to the last.
#[must_use]
pub fn folding(tree: &DfTree) -> Vec<Span> {
    let text = tree.text();
    tree.directives()
        .iter()
        .map(|d| d.span)
        .chain(tree.trailer().map(|t| t.span))
        .filter(|span| {
            text.get(span.start as usize..span.end as usize)
                .is_some_and(|part| part.contains('\n'))
        })
        .collect()
}

/// A hover: the Markdown and the name token it is about.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DfHover {
    pub span: Span,
    pub markdown: String,
}

/// The hover of the name at `offset`, read in `schema`, the fold of the
/// configured files up to and including this one. A name that the schema does
/// not have gives nothing: an object that a later directive of the file renames
/// or drops, or a table that no file declares.
#[must_use]
pub fn hover(tree: &DfTree, schema: &Schema, offset: u32) -> Option<DfHover> {
    let directive = tree.directive_at(offset)?;
    let place = directive
        .names
        .iter()
        .position(|&at| contains(tree.tokens()[at as usize].span, offset))?;
    let span = tree.tokens()[directive.names[place] as usize].span;
    let name = name_of(tree, directive.names[place]);
    let markdown = match named_object(directive, place)? {
        Named::Table => table_markdown(schema.get(&fold_atom(&name))?),
        Named::Field => {
            let table = table_of(tree, directive, schema)?;
            field_markdown(table, table.field(&name)?)
        }
        Named::Index => {
            let table = table_of(tree, directive, schema)?;
            index_markdown(&table.display_name, table.get_index(&fold_atom(&name))?)
        }
        Named::Sequence => sequence_markdown(schema.sequence(&name)?),
    };
    Some(DfHover { span, markdown })
}

#[derive(Clone, Copy)]
enum Named {
    Table,
    Field,
    Index,
    Sequence,
}

/// What the name at `place` of the header of `directive` is.
///
/// `ADD FIELD "f" OF "t"` names the field first and its table second.
/// `RENAME FIELD "a" OF "t" TO "b"` names the old field, the table and the new
/// field. `RENAME INDEX "a" TO "b" ON "t"` names the old index, the new index
/// and the table.
fn named_object(directive: &Directive, place: usize) -> Option<Named> {
    match directive.object {
        ObjectKind::Table => Some(Named::Table),
        ObjectKind::Field | ObjectKind::Index if place == table_place(directive) => {
            Some(Named::Table)
        }
        ObjectKind::Field => Some(Named::Field),
        ObjectKind::Index => Some(Named::Index),
        ObjectKind::Sequence => Some(Named::Sequence),
        _ => None,
    }
}

/// The place of the table name in the header of a field or index directive.
fn table_place(directive: &Directive) -> usize {
    if directive.verb == Verb::Rename && directive.object == ObjectKind::Index {
        2
    } else {
        1
    }
}

/// The place of the new name in the header of a `RENAME` directive: the second
/// name of `RENAME TABLE "a" TO "b"` and `RENAME INDEX "a" TO "b" ON "t"`, the
/// third of `RENAME FIELD "a" OF "t" TO "b"`.
fn new_name_place(directive: &Directive) -> usize {
    if directive.object == ObjectKind::Field {
        2
    } else {
        1
    }
}

/// The table of the field or index of `directive`.
fn table_of<'s>(tree: &DfTree, directive: &Directive, schema: &'s Schema) -> Option<&'s Table> {
    let at = *directive.names.get(table_place(directive))?;
    schema.get(&fold_atom(&name_of(tree, at)))
}

fn contains(span: Span, offset: u32) -> bool {
    span.start <= offset && offset <= span.end
}

fn index_markdown(table: &str, index: &Index) -> String {
    let mut out = code(&format!("INDEX {table}.{}", index.display_name));
    let mut facts = Vec::new();
    for (set, flag) in [
        (index.primary, "Primary"),
        (index.unique, "Unique"),
        (index.word, "Word"),
        (index.inactive, "Inactive"),
        (index.is_local, "Local"),
    ] {
        if set {
            facts.push(flag.to_string());
        }
    }
    if let Some(area) = index.area.as_deref().filter(|a| !a.is_empty()) {
        facts.push(format!("Area: {}", inline(area)));
    }
    if !facts.is_empty() {
        out.push_str("\n\n");
        out.push_str(&facts.join(" · "));
    }
    if !index.fields.is_empty() {
        let fields: Vec<String> = index
            .fields
            .iter()
            .map(|part| {
                if part.ascending {
                    part.display_name.clone()
                } else {
                    format!("{} DESC", part.display_name)
                }
            })
            .collect();
        out.push_str("\n\nFields: ");
        out.push_str(&inline(&fields.join(", ")));
    }
    out
}

fn sequence_markdown(sequence: &Sequence) -> String {
    let mut out = code(&format!("SEQUENCE {}", sequence.display_name));
    let number = |label: &str, value: Option<i64>| match value {
        Some(value) => format!("{label}: {}", inline(&value.to_string())),
        None => format!("{label}: none"),
    };
    let facts = [
        number("Initial", sequence.initial),
        number("Increment", sequence.increment),
        number("Minimum", sequence.min_val),
        number("Maximum", sequence.max_val),
        if sequence.cycle_on_limit {
            "Cycles at its limit".to_string()
        } else {
            "Stops at its limit".to_string()
        },
    ];
    out.push_str("\n\n");
    out.push_str(&facts.join(" · "));
    out
}

/// What a completion item is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DfCompletionKind {
    /// A directive, or the object word of one.
    Keyword,
    /// An attribute of the object of the directive.
    Attribute,
    /// A data type after `AS`.
    Type,
    /// A quoted area name that the file already uses.
    Area,
    /// `yes` or `no`.
    Value,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DfCompletion {
    pub label: String,
    pub kind: DfCompletionKind,
}

/// The completions at an offset, and the bytes that each one replaces: the word
/// before the offset, with its opening quote.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DfCompletions {
    pub replace: Span,
    pub items: Vec<DfCompletion>,
}

const OBJECTS: [&str; 4] = ["TABLE", "FIELD", "INDEX", "SEQUENCE"];
const VERBS: [&str; 4] = ["ADD", "UPDATE", "RENAME", "DROP"];
/// The attributes that a directive can have more than once.
const REPEATED: [&str; 3] = ["INDEX-FIELD", "FIELD-TRIGGER", "TABLE-TRIGGER"];
/// The data types that `AS` takes, as a dump writes them.
const TYPES: [&str; 15] = [
    "integer",
    "int64",
    "decimal",
    "character",
    "longchar",
    "logical",
    "date",
    "datetime",
    "datetime-tz",
    "handle",
    "raw",
    "recid",
    "rowid",
    "blob",
    "clob",
];

/// The completions at `offset`:
///
/// - at the start of a line right below a line of a directive, the attributes
///   of its object that it does not have yet;
/// - at the start of any other line, the directives (`ADD TABLE`, `UPDATE FIELD`
///   and so on), and after a directive word its object words;
/// - after `AS`, the data types;
/// - after `AREA` and `LOB-AREA`, the area names that the file uses;
/// - after `ENCRYPTION` and `CYCLE-ON-LIMIT`, `yes` and `no`.
///
/// Inside a comment, or inside a string that starts before the word, there is
/// none. Only the items that start with the word typed so far are given.
#[must_use]
pub fn completion(tree: &DfTree, offset: u32) -> DfCompletions {
    let text = tree.text();
    let offset = char_boundary_at_or_before(text, offset as usize);
    let word = word_start(text, offset);
    let replace = Span {
        start: to_u32(word),
        end: to_u32(offset),
    };
    if in_comment_or_string(tree, word) {
        return DfCompletions {
            replace,
            items: Vec::new(),
        };
    }
    let line_start = text[..word].rfind('\n').map_or(0, |at| at + 1);
    let before = text[line_start..word].trim_end();
    let items = match before.split_whitespace().last() {
        None => at_line_start(tree, line_start, word),
        Some(last) => after_word(tree, last, before, word),
    };
    let typed = text[word..offset].to_lowercase();
    DfCompletions {
        replace,
        items: items
            .into_iter()
            .filter(|item| item.label.to_lowercase().starts_with(&typed))
            .collect(),
    }
}

/// A byte offset of a text that `parse_df_tree` accepted, so it fits.
fn to_u32(offset: usize) -> u32 {
    u32::try_from(offset).unwrap_or(u32::MAX)
}

fn char_boundary_at_or_before(text: &str, offset: usize) -> usize {
    let mut at = offset.min(text.len());
    while !text.is_char_boundary(at) {
        at -= 1;
    }
    at
}

/// Where the word before `offset` starts: its letters, digits, `-` and `_`, and
/// a quote before them.
fn word_start(text: &str, offset: usize) -> usize {
    let bytes = text.as_bytes();
    let mut at = offset;
    while at > 0 && (bytes[at - 1].is_ascii_alphanumeric() || matches!(bytes[at - 1], b'-' | b'_'))
    {
        at -= 1;
    }
    if at > 0 && bytes[at - 1] == b'"' {
        at -= 1;
    }
    at
}

/// Whether the byte before `word` is in a comment, or in a string that goes on
/// past `word`.
fn in_comment_or_string(tree: &DfTree, word: usize) -> bool {
    let Some(probe) = word.checked_sub(1) else {
        return false;
    };
    let tokens = tree.tokens();
    let at = tokens.partition_point(|t| (t.span.end as usize) <= probe);
    let Some(token) = tokens.get(at).filter(|t| (t.span.start as usize) <= probe) else {
        return false;
    };
    match token.kind {
        TreeTokenKind::LineComment | TreeTokenKind::BlockComment => true,
        TreeTokenKind::QuotedString => (token.span.end as usize) > word,
        _ => false,
    }
}

fn keyword(label: String) -> DfCompletion {
    DfCompletion {
        label,
        kind: DfCompletionKind::Keyword,
    }
}

fn at_line_start(tree: &DfTree, line_start: usize, word: usize) -> Vec<DfCompletion> {
    let text = tree.text();
    // The line right above is the line of a directive when it is not blank.
    let above_end = line_start.checked_sub(1);
    let above = above_end.map(|end| {
        let start = text[..end].rfind('\n').map_or(0, |at| at + 1);
        &text[start..end]
    });
    let directive = tree
        .directives()
        .iter()
        .rev()
        .find(|d| (d.span.start as usize) < line_start);
    let in_footer = tree
        .trailer()
        .is_some_and(|trailer| (trailer.span.start as usize) < line_start);
    if let (Some(above), Some(directive)) = (above, directive)
        && !above.trim().is_empty()
    {
        // Inside a directive: only an `ADD` or an `UPDATE` has attributes.
        let has_attributes = matches!(directive.verb, Verb::Add | Verb::Update) && !in_footer;
        return if has_attributes {
            attributes_of(tree, directive, word)
        } else {
            Vec::new()
        };
    }
    VERBS
        .iter()
        .flat_map(|verb| OBJECTS.iter().map(move |object| format!("{verb} {object}")))
        .map(keyword)
        .collect()
}

fn attributes_of(tree: &DfTree, directive: &Directive, word: usize) -> Vec<DfCompletion> {
    attribute_keywords(directive.object)
        .filter(|keyword| {
            // The attribute that holds the word being typed does not count.
            !directive.attributes.iter().any(|attribute| {
                attribute.name(tree).eq_ignore_ascii_case(keyword)
                    && !REPEATED.contains(keyword)
                    && !contains(attribute.span, to_u32(word))
            })
        })
        .map(|keyword| DfCompletion {
            label: keyword.to_string(),
            kind: DfCompletionKind::Attribute,
        })
        .collect()
}

/// The completions after `last`, the word before the one being typed.
fn after_word(tree: &DfTree, last: &str, before: &str, word: usize) -> Vec<DfCompletion> {
    let item = |label: &str, kind| DfCompletion {
        label: label.to_string(),
        kind,
    };
    match last.to_ascii_uppercase().as_str() {
        "AS" => TYPES
            .iter()
            .map(|label| item(label, DfCompletionKind::Type))
            .collect(),
        "AREA" | "LOB-AREA" => areas(tree, word)
            .into_iter()
            .map(|label| DfCompletion {
                label,
                kind: DfCompletionKind::Area,
            })
            .collect(),
        "ENCRYPTION" | "CYCLE-ON-LIMIT" => ["yes", "no"]
            .iter()
            .map(|label| item(label, DfCompletionKind::Value))
            .collect(),
        _ => {
            // The object word after a directive word that is alone on its line.
            let mut words = before.split_whitespace();
            let alone = words.next().is_some_and(|first| {
                words.next().is_none() && VERBS.iter().any(|v| first.eq_ignore_ascii_case(v))
            });
            if alone {
                OBJECTS
                    .iter()
                    .map(|label| keyword((*label).to_string()))
                    .collect()
            } else {
                Vec::new()
            }
        }
    }
}

/// The quoted names that `AREA` and `LOB-AREA` give in the file, each once, as
/// written with quotes. The attribute that holds `word` is the one being typed.
fn areas(tree: &DfTree, word: usize) -> Vec<String> {
    let mut names: Vec<String> = Vec::new();
    for attribute in tree.directives().iter().flat_map(|d| &d.attributes) {
        let name = attribute.name(tree);
        let is_area = name.eq_ignore_ascii_case("AREA") || name.eq_ignore_ascii_case("LOB-AREA");
        if !is_area || contains(attribute.span, to_u32(word)) {
            continue;
        }
        if let AttributeValue::Quoted(at) = attribute.value {
            let written = tree.token_text(at);
            if written.len() >= 2 && written.ends_with('"') && !names.iter().any(|n| n == written) {
                names.push(written.to_string());
            }
        }
    }
    names.sort();
    names
}

/// The names of the file as semantic tokens: tables, fields, indexes and
/// sequences, without their quotes. A name that an `ADD` directive declares has
/// the `declaration` modifier. The tokens are sorted and do not overlap.
#[must_use]
pub fn tokens(tree: &DfTree) -> Vec<SemanticToken> {
    let mut out = Vec::new();
    for directive in tree.directives() {
        for (place, &at) in directive.names.iter().enumerate() {
            let is_table_place = place == table_place(directive);
            let kind = match (directive.object, is_table_place) {
                (ObjectKind::Table, _) | (ObjectKind::Field | ObjectKind::Index, true) => {
                    SemanticKind::Table
                }
                (ObjectKind::Field, _) => SemanticKind::DatabaseField,
                (ObjectKind::Index, _) => SemanticKind::Index,
                (ObjectKind::Sequence, _) => SemanticKind::Sequence,
                _ => continue,
            };
            out.push(token(
                tree,
                at,
                kind,
                directive.verb == Verb::Add && place == 0,
            ));
        }
        for attribute in &directive.attributes {
            if let AttributeValue::IndexField(parts) = attribute.value
                && let Some(field) = parts.field
            {
                out.push(token(tree, field, SemanticKind::DatabaseField, false));
            }
        }
    }
    out.retain(|token| token.span.start < token.span.end);
    out.sort_by_key(|token| token.span.start);
    out
}

/// The token of the quoted name `at`, without its quotes.
fn token(tree: &DfTree, at: u32, kind: SemanticKind, declares: bool) -> SemanticToken {
    let whole = tree.tokens()[at as usize].span;
    let raw = tree.token_text(at);
    let opens = u32::from(raw.starts_with('"'));
    let closes = u32::from(raw.len() >= 2 && raw.ends_with('"'));
    SemanticToken {
        span: Span {
            start: whole.start + opens,
            end: whole.end - closes,
        },
        kind,
        modifiers: if declares {
            SemanticModifiers::DECLARATION
        } else {
            SemanticModifiers::default()
        },
    }
}
