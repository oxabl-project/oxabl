//! What an editor shows of one open `.df` document: the outline, the folds, the
//! hover, the completions and the semantic tokens (`docs/design/df-documents.md`).
//!
//! Every function reads the lossless tree of the text that the editor holds, and
//! returns byte offsets of that text. The outline, the folds, the completions and
//! the tokens read the tree alone: they need no earlier file, so they answer for a
//! file that extends another one. Only [`hover`] reads a [`Schema`], the fold of
//! the configured files before the document and the document itself.

use std::collections::HashMap;
use std::path::Path;

use oxabl_ast::Span;
use oxabl_schema::{
    AttributeValue, DatabaseId, DatabaseScope, Directive, Index, Lookup, ObjectKind, Schema,
    Sequence, SequenceId, Table, TableId, TreeTokenKind, Verb, attribute_keywords, fold_atom,
};

use crate::layout::earlier_files_of;
use crate::navigate::{SemanticKind, SemanticModifiers, SemanticToken};
use crate::outline_marker::LIMIT_REACHED;
use crate::schema_hover::{code, field_markdown, inline, table_markdown};
use crate::usage::{GapKind, PlaceUsage, UsageIndex, Window, usage_line};
use crate::{MAX_INCLUDED_SYMBOLS, PipelineConfig, ROOT_FILE_ID};

pub use oxabl_schema::{DfFormat, DfTree, format_df};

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

/// The object a name of a `.df` document stands for. The names are as the
/// document writes them: a lookup in a schema ignores their case.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum SchemaObject {
    Table { table: String },
    Field { table: String, field: String },
    Index { table: String, index: String },
    Sequence { sequence: String },
}

impl SchemaObject {
    /// The name of the table, for an object that has one.
    #[must_use]
    pub fn table(&self) -> Option<&str> {
        match self {
            SchemaObject::Table { table }
            | SchemaObject::Field { table, .. }
            | SchemaObject::Index { table, .. } => Some(table),
            SchemaObject::Sequence { .. } => None,
        }
    }

    /// The database that the table or sequence is written with (`db.name`),
    /// and the object as a `.df` document writes it.
    #[must_use]
    pub fn apart(&self) -> (Option<&str>, SchemaObject) {
        let mut object = self.clone();
        let (SchemaObject::Table { table: name }
        | SchemaObject::Field { table: name, .. }
        | SchemaObject::Index { table: name, .. }
        | SchemaObject::Sequence { sequence: name }) = self;
        let Some((database, bare)) = name.split_once('.') else {
            return (None, object);
        };
        match &mut object {
            SchemaObject::Table { table: name }
            | SchemaObject::Field { table: name, .. }
            | SchemaObject::Index { table: name, .. }
            | SchemaObject::Sequence { sequence: name } => *name = bare.to_string(),
        }
        (Some(database), object)
    }

    /// This object with its table or sequence written `database.name`.
    #[must_use]
    pub fn in_database(&self, database: &str) -> SchemaObject {
        let mut object = self.clone();
        match &mut object {
            SchemaObject::Table { table: name }
            | SchemaObject::Field { table: name, .. }
            | SchemaObject::Index { table: name, .. }
            | SchemaObject::Sequence { sequence: name } => *name = format!("{database}.{name}"),
        }
        object
    }

    /// Whether `other` is this object, ASCII case ignored.
    fn same_as(&self, other: &SchemaObject) -> bool {
        let same = |a: &str, b: &str| a.eq_ignore_ascii_case(b);
        match (self, other) {
            (SchemaObject::Table { table: a }, SchemaObject::Table { table: b }) => same(a, b),
            (
                SchemaObject::Field {
                    table: t1,
                    field: f1,
                },
                SchemaObject::Field {
                    table: t2,
                    field: f2,
                },
            ) => same(t1, t2) && same(f1, f2),
            (
                SchemaObject::Index {
                    table: t1,
                    index: i1,
                },
                SchemaObject::Index {
                    table: t2,
                    index: i2,
                },
            ) => same(t1, t2) && same(i1, i2),
            (SchemaObject::Sequence { sequence: a }, SchemaObject::Sequence { sequence: b }) => {
                same(a, b)
            }
            _ => false,
        }
    }
}

/// The table that `name`, the table of a [`SchemaObject`], stands for in the
/// schema of the workspace: the name, or `db.name` with two or more databases.
/// No abbreviation.
#[must_use]
pub fn object_table(schema: &Schema, name: &str) -> Option<TableId> {
    if !schema.is_multi() {
        return schema.table_id(&fold_atom(name));
    }
    let (database, table) = name.split_once('.')?;
    let database = schema.database_named(&fold_atom(database))?;
    let named = schema.tables_named(&fold_atom(table));
    named
        .iter()
        .copied()
        .find(|&id| schema.database_of(id) == database)
}

/// [`object_table`] for the name of a sequence.
#[must_use]
pub fn object_sequence(schema: &Schema, name: &str) -> Option<SequenceId> {
    let (scope, name) = if schema.is_multi() {
        let (database, name) = name.split_once('.')?;
        let database = schema.database_named(&fold_atom(database))?;
        (DatabaseScope::In(database), name)
    } else {
        (DatabaseScope::Any, name)
    };
    match schema.lookup_sequence(&fold_atom(name), scope).lookup {
        Lookup::One(id) => Some(id),
        Lookup::Ambiguous { .. } | Lookup::NotKnown { .. } | Lookup::None => None,
    }
}

/// `object`, with the names that the document at `path` writes, as the schema
/// of the workspace knows it: itself with one database. With two or more, one
/// object for each database of the document, its table or sequence written
/// `db.name`, and none for a document of no database.
#[must_use]
pub fn document_objects(
    config: &PipelineConfig,
    path: &Path,
    object: &SchemaObject,
) -> Vec<SchemaObject> {
    if !config.schema.is_multi() {
        return vec![object.clone()];
    }
    document_databases(config, path)
        .into_iter()
        .map(|database| object.in_database(database))
        .collect()
}

/// The databases that load the schema file at `path`, none when it is no schema
/// file of the workspace. It reads the path of each schema file, so a caller
/// with many objects of one document asks once.
#[must_use]
pub fn document_databases<'c>(config: &'c PipelineConfig, path: &Path) -> Vec<&'c str> {
    oxabl_common::test_tally::count(oxabl_common::test_tally::DOCUMENT_DATABASES);
    let histories = crate::schema_lint::place_of(config, path)
        .map(|place| earlier_files_of(place, &config.schema_files, &config.schema_layout));
    histories
        .into_iter()
        .flatten()
        .filter_map(|history| history.database)
        .collect()
}

/// The databases that load each schema file of the workspace, by the position
/// of the file. With one database, that one for each.
#[must_use]
pub fn databases_of_schema_files(config: &PipelineConfig) -> Vec<Vec<DatabaseId>> {
    (0..config.schema_files.len())
        .map(|at| {
            if !config.schema.is_multi() {
                return vec![DatabaseId::FIRST];
            }
            earlier_files_of(at, &config.schema_files, &config.schema_layout)
                .into_iter()
                .filter_map(|history| history.database)
                .filter_map(|database| config.schema.database_named(&fold_atom(database)))
                .collect()
        })
        .collect()
}

/// The objects that `object` of a request names: itself when it carries its
/// database (`db.name`), and otherwise what [`document_objects`] gives for the
/// document at `path`. With one database, itself.
#[must_use]
pub fn request_objects(
    config: &PipelineConfig,
    path: Option<&Path>,
    object: &SchemaObject,
) -> Vec<SchemaObject> {
    if !config.schema.is_multi() || object.apart().0.is_some() {
        return vec![object.clone()];
    }
    path.map_or_else(Vec::new, |path| document_objects(config, path, object))
}

/// The one object of `objects`, which are one name in the databases that hold
/// it, as the document at `path` writes it: `None` when the document belongs
/// to none of those databases. With one database, every document does.
#[must_use]
pub fn written_in(
    config: &PipelineConfig,
    path: &Path,
    objects: &[SchemaObject],
) -> Option<SchemaObject> {
    let first = objects.first()?;
    if !config.schema.is_multi() {
        return Some(first.clone());
    }
    let (_, written) = first.apart();
    document_objects(config, path, &written)
        .iter()
        .any(|held| objects.iter().any(|object| object.same_as(held)))
        .then_some(written)
}

/// [`crate::usage::add_usage_line`] for `object`, a name of the `.df` document
/// at `path`, with two or more databases: a line for the object of each
/// database of the document. `schema` is the one the pass `index` was made
/// with.
pub fn add_document_usage_lines(
    markdown: &mut String,
    (config, path, object): (&PipelineConfig, &Path, &SchemaObject),
    index: &UsageIndex,
    schema: &Schema,
) {
    let objects = document_objects(config, path, object);
    for object in &objects {
        let (table, field) = match object {
            SchemaObject::Table { table } => (table, None),
            SchemaObject::Field { table, field } => (table, Some(field.as_str())),
            SchemaObject::Index { .. } | SchemaObject::Sequence { .. } => continue,
        };
        let line = object_table(schema, table).and_then(|id| usage_line(index, schema, id, field));
        let Some(line) = line else { continue };
        markdown.push_str("\n\n");
        if objects.len() > 1
            && let Some(database) = object.apart().0
        {
            markdown.push_str(&format!("`{database}`: "));
        }
        markdown.push_str(&line);
    }
}

/// A name token of a `.df` document, the object it stands for, and whether it
/// declares that object: it is the name that a directive gives its own object
/// (`ADD FIELD "f"`, `DROP TABLE "t"`, `RENAME INDEX "a" TO "b"`). The table
/// of `OF "t"` and `ON "t"` and the names of an `INDEX-FIELD` only use theirs.
struct NamedPlace {
    span: Span,
    object: SchemaObject,
    declares: bool,
}

/// The name tokens of `directive`: the header names, and the field names of an
/// `INDEX-FIELD`. This is the one table of the forms (`named_object` and
/// `table_place` say what a place of a header is).
fn named_places(tree: &DfTree, directive: &Directive) -> Vec<NamedPlace> {
    let mut out = Vec::new();
    let table = directive
        .names
        .get(table_place(directive))
        .map(|&at| name_of(tree, at));
    for (place, &at) in directive.names.iter().enumerate() {
        let Some(kind) = named_object(directive, place) else {
            continue;
        };
        let name = name_of(tree, at);
        let (object, declares) = match (kind, &table) {
            (Named::Table, _) => (
                SchemaObject::Table { table: name },
                directive.object == ObjectKind::Table,
            ),
            (Named::Field, Some(table)) => (
                SchemaObject::Field {
                    table: table.clone(),
                    field: name,
                },
                true,
            ),
            (Named::Index, Some(table)) => (
                SchemaObject::Index {
                    table: table.clone(),
                    index: name,
                },
                true,
            ),
            (Named::Sequence, _) => (SchemaObject::Sequence { sequence: name }, true),
            _ => continue,
        };
        out.push(NamedPlace {
            span: token(tree, at, SemanticKind::Table, false).span,
            object,
            declares,
        });
    }
    if directive.object == ObjectKind::Index
        && let Some(table) = table
    {
        for attribute in &directive.attributes {
            if let AttributeValue::IndexField(parts) = attribute.value
                && let Some(field) = parts.field
            {
                out.push(NamedPlace {
                    span: token(tree, field, SemanticKind::DatabaseField, false).span,
                    object: SchemaObject::Field {
                        table: table.clone(),
                        field: name_of(tree, field),
                    },
                    declares: false,
                });
            }
        }
    }
    out
}

/// The object whose name is at `offset`: a name of a directive header, the
/// table of an `OF` or an `ON`, or the field of an `INDEX-FIELD`. `None` on
/// anything else, and for a directive that is no table, field, index or
/// sequence directive.
#[must_use]
pub fn object_at(tree: &DfTree, offset: u32) -> Option<SchemaObject> {
    let directive = tree.directive_at(offset)?;
    named_places(tree, directive)
        .into_iter()
        .find(|place| place.span.start <= offset && offset <= place.span.end)
        .map(|place| place.object)
}

/// The object whose name is at `offset`, as [`object_at`] finds it, and the
/// bytes of the name without its quotes.
#[must_use]
pub fn name_at(tree: &DfTree, offset: u32) -> Option<(SchemaObject, Span)> {
    let directive = tree.directive_at(offset)?;
    named_places(tree, directive)
        .into_iter()
        .find(|place| place.span.start <= offset && offset <= place.span.end)
        .map(|place| (place.object, place.span))
}

/// A place of a `.df` text that names an object.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ObjectPlace {
    /// The name, without its quotes.
    pub span: Span,
    /// The directive that gives the object its own name: `ADD`, `UPDATE`, `DROP`
    /// or `RENAME` of the object. False for an `OF`, an `ON` and an `INDEX-FIELD`.
    pub declares: bool,
}

/// Every place of `tree` that names `object`. The names are compared as
/// written, so a name that a `RENAME` changed is two objects here, as in a
/// reading of the file from the top.
#[must_use]
pub fn object_places(tree: &DfTree, object: &SchemaObject) -> Vec<ObjectPlace> {
    tree.directives()
        .iter()
        .flat_map(|directive| named_places(tree, directive))
        .filter(|place| place.object.same_as(object))
        .map(|place| ObjectPlace {
            span: place.span,
            declares: place.declares,
        })
        .collect()
}

/// How far from the name of a table a `USE-INDEX` is looked for: the longest
/// phrase that is read. A longer one is not placed, and the caller says so.
const USE_INDEX_WINDOW: usize = 8192;

/// The name that the `USE-INDEX` of the search at byte `from` of `text` gives,
/// when it names the index `index` (ASCII case ignored, or an abbreviation of
/// it). `from` is the buffer name of the search: the phrase runs to the next
/// period, colon or comma outside brackets, so a `USE-INDEX` of another phrase
/// or of a `CAN-FIND` inside it is never read. `None` when the phrase names no
/// index, names another one, or is longer than [`USE_INDEX_WINDOW`].
#[must_use]
pub fn use_index_name(text: &str, from: u32, index: &str) -> Option<Span> {
    use oxabl_lexer::Kind;
    let from = from as usize;
    let tail = text.get(from..)?;
    let mut end = tail.len().min(USE_INDEX_WINDOW);
    while !tail.is_char_boundary(end) {
        end -= 1;
    }
    let window = &tail[..end];
    let ends_phrase = |token: &oxabl_lexer::Token| {
        window
            .as_bytes()
            .get(token.end as usize)
            .is_none_or(u8::is_ascii_whitespace)
    };
    let mut depth = 0u32;
    let mut tokens = oxabl_lexer::tokenize(window)
        .into_iter()
        .filter(|token| token.kind != Kind::Comment);
    while let Some(token) = tokens.next() {
        match token.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth = depth.checked_sub(1)?,
            Kind::Comma | Kind::Eof if depth == 0 => return None,
            Kind::Period | Kind::Colon if depth == 0 && ends_phrase(&token) => return None,
            Kind::UseIndex if depth == 0 => {
                let name = tokens.next()?;
                let written = window.get(name.start as usize..name.end as usize)?;
                let wanted = !written.is_empty()
                    && index
                        .get(..written.len())
                        .is_some_and(|head| head.eq_ignore_ascii_case(written));
                let base = u32::try_from(from).ok()?;
                return wanted.then(|| Span {
                    start: base + name.start,
                    end: base + name.end,
                });
            }
            _ => {}
        }
    }
    None
}

/// The most lens sites a document gives: the lenses of the first directives
/// in file order. A client resolves only the lenses in view.
pub const MAX_LENS_SITES: usize = 20_000;

/// A declaration that gets a reference lens: an `ADD TABLE`, `ADD FIELD`,
/// `ADD INDEX` or `ADD SEQUENCE`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LensSite {
    /// The start of the directive.
    pub start: u32,
    /// The start of the name the directive declares.
    pub name: u32,
    pub object: SchemaObject,
}

/// The declarations of `tree` that get a lens, in file order, at most
/// [`MAX_LENS_SITES`].
#[must_use]
pub fn lens_sites(tree: &DfTree) -> Vec<LensSite> {
    tree.directives()
        .iter()
        .filter(|directive| directive.verb == Verb::Add)
        .filter_map(|directive| {
            let first = named_places(tree, directive).into_iter().next()?;
            first.declares.then_some(LensSite {
                start: directive.span.start,
                name: first.span.start,
                object: first.object,
            })
        })
        .take(MAX_LENS_SITES)
        .collect()
}

/// What the gaps of a workspace pass say about a count of uses. A gap can touch
/// any table, so one of any kind makes a count of a table or a field a lower
/// bound; the index of a table is judged apart (`UsageIndex::index_choice`).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct GapSummary {
    /// The kinds of gap the pass has, each with the words that say what it can
    /// hide.
    kinds: Vec<(GapKind, &'static str)>,
    /// Files the pass could not analyse.
    unanalysed: usize,
}

impl GapSummary {
    /// The gaps of `index`. One walk over the gap rows of every file.
    #[must_use]
    pub fn of(index: &UsageIndex) -> GapSummary {
        let mut kinds: Vec<(GapKind, &'static str)> = Vec::new();
        for part in index.parts() {
            for row in &part.unknowns {
                if !kinds.iter().any(|(kind, _)| *kind == row.kind) {
                    kinds.push((row.kind, gap_kind_words(row.kind)));
                }
            }
        }
        kinds.sort_by_key(|(kind, _)| *kind);
        GapSummary {
            kinds,
            unanalysed: index.unanalysed_count(),
        }
    }

    /// What the code of the pass can hide from a count of the uses of a table
    /// or a field: one text for each kind of gap. Empty for a pass with none.
    #[must_use]
    pub fn code_reasons(&self) -> Vec<String> {
        self.kinds
            .iter()
            .map(|(_, words)| (*words).to_string())
            .collect()
    }

    /// What the pass cannot see and that a rename of a table or a field must
    /// not pass: every kind of gap but a dynamic query and a field named at run
    /// time, which a rename lists and leaves, and the files that the pass could
    /// not analyse. Each gap has the files that hold it, in the order of the
    /// pass.
    #[must_use]
    pub fn refusing(index: &UsageIndex) -> Vec<RefusingGap> {
        let mut out: Vec<RefusingGap> = Vec::new();
        for part in index.parts() {
            let Some(root) = part.root() else { continue };
            for row in &part.unknowns {
                if matches!(row.kind, GapKind::Dynamic | GapKind::DynamicField) {
                    continue;
                }
                let words = gap_kind_words(row.kind);
                let at = out.iter().position(|gap| gap.words == words);
                let at = at.unwrap_or_else(|| {
                    out.push(RefusingGap {
                        kind: Some(row.kind),
                        words,
                        files: Vec::new(),
                    });
                    out.len() - 1
                });
                let gap = &mut out[at];
                if gap.files.last().is_none_or(|last| last != root) {
                    gap.files.push(root.to_path_buf());
                }
            }
        }
        out.sort_by_key(|gap| gap.kind);
        if index.unanalysed_count() > 0 {
            out.push(RefusingGap {
                kind: None,
                words: "a file of the pass could not be analysed",
                files: index.unanalysed_files().map(Path::to_path_buf).collect(),
            });
        }
        out
    }

    /// Why a count of the uses of a table or a field can be short, the first
    /// reason first: [`code_reasons`](Self::code_reasons), then the files that
    /// the pass could not analyse. Empty for a pass with no gap.
    #[must_use]
    pub fn reasons(&self) -> Vec<String> {
        let mut out = self.code_reasons();
        if self.unanalysed > 0 {
            out.push(format!(
                "{} file(s) of the pass could not be analysed",
                self.unanalysed
            ));
        }
        out
    }
}

/// A gap that makes a rename refuse, with the files that hold it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RefusingGap {
    kind: Option<GapKind>,
    /// What the gap can hide.
    pub words: &'static str,
    /// The root file of each unit that has it, each once in a row.
    pub files: Vec<std::path::PathBuf>,
}

fn gap_kind_words(kind: GapKind) -> &'static str {
    match kind {
        GapKind::Dynamic => "a dynamic query or buffer can name any table",
        GapKind::DynamicField => "a field is named at run time",
        GapKind::SkippedStatement => "a statement the parser skipped can name a table",
        GapKind::UnexpandedInclude => "an include did not expand",
        GapKind::RecoveredParse => "the parse recovered from an error",
        GapKind::TooComplex => "a file is past the analysis limit",
        GapKind::UnknownTable => "a name the analysis could not place can be a table",
        GapKind::AmbiguousTable => "a name that two databases hold can be either table",
        GapKind::Unplaced => "a search comes from text no file writes",
        GapKind::UnplacedName => "a name comes from text no file writes",
        GapKind::Truncated => "a file has more uses than the index keeps",
    }
}

/// The most places a lens carries for its click.
pub const MAX_LENS_PLACES: usize = 1_000;

/// What the last workspace pass says of one object, for its lens.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ObjectUse {
    pub kind: ObjectUseKind,
    /// A table: the units that use it. A field: the places that name it, as
    /// find references lists them (a statement that covers it as part of a
    /// record, `BUFFER-COPY` or `EXPORT`, is none). An index: the searches that
    /// chose it.
    pub count: u32,
    /// A table or a field: the units that write it. An index: none.
    pub writers: u32,
    /// Why `count` can be short. Empty when the pass shows no way for a use to
    /// be missing.
    pub incomplete: Vec<String>,
    /// The places the click shows, at most [`MAX_LENS_PLACES`]: the names of a
    /// field, the statements of a table, the searches of an index.
    pub places: Vec<PlaceUsage>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ObjectUseKind {
    Table,
    Field,
    Index,
    /// A sequence: the places of its references search.
    Sequence,
}

/// What the pass `index`, made under `schema`, says of `object`. `None` for a
/// sequence, and for a name the schema of the pass does not have. `gaps` is
/// [`GapSummary::of`] of `index`, which the caller keeps for the pass.
#[must_use]
pub fn object_use(
    index: &UsageIndex,
    schema: &Schema,
    gaps: &GapSummary,
    object: &SchemaObject,
) -> Option<ObjectUse> {
    let id = object_table(schema, object.table()?)?;
    let def = schema.get_by_id(id)?;
    match object {
        SchemaObject::Table { .. } => table_use(index, schema, id, gaps),
        SchemaObject::Field { field, .. } => {
            let found = def.field(field)?;
            let position = def.fields.iter().position(|f| std::ptr::eq(f, found))?;
            field_use(index, schema, (id, position), gaps)
        }
        SchemaObject::Index { index: name, .. } => index_use(
            index,
            schema,
            id,
            &def.get_index(&fold_atom(name))?.display_name,
        ),
        SchemaObject::Sequence { .. } => None,
    }
}

/// The name of each sequence of `schema` as a [`SchemaObject`] holds it for a
/// search: `db.name` with two or more databases.
#[must_use]
pub fn sequence_names(schema: &Schema) -> Vec<String> {
    (0..)
        .zip(schema.sequences())
        .map(|(at, _)| {
            schema
                .qualified_sequence_name(SequenceId::new(at))
                .to_string()
        })
        .collect()
}

/// What the references search of a sequence found, for its lens. The usage
/// index has no rows for a sequence, so its count is the places of the search
/// and not a lookup: `places` are those of the references answer, and
/// `incomplete` its gaps.
#[must_use]
pub fn sequence_use(places: Vec<PlaceUsage>, incomplete: Vec<String>) -> ObjectUse {
    ObjectUse {
        kind: ObjectUseKind::Sequence,
        count: u32::try_from(places.len()).unwrap_or(u32::MAX),
        writers: 0,
        incomplete,
        places: places.into_iter().take(MAX_LENS_PLACES).collect(),
    }
}

/// The units that use a table, and the statements of the first of them.
fn table_use(
    index: &UsageIndex,
    schema: &Schema,
    id: oxabl_schema::TableId,
    gaps: &GapSummary,
) -> Option<ObjectUse> {
    let window = Window {
        offset: 0,
        limit: MAX_LENS_PLACES,
    };
    let usage = index.table_usage(schema, id, window)?;
    let places = usage
        .units
        .rows
        .iter()
        .flat_map(|unit| unit.effects.iter().map(|effect| effect.place.clone()))
        .take(MAX_LENS_PLACES)
        .collect();
    Some(ObjectUse {
        kind: ObjectUseKind::Table,
        count: u32::try_from(usage.units.total).unwrap_or(u32::MAX),
        writers: index.table_counts(id).write,
        incomplete: gaps.reasons(),
        places,
    })
}

/// The places that name a field, which find references gives, and the units
/// that write it. A statement that covers the field as part of a record
/// (`BUFFER-COPY`, `EXPORT`) names no field, so it is no place of the lens: the
/// count and the click are what find references lists.
fn field_use(
    index: &UsageIndex,
    schema: &Schema,
    (id, position): (oxabl_schema::TableId, usize),
    gaps: &GapSummary,
) -> Option<ObjectUse> {
    let mut window = Window {
        offset: 0,
        limit: MAX_LENS_PLACES,
    };
    let mut usage = index.field_usage(schema, (id, position), window)?;
    let records = usage.rows.total - usage.named;
    let listed = usage
        .rows
        .rows
        .iter()
        .filter(|row| !row.whole_record)
        .count();
    if listed < usage.named.min(MAX_LENS_PLACES) {
        // Statements of records took room in the window.
        window.limit = MAX_LENS_PLACES + records;
        usage = index.field_usage(schema, (id, position), window)?;
    }
    Some(ObjectUse {
        kind: ObjectUseKind::Field,
        count: u32::try_from(usage.named).unwrap_or(u32::MAX),
        writers: index.field_counts(id, position).write,
        incomplete: gaps.reasons(),
        places: usage
            .rows
            .rows
            .into_iter()
            .filter(|row| !row.whole_record)
            .map(|row| row.place)
            .take(MAX_LENS_PLACES)
            .collect(),
    })
}

/// The searches that chose an index, and what can hide more of them.
fn index_use(
    index: &UsageIndex,
    schema: &Schema,
    id: oxabl_schema::TableId,
    name: &str,
) -> Option<ObjectUse> {
    let choice = index.index_choice(schema, id, name)?;
    let places = index
        .index_usage(schema, id)
        .map(|usage| {
            usage
                .searches
                .into_iter()
                .filter(|search| {
                    let chosen = search.access.index.as_deref();
                    chosen.is_some_and(|chosen| chosen.eq_ignore_ascii_case(name))
                })
                .map(|search| search.place)
                .take(MAX_LENS_PLACES)
                .collect()
        })
        .unwrap_or_default();
    let incomplete = if choice.undecided {
        vec![
            "a search whose index oxabl cannot name, or code it cannot analyse, can have chosen it"
                .to_string(),
        ]
    } else {
        Vec::new()
    };
    Some(ObjectUse {
        kind: ObjectUseKind::Index,
        count: choice.searches,
        writers: 0,
        incomplete,
        places,
    })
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
