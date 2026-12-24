//! Temp-tables and datasets, with what `LIKE` takes from its source. A source
//! is a declaration before it in the same scope, or a table of the schema.
//! What is not found so is reported, not guessed.

use std::borrow::Cow;
use std::cell::OnceCell;

use oxabl_ast::{
    BufferTarget, DataRelation, DatasetDef, Span, Statement, StatementKind, TempTableDef,
    TempTableField, TypeSource, XmlSerializeOptions,
};
use oxabl_lexer::{Kind, Token};
use oxabl_schema::{EffectiveIndex, EffectiveTable, Schema, SchemaType, Table, fold_atom};
use rustc_hash::FxHashMap;

use crate::comment::pick;
use crate::declaration::{Tree, extent_of_size};
use crate::model::{
    Dataset, Extent, Field, Index, IndexField, Member, ParameterForm, ParentIdRelation, Reason,
    Relation, RelationField, Serialization, TempTable, TypeRef,
};

/// A table that a later `LIKE` can name.
#[derive(Clone)]
struct Source {
    name: String,
    fields: Vec<Field>,
    /// The place in `fields` of each, by name in lower case, made when a
    /// `LIKE` first asks for one field.
    by_name: OnceCell<FxHashMap<String, usize>>,
    indexes: Vec<EffectiveIndex>,
    /// Nothing of it is missing.
    whole: bool,
}

impl Source {
    /// The first field with the name `written`, in any case.
    fn field(&self, written: &str) -> Option<&Field> {
        let by_name = self.by_name.get_or_init(|| {
            let mut places = FxHashMap::default();
            for (at, field) in self.fields.iter().enumerate() {
                crate::step();
                places.entry(field.name.to_ascii_lowercase()).or_insert(at);
            }
            places
        });
        let at = by_name.get(&written.to_ascii_lowercase())?;
        Some(&self.fields[*at])
    }
}

/// What the declarations of one class or of one main block have declared so
/// far.
pub(crate) struct Scope<'a> {
    pub tree: Tree<'a>,
    schema: &'a Schema,
    /// The class takes members from a parent, which the file does not show.
    inherits: bool,
    /// Temp-tables, by name in lower case.
    tables: FxHashMap<String, Source>,
    /// The table of each buffer, both in lower case.
    buffers: FxHashMap<String, String>,
    /// The type and extent of each variable, by name in lower case.
    variables: FxHashMap<String, Field>,
}

impl<'a> Scope<'a> {
    pub fn new(tree: Tree<'a>, schema: &'a Schema, inherits: bool) -> Self {
        Scope {
            tree,
            schema,
            inherits,
            tables: FxHashMap::default(),
            buffers: FxHashMap::default(),
            variables: FxHashMap::default(),
        }
    }

    /// Take in the declaration `stmt`. `member` is its item, which gets what a
    /// temp-table or a dataset holds.
    pub fn declare(&mut self, stmt: &Statement, member: Option<&mut Member>) {
        match &stmt.kind {
            StatementKind::VariableDeclaration {
                name,
                type_source,
                extent,
                ..
            } => {
                let extent = self.tree.extent_word(stmt.span, *extent);
                self.variable(self.tree.name(*name), type_source, extent);
            }
            StatementKind::DefineBuffer { name, target, .. } => {
                let (BufferTarget::Table(table) | BufferTarget::TempTable(table)) = target;
                self.buffer(&self.tree.name(*name), &self.tree.name(*table));
            }
            StatementKind::DefineTempTable(def) => {
                let (table, mut reasons) = self.temp_table(stmt.span, def);
                if self.lost_like(stmt.span) {
                    reasons.push(Reason::UnreadClause);
                }
                if let Some(member) = member {
                    add_reasons(member, &reasons);
                    let source = self.tables.get_mut(&member.name.to_ascii_lowercase());
                    if let Some(source) = source {
                        source.whole = member.complete;
                    }
                    member.table = Some(Box::new(table));
                }
            }
            StatementKind::DefineDataset(def) => {
                if let Some(member) = member {
                    add_reasons(member, &self.unread(stmt.span));
                    member.dataset = Some(Box::new(self.dataset(def)));
                }
            }
            _ => self.parameter(stmt),
        }
    }

    fn variable(&mut self, name: String, type_source: &TypeSource, extent: Option<Extent>) {
        let field = match type_source {
            TypeSource::Explicit(data_type) => self.tree.data_type(data_type).map(|ty| Field {
                ty: Some(ty),
                ..Field::default()
            }),
            TypeSource::Like { source } => self.field_like(&self.tree.name(*source)),
        };
        let key = name.to_ascii_lowercase();
        match field {
            Some(mut field) => {
                field.extent = extent.or(field.extent);
                self.variables.insert(key, field);
            }
            None => {
                self.variables.remove(&key);
            }
        }
    }

    fn buffer(&mut self, name: &str, table: &str) {
        self.buffers
            .insert(name.to_ascii_lowercase(), table.to_ascii_lowercase());
    }

    /// A `DEFINE PARAMETER` declares a variable or a buffer too.
    fn parameter(&mut self, stmt: &Statement) {
        let Some(parameter) = self.tree.parameter(stmt) else {
            return;
        };
        if let Some(table) = &parameter.buffer_for {
            self.buffer(&parameter.name, table);
        } else if parameter.form == ParameterForm::Value {
            let field = Field {
                ty: parameter.ty,
                extent: parameter.extent,
                ..Field::default()
            };
            self.variables
                .insert(parameter.name.to_ascii_lowercase(), field);
        }
    }

    /// The table that `written` names: a temp-table, a buffer or a table of
    /// the schema, in that order.
    fn source(&self, written: &str) -> Option<Cow<'_, Source>> {
        match self.temp_source(written) {
            Some(table) => Some(Cow::Borrowed(table)),
            None => self
                .schema_table(self.target(written))
                .map(|table| Cow::Owned(schema_source(table))),
        }
    }

    /// The temp-table that `written` names, itself or as a buffer of it.
    fn temp_source(&self, written: &str) -> Option<&Source> {
        let folded = written.to_ascii_lowercase();
        let table = self.tables.get(&folded);
        table.or_else(|| self.tables.get(self.buffers.get(&folded)?))
    }

    /// The table that the buffer `written` is for, else `written`.
    fn target<'s>(&'s self, written: &'s str) -> &'s str {
        let target = self.buffers.get(&written.to_ascii_lowercase());
        target.map_or(written, String::as_str)
    }

    /// The table `written`, `t` or `db.t`, of the schema.
    fn schema_table(&self, written: &str) -> Option<&'a Table> {
        let (database, bare) = match written.rsplit_once('.') {
            Some((database, bare)) => (Some(database), bare),
            None => (None, written),
        };
        // With two or more databases only an exact name that one of them has
        // is certain.
        if self.schema.is_multi() {
            let database = match database {
                Some(name) => Some(self.schema.database_named(&fold_atom(name))?),
                None => None,
            };
            let named = self.schema.tables_named(&fold_atom(bare)).iter();
            let mut found =
                named.filter(|id| database.is_none_or(|d| self.schema.database_of(**id) == d));
            let (first, None) = (found.next()?, found.next()) else {
                return None;
            };
            return self.schema.get_by_id(*first);
        }
        let id = self
            .schema
            .resolve_table_with_metaschema(&fold_atom(bare))?;
        let table = self.schema.get_by_id(id)?;
        // A parent may hide an abbreviation behind a temp-table of that name.
        if self.inherits && !table.display_name.eq_ignore_ascii_case(bare) {
            return None;
        }
        Some(table)
    }

    /// The field that `LIKE written` copies: `table.field`, or a variable.
    fn field_like(&self, written: &str) -> Option<Field> {
        let Some((table, field)) = written.rsplit_once('.') else {
            return self.variables.get(&written.to_ascii_lowercase()).cloned();
        };
        if let Some(source) = self.temp_source(table) {
            return source.field(field).cloned();
        }
        let table = self.schema_table(self.target(table))?;
        let named = table
            .fields
            .iter()
            .inspect(|_| crate::step())
            .find(|f| f.display_name.eq_ignore_ascii_case(field));
        named.map(schema_field)
    }

    /// The table of `def`, and why its `LIKE` clauses do not give all of it.
    fn temp_table(&mut self, span: Span, def: &TempTableDef) -> (TempTable, Vec<Reason>) {
        let name = self.tree.name(def.name);
        let like = def.like_table.map(|t| self.tree.name(t));
        let source = like.as_deref().and_then(|like| self.source(like));
        let mut unresolved = like.is_some() && source.as_ref().is_none_or(|s| !s.whole);
        let from = source.as_ref().map(|s| s.name.clone());
        let mut fields: Vec<Field> = source.as_ref().map_or_else(Vec::new, |s| s.fields.clone());
        for field in &mut fields {
            field.from.clone_from(&from);
        }
        for (at, field) in def.fields.iter().enumerate() {
            let built = self.field(field, clause_end(def, at, span));
            unresolved |= built.ty.is_none() && built.like.is_some();
            fields.push(built);
        }
        let unknown = like.is_some() && source.is_none();
        let indexes = self.indexes(def, source.as_deref(), unknown);
        let table = TempTable {
            like,
            serialization: def.xml_options.as_deref().map(|o| self.serialization(o)),
            fields,
            indexes: indexes.iter().map(|(i, from)| index(i, from)).collect(),
        };
        let key = name.to_ascii_lowercase();
        let source = Source {
            name,
            by_name: OnceCell::new(),
            fields: table.fields.clone(),
            indexes: indexes.into_iter().map(|(i, _)| i).collect(),
            // `declare` sets this from the member, which has every reason.
            whole: false,
        };
        self.tables.insert(key, source);
        let reasons = if unresolved {
            vec![Reason::UnresolvedLike]
        } else {
            Vec::new()
        };
        (table, reasons)
    }

    /// The indexes of `def`, each with the source that it comes from. With an
    /// `unknown` source, only those that `def` declares, as written.
    fn indexes(
        &self,
        def: &TempTableDef,
        source: Option<&Source>,
        unknown: bool,
    ) -> Vec<(EffectiveIndex, Option<String>)> {
        let names = &self.tree.pools.names;
        if unknown {
            let own = def.indexes.iter();
            return own
                .map(|i| (EffectiveIndex::from_temp_table(i, names), None))
                .collect();
        }
        let from = source.as_ref().map(|s| s.name.clone());
        let inherited = source.map(|s| EffectiveTable {
            fields: Vec::new(),
            indexes: s.indexes.clone(),
        });
        let effective =
            EffectiveTable::declare(inherited, &def.use_indexes, [], &def.indexes, names);
        let own_from = effective.indexes.len().saturating_sub(def.indexes.len());
        effective
            .indexes
            .into_iter()
            .enumerate()
            .map(|(at, index)| (index, from.clone().filter(|_| at < own_from)))
            .collect()
    }

    /// One `FIELD` clause, which ends before `end`. Its options are read from
    /// the tokens: the tree stops at the first one that the parser does not
    /// know, `SERIALIZE-NAME` among them.
    fn field(&self, field: &TempTableField, end: u32) -> Field {
        let (mut out, like) = match &field.type_source {
            TypeSource::Explicit(data_type) => {
                let out = Field {
                    ty: self.tree.data_type(data_type),
                    ..Field::default()
                };
                (out, None)
            }
            TypeSource::Like { source } => {
                let like = self.tree.name(*source);
                (self.field_like(&like).unwrap_or_default(), Some(like))
            }
        };
        let name = field.name.span;
        let at = if self.tree.view.is_built_from_reference(name) {
            field.span.start
        } else {
            name.start
        };
        out.name = self.tree.name(field.name);
        out.like = like;
        out.from = None;
        out.place = Some(self.tree.view.place(at));
        let comments = self.tree.comments();
        let own = pick(comments.leading(field.span.start), comments.trailing(name));
        // A field with no comment keeps that of its `LIKE` source.
        out.doc = own.map(Box::new).or(out.doc);
        let options = Span {
            start: name.end,
            end: end.max(name.end),
        };
        let words: Vec<&Token> = self.tree.view.tokens_in(options).collect();
        field_options(&self.tree.view.text, &words, &mut out);
        out
    }

    fn serialization(&self, options: &XmlSerializeOptions) -> Serialization {
        let name = |id: Option<oxabl_ast::Identifier>| id.map(|id| self.tree.name(id));
        Serialization {
            namespace_uri: name(options.namespace_uri),
            namespace_prefix: name(options.namespace_prefix),
            xml_node_name: name(options.xml_node_name),
            xml_node_type: name(options.xml_node_type),
            serialize_name: name(options.serialize_name),
            serialize_hidden: options.serialize_hidden,
        }
    }

    /// The parts of the statement at `span` that the parser dropped.
    fn dropped(&self, span: Span) -> impl Iterator<Item = Span> {
        // The ranges are sorted and apart.
        let dropped = &self.tree.view.program.dropped_ranges;
        let from = dropped.partition_point(|d| d.end <= span.start);
        dropped[from..]
            .iter()
            .copied()
            .inspect(|_| crate::step())
            .take_while(move |d| d.start < span.end)
    }

    fn unread(&self, span: Span) -> Vec<Reason> {
        let dropped = self.dropped(span).next();
        dropped.map(|_| Reason::UnreadClause).into_iter().collect()
    }

    /// Whether the parser dropped a `LIKE` of the temp-table at `span`: the
    /// table then has none of what its source gives.
    fn lost_like(&self, span: Span) -> bool {
        let like = |t: &Token| matches!(t.kind, Kind::Like | Kind::LikeSequential);
        self.dropped(span)
            .any(|d| self.tree.view.tokens_in(d).any(like))
    }

    fn dataset(&self, def: &DatasetDef) -> Dataset {
        let name = |id: oxabl_ast::Identifier| self.tree.name(id);
        Dataset {
            is_serializable: def.serializable,
            is_non_serializable: def.non_serializable,
            reference_only: def.reference_only,
            serialization: def.xml_options.as_deref().map(|o| self.serialization(o)),
            buffers: def.buffers.iter().map(|b| name(*b)).collect(),
            relations: def
                .data_relations
                .iter()
                .map(|r| self.relation(r))
                .collect(),
            parent_id_relations: def
                .parent_id_relations
                .iter()
                .map(|r| ParentIdRelation {
                    name: r.name.map(name),
                    parent: name(r.parent_buffer),
                    child: name(r.child_buffer),
                    id_field: name(r.id_field),
                    fields_before: r.parent_fields_before.iter().map(|f| name(*f)).collect(),
                    fields_after: r.parent_fields_after.iter().map(|f| name(*f)).collect(),
                })
                .collect(),
        }
    }

    fn relation(&self, relation: &DataRelation) -> Relation {
        let name = |id: oxabl_ast::Identifier| self.tree.name(id);
        Relation {
            name: relation.name.map(name),
            parent: name(relation.parent_buffer),
            child: name(relation.child_buffer),
            fields: relation
                .relation_fields
                .iter()
                .map(|(parent, child)| RelationField {
                    parent: name(*parent),
                    child: name(*child),
                })
                .collect(),
            nested: relation.nested,
            foreign_key_hidden: relation.foreign_key_hidden,
            reposition: relation.reposition,
            recursive: relation.recursive,
            not_active: relation.not_active,
        }
    }
}

fn add_reasons(member: &mut Member, reasons: &[Reason]) {
    member.incomplete.extend_from_slice(reasons);
    member.incomplete.sort_unstable();
    member.incomplete.dedup();
    member.complete = member.incomplete.is_empty();
}

/// Where the clause of the field at `at` ends: at the next field or the next
/// index, else at the end of the statement.
fn clause_end(def: &TempTableDef, at: usize, statement: Span) -> u32 {
    let start = def.fields[at].span.start;
    let next_field = def.fields.get(at + 1).map(|f| f.span.start);
    let indexes = def.indexes.iter().map(|i| i.name.span.start);
    indexes
        .chain(next_field)
        .filter(|next| *next > start)
        .min()
        .unwrap_or(statement.end)
}

/// The options of a field, in `words`, which follow its name in `text`.
fn field_options(text: &str, words: &[&Token], field: &mut Field) {
    let string = |at: usize| {
        let word = words.get(at).filter(|t| t.kind == Kind::StringLiteral)?;
        Some(unquote(word.slice(text)))
    };
    for (i, word) in words.iter().enumerate() {
        let next = i + 1;
        match word.kind {
            Kind::Format | Kind::Form => field.format = string(next).or(field.format.take()),
            Kind::Label => field.label = string(next).or(field.label.take()),
            Kind::SerializeName => field.serialize_name = string(next),
            Kind::SerializeHidden => field.serialize_hidden = true,
            Kind::XmlNodeType => field.xml_node_type = string(next),
            Kind::XmlNodeName => field.xml_node_name = string(next),
            Kind::Initial => field.initial = initial(text, &words[next..]),
            Kind::Extent => {
                let size = words.get(next).and_then(|t| t.slice(text).parse().ok());
                if let Some(size) = size {
                    field.extent = extent_of_size(size);
                }
            }
            _ => {}
        }
    }
}

/// The value or the `[...]` list of values of `INITIAL` at the start of
/// `words`.
fn initial(text: &str, words: &[&Token]) -> Vec<String> {
    let value = |words: &[&Token]| -> Option<String> {
        let (first, last) = (words.first()?, words.last()?);
        let written = &text[first.start as usize..last.end as usize];
        Some(if words.len() == 1 {
            unquote(written)
        } else {
            written.to_string()
        })
    };
    if words.first().is_none_or(|t| t.kind != Kind::LeftBracket) {
        return value(&words[..value_length(words)]).into_iter().collect();
    }
    let mut values = Vec::new();
    let mut rest = &words[1..];
    loop {
        let length = value_length(rest);
        values.extend(value(&rest[..length]));
        rest = &rest[length..];
        match rest.first() {
            Some(t) if t.kind == Kind::Comma => rest = &rest[1..],
            _ => return values,
        }
    }
}

/// How many of `words` the value at their start has: a sign, one word, and the
/// parentheses of a call.
fn value_length(words: &[&Token]) -> usize {
    let signed = words
        .first()
        .is_some_and(|t| matches!(t.kind, Kind::Minus | Kind::Plus));
    let mut length = if signed { 2 } else { 1 };
    if words.get(length).is_some_and(|t| t.kind == Kind::LeftParen) {
        let mut depth = 0u32;
        while let Some(word) = words.get(length) {
            length += 1;
            match word.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth = depth.saturating_sub(1),
                _ => {}
            }
            if depth == 0 {
                break;
            }
        }
    }
    length.min(words.len())
}

/// The text of a string literal, without its quotes and attributes. Other
/// text comes back as it is.
fn unquote(written: &str) -> String {
    let Some(quote) = written.chars().next().filter(|c| matches!(c, '"' | '\'')) else {
        return written.to_string();
    };
    let inner = &written[1..];
    inner
        .rfind(quote)
        .map_or(inner, |end| &inner[..end])
        .to_string()
}

fn index(index: &EffectiveIndex, from: &Option<String>) -> Index {
    Index {
        name: index.name.clone(),
        primary: index.primary,
        unique: index.unique,
        word: index.word,
        inactive: index.inactive,
        fields: index
            .fields
            .iter()
            .zip(&index.descending)
            .map(|(name, descending)| IndexField {
                name: name.clone(),
                descending: *descending,
            })
            .collect(),
        from: from.clone(),
    }
}

/// A table of the schema as the source of a `LIKE`, its fields in the order
/// of their `ORDER`.
fn schema_source(table: &Table) -> Source {
    let mut ordered: Vec<_> = table.fields.iter().collect();
    ordered.sort_by_key(|f| f.order.unwrap_or(u32::MAX));
    let fields: Vec<Field> = ordered.into_iter().map(schema_field).collect();
    Source {
        name: table.display_name.clone(),
        by_name: OnceCell::new(),
        fields,
        indexes: EffectiveTable::from_schema(table).indexes,
        whole: true,
    }
}

fn schema_field(field: &oxabl_schema::Field) -> Field {
    let extra = |wanted: &str| {
        let named = |name: &str| name.eq_ignore_ascii_case(wanted);
        let found = field.extras.iter().find(|(name, _)| named(name.as_ref()));
        found.map(|(_, value)| unquote(value))
    };
    Field {
        name: field.display_name.clone(),
        ty: schema_type(&field.data_type),
        extent: field.extent.and_then(extent_of_size),
        format: field.format.clone(),
        label: field.label.clone(),
        initial: field.initial.clone().into_iter().collect(),
        serialize_name: extra("SERIALIZE-NAME"),
        xml_node_type: extra("XML-NODE-TYPE"),
        xml_node_name: extra("XML-NODE-NAME"),
        ..Field::default()
    }
}

fn schema_type(data_type: &SchemaType) -> Option<TypeRef> {
    let name = match data_type {
        SchemaType::Integer => "INTEGER",
        SchemaType::Int64 => "INT64",
        SchemaType::Decimal => "DECIMAL",
        SchemaType::Character => "CHARACTER",
        SchemaType::Longchar => "LONGCHAR",
        SchemaType::Logical => "LOGICAL",
        SchemaType::Date => "DATE",
        SchemaType::Datetime => "DATETIME",
        SchemaType::DatetimeTz => "DATETIME-TZ",
        SchemaType::Handle => "HANDLE",
        SchemaType::Raw => "RAW",
        SchemaType::Recid => "RECID",
        SchemaType::Rowid => "ROWID",
        SchemaType::Blob => "BLOB",
        SchemaType::Clob => "CLOB",
        SchemaType::Unknown(_) | SchemaType::Error => return None,
    };
    Some(TypeRef {
        data_type: Some(name.to_string()),
        ..TypeRef::default()
    })
}
