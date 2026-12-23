//! Which values of a file are classified fields, for the `security` rules that
//! read `[workspace.schema.classes]`.

use std::borrow::Cow;
use std::collections::BTreeMap;

use oxabl_ast::{
    AstPools, ExprId, ExpressionKind, Span, Statement, StatementKind, StmtList, TypeSource,
};
use oxabl_common::{ClassSet, FieldClasses};
use oxabl_effects::{FieldAccess, FieldList, FileEffects};
use oxabl_schema::{DatabaseScope, Lookup, Schema, TableId, fold_atom};
use oxabl_scope::{FileScopes, Table};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashMap;

use super::local_values::{NOTHING, SourceId};
use super::syntactic::{Visitor, walk_block};

/// The temp-tables that a temp-table may be `LIKE`, one after the other.
pub(super) const LIKE_CHAIN_MAX: u32 = 8;

/// One classified field.
pub(super) struct Field {
    /// `Table.Field`, as the file's table and the schema spell it.
    pub name: String,
    pub classes: ClassSet,
}

/// Keep the definition of a name, or `None` once two definitions of it differ.
pub(super) fn define_once<T: PartialEq>(
    definitions: &mut FxHashMap<String, Option<T>>,
    name: String,
    definition: T,
) {
    definitions
        .entry(name)
        .and_modify(|held| {
            if held.as_ref() != Some(&definition) {
                *held = None;
            }
        })
        .or_insert(Some(definition));
}

/// What a temp-table takes from the schema.
#[derive(Default, PartialEq)]
struct TempTable {
    /// `LIKE t`, folded: a temp-table, or the key of a table in the classes.
    like: Option<String>,
    /// `FIELD f LIKE t.g`: the field, then the key of `t` and `g`, folded.
    fields: Vec<(String, String, String)>,
}

#[derive(Default)]
struct TempTables(FxHashMap<String, Option<TempTable>>);

struct Declarations<'a> {
    pools: &'a AstPools,
    schema: &'a Schema,
    scopes: &'a FileScopes,
    tables: TempTables,
}

impl Declarations<'_> {
    /// The key of the table that `written` names: its bare name with one
    /// database. With two or more a temp-table keeps its name, and a name of
    /// no one table stays as written, which is the key of no table.
    fn key_of(&self, written: String) -> String {
        if !self.schema.is_multi() {
            return bare(&written).to_string();
        }
        if self.tables.0.contains_key(&written) {
            return written;
        }
        written_table(self.schema, &written).map_or(written, |id| {
            self.schema.qualified_name(id).to_ascii_lowercase()
        })
    }
}

impl Visitor for Declarations<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        if let StatementKind::DefineTempTable(def) = &stmt.kind {
            let name = |id| self.pools.name(id).to_ascii_lowercase();
            let like = def.like_table.as_ref().map(|t| {
                // The scopes know the table that a bound default buffer gives.
                match self.scopes.like_table(t.span.start) {
                    Some(id) => self.schema.qualified_name(id).to_ascii_lowercase(),
                    None => self.key_of(name(t.name)),
                }
            });
            let fields = def
                .fields
                .iter()
                .filter_map(|field| {
                    let TypeSource::Like { source } = &field.type_source else {
                        return None;
                    };
                    let source = name(source.name);
                    // `db.table.field` or `table.field`.
                    let (table, of) = source.rsplit_once('.')?;
                    let table = self.key_of(table.to_string());
                    Some((name(field.name.name), table, of.to_string()))
                })
                .collect();
            let table = TempTable { like, fields };
            define_once(&mut self.tables.0, name(def.name.name), table);
        }
        true
    }
}

/// The classified fields that one file reads.
pub(super) struct Classified<'a> {
    schema: &'a Schema,
    classes: &'a FieldClasses,
    temp_tables: TempTables,
    /// Each field once; a [`SourceId`] is its place here, from 1.
    fields: Vec<Field>,
    ids: FxHashMap<String, SourceId>,
    /// Each read of a classified field, by the end of its name: where the
    /// name starts, and the statement.
    reads: BTreeMap<u32, (u32, Span, SourceId)>,
}

impl<'a> Classified<'a> {
    /// What the schema and the file's temp-tables say, with no reads.
    pub(super) fn declared(
        program: StmtList,
        ctx: &'a AnalysisContext,
        scopes: &'a FileScopes,
    ) -> Self {
        let mut declarations = Declarations {
            pools: ctx.pools,
            schema: ctx.schema,
            scopes,
            tables: TempTables::default(),
        };
        walk_block(&mut declarations, ctx.pools, program);
        Classified {
            schema: ctx.schema,
            classes: ctx.lint_severities.field_classes(),
            temp_tables: declarations.tables,
            fields: Vec::new(),
            ids: FxHashMap::default(),
            reads: BTreeMap::new(),
        }
    }

    pub(super) fn new(
        program: StmtList,
        ctx: &'a AnalysisContext,
        scopes: &'a FileScopes,
        effects: &FileEffects,
    ) -> Self {
        let mut out = Self::declared(program, ctx, scopes);
        for used in effects.field_uses() {
            if used.access != FieldAccess::Read {
                continue;
            }
            let classes = out.of(&used.table, &used.field);
            if !classes.is_empty() {
                let label = out.label(&used.table);
                let id = out.intern(&label, &used.field, classes);
                out.reads
                    .insert(used.at.end, (used.at.start, used.statement, id));
            }
        }
        out
    }

    /// The name of `table` in the classes and in a finding: `database.table`
    /// for a table of a schema of two or more databases.
    pub(super) fn label<'t>(&self, table: &'t Table) -> Cow<'t, str>
    where
        'a: 't,
    {
        label_of(self.schema, table)
    }

    /// The classes of a field of `table`.
    pub(super) fn of(&self, table: &Table, field: &str) -> ClassSet {
        match table {
            Table::Database { .. } => self.classes.of(&self.label(table), field),
            Table::TempTable { name, .. } => self.of_temp_table(name, field),
            Table::Ambiguous { .. } | Table::NotKnown { .. } | Table::Unknown(_) => {
                ClassSet::default()
            }
        }
    }

    fn of_temp_table(&self, name: &str, field: &str) -> ClassSet {
        let mut name = name.to_ascii_lowercase();
        let field = field.to_ascii_lowercase();
        for _ in 0..LIKE_CHAIN_MAX {
            let Some(table) = self.temp_tables.0.get(&name).and_then(Option::as_ref) else {
                break;
            };
            if let Some((_, source, of)) = table.fields.iter().find(|(f, ..)| *f == field) {
                return self.classes.of(source, of);
            }
            let Some(like) = &table.like else {
                break;
            };
            if !self.temp_tables.0.contains_key(like) {
                return self.classes.of(like, &field);
            }
            name.clone_from(like);
        }
        ClassSet::default()
    }

    /// The classified fields that a record of `table` holds, among `list`.
    pub(super) fn of_record(&mut self, table: &Table, list: &FieldList) -> Vec<SourceId> {
        let found = self.classified_of(table, list);
        let label = self.label(table);
        found
            .into_iter()
            .map(|(field, classes)| self.intern(&label, &field, classes))
            .collect()
    }

    /// The classified fields of the database table that `written` names.
    pub(super) fn of_named_record(&mut self, written: &str) -> Vec<SourceId> {
        if !self.schema.is_multi() {
            return self.of_labelled_record(bare(written));
        }
        written_table(self.schema, written).map_or_else(Vec::new, |id| self.of_table_record(id))
    }

    /// The classified fields of the table `id`.
    pub(super) fn of_table_record(&mut self, id: TableId) -> Vec<SourceId> {
        self.of_labelled_record(self.schema.qualified_name(id))
    }

    fn of_labelled_record(&mut self, label: &str) -> Vec<SourceId> {
        let mut found = BTreeMap::new();
        self.add_table(label, &mut found);
        found
            .into_iter()
            .map(|(field, classes)| self.intern(label, &field, classes))
            .collect()
    }

    /// The names of those fields, folded.
    pub(super) fn fields_of(&self, table: &Table, list: &FieldList) -> Vec<String> {
        let found = self.classified_of(table, list);
        found.into_iter().map(|(field, _)| field).collect()
    }

    fn classified_of(&self, table: &Table, list: &FieldList) -> Vec<(String, ClassSet)> {
        let mut found: BTreeMap<String, ClassSet> = BTreeMap::new();
        match table {
            Table::Database { .. } => self.add_table(&self.label(table), &mut found),
            Table::TempTable { name, .. } => {
                let mut name = name.to_ascii_lowercase();
                for _ in 0..LIKE_CHAIN_MAX {
                    let Some(temp) = self.temp_tables.0.get(&name).and_then(Option::as_ref) else {
                        break;
                    };
                    for (field, source, of) in &temp.fields {
                        let classes = self.classes.of(source, of);
                        if !classes.is_empty() {
                            found.insert(field.clone(), classes);
                        }
                    }
                    let Some(like) = &temp.like else {
                        break;
                    };
                    if !self.temp_tables.0.contains_key(like) {
                        self.add_table(like, &mut found);
                        break;
                    }
                    name.clone_from(like);
                }
            }
            Table::Ambiguous { .. } | Table::NotKnown { .. } | Table::Unknown(_) => {}
        }
        let named =
            |names: &[String], field: &str| names.iter().any(|n| n.eq_ignore_ascii_case(field));
        found
            .into_iter()
            .filter(|(field, _)| match list {
                FieldList::All => true,
                FieldList::Except(names) => !named(names, field),
                FieldList::Only(names) => named(names, field),
            })
            .collect()
    }

    fn add_table(&self, table: &str, found: &mut BTreeMap<String, ClassSet>) {
        for (field, classes) in self.classes.of_table(table) {
            found.insert(field.to_string(), classes);
        }
    }

    fn intern(&mut self, table: &str, field: &str, classes: ClassSet) -> SourceId {
        let name = format!("{table}.{field}");
        let next = SourceId::try_from(self.fields.len()).map_or(NOTHING, |n| n + 1);
        let id = *self.ids.entry(name.to_ascii_lowercase()).or_insert(next);
        if id == next {
            self.fields.push(Field { name, classes });
        }
        id
    }

    /// The field of a source that this file gave.
    pub(super) fn field(&self, id: SourceId) -> &Field {
        &self.fields[id as usize - 1]
    }

    /// Whether the file reads no classified field.
    pub(super) fn reads_nothing(&self) -> bool {
        self.reads.is_empty()
    }

    /// The source that the field name in `expr` reads.
    fn read_at(&self, expr: Span) -> Option<SourceId> {
        let (start, _, id) = self.reads.get(&expr.end)?;
        (*start >= expr.start).then_some(*id)
    }

    /// The reads of the statement at `statement` whose name starts at `from`
    /// or later.
    pub(super) fn reads_after(&self, statement: Span, from: u32) -> impl Iterator<Item = SourceId> {
        self.reads
            .range(from..=statement.end)
            .filter(move |(_, (start, of, _))| *start >= from && of.start == statement.start)
            .map(|(_, (.., id))| *id)
    }

    /// The sources whose value `expr` gives on, each with the variable that
    /// brought it. A comparison, a length or a call of another routine gives
    /// none: what they return is not the value.
    pub(super) fn carried(
        &self,
        pools: &AstPools,
        expr: ExprId,
        held: &dyn Fn(&str) -> SourceId,
        out: &mut BTreeMap<SourceId, Option<String>>,
    ) {
        let node = pools.expr(expr);
        let span = node.span;
        match &node.kind {
            ExpressionKind::Identifier(identifier) => {
                if let Some(id) = self.read_at(span) {
                    out.entry(id).or_insert(None);
                    return;
                }
                let name = pools.name(identifier.name);
                let id = held(name);
                if id != NOTHING {
                    out.entry(id).or_insert_with(|| Some(name.to_string()));
                }
            }
            ExpressionKind::FieldAccess { .. } => {
                if let Some(id) = self.read_at(span) {
                    out.entry(id).or_insert(None);
                }
            }
            ExpressionKind::ArrayAccess { array, .. } => self.carried(pools, *array, held, out),
            ExpressionKind::Add(a, b)
            | ExpressionKind::Minus(a, b)
            | ExpressionKind::Multiply(a, b)
            | ExpressionKind::Divide(a, b)
            | ExpressionKind::Modulo(a, b)
            | ExpressionKind::IfThenElse(_, a, b) => {
                self.carried(pools, *a, held, out);
                self.carried(pools, *b, held, out);
            }
            ExpressionKind::Negate(a) => self.carried(pools, *a, held, out),
            ExpressionKind::FunctionCall { name, arguments } => {
                let arguments = pools.exprs(*arguments);
                for (at, &argument) in arguments.iter().enumerate() {
                    if gives_on(pools.name(name.name), at) {
                        self.carried(pools, argument, held, out);
                    }
                }
            }
            _ => {}
        }
    }
}

/// Whether a built-in function returns the value of its argument `at`, or a
/// part or another form of it.
pub(super) fn gives_on(function: &str, at: usize) -> bool {
    const FIRST: &[&str] = &[
        "absolute",
        "add-interval",
        "base64-encode",
        "caps",
        "codepage-convert",
        "fill",
        "get-string",
        "hex-encode",
        "lc",
        "left-trim",
        "quoter",
        "right-trim",
        "round",
        "string",
        "substr",
        "substring",
        "trim",
        "truncate",
    ];
    const ALL: &[&str] = &[
        "date",
        "datetime",
        "datetime-tz",
        "dec",
        "decimal",
        "int",
        "int64",
        "integer",
        "iso-date",
        "maximum",
        "minimum",
        "substitute",
    ];
    let is = |names: &[&str]| names.iter().any(|n| n.eq_ignore_ascii_case(function));
    match at {
        0 => is(FIRST) || is(ALL) || function.eq_ignore_ascii_case("replace"),
        // `ENTRY(n, list)` and `REPLACE(source, from, to)`.
        1 => is(ALL) || function.eq_ignore_ascii_case("entry"),
        2 => is(ALL) || function.eq_ignore_ascii_case("replace"),
        _ => is(ALL),
    }
}

/// The name of `table` in the classes and in a finding: `database.table` for a
/// table of a schema of two or more databases.
pub(super) fn label_of<'t>(schema: &'t Schema, table: &'t Table) -> Cow<'t, str> {
    match table {
        Table::Database { id, .. } if schema.is_multi() => {
            Cow::Borrowed(schema.qualified_name(*id))
        }
        _ => Cow::Borrowed(bare(table.name())),
    }
}

/// A written table name without its database.
pub(super) fn bare(written: &str) -> &str {
    written.rsplit_once('.').map_or(written, |(_, t)| t)
}

/// The one table of a schema of two or more databases that `written`,
/// `[database.]table`, names. An ambiguous or not known name gives none.
pub(super) fn written_table(schema: &Schema, written: &str) -> Option<TableId> {
    let (scope, table) = match written.rsplit_once('.') {
        Some((database, table)) => {
            let database = schema.database_named(&fold_atom(database))?;
            (DatabaseScope::In(database), table)
        }
        None => (DatabaseScope::Any, written),
    };
    match schema.lookup_table(&fold_atom(table), scope).lookup {
        Lookup::One(id) => Some(id),
        Lookup::None | Lookup::Ambiguous { .. } | Lookup::NotKnown { .. } => None,
    }
}
