//! Name resolution: which buffer each collected reference names.
//!
//! A name in a buffer position (`FIND b`, `FOR EACH b`) is looked up as a
//! buffer of the unit, then of its enclosing units, then as a temp-table, then
//! as a table of the schema. Such a name always gives a buffer: one the file
//! does not know is a default buffer of an unknown table. A name in an
//! expression gives a buffer only when one is known by then. A bare word is a
//! variable first, then a buffer, then a field (section 7.2, S11).
//!
//! In a schema of two or more databases, [`bind`] first walks the statements
//! in source order and gives the table of each record name.

mod bind;

pub(crate) use bind::{Event, Log};

use oxabl_ast::{NodeId, Span};
use oxabl_flow::{BlockId, FileFlow, UnitId};
use oxabl_schema::{DatabaseScope, FieldResolution, Lookup, Schema, Spelling, TableId};
use std::cell::RefCell;

use rustc_hash::{FxHashMap, FxHashSet};
use smallvec::SmallVec;

use crate::collect::{
    Collected, DefBuffer, Folded, Form, Phrase, RawRef, ReadTarget, Role, What, fold, last_segment,
};
use crate::model::{
    Buffer, BufferId, BufferKind, Inherited, InheritedKind, InheritedRecord, InheritedTable, Lock,
    LockMode, ReadKind, RecordRead, Table, Unknown, UnknownReason, Update, UpdateKind, Written,
};

/// A resolved reference.
#[derive(Debug, Clone)]
pub(crate) struct Ref {
    pub buffer: BufferId,
    pub unit: UnitId,
    pub block: BlockId,
    pub role: Role,
    pub at: Span,
    pub write: Option<UpdateKind>,
    /// Passed to a call as `BUFFER b`.
    pub passed: bool,
    /// In a statement of a form the model does not know, which may change
    /// the record, of a database buffer: the block's transaction is Unknown.
    pub opaque: bool,
    /// In a statement of a form the model does not know, of any buffer.
    pub skipped: bool,
    /// A field of the buffer, not the buffer itself.
    pub field: bool,
    pub stmt: Option<NodeId>,
}

// The resolver keeps one for each use of a record.
const _: () = assert!(std::mem::size_of::<Ref>() <= 36);

#[derive(Debug, Default)]
pub(crate) struct Resolved {
    pub buffers: Vec<Buffer>,
    pub refs: Vec<Ref>,
    pub reads: Vec<RecordRead>,
    /// Database updates with the block whose statement holds them.
    pub updates: Vec<(UnitId, BlockId, Update)>,
    /// Things that may make a block a transaction block.
    pub tx_unknowns: Vec<(UnitId, BlockId, Unknown)>,
    /// Things that make the scopes of one buffer Unknown.
    pub buffer_unknowns: Vec<(BufferId, Unknown)>,
    /// Every `RUN`: its unit, its block and where it starts.
    pub runs: Vec<(UnitId, BlockId, u32)>,
    /// Things that make the scopes of every buffer visible in a unit Unknown,
    /// with the tables that may be affected: all (`None`), or database ones.
    pub unit_unknowns: Vec<(UnitId, Unknown)>,
    /// Things that make the scopes of every buffer of the file Unknown.
    pub file_unknowns: Vec<Unknown>,
    /// By the offset of an abbreviated table name.
    pub spellings: FxHashMap<u32, Spelling>,
    pub likes: FxHashMap<u32, TableId>,
    #[cfg(feature = "test-names")]
    pub names: Vec<(u32, Table)>,
}

/// What a lookup of a field in one buffer's table gives.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Has {
    Exact,
    Prefix,
    /// The table is not known: it may have the field.
    Maybe,
    No,
}

/// The answer for a bare field at one level of the search.
enum Level {
    Hit(BufferId),
    Private,
    Ambiguous(SmallVec<[BufferId; 2]>),
    Maybe(SmallVec<[BufferId; 2]>),
    Miss,
}

/// Whether `table` has the field `word`.
fn field_of(table: Option<&oxabl_schema::Table>, word: &str) -> Has {
    let Some(table) = table else {
        return Has::Maybe;
    };
    match table.resolve_field_by_name(word) {
        FieldResolution::Unique(f) if f.name.as_str() == word => Has::Exact,
        FieldResolution::Unique(_) => Has::Prefix,
        FieldResolution::Ambiguous | FieldResolution::NotFound => Has::No,
    }
}

/// Values by folded name, each for the unit that defines it.
struct ByName<T>(FxHashMap<String, SmallVec<[(UnitId, T); 1]>>);

impl<T> Default for ByName<T> {
    fn default() -> Self {
        ByName(FxHashMap::default())
    }
}

impl<T: Copy> ByName<T> {
    /// Add `value` for `name` in `unit`, unless the unit has one already.
    fn insert_first(&mut self, name: &str, unit: UnitId, value: T) {
        match self.0.get_mut(name) {
            Some(entries) => {
                if !entries.iter().any(|(u, _)| *u == unit) {
                    entries.push((unit, value));
                }
            }
            None => {
                self.0
                    .insert(name.to_string(), smallvec::smallvec![(unit, value)]);
            }
        }
    }

    /// The value for `name` in exactly `unit`.
    fn get(&self, name: &str, unit: UnitId) -> Option<T> {
        self.0
            .get(name)?
            .iter()
            .find(|(u, _)| *u == unit)
            .map(|(_, v)| *v)
    }
}

/// The table of a buffer, for a search that takes exact field names only.
#[derive(Debug, Clone, Copy)]
enum TableSlot {
    /// A schema table, by its dense id in [`ExactFields`].
    Schema(u32),
    /// A temp-table definition (index into `Collected::temp_tables`).
    Temp(u32),
    /// A table the file and the schema do not show: it may have any field.
    Unknown,
}

/// The tables of buffers, and for each field name the schema tables and the
/// temp-tables that have it, made as the tables are met.
#[derive(Default)]
struct ExactFields<'a> {
    of_buffer: Vec<Option<TableSlot>>,
    ids: FxHashMap<*const oxabl_schema::Table, u32>,
    fields: FxHashMap<&'a str, SmallVec<[u32; 2]>>,
    /// Built on first use, from every temp-table of the file.
    temp_fields: Option<FxHashMap<&'a str, SmallVec<[u32; 2]>>>,
}

impl<'a> ExactFields<'a> {
    /// The id of `table`, indexing its fields when it is new.
    fn table_id(&mut self, table: &'a oxabl_schema::Table) -> u32 {
        let next = self.ids.len() as u32;
        let id = *self.ids.entry(table as *const _).or_insert(next);
        if id == next {
            for f in &table.fields {
                let ids = self.fields.entry(f.name.as_str()).or_default();
                if !ids.contains(&id) {
                    ids.push(id);
                }
            }
        }
        id
    }
}

pub(crate) fn resolve(
    log: Option<&Log<'_>>,
    c: &Collected,
    flow: &FileFlow,
    schema: Option<&Schema>,
    inherited: &Inherited,
) -> Resolved {
    let mut r = Resolver::new(c, flow, schema, inherited);
    if let (Some(schema), Some(log)) = (schema, log) {
        r.answers = bind::bind(&r, schema, log, flow);
    }
    r.run();
    r.out
}

struct Resolver<'a> {
    c: &'a Collected,
    schema: Option<&'a Schema>,
    parent: Vec<Option<UnitId>>,
    defined: ByName<usize>,
    temp_tables: ByName<usize>,
    variables: ByName<()>,
    /// The records the class inherits, by folded name.
    inherited: FxHashMap<&'a str, &'a InheritedRecord>,
    /// A superclass that was not read may define any other name.
    opaque: bool,
    /// Buffers of an inherited temp-table: its fields are not the fields of a
    /// temp-table of the file that has the same name.
    inherited_tt: FxHashSet<BufferId>,
    /// Buffers of a schema table in a class with a superclass that was not
    /// read: that class may define a temp-table or buffer of the name instead,
    /// so the table is the likely one and not a certain one.
    unread_base: FxHashSet<BufferId>,
    /// Schema tables by folded name, and their fields by folded word.
    tables: RefCell<FxHashMap<String, Option<&'a oxabl_schema::Table>>>,
    /// The one schema table that a folded name abbreviates, by folded name.
    abbreviations: RefCell<FxHashMap<String, Option<&'a oxabl_schema::Table>>>,
    fields: RefCell<FxHashMap<String, FxHashMap<String, Has>>>,
    /// The same by table id, in a schema of two or more databases.
    fields_by_id: RefCell<FxHashMap<TableId, FxHashMap<String, Has>>>,
    /// The exact field names of the schema tables of buffers.
    exact: RefCell<ExactFields<'a>>,
    /// The buffer made for each `DefBuffer`.
    of_def: Vec<Option<BufferId>>,
    /// Default buffers by folded table name and owner.
    defaults: ByName<BufferId>,
    /// The table of each record name in a schema of two or more databases.
    answers: bind::Answers,
    /// The default buffers of those names, one for each table, and the first
    /// one of each written name.
    by_table: FxHashMap<Table, BufferId>,
    by_written: FxHashMap<String, BufferId>,
    /// The temp-table of each temp-table buffer (index into `c.temp_tables`).
    temp_table_of: FxHashMap<BufferId, usize>,
    /// The resolved buffer of each raw reference (`None`: not a buffer).
    raw: Vec<Option<BufferId>>,
    /// Whether each raw reference names a field of its buffer.
    field: Vec<bool>,
    /// The buffer a bare field falls back to, per word and unit.
    memo: ByName<Option<BufferId>>,
    named: Vec<BufferId>,
    /// The buffers of `named` that each unit can see.
    named_in: Vec<Option<Vec<BufferId>>>,
    out: Resolved,
}

impl<'a> Resolver<'a> {
    fn new(
        c: &'a Collected,
        flow: &'a FileFlow,
        schema: Option<&'a Schema>,
        inherited: &'a Inherited,
    ) -> Self {
        let parent = flow.units().iter().map(|u| u.unit().parent).collect();
        let mut defined = ByName::default();
        for (i, d) in c.buffers.iter().enumerate() {
            defined.insert_first(&fold(&d.name), d.unit, i);
        }
        let mut temp_tables = ByName::default();
        for (i, t) in c.temp_tables.iter().enumerate() {
            temp_tables.insert_first(&fold(&t.name), t.unit, i);
        }
        let mut variables = ByName::default();
        for (u, v) in &c.variables {
            variables.insert_first(v, *u, ());
        }
        Resolver {
            c,
            schema,
            parent,
            defined,
            temp_tables,
            variables,
            inherited: inherited
                .records
                .iter()
                .map(|r| (r.name.as_str(), r))
                .collect(),
            opaque: inherited.opaque,
            inherited_tt: FxHashSet::default(),
            unread_base: FxHashSet::default(),
            tables: RefCell::default(),
            abbreviations: RefCell::default(),
            fields: RefCell::default(),
            fields_by_id: RefCell::default(),
            exact: RefCell::default(),
            of_def: vec![None; c.buffers.len()],
            defaults: ByName::default(),
            answers: bind::Answers::default(),
            by_table: FxHashMap::default(),
            by_written: FxHashMap::default(),
            temp_table_of: FxHashMap::default(),
            raw: vec![None; c.refs.len()],
            field: vec![false; c.refs.len()],
            memo: ByName::default(),
            named: Vec::new(),
            named_in: Vec::new(),
            out: Resolved::default(),
        }
    }

    fn chain(&self, unit: UnitId) -> impl Iterator<Item = UnitId> + '_ {
        std::iter::successors(Some(unit), |u| self.parent[u.index()])
    }

    /// The entry of `map` for `name` in `unit` or the closest unit around it.
    fn find<T: Copy>(&self, map: &ByName<T>, name: &str, unit: UnitId) -> Option<T> {
        let entries = map.0.get(name)?;
        self.chain(unit)
            .find_map(|u| entries.iter().find(|(o, _)| *o == u).map(|(_, v)| *v))
    }

    /// Whether the schema has two or more databases.
    fn is_multi(&self) -> bool {
        self.schema.is_some_and(Schema::is_multi)
    }

    /// The table that the name alone gives. With two or more databases a name
    /// alone gives none: the bound names say which table it is.
    fn schema_table(&self, key: &str) -> Option<&'a oxabl_schema::Table> {
        let schema = self.schema.filter(|s| !s.is_multi())?;
        if let Some(t) = self.tables.borrow().get(key) {
            return *t;
        }
        let t = schema.table(key);
        self.tables.borrow_mut().insert(key.to_string(), t);
        t
    }

    /// The one table of the schema that `key` abbreviates, as the compiler
    /// reads a table name: only a schema table takes an abbreviation, and a
    /// name that matches two tables is none. `None` for an exact name too.
    fn abbreviated_table(&self, key: &str) -> Option<&'a oxabl_schema::Table> {
        let schema = self.schema.filter(|s| !s.is_multi())?;
        // A name that the includer, a superclass or an include that did not
        // arrive may define is not shown.
        if self.opaque || self.c.fragment || self.c.lost_include || self.schema_table(key).is_some()
        {
            return None;
        }
        if let Some(t) = self.abbreviations.borrow().get(key) {
            return *t;
        }
        let atom = oxabl_schema::fold_atom(key);
        let t = schema
            .resolve_table(&atom)
            .and_then(|id| schema.get_by_id(id));
        self.abbreviations.borrow_mut().insert(key.to_string(), t);
        t
    }

    /// Whether `owner` is `unit` or encloses it.
    fn visible(&self, owner: UnitId, unit: UnitId) -> bool {
        self.chain(unit).any(|u| u == owner)
    }

    /// Keep the binder's answer for each name, by the offset of the name.
    #[cfg(feature = "test-names")]
    fn record_names(&mut self) {
        let c = self.c;
        let answers = &self.answers;
        let refs = answers.refs.iter();
        let reads = answers.reads.iter();
        let likes = answers.likes.iter();
        let definitions = answers.definitions.iter();
        self.out.names = refs
            .map(|(&i, a)| (c.refs[i].at.start, a.table.clone()))
            .chain(reads.map(|(&i, t)| (c.reads[i].at.start, t.clone())))
            .chain(likes.map(|(&i, t)| (c.temp_tables[i].like_at, t.clone())))
            .chain(answers.bound.iter().cloned())
            .chain(definitions.map(|(&i, t)| (c.buffers[i].table_at.start, t.clone())))
            .collect();
        self.out.names.sort_by_key(|(at, _)| *at);
    }

    fn run(&mut self) {
        let c = self.c;
        #[cfg(feature = "test-names")]
        self.record_names();
        // Definitions make their buffers whether or not they are used, so a
        // buffer parameter or a shared buffer shows in the model.
        for i in 0..c.buffers.len() {
            self.def_buffer(i);
        }
        // Buffer positions first: they make the default buffers that the
        // expressions may then name.
        for (i, r) in c.refs.iter().enumerate() {
            if let What::Buffer(name) = &r.what {
                self.raw[i] = Some(match self.answers.refs.get(&i).cloned() {
                    Some(answer) => self.table_default(last_segment(name), answer.table),
                    None => self.buffer_named(name, r.unit, true),
                });
            }
        }
        for (i, r) in c.refs.iter().enumerate() {
            if let What::Dotted(words) = &r.what {
                let (b, field) = match self.answers.refs.get(&i).cloned() {
                    Some(answer) => {
                        let at = words.len() - 1 - usize::from(answer.field);
                        let b = self.table_default(&words[at], answer.table);
                        (Some(b), answer.field)
                    }
                    None => self.dotted(words, r),
                };
                self.raw[i] = b;
                self.field[i] = field;
            }
        }
        let mut named: Vec<BufferId> = self.raw.iter().flatten().copied().collect();
        named.sort_unstable();
        named.dedup();
        self.named = named;
        for (i, r) in c.refs.iter().enumerate() {
            if let What::Bare { word, keyword } = &r.what {
                let (b, field) = match self.answers.refs.get(&i).cloned() {
                    Some(answer) => self.bare_answer((word, *keyword), r, answer),
                    None => self.bare(word, *keyword, r),
                };
                self.raw[i] = b;
                self.field[i] = field;
            }
        }
        self.finish_refs();
        self.reads();
        self.out.spellings = std::mem::take(&mut self.answers.spellings);
        let likes = self.answers.likes.iter();
        self.out.likes = likes
            .filter_map(|(&t, table)| match table {
                Table::Database { id, .. } => Some((self.c.temp_tables[t].like_at, *id)),
                _ => None,
            })
            .collect();
        for at in std::mem::take(&mut self.answers.truncated) {
            self.out.file_unknowns.push(Unknown {
                reason: UnknownReason::UnplacedTable,
                at,
            });
        }
        self.out.runs = c.runs.clone();
        for u in &c.unknowns {
            let unknown = Unknown {
                reason: u.reason,
                at: u.at,
            };
            self.out.tx_unknowns.push((u.unit, u.block, unknown));
            if u.scopes {
                self.out.unit_unknowns.push((u.unit, unknown));
            }
        }
    }

    // ----- buffers -----

    fn new_buffer(
        &mut self,
        name: &str,
        kind: BufferKind,
        table: Table,
        owner: UnitId,
        defined: Option<Span>,
    ) -> BufferId {
        let id = BufferId(self.out.buffers.len() as u32);
        self.out.buffers.push(Buffer {
            id,
            name: name.to_string(),
            kind,
            table,
            owner,
            defined,
            seen: Vec::new(),
            unknown: Vec::new(),
            references: 0,
            unread: false,
        });
        id
    }

    fn def_buffer(&mut self, i: usize) -> BufferId {
        if let Some(id) = self.of_def[i] {
            return id;
        }
        let d: &DefBuffer = &self.c.buffers[i];
        let key = fold(last_segment(&d.table));
        // A database qualifier names a database table: no temp-table has one.
        let qualified = d.table.contains('.');
        let tt = self.temp_table_in(&key, d.unit).filter(|_| !qualified);
        let mut inherited_tt = false;
        let mut from_schema = false;
        let answer = self.answers.definitions.get(&i).cloned();
        let table = match (tt, answer) {
            (None, Some(answer)) => {
                from_schema = true;
                answer
            }
            (None, None) if qualified => self.db_table(&key, last_segment(&d.table)),
            (Some(t), _) => {
                let t = &self.c.temp_tables[t];
                Table::TempTable {
                    name: t.name.clone(),
                    no_undo: t.no_undo,
                }
            }
            (None, None) if d.temp_table => Table::TempTable {
                name: d.table.clone(),
                no_undo: false,
            },
            (None, None) => {
                let (table, inherited) = self.for_table(&key, last_segment(&d.table));
                inherited_tt = inherited;
                from_schema = true;
                table
            }
        };
        let id = self.new_buffer(&d.name, d.kind, table, d.unit, Some(d.at));
        if inherited_tt {
            self.inherited_tt.insert(id);
        }
        if let Some(t) = tt {
            self.temp_table_of.insert(id, t);
        }
        if from_schema {
            self.note_unread(&key, id);
        }
        self.of_def[i] = Some(id);
        id
    }

    fn temp_table_in(&self, key: &str, unit: UnitId) -> Option<usize> {
        self.find(&self.temp_tables, key, unit)
    }

    fn db_table(&self, key: &str, written: &str) -> Table {
        self.schema_table(key)
            .and_then(|t| self.database_table(t, key))
            .unwrap_or_else(|| Table::Unknown(written.to_string()))
    }

    /// The value of the schema table `t` that the folded name `key` gave.
    fn database_table(&self, t: &oxabl_schema::Table, key: &str) -> Option<Table> {
        let answer = self
            .schema?
            .lookup_table(&oxabl_schema::fold_atom(key), DatabaseScope::Any);
        let Lookup::One(id) = answer.lookup else {
            return None;
        };
        Some(Table::Database {
            name: t.display_name.clone(),
            database: None,
            id,
            key: answer.key,
            no_file: false,
        })
    }

    /// What an inherited record stands for, and whether it is a temp-table.
    fn bound(&self, record: &InheritedRecord) -> (Table, bool) {
        match &record.table {
            InheritedTable::TempTable(name) => (
                Table::TempTable {
                    name: name.clone(),
                    no_undo: false,
                },
                true,
            ),
            InheritedTable::Named(name) => {
                let written = last_segment(name);
                let table = match self.schema.filter(|s| s.is_multi()) {
                    Some(schema) => bind::schema_answer(schema, name)
                        .unwrap_or_else(|| Table::Unknown(written.to_string())),
                    None => self.db_table(&fold(written), written),
                };
                (table, false)
            }
            InheritedTable::Unknown(name) => (Table::Unknown(name.clone()), false),
        }
    }

    /// The table of a name that no definition of the file explains: a table of
    /// the schema, unless a superclass that was not read may define it.
    fn schema_or_unknown(&self, key: &str, written: &str) -> Table {
        if self.opaque {
            // The schema has the name: it is that table unless the unread
            // class defines a record of the name (see `unread_base`).
            self.db_table(key, written)
        } else if let Some(table) = self
            .abbreviated_table(key)
            .and_then(|t| self.database_table(t, key))
        {
            table
        } else {
            self.db_table(key, written)
        }
    }

    /// Whether `table`, taken for `key`, may be a record that an unread
    /// superclass defines instead: the class has one, and no record that the
    /// file inherits explains the name.
    fn may_be_unread(&self, key: &str, table: &Table) -> bool {
        self.opaque
            && table.is_database()
            && !self
                .inherited
                .get(key)
                .is_some_and(|r| matches!(r.table, InheritedTable::Named(_)))
    }

    /// Make the scopes of buffer `b` unknown when its table may be one that an
    /// unread superclass defines.
    fn note_unread(&mut self, key: &str, b: BufferId) {
        if self.may_be_unread(key, &self.out.buffers[b.index()].table) {
            self.unread_base.insert(b);
            self.out.buffers[b.index()].unread = true;
            self.out.buffer_unknowns.push((
                b,
                Unknown {
                    reason: UnknownReason::UnplacedTable,
                    at: Span::DUMMY,
                },
            ));
        }
    }

    /// Why a use of the unknown table `name` is not established: the schema
    /// may have a table it stands for (it is the name or the leading part of
    /// a table name), a definition that the file does not show may bind the
    /// name to one (an unread superclass, the includer of a fragment), or
    /// nothing can, as for a table of another database.
    fn unknown_table_reason(&self, name: &str) -> UnknownReason {
        let named = self.opaque
            || self.c.fragment
            || self
                .schema
                .is_some_and(|s| s.may_name_table(&oxabl_schema::fold_atom(name)));
        if named {
            UnknownReason::UnplacedTable
        } else {
            UnknownReason::UnknownTable
        }
    }

    /// The table a `FOR` names where the file defines no temp-table of it. Only
    /// a temp-table of a superclass can be the target: a buffer cannot.
    fn for_table(&self, key: &str, written: &str) -> (Table, bool) {
        match self.inherited.get(key) {
            Some(r) if r.kind == InheritedKind::TempTable => self.bound(r),
            _ => (self.schema_or_unknown(key, written), false),
        }
    }

    /// The buffer a name gives from `unit`. With `create`, a name the file
    /// does not know becomes the default buffer of an unknown table.
    fn lookup(&mut self, name: &str, unit: UnitId, create: bool) -> Option<BufferId> {
        let written = last_segment(name);
        let folded;
        let key = if written.bytes().any(|b| b.is_ascii_uppercase()) {
            folded = fold(written);
            folded.as_str()
        } else {
            written
        };
        // A database qualifier names a database table: no buffer, temp-table or
        // inherited record has one.
        let multi = self.schema.filter(|s| s.is_multi());
        if name.contains('.') {
            return match multi {
                Some(schema) => bind::schema_answer(schema, name)
                    .or_else(|| create.then(|| Table::Unknown(written.to_string())))
                    .map(|table| self.table_default(written, table)),
                None => self.qualified_default(key, written, create),
            };
        }
        if let Some(i) = self.find(&self.defined, key, unit) {
            return Some(self.def_buffer(i));
        }
        if let Some(t) = self.temp_table_in(key, unit) {
            let owner = self.c.temp_tables[t].unit;
            if let Some(id) = self.defaults.get(key, owner) {
                return Some(id);
            }
            let tt = &self.c.temp_tables[t];
            let table = Table::TempTable {
                name: tt.name.clone(),
                no_undo: tt.no_undo,
            };
            let id = self.new_buffer(&tt.name.clone(), BufferKind::Default, table, owner, None);
            self.temp_table_of.insert(id, t);
            self.defaults.insert_first(key, owner, id);
            return Some(id);
        }
        let main = UnitId::from_index(0);
        if let Some(id) = self.defaults.get(key, main) {
            return Some(id);
        }
        if let Some(record) = self.inherited.get(key) {
            let (table, temp_table) = self.bound(record);
            let id = self.new_buffer(written, BufferKind::Default, table, main, None);
            if temp_table {
                self.inherited_tt.insert(id);
            }
            self.defaults.insert_first(key, main, id);
            return Some(id);
        }
        if let Some(schema) = multi {
            return self.multi_default(schema, name, create);
        }
        let known = self.schema_table(key).is_some();
        if !known && !create {
            return None;
        }
        if !known && let Some(t) = self.abbreviated_table(key) {
            let (full, display) = (fold(&t.display_name), t.display_name.clone());
            return self.qualified_default(&full, &display, create);
        }
        let table = self.schema_or_unknown(key, written);
        let id = self.new_buffer(written, BufferKind::Default, table, main, None);
        self.note_unread(key, id);
        self.defaults.insert_first(key, main, id);
        Some(id)
    }

    /// The default buffer of the database table `db.written`.
    fn qualified_default(&mut self, key: &str, written: &str, create: bool) -> Option<BufferId> {
        let main = UnitId::from_index(0);
        // The table and a temp-table or inherited record of its name are two
        // buffers, and so they are when an unread class may define the name;
        // the others are one, as `db.t` and `t` are.
        let shadowed = self.opaque
            || self.temp_table_in(key, main).is_some()
            || self.inherited.contains_key(key);
        let slot = if shadowed {
            format!("db.{key}")
        } else {
            key.to_string()
        };
        if let Some(id) = self.defaults.get(&slot, main) {
            return Some(id);
        }
        if self.schema_table(key).is_none() && !create {
            return None;
        }
        let table = self.db_table(key, written);
        let id = self.new_buffer(written, BufferKind::Default, table, main, None);
        self.defaults.insert_first(&slot, main, id);
        Some(id)
    }

    /// The default buffer of a record name whose table is `table`.
    fn table_default(&mut self, written: &str, table: Table) -> BufferId {
        let key = fold(written);
        let id = match self.by_table.get(&table) {
            Some(&id) => id,
            None => {
                let main = UnitId::from_index(0);
                let id = self.new_buffer(written, BufferKind::Default, table.clone(), main, None);
                self.note_unread(&key, id);
                self.by_table.insert(table, id);
                id
            }
        };
        self.by_written.entry(key).or_insert(id);
        id
    }

    /// The default buffer of `name`, which no buffer or temp-table has, in a
    /// schema of two or more databases.
    fn multi_default(&mut self, schema: &Schema, name: &str, create: bool) -> Option<BufferId> {
        let written = last_segment(name);
        // A record position (`create`) takes no reserved word at all.
        if !create && bind::reserved_abbreviation(schema, written) {
            return None;
        }
        if let Some(&id) = self.by_written.get(&fold(written)) {
            return Some(id);
        }
        let table = bind::schema_answer(schema, name)
            .or_else(|| create.then(|| Table::Unknown(written.to_string())))?;
        Some(self.table_default(written, table))
    }

    fn buffer_named(&mut self, name: &str, unit: UnitId, create: bool) -> BufferId {
        self.lookup(name, unit, create)
            .expect("a buffer position always gives a buffer")
    }

    // ----- expressions -----

    fn is_variable(&self, word: &str, unit: UnitId) -> bool {
        self.find(&self.variables, word, unit).is_some()
    }

    /// Whether `name` is the buffer of a `CAN-FIND` of the file.
    fn privates_name(&self, name: &str) -> bool {
        self.c
            .privates
            .iter()
            .any(|(_, private)| private.eq_ignore_ascii_case(name))
    }

    /// The private `CAN-FIND` buffers of a reference's context.
    fn privates(&self, r: &RawRef) -> SmallVec<[&'a str; 1]> {
        self.c.contexts[r.context as usize]
            .phrase
            .iter()
            .filter_map(|p| match p {
                Phrase::Private(i) => Some(self.c.privates[*i as usize].1.as_str()),
                Phrase::Ref(_) => None,
            })
            .collect()
    }

    /// Whether `name`, after `database` when that is written, is the buffer of
    /// a `CAN-FIND` around `r`.
    fn private_shadows(
        &self,
        r: &RawRef,
        database: Option<&str>,
        name: &str,
        answers: &bind::Answers,
    ) -> bool {
        let schema = self.schema.filter(|s| s.is_multi());
        let context = &self.c.contexts[r.context as usize];
        context.phrase.iter().any(|p| {
            let Phrase::Private(i) = p else {
                return false;
            };
            let i = *i as usize;
            if self.c.privates[i].1 != name {
                return false;
            }
            match (schema, database, answers.privates.get(&i)) {
                (Some(schema), Some(written), Some(Table::Database { id, .. })) => {
                    let named = schema.database_named(&oxabl_schema::fold_atom(written));
                    named.is_none_or(|named| named == schema.database_of(*id))
                }
                _ => true,
            }
        })
    }

    /// The buffer of `b.f`, `db.t.f` or `db.t`, and whether a field of it is
    /// named.
    fn dotted(&mut self, words: &[Folded], r: &RawRef) -> (Option<BufferId>, bool) {
        let qualifier = match words.len() {
            2 => &words[0],
            3 => &words[1],
            _ => return (None, false),
        };
        let database = (words.len() == 3).then(|| &*words[0]);
        if self.private_shadows(r, database, qualifier, &self.answers) {
            return (None, false);
        }
        // `db.t.f` names the table `t` of the database, never a temp-table.
        let record = match words.len() {
            3 => format!("{}.{}", &*words[0], &*words[1]),
            _ => (**qualifier).to_string(),
        };
        if let Some(b) = self.lookup(&record, r.unit, false) {
            return (Some(b), true);
        }
        // In a schema of two or more databases the driver read `x.y` both ways.
        let multi = self.schema.is_some_and(Schema::is_multi);
        if words.len() == 2 && !multi {
            // `db.table` in an expression, unless it may be a field of a record
            // that the file does not show.
            if !r.record
                && self.may_hide_the_record(qualifier)
                && self.schema_table(&words[1]).is_some()
            {
                // A write of a record that is not known; a read changes nothing.
                if r.write.is_some() {
                    let unknown = Unknown {
                        reason: UnknownReason::UnplacedTable,
                        at: r.at,
                    };
                    self.out.tx_unknowns.push((r.unit, r.block, unknown));
                }
                return (None, false);
            }
            if let Some(b) = self.lookup(&format!("{}.{}", &*words[0], &*words[1]), r.unit, false) {
                return (Some(b), false);
            }
            if self.schema.is_none() {
                self.no_schema(r);
            }
            if let Some(b) = self.abbreviated_qualifier(qualifier, &words[1]) {
                return (Some(b), true);
            }
        }
        (None, false)
    }

    /// The default buffer of the table that `qualifier` abbreviates, when the
    /// table has the field `field`: `custo.CustName` is `customer.CustName`.
    /// A bare word never abbreviates a table: it may be a field.
    fn abbreviated_qualifier(&mut self, qualifier: &str, field: &str) -> Option<BufferId> {
        let table = self.abbreviated_table(qualifier)?;
        let (full, display) = (fold(&table.display_name), table.display_name.clone());
        if self.schema_has_field(&full, field) == Has::No {
            return None;
        }
        self.qualified_default(&full, &display, true)
    }

    /// Whether a definition that the file does not show may bind `qualifier`
    /// to a record. A logical database name is none.
    fn may_hide_the_record(&self, qualifier: &str) -> bool {
        (self.opaque || self.c.fragment || self.c.lost_include || self.c.recovered)
            && self.schema.is_some_and(|s| !s.names_database(qualifier))
    }

    fn no_schema(&mut self, r: &RawRef) {
        let unknown = Unknown {
            reason: UnknownReason::NoSchema,
            at: r.at,
        };
        self.out.unit_unknowns.push((r.unit, unknown));
        if r.write.is_some() {
            self.out.tx_unknowns.push((r.unit, r.block, unknown));
        }
    }

    /// [`Self::bare`] for a word that a table of the schema answered.
    fn bare_answer(
        &mut self,
        (word, keyword): (&str, bool),
        r: &RawRef,
        answer: bind::Answer,
    ) -> (Option<BufferId>, bool) {
        let field = answer.field_first;
        match field.then(|| self.bare_field(word, keyword, r)).flatten() {
            Some(b) => (Some(b), true),
            None => (Some(self.table_default(word, answer.table)), false),
        }
    }

    /// The buffer a bare word names, and whether it is a field of it.
    fn bare(&mut self, word: &str, keyword: bool, r: &RawRef) -> (Option<BufferId>, bool) {
        if self.is_variable(word, r.unit) {
            return (None, false);
        }
        if self.privates(r).contains(&word) {
            return (None, false);
        }
        if let Some(b) = self.lookup(word, r.unit, false) {
            return (Some(b), false);
        }
        (self.bare_field(word, keyword, r), true)
    }

    /// The buffer of a bare word that names no buffer: a field.
    fn bare_field(&mut self, word: &str, keyword: bool, r: &RawRef) -> Option<BufferId> {
        // The statement's own record phrases, then the enclosing record
        // blocks, innermost first.
        let context = &self.c.contexts[r.context as usize];
        let mut levels: SmallVec<[SmallVec<[Option<BufferId>; 2]>; 4]> = SmallVec::new();
        levels.push(
            context
                .phrase
                .iter()
                .map(|p| match p {
                    Phrase::Ref(i) => self.raw[*i as usize],
                    Phrase::Private(_) => None,
                })
                .collect(),
        );
        for b in &context.enclosing {
            let phrase = self
                .c
                .block_phrases
                .get(&(r.unit, *b))
                .map(|refs| refs.iter().map(|&i| self.raw[i as usize]).collect())
                .unwrap_or_default();
            levels.push(phrase);
        }
        for (depth, level) in levels.iter().enumerate() {
            let privates: SmallVec<[usize; 1]> = if depth == 0 {
                context
                    .phrase
                    .iter()
                    .filter_map(|p| match p {
                        Phrase::Private(i) => Some(*i as usize),
                        Phrase::Ref(_) => None,
                    })
                    .collect()
            } else {
                SmallVec::new()
            };
            let candidates: SmallVec<[BufferId; 4]> = level.iter().flatten().copied().collect();
            match self.level(word, keyword, &candidates, &privates, r.unit) {
                Level::Hit(b) => return Some(b),
                Level::Private => return None,
                Level::Ambiguous(bs) => return self.ambiguous(&bs, r),
                Level::Maybe(bs) => return self.maybe(&bs, r),
                Level::Miss => {}
            }
        }
        if let Some(hit) = self.memo.get(word, r.unit) {
            return hit;
        }
        let (hit, keep) = match self.named_level(word, r.unit) {
            Level::Hit(b) => (Some(b), true),
            Level::Ambiguous(bs) => (self.ambiguous(&bs, r), false),
            Level::Maybe(bs) => (self.maybe(&bs, r), false),
            Level::Private | Level::Miss => {
                if self.schema.is_none() {
                    self.no_schema(r);
                    (None, false)
                } else {
                    (None, true)
                }
            }
        };
        if keep {
            self.memo.insert_first(word, r.unit, hit);
        }
        hit
    }

    /// The search of every buffer the file names that `unit` can see, for a
    /// bare field.
    fn named_level(&mut self, word: &str, unit: UnitId) -> Level {
        if self.named_in.len() <= unit.index() {
            self.named_in.resize(unit.index() + 1, None);
        }
        let named = match self.named_in[unit.index()].take() {
            Some(named) => named,
            None => self
                .named
                .iter()
                .copied()
                .filter(|&b| self.visible(self.out.buffers[b.index()].owner, unit))
                .collect(),
        };
        // The exact name of a field wins over every abbreviation. OpenEdge
        // takes a unique abbreviation of the field of a buffer the file names
        // too, with no record phrase or block around it (AB03).
        let mut level = self.level(word, true, &named, &[], unit);
        if matches!(level, Level::Miss) {
            level = self.level(word, false, &named, &[], unit);
        }
        self.named_in[unit.index()] = Some(named);
        level
    }

    fn ambiguous(&mut self, bs: &[BufferId], r: &RawRef) -> Option<BufferId> {
        for &b in bs {
            self.out.buffer_unknowns.push((
                b,
                Unknown {
                    reason: UnknownReason::AmbiguousField,
                    at: r.at,
                },
            ));
        }
        None
    }

    /// Whether the table of buffer `b` may be a table of the schema that the
    /// file cannot place.
    fn may_be_placed(&self, b: BufferId) -> bool {
        match &self.out.buffers[b.index()].table {
            Table::Unknown(name) => self.unknown_table_reason(name) == UnknownReason::UnplacedTable,
            _ => self.unread_base.contains(&b),
        }
    }

    fn maybe(&mut self, bs: &[BufferId], r: &RawRef) -> Option<BufferId> {
        let reason = if self.schema.is_none() {
            UnknownReason::NoSchema
        } else if bs.iter().any(|&b| self.may_be_placed(b)) {
            UnknownReason::UnplacedTable
        } else {
            UnknownReason::UnknownTable
        };
        let unknown = Unknown { reason, at: r.at };
        for &b in bs {
            self.out.buffer_unknowns.push((b, unknown));
        }
        if r.write.is_some() {
            self.out.tx_unknowns.push((r.unit, r.block, unknown));
        }
        None
    }

    /// Search one level of candidates for a field.
    fn level(
        &self,
        word: &str,
        exact_only: bool,
        candidates: &[BufferId],
        privates: &[usize],
        unit: UnitId,
    ) -> Level {
        let mut exact: SmallVec<[BufferId; 2]> = SmallVec::new();
        let mut prefix: SmallVec<[BufferId; 2]> = SmallVec::new();
        let mut maybe: SmallVec<[BufferId; 2]> = SmallVec::new();
        // Exact names only: each table's answer comes from the indexes of
        // field names, read once for the word. A folded word has no
        // uppercase letter; another one takes the general search.
        let indexed = exact_only && !word.bytes().any(|c| c.is_ascii_uppercase());
        let temp_with = if indexed {
            for &b in candidates {
                self.slot(b);
            }
            let index = self.exact.borrow();
            let temp = candidates
                .iter()
                .any(|b| matches!(index.of_buffer[b.index()], Some(TableSlot::Temp(_))));
            drop(index);
            if temp {
                self.temp_tables_with(word)
            } else {
                SmallVec::new()
            }
        } else {
            SmallVec::new()
        };
        let index = self.exact.borrow();
        let schema_with = match index.fields.get(word) {
            Some(ids) if indexed => ids.as_slice(),
            _ => &[],
        };
        for &b in candidates {
            let has = if indexed {
                match index.of_buffer[b.index()].expect("every candidate has a slot") {
                    TableSlot::Schema(id) if schema_with.contains(&id) => Has::Exact,
                    TableSlot::Schema(_) => Has::No,
                    TableSlot::Temp(t) => {
                        self.temp_table_has_exact(t as usize, word, &temp_with, 0)
                    }
                    TableSlot::Unknown => Has::Maybe,
                }
            } else {
                self.has_field(b, word)
            };
            let list = match has {
                Has::Exact => &mut exact,
                Has::Prefix if exact_only => continue,
                Has::Prefix => &mut prefix,
                Has::Maybe => &mut maybe,
                Has::No => continue,
            };
            if !list.contains(&b) {
                list.push(b);
            }
        }
        // A CAN-FIND's own table, read by name.
        let private_hit = privates.iter().any(|&p| {
            let (table, inherited_tt) = match self.answers.privates.get(&p) {
                Some(table) => (table.clone(), false),
                None => self.private_table(&self.c.privates[p].1, unit),
            };
            if inherited_tt {
                return true;
            }
            match self.table_has_field(&table, None, word) {
                Has::Exact | Has::Maybe => true,
                Has::Prefix => !exact_only,
                Has::No => false,
            }
        });
        if private_hit {
            return Level::Private;
        }
        match exact.len() {
            1 => return Level::Hit(exact[0]),
            0 => {}
            _ => return Level::Ambiguous(exact),
        }
        if !maybe.is_empty() {
            return Level::Maybe(maybe);
        }
        match prefix.len() {
            0 => Level::Miss,
            1 => Level::Hit(prefix[0]),
            _ => Level::Ambiguous(prefix),
        }
    }

    /// The table of a `CAN-FIND` buffer, and whether it is an inherited
    /// temp-table.
    fn private_table(&self, name: &str, unit: UnitId) -> (Table, bool) {
        if let Some(t) = self.temp_table_in(name, unit) {
            return (
                Table::TempTable {
                    name: self.c.temp_tables[t].name.clone(),
                    no_undo: true,
                },
                false,
            );
        }
        let def = self.find(&self.defined, name, unit);
        if self.is_multi()
            && let Some(b) = def.and_then(|i| self.of_def[i])
        {
            return match &self.out.buffers[b.index()].table {
                Table::TempTable { name, .. } => {
                    let table = Table::TempTable {
                        name: name.clone(),
                        no_undo: true,
                    };
                    (table, false)
                }
                table => (table.clone(), self.inherited_tt.contains(&b)),
            };
        }
        let key = match def {
            Some(i) => fold(last_segment(&self.c.buffers[i].table)),
            None => name.to_string(),
        };
        if let Some(t) = self.temp_table_in(&key, unit) {
            return (
                Table::TempTable {
                    name: self.c.temp_tables[t].name.clone(),
                    no_undo: true,
                },
                false,
            );
        }
        match (def, self.inherited.get(key.as_str())) {
            (None, Some(record)) => self.bound(record),
            _ => self.for_table(&key, &key),
        }
    }

    fn has_field(&self, b: BufferId, word: &str) -> Has {
        if self.inherited_tt.contains(&b) {
            return Has::Maybe;
        }
        let buffer = &self.out.buffers[b.index()];
        self.table_has_field(&buffer.table, self.temp_table_of.get(&b).copied(), word)
    }

    fn table_has_field(&self, table: &Table, tt: Option<usize>, word: &str) -> Has {
        match table {
            Table::Database {
                name,
                database: None,
                ..
            } => self.schema_has_field(name, word),
            Table::Database { id, .. } => self.id_has_field(*id, word),
            Table::Unknown(_) | Table::Ambiguous { .. } | Table::NotKnown { .. } => Has::Maybe,
            Table::TempTable { name, .. } => {
                let tt = tt.or_else(|| {
                    self.c
                        .temp_tables
                        .iter()
                        .position(|t| t.name.eq_ignore_ascii_case(name))
                });
                match tt {
                    Some(t) => self.temp_table_has_field(t, word, 0),
                    None => Has::Maybe,
                }
            }
        }
    }

    fn schema_has_field(&self, table: &str, word: &str) -> Has {
        if let Some(h) = self.fields.borrow().get(table).and_then(|m| m.get(word)) {
            return *h;
        }
        let has = field_of(self.schema_table(&fold(table)), word);
        self.fields
            .borrow_mut()
            .entry(table.to_string())
            .or_default()
            .insert(word.to_string(), has);
        has
    }

    fn id_has_field(&self, table: TableId, word: &str) -> Has {
        if let Some(h) = self
            .fields_by_id
            .borrow()
            .get(&table)
            .and_then(|m| m.get(word))
        {
            return *h;
        }
        let has = field_of(self.schema.and_then(|s| s.get_by_id(table)), word);
        self.fields_by_id
            .borrow_mut()
            .entry(table)
            .or_default()
            .insert(word.to_string(), has);
        has
    }

    /// Note the table of buffer `b`, for [`level`](Self::level) with exact
    /// names only: as [`has_field`](Self::has_field) finds it.
    fn slot(&self, b: BufferId) {
        if self
            .exact
            .borrow()
            .of_buffer
            .get(b.index())
            .is_some_and(Option::is_some)
        {
            return;
        }
        let slot = match &self.out.buffers[b.index()].table {
            Table::Database {
                name, database, id, ..
            } => {
                let table = match database {
                    None => self.schema_table(&fold(name)),
                    Some(_) => self.schema.and_then(|s| s.get_by_id(*id)),
                };
                match table {
                    Some(t) => TableSlot::Schema(self.exact.borrow_mut().table_id(t)),
                    None => TableSlot::Unknown,
                }
            }
            Table::Unknown(_) | Table::Ambiguous { .. } | Table::NotKnown { .. } => {
                TableSlot::Unknown
            }
            Table::TempTable { .. } if self.inherited_tt.contains(&b) => TableSlot::Unknown,
            Table::TempTable { name, .. } => {
                let tt = self.temp_table_of.get(&b).copied().or_else(|| {
                    self.c
                        .temp_tables
                        .iter()
                        .position(|t| t.name.eq_ignore_ascii_case(name))
                });
                tt.map_or(TableSlot::Unknown, |t| TableSlot::Temp(t as u32))
            }
        };
        let mut exact = self.exact.borrow_mut();
        if exact.of_buffer.len() <= b.index() {
            exact.of_buffer.resize(b.index() + 1, None);
        }
        exact.of_buffer[b.index()] = Some(slot);
    }

    /// The temp-tables that have a field named `word`.
    fn temp_tables_with(&self, word: &str) -> SmallVec<[u32; 2]> {
        let mut exact = self.exact.borrow_mut();
        let c = self.c;
        let index = exact.temp_fields.get_or_insert_with(|| {
            let mut index: FxHashMap<&'a str, SmallVec<[u32; 2]>> = FxHashMap::default();
            for (t, tt) in c.temp_tables.iter().enumerate() {
                for f in &tt.fields {
                    let ts = index.entry(f.as_str()).or_default();
                    if !ts.contains(&(t as u32)) {
                        ts.push(t as u32);
                    }
                }
            }
            index
        });
        index.get(word).cloned().unwrap_or_default()
    }

    /// [`temp_table_has_field`](Self::temp_table_has_field), with the
    /// temp-tables that have `word` given.
    fn temp_table_has_exact(&self, t: usize, word: &str, with: &[u32], depth: u8) -> Has {
        if with.contains(&(t as u32)) {
            return Has::Exact;
        }
        let tt = &self.c.temp_tables[t];
        let Some(like) = &tt.like else {
            return Has::No;
        };
        if depth > 8 {
            return Has::No;
        }
        match self.liked(t, like, word) {
            Ok(other) => self.temp_table_has_exact(other, word, with, depth + 1),
            Err(has) => has,
        }
    }

    fn temp_table_has_field(&self, t: usize, word: &str, depth: u8) -> Has {
        let tt = &self.c.temp_tables[t];
        if tt.fields.iter().any(|f| f == word) {
            return Has::Exact;
        }
        let Some(like) = &tt.like else {
            return Has::No;
        };
        if depth > 8 {
            return Has::No;
        }
        match self.liked(t, like, word) {
            Ok(other) => self.temp_table_has_field(other, word, depth + 1),
            Err(has) => has,
        }
    }

    /// The temp-table that temp-table `t` is `LIKE`; else whether the database
    /// table that it is `LIKE` has the field `word`.
    fn liked(&self, t: usize, like: &str, word: &str) -> Result<usize, Has> {
        let unit = self.c.temp_tables[t].unit;
        if !self.is_multi() {
            let like = last_segment(like);
            let other = self.temp_table_in(like, unit);
            return other.ok_or_else(|| self.schema_has_field(like, word));
        }
        // `LIKE` the temp-table's own name is the table of the schema.
        let other = self.temp_table_in(like, unit).filter(|&other| other != t);
        other.ok_or_else(|| {
            let table = self.answers.likes.get(&t);
            table.map_or(Has::Maybe, |table| self.table_has_field(table, None, word))
        })
    }

    // ----- results -----

    fn finish_refs(&mut self) {
        let c = self.c;
        for (i, r) in c.refs.iter().enumerate() {
            let Some(buffer) = self.raw[i] else {
                continue;
            };
            let mut block = r.block;
            if let Some(h) = r.header_of {
                let own = c
                    .block_phrases
                    .get(&(r.unit, h))
                    .is_some_and(|refs| refs.iter().any(|&j| self.raw[j as usize] == Some(buffer)));
                if own {
                    block = h;
                }
            }
            let table = &self.out.buffers[buffer.index()].table;
            let database = !table.is_temp_table();
            if r.form == Form::UnknownSkipped && database {
                self.out.tx_unknowns.push((
                    r.unit,
                    block,
                    Unknown {
                        reason: UnknownReason::SkippedStatement,
                        at: Span {
                            start: r.origin.min(r.at.start),
                            end: r.at.end,
                        },
                    },
                ));
            }
            if let Some(kind) = r.write {
                self.write(r.unit, block, kind, r.at, buffer);
            }
            // A field, and a whole record too: `BUFFER-COPY` and `EXPORT` of
            // the buffer are uses of the schema table only if the class
            // defines no record of that name.
            if self.unread_base.contains(&buffer) {
                self.out.tx_unknowns.push((
                    r.unit,
                    block,
                    Unknown {
                        reason: UnknownReason::UnplacedTable,
                        at: r.at,
                    },
                ));
            }
            self.out.refs.push(Ref {
                buffer,
                unit: r.unit,
                block,
                role: r.role,
                at: r.at,
                write: r.write,
                passed: r.passed,
                opaque: r.form == Form::UnknownSkipped && database,
                skipped: r.form == Form::UnknownSkipped,
                field: self.field[i],
                stmt: r.stmt,
            });
        }
    }

    /// A write to a buffer: a database update, or Unknown when the table is.
    fn write(&mut self, unit: UnitId, block: BlockId, kind: UpdateKind, at: Span, b: BufferId) {
        match &self.out.buffers[b.index()].table {
            Table::TempTable { .. } => {}
            Table::Unknown(name) if self.schema.is_some() => {
                let reason = self.unknown_table_reason(name);
                self.out
                    .tx_unknowns
                    .push((unit, block, Unknown { reason, at }));
            }
            _ => {
                if self.unread_base.contains(&b) {
                    self.out.tx_unknowns.push((
                        unit,
                        block,
                        Unknown {
                            reason: UnknownReason::UnplacedTable,
                            at,
                        },
                    ));
                }
                self.out.updates.push((
                    unit,
                    block,
                    Update {
                        kind,
                        at,
                        buffer: Some(b),
                    },
                ));
            }
        }
    }

    fn reads(&mut self) {
        let c = self.c;
        for (at, read) in c.reads.iter().enumerate() {
            let lock_for = |table: &Table| match (table, read.lock) {
                (Table::TempTable { .. }, _) => Lock::TempTable,
                (_, Some(m)) => Lock::Explicit(m),
                // The text the file does not show may be a lock phrase.
                (_, None) if read.hidden => Lock::Unknown(UnknownReason::UnexpandedInclude),
                (_, None) => Lock::Default,
            };

            let targets: SmallVec<[(BufferId, String); 2]> = match read.target {
                ReadTarget::Ref(i) => match self.raw[i as usize] {
                    Some(b) => smallvec::smallvec![(b, read.name.clone())],
                    None => SmallVec::new(),
                },
                // A CAN-FIND reads with a buffer of its own: only its table
                // counts.
                ReadTarget::Private => {
                    let key = Folded::new(last_segment(&read.name));
                    let table = match self.answers.reads.get(&at) {
                        Some(table) => table.clone(),
                        None => self.private_table(&key, read.unit).0,
                    };
                    self.hidden_lock(read, &table);
                    let mut lock = lock_for(&table);
                    let unread = self.may_be_unread(&key, &table);
                    let unplaced = self.unplaced(&table);
                    if unread {
                        self.unread_read(read);
                        if lock == Lock::Default {
                            lock = Lock::Unknown(UnknownReason::UnknownTable);
                        }
                    }
                    self.out.reads.push(RecordRead {
                        unit: read.unit,
                        block: read.block,
                        stmt: read.stmt,
                        kind: read.kind,
                        name: read.name.clone(),
                        buffer: None,
                        at: read.at,
                        lock,
                        table,
                        written: Written::No,
                        phrase: read.phrase,
                        unread,
                        unplaced,
                    });
                    continue;
                }
                ReadTarget::Query(q) => {
                    let (unit, name) = &c.query_uses[q as usize];
                    let query = self.query(name, *unit);
                    let names = query.map_or(&[][..], |q| c.queries[q].buffers.as_slice());
                    names
                        .iter()
                        .enumerate()
                        .map(|(place, n)| {
                            // The table that the name meant at the definition.
                            let table = query.and_then(|q| self.answers.queries.get(&(q, place)));
                            let b = match table.cloned() {
                                Some(table) => self.table_default(last_segment(n), table),
                                None => self.buffer_named(n, read.unit, true),
                            };
                            (b, n.clone())
                        })
                        .collect()
                }
            };
            for (b, name) in targets {
                let table = self.out.buffers[b.index()].table.clone();
                self.hidden_lock(read, &table);
                let mut lock = lock_for(&table);
                if read.kind == ReadKind::Get && lock == Lock::Default {
                    lock = self.opened_with(read, &name, b);
                }
                let unread = self.unread_base.contains(&b);
                let unplaced = self.unplaced(&table);
                if unread {
                    self.unread_read(read);
                    if lock == Lock::Default {
                        lock = Lock::Unknown(UnknownReason::UnknownTable);
                    }
                }
                if let ReadTarget::Query(_) = read.target {
                    self.out.refs.push(Ref {
                        buffer: b,
                        unit: read.unit,
                        block: read.block,
                        role: Role::Free,
                        at: read.at,
                        write: None,
                        passed: false,
                        opaque: false,
                        skipped: false,
                        field: false,
                        stmt: None,
                    });
                }
                if read.lock == Some(LockMode::ExclusiveLock) {
                    self.write(read.unit, read.block, UpdateKind::ExclusiveRead, read.at, b);
                }
                self.out.reads.push(RecordRead {
                    unit: read.unit,
                    block: read.block,
                    stmt: read.stmt,
                    kind: read.kind,
                    name,
                    buffer: Some(b),
                    table,
                    at: read.at,
                    lock,
                    written: Written::No,
                    phrase: read.phrase,
                    unread,
                    unplaced,
                });
            }
        }
    }

    /// Whether `table` is a name that the schema or a definition the file
    /// does not show may place (see [`Self::unknown_table_reason`]).
    fn unplaced(&self, table: &Table) -> bool {
        matches!(table, Table::Unknown(name)
            if self.unknown_table_reason(name) == UnknownReason::UnplacedTable)
    }

    /// A read of a table that an unread superclass may define another record
    /// for: the unit's effects are not established.
    fn unread_read(&mut self, read: &crate::collect::RawRead) {
        self.out.tx_unknowns.push((
            read.unit,
            read.block,
            Unknown {
                reason: UnknownReason::UnplacedTable,
                at: read.at,
            },
        ));
    }

    /// A lock phrase the file may hide can be `EXCLUSIVE-LOCK`, which makes
    /// the block a transaction block.
    fn hidden_lock(&mut self, read: &crate::collect::RawRead, table: &Table) {
        if read.hidden && read.lock.is_none() && !table.is_temp_table() {
            self.out.tx_unknowns.push((
                read.unit,
                read.block,
                Unknown {
                    reason: UnknownReason::UnexpandedInclude,
                    at: read.at,
                },
            ));
        }
    }

    /// The lock of the last `OPEN QUERY` phrase of the same query and buffer
    /// before a `GET` without a lock phrase.
    fn opened_with(&self, get: &crate::collect::RawRead, name: &str, buffer: BufferId) -> Lock {
        let name = last_segment(name);
        // Two databases may each hold a table of one name.
        let multi = self.is_multi();
        let same = |r: &crate::collect::RawRead| match r.target {
            ReadTarget::Ref(i) if multi => self.raw[i as usize] == Some(buffer),
            _ => last_segment(&r.name).eq_ignore_ascii_case(name),
        };
        let open = self
            .c
            .reads
            .iter()
            .filter(|r| {
                r.kind == ReadKind::OpenQuery
                    && r.query == get.query
                    && r.at.start < get.at.start
                    && same(r)
                    && self.visible(r.unit, get.unit)
            })
            .max_by_key(|r| r.at.start);
        match open {
            Some(r) if r.hidden && r.lock.is_none() => {
                Lock::Unknown(UnknownReason::UnexpandedInclude)
            }
            Some(r) => r.lock.map_or(Lock::Default, Lock::Explicit),
            None => Lock::Unknown(UnknownReason::QueryLock),
        }
    }

    /// The index of the query `name` that `unit` sees.
    fn query(&self, name: &str, unit: UnitId) -> Option<usize> {
        let c = self.c;
        self.chain(unit).find_map(|u| {
            c.queries
                .iter()
                .rposition(|q| q.unit == u && q.name.eq_ignore_ascii_case(name))
        })
    }
}
