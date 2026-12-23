//! The name maps of a schema of two or more databases, and the lookups that
//! read a schema of any number of them.
//!
//! Single mode keeps the maps of [`Schema`] and builds nothing here.

use std::path::PathBuf;
use std::sync::LazyLock;

use oxabl_ast::Span;
use oxabl_common::{FileId, FileSpan};
use oxabl_lexer::oxabl_atom::OxablAtom;
use rustc_hash::{FxHashMap, FxHashSet};

use super::{PrefixMatch, Schema, Sequence, SequenceId, Table, TableId, position, sort_table_ids};
use crate::atom::fold_atom;
use crate::database::{
    CANDIDATES_MAX, Candidates, DATABASES_MAX, Database, DatabaseId, DatabaseScope, KeyScope,
    Lookup, LookupAnswer, LookupKey, LookupKind, LookupSpace, LookupVia, MULTI_DATABASE_BUILD,
    NotKnownReason, SequenceAnswer, TableAnswer,
};
use crate::layout::sort_aliases;
use crate::metaschema::metaschema;

/// The ids of the catalog tables of the first database, by catalog position.
static CATALOG_IDS: LazyLock<Vec<TableId>> = LazyLock::new(|| catalog_ids(DatabaseId::FIRST));

fn catalog_ids(database: DatabaseId) -> Vec<TableId> {
    (0..metaschema().arena.len())
        .map(|at| TableId::builtin(position(at), database))
        .collect()
}

/// The catalog position of the table named exactly `name`.
fn catalog_exact(name: &OxablAtom) -> Option<usize> {
    metaschema().tables.get(name).map(|id| id.index())
}

/// How many catalog tables `prefix` abbreviates, as ids of `database`.
fn catalog_prefix(prefix: &str, database: DatabaseId) -> PrefixMatch {
    metaschema()
        .prefix_matches(prefix)
        .map(|id| TableId::builtin(position(id.index()), database))
}

#[derive(Debug, Clone)]
struct Qualified {
    name: String,
    key: OxablAtom,
}

impl Qualified {
    fn new(database: &str, object: &str) -> Self {
        let name = format!("{database}.{object}");
        Qualified {
            key: fold_atom(&name),
            name,
        }
    }
}

#[derive(Debug, Clone)]
pub(crate) struct Multi {
    pub(crate) databases: Vec<Database>,
    /// Each declared alias and its database, sorted by alias.
    pub(crate) aliases: Vec<(String, DatabaseId)>,
    /// Logical names, aliases and `dictdb`, folded.
    database_names: FxHashMap<OxablAtom, DatabaseId>,
    dictdb: DatabaseId,
    a_database_has_no_file: bool,
    /// The tables of each name, in connection order.
    names: FxHashMap<OxablAtom, Candidates<TableId>>,
    /// Every table, by name and then by database.
    by_name: Vec<TableId>,
    /// Every table, by database and then by name.
    by_database: Vec<TableId>,
    /// Where the tables of each database start in `by_database`, and its end.
    runs: Vec<u32>,
    sequence_names: FxHashMap<OxablAtom, Candidates<SequenceId>>,
    qualified: Vec<Qualified>,
    qualified_sequences: Vec<Qualified>,
    /// One run of the catalog for each database.
    qualified_catalog: Vec<Qualified>,
    /// The catalog ids of the database of `DICTDB`.
    dictdb_catalog: Vec<TableId>,
}

impl Multi {
    /// The maps over `arena` and `sequences`. `None` when they are not a
    /// schema of these databases: the codec reads both from bytes that it does
    /// not trust.
    pub(super) fn build(
        arena: &[Table],
        sequences: &[Sequence],
        databases: Vec<Database>,
        mut aliases: Vec<(String, DatabaseId)>,
    ) -> Option<Self> {
        if !(2..=DATABASES_MAX).contains(&databases.len()) {
            return None;
        }
        sort_aliases(&mut aliases);
        let mut database_names = database_names(&databases, &aliases)?;
        let dictdb = *database_names
            .entry(fold_atom("dictdb"))
            .or_insert(DatabaseId::FIRST);
        let holds = |database: DatabaseId| {
            databases
                .get(database.index())
                .is_some_and(|database| database.has_files)
        };
        let tables = arena.iter().map(|table| table.database);
        let mut owners = tables.chain(sequences.iter().map(|sequence| sequence.database));
        if !owners.all(holds) {
            return None;
        }

        let TableOrders {
            by_name,
            by_database,
            runs,
        } = table_orders(arena, databases.len());
        let names = table_names(arena, &by_name)?;
        let sequence_names = sequence_names(sequences)?;

        let name_of = |database: DatabaseId| databases[database.index()].display_name.as_str();
        let qualified = arena
            .iter()
            .map(|table| Qualified::new(name_of(table.database), &table.display_name))
            .collect();
        let qualified_sequences = sequences
            .iter()
            .map(|sequence| Qualified::new(name_of(sequence.database), &sequence.display_name))
            .collect();
        let qualified_catalog = databases
            .iter()
            .flat_map(|database| {
                metaschema()
                    .arena
                    .iter()
                    .map(|table| Qualified::new(&database.display_name, &table.display_name))
            })
            .collect();
        Some(Multi {
            a_database_has_no_file: databases.iter().any(|database| !database.has_files),
            dictdb_catalog: catalog_ids(dictdb),
            databases,
            aliases,
            database_names,
            dictdb,
            names,
            by_name,
            by_database,
            runs,
            sequence_names,
            qualified,
            qualified_sequences,
            qualified_catalog,
        })
    }

    /// The table of `database` named exactly `name`.
    fn exact_in(&self, arena: &[Table], name: &OxablAtom, database: DatabaseId) -> Option<TableId> {
        self.names
            .get(name)?
            .iter()
            .copied()
            .find(|id| arena[id.index()].database == database)
    }

    /// The tables of `database` in name order.
    fn run(&self, database: DatabaseId) -> &[TableId] {
        &self.by_database
            [self.runs[database.index()] as usize..self.runs[database.index() + 1] as usize]
    }

    /// The tables of `database` whose name starts with `prefix`, in name order.
    /// It reads the run of that database only.
    fn starting_with<'a>(
        &'a self,
        schema: &'a Schema,
        prefix: &'a str,
        database: DatabaseId,
    ) -> impl Iterator<Item = TableId> + 'a {
        let run = self.run(database);
        let found = run.binary_search_by(|&id| schema.indexed_name(id).cmp(prefix));
        let start = found.unwrap_or_else(|at| at);
        run[start..]
            .iter()
            .copied()
            .take_while(move |&id| schema.indexed_name(id).starts_with(prefix))
    }

    /// The tables of `database` that `prefix` abbreviates.
    fn prefix_in(&self, schema: &Schema, prefix: &str, database: DatabaseId) -> PrefixMatch {
        let mut hits = self.starting_with(schema, prefix, database);
        match (hits.next(), hits.next()) {
            (Some(id), None) => PrefixMatch::One(id),
            (Some(_), Some(_)) => PrefixMatch::Many,
            _ => PrefixMatch::None,
        }
    }

    /// Step the abbreviation database by database: each gives the one table
    /// of it that `name` abbreviates, or nothing (MN23).
    fn abbreviation(&self, schema: &Schema, name: &str) -> Lookup<TableId> {
        let catalog = if schema.metaschema {
            catalog_prefix(name, self.dictdb)
        } else {
            PrefixMatch::None
        };
        let mut found = Found::default();
        let mut catalog_given = false;
        let mut dictdb_gives_catalog = false;
        for at in 0..self.databases.len() {
            let database = DatabaseId::at(at);
            let user = self.prefix_in(schema, name, database);
            match user.merge(catalog) {
                PrefixMatch::One(id) if id.is_builtin() => {
                    dictdb_gives_catalog |= database == self.dictdb;
                    if !catalog_given {
                        catalog_given = true;
                        found.push(id);
                    }
                }
                PrefixMatch::One(id) => found.push(id),
                PrefixMatch::None | PrefixMatch::Many => {}
            }
        }
        if found.total == 1 && catalog_given && !dictdb_gives_catalog {
            let own = self.starting_with(schema, name, self.dictdb);
            own.take(CANDIDATES_MAX).for_each(|id| found.push(id));
            return found.not_known(NotKnownReason::MetaschemaAbbreviation);
        }
        found.lookup()
    }
}

/// Each logical name and alias, folded. `None` for a database with no name, a
/// name that two databases take or an alias of no database.
fn database_names(
    databases: &[Database],
    aliases: &[(String, DatabaseId)],
) -> Option<FxHashMap<OxablAtom, DatabaseId>> {
    let mut names = FxHashMap::default();
    for (at, database) in databases.iter().enumerate() {
        let name = database.name.clone()?;
        if database.has_files == database.files.is_empty()
            || names.insert(name, DatabaseId::at(at)).is_some()
        {
            return None;
        }
    }
    for (alias, database) in aliases {
        if database.index() >= databases.len()
            || names.insert(fold_atom(alias), *database).is_some()
        {
            return None;
        }
    }
    Some(names)
}

struct TableOrders {
    by_name: Vec<TableId>,
    by_database: Vec<TableId>,
    runs: Vec<u32>,
}

fn table_orders(arena: &[Table], databases: usize) -> TableOrders {
    let table = |id: &TableId| &arena[id.index()];
    let mut by_database: Vec<TableId> = (0..position(arena.len())).map(TableId::new).collect();
    sort_table_ids(&mut by_database, &|a, b| {
        let (a, b) = (table(&a), table(&b));
        (a.database, a.name.as_str()).cmp(&(b.database, b.name.as_str()))
    });
    let mut by_name = by_database.clone();
    sort_table_ids(&mut by_name, &|a, b| {
        let (a, b) = (table(&a), table(&b));
        (a.name.as_str(), a.database).cmp(&(b.name.as_str(), b.database))
    });
    let runs = (0..=databases)
        .map(|at| position(by_database.partition_point(|id| table(id).database.index() < at)))
        .collect();
    TableOrders {
        by_name,
        by_database,
        runs,
    }
}

/// A database that gets a new name has a file, which [`Multi::build`] checks
/// against its list.
fn gains_a_file(database: &mut Database, file: FileId) {
    if database.files.is_empty() {
        database.files.push(file);
    }
    database.has_files = true;
}

/// The tables of each name. `None` when one database has a name two times.
fn table_names(
    arena: &[Table],
    by_name: &[TableId],
) -> Option<FxHashMap<OxablAtom, Candidates<TableId>>> {
    let mut names: FxHashMap<OxablAtom, Candidates<TableId>> = FxHashMap::default();
    for &id in by_name {
        let table = &arena[id.index()];
        let ids = names.entry(table.name.clone()).or_default();
        if ids
            .last()
            .is_some_and(|last| arena[last.index()].database == table.database)
        {
            return None;
        }
        ids.push(id);
    }
    Some(names)
}

/// The sequences of each name, in connection order. `None` when one database
/// has a name two times.
fn sequence_names(sequences: &[Sequence]) -> Option<FxHashMap<OxablAtom, Candidates<SequenceId>>> {
    let mut names: FxHashMap<OxablAtom, Candidates<SequenceId>> = FxHashMap::default();
    for (at, sequence) in sequences.iter().enumerate() {
        let ids = names.entry(sequence.name.clone()).or_default();
        let database_of = |id: &SequenceId| sequences[id.index()].database;
        match ids.binary_search_by_key(&sequence.database, database_of) {
            Ok(_) => return None,
            Err(before) => ids.insert(before, SequenceId::new(position(at))),
        }
    }
    Some(names)
}

/// The candidates of one lookup, cut at [`CANDIDATES_MAX`].
struct Found<Id: Copy> {
    candidates: Candidates<Id>,
    total: usize,
}

impl<Id: Copy> Default for Found<Id> {
    fn default() -> Self {
        Found {
            candidates: Candidates::new(),
            total: 0,
        }
    }
}

impl<Id: Copy> Found<Id> {
    fn push(&mut self, id: Id) {
        if self.candidates.len() < CANDIDATES_MAX {
            self.candidates.push(id);
        }
        self.total += 1;
    }

    fn lookup(self) -> Lookup<Id> {
        match self.total {
            0 => Lookup::None,
            1 => Lookup::One(self.candidates[0]),
            _ => Lookup::Ambiguous {
                truncated: self.total > self.candidates.len(),
                candidates: self.candidates,
            },
        }
    }

    fn not_known(self, reason: NotKnownReason) -> Lookup<Id> {
        Lookup::NotKnown {
            truncated: self.total > self.candidates.len(),
            candidates: self.candidates,
            reason,
        }
    }
}

fn key(space: LookupSpace, scope: KeyScope, written: OxablAtom, kind: LookupKind) -> LookupKey {
    LookupKey {
        space,
        scope,
        written,
        kind,
        via: None,
    }
}

impl Schema {
    /// The schema of two or more databases: the tables and sequences of each,
    /// in connection order, in one arena. Each part is the load of one
    /// database alone.
    ///
    /// # Panics
    /// When the parts and aliases are not the databases of one layout.
    pub(crate) fn join(
        parts: Vec<(Database, Schema)>,
        aliases: Vec<(String, DatabaseId)>,
        source_files: Vec<(FileId, PathBuf)>,
    ) -> Schema {
        let mut joined = Schema::empty();
        let mut databases = Vec::with_capacity(parts.len());
        joined
            .arena
            .reserve_exact(parts.iter().map(|(_, part)| part.arena.len()).sum());
        for (at, (database, part)) in parts.into_iter().enumerate() {
            let id = DatabaseId::at(at);
            databases.push(database);
            joined.arena.extend(part.arena.into_iter().map(|mut table| {
                table.database = id;
                table
            }));
            joined
                .sequences
                .extend(part.sequences.into_iter().map(|mut sequence| {
                    sequence.database = id;
                    sequence
                }));
        }
        joined.source_files = source_files;
        let multi = Multi::build(&joined.arena, &joined.sequences, databases, aliases);
        assert!(
            multi.is_some(),
            "a join takes two or more databases with distinct names and aliases"
        );
        joined.multi = multi.map(Box::new);
        joined.enable_metaschema();
        if !joined.is_empty() {
            joined.bump_revision();
        }
        joined
    }

    /// This schema with an empty table for each of `tables` and a sequence for
    /// each of `sequences`, each written `db.name`: the schema that a change
    /// of names is judged against. Every id of this schema keeps its object.
    /// A name that its database holds, or of no database, is skipped.
    ///
    /// The copy is for name lookups only: an added table has no field.
    pub fn with_names(&self, tables: &[&str], sequences: &[&str]) -> Schema {
        let mut out = self.clone();
        let Some(multi) = out.multi.take() else {
            return out;
        };
        let mut databases = multi.databases.clone();
        let source = FileSpan {
            file: FileId::new(0),
            span: Span { start: 0, end: 0 },
        };
        let split = |written: &str| {
            let (database, name) = written.split_once('.')?;
            let database = multi.database_names.get(&fold_atom(database)).copied()?;
            (!name.is_empty()).then_some((database, name.to_owned()))
        };
        let mut added: FxHashSet<(DatabaseId, OxablAtom)> = FxHashSet::default();
        for (database, name) in tables.iter().filter_map(|written| split(written)) {
            let folded = fold_atom(&name);
            if multi.exact_in(&self.arena, &folded, database).is_none()
                && added.insert((database, folded))
            {
                let mut table = Table::new(name, source);
                table.database = database;
                gains_a_file(&mut databases[database.index()], source.file);
                out.arena.push(table);
            }
        }
        added.clear();
        let held = |database: DatabaseId, name: &OxablAtom| {
            let ids = multi.sequence_names.get(name).into_iter().flatten();
            ids.into_iter()
                .any(|id| self.sequences[id.index()].database == database)
        };
        for (database, name) in sequences.iter().filter_map(|written| split(written)) {
            let folded = fold_atom(&name);
            if !held(database, &folded) && added.insert((database, folded.clone())) {
                gains_a_file(&mut databases[database.index()], source.file);
                out.sequences.push(Sequence {
                    name: folded,
                    display_name: name,
                    initial: None,
                    increment: None,
                    min_val: None,
                    max_val: None,
                    cycle_on_limit: false,
                    database,
                    source,
                });
            }
        }
        let rebuilt = Multi::build(&out.arena, &out.sequences, databases, multi.aliases.clone());
        assert!(rebuilt.is_some(), "new names keep the databases distinct");
        out.multi = rebuilt.map(Box::new);
        out.bump_revision();
        out
    }

    /// This schema with each table of `tables` named `name` in its database:
    /// the schema that a rename is judged against. Every id keeps its object.
    /// `None` when a database would then hold the name twice.
    ///
    /// The copy is for name lookups only.
    pub fn with_table_names(&self, tables: &[TableId], name: &str) -> Option<Schema> {
        let mut out = self.clone();
        let multi = out.multi.take()?;
        for &id in tables {
            let table = out.arena.get_mut(id.index())?;
            table.name = fold_atom(name);
            table.display_name = name.to_owned();
        }
        let rebuilt = Multi::build(
            &out.arena,
            &out.sequences,
            multi.databases.clone(),
            multi.aliases.clone(),
        );
        out.multi = Some(Box::new(rebuilt?));
        out.bump_revision();
        Some(out)
    }

    /// This schema without each of `tables` and `sequences`, each written
    /// `db.name`: the schema that a removal is judged against. The ids change.
    ///
    /// The copy is for name lookups only.
    pub fn without_names(&self, tables: &[&str], sequences: &[&str]) -> Schema {
        let mut out = self.clone();
        let Some(multi) = out.multi.take() else {
            return out;
        };
        let named = |written: &[&str]| {
            let split = written.iter().filter_map(|written| {
                let (database, name) = written.split_once('.')?;
                let database = multi.database_names.get(&fold_atom(database)).copied()?;
                Some((database, fold_atom(name)))
            });
            split.collect::<FxHashSet<(DatabaseId, OxablAtom)>>()
        };
        let (gone_tables, gone_sequences) = (named(tables), named(sequences));
        out.arena
            .retain(|table| !gone_tables.contains(&(table.database, table.name.clone())));
        out.sequences.retain(|sequence| {
            !gone_sequences.contains(&(sequence.database, sequence.name.clone()))
        });
        let rebuilt = Multi::build(
            &out.arena,
            &out.sequences,
            multi.databases.clone(),
            multi.aliases.clone(),
        );
        assert!(rebuilt.is_some(), "a removal keeps the databases distinct");
        out.multi = rebuilt.map(Box::new);
        out.bump_revision();
        out
    }

    /// Whether the schema has two or more databases.
    pub fn is_multi(&self) -> bool {
        MULTI_DATABASE_BUILD && self.multi.is_some()
    }

    /// The databases in connection order.
    pub fn databases(&self) -> &[Database] {
        match &self.multi {
            Some(multi) => &multi.databases,
            None => std::slice::from_ref(&self.single),
        }
    }

    /// The database of table `id`.
    pub fn database_of(&self, id: TableId) -> DatabaseId {
        if id.is_builtin() {
            return id.database();
        }
        self.arena
            .get(id.index())
            .map_or(DatabaseId::FIRST, |table| table.database)
    }

    /// The names that a configuration may write for `database`: its logical
    /// name, then each declared alias of it. None in single mode.
    pub fn declared_names(&self, database: DatabaseId) -> impl Iterator<Item = &str> {
        self.multi.iter().flat_map(move |multi| {
            let logical = multi.databases.get(database.index());
            let aliases = multi.aliases.iter().filter(move |(_, at)| *at == database);
            logical
                .map(|d| d.display_name.as_str())
                .into_iter()
                .chain(aliases.map(|(alias, _)| alias.as_str()))
        })
    }

    /// The database that `name`, folded, qualifies: a logical name, a declared
    /// alias or `dictdb`. Single mode drops a qualifier, so it knows none.
    pub fn database_named(&self, name: &OxablAtom) -> Option<DatabaseId> {
        self.multi.as_ref()?.database_names.get(name).copied()
    }

    /// How `qualifier`, which names `database`, differs from its logical name.
    pub fn lookup_via(&self, qualifier: &OxablAtom, database: DatabaseId) -> Option<LookupVia> {
        let logical = self.databases().get(database.index())?.name.as_ref();
        if logical == Some(qualifier) {
            None
        } else if qualifier.as_str() == "dictdb" {
            Some(LookupVia::DictDb)
        } else {
            Some(LookupVia::Alias)
        }
    }

    /// Whether `name`, folded, is the leading part of two or more tables of
    /// `database` and the name of none, so a lookup in it gives no table.
    pub fn abbreviates_many(&self, name: &OxablAtom, database: DatabaseId) -> bool {
        let Some(multi) = &self.multi else {
            return false;
        };
        if multi.exact_in(&self.arena, name, database).is_some() {
            return false;
        }
        let mut hits = multi.prefix_in(self, name, database);
        if self.metaschema {
            if catalog_exact(name).is_some() {
                return false;
            }
            hits = hits.merge(catalog_prefix(name.as_ref(), database));
        }
        matches!(hits, PrefixMatch::Many)
    }

    pub fn a_database_has_no_file(&self) -> bool {
        self.multi
            .as_ref()
            .is_some_and(|multi| multi.a_database_has_no_file)
    }

    fn dictdb(&self) -> DatabaseId {
        self.multi
            .as_ref()
            .map_or(DatabaseId::FIRST, |multi| multi.dictdb)
    }

    /// Every table named exactly `name` (folded), in connection order; a
    /// catalog name that no table of the schema takes gives the table of
    /// `DICTDB`. It takes no abbreviation: this is the test of whether a word
    /// is a table name.
    pub fn tables_named(&self, name: &OxablAtom) -> &[TableId] {
        let own = match &self.multi {
            Some(multi) => multi.names.get(name).map(|ids| ids.as_slice()),
            None => self.tables.get(name).map(std::slice::from_ref),
        };
        if let Some(ids) = own {
            return ids;
        }
        if !self.metaschema {
            return &[];
        }
        let catalog = match &self.multi {
            Some(multi) => &multi.dictdb_catalog,
            None => &*CATALOG_IDS,
        };
        catalog_exact(name).map_or(&[], |at| std::slice::from_ref(&catalog[at]))
    }

    /// Whether `name` is a table of this schema, or the leading part of one or
    /// more: a written name that the compiler could read as one of its tables.
    /// It costs one binary search for each source of tables.
    ///
    /// `name` is expected to be case-folded.
    pub fn may_name_table(&self, name: &OxablAtom) -> bool {
        let own = match &self.multi {
            Some(multi) => {
                let prefix: &str = name;
                let at = multi
                    .by_name
                    .partition_point(|&id| self.indexed_name(id) < prefix);
                multi
                    .by_name
                    .get(at)
                    .is_some_and(|&id| self.indexed_name(id).starts_with(prefix))
            }
            None => {
                self.tables.contains_key(name)
                    || !matches!(self.prefix_matches(name.as_ref()), PrefixMatch::None)
            }
        };
        own || (self.metaschema
            && (catalog_exact(name).is_some()
                || !matches!(
                    metaschema().prefix_matches(name.as_ref()),
                    PrefixMatch::None
                )))
    }

    /// Every table that `name` names or abbreviates in any database, the
    /// catalog included, cut at [`CANDIDATES_MAX`]; the flag says it was cut.
    /// These are the candidates of a name that no lookup rule can decide.
    pub fn table_candidates(&self, name: &OxablAtom) -> (Candidates<TableId>, bool) {
        let mut found = Found::default();
        let by_name = self
            .multi
            .as_ref()
            .map_or(&self.by_name, |multi| &multi.by_name);
        let prefix: &str = name;
        let at = by_name.partition_point(|&id| self.indexed_name(id) < prefix);
        for &id in by_name[at..]
            .iter()
            .take_while(|&&id| self.indexed_name(id).starts_with(prefix))
            .take(CANDIDATES_MAX + 1)
        {
            found.push(id);
        }
        if self.metaschema {
            let catalog = metaschema();
            let at = catalog
                .by_name
                .partition_point(|id| catalog.arena[id.index()].name.as_str() < prefix);
            for id in catalog.by_name[at..]
                .iter()
                .take_while(|id| catalog.arena[id.index()].name.starts_with(prefix))
                .take(CANDIDATES_MAX + 1)
            {
                found.push(TableId::builtin(position(id.index()), self.dictdb()));
            }
        }
        let truncated = found.total > found.candidates.len();
        (found.candidates, truncated)
    }

    /// The table that a record name written in code means. With one database
    /// this is [`resolve_table`](Self::resolve_table).
    ///
    /// `name` is the table part, case-folded.
    pub fn lookup_table(&self, name: &OxablAtom, scope: DatabaseScope) -> TableAnswer {
        let catalog_is_exact = self.metaschema && catalog_exact(name).is_some();
        let (lookup, no_file) = match &self.multi {
            None => {
                let found = match scope {
                    DatabaseScope::Any | DatabaseScope::In(DatabaseId::FIRST) => {
                        self.resolve_table(name)
                    }
                    DatabaseScope::In(_) => None,
                };
                (found.map_or(Lookup::None, Lookup::One), false)
            }
            Some(multi) => match scope {
                DatabaseScope::Any => (
                    self.lookup_any(multi, name),
                    // An exact catalog name is no user table, in any database.
                    multi.a_database_has_no_file && !catalog_is_exact,
                ),
                DatabaseScope::In(database) => match multi.databases.get(database.index()) {
                    Some(known) => (
                        self.lookup_in(multi, name, database),
                        !known.has_files && !catalog_is_exact,
                    ),
                    None => (Lookup::None, false),
                },
            },
        };
        LookupAnswer {
            lookup,
            no_file,
            key: key(
                LookupSpace::Table,
                self.key_scope(scope),
                name.clone(),
                LookupKind::Record,
            ),
        }
    }

    fn key_scope(&self, scope: DatabaseScope) -> KeyScope {
        match scope {
            DatabaseScope::Any => KeyScope::Any,
            DatabaseScope::In(database) => self
                .databases()
                .get(database.index())
                .and_then(|database| database.name.clone())
                .map_or(KeyScope::Any, KeyScope::In),
        }
    }

    fn lookup_in(&self, multi: &Multi, name: &OxablAtom, database: DatabaseId) -> Lookup<TableId> {
        if let Some(id) = multi.exact_in(&self.arena, name, database) {
            return Lookup::One(id);
        }
        let mut hits = multi.prefix_in(self, name, database);
        if self.metaschema {
            if let Some(at) = catalog_exact(name) {
                return Lookup::One(TableId::builtin(position(at), database));
            }
            hits = hits.merge(catalog_prefix(name.as_ref(), database));
        }
        match hits {
            PrefixMatch::One(id) => Lookup::One(id),
            PrefixMatch::None | PrefixMatch::Many => Lookup::None,
        }
    }

    fn lookup_any(&self, multi: &Multi, name: &OxablAtom) -> Lookup<TableId> {
        let catalog = catalog_exact(name)
            .filter(|_| self.metaschema)
            .map(|at| TableId::builtin(position(at), multi.dictdb));
        let Some(ids) = multi.names.get(name) else {
            return match catalog {
                Some(id) => Lookup::One(id),
                None => multi.abbreviation(self, name),
            };
        };
        let mut found = Found::default();
        // A user table of a catalog name: OpenEdge refuses it (MN16), so no
        // recorded run says what the name means.
        if let Some(id) = catalog {
            found.push(id);
        }
        for &id in ids {
            found.push(id);
        }
        if catalog.is_some() {
            found.not_known(NotKnownReason::MetaschemaAbbreviation)
        } else {
            found.lookup()
        }
    }

    /// The sequence that `name` (folded) means. A sequence name takes no
    /// abbreviation (MS05).
    pub fn lookup_sequence(&self, name: &OxablAtom, scope: DatabaseScope) -> SequenceAnswer {
        let mut found = Found::default();
        let no_file = match &self.multi {
            None => {
                if matches!(
                    scope,
                    DatabaseScope::Any | DatabaseScope::In(DatabaseId::FIRST)
                ) && let Some(&at) = self.sequence_index.get(name)
                {
                    found.push(SequenceId::new(position(at)));
                }
                false
            }
            Some(multi) => {
                for &id in multi.sequence_names.get(name).into_iter().flatten() {
                    if scope == DatabaseScope::Any
                        || scope == DatabaseScope::In(self.sequences[id.index()].database)
                    {
                        found.push(id);
                    }
                }
                match scope {
                    DatabaseScope::Any => multi.a_database_has_no_file,
                    DatabaseScope::In(database) => multi
                        .databases
                        .get(database.index())
                        .is_some_and(|database| !database.has_files),
                }
            }
        };
        LookupAnswer {
            lookup: found.lookup(),
            no_file,
            key: key(
                LookupSpace::Sequence,
                self.key_scope(scope),
                name.clone(),
                LookupKind::Record,
            ),
        }
    }

    /// The table of a name that is built at run time (MD01): exact names
    /// only, and an unqualified name is the table of the first database that
    /// holds it.
    ///
    /// The answer of a qualifier that names no database is `None`: ask
    /// [`database_named`](Self::database_named) first.
    pub fn lookup_runtime_table(&self, name: &str) -> TableAnswer {
        let (qualifier, table) = match name.split_once('.') {
            Some((qualifier, table)) if self.is_multi() => (Some(fold_atom(qualifier)), table),
            _ => (None, name),
        };
        let table = fold_atom(table);
        let scope = qualifier.clone().map_or(KeyScope::Runtime, KeyScope::In);
        let catalog = catalog_exact(&table).filter(|_| self.metaschema);
        let (lookup, no_file) = match &self.multi {
            None => (
                self.table_id(&table).map_or(Lookup::None, Lookup::One),
                false,
            ),
            Some(multi) => match qualifier {
                Some(qualifier) => match multi.database_names.get(&qualifier) {
                    Some(&database) => {
                        let exact = multi
                            .exact_in(&self.arena, &table, database)
                            .or_else(|| catalog.map(|at| TableId::builtin(position(at), database)));
                        (
                            exact.map_or(Lookup::None, Lookup::One),
                            !multi.databases[database.index()].has_files && catalog.is_none(),
                        )
                    }
                    None => (Lookup::None, false),
                },
                None => {
                    // The catalog table is that of the first database, not of
                    // `DICTDB` (MD05).
                    let catalog =
                        catalog.map(|at| TableId::builtin(position(at), DatabaseId::FIRST));
                    let user = multi.names.get(&table);
                    let lookup = match (catalog, user) {
                        (Some(id), None) => Lookup::One(id),
                        (Some(id), Some(ids)) => {
                            let mut found = Found::default();
                            found.push(id);
                            ids.iter().for_each(|&id| found.push(id));
                            found.not_known(NotKnownReason::MetaschemaAbbreviation)
                        }
                        (None, Some(ids)) => Lookup::One(ids[0]),
                        (None, None) => Lookup::None,
                    };
                    (lookup, multi.a_database_has_no_file && catalog.is_none())
                }
            },
        };
        LookupAnswer {
            lookup,
            no_file,
            key: key(LookupSpace::Table, scope, table, LookupKind::Runtime),
        }
    }

    /// The name of table `id` as output writes it: `db.name` with two or more
    /// databases, the plain display name with one.
    ///
    /// # Panics
    /// When `id` is not an id of this schema.
    pub fn qualified_name(&self, id: TableId) -> &str {
        match &self.multi {
            Some(multi) => &self.qualified_entry(multi, id).name,
            None => &self.table_of(id).display_name,
        }
    }

    /// The folded form of [`qualified_name`](Self::qualified_name): the key of
    /// a table in every index.
    ///
    /// # Panics
    /// When `id` is not an id of this schema.
    pub fn qualified_key(&self, id: TableId) -> &OxablAtom {
        match &self.multi {
            Some(multi) => &self.qualified_entry(multi, id).key,
            None => &self.table_of(id).name,
        }
    }

    fn table_of(&self, id: TableId) -> &Table {
        let Some(table) = self.get_by_id(id) else {
            unreachable!("a TableId of this schema");
        };
        table
    }

    fn qualified_entry<'a>(&self, multi: &'a Multi, id: TableId) -> &'a Qualified {
        if id.is_builtin() {
            let count = metaschema().arena.len();
            &multi.qualified_catalog[id.database().index() * count + id.index()]
        } else {
            &multi.qualified[id.index()]
        }
    }

    /// The sequence of `id`.
    pub fn sequence_by_id(&self, id: SequenceId) -> Option<&Sequence> {
        self.sequences.get(id.index())
    }

    /// The name of sequence `id` as output writes it.
    ///
    /// # Panics
    /// When `id` is not an id of this schema.
    pub fn qualified_sequence_name(&self, id: SequenceId) -> &str {
        match &self.multi {
            Some(multi) => &multi.qualified_sequences[id.index()].name,
            None => &self.sequences[id.index()].display_name,
        }
    }

    /// The folded form of
    /// [`qualified_sequence_name`](Self::qualified_sequence_name).
    ///
    /// # Panics
    /// When `id` is not an id of this schema.
    pub fn qualified_sequence_key(&self, id: SequenceId) -> &OxablAtom {
        match &self.multi {
            Some(multi) => &multi.qualified_sequences[id.index()].key,
            None => &self.sequences[id.index()].name,
        }
    }
}
