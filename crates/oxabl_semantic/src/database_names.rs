//! What a name is in a schema of two or more databases
//! (`docs/design/multi-database.md`). A schema of one database records none of
//! this.

use oxabl_ast::Span;
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{
    Binding, Candidates, DatabaseScope, KeyScope, Lookup, LookupKey, LookupKind, NotKnownReason,
    Schema, SequenceAnswer, SequenceId, TableAnswer, TableId, fold_atom,
};
use rustc_hash::{FxBuildHasher, FxHashMap, FxHashSet};

use crate::binding_driver::bound_resolution;
use crate::binding_log::BindingLog;
use crate::{SemanticLookup, SequenceDatabase, SequenceOperand, SymbolTable};

/// What one use of a sequence name means.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SequenceResolution {
    One(SequenceId),
    /// The known databases give `best`, and the answer is not certain.
    Uncertain {
        best: SequenceId,
        reason: NotKnownReason,
    },
    /// The compiler refuses the name (3589).
    Ambiguous {
        candidates: Candidates<SequenceId>,
        truncated: bool,
    },
    NotKnown {
        candidates: Candidates<SequenceId>,
        truncated: bool,
        reason: NotKnownReason,
    },
}

impl SequenceResolution {
    /// `None` when no database holds the name and none could.
    fn of(answer: SequenceAnswer, unknown: NotKnownReason) -> Option<Self> {
        match answer.lookup {
            Lookup::One(best) if answer.no_file => Some(Self::Uncertain {
                best,
                reason: NotKnownReason::NoFile,
            }),
            Lookup::One(id) => Some(Self::One(id)),
            // A sequence name takes no abbreviation, so two exact names are
            // refused whatever a database with no file holds.
            Lookup::Ambiguous {
                candidates,
                truncated,
            } => Some(Self::Ambiguous {
                candidates,
                truncated,
            }),
            Lookup::NotKnown {
                candidates,
                truncated,
                reason,
            } => Some(Self::NotKnown {
                candidates,
                truncated,
                reason,
            }),
            Lookup::None => answer.no_file.then(|| Self::NotKnown {
                candidates: Candidates::new(),
                truncated: false,
                reason: unknown,
            }),
        }
    }
}

/// A use of a sequence name: what it means, if anything does, and its key.
pub(crate) type SequenceUse = (Option<SequenceResolution>, LookupKey);

/// The use that `op` makes of `schema`, which has two or more databases.
/// `None` for a form that the compiler refuses whatever the schema holds.
pub(crate) fn sequence_use(schema: &Schema, op: &SequenceOperand) -> Option<SequenceUse> {
    if op.qualified {
        return None;
    }
    let name = fold_atom(op.name);
    match op.database {
        SequenceDatabase::Absent if op.is_static => {
            let answer = schema.lookup_sequence(&name, DatabaseScope::Any);
            let key = answer.key.clone();
            Some((SequenceResolution::of(answer, NotKnownReason::NoFile), key))
        }
        SequenceDatabase::Absent => None,
        SequenceDatabase::Named(written) => {
            let qualifier = fold_atom(written);
            let Some(database) = schema.database_named(&qualifier) else {
                return Some(unknown_database(schema, &name));
            };
            let answer = schema.lookup_sequence(&name, DatabaseScope::In(database));
            let mut key = answer.key.clone();
            key.via = schema.lookup_via(&qualifier, database);
            let resolution = SequenceResolution::of(answer, NotKnownReason::NoFileQualifier);
            Some((resolution, key))
        }
        SequenceDatabase::Computed => Some(unknown_database(schema, &name)),
    }
}

/// A sequence of a database that the source does not give may be any sequence
/// of the name.
fn unknown_database(schema: &Schema, name: &OxablAtom) -> SequenceUse {
    let answer = schema.lookup_sequence(name, DatabaseScope::Any);
    let (candidates, truncated) = match answer.lookup {
        Lookup::One(id) => (Candidates::from_slice(&[id]), false),
        Lookup::Ambiguous {
            candidates,
            truncated,
        }
        | Lookup::NotKnown {
            candidates,
            truncated,
            ..
        } => (candidates, truncated),
        Lookup::None => (Candidates::new(), false),
    };
    let resolution = SequenceResolution::NotKnown {
        candidates,
        truncated,
        reason: NotKnownReason::UnknownSequenceDatabase,
    };
    (Some(resolution), answer.key)
}

/// What one use of a table name means.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TableResolution {
    One(TableId),
    /// The known databases give `best`, and the answer is not certain.
    Uncertain {
        best: TableId,
        reason: NotKnownReason,
    },
    /// The compiler refuses the name (425).
    Ambiguous {
        candidates: Candidates<TableId>,
        truncated: bool,
    },
    NotKnown {
        candidates: Candidates<TableId>,
        truncated: bool,
        reason: NotKnownReason,
        /// The key of the database that a later layout may add, for a
        /// qualifier that names none. It goes with the key of the entry.
        qualifier_key: Option<Box<LookupKey>>,
    },
}

/// A use of a table name: what it means, if anything does, and its key.
pub(crate) type TableUse = (Option<TableResolution>, LookupKey);

/// The use that the record name `written`, `t` or `db.t`, makes of `schema`,
/// which has two or more databases. `None` for a text that is no such name.
pub(crate) fn table_use(schema: &Schema, written: &str) -> Option<TableUse> {
    let (qualifier, table) = match written.split_once('.') {
        Some((qualifier, table)) => (Some(qualifier), table),
        None => (None, written),
    };
    if qualifier == Some("") || table.is_empty() || table.contains('.') {
        return None;
    }
    let table = fold_atom(table);
    let Some(qualifier) = qualifier.map(fold_atom) else {
        let answer = schema.lookup_table(&table, DatabaseScope::Any);
        let key = answer.key.clone();
        return Some((
            table_resolution(schema, &table, answer, NotKnownReason::NoFile),
            key,
        ));
    };
    let Some(database) = schema.database_named(&qualifier) else {
        return Some(unknown_qualifier(schema, &table, qualifier));
    };
    let answer = schema.lookup_table(&table, DatabaseScope::In(database));
    let mut key = answer.key.clone();
    key.via = schema.lookup_via(&qualifier, database);
    let resolution = table_resolution(schema, &table, answer, NotKnownReason::NoFileQualifier);
    Some((resolution, key))
}

/// The table that `written` names for sure, in a schema of two or more databases.
pub(crate) fn certain_table(schema: &Schema, written: &str) -> Option<TableId> {
    match table_use(schema, written)?.0? {
        TableResolution::One(id) => Some(id),
        TableResolution::Uncertain { .. }
        | TableResolution::Ambiguous { .. }
        | TableResolution::NotKnown { .. } => None,
    }
}

/// The use that a name built at run time makes of `schema`, which has two or
/// more databases: an exact name, `t` or `db.t`, with no abbreviation and no
/// bound buffer. `None` for a text that is no such name.
pub(crate) fn runtime_table_use(schema: &Schema, written: &str) -> Option<TableUse> {
    let (qualifier, table) = match written.split_once('.') {
        Some((qualifier, table)) => (Some(qualifier), table),
        None => (None, written),
    };
    if qualifier == Some("") || table.is_empty() || table.contains('.') {
        return None;
    }
    let table = fold_atom(table);
    let qualifier = qualifier.map(fold_atom);
    let mut database_key = None;
    if let Some(qualifier) = &qualifier {
        let Some(database) = schema.database_named(qualifier) else {
            let (mut found, mut key) = unknown_qualifier(schema, &table, qualifier.clone());
            key.kind = LookupKind::Runtime;
            if let Some(TableResolution::NotKnown {
                qualifier_key: Some(qualifier_key),
                ..
            }) = &mut found
            {
                qualifier_key.kind = LookupKind::Runtime;
            }
            return Some((found, key));
        };
        // The answer keys a qualifier as written; the key names the database.
        let logical = schema.databases().get(database.index())?.name.clone()?;
        database_key = Some((
            KeyScope::In(logical),
            schema.lookup_via(qualifier, database),
        ));
    }
    let answer = schema.lookup_runtime_table(written);
    let mut key = answer.key.clone();
    let mut reason = NotKnownReason::NoFile;
    if let Some((scope, via)) = database_key {
        (key.scope, key.via) = (scope, via);
        reason = NotKnownReason::NoFileQualifier;
    }
    Some((table_resolution(schema, &table, answer, reason), key))
}

/// Whether `written` could name a table of a schema of two or more databases:
/// a name that no database holds, with every file known, is a plain error.
pub(crate) fn could_name_a_table(schema: &Schema, written: &str) -> bool {
    table_use(schema, written).is_some_and(|(found, _)| found.is_some())
}

/// Whether an unqualified `written` is a leading part of the name of `table`.
pub(crate) fn abbreviates(schema: &Schema, written: &str, table: TableId) -> bool {
    !written.contains('.') && !schema.tables_named(&fold_atom(written)).contains(&table)
}

/// A qualifier that names no database may be an alias of any of them.
fn unknown_qualifier(schema: &Schema, table: &OxablAtom, qualifier: OxablAtom) -> TableUse {
    let key = schema.lookup_table(table, DatabaseScope::Any).key;
    let qualifier_key = LookupKey {
        scope: KeyScope::In(qualifier),
        ..key.clone()
    };
    let (candidates, truncated) = schema.table_candidates(table);
    let resolution = TableResolution::NotKnown {
        candidates,
        truncated,
        reason: NotKnownReason::UnknownQualifier,
        qualifier_key: Some(Box::new(qualifier_key)),
    };
    (Some(resolution), key)
}

/// `None` when no database holds the name and none could.
fn table_resolution(
    schema: &Schema,
    name: &OxablAtom,
    answer: TableAnswer,
    unknown: NotKnownReason,
) -> Option<TableResolution> {
    let not_known = |candidates, truncated, reason| TableResolution::NotKnown {
        candidates,
        truncated,
        reason,
        qualifier_key: None,
    };
    match answer.lookup {
        Lookup::One(best) if answer.no_file => Some(TableResolution::Uncertain {
            best,
            reason: NotKnownReason::NoFile,
        }),
        Lookup::One(id) => Some(TableResolution::One(id)),
        // Two exact names are refused whatever a database with no file holds.
        // An abbreviation may be the exact name of a table of that database.
        Lookup::Ambiguous {
            candidates,
            truncated,
        } if answer.no_file && schema.tables_named(name).len() < 2 => {
            Some(not_known(candidates, truncated, NotKnownReason::NoFile))
        }
        Lookup::Ambiguous {
            candidates,
            truncated,
        } => Some(TableResolution::Ambiguous {
            candidates,
            truncated,
        }),
        Lookup::NotKnown {
            candidates,
            truncated,
            reason,
        } => Some(not_known(candidates, truncated, reason)),
        Lookup::None => answer
            .no_file
            .then(|| not_known(Candidates::new(), false, unknown)),
    }
}

/// What the table name that asked with `key` means under `schema`, as the
/// resolve pass looks it up. `binding` is what the bound default buffers gave
/// the name, in the ids of `schema`. `None` when nothing holds the name. The
/// judge of a schema change asks this under the schema after the change.
pub fn relookup_table(
    schema: &Schema,
    key: &LookupKey,
    binding: &Binding,
) -> Option<TableResolution> {
    let written = match &key.scope {
        KeyScope::In(database) => format!("{database}.{}", key.written),
        KeyScope::Any | KeyScope::Runtime => key.written.to_string(),
    };
    if key.kind == LookupKind::Runtime {
        return runtime_table_use(schema, &written)?.0;
    }
    if key.scope == KeyScope::Any {
        let binding = holding_binding(schema, &key.written, binding);
        if let Some(bound) = bound_resolution(schema, &written, binding) {
            return Some(bound);
        }
    }
    table_use(schema, &written)?.0
}

/// The part of `binding` that holds under `schema`. An exact name of one user
/// table is no bound name (step 0 of `Bindings::lookup`), and two exact names
/// beside a binding of a longer one are not known (step 2).
fn holding_binding(schema: &Schema, name: &OxablAtom, binding: &Binding) -> Binding {
    let exact = schema.tables_named(name);
    let one_user_table = exact.len() == 1 && !exact[0].is_builtin();
    if one_user_table && !schema.a_database_has_no_file() {
        return Binding::None;
    }
    if let Binding::Bound(id) = binding
        && exact.len() > 1
        && schema
            .get_by_id(*id)
            .is_some_and(|table| table.name != *name)
    {
        return Binding::Unknown;
    }
    binding.clone()
}

/// The `db.name`, folded, of each table and sequence that the side tables and
/// the symbols of one file give, for a reader that has no schema.
#[derive(Debug, Default)]
pub struct QualifiedKeys {
    pub tables: FxHashMap<TableId, OxablAtom>,
    pub sequences: FxHashMap<SequenceId, OxablAtom>,
}

impl QualifiedKeys {
    /// Empty with one database.
    pub(crate) fn of(schema: &Schema, records: &ResolveRecords, symbols: &SymbolTable) -> Self {
        let mut keys = Self::default();
        if !schema.is_multi() {
            return keys;
        }
        let mut table = |id: TableId| {
            keys.tables
                .entry(id)
                .or_insert_with(|| schema.qualified_key(id).clone());
        };
        let records = records.databases();
        let answers = records
            .table_resolutions
            .values()
            .chain(records.operand_resolutions.values());
        for (resolution, _) in answers {
            match resolution {
                TableResolution::One(id) | TableResolution::Uncertain { best: id, .. } => {
                    table(*id);
                }
                TableResolution::Ambiguous { candidates, .. }
                | TableResolution::NotKnown { candidates, .. } => {
                    candidates.iter().for_each(|&id| table(id));
                }
            }
        }
        symbols
            .iter()
            .filter_map(|(_, symbol)| symbol.table_id)
            .for_each(&mut table);
        let mut sequence = |id: SequenceId| {
            keys.sequences
                .entry(id)
                .or_insert_with(|| schema.qualified_sequence_key(id).clone());
        };
        for (resolution, _) in records.sequence_resolutions.values() {
            match resolution {
                SequenceResolution::One(id) | SequenceResolution::Uncertain { best: id, .. } => {
                    sequence(*id);
                }
                SequenceResolution::Ambiguous { candidates, .. }
                | SequenceResolution::NotKnown { candidates, .. } => {
                    candidates.iter().for_each(|&id| sequence(id));
                }
            }
        }
        keys
    }
}

/// The side tables that the resolve pass fills beside its per-node tables.
#[derive(Debug, Default)]
pub struct ResolveRecords {
    /// [`Semantic::lookups`](crate::Semantic::lookups).
    pub lookups: Vec<SemanticLookup>,
    /// Made on the first write, so that a file of a schema of one database
    /// does not pay for the maps.
    databases: Option<Box<DatabaseRecords>>,
}

impl ResolveRecords {
    /// Empty tables when nothing was written.
    pub(crate) fn databases(&self) -> &DatabaseRecords {
        self.databases.as_deref().unwrap_or(&NO_DATABASE_RECORDS)
    }

    pub(crate) fn databases_mut(&mut self) -> &mut DatabaseRecords {
        self.databases.get_or_insert_with(Default::default)
    }
}

/// The side tables of a schema of two or more databases.
#[derive(Debug, Default)]
pub(crate) struct DatabaseRecords {
    /// [`Semantic::bindings_at`](crate::Semantic::bindings_at).
    pub(crate) binding_log: BindingLog,
    /// [`Semantic::operands_truncated`](crate::Semantic::operands_truncated).
    pub(crate) operands_truncated: bool,
    /// [`Semantic::table_resolutions`](crate::Semantic::table_resolutions).
    pub(crate) table_resolutions: FxHashMap<Span, (TableResolution, LookupKey)>,
    /// [`Semantic::operand_resolutions`](crate::Semantic::operand_resolutions).
    pub(crate) operand_resolutions: FxHashMap<Span, (TableResolution, LookupKey)>,
    /// [`Semantic::table_operands`](crate::Semantic::table_operands).
    pub(crate) table_operands: FxHashSet<Span>,
    /// [`Semantic::table_bindings`](crate::Semantic::table_bindings).
    pub(crate) table_bindings: FxHashMap<Span, oxabl_schema::Binding>,
    /// [`Semantic::sequence_resolutions`](crate::Semantic::sequence_resolutions).
    pub(crate) sequence_resolutions: FxHashMap<Span, (SequenceResolution, LookupKey)>,
    /// [`Semantic::unanswered_lookups`](crate::Semantic::unanswered_lookups).
    pub(crate) unanswered_lookups: FxHashSet<(Span, LookupKey)>,
    /// [`Semantic::field_qualifiers`](crate::Semantic::field_qualifiers).
    pub(crate) field_qualifiers: FxHashSet<OxablAtom>,
    /// [`Semantic::qualified_keys`](crate::Semantic::qualified_keys), made
    /// after the passes.
    pub(crate) qualified_keys: QualifiedKeys,
}

static NO_DATABASE_RECORDS: DatabaseRecords = DatabaseRecords {
    binding_log: BindingLog::EMPTY,
    operands_truncated: false,
    table_resolutions: FxHashMap::with_hasher(FxBuildHasher),
    operand_resolutions: FxHashMap::with_hasher(FxBuildHasher),
    table_operands: FxHashSet::with_hasher(FxBuildHasher),
    table_bindings: FxHashMap::with_hasher(FxBuildHasher),
    sequence_resolutions: FxHashMap::with_hasher(FxBuildHasher),
    unanswered_lookups: FxHashSet::with_hasher(FxBuildHasher),
    field_qualifiers: FxHashSet::with_hasher(FxBuildHasher),
    qualified_keys: QualifiedKeys {
        tables: FxHashMap::with_hasher(FxBuildHasher),
        sequences: FxHashMap::with_hasher(FxBuildHasher),
    },
};
