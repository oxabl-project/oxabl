//! What a name is in a schema of two or more databases
//! (`docs/design/multi-database.md`). A schema of one database records none of
//! this.

use oxabl_ast::Span;
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{
    Candidates, DatabaseId, DatabaseScope, KeyScope, Lookup, LookupKey, LookupKind, LookupVia,
    NotKnownReason, Schema, SequenceAnswer, SequenceId, TableAnswer, TableId, fold_atom,
};
use rustc_hash::{FxHashMap, FxHashSet};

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
            key.via = via(schema, &qualifier, database);
            let resolution = SequenceResolution::of(answer, NotKnownReason::NoFileQualifier);
            Some((resolution, key))
        }
        SequenceDatabase::Computed => Some(unknown_database(schema, &name)),
    }
}

/// How `qualifier`, which names `database`, differs from its logical name.
pub(crate) fn via(
    schema: &Schema,
    qualifier: &OxablAtom,
    database: DatabaseId,
) -> Option<LookupVia> {
    let logical = schema.databases().get(database.index())?.name.as_ref();
    if logical == Some(qualifier) {
        None
    } else if qualifier.as_str() == "dictdb" {
        Some(LookupVia::DictDb)
    } else {
        Some(LookupVia::Alias)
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
    key.via = via(schema, &qualifier, database);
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
        database_key = Some((KeyScope::In(logical), via(schema, qualifier, database)));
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
    /// [`Semantic::operands_truncated`](crate::Semantic::operands_truncated).
    pub operands_truncated: bool,
    /// [`Semantic::lookups`](crate::Semantic::lookups).
    pub lookups: Vec<SemanticLookup>,
    /// [`Semantic::table_resolutions`](crate::Semantic::table_resolutions).
    pub table_resolutions: FxHashMap<Span, (TableResolution, LookupKey)>,
    /// [`Semantic::operand_resolutions`](crate::Semantic::operand_resolutions).
    pub operand_resolutions: FxHashMap<Span, (TableResolution, LookupKey)>,
    /// [`Semantic::table_bindings`](crate::Semantic::table_bindings).
    pub table_bindings: FxHashMap<Span, oxabl_schema::Binding>,
    /// [`Semantic::sequence_resolutions`](crate::Semantic::sequence_resolutions).
    pub sequence_resolutions: FxHashMap<Span, (SequenceResolution, LookupKey)>,
    /// [`Semantic::unanswered_lookups`](crate::Semantic::unanswered_lookups).
    pub unanswered_lookups: FxHashSet<(Span, LookupKey)>,
    /// [`Semantic::field_qualifiers`](crate::Semantic::field_qualifiers).
    pub field_qualifiers: FxHashSet<OxablAtom>,
}
