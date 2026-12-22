//! What a name is in a schema of two or more databases
//! (`docs/design/multi-database.md`). A schema of one database records none of
//! this.

use oxabl_ast::Span;
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{
    Candidates, DatabaseId, DatabaseScope, Lookup, LookupKey, LookupVia, NotKnownReason, Schema,
    SequenceAnswer, SequenceId, fold_atom,
};
use rustc_hash::FxHashMap;

use crate::{SemanticLookup, SequenceDatabase, SequenceOperand};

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
fn via(schema: &Schema, qualifier: &OxablAtom, database: DatabaseId) -> Option<LookupVia> {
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

/// The side tables that the resolve pass fills beside its per-node tables.
#[derive(Debug, Default)]
pub struct ResolveRecords {
    /// [`Semantic::lookups`](crate::Semantic::lookups).
    pub lookups: Vec<SemanticLookup>,
    /// [`Semantic::sequence_resolutions`](crate::Semantic::sequence_resolutions).
    pub sequence_resolutions: FxHashMap<Span, (SequenceResolution, LookupKey)>,
}
