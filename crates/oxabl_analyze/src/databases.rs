//! What a dump adds for a schema of two or more databases.

use oxabl_ast::Span;
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::NotKnownReason;
use oxabl_semantic::{Semantic, SequenceResolution, Symbol, SymbolKind, TableResolution};
use serde::Serialize;
use serde_json::{Value, json};

/// What one written name of a table or a sequence means.
#[derive(Serialize)]
struct DatabaseResolutionRow {
    start: u32,
    end: u32,
    r#use: &'static str,
    answer: &'static str,
    /// Each `db.name`: one, or the candidates.
    targets: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    reason: Option<&'static str>,
    /// Whether `targets` is not the whole list of candidates.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    truncated: bool,
}

struct Answer<'a> {
    answer: &'static str,
    targets: Vec<&'a OxablAtom>,
    reason: Option<NotKnownReason>,
    truncated: bool,
}

fn row(span: Span, r#use: &'static str, answer: Answer<'_>) -> DatabaseResolutionRow {
    DatabaseResolutionRow {
        start: span.start,
        end: span.end,
        r#use,
        answer: answer.answer,
        targets: answer.targets.iter().map(|key| key.to_string()).collect(),
        reason: answer.reason.map(reason_str),
        truncated: answer.truncated,
    }
}

fn table_answer<'a>(sem: &'a Semantic, resolution: &TableResolution) -> Answer<'a> {
    let keys = &sem.qualified_keys().tables;
    let (answer, ids, reason, truncated) = match resolution {
        TableResolution::One(id) => ("one", std::slice::from_ref(id), None, false),
        TableResolution::Uncertain { best, reason } => (
            "uncertain",
            std::slice::from_ref(best),
            Some(*reason),
            false,
        ),
        TableResolution::Ambiguous {
            candidates,
            truncated,
        } => ("ambiguous", &candidates[..], None, *truncated),
        TableResolution::NotKnown {
            candidates,
            truncated,
            reason,
            ..
        } => ("not_known", &candidates[..], Some(*reason), *truncated),
    };
    Answer {
        answer,
        targets: ids.iter().filter_map(|id| keys.get(id)).collect(),
        reason,
        truncated,
    }
}

fn sequence_answer<'a>(sem: &'a Semantic, resolution: &SequenceResolution) -> Answer<'a> {
    let keys = &sem.qualified_keys().sequences;
    let (answer, ids, reason, truncated) = match resolution {
        SequenceResolution::One(id) => ("one", std::slice::from_ref(id), None, false),
        SequenceResolution::Uncertain { best, reason } => (
            "uncertain",
            std::slice::from_ref(best),
            Some(*reason),
            false,
        ),
        SequenceResolution::Ambiguous {
            candidates,
            truncated,
        } => ("ambiguous", &candidates[..], None, *truncated),
        SequenceResolution::NotKnown {
            candidates,
            truncated,
            reason,
        } => ("not_known", &candidates[..], Some(*reason), *truncated),
    };
    Answer {
        answer,
        targets: ids.iter().filter_map(|id| keys.get(id)).collect(),
        reason,
        truncated,
    }
}

fn reason_str(reason: NotKnownReason) -> &'static str {
    match reason {
        NotKnownReason::UnknownQualifier => "unknown_qualifier",
        NotKnownReason::NoFileQualifier => "no_file_qualifier",
        NotKnownReason::NoFile => "no_file",
        NotKnownReason::Binding => "binding",
        NotKnownReason::Fragment => "fragment",
        NotKnownReason::UnreadBase => "unread_base",
        NotKnownReason::MetaschemaAbbreviation => "metaschema_abbreviation",
        NotKnownReason::TooManyCandidates => "too_many_candidates",
        NotKnownReason::FieldPositionAbbreviation => "field_position_abbreviation",
        NotKnownReason::UnknownSequenceDatabase => "unknown_sequence_database",
    }
}

/// Add `database_resolutions` to `dump`, when the file has an answer of a
/// schema of two or more databases.
pub(crate) fn add_database_resolutions(dump: &mut Value, sem: &Semantic) {
    let tables = sem
        .table_resolutions()
        .iter()
        .map(|(span, (found, _))| row(*span, "table", table_answer(sem, found)));
    let operands = sem
        .operand_resolutions()
        .iter()
        .map(|(span, (found, _))| row(*span, "operand", table_answer(sem, found)));
    let sequences = sem
        .sequence_resolutions()
        .iter()
        .map(|(span, (found, _))| row(*span, "sequence", sequence_answer(sem, found)));
    let mut rows: Vec<DatabaseResolutionRow> = tables.chain(operands).chain(sequences).collect();
    if rows.is_empty() {
        return;
    }
    rows.sort_unstable_by_key(|row| (row.start, row.end, row.r#use));
    dump["database_resolutions"] = json!(rows);
}

/// The logical name of the database of a schema buffer or sequence.
pub(crate) fn symbol_database(sem: &Semantic, symbol: &Symbol) -> Option<String> {
    let keys = &sem.qualified_keys();
    let key = match symbol.kind {
        SymbolKind::Buffer => keys.tables.get(&symbol.table_id?)?,
        SymbolKind::Sequence => {
            // A sequence symbol is at the first use of its sequence.
            let span = Span {
                start: symbol.name_span.start,
                end: symbol.name_span.end,
            };
            match sem.sequence_resolutions().get(&span)? {
                (SequenceResolution::One(id), _) => keys.sequences.get(id)?,
                _ => return None,
            }
        }
        _ => return None,
    };
    let (database, _) = key.split_once('.')?;
    Some(database.to_string())
}
