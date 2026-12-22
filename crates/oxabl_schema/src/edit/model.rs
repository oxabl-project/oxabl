//! The edits made on a loaded model: the oracle of the property test. A text
//! edit and a model edit of the same list must give the same model.
//!
//! The values come from the parser and the loader, not from a table of the
//! attributes here: a set attribute is read as an `UPDATE` directive, a removed
//! one is the value that an `ADD` with no such attribute has, and an added
//! directive is the parser's own reading of its text.

use oxabl_ast::Span;
use oxabl_common::{FileId, FileSpan};

use super::{DfEdit, EditError, ObjectRef};
use oxabl_lexer::oxabl_atom::OxablAtom;

use crate::atom::fold_atom;
use crate::database::DatabaseId;
use crate::parser::parse_df;
use crate::patch::{ChangeAction, FieldPatch, IndexPatch, Patch, SequencePatch, TablePatch};
use crate::print::{AttrText, AttrValue, attribute_text};
use crate::schema::{Field, FieldDetails, Index, Schema, SchemaType, Sequence, Table};
use crate::tree::ObjectKind;

/// The keywords that a field keeps as text in its extras.
const EXTRA_KEYWORDS: &[&str] = &["SQL-WIDTH", "VIEW-AS", "LENGTH", "CAN-READ", "CAN-WRITE"];

/// Makes `edits` on `schema`. The objects are the ones that `schema` has
/// before any edit. The result keeps the model and drops what is not part of
/// it (the files the sources came from).
///
/// # Errors
///
/// [`EditError::NotFound`] for an object the schema does not have,
/// [`EditError::RepeatedKeyword`] for a set of a keyword that may repeat, and
/// [`EditError::InvalidAttribute`] for an attribute that does not read.
pub fn apply_model(schema: &mut Schema, edits: &[DfEdit]) -> Result<(), EditError> {
    let mut model = Model {
        tables: schema.tables().map(|(_, table)| table.clone()).collect(),
        sequences: schema.sequences().cloned().collect(),
    };
    for object in edits.iter().flat_map(objects_of) {
        model.find(object)?;
    }
    let mut additions = Vec::new();
    for (seq, edit) in edits.iter().enumerate() {
        match edit {
            DfEdit::SetAttribute { object, attribute } => model.set(object, attribute)?,
            DfEdit::RemoveAttribute { object, keyword } => model.reset(object, keyword)?,
            DfEdit::AddDirective { after, directive } => {
                let anchor = after.as_ref().map(|a| model.position(a)).transpose()?;
                additions.push((seq, anchor, directive));
            }
            DfEdit::RemoveDirective { .. } | DfEdit::Rename { .. } => {}
        }
    }
    model.insert(&additions);
    for edit in edits {
        if let DfEdit::RemoveDirective { object } = edit {
            model.remove(object)?;
        }
    }
    // Every rename names its object as it was before the renames, so the
    // objects are found before the first name changes.
    let mut renames = Vec::new();
    for edit in edits {
        if let DfEdit::Rename { object, new_name } = edit {
            renames.push((model.find(object)?, new_name));
        }
    }
    for (at, new_name) in renames {
        model.rename(at, new_name);
    }
    for table in &mut model.tables {
        table.settle_primary();
    }
    *schema = model.build(schema);
    Ok(())
}

/// The objects that an edit names.
fn objects_of(edit: &DfEdit) -> Vec<&ObjectRef> {
    match edit {
        DfEdit::SetAttribute { object, .. }
        | DfEdit::RemoveAttribute { object, .. }
        | DfEdit::RemoveDirective { object }
        | DfEdit::Rename { object, .. } => vec![object],
        DfEdit::AddDirective { after, .. } => after.iter().collect(),
    }
}

/// An object that a directive text adds, and where its directive goes.
struct Added<T> {
    /// The place of the directive that it follows; `u32::MAX` for the end.
    anchor: u32,
    /// The index of the edit, which orders the objects of one anchor.
    seq: usize,
    item: T,
}

/// Puts each added item in `list`, which is in file order, after the items
/// that `start` places at or before its anchor.
fn splice<T>(list: &mut Vec<T>, adds: Vec<Added<T>>, start: impl Fn(&T) -> u32) {
    let mut keyed: Vec<((usize, u32, usize), T)> = adds
        .into_iter()
        .map(|add| {
            let before = list
                .iter()
                .take_while(|item| start(item) <= add.anchor)
                .count();
            ((before, add.anchor, add.seq), add.item)
        })
        .collect();
    keyed.sort_by_key(|(order, _)| *order);
    let mut adds = keyed.into_iter().peekable();
    for (at, item) in std::mem::take(list).into_iter().enumerate() {
        while let Some((_, added)) = adds.next_if(|((before, _, _), _)| *before <= at) {
            list.push(added);
        }
        list.push(item);
    }
    list.extend(adds.map(|(_, item)| item));
}

struct Model {
    tables: Vec<Table>,
    sequences: Vec<Sequence>,
}

/// Where an object is, by position.
#[derive(Debug, Clone, Copy)]
enum At {
    Table(usize),
    Field(usize, usize),
    Index(usize, usize),
    Sequence(usize),
}

fn zero() -> FileSpan {
    FileSpan {
        file: FileId::UNKNOWN,
        span: Span { start: 0, end: 0 },
    }
}

fn is(name: &str, other: &str) -> bool {
    name.eq_ignore_ascii_case(other)
}

impl Model {
    fn table_at(&self, name: &str) -> Option<usize> {
        self.tables.iter().position(|t| is(&t.display_name, name))
    }

    fn find(&self, object: &ObjectRef) -> Result<At, EditError> {
        let not_found = || EditError::NotFound(object.clone());
        match object.kind {
            ObjectKind::Table => self.table_at(&object.name).map(At::Table),
            ObjectKind::Sequence => self
                .sequences
                .iter()
                .position(|s| is(&s.display_name, &object.name))
                .map(At::Sequence),
            ObjectKind::Field | ObjectKind::Index => {
                let table = self.table_at(object.table.as_deref().ok_or_else(not_found)?);
                table.and_then(|t| {
                    let table = &self.tables[t];
                    if object.kind == ObjectKind::Field {
                        let f = table
                            .fields
                            .iter()
                            .position(|f| is(&f.display_name, &object.name));
                        f.map(|f| At::Field(t, f))
                    } else {
                        let i = table
                            .indexes
                            .iter()
                            .position(|i| is(&i.display_name, &object.name));
                        i.map(|i| At::Index(t, i))
                    }
                })
            }
            ObjectKind::Database | ObjectKind::Constraint | ObjectKind::Unknown => None,
        }
        .ok_or_else(not_found)
    }

    /// The place of the directive of `object` in file order: its `source`.
    fn position(&self, object: &ObjectRef) -> Result<u32, EditError> {
        Ok(match self.find(object)? {
            At::Table(t) => self.tables[t].source.span.start,
            At::Field(t, f) => self.tables[t].fields[f].source.span.start,
            At::Index(t, i) => self.tables[t].indexes[i].source.span.start,
            At::Sequence(s) => self.sequences[s].source.span.start,
        })
    }

    fn set(&mut self, object: &ObjectRef, attribute: &AttrText) -> Result<(), EditError> {
        let invalid = || EditError::InvalidAttribute(attribute.keyword.clone());
        if is_repeating(&attribute.keyword) {
            return Err(EditError::RepeatedKeyword(attribute.keyword.clone()));
        }
        let line = match &attribute.value {
            Some(value) => format!("{} {value}", attribute.keyword),
            None => attribute.keyword.clone(),
        };
        let patch = update_patch(object.kind, &line).ok_or_else(invalid)?;
        self.apply(self.find(object)?, &patch);
        Ok(())
    }

    fn apply(&mut self, at: At, patch: &Patch) {
        match (at, patch) {
            (At::Table(t), Patch::Table(p)) => p.apply_to(&mut self.tables[t]),
            (At::Field(t, f), Patch::Field(p)) => p.apply_to(&mut self.tables[t].fields[f]),
            (At::Index(t, i), Patch::Index(p)) => p.apply_to(&mut self.tables[t].indexes[i]),
            (At::Sequence(s), Patch::Sequence(p)) => p.apply_to(&mut self.sequences[s]),
            _ => {}
        }
    }

    /// Gives the attribute the value that an object with none has. An attribute
    /// that the grammar does not know is an extra of a field.
    fn reset(&mut self, object: &ObjectRef, keyword: &str) -> Result<(), EditError> {
        let at = self.find(object)?;
        if let At::Field(t, f) = at {
            let key = fold_atom(keyword);
            self.tables[t].fields[f]
                .extras
                .retain(|(known, _)| *known != key);
        }
        match (at, keyword.to_ascii_uppercase().as_str()) {
            (At::Table(t), "TABLE-TRIGGER") => self.tables[t].triggers.clear(),
            (At::Index(t, i), "INDEX-FIELD") => self.tables[t].indexes[i].fields.clear(),
            (At::Field(t, f), "FIELD-TRIGGER") => {
                let field = &mut self.tables[t].fields[f];
                if let Some(details) = field.details.as_mut() {
                    details.triggers.clear();
                    if **details == FieldDetails::default() {
                        field.details = None;
                    }
                }
            }
            (At::Field(_, _), word) if EXTRA_KEYWORDS.contains(&word) => {}
            _ => {
                // An attribute that the model does not keep has no value to
                // give back, and no patch.
                if let Some(set) = update_patch(object.kind, &dummy_line(object.kind, keyword)) {
                    self.apply(at, &defaults(set));
                }
            }
        }
        Ok(())
    }

    /// Adds the objects of each directive text. An object goes in the place
    /// that its directive has in the file: after every object of its list whose
    /// directive is at or before the anchor, and after the objects that an
    /// earlier edit added at the same anchor.
    fn insert(&mut self, additions: &[(usize, Option<u32>, &String)]) {
        let mut tables: Vec<Added<Table>> = Vec::new();
        let mut sequences: Vec<Added<Sequence>> = Vec::new();
        let mut fields: Vec<(OxablAtom, Added<Field>)> = Vec::new();
        let mut indexes: Vec<(OxablAtom, Added<Index>)> = Vec::new();
        for &(seq, anchor, text) in additions {
            let anchor = anchor.unwrap_or(u32::MAX);
            let outcome = parse_df(text, FileId::UNKNOWN);
            let mut fresh = outcome.tables;
            for pending in outcome.fields {
                match fresh.iter_mut().find(|t| t.name == pending.table) {
                    Some(table) => table.fields.push(pending.field),
                    None => fields.push((
                        pending.table,
                        Added {
                            anchor,
                            seq,
                            item: pending.field,
                        },
                    )),
                }
            }
            for pending in outcome.indexes {
                match fresh.iter_mut().find(|t| t.name == pending.table) {
                    Some(table) => table.indexes.push(pending.index),
                    None => indexes.push((
                        pending.table,
                        Added {
                            anchor,
                            seq,
                            item: pending.index,
                        },
                    )),
                }
            }
            tables.extend(fresh.into_iter().map(|item| Added { anchor, seq, item }));
            sequences.extend(
                outcome
                    .sequences
                    .into_iter()
                    .map(|item| Added { anchor, seq, item }),
            );
        }
        for table in &mut self.tables {
            let (mine, rest): (Vec<_>, Vec<_>) = fields
                .into_iter()
                .partition(|(name, _)| *name == table.name);
            fields = rest;
            splice(
                &mut table.fields,
                mine.into_iter().map(|(_, a)| a).collect(),
                |f| f.source.span.start,
            );
            let (mine, rest): (Vec<_>, Vec<_>) = indexes
                .into_iter()
                .partition(|(name, _)| *name == table.name);
            indexes = rest;
            splice(
                &mut table.indexes,
                mine.into_iter().map(|(_, a)| a).collect(),
                |i| i.source.span.start,
            );
        }
        splice(&mut self.tables, tables, |t| t.source.span.start);
        splice(&mut self.sequences, sequences, |s| s.source.span.start);
    }

    fn remove(&mut self, object: &ObjectRef) -> Result<(), EditError> {
        match self.find(object)? {
            At::Table(t) => {
                self.tables.remove(t);
            }
            At::Field(t, f) => {
                self.tables[t].fields.remove(f);
            }
            At::Index(t, i) => {
                self.tables[t].indexes.remove(i);
            }
            At::Sequence(s) => {
                self.sequences.remove(s);
            }
        }
        Ok(())
    }

    fn rename(&mut self, at: At, to: &str) {
        match at {
            At::Table(t) => {
                let table = &mut self.tables[t];
                table.name = fold_atom(to);
                table.display_name = to.to_string();
            }
            At::Field(t, f) => {
                let table = &mut self.tables[t];
                let old = table.fields[f].name.clone();
                table.fields[f].name = fold_atom(to);
                table.fields[f].display_name = to.to_string();
                for index in &mut table.indexes {
                    for field in index.fields.iter_mut().filter(|field| field.name == old) {
                        field.name = fold_atom(to);
                        field.display_name = to.to_string();
                    }
                }
            }
            At::Index(t, i) => {
                let index = &mut self.tables[t].indexes[i];
                index.name = fold_atom(to);
                index.display_name = to.to_string();
            }
            At::Sequence(s) => {
                let sequence = &mut self.sequences[s];
                sequence.name = fold_atom(to);
                sequence.display_name = to.to_string();
            }
        }
    }

    fn build(self, old: &Schema) -> Schema {
        let mut schema = Schema::empty();
        for table in self.tables {
            schema.insert_table(table);
        }
        for sequence in self.sequences {
            schema.insert_sequence(sequence);
        }
        if old.metaschema_enabled() {
            schema.enable_metaschema();
        }
        if !schema.is_empty() {
            schema.bump_revision();
        }
        schema
    }
}

fn is_repeating(keyword: &str) -> bool {
    ["INDEX-FIELD", "TABLE-TRIGGER", "FIELD-TRIGGER"]
        .iter()
        .any(|known| is(known, keyword))
}

/// The `UPDATE` directive that sets the attribute `line` of an object, read
/// as the loader reads it.
fn update_patch(kind: ObjectKind, line: &str) -> Option<Patch> {
    let header = match kind {
        ObjectKind::Table => "UPDATE TABLE \"x\"",
        ObjectKind::Field => "UPDATE FIELD \"x\" OF \"t\"",
        ObjectKind::Index => "UPDATE INDEX \"x\" ON \"t\"",
        ObjectKind::Sequence => "UPDATE SEQUENCE \"x\"",
        _ => return None,
    };
    let outcome = parse_df(&format!("{header}\n  {line}\n"), FileId::UNKNOWN);
    if !outcome.diagnostics.is_empty() {
        return None;
    }
    match outcome.changes.into_iter().next()?.action {
        ChangeAction::Update(patch) => Some(patch),
        _ => None,
    }
}

/// An attribute line of `keyword` with a value of the kind it takes.
fn dummy_line(kind: ObjectKind, keyword: &str) -> String {
    let values = [
        AttrValue::Flag(true),
        AttrValue::Text("x"),
        AttrValue::Integer(1),
    ];
    let text = values
        .iter()
        .find_map(|value| attribute_text(kind, keyword, value));
    match text {
        Some(AttrText {
            keyword,
            value: Some(value),
        }) => format!("{keyword} {value}"),
        Some(AttrText {
            keyword,
            value: None,
        }) => keyword,
        None => keyword.to_string(),
    }
}

/// The same patch with the values of an object that sets no attribute.
fn defaults(patch: Patch) -> Patch {
    match patch {
        Patch::Table(p) => Patch::Table(Box::new(TablePatch {
            table: Table::new("x", zero()),
            set: p.set,
            deleted_triggers: Vec::new(),
        })),
        Patch::Field(p) => Patch::Field(Box::new(FieldPatch {
            field: Field::new("x", SchemaType::Integer, zero()),
            set: p.set,
            deleted_triggers: Vec::new(),
        })),
        Patch::Index(p) => Patch::Index(IndexPatch {
            index: Index::new("x", zero()),
            set: p.set,
        }),
        Patch::Sequence(p) => Patch::Sequence(SequencePatch {
            sequence: Sequence {
                name: fold_atom("x"),
                display_name: "x".to_string(),
                initial: None,
                increment: None,
                min_val: None,
                max_val: None,
                cycle_on_limit: false,
                database: DatabaseId::FIRST,
                source: zero(),
            },
            set: p.set,
        }),
    }
}
