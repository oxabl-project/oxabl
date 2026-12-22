//! A two-part name `x.y` where a field may stand, in a schema of two or more
//! databases: the record `y` of the database `x`, or the field `y` of the
//! record `x`.

use oxabl_ast::{Identifier, NodeId, Span};
use oxabl_schema::{
    DatabaseScope, KeyScope, Lookup, LookupKind, NotKnownReason, TableId, fold_atom,
};

use super::{AccessMode, MultiTable, ResolveWalker};
use crate::database_names::{TableResolution, table_use};
use crate::{NamespaceId, Resolution, ScopeId, SiteTarget};

/// What a database named `x` makes of `x.y`.
pub(super) enum FieldPosition {
    /// The record `y` of the database, with its table when one is certain.
    Record(Option<TableId>),
    /// No record of the database: a field of the record `x`, if there is one.
    Field { no_file: bool },
    /// `x` names no database.
    NoDatabase,
}

impl ResolveWalker<'_> {
    /// Step 1 of the order: `x` is a database and `y` a table of it.
    pub(super) fn field_position_database(
        &mut self,
        x: &str,
        y: &str,
        span: Span,
        scope: ScopeId,
    ) -> FieldPosition {
        let schema = self.ctx.schema;
        let qualifier = fold_atom(x);
        let Some(database) = schema.database_named(&qualifier) else {
            return FieldPosition::NoDatabase;
        };
        let name = fold_atom(y);
        let answer = schema.lookup_table(&name, DatabaseScope::In(database));
        let abbreviates_many =
            matches!(answer.lookup, Lookup::None) && schema.abbreviates_many(&name, database);
        if !matches!(answer.lookup, Lookup::None) {
            let written = format!("{x}.{y}");
            return match self.multi_table_as(&written, span, LookupKind::FieldPosition) {
                MultiTable::One(id) => FieldPosition::Record(Some(id)),
                MultiTable::NotKnown => FieldPosition::Record(None),
                MultiTable::Absent => FieldPosition::Field { no_file: false },
            };
        }
        let mut key = answer.key;
        key.kind = LookupKind::FieldPosition;
        key.via = schema.lookup_via(&qualifier, database);
        if abbreviates_many {
            let (mut candidates, truncated) = schema.table_candidates(&name);
            candidates.retain(|id| schema.database_of(*id) == database);
            let resolution = TableResolution::NotKnown {
                candidates,
                truncated,
                reason: NotKnownReason::FieldPositionAbbreviation,
                qualifier_key: None,
            };
            // The field reading looks `x` up, so it has its own key.
            if !self.is_local_name(x, scope) {
                let x_span = Span {
                    start: span.start,
                    end: span.start + super::byte_count(x.len()),
                };
                self.multi_table(x, x_span);
            }
            self.record_not_known(&format!("{x}.{y}"), span, resolution, key);
            return FieldPosition::Record(None);
        }
        if answer.no_file {
            let resolution = TableResolution::NotKnown {
                candidates: Default::default(),
                truncated: false,
                reason: NotKnownReason::NoFile,
                qualifier_key: None,
            };
            self.records()
                .table_resolutions
                .insert(span, (resolution, key));
        } else {
            self.records().unanswered_lookups.insert((span, key));
        }
        FieldPosition::Field {
            no_file: answer.no_file,
        }
    }

    /// The record `x.y` as the expression `expr_id`.
    pub(super) fn take_database_record(
        &mut self,
        (db_node, db): (NodeId, &Identifier),
        (expr_id, table): (NodeId, &Identifier),
        found: Option<TableId>,
    ) {
        let database = (db_node, self.atom_of(db));
        let table_atom = self.atom_of(table);
        let Some(id) = found else {
            self.suppress([database, (expr_id, table_atom)]);
            return;
        };
        self.suppress([database]);
        let record = self.synth_table_buffer_symbol(id, &table_atom, table);
        self.references
            .insert(expr_id, Resolution::Resolved(record));
        self.note_site_as(table.span, SiteTarget::Symbol(record), AccessMode::Read);
        self.bump_count(record, AccessMode::Read);
    }

    /// Whether `x` names no database, and no table of one that oxabl knows.
    pub(super) fn names_no_record(&self, x: &str) -> bool {
        let schema = self.ctx.schema;
        if schema.database_named(&fold_atom(x)).is_some() {
            return false;
        }
        match table_use(schema, x).and_then(|(found, _)| found) {
            None => true,
            Some(TableResolution::NotKnown { candidates, .. }) => candidates.is_empty(),
            Some(_) => false,
        }
    }

    /// Whether a member or another name follows `span`: the name is a part of a
    /// longer chain, such as a package path, and no field position.
    pub(super) fn is_chain_link(&self, span: Span) -> bool {
        let rest = self.ctx.source.get(span.end as usize..).unwrap_or_default();
        let mut rest = rest.chars();
        matches!(rest.next(), Some('.' | ':'))
            && rest.next().is_some_and(|c| c.is_alphabetic() || c == '_')
    }

    /// `x.y` where `x` names no database and no record: `x` may be an alias
    /// that the configuration does not declare. `false` when no value of such
    /// an alias could make the name compile, so the finding stays.
    pub(super) fn read_unknown_qualifier(&mut self, x: &str, y: &str, span: Span) -> bool {
        let schema = self.ctx.schema;
        let name = fold_atom(y);
        if !schema.table_candidates(&name).0.is_empty() || schema.a_database_has_no_file() {
            let written = format!("{x}.{y}");
            self.multi_table_as(&written, span, LookupKind::FieldPosition);
            return true;
        }
        let mut key = schema.lookup_table(&name, DatabaseScope::Any).key;
        key.kind = LookupKind::FieldPosition;
        let mut in_qualifier = key.clone();
        in_qualifier.scope = KeyScope::In(fold_atom(x));
        let records = self.records();
        records.unanswered_lookups.insert((span, key));
        records.unanswered_lookups.insert((span, in_qualifier));
        false
    }

    /// Settle `x.y` in the `LIKE` of a variable. `true` when it is a record.
    pub(super) fn like_field_position(
        &mut self,
        written: &str,
        span: Span,
        scope: ScopeId,
    ) -> bool {
        let Some((x, y)) = written.split_once('.').filter(|(_, y)| !y.contains('.')) else {
            return false;
        };
        match self.field_position_database(x, y, span, scope) {
            FieldPosition::Record(_) => {
                self.schema_default_buffer_named(written, span, AccessMode::Read);
                true
            }
            FieldPosition::Field { .. } => false,
            FieldPosition::NoDatabase => {
                let records = [NamespaceId::Buffers, NamespaceId::Tables];
                if self.lookup_name(x, scope, &records).is_some() || !self.names_no_record(x) {
                    self.records().field_qualifiers.insert(fold_atom(x));
                } else {
                    self.read_unknown_qualifier(x, y, span);
                }
                false
            }
        }
    }

    /// What the field reading of `x.y` leaves, when `x` is a database: the
    /// qualifier is known, and a database with no file may have the record.
    pub(super) fn settle_database_field(
        &mut self,
        qualifier: NodeId,
        expr_id: NodeId,
        no_file: bool,
    ) {
        if no_file {
            self.soften_unresolved_to_external(expr_id);
        }
        self.soften_unresolved_to_external(qualifier);
    }

    /// Keep `x` of `x.y` when it names a record.
    pub(super) fn note_field_qualifier(&mut self, x: &str, x_span: Span, qualifier: NodeId) {
        let is_record = matches!(
            self.references.get(qualifier),
            Some(Resolution::Resolved(symbol)) if self.is_record(*symbol)
        ) || self.lazy.as_ref().is_some_and(|lazy| {
            lazy.records
                .databases()
                .table_resolutions
                .contains_key(&x_span)
        });
        if is_record {
            self.records().field_qualifiers.insert(fold_atom(x));
        }
    }
}
