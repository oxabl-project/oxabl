//! Join items: the condition that joins two records after `WHERE`, and the
//! `OF` phrase after a record name (`docs/design/completion.md`, "Joins").
//!
//! Both come from the relations between the tables of the schema
//! ([`CompletionRequest::relations`](super::CompletionRequest::relations)) and
//! from the unique keys that the compiler's own `OF` rule reads. Neither one
//! asks the schema for more than the two tables of a pair, so the work does
//! not grow with the schema.

use std::cmp::Reverse;

use oxabl_lexer::Token;
use oxabl_schema::{EffectiveTable, TableId, of_join_fields};
use oxabl_semantic::{NamespaceId, RecordSource};

use super::rank::{fit, nearness};
use super::records::{Record, statement_records};
use super::{Candidate, Engine, ItemData, ItemKind, base};
use crate::relations::{Evidence, Relation, RelationState};

/// The most join items one request gives.
pub(super) const MAX_JOIN_ITEMS: usize = 10;

/// The records that a window names, in order, with the schema table of each.
/// A temp-table, or a name oxabl cannot place, is not among them.
type Named = Vec<(String, TableId)>;

impl Engine<'_, '_, '_, '_> {
    /// The tables of the records the statement of `window` names, in order.
    fn statement_tables(&self, window: &[&Token]) -> Named {
        statement_records(self.request.text, window)
            .into_iter()
            .filter_map(|name| match self.record_named(name)? {
                Record::Table(id) => Some((name.to_string(), id)),
                Record::TempTable(_) => None,
            })
            .collect()
    }

    /// The schema tables of the buffers bound where the cursor is, by the name
    /// the file writes.
    fn buffers_in_reach(&self) -> Named {
        let Some((base, mapped)) = self.based() else {
            return Vec::new();
        };
        let semantic = &base.navigation.model.semantic;
        let tree = &semantic.scope_tree;
        let symbols = &semantic.symbols;
        let text = &base.navigation.expanded.text;
        let mut out = Named::new();
        for place in &mapped.places {
            for id in tree.ancestors(base::scope_at(base, *place)) {
                let buffers = tree.get(id).bindings.get(NamespaceId::Buffers);
                for (_, sym) in buffers.into_iter().flat_map(|map| map.iter()) {
                    let Some(RecordSource::Schema(table)) = symbols.record_source(sym) else {
                        continue;
                    };
                    let symbol = symbols.get(sym);
                    let folded: &str = symbol.name.as_ref();
                    let span = symbol.name_span;
                    let written = text
                        .get(span.start as usize..span.end as usize)
                        .filter(|word| word.eq_ignore_ascii_case(folded))
                        .map_or_else(|| folded.to_string(), str::to_string);
                    if !out
                        .iter()
                        .any(|(known, _)| known.eq_ignore_ascii_case(&written))
                    {
                        out.push((written, table));
                    }
                }
            }
        }
        out
    }

    /// The records the phrase of the last name of `window` can join with: the
    /// other records of the statement, then the buffers the cursor reaches.
    /// `None` when the statement names no record or the last is not a table.
    fn join_partners(&self, window: &[&Token]) -> Option<((String, TableId), Named)> {
        let named = self.statement_tables(window);
        let last_name = *statement_records(self.request.text, window).last()?;
        let (name, table) = named.last().filter(|(name, _)| name == last_name)?.clone();
        let mut partners = Named::new();
        for (other, id) in named.into_iter().chain(self.buffers_in_reach()) {
            let distinct = !other.eq_ignore_ascii_case(&name)
                && !partners
                    .iter()
                    .any(|(known, _)| known.eq_ignore_ascii_case(&other));
            if distinct {
                partners.push((other, id));
            }
        }
        Some(((name, table), partners))
    }

    /// The conditions that join the record of the `WHERE` before the cursor
    /// with another record, one for each relation, the most confident first.
    pub(super) fn join_items(&self, window: &[&Token]) -> Vec<Candidate> {
        let (Some(relations), Some((own, partners))) =
            (self.request.relations, self.join_partners(window))
        else {
            return Vec::new();
        };
        let schema = self.schema();
        let Some(own_table) = schema.get_by_id(own.1) else {
            return Vec::new();
        };
        let mut found: Vec<(u16, String, String)> = Vec::new();
        for (partner, id) in &partners {
            let Some(other_table) = schema.get_by_id(*id) else {
                continue;
            };
            for relation in relations.between(&own_table.display_name, &other_table.display_name) {
                if relation.state == RelationState::Rejected || relation.confidence == 0 {
                    continue;
                }
                for own_is_from in [true, false] {
                    let from = if own_is_from {
                        own_table.display_name.as_str()
                    } else {
                        other_table.display_name.as_str()
                    };
                    if !relation.from.eq_ignore_ascii_case(from) {
                        continue;
                    }
                    let to = if own_is_from {
                        &other_table.display_name
                    } else {
                        &own_table.display_name
                    };
                    if !relation.to.eq_ignore_ascii_case(to) {
                        continue;
                    }
                    found.push((
                        relation.confidence,
                        condition(relation, &own.0, partner, own_is_from),
                        relation_detail(relation),
                    ));
                }
            }
        }
        found.sort_by(|a, b| (Reverse(a.0), &a.1).cmp(&(Reverse(b.0), &b.1)));
        found.dedup_by(|a, b| a.1 == b.1);
        found
            .into_iter()
            .take(MAX_JOIN_ITEMS)
            .enumerate()
            // The place in the list is the nearness: the order of the
            // confidence survives the sort of the whole answer.
            .map(|(place, (_, label, detail))| Candidate {
                insert: label.clone(),
                label,
                kind: ItemKind::Snippet,
                detail: Some(detail),
                snippet: false,
                data: ItemData::None,
                fit: fit::JOIN,
                nearness: nearness::SCOPE.saturating_add(u8::try_from(place).unwrap_or(u8::MAX)),
            })
            .collect()
    }

    /// `OF other` for each record that the record just named joins with
    /// through the `OF` rule of the compiler: one unique key that the other
    /// table has the fields of. Ranked by the relation, when one is known. A
    /// relation that the person rejected hides its item. `None` when there is
    /// no item.
    pub(super) fn of_items(&self, window: &[&Token]) -> Option<(Vec<Candidate>, bool)> {
        let (own, partners) = self.join_partners(window)?;
        let schema = self.schema();
        let own_table = schema.get_by_id(own.1)?;
        let own_fields = EffectiveTable::from_schema(own_table);
        let mut items = Vec::new();
        for (partner, id) in &partners {
            let Some(other_table) = schema.get_by_id(*id) else {
                continue;
            };
            let Some(key) = of_join_fields(&own_fields, &EffectiveTable::from_schema(other_table))
            else {
                continue;
            };
            let known: Vec<&Relation> = self
                .request
                .relations
                .map(|relations| {
                    relations
                        .between(&own_table.display_name, &other_table.display_name)
                        .collect()
                })
                .unwrap_or_default();
            if known.iter().any(|relation| rejects(relation, &key)) {
                continue;
            }
            let best = known
                .iter()
                .filter(|relation| relation.state != RelationState::Rejected)
                .max_by_key(|relation| relation.confidence);
            let mut detail = format!("join on {}", key.join(", "));
            if let Some(relation) = best {
                detail = format!("{detail}; {}", relation_detail(relation));
            }
            let label = format!("{} {partner}", self.case.apply("OF"));
            items.push(Candidate {
                insert: label.clone(),
                label,
                kind: ItemKind::Snippet,
                detail: Some(detail),
                snippet: false,
                data: ItemData::None,
                fit: fit::JOIN,
                nearness: best.map_or(nearness::SCOPE + 10, |relation| {
                    u8::try_from(1000 - relation.confidence.min(1000)).unwrap_or(u8::MAX) / 100
                }),
            });
        }
        (!items.is_empty()).then_some((items, false))
    }
}

/// Whether `relation` is a rejected one over the fields of an `OF` key.
fn rejects(relation: &Relation, key: &[String]) -> bool {
    relation.state == RelationState::Rejected
        && relation.pairs.len() == key.len()
        && relation.pairs.iter().all(|(own, other)| {
            key.iter().any(|field| field.eq_ignore_ascii_case(own))
                && key.iter().any(|field| field.eq_ignore_ascii_case(other))
        })
}

/// `own.a = partner.b AND ...`: the pairs of the relation, with the record
/// the cursor is in first.
fn condition(relation: &Relation, own: &str, partner: &str, own_is_from: bool) -> String {
    relation
        .pairs
        .iter()
        .map(|(from, to)| {
            let (own_field, other_field) = if own_is_from { (from, to) } else { (to, from) };
            format!("{own}.{own_field} = {partner}.{other_field}")
        })
        .collect::<Vec<_>>()
        .join(" AND ")
}

/// `relation 85%: 1 OF, 3 joins, name match`.
fn relation_detail(relation: &Relation) -> String {
    let name_match = relation
        .evidence
        .iter()
        .any(|found| matches!(found, Evidence::NameMatch));
    // The evidence a relation keeps is cut, but its counts are whole: what is
    // not an `OF` and not the name match is a join of a `WHERE`.
    let of = usize::try_from(relation.of_count).unwrap_or(usize::MAX);
    let code = usize::try_from(relation.evidence_count)
        .unwrap_or(usize::MAX)
        .saturating_sub(usize::from(name_match));
    let joins = code.saturating_sub(of);
    let mut parts = Vec::new();
    if of > 0 {
        parts.push(format!("{of} OF"));
    }
    if joins > 0 {
        parts.push(format!(
            "{joins} {}",
            if joins == 1 { "join" } else { "joins" }
        ));
    }
    if name_match {
        parts.push("name match".to_string());
    }
    let state = match relation.state {
        RelationState::Confirmed => "confirmed relation",
        _ => "relation",
    };
    if parts.is_empty() {
        format!("{state} {}%", relation.confidence / 10)
    } else {
        format!(
            "{state} {}%: {}",
            relation.confidence / 10,
            parts.join(", ")
        )
    }
}
