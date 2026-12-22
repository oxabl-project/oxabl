//! The databases that a name can be qualified with, and how completion writes
//! a table name at the cursor.
//!
//! With one schema, the logical name of a database is the file name of its
//! `.df` without the extension, as the preprocessor names it when
//! `[workspace.preprocessor]` gives no databases. With two or more databases
//! the schema knows their names.

use std::collections::HashSet;
use std::path::Path;

use oxabl_ast::NodeId;
use oxabl_schema::{
    Binding, Bindings, DatabaseId, DatabaseScope, Lookup, Place, Schema, Spelling, Table, TableId,
    fold_atom, spelling,
};
use oxabl_semantic::{NamespaceId, ScopeKind, SymbolFlags, SymbolId, SymbolKind};

use super::context::RecordsAfter;
use super::names::Wanted;
use super::rank::{fit, nearness};
use super::{Candidate, CompletionBase, Engine, ItemData, ItemKind, base};

/// The count of one table name that completion spells, in test builds.
pub const SPELLED: &str = "completion.spelled";

/// The count of one replay of the bindings to the cursor, in test builds.
pub const REPLAYED: &str = "completion.replayed";

/// One database of a schema.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum DatabaseRef<'s> {
    /// The tables of one `.df` of a schema of one database.
    File(&'s Path),
    /// A database of a schema of two or more.
    Layout(DatabaseId),
}

impl DatabaseRef<'_> {
    /// Whether table `id` is one of this database.
    pub(super) fn holds(self, schema: &Schema, id: TableId) -> bool {
        match self {
            DatabaseRef::File(path) => schema.table_source(id).is_some_and(|(of, _)| of == path),
            DatabaseRef::Layout(database) => schema.database_of(id) == database,
        }
    }

    /// The table that `name` means after this database.
    pub(super) fn table(self, schema: &Schema, name: &str) -> Option<TableId> {
        let atom = fold_atom(name);
        match self {
            DatabaseRef::File(_) => schema
                .tables()
                .find(|(id, table)| table.name == atom && self.holds(schema, *id))
                .map(|(id, _)| id),
            DatabaseRef::Layout(database) => {
                match schema
                    .lookup_table(&atom, DatabaseScope::In(database))
                    .lookup
                {
                    Lookup::One(id) => Some(id),
                    _ => None,
                }
            }
        }
    }
}

/// The databases of `schema` and their names, in order: with one schema, each
/// `.df` that defines a table, in the order of their first table.
pub(super) fn listed(schema: &Schema) -> Vec<(&str, DatabaseRef<'_>)> {
    if schema.is_multi() {
        return (0u8..)
            .zip(schema.databases())
            .map(|(at, database)| {
                let id = DatabaseRef::Layout(DatabaseId::new(at));
                (database.display_name.as_str(), id)
            })
            .collect();
    }
    let mut found: Vec<(&str, DatabaseRef<'_>)> = Vec::new();
    for (id, _) in schema.tables() {
        if let Some((path, _)) = schema.table_source(id)
            && !found
                .iter()
                .any(|(_, known)| *known == DatabaseRef::File(path))
            && let Some(name) = path.file_stem().and_then(|stem| stem.to_str())
        {
            found.push((name, DatabaseRef::File(path)));
        }
    }
    found
}

/// The database that the qualifier `name` stands for. With two or more
/// databases also an alias and `DICTDB`.
pub(super) fn named<'s>(schema: &'s Schema, name: &str) -> Option<DatabaseRef<'s>> {
    if schema.is_multi() {
        return schema
            .database_named(&fold_atom(name))
            .map(DatabaseRef::Layout);
    }
    listed(schema)
        .into_iter()
        .find(|(known, _)| known.eq_ignore_ascii_case(name))
        .map(|(_, database)| database)
}

/// The table that the unqualified `name` means where `bindings` stands. `None`
/// when that is not one table.
pub(super) fn bare_table(
    schema: &Schema,
    bindings: Option<&Bindings>,
    name: &str,
) -> Option<TableId> {
    if !schema.is_multi() {
        return schema.resolve_table(&fold_atom(name));
    }
    let bound = bindings.map_or(Binding::None, |bindings| {
        bindings.lookup(name, schema).binding
    });
    match bound {
        Binding::Bound(id) => Some(id),
        Binding::None => match schema
            .lookup_table(&fold_atom(name), DatabaseScope::Any)
            .lookup
        {
            Lookup::One(id) => Some(id),
            _ => None,
        },
        Binding::Many(_) | Binding::Unknown => None,
    }
}

/// What the cursor knows of the names that a table name meets. Empty with one
/// database, where every table is written plain.
#[derive(Default)]
pub(super) struct Speller {
    /// The default buffers at each place of the cursor.
    places: Vec<Bindings>,
    /// The buffers and temp-tables that the cursor sees, in lower case.
    taken: HashSet<String>,
    /// A base class that was not read can declare a buffer of any name.
    unread_base: bool,
    /// The base is of an older text that differs before the word at the
    /// cursor, so its bindings may not be the ones of the current text.
    stale_bindings: bool,
}

impl Speller {
    /// How to write table `id` at the cursor so that it means this table.
    pub(super) fn write<'s>(&self, schema: &'s Schema, id: TableId) -> &'s str {
        oxabl_common::test_tally::count(SPELLED);
        let Some(table) = schema.get_by_id(id) else {
            return "";
        };
        let in_scope = |name: &str| self.unread_base || self.taken.contains(name);
        let unbound = Bindings::new();
        let places = if self.places.is_empty() {
            std::slice::from_ref(&unbound)
        } else {
            &self.places
        };
        let shared = self.stale_bindings
            && !matches!(
                schema.lookup_table(&table.name, DatabaseScope::Any).lookup,
                Lookup::One(_)
            );
        let qualified = shared
            || places.iter().any(|bindings| {
                let place = Place {
                    bindings,
                    in_scope: &in_scope,
                };
                spelling(schema, id, &place) == Spelling::Qualified
            });
        if qualified {
            schema.qualified_name(id)
        } else {
            &table.display_name
        }
    }

    /// The tables of the names that two or more default buffers bind at every
    /// place of the cursor.
    fn many<'s>(&self, schema: &'s Schema) -> impl Iterator<Item = (TableId, &'s Table)> {
        schema.tables().filter(|(id, table)| {
            let name = table.name.as_str();
            !self.places.is_empty()
                && !self.taken.contains(name)
                && self.places.iter().all(|bindings| {
                    let bound = bindings.lookup(name, schema).binding;
                    matches!(bound, Binding::Many(tables) if tables.contains(id))
                })
        })
    }
}

impl Engine<'_, '_, '_, '_> {
    pub(super) fn speller(&self) -> &Speller {
        self.speller.get_or_init(|| self.new_speller())
    }

    fn new_speller(&self) -> Speller {
        let mut speller = Speller::default();
        let Some((base, mapped)) = self.based() else {
            return speller;
        };
        let schema = self.schema();
        if !schema.is_multi() {
            return speller;
        }
        speller.stale_bindings = mapped
            .changed
            .is_some_and(|(from, _)| from < self.found.word_start);
        let semantic = &base.navigation.model.semantic;
        // The bindings stop before the word, which the base can hold in part:
        // it must not bind a table for its own spelling.
        let before = if mapped.word_places.is_empty() {
            &mapped.places
        } else {
            &mapped.word_places
        };
        for place in before {
            oxabl_common::test_tally::count(REPLAYED);
            speller.places.extend(semantic.bindings_at(schema, *place));
        }
        for place in &mapped.places {
            self.take_names(base, *place, &mut speller);
        }
        speller
    }

    /// The default buffers among `names`, with two or more databases: the one
    /// that a `FOR` block declares is written as its table, and two or more of
    /// one name, which no symbol holds, are one item each.
    pub(super) fn default_buffers(&self, wanted: Wanted, names: &mut Vec<Candidate>) {
        let schema = self.schema();
        let Some((base, _)) = self.based() else {
            return;
        };
        if !schema.is_multi() {
            return;
        }
        let symbols = &base.navigation.model.semantic.symbols;
        for item in names.iter_mut() {
            let ItemData::Symbol(raw) = item.data else {
                continue;
            };
            let symbol = symbols.get(SymbolId::new(raw));
            if symbol.kind == SymbolKind::Buffer
                && symbol.flags.contains(SymbolFlags::DEFAULT_RECORD)
                && let Some(id) = symbol.table_id
                && let Some(table) = schema.get_by_id(id)
            {
                item.label = table.display_name.clone();
                item.insert = String::new();
                item.data = ItemData::Spelled {
                    table: id.raw(),
                    symbol: Some(raw),
                };
            }
        }
        // A default buffer is no table of `FOR`, and a `LIKE` reads a table.
        let takes = matches!(
            wanted,
            Wanted::Values | Wanted::StatementStart | Wanted::Records(RecordsAfter::Record)
        );
        if !takes {
            return;
        }
        names.extend(self.speller().many(schema).map(|(id, table)| Candidate {
            label: table.display_name.clone(),
            insert: String::new(),
            kind: ItemKind::Struct,
            detail: Some(format!("Buffer for {}", schema.qualified_name(id))),
            snippet: false,
            data: ItemData::Spelled {
                table: id.raw(),
                symbol: None,
            },
            fit: fit::OTHER,
            nearness: nearness::SCOPE,
        }));
    }

    /// Add the buffers and temp-tables that are visible at byte `virt`.
    fn take_names(&self, base: &CompletionBase<'_, '_, '_>, virt: u32, speller: &mut Speller) {
        let semantic = &base.navigation.model.semantic;
        let tree = &semantic.scope_tree;
        let symbols = &semantic.symbols;
        let scope = base::scope_at(base, virt);
        for id in tree.ancestors(scope) {
            let held = tree.get(id);
            let members = matches!(held.kind(), ScopeKind::Class | ScopeKind::Interface);
            let buffers = held.bindings.get(NamespaceId::Buffers);
            for (name, sym) in buffers.into_iter().flat_map(|map| map.iter()) {
                let symbol = symbols.get(sym);
                if symbol.declaration != NodeId::DUMMY && (members || symbol.name_span.end <= virt)
                {
                    let name = tree.names().text(name);
                    speller.taken.insert(name.to_ascii_lowercase());
                }
            }
            if held.kind() == ScopeKind::Class {
                let (inherited, incomplete) = self.inherited_names(base, id, false);
                speller.unread_base |= incomplete;
                let records = inherited.into_iter().filter(|(member, _)| {
                    matches!(member.kind, SymbolKind::TempTable | SymbolKind::Buffer)
                });
                speller
                    .taken
                    .extend(records.map(|(member, _)| member.name.to_ascii_lowercase()));
            }
        }
    }
}
