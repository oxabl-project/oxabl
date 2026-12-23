//! How an edit writes a table name so that it means the same table at its
//! place (`docs/design/multi-database.md`, "Every edit that writes a table
//! name"). Every writer of a table name goes through [`spelling`].

use crate::database::{DatabaseScope, Lookup};
use crate::{Binding, Bindings, Schema, TableId};

/// Whether a buffer or temp-table of the folded name is in scope at a place.
/// A caller that cannot rule one out, in a class whose base it did not read,
/// answers `true`.
pub type InScope<'a> = dyn Fn(&str) -> bool + 'a;

/// Where an edit writes a table name.
#[derive(Clone, Copy)]
pub struct Place<'a> {
    /// The state of the bindings at the place.
    pub bindings: &'a Bindings,
    pub in_scope: &'a InScope<'a>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Spelling {
    /// The table name alone.
    Plain,
    /// `<database>.<table>`, which [`Schema::qualified_name`] gives.
    Qualified,
}

/// How to write the full name of table `id` at `place`: [`Spelling::Plain`]
/// only where the plain name gives that table for sure. A schema of one
/// database always writes it plain.
///
/// # Panics
/// When `id` is not an id of `schema`.
pub fn spelling(schema: &Schema, id: TableId, place: &Place) -> Spelling {
    let table = schema.get_by_id(id);
    assert!(table.is_some(), "a TableId of this schema");
    let Some(name) = table.map(|table| &table.name) else {
        return Spelling::Qualified;
    };
    if !schema.is_multi() {
        return Spelling::Plain;
    }
    if place.bindings.is_opaque() || (place.in_scope)(name) {
        return Spelling::Qualified;
    }
    let answer = schema.lookup_table(name, DatabaseScope::Any);
    if answer.no_file {
        return Spelling::Qualified;
    }
    let plain = match place.bindings.lookup(name, schema).binding {
        Binding::None => answer.lookup == Lookup::One(id),
        Binding::Bound(bound) => bound == id,
        Binding::Many(_) | Binding::Unknown => false,
    };
    if plain {
        Spelling::Plain
    } else {
        Spelling::Qualified
    }
}
