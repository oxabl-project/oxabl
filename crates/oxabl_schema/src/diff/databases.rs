//! The diff of two layouts, database by database
//! (`docs/design/multi-database.md`, "The model").

use super::{RenameHints, SchemaDiff, diff};
use crate::atom::fold_atom;
use crate::schema::Schema;

/// The diff of one database of two layouts.
#[derive(Debug)]
pub struct DatabaseDiff {
    /// The logical name, as the newer layout writes it when it has the
    /// database.
    pub name: String,
    pub in_old: bool,
    pub in_new: bool,
    /// The objects of a database that one side lacks are all added or all
    /// removed.
    pub diff: SchemaDiff,
}

/// Compare the databases of two layouts, each a logical name and the schema of
/// that database alone. Databases are paired by name, without case.
///
/// The answer has one entry for each database of either side: those of `new` in
/// its order, then those only `old` has, in its order.
pub fn diff_databases(old: &[(String, Schema)], new: &[(String, Schema)]) -> Vec<DatabaseDiff> {
    diff_databases_with_hints(old, new, &RenameHints::default())
}

/// [`diff_databases`] with the rename hints of one file, applied to each
/// database that both sides have.
pub fn diff_databases_with_hints(
    old: &[(String, Schema)],
    new: &[(String, Schema)],
    hints: &RenameHints,
) -> Vec<DatabaseDiff> {
    let empty = Schema::empty();
    let none = RenameHints::default();
    let named = |side: &[(String, Schema)], name: &str| {
        let name = fold_atom(name);
        side.iter().position(|(known, _)| fold_atom(known) == name)
    };
    let kept = new.iter().map(|(name, schema)| {
        let before = named(old, name).map(|at| &old[at].1);
        DatabaseDiff {
            name: name.clone(),
            in_old: before.is_some(),
            in_new: true,
            diff: diff(
                before.unwrap_or(&empty),
                schema,
                if before.is_some() { hints } else { &none },
            ),
        }
    });
    let removed = old
        .iter()
        .filter(|(name, _)| named(new, name).is_none())
        .map(|(name, schema)| DatabaseDiff {
            name: name.clone(),
            in_old: true,
            in_new: false,
            diff: diff(schema, &empty, &none),
        });
    kept.chain(removed).collect()
}
