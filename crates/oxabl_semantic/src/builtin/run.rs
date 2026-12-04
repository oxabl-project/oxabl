//! The state that one resolve pass keeps about the built-in types a file uses.
//!
//! A file that names no built-in type makes none of it: the pass holds an
//! `Option<Box<BuiltinRun>>` that stays `None` until the first built-in answer, so such a
//! file does no built-in work and allocates nothing for it. The design is in
//! `docs/design/builtin-data-layout.md`, "The resolve pass".
//!
//! This part holds the types. The members (the name ids, one symbol for each member the file
//! uses, the tails of its classes) come with the member lookups and are not built yet.

use rustc_hash::FxHashMap;

use super::{BuiltinTypeId, Catalog};
use crate::SymbolId;

/// The event that a test build counts for each [`BuiltinRun`] made (`oxabl_common::test_tally`).
const BUILTIN_RUN_EVENT: &str = "builtin.run";

/// The label that the count is charged to. A pass has no file name, so a test that reads the
/// count runs one file at a time.
const BUILTIN_RUN_LABEL: &str = "resolve";

/// What the resolve pass of one file keeps about the built-in types it uses.
#[derive(Debug)]
pub(crate) struct BuiltinRun {
    /// One symbol for each built-in type that the file uses. A supertype that the file does
    /// not name gets none: the class lattice reads the ancestors of the catalog.
    types: FxHashMap<BuiltinTypeId, SymbolId>,
    /// The sure built-in type that each spelling of a type name in the file means, as written.
    /// It spares a run with no index the search of the catalog for a name that the file writes
    /// again (`DEFINE VARIABLE e AS AppError` and then `NEW AppError()`).
    spellings: FxHashMap<Box<str>, SymbolId>,
}

impl BuiltinRun {
    /// The state of a file at its first built-in answer. Counted in a test build, so a test
    /// sees that a file with no built-in type makes none.
    pub(crate) fn new() -> Box<BuiltinRun> {
        oxabl_common::test_tally::within(
            || BUILTIN_RUN_LABEL.to_owned(),
            || oxabl_common::test_tally::count(BUILTIN_RUN_EVENT),
        );
        Box::new(BuiltinRun {
            types: FxHashMap::default(),
            spellings: FxHashMap::default(),
        })
    }

    /// The symbol that the file made for `ty`, if it made one.
    pub(crate) fn type_symbol(&self, ty: BuiltinTypeId) -> Option<SymbolId> {
        self.types.get(&ty).copied()
    }

    /// The symbol of the sure built-in type that the file spelled `raw`, if it kept one.
    pub(crate) fn spelled(&self, raw: &str) -> Option<SymbolId> {
        self.spellings.get(raw).copied()
    }

    /// Keep that the file spelled `raw` and the answer was `sym`, the symbol of a sure
    /// built-in type.
    pub(crate) fn keep_spelling(&mut self, raw: &str, sym: SymbolId) {
        self.spellings.insert(Box::from(raw), sym);
    }

    /// Keep `sym` as the symbol of `ty`. A type has one symbol for the whole file.
    pub(crate) fn insert_type(&mut self, ty: BuiltinTypeId, sym: SymbolId) {
        let earlier = self.types.insert(ty, sym);
        assert!(earlier.is_none(), "a built-in type has one symbol");
    }
}

/// `Progress.Lang.Object`, the top of every class chain. `None` only for a catalog that does
/// not have it, and the test `the_object_type_is_the_root_class` fails for the shipped one.
pub(crate) fn object_type() -> Option<BuiltinTypeId> {
    static OBJECT: std::sync::OnceLock<Option<BuiltinTypeId>> = std::sync::OnceLock::new();
    *OBJECT.get_or_init(|| Catalog::shipped().type_named("Progress.Lang", "Object"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_object_type_is_the_root_class() {
        let catalog = Catalog::shipped();
        let object_id = object_type().expect("the shipped catalog has Progress.Lang.Object");
        let object = catalog.ty(object_id);
        assert_eq!(object.name(), "Progress.Lang.Object");
        assert_eq!(object.parent(), None);
        // Every other class widens to it through the ancestors of the catalog.
        let error = catalog
            .type_named("Progress.Lang", "AppError")
            .expect("AppError is documented");
        assert!(catalog.ty(error).is_subtype_of(object_id));
    }
}
