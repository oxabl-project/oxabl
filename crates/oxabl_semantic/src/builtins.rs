//! Built-in symbol seeding.
//!
//! The declare pass calls [`seed`] immediately after constructing the file
//! scope so that references to ambient ABL pseudo-variables and system
//! handles (`THIS-OBJECT`, `SESSION`, `THIS-PROCEDURE`, `WEB-CONTEXT`, ...)
//! resolve normally instead of producing `undefined-symbol` diagnostics.
//!
//! v1 seeded only five entries; the list below is the standard Progress
//! system-handle set grown from the Phase 5 corpus audit (#58). Member
//! access on a seeded handle (`SESSION:BATCH-MODE`) needs no attribute
//! modeling — the member side is already treated as External.

use std::sync::LazyLock;

use oxabl_ast::{FoldedNameId, FoldedNames, NodeId};
use oxabl_common::VirtualSpan;
use oxabl_lexer::oxabl_atom::OxablAtom;

use crate::{
    BindingMap, NamespaceId, ScopeId, ScopeTree, Symbol, SymbolFlags, SymbolId, SymbolKind,
    SymbolTable,
};

pub use oxabl_common::SYSTEM_HANDLES;

/// Root names a program can declare before the copy of the seeded map grows.
const ROOT_BINDINGS_HEADROOM: usize = 32;

/// Precomputed seed state: the built-in `Symbol` records (arena order =
/// `SYSTEM_HANDLES` order, so ids are `0..len`), the folded-name table that
/// starts with those names (so the folded id of `SYSTEM_HANDLES[i]` is `i`),
/// and the root `Values` binding map pointing at those ids.
///
/// `seed` runs on every declare pass; interning the atoms (string_cache
/// dynamic-set insert + hash) and re-driving the `BindingMap` small→large
/// spill per call was a measurable fixed tax on every analysis. Doing it
/// once and cloning (atom clones are refcount bumps) keeps the hot path
/// allocation-light while producing byte-identical results.
struct SeedData {
    symbols: Vec<Symbol>,
    names: FoldedNames,
    bindings: BindingMap,
}

static SEED: LazyLock<SeedData> = LazyLock::new(|| {
    let mut seeded = Vec::with_capacity(SYSTEM_HANDLES.len());
    let mut bindings = BindingMap::default();
    let mut names = FoldedNames::new();
    // Size the static base to 512 slots (2 KiB, <10% load) so probes from
    // per-program tables hit an empty slot on the first L1 load.
    names.reserve_base_slots(512);
    for (idx, name) in SYSTEM_HANDLES.iter().enumerate() {
        let atom = OxablAtom::from(*name);
        let folded = names.intern(name);
        debug_assert_eq!(folded.index(), idx, "a system handle appears twice");
        seeded.push(Symbol {
            name: atom.clone(),
            namespace: NamespaceId::Values,
            kind: SymbolKind::BuiltIn,
            declared_in: ScopeId::ROOT,
            declaration: NodeId::DUMMY,
            name_span: VirtualSpan::new(0, 0),
            data_type: None,
            read_count: 0,
            write_count: 0,
            flags: SymbolFlags::empty(),
            table_id: None,
        });
        bindings.insert(folded, SymbolId::new(idx as u32));
    }
    bindings.reserve(ROOT_BINDINGS_HEADROOM);
    SeedData {
        symbols: seeded,
        names,
        bindings,
    }
});

/// The pre-interned atom of a system handle when `id` belongs to the base
/// table (`0..SYSTEM_HANDLES.len()`), or `None` for any program-declared name.
/// The symbols of the system handles, in the order of their ids.
pub(crate) fn seeded_symbols() -> &'static [Symbol] {
    &SEED.symbols
}

/// The symbol of the system handle `index`, which every file shares: its counts are not kept.
pub(crate) fn seeded_symbol(index: u32) -> &'static Symbol {
    let symbol = SEED.symbols.get(index as usize);
    assert!(symbol.is_some(), "a seeded system handle");
    match symbol {
        Some(symbol) => symbol,
        None => unreachable!("asserted above"),
    }
}

#[inline]
pub(crate) fn system_handle_atom(names: &FoldedNames, id: FoldedNameId) -> Option<OxablAtom> {
    let idx = id.index();
    if idx < names.base_len() && names.base_len() == SYSTEM_HANDLES.len() {
        debug_assert_eq!(names.text(id), SEED.symbols[idx].name.as_str());
        Some(SEED.symbols[idx].name.clone())
    } else {
        None
    }
}

/// Seed the ABL system handles into the file scope, and give the tree a
/// folded-name table sitting on top of the static system-handle table.
///
/// Program declarations are folded on demand during the declare pass instead of
/// folding the whole `NamePool` up front.
///
/// Must be called on a freshly constructed `SymbolTable`/`ScopeTree`: the
/// precomputed binding map assumes the built-ins occupy symbol ids
/// `0..SYSTEM_HANDLES.len()` and replaces the root `Values` bindings.
pub(crate) fn seed(tree: &mut ScopeTree, symbols: &mut SymbolTable) {
    let data = &*SEED;
    debug_assert!(symbols.is_empty(), "seed() requires an empty symbol table");
    debug_assert!(
        tree.get(ScopeId::ROOT)
            .bindings
            .get(NamespaceId::Values)
            .is_none_or(BindingMap::is_empty),
        "seed() requires an empty root Values binding map"
    );
    tree.set_names(FoldedNames::with_base(&data.names));
    symbols.seed_builtins(data.symbols.len());
    *tree
        .get_mut(ScopeId::ROOT)
        .bindings
        .get_or_insert(NamespaceId::Values) = data.bindings.clone();
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::SymbolKind;

    #[test]
    fn seeds_all_system_handles_into_root() {
        let mut tree = ScopeTree::new();
        let mut symbols = SymbolTable::new();
        seed(&mut tree, &mut symbols);
        assert_eq!(symbols.len(), SYSTEM_HANDLES.len());
        let root = tree.get(ScopeId::ROOT);
        for name in SYSTEM_HANDLES {
            let sym = tree
                .names()
                .lookup(name)
                .and_then(|id| root.get_in(NamespaceId::Values, id))
                .unwrap_or_else(|| panic!("{name} should be seeded"));
            assert_eq!(symbols.get(sym).kind, SymbolKind::BuiltIn);
        }
    }

    #[test]
    fn corpus_headline_handles_are_seeded() {
        let mut tree = ScopeTree::new();
        let mut symbols = SymbolTable::new();
        seed(&mut tree, &mut symbols);
        let root = tree.get(ScopeId::ROOT);
        for name in ["this-procedure", "current-window", "web-context"] {
            assert!(
                tree.names()
                    .lookup(name)
                    .and_then(|id| root.get_in(NamespaceId::Values, id))
                    .is_some(),
                "{name} should be seeded"
            );
        }
    }
}
