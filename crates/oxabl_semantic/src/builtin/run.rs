//! The state that one resolve pass keeps about the built-in types a file uses.
//!
//! A file that names no built-in type makes none of it: the pass holds an
//! `Option<Box<BuiltinRun>>` that stays `None` until the first built-in answer, so such a
//! file does no built-in work and allocates nothing for it. The design is in
//! `docs/design/builtin-data-layout.md`, "The resolve pass".
//!
//! It holds the name ids of the member names of the file (one hash for each name of the
//! program's pool, not for each use), the spellings of the type names it met, and the built-in
//! ancestors ("tails") of its classes. The symbol of each built-in type that the file uses is in
//! the symbol table (`SymbolTable::builtin_type_symbol`).

use std::cell::Cell;

use oxabl_lexer::oxabl_atom::OxablAtom;
use rustc_hash::FxHashMap;
use smallvec::SmallVec;

use super::{BuiltinNameId, BuiltinTypeId, Catalog};
use crate::SymbolId;

/// The event that a test build counts for each [`BuiltinRun`] made (`oxabl_common::test_tally`).
const BUILTIN_RUN_EVENT: &str = "builtin.run";

/// The event that a test build counts for each name that is hashed for the catalog.
const NAME_HASH_EVENT: &str = "builtin.name-hash";

/// The most spellings of type names that [`BuiltinRun::spellings`] keeps: the scan of a
/// spelling reads at most this many lengths.
const SPELLINGS_KEPT: usize = 32;

/// The bytes of spellings that [`BuiltinRun::spelling_text`] takes room for at the first one.
const SPELLING_TEXT_UP_FRONT: usize = 256;

/// The members that the list of [`BuiltinRun::members`] holds, all of them taken at the first:
/// a file names a few members of built-in types, and a scan of 16 words costs less than a hash.
const MEMBERS_SCANNED: usize = 16;

/// The key of the member `name` of the receiver `class` in the memo of the members.
#[inline]
fn member_key(class: SymbolId, name: BuiltinNameId) -> u64 {
    u64::from(class.raw()) << 32 | u64::from(name.index())
}

/// A slot of [`BuiltinRun::names`] that no use has filled yet.
const NAME_UNSET: u16 = 0;

/// A slot that holds a name that no member row of the catalog has.
const NAME_ABSENT: u16 = 1;

/// The built-in ancestors of one class of the file or of the workspace, nearest first: the
/// types where its walk stopped. The walk does not go above one: the flattened surface of the
/// type holds the rest.
#[derive(Debug, Default)]
pub(crate) struct Tails {
    pub(crate) types: SmallVec<[BuiltinTypeId; 2]>,
    /// The class is an `ENUM` of the workspace: it reads the implicit methods of an enum.
    pub(crate) user_enum: bool,
    /// A level of the workspace answered too: the built-in levels are not the whole surface.
    pub(crate) workspace: bool,
}

/// Count `event` in a test build. A pass has no file name, so the label is empty, and a test
/// that reads the count runs one file at a time. An empty label makes no allocation, so the
/// allocation budgets of the resolve pass hold in a test build with the counters armed too
/// (`crates/oxabl_bench/tests/builtin_catalog_alloc.rs`).
fn count_event(event: &'static str) {
    oxabl_common::test_tally::within(String::new, || oxabl_common::test_tally::count(event));
}

/// What the resolve pass of one file keeps about the built-in types it uses.
#[derive(Debug)]
pub(crate) struct BuiltinRun {
    /// The sure built-in type that each spelling of a type name in the file means, as written:
    /// the end of the spelling in `spelling_text`, and the symbol. It spares a run with no index
    /// the search of the catalog for a name that the file writes again (`DEFINE VARIABLE e AS
    /// AppError` and then `NEW AppError()`). A file spells a few types, so a scan that compares
    /// lengths first finds one with no hash and no allocation for each spelling; at most
    /// [`SPELLINGS_KEPT`] are kept, and a spelling past them is searched each time.
    spellings: Vec<(u32, SymbolId)>,
    /// The spellings of `spellings`, one after the other.
    spelling_text: String,
    /// The member name id of each name of the program's pool, by `NameId::index()`: unset, or
    /// no row has the name, or the id plus two. Made at the first member lookup, with one slot
    /// for each name of the pool, so a name is hashed once whatever the number of its uses.
    names: Vec<u16>,
    /// The nearest built-in ancestors of the classes of the walks, a class with none included
    /// (the walk of the class was done).
    tails: FxHashMap<SymbolId, Tails>,
    /// The built-in class symbol of the last member lookup and its type: a lookup asks for it
    /// a few times in a row.
    last_receiver: Cell<Option<(SymbolId, BuiltinTypeId)>>,
    /// The member of each name that a built-in receiver read by name gave: its anchor, its
    /// namespace and the static bits of its rows, keyed by the receiver and the name id packed
    /// in one word. The first [`MEMBERS_SCANNED`] are a list that a lookup scans, so a name that
    /// the file uses again costs no hash; the others are in `more_members`.
    members: Vec<(u64, (SymbolId, crate::NamespaceId, u8))>,
    /// The members past the first [`MEMBERS_SCANNED`], by the same key.
    more_members: FxHashMap<u64, (SymbolId, crate::NamespaceId, u8)>,
}

impl BuiltinRun {
    /// The state of a file at its first built-in answer. Counted in a test build, so a test
    /// sees that a file with no built-in type makes none.
    pub(crate) fn new() -> Box<BuiltinRun> {
        count_event(BUILTIN_RUN_EVENT);
        Box::new(BuiltinRun {
            spellings: Vec::new(),
            spelling_text: String::new(),
            names: Vec::new(),
            tails: FxHashMap::default(),
            last_receiver: Cell::new(None),
            members: Vec::new(),
            more_members: FxHashMap::default(),
        })
    }

    /// The member name id of the name at `index` of the program's pool (`pool_len` names), or
    /// `None` when no member row has the name. `fill` hashes the name, at its first use.
    pub(crate) fn name_id(
        &mut self,
        index: usize,
        pool_len: usize,
        fill: impl FnOnce() -> Option<BuiltinNameId>,
    ) -> Option<BuiltinNameId> {
        if self.names.len() < pool_len.max(index + 1) {
            self.names.resize(pool_len.max(index + 1), NAME_UNSET);
        }
        let slot = &mut self.names[index];
        match *slot {
            NAME_UNSET => {
                let found = fill();
                *slot = found.map_or(NAME_ABSENT, |id| {
                    u16::try_from(id.index() + 2).unwrap_or(NAME_ABSENT)
                });
                found
            }
            NAME_ABSENT => None,
            id => Some(BuiltinNameId::from_index(u32::from(id) - 2)),
        }
    }

    /// The built-in type that `class` was the last time it was asked about, if it was one.
    pub(crate) fn last_receiver(&self, class: SymbolId) -> Option<BuiltinTypeId> {
        self.last_receiver
            .get()
            .filter(|&(sym, _)| sym == class)
            .map(|(_, ty)| ty)
    }

    /// Keep that the class symbol `class` is the built-in type `ty`.
    pub(crate) fn keep_receiver(&self, class: SymbolId, ty: BuiltinTypeId) {
        self.last_receiver.set(Some((class, ty)));
    }

    /// The tails of `class`, if its walk was done.
    /// The member that `name` gave on the built-in receiver `class`, if a lookup made it.
    #[inline]
    pub(crate) fn member(
        &self,
        class: SymbolId,
        name: BuiltinNameId,
    ) -> Option<(SymbolId, crate::NamespaceId, u8)> {
        assert!(self.members.len() <= MEMBERS_SCANNED);
        let key = member_key(class, name);
        if let Some(&(_, member)) = self.members.iter().find(|(kept, _)| *kept == key) {
            return Some(member);
        }
        if self.more_members.is_empty() {
            return None;
        }
        self.more_members.get(&key).copied()
    }

    /// Keep the member that `name` gave on the built-in receiver `class`.
    pub(crate) fn keep_member(
        &mut self,
        class: SymbolId,
        name: BuiltinNameId,
        member: (SymbolId, crate::NamespaceId, u8),
    ) {
        // The caller asked `member` just before: a scan again would cost as much as the keep.
        debug_assert!(
            self.member(class, name).is_none(),
            "a member is looked up once"
        );
        assert!(self.members.len() <= MEMBERS_SCANNED);
        let key = member_key(class, name);
        if self.members.len() < MEMBERS_SCANNED {
            // A file that names built-in members names a few: one allocation holds them.
            if self.members.capacity() == 0 {
                self.members.reserve_exact(MEMBERS_SCANNED);
            }
            self.members.push((key, member));
        } else {
            self.more_members.insert(key, member);
        }
    }

    pub(crate) fn tails(&self, class: SymbolId) -> Option<&Tails> {
        self.tails.get(&class)
    }

    /// The tails of `class`, made empty at the first call: the walk of a class adds its
    /// ancestors to them.
    /// The built-in levels of `class`, if the walk of the class found one.
    pub(crate) fn tails_if_any_mut(&mut self, class: SymbolId) -> Option<&mut Tails> {
        self.tails.get_mut(&class)
    }

    pub(crate) fn tails_mut(&mut self, class: SymbolId) -> &mut Tails {
        self.tails.entry(class).or_default()
    }

    /// The symbol of the sure built-in type that the file spelled `raw`, if it kept one.
    pub(crate) fn spelled(&self, raw: &str) -> Option<SymbolId> {
        assert!(self.spellings.len() <= SPELLINGS_KEPT);
        let mut start = 0usize;
        for &(end, sym) in &self.spellings {
            let end = end as usize;
            if end - start == raw.len() && self.spelling_text.get(start..end) == Some(raw) {
                return Some(sym);
            }
            start = end;
        }
        None
    }

    /// Keep that the file spelled `raw` and the answer was `sym`, the symbol of a sure
    /// built-in type. A spelling past [`SPELLINGS_KEPT`] is not kept.
    pub(crate) fn keep_spelling(&mut self, raw: &str, sym: SymbolId) {
        if self.spellings.len() >= SPELLINGS_KEPT {
            return;
        }
        if self.spelling_text.capacity() == 0 {
            self.spelling_text.reserve(SPELLING_TEXT_UP_FRONT);
            self.spellings.reserve_exact(SPELLINGS_KEPT / 4);
        }
        self.spelling_text.push_str(raw);
        let end = u32::try_from(self.spelling_text.len());
        assert!(end.is_ok(), "the spellings of a file are far below 4 GiB");
        self.spellings.push((end.unwrap_or(u32::MAX), sym));
        debug_assert_eq!(self.spelled(raw), Some(sym));
    }
}

/// The member name id of `text`: one hash of the name. Counted in a test build, so a test sees
/// that a name is hashed once for the file and not once for each use.
pub(crate) fn hash_member_name(text: &str) -> Option<BuiltinNameId> {
    count_event(NAME_HASH_EVENT);
    Catalog::shipped().member_name(text)
}

/// The folded atom of each member name of the shipped catalog, made at its first read for the
/// process. The slots are zero until then, so they take no space in the binary.
static NAME_ATOMS: [std::sync::OnceLock<OxablAtom>; super::SHIPPED_NAME_COUNT] =
    [const { std::sync::OnceLock::new() }; super::SHIPPED_NAME_COUNT];

/// The folded atom of the member name `name`: the name of the anchor symbol of a built-in member,
/// the same as the atom of any spelling of the name in a file (a spelling that names a row differs
/// from the name of the row only in the case of ASCII letters). After its first read for the
/// process it is a copy, with no fold and no search of the atom set.
pub(crate) fn builtin_name_atom(name: BuiltinNameId) -> OxablAtom {
    let slot = NAME_ATOMS.get(name.index() as usize);
    assert!(slot.is_some(), "a member name of the shipped catalog");
    match slot {
        Some(slot) => slot
            .get_or_init(|| crate::resolve::fold_atom(Catalog::shipped().name_text(name)))
            .clone(),
        None => unreachable!("asserted above"),
    }
}

/// The names of the rows of `Progress.Lang.Object` that every class and interface has (its
/// members apart from the constructor). The unit test `the_object_rows_are_those_of_the_catalog`
/// fails when the catalog has other rows.
const OBJECT_ROWS: [&str; 6] = [
    "Clone",
    "Equals",
    "GetClass",
    "Next-Sibling",
    "Prev-Sibling",
    "ToString",
];

/// Whether `text` may be the name of a member of `Progress.Lang.Object`: a test on the names of
/// its rows that most names of a file fail on their length. A name that passes is looked up in
/// the catalog.
pub(crate) fn may_be_object_member(text: &str) -> bool {
    matches!(text.len(), 5 | 6 | 8 | 12)
        && OBJECT_ROWS.iter().any(|row| row.eq_ignore_ascii_case(text))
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
    fn the_object_rows_are_those_of_the_catalog() {
        let catalog = Catalog::shipped();
        let object = object_type().expect("the shipped catalog has Progress.Lang.Object");
        let mut rows: Vec<&str> = catalog
            .ty(object)
            .own_members()
            .into_iter()
            .map(|id| catalog.member(id))
            .filter(|row| row.kind() != crate::builtin::BuiltinMemberKind::Constructor)
            .map(|row| row.name())
            .collect();
        rows.sort_unstable();
        let mut known = OBJECT_ROWS;
        known.sort_unstable();
        assert_eq!(rows, known);
        for row in OBJECT_ROWS {
            assert!(may_be_object_member(row), "{row}");
            assert!(may_be_object_member(&row.to_ascii_uppercase()), "{row}");
        }
        // The lengths that the test passes are those of the rows, and most names fail.
        for name in ["count", "greet", "name", "score", "message", "", "clones"] {
            assert!(!may_be_object_member(name), "{name:?}");
        }
    }

    #[test]
    fn a_spelling_finds_the_symbol_kept_for_it_and_no_other() {
        let mut run = BuiltinRun::new();
        let spellings: Vec<String> = (0..SPELLINGS_KEPT + 8)
            .map(|i| format!("Progress.Lang.T{i:02}"))
            .collect();
        for (i, raw) in spellings.iter().enumerate() {
            run.keep_spelling(raw, SymbolId::new(u32::try_from(i).expect("a few")));
        }
        for (i, raw) in spellings.iter().enumerate() {
            let kept =
                (i < SPELLINGS_KEPT).then(|| SymbolId::new(u32::try_from(i).expect("a few")));
            assert_eq!(run.spelled(raw), kept, "{raw}");
        }
        // The same length and another text, and a spelling that is the start of a kept one.
        assert_eq!(run.spelled("Progress.Lang.X00"), None);
        assert_eq!(run.spelled("Progress.Lang.T0"), None);
        assert_eq!(run.spelled("progress.lang.t00"), None);
    }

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
