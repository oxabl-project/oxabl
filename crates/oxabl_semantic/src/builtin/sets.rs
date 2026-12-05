//! The members of the built-in types as a reference from outside a type reads them, made once for
//! the process: a member is named by an id that the catalog gives, not by a symbol and a set that
//! each file makes.
//!
//! A reference through a built-in receiver (`oJson:Add(...)`, `JsonObject:Parse(...)`) resolves
//! to [`SymbolId::builtin_member`]: the type and the place of the name in the places of the type
//! (its surface, then the tails that it reads: the implicit methods of an enum and the members of
//! `Progress.Lang.Object`). The facts that a reader of the member needs (its symbol, its rows,
//! their static bits) are in a static slot for each type and place, made at the first read in the
//! process and read with no lock after it, as the symbols of the built-in types are. A file keeps
//! only the ids that it used ([`crate::SymbolTable`]), for the built-in uses of the file.

use std::sync::OnceLock;

use super::format::member_flags;
use super::{BuiltinNameId, BuiltinTypeId, Catalog, MemberRange, SHIPPED_TYPE_COUNT, Tail};
use crate::resolve::{INSTANCE_ROWS, STATIC_ROWS, row_shape, row_symbol_flags};
use crate::row_types::{RowRef, row_class_types};
use crate::{ClassKind, NamespaceId, Overload, Symbol, SymbolFlags, SymbolId, SymbolKind};

/// The member `name` of a built-in type, as a reference from outside the type, or from the body of
/// a subclass, reads it.
#[derive(Debug)]
pub(crate) struct MemberSet {
    /// The symbol that stands for the set: the type, the flags, the kind and the namespace of its
    /// first row, the name folded. It has no place in a file.
    pub(crate) symbol: Symbol,
    /// The rows that the reference reaches, nearest first: the rows of the kind of the first one.
    /// Empty when the access hides every row from outside.
    pub(crate) rows: Box<[Overload]>,
    /// The static bits of the rows ([`STATIC_ROWS`], [`INSTANCE_ROWS`]).
    pub(crate) statics: u8,
    /// The namespaces of the rows that the access hides from outside, one bit for each
    /// ([`namespace_bit`]).
    pub(crate) hidden: u8,
    /// A row names a class type in its type or its parameters.
    pub(crate) names_class: bool,
}

/// The most parts of the places of a type: its surface, the implicit methods of an enum, those
/// of a flags enum, and the members of `Progress.Lang.Object`.
const PARTS: usize = 4;

/// The rows that the places of a part hold.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Part {
    /// The flattened surface of the type.
    Surface,
    /// A tail that every type of a kind shares.
    Tail(Tail),
}

/// The places of the members of one built-in type and their sets, made at the first read of a
/// member of the type for the process.
///
/// A place is one number for each name that the type answers: the first entry of the name in
/// the first part that has a row of it. The parts are the surface of the type, then (for an enum)
/// the implicit methods of an enum and of a flags enum, then the members of
/// `Progress.Lang.Object`, the order in which a reference reads them: a part is read only when
/// the parts before it have no row of the name.
#[derive(Debug)]
struct TypeSlots {
    /// The name id of each place, part after part, each part in name order. The place of a name
    /// is a search of these contiguous ids, with no read of the catalog.
    names: Box<[u16]>,
    /// The parts, in order, each with the end of its places in `names`.
    parts: smallvec::SmallVec<[(Part, u32); PARTS]>,
    /// Two sets for each place (from outside the type, and from the body of a subclass), made at
    /// the first read of each.
    sets: Box<[OnceLock<MemberSet>]>,
}

impl TypeSlots {
    fn new(ty: BuiltinTypeId) -> TypeSlots {
        let catalog = Catalog::shipped();
        let view = catalog.ty(ty);
        let mut parts: smallvec::SmallVec<[Part; PARTS]> = smallvec::smallvec![Part::Surface];
        if view.kind() == ClassKind::Enum {
            parts.push(Part::Tail(Tail::Enum));
        }
        if view.is_flags_enum() {
            parts.push(Part::Tail(Tail::FlagsEnum));
        }
        parts.push(Part::Tail(Tail::Object));
        let count: u32 = parts.iter().map(|&part| part_rows(ty, part).len()).sum();
        let mut names = Vec::with_capacity(count as usize);
        let mut ends = smallvec::SmallVec::new();
        for &part in &parts {
            for id in part_rows(ty, part) {
                let name = u16::try_from(catalog.member(id).name_id().index());
                assert!(name.is_ok(), "a member name id of the catalog fits 16 bits");
                names.push(name.unwrap_or(u16::MAX));
            }
            let end = u32::try_from(names.len());
            assert!(end.is_ok(), "the places of a type fit 32 bits");
            ends.push((part, end.unwrap_or(u32::MAX)));
        }
        assert_eq!(names.len(), count as usize, "a name for each place");
        TypeSlots {
            names: names.into_boxed_slice(),
            parts: ends,
            sets: (0..count as usize * 2).map(|_| OnceLock::new()).collect(),
        }
    }

    /// The place of the member `name` and the part that holds its rows: its first entry in the
    /// first part that has a row of the name.
    fn place_of(&self, name: BuiltinNameId) -> Option<(u32, Part)> {
        let key = u16::try_from(name.index()).ok()?;
        let mut start = 0u32;
        for &(part, end) in &self.parts {
            assert!(start <= end && end as usize <= self.names.len());
            let names = &self.names[start as usize..end as usize];
            debug_assert!(names.is_sorted(), "the places of a part are in name order");
            let at = names.partition_point(|&n| n < key);
            if names.get(at) == Some(&key) {
                let place = u32::try_from(at).map(|at| start + at);
                assert!(place.is_ok(), "the places of a type fit 32 bits");
                return place.ok().map(|place| (place, part));
            }
            start = end;
        }
        None
    }
}

/// The rows of the part `part` of the places of `ty`, in name order.
fn part_rows(ty: BuiltinTypeId, part: Part) -> MemberRange<'static> {
    let catalog = Catalog::shipped();
    match part {
        Part::Surface => catalog.surface(ty),
        Part::Tail(tail) => catalog.tail(tail),
    }
}

/// The rows of the name `name` in the part `part` of the places of `ty`, nearest first.
fn part_rows_named(ty: BuiltinTypeId, part: Part, name: BuiltinNameId) -> MemberRange<'static> {
    let catalog = Catalog::shipped();
    match part {
        Part::Surface => catalog.members_named(ty, name),
        Part::Tail(tail) => catalog.tail_named(tail, name),
    }
}

/// The places and the sets of each type, made at the first read of a member of the type. The
/// slots are zero until then, so they take no space in the binary.
static SETS: [OnceLock<TypeSlots>; SHIPPED_TYPE_COUNT] =
    [const { OnceLock::new() }; SHIPPED_TYPE_COUNT];

/// The bit of `namespace` in [`MemberSet::hidden`].
pub(crate) fn namespace_bit(namespace: NamespaceId) -> u8 {
    match namespace {
        NamespaceId::Functions => 1,
        NamespaceId::Values => 2,
        NamespaceId::Events => 4,
        _ => 8,
    }
}

/// The id and the set of the member `name` of the built-in type `ty`, from outside the type
/// (`outside`) or from the body of a subclass, or `None` when no part of the places of the type
/// has a member of the name.
pub(crate) fn member_set(
    ty: BuiltinTypeId,
    name: BuiltinNameId,
    outside: bool,
) -> Option<(SymbolId, &'static MemberSet)> {
    let slots = slots_of(ty);
    let (slot, part) = slots.place_of(name)?;
    let id = SymbolId::builtin_member(ty, slot, outside);
    let at = place(slot, outside);
    assert!(at < slots.sets.len(), "a place of the type");
    match slots.sets.get(at) {
        Some(set) => Some((
            id,
            set.get_or_init(|| make_set(ty, part_rows_named(ty, part, name), name, outside)),
        )),
        None => unreachable!("asserted above"),
    }
}

/// The place of the set of `(slot, outside)` in the slots of its type.
fn place(slot: u32, outside: bool) -> usize {
    slot as usize * 2 + usize::from(outside)
}

/// The set that the id `id` of [`SymbolId::builtin_member`] names.
pub(crate) fn set_of_id(id: SymbolId) -> &'static MemberSet {
    let at = id.as_builtin_member();
    assert!(at.is_some(), "the id of a member of a built-in type");
    let (ty, slot, outside) = at.unwrap_or((BuiltinTypeId::from_index(0), 0, true));
    let slots = slots_of(ty);
    match slots.sets.get(place(slot, outside)).and_then(OnceLock::get) {
        Some(set) => set,
        None => unreachable!("an id is given out with its set made"),
    }
}

fn slots_of(ty: BuiltinTypeId) -> &'static TypeSlots {
    let slot = SETS.get(ty.index() as usize);
    assert!(slot.is_some(), "a built-in type of the shipped catalog");
    match slot {
        Some(slot) => slot.get_or_init(|| TypeSlots::new(ty)),
        None => unreachable!("asserted above"),
    }
}

/// The set of the member `name` of `ty`, from outside or from the body of a subclass: the rows that
/// the reference reaches, of the kind of the first one, as [`crate::resolve`] pushed them into the
/// set of a file before.
fn make_set(
    ty: BuiltinTypeId,
    rows: MemberRange<'static>,
    name: BuiltinNameId,
    outside: bool,
) -> MemberSet {
    let catalog = Catalog::shipped();
    assert!(!rows.is_empty(), "a place has a row of its name");
    let mut set = MemberSet {
        symbol: Symbol::synthesized(
            super::builtin_name_atom(name),
            NamespaceId::Functions,
            SymbolKind::Function,
            oxabl_common::VirtualSpan::new(0, 0),
        ),
        rows: Box::default(),
        statics: 0,
        hidden: 0,
        names_class: false,
    };
    let mut kept: Vec<Overload> = Vec::new();
    let mut first: Option<(super::BuiltinMemberId, u32, SymbolKind, NamespaceId)> = None;
    for id in rows {
        let facts = catalog.row_facts(id);
        let Some((kind, namespace)) = row_shape(facts.flags) else {
            continue;
        };
        if outside && facts.flags & member_flags::PROTECTED != 0 {
            set.hidden |= namespace_bit(namespace);
            continue;
        }
        match first {
            Some((_, _, nearer, _)) if nearer != kind => continue,
            Some(_) => {}
            None => first = Some((id, facts.flags, kind, namespace)),
        }
        let row = RowRef::of(id, &facts);
        set.statics |= if row.is_static() {
            STATIC_ROWS
        } else {
            INSTANCE_ROWS
        };
        row_class_types(id, &mut |_| set.names_class = true);
        kept.push(Overload::Row(row));
    }
    if let Some((row, flags, kind, namespace)) = first {
        let receiver = SymbolId::builtin(ty);
        set.symbol.namespace = namespace;
        set.symbol.kind = kind;
        set.symbol.data_type = crate::row_types::row_type_of(row, receiver);
        set.symbol.flags = row_symbol_flags(flags) | SymbolFlags::INHERITED;
    }
    assert_eq!(first.is_some(), !kept.is_empty(), "a set has its first row");
    set.rows = kept.into_boxed_slice();
    set
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The place of every name of every type is the first entry of the name in the first part
    /// that has a row of it, as a scan of the parts finds it, and a name that no part has has none.
    #[test]
    fn the_place_of_each_name_is_its_first_entry_in_the_first_part_that_has_it() {
        let catalog = Catalog::shipped();
        for index in 0..catalog.type_count() {
            let ty = BuiltinTypeId::from_index(index);
            let slots = TypeSlots::new(ty);
            for name in 0..catalog.name_count() {
                let name = BuiltinNameId::from_index(name);
                let mut want = None;
                let mut start = 0u32;
                for &(part, end) in &slots.parts {
                    if want.is_none() && !part_rows_named(ty, part, name).is_empty() {
                        let at = part_rows(ty, part)
                            .into_iter()
                            .position(|id| catalog.member(id).name_id() == name);
                        want = at.map(|at| (start + u32::try_from(at).expect("a few"), part));
                    }
                    start = end;
                }
                let label = catalog.ty(ty).name();
                assert_eq!(slots.place_of(name), want, "{label} {}", name.index());
            }
        }
    }

    /// The implicit methods of an enum and of a flags enum have no name in common: a reference
    /// reads the rows of a name from one tail, and a set holds the rows of one part.
    #[test]
    fn the_tails_of_an_enum_share_no_name() {
        let catalog = Catalog::shipped();
        let names = |tail| -> Vec<BuiltinNameId> {
            catalog
                .tail(tail)
                .into_iter()
                .map(|id| catalog.member(id).name_id())
                .collect()
        };
        let flags = names(Tail::FlagsEnum);
        assert!(!flags.is_empty());
        for name in names(Tail::Enum) {
            assert!(!flags.contains(&name), "{}", catalog.name_text(name));
        }
    }
}
