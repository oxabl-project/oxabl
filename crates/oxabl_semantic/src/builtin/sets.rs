//! The members of the built-in types as a reference from outside a type reads them, made once for
//! the process: a member is named by an id that the catalog gives, not by a symbol and a set that
//! each file makes.
//!
//! A reference through a built-in receiver (`oJson:Add(...)`, `JsonObject:Parse(...)`) resolves
//! to [`SymbolId::builtin_member`]: the type and the place of the name in its surface
//! ([`Catalog::member_slot`]). The facts that a reader of the member needs (its symbol, its rows,
//! their static bits) are in a static slot for each type and place, made at the first read in the
//! process and read with no lock after it, as the symbols of the built-in types are. A file keeps
//! only the ids that it used ([`crate::SymbolTable`]), for the built-in uses of the file.

use std::sync::OnceLock;

use super::format::member_flags;
use super::{BuiltinNameId, BuiltinTypeId, Catalog, SHIPPED_TYPE_COUNT};
use crate::resolve::{INSTANCE_ROWS, STATIC_ROWS, row_shape, row_symbol_flags};
use crate::row_types::{RowRef, row_class_types};
use crate::{NamespaceId, Overload, Symbol, SymbolFlags, SymbolId, SymbolKind};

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

/// The places of the members of one built-in type and their sets, made at the first read of a
/// member of the type for the process.
#[derive(Debug)]
struct TypeSlots {
    /// The name id of each place of [`Catalog::member_slot`]: the entries of the surface of the
    /// type, then the rows of the members of `Progress.Lang.Object`, each part in name order. The
    /// place of a name is a search of these contiguous ids, with no read of the catalog.
    names: Box<[u16]>,
    /// The number of entries of the surface of the type: the first part of `names`.
    surface: usize,
    /// Two sets for each place (from outside the type, and from the body of a subclass), made at
    /// the first read of each.
    sets: Box<[OnceLock<MemberSet>]>,
}

impl TypeSlots {
    fn new(ty: BuiltinTypeId) -> TypeSlots {
        let catalog = Catalog::shipped();
        let count = catalog.member_slots(ty) as usize;
        let mut names = Vec::with_capacity(count);
        catalog.member_slot_names(ty, &mut |name| names.push(name));
        assert_eq!(names.len(), count, "a name for each place");
        let surface = catalog.surface_len(ty) as usize;
        assert!(surface <= count);
        debug_assert!(names[..surface].is_sorted() && names[surface..].is_sorted());
        TypeSlots {
            names: names.into_boxed_slice(),
            surface,
            sets: (0..count * 2).map(|_| OnceLock::new()).collect(),
        }
    }

    /// The place of the member `name`: its first entry in the surface, else its first row among
    /// the members of `Progress.Lang.Object`, as [`Catalog::member_slot`] gives it.
    fn place_of(&self, name: BuiltinNameId) -> Option<u32> {
        let key = u16::try_from(name.index()).ok()?;
        let (own, tail) = self.names.split_at(self.surface);
        let at = own.partition_point(|&n| n < key);
        let place = if own.get(at) == Some(&key) {
            at
        } else {
            let at = tail.partition_point(|&n| n < key);
            if tail.get(at) != Some(&key) {
                return None;
            }
            self.surface + at
        };
        let place = u32::try_from(place);
        assert!(
            place.is_ok(),
            "the places of a type fit the id of its members"
        );
        place.ok()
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
/// (`outside`) or from the body of a subclass, or `None` when the type and
/// `Progress.Lang.Object` have no member of the name.
pub(crate) fn member_set(
    ty: BuiltinTypeId,
    name: BuiltinNameId,
    outside: bool,
) -> Option<(SymbolId, &'static MemberSet)> {
    let slots = slots_of(ty);
    let slot = slots.place_of(name)?;
    debug_assert_eq!(
        Some(slot),
        Catalog::shipped()
            .member_slot(ty, name)
            .map(|(slot, _)| slot)
    );
    let id = SymbolId::builtin_member(ty, slot, outside);
    let at = place(slot, outside);
    assert!(at < slots.sets.len(), "a place of the surface of the type");
    match slots.sets.get(at) {
        Some(set) => Some((id, set.get_or_init(|| make_set(ty, name, outside)))),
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
fn make_set(ty: BuiltinTypeId, name: BuiltinNameId, outside: bool) -> MemberSet {
    let catalog = Catalog::shipped();
    let rows = catalog.member_slot(ty, name).map(|(_, rows)| rows);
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
    for id in rows.into_iter().flatten() {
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

    /// The place of every name of every type, from the contiguous name ids, is the place that the
    /// catalog gives, and a name that neither the type nor `Progress.Lang.Object` has has none.
    #[test]
    fn the_place_of_each_name_is_the_place_that_the_catalog_gives() {
        let catalog = Catalog::shipped();
        for index in 0..catalog.type_count() {
            let ty = BuiltinTypeId::from_index(index);
            let slots = TypeSlots::new(ty);
            for name in 0..catalog.name_count() {
                let name = BuiltinNameId::from_index(name);
                let want = catalog.member_slot(ty, name).map(|(slot, _)| slot);
                assert_eq!(
                    slots.place_of(name),
                    want,
                    "{} {}",
                    catalog.ty(ty).name(),
                    name.index()
                );
            }
        }
    }
}
