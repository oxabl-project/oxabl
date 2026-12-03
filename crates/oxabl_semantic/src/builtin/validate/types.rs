//! The checks of the type columns: the flags, the supertypes, the ancestors and the subtypes.

use std::ops::Range;

use super::ensure;
use crate::builtin::PageForm;
use crate::builtin::format::{
    Column, Group, MAX_ANCESTORS, MAX_PARENT_CHAIN, MAX_TYPE_PARAMS, NONE_ID, member_flags,
    type_flags,
};
use crate::builtin::view::Catalog;

pub(super) fn check(cat: &Catalog<'_>) -> Option<()> {
    // The lists are bounded before any check walks one, so a walk has a known cost.
    for ty in 0..cat.type_count() {
        for starts in [Column::TypeIfaceStart, Column::TypeAncestorStart] {
            let range = list(cat, starts, ty);
            ensure(range.end - range.start <= MAX_ANCESTORS)?;
        }
    }
    for ty in 0..cat.type_count() {
        check_flags(cat, ty)?;
        check_parent_chain(cat, ty)?;
        check_direct_supertypes(cat, ty)?;
        check_ancestors(cat, ty)?;
        check_subtypes(cat, ty)?;
        check_can_new(cat, ty)?;
    }
    // Every pair of a type and a direct supertype is in a list of subtypes once.
    let mut pairs = cat.count(Group::Ifaces);
    for ty in 0..cat.type_count() {
        pairs += u32::from(cat.at16(Column::TypeParent, ty) != NONE_ID);
    }
    ensure(cat.count(Group::Subtypes) == pairs)
}

fn flags(cat: &Catalog<'_>, ty: u32) -> u32 {
    cat.at16(Column::TypeFlags, ty)
}

fn list(cat: &Catalog<'_>, starts: Column, ty: u32) -> Range<u32> {
    cat.range16(starts, ty)
}

fn check_flags(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    let bits = flags(cat, ty);
    ensure(bits & type_flags::UNUSED == 0)?;
    ensure(
        PageForm::from_bits((bits >> type_flags::PAGE_SHIFT) & type_flags::PAGE_MASK).is_some(),
    )?;
    let kind = bits & type_flags::KIND_MASK;
    ensure(kind <= 2)?;
    if bits & type_flags::FLAGS_ENUM != 0 {
        ensure(kind == 2)?;
    }
    let params = list(cat, Column::TypeTparamStart, ty);
    ensure(params.end - params.start <= MAX_TYPE_PARAMS)?;
    ensure((bits & type_flags::GENERIC != 0) == (params.start < params.end))?;
    if bits & type_flags::COMPLETE != 0 {
        ensure(bits & type_flags::REFLECTED != 0)?;
        for ancestor in list(cat, Column::TypeAncestorStart, ty) {
            let other = cat.at16(Column::Ancestor, ancestor);
            ensure(flags(cat, other) & type_flags::GENERIC == 0)?;
        }
    }
    Some(())
}

/// The parent chain ends within `MAX_PARENT_CHAIN` steps: no cycle. An interface has no parent.
fn check_parent_chain(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    if flags(cat, ty) & type_flags::KIND_MASK == 1 {
        ensure(cat.at16(Column::TypeParent, ty) == NONE_ID)?;
    }
    let mut current = ty;
    for _ in 0..=MAX_PARENT_CHAIN {
        let parent = cat.at16(Column::TypeParent, current);
        if parent == NONE_ID {
            return Some(());
        }
        current = parent;
    }
    None
}

/// The direct supertypes are distinct and are not the type itself.
fn check_direct_supertypes(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    let parent = cat.at16(Column::TypeParent, ty);
    let ifaces = list(cat, Column::TypeIfaceStart, ty);
    for iface in ifaces.clone() {
        let id = cat.at16(Column::Iface, iface);
        ensure(id != parent)?;
        for earlier in ifaces.start..iface {
            ensure(cat.at16(Column::Iface, earlier) != id)?;
        }
    }
    Some(())
}

/// Whether the sorted list of the range holds `id`: a binary search.
fn contains(cat: &Catalog<'_>, column: Column, range: &Range<u32>, id: u32) -> bool {
    let mut lo = range.start;
    let mut hi = range.end;
    while lo < hi {
        let mid = lo + (hi - lo) / 2;
        let at = cat.at16(column, mid);
        if at == id {
            return true;
        }
        if at < id {
            lo = mid + 1;
        } else {
            hi = mid;
        }
    }
    false
}

/// Whether the list of ancestors `own` holds `id`: a linear search, so that a list out of order
/// is found by the check of its order and not by luck.
fn holds(cat: &Catalog<'_>, own: &Range<u32>, id: u32) -> bool {
    own.clone()
        .any(|index| cat.at16(Column::Ancestor, index) == id)
}

/// The list of ancestors is sorted with no type twice, does not hold the type, holds the parent
/// and the interfaces, and is closed: the ancestors of an ancestor are in it. A list has at most
/// `MAX_ANCESTORS` entries, so a linear search of it has a known cost.
fn check_ancestors(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    let own = list(cat, Column::TypeAncestorStart, ty);
    for index in own.clone() {
        let id = cat.at16(Column::Ancestor, index);
        ensure(id != ty)?;
        if index > own.start {
            ensure(cat.at16(Column::Ancestor, index - 1) < id)?;
        }
        let theirs = list(cat, Column::TypeAncestorStart, id);
        for far in theirs {
            ensure(holds(cat, &own, cat.at16(Column::Ancestor, far)))?;
        }
    }
    let parent = cat.at16(Column::TypeParent, ty);
    if parent != NONE_ID {
        ensure(holds(cat, &own, parent))?;
    }
    for iface in list(cat, Column::TypeIfaceStart, ty) {
        ensure(contains(
            cat,
            Column::Ancestor,
            &own,
            cat.at16(Column::Iface, iface),
        ))?;
    }
    Some(())
}

/// The type is in the list of subtypes of each of its direct supertypes. The lists are in the
/// order of the ids, so a search of one is binary; a list out of order fails this check.
fn check_subtypes(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    let parent = cat.at16(Column::TypeParent, ty);
    if parent != NONE_ID {
        let theirs = list(cat, Column::TypeSubtypeStart, parent);
        ensure(contains(cat, Column::Subtype, &theirs, ty))?;
    }
    for iface in list(cat, Column::TypeIfaceStart, ty) {
        let theirs = list(
            cat,
            Column::TypeSubtypeStart,
            cat.at16(Column::Iface, iface),
        );
        ensure(contains(cat, Column::Subtype, &theirs, ty))?;
    }
    Some(())
}

/// `can_new` is set for a class that is not abstract and has a public constructor. A
/// constructor count past the rows of the type is cut at them here, so the read is in range;
/// the check of the rows of the type (`rows::check`) refuses the count.
fn check_can_new(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    let bits = flags(cat, ty);
    let rows = list(cat, Column::TypeMemberStart, ty);
    let constructors = rows.start..(rows.start + cat.at8(Column::TypeCtorCount, ty)).min(rows.end);
    let public = constructors
        .into_iter()
        .any(|row| cat.at16(Column::MemberFlags, row) & member_flags::PROTECTED == 0);
    let expected = bits & type_flags::KIND_MASK == 0 && bits & type_flags::ABSTRACT == 0 && public;
    ensure((bits & type_flags::CAN_NEW != 0) == expected)
}
