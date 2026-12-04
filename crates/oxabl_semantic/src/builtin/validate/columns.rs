//! The checks of single columns: the start columns, the ids, the strings, the member names and
//! the hash table.

use std::cmp::Ordering;

use super::ensure;
use crate::builtin::format::{Column, Group, MAX_TYPE_NAME_BYTES, NONE_ID};
use crate::builtin::hash::{cmp_folded, first_slot, name_hash, next_slot};
use crate::builtin::view::Catalog;

/// What a start column ends at.
#[derive(Clone, Copy)]
enum Target {
    Group(Group),
    /// The length in bytes of a pool.
    Pool(Column),
}

/// Each start column: it starts at 0, never falls, and ends at the count of its target.
const STARTS: [(Column, Target); 11] = [
    (Column::TypeIfaceStart, Target::Group(Group::Ifaces)),
    (Column::TypeMemberStart, Target::Group(Group::Members)),
    (Column::TypeEnumStart, Target::Group(Group::EnumValues)),
    (Column::TypeSurfaceStart, Target::Group(Group::Surface)),
    (Column::TypeTparamStart, Target::Group(Group::Tparams)),
    (Column::TypeAncestorStart, Target::Group(Group::Ancestors)),
    (Column::TypeSubtypeStart, Target::Group(Group::Subtypes)),
    (Column::ParamListStart, Target::Group(Group::ParamRows)),
    (Column::GenericStart, Target::Group(Group::GenericArgs)),
    (Column::MnameStart, Target::Pool(Column::MnamePool)),
    (Column::StrStart, Target::Pool(Column::StrPool)),
];

/// Each column of ids: the group that the ids index, and whether `0xFFFF` means none.
const IDS: [(Column, Group, bool); 15] = [
    (Column::TypeName, Group::Strings, false),
    (Column::TypeParent, Group::Types, true),
    (Column::Iface, Group::Types, false),
    (Column::Tparam, Group::Strings, false),
    (Column::Ancestor, Group::Types, false),
    (Column::Subtype, Group::Types, false),
    (Column::MemberName, Group::Names, false),
    (Column::MemberOwner, Group::Types, false),
    (Column::MemberType, Group::TypeRefs, false),
    (Column::MemberParams, Group::ParamLists, false),
    (Column::ParamName, Group::Strings, false),
    (Column::ParamType, Group::TypeRefs, false),
    (Column::GenericBase, Group::Types, false),
    (Column::GenericArg, Group::TypeRefs, false),
    (Column::SurfaceMember, Group::Members, false),
];

pub(super) fn check(cat: &Catalog<'_>) -> Option<()> {
    for (column, target) in STARTS {
        check_starts(cat, column, target)?;
    }
    for (column, group, allow_none) in IDS {
        check_ids(cat, column, group, allow_none)?;
    }
    check_char_boundaries(
        cat,
        Column::MnameStart,
        std::str::from_utf8(cat.names).ok()?,
    )?;
    check_char_boundaries(cat, Column::StrStart, std::str::from_utf8(cat.strs).ok()?)?;
    check_member_names(cat)?;
    check_hash_table(cat)?;
    check_type_names(cat)
}

fn entries(cat: &Catalog<'_>, column: Column) -> u32 {
    u32::try_from(cat.col(column).len() / column.width()).unwrap_or(0)
}

/// An entry of a start column, which is `u16` or `u32` wide.
fn start_at(cat: &Catalog<'_>, column: Column, index: u32) -> u32 {
    if column.width() == 4 {
        cat.at32(column, index)
    } else {
        cat.at16(column, index)
    }
}

fn check_starts(cat: &Catalog<'_>, column: Column, target: Target) -> Option<()> {
    let end = match target {
        Target::Group(group) => cat.count(group),
        Target::Pool(pool) => entries(cat, pool),
    };
    let count = entries(cat, column);
    ensure(start_at(cat, column, 0) == 0)?;
    ensure(start_at(cat, column, count - 1) == end)?;
    for index in 1..count {
        ensure(start_at(cat, column, index - 1) <= start_at(cat, column, index))?;
    }
    Some(())
}

fn check_ids(cat: &Catalog<'_>, column: Column, group: Group, allow_none: bool) -> Option<()> {
    let bound = cat.count(group);
    for index in 0..entries(cat, column) {
        let id = cat.at16(column, index);
        ensure(id < bound || (allow_none && id == NONE_ID))?;
    }
    Some(())
}

/// Each string starts on a character boundary of its pool.
fn check_char_boundaries(cat: &Catalog<'_>, starts: Column, pool: &str) -> Option<()> {
    for index in 0..entries(cat, starts) {
        ensure(pool.is_char_boundary(cat.at32(starts, index) as usize))?;
    }
    Some(())
}

/// The member names are sorted by folded text with no two equal.
fn check_member_names(cat: &Catalog<'_>) -> Option<()> {
    let count = cat.count(Group::Names);
    for index in 1..count {
        let before = cat.name_text(crate::builtin::BuiltinNameId::from_index(index - 1));
        let after = cat.name_text(crate::builtin::BuiltinNameId::from_index(index));
        ensure(cmp_folded(before, after) == Ordering::Less)?;
    }
    Some(())
}

/// The table holds each name once and nothing else, and the probe of each name reaches its slot
/// before a free one, so a lookup ends. The loop of a probe has the slot count as its bound.
fn check_hash_table(cat: &Catalog<'_>) -> Option<()> {
    let slots = entries(cat, Column::MnameHash);
    let names = cat.count(Group::Names);
    let used = (0..slots)
        .filter(|&slot| cat.at16(Column::MnameHash, slot) != 0)
        .count();
    ensure(used == names as usize)?;
    for id in 0..names {
        let text = cat.name_text(crate::builtin::BuiltinNameId::from_index(id));
        ensure(probe_finds(
            cat,
            id + 1,
            first_slot(name_hash(text), slots),
            slots,
        ))?;
    }
    Some(())
}

/// Whether the probe from `slot` reaches the entry `wanted` before a free slot.
fn probe_finds(cat: &Catalog<'_>, wanted: u32, first: u32, slots: u32) -> bool {
    let mut slot = first;
    for _ in 0..slots {
        let entry = cat.at16(Column::MnameHash, slot);
        if entry == wanted {
            return true;
        }
        if entry == 0 {
            return false;
        }
        slot = next_slot(slot, slots);
    }
    false
}

/// The types are sorted by the folded qualified name with no two equal: `type_named` is a
/// binary search. No name is longer than the key buffer of `type_named`.
fn check_type_names(cat: &Catalog<'_>) -> Option<()> {
    for index in 0..cat.type_count() {
        let name = cat.str_at(cat.at16(Column::TypeName, index));
        ensure(name.len() <= MAX_TYPE_NAME_BYTES)?;
        if index > 0 {
            let before = cat.str_at(cat.at16(Column::TypeName, index - 1));
            ensure(cmp_folded(before, name) == Ordering::Less)?;
        }
    }
    Some(())
}
