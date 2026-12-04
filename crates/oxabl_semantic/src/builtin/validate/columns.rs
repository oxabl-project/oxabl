//! The checks of single columns: the start columns, the ids, the strings, the member names and
//! the hash table.

use std::cmp::Ordering;

use super::ensure;
use crate::builtin::BuiltinNameId;
use crate::builtin::format::{
    Column, Group, MAX_NAME_BYTES, MAX_TYPE_NAME_BYTES, NAME_BUCKETS, NONE_ID,
};
use crate::builtin::names::{cmp_folded_bytes, name_bucket};
use crate::builtin::view::Catalog;

/// What a start column ends at.
#[derive(Clone, Copy)]
enum Target {
    Group(Group),
    /// The length in bytes of a pool.
    Pool(Column),
}

/// Each start column: it starts at 0, never falls, and ends at the count of its target.
const STARTS: [(Column, Target); 12] = [
    (Column::TypeIfaceStart, Target::Group(Group::Ifaces)),
    (Column::TypeMemberStart, Target::Group(Group::Members)),
    (Column::TypeEnumStart, Target::Group(Group::EnumValues)),
    (Column::TypeSurfaceStart, Target::Group(Group::Surface)),
    (Column::TypeTparamStart, Target::Group(Group::Tparams)),
    (Column::TypeAncestorStart, Target::Group(Group::Ancestors)),
    (Column::TypeSubtypeStart, Target::Group(Group::Subtypes)),
    (Column::ParamListStart, Target::Group(Group::ParamRows)),
    (Column::GenericStart, Target::Group(Group::GenericArgs)),
    (Column::MnameBucket, Target::Group(Group::Names)),
    (Column::MnameStart, Target::Pool(Column::MnamePool)),
    (Column::StrStart, Target::Pool(Column::StrPool)),
];

/// Each column of ids: the group that the ids index, and whether `0xFFFF` means none.
const IDS: [(Column, Group, bool); 14] = [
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
    // The pools are text: the strings are read as text one at a time, so the load reads no pool.
    ensure(std::str::from_utf8(cat.names).is_ok())?;
    ensure(std::str::from_utf8(cat.strs).is_ok())?;
    check_char_boundaries(cat, Column::MnameStart, cat.names)?;
    check_char_boundaries(cat, Column::StrStart, cat.strs)?;
    check_member_names(cat)?;
    check_name_buckets(cat)?;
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

/// Each string starts on a character boundary of its pool, which is UTF-8: at its end, or at a
/// byte that is not a continuation byte.
fn check_char_boundaries(cat: &Catalog<'_>, starts: Column, pool: &[u8]) -> Option<()> {
    for index in 0..entries(cat, starts) {
        let at = cat.at32(starts, index) as usize;
        ensure(pool.get(at).is_none_or(|byte| byte & 0xC0 != 0x80))?;
    }
    Some(())
}

/// The member names are sorted by folded text with no two equal, and none is longer than the key
/// buffer of `member_name`.
fn check_member_names(cat: &Catalog<'_>) -> Option<()> {
    let count = cat.count(Group::Names);
    for index in 0..count {
        let name = cat.name_bytes(BuiltinNameId::from_index(index));
        ensure(name.len() <= MAX_NAME_BYTES)?;
        if index > 0 {
            let before = cat.name_bytes(BuiltinNameId::from_index(index - 1));
            ensure(cmp_folded_bytes(before, name) == Ordering::Less)?;
        }
    }
    Some(())
}

/// Each name is in the bucket of its first two bytes: the buckets are runs of the names, in the
/// order of the names, so a lookup that searches a bucket finds each name.
fn check_name_buckets(cat: &Catalog<'_>) -> Option<()> {
    for bucket in 0..NAME_BUCKETS {
        let ids = cat.at16(Column::MnameBucket, bucket)..cat.at16(Column::MnameBucket, bucket + 1);
        for id in ids {
            let text = cat.name_bytes(BuiltinNameId::from_index(id));
            ensure(name_bucket(text) == bucket)?;
        }
    }
    Some(())
}

/// The types are sorted by the folded qualified name with no two equal: `type_named` is a
/// binary search. No name is longer than the key buffer of `type_named`.
fn check_type_names(cat: &Catalog<'_>) -> Option<()> {
    for index in 0..cat.type_count() {
        let name = cat.str_bytes(index);
        ensure(name.len() <= MAX_TYPE_NAME_BYTES)?;
        if index > 0 {
            let before = cat.str_bytes(index - 1);
            ensure(cmp_folded_bytes(before, name) == Ordering::Less)?;
        }
    }
    Some(())
}
