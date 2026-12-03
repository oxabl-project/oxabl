//! The checks of the member rows, the surfaces and the tails.

use std::ops::Range;

use super::ensure;
use crate::builtin::format::{Column, Group, RefKind, member_flags, unpack_ref};
use crate::builtin::kinds::{BuiltinMemberKind, Tail};
use crate::builtin::view::Catalog;

pub(super) fn check(cat: &Catalog<'_>) -> Option<()> {
    for ty in 0..cat.type_count() {
        check_layout(cat, ty)?;
    }
    for row in 0..cat.member_count() {
        check_row_flags(cat, row)?;
    }
    for ty in 0..cat.type_count() {
        check_surface(cat, ty)?;
    }
    check_tails(cat)
}

fn flags(cat: &Catalog<'_>, row: u32) -> u32 {
    cat.at16(Column::MemberFlags, row)
}

fn kind(cat: &Catalog<'_>, row: u32) -> Option<BuiltinMemberKind> {
    BuiltinMemberKind::from_bits(flags(cat, row) & member_flags::KIND_MASK)
}

fn is_implicit(cat: &Catalog<'_>, row: u32) -> bool {
    flags(cat, row) & member_flags::IMPLICIT != 0
}

/// The names of the rows are in the order of the ids.
fn sorted_by_name(cat: &Catalog<'_>, rows: Range<u32>) -> bool {
    rows.clone()
        .skip(1)
        .all(|row| cat.at16(Column::MemberName, row - 1) <= cat.at16(Column::MemberName, row))
}

/// The rows of a type are its constructors, then its enum values, then its other members, then
/// its implicit members. Each part is sorted by name id. Each row names the type as its owner.
fn check_layout(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    let rows = cat.range16(Column::TypeMemberStart, ty);
    let constructors = rows.start + cat.at8(Column::TypeCtorCount, ty);
    let values = cat.range16(Column::TypeEnumStart, ty);
    let enum_end = constructors + (values.end - values.start);
    ensure(enum_end <= rows.end)?;
    let mut implicit_start = rows.end;
    for row in rows.clone() {
        ensure(cat.at16(Column::MemberOwner, row) == ty)?;
        let part_kind = kind(cat, row)?;
        let expected = if row < constructors {
            Some(BuiltinMemberKind::Constructor)
        } else if row < enum_end {
            Some(BuiltinMemberKind::EnumValue)
        } else {
            None
        };
        match expected {
            Some(want) => ensure(part_kind == want)?,
            None => {
                ensure(part_kind != BuiltinMemberKind::Constructor)?;
                ensure(part_kind != BuiltinMemberKind::EnumValue)?;
            }
        }
        if is_implicit(cat, row) {
            ensure(row >= enum_end)?;
            implicit_start = implicit_start.min(row);
        } else {
            ensure(row < implicit_start)?;
        }
    }
    ensure(sorted_by_name(cat, rows.start..constructors))?;
    ensure(sorted_by_name(cat, constructors..enum_end))?;
    ensure(sorted_by_name(cat, enum_end..implicit_start))?;
    ensure(sorted_by_name(cat, implicit_start..rows.end))
}

/// The flags of a row: no unused bit, an accessor only on a property, an implicit row only as a
/// method, and the type `Void` for a constructor and an event.
fn check_row_flags(cat: &Catalog<'_>, row: u32) -> Option<()> {
    let bits = flags(cat, row);
    ensure(bits & member_flags::UNUSED == 0)?;
    let member_kind = kind(cat, row)?;
    for shift in [member_flags::GETTER_SHIFT, member_flags::SETTER_SHIFT] {
        let access = (bits >> shift) & member_flags::ACCESS_MASK;
        ensure(access <= 2)?;
        ensure(access == 0 || member_kind == BuiltinMemberKind::Property)?;
    }
    ensure(!is_implicit(cat, row) || member_kind == BuiltinMemberKind::Method)?;
    if matches!(
        member_kind,
        BuiltinMemberKind::Constructor | BuiltinMemberKind::Event
    ) {
        let reference = cat.at16(Column::MemberType, row);
        let (ty, _, _) = unpack_ref(cat.at32(Column::TypeRef, reference))?;
        ensure(ty == RefKind::Void)?;
    }
    Some(())
}

/// A surface is sorted by name id, and the name of each entry is the name of its member row. A
/// surface holds no constructor and no implicit row.
fn check_surface(cat: &Catalog<'_>, ty: u32) -> Option<()> {
    let span = cat.range32(Column::TypeSurfaceStart, ty);
    for entry in span.clone() {
        let name = cat.at16(Column::SurfaceName, entry);
        let row = cat.at16(Column::SurfaceMember, entry);
        ensure(cat.at16(Column::MemberName, row) == name)?;
        ensure(kind(cat, row)? != BuiltinMemberKind::Constructor)?;
        ensure(!is_implicit(cat, row))?;
        if entry > span.start {
            ensure(cat.at16(Column::SurfaceName, entry - 1) <= name)?;
        }
    }
    Some(())
}

/// Each tail is a range of rows, sorted by name id. The rows of the enum tails are implicit
/// rows, and the rows of the object tail are not.
fn check_tails(cat: &Catalog<'_>) -> Option<()> {
    for tail in [Tail::Object, Tail::Enum, Tail::FlagsEnum] {
        let start = cat.at16(Column::Tails, tail.slot());
        let end = cat.at16(Column::Tails, tail.slot() + 1);
        ensure(start <= end)?;
        ensure(end <= cat.count(Group::Members))?;
        ensure(sorted_by_name(cat, start..end))?;
        for row in start..end {
            ensure(is_implicit(cat, row) == (tail != Tail::Object))?;
        }
    }
    Some(())
}
