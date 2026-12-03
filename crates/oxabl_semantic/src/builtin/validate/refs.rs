//! The checks of type references, parameters and generic instances.

use super::ensure;
use crate::builtin::format::{
    Column, Group, MAX_TYPE_PARAMS, PRIMITIVES, RefKind, param_mode, type_flags, unpack_ref,
};
use crate::builtin::kinds::BuiltinShape;
use crate::builtin::view::Catalog;

pub(super) fn check(cat: &Catalog<'_>) -> Option<()> {
    check_type_refs(cat)?;
    check_generic_args(cat)?;
    check_params(cat)?;
    check_generic_instances(cat)
}

/// Each type reference has a known kind, a payload in range for the kind, zero high bits and a
/// fixed extent only with the fixed kind of extent.
fn check_type_refs(cat: &Catalog<'_>) -> Option<()> {
    for index in 0..cat.count(Group::TypeRefs) {
        let (kind, _, payload) = unpack_ref(cat.at32(Column::TypeRef, index))?;
        let in_range = match kind {
            RefKind::Void | RefKind::Any | RefKind::SelfType | RefKind::Unknown => payload == 0,
            RefKind::Primitive => (payload as usize) < PRIMITIVES.len(),
            RefKind::Class => payload < cat.count(Group::Types),
            RefKind::TypeParam => payload < MAX_TYPE_PARAMS,
            RefKind::GenericInstance => payload < cat.count(Group::Instances),
            RefKind::External => payload < cat.count(Group::Strings),
            RefKind::Shape => BuiltinShape::from_bits(payload).is_some(),
        };
        ensure(in_range)?;
    }
    Some(())
}

/// The kind of a type reference. The references are valid when this is called.
fn kind_of(cat: &Catalog<'_>, reference: u32) -> Option<(RefKind, u32)> {
    let (kind, _, payload) = unpack_ref(cat.at32(Column::TypeRef, reference))?;
    Some((kind, payload))
}

/// An argument of a generic instance is not an instance: one level only, so no cycle.
fn check_generic_args(cat: &Catalog<'_>) -> Option<()> {
    for index in 0..cat.count(Group::GenericArgs) {
        let (kind, _) = kind_of(cat, cat.at16(Column::GenericArg, index))?;
        ensure(kind != RefKind::GenericInstance)?;
    }
    Some(())
}

/// A `BUFFER` parameter has no direction, and no other parameter lacks one.
fn check_params(cat: &Catalog<'_>) -> Option<()> {
    for row in 0..cat.count(Group::ParamRows) {
        let bits = cat.at8(Column::ParamMode, row);
        ensure(bits & param_mode::UNUSED == 0)?;
        let none = bits & param_mode::DIRECTION_MASK == 3;
        let (kind, payload) = kind_of(cat, cat.at16(Column::ParamType, row))?;
        let buffer = kind == RefKind::Shape && payload == BuiltinShape::Buffer.bits();
        ensure(none == buffer)?;
    }
    Some(())
}

/// A generic instance has a generic base type and at least one argument.
fn check_generic_instances(cat: &Catalog<'_>) -> Option<()> {
    for instance in 0..cat.count(Group::Instances) {
        let base = cat.at16(Column::GenericBase, instance);
        ensure(cat.at16(Column::TypeFlags, base) & type_flags::GENERIC != 0)?;
        let args = cat.range16(Column::GenericStart, instance);
        ensure(args.start < args.end)?;
    }
    Some(())
}
