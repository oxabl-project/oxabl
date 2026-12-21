//! The members of a reflected type as rows of the model. Reflection wins for every fact: the
//! signature, the modes, the extents, the access and the flags are the ones in the reflected
//! catalog.

use oxabl_semantic::builtin::{AccessModifier, BuiltinMemberKind, ParamMode};

use super::input::{
    MemberFlags, ReflectedConstructor, ReflectedEvent, ReflectedMethod, ReflectedParam,
    ReflectedProperty, ReflectedType, ReflectedVariable,
};
use super::report::{Count, Report};
use super::typeref::{Reduced, TypeCx, parse_strict};
use crate::builtin_blob::{ExtentModel, MemberModel, ParamModel, TypeRefModel};

/// What a conversion needs: the types of the catalog and the owner of the members.
pub struct Cx<'a> {
    pub types: TypeCx<'a>,
    pub owner: &'a str,
    /// The simple name of the owner, which is the name of its constructors.
    pub simple: &'a str,
}

pub struct Converted {
    pub constructors: Vec<MemberModel>,
    pub methods: Vec<MemberModel>,
    pub others: Vec<MemberModel>,
}

/// The rows of a loaded type: the constructors, the methods, and the properties, events,
/// variables and enum values, in the order of the file.
pub fn members(r: &ReflectedType, cx: &Cx<'_>, report: &mut Report) -> Result<Converted, String> {
    let mut reduced = Reduced::default();
    let mut out = Converted {
        constructors: Vec::new(),
        methods: Vec::new(),
        others: Vec::new(),
    };
    for found in &r.constructors {
        out.constructors.push(constructor(found, cx, &mut reduced)?);
    }
    for found in &r.methods {
        out.methods.push(method(found, cx, &mut reduced)?);
    }
    for found in &r.properties {
        out.others.push(property(found, cx, &mut reduced, report)?);
    }
    for found in &r.events {
        out.others.push(event(found, cx, &mut reduced)?);
    }
    for found in &r.variables {
        out.others.push(variable(found, cx, &mut reduced)?);
    }
    for found in &r.enum_values {
        out.others.push(enum_value(&found.name, found.value, cx));
    }
    report.add(Count::NestedArgumentReduced, reduced.nested_arguments);
    Ok(out)
}

fn at<T>(cx: &Cx<'_>, name: &str, result: Result<T, String>) -> Result<T, String> {
    result.map_err(|why| format!("{}:{name}: {why}", cx.owner))
}

fn constructor(
    found: &ReflectedConstructor,
    cx: &Cx<'_>,
    reduced: &mut Reduced,
) -> Result<MemberModel, String> {
    let mut row = MemberModel::new(
        cx.simple,
        BuiltinMemberKind::Constructor,
        TypeRefModel::Void,
    );
    row.access = at(cx, cx.simple, access(&found.access))?;
    row.params = at(cx, cx.simple, params(&found.params, cx, reduced))?;
    Ok(row)
}

fn flagged(row: &mut MemberModel, flags: MemberFlags) {
    row.is_static = flags.is_static;
    row.is_abstract = flags.is_abstract;
    row.is_final = flags.is_final;
    row.is_override = flags.is_override;
}

pub fn method(
    found: &ReflectedMethod,
    cx: &Cx<'_>,
    reduced: &mut Reduced,
) -> Result<MemberModel, String> {
    let ty = at(
        cx,
        &found.name,
        parse_strict(&found.returns, &cx.types, reduced),
    )?;
    let mut row = MemberModel::new(&found.name, BuiltinMemberKind::Method, ty);
    row.access = at(cx, &found.name, access(&found.access))?;
    row.params = at(cx, &found.name, params(&found.params, cx, reduced))?;
    flagged(&mut row, found.flags());
    Ok(row)
}

fn property(
    found: &ReflectedProperty,
    cx: &Cx<'_>,
    reduced: &mut Reduced,
    report: &mut Report,
) -> Result<MemberModel, String> {
    let ty = at(cx, &found.name, parse_strict(&found.ty, &cx.types, reduced))?;
    let mut row = MemberModel::new(&found.name, BuiltinMemberKind::Property, ty);
    row.access = at(cx, &found.name, access(&found.access))?;
    row.getter = at(cx, &found.name, accessor(found.get.as_deref(), report))?;
    row.setter = at(cx, &found.name, accessor(found.set.as_deref(), report))?;
    flagged(&mut row, found.flags());
    Ok(row)
}

fn event(
    found: &ReflectedEvent,
    cx: &Cx<'_>,
    reduced: &mut Reduced,
) -> Result<MemberModel, String> {
    let mut row = MemberModel::new(&found.name, BuiltinMemberKind::Event, TypeRefModel::Void);
    row.access = at(cx, &found.name, access(&found.access))?;
    row.params = at(cx, &found.name, params(&found.params, cx, reduced))?;
    flagged(&mut row, found.flags());
    Ok(row)
}

fn variable(
    found: &ReflectedVariable,
    cx: &Cx<'_>,
    reduced: &mut Reduced,
) -> Result<MemberModel, String> {
    let ty = at(cx, &found.name, parse_strict(&found.ty, &cx.types, reduced))?;
    let mut row = MemberModel::new(&found.name, BuiltinMemberKind::Variable, ty);
    row.access = at(cx, &found.name, access(&found.access))?;
    flagged(&mut row, found.flags());
    Ok(row)
}

/// An enum value is a static member whose type is its enum.
fn enum_value(name: &str, value: i64, cx: &Cx<'_>) -> MemberModel {
    let ty = TypeRefModel::Class(cx.owner.to_string(), ExtentModel::Scalar);
    let mut row = MemberModel::new(name, BuiltinMemberKind::EnumValue, ty);
    row.is_static = true;
    row.enum_value = Some(value);
    row
}

fn access(text: &str) -> Result<AccessModifier, String> {
    match text {
        "public" => Ok(AccessModifier::Public),
        "protected" => Ok(AccessModifier::Protected),
        _ => Err(format!("`{text}` is not public or protected")),
    }
}

/// The access of a getter or a setter. The format holds public, protected or none. A private or
/// package-private accessor cannot be called by the code of a user, so it is none. An accessor
/// that is package-protected is open to a subclass, so it is protected.
fn accessor(text: Option<&str>, report: &mut Report) -> Result<Option<AccessModifier>, String> {
    match text {
        None => Ok(None),
        Some("public") => Ok(Some(AccessModifier::Public)),
        Some("protected") => Ok(Some(AccessModifier::Protected)),
        Some("package-protected") => {
            report.add(Count::AccessorPackageProtectedAsProtected, 1);
            Ok(Some(AccessModifier::Protected))
        }
        Some("private" | "package-private") => {
            report.add(Count::AccessorPrivateAsNone, 1);
            Ok(None)
        }
        Some(other) => Err(format!("`{other}` is not an access of an accessor")),
    }
}

fn params(
    list: &[ReflectedParam],
    cx: &Cx<'_>,
    reduced: &mut Reduced,
) -> Result<Vec<ParamModel>, String> {
    let mut out = Vec::with_capacity(list.len());
    for found in list {
        let ty = parse_strict(&found.ty, &cx.types, reduced)?;
        let mode = match found.mode.as_str() {
            "input" => Some(ParamMode::Input),
            "output" => Some(ParamMode::Output),
            "input-output" => Some(ParamMode::InputOutput),
            "buffer" => None,
            other => return Err(format!("`{other}` is not a parameter mode")),
        };
        out.push(ParamModel {
            name: found.name.clone(),
            mode,
            append: found.append,
            bind: found.bind,
            by_reference: found.by_reference,
            ty,
        });
    }
    Ok(out)
}
