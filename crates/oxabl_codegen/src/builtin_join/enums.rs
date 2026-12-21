//! The implicit rows of the enums. The runtime gives every enum `GetEnum` and every flags enum
//! `SetFlag`, `UnsetFlag` and `ToggleFlag`, with the type of the enum as the return and parameter
//! type. The catalog writes one set of these rows, on `Progress.Lang.Enum` and
//! `Progress.Lang.FlagsEnum`, with the type `Self`. The join checks that the rows of each enum
//! are the shared rows.

use oxabl_semantic::builtin::BuiltinMemberKind;

use super::report::{Count, Report};
use super::typeref::fold;
use crate::builtin_blob::{CatalogModel, MemberModel, TypeRefModel};

/// The type that owns the implicit rows of every enum.
pub const ENUM_OWNER: &str = "Progress.Lang.Enum";
/// The type that owns the implicit rows of every flags enum.
pub const FLAGS_ENUM_OWNER: &str = "Progress.Lang.FlagsEnum";

const ENUM_ROWS: &[&str] = &["getenum"];
const FLAGS_ROWS: &[&str] = &["setflag", "unsetflag", "toggleflag"];

/// Which implicit rows a method of an enum is, or `None` for an ordinary method.
pub fn group_of(is_flags_enum: bool, name: &str) -> Option<Group> {
    let folded = fold(name);
    if ENUM_ROWS.contains(&folded.as_str()) {
        return Some(Group::Enum);
    }
    if is_flags_enum && FLAGS_ROWS.contains(&folded.as_str()) {
        return Some(Group::Flags);
    }
    None
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Group {
    Enum,
    Flags,
}

/// The implicit rows that one enum has, with its own type written as `Self`.
pub struct EnumRows {
    pub owner: String,
    pub rows: Vec<(Group, MemberModel)>,
}

/// The type of an enum written as the type of the receiver.
pub fn as_self(row: &mut MemberModel, owner: &str) {
    let swap = |ty: &mut TypeRefModel| {
        if let TypeRefModel::Class(name, extent) = ty
            && name.eq_ignore_ascii_case(owner)
            && *extent == crate::builtin_blob::ExtentModel::Scalar
        {
            *ty = TypeRefModel::SelfType;
        }
    };
    swap(&mut row.ty);
    for param in &mut row.params {
        swap(&mut param.ty);
    }
    row.is_implicit = true;
}

/// A row with its parameter names cleared: the part of a row that the shared rows must equal.
fn shape(row: &MemberModel) -> MemberModel {
    let mut out = row.clone();
    for param in &mut out.params {
        param.name.clear();
    }
    out
}

fn sorted(rows: &[(Group, MemberModel)], group: Group) -> Vec<MemberModel> {
    let mut found: Vec<MemberModel> = rows
        .iter()
        .filter(|(kind, _)| *kind == group)
        .map(|(_, row)| row.clone())
        .collect();
    found.sort_by_key(|row| format!("{}{:?}", fold(&row.name), shape(row).params));
    found
}

/// Put the shared rows on their owners. Every enum of the file must have the rows of the first
/// one (by folded name), apart from the names of the parameters, which differ on a few types and
/// are counted. The owners are the first and second element of the answer.
pub fn share(
    mut enums: Vec<EnumRows>,
    flags_enums: &[String],
    model: &mut CatalogModel,
    report: &mut Report,
) -> Result<(Option<String>, Option<String>), String> {
    enums.sort_by_key(|found| fold(&found.owner));
    let mut owners = (None, None);
    for (group, owner) in [(Group::Enum, ENUM_OWNER), (Group::Flags, FLAGS_ENUM_OWNER)] {
        let takers: Vec<&EnumRows> = enums
            .iter()
            .filter(|found| group == Group::Enum || flags_enums.contains(&found.owner))
            .collect();
        let Some(first) = takers.first() else {
            continue;
        };
        let shared = sorted(&first.rows, group);
        for found in &takers {
            let rows = sorted(&found.rows, group);
            check_same(&found.owner, &first.owner, &rows, &shared, report)?;
            report.add(Count::ImplicitRowsOfEnums, rows.len());
        }
        report.add(Count::ImplicitRowsShared, shared.len());
        let name = place(model, owner, shared)?;
        match group {
            Group::Enum => owners.0 = Some(name),
            Group::Flags => owners.1 = Some(name),
        }
    }
    Ok(owners)
}

fn check_same(
    owner: &str,
    reference: &str,
    rows: &[MemberModel],
    shared: &[MemberModel],
    report: &mut Report,
) -> Result<(), String> {
    let same_shape = rows.len() == shared.len()
        && rows
            .iter()
            .zip(shared)
            .all(|(row, wanted)| shape(row) == shape(wanted));
    if !same_shape || shared.is_empty() {
        return Err(format!(
            "{owner}: its implicit rows are not the implicit rows of {reference}, which every enum shares"
        ));
    }
    if rows != shared {
        report.add(Count::ImplicitParamNameDiffers, 1);
    }
    Ok(())
}

fn place(model: &mut CatalogModel, owner: &str, rows: Vec<MemberModel>) -> Result<String, String> {
    let found = model
        .types
        .iter_mut()
        .find(|ty| ty.name.eq_ignore_ascii_case(owner))
        .ok_or_else(|| {
            format!("{owner}: the type that owns the implicit rows is not in the catalog")
        })?;
    if rows.iter().any(|row| row.kind != BuiltinMemberKind::Method) {
        return Err(format!("{owner}: an implicit row is a method"));
    }
    found.members.extend(rows);
    Ok(found.name.clone())
}
