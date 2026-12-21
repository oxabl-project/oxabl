//! The member rows: the rows of each type in the order of the columns, and the numbers of the
//! enum values. The rows of a type are its constructors, then its enum values, then its other
//! members, then its implicit members. Each part is sorted by name id, and a tie keeps the order
//! of the model.

use oxabl_semantic::builtin::format::{Group, MAX_CONSTRUCTORS, member_flags};
use oxabl_semantic::builtin::{AccessModifier, BuiltinMemberKind};

use super::index::{Names, TypeIndex};
use super::intern::Pools;
use super::model::{CatalogModel, MemberModel, TypeRefModel};
use super::{WriteError, too_many};

/// One member row as the columns hold it.
pub(super) struct Row {
    pub owner: u32,
    pub name: u32,
    pub flags: u32,
    pub ty: u32,
    pub list: u32,
    pub kind: BuiltinMemberKind,
    pub is_docs_only: bool,
    pub is_protected: bool,
}

/// The rows of one type, as positions in the global order of the rows.
#[derive(Clone, Copy, Default)]
pub(super) struct TypeRows {
    pub start: u32,
    pub constructors: u32,
    pub enum_values: u32,
    /// The first implicit row.
    pub implicit_start: u32,
    pub end: u32,
}

impl TypeRows {
    /// The rows that a surface takes: the enum values and the other members.
    pub fn surface_rows(&self) -> std::ops::Range<u32> {
        self.start + self.constructors..self.implicit_start
    }
}

pub(super) struct Rows {
    pub rows: Vec<Row>,
    pub per_type: Vec<TypeRows>,
    pub enum_values: Vec<i64>,
}

impl Rows {
    pub fn build(
        model: &CatalogModel,
        types: &TypeIndex,
        names: &Names,
        pools: &mut Pools,
    ) -> Result<Rows, WriteError> {
        let mut out = Rows {
            rows: Vec::new(),
            per_type: Vec::new(),
            enum_values: Vec::new(),
        };
        for (id, &position) in types.order.iter().enumerate() {
            let ty = &model.types[position];
            let owner = Owner {
                id: u32::try_from(id).map_err(|_| too_many(Group::Types, id))?,
                name: &ty.name,
                names,
                types,
            };
            let start = row_position(out.rows.len())?;
            let mut parts: [Vec<&MemberModel>; 4] = Default::default();
            for member in &ty.members {
                parts[part_of(member)].push(member);
            }
            let mut placed = TypeRows {
                start,
                ..TypeRows::default()
            };
            for (number, part) in parts.iter_mut().enumerate() {
                part.sort_by_key(|member| names.id(&member.name).unwrap_or(u32::MAX));
                for member in part.iter() {
                    let row = make_row(member, &owner, pools)?;
                    out.rows.push(row);
                    if let Some(value) = member.enum_value {
                        out.enum_values.push(value);
                    }
                }
                let at = row_position(out.rows.len())?;
                match number {
                    0 => placed.constructors = at - start,
                    1 => placed.enum_values = at - start - placed.constructors,
                    2 => placed.implicit_start = at,
                    _ => placed.end = at,
                }
            }
            if placed.constructors > MAX_CONSTRUCTORS {
                return Err(WriteError::TooMany {
                    what: "constructors of one type",
                    count: placed.constructors as usize,
                    max: MAX_CONSTRUCTORS,
                });
            }
            out.per_type.push(placed);
        }
        Ok(out)
    }
}

fn row_position(count: usize) -> Result<u32, WriteError> {
    u32::try_from(count).map_err(|_| too_many(Group::Members, count))
}

/// 0 constructors, 1 enum values, 2 other members, 3 implicit members.
fn part_of(member: &MemberModel) -> usize {
    if member.is_implicit {
        3
    } else {
        match member.kind {
            BuiltinMemberKind::Constructor => 0,
            BuiltinMemberKind::EnumValue => 1,
            _ => 2,
        }
    }
}

fn access_bits(access: AccessModifier, what: &str, owner: &str) -> Result<u32, WriteError> {
    match access {
        AccessModifier::Public => Ok(1),
        AccessModifier::Protected => Ok(2),
        _ => Err(WriteError::Invalid(format!(
            "{owner}: {what} is not public or protected"
        ))),
    }
}

/// What a row needs from the type that owns it.
struct Owner<'a> {
    id: u32,
    name: &'a str,
    names: &'a Names,
    types: &'a TypeIndex,
}

fn make_row(member: &MemberModel, owner: &Owner<'_>, pools: &mut Pools) -> Result<Row, WriteError> {
    let context = format!("{}:{}", owner.name, member.name);
    check_member(member, &context)?;
    let is_protected = access_bits(member.access, "the access of a member", &context)? == 2;
    let mut flags = member.kind.bits();
    for (set, bit) in [
        (is_protected, member_flags::PROTECTED),
        (member.is_static, member_flags::STATIC),
        (member.is_abstract, member_flags::ABSTRACT),
        (member.is_final, member_flags::FINAL),
        (member.is_override, member_flags::OVERRIDE),
        (member.is_docs_only, member_flags::DOCS_ONLY),
        (member.is_implicit, member_flags::IMPLICIT),
    ] {
        if set {
            flags |= bit;
        }
    }
    for (accessor, shift) in [
        (member.getter, member_flags::GETTER_SHIFT),
        (member.setter, member_flags::SETTER_SHIFT),
    ] {
        if let Some(access) = accessor {
            flags |= access_bits(access, "an accessor", &context)? << shift;
        }
    }
    Ok(Row {
        owner: owner.id,
        name: owner.names.id(&member.name)?,
        flags,
        ty: pools.type_ref(&member.ty, owner.types, &context)?,
        list: pools.list(&member.params, owner.types, &context)?,
        kind: member.kind,
        is_docs_only: member.is_docs_only,
        is_protected,
    })
}

/// The rules that the blob keeps for a row, with a message that names the row.
fn check_member(member: &MemberModel, context: &str) -> Result<(), WriteError> {
    let invalid = |why: &str| Err(WriteError::Invalid(format!("{context}: {why}")));
    let has_value = member.enum_value.is_some();
    if has_value != (member.kind == BuiltinMemberKind::EnumValue) {
        return invalid("an enum value has a number and no other row has one");
    }
    let void = member.ty == TypeRefModel::Void;
    let needs_void = matches!(
        member.kind,
        BuiltinMemberKind::Constructor | BuiltinMemberKind::Event
    );
    if needs_void && !void {
        return invalid("the type of a constructor and of an event is VOID");
    }
    if member.is_implicit && member.kind != BuiltinMemberKind::Method {
        return invalid("an implicit row is a method");
    }
    if (member.getter.is_some() || member.setter.is_some())
        && member.kind != BuiltinMemberKind::Property
    {
        return invalid("only a property has a getter or a setter");
    }
    Ok(())
}
