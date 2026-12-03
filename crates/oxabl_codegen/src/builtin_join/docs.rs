//! The documentation-only rows: members that a documentation page lists and that reflection does
//! not give. A type that does not load has only such rows. A type of documentation that is newer
//! than the runtime has such a row for each documented member that the runtime does not have.

use oxabl_semantic::builtin::{AccessModifier, BuiltinMemberKind, ParamMode};

use super::input::{CrawlMember, CrawlParam, CrawlType};
use super::report::{Count, Report};
use super::typeref::{TypeCx, is_identifier, parse_docs, strip_type_prefix};
use crate::builtin_blob::{ExtentModel, MemberModel, ParamModel, TypeRefModel};
use oxabl_semantic::builtin::BuiltinShape;

/// The kind of list of a crawl member.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Section {
    Constructors,
    Methods,
    Properties,
    Events,
}

impl Section {
    fn word(self) -> &'static str {
        match self {
            Section::Constructors => "constructor",
            Section::Methods => "method",
            Section::Properties => "property",
            Section::Events => "event",
        }
    }
}

/// Where the rows go: the type, its outcome in the report, and what its names mean.
pub struct Target<'a> {
    pub owner: &'a str,
    pub simple: &'a str,
    pub outcome: Count,
    pub types: TypeCx<'a>,
}

/// The name of a crawl member as an ABL name, or `None` when the text of the page is no name.
pub fn member_name(raw: &str) -> Option<&str> {
    let bare = strip_type_prefix(raw);
    is_identifier(bare).then_some(bare)
}

/// The rows of every list of a type that does not load, and of its enum constants.
pub fn all_rows(entry: &CrawlType, target: &Target<'_>, report: &mut Report) -> Vec<MemberModel> {
    let mut rows = Vec::new();
    for (section, list) in [
        (Section::Constructors, &entry.constructors),
        (Section::Methods, &entry.methods),
        (Section::Properties, &entry.properties),
        (Section::Events, &entry.events),
    ] {
        rows.extend(rows_of(section, list, target, report, |_| true));
    }
    for name in &entry.enum_members {
        match member_name(name) {
            Some(bare) => rows.push(enum_constant(bare, target, report)),
            None => report.dropped(target.owner, "enum", name),
        }
    }
    rows
}

/// The rows of one list. `wanted` takes the name of a member and says whether it has a row.
pub fn rows_of(
    section: Section,
    list: &[CrawlMember],
    target: &Target<'_>,
    report: &mut Report,
    wanted: impl Fn(&str) -> bool,
) -> Vec<MemberModel> {
    let mut rows = Vec::new();
    for member in list {
        let Some(name) = member_name(&member.name) else {
            report.dropped(target.owner, section.word(), &member.name);
            continue;
        };
        if wanted(name) {
            let row = row_of(section, name, member, target, report);
            report.docs_only(target.outcome, target.owner, &row.name);
            rows.push(row);
        }
    }
    rows
}

fn row_of(
    section: Section,
    name: &str,
    member: &CrawlMember,
    target: &Target<'_>,
    report: &mut Report,
) -> MemberModel {
    let returned = || {
        member
            .return_type
            .as_deref()
            .map(|text| parse_docs(text, &target.types))
    };
    let (kind, name, ty) = match section {
        Section::Constructors => (
            BuiltinMemberKind::Constructor,
            target.simple,
            TypeRefModel::Void,
        ),
        Section::Methods => (
            BuiltinMemberKind::Method,
            name,
            returned().unwrap_or(TypeRefModel::Void),
        ),
        Section::Properties => (
            BuiltinMemberKind::Property,
            name,
            returned().unwrap_or(TypeRefModel::Unknown),
        ),
        Section::Events => (BuiltinMemberKind::Event, name, TypeRefModel::Void),
    };
    let mut row = MemberModel::new(name, kind, ty);
    row.is_docs_only = true;
    row.is_static = member.is_static;
    row.is_abstract = member.is_abstract;
    row.is_final = member.is_final;
    if section == Section::Properties {
        row.getter = Some(AccessModifier::Public);
    }
    if section != Section::Properties {
        row.params = params(&member.params, target, report);
    }
    row
}

/// An enum constant that a page lists is a static property of its enum. The page gives no number.
fn enum_constant(name: &str, target: &Target<'_>, report: &mut Report) -> MemberModel {
    let ty = TypeRefModel::Class(target.owner.to_string(), ExtentModel::Scalar);
    let mut row = MemberModel::new(name, BuiltinMemberKind::Property, ty);
    row.is_docs_only = true;
    row.is_static = true;
    row.getter = Some(AccessModifier::Public);
    report.docs_only(target.outcome, target.owner, name);
    row
}

/// The parameters of a page. A page names no direction, so a parameter is an input, and a
/// `BUFFER` has none. A parameter with no usable name is `arg` and its position.
fn params(list: &[CrawlParam], target: &Target<'_>, report: &mut Report) -> Vec<ParamModel> {
    let mut out = Vec::with_capacity(list.len());
    for (position, found) in list.iter().enumerate() {
        let name = match &found.name {
            Some(name) if is_identifier(name) => name.clone(),
            _ => {
                report.add(Count::DocsParamWithoutName, 1);
                format!("arg{}", position + 1)
            }
        };
        let ty = parse_docs(&found.type_name, &target.types);
        let mut param = ParamModel::new(&name, ParamMode::Input, ty);
        if param.ty == TypeRefModel::Shape(BuiltinShape::Buffer) {
            param.mode = None;
        }
        out.push(param);
    }
    out
}
