//! The links of the doc comments. The index names the type of a link while the
//! file is read; its member is looked up when every type is in the model.

use std::collections::{BTreeMap, BTreeSet};
use std::rc::Rc;

use oxabl_index::BatchIndex;
use oxabl_semantic::{ClassResolution, ImportContext, WorkspaceIndex};

use crate::doc::link_parts;
use crate::model::{
    Doc, DocLink, Finding, FindingKind, Include, Member, Parameter, ProgramItem, TypeItem, TypeKind,
};

/// The members of `Progress.Lang.Object`, which every class and interface has.
const OBJECT_MEMBERS: [&str; 6] = [
    "clone",
    "equals",
    "getclass",
    "next-sibling",
    "prev-sibling",
    "tostring",
];

fn parameter_docs(parameters: &mut [Parameter], apply: &mut impl FnMut(&mut Doc)) {
    for parameter in parameters {
        parameter
            .doc
            .as_deref_mut()
            .into_iter()
            .for_each(&mut *apply);
    }
}

fn member_docs(member: &mut Member, apply: &mut impl FnMut(&mut Doc)) {
    member.doc.as_deref_mut().into_iter().for_each(&mut *apply);
    parameter_docs(&mut member.parameters, apply);
    for field in member.table.iter_mut().flat_map(|t| &mut t.fields) {
        field.doc.as_deref_mut().into_iter().for_each(&mut *apply);
    }
}

pub(crate) fn type_docs(item: &mut TypeItem, apply: &mut impl FnMut(&mut Doc)) {
    item.doc.as_deref_mut().into_iter().for_each(&mut *apply);
    for value in &mut item.values {
        value.doc.as_deref_mut().into_iter().for_each(&mut *apply);
    }
    for member in &mut item.members {
        member_docs(member, apply);
    }
}

pub(crate) fn program_docs(item: &mut ProgramItem, apply: &mut impl FnMut(&mut Doc)) {
    item.doc.as_deref_mut().into_iter().for_each(&mut *apply);
    parameter_docs(&mut item.parameters, apply);
    for routine in &mut item.routines {
        routine.doc.as_deref_mut().into_iter().for_each(&mut *apply);
        parameter_docs(&mut routine.parameters, apply);
    }
    for shared in &mut item.shared {
        shared.doc.as_deref_mut().into_iter().for_each(&mut *apply);
    }
    for member in &mut item.data {
        member_docs(member, apply);
    }
}

/// Note the folded name of the type that each link of one file names.
pub(crate) fn name_types(
    imports: &ImportContext,
    index: &BatchIndex<'_>,
    types: &mut [TypeItem],
    program: Option<&mut ProgramItem>,
) {
    let mut name = |doc: &mut Doc| {
        for link in &mut doc.links {
            name_type(link, imports, index);
        }
    };
    for item in types {
        type_docs(item, &mut name);
    }
    if let Some(program) = program {
        program_docs(program, &mut name);
    }
}

fn name_type(link: &mut DocLink, imports: &ImportContext, index: &dyn WorkspaceIndex) {
    let (written, _) = link_parts(&link.text);
    if let ClassResolution::Class(class) = imports.resolve_class(written, index) {
        link.class = Some(class.name.as_written().to_string());
    }
}

/// What a link can find in one type.
pub struct LinkedType {
    /// The declared name of the type.
    pub name: String,
    /// The members: lower-case name to declared name.
    pub own: BTreeMap<String, String>,
    /// The names of the supertypes, for [`LinkTypes::linked_type`].
    pub parents: Vec<String>,
    /// Every member it has is in `own` or in a type of `parents`.
    pub whole: bool,
}

/// The types that a link can name.
pub trait LinkTypes {
    /// The type of the full name `name`, spelled as its source has it.
    fn linked_type(&self, name: &str) -> Option<Rc<LinkedType>>;
}

enum Found {
    /// The declared names of the type and of its member.
    Member(String, String),
    Missing,
    /// Not every member is seen.
    Unknown,
}

/// The types of the model by lower-case name.
#[derive(Default)]
struct Names(BTreeMap<String, Rc<LinkedType>>);

impl LinkTypes for Names {
    fn linked_type(&self, name: &str) -> Option<Rc<LinkedType>> {
        self.0.get(&name.to_ascii_lowercase()).cloned()
    }
}

impl Names {
    fn new(types: &[TypeItem]) -> Self {
        let mut names = Names::default();
        for item in types {
            let members = item.members.iter().map(|m| &m.name);
            let own = members
                .chain(item.values.iter().map(|v| &v.name))
                .map(|name| (name.to_ascii_lowercase(), name.clone()))
                .collect();
            let supertypes = &item.inherits;
            let parents: Vec<String> = supertypes
                .iter()
                .filter_map(|s| Some(s.resolved.as_ref()?.to_ascii_lowercase()))
                .collect();
            // An enum has the members of `Progress.Lang.Enum` too.
            let whole =
                item.complete && item.kind != TypeKind::Enum && parents.len() == supertypes.len();
            names
                .0
                .entry(item.name.to_ascii_lowercase())
                .or_insert_with(|| {
                    Rc::new(LinkedType {
                        name: item.name.clone(),
                        own,
                        parents,
                        whole,
                    })
                });
        }
        names
    }
}

/// The member `wanted` of the type `of` or of a type that it inherits.
fn member_of(types: &dyn LinkTypes, of: &str, wanted: &str) -> Found {
    let wanted = wanted.to_ascii_lowercase();
    let mut whole = !OBJECT_MEMBERS.contains(&wanted.as_str());
    let mut seen = BTreeSet::new();
    let mut queue = vec![of.to_string()];
    let mut at = 0;
    // Each type once, so a cycle of `INHERITS` ends.
    while at < queue.len() {
        match types.linked_type(&queue[at]) {
            Some(members) => {
                if let Some(declared) = members.own.get(&wanted) {
                    return Found::Member(members.name.clone(), declared.clone());
                }
                whole &= members.whole;
                for parent in &members.parents {
                    if seen.insert(parent.clone()) {
                        queue.push(parent.clone());
                    }
                }
            }
            None => whole = false,
        }
        at += 1;
    }
    if whole {
        Found::Missing
    } else {
        Found::Unknown
    }
}

/// Where the links of one doc stand.
pub enum LinkScope<'a> {
    /// In a type of this name.
    Type(&'a str),
    /// In a program with these routines and data, lower-case to declared, and
    /// whether they are all of them.
    Program(&'a BTreeMap<String, String>, bool),
    Include,
}

enum TypeFound {
    Model(String),
    /// A class of the workspace that the model does not hold.
    Outside,
    No,
}

fn type_of(
    types: &dyn LinkTypes,
    link: &DocLink,
    written: &str,
    scope: &LinkScope<'_>,
) -> TypeFound {
    // A class names itself without its package.
    if let LinkScope::Type(own) = scope {
        let short = own.rsplit('.').next().unwrap_or(own);
        if short.eq_ignore_ascii_case(written)
            && let Some(found) = types.linked_type(own)
        {
            return TypeFound::Model(found.name.clone());
        }
    }
    let class = link.class.as_deref();
    let found = class
        .and_then(|c| types.linked_type(c))
        .or_else(|| types.linked_type(written));
    match (found, class) {
        (Some(found), _) => TypeFound::Model(found.name.clone()),
        (None, Some(_)) => TypeFound::Outside,
        (None, None) => TypeFound::No,
    }
}

/// Set the target of `link`. `true` when the model knows that it has none.
fn target(types: &dyn LinkTypes, link: &mut DocLink, scope: &LinkScope<'_>) -> bool {
    let text = link.text.clone();
    let (name, member) = link_parts(&text);
    if let Some(wanted) = member {
        return match type_of(types, link, name, scope) {
            TypeFound::Model(of) => match member_of(types, &of, wanted) {
                Found::Member(owner, declared) => {
                    link.ty = Some(owner);
                    link.member = Some(declared);
                    false
                }
                found => {
                    link.ty = Some(of);
                    matches!(found, Found::Missing)
                }
            },
            TypeFound::Outside => false,
            // In a program or an include the index gave nothing to check.
            TypeFound::No => !matches!(scope, LinkScope::Include),
        };
    }
    let folded = name.to_ascii_lowercase();
    let mut known_missing = false;
    match scope {
        LinkScope::Type(own) => {
            let short = own.rsplit('.').next().unwrap_or(own);
            let itself = own.eq_ignore_ascii_case(name) || short.eq_ignore_ascii_case(name);
            if !itself {
                match member_of(types, own, name) {
                    Found::Member(owner, declared) => {
                        link.ty = Some(owner);
                        link.member = Some(declared);
                        return false;
                    }
                    Found::Missing => known_missing = true,
                    Found::Unknown => {}
                }
            }
        }
        LinkScope::Program(own, whole) => {
            if let Some(declared) = own.get(&folded) {
                link.member = Some(declared.clone());
                return false;
            }
            known_missing = *whole;
        }
        LinkScope::Include => {}
    }
    match type_of(types, link, name, scope) {
        TypeFound::Model(of) => {
            link.ty = Some(of);
            false
        }
        TypeFound::Outside => false,
        TypeFound::No => known_missing,
    }
}

/// Give one `link` its target by the rules of the model: it is written where
/// `imports` hold, in `scope`. A link with no target keeps `ty` and `member`
/// empty.
pub fn link_target(
    link: &mut DocLink,
    types: &dyn LinkTypes,
    imports: &ImportContext,
    index: &dyn WorkspaceIndex,
    scope: &LinkScope<'_>,
) {
    name_type(link, imports, index);
    target(types, link, scope);
}

impl Names {
    /// Give each link of `doc` its target. A marked doc keeps every link and
    /// reports those that are broken; another keeps those with a target.
    fn resolve(&self, doc: &mut Doc, scope: &LinkScope<'_>) {
        let marked = doc.marked;
        let mut broken = Vec::new();
        doc.links.retain_mut(|link| {
            let missing = target(self, link, scope);
            if missing && marked {
                broken.push(Finding {
                    kind: FindingKind::UnresolvedLink,
                    name: Some(link.text.clone()),
                });
            }
            marked || link.ty.is_some() || link.member.is_some()
        });
        doc.findings.extend(broken);
    }
}

fn has_links(types: &mut [TypeItem], programs: &mut [ProgramItem], includes: &[Include]) -> bool {
    let mut found = includes
        .iter()
        .any(|i| i.doc.as_ref().is_some_and(|d| !d.links.is_empty()));
    let mut look = |doc: &mut Doc| found |= !doc.links.is_empty();
    for item in types {
        type_docs(item, &mut look);
    }
    for item in programs {
        program_docs(item, &mut look);
    }
    found
}

/// Give the links of the model their targets.
pub(crate) fn link(types: &mut [TypeItem], programs: &mut [ProgramItem], includes: &mut [Include]) {
    if !has_links(types, programs, includes) {
        return;
    }
    let names = Names::new(types);
    for item in types {
        let own = item.name.clone();
        type_docs(item, &mut |doc| names.resolve(doc, &LinkScope::Type(&own)));
    }
    for item in programs {
        let routines = item.routines.iter().map(|r| &r.name);
        let own: BTreeMap<String, String> = routines
            .chain(item.data.iter().map(|d| &d.name))
            .chain(item.shared.iter().map(|s| &s.name))
            .map(|name| (name.to_ascii_lowercase(), name.clone()))
            .collect();
        let whole = item.complete;
        program_docs(item, &mut |doc| {
            names.resolve(doc, &LinkScope::Program(&own, whole));
        });
    }
    for include in includes {
        if let Some(doc) = include.doc.as_deref_mut() {
            names.resolve(doc, &LinkScope::Include);
        }
    }
}
