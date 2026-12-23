//! The declarations that a rename of a class member must change together: the
//! member in its class, and the members of that name in the classes it
//! overrides, that override it, or that implement it. See
//! `docs/design/rename.md`, "Members of a class".

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_index::hierarchy::{
    ClassNode, SubtypeIndex, SuperKey, Supertype, SupertypeRef, builtin_lacks, builtin_may_declare,
};
use oxabl_pipeline::{ClassDecl, Span, Target};
use oxabl_semantic::{IndexName, MemberDescriptor, SymbolKind};

use super::{
    HierarchyUnit, NoProgress, Progress, ReferenceError, SessionHost, check_cancel, class_files,
    index_gaps, place_class, sort_locations, unreadable, unreadable_in, with_index,
};

/// The member to rename.
#[derive(Debug, Clone, Copy)]
pub struct Member<'a> {
    /// The class file that declares it.
    pub class_path: &'a Path,
    pub name: &'a str,
    /// The new name, when the rename is to a different name.
    pub new_name: Option<&'a str>,
}

#[derive(Debug, Clone, Default)]
pub struct MemberFamily {
    /// Each declaration of the name, at the name.
    pub declarations: Vec<Target>,
    pub texts: HashMap<PathBuf, Arc<str>>,
    /// Why the family can be short or wrong. A rename refuses on any.
    pub reasons: Vec<String>,
}

/// Whether `member` is a method, property, event or data member named `name`.
fn named_member(member: &MemberDescriptor, name: &IndexName) -> bool {
    member.name == *name
        && matches!(
            member.kind,
            SymbolKind::Function | SymbolKind::Property | SymbolKind::Event | SymbolKind::Variable
        )
}

/// Whether `member` can override or implement another, or be overridden: a data
/// member never does, and a private member is its class's own name.
fn shared_member(member: &MemberDescriptor, name: &IndexName) -> bool {
    named_member(member, name)
        && member.kind != SymbolKind::Variable
        && member.access != oxabl_ast::AccessModifier::Private
}

/// The classes of the family, found by walking up and down the hierarchy.
struct Walk<'i> {
    wanted: IndexName,
    fresh: Option<IndexName>,
    name: String,
    /// What the renamed member of the declaring class is: a method, a data
    /// member, and private in each declaration.
    method: bool,
    data: bool,
    private: bool,
    /// Whether another class can hold a member of the family.
    overridable: bool,
    /// The classes that declare a member of the family.
    members: Vec<&'i ClassNode>,
    queue: Vec<&'i ClassNode>,
    /// The subtypes that inherit a member of the family without declaring it.
    inheritors: Vec<&'i ClassNode>,
    /// Every subtype of a class of `members`.
    subtypes: Vec<&'i ClassNode>,
    above_seen: Vec<(IndexName, oxabl_semantic::IndexedFileId)>,
    visited: Vec<IndexName>,
}

impl<'i> Walk<'i> {
    fn new(member: &Member<'_>, start: &'i ClassNode) -> Self {
        let wanted = IndexName::new(member.name);
        let fresh = member
            .new_name
            .filter(|new| !new.eq_ignore_ascii_case(member.name))
            .map(IndexName::new);
        let overridable = start
            .members
            .iter()
            .any(|found| shared_member(found, &wanted) && !found.is_static);
        let own = || {
            start
                .members
                .iter()
                .filter(|found| named_member(found, &wanted))
        };
        let method = own().any(|found| found.kind == SymbolKind::Function);
        let data = own().any(|found| found.kind == SymbolKind::Variable);
        let private = own().all(|found| found.access == oxabl_ast::AccessModifier::Private);
        Walk {
            method,
            data,
            private,
            wanted,
            fresh,
            name: member.name.to_string(),
            overridable,
            members: vec![start],
            queue: vec![start],
            inheritors: Vec::new(),
            subtypes: Vec::new(),
            above_seen: Vec::new(),
            visited: vec![start.name.clone()],
        }
    }

    fn run(
        &mut self,
        index: &'i SubtypeIndex,
        cancel: &AtomicBool,
        reasons: &mut Vec<String>,
    ) -> Result<(), ReferenceError> {
        loop {
            check_cancel(cancel)?;
            if let Some(node) = self.queue.pop() {
                self.climb(node, false, index, reasons);
                self.descend(node, index);
            } else if let Some(node) = self.inheritors.pop() {
                self.climb(node, true, index, reasons);
            } else {
                return Ok(());
            }
        }
    }

    fn declares(&self, node: &ClassNode) -> bool {
        node.members
            .iter()
            .any(|member| shared_member(member, &self.wanted))
    }

    fn known(&self, node: &ClassNode) -> bool {
        self.members.iter().any(|known| known.path == node.path)
    }

    fn join(&mut self, node: &'i ClassNode) {
        if self.overridable && !self.known(node) && self.declares(node) {
            self.members.push(node);
            self.queue.push(node);
        }
    }

    /// Follow the supertypes of `node`. A class that declares the name joins.
    /// `inherited` says that `node` only inherits the member.
    fn climb(
        &mut self,
        node: &'i ClassNode,
        inherited: bool,
        index: &'i SubtypeIndex,
        reasons: &mut Vec<String>,
    ) {
        let mut up: Vec<&SupertypeRef> = node.supertypes.iter().collect();
        while let Some(supertype) = up.pop() {
            let written = supertype.written.as_written();
            let why = match &supertype.resolved {
                Supertype::Class {
                    name: above_name,
                    file,
                    ..
                } => {
                    if self.above_seen.contains(&(above_name.clone(), *file)) {
                        continue;
                    }
                    self.above_seen.push((above_name.clone(), *file));
                    self.visited.push(above_name.clone());
                    let Some(above) = index.class(above_name, *file) else {
                        reasons.push(format!(
                            "the supertype `{written}` is not in the workspace index"
                        ));
                        continue;
                    };
                    self.join(above);
                    up.extend(above.supertypes.iter());
                    continue;
                }
                Supertype::Builtin { name: builtin, .. } => {
                    self.builtin(builtin, inherited, reasons);
                    continue;
                }
                Supertype::DotNet => format!("`{written}` is a .NET type, which"),
                Supertype::Unresolved(why) => format!(
                    "the supertype `{written}` did not resolve ({}), and",
                    why.describe()
                ),
            };
            // A member with no family only meets the new name there.
            let declared = match (&self.fresh, self.overridable) {
                (_, true) => &self.name,
                (Some(fresh), false) => fresh.as_written(),
                (None, false) => continue,
            };
            reasons.push(format!("{why} can declare `{declared}`"));
        }
    }

    /// A built-in supertype that can declare the old or the new name.
    fn builtin(&self, builtin: &str, inherited: bool, reasons: &mut Vec<String>) {
        // A subtype that only inherits the member is asked what the catalog
        // holds: most built-in interfaces have nothing to do with it.
        let may_declare = |name: &IndexName| {
            builtin_may_declare(builtin, name) && !(inherited && builtin_lacks(builtin, name))
        };
        if let Some(fresh) = &self.fresh
            && may_declare(fresh)
        {
            reasons.push(format!(
                "`{}` can be a member of the built-in type `{builtin}`",
                fresh.as_written()
            ));
        }
        if self.overridable && may_declare(&self.wanted) {
            reasons.push(format!(
                "the built-in type `{builtin}` can declare `{}`: it cannot be renamed there",
                self.name
            ));
        }
    }

    /// Follow the subtypes of `node`. A class that declares the name joins.
    fn descend(&mut self, node: &'i ClassNode, index: &'i SubtypeIndex) {
        for below in index.all_subtypes(&SuperKey::Class(node.name.clone(), node.file)) {
            if self.subtypes.iter().any(|known| known.path == below.path) {
                continue;
            }
            self.subtypes.push(below);
            self.visited.push(below.name.clone());
            self.join(below);
            if self.overridable && !self.known(below) {
                self.inheritors.push(below);
            }
        }
    }

    /// Whether OpenEdge compiles the renamed member beside `other`, a member of
    /// the new name, in its own class (`own`) or in another of the hierarchy.
    fn shares_a_name_with(&self, other: &MemberDescriptor, own: bool) -> bool {
        let private_pair = !own
            && self.private
            && (self.data || self.method)
            && other.access == oxabl_ast::AccessModifier::Private;
        private_pair || (self.data && other.kind == SymbolKind::Function)
    }

    /// A class of the hierarchy that already has the new name.
    fn clashes(&self, index: &SubtypeIndex, reasons: &mut Vec<String>) {
        let Some(fresh) = &self.fresh else { return };
        if self.method && builtin_may_declare("Progress.Lang.Object", fresh) {
            reasons.push(format!(
                "`{}` is a method of Progress.Lang.Object, which every class inherits",
                fresh.as_written()
            ));
        }
        let others = index
            .nodes()
            .iter()
            .filter(|node| self.visited.contains(&node.name) && !self.known(node));
        let declaring = self.members.first().map(|node| &node.path);
        for node in self.members.iter().copied().chain(others) {
            let own = declaring == Some(&node.path);
            let taken = node
                .members
                .iter()
                .any(|member| member.name == *fresh && !self.shares_a_name_with(member, own));
            if taken {
                reasons.push(format!(
                    "`{}` is already a member of `{}`, which is in the hierarchy of the member",
                    fresh.as_written(),
                    node.name.as_written()
                ));
            }
        }
    }
}

/// The name of a property or a data member is part of the serialized form of
/// an object of a `SERIALIZABLE` class, so a rename of it changes what stored
/// data means.
fn serialized(
    unit: &HierarchyUnit<'_>,
    walk: &Walk<'_>,
    member: &Member<'_>,
    family: &mut MemberFamily,
) {
    let renamed = member.new_name.is_some_and(|new| new != member.name);
    let data = walk.members.iter().any(|node| {
        node.members.iter().any(|found| {
            named_member(found, &walk.wanted)
                && matches!(found.kind, SymbolKind::Property | SymbolKind::Variable)
        })
    });
    if !(renamed && data) {
        return;
    }
    for node in walk.members.iter().chain(&walk.subtypes) {
        let declared = place_class(unit, &node.path, &mut family.texts);
        if declared.is_some_and(|class| class.serializable) {
            family.reasons.push(format!(
                "`{}` is SERIALIZABLE: `{}` is part of the serialized form of its objects, and \
                 data that holds the old name can fail to read",
                node.name.as_written(),
                walk.name
            ));
        }
    }
}

/// The class files whose members named `member.name` form one family with the
/// one in `member.class_path`, and each declaration of the name in them.
///
/// A class joins the family when it declares a method, property or event of the
/// name that is not private, and is a supertype of a class that has the member,
/// declared or inherited, or a subtype of a class in the family. A data member,
/// and a static or private member, has no family but its class. Overloads are
/// not told apart: every declaration of the name in a class of the family is in
/// it. A built-in
/// or unresolved supertype that can declare the name, a class whose members are
/// not all known, and a declaration that the file does not show are reasons to
/// refuse, never left out. Blocks until a workspace pass is current and the
/// subtype index is built, so callers keep it off the LSP thread.
pub fn member_family(
    host: &SessionHost,
    session_root: &Path,
    member: &Member<'_>,
    cancel: &AtomicBool,
    progress: &dyn Progress,
) -> Result<MemberFamily, ReferenceError> {
    let found = class_files(host, session_root, cancel, progress)?;
    let graph = found.graph.clone();
    let cannot_be_read = unreadable_in(graph.as_deref());
    let (mut family, pass_gaps) = with_index(
        host,
        session_root,
        found,
        cancel,
        progress,
        |unit, index| family_in(unit, index, member, &cannot_be_read, cancel),
    )?;
    // A class file that oxabl cannot read is named by the references search of
    // the rename, which skips it.
    family.reasons.extend(
        pass_gaps
            .into_iter()
            .filter(|gap| !gap.unreadable)
            .map(|gap| gap.reason),
    );
    sort_locations(&mut family.declarations);
    Ok(family)
}

fn family_in(
    unit: &HierarchyUnit<'_>,
    index: &SubtypeIndex,
    member: &Member<'_>,
    cannot_be_read: &dyn Fn(&Path) -> bool,
    cancel: &AtomicBool,
) -> Result<MemberFamily, ReferenceError> {
    let mut family = MemberFamily::default();
    let facts = unit.facts(member.class_path);
    let Some(class) = facts.classes.first().filter(|_| facts.parsed) else {
        family.reasons.push(unreadable(member.class_path));
        return Ok(family);
    };
    let Some(start) = index.class(&class.descriptor.name, facts.file) else {
        family.reasons.push(format!(
            "`{}` is not a class of the workspace index",
            class.descriptor.name.as_written()
        ));
        return Ok(family);
    };
    let mut walk = Walk::new(member, start);
    if walk.method && builtin_may_declare("Progress.Lang.Object", &walk.wanted) {
        family.reasons.push(format!(
            "`{}` is a method of Progress.Lang.Object, which every class inherits",
            member.name
        ));
    }
    walk.run(index, cancel, &mut family.reasons)?;
    walk.clashes(index, &mut family.reasons);
    declarations(unit, &walk, &mut family);
    serialized(unit, &walk, member, &mut family);
    // A class file that oxabl cannot read is named by the references search of
    // the rename, which skips it.
    family.reasons.extend(
        index_gaps(index, &walk.visited, cannot_be_read)
            .into_iter()
            .filter(|gap| !gap.unreadable)
            .map(|gap| gap.reason),
    );
    Ok(family)
}

/// What the hierarchy says about the rename of a class.
#[derive(Debug, Clone, Default)]
pub(crate) struct ClassFacts {
    /// Whether the class or a supertype has, or can have, a public static
    /// member, which a type name reaches.
    pub statics: bool,
    /// The class or the subtype that is `SERIALIZABLE`.
    pub serializable: Option<String>,
    /// Why the facts can be wrong.
    pub reasons: Vec<String>,
}

/// The [`ClassFacts`] of the class that `class_path` declares. Blocks as
/// [`member_family`] does.
pub(crate) fn class_facts(
    host: &SessionHost,
    session_root: &Path,
    class_path: &Path,
    cancel: &AtomicBool,
) -> Result<ClassFacts, ReferenceError> {
    let found = class_files(host, session_root, cancel, &NoProgress)?;
    let (mut facts, pass_gaps) = with_index(
        host,
        session_root,
        found,
        cancel,
        &NoProgress,
        |unit, index| class_facts_in(unit, index, class_path, cancel),
    )?;
    facts.reasons.extend(
        pass_gaps
            .into_iter()
            .filter(|gap| !gap.unreadable)
            .map(|gap| gap.reason),
    );
    Ok(facts)
}

fn class_facts_in(
    unit: &HierarchyUnit<'_>,
    index: &SubtypeIndex,
    class_path: &Path,
    cancel: &AtomicBool,
) -> Result<ClassFacts, ReferenceError> {
    let mut facts = ClassFacts::default();
    let file = unit.facts(class_path);
    let start = file
        .classes
        .first()
        .filter(|_| file.parsed)
        .and_then(|class| index.class(&class.descriptor.name, file.file));
    let Some(start) = start else {
        facts.reasons.push(unreadable(class_path));
        return Ok(facts);
    };
    let mut texts = HashMap::new();
    let below = index.all_subtypes(&SuperKey::Class(start.name.clone(), start.file));
    for node in std::iter::once(start).chain(below) {
        check_cancel(cancel)?;
        if place_class(unit, &node.path, &mut texts).is_some_and(|class| class.serializable) {
            facts.serializable = Some(node.name.as_written().to_string());
            break;
        }
    }
    let mut seen = Vec::new();
    let mut above = vec![start];
    while let Some(node) = above.pop() {
        check_cancel(cancel)?;
        facts.statics |= !node.members_complete
            || node.members.iter().any(|member| {
                member.is_static && member.access == oxabl_ast::AccessModifier::Public
            });
        for supertype in &node.supertypes {
            match &supertype.resolved {
                Supertype::Class { name, file, .. } => {
                    if seen.contains(&(name.clone(), *file)) {
                        continue;
                    }
                    seen.push((name.clone(), *file));
                    match index.class(name, *file) {
                        Some(next) => above.push(next),
                        None => facts.statics = true,
                    }
                }
                Supertype::Builtin { .. } => {}
                Supertype::DotNet | Supertype::Unresolved(_) => facts.statics = true,
            }
        }
    }
    Ok(facts)
}

/// The names of the declarations of `name` that `class` writes.
fn member_spans(class: &ClassDecl, name: &str) -> Vec<Span> {
    class
        .methods_named(name)
        .chain(class.properties_named(name))
        .chain(class.data_named(name))
        .map(|found| found.selection)
        .collect()
}

/// Place each declaration of the name in the classes of the family.
fn declarations(unit: &HierarchyUnit<'_>, walk: &Walk<'_>, family: &mut MemberFamily) {
    let name = walk.name.as_str();
    for node in &walk.members {
        if !node.members_complete {
            family.reasons.push(format!(
                "the members of `{}` are not all known: an include or a preprocessor name can \
                 declare `{name}` there",
                node.name.as_written()
            ));
        }
        let Some(decl) = place_class(unit, &node.path, &mut family.texts) else {
            family.reasons.push(unreadable(&node.path));
            continue;
        };
        let spans: Vec<Span> = member_spans(&decl, name);
        let known = node
            .members
            .iter()
            .filter(|found| named_member(found, &walk.wanted))
            .count();
        if spans.len() != known {
            family.reasons.push(format!(
                "oxabl cannot place every `{name}` of `{}`: an include or a preprocessor name \
                 writes one",
                node.name.as_written()
            ));
        }
        family
            .declarations
            .extend(spans.into_iter().map(|span| Target {
                path: node.path.clone(),
                span: Some(span),
            }));
    }
}
