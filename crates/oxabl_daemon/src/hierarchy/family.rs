//! The declarations that a rename of a class member must change together: the
//! member in its class, and the members of that name in the classes it
//! overrides, that override it, or that implement it. See
//! `docs/design/rename.md`.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_index::hierarchy::{
    ClassNode, SubtypeIndex, SuperKey, Supertype, SupertypeRef, builtin_may_declare,
};
use oxabl_pipeline::{Span, Target};
use oxabl_semantic::{IndexName, MemberDescriptor, SymbolKind};

use super::{
    HierarchyUnit, Progress, ReferenceError, SessionHost, check_cancel, class_files, index_gaps,
    place_class, sort_locations, unreadable, unreadable_in, with_index,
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
    /// Each declaration of the name, a method, a property or an event, at the name.
    pub declarations: Vec<Target>,
    pub texts: HashMap<PathBuf, Arc<str>>,
    /// Why the family can be short or wrong. A rename refuses on any.
    pub reasons: Vec<String>,
}

/// Whether `member` is a method, a property or an event named `name`.
fn named_member(member: &MemberDescriptor, name: &IndexName) -> bool {
    member.name == *name
        && matches!(
            member.kind,
            SymbolKind::Function | SymbolKind::Property | SymbolKind::Event
        )
}

/// The classes of the family, found by walking up and down the hierarchy.
struct Walk<'i> {
    wanted: IndexName,
    fresh: Option<IndexName>,
    name: String,
    members: Vec<&'i ClassNode>,
    queue: Vec<&'i ClassNode>,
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
        Walk {
            wanted,
            fresh,
            name: member.name.to_string(),
            members: vec![start],
            queue: vec![start],
            above_seen: Vec::new(),
            visited: vec![start.name.clone()],
        }
    }

    fn joins(&self, node: &ClassNode) -> bool {
        node.members
            .iter()
            .any(|member| named_member(member, &self.wanted))
            && !self.members.iter().any(|known| known.path == node.path)
    }

    /// Follow the supertypes of `node`. A class that declares the name joins.
    fn climb(&mut self, node: &'i ClassNode, index: &'i SubtypeIndex, reasons: &mut Vec<String>) {
        let mut up: Vec<&SupertypeRef> = node.supertypes.iter().collect();
        while let Some(supertype) = up.pop() {
            let written = supertype.written.as_written();
            match &supertype.resolved {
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
                    if self.joins(above) {
                        self.members.push(above);
                        self.queue.push(above);
                    }
                    up.extend(above.supertypes.iter());
                }
                Supertype::Builtin { name: builtin, .. } => self.builtin(builtin, reasons),
                Supertype::DotNet => reasons.push(format!(
                    "`{written}` is a .NET type, which can declare `{}`",
                    self.name
                )),
                Supertype::Unresolved(why) => reasons.push(format!(
                    "the supertype `{written}` did not resolve ({}), and can declare `{}`",
                    why.describe(),
                    self.name
                )),
            }
        }
    }

    /// A built-in supertype that can declare the old or the new name.
    fn builtin(&self, builtin: &str, reasons: &mut Vec<String>) {
        if let Some(fresh) = &self.fresh
            && builtin_may_declare(builtin, fresh)
        {
            reasons.push(format!(
                "`{}` can be a member of the built-in type `{builtin}`",
                fresh.as_written()
            ));
        }
        if builtin_may_declare(builtin, &self.wanted) {
            reasons.push(format!(
                "the built-in type `{builtin}` can declare `{}`: it cannot be renamed there",
                self.name
            ));
        }
    }

    /// Follow the subtypes of `node`. A class that declares the name joins.
    fn descend(&mut self, node: &'i ClassNode, index: &'i SubtypeIndex) {
        for below in index.all_subtypes(&SuperKey::Class(node.name.clone(), node.file)) {
            self.visited.push(below.name.clone());
            if self.joins(below) {
                self.members.push(below);
                self.queue.push(below);
            }
        }
    }

    /// A class of the hierarchy that already has the new name.
    fn clashes(&self, index: &SubtypeIndex, reasons: &mut Vec<String>) {
        let Some(fresh) = &self.fresh else { return };
        let others = index.nodes().iter().filter(|node| {
            self.visited.contains(&node.name)
                && !self.members.iter().any(|known| known.path == node.path)
        });
        for node in self.members.iter().copied().chain(others) {
            if node.members.iter().any(|member| member.name == *fresh) {
                reasons.push(format!(
                    "`{}` is already a member of `{}`, which is in the hierarchy of the member",
                    fresh.as_written(),
                    node.name.as_written()
                ));
            }
        }
    }
}

/// The class files whose members named `member.name` form one family with the
/// one in `member.class_path`, and each declaration of the name in them.
///
/// A class joins the family when it declares a method, a property or an event of the
/// name and is a supertype or a subtype of a class in the family. A supertype
/// that does not declare it is passed through. Overloads are not told apart:
/// every declaration of the name in a class of the family is in it. A built-in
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
    if builtin_may_declare("Progress.Lang.Object", &walk.wanted) {
        family.reasons.push(format!(
            "`{}` is a method of Progress.Lang.Object, which every class inherits",
            member.name
        ));
    }
    // A member that no class can override has no family but its class.
    let overridable = start.members.iter().any(|m| {
        named_member(m, &walk.wanted)
            && !m.is_static
            && m.access != oxabl_ast::AccessModifier::Private
    });
    while let Some(node) = walk.queue.pop().filter(|_| overridable) {
        check_cancel(cancel)?;
        walk.climb(node, index, &mut family.reasons);
        walk.descend(node, index);
    }
    walk.clashes(index, &mut family.reasons);
    declarations(unit, &walk, &mut family);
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
        let spans: Vec<Span> = decl
            .methods_named(name)
            .chain(decl.properties_named(name))
            .map(|found| found.selection)
            .collect();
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
