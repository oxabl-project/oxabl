//! The member filter of the import (`docs/design/builtin-catalog.md`, "The filter").
//!
//! The repository ships the documented surface of the built-in classes and nothing else. A
//! reflected member stays only when a page of the crawl lists its name on the type or on a
//! supertype. Every other member is dropped before the catalog is written, so no file holds the
//! name of a member that no page lists, or of a member that is private or package at runtime.

use super::dump::{Member, MemberKind, Node, Reflected, TypeKind, fold};
use crate::builtin_class_table;
use crate::progress_docs::{BuiltinIndex, is_identifier, strip_type_prefix};
use std::collections::{HashMap, HashSet};
use std::path::Path;

/// The methods that the AVM gives every enum, and every flags enum, whether a page lists them or
/// not. The ABL Reference describes them for every enum.
const ENUM_IMPLICIT: &[&str] = &["getenum"];
const FLAGS_ENUM_IMPLICIT: &[&str] = &["setflag", "unsetflag", "toggleflag"];

/// The member names that each documented type lists, by folded type name.
pub struct Pages {
    by_type: HashMap<String, HashSet<String>>,
}

impl Pages {
    pub fn read(path: &Path) -> Result<Pages, String> {
        let index = builtin_class_table::read_index(path)?;
        Ok(Pages::from_index(&index))
    }

    pub fn from_index(index: &BuiltinIndex) -> Pages {
        let mut by_type = HashMap::with_capacity(index.types.len());
        for (name, entry) in &index.types {
            let base = name.split_once('<').map_or(name.as_str(), |(base, _)| base);
            let listed = entry
                .methods
                .iter()
                .chain(&entry.properties)
                .chain(&entry.events)
                .map(|member| strip_type_prefix(&member.name))
                .filter(|member| is_identifier(member))
                .map(fold)
                .collect();
            by_type.insert(fold(base), listed);
        }
        Pages { by_type }
    }

    /// The names of the page of the type, or `None` when no page documents it.
    pub fn page(&self, folded_type: &str) -> Option<&HashSet<String>> {
        self.by_type.get(folded_type)
    }
}

/// What the filter dropped from one type. The names are never kept.
#[derive(Default, Clone, Copy)]
pub struct Dropped {
    /// Public or protected members that no page lists.
    pub unlisted: usize,
    /// Private and package members, which the dump lists only to be counted.
    pub hidden: usize,
}

/// The type after the filter, and what the filter dropped.
pub struct Filtered {
    pub reflected: Reflected,
    pub dropped: Dropped,
}

/// The folded names of the direct supertypes of `t`.
pub fn direct_supertypes(t: &Reflected) -> Vec<String> {
    let mut names = Vec::new();
    for node in t.super_class.iter().chain(&t.implements) {
        if let Node::Class { name, .. } = &node.value {
            names.push(fold(name));
        }
    }
    names
}

/// Keep the documented surface of `t`.
///
/// `own` is the page of the type, and `above` the pages of its supertypes, transitive. A type
/// with no page (`own` is `None`) keeps no member.
pub fn filter(
    t: &Reflected,
    own: Option<&HashSet<String>>,
    above: &[&HashSet<String>],
) -> Filtered {
    let mut out = t.clone();
    let hidden = t.hidden.len();
    out.hidden = Vec::new();
    let Some(own) = own else {
        let unlisted = t.members.len();
        out.members = Vec::new();
        out.enum_values = Vec::new();
        return Filtered {
            reflected: out,
            dropped: Dropped { unlisted, hidden },
        };
    };
    let listed = |name: &str| own.contains(name) || above.iter().any(|page| page.contains(name));
    out.members = t
        .members
        .iter()
        .filter(|found| keeps(t, &found.value, &listed))
        .cloned()
        .collect();
    let unlisted = t.members.len() - out.members.len();
    Filtered {
        reflected: out,
        dropped: Dropped { unlisted, hidden },
    }
}

/// A constructor of a documented type, a member whose folded name a page lists, and the implicit
/// members of an enum stay.
fn keeps(t: &Reflected, member: &Member, listed: &dyn Fn(&str) -> bool) -> bool {
    if member.kind == MemberKind::Constructor {
        return true;
    }
    let name = fold(&member.name);
    listed(&name) || implicit(t, member.kind, &name)
}

fn implicit(t: &Reflected, kind: MemberKind, folded: &str) -> bool {
    if kind != MemberKind::Method || t.kind != TypeKind::Enum {
        return false;
    }
    ENUM_IMPLICIT.contains(&folded) || (t.flags.flags_enum && FLAGS_ENUM_IMPLICIT.contains(&folded))
}
