//! A count of the directives and attributes of some `.df` trees, and the list
//! of the attributes that the model does not read.

use std::collections::BTreeMap;

use super::{DfTree, ObjectKind, Verb};

/// How many directives and attributes a set of trees holds.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct Inventory {
    directives: BTreeMap<(Verb, ObjectKind), u64>,
    attributes: BTreeMap<(Verb, ObjectKind, String), u64>,
}

/// Counts the directives of `trees` by verb and object, and their attributes by
/// verb, object and keyword in upper case.
#[must_use]
pub fn inventory<'a>(trees: impl IntoIterator<Item = &'a DfTree>) -> Inventory {
    let mut counts = Inventory::default();
    for tree in trees {
        for directive in tree.directives() {
            *counts
                .directives
                .entry((directive.verb, directive.object))
                .or_default() += 1;
            for attribute in &directive.attributes {
                let name = attribute.name(tree).to_ascii_uppercase();
                *counts
                    .attributes
                    .entry((directive.verb, directive.object, name))
                    .or_default() += 1;
            }
        }
    }
    counts
}

impl Inventory {
    /// The directives with their count, by verb and object.
    pub fn directives(&self) -> impl Iterator<Item = (Verb, ObjectKind, u64)> + '_ {
        self.directives
            .iter()
            .map(|(&(verb, object), &count)| (verb, object, count))
    }

    /// The attributes with their count, by verb, object and upper case keyword.
    pub fn attributes(&self) -> impl Iterator<Item = (Verb, ObjectKind, &str, u64)> + '_ {
        self.attributes
            .iter()
            .map(|((verb, object, name), &count)| (*verb, *object, name.as_str(), count))
    }

    /// The attributes whose value the model does not keep, by object and
    /// keyword, with the number of times each one appears. The model keeps
    /// the attributes of `ADD` and `UPDATE` directives that the grammar marks
    /// as read; a `CHANGE` has none of them, and neither has an
    /// `ADD DATABASE` or `ADD CONSTRAINT`.
    #[must_use]
    pub fn unread(&self) -> Vec<(ObjectKind, &str, u64)> {
        let mut unread: BTreeMap<(ObjectKind, &str), u64> = BTreeMap::new();
        for (verb, object, name, count) in self.attributes() {
            let read = matches!(verb, Verb::Add | Verb::Update)
                && object.attribute(name).is_some_and(|spec| spec.read);
            if !read {
                *unread.entry((object, name)).or_default() += count;
            }
        }
        unread
            .into_iter()
            .map(|((object, name), count)| (object, name, count))
            .collect()
    }
}
