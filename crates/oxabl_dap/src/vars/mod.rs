//! The variables of a stopped program, for the editor: scopes, children of a value, and
//! `evaluate`.
//!
//! The AVM answers a question about the selected frame, and its answers are lists (`list
//! variables`) and one-value queries (`GET-ARRAY`, `GET-FIELDS`, `GET-CLASS-INFO`, `watch`). A
//! `scopes` request asks the lists of one frame at once. What a value expands to is asked only
//! when the editor opens it (`variables`). A `variablesReference` is valid until the program runs
//! on, as the protocol says: the table is emptied at each resume and at each stop.
//!
//! Every answer is bounded: a reference table of `HANDLES_MAX` entries, a page of `PAGE_MAX`
//! variables, a value of `VALUE_CHARS_MAX` characters, `WATCHES_MAX` different watch expressions,
//! and the frame limit of the client for what the AVM sends.

mod expr;
pub mod format;
mod handlers;
mod item;
mod read;

pub use expr::{EXPRESSION_CHARS_MAX, validate};
pub use item::{Element, Expand, Item, items_of_reply};
pub use read::Watches;

/// The references that one stop can hand out.
pub const HANDLES_MAX: usize = 4096;

/// The most variables that one `variables` response holds. A client that asks for more, or for
/// no count, gets this many and a last entry that says how many were left out.
pub const PAGE_MAX: usize = 1000;

/// What a `variablesReference` stands for.
#[derive(Debug, Clone)]
pub enum Node {
    /// The children are known (a scope).
    Items { frame: usize, items: Vec<Item> },
    /// The children are asked from the AVM when the editor opens the node.
    Lazy { frame: usize, expand: Expand },
}

/// The table of the references of one stop. A reference is the index in the table plus one, and
/// 0 means that a value has no children.
#[derive(Debug, Default)]
pub struct Handles {
    nodes: Vec<Node>,
}

impl Handles {
    pub fn clear(&mut self) {
        self.nodes.clear();
    }

    #[must_use]
    pub fn len(&self) -> usize {
        self.nodes.len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.nodes.is_empty()
    }

    // 0 when the table is full: the value shows, and cannot be opened.
    fn push(&mut self, node: Node) -> i64 {
        if self.nodes.len() >= HANDLES_MAX {
            return 0;
        }
        self.nodes.push(node);
        i64::try_from(self.nodes.len()).unwrap_or(0)
    }

    pub fn items(&mut self, frame: usize, items: Vec<Item>) -> i64 {
        self.push(Node::Items { frame, items })
    }

    pub fn lazy(&mut self, frame: usize, expand: Expand) -> i64 {
        self.push(Node::Lazy { frame, expand })
    }

    /// The node of a reference, if the table has it.
    #[must_use]
    pub fn get(&self, reference: i64) -> Option<&Node> {
        let index = usize::try_from(reference.checked_sub(1)?).ok()?;
        self.nodes.get(index)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_reference_is_its_place_plus_one_and_zero_is_no_children() {
        let mut handles = Handles::default();
        let first = handles.lazy(0, Expand::Buffer("ttOrder".into()));
        let second = handles.items(1, Vec::new());
        assert_eq!((first, second), (1, 2));
        assert!(matches!(handles.get(2), Some(Node::Items { frame: 1, .. })));
        assert!(handles.get(0).is_none());
        assert!(handles.get(3).is_none());
        assert!(handles.get(-1).is_none());
        handles.clear();
        assert!(handles.get(1).is_none());
    }

    #[test]
    fn a_full_table_gives_no_reference() {
        let mut handles = Handles::default();
        for _ in 0..HANDLES_MAX {
            assert!(handles.lazy(0, Expand::Buffer("t".into())) > 0);
        }
        assert_eq!(handles.lazy(0, Expand::Buffer("t".into())), 0);
        assert_eq!(handles.len(), HANDLES_MAX);
    }
}
