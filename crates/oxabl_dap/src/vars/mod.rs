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
#[cfg(test)]
mod scripted;

pub use expr::{EXPRESSION_CHARS_MAX, validate};
pub use item::{Element, Expand, Item, items_of_reply};
pub use read::{FrameData, Watches};

use std::collections::{BTreeMap, BTreeSet};

/// The references that one stop can hand out.
pub const HANDLES_MAX: usize = 4096;

/// The most variables that one `variables` response holds. A client that asks for more, or for
/// no count, gets this many and a last entry that says how many were left out.
pub const PAGE_MAX: usize = 1000;

/// The frames whose lists one stop keeps. A deeper stack asks again for the frames that did not
/// fit.
pub const FRAMES_KEPT_MAX: usize = 16;

// A reference holds the number of its stop above the place in the table, so a reference of an
// earlier stop never names a node of this one. 13 bits hold `HANDLES_MAX` places; 17 bits of
// stop number keep the whole reference under 2^31 (the protocol's integer). The number wraps
// after 131,071 stops.
const PLACE_BITS: u32 = 13;
const GENERATION_MAX: u32 = (1 << 17) - 1;

/// What a `variablesReference` stands for.
#[derive(Debug, Clone)]
pub enum Node {
    /// The children are known (a scope).
    Items { frame: usize, items: Vec<Item> },
    /// The children are asked from the AVM when the editor opens the node.
    Lazy { frame: usize, expand: Expand },
}

/// What the adapter keeps for the current stop. It is emptied at every resume and every stop,
/// as the protocol says of references: the program may have changed everything.
#[derive(Debug)]
pub struct Handles {
    nodes: Vec<Node>,
    generation: u32,
    frames: BTreeMap<usize, FrameData>,
    // The members that the Variables view showed as data members (not properties), by frame and
    // path in lower case: `evaluate` may read these (`read::plan`).
    data_members: BTreeSet<(usize, String)>,
    // The AVM index (newest is 0) of each frame that `stackTrace` shows, by position.
    visible: Option<Vec<usize>>,
}

impl Default for Handles {
    fn default() -> Handles {
        Handles {
            nodes: Vec::new(),
            generation: 1,
            frames: BTreeMap::new(),
            data_members: BTreeSet::new(),
            visible: None,
        }
    }
}

impl Handles {
    /// Ends the stop: its references, its lists and its stack are no longer true.
    pub fn clear(&mut self) {
        self.nodes.clear();
        self.frames.clear();
        self.data_members.clear();
        self.visible = None;
        self.generation = if self.generation >= GENERATION_MAX {
            1
        } else {
            self.generation + 1
        };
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
        let place = u32::try_from(self.nodes.len()).unwrap_or(0);
        i64::from((self.generation << PLACE_BITS) | place)
    }

    pub fn items(&mut self, frame: usize, items: Vec<Item>) -> i64 {
        self.push(Node::Items { frame, items })
    }

    pub fn lazy(&mut self, frame: usize, expand: Expand) -> i64 {
        self.push(Node::Lazy { frame, expand })
    }

    /// The node of a reference, if this stop gave it.
    #[must_use]
    pub fn get(&self, reference: i64) -> Option<&Node> {
        let reference = u32::try_from(reference).ok()?;
        if reference >> PLACE_BITS != self.generation {
            return None;
        }
        let place = usize::try_from(reference & ((1 << PLACE_BITS) - 1)).ok()?;
        self.nodes.get(place.checked_sub(1)?)
    }

    /// The lists of a frame, when this stop has read them.
    #[must_use]
    pub fn frame(&self, frame: usize) -> Option<&FrameData> {
        self.frames.get(&frame)
    }

    pub fn keep_frame(&mut self, frame: usize, data: FrameData) {
        if self.frames.len() >= FRAMES_KEPT_MAX {
            self.frames.clear();
        }
        self.frames.insert(frame, data);
    }

    /// Notes that the path is a data member in the frame (a variable of a class, which a read
    /// cannot run code for).
    pub fn note_data_member(&mut self, frame: usize, path: &str) {
        if self.data_members.len() < HANDLES_MAX {
            self.data_members.insert((frame, path.to_ascii_lowercase()));
        }
    }

    #[must_use]
    pub fn is_data_member(&self, frame: usize, path: &str) -> bool {
        self.data_members
            .contains(&(frame, path.to_ascii_lowercase()))
    }

    /// The AVM indexes of the visible frames, in the order of the ids that `stackTrace` gave.
    #[must_use]
    pub fn visible_frames(&self) -> Option<&[usize]> {
        self.visible.as_deref()
    }

    pub fn keep_visible_frames(&mut self, indexes: Vec<usize>) {
        self.visible = Some(indexes);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_reference_names_its_place_and_zero_is_no_children() {
        let mut handles = Handles::default();
        let first = handles.lazy(0, Expand::Buffer("ttOrder".into()));
        let second = handles.items(1, Vec::new());
        assert!(first > 0 && second == first + 1);
        assert!(matches!(
            handles.get(second),
            Some(Node::Items { frame: 1, .. })
        ));
        assert!(matches!(handles.get(first), Some(Node::Lazy { .. })));
        assert!(handles.get(0).is_none());
        assert!(handles.get(second + 1).is_none());
        assert!(handles.get(-1).is_none());
        assert!(handles.get(i64::MAX).is_none());
    }

    #[test]
    fn a_reference_of_an_earlier_stop_names_nothing_in_the_next_one() {
        let mut handles = Handles::default();
        let old = handles.lazy(0, Expand::Buffer("ttOrder".into()));
        handles.clear();
        assert!(handles.get(old).is_none(), "cleared");
        // The next stop hands out the same place: the old reference must not name it.
        let new = handles.items(0, Vec::new());
        assert_ne!(old, new);
        assert!(handles.get(old).is_none());
        assert!(matches!(handles.get(new), Some(Node::Items { .. })));
    }

    #[test]
    fn a_reference_stays_under_the_integer_of_the_protocol() {
        let mut handles = Handles::default();
        for _ in 0..=GENERATION_MAX {
            handles.clear();
        }
        let last = (0..HANDLES_MAX)
            .map(|_| handles.lazy(0, Expand::Buffer("t".into())))
            .last()
            .unwrap_or(0);
        assert!(last > 0 && last < i64::from(i32::MAX), "{last}");
    }

    #[test]
    fn a_stop_keeps_its_frames_and_data_members_until_the_next_one() {
        let mut handles = Handles::default();
        handles.keep_frame(1, FrameData::default());
        handles.note_data_member(1, "oHolder:Tag");
        handles.keep_visible_frames(vec![0, 2]);
        assert!(handles.frame(1).is_some());
        assert!(handles.is_data_member(1, "OHOLDER:TAG"));
        assert!(!handles.is_data_member(2, "oHolder:Tag"));
        assert_eq!(handles.visible_frames(), Some(&[0, 2][..]));
        handles.clear();
        assert!(handles.frame(1).is_none());
        assert!(!handles.is_data_member(1, "oHolder:Tag"));
        assert!(handles.visible_frames().is_none());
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
