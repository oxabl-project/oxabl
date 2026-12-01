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

mod condition;
mod expr;
pub mod format;
mod handlers;
mod item;
mod read;
#[cfg(test)]
mod scripted;
mod set;
mod setvar;

pub use condition::FrameScope;
pub use expr::{EXPRESSION_CHARS_MAX, validate};
pub use item::{Element, Expand, Item, items_of_reply};
pub use read::{FrameData, Watches};
pub use setvar::{Kind, Setting};

use oxabl_debug::AssignKind;
use std::collections::{BTreeMap, VecDeque};

/// The references that one stop can hand out.
pub const HANDLES_MAX: usize = 4096;

/// The most variables that one `variables` response holds. A client that asks for more, or for
/// no count, gets this many and a last entry that says how many were left out.
pub const PAGE_MAX: usize = 1000;

/// The frames whose lists one stop keeps. A deeper stack asks again for the frames that did not
/// fit.
pub const FRAMES_KEPT_MAX: usize = 16;

/// The value that an item shows when a set in another frame may have changed it and this stop
/// does not ask for it again.
pub const NOT_READ_AGAIN: &str = "(set in another frame; not read again)";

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
    // The frames in the order this stop read them, the oldest first.
    frame_order: VecDeque<usize>,
    // The members that the Variables view showed as data members (not properties), by frame and
    // path in lower case, with the item that the view showed: `evaluate` answers from these and
    // never asks the AVM (`read::plan`).
    data_members: BTreeMap<(usize, String), Item>,
    // The children of a lazy node that the view showed, by reference and name in lower case:
    // `setVariable` names one of them. A lazy node is asked from the AVM, and asking again could run code.
    shown: BTreeMap<(i64, String), (usize, Item)>,
    // The AVM index (newest is 0) of each frame that `stackTrace` shows, by position.
    visible: Option<Vec<usize>>,
    // The AVM indexes of the frames whose source is a class: listing one runs the getters of
    // its object.
    method_frames: Vec<usize>,
}

impl Default for Handles {
    fn default() -> Handles {
        Handles {
            nodes: Vec::new(),
            generation: 1,
            frames: BTreeMap::new(),
            frame_order: VecDeque::new(),
            data_members: BTreeMap::new(),
            shown: BTreeMap::new(),
            visible: None,
            method_frames: Vec::new(),
        }
    }
}

impl Handles {
    /// Ends the stop: its references, its lists and its stack are no longer true.
    pub fn clear(&mut self) {
        self.nodes.clear();
        self.frames.clear();
        self.frame_order.clear();
        self.data_members.clear();
        self.shown.clear();
        self.visible = None;
        self.method_frames.clear();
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

    /// Keeps the lists of a frame. A full table drops the frame it has kept the longest, and only
    /// that one: a stop that reads a frame again would run the getters of a method's object again.
    pub fn keep_frame(&mut self, frame: usize, data: FrameData) {
        if self.frames.insert(frame, data).is_none() {
            self.frame_order.push_back(frame);
        }
        while self.frames.len() > FRAMES_KEPT_MAX {
            let Some(oldest) = self.frame_order.pop_front() else {
                break;
            };
            self.frames.remove(&oldest);
        }
    }

    /// Notes that the item is a data member of the frame (a variable of a class, which a read
    /// cannot run code for), as the Variables view showed it. The item is at its path, `expr`.
    pub fn note_data_member(&mut self, frame: usize, item: Item) {
        let key = (frame, item.expr.to_ascii_lowercase());
        if self.data_members.len() < HANDLES_MAX || self.data_members.contains_key(&key) {
            self.data_members.insert(key, item);
        }
    }

    /// The item that the Variables view showed for the path, when it is a data member.
    #[must_use]
    pub fn data_member(&self, frame: usize, path: &str) -> Option<&Item> {
        self.data_members.get(&(frame, path.to_ascii_lowercase()))
    }

    /// Notes a child of a lazy node that the view showed.
    pub fn note_shown(&mut self, reference: i64, frame: usize, item: Item) {
        let key = (reference, item.name.to_ascii_lowercase());
        if self.shown.len() < HANDLES_MAX || self.shown.contains_key(&key) {
            self.shown.insert(key, (frame, item));
        }
    }

    /// The frame and the item that a `setVariable` request names: a child of a scope, or a child
    /// of a lazy node that the view showed. Nothing for any other name.
    #[must_use]
    pub fn shown(&self, reference: i64, name: &str) -> Option<(usize, Item)> {
        match self.get(reference)? {
            Node::Items { frame, items } => items
                .iter()
                .find(|item| item.name == name)
                .map(|item| (*frame, item.clone())),
            Node::Lazy { .. } => self
                .shown
                .get(&(reference, name.to_ascii_lowercase()))
                .cloned(),
        }
    }

    /// The frames whose lists this stop kept.
    #[must_use]
    pub fn kept_frames(&self) -> Vec<usize> {
        self.frames.keys().copied().collect()
    }

    /// Drops the lists of a frame and what was taken from them, so that the next question about
    /// it reads them again. Only for a frame that is not a method: the lists of a method run the
    /// getters of its object, and a stop reads them once.
    pub fn forget_frame(&mut self, frame: usize) {
        self.frames.remove(&frame);
        self.frame_order.retain(|kept| *kept != frame);
        self.data_members.retain(|(of, _), _| *of != frame);
    }

    /// Writes a value that was set (or read back) into everything that this stop kept for the
    /// target in the frame: the rows of its lists, the items of its scopes and of the nodes that
    /// the view opened, and its data members. Lazy nodes are asked again by the editor.
    pub fn patch_value(
        &mut self,
        frame: usize,
        word: Option<AssignKind>,
        target: &str,
        value: &oxabl_debug::Value,
    ) {
        let shown = &format::display(value);
        let hit = |item: &Item| {
            matches!(&item.setting, Setting::Allowed { word: of, target: name, .. }
                if *of == word && name.eq_ignore_ascii_case(target))
        };
        if let Some(data) = self.frames.get_mut(&frame) {
            data.note_set(word, target, value);
        }
        for node in &mut self.nodes {
            if let Node::Items { frame: of, items } = node
                && *of == frame
            {
                for item in items.iter_mut().filter(|item| hit(item)) {
                    item.value.clone_from(shown);
                }
            }
        }
        for (of, item) in self.shown.values_mut() {
            if *of == frame && hit(item) {
                item.value.clone_from(shown);
            }
        }
        for ((of, _), item) in &mut self.data_members {
            if *of == frame && hit(item) {
                item.value.clone_from(shown);
            }
        }
    }

    /// Says that the target may have changed in the frame and that this stop does not read it
    /// again: everything that the stop kept for the target shows `NOT_READ_AGAIN` for its value.
    /// The frame keeps its lists, so no question lists it a second time.
    pub fn mark_unread(&mut self, frame: usize, word: Option<AssignKind>, target: &str) {
        let value = oxabl_debug::Value::Bare(NOT_READ_AGAIN.to_string());
        self.patch_value(frame, word, target, &value);
    }

    /// The AVM indexes of the visible frames, in the order of the ids that `stackTrace` gave.
    #[must_use]
    pub fn visible_frames(&self) -> Option<&[usize]> {
        self.visible.as_deref()
    }

    /// Keeps the frames of the stack that the editor sees, and which of them are methods.
    pub fn keep_visible_frames(&mut self, indexes: Vec<usize>, methods: Vec<usize>) {
        self.visible = Some(indexes);
        self.method_frames = methods;
    }

    /// Whether the frame is a method, constructor or other member of a class. Its lists run the
    /// getters of the object. A stack that was not read gives `None`.
    #[must_use]
    pub fn is_method_frame(&self, frame: usize) -> Option<bool> {
        self.visible.as_ref()?;
        Some(self.method_frames.contains(&frame))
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
        let tag = Item {
            expr: "oHolder:Tag".into(),
            ..Item::named("Tag", "x", Expand::None)
        };
        handles.note_data_member(1, tag);
        handles.keep_visible_frames(vec![0, 2], vec![2]);
        assert!(handles.frame(1).is_some());
        assert!(handles.data_member(1, "OHOLDER:TAG").is_some());
        assert!(handles.data_member(2, "oHolder:Tag").is_none());
        assert_eq!(handles.visible_frames(), Some(&[0, 2][..]));
        assert_eq!(handles.is_method_frame(2), Some(true));
        assert_eq!(handles.is_method_frame(0), Some(false));
        handles.clear();
        assert!(handles.frame(1).is_none());
        assert!(handles.data_member(1, "oHolder:Tag").is_none());
        assert!(handles.visible_frames().is_none());
        assert_eq!(handles.is_method_frame(2), None);
    }

    #[test]
    fn a_full_table_of_frames_drops_the_oldest_frame_and_only_that_one() {
        let mut handles = Handles::default();
        for frame in 0..=FRAMES_KEPT_MAX {
            handles.keep_frame(frame, FrameData::default());
        }
        assert!(handles.frame(0).is_none(), "the oldest frame went");
        for frame in 1..=FRAMES_KEPT_MAX {
            assert!(handles.frame(frame).is_some(), "frame {frame} stays");
        }
        // Keeping a frame again does not make it newer, and does not drop another.
        handles.keep_frame(5, FrameData::default());
        assert!(handles.frame(1).is_some());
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

    fn settable(name: &str, word: Option<AssignKind>, value: &str) -> Item {
        let mut item = Item::typed(
            name,
            name.to_string(),
            "INTEGER",
            None,
            &oxabl_debug::Value::Bare(value.into()),
        );
        item.setting = Setting::Allowed {
            word,
            target: name.to_string(),
            kind: Kind::Integer,
        };
        item
    }

    fn value_of(handles: &Handles, reference: i64, name: &str) -> String {
        match handles.get(reference) {
            Some(Node::Items { items, .. }) => items
                .iter()
                .find(|item| item.name == name)
                .map(|item| item.value.clone())
                .unwrap_or_default(),
            _ => String::new(),
        }
    }

    #[test]
    fn a_value_that_was_set_is_written_into_each_copy_of_its_frame_and_of_no_other() {
        let variable = Some(AssignKind::Variable);
        let mut handles = Handles::default();
        let first = handles.items(0, vec![settable("iNum", variable, "1")]);
        let other = handles.items(1, vec![settable("iNum", variable, "1")]);
        let parameter = handles.items(0, vec![settable("iNum", Some(AssignKind::Parameter), "1")]);
        handles.note_shown(first, 0, settable("[1]", variable, "1"));
        handles.note_data_member(0, settable("iNum", variable, "1"));
        handles.keep_frame(0, FrameData::default());
        handles.patch_value(0, variable, "iNum", &oxabl_debug::Value::Bare("9".into()));
        assert_eq!(value_of(&handles, first, "iNum"), "9");
        // Another frame, and another word, name other storage.
        assert_eq!(value_of(&handles, other, "iNum"), "1");
        assert_eq!(value_of(&handles, parameter, "iNum"), "1");
        assert_eq!(
            handles.data_member(0, "iNum").map(|i| i.value.as_str()),
            Some("9")
        );
        // A frame that gave no value loses its lists and its data members.
        assert_eq!(handles.kept_frames(), vec![0]);
        handles.forget_frame(0);
        assert!(handles.kept_frames().is_empty());
        assert!(handles.data_member(0, "iNum").is_none());
    }
}
