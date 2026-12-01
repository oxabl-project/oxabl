//! The breakpoints of the editor, kept by file, and what the AVM did with each of them.
//!
//! The AVM takes the whole set with each `break`, and the editor sends one file at a time, so
//! the book holds the set of each file and sends their union. The ids are the adapter's own: the
//! AVM picks its ids, and an id must stay the same for a breakpoint across the requests of the
//! editor.

use std::collections::{BTreeMap, HashMap, HashSet};

use oxabl_debug::{Breakpoint, BreakpointRequest, BreakpointStatus};
use serde_json::{Value, json};

/// The most breakpoints the adapter holds in all files. A request over it is refused.
pub const BREAKPOINTS_MAX: usize = 4096;

/// What the editor is told about a breakpoint.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct View {
    pub id: i64,
    pub path: String,
    pub requested_line: u32,
    pub verified: bool,
    pub line: u32,
    pub message: Option<String>,
}

impl View {
    #[must_use]
    pub fn to_json(&self) -> Value {
        let mut body = json!({"id": self.id, "verified": self.verified, "line": self.line});
        if let Some(message) = &self.message {
            body["message"] = json!(message);
        }
        body
    }
}

#[derive(Debug, Default, Clone)]
pub struct Book {
    files: BTreeMap<String, Vec<u32>>,
    ids: HashMap<(String, u32), i64>,
    next_id: i64,
    // What the editor was last told, by id.
    told: HashMap<i64, (bool, u32, Option<String>)>,
}

impl Book {
    /// Replaces the breakpoints of one file.
    ///
    /// # Errors
    ///
    /// The text of the refusal when the set would hold more than `BREAKPOINTS_MAX`.
    pub fn set_file(&mut self, path: &str, lines: Vec<u32>) -> Result<(), String> {
        let others: usize = self
            .files
            .iter()
            .filter(|(other, _)| other.as_str() != path)
            .map(|(_, lines)| lines.len())
            .sum();
        if others + lines.len() > BREAKPOINTS_MAX {
            return Err(format!("more than {BREAKPOINTS_MAX} breakpoints"));
        }
        // The ids and the told states of lines that are gone go with them, so the tables never
        // hold more than the set does.
        let kept: HashSet<u32> = lines.iter().copied().collect();
        let told = &mut self.told;
        self.ids.retain(|(file, line), id| {
            let keep = file != path || kept.contains(line);
            if !keep {
                told.remove(id);
            }
            keep
        });
        if lines.is_empty() {
            self.files.remove(path);
        } else {
            self.files.insert(path.to_string(), lines);
        }
        assert!(self.ids.len() <= BREAKPOINTS_MAX);
        Ok(())
    }

    /// The whole set, in the order that `views` reads the table back.
    #[must_use]
    pub fn requests(&self) -> Vec<BreakpointRequest> {
        self.files
            .iter()
            .flat_map(|(path, lines)| {
                lines.iter().map(|&line| BreakpointRequest {
                    path: path.clone(),
                    line,
                })
            })
            .collect()
    }

    /// The breakpoints of a table that answers `requests()`, with their ids.
    pub fn views(&mut self, table: &[Breakpoint]) -> Vec<View> {
        table
            .iter()
            .map(|breakpoint| {
                let id = self.id_of(&breakpoint.path, breakpoint.requested_line);
                let (verified, line, message) = status_of(breakpoint);
                View {
                    id,
                    path: breakpoint.path.clone(),
                    requested_line: breakpoint.requested_line,
                    verified,
                    line,
                    message,
                }
            })
            .collect()
    }

    fn id_of(&mut self, path: &str, line: u32) -> i64 {
        if let Some(&id) = self.ids.get(&(path.to_string(), line)) {
            return id;
        }
        self.next_id += 1;
        self.ids.insert((path.to_string(), line), self.next_id);
        self.next_id
    }

    /// Notes that the editor has been told these states.
    pub fn tell(&mut self, views: &[View]) {
        for view in views {
            self.told
                .insert(view.id, (view.verified, view.line, view.message.clone()));
        }
    }

    /// The breakpoints whose state is not the one the editor was told, and the notes that now it
    /// has been told.
    pub fn changes(&mut self, table: &[Breakpoint]) -> Vec<View> {
        let views = self.views(table);
        let changed: Vec<View> = views
            .into_iter()
            .filter(|view| {
                let now = (view.verified, view.line, view.message.clone());
                self.told.get(&view.id).is_some_and(|before| *before != now)
            })
            .collect();
        self.tell(&changed);
        changed
    }
}

fn status_of(breakpoint: &Breakpoint) -> (bool, u32, Option<String>) {
    let requested = breakpoint.requested_line;
    match breakpoint.status {
        BreakpointStatus::Pending => (
            false,
            requested,
            Some(
                "Not confirmed yet: the AVM reports a breakpoint when the program stops in its file."
                    .to_string(),
            ),
        ),
        BreakpointStatus::Verified { .. } => (true, requested, None),
        BreakpointStatus::Moved { line, .. } => (true, line, None),
        BreakpointStatus::Refused => (
            false,
            requested,
            Some("The AVM did not set this breakpoint.".to_string()),
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(path: &str, line: u32, status: BreakpointStatus) -> Breakpoint {
        Breakpoint {
            path: path.to_string(),
            requested_line: line,
            status,
        }
    }

    #[test]
    fn the_set_of_all_files_is_sent_and_a_file_is_replaced_as_a_whole() {
        let mut book = Book::default();
        book.set_file("/w/b.p", vec![3]).unwrap();
        book.set_file("/w/a.p", vec![5, 7]).unwrap();
        let lines: Vec<(String, u32)> = book
            .requests()
            .into_iter()
            .map(|r| (r.path, r.line))
            .collect();
        assert_eq!(
            lines,
            [
                ("/w/a.p".to_string(), 5),
                ("/w/a.p".to_string(), 7),
                ("/w/b.p".to_string(), 3)
            ]
        );
        book.set_file("/w/a.p", Vec::new()).unwrap();
        assert_eq!(book.requests().len(), 1);
    }

    #[test]
    fn the_ids_and_told_states_never_outgrow_the_set() {
        let mut book = Book::default();
        for round in 0..50_u32 {
            let line = round + 1;
            book.set_file("/w/a.p", vec![line]).unwrap();
            let views = book.views(&[entry("/w/a.p", line, BreakpointStatus::Pending)]);
            book.tell(&views);
        }
        assert_eq!(book.ids.len(), 1);
        assert_eq!(book.told.len(), 1);
        // A line that stays keeps its id.
        let kept = book.views(&[entry("/w/a.p", 50, BreakpointStatus::Pending)])[0].id;
        book.set_file("/w/a.p", vec![50, 51]).unwrap();
        let again = book.views(&[entry("/w/a.p", 50, BreakpointStatus::Pending)])[0].id;
        assert_eq!(kept, again);
        book.set_file("/w/a.p", Vec::new()).unwrap();
        assert!(book.ids.is_empty() && book.told.is_empty());
    }

    #[test]
    fn an_id_stays_with_its_breakpoint_across_requests() {
        let mut book = Book::default();
        let first = book.views(&[entry("/w/a.p", 5, BreakpointStatus::Pending)]);
        let second = book.views(&[
            entry("/w/a.p", 9, BreakpointStatus::Pending),
            entry("/w/a.p", 5, BreakpointStatus::Pending),
        ]);
        assert_eq!(second[1].id, first[0].id);
        assert_ne!(second[0].id, first[0].id);
    }

    #[test]
    fn a_status_becomes_a_verified_flag_a_line_and_a_message() {
        let mut book = Book::default();
        let views = book.views(&[
            entry("/w/a.p", 1, BreakpointStatus::Pending),
            entry("/w/a.p", 2, BreakpointStatus::Verified { id: 1 }),
            entry("/w/a.p", 3, BreakpointStatus::Moved { id: 2, line: 8 }),
            entry("/w/a.p", 4, BreakpointStatus::Refused),
        ]);
        let flags: Vec<(bool, u32, bool)> = views
            .iter()
            .map(|v| (v.verified, v.line, v.message.is_some()))
            .collect();
        assert_eq!(
            flags,
            [
                (false, 1, true),
                (true, 2, false),
                (true, 8, false),
                (false, 4, true)
            ]
        );
    }

    #[test]
    fn changes_give_only_what_the_editor_was_not_told() {
        let mut book = Book::default();
        let pending = [entry("/w/a.p", 5, BreakpointStatus::Pending)];
        let told = book.views(&pending);
        book.tell(&told);
        assert!(book.changes(&pending).is_empty());
        let verified = [entry("/w/a.p", 5, BreakpointStatus::Verified { id: 4 })];
        let changed = book.changes(&verified);
        assert_eq!(changed.len(), 1);
        assert!(changed[0].verified);
        assert!(book.changes(&verified).is_empty());
    }

    #[test]
    fn the_set_is_bounded() {
        let mut book = Book::default();
        let lines: Vec<u32> = (1..=u32::try_from(BREAKPOINTS_MAX + 1).unwrap()).collect();
        assert!(book.set_file("/w/a.p", lines).is_err());
        assert!(book.requests().is_empty());
    }
}
