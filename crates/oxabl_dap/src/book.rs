//! The breakpoints of the editor, kept by file, and what the AVM did with each of them.
//!
//! The AVM takes the whole set with each `break`, and the editor sends one file at a time, so
//! the book holds the set of each file and sends their union. The ids are the adapter's own: the
//! AVM picks its ids, and an id must stay the same for a breakpoint across the requests of the
//! editor.

use std::collections::{BTreeMap, HashMap, HashSet};

use oxabl_debug::breakpoints::{same_file, same_path};
use oxabl_debug::{Breakpoint, BreakpointRequest, BreakpointStatus};
use serde_json::{Value, json};

use crate::rules::Rule;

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

/// One line the editor asked for, and the reason that the AVM is not asked about it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Line {
    pub number: u32,
    pub refusal: Option<String>,
    /// The condition, the hit count and the log message, which the adapter decides at each stop.
    pub rule: Option<Rule>,
}

/// A breakpoint of the book that a stop may be the stop of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StopAt {
    /// The file of the editor and the line that the editor asked for.
    pub key: (String, u32),
    pub rule: Option<Rule>,
    /// The AVM placed the breakpoint on the line of the stop. When it did not (the listing of
    /// the breakpoint cannot be trusted), the breakpoint only may be the cause.
    pub certain: bool,
}

#[derive(Debug, Clone)]
struct FileSet {
    // The path of the AVM. The requests of a file that has no such path are all refused.
    remote: String,
    lines: Vec<Line>,
    // The lines of the file on this machine, when it can be read.
    extent: Option<u32>,
}

#[derive(Debug, Default, Clone)]
pub struct Book {
    // By the path of the editor.
    files: BTreeMap<String, FileSet>,
    ids: HashMap<(String, u32), i64>,
    next_id: i64,
    // What the editor was last told, by id.
    told: HashMap<i64, (bool, u32, Option<String>)>,
    // Breakpoints that a stop in r-code showed to work: the AVM lists no breakpoint for the
    // debug-list file of such a stop, so the table never confirms them.
    confirmed: HashSet<(String, u32)>,
    // How many times a breakpoint with a rule was reached, by file of the editor and requested
    // line. It restarts when the rule of the line changes, and with the breakpoint.
    hits: HashMap<(String, u32), u64>,
}

impl Book {
    /// Replaces the breakpoints of one file. `remote` is the path of the AVM for it, or the
    /// reason that there is none: each of its lines is then refused and never sent.
    ///
    /// # Errors
    ///
    /// The text of the refusal when the set would hold more than `BREAKPOINTS_MAX`.
    pub fn set_file(
        &mut self,
        path: &str,
        remote: Result<String, String>,
        lines: Vec<Line>,
        extent: Option<u32>,
    ) -> Result<(), String> {
        let others: usize = self
            .files
            .iter()
            .filter(|(other, _)| other.as_str() != path)
            .map(|(_, set)| set.lines.len())
            .sum();
        if others + lines.len() > BREAKPOINTS_MAX {
            return Err(format!("more than {BREAKPOINTS_MAX} breakpoints"));
        }
        // The ids and the told states of lines that are gone go with them, so the tables never
        // hold more than the set does.
        let kept: HashSet<u32> = lines.iter().map(|line| line.number).collect();
        let before: HashMap<u32, Option<Rule>> = self
            .files
            .get(path)
            .map(|set| {
                set.lines
                    .iter()
                    .map(|line| (line.number, line.rule.clone()))
                    .collect()
            })
            .unwrap_or_default();
        let after: HashMap<u32, Option<Rule>> = lines
            .iter()
            .map(|line| (line.number, line.rule.clone()))
            .collect();
        self.hits.retain(|(file, line), _| {
            file != path
                || (matches!(after.get(line), Some(Some(_))) && before.get(line) == after.get(line))
        });
        let told = &mut self.told;
        self.confirmed
            .retain(|(file, line)| file != path || kept.contains(line));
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
            let (remote, lines) = match remote {
                Ok(remote) => (remote, lines),
                Err(reason) => {
                    let refused = lines
                        .into_iter()
                        .map(|line| Line {
                            refusal: Some(reason.clone()),
                            ..line
                        })
                        .collect();
                    (String::new(), refused)
                }
            };
            self.files.insert(
                path.to_string(),
                FileSet {
                    remote,
                    lines,
                    extent,
                },
            );
        }
        assert!(self.ids.len() <= BREAKPOINTS_MAX);
        Ok(())
    }

    /// Notes that a stop in r-code at `line` of `source` (the file of the editor that the PROPATH
    /// gives for the r-code) was a breakpoint of that file. The breakpoint on that line works,
    /// whatever the AVM lists.
    ///
    /// Returns the breakpoint that the stop belongs to, as a certain one: the stop in the debug
    /// list is at its line, so the rule of the breakpoint decides it.
    ///
    /// `source` is a PROPATH entry joined with the name of the r-code, so its spelling may differ
    /// from the editor's: on Windows the separators and the case are not part of the path. When the
    /// editor sent one file in several spellings, the first one with a breakpoint on `line` counts.
    pub fn confirm_in_rcode(&mut self, source: &str, line: u32) -> Option<StopAt> {
        // The editor may name one file in two spellings: the first that holds the line counts.
        let (path, entry) = self
            .files
            .iter()
            .filter(|(path, _)| same_path(path, source))
            .find_map(|(path, set)| {
                let entry = set
                    .lines
                    .iter()
                    .find(|entry| entry.number == line && entry.refusal.is_none())?;
                Some((path, entry))
            })?;
        let found = StopAt {
            key: (path.clone(), line),
            rule: entry.rule.clone(),
            certain: true,
        };
        self.confirmed.insert((path.clone(), line));
        Some(found)
    }

    /// The editor paths that hold breakpoints.
    #[must_use]
    pub fn editor_files(&self) -> Vec<&str> {
        self.files.keys().map(String::as_str).collect()
    }

    /// The whole set that the AVM is asked about, in the order that `views` reads the table back.
    #[must_use]
    pub fn requests(&self) -> Vec<BreakpointRequest> {
        self.files
            .values()
            .flat_map(|set| {
                set.lines
                    .iter()
                    .filter(|line| line.refusal.is_none())
                    .map(|line| BreakpointRequest {
                        path: set.remote.clone(),
                        line: line.number,
                    })
            })
            .collect()
    }

    /// The breakpoints of a table that answers `requests()`, with their ids, in the order of the
    /// files and lines. A line that was refused before the request has its own view.
    pub fn views(&mut self, table: &[Breakpoint]) -> Vec<View> {
        let order: Vec<(String, u32, Option<String>, Option<u32>)> = self
            .files
            .iter()
            .flat_map(|(path, set)| {
                set.lines
                    .iter()
                    .map(|line| (path.clone(), line.number, line.refusal.clone(), set.extent))
            })
            .collect();
        let mut sent = table.iter();
        let mut views = Vec::with_capacity(order.len());
        for (path, line, refusal, extent) in order {
            let id = self.id_of(&path, line);
            let (verified, shown, message) = match (refusal, sent.next()) {
                (Some(reason), _) => (false, line, Some(reason)),
                (None, Some(breakpoint))
                    if breakpoint.status == BreakpointStatus::Pending
                        && self.confirmed.contains(&(path.clone(), line)) =>
                {
                    (true, line, None)
                }
                (None, Some(breakpoint)) => status_of(breakpoint, extent),
                (None, None) => (false, line, Some(NOT_CONFIRMED.to_string())),
            };
            views.push(View {
                id,
                path,
                requested_line: line,
                verified,
                line: shown,
                message,
            });
        }
        views
    }

    /// The breakpoints that a stop in `file` at `line` may belong to, from the table that answers
    /// `requests()` (the same order). A breakpoint whose listing cannot be trusted is listed as
    /// not certain: the AVM may have stopped for it.
    ///
    /// The table and the book are paired by position. When they do not agree (another number of
    /// rows, or a row whose requested line is not the line of its entry: the set changed while
    /// the program ran, and the reply to the `break` that carried the change is not read yet),
    /// the pairing proves nothing and every breakpoint of the file is listed as not certain.
    #[must_use]
    pub fn at_stop(&self, table: &[Breakpoint], file: &str, line: u32) -> Vec<StopAt> {
        let placed: Vec<(&String, &Line, &str)> = self
            .files
            .iter()
            .flat_map(|(path, set)| {
                set.lines
                    .iter()
                    .filter(|entry| entry.refusal.is_none())
                    .map(move |entry| (path, entry, set.remote.as_str()))
            })
            .collect();
        let paired = placed.len() == table.len()
            && placed
                .iter()
                .zip(table)
                .all(|((_, entry, _), listed)| listed.requested_line == entry.number);
        let mut found = Vec::new();
        if !paired {
            for (path, entry, remote) in placed {
                if same_file(remote, file) {
                    found.push(StopAt {
                        key: (path.clone(), entry.number),
                        rule: entry.rule.clone(),
                        certain: false,
                    });
                }
            }
            return found;
        }
        for ((path, entry, _), listed) in placed.into_iter().zip(table) {
            if !same_file(&listed.path, file) {
                continue;
            }
            let certain = match listed.status {
                BreakpointStatus::Verified { .. } => entry.number == line,
                BreakpointStatus::Moved { line: moved, .. } => moved == line,
                BreakpointStatus::Unclear => false,
                BreakpointStatus::Pending | BreakpointStatus::Refused => continue,
            };
            if certain || listed.status == BreakpointStatus::Unclear {
                found.push(StopAt {
                    key: (path.clone(), entry.number),
                    rule: entry.rule.clone(),
                    certain,
                });
            }
        }
        found
    }

    /// The count of hits of a breakpoint with a rule.
    pub fn hits_of(&mut self, key: &(String, u32)) -> &mut u64 {
        assert!(self.hits.len() <= BREAKPOINTS_MAX);
        self.hits.entry(key.clone()).or_insert(0)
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

const NOT_CONFIRMED: &str =
    "Not confirmed yet: the AVM reports a breakpoint when the program stops in its file.";

const UNCLEAR: &str = "The AVM listed this breakpoint, but its listing does not say where the program stops: the line has no statement of its own, or the AVM gave more than one line for it. Put the breakpoint on a line that has a statement.";

// The AVM moves a line of an include that has no statement to a line of the expanded unit, and
// that line can be past the end of the include: such a breakpoint is not placed.
fn status_of(breakpoint: &Breakpoint, extent: Option<u32>) -> (bool, u32, Option<String>) {
    let requested = breakpoint.requested_line;
    match breakpoint.status {
        BreakpointStatus::Moved { line, .. } if extent.is_some_and(|lines| line > lines) => (
            false,
            requested,
            Some(format!(
                "The AVM could not place this breakpoint: it moved it to line {line}, past the end of the file."
            )),
        ),
        BreakpointStatus::Pending => (false, requested, Some(NOT_CONFIRMED.to_string())),
        BreakpointStatus::Verified { .. } => (true, requested, None),
        BreakpointStatus::Moved { line, .. } => (true, line, None),
        BreakpointStatus::Refused => (
            false,
            requested,
            Some("The AVM did not set this breakpoint.".to_string()),
        ),
        BreakpointStatus::Unclear => (false, requested, Some(UNCLEAR.to_string())),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn lines(numbers: &[u32]) -> Vec<Line> {
        numbers
            .iter()
            .map(|&number| Line {
                number,
                refusal: None,
                rule: None,
            })
            .collect()
    }

    fn entry(path: &str, line: u32, status: BreakpointStatus) -> Breakpoint {
        Breakpoint {
            path: path.to_string(),
            requested_line: line,
            status,
        }
    }

    fn ruled(number: u32) -> Line {
        Line {
            number,
            refusal: None,
            rule: Rule::parse(Some("iA = 1"), None, None).unwrap(),
        }
    }

    #[test]
    fn a_stop_belongs_to_the_breakpoint_that_the_table_confirms_at_its_line() {
        let mut book = Book::default();
        let lines = vec![ruled(3), ruled(5)];
        book.set_file("/w/a.p", Ok("/avm/a.p".to_string()), lines, None)
            .unwrap();
        let table = [
            entry("/avm/a.p", 3, BreakpointStatus::Verified { id: 1 }),
            entry("/avm/a.p", 5, BreakpointStatus::Moved { id: 2, line: 6 }),
        ];
        let at = |line| -> Vec<((String, u32), bool)> {
            book.at_stop(&table, "/avm/a.p", line)
                .into_iter()
                .map(|found| (found.key, found.certain))
                .collect()
        };
        assert_eq!(at(3), [(("/w/a.p".to_string(), 3), true)]);
        assert_eq!(at(6), [(("/w/a.p".to_string(), 5), true)]);
        assert_eq!(at(4), []);
    }

    #[test]
    fn a_table_that_does_not_answer_the_book_is_not_paired_and_no_stop_is_certain() {
        let mut book = Book::default();
        book.set_file(
            "/w/a.p",
            Ok("/avm/a.p".to_string()),
            vec![ruled(3), ruled(5)],
            None,
        )
        .unwrap();
        book.set_file("/w/b.p", Ok("/avm/b.p".to_string()), vec![ruled(9)], None)
            .unwrap();
        // The editor moved the breakpoint of line 3 to line 4 while the program ran: the table
        // still answers the old request.
        book.set_file(
            "/w/a.p",
            Ok("/avm/a.p".to_string()),
            vec![ruled(4), ruled(5)],
            None,
        )
        .unwrap();
        let table = [
            entry("/avm/a.p", 3, BreakpointStatus::Verified { id: 1 }),
            entry("/avm/a.p", 5, BreakpointStatus::Verified { id: 2 }),
            entry("/avm/b.p", 9, BreakpointStatus::Verified { id: 3 }),
        ];
        let found = book.at_stop(&table, "/avm/a.p", 3);
        let keys: Vec<(String, u32)> = found.iter().map(|one| one.key.clone()).collect();
        assert_eq!(keys, [("/w/a.p".to_string(), 4), ("/w/a.p".to_string(), 5)]);
        assert!(found.iter().all(|one| !one.certain));
        // A table of another length is not paired either.
        let found = book.at_stop(&table[..2], "/avm/b.p", 9);
        assert_eq!(found.len(), 1);
        assert!(!found[0].certain);
    }

    #[test]
    fn the_set_of_all_files_is_sent_and_a_file_is_replaced_as_a_whole() {
        let mut book = Book::default();
        book.set_file("/w/b.p", Ok("/w/b.p".to_string()), lines(&[3]), None)
            .unwrap();
        book.set_file("/w/a.p", Ok("/w/a.p".to_string()), lines(&[5, 7]), None)
            .unwrap();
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
        book.set_file("/w/a.p", Ok("/w/a.p".to_string()), Vec::new(), None)
            .unwrap();
        assert_eq!(book.requests().len(), 1);
    }

    #[test]
    fn the_ids_and_told_states_never_outgrow_the_set() {
        let mut book = Book::default();
        for round in 0..50_u32 {
            let line = round + 1;
            book.set_file("/w/a.p", Ok("/w/a.p".to_string()), lines(&[line]), None)
                .unwrap();
            let views = book.views(&[entry("/w/a.p", line, BreakpointStatus::Pending)]);
            book.tell(&views);
        }
        assert_eq!(book.ids.len(), 1);
        assert_eq!(book.told.len(), 1);
        // A line that stays keeps its id.
        let kept = book.views(&[entry("/w/a.p", 50, BreakpointStatus::Pending)])[0].id;
        book.set_file("/w/a.p", Ok("/w/a.p".to_string()), lines(&[50, 51]), None)
            .unwrap();
        let again = book.views(&[entry("/w/a.p", 50, BreakpointStatus::Pending)])[0].id;
        assert_eq!(kept, again);
        book.set_file("/w/a.p", Ok("/w/a.p".to_string()), Vec::new(), None)
            .unwrap();
        assert!(book.ids.is_empty() && book.told.is_empty());
    }

    #[test]
    fn an_id_stays_with_its_breakpoint_across_requests() {
        let mut book = Book::default();
        book.set_file("/w/a.p", Ok("/w/a.p".to_string()), lines(&[5]), None)
            .unwrap();
        let first = book.views(&[entry("/w/a.p", 5, BreakpointStatus::Pending)]);
        book.set_file("/w/a.p", Ok("/w/a.p".to_string()), lines(&[9, 5]), None)
            .unwrap();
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
        book.set_file(
            "/w/a.p",
            Ok("/w/a.p".to_string()),
            lines(&[1, 2, 3, 4]),
            None,
        )
        .unwrap();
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
        book.set_file("/w/a.p", Ok("/w/a.p".to_string()), lines(&[5]), None)
            .unwrap();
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
        let lines_of: Vec<u32> = (1..=u32::try_from(BREAKPOINTS_MAX + 1).unwrap()).collect();
        assert!(
            book.set_file("/w/a.p", Ok("/w/a.p".to_string()), lines(&lines_of), None)
                .is_err()
        );
        assert!(book.requests().is_empty());
    }

    #[test]
    fn a_file_with_no_remote_path_is_refused_and_never_sent() {
        let mut book = Book::default();
        book.set_file(
            "/home/me/lib/x.i",
            Err("no root holds it".to_string()),
            lines(&[4]),
            None,
        )
        .unwrap();
        book.set_file(
            "/home/me/erp/a.p",
            Ok("/avm/a.p".to_string()),
            lines(&[7]),
            None,
        )
        .unwrap();
        let requests = book.requests();
        assert_eq!(requests.len(), 1);
        assert_eq!(requests[0].path, "/avm/a.p");
        // The table answers only what was sent.
        let views = book.views(&[entry("/avm/a.p", 7, BreakpointStatus::Verified { id: 1 })]);
        assert_eq!(views.len(), 2);
        assert_eq!(views[0].path, "/home/me/erp/a.p");
        assert!(views[0].verified);
        assert_eq!(views[1].path, "/home/me/lib/x.i");
        assert!(!views[1].verified);
        assert_eq!(views[1].message.as_deref(), Some("no root holds it"));
        assert_ne!(views[0].id, views[1].id);
    }

    #[test]
    fn a_line_that_is_refused_alone_keeps_the_others_in_the_request() {
        let mut book = Book::default();
        let both = vec![
            Line {
                number: 2,
                refusal: None,
                rule: None,
            },
            Line {
                number: 99,
                refusal: Some("past the end".to_string()),
                rule: None,
            },
        ];
        book.set_file("/h/x.i", Ok("/avm/x.i".to_string()), both, None)
            .unwrap();
        assert_eq!(book.requests().len(), 1);
        let views = book.views(&[entry("/avm/x.i", 2, BreakpointStatus::Pending)]);
        assert_eq!(
            views.iter().map(|v| v.verified).collect::<Vec<_>>(),
            [false, false]
        );
        assert_eq!(views[1].message.as_deref(), Some("past the end"));
    }

    #[test]
    fn a_move_past_the_end_of_the_file_is_not_a_placed_breakpoint() {
        let mut book = Book::default();
        book.set_file(
            "/h/x.i",
            Ok("/avm/x.i".to_string()),
            lines(&[2, 4]),
            Some(4),
        )
        .unwrap();
        let views = book.views(&[
            entry("/avm/x.i", 2, BreakpointStatus::Verified { id: 1 }),
            entry("/avm/x.i", 4, BreakpointStatus::Moved { id: 2, line: 6 }),
        ]);
        assert!(views[0].verified);
        assert!(!views[1].verified);
        assert_eq!(views[1].line, 4);
        assert!(views[1].message.as_deref().unwrap_or("").contains("line 6"));
        // The same move of a file whose length is not known is taken as the AVM says.
        book.set_file("/h/x.i", Ok("/avm/x.i".to_string()), lines(&[2, 4]), None)
            .unwrap();
        let unknown = book.views(&[
            entry("/avm/x.i", 2, BreakpointStatus::Verified { id: 1 }),
            entry("/avm/x.i", 4, BreakpointStatus::Moved { id: 2, line: 6 }),
        ]);
        assert!(unknown[1].verified && unknown[1].line == 6);
    }

    #[test]
    fn an_unclear_breakpoint_is_never_shown_as_set() {
        let mut book = Book::default();
        book.set_file("/h/x.i", Ok("/avm/x.i".to_string()), lines(&[4]), Some(20))
            .unwrap();
        let views = book.views(&[entry("/avm/x.i", 4, BreakpointStatus::Unclear)]);
        assert!(!views[0].verified);
        assert_eq!(views[0].line, 4);
        assert!(
            views[0]
                .message
                .as_deref()
                .unwrap_or("")
                .contains("statement")
        );
    }

    #[test]
    fn a_stop_in_rcode_confirms_only_the_breakpoints_of_the_source_that_it_names() {
        let mut book = Book::default();
        for path in ["/h/a/u3.p", "/h/b/u3.p"] {
            book.set_file(path, Ok(path.to_string()), lines(&[5]), None)
                .unwrap();
        }
        book.confirm_in_rcode("/h/b/u3.p", 5);
        // A line that has no breakpoint and a file that has none confirm nothing.
        book.confirm_in_rcode("/h/b/u3.p", 6);
        book.confirm_in_rcode("/h/c/u3.p", 5);
        let views = book.views(&[
            entry("/h/a/u3.p", 5, BreakpointStatus::Pending),
            entry("/h/b/u3.p", 5, BreakpointStatus::Pending),
        ]);
        assert!(!views[0].verified, "{views:?}");
        assert!(views[1].verified, "{views:?}");
    }

    /// The source of r-code is a PROPATH entry joined with its name (`C:\w\u3.p`), and the
    /// editor may name the file `C:/w/u3.p` or `c:\w\u3.p`: on Windows that is one file.
    #[test]
    fn a_stop_in_rcode_finds_the_breakpoint_of_a_windows_file_in_another_spelling() {
        for editor in ["C:/w/u3.p", r"c:\w\u3.p"] {
            let mut book = Book::default();
            book.set_file(editor, Ok(editor.to_string()), lines(&[5]), None)
                .unwrap();
            let found = book.confirm_in_rcode(r"C:\w\u3.p", 5);
            assert_eq!(
                found.map(|stop| stop.key),
                Some((editor.to_string(), 5)),
                "{editor}"
            );
            let views = book.views(&[entry(editor, 5, BreakpointStatus::Pending)]);
            assert!(views[0].verified, "{editor}: {views:?}");
        }
        // A Unix path keeps its case.
        let mut book = Book::default();
        book.set_file("/h/U3.p", Ok("/h/U3.p".to_string()), lines(&[5]), None)
            .unwrap();
        assert_eq!(book.confirm_in_rcode("/h/u3.p", 5), None);
    }

    /// The editor may send one Windows file in two spellings, each with its own lines. The stop
    /// belongs to the spelling that has a breakpoint on its line, whatever the map order is.
    #[test]
    fn a_stop_in_rcode_takes_the_spelling_of_the_file_that_holds_the_line() {
        let mut book = Book::default();
        // `C:/w/u3.p` sorts before `c:/w/u3.p`.
        book.set_file("C:/w/u3.p", Ok("C:/w/u3.p".to_string()), lines(&[5]), None)
            .unwrap();
        book.set_file("c:/w/u3.p", Ok("c:/w/u3.p".to_string()), lines(&[7]), None)
            .unwrap();
        let first = book.confirm_in_rcode(r"C:\w\u3.p", 5);
        assert_eq!(
            first.map(|stop| stop.key),
            Some(("C:/w/u3.p".to_string(), 5))
        );
        let second = book.confirm_in_rcode(r"C:\w\u3.p", 7);
        assert_eq!(
            second.map(|stop| stop.key),
            Some(("c:/w/u3.p".to_string(), 7))
        );
        assert_eq!(book.confirm_in_rcode(r"C:\w\u3.p", 6), None);
    }
}
