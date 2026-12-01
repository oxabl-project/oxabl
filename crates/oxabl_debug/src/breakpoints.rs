//! What the AVM did with each breakpoint the client asked for.
//!
//! The AVM gives no error for a breakpoint. It moves a line that is not executable to another
//! line, drops a file it does not know, and marks one it could not place in an include as line
//! `REFUSED_LINE`. A listing describes one file, so a breakpoint in another file stays `Pending`
//! until a listing of its file comes (a stop in it). The client reads each listing and sets the
//! state of each breakpoint from it.

use crate::command::BreakpointRequest;
use crate::reply::{ListedBreakpoint, Listing};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BreakpointStatus {
    /// No listing of the file has come yet.
    Pending,
    /// The AVM set it on the requested line.
    Verified { id: u32 },
    /// The AVM set it on another line.
    Moved { id: u32, line: u32 },
    /// The AVM did not set it.
    Refused,
    /// The AVM listed it, or something that may be it, but the listing does not say where the
    /// program stops: a move in an include, an id with more than one line, or entries that do not
    /// match the requests one for one.
    Unclear,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Breakpoint {
    pub path: String,
    pub requested_line: u32,
    pub status: BreakpointStatus,
}

/// How much a listing says about the breakpoints of its file.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Authority {
    /// The reply to `break`: a breakpoint of the file that it does not list was not set.
    Reply,
    /// The listing of a stop. A stop in r-code lists no breakpoint at all, so it can set a
    /// breakpoint but cannot take one back: a pending breakpoint with no entry stays pending.
    Stop,
}

/// The table of a new request: every breakpoint pending.
#[must_use]
pub fn table_of(requests: &[BreakpointRequest]) -> Vec<Breakpoint> {
    requests
        .iter()
        .map(|request| Breakpoint {
            path: request.path.clone(),
            requested_line: request.line,
            status: BreakpointStatus::Pending,
        })
        .collect()
}

/// Sets the status of each pending breakpoint of the listing's file.
///
/// A breakpoint is `Verified` or `Moved` only where the listing says that the AVM stops. The AVM
/// numbers the breakpoints of one `break` in the order of the request, lists an include once for
/// each place that expands it, and says nothing about a request it drops. So:
///
/// - An entry whose id an earlier listing gave to another breakpoint is not used again.
/// - An id is one breakpoint. An id listed with more than one line is in the coordinates of more
///   than one expansion (the AVM does this for a line after the last statement of an include), so
///   no line of it is a line of the file: it matches no request.
/// - A breakpoint on a line that the listing has is `Verified`, with the id of the entry. When
///   several entries have the line (two requests can end on one line), it takes the one that the
///   order of the ids expects: the n-th request has the n-th id.
/// - The other breakpoints are paired with the other entries in the order of the AVM ids, because
///   the AVM does not move lines in order (D0: requests 1, 33 and 65 came back as 23, 32 and 28).
///   This is done only when each breakpoint has an entry and each entry a breakpoint: a request
///   that the AVM dropped would shift every pair after it, and the shift cannot be seen. A pair
///   is `Moved`, or `Refused` for the entry `REFUSED_LINE`.
/// - In an include, a move is never accepted: the AVM moves a line of an include to a line of the
///   unit as well as to a line of the include, and the line looks the same.
///
/// What is left is `Unclear` when the listing has entries that it cannot trust, and otherwise
/// `Refused` for the reply to `break` and `Pending` for the listing of a stop (a stop in r-code
/// lists no breakpoint at all).
pub fn apply_listing(table: &mut [Breakpoint], listing: &Listing, authority: Authority) {
    let mut candidates: Vec<usize> = table
        .iter()
        .enumerate()
        .filter(|(_, breakpoint)| {
            breakpoint.status == BreakpointStatus::Pending
                && same_file(&breakpoint.path, &listing.file)
        })
        .map(|(index, _)| index)
        .collect();
    if candidates.is_empty() {
        return;
    }
    let claimed: Vec<u32> = table
        .iter()
        .filter(|breakpoint| same_file(&breakpoint.path, &listing.file))
        .filter_map(|breakpoint| match breakpoint.status {
            BreakpointStatus::Verified { id } | BreakpointStatus::Moved { id, .. } => Some(id),
            _ => None,
        })
        .collect();
    let mut entries = Entries::of(listing, &claimed);

    pair_exact(table, &mut candidates, &mut entries);
    if candidates.is_empty() {
        return;
    }

    let usable = entries.single.len();
    let trusted = usable == candidates.len() && entries.ambiguous == 0;
    if trusted {
        for (&index, entry) in candidates.iter().zip(&entries.single) {
            table[index].status = match u32::try_from(entry.line) {
                Err(_) => BreakpointStatus::Refused,
                Ok(_) if is_include(listing) => BreakpointStatus::Unclear,
                Ok(line) => BreakpointStatus::Moved { id: entry.id, line },
            };
        }
    } else if usable + entries.ambiguous > 0 {
        for &index in &candidates {
            table[index].status = BreakpointStatus::Unclear;
        }
    } else if authority == Authority::Reply {
        for &index in &candidates {
            table[index].status = BreakpointStatus::Refused;
        }
    }
}

/// The entries of a listing that no other breakpoint of the table has taken, by id.
struct Entries {
    /// The ids that the order of the request expects, with the ambiguous ones.
    ids: Vec<u32>,
    /// The entries of the ids that have one line, in the order of the ids.
    single: Vec<ListedBreakpoint>,
    /// The number of ids that have more than one line.
    ambiguous: usize,
}

impl Entries {
    fn of(listing: &Listing, claimed: &[u32]) -> Entries {
        let mut all: Vec<ListedBreakpoint> = listing
            .breakpoints
            .iter()
            .copied()
            .filter(|entry| !claimed.contains(&entry.id))
            .collect();
        all.sort_by_key(|entry| (entry.id, entry.line));
        // The AVM repeats an entry for each place that expands the include.
        all.dedup();
        let mut ids: Vec<u32> = all.iter().map(|entry| entry.id).collect();
        ids.dedup();
        let mut single = Vec::new();
        let mut ambiguous = 0;
        for &id in &ids {
            let mut lines = all.iter().filter(|entry| entry.id == id);
            match (lines.next(), lines.next()) {
                (Some(&entry), None) => single.push(entry),
                _ => ambiguous += 1,
            }
        }
        Entries {
            ids,
            single,
            ambiguous,
        }
    }
}

/// Whether a listing is the one of an include: its file is not the program that the AVM names in
/// the title. The title of the listing of an include is its parent.
fn is_include(listing: &Listing) -> bool {
    let title = listing
        .title
        .strip_suffix(" (LOCAL)")
        .unwrap_or(&listing.title);
    !same_file(title, &listing.file)
}

// Pairs the breakpoints that the AVM kept on their line, and takes them and their entries out of
// `candidates` and `entries`.
fn pair_exact(table: &mut [Breakpoint], candidates: &mut Vec<usize>, entries: &mut Entries) {
    let mut left = Vec::with_capacity(candidates.len());
    for (rank, &index) in candidates.iter().enumerate() {
        let line = i64::from(table[index].requested_line);
        let on_line: Vec<usize> = (0..entries.single.len())
            .filter(|&at| i64::from(entries.single[at].line) == line)
            .collect();
        let expected_id = entries.ids.get(rank).copied();
        let chosen = on_line
            .iter()
            .copied()
            .find(|&at| Some(entries.single[at].id) == expected_id)
            .or_else(|| on_line.first().copied());
        let Some(at) = chosen else {
            left.push(index);
            continue;
        };
        let entry = entries.single.remove(at);
        table[index].status = BreakpointStatus::Verified { id: entry.id };
    }
    *candidates = left;
}

/// The same file, as the editor and the AVM name it: equal, or one is the other made relative to
/// PROPATH (`t1.p` and `/work/t1.p`, `./t1.p` and `t1.p`). A Windows path (a drive letter, or
/// backslashes and no `/`) has `\` as a separator and no case.
#[must_use]
pub fn same_file(left: &str, right: &str) -> bool {
    let windows = is_windows(left) || is_windows(right);
    let fold = |path: &str| -> String {
        let text = if windows {
            path.replace('\\', "/").to_ascii_lowercase()
        } else {
            path.to_string()
        };
        text.strip_prefix("./").unwrap_or(&text).to_string()
    };
    let (left, right) = (fold(left), fold(right));
    left == right || ends_with_component(&left, &right) || ends_with_component(&right, &left)
}

fn is_windows(path: &str) -> bool {
    let bytes = path.as_bytes();
    let drive = bytes.len() >= 3
        && bytes[0].is_ascii_alphabetic()
        && bytes[1] == b':'
        && (bytes[2] == b'\\' || bytes[2] == b'/');
    drive || (path.contains('\\') && !path.contains('/'))
}

fn ends_with_component(path: &str, tail: &str) -> bool {
    match path.strip_suffix(tail) {
        Some(head) => !tail.is_empty() && head.ends_with('/'),
        None => false,
    }
}
