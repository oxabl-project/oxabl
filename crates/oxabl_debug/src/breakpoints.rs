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
/// A breakpoint on a line the AVM lists is `Verified`. When several entries have that line (two
/// requests can end on one line), the breakpoint takes the one that the order of the ids
/// expects: the AVM numbers the breakpoints of one `break` in the order of the request, so the
/// n-th request has the n-th id. The others are paired with the other entries in the order of the
/// AVM ids, because the AVM does not move lines in order (D0: requests 1, 33 and 65 came back as
/// 23, 32 and 28). A pair is `Moved`, or `Refused` when the entry is `REFUSED_LINE`. This pairing
/// is observed and not established: no document says that the ids follow the request. A pending
/// breakpoint that has no entry is `Refused` when the listing is the reply to `break`, and stays
/// `Pending` for the listing of a stop: a stop in r-code lists no breakpoint at all.
pub fn apply_listing(table: &mut [Breakpoint], listing: &Listing, authority: Authority) {
    // In request order.
    let mut candidates: Vec<usize> = table
        .iter()
        .enumerate()
        .filter(|(_, breakpoint)| {
            breakpoint.status == BreakpointStatus::Pending
                && same_file(&breakpoint.path, &listing.file)
        })
        .map(|(index, _)| index)
        .collect();
    let mut entries: Vec<ListedBreakpoint> = listing.breakpoints.clone();
    entries.sort_by_key(|entry| (entry.id, entry.line));
    // The AVM lists a breakpoint of an include once for each place the include is expanded in,
    // with the same id and line each time.
    entries.dedup();

    pair_exact(table, &mut candidates, &mut entries);

    for (&index, entry) in candidates.iter().zip(&entries) {
        table[index].status = match u32::try_from(entry.line) {
            Ok(line) => BreakpointStatus::Moved { id: entry.id, line },
            Err(_) => BreakpointStatus::Refused,
        };
    }
    if authority == Authority::Reply {
        for &index in candidates.iter().skip(entries.len()) {
            table[index].status = BreakpointStatus::Refused;
        }
    }
}

// Pairs the breakpoints that the AVM kept on their line, and takes them and their entries out of
// `candidates` and `entries` (sorted by id).
fn pair_exact(
    table: &mut [Breakpoint],
    candidates: &mut Vec<usize>,
    entries: &mut Vec<ListedBreakpoint>,
) {
    // The id that the n-th request expects.
    let expected: Vec<u32> = entries.iter().map(|entry| entry.id).collect();
    let mut left = Vec::with_capacity(candidates.len());
    for (rank, &index) in candidates.iter().enumerate() {
        let line = i64::from(table[index].requested_line);
        let on_line: Vec<usize> = (0..entries.len())
            .filter(|&at| i64::from(entries[at].line) == line)
            .collect();
        let expected_id = expected.get(rank).copied();
        let chosen = on_line
            .iter()
            .copied()
            .find(|&at| Some(entries[at].id) == expected_id)
            .or_else(|| on_line.first().copied());
        let Some(at) = chosen else {
            left.push(index);
            continue;
        };
        let entry = entries.remove(at);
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
