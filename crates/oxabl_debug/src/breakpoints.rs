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
    /// breakpoint but cannot take one back: it refuses a pending one only for a line that the
    /// AVM marks `REFUSED_LINE`.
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
/// A breakpoint on a line the AVM lists is `Verified`. The others, and the listed lines that no
/// request has, are paired in the order of their lines, and a pair is `Moved`. A pending
/// breakpoint that is left has no line: `Refused`, when the listing is the reply to `break` or
/// has a `REFUSED_LINE` entry for it, and `Pending` otherwise.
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
    let mut entries: Vec<ListedBreakpoint> = listing.breakpoints.clone();

    // A breakpoint on a line the AVM lists.
    candidates.retain(|&index| {
        let line = i64::from(table[index].requested_line);
        let Some(at) = entries
            .iter()
            .position(|entry| i64::from(entry.line) == line)
        else {
            return true;
        };
        let entry = entries.remove(at);
        table[index].status = BreakpointStatus::Verified { id: entry.id };
        false
    });

    // The rest, in the order of their lines.
    candidates.sort_by_key(|&index| table[index].requested_line);
    let mut moved: Vec<ListedBreakpoint> = entries
        .iter()
        .copied()
        .filter(|entry| entry.line >= 0)
        .collect();
    moved.sort_by_key(|entry| entry.line);
    let refused_entries = entries.len() - moved.len();
    let paired = candidates.len().min(moved.len());
    for (&index, entry) in candidates.iter().zip(&moved) {
        let line = u32::try_from(entry.line).unwrap_or(table[index].requested_line);
        table[index].status = BreakpointStatus::Moved { id: entry.id, line };
    }
    let left = &candidates[paired..];
    let refuse = match authority {
        Authority::Reply => true,
        Authority::Stop => refused_entries >= left.len(),
    };
    if refuse {
        for &index in left {
            table[index].status = BreakpointStatus::Refused;
        }
    }
}

/// The same file, as the editor and the AVM name it: equal, or one is the other made relative to
/// PROPATH (`t1.p` and `/work/t1.p`, `./t1.p` and `t1.p`).
#[must_use]
pub fn same_file(left: &str, right: &str) -> bool {
    let left = left.strip_prefix("./").unwrap_or(left);
    let right = right.strip_prefix("./").unwrap_or(right);
    left == right || ends_with_component(left, right) || ends_with_component(right, left)
}

fn ends_with_component(path: &str, tail: &str) -> bool {
    match path.strip_suffix(tail) {
        Some(head) => !tail.is_empty() && head.ends_with('/'),
        None => false,
    }
}
