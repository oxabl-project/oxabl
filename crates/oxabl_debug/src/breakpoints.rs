//! What the AVM did with each breakpoint the client asked for.
//!
//! The AVM gives no error for a breakpoint. It moves a line that is not executable to another
//! line, drops a file it does not know, and marks one it could not place in an include as line
//! `REFUSED_LINE`. A listing describes one file, so a breakpoint in another file stays `Pending`
//! until a listing of its file comes (a stop in it). The client reads each listing and sets the
//! state of each breakpoint from it.

use crate::command::BreakpointRequest;
use crate::reply::{ListedBreakpoint, Listing, StackFrame};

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
    /// program stops: a move in an include, an id with more than one line, entries that do not
    /// match the requests one for one, or any entry of the listing of an include that a class
    /// expands.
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
///   unit as well as to a line of the include, and the line looks the same. An exact match needs
///   the id that the order expects: a comment before a nested include is listed at a line of the
///   include that the program does not stop at.
/// - An include that a class expands, or a listing with a title that is not understood, gives
///   nothing: its entries are not in the lines of the include (`Kind::Foreign`).
///
/// What is left is `Unclear` when the listing has entries that it cannot trust, and otherwise
/// `Refused` for the reply to `break` and `Pending` for the listing of a stop (a stop in r-code
/// lists no breakpoint at all).
///
/// The listing of an include does not say whether a procedure or a class expands it, so it needs
/// `stack`, the stack of the stop (`needs_stack`). Without its selected frame nothing changes.
pub fn apply_listing(
    table: &mut [Breakpoint],
    listing: &Listing,
    authority: Authority,
    stack: &[StackFrame],
) {
    let mut candidates = pending_in(table, listing);
    if candidates.is_empty() {
        return;
    }
    let kind = match stack.iter().find(|frame| frame.current) {
        _ if is_unit(listing) => Kind::Unit,
        _ if !may_be_procedure(title_of(listing)) => Kind::Foreign,
        Some(frame) if is_procedure_frame(title_of(listing), frame, stack) => Kind::Include,
        Some(_) => Kind::Foreign,
        None => return,
    };
    let claimed: Vec<u32> = table
        .iter()
        .filter(|breakpoint| same_file(&breakpoint.path, &listing.file))
        .filter_map(|breakpoint| match breakpoint.status {
            BreakpointStatus::Verified { id } | BreakpointStatus::Moved { id, .. } => Some(id),
            _ => None,
        })
        .collect();
    let mut entries = Entries::of(listing, &claimed);

    if kind != Kind::Foreign {
        pair_exact(table, &mut candidates, &mut entries, kind);
    }
    if candidates.is_empty() {
        return;
    }

    let usable = entries.single.len();
    let trusted = usable == candidates.len() && entries.ambiguous == 0 && kind != Kind::Foreign;
    if trusted {
        for (&index, entry) in candidates.iter().zip(&entries.single) {
            table[index].status = match u32::try_from(entry.line) {
                Err(_) => BreakpointStatus::Refused,
                Ok(_) if kind == Kind::Include => BreakpointStatus::Unclear,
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

/// Whether `apply_listing` needs the stack of the stop to read this listing.
#[must_use]
pub fn needs_stack(table: &[Breakpoint], listing: &Listing) -> bool {
    !is_unit(listing)
        && may_be_procedure(title_of(listing))
        && !pending_in(table, listing).is_empty()
}

fn pending_in(table: &[Breakpoint], listing: &Listing) -> Vec<usize> {
    table
        .iter()
        .enumerate()
        .filter(|(_, breakpoint)| {
            breakpoint.status == BreakpointStatus::Pending
                && same_file(&breakpoint.path, &listing.file)
        })
        .map(|(index, _)| index)
        .collect()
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

/// What a listing is the listing of, from its file, its title and the frame of the stop.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    /// The unit itself: the title is its file, or the type name of its class.
    Unit,
    /// An include of a procedure: the title is the program of the frame, which runs a procedure,
    /// and the entries are in the lines of the include (observed).
    Include,
    /// Any other listing, such as one of an include that a class expands. An include
    /// in a class method is listed in lines that are not its own (a request for line 6 of a
    /// 10-line include got an entry for line 6 that was the class's line 6, and the program never
    /// stopped at line 6 of the include), so no entry of it is a place where the breakpoint
    /// stops. A title that is not understood is never trusted.
    Foreign,
}

fn title_of(listing: &Listing) -> &str {
    listing
        .title
        .strip_suffix(" (LOCAL)")
        .unwrap_or(&listing.title)
}

fn is_unit(listing: &Listing) -> bool {
    let title = title_of(listing);
    same_file(title, &listing.file) || is_class_unit(title, &listing.file)
}

/// Whether a title can name a procedure file. A type name with no package has no dot.
fn may_be_procedure(title: &str) -> bool {
    title.contains(['.', '/', '\\'])
}

/// The selected frame runs the procedure that the title names. The title alone cannot tell: the
/// class `app.R` and a procedure file have titles of one form.
///
/// A procedure runs from its own file, and a class from a `.cls` file with its type name as the
/// program. R-code with a debug list names the debug list for both. Its title must then look like
/// a procedure file, and a bare name needs a main block of that program on the stack: a class has
/// none.
fn is_procedure_frame(title: &str, frame: &StackFrame, stack: &[StackFrame]) -> bool {
    if !same_file(title, &frame.program) || frame.unit.to_ascii_lowercase().ends_with(".cls") {
        return false;
    }
    same_file(&frame.unit, &frame.program)
        || (is_procedure_file(title)
            && (title.contains(['/', '\\'])
                || stack.iter().any(|row| {
                    row.procedure == "*NO_LABEL*" && same_file(&row.program, &frame.program)
                })))
}

/// The title of the listing of a class is its type name (`Mv`, `app.Mv`), not its file: the file
/// is the `.cls` file whose path below some directory is the type name.
fn is_class_unit(title: &str, file: &str) -> bool {
    let normal = |text: &str| text.replace('\\', "/").to_ascii_lowercase();
    let file = normal(file);
    let Some(stem) = file.strip_suffix(".cls") else {
        return false;
    };
    let type_path = normal(title).replace('.', "/");
    !type_path.is_empty()
        && (stem == type_path || stem.ends_with(&format!("/{type_path}")))
        && !title.contains(['/', '\\'])
}

/// A title that names a procedure file: the source of a `.p` or `.w`, or r-code.
fn is_procedure_file(title: &str) -> bool {
    let lower = title.to_ascii_lowercase();
    [".p", ".w", ".r"].iter().any(|end| lower.ends_with(end))
}

// Pairs the breakpoints that the AVM kept on their line, and takes them and their entries out of
// `candidates` and `entries`.
fn pair_exact(
    table: &mut [Breakpoint],
    candidates: &mut Vec<usize>,
    entries: &mut Entries,
    kind: Kind,
) {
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
            .or_else(|| on_line.first().copied().filter(|_| kind == Kind::Unit));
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
    let (left, right) = (fold(left, windows), fold(right, windows));
    left == right || ends_with_component(&left, &right) || ends_with_component(&right, &left)
}

/// The same path: equal, or with a Windows path on one side, equal but for the separators and
/// the case. Unlike [`same_file`], a path never matches its own tail: `/h/a/u3.p` and `u3.p` are
/// two paths.
#[must_use]
pub fn same_path(left: &str, right: &str) -> bool {
    let windows = is_windows(left) || is_windows(right);
    left == right || (windows && fold(left, windows) == fold(right, windows))
}

/// `path` without a leading `./`, and for a Windows path with `/` for `\` and no case.
fn fold(path: &str, windows: bool) -> String {
    let text = if windows {
        path.replace('\\', "/").to_ascii_lowercase()
    } else {
        path.to_string()
    };
    text.strip_prefix("./").unwrap_or(&text).to_string()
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
