//! What a stop looks like to the editor: its reason and its call stack.

use oxabl_debug::{StackFrame, Status, StatusKind, Stop};
use serde_json::{Value, json};

use crate::session::RanBecause;

/// The `reason` of a `stopped` event.
///
/// The AVM sends the status of an interrupt after its listing, and the client does not keep it,
/// so a pause is known from the request of the editor.
#[must_use]
pub fn reason(stop: &Stop, first: bool, pause_requested: bool, ran: RanBecause) -> &'static str {
    if first {
        return "entry";
    }
    if matches!(
        stop.status,
        Some(Status {
            kind: StatusKind::Stopped { .. },
            ..
        })
    ) {
        return "breakpoint";
    }
    match (pause_requested, ran) {
        (true, _) => "pause",
        (false, RanBecause::Step) => "step",
        (false, RanBecause::Continue) => "breakpoint",
    }
}

/// The file name of a path of either kind.
#[must_use]
pub fn file_name(path: &str) -> &str {
    path.rsplit(['/', '\\']).next().unwrap_or(path)
}

/// Whether a path is the wrapper program of a launch, by its file name.
#[must_use]
pub fn is_wrapper(path: &str, wrapper: Option<&str>) -> bool {
    wrapper.is_some_and(|name| file_name(path) == name)
}

// A member of a class is in a class file: the AVM lists its object with the frame.
fn is_member_of_class(frame: &StackFrame) -> bool {
    frame.source_file.ends_with(".cls")
}

// The name of a frame: the procedure or method, with its class for a class, and the program for
// a main block.
fn frame_name(frame: &StackFrame) -> String {
    let program = file_name(&frame.program);
    match (frame.procedure.as_str(), is_member_of_class(frame)) {
        ("*NO_LABEL*", _) => program.to_string(),
        (procedure, true) => format!("{program}:{procedure}"),
        (procedure, false) => procedure.to_string(),
    }
}

// The rows that the editor sees, each with its AVM index: the position from the newest, which is
// what the AVM's `up` and `down` count. A row of the wrapper is left out wherever it is, and the
// indexes of the others keep the place that they have in the whole stack.
fn visible<'a>(
    rows: &'a [StackFrame],
    wrapper: Option<&'a str>,
) -> impl Iterator<Item = (usize, &'a StackFrame)> {
    rows.iter().rev().enumerate().filter(move |(_, row)| {
        !is_wrapper(&row.source_file, wrapper) && !is_wrapper(&row.unit, wrapper)
    })
}

/// The AVM indexes (newest is 0) of the frames that `frames` shows, in its order: the frame with
/// id `n` is the AVM frame at position `n - 1` of this list.
#[must_use]
pub fn visible_indexes(rows: &[StackFrame], wrapper: Option<&str>) -> Vec<usize> {
    visible(rows, wrapper).map(|(index, _)| index).collect()
}

/// The AVM indexes of the visible frames that are members of a class.
#[must_use]
pub fn method_indexes(rows: &[StackFrame], wrapper: Option<&str>) -> Vec<usize> {
    visible(rows, wrapper)
        .filter(|(_, row)| is_member_of_class(row))
        .map(|(index, _)| index)
        .collect()
}

/// The frames of a `stackTrace` response, the current one first, with the wrapper left out. The
/// editor gets the file and the line of the source (the include file inside an include), never
/// the line of the expanded listing.
#[must_use]
pub fn frames(rows: &[StackFrame], wrapper: Option<&str>) -> Vec<Value> {
    visible(rows, wrapper)
        .enumerate()
        .map(|(position, (_, row))| {
            let mut frame = json!({
                "id": position + 1,
                "name": frame_name(row),
                // The AVM says line 0 before the first statement.
                "line": row.source_line.max(1),
                "column": 1,
            });
            if !row.source_file.is_empty() {
                frame["source"] = json!({
                    "name": file_name(&row.source_file),
                    "path": row.source_file,
                });
            }
            frame
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_debug::Listing;

    fn row(current: bool, file: &str, program: &str, procedure: &str, line: u32) -> StackFrame {
        StackFrame {
            current,
            expanded_line: line + 4,
            scope: "*LOCAL*".into(),
            internal: procedure != "*NO_LABEL*",
            unit: file.into(),
            program: program.into(),
            procedure: procedure.into(),
            source_file: file.into(),
            source_line: line,
        }
    }

    fn stop(status: Option<StatusKind>) -> Stop {
        Stop {
            listing: Listing {
                file: "/w/a.p".into(),
                title: "a.p (LOCAL)".into(),
                path: "/w/a.p".into(),
                id: 1,
                breakpoints: Vec::new(),
                stopped_line: 3,
            },
            status: status.map(|kind| Status {
                text: String::new(),
                number: None,
                kind,
            }),
        }
    }

    #[test]
    fn the_reason_follows_what_the_editor_asked() {
        let at = stop(Some(StatusKind::Stopped {
            line: 3,
            location: "a.p".into(),
        }));
        assert_eq!(reason(&at, false, false, RanBecause::Step), "breakpoint");
        let plain = stop(None);
        assert_eq!(reason(&plain, true, false, RanBecause::Continue), "entry");
        assert_eq!(reason(&plain, false, true, RanBecause::Continue), "pause");
        assert_eq!(reason(&plain, false, false, RanBecause::Step), "step");
    }

    #[test]
    fn the_stack_is_newest_first_without_the_wrapper() {
        let rows = vec![
            row(
                false,
                "/w/oxabl_debug_wrapper.p",
                "/w/oxabl_debug_wrapper.p",
                "*NO_LABEL*",
                5,
            ),
            row(false, "/w/a.p", "/w/a.p", "*NO_LABEL*", 9),
            row(true, "/w/Kid.cls", "Kid", "Greet", 14),
        ];
        let frames = frames(&rows, Some("oxabl_debug_wrapper.p"));
        assert_eq!(frames.len(), 2);
        assert_eq!(frames[0]["name"], "Kid:Greet");
        assert_eq!(frames[0]["line"], 14);
        assert_eq!(frames[0]["id"], 1);
        assert_eq!(frames[1]["name"], "a.p");
        assert_eq!(frames[1]["source"]["path"], "/w/a.p");
    }

    #[test]
    fn a_frame_id_maps_to_its_avm_index_whatever_the_place_of_the_wrapper() {
        let wrapper = Some("oxabl_debug_wrapper.p");
        let wrapper_row = |current| {
            row(
                current,
                "/w/oxabl_debug_wrapper.p",
                "/w/oxabl_debug_wrapper.p",
                "*NO_LABEL*",
                5,
            )
        };
        // The wrapper as the oldest row: the ids 1 and 2 are the AVM frames 0 and 1.
        let oldest = vec![
            wrapper_row(false),
            row(false, "/w/a.p", "/w/a.p", "*NO_LABEL*", 9),
            row(true, "/w/Kid.cls", "Kid", "Greet", 14),
        ];
        assert_eq!(visible_indexes(&oldest, wrapper), [0, 1]);
        // The wrapper between two frames: the id 2 is the AVM frame 2, not 1.
        let between = vec![
            row(false, "/w/a.p", "/w/a.p", "*NO_LABEL*", 9),
            wrapper_row(false),
            row(true, "/w/Kid.cls", "Kid", "Greet", 14),
        ];
        assert_eq!(visible_indexes(&between, wrapper), [0, 2]);
        assert_eq!(frames(&between, wrapper).len(), 2);
    }

    #[test]
    fn the_frames_of_a_class_are_the_methods() {
        let rows = vec![
            row(false, "/w/a.p", "/w/a.p", "*NO_LABEL*", 9),
            row(false, "/w/Kid.cls", "Kid", "Greet", 14),
            row(true, "/w/b.p", "/w/b.p", "sub1", 3),
        ];
        // The AVM counts from the newest: `sub1` is 0, `Greet` 1 and the main block 2.
        assert_eq!(method_indexes(&rows, None), [1]);
        assert_eq!(visible_indexes(&rows, None), [0, 1, 2]);
    }

    #[test]
    fn line_zero_shows_as_line_one() {
        let rows = vec![row(true, "/w/a.p", "/w/a.p", "*NO_LABEL*", 0)];
        assert_eq!(frames(&rows, None)[0]["line"], 1);
    }
}
