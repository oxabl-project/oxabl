//! What a stop looks like to the editor: its reason and its call stack.

use oxabl_debug::breakpoints::same_file;
use oxabl_debug::{Breakpoint, BreakpointStatus, Listing, StackFrame, Status, StatusKind, Stop};
use serde_json::{Value, json};

use crate::session::RanBecause;
use crate::sources::Sources;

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

/// Whether a stop on a breakpoint is in a file and at a line that no breakpoint of the table
/// names. The AVM matches a breakpoint by the name of its file whatever the directory (a
/// breakpoint in `a/util.i` also stops in `b/util.i`), so such a stop can be the other file's.
/// A stop in a debug-list file (r-code) says nothing about the source, and is never unrequested:
/// the caller does not ask for it.
#[must_use]
pub fn unrequested(stop: &Stop, table: &[Breakpoint]) -> bool {
    let line = stop.listing.stopped_line;
    !table.iter().any(|breakpoint| {
        let at = match breakpoint.status {
            BreakpointStatus::Moved { line, .. } => line,
            _ => breakpoint.requested_line,
        };
        // A breakpoint that the AVM listed with no line that can be trusted may be the cause.
        let cause = at == line || breakpoint.status == BreakpointStatus::Unclear;
        cause && same_file(&breakpoint.path, &stop.listing.file)
    })
}

/// Whether the listing of a stop is the one of r-code with a debug list: the AVM names the
/// debug-list file as the file of the unit's own lines, and the r-code as the program in the
/// title. An include named `.inc` or `.def` has the source program as its title, so it is no
/// debug list. In r-code an include of such a name has the r-code as its title too, so this says
/// only that a stop may be in a debug list. The stack has the last word (`sources::is_debug_list`).
#[must_use]
pub fn is_debug_list(listing: &Listing) -> bool {
    let program = listing
        .title
        .strip_suffix(" (LOCAL)")
        .unwrap_or(&listing.title);
    !has_extension(&listing.file, &[".p", ".w", ".cls", ".i", ".t", ".v"])
        && has_extension(program, &[".r"])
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

fn has_extension(path: &str, extensions: &[&str]) -> bool {
    let name = file_name(path).to_ascii_lowercase();
    extensions.iter().any(|extension| name.ends_with(extension))
}

// A frame is a procedure only when it is known to be one: the program is a `.p`, `.w` or `.r`
// file, and neither the compile unit nor the source file is a class. The source file is the
// include inside an include, so it says nothing about the unit. Every other frame counts as a
// method: the AVM lists its object with the frame and runs each getter, so a doubt must never
// make a list.
pub(crate) fn is_procedure(frame: &StackFrame) -> bool {
    has_extension(&frame.program, &[".p", ".w", ".r"])
        && !has_extension(&frame.unit, &[".cls"])
        && !has_extension(&frame.source_file, &[".cls"])
}

fn is_member_of_class(frame: &StackFrame) -> bool {
    !is_procedure(frame)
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
/// the line of the expanded listing. The file is a path of the editor, from the path map.
#[must_use]
pub fn frames(
    rows: &[StackFrame],
    wrapper: Option<&str>,
    sources: &mut Sources,
    editor_files: &[&str],
) -> Vec<Value> {
    visible(rows, wrapper)
        .enumerate()
        .map(|(position, (_, row))| {
            // The AVM says line 0 before the first statement.
            let (source, line) = sources.frame_source(row, editor_files);
            let mut frame = json!({
                "id": position + 1,
                "name": frame_name(row),
                "line": line,
                "column": 1,
            });
            if let Some(source) = source {
                frame["source"] = source;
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
        let frames = frames(
            &rows,
            Some("oxabl_debug_wrapper.p"),
            &mut Sources::default(),
            &[],
        );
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
        assert_eq!(
            frames(&between, wrapper, &mut Sources::default(), &[]).len(),
            2
        );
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
    fn a_frame_is_a_procedure_only_when_it_is_known_to_be_one() {
        let procedure = |file: &str, program: &str, unit: &str| {
            let mut frame = row(true, file, program, "sub1", 3);
            frame.unit = unit.into();
            frame
        };
        // A stop in an include of a method: the file is the include, the program the class.
        let in_include = vec![
            row(false, "/w/a.p", "/w/a.p", "*NO_LABEL*", 9),
            procedure("/w/body.i", "Kid", "/w/Kid.cls"),
        ];
        assert_eq!(method_indexes(&in_include, None), [0]);
        // A unit that is not named, with a program that is no file: still a method.
        let unknown = vec![procedure("/w/body.i", "Kid", "")];
        assert_eq!(method_indexes(&unknown, None), [0]);
        // A procedure in an include of a `.p`, a `.w` and r-code: known procedures.
        for program in ["/w/a.p", "/w/b.W", "/w/c.r"] {
            let rows = vec![procedure("/w/body.i", program, program)];
            assert!(method_indexes(&rows, None).is_empty(), "{program}");
        }
        // A class file as the unit or the source of a frame whose program looks like a file.
        let class_unit = vec![procedure("/w/body.i", "/w/a.p", "/w/Kid.cls")];
        assert_eq!(method_indexes(&class_unit, None), [0]);
        let class_source = vec![procedure("/w/Kid.cls", "/w/a.p", "/w/a.p")];
        assert_eq!(method_indexes(&class_source, None), [0]);
    }

    #[test]
    fn line_zero_shows_as_line_one() {
        let rows = vec![row(true, "/w/a.p", "/w/a.p", "*NO_LABEL*", 0)];
        assert_eq!(
            frames(&rows, None, &mut Sources::default(), &[])[0]["line"],
            1
        );
    }

    fn listing_of(file: &str, title: &str) -> Listing {
        Listing {
            file: file.into(),
            title: title.into(),
            path: file.into(),
            id: 1,
            breakpoints: Vec::new(),
            stopped_line: 3,
        }
    }

    #[test]
    fn a_debug_list_is_the_listing_of_r_code_and_no_include_with_an_odd_extension() {
        assert!(is_debug_list(&listing_of(
            "/w/rc/a.dbg",
            "/w/rc/a.r (LOCAL)"
        )));
        // An include named `.inc`, `.def`, `.ih` or with no extension, in a source program.
        for file in ["/w/a.inc", "/w/a.def", "/w/a.ih", "/w/a"] {
            assert!(
                !is_debug_list(&listing_of(file, "/w/a.p (LOCAL)")),
                "{file}"
            );
        }
        assert!(!is_debug_list(&listing_of("", "/w/a.p (LOCAL)")));
        assert!(!is_debug_list(&listing_of("/w/a.p", "/w/a.r (LOCAL)")));
    }

    #[test]
    fn a_stop_in_an_include_with_an_odd_extension_is_unrequested_when_no_breakpoint_is_there() {
        let mut at = stop(Some(StatusKind::Stopped {
            line: 9,
            location: "/w/a.p".into(),
        }));
        at.listing = listing_of("/w/a.inc", "/w/a.p (LOCAL)");
        let table = [Breakpoint {
            path: "/w/b.inc".into(),
            requested_line: 3,
            status: BreakpointStatus::Pending,
        }];
        assert!(unrequested(&at, &table));
        // A breakpoint that the AVM listed with no line that can be trusted may be the cause.
        let unclear = [Breakpoint {
            path: "/w/a.inc".into(),
            requested_line: 1,
            status: BreakpointStatus::Unclear,
        }];
        assert!(!unrequested(&at, &unclear));
    }
}
