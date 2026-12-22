//! The cases of the include files and of r-code that `debug_paths_cli.rs` runs against the fake AVM
//! and `debug_openedge.rs` runs against a real AVM, with the same assertions: a fact that the fake
//! states and the AVM does not give fails the real run.
//!
//! The programs are in `tests/fixtures/debug`. A case gets a launched session (the `initialized`
//! event has come) and a function that names a file of the project as the editor writes it.

use std::time::Duration;

use serde_json::{Value, json};

use super::dap::{Dap, frame};
use super::path_text::same_file;

pub type Paths<'a> = &'a dyn Fn(&str) -> String;

/// The programs of the cases.
pub const TWO_UNITS: &str = "inc_a.p";
pub const ARGS: &str = "inc_args.p";
pub const NESTED: &str = "inc_nest.p";
pub const SAME_NAME: &str = "inc_dup.p";
pub const RCODE: &str = "rc_prog.p";
pub const RCODE_NO_DEBUG_LIST: &str = "rc_nodbg.p";
pub const RCODE_ODD_INCLUDE: &str = "rc_dupinc.p";
pub const LONG_INCLUDE: &str = "long_a.p";
pub const ODD_EXTENSION: &str = "stem.p";
pub const TRAILING_COMMENTS: &str = "trail_a.p";
pub const CLASS_MOVE: &str = "mv_cls.p";
pub const PACKAGE_CLASS_MOVE: &str = "pk_mv.p";
pub const WINDOW_MOVE: &str = "moved.w";
pub const CLASS_INCLUDE: &str = "ci10_p.p";
/// A class whose type name ends like a procedure file (`app.R`).
pub const CLASS_R_INCLUDE: &str = "app_r.p";
pub const OTHER_EXTENSION_UNIT: &str = "x_t.p";
pub const LEADING_COMMENTS: &str = "lead_a.p";

/// The `breakpoint` events that come within a short time.
pub fn breakpoint_changes(dap: &mut Dap) -> Vec<Value> {
    let mut changes = Vec::new();
    while let Some(more) = dap.event_within("breakpoint", Duration::from_millis(500)) {
        changes.push(more);
    }
    changes
}

/// Asserts that the frame's file is `want`. A Windows AVM writes its paths with `\`, so the file
/// is compared as a path ([`same_file`]).
#[track_caller]
pub fn assert_file(got: Option<&str>, want: &str) {
    assert!(
        got.is_some_and(|got| same_file(got, want)),
        "the frame is in {got:?}, not in {want}"
    );
}

pub fn stopped(dap: &mut Dap) -> Value {
    let stop = dap.event("stopped");
    assert_eq!(stop["reason"], "breakpoint", "{stop}");
    stop
}

/// The frames of the stop with the full path of the file of each frame.
pub fn frames_with_paths(dap: &mut Dap) -> Vec<(String, u64, Option<String>)> {
    let body = dap.ok("stackTrace", json!({"threadId": 1}));
    body["stackFrames"]
        .as_array()
        .expect("frames")
        .iter()
        .map(|f| {
            (
                f["name"].as_str().unwrap_or("").to_string(),
                f["line"].as_u64().unwrap_or(0),
                f["source"]["path"].as_str().map(str::to_string),
            )
        })
        .collect()
}

/// One breakpoint in an include that two units expand (one of them twice) is confirmed at its
/// first stop, and stops in each expansion in the include, at its own line.
pub fn one_breakpoint_stops_in_every_unit_that_expands_the_include(dap: &mut Dap, path: Paths) {
    let twice = path("twice.i");
    let set = dap.set_breakpoints(&twice, &[2]);
    // A listing describes one file, so the include is confirmed when the program stops in it.
    assert_eq!(set[0]["verified"], false, "{set}");
    assert!(
        set[0]["message"]
            .as_str()
            .unwrap_or("")
            .contains("Not confirmed")
    );
    dap.ok("configurationDone", Value::Null);

    stopped(dap);
    assert_eq!(dap.frames(), [frame("inc_a.p", "twice.i", 2)]);
    let confirmed = dap.event("breakpoint");
    assert_eq!(confirmed["breakpoint"]["verified"], true, "{confirmed}");
    assert_eq!(confirmed["breakpoint"]["line"], 2);

    // The same include in a unit that the first one runs.
    dap.step("continue");
    assert_eq!(
        dap.frames(),
        [
            frame("inc_b.p", "twice.i", 2),
            frame("inc_a.p", "inc_a.p", 4)
        ]
    );
    // The second expansion in the first unit.
    dap.step("continue");
    assert_eq!(dap.frames(), [frame("inc_a.p", "twice.i", 2)]);
    assert_file(frames_with_paths(dap)[0].2.as_deref(), &twice);
    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event("exited")["exitCode"], 0);
    dap.event("terminated");
}

/// Stepping goes into the include, through its lines, and back to the unit; a call from the unit
/// leaves its line below the frame of the callee.
pub fn stepping_goes_through_include_lines_and_back(dap: &mut Dap, path: Paths) {
    dap.set_breakpoints(&path("inc_a.p"), &[2]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame("inc_a.p", "inc_a.p", 2)]);

    assert_eq!(dap.step("next")["reason"], "step");
    assert_eq!(dap.frames(), [frame("inc_a.p", "twice.i", 2)]);
    dap.step("next");
    assert_eq!(dap.frames(), [frame("inc_a.p", "twice.i", 3)]);
    // The line after the include is a line of the unit again, and shown as such.
    dap.step("next");
    assert_eq!(dap.frames(), [frame("inc_a.p", "inc_a.p", 4)]);

    dap.step("stepIn");
    assert_eq!(
        dap.frames(),
        [
            frame("inc_b.p", "inc_b.p", 2),
            frame("inc_a.p", "inc_a.p", 4)
        ]
    );
    dap.step("next");
    assert_eq!(
        dap.frames(),
        [
            frame("inc_b.p", "twice.i", 2),
            frame("inc_a.p", "inc_a.p", 4)
        ]
    );
    // Out of the callee: the next statement of the caller is in its second include.
    dap.step("stepOut");
    assert_eq!(dap.frames(), [frame("inc_a.p", "twice.i", 2)]);
}

/// An include with named arguments and one with a positional argument are shown in their own
/// files, at their own lines.
pub fn an_include_with_arguments_stops_in_its_own_file(dap: &mut Dap, path: Paths) {
    dap.set_breakpoints(&path("named.i"), &[2]);
    dap.set_breakpoints(&path("pos.i"), &[3]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame("inc_args.p", "named.i", 2)]);
    dap.step("continue");
    assert_eq!(dap.frames(), [frame("inc_args.p", "pos.i", 3)]);
}

/// An include in an include in an include: each stop is in the file that holds its line.
pub fn nested_includes_stop_in_their_own_files(dap: &mut Dap, path: Paths) {
    for (file, lines) in [
        ("outer.i", &[1, 3][..]),
        ("inner.i", &[1]),
        ("sub/deep.i", &[1]),
    ] {
        dap.set_breakpoints(&path(file), lines);
    }
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame("inc_nest.p", "outer.i", 1)]);
    dap.step("continue");
    assert_eq!(dap.frames(), [frame("inc_nest.p", "inner.i", 1)]);
    dap.step("continue");
    let deep = frames_with_paths(dap);
    assert_eq!(deep[0].1, 1);
    assert_file(deep[0].2.as_deref(), &path("sub/deep.i"));
    dap.step("continue");
    assert_eq!(dap.frames(), [frame("inc_nest.p", "outer.i", 3)]);
}

/// A line that the AVM does not place must not be shown as the line of another breakpoint. The
/// AVM lists a breakpoint of an include once for each place it matches, and gives a line after the
/// last statement of an include in the coordinates of the unit (other lines for other places that
/// expand it). Such a breakpoint is not shown as set, whatever line the entry has, and the program
/// stops in the unit, at the statement after the include, which the adapter says it did not ask
/// for.
pub fn an_unplaced_line_is_not_given_to_a_repeated_entry(dap: &mut Dap, path: Paths) {
    let twice = path("twice.i");
    dap.set_breakpoints(&twice, &[2, 4]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    let changes = breakpoint_changes(dap);
    let verified: Vec<&Value> = changes
        .iter()
        .filter(|change| change["breakpoint"]["verified"] == true)
        .collect();
    assert_eq!(verified.len(), 1, "{changes:?}");
    assert_eq!(verified[0]["breakpoint"]["line"], 2, "{changes:?}");
    let again = dap.set_breakpoints(&twice, &[2, 4]);
    assert_eq!(again[0]["verified"], true, "{again}");
    assert_eq!(again[1]["verified"], false, "{again}");
    assert_eq!(again[1]["line"], 4);

    // The AVM stops at the statement after the include, in the unit.
    dap.ok("continue", json!({"threadId": 1}));
    stopped(dap);
    assert_eq!(dap.frames(), [frame("inc_a.p", "inc_a.p", 4)]);
    let console = dap.output("console");
    assert!(console.contains("where you set no breakpoint"), "{console}");
    for change in breakpoint_changes(dap) {
        assert_ne!(
            change["breakpoint"]["verified"], true,
            "the unplaced line was verified: {change}"
        );
    }
}

/// A comment line in the middle of a long include: the AVM stops at the next statement of the
/// include, but its listing does not say that this line is the breakpoint's (a line of an include
/// that moved cannot be told from a line of the unit), so it is not shown as set.
pub fn a_comment_line_in_a_long_include_is_not_shown_as_set(dap: &mut Dap, path: Paths) {
    let long = path("long.i");
    let set = dap.set_breakpoints(&long, &[1, 2]);
    assert_eq!(set[1]["verified"], false, "{set}");
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame("long_a.p", "long.i", 1)]);
    let changes = breakpoint_changes(dap);
    let verified: Vec<&Value> = changes
        .iter()
        .filter(|change| change["breakpoint"]["verified"] == true)
        .collect();
    assert_eq!(verified.len(), 1, "{changes:?}");
    assert_eq!(verified[0]["breakpoint"]["line"], 1, "{changes:?}");
    let again = dap.set_breakpoints(&long, &[1, 2]);
    assert_eq!(again[0]["verified"], true, "{again}");
    assert_eq!(again[1]["verified"], false, "{again}");
    assert_eq!(again[1]["line"], 2);
    // The program does stop at the next statement.
    dap.ok("continue", json!({"threadId": 1}));
    stopped(dap);
    assert_eq!(dap.frames(), [frame("long_a.p", "long.i", 3)]);
}

/// An include with an extension that is no source extension (`.inc`) is no debug list. A stop in
/// it must not confirm a breakpoint of another file that has the name of the program, and the
/// note about a stop that no breakpoint asked for still comes.
pub fn an_include_with_another_extension_confirms_no_other_file(dap: &mut Dap, path: Paths) {
    let other = path("sub/stem.p");
    let set = dap.set_breakpoints(&other, &[1]);
    let other_id = set[0]["id"].clone();
    dap.set_breakpoints(&path("stem.inc"), &[1, 2]);
    dap.ok("configurationDone", Value::Null);
    // The AVM matches by the name of the file: the breakpoint of `sub/stem.p` stops `stem.p`.
    stopped(dap);
    assert_eq!(dap.frames(), [frame("stem.p", "stem.p", 2)]);
    let mut changes = breakpoint_changes(dap);
    dap.ok("continue", json!({"threadId": 1}));
    stopped(dap);
    assert_eq!(dap.frames(), [frame("stem.p", "stem.inc", 1)]);
    changes.extend(breakpoint_changes(dap));
    dap.ok("continue", json!({"threadId": 1}));
    stopped(dap);
    assert_eq!(dap.frames(), [frame("stem.p", "stem.inc", 2)]);
    changes.extend(breakpoint_changes(dap));
    assert!(
        changes
            .iter()
            .any(|change| change["breakpoint"]["verified"] == true),
        "the include breakpoints are confirmed: {changes:?}"
    );
    for change in &changes {
        assert!(
            !(change["breakpoint"]["id"] == other_id && change["breakpoint"]["verified"] == true),
            "a stop in an include confirmed a breakpoint of another file: {change}"
        );
    }
    let console = dap.output("console");
    assert!(console.contains("where you set no breakpoint"), "{console}");
}

/// The AVM matches a breakpoint by the name of its file, so a breakpoint in `dup/a/util.i` stops
/// in `dup/b/util.i` first. The adapter shows the stop where it is and says that no breakpoint of
/// the person is there, once.
pub fn a_file_with_the_same_name_stops_and_the_adapter_says_so(dap: &mut Dap, path: Paths) {
    let wanted = path("dup/a/util.i");
    dap.set_breakpoints(&wanted, &[2]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    let first = frames_with_paths(dap);
    assert_file(first[0].2.as_deref(), &path("dup/b/util.i"));
    let console = dap.output("console");
    assert!(console.contains("where you set no breakpoint"), "{console}");
    assert!(
        console.replace('\\', "/").contains("dup/b/util.i"),
        "{console}"
    );

    dap.step("continue");
    let second = frames_with_paths(dap);
    assert_file(second[0].2.as_deref(), &wanted);
    assert_eq!(
        dap.output("console")
            .matches("where you set no breakpoint")
            .count(),
        1
    );
}

/// R-code with a debug list: the AVM names the debug-list file as the file of the unit's own lines.
/// The source is found by the name of the r-code in the PROPATH, the breakpoint that was set in
/// the source is confirmed by the stop, and the frame shows the source at the line of the source.
pub fn r_code_shows_its_source_and_confirms_its_breakpoint(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints(&path("rc_prog.p"), &[5]);
    assert_eq!(set[0]["verified"], false, "{set}");
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    let shown = frames_with_paths(dap);
    assert_file(shown[0].2.as_deref(), &path("rc_prog.p"));
    assert_eq!(shown[0].1, 5);
    let confirmed = dap.event("breakpoint");
    assert_eq!(confirmed["breakpoint"]["verified"], true, "{confirmed}");
}

/// A hit count on a breakpoint in r-code decides its stop: the source is found, the stop is the
/// first hit, and `= 2` does not hold, so the program runs on and ends with no stop.
pub fn a_hit_count_in_rcode_skips_the_stop(dap: &mut Dap, path: Paths) {
    let set = dap.set_breakpoints_with(
        &path("rc_prog.p"),
        vec![json!({"line": 5, "hitCondition": "= 2"})],
    );
    assert_eq!(set[0]["verified"], false, "{set}");
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event_of(&["stopped", "exited"]).0, "exited");
}

/// A logpoint in r-code writes its message, with the source and the line of the editor, and never
/// stops.
pub fn a_logpoint_in_rcode_writes_and_never_stops(dap: &mut Dap, path: Paths) {
    let source = path("rc_prog.p");
    dap.set_breakpoints_with(&source, vec![json!({"line": 5, "logMessage": "line five"})]);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event_of(&["stopped", "exited"]).0, "exited");
    let written: Vec<(String, u64)> = dap
        .output_events("console")
        .iter()
        .filter(|body| body["source"]["path"] == source.as_str())
        .map(|body| {
            (
                body["output"].as_str().unwrap_or("").to_string(),
                body["line"].as_u64().unwrap_or(0),
            )
        })
        .collect();
    assert_eq!(written, [("line five\n".to_string(), 5)]);
}

/// R-code with a debug list and no source in the PROPATH or among the breakpoints: the frame has no
/// path, and the `source` request says why. Nothing crashes, and the program goes on.
pub fn r_code_with_no_source_says_so_in_the_source_answer(dap: &mut Dap, path: Paths) {
    // Only the include has a breakpoint, so no file of the editor is named like the r-code.
    dap.set_breakpoints(&path("twice.i"), &[3]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    dap.step("next");
    let body = dap.ok("stackTrace", json!({"threadId": 1}));
    let top = &body["stackFrames"][0];
    assert!(top["source"].get("path").is_none(), "{top}");
    let reference = top["source"]["sourceReference"]
        .as_i64()
        .expect("a reference");
    let answer = dap.request("source", json!({"sourceReference": reference}));
    assert_eq!(answer["success"], false, "{answer}");
    let message = answer["message"].as_str().unwrap_or("");
    assert!(
        message.contains("r-code") && message.contains("rc_prog.dbg"),
        "{message}"
    );
    dap.ok("next", json!({"threadId": 1}));
    assert_eq!(dap.event("exited")["exitCode"], 0);
    dap.event("terminated");
}

/// R-code compiled with no debug list: the AVM names the source, and sets no breakpoint on a line
/// of the unit. Such a breakpoint is refused with a reason at once and never shown as set, and the
/// program never stops there. A breakpoint in an include of it does stop.
pub fn r_code_with_no_debug_list_sets_no_breakpoint_on_its_own_lines(dap: &mut Dap, path: Paths) {
    let unit = path("rc_nodbg.p");
    let set = dap.set_breakpoints(&unit, &[3]);
    assert_eq!(set[0]["verified"], false, "{set}");
    assert!(
        set[0]["message"]
            .as_str()
            .unwrap_or("")
            .contains("did not set"),
        "{set}"
    );
    dap.set_breakpoints(&path("twice.i"), &[2]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame("rc_nodbg.r", "twice.i", 2)]);
    for change in breakpoint_changes(dap) {
        assert_ne!(
            change["breakpoint"]["id"], set[0]["id"],
            "the unit line was reported: {change}"
        );
    }
    let again = dap.set_breakpoints(&unit, &[3]);
    assert_eq!(again[0]["verified"], false, "{again}");
    // No stop at line 3 of the unit: the program runs to its end.
    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event("exited")["exitCode"], 0);
    dap.event("terminated");
}

/// An include on a PROPATH entry outside the work directory, in a launch whose `root` is the work
/// directory written with a trailing `/`. No map is named, so the editor's path goes to the AVM as
/// it is, and the stop is shown in that file.
pub fn an_include_on_another_propath_entry_stops_in_its_own_file(
    dap: &mut Dap,
    library_include: &str,
) {
    let set = dap.set_breakpoints(library_include, &[1]);
    assert!(
        !set[0]["message"]
            .as_str()
            .unwrap_or("")
            .contains("localRoot"),
        "{set}"
    );
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    let shown = frames_with_paths(dap);
    assert_eq!(shown[0].1, 1);
    assert_file(shown[0].2.as_deref(), library_include);
    let confirmed = dap.event("breakpoint");
    assert_eq!(confirmed["breakpoint"]["verified"], true, "{confirmed}");
}

/// An include whose last statement is on line 1 and that has five comment lines after it. The AVM
/// lists a request on a comment after the last statement past the end of the include (line 8 for
/// the 6 lines of `trail.i`, whatever line was asked for), and the program stops at the next
/// statement of the unit. No entry of the listing is a line that the include has, so such a
/// request is never shown as set, and no request takes the entry of another.
pub fn a_comment_after_the_last_statement_of_an_include_is_never_shown_as_set(
    dap: &mut Dap,
    path: Paths,
) {
    let trail = path("trail.i");
    dap.set_breakpoints(&trail, &[1, 2, 4]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame("trail_a.p", "trail.i", 1)]);
    let changes = breakpoint_changes(dap);
    let verified: Vec<&Value> = changes
        .iter()
        .filter(|change| change["breakpoint"]["verified"] == true)
        .collect();
    assert_eq!(verified.len(), 1, "{changes:?}");
    assert_eq!(verified[0]["breakpoint"]["line"], 1, "{changes:?}");
    let again = dap.set_breakpoints(&trail, &[1, 2, 4]);
    assert_eq!(again[0]["verified"], true, "{again}");
    assert_eq!(again[1]["verified"], false, "{again}");
    assert_eq!(again[2]["verified"], false, "{again}");

    dap.ok("continue", json!({"threadId": 1}));
    stopped(dap);
    assert_eq!(dap.frames(), [frame("trail_a.p", "trail_a.p", 4)]);
    for change in breakpoint_changes(dap) {
        assert_ne!(change["breakpoint"]["verified"], true, "{change}");
    }
}

/// A comment line in a class moves to the next statement, as in a procedure. The listing of a
/// class names its type (`Mv`), not its file, and that must not make the class an include: the move
/// is shown, at the line where the program stops.
pub fn a_moved_breakpoint_in_a_class_is_shown_where_it_stops(dap: &mut Dap, path: Paths) {
    let class = path("Mv.cls");
    // The class is not loaded yet: its breakpoints wait for the first stop in it.
    let set = dap.set_breakpoints(&class, &[4, 7]);
    assert_eq!(set[0]["verified"], false, "{set}");
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(
        dap.frames(),
        [
            frame("Mv:Mv", "Mv.cls", 6),
            frame("mv_cls.p", "mv_cls.p", 2)
        ]
    );
    let changes = breakpoint_changes(dap);
    let shown = |id: &Value| -> Option<u64> {
        changes
            .iter()
            .find(|change| {
                change["breakpoint"]["id"] == *id && change["breakpoint"]["verified"] == true
            })
            .and_then(|change| change["breakpoint"]["line"].as_u64())
    };
    assert_eq!(shown(&set[0]["id"]), Some(6), "{changes:?}");
    assert_eq!(shown(&set[1]["id"]), Some(7), "{changes:?}");
    dap.ok("continue", json!({"threadId": 1}));
    stopped(dap);
    assert_eq!(dap.frames()[0], frame("Mv:Mv", "Mv.cls", 7));
}

/// A comment line in a window file (`.w`) moves to the next statement. The listing names the file,
/// so it is the unit and the move is shown in the reply to `setBreakpoints`.
pub fn a_moved_breakpoint_in_a_window_file_is_shown_where_it_stops(dap: &mut Dap, path: Paths) {
    let window = path("moved.w");
    let set = dap.set_breakpoints(&window, &[4, 6]);
    assert_eq!(set[0]["verified"], true, "{set}");
    assert_eq!(set[0]["line"], 5, "{set}");
    assert_eq!(set[1]["verified"], true, "{set}");
    assert_eq!(set[1]["line"], 6, "{set}");
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame("moved.w", "moved.w", 5)]);
    dap.ok("continue", json!({"threadId": 1}));
    stopped(dap);
    assert_eq!(dap.frames(), [frame("moved.w", "moved.w", 6)]);
}

/// An include that a class method expands. The real AVM listed the breakpoints of such an include
/// in lines that are not the include's: for the requests 2 and 6 (a comment) of a 10-line include
/// it listed the lines 5 and 6, and the program stopped at line 1 of the include and at line 6 of
/// the class, never at line 6 of the include. So no request of it is shown as set, and a request
/// is never given the entry of another.
pub fn a_breakpoint_in_an_include_of_a_class_is_never_shown_as_set(dap: &mut Dap, path: Paths) {
    let include = path("ci10.i");
    dap.set_breakpoints(&include, &[2, 6]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    let changes = breakpoint_changes(dap);
    assert!(!changes.is_empty(), "the stop in the include said nothing");
    for change in &changes {
        assert_ne!(change["breakpoint"]["verified"], true, "{change}");
    }
    let again = dap.set_breakpoints(&include, &[2, 6]);
    assert_eq!(again[0]["verified"], false, "{again}");
    assert_eq!(again[1]["verified"], false, "{again}");
}

/// A unit need not be a `.p`, `.w` or `.r`: an include of `x.t` is one of a procedure.
pub fn a_breakpoint_in_an_include_of_a_unit_with_another_extension_is_shown_as_set(
    dap: &mut Dap,
    path: Paths,
) {
    let include = path("twice.i");
    dap.set_breakpoints(&include, &[2]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames()[0], frame("x.t", "twice.i", 2));
    let confirmed = dap.event("breakpoint");
    assert_eq!(confirmed["breakpoint"]["verified"], true, "{confirmed}");
    assert_eq!(confirmed["breakpoint"]["line"], 2, "{confirmed}");
}

/// A comment before a nested include stops in the nested include, and the listing of the outer
/// one names that stop in a line that the outer file does not stop at (line 8, a comment). The
/// AVM drops a later request for that line, which must not show as set.
pub fn a_leading_comment_of_an_include_never_shows_another_line_as_set(dap: &mut Dap, path: Paths) {
    let outer = path("lead_outer.i");
    dap.set_breakpoints(&outer, &[1, 8]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    assert_eq!(dap.frames(), [frame("lead_a.p", "lead_inner.i", 5)]);
    dap.step("next");
    assert_eq!(dap.frames(), [frame("lead_a.p", "lead_outer.i", 4)]);
    for change in breakpoint_changes(dap) {
        assert_ne!(change["breakpoint"]["verified"], true, "{change}");
    }
    let again = dap.set_breakpoints(&outer, &[1, 8]);
    assert_eq!(again[0]["verified"], false, "{again}");
    assert_eq!(again[1]["verified"], false, "{again}");
    // Neither line stops again: the AVM holds the first request as line 8 and drops the second.
    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event("exited")["exitCode"], 0);
}

/// The same for a class in a package (`pk.PkMv` in `pk/PkMv.cls`): the title of its listing is the
/// qualified type name.
pub fn a_moved_breakpoint_in_a_class_of_a_package_is_shown_where_it_stops(
    dap: &mut Dap,
    path: Paths,
) {
    let class = path("pk/PkMv.cls");
    let set = dap.set_breakpoints(&class, &[4]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames()[0], frame("pk.PkMv:PkMv", "PkMv.cls", 6));
    let changes = breakpoint_changes(dap);
    let shown = changes
        .iter()
        .find(|change| change["breakpoint"]["id"] == set[0]["id"])
        .map(|change| {
            (
                change["breakpoint"]["verified"].clone(),
                change["breakpoint"]["line"].clone(),
            )
        });
    assert_eq!(shown, Some((json!(true), json!(6))), "{changes:?}");
}

/// An include with an extension that is no source extension (`.inc`) in r-code: the listing has the
/// r-code as its title, like the one of a debug list, but the file is the include. A stop in
/// `dup/b/util.inc` that a breakpoint in `dup/a/util.inc` caused (the AVM matches by the name of
/// the file) gets the note that no breakpoint of the person is there, as it does with source.
pub fn a_stop_in_an_include_with_an_odd_extension_in_rcode_says_that_no_breakpoint_is_there(
    dap: &mut Dap,
    path: Paths,
) {
    dap.set_breakpoints(&path("dup/a/util.inc"), &[2]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_file(
        frames_with_paths(dap)[0].2.as_deref(),
        &path("dup/b/util.inc"),
    );
    let console = dap.output("console");
    assert!(console.contains("where you set no breakpoint"), "{console}");
    assert!(
        console.replace('\\', "/").contains("dup/b/util.inc"),
        "{console}"
    );
}
