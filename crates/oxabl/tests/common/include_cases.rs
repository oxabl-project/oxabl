//! The cases of the include files and of r-code that `debug_paths_cli.rs` runs against the fake AVM
//! and `debug_openedge.rs` runs against a real AVM, with the same assertions: a fact that the fake
//! states and the AVM does not give fails the real run.
//!
//! The programs are in `tests/fixtures/debug`. A case gets a launched session (the `initialized`
//! event has come) and a function that names a file of the project as the editor writes it.

use std::time::Duration;

use serde_json::{Value, json};

use super::dap::{Dap, frame};

pub type Paths<'a> = &'a dyn Fn(&str) -> String;

/// The programs of the cases.
pub const TWO_UNITS: &str = "inc_a.p";
pub const ARGS: &str = "inc_args.p";
pub const NESTED: &str = "inc_nest.p";
pub const SAME_NAME: &str = "inc_dup.p";
pub const RCODE: &str = "rc_prog.p";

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
    assert_eq!(frames_with_paths(dap)[0].2.as_deref(), Some(twice.as_str()));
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
    assert_eq!(deep[0].2.as_deref(), Some(path("sub/deep.i").as_str()));
    dap.step("continue");
    assert_eq!(dap.frames(), [frame("inc_nest.p", "outer.i", 3)]);
}

/// A line that the AVM does not place must not be shown as the line of another breakpoint. The
/// AVM lists a breakpoint of an include once for each place it matches, with the same id and
/// line, so a pairing that does not drop the repeats gives the unplaced line to a repeat. The
/// real AVM also moves such a line to a line that the include does not have.
pub fn an_unplaced_line_is_not_given_to_a_repeated_entry(dap: &mut Dap, path: Paths) {
    let twice = path("twice.i");
    dap.set_breakpoints(&twice, &[2, 4]);
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    let mut changes = vec![dap.event("breakpoint")];
    while let Some(more) = dap.event_within("breakpoint", Duration::from_millis(500)) {
        changes.push(more);
    }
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
    assert_eq!(first[0].2.as_deref(), Some(path("dup/b/util.i").as_str()));
    let console = dap.output("console");
    assert!(console.contains("where you set no breakpoint"), "{console}");
    assert!(console.contains("dup/b/util.i"), "{console}");

    dap.step("continue");
    let second = frames_with_paths(dap);
    assert_eq!(second[0].2.as_deref(), Some(wanted.as_str()));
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
    assert_eq!(shown[0].2.as_deref(), Some(path("rc_prog.p").as_str()));
    assert_eq!(shown[0].1, 5);
    let confirmed = dap.event("breakpoint");
    assert_eq!(confirmed["breakpoint"]["verified"], true, "{confirmed}");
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
