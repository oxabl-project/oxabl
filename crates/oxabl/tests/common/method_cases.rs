//! The cases of a launch of a class method that `debug_method_cli.rs` runs against the fake AVM
//! and `debug_openedge.rs` runs against a real AVM, with the same assertions.
//!
//! The classes are in `tests/fixtures/debug/calls`. A case gets a launched session (the
//! `initialized` event has come) and, for a case with a breakpoint, a function that names a file
//! of the project as the editor writes it. A case of the steps needs `stopOnEntry`.

use serde_json::{Value, json};

use super::dap::{Dap, frame};
use super::include_cases::{Paths, stopped};

pub const CALC: &str = "calls/Calc.cls";
pub const SOLO: &str = "calls/Solo.cls";
pub const BASE: &str = "calls/CalcBase.cls";
pub const SHAPE: &str = "calls/Shape.cls";

/// Runs to a breakpoint at `line` of `file`, checks the frame and runs to the end.
#[track_caller]
fn stop_and_finish(dap: &mut Dap, path: &str, file: &str, line: u64, name: &str, printed: &str) {
    let set = dap.set_breakpoints(path, &[u32::try_from(line).expect("a line")]);
    assert_eq!(set.as_array().map(Vec::len), Some(1), "{set}");
    dap.ok("configurationDone", Value::Null);
    stopped(dap);
    assert_eq!(dap.frames(), [frame(name, file, line)]);
    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event("exited")["exitCode"], 0);
    dap.event("terminated");
    let output = dap.output("stdout");
    assert!(output.contains(printed), "{output}");
}

/// `Stat`: the static method runs, and nothing else.
pub fn a_static_method_stops_in_it_and_runs_to_the_end(dap: &mut Dap, paths: Paths) {
    stop_and_finish(
        dap,
        &paths(CALC),
        "Calc.cls",
        9,
        "calls.Calc:Stat",
        "static ran",
    );
}

/// `Inst`: the method runs on a new object, after its constructor.
pub fn an_instance_method_runs_on_a_new_object(dap: &mut Dap, paths: Paths) {
    stop_and_finish(
        dap,
        &paths(CALC),
        "Calc.cls",
        14,
        "calls.Calc:Inst",
        "instance ran",
    );
}

/// `Over`: of two overloads, the one with no parameters runs.
pub fn the_overload_with_no_parameters_runs(dap: &mut Dap, paths: Paths) {
    stop_and_finish(
        dap,
        &paths(CALC),
        "Calc.cls",
        22,
        "calls.Calc:Over",
        "over with none",
    );
    assert!(!dap.output("stdout").contains("over with one"));
}

/// `BaseInst`: a method that the base class declares.
pub fn an_inherited_instance_method_stops_in_its_base_class(dap: &mut Dap, paths: Paths) {
    stop_and_finish(
        dap,
        &paths("calls/CalcBase.cls"),
        "CalcBase.cls",
        7,
        "calls.CalcBase:BaseInst",
        "base instance ran",
    );
}

/// `BaseStat`: a static method of the base class, named by the class of the file.
pub fn an_inherited_static_method_stops_in_its_base_class(dap: &mut Dap, paths: Paths) {
    stop_and_finish(
        dap,
        &paths("calls/CalcBase.cls"),
        "CalcBase.cls",
        3,
        "calls.CalcBase:BaseStat",
        "base static ran",
    );
}

/// `Count` of the abstract class `Shape`: a static method needs no object.
pub fn a_static_method_of_an_abstract_class_runs(dap: &mut Dap, paths: Paths) {
    stop_and_finish(
        dap,
        &paths(SHAPE),
        "Shape.cls",
        3,
        "calls.Shape:Count",
        "shape count ran",
    );
}

/// `stopOnEntry`: the first stop is line 1 of `class`, the topmost base class of the launched
/// one, before any statement.
#[track_caller]
fn entry(dap: &mut Dap, class: &str, file: &str) {
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "entry");
    assert_eq!(dap.frames(), [frame(class, file, 1)]);
}

#[track_caller]
fn step_to(dap: &mut Dap, how: &str, name: &str, file: &str, line: u64) {
    assert_eq!(dap.step(how)["reason"], "step");
    assert_eq!(dap.frames(), [frame(name, file, line)]);
}

#[track_caller]
fn step_off_the_end(dap: &mut Dap, printed: &str) {
    dap.ok("next", json!({"threadId": 1}));
    assert_eq!(dap.event("exited")["exitCode"], 0);
    dap.event("terminated");
    let output = dap.output("stdout");
    assert!(output.contains(printed), "{output}");
}

/// `Work` of `Solo`: the steps go through the constructor and on into the method.
pub fn stepping_goes_through_the_constructor_into_the_method(dap: &mut Dap) {
    entry(dap, "calls.Solo", "Solo.cls");
    step_to(dap, "stepIn", "calls.Solo:Solo", "Solo.cls", 3);
    step_to(dap, "next", "calls.Solo:Solo", "Solo.cls", 4);
    step_to(dap, "next", "calls.Solo:Work", "Solo.cls", 7);
    step_to(dap, "next", "calls.Solo:Work", "Solo.cls", 8);
    step_off_the_end(dap, "solo worked");
}

/// `BaseInst` of `CalcBase`, a class with no constructor: the first step is into the method.
pub fn stepping_into_an_object_with_no_constructor_reaches_the_method(dap: &mut Dap) {
    entry(dap, "calls.CalcBase", "CalcBase.cls");
    step_to(dap, "stepIn", "calls.CalcBase:BaseInst", "CalcBase.cls", 7);
}

/// `Stat` of `Calc`: the first step is into the static method.
pub fn stepping_from_entry_goes_into_the_static_method(dap: &mut Dap) {
    entry(dap, "calls.CalcBase", "CalcBase.cls");
    step_to(dap, "stepIn", "calls.Calc:Stat", "Calc.cls", 9);
}
