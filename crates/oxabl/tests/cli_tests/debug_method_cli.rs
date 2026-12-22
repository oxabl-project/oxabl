//! A launch of a class method in `oxabl debug-adapter`, over stdio against the fake AVM
//! (`docs/design/debugger.md`, "Launch a class method"). The cases that start the AVM are in
//! `common/method_cases.rs` and run against a real AVM in `debug_openedge.rs` too.

use crate::common;

use std::fs;

use common::dap::{Dap, Project};
use common::include_cases::Paths;
use common::method_cases as cases;
use serde_json::{Value, json};

fn launch_arguments(project: &Project, program: &str, extra: Value) -> Value {
    let mut arguments = project.launch_arguments(program);
    arguments["propath"] = json!([project.dir.path().to_string_lossy()]);
    for (key, value) in extra.as_object().expect("an object") {
        arguments[key] = value.clone();
    }
    arguments
}

fn session(program: &str, extra: Value) -> (Dap, Project) {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", launch_arguments(&project, program, extra));
    dap.event("initialized");
    (dap, project)
}

fn case(program: &str, method: &str, case: fn(&mut Dap, Paths)) {
    let (mut dap, project) = session(program, json!({"method": method}));
    case(&mut dap, &|file| project.path(file));
    dap.disconnect();
}

/// The message of a launch that is refused before the AVM starts: the AVM would write its process
/// id to the file that the variable names.
fn refused(project: &Project, program: &str, extra: Value) -> String {
    let started = project.path("avm.pid");
    let mut arguments = launch_arguments(project, program, extra);
    arguments["env"] = json!({"OXABL_FAKE_AVM_PID_FILE": started});
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    dap.disconnect();
    assert!(!fs::exists(&started).expect("the pid file"), "the AVM ran");
    response["message"].as_str().unwrap_or("").to_string()
}

#[track_caller]
fn assert_refused(program: &str, method: &str, reason: &str) {
    let message = refused(&Project::new(), program, json!({"method": method}));
    assert!(message.contains(reason), "{message}");
}

#[test]
fn a_static_method_is_run_by_its_class() {
    case(
        cases::CALC,
        "Stat",
        cases::a_static_method_stops_in_it_and_runs_to_the_end,
    );
}

#[test]
fn an_instance_method_is_run_on_a_new_object() {
    case(
        cases::CALC,
        "Inst",
        cases::an_instance_method_runs_on_a_new_object,
    );
}

#[test]
fn of_two_overloads_the_one_with_no_parameters_is_run() {
    case(
        cases::CALC,
        "over",
        cases::the_overload_with_no_parameters_runs,
    );
}

#[test]
fn a_method_of_a_base_class_is_run() {
    case(
        cases::CALC,
        "BaseInst",
        cases::an_inherited_instance_method_stops_in_its_base_class,
    );
    case(
        cases::CALC,
        "BaseStat",
        cases::an_inherited_static_method_stops_in_its_base_class,
    );
}

#[test]
fn a_static_method_of_an_abstract_class_is_run() {
    case(
        cases::SHAPE,
        "Count",
        cases::a_static_method_of_an_abstract_class_runs,
    );
}

#[test]
fn steps_from_entry_reach_the_method() {
    type Case = (&'static str, &'static str, fn(&mut Dap));
    let steps: [Case; 3] = [
        (
            cases::SOLO,
            "Work",
            cases::stepping_goes_through_the_constructor_into_the_method,
        ),
        (
            cases::BASE,
            "BaseInst",
            cases::stepping_into_an_object_with_no_constructor_reaches_the_method,
        ),
        (
            cases::CALC,
            "Stat",
            cases::stepping_from_entry_goes_into_the_static_method,
        ),
    ];
    for (program, method, case) in steps {
        let extra = json!({"method": method, "stopOnEntry": true});
        let (mut dap, _project) = session(program, extra);
        case(&mut dap);
        dap.disconnect();
    }
}

#[test]
fn a_method_that_takes_arguments_is_refused() {
    assert_refused(cases::CALC, "WithArgs", "takes arguments");
}

#[test]
fn a_name_that_is_no_method_is_refused() {
    assert_refused(cases::CALC, "Missing", "has no method Missing");
    assert_refused(cases::CALC, "iSeen", "has no method iSeen");
}

#[test]
fn a_method_that_is_not_public_is_refused() {
    assert_refused(cases::CALC, "Hidden", "is not PUBLIC");
}

#[test]
fn an_instance_method_of_an_abstract_class_is_refused() {
    assert_refused(cases::SHAPE, "Draw", "is abstract");
}

#[test]
fn a_method_needs_a_class_file_as_its_program() {
    assert_refused("inc_a.p", "Stat", "a .cls file");
    let project = Project::new();
    let mut arguments = json!({"method": "Stat", "class": "calls.Calc"});
    arguments["program"] = Value::Null;
    let message = refused(&project, cases::CALC, arguments);
    assert!(message.contains("needs program"), "{message}");
}

#[test]
fn a_file_that_is_no_class_is_refused() {
    let files = [
        (
            "calls/IThing.cls",
            "INTERFACE calls.IThing:\n    METHOD PUBLIC VOID Stat().\nEND INTERFACE.\n",
            "is not a class",
        ),
        (
            "calls/Wrong.cls",
            "CLASS calls.Other:\n    METHOD PUBLIC VOID Stat():\n    END METHOD.\nEND CLASS.\n",
            "does not match the path",
        ),
        ("calls/Empty.cls", "/* nothing */\n", "has no class"),
    ];
    for (name, source, reason) in files {
        let project = Project::new();
        fs::write(project.path(name), source).expect("a class file");
        let message = refused(&project, name, json!({"method": "Stat"}));
        assert!(message.contains(reason), "{message}");
    }
}

#[test]
fn a_method_that_an_include_of_the_class_declares_is_found() {
    let project = Project::new();
    fs::write(
        project.path("calls/body.i"),
        "METHOD PUBLIC STATIC VOID FromInclude():\n    MESSAGE \"from the include\".\nEND METHOD.\n",
    )
    .expect("an include");
    fs::write(
        project.path("calls/Parts.cls"),
        "CLASS calls.Parts:\n    {calls/body.i}\nEND CLASS.\n",
    )
    .expect("a class");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let extra = json!({"method": "FromInclude"});
    dap.ok(
        "launch",
        launch_arguments(&project, "calls/Parts.cls", extra),
    );
    dap.event("initialized");
    dap.ok("configurationDone", Value::Null);
    dap.event("terminated");
    let output = dap.output("stdout");
    assert!(output.contains("from the include"), "{output}");
    dap.disconnect();
}

#[test]
fn a_class_that_cannot_be_read_is_refused() {
    assert_refused("calls/None.cls", "Stat", "cannot read");
}

#[test]
fn a_base_class_that_cannot_be_read_is_named() {
    let project = Project::new();
    fs::remove_file(project.path("calls/CalcBase.cls")).expect("the base class");
    let message = refused(&project, cases::CALC, json!({"method": "BaseInst"}));
    assert!(message.contains("base class calls.CalcBase"), "{message}");
}

#[test]
fn the_class_of_a_container_is_read_through_the_path_map() {
    let project = Project::new();
    let local = project.dir.path().to_string_lossy().into_owned();
    let message = refused(
        &project,
        cases::CALC,
        json!({
            "method": "WithArgs",
            "program": "/avm/work/calls/Calc.cls",
            "propath": ["/avm/work"],
            "pathMappings": [{"localRoot": local, "remoteRoot": "/avm/work"}],
        }),
    );
    assert!(message.contains("takes arguments"), "{message}");
}
