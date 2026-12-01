//! The variables of a stopped program through `oxabl debug-adapter`: scopes, variables, paging,
//! `evaluate` and its refusals. The AVM is the fake (`oxabl_fake_avm`), which answers as the AVM
//! does (`docs/design/debugger.md`, "Variables, parameters, tables and fields") for the programs
//! of `tests/fixtures/debug`: `values.p` with `Holder.cls` has a value of each kind. The cases
//! that are in `common/variable_cases.rs` run against a real AVM in `debug_openedge.rs` too.

mod common;

use std::fs;

use common::dap::{Dap, Project};
use common::variable_cases::{
    self as cases, AFTER_COUNT_LINE, IN_DESCRIBE_LINE, IN_SUB1_LINE, IN_SUB2_LINE, RUN_SUB1_LINE,
    VALUES, named, reference_of, scopes, text, variables,
};
use serde_json::{Value, json};

fn launch(dap: &mut Dap, project: &Project, program: &str) {
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", project.launch_arguments(program));
    dap.event("initialized");
}

fn stop_at(dap: &mut Dap, project: &Project, file: &str, line: u32) {
    let breakpoints = dap.set_breakpoints(&project.path(file), &[line]);
    // A file other than the one of the first stop is confirmed when the program stops in it.
    if file == VALUES {
        assert_eq!(breakpoints[0]["verified"], true, "{breakpoints}");
    }
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
}

/// A session of `values.p` stopped at `line`.
fn session_at(line: u32) -> (Dap, Project) {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, VALUES);
    stop_at(&mut dap, &project, VALUES, line);
    (dap, project)
}

/// A session that logs the commands that the fake AVM gets, stopped at `values.p` line 37.
fn logged_session() -> (Dap, Project, String) {
    let project = Project::new();
    let log = project.path("commands.log");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut arguments = project.launch_arguments(VALUES);
    arguments["env"] = json!({"OXABL_FAKE_AVM_COMMAND_LOG": log});
    dap.ok("launch", arguments);
    dap.event("initialized");
    stop_at(&mut dap, &project, VALUES, RUN_SUB1_LINE);
    (dap, project, log)
}

#[test]
fn the_main_block_shows_its_variables_and_its_tables() {
    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    cases::main_block(&mut dap);
    dap.disconnect();
}

#[test]
fn an_array_is_read_in_pages_and_an_unpaged_request_is_bounded() {
    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    cases::array_paging(&mut dap);
    dap.disconnect();
}

#[test]
fn temp_tables_and_buffers_show_the_fields_of_their_current_record() {
    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    cases::tables_and_buffers(&mut dap);
    dap.disconnect();
}

#[test]
fn a_dataset_shows_the_attributes_that_the_avm_can_read() {
    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    cases::dataset(&mut dap);
    dap.disconnect();
}

#[test]
fn an_object_shows_its_members_and_each_base_class_below_it() {
    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    cases::object_hierarchy(&mut dap);
    dap.disconnect();
}

#[test]
fn a_procedure_shows_its_parameters_with_their_mode() {
    let (mut dap, _project) = session_at(IN_SUB1_LINE);
    cases::procedure_parameters(&mut dap);
    dap.disconnect();
}

#[test]
fn a_table_parameter_opens_as_a_buffer() {
    let (mut dap, _project) = session_at(IN_SUB2_LINE);
    cases::table_parameter(&mut dap);
    dap.disconnect();
}

#[test]
fn a_method_shows_this_object_apart_and_a_caller_frame_shows_its_own_variables() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, VALUES);
    stop_at(&mut dap, &project, "Holder.cls", IN_DESCRIBE_LINE);
    cases::method_frames(&mut dap);
    dap.disconnect();
}

#[test]
fn evaluate_reads_a_reference_in_the_frame_that_the_editor_names() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, VALUES);
    stop_at(&mut dap, &project, "Holder.cls", IN_DESCRIBE_LINE);
    cases::evaluate_in_frames(&mut dap);
    dap.disconnect();
}

#[test]
fn evaluate_reads_names_items_fields_and_properties_and_opens_objects() {
    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    cases::evaluate_references(&mut dap);
    dap.disconnect();
}

#[test]
fn evaluate_refuses_what_is_not_a_read_and_never_sends_it_to_the_avm() {
    let (mut dap, _project, log) = logged_session();
    cases::evaluate_refusals(&mut dap);
    // The AVM got no watch of any of them.
    let sent = fs::read_to_string(&log).expect("the fake logs the commands it gets");
    assert!(
        sent.lines().all(|line| !line.starts_with("watch")),
        "a watch was sent:\n{sent}"
    );
    dap.disconnect();
}

#[test]
fn a_hover_over_a_name_needs_no_watch_and_the_watches_are_bounded() {
    let (mut dap, _project, log) = logged_session();
    for _ in 0..3 {
        dap.ok(
            "evaluate",
            json!({"expression": "iCount", "context": "hover"}),
        );
    }
    assert!(
        !fs::read_to_string(&log)
            .unwrap_or_default()
            .contains("watch"),
        "a variable that `list variables` shows is read from it"
    );
    cases::watch_bound(&mut dap);
    dap.disconnect();
}

#[test]
fn a_reference_ends_when_the_program_runs_and_a_new_stop_shows_new_values() {
    let (mut dap, _project) = session_at(AFTER_COUNT_LINE - 1);
    let scopes_before = scopes(&mut dap, 1);
    let locals = reference_of(&scopes_before, "Locals");
    assert_eq!(
        text(named(&variables(&mut dap, locals), "iCount"), "value"),
        "1"
    );

    // `iCount = iCount + 1` runs.
    assert_eq!(dap.step("next")["reason"], "step");
    let stale = dap.request("variables", json!({"variablesReference": locals}));
    assert_eq!(stale["success"], false);
    assert!(text(&stale, "message").contains("not valid"), "{stale}");
    let scopes_after = scopes(&mut dap, 1);
    let after = variables(&mut dap, reference_of(&scopes_after, "Locals"));
    assert_eq!(text(named(&after, "iCount"), "value"), "2");
    dap.disconnect();
}

#[test]
fn a_question_while_the_program_runs_or_about_a_frame_that_is_not_there_fails() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "slow.p");
    stop_at(&mut dap, &project, "slow.p", 3);
    dap.ok("continue", json!({"threadId": 1}));
    for (command, arguments) in [
        ("scopes", json!({"frameId": 1})),
        ("variables", json!({"variablesReference": 1})),
        ("evaluate", json!({"expression": "iOut"})),
    ] {
        let response = dap.request(command, arguments);
        assert_eq!(response["success"], false, "{command}");
        assert!(text(&response, "message").contains("running"), "{response}");
    }
    dap.disconnect();

    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    for frame_id in [0, 99] {
        let response = dap.request("scopes", json!({"frameId": frame_id}));
        assert_eq!(response["success"], false, "{frame_id}");
    }
    // The session is still in step after the refusals.
    assert!(!scopes(&mut dap, 1).is_empty());
    let unknown = dap.request("variables", json!({"variablesReference": 4000}));
    assert_eq!(unknown["success"], false);
    dap.disconnect();
}

#[test]
fn a_long_value_is_cut_whole_through_the_row_wrapping_of_the_avm() {
    let project = Project::new();
    fs::write(
        project.path("long.p"),
        format!(
            "DEFINE VARIABLE cBig AS CHARACTER NO-UNDO.\nDEFINE VARIABLE cEmpty AS CHARACTER NO-UNDO.\ncBig = \"{}\".\nMESSAGE \"long done\".\n",
            "é".repeat(2500)
        ),
    )
    .expect("a program");
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "long.p");
    stop_at(&mut dap, &project, "long.p", 4);
    let scopes = scopes(&mut dap, 1);
    let locals = variables(&mut dap, reference_of(&scopes, "Locals"));
    let shown = text(named(&locals, "cBig"), "value");
    assert_eq!(shown.chars().count(), 1000 + 1, "the cut and its sign");
    assert!(shown.starts_with("\"éé") && shown.ends_with('…'));
    assert_eq!(text(named(&locals, "cEmpty"), "value"), "\"\"");
    dap.disconnect();
}
