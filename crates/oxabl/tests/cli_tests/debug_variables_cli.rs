//! The variables of a stopped program through `oxabl debug-adapter`: scopes, variables, paging,
//! `evaluate` and its refusals. The AVM is the fake (`oxabl_fake_avm`), which answers as the AVM
//! does (`docs/design/debugger.md`, "Variables, parameters, tables and fields") for the programs
//! of `tests/fixtures/debug`: `values.p` with `Holder.cls` has a value of each kind. The cases
//! that are in `common/variable_cases.rs` run against a real AVM in `debug_openedge.rs` too.

use crate::common;

use std::fs;

use common::dap::{Dap, Project};
use common::variable_cases::{
    self as cases, AFTER_COUNT_LINE, GETTER, GETTER_LINE, HIDE, HIDE_LINE, IN_DESCRIBE_LINE,
    IN_PEEK_LINE, IN_SUB1_LINE, IN_SUB2_LINE, INCLUDE, READ_HIDE, READ_HIDE_LINE, READ_SHADOW,
    READ_SHADOW_LINE, RUN_SUB1_LINE, SET_LOOK_LINE, SET_MAIN_LINE, SET_SHADOW_LINE, SET_SUB_LINE,
    SETVALS, SHADOW_SET, SHADOW_SET_LINE, SHARE, SHARE_LINE, SHARE_LOCAL, SHARE_LOCAL_LINE,
    SHARE_PARAM, SHARE_PARAM_LINE, UNREAD, VALUES, named, reference_of, scopes, text, variables,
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

/// A session of `getter.p` that logs the commands that the fake AVM gets, stopped at `line`.
fn logged_getter_session(line: u32) -> (Dap, Project, String) {
    let project = Project::new();
    let log = project.path("commands.log");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut arguments = project.launch_arguments(GETTER);
    arguments["env"] = json!({"OXABL_FAKE_AVM_COMMAND_LOG": log});
    dap.ok("launch", arguments);
    dap.event("initialized");
    stop_at(&mut dap, &project, GETTER, line);
    (dap, project, log)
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
fn what_is_not_a_read_of_the_frame_is_refused_with_its_reason_and_never_sent() {
    let (mut dap, _project, log) = logged_session();
    cases::evaluate_not_sent(&mut dap);
    // The AVM got no watch: an item of an array is read with `GET-ARRAY`.
    let sent = fs::read_to_string(&log).expect("the fake logs the commands it gets");
    assert!(
        sent.lines().all(|line| !line.starts_with("watch")),
        "a watch was sent:\n{sent}"
    );
    assert!(sent.contains("GET-ARRAY aBig"), "{sent}");
    dap.disconnect();
}

#[test]
fn a_hover_or_a_watch_never_runs_the_getter_of_a_property() {
    let (mut dap, _project, log) = logged_getter_session(GETTER_LINE);
    cases::a_hover_runs_no_getter(&mut dap);
    // No watch was sent: the members of the object are answered from what the view showed, and
    // the one `GET-CLASS-INFO` before the second opening is the person's.
    let sent = fs::read_to_string(&log).expect("the fake logs the commands it gets");
    assert!(
        sent.lines().all(|line| !line.starts_with("watch")),
        "a watch was sent:\n{sent}"
    );
    dap.disconnect();
}

#[test]
fn a_handle_gives_its_attributes_and_no_method() {
    let (mut dap, _project, log) = logged_getter_session(GETTER_LINE);
    cases::a_handle_gives_no_method(&mut dap);
    assert!(
        !fs::read_to_string(&log)
            .unwrap_or_default()
            .contains("watch"),
        "no member of the handle was sent"
    );
    // An attribute is sent.
    dap.request(
        "evaluate",
        json!({"expression": "hProc:TYPE", "context": "hover"}),
    );
    let sent = fs::read_to_string(&log).expect("the fake logs the commands it gets");
    assert!(sent.contains("watch hProc:TYPE"), "{sent}");
    dap.disconnect();
}

#[test]
fn a_method_frame_is_listed_once_for_each_stop() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, GETTER);
    stop_at(&mut dap, &project, "Counted.cls", IN_PEEK_LINE);
    cases::a_method_frame_is_listed_once_for_each_stop(&mut dap);
    dap.disconnect();
}

#[test]
fn a_hover_over_a_name_needs_no_watch_and_the_watches_are_bounded() {
    let (mut dap, _project, log) = logged_session();
    cases::open_frame(&mut dap);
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
    // The new stop has handed out references of its own, so the old one must not name one of
    // them: it still fails, and the new one works.
    let late = dap.request("variables", json!({"variablesReference": locals}));
    assert_eq!(late["success"], false, "{late}");
    assert!(text(&late, "message").contains("not valid"), "{late}");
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
    // The stack has the wrapper below the program, which the editor does not see: its place is no
    // frame id, and a request for it must not read the wrapper's variables.
    for frame_id in [0, 2, 99] {
        let response = dap.request("scopes", json!({"frameId": frame_id}));
        assert_eq!(response["success"], false, "{frame_id}");
        assert!(
            text(&response, "message").contains("not a frame of this stop"),
            "{response}"
        );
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

// Three visible frames: the procedure `p2` (frame 1), `p1` (frame 2) and the main block. The last
// line makes the fake AVM refuse some of the moves that select a frame.
fn deep_program(project: &Project, fault: &str) {
    fs::write(
        project.path("deep.p"),
        format!(
            "DEFINE VARIABLE iOne AS INTEGER NO-UNDO.\nPROCEDURE p2:\n    DEFINE VARIABLE iTwo AS INTEGER NO-UNDO.\n    iTwo = 2.\nEND PROCEDURE.\nPROCEDURE p1:\n    DEFINE VARIABLE iMid AS INTEGER NO-UNDO.\n    iMid = 1.\n    RUN p2.\nEND PROCEDURE.\niOne = 1.\nRUN p1.\n// {fault}\n"
        ),
    )
    .expect("a program");
}

fn local_names(dap: &mut Dap, frame_id: u64) -> Vec<String> {
    let scopes = scopes(dap, frame_id);
    variables(dap, reference_of(&scopes, "Locals"))
        .iter()
        .map(|variable| text(variable, "name"))
        .collect()
}

#[test]
fn a_move_that_fails_half_way_is_undone_and_every_frame_still_reads_its_own_variables() {
    let project = Project::new();
    deep_program(&project, "FAKE-REFUSE-MOVE:2");
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "deep.p");
    stop_at(&mut dap, &project, "deep.p", 4);
    assert_eq!(dap.frames().len(), 3);
    // Frame 3 is two moves up. The AVM refuses the second one, after the first has moved.
    let refused = dap.request("scopes", json!({"frameId": 3}));
    assert_eq!(refused["success"], false, "{refused}");
    // The selection went back: frame 1 is the newest frame, and frame 2 is its caller.
    assert_eq!(local_names(&mut dap, 1), ["iTwo", "iOne"]);
    assert_eq!(local_names(&mut dap, 2), ["iMid", "iOne"]);
    // So is the next step.
    assert_eq!(dap.step("next")["reason"], "step");
    assert_eq!(dap.frames()[0].0, "p2");
    dap.disconnect();
}

#[test]
fn a_session_that_cannot_select_the_newest_frame_again_ends() {
    let project = Project::new();
    deep_program(&project, "FAKE-REFUSE-MOVES-FROM:2");
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "deep.p");
    stop_at(&mut dap, &project, "deep.p", 4);
    // The second move is refused and so is the move back: the AVM stays on the caller, and the
    // answers of frame 1 would be those of another frame.
    let refused = dap.request("scopes", json!({"frameId": 3}));
    assert_eq!(refused["success"], false, "{refused}");
    dap.event("terminated");
    let next = dap.request("scopes", json!({"frameId": 1}));
    assert_eq!(next["success"], false, "{next}");
    dap.disconnect();
}

#[test]
fn a_hover_before_the_view_is_refused_and_another_context_reads_a_procedure_frame() {
    let (mut dap, _project) = session_at(RUN_SUB1_LINE);
    cases::a_hover_before_the_view_is_refused(&mut dap);
    dap.disconnect();
}

#[test]
fn nothing_lists_the_frame_of_a_method_but_the_view() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, GETTER);
    stop_at(&mut dap, &project, "Counted.cls", IN_PEEK_LINE);
    cases::nothing_lists_the_frame_of_a_method_but_the_view(&mut dap);
    dap.disconnect();
}

#[test]
fn a_watch_is_never_read_in_a_frame_where_its_name_is_a_property() {
    let project = Project::new();
    let log = project.path("commands.log");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut arguments = project.launch_arguments(SHARE);
    arguments["env"] = json!({"OXABL_FAKE_AVM_COMMAND_LOG": log});
    dap.ok("launch", arguments);
    dap.event("initialized");
    stop_at(&mut dap, &project, SHARE, SHARE_LINE);
    cases::a_watch_is_never_read_in_a_frame_where_its_name_is_a_property(&mut dap);
    // The AVM got the two watches of the dataset's attributes, and no other.
    let sent = fs::read_to_string(&log).expect("the fake logs the commands it gets");
    let watches: Vec<&str> = sent
        .lines()
        .filter(|line| line.starts_with("watch"))
        .collect();
    assert_eq!(
        watches,
        ["watch dsShared:NUM-BUFFERS", "watch dsShared:NUM-RELATIONS"],
        "{sent}"
    );
    dap.disconnect();
}

#[test]
fn a_hover_over_an_array_property_runs_no_getter() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, GETTER);
    stop_at(&mut dap, &project, "Counted.cls", IN_PEEK_LINE);
    cases::a_hover_over_an_array_property_runs_no_getter(&mut dap);
    dap.disconnect();
}

#[test]
fn nothing_lists_a_method_that_stopped_in_an_include() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, INCLUDE);
    stop_at(&mut dap, &project, "incbody.i", 1);
    cases::nothing_lists_a_method_that_stopped_in_an_include(&mut dap);
    dap.disconnect();
}

/// A session of `setvals.p` that logs the commands that the fake AVM gets, stopped at `line` of
/// `file`.
fn logged_set_session(program: &str, file: &str, line: u32) -> (Dap, Project, String) {
    logged_set_session_for(program, file, line, true)
}

fn logged_set_session_for(
    program: &str,
    file: &str,
    line: u32,
    takes_invalidated: bool,
) -> (Dap, Project, String) {
    let project = Project::new();
    let log = project.path("commands.log");
    let mut dap = Dap::spawn();
    let initialized = dap.ok(
        "initialize",
        json!({"adapterID": "oxabl", "supportsInvalidatedEvent": takes_invalidated}),
    );
    assert_eq!(initialized["supportsSetVariable"], true, "{initialized}");
    // No form of the `break` message stops on an error, a `STOP` or a throw (D6b): no filter.
    assert_eq!(initialized["exceptionBreakpointFilters"], json!([]));
    let mut arguments = project.launch_arguments(program);
    arguments["env"] = json!({"OXABL_FAKE_AVM_COMMAND_LOG": log});
    dap.ok("launch", arguments);
    dap.event("initialized");
    stop_at(&mut dap, &project, file, line);
    (dap, project, log)
}

fn sent_commands(log: &str) -> Vec<String> {
    fs::read_to_string(log)
        .expect("the fake logs the commands it gets")
        .lines()
        .map(str::to_string)
        .collect()
}

#[test]
fn a_variable_is_set_to_a_constant_and_the_program_goes_on_with_it() {
    let (mut dap, _project, log) = logged_set_session(SETVALS, SETVALS, SET_MAIN_LINE);
    cases::set_scalars(&mut dap);
    let sent = sent_commands(&log);
    assert!(
        sent.iter().any(|line| line == "assign VARIABLE iNum = 41"),
        "{sent:?}"
    );
    never_names_this_object(&sent);
    assert!(
        sent.iter()
            .any(|line| line == "assign VARIABLE cText = \"two words\""),
        "{sent:?}"
    );
    // A refused value, an object, a handle and a LONGCHAR were never sent.
    let assigns: Vec<&String> = sent.iter().filter(|l| l.starts_with("assign")).collect();
    for never in ["abc", "oSet", "hQuery", "lcBig", "~n", "iNoSuch"] {
        assert!(
            assigns.iter().all(|line| !line.contains(never)),
            "{never}: {assigns:?}"
        );
    }
    dap.disconnect();
}

#[test]
fn a_field_of_a_temp_table_and_an_item_of_an_array_are_set() {
    let (mut dap, _project, log) = logged_set_session(SETVALS, SETVALS, SET_MAIN_LINE);
    cases::set_fields_and_items(&mut dap);
    let sent = sent_commands(&log);
    assert!(
        sent.iter()
            .any(|line| line == "assign VARIABLE aInt[2] = 30"),
        "{sent:?}"
    );
    assert!(
        sent.iter()
            .any(|line| line == "assign FIELD ttSet.sNum = 5"),
        "{sent:?}"
    );
    dap.disconnect();
}

#[test]
fn a_parameter_a_local_and_a_variable_of_the_caller_are_set() {
    let (mut dap, _project, log) = logged_set_session(SETVALS, SETVALS, SET_SUB_LINE);
    cases::set_parameters_and_caller_frames(&mut dap);
    let sent = sent_commands(&log);
    assert!(
        sent.iter().any(|line| line == "assign PARAMETER ioNum = 9"),
        "{sent:?}"
    );
    dap.disconnect();
}

#[test]
fn a_property_is_never_assigned_because_assign_runs_its_setter() {
    let (mut dap, _project, log) = logged_set_session(SETVALS, SETVALS, SET_MAIN_LINE);
    cases::a_property_of_an_object_is_never_set(&mut dap);
    dap.disconnect();
    let (mut dap, _project, log_this) = logged_set_session(SETVALS, "Setter.cls", SET_LOOK_LINE);
    cases::a_property_of_this_object_is_never_set(&mut dap);
    for file in [log, log_this] {
        for line in sent_commands(&file)
            .iter()
            .filter(|l| l.starts_with("assign"))
        {
            assert!(
                !line.contains("Prop") && !line.contains("Sets") && !line.contains("oSet"),
                "{line}"
            );
        }
    }
    dap.disconnect();
}

// No command that the adapter sends names `THIS-OBJECT` (a set, a read-back, `GET-ARRAY`,
// `GET-CLASS-INFO`, `display`, `watch`): the AVM reads that name in the class of the object, where
// a property of a derived class can have the name of the member.
fn never_names_this_object(sent: &[String]) {
    for line in sent {
        assert!(!line.to_ascii_uppercase().contains("THIS-OBJECT"), "{line}");
    }
}

#[test]
fn a_member_that_a_property_of_the_object_hides_is_set_by_its_plain_name() {
    let (mut dap, _project, log) = logged_set_session(HIDE, "SetBase.cls", HIDE_LINE);
    cases::a_member_that_a_property_of_the_object_hides_is_set_by_its_plain_name(&mut dap);
    let sent = sent_commands(&log);
    assert!(sent.iter().any(|line| line == "assign Tag = 7"), "{sent:?}");
    never_names_this_object(&sent);
    dap.disconnect();
}

#[test]
fn a_member_is_read_by_its_plain_name_in_the_class_of_the_frame() {
    let (mut dap, _project, log) = logged_set_session(READ_HIDE, "ReadBase.cls", READ_HIDE_LINE);
    cases::a_member_is_read_by_its_plain_name_in_the_class_of_the_frame(&mut dap);
    let sent = sent_commands(&log);
    assert!(sent.iter().any(|l| l == "GET-ARRAY aTag"), "{sent:?}");
    assert!(sent.iter().any(|l| l == "GET-CLASS-INFO oTag"), "{sent:?}");
    never_names_this_object(&sent);
    dap.disconnect();
}

#[test]
fn a_member_that_a_local_shares_its_name_with_is_not_read() {
    let (mut dap, _project, log) =
        logged_set_session(READ_SHADOW, "ReadShadow.cls", READ_SHADOW_LINE);
    cases::a_member_that_a_local_shares_its_name_with_is_not_read(&mut dap);
    let sent = sent_commands(&log);
    assert!(sent.iter().any(|l| l == "GET-ARRAY aProp"), "{sent:?}");
    // The locals were read once each, and the members never: the only reads of the name.
    assert_eq!(
        sent.iter().filter(|l| l.ends_with("aProp")).count(),
        1,
        "{sent:?}"
    );
    never_names_this_object(&sent);
    dap.disconnect();
}

#[test]
fn a_local_that_has_the_name_of_a_property_is_not_set() {
    let (mut dap, _project, log) = logged_set_session(SETVALS, "Setter.cls", SET_SHADOW_LINE);
    cases::a_local_that_has_the_name_of_a_property_is_not_set(&mut dap);
    let sent = sent_commands(&log);
    assert!(
        sent.iter().any(|line| line == "assign Plain = \"later\""),
        "{sent:?}"
    );
    for line in sent.iter().filter(|l| l.starts_with("assign")) {
        assert!(!line.contains("Prop"), "{line}");
    }
    never_names_this_object(&sent);
    dap.disconnect();
}

#[test]
fn the_editor_is_told_to_ask_for_the_variables_again_after_a_set_when_it_takes_the_event() {
    let (mut dap, _project, _log) = logged_set_session(SETVALS, SETVALS, SET_MAIN_LINE);
    let scopes = scopes(&mut dap, 1);
    let locals = reference_of(&scopes, "Locals");
    variables(&mut dap, locals);
    let response = cases::set(&mut dap, locals, "iNum", "41");
    assert_eq!(response["success"], true, "{response}");
    let event = dap.event("invalidated");
    assert_eq!(event["areas"], json!(["variables"]));
    // A refused set changes nothing: no event.
    let refused = cases::set(&mut dap, locals, "lcBig", "x");
    assert_eq!(refused["success"], false);
    assert!(
        dap.event_within("invalidated", std::time::Duration::from_millis(400))
            .is_none()
    );
    dap.disconnect();
}

#[test]
fn no_invalidated_event_goes_to_an_editor_that_did_not_ask_for_it() {
    let (mut dap, _project, _log) = logged_set_session_for(SETVALS, SETVALS, SET_MAIN_LINE, false);
    let scopes = scopes(&mut dap, 1);
    let locals = reference_of(&scopes, "Locals");
    variables(&mut dap, locals);
    let response = cases::set(&mut dap, locals, "iNum", "41");
    assert_eq!(response["success"], true, "{response}");
    assert!(
        dap.event_within("invalidated", std::time::Duration::from_millis(400))
            .is_none()
    );
    dap.disconnect();
}

// The AVM leaves some reads unanswered. The set is real then, and the editor is told that the value
// it shows is the one that was typed.
#[test]
fn a_value_that_the_avm_does_not_read_back_is_shown_as_typed_and_said_so() {
    let (mut dap, _project, log) = logged_set_session("silent.p", "silent.p", 4);
    let scopes = scopes(&mut dap, 1);
    let locals = reference_of(&scopes, "Locals");
    variables(&mut dap, locals);
    let response = cases::set(&mut dap, locals, "iSilent", "5");
    assert_eq!(response["success"], true, "{response}");
    assert_eq!(response["body"]["readBack"], false, "{response}");
    assert_eq!(response["body"]["value"], "5");
    dap.wait_for_output("console", "gave no value back");
    let sent = sent_commands(&log);
    assert!(sent.iter().any(|l| l == "assign VARIABLE iSilent = 5"));
    dap.disconnect();
}

#[test]
fn a_handle_opens_as_its_attributes_and_no_method_is_sent() {
    let (mut dap, _project, log) = logged_set_session(SETVALS, SETVALS, SET_MAIN_LINE);
    cases::handles_open_as_their_attributes(&mut dap);
    let sent = sent_commands(&log);
    assert!(
        sent.iter().any(|line| line == "display hQuery:TYPE"),
        "{sent:?}"
    );
    assert!(
        sent.iter()
            .filter(|line| line.starts_with("display"))
            .all(|line| line.contains(":")),
        "{sent:?}"
    );
    for line in &sent {
        for method in ["GET-", "QUERY-CLOSE", "QUERY-OPEN", "SET-BUFFERS", "DELETE"] {
            assert!(!line.to_ascii_uppercase().contains(method), "{line}");
        }
    }
    assert!(
        sent.iter().all(|line| !line.starts_with("assign")),
        "{sent:?}"
    );
    dap.disconnect();
}

#[test]
fn a_name_that_two_rows_of_a_frame_share_is_not_set() {
    let (mut dap, _project, log) = logged_set_session(SHARE_LOCAL, SHARE_LOCAL, SHARE_LOCAL_LINE);
    cases::a_name_that_two_rows_of_a_frame_share_is_not_set(&mut dap);
    let sent = sent_commands(&log);
    assert!(
        sent.iter().all(|line| !line.starts_with("assign")),
        "{sent:?}"
    );
    dap.disconnect();
}

#[test]
fn a_parameter_that_has_the_name_of_a_variable_is_not_set() {
    let (mut dap, _project, log) = logged_set_session(SHARE_PARAM, SHARE_PARAM, SHARE_PARAM_LINE);
    cases::a_parameter_that_has_the_name_of_a_variable_is_not_set(&mut dap);
    // Only the caller's `iP` was assigned.
    let sent = sent_commands(&log);
    let assigns: Vec<&String> = sent.iter().filter(|l| l.starts_with("assign")).collect();
    assert_eq!(assigns, ["assign VARIABLE iP = 5"], "{sent:?}");
    dap.disconnect();
}

// A set in another frame can leave a method frame that this stop kept with no value for a name
// (the AVM gives no answer for `display`). The lists of a method run the getters of its object, and
// a stop reads them once: the frame keeps its lists, and the item shows that it is not read again.
#[test]
fn a_set_in_another_frame_never_lists_a_method_frame_again() {
    let (mut dap, _project, log) = logged_set_session(UNREAD, "Counted.cls", IN_PEEK_LINE);
    // The stack is known before a set looks at the other frames.
    assert_eq!(dap.frames()[0].0, "Counted:Peek");
    let top = scopes(&mut dap, 1);
    let members = variables(&mut dap, reference_of(&top, "THIS-OBJECT"));
    // `Hits` is the count that its own getter returns: the list of the frame ran it once.
    let runs = text(named(&members, "Hits"), "value");
    assert_eq!(runs, "1", "listing the frame runs the getter: {members:?}");
    let locals = reference_of(&top, "Locals");
    assert_eq!(
        text(named(&variables(&mut dap, locals), "iSeen"), "value"),
        "0"
    );
    // The caller sets its own `iSeen`, which the method lists as a local of its own.
    let (caller_locals, _) = cases::locals_of(&mut dap, 2);
    let response = cases::set(&mut dap, caller_locals, "iSeen", "5");
    assert_eq!(response["success"], true, "{response}");
    let listed = |log: &str| {
        sent_commands(log)
            .iter()
            .filter(|line| line.as_str() == "list variables")
            .count()
    };
    let before = listed(&log);
    let next = scopes(&mut dap, 1);
    let members = variables(&mut dap, reference_of(&next, "THIS-OBJECT"));
    assert_eq!(text(named(&members, "Hits"), "value"), runs, "{members:?}");
    assert_eq!(
        text(
            named(&variables(&mut dap, reference_of(&next, "Locals")), "iSeen"),
            "value"
        ),
        "(set in another frame; not read again)"
    );
    assert_eq!(listed(&log), before, "the method frame was listed again");
    dap.disconnect();
}

// A caller method has a local and a member with one name. A set of the member in the method that
// it called changes the member's storage, and the AVM's answer for the name is for one row only.
// No row of that name in the caller shows a value that may be stale, and the frame is not listed
// again (its lists run the getters of the object).
#[test]
fn a_set_marks_every_row_of_the_name_in_a_kept_method_frame() {
    let (mut dap, _project, log) = logged_set_session(SHADOW_SET, "ShadowSet.cls", SHADOW_SET_LINE);
    assert_eq!(dap.frames()[0].0, "ShadowSet:Inner");
    assert_eq!(dap.frames()[1].0, "ShadowSet:Outer");
    let caller = scopes(&mut dap, 2);
    let members = variables(&mut dap, reference_of(&caller, "THIS-OBJECT"));
    let runs = text(named(&members, "Hits"), "value");
    let locals = variables(&mut dap, reference_of(&caller, "Locals"));
    assert_eq!(text(named(&locals, "iVal"), "value"), "3", "{locals:?}");

    let top = scopes(&mut dap, 1);
    let response = cases::set(&mut dap, reference_of(&top, "THIS-OBJECT"), "iVal", "9");
    assert_eq!(response["success"], true, "{response}");
    let listed = |log: &str| {
        sent_commands(log)
            .iter()
            .filter(|line| line.as_str() == "list variables")
            .count()
    };
    let before = listed(&log);

    let marker = "(set in another frame; not read again)";
    let caller = scopes(&mut dap, 2);
    let locals = variables(&mut dap, reference_of(&caller, "Locals"));
    assert_eq!(text(named(&locals, "iVal"), "value"), marker, "{locals:?}");
    let members = variables(&mut dap, reference_of(&caller, "THIS-OBJECT"));
    assert_eq!(
        text(named(&members, "iVal"), "value"),
        marker,
        "{members:?}"
    );
    assert_eq!(text(named(&members, "Hits"), "value"), runs, "{members:?}");
    assert_eq!(listed(&log), before, "the method frame was listed again");
    dap.disconnect();
}

// A program with `depth` methods of one class that call each other, and the program that calls
// the first. The last method has `iEnd = 1.` on the line `CHAIN_END_LINE`.
fn chain_program(project: &Project, depth: usize) -> u32 {
    let mut class = String::from(
        "CLASS Chain:\n    DEFINE PUBLIC VARIABLE Runs AS INTEGER NO-UNDO.\n    DEFINE PUBLIC VARIABLE oSelf AS Chain NO-UNDO.\n    DEFINE PUBLIC PROPERTY Hits AS INTEGER NO-UNDO\n        GET():\n            Runs = Runs + 1.\n            RETURN Runs.\n        END GET.\n",
    );
    let mut line = 0;
    for number in 1..=depth {
        class.push_str(&format!("    METHOD PUBLIC VOID M{number}():\n"));
        if number < depth {
            class.push_str(&format!("        oSelf:M{}().\n", number + 1));
        } else {
            class.push_str("        DEFINE VARIABLE iEnd AS INTEGER NO-UNDO.\n");
            line = u32::try_from(class.matches('\n').count() + 1).expect("a small class");
            class.push_str("        iEnd = 1.\n");
        }
        class.push_str("    END METHOD.\n");
    }
    class.push_str("END CLASS.\n");
    fs::write(project.path("Chain.cls"), class).expect("a class");
    fs::write(
        project.path("chain.p"),
        "DEFINE VARIABLE oChain AS Chain NO-UNDO.\noChain = NEW Chain().\noChain:oSelf = oChain.\noChain:M1().\n",
    )
    .expect("a program");
    line
}

// The table of kept frames holds 16. A frame of a method is never dropped, because a second list
// would run the getters of its object again in the same stop. With 16 method frames kept, a new
// frame is refused with a reason, and nothing is sent to the AVM for it.
#[test]
fn a_table_full_of_method_frames_refuses_a_new_frame_and_never_lists_a_kept_one_again() {
    let project = Project::new();
    let log = project.path("commands.log");
    let line = chain_program(&project, 17);
    let mut dap = Dap::spawn();
    let mut arguments = project.launch_arguments("chain.p");
    arguments["env"] = json!({"OXABL_FAKE_AVM_COMMAND_LOG": log});
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    stop_at(&mut dap, &project, "Chain.cls", line);
    // 17 methods and the main block.
    assert_eq!(dap.frames().len(), 18, "{:?}", dap.frames());
    // The oldest frame first: the person opens the callers, and the newest method last.
    let mut hits = Vec::new();
    for frame in (2..=17).rev() {
        let scopes = scopes(&mut dap, frame);
        let members = variables(&mut dap, reference_of(&scopes, "THIS-OBJECT"));
        hits.push(text(named(&members, "Hits"), "value"));
    }
    let listed = |log: &str| {
        sent_commands(log)
            .iter()
            .filter(|line| line.as_str() == "list variables")
            .count()
    };
    let before = listed(&log);
    assert_eq!(before, 16);
    for frame in [1, 18] {
        let response = dap.request("scopes", json!({"frameId": frame}));
        assert_eq!(response["success"], false, "frame {frame}: {response}");
        let message = text(&response, "message");
        assert!(message.contains("too many frames"), "{message}");
    }
    assert_eq!(listed(&log), before, "a refused frame was listed");
    // The oldest method frame is still kept, and listing it again would run its getter.
    let scopes = scopes(&mut dap, 17);
    let members = variables(&mut dap, reference_of(&scopes, "THIS-OBJECT"));
    assert_eq!(
        text(named(&members, "Hits"), "value"),
        hits[0],
        "{members:?}"
    );
    assert_eq!(listed(&log), before, "a kept method frame was listed again");
    dap.disconnect();
}
