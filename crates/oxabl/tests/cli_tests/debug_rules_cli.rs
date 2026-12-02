//! Conditions, hit counts and log messages of breakpoints through `oxabl debug-adapter`, with the
//! fake AVM (`oxabl_fake_avm`) as the AVM. The cases are in `common/rule_cases.rs` and run against
//! a real AVM in `debug_openedge.rs` with the same assertions.
//!
//! **A condition, a hit count or a log message never runs program code**
//! (`docs/design/debugger.md`, "Conditions, hit counts and log messages"): the tests that read the
//! command log of the fake show which questions the adapter asked, and the tests with a counting
//! getter show that none ran one.

use crate::common;

use std::fs;

use common::dap::{Dap, Project};
use common::rule_cases::{self as cases, Paths};
use serde_json::{Value, json};

fn run_case(program: &str, case: fn(&mut Dap, Paths)) {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", project.launch_arguments(program));
    dap.event("initialized");
    case(&mut dap, &|name| project.path(name));
    dap.disconnect();
}

/// A session whose fake AVM logs the commands that it gets.
fn logged_session(program: &str) -> (Dap, Project, String) {
    let project = Project::new();
    let log = project.path("commands.log");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut arguments = project.launch_arguments(program);
    arguments["env"] = json!({"OXABL_FAKE_AVM_COMMAND_LOG": log});
    dap.ok("launch", arguments);
    dap.event("initialized");
    (dap, project, log)
}

fn commands(log: &str) -> Vec<String> {
    fs::read_to_string(log)
        .unwrap_or_default()
        .lines()
        .map(str::to_string)
        .collect()
}

#[test]
fn the_adapter_says_that_it_takes_conditions_hit_counts_and_log_messages() {
    let mut dap = Dap::spawn();
    let capabilities = dap.ok("initialize", json!({"adapterID": "oxabl"}));
    for key in [
        "supportsConditionalBreakpoints",
        "supportsHitConditionalBreakpoints",
        "supportsLogPoints",
    ] {
        assert_eq!(capabilities[key], true, "{capabilities}");
    }
    dap.disconnect();
}

#[test]
fn a_condition_stops_only_where_it_holds() {
    run_case(cases::PROGRAM, cases::a_condition_stops_only_where_it_holds);
}

#[test]
fn a_condition_reads_parameters_fields_items_and_decimals() {
    run_case(
        cases::PROGRAM,
        cases::a_condition_reads_parameters_fields_items_and_decimals,
    );
}

#[test]
fn a_hit_count_stops_on_the_hits_that_it_names() {
    run_case(
        cases::PROGRAM,
        cases::a_hit_count_stops_on_the_hits_that_it_names,
    );
}

#[test]
fn a_hit_count_counts_only_the_hits_that_pass_the_condition() {
    run_case(
        cases::PROGRAM,
        cases::a_hit_count_counts_only_the_hits_that_pass_the_condition,
    );
}

#[test]
fn the_unknown_value_in_a_condition() {
    run_case(cases::PROGRAM, cases::the_unknown_value_in_a_condition);
}

#[test]
fn a_logpoint_writes_its_message_and_never_stops() {
    run_case(
        cases::PROGRAM,
        cases::a_logpoint_writes_its_message_and_never_stops,
    );
}

#[test]
fn a_condition_that_cannot_be_read_stops_and_says_why() {
    run_case(
        cases::PROGRAM,
        cases::a_condition_that_cannot_be_read_stops_and_says_why,
    );
}

#[test]
fn a_text_that_is_not_read_is_not_set() {
    run_case(cases::PROGRAM, cases::a_text_that_is_not_read_is_not_set);
}

#[test]
fn a_step_onto_a_breakpoint_with_a_rule_stops_and_counts_nothing() {
    run_case(
        cases::PROGRAM,
        cases::a_step_onto_a_breakpoint_with_a_rule_stops_and_counts_nothing,
    );
}

#[test]
fn a_logpoint_hit_during_a_step_writes_its_message_and_ends_the_step() {
    run_case(
        cases::PROGRAM,
        cases::a_logpoint_hit_during_a_step_writes_its_message_and_ends_the_step,
    );
}

#[test]
fn a_hit_count_goes_on_when_the_set_is_sent_again_and_restarts_when_the_rule_changes() {
    run_case(
        cases::PROGRAM,
        cases::a_hit_count_goes_on_when_the_set_is_sent_again_and_restarts_when_the_rule_changes,
    );
}

#[test]
fn a_condition_in_a_procedure_frame_runs_no_getter() {
    run_case(
        cases::GETTER,
        cases::a_condition_in_a_procedure_frame_runs_no_getter,
    );
}

#[test]
fn a_rule_in_the_include_of_a_method_is_not_applied_and_runs_no_getter() {
    run_case(
        cases::INCLUDE,
        cases::a_rule_in_the_include_of_a_method_is_not_applied_and_runs_no_getter,
    );
}

#[test]
fn a_value_is_not_read_in_a_class_file() {
    run_case(cases::GETTER, cases::a_value_is_not_read_in_a_class_file);
}

// The questions that the adapter asks to decide a stop: the lists of a procedure frame, the
// current record and the items of an array. Never a `watch`, which the AVM keeps for the session
// and reads again in every frame, and never a `GET-CLASS-INFO`, which runs the getters.
#[test]
fn the_questions_for_a_decision_are_reads_that_run_no_code() {
    let (mut dap, project, log) = logged_session(cases::PROGRAM);
    let file = project.path(cases::PROGRAM);
    dap.set_breakpoints_with(
        &file,
        vec![
            cases::with(
                cases::FIRST,
                json!({"condition": "ttItem.itemNum = 2 AND aSlot[2] = 20 AND dRate = 1.5"}),
            ),
            cases::with(cases::SECOND, json!({"logMessage": "{ipTag}"})),
        ],
    );
    assert!(cases::stops(&mut dap).len() == 1);
    dap.disconnect();
    let sent = commands(&log);
    assert!(sent.iter().any(|c| c == "list variables"), "{sent:?}");
    assert!(sent.iter().any(|c| c == "GET-FIELDS ttItem"), "{sent:?}");
    assert!(sent.iter().any(|c| c == "GET-ARRAY aSlot"), "{sent:?}");
    for command in &sent {
        let lower = command.to_ascii_lowercase();
        assert!(
            !lower.contains("watch") && !lower.starts_with("get-class-info"),
            "a decision sent {command:?}"
        );
    }
}

// A rule that reads nothing asks nothing, and a rule in the include of a method asks nothing: the
// AVM does not say where that breakpoint stops, so the rule is not applied.
#[test]
fn a_hit_count_asks_nothing_and_a_method_frame_is_never_listed() {
    let (mut dap, project, log) = logged_session(cases::INCLUDE);
    dap.set_breakpoints_with(
        &project.path("incbody.i"),
        vec![cases::with(1, json!({"condition": "iSeen = 0"}))],
    );
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    let sent = commands(&log);
    for command in &sent {
        assert!(
            command.starts_with("SETPROP") || command.starts_with("break") || command == "cont",
            "a decision in a method sent {command:?}: {sent:?}"
        );
    }
    dap.disconnect();

    let (mut dap, project, log) = logged_session(cases::PROGRAM);
    dap.set_breakpoints_with(
        &project.path(cases::PROGRAM),
        vec![cases::with(cases::FIRST, json!({"hitCondition": ">= 6"}))],
    );
    assert!(cases::stops(&mut dap).is_empty());
    dap.disconnect();
    for command in commands(&log) {
        assert!(
            command.starts_with("SETPROP") || command.starts_with("break") || command == "cont",
            "a hit count sent {command:?}"
        );
    }
}

// The real-AVM case `the_comparisons_that_the_adapter_evaluates_are_those_of_abl` compares the
// adapter's values with those of ABL for each line `lCnn = (expression).` of `semantics.p`. This
// test needs no AVM: it shows that the adapter reads each of those expressions as a condition and
// as a part of a log message (so a case that it refuses cannot pass as "the same"), and that the
// lists of the case match the program.
#[test]
fn every_expression_of_the_semantics_program_is_read_by_the_adapter() {
    use oxabl_dap::rules::Rule;

    let cases = cases::semantic_cases();
    assert!(cases.len() >= 30, "{} cases", cases.len());
    for (name, expression) in &cases {
        let rule = Rule::parse(Some(expression), None, None)
            .unwrap_or_else(|error| panic!("{name} {expression}: {error}"));
        assert!(rule.is_some(), "{expression}");
    }
    let groups = cases::semantic_groups(&cases);
    for (index, group) in groups.iter().enumerate() {
        let message = cases::semantic_message(group);
        let rule = Rule::parse(None, None, Some(&message))
            .unwrap_or_else(|error| panic!("group {index}: {error}"));
        assert!(rule.is_some_and(|rule| rule.is_logpoint()));
        assert!(cases::semantic_group_line(index) > 0);
    }
    for closed in cases::FAIL_CLOSED {
        assert!(
            cases.iter().any(|(_, expression)| expression == closed),
            "{closed} is not a case of semantics.p"
        );
    }
}

#[test]
fn a_local_variable_hides_the_variable_of_the_program() {
    run_case(
        cases::SHADOW,
        cases::a_local_variable_hides_the_variable_of_the_program,
    );
}

#[test]
fn a_logpoint_in_an_include_that_one_unit_expands_writes_and_never_stops() {
    run_case(
        "inc_args.p",
        cases::a_logpoint_in_an_include_that_one_unit_expands_writes_and_never_stops,
    );
}
