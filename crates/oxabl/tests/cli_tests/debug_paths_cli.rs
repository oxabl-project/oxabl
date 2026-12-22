//! Include files and path maps in `oxabl debug-adapter`, over stdio against the fake AVM
//! (`docs/design/debugger.md`, "Include files and path maps"). The fake expands includes, matches
//! a breakpoint by the name of its file as the real AVM does, and can show its files under other
//! roots (`OXABL_FAKE_AVM_PRESENT`): a container path, a Windows path with a drive. The same
//! cases run against a real AVM in `debug_openedge.rs`.

use crate::common;

use std::fs;

use common::dap::{Dap, Project};
use common::include_cases::{self as cases, frames_with_paths, stopped};
use serde_json::{Value, json};
use tempfile::TempDir;

/// Initializes and launches with the given arguments, and waits for `initialized`.
fn start(dap: &mut Dap, arguments: Value) {
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
}

fn launch(dap: &mut Dap, project: &Project, program: &str) {
    start(dap, project.launch_arguments(program));
}

fn config(project: &Project, program: &str, extra: Value) -> Value {
    let mut arguments = project.launch_arguments(program);
    for (key, value) in extra.as_object().expect("an object") {
        arguments[key] = value.clone();
    }
    arguments
}

fn command_log(project: &Project) -> String {
    fs::read_to_string(project.path("commands.log")).unwrap_or_default()
}

fn logged(project: &Project, program: &str, extra: Value) -> Value {
    let mut env = json!({"OXABL_FAKE_AVM_COMMAND_LOG": project.path("commands.log")});
    if let Some(more) = extra.get("env").and_then(Value::as_object) {
        for (key, value) in more {
            env[key] = value.clone();
        }
    }
    let mut extra = extra;
    extra["env"] = env;
    config(project, program, extra)
}

// ---- Include files ----

/// A launched session of `program` in a new project, and the project.
fn session(program: &str) -> (Dap, Project) {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, program);
    (dap, project)
}

#[test]
fn a_breakpoint_in_an_include_is_hit_in_every_unit_that_expands_it_and_stops_in_the_include() {
    let (mut dap, project) = session(cases::TWO_UNITS);
    cases::one_breakpoint_stops_in_every_unit_that_expands_the_include(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

#[test]
fn stepping_goes_through_the_lines_of_an_include_and_back_to_the_unit() {
    let (mut dap, project) = session(cases::TWO_UNITS);
    cases::stepping_goes_through_include_lines_and_back(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn an_include_with_arguments_is_shown_in_its_own_file_and_lines() {
    let (mut dap, project) = session(cases::ARGS);
    cases::an_include_with_arguments_stops_in_its_own_file(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn nested_includes_each_stop_in_their_own_file() {
    let (mut dap, project) = session(cases::NESTED);
    cases::nested_includes_stop_in_their_own_files(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn a_breakpoint_on_a_line_the_avm_drops_is_not_taken_for_the_moved_one_of_an_expanded_include() {
    let (mut dap, project) = session(cases::TWO_UNITS);
    cases::an_unplaced_line_is_not_given_to_a_repeated_entry(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn a_line_past_the_end_of_a_file_is_refused_and_never_sent() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    start(&mut dap, logged(&project, "inc_a.p", json!({})));
    let set = dap.set_breakpoints(&project.path("twice.i"), &[2, 99]);
    assert_eq!(set[1]["verified"], false, "{set}");
    let message = set[1]["message"].as_str().unwrap_or("");
    assert!(message.contains("past the end"), "{message}");
    assert!(message.contains("4 lines"), "{message}");
    // The AVM was asked about line 2 only.
    let log = command_log(&project);
    assert!(log.contains("twice.i;2;"), "{log}");
    assert!(!log.contains(";99;"), "{log}");
    dap.disconnect();
}

#[test]
fn a_stop_in_a_file_that_only_shares_its_name_with_the_breakpoint_is_said_to_be_one() {
    let (mut dap, project) = session(cases::SAME_NAME);
    cases::a_file_with_the_same_name_stops_and_the_adapter_says_so(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

// ---- Path maps ----

#[test]
fn a_container_path_map_translates_breakpoints_frames_programs_and_output() {
    let project = Project::new();
    let local = project.dir.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    let mut arguments = logged(
        &project,
        "main.p",
        json!({
            "env": {"OXABL_FAKE_AVM_PRESENT": format!("{local}=/u/ws/erp")},
            "pathMappings": [{"localRoot": local, "remoteRoot": "/u/ws/erp"}],
            "root": "/u/ws/erp",
        }),
    );
    // The program is a path of the editor, and runs as the AVM names it.
    arguments["program"] = json!(project.path("main.p"));
    start(&mut dap, arguments);
    let set = dap.set_breakpoints(&project.path("main.p"), &[16]);
    assert_eq!(set[0]["verified"], true, "{set}");
    dap.ok("configurationDone", Value::Null);
    stopped(&mut dap);
    // The editor sees the path of the editor, never the one of the container.
    let shown = frames_with_paths(&mut dap);
    assert_eq!(shown[0].2.as_deref(), Some(project.path("main.p").as_str()));
    assert_eq!(shown[0].1, 16);
    // The AVM was asked with its own path.
    let log = command_log(&project);
    assert!(log.contains("break B;1;E;/u/ws/erp/main.p;16;"), "{log}");
    assert!(!log.contains(&local), "{log}");
    dap.disconnect();

    // A program that does not compile prints its file as the AVM names it: the editor reads it
    // as its own.
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut failing = project.launch_arguments("broken.p");
    failing["env"] = json!({"OXABL_FAKE_AVM_PRESENT": format!("{local}=/u/ws/erp")});
    failing["pathMappings"] = json!([{"localRoot": local, "remoteRoot": "/u/ws/erp"}]);
    failing["root"] = json!("/u/ws/erp");
    failing["program"] = json!(project.path("broken.p"));
    let response = dap.request("launch", failing);
    assert_eq!(response["success"], false);
    let out = dap.output("stdout");
    assert!(out.contains(&project.path("broken.p")), "{out}");
    assert!(!out.contains("/u/ws/erp"), "{out}");
    // A word of the output is not a path, though the directory of the AVM is inside the root.
    assert!(out.contains("Use port "), "{out}");
}

#[test]
fn a_windows_avm_gets_backslashes_and_a_drive_and_is_read_with_no_case() {
    let project = Project::new();
    let local = project.dir.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    // The AVM shows `C:\Work\ERP`; the map names it in another case.
    let mut arguments = logged(
        &project,
        "inc_a.p",
        json!({
            "env": {"OXABL_FAKE_AVM_PRESENT": format!("{local}=C:\\Work\\ERP")},
            "pathMappings": [{"localRoot": local, "remoteRoot": "c:\\work\\erp"}],
        }),
    );
    arguments["program"] = json!(project.path("inc_a.p"));
    start(&mut dap, arguments);
    dap.set_breakpoints(&project.path("twice.i"), &[2]);
    dap.ok("configurationDone", Value::Null);
    stopped(&mut dap);
    let shown = frames_with_paths(&mut dap);
    assert_eq!(
        shown[0].2.as_deref(),
        Some(project.path("twice.i").as_str())
    );
    let log = command_log(&project);
    assert!(log.contains(";c:\\work\\erp\\twice.i;2;"), "{log}");
    dap.disconnect();
}

#[test]
fn several_roots_map_by_the_longest_root_and_a_file_outside_them_is_refused() {
    // Programs are in `code`, the include is in `lib`; each has a root of its own in the AVM.
    let project = Project::new();
    let lib = TempDir::new().expect("a directory");
    fs::rename(project.path("twice.i"), lib.path().join("twice.i")).expect("a move");
    let local = project.dir.path().to_string_lossy().into_owned();
    let lib_local = lib.path().to_string_lossy().into_owned();
    let other = TempDir::new().expect("a directory");
    fs::write(other.path().join("x.i"), "iCnt = 1.\n").expect("a file");

    let mut dap = Dap::spawn();
    let mut arguments = logged(
        &project,
        "inc_a.p",
        json!({
            "propath": [lib_local],
            "env": {
                "OXABL_FAKE_AVM_PRESENT": format!("{local}=/avm/code|{lib_local}=/avm/lib"),
            },
            "pathMappings": [
                {"localRoot": local, "remoteRoot": "/avm/code"},
                {"localRoot": lib_local, "remoteRoot": "/avm/lib"},
            ],
        }),
    );
    arguments["program"] = json!(project.path("inc_a.p"));
    start(&mut dap, arguments);
    let in_lib = common::dap::native(&lib.path().join("twice.i"));
    let set = dap.set_breakpoints(&in_lib, &[2]);
    assert_eq!(set[0]["verified"], false);
    // A file under no root is not verified, and says why. It is not sent.
    let outside = format!("{}/x.i", other.path().to_string_lossy());
    let refused = dap.set_breakpoints(&outside, &[1]);
    assert_eq!(refused[0]["verified"], false, "{refused}");
    assert!(
        refused[0]["message"]
            .as_str()
            .unwrap_or("")
            .contains("localRoot"),
        "{refused}"
    );
    dap.ok("configurationDone", Value::Null);
    stopped(&mut dap);
    let shown = frames_with_paths(&mut dap);
    assert_eq!(shown[0].2.as_deref(), Some(in_lib.as_str()));
    let log = command_log(&project);
    assert!(log.contains("/avm/lib/twice.i;2;"), "{log}");
    assert!(!log.contains("x.i"), "{log}");
    dap.disconnect();
}

#[test]
fn a_frame_in_a_file_that_no_root_holds_has_no_path_and_the_source_request_says_why() {
    let project = Project::new();
    let library = TempDir::new().expect("a directory");
    fs::rename(project.path("inc_b.p"), library.path().join("inc_b.p")).expect("a move");
    let local = project.dir.path().to_string_lossy().into_owned();
    let library_local = library.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    start(
        &mut dap,
        config(
            &project,
            "inc_a.p",
            json!({
                "propath": [library_local],
                "env": {
                    "OXABL_FAKE_AVM_PRESENT": format!("{local}=/avm/code|{library_local}=/library"),
                },
                "pathMappings": [{"localRoot": local, "remoteRoot": "/avm/code"}],
                "program": project.path("inc_a.p"),
            }),
        ),
    );
    dap.set_breakpoints(&project.path("inc_a.p"), &[4]);
    dap.ok("configurationDone", Value::Null);
    stopped(&mut dap);
    dap.step("stepIn");
    let body = dap.ok("stackTrace", json!({"threadId": 1}));
    let top = &body["stackFrames"][0];
    assert_eq!(top["name"], "inc_b.p");
    assert!(top["source"].get("path").is_none(), "{top}");
    assert_eq!(top["source"]["name"], "inc_b.p");
    let reference = top["source"]["sourceReference"]
        .as_i64()
        .expect("a reference");

    let answer = dap.request("source", json!({"sourceReference": reference}));
    assert_eq!(answer["success"], false, "{answer}");
    let message = answer["message"].as_str().unwrap_or("");
    assert!(
        message.contains("/library/inc_b.p") && message.contains("remoteRoot"),
        "{message}"
    );
    // The caller is still a file of the editor.
    assert_eq!(
        body["stackFrames"][1]["source"]["path"],
        project.path("inc_a.p")
    );
    // A reference that nobody named, and a request that names nothing, fail with a reason.
    let unknown = dap.request("source", json!({"sourceReference": 4000}));
    assert_eq!(unknown["success"], false);
    let nothing = dap.request("source", json!({}));
    assert_eq!(nothing["success"], false);
    // A file of the editor is read from disk.
    let content = dap.ok(
        "source",
        json!({"source": {"path": project.path("inc_a.p")}}),
    );
    assert!(
        content["content"]
            .as_str()
            .unwrap_or("")
            .contains("RUN inc_b.p")
    );
    dap.disconnect();
}

#[test]
fn a_launch_names_a_path_map_by_its_pairs_and_the_editor_keeps_its_own_paths() {
    let project = Project::new();
    let local = project.dir.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    let mut arguments = logged(
        &project,
        "main.p",
        json!({
            "env": {"OXABL_FAKE_AVM_PRESENT": format!("{local}=/u/ws/erp")},
            "root": "/u/ws/erp",
            "pathMappings": [{"localRoot": local, "remoteRoot": "/u/ws/erp"}],
        }),
    );
    arguments["program"] = json!(project.path("main.p"));
    start(&mut dap, arguments);
    dap.set_breakpoints(&project.path("main.p"), &[16]);
    dap.ok("configurationDone", Value::Null);
    stopped(&mut dap);
    assert_eq!(
        frames_with_paths(&mut dap)[0].2.as_deref(),
        Some(project.path("main.p").as_str())
    );
    assert!(command_log(&project).contains("/u/ws/erp/main.p;16;"));
    dap.disconnect();
}

/// A launch that worked before the path map: the editor writes the files as the AVM sees them,
/// and `root` is not `cwd`. With no map named, nothing changes: the breakpoint goes as it is, the
/// frame names the file as the AVM does, and a file outside `cwd` is no different from one in it.
#[test]
fn a_cwd_and_a_root_that_differ_make_no_map_when_none_is_named() {
    let project = Project::new();
    let local = project.dir.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    let mut arguments = logged(
        &project,
        "main.p",
        json!({
            "env": {"OXABL_FAKE_AVM_PRESENT": format!("{local}=/u/ws/erp")},
            "root": "/u/ws/erp/",
        }),
    );
    arguments["program"] = json!("/u/ws/erp/main.p");
    start(&mut dap, arguments);
    let set = dap.set_breakpoints("/u/ws/erp/main.p", &[16]);
    assert_eq!(set[0]["verified"], true, "{set}");
    // A file that the AVM sees outside `cwd` and `root`.
    let outside = dap.set_breakpoints("/u/ws/lib/x.i", &[2]);
    assert_eq!(outside[0]["verified"], false);
    assert!(
        !outside[0]["message"]
            .as_str()
            .unwrap_or("")
            .contains("localRoot"),
        "{outside}"
    );
    dap.ok("configurationDone", Value::Null);
    stopped(&mut dap);
    assert_eq!(
        frames_with_paths(&mut dap)[0].2.as_deref(),
        Some("/u/ws/erp/main.p")
    );
    let log = command_log(&project);
    assert!(log.contains("/u/ws/erp/main.p;16;"), "{log}");
    assert!(log.contains("/u/ws/lib/x.i;2;"), "{log}");
    dap.disconnect();
}

#[test]
fn a_map_that_is_not_well_formed_fails_the_launch_with_the_reason() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let single = dap.request(
        "launch",
        config(&project, "main.p", json!({"localRoot": "/a"})),
    );
    assert_eq!(single["success"], false);
    assert!(
        single["message"]
            .as_str()
            .unwrap_or("")
            .contains("go together")
    );
    let relative = dap.request(
        "launch",
        config(
            &project,
            "main.p",
            json!({"pathMappings": [{"localRoot": "erp", "remoteRoot": "/a"}]}),
        ),
    );
    assert_eq!(relative["success"], false);
    assert!(
        relative["message"]
            .as_str()
            .unwrap_or("")
            .contains("pathMappings[0].localRoot")
    );
    let missing = dap.request(
        "launch",
        config(
            &project,
            "main.p",
            json!({"pathMappings": [{"localRoot": "/a"}]}),
        ),
    );
    assert_eq!(missing["success"], false);
}

#[test]
fn an_include_on_another_propath_entry_is_debugged_when_root_is_cwd_with_a_slash() {
    let project = Project::new();
    let library = TempDir::new().expect("a directory");
    fs::write(library.path().join("lib.i"), "iCnt = iCnt + 7.\n").expect("an include");
    fs::write(
        project.dir.path().join("lib_a.p"),
        "DEFINE VARIABLE iCnt AS INTEGER NO-UNDO.\n{lib.i}\niCnt = iCnt + 1.\n",
    )
    .expect("a program");
    let local = project.dir.path().to_string_lossy().into_owned();
    let library_local = library.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    let mut arguments = project.launch_arguments("lib_a.p");
    arguments["root"] = json!(format!("{local}/"));
    arguments["propath"] = json!([local, library_local]);
    arguments["env"] = json!({"PROPATH": format!("{local},{library_local}")});
    start(&mut dap, arguments);
    cases::an_include_on_another_propath_entry_stops_in_its_own_file(
        &mut dap,
        &common::dap::native(&library.path().join("lib.i")),
    );
    dap.disconnect();
}

#[test]
fn a_comment_line_in_a_long_include_is_not_shown_as_set() {
    let (mut dap, project) = session(cases::LONG_INCLUDE);
    cases::a_comment_line_in_a_long_include_is_not_shown_as_set(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn an_include_with_another_extension_confirms_no_other_file() {
    let (mut dap, project) = session(cases::ODD_EXTENSION);
    cases::an_include_with_another_extension_confirms_no_other_file(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn a_comment_after_the_last_statement_of_an_include_is_never_shown_as_set() {
    let (mut dap, project) = session(cases::TRAILING_COMMENTS);
    cases::a_comment_after_the_last_statement_of_an_include_is_never_shown_as_set(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

#[test]
fn a_moved_breakpoint_in_a_class_is_shown_where_it_stops() {
    let (mut dap, project) = session(cases::CLASS_MOVE);
    cases::a_moved_breakpoint_in_a_class_is_shown_where_it_stops(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn a_moved_breakpoint_in_a_window_file_is_shown_where_it_stops() {
    let (mut dap, project) = session(cases::WINDOW_MOVE);
    cases::a_moved_breakpoint_in_a_window_file_is_shown_where_it_stops(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

#[test]
fn a_breakpoint_in_an_include_of_a_class_is_never_shown_as_set() {
    let (mut dap, project) = session(cases::CLASS_INCLUDE);
    cases::a_breakpoint_in_an_include_of_a_class_is_never_shown_as_set(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

#[test]
fn an_include_of_a_class_named_like_a_procedure_file_is_never_shown_as_set() {
    let (mut dap, project) = session(cases::CLASS_R_INCLUDE);
    cases::a_breakpoint_in_an_include_of_a_class_is_never_shown_as_set(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

#[test]
fn a_breakpoint_in_an_include_of_a_unit_with_another_extension_is_shown_as_set() {
    let (mut dap, project) = session(cases::OTHER_EXTENSION_UNIT);
    cases::a_breakpoint_in_an_include_of_a_unit_with_another_extension_is_shown_as_set(
        &mut dap,
        &|f| project.path(f),
    );
    dap.disconnect();
}

#[test]
fn a_leading_comment_of_an_include_never_shows_another_line_as_set() {
    let (mut dap, project) = session(cases::LEADING_COMMENTS);
    cases::a_leading_comment_of_an_include_never_shows_another_line_as_set(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

#[test]
fn a_moved_breakpoint_in_a_class_of_a_package_is_shown_where_it_stops() {
    let (mut dap, project) = session(cases::PACKAGE_CLASS_MOVE);
    cases::a_moved_breakpoint_in_a_class_of_a_package_is_shown_where_it_stops(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

// ---- r-code ----

#[test]
fn r_code_shows_its_source_when_the_propath_has_it_and_the_breakpoint_is_confirmed_by_the_stop() {
    let project = Project::new();
    let local = project.dir.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    let mut arguments = project.launch_arguments(cases::RCODE);
    arguments["propath"] = json!([local]);
    start(&mut dap, arguments);
    cases::r_code_shows_its_source_and_confirms_its_breakpoint(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

fn rcode_session(project: &Project) -> Dap {
    let local = project.dir.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    let mut arguments = project.launch_arguments(cases::RCODE);
    arguments["propath"] = json!([local]);
    start(&mut dap, arguments);
    dap
}

#[test]
fn a_hit_count_in_rcode_skips_the_stop() {
    let project = Project::new();
    let mut dap = rcode_session(&project);
    cases::a_hit_count_in_rcode_skips_the_stop(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn a_logpoint_in_rcode_writes_and_never_stops() {
    let project = Project::new();
    let mut dap = rcode_session(&project);
    cases::a_logpoint_in_rcode_writes_and_never_stops(&mut dap, &|f| project.path(f));
    dap.disconnect();
}

#[test]
fn a_stop_in_an_include_with_an_odd_extension_in_rcode_says_that_no_breakpoint_is_there() {
    let project = Project::new();
    let local = project.dir.path().to_string_lossy().into_owned();
    let mut dap = Dap::spawn();
    let mut arguments = project.launch_arguments(cases::RCODE_ODD_INCLUDE);
    arguments["propath"] = json!([local]);
    start(&mut dap, arguments);
    cases::a_stop_in_an_include_with_an_odd_extension_in_rcode_says_that_no_breakpoint_is_there(
        &mut dap,
        &|f| project.path(f),
    );
    dap.disconnect();
}

#[test]
fn r_code_with_no_debug_list_sets_no_breakpoint_on_its_own_lines() {
    let (mut dap, project) = session(cases::RCODE_NO_DEBUG_LIST);
    cases::r_code_with_no_debug_list_sets_no_breakpoint_on_its_own_lines(&mut dap, &|f| {
        project.path(f)
    });
    dap.disconnect();
}

#[test]
fn r_code_with_no_source_anywhere_has_a_frame_that_says_so_and_no_crash() {
    let (mut dap, project) = session(cases::RCODE);
    cases::r_code_with_no_source_says_so_in_the_source_answer(&mut dap, &|f| project.path(f));
    dap.disconnect();
}
