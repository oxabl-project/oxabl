//! `oxabl debug-adapter` over stdio, with no editor: a test client speaks the Debug Adapter
//! Protocol to the real binary, which starts the fake AVM (`oxabl_fake_avm`) as its `launch`
//! command, or connects to one for `attach`. The fake runs the programs of
//! `tests/fixtures/debug` in a small model of ABL, and is as strict about the start-up order as
//! the AVM is (`docs/design/debugger.md`).

use crate::common;

use std::fs;
use std::io::{BufRead, BufReader, Write};
use std::path::Path;
use std::process::{Child, Command, Stdio};
use std::time::Duration;

use common::dap::{Dap, Project, frame};
use common::fake_avm;
use serde_json::{Value, json};
use tempfile::TempDir;

/// Initializes, launches `program` and waits for the `initialized` event.
fn launch(dap: &mut Dap, project: &Project, program: &str) {
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", project.launch_arguments(program));
    dap.event("initialized");
}

fn set_breakpoints(dap: &mut Dap, project: &Project, file: &str, lines: &[u32]) -> Value {
    dap.set_breakpoints(&project.path(file), lines)
}

fn stack(dap: &mut Dap) -> Vec<(String, String, u64)> {
    dap.frames()
}

/// Sets a breakpoint, runs to it and returns the stop.
fn run_to(dap: &mut Dap, project: &Project, file: &str, line: u32) -> Value {
    let breakpoints = set_breakpoints(dap, project, file, &[line]);
    assert_eq!(breakpoints[0]["verified"], true, "{breakpoints}");
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped")
}

fn step(dap: &mut Dap, command: &str) -> Value {
    dap.step(command)
}

#[test]
fn launch_stops_at_a_breakpoint_and_runs_to_the_end() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    let stop = run_to(&mut dap, &project, "main.p", 16);
    assert_eq!(stop["reason"], "breakpoint");
    assert_eq!(stop["threadId"], 1);
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 16)]);
    let threads = dap.ok("threads", Value::Null);
    assert_eq!(threads["threads"], json!([{"id": 1, "name": "main"}]));

    dap.ok("continue", json!({"threadId": 1}));
    let exited = dap.event("exited");
    assert_eq!(exited["exitCode"], 0);
    dap.event("terminated");
    assert!(
        dap.output("stdout").contains("main done"),
        "{}",
        dap.output("stdout")
    );
    dap.disconnect();
    assert!(!Path::new(&project.path("oxabl_debug_wrapper.p")).exists());
}

// A program that the project gives by name (`RUN VALUE("main.p")`) is found on the PROPATH, as the
// AVM finds it, and its stop is in the file that it found.
/// The disconnect ends the program, so the adapter must not read the session again after it.
#[test]
fn a_disconnect_at_a_stop_writes_no_error_to_the_output() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    run_to(&mut dap, &project, "main.p", 16);
    dap.disconnect();
    // The adapter has exited, so this reads what is left of its output.
    while dap
        .event_within("output", common::wait::HANG_LIMIT)
        .is_some()
    {}
    let console = dap.output("console");
    assert!(!console.contains("is not possible"), "{console}");
}

#[test]
fn a_program_given_by_name_is_found_on_the_propath() {
    let project = Project::new();
    let elsewhere = TempDir::new().expect("a directory");
    let mut arguments = project.launch_arguments("main.p");
    arguments["program"] = json!("main.p");
    arguments["cwd"] = json!(elsewhere.path().to_string_lossy());
    arguments["propath"] = json!([project.dir.path().to_string_lossy()]);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    let stop = run_to(&mut dap, &project, "main.p", 16);
    assert_eq!(stop["reason"], "breakpoint");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 16)]);
    dap.disconnect();
}

#[test]
fn breakpoints_work_in_a_w_file_and_in_a_class() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "window.w");
    let stop = run_to(&mut dap, &project, "window.w", 4);
    assert_eq!(stop["reason"], "breakpoint");
    assert_eq!(stack(&mut dap), [frame("window.w", "window.w", 4)]);
    dap.disconnect();

    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    // The class file is not the file of the first stop, so its breakpoint is not confirmed yet.
    let pending = set_breakpoints(&mut dap, &project, "Base.cls", &[8]);
    assert_eq!(pending[0]["verified"], false);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(stack(&mut dap)[0], frame("Base:Twice", "Base.cls", 8));
    assert_eq!(dap.event("breakpoint")["breakpoint"]["verified"], true);
    dap.disconnect();
}

#[test]
fn a_breakpoint_on_a_line_with_no_statement_moves_and_is_still_verified() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    let breakpoints = set_breakpoints(&mut dap, &project, "main.p", &[15, 17]);
    assert_eq!(breakpoints[0]["verified"], true);
    assert_eq!(breakpoints[0]["line"], 16);
    assert_eq!(breakpoints[1]["verified"], true);
    assert_eq!(breakpoints[1]["line"], 17);
    dap.disconnect();
}

#[test]
fn step_over_a_run_and_into_a_run() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    run_to(&mut dap, &project, "main.p", 17);

    let over = step(&mut dap, "next");
    assert_eq!(over["reason"], "step");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 18)]);

    // Back to the RUN of sub1 is not possible, so step into the next one: a persistent procedure.
    let into = step(&mut dap, "stepIn");
    assert_eq!(into["reason"], "step");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 19)]);
    dap.disconnect();
}

#[test]
fn step_into_an_internal_procedure_and_out_of_it() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    run_to(&mut dap, &project, "main.p", 17);

    step(&mut dap, "stepIn");
    assert_eq!(
        stack(&mut dap),
        [frame("sub1", "main.p", 8), frame("main.p", "main.p", 17)]
    );
    step(&mut dap, "next");
    assert_eq!(stack(&mut dap)[0], frame("sub1", "main.p", 9));
    step(&mut dap, "stepOut");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 18)]);
    dap.disconnect();
}

#[test]
fn step_into_a_persistent_procedure() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    run_to(&mut dap, &project, "main.p", 19);

    step(&mut dap, "stepIn");
    assert_eq!(
        stack(&mut dap),
        [
            frame("persDouble", "pers.p", 5),
            frame("main.p", "main.p", 19)
        ]
    );
    step(&mut dap, "stepOut");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 20)]);
    dap.disconnect();
}

#[test]
fn step_through_a_constructor_chain_and_a_method() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    run_to(&mut dap, &project, "main.p", 20);

    step(&mut dap, "stepIn");
    assert_eq!(
        stack(&mut dap),
        [
            frame("Child:Child", "Child.cls", 4),
            frame("main.p", "main.p", 20)
        ]
    );
    // SUPER(...) steps into the constructor of the base class.
    step(&mut dap, "stepIn");
    let frames = stack(&mut dap);
    assert_eq!(frames[0], frame("Base:Base", "Base.cls", 4));
    assert_eq!(frames.len(), 3);
    step(&mut dap, "stepOut");
    assert_eq!(stack(&mut dap)[0], frame("Child:Child", "Child.cls", 5));
    step(&mut dap, "stepOut");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 21)]);

    step(&mut dap, "stepIn");
    assert_eq!(
        stack(&mut dap),
        [
            frame("Base:Twice", "Base.cls", 8),
            frame("main.p", "main.p", 21)
        ]
    );
    dap.disconnect();
}

#[test]
fn step_into_a_trigger() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    run_to(&mut dap, &project, "main.p", 24);

    step(&mut dap, "stepIn");
    assert_eq!(
        stack(&mut dap),
        [
            frame("onChoose", "main.p", 13),
            frame("main.p", "main.p", 24)
        ]
    );
    dap.disconnect();
}

#[test]
fn next_over_a_call_stays_in_the_caller_and_a_breakpoint_inside_it_still_stops() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    set_breakpoints(&mut dap, &project, "main.p", &[17, 9]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 17)]);

    let stop = step(&mut dap, "next");
    assert_eq!(stop["reason"], "breakpoint");
    assert_eq!(
        stack(&mut dap),
        [frame("sub1", "main.p", 9), frame("main.p", "main.p", 17)]
    );
    dap.disconnect();
}

#[test]
fn a_breakpoint_in_a_file_that_is_not_current_is_verified_when_the_program_stops_in_it() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    let pending = set_breakpoints(&mut dap, &project, "pers.p", &[5]);
    assert_eq!(pending[0]["verified"], false);
    assert!(
        pending[0]["message"]
            .as_str()
            .unwrap_or("")
            .contains("Not confirmed")
    );
    dap.ok("configurationDone", Value::Null);

    let stop = dap.event("stopped");
    assert_eq!(stop["reason"], "breakpoint");
    let changed = dap.event("breakpoint");
    assert_eq!(changed["reason"], "changed");
    assert_eq!(changed["breakpoint"]["verified"], true);
    assert_eq!(changed["breakpoint"]["id"], pending[0]["id"]);
    assert_eq!(stack(&mut dap)[0], frame("persDouble", "pers.p", 5));
    dap.disconnect();
}

#[test]
fn pause_stops_a_running_program() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "loop.p");
    dap.ok("configurationDone", Value::Null);
    // The program sits in PAUSE 60. The AVM reads its commands in a PAUSE.
    dap.ok("pause", json!({"threadId": 1}));
    let stop = dap.event("stopped");
    assert_eq!(stop["reason"], "pause");
    assert_eq!(stack(&mut dap), [frame("loop.p", "loop.p", 5)]);
    dap.disconnect();
}

#[test]
fn a_breakpoint_set_while_the_program_runs_is_reported_and_hit() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "slow.p");
    dap.ok("configurationDone", Value::Null);
    let pending = set_breakpoints(&mut dap, &project, "slow.p", &[6]);
    assert_eq!(pending[0]["verified"], false, "{pending}");

    let changed = dap.event("breakpoint");
    assert_eq!(changed["breakpoint"]["id"], pending[0]["id"]);
    assert_eq!(changed["breakpoint"]["verified"], true);
    let stop = dap.event("stopped");
    assert_eq!(stop["reason"], "breakpoint");
    assert_eq!(stack(&mut dap), [frame("slow.p", "slow.p", 6)]);
    dap.disconnect();
}

#[test]
fn stop_on_entry_stops_before_the_first_statement() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("main.p");
    arguments["stopOnEntry"] = json!(true);
    dap.ok("launch", arguments);
    dap.event("initialized");
    dap.ok("configurationDone", Value::Null);
    let stop = dap.event("stopped");
    assert_eq!(stop["reason"], "entry");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 1)]);
    let next = step(&mut dap, "next");
    assert_eq!(next["reason"], "step");
    assert_eq!(stack(&mut dap), [frame("main.p", "main.p", 16)]);
    dap.disconnect();
}

#[test]
fn terminate_ends_a_launched_program() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "loop.p");
    dap.ok("configurationDone", Value::Null);
    dap.ok("terminate", Value::Null);
    dap.event("terminated");
    dap.disconnect();
}

// A program in a statement that does not read the debug connection cannot be stopped by the
// protocol. The adapter started the AVM itself, so the kill of that process ends it, and the end is
// confirmed because the wrapper wrote the process id of the AVM: from `/proc/self/stat` on Linux and
// with `GetCurrentProcessId` on Windows, as the fake checks.
#[test]
fn terminate_in_a_long_statement_of_an_avm_that_the_adapter_started_confirms_the_end() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "blocked.p");
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "blocked started");

    let response = dap.request("terminate", Value::Null);
    assert_eq!(response["success"], true, "{response}");
    dap.event("terminated");
    assert!(
        !dap.output("important").contains("was not stopped"),
        "{}",
        dap.output("important")
    );
    assert!(
        !dap.output("stdout").contains("SHOULD-NOT-RUN"),
        "{}",
        dap.output("stdout")
    );
    dap.disconnect();
}

// The wrapper's line can reach the adapter after the start is over, when the adapter has waited
// for it and connected without it. The fake writes the line only at the first resume here, so the
// adapter is always past its start when the line comes: the line still names the AVM, and it is
// not shown.
#[test]
fn the_line_with_the_process_id_names_the_avm_when_it_comes_after_the_start() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut arguments = project.launch_arguments("blocked.p");
    arguments["env"] = json!({"OXABL_FAKE_AVM_LATE_PROCESS_ID": "1"});
    // The adapter waits for the line for half of this before it connects.
    arguments["startTimeoutSeconds"] = json!(8);
    dap.ok("launch", arguments);
    dap.event("initialized");
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "blocked started");

    let response = dap.request("terminate", Value::Null);
    assert_eq!(response["success"], true, "{response}");
    dap.event("terminated");
    let output = dap.output("stdout");
    assert!(
        !output.contains("oxabl-debug-pid:"),
        "the wrapper's line is shown: {output}"
    );
    dap.disconnect();
}

/// An AVM behind a shell that a kill of the shell does not reach, as `docker exec` is: the shell
/// starts the fake in the background and writes its process id to `pidfile`.
#[cfg(unix)]
struct Behind {
    pidfile: String,
}

#[cfg(unix)]
impl Behind {
    fn new(project: &Project) -> Behind {
        Behind {
            pidfile: project.path("avm.pid"),
        }
    }

    fn launch_arguments(&self, project: &Project, program: &str) -> Value {
        self.with_script(
            project,
            program,
            "exec 3<&0; \"$0\" \"$@\" <&3 3<&- & echo $! > \"$PIDFILE\"; wait",
        )
    }

    // The same, with another shell script around the AVM.
    fn with_script(&self, project: &Project, program: &str, script: &str) -> Value {
        let mut arguments = project.launch_arguments(program);
        arguments["command"] = json!([
            "sh",
            "-c",
            script,
            fake_avm().to_string_lossy(),
            "-p",
            "{wrapper}"
        ]);
        arguments["env"] = json!({"PIDFILE": self.pidfile});
        arguments
    }

    /// The process id of the AVM. The guard kills it when the test ends, so a test that fails
    /// leaves no AVM behind.
    fn avm(&self) -> Avm {
        for _ in 0..200 {
            let text = fs::read_to_string(&self.pidfile).unwrap_or_default();
            if let Ok(pid) = text.trim().parse() {
                return Avm(pid);
            }
            std::thread::sleep(Duration::from_millis(25));
        }
        panic!("the shell wrote no process id");
    }
}

#[cfg(unix)]
struct Avm(u32);

#[cfg(unix)]
impl Avm {
    // A zombie that nobody has reaped yet has ended.
    fn runs(&self) -> bool {
        let output = Command::new("ps")
            .args(["-o", "stat=", "-p", &self.0.to_string()])
            .output()
            .expect("ps runs");
        let state = String::from_utf8_lossy(&output.stdout);
        !state.trim().is_empty() && !state.trim().starts_with('Z')
    }

    fn ends_within(&self, wait: Duration) -> bool {
        common::wait::poll_within(wait, || !self.runs())
    }
}

#[cfg(unix)]
impl Drop for Avm {
    fn drop(&mut self) {
        let status = Command::new("kill")
            .args(["-KILL", &self.0.to_string()])
            .stderr(Stdio::null())
            .status();
        assert!(status.is_ok(), "kill runs");
    }
}

// A stop must stop: the program runs no more statement after it, also when a kill of the process
// that was started does not reach the AVM. The `stop` command of the debug protocol ends it.
#[cfg(unix)]
#[test]
fn terminate_at_a_breakpoint_ends_the_avm_before_its_next_statement() {
    let project = Project::new();
    let behind = Behind::new(&project);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    dap.ok("launch", behind.launch_arguments(&project, "after_stop.p"));
    dap.event("initialized");
    let avm = behind.avm();
    let stop = run_to(&mut dap, &project, "after_stop.p", 3);
    assert_eq!(stop["reason"], "breakpoint");

    dap.ok("terminate", Value::Null);
    dap.event("terminated");
    assert!(
        avm.ends_within(common::wait::HANG_LIMIT),
        "the AVM still runs"
    );
    let output = dap.output("stdout");
    assert!(output.contains("before the stop"), "{output}");
    assert!(!output.contains("SHOULD-NOT-RUN"), "{output}");
    dap.disconnect();
}

// A program in a statement that does not read the debug connection cannot be stopped by the
// protocol. The adapter then kills the AVM by its process id, with the terminate command.
#[cfg(unix)]
#[test]
fn terminate_in_a_long_statement_kills_the_avm_with_the_terminate_command() {
    let project = Project::new();
    // A block far longer than the wait below, so that only the kill can end the AVM in it.
    fs::write(
        project.path("stuck.p"),
        "MESSAGE \"blocked started\".\nFAKE-BLOCK 600.\nMESSAGE \"SHOULD-NOT-RUN\".\n",
    )
    .expect("the program is written");
    let behind = Behind::new(&project);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = behind.launch_arguments(&project, "stuck.p");
    arguments["terminateCommand"] = json!(["kill", "-KILL", "{pid}"]);
    dap.ok("launch", arguments);
    dap.event("initialized");
    let avm = behind.avm();
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "blocked started");

    dap.ok("terminate", Value::Null);
    dap.event("terminated");
    assert!(
        avm.ends_within(common::wait::HANG_LIMIT),
        "the AVM still runs"
    );
    dap.disconnect();
}

#[cfg(unix)]
#[test]
fn terminate_that_cannot_end_the_avm_says_so_in_an_important_output_and_the_response() {
    let project = Project::new();
    let behind = Behind::new(&project);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    dap.ok("launch", behind.launch_arguments(&project, "blocked.p"));
    dap.event("initialized");
    let avm = behind.avm();
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "blocked started");

    // No terminateCommand, and the process that the adapter started is the shell, not the AVM.
    let response = dap.request("terminate", Value::Null);
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("was not stopped"), "{message}");
    assert!(message.contains("terminateCommand"), "{message}");
    assert!(
        dap.output("important").contains("was not stopped"),
        "{}",
        dap.output("important")
    );
    dap.event("terminated");
    assert!(
        avm.runs(),
        "the AVM was to run on: the test shows the warning is true"
    );
    dap.disconnect();
}

#[cfg(unix)]
#[test]
fn terminate_during_the_start_fails_the_launch_and_reports_the_end() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("main.p");
    // A process that never listens. It writes its id as the wrapper does, so the adapter knows it
    // is the AVM.
    arguments["command"] = json!([
        "sh",
        "-c",
        "echo oxabl-debug-pid:$$; echo ready:$$; exec sleep 600"
    ]);
    let launch = dap.send("launch", arguments);
    dap.wait_for_output("stdout", "ready:");
    let pid: u32 = dap
        .output("stdout")
        .split("ready:")
        .nth(1)
        .and_then(|text| text.trim().parse().ok())
        .expect("the process id");
    let avm = Avm(pid);

    dap.ok("terminate", Value::Null);
    let response = dap.response(launch, "launch");
    assert_eq!(response["success"], false, "{response}");
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("terminated"),
        "{response}"
    );
    dap.event("terminated");
    assert!(
        avm.ends_within(common::wait::HANG_LIMIT),
        "the process still runs"
    );
    dap.disconnect();
}

/// A process that the adapter must never kill. It ends with the test.
#[cfg(unix)]
struct Bystander(std::process::Child);

#[cfg(unix)]
impl Bystander {
    fn start() -> Bystander {
        Bystander(
            Command::new("sleep")
                .arg("600")
                .spawn()
                .expect("sleep starts"),
        )
    }

    /// How the process ended, or `None` while it runs.
    fn ended(&mut self) -> Option<std::process::ExitStatus> {
        self.0.try_wait().expect("try_wait")
    }
}

#[cfg(unix)]
impl Drop for Bystander {
    fn drop(&mut self) {
        if self.0.kill().is_err() {
            // Exited already.
        }
        if self.0.wait().is_err() {
            // Nothing more to do.
        }
    }
}

// The wrapper writes the process id of the AVM as its first line. The same text later in the
// output is the program's own: it is shown, and it never names the process that is killed.
#[cfg(unix)]
#[test]
fn a_marker_line_in_the_output_of_the_program_does_not_name_the_process_to_kill() {
    let project = Project::new();
    let mut bystander = Bystander::start();
    fs::write(
        project.path("spoof.p"),
        format!(
            "MESSAGE \"oxabl-debug-pid:{}\".\nMESSAGE \"spoof sent\".\nFAKE-BLOCK 600.\n",
            bystander.0.id()
        ),
    )
    .expect("the program is written");
    let behind = Behind::new(&project);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = behind.launch_arguments(&project, "spoof.p");
    arguments["terminateCommand"] = json!(["kill", "-KILL", "{pid}"]);
    dap.ok("launch", arguments);
    dap.event("initialized");
    let avm = behind.avm();
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "spoof sent");

    dap.ok("terminate", Value::Null);
    dap.event("terminated");
    assert!(
        avm.ends_within(common::wait::HANG_LIMIT),
        "the AVM still runs"
    );
    assert_eq!(
        bystander.ended(),
        None,
        "the process of the marker line ended"
    );
    let output = dap.output("stdout");
    assert!(
        output.contains(&format!("oxabl-debug-pid:{}", bystander.0.id())),
        "the marker line of the program is output: {output}"
    );
    dap.disconnect();
}

// The terminate command is for an AVM that runs. After the program has ended, its process id may
// be another process: the command does not run, and the process that was started is stopped.
#[cfg(unix)]
#[test]
fn no_terminate_command_runs_after_the_program_has_ended() {
    let project = Project::new();
    fs::write(
        project.path("short.p"),
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nMESSAGE \"short done\".\ni = 1.\n",
    )
    .expect("the program");
    let marker = project.path("terminate-ran");
    let behind = Behind::new(&project);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    // The shell outlives the AVM, as a `docker exec` client can do for a moment.
    let mut arguments = behind.with_script(
        &project,
        "short.p",
        "exec 3<&0; \"$0\" \"$@\" <&3 3<&- & echo $! > \"$PIDFILE\"; wait; exec sleep 30",
    );
    arguments["terminateCommand"] = json!(["touch", marker]);
    dap.ok("launch", arguments);
    dap.event("initialized");
    let _avm = behind.avm();
    dap.ok("configurationDone", Value::Null);
    // The editor is told that the program ended when the process has not exited in time.
    dap.wait_for_output("stdout", "short done");
    dap.event("terminated");

    let response = dap.request("disconnect", Value::Null);
    assert_eq!(response["success"], true, "{response}");
    assert!(dap.wait_exit().success());
    assert!(
        !Path::new(&marker).exists(),
        "the terminate command ran for an AVM that had ended"
    );
}

// A terminate command that runs but does not end the AVM is reported as that.
#[cfg(unix)]
#[test]
fn a_terminate_command_that_runs_and_does_not_end_the_avm_is_reported_as_that() {
    let project = Project::new();
    let behind = Behind::new(&project);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = behind.launch_arguments(&project, "blocked.p");
    arguments["terminateCommand"] = json!(["true"]);
    dap.ok("launch", arguments);
    dap.event("initialized");
    let avm = behind.avm();
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "blocked started");

    let response = dap.request("terminate", Value::Null);
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("terminateCommand ran, but"), "{message}");
    assert!(!message.contains("did not run"), "{message}");
    assert!(avm.runs(), "the AVM was to run on");
    dap.event("terminated");
    dap.disconnect();
}

// The id that the wrapper writes is in the namespace of the AVM; the id of the process that was
// started is in ours. When a command carries the kill to the AVM, equal numbers prove nothing.
#[cfg(unix)]
#[test]
fn equal_process_ids_do_not_confirm_an_end_when_a_terminate_command_is_set() {
    let project = Project::new();
    let behind = Behind::new(&project);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    // The shell writes its own id as the first line, and runs the AVM behind it.
    let mut arguments = behind.with_script(
        &project,
        "blocked.p",
        "echo oxabl-debug-pid:$$; exec 3<&0; \"$0\" \"$@\" <&3 3<&- & echo $! > \"$PIDFILE\"; wait",
    );
    arguments["terminateCommand"] = json!(["true"]);
    dap.ok("launch", arguments);
    dap.event("initialized");
    let avm = behind.avm();
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "blocked started");

    let response = dap.request("terminate", Value::Null);
    assert_eq!(response["success"], false, "{response}");
    assert!(avm.runs(), "the AVM was to run on");
    dap.event("terminated");
    dap.disconnect();
}

// An attach that has not started has no AVM to stop: the editor is told so.
#[test]
fn disconnect_that_ends_an_attach_that_has_not_started_says_it_stopped_nothing() {
    let port = free_port();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    dap.send("attach", json!({"port": port, "startTimeoutSeconds": 20}));
    let response = dap.request("disconnect", json!({"terminateDebuggee": true}));
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("did not start"), "{message}");
    assert!(
        dap.output("important").contains("did not start"),
        "{}",
        dap.output("important")
    );
    assert!(dap.wait_exit().success());
}

// The message names the step that failed: a program in a long statement does not stop at the
// interrupt, so the stop command was never sent.
#[test]
fn the_message_of_an_attach_that_cannot_be_stopped_names_the_failed_step() {
    use std::io::{BufRead, BufReader};

    let project = Project::new();
    let port = free_port();
    let mut avm = Command::new(fake_avm())
        .args([
            "-p",
            &project.path("wrap.p"),
            "-debugReady",
            &port.to_string(),
            "-param",
        ])
        .arg(project.path("blocked.p"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("the fake AVM starts");
    {
        let stdin = avm.stdin.as_mut().expect("stdin");
        stdin.write_all(b"\r").expect("the key");
        stdin.flush().expect("flush");
    }
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    dap.ok("attach", json!({"port": port, "startTimeoutSeconds": 20}));
    dap.event("initialized");
    dap.ok("configurationDone", Value::Null);
    let stdout = avm.stdout.take().expect("stdout");
    let mut lines = BufReader::new(stdout).lines();
    loop {
        let line = lines.next().expect("the AVM prints").expect("a line");
        if line.contains("blocked started") {
            break;
        }
    }

    let response = dap.request("disconnect", json!({"terminateDebuggee": true}));
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("after the interrupt command"), "{message}");
    assert!(!message.contains("stop command"), "{message}");
    assert!(dap.wait_exit().success());
    if avm.kill().is_err() {
        // Ended already.
    }
    if avm.wait().is_err() {
        // Nothing more to do.
    }
}

#[cfg(unix)]
#[test]
fn disconnect_that_keeps_the_debuggee_leaves_the_avm_running() {
    let project = Project::new();
    let pidfile = project.path("avm.pid");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("loop.p");
    arguments["command"] = json!([
        "sh",
        "-c",
        "echo $$ > \"$PIDFILE\"; exec \"$0\" \"$@\"",
        fake_avm().to_string_lossy(),
        "-p",
        "{wrapper}"
    ]);
    arguments["env"] = json!({"PIDFILE": pidfile});
    dap.ok("launch", arguments);
    dap.event("initialized");
    let avm = Behind { pidfile }.avm();
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "loop started");

    let response = dap.request("disconnect", json!({"terminateDebuggee": false}));
    assert_eq!(response["success"], true, "{response}");
    assert!(dap.wait_exit().success());
    assert!(
        dap.output_ends(Duration::from_secs(10)),
        "a process still holds the pipe to the editor"
    );
    // The program sits in PAUSE 60. After a kill it would be gone within the wait.
    assert!(
        !avm.ends_within(Duration::from_millis(700)),
        "the AVM was stopped"
    );
    assert!(!Path::new(&project.path("oxabl_debug_wrapper.p")).exists());
}

/// An AVM of a launch on Windows, known by the process id that the fake AVM writes. The guard
/// ends it when the test ends, so a test leaves no AVM behind.
#[cfg(windows)]
struct WindowsAvm(u32);

#[cfg(windows)]
impl WindowsAvm {
    // Launches `loop.p` with `command` and runs to the breakpoint before its long `PAUSE`.
    fn stopped(dap: &mut Dap, project: &Project, command: Value) -> WindowsAvm {
        let pid_file = project.path("avm.pid");
        let mut arguments = project.launch_arguments("loop.p");
        arguments["command"] = command;
        arguments["env"] = json!({"OXABL_FAKE_AVM_PID_FILE": pid_file});
        dap.ok("initialize", json!({}));
        dap.ok("launch", arguments);
        dap.event("initialized");
        // The fake writes its id before it says that it listens, and the launch waits for that.
        let text = fs::read_to_string(&pid_file).expect("the process id of the AVM");
        let avm = WindowsAvm(text.parse().expect("a process id"));
        assert_eq!(run_to(dap, project, "loop.p", 3)["reason"], "breakpoint");
        assert!(avm.runs());
        avm
    }

    fn runs(&self) -> bool {
        oxabl_sys::process::wait_process_exited(self.0) == Some(false)
    }

    fn ends_within(&self, wait: Duration) -> bool {
        common::wait::poll_within(wait, || !self.runs())
    }
}

#[cfg(windows)]
impl Drop for WindowsAvm {
    fn drop(&mut self) {
        if self.runs() && oxabl_sys::process::terminate_process(self.0, true).is_err() {
            // Ended meanwhile.
        }
    }
}

// Launches `talks.p`, which writes before and after a pause, leaves it running with
// `terminateDebuggee: false` and waits until the AVM has run it to the end.
fn keep_to_the_end(project: &Project, command: Value) {
    let ended = project.path("ended.txt");
    let program = "MESSAGE \"started\".\nPAUSE 2.\nMESSAGE \"with no adapter\".\n";
    fs::write(project.path("talks.p"), program).expect("a program");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("talks.p");
    arguments["command"] = command;
    arguments["env"] = json!({"OXABL_FAKE_AVM_END_FILE": ended});
    dap.ok("launch", arguments);
    dap.event("initialized");
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "started");
    let response = dap.request("disconnect", json!({"terminateDebuggee": false}));
    assert_eq!(response["success"], true, "{response}");
    assert!(dap.wait_exit().success());
    wait_for_file(&ended);
}

fn wait_for_file(path: &str) {
    common::wait::until("the program writes its file", || Path::new(path).exists());
}

#[test]
fn a_kept_avm_that_writes_output_runs_to_the_end_of_its_program() {
    let project = Project::new();
    let fake = fake_avm().to_string_lossy().into_owned();
    keep_to_the_end(&project, json!([fake, "-p", "{wrapper}"]));
}

// A command around the AVM can write to the standard error, and a write to a pipe with no reader
// ends a shell before its next command.
#[cfg(unix)]
#[test]
fn a_kept_command_that_writes_errors_after_the_adapter_runs_on() {
    let project = Project::new();
    let done = project.path("done.txt");
    let script = format!("\"$0\" \"$@\"; echo late >&2; echo done > '{done}'");
    let fake = fake_avm().to_string_lossy().into_owned();
    keep_to_the_end(
        &project,
        json!(["sh", "-c", script, fake, "-p", "{wrapper}"]),
    );
    wait_for_file(&done);
}

// The adapter's job ends the AVM, also one that a command in front of it started. Without the job
// the AVM loses the connection and runs its program to the end, here through a `PAUSE 60`.
#[cfg(windows)]
#[test]
fn a_killed_adapter_leaves_no_avm_behind() {
    let fake = fake_avm().to_string_lossy().into_owned();
    let commands = [
        json!([fake, "-p", "{wrapper}"]),
        json!(["cmd.exe", "/C", fake, "-p", "{wrapper}"]),
    ];
    for command in commands {
        let project = Project::new();
        let mut dap = Dap::spawn();
        let avm = WindowsAvm::stopped(&mut dap, &project, command.clone());
        dap.kill();
        assert!(
            avm.ends_within(Duration::from_secs(20)),
            "the AVM of {command} runs on"
        );
    }
}

#[cfg(windows)]
#[test]
fn disconnect_that_keeps_the_debuggee_lifts_it_out_of_the_job() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    let command = json!([fake_avm().to_string_lossy(), "-p", "{wrapper}"]);
    let avm = WindowsAvm::stopped(&mut dap, &project, command);
    let response = dap.request("disconnect", json!({"terminateDebuggee": false}));
    assert_eq!(response["success"], true, "{response}");
    assert!(dap.wait_exit().success());
    assert!(
        dap.output_ends(Duration::from_secs(10)),
        "a process still holds the pipe to the editor"
    );
    assert!(
        !avm.ends_within(Duration::from_millis(700)),
        "the AVM was stopped"
    );
}

#[test]
fn disconnect_of_an_attach_can_end_the_avm_and_the_program_runs_no_further() {
    let project = Project::new();
    let port = free_port();
    let mut avm = Command::new(fake_avm())
        .args([
            "-p",
            &project.path("wrap.p"),
            "-debugReady",
            &port.to_string(),
            "-param",
        ])
        .arg(project.path("after_stop.p"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("the fake AVM starts");
    {
        let stdin = avm.stdin.as_mut().expect("stdin");
        stdin.write_all(b"\r").expect("the key");
        stdin.flush().expect("flush");
    }
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    dap.ok("attach", json!({"port": port, "startTimeoutSeconds": 20}));
    dap.event("initialized");
    run_to(&mut dap, &project, "after_stop.p", 3);
    let response = dap.request("disconnect", json!({"terminateDebuggee": true}));
    assert_eq!(response["success"], true, "{response}");
    assert!(dap.wait_exit().success());
    let output = avm.wait_with_output().expect("the AVM ends");
    assert!(output.status.success(), "{}", output.status);
    let text = String::from_utf8_lossy(&output.stdout);
    assert!(text.contains("before the stop"), "{text}");
    assert!(!text.contains("SHOULD-NOT-RUN"), "{text}");
}

// The adapter removes a file at `wrapperPath` only when it is an old wrapper of its own.
#[test]
fn a_wrapper_path_on_a_foreign_file_refuses_the_launch_and_leaves_the_file() {
    let project = Project::new();
    let foreign = project.path("notes.txt");
    fs::write(&foreign, "keep me").expect("a file");
    let mut arguments = project.launch_arguments("main.p");
    arguments["wrapperPath"] = json!(foreign);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("is not a wrapper"), "{message}");
    assert_eq!(fs::read_to_string(&foreign).expect("the file"), "keep me");
    dap.disconnect();
    assert_eq!(fs::read_to_string(&foreign).expect("the file"), "keep me");
}

#[cfg(unix)]
#[test]
fn a_wrapper_path_on_a_link_refuses_the_launch_and_leaves_the_target() {
    let project = Project::new();
    let target = project.path("notes.txt");
    fs::write(&target, "keep me").expect("a file");
    let link = project.path("link.p");
    std::os::unix::fs::symlink(&target, &link).expect("a link");
    let mut arguments = project.launch_arguments("main.p");
    arguments["wrapperPath"] = json!(link);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    assert_eq!(fs::read_to_string(&target).expect("the file"), "keep me");
    dap.disconnect();
}

// The AVM reads the wrapper after the adapter writes it: a directory that another user can write
// could swap it in between, so the launch is refused and nothing is written.
#[cfg(unix)]
#[test]
fn a_wrapper_path_in_a_directory_that_others_can_write_refuses_the_launch() {
    use std::os::unix::fs::PermissionsExt;
    let project = Project::new();
    let shared = Path::new(&project.path("shared")).to_path_buf();
    fs::create_dir(&shared).expect("a directory");
    let wrapper = shared.join("oxabl_debug_wrapper.p");
    for mode in [0o777, 0o770, 0o707] {
        fs::set_permissions(&shared, fs::Permissions::from_mode(mode)).expect("a mode");
        let mut arguments = project.launch_arguments("main.p");
        arguments["wrapperPath"] = json!(wrapper);
        let mut dap = Dap::spawn();
        dap.ok("initialize", json!({}));
        let response = dap.request("launch", arguments);
        assert_eq!(response["success"], false, "{mode:o}: {response}");
        let message = response["message"].as_str().unwrap_or("");
        assert!(
            message.contains("written by its group or by others"),
            "{message}"
        );
        assert!(!wrapper.exists(), "{mode:o}");
        dap.disconnect();
    }
    // The same directory with no write for others is used.
    fs::set_permissions(&shared, fs::Permissions::from_mode(0o755)).expect("a mode");
    let mut arguments = project.launch_arguments("main.p");
    arguments["wrapperPath"] = json!(wrapper);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    assert_eq!(dap.request("launch", arguments)["success"], true);
    dap.disconnect();
}

#[test]
fn a_relative_wrapper_path_refuses_the_launch() {
    let project = Project::new();
    let mut arguments = project.launch_arguments("main.p");
    arguments["wrapperPath"] = json!("oxabl_debug_wrapper.p");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("absolute"),
        "{response}"
    );
    dap.disconnect();
}

// A link is not followed, even when its target is a wrapper: the name may be swapped after any check.
#[cfg(unix)]
#[test]
fn a_wrapper_path_on_a_link_to_a_wrapper_refuses_the_launch_and_leaves_the_link() {
    let project = Project::new();
    let mut first = Dap::spawn();
    launch(&mut first, &project, "main.p");
    let target = project.path("oxabl_debug_wrapper.p");
    let text = fs::read_to_string(&target).expect("the wrapper");
    first.disconnect();
    fs::write(&target, text).expect("an old wrapper");
    let link = project.path("link-to-wrapper.p");
    std::os::unix::fs::symlink(&target, &link).expect("a link");
    let mut arguments = project.launch_arguments("main.p");
    arguments["wrapperPath"] = json!(link);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    assert!(
        fs::symlink_metadata(&link)
            .expect("the link")
            .file_type()
            .is_symlink()
    );
    dap.disconnect();
}

// A FIFO at the path would hold a plain read for ever; it is refused and left in place.
#[cfg(unix)]
#[test]
fn a_wrapper_path_on_a_fifo_refuses_the_launch_and_leaves_it() {
    let project = Project::new();
    let fifo = project.path("pipe.p");
    let made = Command::new("mkfifo").arg(&fifo).status().expect("mkfifo");
    assert!(made.success());
    let mut arguments = project.launch_arguments("main.p");
    arguments["wrapperPath"] = json!(fifo);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("is not a wrapper"),
        "{response}"
    );
    use std::os::unix::fs::FileTypeExt;
    assert!(
        fs::symlink_metadata(&fifo)
            .expect("the fifo")
            .file_type()
            .is_fifo()
    );
    dap.disconnect();
}

// A large file with the content of a wrapper in front is not an old wrapper either.
#[test]
fn a_wrapper_path_on_a_file_that_starts_like_a_wrapper_but_is_longer_is_left() {
    let project = Project::new();
    let mut first = Dap::spawn();
    launch(&mut first, &project, "main.p");
    let wrapper = project.path("oxabl_debug_wrapper.p");
    let mut text = fs::read_to_string(&wrapper).expect("the wrapper");
    first.disconnect();
    text.push_str("keep this tail\n");
    fs::write(&wrapper, &text).expect("a longer file");
    let mut arguments = project.launch_arguments("main.p");
    arguments["wrapperPath"] = json!(wrapper);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    assert_eq!(dap.request("launch", arguments)["success"], false);
    assert_eq!(fs::read_to_string(&wrapper).expect("the file"), text);
    dap.disconnect();
}

// A wrapper that an earlier session left (the adapter was killed) is replaced.
#[test]
fn an_old_wrapper_at_the_wrapper_path_is_replaced() {
    let project = Project::new();
    let mut first = Dap::spawn();
    launch(&mut first, &project, "main.p");
    let wrapper = project.path("oxabl_debug_wrapper.p");
    let text = fs::read_to_string(&wrapper).expect("the wrapper");
    first.disconnect();
    fs::write(&wrapper, text).expect("an old wrapper");
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    let stop = run_to(&mut dap, &project, "main.p", 16);
    assert_eq!(stop["reason"], "breakpoint");
    dap.disconnect();
}

#[test]
fn an_avm_that_exits_before_it_listens_fails_the_launch_at_once() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("main.p");
    arguments["command"] = if cfg!(windows) {
        json!(["cmd", "/C", "echo bad 1>&2 & exit 3"])
    } else {
        json!(["sh", "-c", "echo bad >&2; exit 3"])
    };
    // Far past the wait of the client, so only the end of the AVM can answer the launch.
    arguments["startTimeoutSeconds"] = json!(600);
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("exited with 3"), "{message}");
    assert!(
        dap.output("stderr").contains("bad"),
        "{}",
        dap.output("stderr")
    );
    dap.disconnect();
}

#[cfg(unix)]
#[test]
fn the_output_of_the_avm_is_decoded_in_the_encoding_of_the_launch() {
    let project = Project::new();
    for (encoding, expected) in [("latin1", "café"), ("utf-8", "caf\u{fffd}")] {
        let mut dap = Dap::spawn();
        dap.ok("initialize", json!({}));
        let mut arguments = project.launch_arguments("main.p");
        arguments["command"] = json!(["sh", "-c", "printf 'caf\\351\\n' >&2; exit 3"]);
        arguments["encoding"] = json!(encoding);
        let response = dap.request("launch", arguments);
        assert_eq!(response["success"], false, "{response}");
        let text = dap.output("stderr");
        assert!(text.contains(expected), "{encoding}: {text:?}");
        dap.disconnect();
    }
}

#[test]
fn a_program_that_does_not_start_fails_the_launch_with_its_output() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", project.launch_arguments("missing.p"));
    assert_eq!(response["success"], false);
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("before its first stop"),
        "{response}"
    );
    dap.wait_for_output("stderr", "was not found");
    dap.disconnect();
}

#[test]
fn a_program_that_does_not_compile_fails_the_launch_and_its_errors_are_in_the_output() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", project.launch_arguments("broken.p"));
    assert_eq!(response["success"], false);
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("did not start"),
        "{response}"
    );
    dap.wait_for_output("stdout", "Could not understand line 2");
    dap.disconnect();
}

#[test]
fn attach_connects_to_an_avm_that_runs_with_debug_ready() {
    let project = Project::new();
    let port = free_port();
    let mut avm = Command::new(fake_avm())
        .args([
            "-p",
            &project.path("wrap.p"),
            "-debugReady",
            &port.to_string(),
            "-param",
        ])
        .arg(project.path("main.p"))
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .spawn()
        .expect("the fake AVM starts");
    // The wrapper's READKEY has its key already, so the AVM stops when a client connects.
    {
        let stdin = avm.stdin.as_mut().expect("stdin");
        stdin.write_all(b"\r").expect("the key");
        stdin.flush().expect("flush");
    }
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    dap.ok("attach", json!({"port": port, "startTimeoutSeconds": 20}));
    dap.event("initialized");
    let stop = run_to(&mut dap, &project, "main.p", 17);
    assert_eq!(stop["reason"], "breakpoint");
    // The adapter knows no wrapper of an AVM it did not start, so it hides no frame.
    assert_eq!(
        stack(&mut dap),
        [frame("main.p", "main.p", 17), frame("wrap.p", "wrap.p", 5)]
    );
    // A disconnect from an attach leaves the AVM to run on.
    dap.disconnect();
    let status = avm.wait().expect("the AVM ends");
    assert!(status.success(), "{status}");
}

// Two launches on one port, as two runs that reach one container make: the second AVM cannot
// open the port, and an adapter that connected to it anyway would take the first one's AVM.
#[test]
fn a_launch_never_connects_to_the_avm_that_holds_its_port() {
    let project = Project::new();
    let port = free_port();
    let spawned = Command::new(fake_avm())
        .args([
            "-p",
            &project.path("wrap.p"),
            "-debugReady",
            &port.to_string(),
            "-param",
        ])
        .arg(project.path("main.p"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("the fake AVM starts");
    let mut holder = KillOnDrop(spawned);
    let mut said = BufReader::new(holder.0.stdout.take().expect("stdout"));
    let mut line = String::new();
    said.read_line(&mut line).expect("a line");
    assert!(line.contains("(11725)"), "{line}");

    let ended = project.path("ended.txt");
    let mut second = Dap::spawn();
    second.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("main.p");
    arguments["port"] = json!(port);
    arguments["env"] = json!({"OXABL_FAKE_AVM_END_FILE": ended});
    let response = second.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains(&port.to_string()), "{response}");
    assert!(message.contains("(11653)"), "{response}");
    second.disconnect();
    assert!(
        !Path::new(&ended).exists(),
        "the program of the launch that failed ran"
    );

    // The first AVM is still there for its own client.
    holder
        .0
        .stdin
        .as_mut()
        .expect("stdin")
        .write_all(b"\r")
        .expect("the first AVM still waits for its key");
    let mut first = Dap::spawn();
    first.ok("initialize", json!({}));
    first.ok("attach", json!({"port": port, "startTimeoutSeconds": 20}));
    first.event("initialized");
    assert_eq!(
        run_to(&mut first, &project, "main.p", 17)["reason"],
        "breakpoint"
    );
    first.disconnect();
    let status = holder.0.wait().expect("the AVM ends");
    assert!(status.success(), "{status}");
}

/// An AVM that the test started, ended with the test also when an assertion fails.
struct KillOnDrop(Child);

impl Drop for KillOnDrop {
    fn drop(&mut self) {
        if self.0.kill().is_err() || self.0.wait().is_err() {
            // Ended already.
        }
    }
}

// The AVM gives its first stop in the wrapper to a debugger that is connected as it starts the
// wrapper, and the launch then reads as a program that did not start.
#[test]
fn a_launch_connects_after_the_avm_has_started_the_wrapper() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("main.p");
    arguments["env"] = json!({"OXABL_FAKE_AVM_STARTUP_MS": "500"});
    dap.ok("launch", arguments);
    dap.event("initialized");
    assert_eq!(
        run_to(&mut dap, &project, "main.p", 16)["reason"],
        "breakpoint"
    );
    dap.disconnect();
}

#[cfg(unix)]
#[test]
fn a_launch_whose_command_hides_the_output_still_connects() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("main.p");
    arguments["command"] = json!([
        "sh",
        "-c",
        "exec \"$0\" \"$@\" >/dev/null",
        fake_avm().to_string_lossy(),
        "-p",
        "{wrapper}"
    ]);
    arguments["startTimeoutSeconds"] = json!(6);
    dap.ok("launch", arguments);
    dap.event("initialized");
    assert_eq!(
        run_to(&mut dap, &project, "main.p", 16)["reason"],
        "breakpoint"
    );
    dap.disconnect();
}

fn free_port() -> u16 {
    std::net::TcpListener::bind(("127.0.0.1", 0))
        .expect("a port")
        .local_addr()
        .expect("an address")
        .port()
}

#[test]
fn a_request_the_adapter_does_not_know_fails_and_the_session_goes_on() {
    let mut dap = Dap::spawn();
    let response = dap.request("fancy", json!({}));
    assert_eq!(response["success"], false);
    assert!(response["message"].as_str().unwrap_or("").contains("fancy"));
    let response = dap.request("stackTrace", json!({"threadId": 1}));
    assert_eq!(response["success"], false);
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("launch or attach")
    );
    dap.ok("initialize", json!({}));
    dap.disconnect();
}

#[test]
fn bad_messages_get_a_failure_and_the_adapter_reads_on() {
    let mut dap = Dap::spawn();
    dap.send_body("not json at all");
    dap.send_body("[1, 2]");
    dap.send_body(r#"{"seq": 7, "type": "request"}"#);
    dap.send_body(
        r#"{"seq": 8, "type": "request", "command": "launch", "arguments": {"command": 3}}"#,
    );
    let bad = dap.response(8, "launch");
    assert_eq!(bad["success"], false);
    assert!(
        bad["message"].as_str().unwrap_or("").contains("command"),
        "{bad}"
    );
    let seven = dap.response(7, "");
    assert_eq!(seven["success"], false);
    dap.ok("initialize", json!({}));
    dap.disconnect();
}

#[test]
fn a_broken_header_ends_the_adapter_with_a_failure() {
    let mut dap = Dap::spawn();
    dap.send_raw(b"Content-Length: abc\r\n\r\n");
    let status = dap.wait_exit();
    assert_eq!(status.code(), Some(1));
}

#[test]
fn a_launch_with_a_bad_command_says_what_is_wrong() {
    let mut dap = Dap::spawn();
    let response = dap.request("launch", json!({"command": [], "program": "a.p"}));
    assert_eq!(response["success"], false);
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("command")
    );
    let response = dap.request("launch", json!({"command": ["x"]}));
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("program")
    );
    let response = dap.request(
        "launch",
        json!({"command": ["/no/such/avm"], "program": "a.p"}),
    );
    assert_eq!(response["success"], false);
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("cannot start")
    );
    dap.disconnect();
}

#[test]
fn the_editor_going_away_stops_a_launched_avm() {
    let project = Project::new();
    let port = free_port();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("loop.p");
    arguments["port"] = json!(port);
    dap.ok("launch", arguments);
    dap.event("initialized");
    dap.ok("configurationDone", Value::Null);
    assert!(dap.close_input().success());
    // The listener of the fake is gone with its process.
    let mut gone = false;
    for _ in 0..100 {
        if std::net::TcpStream::connect_timeout(
            &([127, 0, 0, 1], port).into(),
            Duration::from_millis(200),
        )
        .is_err()
        {
            gone = true;
            break;
        }
        std::thread::sleep(Duration::from_millis(50));
    }
    assert!(gone, "the AVM still listens on {port}");
}

// The tests above are only as good as the fake. These two show that it refuses what the AVM
// refuses, so an adapter that gets the start-up order wrong fails them.
mod fake_start_up {
    use super::*;
    use std::io::{Read, Write};
    use std::net::TcpStream;
    use std::process::Child;

    struct Fake {
        child: Child,
        receive: TcpStream,
        send: TcpStream,
    }

    impl Drop for Fake {
        fn drop(&mut self) {
            if self.child.kill().is_err() {
                // Exited already.
            }
            if self.child.wait().is_err() {
                // Nothing more to do.
            }
        }
    }

    fn start(project: &Project) -> Fake {
        let port = free_port();
        let child = Command::new(fake_avm())
            .args([
                "-p",
                &project.path("wrap.p"),
                "-debugReady",
                &port.to_string(),
            ])
            .args(["-param", &project.path("main.p")])
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .spawn()
            .expect("the fake AVM starts");
        let connect = || {
            for _ in 0..200 {
                if let Ok(stream) = TcpStream::connect(("127.0.0.1", port)) {
                    return stream;
                }
                std::thread::sleep(Duration::from_millis(25));
            }
            panic!("the fake AVM does not listen");
        };
        let receive = connect();
        let send = connect();
        receive
            .set_read_timeout(Some(Duration::from_millis(600)))
            .expect("a timeout");
        Fake {
            child,
            receive,
            send,
        }
    }

    impl Fake {
        fn command(&mut self, text: &str) {
            self.send.write_all(text.as_bytes()).expect("a command");
            self.send.write_all(&[0]).expect("a NUL");
        }

        fn key(&mut self) {
            let stdin = self.child.stdin.as_mut().expect("stdin");
            stdin.write_all(b"\r").expect("the key");
            stdin.flush().expect("flush");
        }

        // What arrives in 600 ms.
        fn frames(&mut self) -> String {
            let mut text = String::new();
            let mut chunk = [0_u8; 4096];
            while let Ok(count) = self.receive.read(&mut chunk) {
                if count == 0 {
                    break;
                }
                text.push_str(&String::from_utf8_lossy(&chunk[..count]));
            }
            text
        }
    }

    #[test]
    fn it_announces_nothing_with_one_command_and_the_key() {
        let project = Project::new();
        let mut fake = start(&project);
        fake.command("SETPROP IDE 1");
        fake.key();
        assert_eq!(fake.frames(), "");
    }

    #[test]
    fn it_announces_the_first_stop_after_two_commands_and_the_key() {
        let project = Project::new();
        let mut fake = start(&project);
        fake.command("SETPROP IDE 1");
        fake.command("SETPROP RELPATH 0 GENLISTING 1");
        fake.key();
        let frames = fake.frames();
        assert!(
            frames.starts_with("MSG_DISPLAY\0MSG_ENTER;\0MSG_LISTING;"),
            "{frames:?}"
        );
    }

    #[test]
    fn it_fails_a_cont_before_the_first_stop_and_runs_the_program_to_its_end() {
        let project = Project::new();
        let mut fake = start(&project);
        fake.command("SETPROP IDE 1");
        fake.command("cont");
        let frames = fake.frames();
        assert!(frames.contains("(11823)"), "{frames:?}");
        assert!(frames.ends_with("MSG_EXIT;\0"), "{frames:?}");
    }

    #[test]
    fn it_answers_stop_with_the_exit_frame_and_ends_without_another_statement() {
        let project = Project::new();
        let mut fake = start(&project);
        fake.command("SETPROP IDE 1");
        fake.command("SETPROP RELPATH 0 GENLISTING 1");
        fake.key();
        fake.frames();
        fake.command("stop");
        let frames = fake.frames();
        assert!(frames.ends_with("MSG_EXIT;\0"), "{frames:?}");
        let status = fake.child.wait().expect("the fake ends");
        assert!(status.success(), "{status}");
    }

    #[test]
    fn it_clears_the_breakpoints_at_its_first_stop() {
        let project = Project::new();
        let mut fake = start(&project);
        fake.command("SETPROP IDE 1");
        fake.command(&format!("break B;1;E;{};17; ;", project.path("main.p")));
        fake.key();
        let frames = fake.frames();
        // The listing of the first stop has no breakpoint: its count is 0.
        let last = frames.rsplit("MSG_LISTING;").next().unwrap_or("");
        assert!(last.trim_end_matches('\0').ends_with(";0;0"), "{frames:?}");
    }

    #[test]
    fn it_sets_nothing_for_an_entry_without_the_trailing_blank() {
        let project = Project::new();
        let mut fake = start(&project);
        fake.command("SETPROP IDE 1");
        fake.command("SETPROP RELPATH 0 GENLISTING 1");
        fake.key();
        fake.frames();
        fake.command(&format!("break B;1;E;{};17;", project.path("main.p")));
        let frames = fake.frames();
        assert!(frames.ends_with(";0;0\0"), "{frames:?}");
        fake.command(&format!("break B;1;E;{};17; ;", project.path("main.p")));
        assert!(fake.frames().contains(";1;0;17;"));
    }
}
