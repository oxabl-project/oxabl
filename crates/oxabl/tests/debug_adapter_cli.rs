//! `oxabl debug-adapter` over stdio, with no editor: a test client speaks the Debug Adapter
//! Protocol to the real binary, which starts the fake AVM (`oxabl_fake_avm`) as its `launch`
//! command, or connects to one for `attach`. The fake runs the programs of
//! `tests/fixtures/debug` in a small model of ABL, and is as strict about the start-up order as
//! the AVM is (`docs/design/debugger.md`).

mod common;

use std::fs;
use std::path::Path;
use std::process::{Command, Stdio};
use std::time::Duration;

use common::dap::{Dap, frame};
use common::fake_avm;
use serde_json::{Value, json};
use tempfile::TempDir;

/// The programs of `tests/fixtures/debug`, copied into a directory of their own.
struct Project {
    dir: TempDir,
}

impl Project {
    fn new() -> Project {
        let dir = TempDir::new().expect("a temporary directory");
        let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/debug");
        for entry in fs::read_dir(source).expect("the fixtures") {
            let entry = entry.expect("an entry");
            fs::copy(entry.path(), dir.path().join(entry.file_name())).expect("a copy");
        }
        Project { dir }
    }

    fn path(&self, name: &str) -> String {
        self.dir.path().join(name).to_string_lossy().into_owned()
    }

    fn launch_arguments(&self, program: &str) -> Value {
        json!({
            "command": [fake_avm().to_string_lossy(), "-p", "{wrapper}"],
            "program": self.path(program),
            "cwd": self.dir.path().to_string_lossy(),
            "wrapperPath": self.path("oxabl_debug_wrapper.p"),
            "startTimeoutSeconds": 20,
        })
    }
}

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
fn scopes_and_variables_are_empty_until_variables_are_served() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    launch(&mut dap, &project, "main.p");
    run_to(&mut dap, &project, "main.p", 16);
    let scopes = dap.ok("scopes", json!({"frameId": 1}));
    assert_eq!(scopes["scopes"], json!([]));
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

// A kill does not reach the AVM behind `docker exec`. The same shape here: a shell that leaves
// the AVM running when it is killed. `terminate` must still end the session, by closing the debug
// connection, which makes the AVM run on and exit.
#[test]
fn terminate_ends_the_session_when_the_kill_does_not_reach_the_avm() {
    let project = Project::new();
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let mut arguments = project.launch_arguments("main.p");
    arguments["command"] = json!([
        "sh",
        "-c",
        "exec 3<&0; \"$0\" \"$@\" <&3 3<&- & wait",
        fake_avm().to_string_lossy(),
        "-p",
        "{wrapper}"
    ]);
    dap.ok("launch", arguments);
    dap.event("initialized");
    run_to(&mut dap, &project, "main.p", 17);

    dap.ok("terminate", Value::Null);
    let ended = dap.event_within("terminated", Duration::from_secs(3));
    assert!(ended.is_some(), "no terminated event");
    dap.disconnect();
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
        use std::io::Write;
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
