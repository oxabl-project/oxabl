//! `oxabl debug-adapter` against a real AVM. Opt-in: every test is `#[ignore]`. Run on purpose
//! without its variables, a test fails; it never passes silently.
//!
//! The AVM must have debugging enabled (`proDebugEnable -enable-all`, as root, once for the
//! installation: `docs/design/debugger.md`). The variables are those of `build_openedge`, and
//! two more for the debug port:
//!
//! | Variable | Meaning |
//! | --- | --- |
//! | `OXABL_OPENEDGE_COMMAND` | The AVM command as a JSON array, with `{program}` (the wrapper that the adapter writes) and `{root}`. It must name the AVM executable (`_progres`, `pro`, `mpro` or `bpro`): the test puts `env PROPATH=...` in front of it, because the programs use classes. |
//! | `OXABL_OPENEDGE_WORKSPACE` | A host directory that the AVM sees; each test makes and removes a directory in it. |
//! | `OXABL_OPENEDGE_WORKER_ROOT` | Where the AVM sees that directory. |
//! | `OXABL_OPENEDGE_DEBUG_HOST` | The address of the AVM's debug port as this machine reaches it. Default `127.0.0.1`. For a container, its address on the network of the host. |
//! | `OXABL_OPENEDGE_DEBUG_PORT` | The first port that the tests use, as the AVM sees it; each test takes the next one. Default 24700. |
//! | `OXABL_OPENEDGE_TERMINATE_COMMAND` | Optional. The `terminateCommand` of the launches, as a JSON array with `{pid}`. Without it the adapter uses its default, which exists for a command that starts with `docker exec`. |
//!
//! Run: `OXABL_OPENEDGE_COMMAND='[...]' OXABL_OPENEDGE_WORKSPACE=/path ... cargo test -p oxabl
//! --test debug_openedge -- --ignored --nocapture --test-threads 1`.
//!
//! The editor's paths are the AVM's paths here: the adapter has no path map yet.

mod common;

use std::fs;
use std::net::TcpStream;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU16, Ordering};
use std::time::{Duration, Instant};

use common::dap::{Dap, frame};
use serde_json::{Value, json};

fn var(name: &str) -> String {
    std::env::var(name).unwrap_or_else(|_| panic!("{name} must be set to run this test"))
}

/// A directory below the workspace that the AVM sees, with the programs of
/// `tests/fixtures/debug`, removed on drop.
struct Setup {
    host: PathBuf,
    worker: String,
    command: Vec<String>,
}

impl Drop for Setup {
    fn drop(&mut self) {
        if let Err(error) = fs::remove_dir_all(&self.host) {
            eprintln!("cannot remove {}: {error}", self.host.display());
        }
    }
}

static NEXT_PORT: AtomicU16 = AtomicU16::new(0);

impl Setup {
    fn new() -> Setup {
        let name = common::openedge::unique_name("oxabl-debug");
        let host = PathBuf::from(var("OXABL_OPENEDGE_WORKSPACE")).join(&name);
        let worker = format!(
            "{}/{name}",
            var("OXABL_OPENEDGE_WORKER_ROOT").trim_end_matches('/')
        );
        fs::create_dir_all(&host).expect("the work directory");
        let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/debug");
        for entry in fs::read_dir(source).expect("the fixtures") {
            let entry = entry.expect("an entry");
            fs::copy(entry.path(), host.join(entry.file_name())).expect("a copy");
        }
        let command: Vec<String> = serde_json::from_str(&var("OXABL_OPENEDGE_COMMAND"))
            .expect("OXABL_OPENEDGE_COMMAND is a JSON array of strings");
        Setup {
            host,
            worker,
            command,
        }
    }

    /// The path of a file as the AVM sees it.
    fn avm(&self, file: &str) -> String {
        format!("{}/{file}", self.worker)
    }

    /// The command of the environment, with `{program}` as the wrapper and the PROPATH set by
    /// `env` in front of the AVM executable.
    fn command(&self) -> Vec<String> {
        let mut command: Vec<String> = self
            .command
            .iter()
            .map(|arg| {
                arg.replace("{program}", "{wrapper}")
                    .replace("{root}", &self.worker)
            })
            .collect();
        let avm = command
            .iter()
            .position(|arg| {
                let name = arg.rsplit('/').next().unwrap_or(arg);
                matches!(name, "_progres" | "pro" | "mpro" | "bpro")
            })
            .expect("the command names no AVM executable, so the PROPATH cannot be set");
        command.splice(
            avm..avm,
            ["env".to_string(), "PROPATH={propath}".to_string()],
        );
        command
    }

    fn launch_arguments(&self, target: Value) -> Value {
        let first: u16 = std::env::var("OXABL_OPENEDGE_DEBUG_PORT")
            .ok()
            .and_then(|port| port.parse().ok())
            .unwrap_or(24700);
        let port = first + NEXT_PORT.fetch_add(1, Ordering::Relaxed);
        let mut arguments = json!({
            "command": self.command(),
            "cwd": self.host.to_string_lossy(),
            "root": self.worker,
            "propath": [self.worker],
            "wrapperPath": self.host.join("oxabl_debug_wrapper.p").to_string_lossy(),
            "wrapperAvmPath": self.avm("oxabl_debug_wrapper.p"),
            "host": std::env::var("OXABL_OPENEDGE_DEBUG_HOST").unwrap_or_else(|_| "127.0.0.1".into()),
            "port": port,
            "startTimeoutSeconds": 120,
        });
        for (key, value) in target.as_object().expect("an object") {
            arguments[key] = value.clone();
        }
        if let Ok(command) = std::env::var("OXABL_OPENEDGE_TERMINATE_COMMAND") {
            arguments["terminateCommand"] = serde_json::from_str(&command)
                .expect("OXABL_OPENEDGE_TERMINATE_COMMAND is a JSON array of strings");
        }
        arguments
    }

    fn start(&self, dap: &mut Dap, target: Value) {
        self.start_with(dap, self.launch_arguments(target));
    }

    fn start_with(&self, dap: &mut Dap, arguments: Value) {
        dap.ok("initialize", json!({"adapterID": "oxabl"}));
        dap.ok("launch", arguments);
        dap.event("initialized");
    }

    /// Writes a program that runs a statement after its line 2 that leaves a file behind. The
    /// file is the proof that the program ran on.
    fn side_effect_program(&self, name: &str, middle: &str) -> PathBuf {
        let side = format!("{}/side.txt", self.worker);
        let source = format!(
            "MESSAGE \"before the stop\".\n{middle}\nMESSAGE \"SHOULD-NOT-RUN\".\n\
             OUTPUT TO VALUE(\"{side}\").\nPUT UNFORMATTED \"ran\".\nOUTPUT CLOSE.\n"
        );
        fs::write(self.host.join(name), source).expect("a program");
        self.host.join("side.txt")
    }
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn stop_at_a_breakpoint_step_over_and_into_a_run_read_the_stack_and_continue_to_the_end() {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("main.p")}));
    let main = setup.avm("main.p");
    let breakpoints = dap.set_breakpoints(&main, &[17, 19]);
    assert_eq!(breakpoints[0]["verified"], true, "{breakpoints}");
    dap.ok("configurationDone", Value::Null);

    // A breakpoint, with the stack of the main block.
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames(), [frame("main.p", "main.p", 17)]);

    // Into a RUN of an internal procedure: the caller stays below it.
    assert_eq!(dap.step("stepIn")["reason"], "step");
    assert_eq!(
        dap.frames(),
        [frame("sub1", "main.p", 8), frame("main.p", "main.p", 17)]
    );
    // Out of it, to the line after the RUN.
    dap.step("stepOut");
    assert_eq!(dap.frames(), [frame("main.p", "main.p", 18)]);
    // Over a RUN of a persistent procedure, to the next breakpoint.
    let stop = dap.step("next");
    assert_eq!(stop["reason"], "breakpoint");
    assert_eq!(dap.frames(), [frame("main.p", "main.p", 19)]);

    // Into a RUN of a procedure of a persistent procedure.
    dap.step("stepIn");
    assert_eq!(
        dap.frames(),
        [
            frame("persDouble", "pers.p", 5),
            frame("main.p", "main.p", 19)
        ]
    );

    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event("exited")["exitCode"], 0);
    dap.event("terminated");
    assert!(
        dap.output("stdout").contains("main done"),
        "{}",
        dap.output("stdout")
    );
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn step_through_constructors_methods_and_a_trigger() {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("main.p")}));
    let main = setup.avm("main.p");
    dap.set_breakpoints(&main, &[20, 24]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");

    dap.step("stepIn");
    assert_eq!(dap.frames()[0], frame("Child:Child", "Child.cls", 4));
    dap.step("stepIn");
    let frames = dap.frames();
    assert_eq!(frames[0], frame("Base:Base", "Base.cls", 4));
    assert_eq!(frames.len(), 3);
    dap.step("stepOut");
    dap.step("stepOut");
    assert_eq!(dap.frames(), [frame("main.p", "main.p", 21)]);
    dap.step("stepIn");
    assert_eq!(dap.frames()[0], frame("Base:Twice", "Base.cls", 8));

    // The trigger runs as a procedure under the line that applies the event.
    dap.ok("continue", json!({"threadId": 1}));
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    dap.step("stepIn");
    assert_eq!(
        dap.frames(),
        [
            frame("onChoose", "main.p", 13),
            frame("main.p", "main.p", 24)
        ]
    );
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_class_is_started_with_new_and_stops_in_its_constructor() {
    let setup = Setup::new();
    fs::write(
        setup.host.join("App.cls"),
        "CLASS App:\n    CONSTRUCTOR PUBLIC App():\n        MESSAGE \"app constructed\".\n    END CONSTRUCTOR.\nEND CLASS.\n",
    )
    .expect("a class");
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"class": "App"}));
    dap.set_breakpoints(&setup.avm("App.cls"), &[3]);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames(), [frame("App:App", "App.cls", 3)]);
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("terminated");
    assert!(dap.output("stdout").contains("app constructed"));
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn pause_stops_a_program_that_runs() {
    let setup = Setup::new();
    fs::write(
        setup.host.join("wait.p"),
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\nDO i = 1 TO 600:\n    PAUSE 0.1 NO-MESSAGE.\nEND.\n",
    )
    .expect("a program");
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("wait.p")}));
    dap.ok("configurationDone", Value::Null);
    dap.ok("pause", json!({"threadId": 1}));
    assert_eq!(dap.event("stopped")["reason"], "pause");
    assert_eq!(dap.frames()[0].1, "wait.p");
    // A kill does not reach an AVM behind a container's exec: it runs on when the adapter closes
    // the connection, and ends with its program.
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_program_that_does_not_compile_fails_the_launch() {
    let setup = Setup::new();
    fs::write(
        setup.host.join("bad.p"),
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = = 1.\n",
    )
    .expect("a program");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request(
        "launch",
        setup.launch_arguments(json!({"program": setup.avm("bad.p")})),
    );
    assert_eq!(response["success"], false, "{response}");
    assert!(
        response["message"]
            .as_str()
            .unwrap_or("")
            .contains("did not start")
    );
    dap.wait_for_output("stdout", "Could not understand line 2");
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn breakpoints_work_in_a_w_file() {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("window.w")}));
    let breakpoints = dap.set_breakpoints(&setup.avm("window.w"), &[4]);
    assert_eq!(breakpoints[0]["verified"], true, "{breakpoints}");
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames(), [frame("window.w", "window.w", 4)]);
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("terminated");
    dap.disconnect();
}

/// The debug port of a launch, as this machine reaches it.
fn debug_address(arguments: &Value) -> (String, u16) {
    (
        arguments["host"]
            .as_str()
            .unwrap_or("127.0.0.1")
            .to_string(),
        u16::try_from(arguments["port"].as_u64().expect("a port")).expect("a port"),
    )
}

/// `true` when something listens at the debug port. The AVM listens until its process ends.
fn listens(address: &(String, u16)) -> bool {
    let target = format!("{}:{}", address.0, address.1);
    let Some(socket) = std::net::ToSocketAddrs::to_socket_addrs(&target)
        .ok()
        .and_then(|mut found| found.next())
    else {
        return false;
    };
    TcpStream::connect_timeout(&socket, Duration::from_millis(500)).is_ok()
}

fn ends_within(address: &(String, u16), wait: Duration) -> bool {
    let deadline = Instant::now() + wait;
    while listens(address) {
        if Instant::now() > deadline {
            return false;
        }
        std::thread::sleep(Duration::from_millis(100));
    }
    true
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn terminate_at_a_breakpoint_stops_the_avm_before_its_next_statement() {
    let setup = Setup::new();
    let side = setup.side_effect_program("stopme.p", "DEFINE VARIABLE i AS INTEGER NO-UNDO.");
    let arguments = setup.launch_arguments(json!({"program": setup.avm("stopme.p")}));
    let address = debug_address(&arguments);
    let mut dap = Dap::spawn();
    setup.start_with(&mut dap, arguments);
    dap.set_breakpoints(&setup.avm("stopme.p"), &[3]);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");

    dap.ok("terminate", Value::Null);
    dap.event("terminated");
    assert!(
        ends_within(&address, Duration::from_secs(10)),
        "the AVM still runs"
    );
    // The program had its statements ready: a program that ran on would have written the file.
    std::thread::sleep(Duration::from_secs(2));
    assert!(!side.exists(), "the program ran on after the stop");
    let output = dap.output("stdout");
    assert!(output.contains("before the stop"), "{output}");
    assert!(!output.contains("SHOULD-NOT-RUN"), "{output}");
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn terminate_in_a_long_statement_ends_the_avm_with_the_terminate_command() {
    let setup = Setup::new();
    let side = setup.side_effect_program("longstmt.p", "PAUSE 20 NO-MESSAGE.");
    let arguments = setup.launch_arguments(json!({"program": setup.avm("longstmt.p")}));
    let address = debug_address(&arguments);
    let mut dap = Dap::spawn();
    setup.start_with(&mut dap, arguments);
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "before the stop");
    // The AVM does not read the debug connection in a PAUSE, so the protocol cannot stop it.
    let response = dap.request("terminate", Value::Null);
    assert_eq!(response["success"], true, "{response}");
    dap.event("terminated");
    assert!(
        ends_within(&address, Duration::from_secs(10)),
        "the AVM still runs"
    );
    std::thread::sleep(Duration::from_secs(2));
    assert!(!side.exists(), "the program ran on after the stop");
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn disconnect_that_keeps_the_debuggee_leaves_the_avm_running_to_the_end_of_its_program() {
    let setup = Setup::new();
    let side = setup.side_effect_program("keepme.p", "PAUSE 4 NO-MESSAGE.");
    let arguments = setup.launch_arguments(json!({"program": setup.avm("keepme.p")}));
    let address = debug_address(&arguments);
    let mut dap = Dap::spawn();
    setup.start_with(&mut dap, arguments);
    dap.ok("configurationDone", Value::Null);
    dap.wait_for_output("stdout", "before the stop");
    let response = dap.request("disconnect", json!({"terminateDebuggee": false}));
    assert_eq!(response["success"], true, "{response}");
    assert!(dap.wait_exit().success());
    // The AVM runs on without a debugger and ends with its program.
    let deadline = Instant::now() + Duration::from_secs(30);
    while !side.exists() && Instant::now() < deadline {
        std::thread::sleep(Duration::from_millis(200));
    }
    assert!(side.exists(), "the AVM did not run its program to the end");
    assert!(ends_within(&address, Duration::from_secs(10)));
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_avm_that_exits_before_it_listens_fails_the_launch_at_once() {
    let setup = Setup::new();
    let mut arguments = setup.launch_arguments(json!({"program": setup.avm("main.p")}));
    // `-h` needs a number: the AVM refuses it and exits, as the first try of D2 did.
    arguments["command"]
        .as_array_mut()
        .expect("a command")
        .push(json!("-h"));
    arguments["startTimeoutSeconds"] = json!(120);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let started = Instant::now();
    let response = dap.request("launch", arguments);
    assert!(
        started.elapsed() < Duration::from_secs(20),
        "the launch took {:?}",
        started.elapsed()
    );
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("exited with"), "{message}");
    dap.disconnect();
}
