//! `oxabl debug-adapter` against a real AVM. Opt-in: every test is `#[ignore]`. Run on purpose
//! without its variables, a test fails; it never passes silently.
//!
//! The AVM must have debugging enabled (`proDebugEnable -enable-all`, as root, once for the
//! installation: `docs/design/debugger.md`). The variables are those of `build_openedge`, and
//! two more for the debug port:
//!
//! | Variable | Meaning |
//! | --- | --- |
//! | `OXABL_OPENEDGE_COMMAND` | The AVM command as a JSON array, with `{program}` (the wrapper that the adapter writes) and `{root}`. It must name the AVM executable (`_progres`, `pro`, `mpro` or `bpro`, with `.exe` on Windows): on Unix the test puts `env PROPATH=...` in front of it, because the programs use classes. A Windows AVM ignores that variable, and the adapter gives it the launch `propath` in an ini file, so the command stays as it is. |
//! | `OXABL_OPENEDGE_WORKSPACE` | A host directory that the AVM sees; each test makes and removes a directory in it. On Windows its access list must hold only the user, `SYSTEM` and `Administrators`, not inherited (`icacls <dir> /inheritance:r /grant:r ...`): the adapter refuses a wrapper in a directory that other users can write. |
//! | `OXABL_OPENEDGE_WORKER_ROOT` | Where the AVM sees that directory. A path with a drive letter is a Windows AVM, whose paths the tests compare as Windows paths. |
//! | `OXABL_OPENEDGE_DEBUG_HOST` | The address of the AVM's debug port as this machine reaches it. Default `127.0.0.1`. For a container, its address on the network of the host. |
//! | `OXABL_OPENEDGE_DEBUG_PORT` | The first port that the tests use, as the AVM sees it; each launch takes the next one. Default: a block of 200 ports between 20000 and 31999 that the process id picks, so that two runs at once on one AVM host rarely share a port. |
//! | `OXABL_OPENEDGE_PASOE_INSTANCE` | Only for the PASOE test. A host directory with `conf/openedge.properties` of a PASOE instance (a read-only copy of the file is enough: the test only reads it). |
//! | `OXABL_OPENEDGE_PASOE_APPLICATION` | Only for the PASOE test. The ABL application of that instance. The test removes each `-pf <file>` pair from `OXABL_OPENEDGE_COMMAND`, so that only the agent's parameters connect databases. |
//! | `OXABL_OPENEDGE_PASOE_DATABASES` | Required when the agent names a `-pf` file that this machine cannot read (it is in the container): the number of databases that its parameters connect. The test fails without it, and when it is not a number. Otherwise the test counts the connections that the reader found. |
//! | `OXABL_OPENEDGE_PASOE_AVM_INSTANCE` | Optional. The instance directory as the AVM sees it, for `${CATALINA_BASE}`. |
//! | `OXABL_OPENEDGE_PASOE_VARIABLES` | Optional. A JSON object of values for the `${NAME}` references of the file that the reader cannot know, for example `{"DLC":"C:/Progress/OpenEdge"}` for an instance whose PROPATH names `${DLC}`. The test gives them to the reader (`--variable`) and to the launch (`pasoe.variables`). |
//! | `OXABL_OPENEDGE_TERMINATE_COMMAND` | Optional. The `terminateCommand` of the launches, as a JSON array with `{pid}`. Without it the adapter uses its default, which exists for a command that starts with `docker exec`. |
//!
//! Run: `OXABL_OPENEDGE_COMMAND='[...]' OXABL_OPENEDGE_WORKSPACE=/path ... cargo test -p oxabl
//! --test debug_openedge -- --ignored --nocapture --test-threads 1`.
//!
//! The editor's paths are the AVM's paths here, except in the tests of the path map, which name
//! the work directory through a link that the test makes beside it. `OXABL_OPENEDGE_WORKSPACE` and
//! `OXABL_OPENEDGE_WORKER_ROOT` may name different paths (the host and the container): the launch
//! sets `cwd` and `root` apart and names no map, so a path that the editor writes as the AVM sees
//! it must go through unchanged.
//!
//! The tests of the variables run the cases of `common/variable_cases.rs`, the same assertions
//! that `debug_variables_cli.rs` runs against the fake AVM, and two that only a real AVM can show:
//! a buffer of a database table and a long value.

mod common;

use std::fs;
use std::io::{BufRead, BufReader};
use std::net::TcpStream;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicU16, Ordering};
use std::time::{Duration, Instant};

use common::dap::{Dap, copy_tree, frame};
use common::include_cases as inc;
use common::method_cases as methods;
use common::openedge::avm_position;
use common::path_text::{PathRule, same_file};
use common::rule_cases as rules;
use common::variable_cases as cases;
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

/// The first port of this run when the environment names none. The blocks end below 32768, where
/// the ports that Linux gives to outgoing connections start.
fn default_first_port() -> u16 {
    let block = u16::try_from(std::process::id() % 60).expect("below 60");
    20_000 + block * 200
}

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
        copy_tree(&source, &host);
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

    /// How the AVM names its files.
    fn rule(&self) -> PathRule {
        PathRule::of(&self.worker)
    }

    /// The command of the environment, with `{program}` as the wrapper and, on Unix, the PROPATH
    /// set by `env` in front of the AVM executable. A Windows AVM ignores the `PROPATH` variable:
    /// the adapter gives it the launch `propath` in an ini file, so the command stays as it is.
    fn command(&self) -> Vec<String> {
        let mut command: Vec<String> = self
            .command
            .iter()
            .map(|arg| {
                arg.replace("{program}", "{wrapper}")
                    .replace("{root}", &self.worker)
            })
            .collect();
        let avm = avm_position(&command)
            .expect("the command names no AVM executable, so the PROPATH cannot be set");
        if !self.rule().is_windows() {
            command.splice(
                avm..avm,
                ["env".to_string(), "PROPATH={propath}".to_string()],
            );
        }
        command
    }

    fn launch_arguments(&self, target: Value) -> Value {
        let first: u16 = std::env::var("OXABL_OPENEDGE_DEBUG_PORT")
            .ok()
            .and_then(|port| port.parse().ok())
            .unwrap_or_else(default_first_port);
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

    /// Launches `program` and runs to a breakpoint in `file`, which may be another file.
    fn stop_at(&self, dap: &mut Dap, program: &str, file: &str, line: u32) {
        self.start(dap, json!({"program": self.avm(program)}));
        let breakpoints = dap.set_breakpoints(&self.avm(file), &[line]);
        assert_eq!(
            breakpoints.as_array().map(Vec::len),
            Some(1),
            "{breakpoints}"
        );
        dap.ok("configurationDone", Value::Null);
        assert_eq!(dap.event("stopped")["reason"], "breakpoint");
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

// ---- Class methods ----

/// Launches `method` of the class in `file`. The relative `program` is read in `cwd` on this
/// machine, whatever the AVM calls that directory.
fn start_method(setup: &Setup, dap: &mut Dap, file: &str, method: &str, stop_on_entry: bool) {
    let target = json!({"program": file, "method": method, "stopOnEntry": stop_on_entry});
    setup.start(dap, target);
}

/// A launched session of `method`, run through a case of `common/method_cases.rs`.
fn method_case(file: &str, method: &str, case: fn(&mut Dap, inc::Paths)) {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    start_method(&setup, &mut dap, file, method, false);
    case(&mut dap, &|file| setup.avm(file));
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_static_method_is_run_by_its_class() {
    method_case(
        methods::CALC,
        "Stat",
        methods::a_static_method_stops_in_it_and_runs_to_the_end,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_instance_method_is_run_on_a_new_object() {
    method_case(
        methods::CALC,
        "Inst",
        methods::an_instance_method_runs_on_a_new_object,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn of_two_overloads_the_one_with_no_parameters_is_run() {
    method_case(
        methods::CALC,
        "over",
        methods::the_overload_with_no_parameters_runs,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_method_of_a_base_class_is_run() {
    method_case(
        methods::CALC,
        "BaseInst",
        methods::an_inherited_instance_method_stops_in_its_base_class,
    );
    method_case(
        methods::CALC,
        "BaseStat",
        methods::an_inherited_static_method_stops_in_its_base_class,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_static_method_of_an_abstract_class_is_run() {
    method_case(
        methods::SHAPE,
        "Count",
        methods::a_static_method_of_an_abstract_class_runs,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn steps_from_entry_reach_the_method() {
    type Case = (&'static str, &'static str, fn(&mut Dap));
    let steps: [Case; 3] = [
        (
            methods::SOLO,
            "Work",
            methods::stepping_goes_through_the_constructor_into_the_method,
        ),
        (
            methods::BASE,
            "BaseInst",
            methods::stepping_into_an_object_with_no_constructor_reaches_the_method,
        ),
        (
            methods::CALC,
            "Stat",
            methods::stepping_from_entry_goes_into_the_static_method,
        ),
    ];
    let setup = Setup::new();
    for (file, method, case) in steps {
        let mut dap = Dap::spawn();
        start_method(&setup, &mut dap, file, method, true);
        case(&mut dap);
        dap.disconnect();
    }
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

// Two launches on one port, as two runs of this suite on one container make. The first AVM has
// no client yet, so it holds the port.
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_launch_on_a_port_that_another_avm_holds_fails_and_runs_nothing() {
    let setup = Setup::new();
    fs::write(setup.host.join("hold.p"), "READKEY.\n").expect("a program");
    let side = setup.side_effect_program("second.p", "");
    let arguments = setup.launch_arguments(json!({"program": setup.avm("second.p")}));
    let (_, port) = debug_address(&arguments);
    let command: Vec<String> = setup
        .command
        .iter()
        .map(|arg| {
            arg.replace("{program}", &setup.avm("hold.p"))
                .replace("{root}", &setup.worker)
        })
        .collect();
    let mut holder = Command::new(&command[0])
        .args(&command[1..])
        .args(["-debugReady", &port.to_string()])
        .current_dir(&setup.host)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("the AVM starts");
    let said = BufReader::new(holder.stdout.take().expect("stdout"));
    assert!(
        said.lines()
            .any(|line| line.expect("a line").contains("(11725)")),
        "the first AVM does not listen"
    );

    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("(11653)"), "{response}");
    assert!(!message.contains("was not stopped"), "{response}");
    dap.disconnect();
    assert!(!side.exists(), "the program of the launch that failed ran");

    // The end of its input releases the first AVM.
    drop(holder.stdin.take());
    holder.wait().expect("the AVM ends");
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

// The variables. The cases are those of `debug_variables_cli.rs`.

fn variables_case(file: &str, line: u32, case: fn(&mut Dap)) {
    program_case(cases::VALUES, file, line, case);
}

fn program_case(program: &str, file: &str, line: u32, case: fn(&mut Dap)) {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    setup.stop_at(&mut dap, program, file, line);
    case(&mut dap);
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn the_main_block_shows_its_variables_and_its_tables() {
    variables_case(cases::VALUES, cases::RUN_SUB1_LINE, cases::main_block);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_array_is_read_in_pages_and_an_unpaged_request_is_bounded() {
    variables_case(cases::VALUES, cases::RUN_SUB1_LINE, cases::array_paging);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn temp_tables_and_buffers_show_the_fields_of_their_current_record() {
    variables_case(
        cases::VALUES,
        cases::RUN_SUB1_LINE,
        cases::tables_and_buffers,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_dataset_shows_the_attributes_that_the_avm_can_read() {
    variables_case(cases::VALUES, cases::RUN_SUB1_LINE, cases::dataset);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_object_shows_its_members_and_each_base_class_below_it() {
    variables_case(cases::VALUES, cases::RUN_SUB1_LINE, cases::object_hierarchy);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_procedure_shows_its_parameters_with_their_mode() {
    variables_case(
        cases::VALUES,
        cases::IN_SUB1_LINE,
        cases::procedure_parameters,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_table_parameter_opens_as_a_buffer() {
    variables_case(cases::VALUES, cases::IN_SUB2_LINE, cases::table_parameter);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_method_shows_this_object_apart_and_a_caller_frame_shows_its_own_variables() {
    variables_case("Holder.cls", cases::IN_DESCRIBE_LINE, cases::method_frames);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn evaluate_reads_a_reference_in_the_frame_that_the_editor_names() {
    variables_case(
        "Holder.cls",
        cases::IN_DESCRIBE_LINE,
        cases::evaluate_in_frames,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn evaluate_reads_names_items_fields_and_properties_and_opens_objects() {
    variables_case(
        cases::VALUES,
        cases::RUN_SUB1_LINE,
        cases::evaluate_references,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn evaluate_refuses_what_is_not_a_read() {
    variables_case(
        cases::VALUES,
        cases::RUN_SUB1_LINE,
        cases::evaluate_refusals,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn what_is_not_a_read_of_the_frame_is_refused_with_its_reason() {
    variables_case(
        cases::VALUES,
        cases::RUN_SUB1_LINE,
        cases::evaluate_not_sent,
    );
}

// A property with a getter that counts its runs: the AVM runs the getter at each read, so this
// is what shows that a hover reads nothing that runs code.
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_hover_or_a_watch_never_runs_the_getter_of_a_property() {
    program_case(
        cases::GETTER,
        cases::GETTER,
        cases::GETTER_LINE,
        cases::a_hover_runs_no_getter,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_handle_gives_its_attributes_and_no_method() {
    program_case(
        cases::GETTER,
        cases::GETTER,
        cases::GETTER_LINE,
        |dap: &mut Dap| {
            cases::a_handle_gives_no_method(dap);
            // An attribute is read: these are the values of the persistent procedure.
            let kind = cases::evaluate(dap, "hProc:TYPE");
            assert_eq!(cases::text(&kind, "result"), "\"PROCEDURE\"");
            let persistent = cases::evaluate(dap, "hProc:PERSISTENT");
            assert_eq!(cases::text(&persistent, "result"), "yes");
        },
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_method_frame_is_listed_once_for_each_stop() {
    program_case(
        cases::GETTER,
        "Counted.cls",
        cases::IN_PEEK_LINE,
        cases::a_method_frame_is_listed_once_for_each_stop,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_hover_before_the_view_is_refused_and_another_context_reads_a_procedure_frame() {
    variables_case(
        cases::VALUES,
        cases::RUN_SUB1_LINE,
        cases::a_hover_before_the_view_is_refused,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn nothing_lists_the_frame_of_a_method_but_the_view() {
    program_case(
        cases::GETTER,
        "Counted.cls",
        cases::IN_PEEK_LINE,
        cases::nothing_lists_the_frame_of_a_method_but_the_view,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_variable_is_set_to_a_constant_and_the_program_goes_on_with_it() {
    program_case(
        cases::SETVALS,
        cases::SETVALS,
        cases::SET_MAIN_LINE,
        cases::set_scalars,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_field_of_a_temp_table_and_an_item_of_an_array_are_set() {
    program_case(
        cases::SETVALS,
        cases::SETVALS,
        cases::SET_MAIN_LINE,
        cases::set_fields_and_items,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_parameter_a_local_and_a_variable_of_the_caller_are_set() {
    program_case(
        cases::SETVALS,
        cases::SETVALS,
        cases::SET_SUB_LINE,
        cases::set_parameters_and_caller_frames,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_property_of_an_object_is_never_assigned() {
    program_case(
        cases::SETVALS,
        cases::SETVALS,
        cases::SET_MAIN_LINE,
        cases::a_property_of_an_object_is_never_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_property_of_this_object_is_never_assigned() {
    program_case(
        cases::SETVALS,
        "Setter.cls",
        cases::SET_LOOK_LINE,
        cases::a_property_of_this_object_is_never_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_member_that_a_property_of_the_object_hides_is_set_by_its_plain_name() {
    program_case(
        cases::HIDE,
        "SetBase.cls",
        cases::HIDE_LINE,
        cases::a_member_that_a_property_of_the_object_hides_is_set_by_its_plain_name,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_member_is_read_by_its_plain_name_in_the_class_of_the_frame() {
    program_case(
        cases::READ_HIDE,
        "ReadBase.cls",
        cases::READ_HIDE_LINE,
        cases::a_member_is_read_by_its_plain_name_in_the_class_of_the_frame,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_member_that_a_local_shares_its_name_with_is_not_read() {
    program_case(
        cases::READ_SHADOW,
        "ReadShadow.cls",
        cases::READ_SHADOW_LINE,
        cases::a_member_that_a_local_shares_its_name_with_is_not_read,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_local_that_has_the_name_of_a_property_is_not_set() {
    program_case(
        cases::SETVALS,
        "Setter.cls",
        cases::SET_SHADOW_LINE,
        cases::a_local_that_has_the_name_of_a_property_is_not_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_name_that_two_rows_of_a_frame_share_is_not_set() {
    program_case(
        cases::SHARE_LOCAL,
        cases::SHARE_LOCAL,
        cases::SHARE_LOCAL_LINE,
        cases::a_name_that_two_rows_of_a_frame_share_is_not_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_parameter_that_has_the_name_of_a_variable_is_not_set() {
    program_case(
        cases::SHARE_PARAM,
        cases::SHARE_PARAM,
        cases::SHARE_PARAM_LINE,
        cases::a_parameter_that_has_the_name_of_a_variable_is_not_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_handle_opens_as_its_attributes() {
    program_case(
        cases::SETVALS,
        cases::SETVALS,
        cases::SET_MAIN_LINE,
        cases::handles_open_as_their_attributes,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_hover_over_an_array_property_runs_no_getter() {
    program_case(
        cases::GETTER,
        "Counted.cls",
        cases::IN_PEEK_LINE,
        cases::a_hover_over_an_array_property_runs_no_getter,
    );
}

// The breakpoint is in the include, line 1: the stop reports the include as the file of the line.
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn nothing_lists_a_method_that_stopped_in_an_include() {
    program_case(
        cases::INCLUDE,
        "incbody.i",
        1,
        cases::nothing_lists_a_method_that_stopped_in_an_include,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_watch_is_never_read_in_a_frame_where_its_name_is_a_property() {
    program_case(
        cases::SHARE,
        cases::SHARE,
        cases::SHARE_LINE,
        cases::a_watch_is_never_read_in_a_frame_where_its_name_is_a_property,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn the_watches_of_a_session_are_bounded() {
    variables_case(cases::VALUES, cases::RUN_SUB1_LINE, cases::watch_bound);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_database_buffer_shows_its_record() {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    // The line of `MESSAGE`, after the `FIND`.
    setup.stop_at(&mut dap, "dbbuf.p", "dbbuf.p", 5);
    let scopes = cases::scopes(&mut dap, 1);
    let buffers = cases::variables(&mut dap, cases::reference_of(&scopes, "Buffers"));
    let explicit = cases::named(&buffers, "bFile");
    assert!(
        cases::text(explicit, "value").starts_with("EXPLICIT (for"),
        "{explicit}"
    );
    let fields = cases::variables(&mut dap, cases::reference(explicit));
    assert_eq!(
        cases::text(cases::named(&fields, "_File-Name"), "value"),
        "\"_File\""
    );
    assert_eq!(
        cases::text(cases::named(&fields, "_File-Name"), "evaluateName"),
        "bFile._File-Name"
    );
    // A field with an extent is an array: `_Fil-misc1` has 8 items.
    let misc = cases::named(&fields, "_Fil-misc1");
    assert_eq!(cases::text(misc, "type"), "INTEGER[8]");
    assert_eq!(misc["indexedVariables"], 8);
    let items = cases::variables(&mut dap, cases::reference(misc));
    assert_eq!(items.len(), 8);
    let locals = cases::variables(&mut dap, cases::reference_of(&scopes, "Locals"));
    assert_eq!(
        cases::text(cases::named(&locals, "cName"), "value"),
        "\"_File\""
    );
    let value = cases::evaluate(&mut dap, "bFile._File-Name");
    assert_eq!(cases::text(&value, "result"), "\"_File\"");
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_long_value_is_read_whole_through_the_row_wrapping_and_shown_cut() {
    let setup = Setup::new();
    fs::write(
        setup.host.join("long.p"),
        "DEFINE VARIABLE cBig AS CHARACTER NO-UNDO.\ncBig = FILL(\"x\", 3000).\nMESSAGE \"long done\".\n",
    )
    .expect("a program");
    let mut dap = Dap::spawn();
    setup.stop_at(&mut dap, "long.p", "long.p", 3);
    let scopes = cases::scopes(&mut dap, 1);
    let locals = cases::variables(&mut dap, cases::reference_of(&scopes, "Locals"));
    let shown = cases::text(cases::named(&locals, "cBig"), "value");
    assert_eq!(shown.chars().count(), 1000 + 1, "the cut and its sign");
    assert!(shown.starts_with("\"xxx") && shown.ends_with('…'));
    dap.disconnect();
}

// ---- Include files, r-code and path maps ----

/// A launched session of `program`, run through a case of `common/include_cases.rs`.
fn include_case(program: &str, case: fn(&mut Dap, inc::Paths)) {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm(program)}));
    case(&mut dap, &|file| setup.avm(file));
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn one_breakpoint_in_an_include_stops_in_every_unit_that_expands_it() {
    include_case(
        inc::TWO_UNITS,
        inc::one_breakpoint_stops_in_every_unit_that_expands_the_include,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn stepping_goes_through_include_lines_and_back_to_the_unit() {
    include_case(
        inc::TWO_UNITS,
        inc::stepping_goes_through_include_lines_and_back,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_include_with_arguments_stops_in_its_own_file() {
    include_case(
        inc::ARGS,
        inc::an_include_with_arguments_stops_in_its_own_file,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn nested_includes_stop_in_their_own_files() {
    include_case(inc::NESTED, inc::nested_includes_stop_in_their_own_files);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_unplaced_line_of_an_include_is_not_given_to_a_repeated_entry() {
    include_case(
        inc::TWO_UNITS,
        inc::an_unplaced_line_is_not_given_to_a_repeated_entry,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_file_with_the_same_name_stops_and_the_adapter_says_so() {
    include_case(
        inc::SAME_NAME,
        inc::a_file_with_the_same_name_stops_and_the_adapter_says_so,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_comment_line_in_a_long_include_is_not_shown_as_set() {
    include_case(
        inc::LONG_INCLUDE,
        inc::a_comment_line_in_a_long_include_is_not_shown_as_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_include_with_another_extension_confirms_no_other_file() {
    include_case(
        inc::ODD_EXTENSION,
        inc::an_include_with_another_extension_confirms_no_other_file,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_comment_after_the_last_statement_of_an_include_is_never_shown_as_set() {
    include_case(
        inc::TRAILING_COMMENTS,
        inc::a_comment_after_the_last_statement_of_an_include_is_never_shown_as_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_moved_breakpoint_in_a_class_is_shown_where_it_stops() {
    include_case(
        inc::CLASS_MOVE,
        inc::a_moved_breakpoint_in_a_class_is_shown_where_it_stops,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_moved_breakpoint_in_a_window_file_is_shown_where_it_stops() {
    include_case(
        inc::WINDOW_MOVE,
        inc::a_moved_breakpoint_in_a_window_file_is_shown_where_it_stops,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_breakpoint_in_an_include_of_a_class_is_never_shown_as_set() {
    include_case(
        inc::CLASS_INCLUDE,
        inc::a_breakpoint_in_an_include_of_a_class_is_never_shown_as_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_include_of_a_class_named_like_a_procedure_file_is_never_shown_as_set() {
    include_case(
        inc::CLASS_R_INCLUDE,
        inc::a_breakpoint_in_an_include_of_a_class_is_never_shown_as_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_breakpoint_in_an_include_of_a_unit_with_another_extension_is_shown_as_set() {
    include_case(
        inc::OTHER_EXTENSION_UNIT,
        inc::a_breakpoint_in_an_include_of_a_unit_with_another_extension_is_shown_as_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_leading_comment_of_an_include_never_shows_another_line_as_set() {
    include_case(
        inc::LEADING_COMMENTS,
        inc::a_leading_comment_of_an_include_never_shows_another_line_as_set,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_moved_breakpoint_in_a_class_of_a_package_is_shown_where_it_stops() {
    include_case(
        inc::PACKAGE_CLASS_MOVE,
        inc::a_moved_breakpoint_in_a_class_of_a_package_is_shown_where_it_stops,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn an_include_on_another_propath_entry_is_debugged_when_root_is_cwd_with_a_slash() {
    let setup = Setup::new();
    let library_host = PathBuf::from(format!("{}-lib", setup.host.display()));
    let library_worker = format!("{}-lib", setup.worker);
    fs::create_dir(&library_host).expect("a directory");
    let include = library_host.join("lib.i");
    let _library = Library {
        dir: library_host.clone(),
        file: include.clone(),
    };
    fs::write(&include, "iCnt = iCnt + 7.\n").expect("an include");
    lines_file_in(
        &setup,
        "lib_a.p",
        "DEFINE VARIABLE iCnt AS INTEGER NO-UNDO.\n{lib.i}\niCnt = iCnt + 1.\n",
    );
    let mut arguments = setup.launch_arguments(json!({
        "program": setup.avm("lib_a.p"),
        "propath": [setup.worker, library_worker],
    }));
    arguments["root"] = json!(format!("{}/", setup.worker));
    let mut dap = Dap::spawn();
    setup.start_with(&mut dap, arguments);
    inc::an_include_on_another_propath_entry_stops_in_its_own_file(
        &mut dap,
        &format!("{library_worker}/lib.i"),
    );
    dap.disconnect();
}

fn lines_file_in(setup: &Setup, name: &str, text: &str) {
    fs::write(setup.host.join(name), text).expect("a program");
}

impl Setup {
    /// Compiles `rc_prog.p` with a debug list into `rc/`, in the AVM, with the command of the
    /// environment. The program is written by the test: `COMPILE` needs no more than the AVM.
    fn compile_rcode(&self) {
        self.compile("rc_prog.p", "rc", Some("rc/rc_prog.dbg"));
        assert!(self.host.join("rc/rc_prog.dbg").is_file());
    }

    /// Compiles `rc_nodbg.p` into `nodbg/` with no debug list.
    fn compile_rcode_without_debug_list(&self) {
        self.compile("rc_nodbg.p", "nodbg", None);
    }

    fn compile(&self, source: &str, into: &str, debug_list: Option<&str>) {
        let list = debug_list.map_or(String::new(), |file| {
            format!(" DEBUG-LIST VALUE(\"{}/{file}\")", self.worker)
        });
        let compile = format!(
            "PROPATH = \"{root},\" + PROPATH.\n\
             OS-CREATE-DIR VALUE(\"{root}/{into}\").\n\
             COMPILE VALUE(\"{root}/{source}\") SAVE INTO VALUE(\"{root}/{into}\"){list}.\n",
            root = self.worker
        );
        fs::write(self.host.join("compile_rc.p"), compile).expect("a program");
        let command: Vec<String> = self
            .command
            .iter()
            .map(|arg| {
                arg.replace("{program}", &self.avm("compile_rc.p"))
                    .replace("{root}", &self.worker)
            })
            .collect();
        let output = std::process::Command::new(&command[0])
            .args(&command[1..])
            .output()
            .expect("the AVM runs");
        let stem = source.trim_end_matches(".p");
        assert!(
            output.status.success() && self.host.join(format!("{into}/{stem}.r")).is_file(),
            "the compile failed: {}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn r_code_shows_its_source_and_confirms_its_breakpoint() {
    let setup = Setup::new();
    setup.compile_rcode();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("rc/rc_prog.r")}));
    inc::r_code_shows_its_source_and_confirms_its_breakpoint(&mut dap, &|file| setup.avm(file));
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn r_code_with_no_debug_list_sets_no_breakpoint_on_its_own_lines() {
    let setup = Setup::new();
    setup.compile_rcode_without_debug_list();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("nodbg/rc_nodbg.r")}));
    inc::r_code_with_no_debug_list_sets_no_breakpoint_on_its_own_lines(&mut dap, &|file| {
        setup.avm(file)
    });
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn r_code_with_no_source_says_so_in_the_source_answer() {
    let setup = Setup::new();
    setup.compile_rcode();
    let mut dap = Dap::spawn();
    // No PROPATH entry holds the source, and no breakpoint is in a file with its name.
    setup.start(
        &mut dap,
        json!({"program": setup.avm("rc/rc_prog.r"), "propath": []}),
    );
    inc::r_code_with_no_source_says_so_in_the_source_answer(&mut dap, &|file| setup.avm(file));
    dap.disconnect();
}

/// A link to the work directory, as the editor's own root, removed on drop.
struct EditorRoot {
    link: PathBuf,
}

impl EditorRoot {
    fn new(setup: &Setup) -> EditorRoot {
        let name = setup
            .host
            .file_name()
            .and_then(|name| name.to_str())
            .expect("a directory name");
        let link = setup.host.with_file_name(format!("{name}-editor"));
        #[cfg(unix)]
        std::os::unix::fs::symlink(&setup.host, &link).expect("a link");
        #[cfg(windows)]
        std::os::windows::fs::symlink_dir(&setup.host, &link).expect("a link");
        EditorRoot { link }
    }

    fn path(&self, file: &str) -> String {
        format!("{}/{file}", self.link.to_string_lossy())
    }
}

impl Drop for EditorRoot {
    fn drop(&mut self) {
        // A link to a directory is a file on Unix and a directory on Windows.
        let removed = match cfg!(windows) {
            true => fs::remove_dir(&self.link),
            false => fs::remove_file(&self.link),
        };
        if let Err(error) = removed {
            eprintln!("cannot remove {}: {error}", self.link.display());
        }
    }
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_path_map_with_another_editor_root_translates_breakpoints_frames_and_output() {
    let setup = Setup::new();
    let editor = EditorRoot::new(&setup);
    let map = json!([{
        "localRoot": editor.link.to_string_lossy(),
        "remoteRoot": setup.worker,
    }]);
    let mut dap = Dap::spawn();
    setup.start(
        &mut dap,
        json!({"program": editor.path(inc::TWO_UNITS), "pathMappings": map}),
    );
    // The include of two units, with every path as the editor writes it.
    inc::one_breakpoint_stops_in_every_unit_that_expands_the_include(&mut dap, &|file| {
        editor.path(file)
    });
    dap.disconnect();

    // The output of a program that does not compile names the file as the AVM does, and the
    // editor reads its own root.
    fs::write(
        setup.host.join("bad.p"),
        "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = = 1.\n",
    )
    .expect("a program");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    let response = dap.request(
        "launch",
        setup.launch_arguments(json!({"program": editor.path("bad.p"), "pathMappings": map})),
    );
    assert_eq!(response["success"], false, "{response}");
    dap.wait_for_output("stdout", "Could not understand line 2");
    let out = dap.output("stdout");
    let rule = setup.rule();
    assert!(
        rule.key(&out).contains(&rule.key(&editor.path("bad.p"))),
        "{out}"
    );
    assert!(
        !rule
            .key(&out)
            .contains(&rule.key(&format!("{}/bad.p", setup.worker))),
        "{out}"
    );
    dap.disconnect();
}

/// A directory beside the work directory, with one file in it. Both are removed on drop, by name.
struct Library {
    dir: PathBuf,
    file: PathBuf,
}

impl Drop for Library {
    fn drop(&mut self) {
        if let Err(error) = fs::remove_file(&self.file).and_then(|()| fs::remove_dir(&self.dir)) {
            eprintln!("cannot remove {}: {error}", self.dir.display());
        }
    }
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_frame_in_a_file_outside_the_path_map_has_a_reference_that_says_why() {
    let setup = Setup::new();
    let editor = EditorRoot::new(&setup);
    // `inc_b.p` is in a directory that no root of the map holds, and the PROPATH finds it there.
    let name = setup
        .host
        .file_name()
        .and_then(|n| n.to_str())
        .expect("a name");
    let dir = setup.host.with_file_name(format!("{name}-lib"));
    fs::create_dir(&dir).expect("a directory");
    let file = dir.join("inc_b.p");
    fs::rename(setup.host.join("inc_b.p"), &file).expect("a move");
    let _library = Library {
        dir: dir.clone(),
        file,
    };
    let worker_lib = format!("{}-lib", setup.worker);
    let arguments = setup.launch_arguments(json!({
        "program": editor.path("inc_a.p"),
        "pathMappings": [{"localRoot": editor.link.to_string_lossy(), "remoteRoot": setup.worker}],
        "propath": [setup.worker, worker_lib],
    }));
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    dap.set_breakpoints(&editor.path("inc_a.p"), &[4]);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    dap.step("stepIn");
    let body = dap.ok("stackTrace", json!({"threadId": 1}));
    let top = &body["stackFrames"][0];
    assert_eq!(top["name"], "inc_b.p", "{body}");
    assert!(top["source"].get("path").is_none(), "{top}");
    let reference = top["source"]["sourceReference"]
        .as_i64()
        .expect("a reference");
    let answer = dap.request("source", json!({"sourceReference": reference}));
    assert_eq!(answer["success"], false, "{answer}");
    let message = answer["message"].as_str().unwrap_or("");
    let rule = setup.rule();
    assert!(
        rule.key(message).contains(&rule.key("-lib/inc_b.p")) && message.contains("remoteRoot"),
        "{message}"
    );
    // The caller is a file of the editor.
    let caller = body["stackFrames"][1]["source"]["path"]
        .as_str()
        .unwrap_or("");
    assert!(same_file(caller, &editor.path("inc_a.p")), "{body}");
    dap.disconnect();
}

// ---- Conditions, hit counts and log messages ----
//
// The cases are those of `debug_rules_cli.rs`. A condition, a hit count or a log message never
// runs program code: the cases with a counting getter run here too, so that a read that ran the
// getter of a property shows in the count.

/// A launched session of `program`, run through a case of `common/rule_cases.rs`.
fn rule_case(program: &str, case: fn(&mut Dap, rules::Paths)) {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm(program)}));
    case(&mut dap, &|file| setup.avm(file));
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_condition_stops_only_where_it_holds() {
    rule_case(rules::PROGRAM, rules::a_condition_stops_only_where_it_holds);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_condition_reads_parameters_fields_items_and_decimals() {
    rule_case(
        rules::PROGRAM,
        rules::a_condition_reads_parameters_fields_items_and_decimals,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_hit_count_stops_on_the_hits_that_it_names() {
    rule_case(
        rules::PROGRAM,
        rules::a_hit_count_stops_on_the_hits_that_it_names,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_hit_count_counts_only_the_hits_that_pass_the_condition() {
    rule_case(
        rules::PROGRAM,
        rules::a_hit_count_counts_only_the_hits_that_pass_the_condition,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn the_unknown_value_in_a_condition() {
    rule_case(rules::PROGRAM, rules::the_unknown_value_in_a_condition);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_logpoint_writes_its_message_and_never_stops() {
    rule_case(
        rules::PROGRAM,
        rules::a_logpoint_writes_its_message_and_never_stops,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_condition_that_cannot_be_read_stops_and_says_why() {
    rule_case(
        rules::PROGRAM,
        rules::a_condition_that_cannot_be_read_stops_and_says_why,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_text_that_is_not_read_is_not_set() {
    rule_case(rules::PROGRAM, rules::a_text_that_is_not_read_is_not_set);
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_step_onto_a_breakpoint_with_a_rule_stops_and_counts_nothing() {
    rule_case(
        rules::PROGRAM,
        rules::a_step_onto_a_breakpoint_with_a_rule_stops_and_counts_nothing,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_logpoint_hit_during_a_step_writes_its_message_and_ends_the_step() {
    rule_case(
        rules::PROGRAM,
        rules::a_logpoint_hit_during_a_step_writes_its_message_and_ends_the_step,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_hit_count_in_rcode_skips_the_stop() {
    let setup = Setup::new();
    setup.compile_rcode();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("rc/rc_prog.r")}));
    inc::a_hit_count_in_rcode_skips_the_stop(&mut dap, &|file| setup.avm(file));
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_logpoint_in_rcode_writes_and_never_stops() {
    let setup = Setup::new();
    setup.compile_rcode();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("rc/rc_prog.r")}));
    inc::a_logpoint_in_rcode_writes_and_never_stops(&mut dap, &|file| setup.avm(file));
    dap.disconnect();
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_hit_count_goes_on_when_the_set_is_sent_again_and_restarts_when_the_rule_changes() {
    rule_case(
        rules::PROGRAM,
        rules::a_hit_count_goes_on_when_the_set_is_sent_again_and_restarts_when_the_rule_changes,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_condition_in_a_procedure_frame_runs_no_getter() {
    rule_case(
        rules::GETTER,
        rules::a_condition_in_a_procedure_frame_runs_no_getter,
    );
}

// The AVM names the title of such an include by the class, so its breakpoint is `Unclear`: the
// stop is shown with a note, and the count of the getter shows that nothing listed the frame.
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_rule_in_the_include_of_a_method_is_not_applied_and_runs_no_getter() {
    rule_case(
        rules::INCLUDE,
        rules::a_rule_in_the_include_of_a_method_is_not_applied_and_runs_no_getter,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_value_is_not_read_in_a_class_file() {
    rule_case(rules::GETTER, rules::a_value_is_not_read_in_a_class_file);
}

// What the adapter's own evaluation assumes of ABL, asked of ABL itself: the program stores the
// result of each comparison in a variable, and the case reads the variables at the last line. A
// difference between these values and `rules::eval` is a fact about the AVM that the fake cannot
// give.
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn the_comparisons_that_the_adapter_evaluates_are_those_of_abl() {
    rule_case(
        rules::SEMANTICS,
        rules::the_comparisons_that_the_adapter_evaluates_are_those_of_abl,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_local_variable_hides_the_variable_of_the_program() {
    rule_case(
        rules::SHADOW,
        rules::a_local_variable_hides_the_variable_of_the_program,
    );
}

#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_logpoint_in_an_include_that_one_unit_expands_writes_and_never_stops() {
    rule_case(
        "inc_args.p",
        rules::a_logpoint_in_an_include_that_one_unit_expands_writes_and_never_stops,
    );
}

/// The Variables view asks `GET-ARRAY` for an array of objects when the person opens it. This is
/// the experiment that shows whether that question runs the getter of a property of an item: the
/// first list of the method that follows must find the count at 0. The adapter never sends this
/// question for a condition (a type that is not read is refused first).
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn get_array_of_an_array_of_objects_runs_no_getter() {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    setup.start(&mut dap, json!({"program": setup.avm("objarr.p")}));
    dap.set_breakpoints(&setup.avm("objarr.p"), &[4]);
    dap.set_breakpoints(&setup.avm("Counted.cls"), &[19]);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    let scopes = cases::scopes(&mut dap, 1);
    let locals = cases::variables(&mut dap, cases::reference_of(&scopes, "Locals"));
    let array = cases::named(&locals, "oObjs");
    assert!(cases::reference(array) > 0, "{array}");
    let items = cases::variables(&mut dap, cases::reference(array));
    eprintln!("GET-ARRAY of oObjs: {items:?}");
    assert_eq!(items.len(), 2, "{items:?}");
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("stopped");
    assert_eq!(dap.frames()[0].0, "Counted:Peek");
    let first = cases::scopes(&mut dap, 1);
    let members = cases::variables(&mut dap, cases::reference_of(&first, "THIS-OBJECT"));
    assert_eq!(cases::text(cases::named(&members, "Runs"), "value"), "0");
    assert_eq!(cases::text(cases::named(&members, "Hits"), "value"), "1");
    dap.disconnect();
}

/// A session with another decimal point and group separator (`-numsep 46 -numdec 44`): what the
/// lists write for a number, and what the adapter makes of it. It reads the number as it is, or
/// says that it does not read it. It never gives another number.
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled: see the header"]
fn a_number_in_a_session_with_another_decimal_point_is_read_right_or_not_at_all() {
    let setup = Setup::new();
    let mut dap = Dap::spawn();
    let mut arguments = setup.launch_arguments(json!({"program": setup.avm("numfmt.p")}));
    let command = arguments["command"].as_array_mut().expect("a command");
    let at = command
        .iter()
        .position(|arg| arg.as_str().is_some_and(|name| name.ends_with("_progres")))
        .expect("the AVM executable");
    for (offset, extra) in ["-numsep", "46", "-numdec", "44"].into_iter().enumerate() {
        command.insert(at + 1 + offset, json!(extra));
    }
    setup.start_with(&mut dap, arguments);
    let file = setup.avm("numfmt.p");
    let message = "{dRate}|{dBig}|{iMid}|{iBig}";
    dap.set_breakpoints_with(
        &file,
        vec![
            rules::with(5, json!({"logMessage": message})),
            rules::point(6),
        ],
    );
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    let shown: Vec<String> = ["dRate", "dBig", "iMid", "iBig"]
        .iter()
        .map(|name| rules::value(&mut dap, name))
        .collect();
    eprintln!("the view shows {shown:?}");
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("exited");
    let logged: Vec<String> = dap
        .output_events("console")
        .iter()
        .filter(|body| body["line"] == 5)
        .map(|body| body["output"].as_str().unwrap_or("").trim_end().to_string())
        .collect();
    eprintln!("the message is {logged:?}");
    let right = "1234.5|1234567.25|1234|1234567";
    for written in &logged {
        for (got, wanted) in written.split('|').zip(right.split('|')) {
            assert!(
                got == wanted || got == "<not read>",
                "{got} is neither {wanted} nor not read: {written}"
            );
        }
    }
}

/// A launch with the agent of a PASOE instance: the AVM gets the PROPATH and the connections of the
/// agent, with a directory of the test in front. The program writes what the AVM sees (the PROPATH
/// and the number of connected databases) to a file, so the test compares it with what
/// `oxabl debug-adapter --read-pasoe` read from the same file. The instance is only read.
#[test]
#[ignore = "needs an OpenEdge AVM with debugging enabled and a PASOE instance: see the header"]
fn a_launch_with_the_agent_of_a_pasoe_instance_runs_with_its_propath_and_connections() {
    let instance = var("OXABL_OPENEDGE_PASOE_INSTANCE");
    let application = var("OXABL_OPENEDGE_PASOE_APPLICATION");
    let avm_instance = std::env::var("OXABL_OPENEDGE_PASOE_AVM_INSTANCE").ok();
    let variables: serde_json::Map<String, Value> =
        match std::env::var("OXABL_OPENEDGE_PASOE_VARIABLES") {
            Ok(text) => serde_json::from_str(&text)
                .expect("OXABL_OPENEDGE_PASOE_VARIABLES is a JSON object of texts"),
            Err(_) => serde_json::Map::new(),
        };
    let setup = Setup::new();
    let probe = setup.host.join("probe.txt");
    fs::write(
        setup.host.join("pasoe_probe.p"),
        format!(
            "OUTPUT TO VALUE(\"{}/probe.txt\").\nPUT UNFORMATTED PROPATH SKIP NUM-DBS SKIP.\n\
             OUTPUT CLOSE.\nMESSAGE \"probe done\".\n",
            setup.worker
        ),
    )
    .expect("a program");

    let mut read = std::process::Command::new(env!("CARGO_BIN_EXE_oxabl"));
    read.args([
        "debug-adapter",
        "--read-pasoe",
        &instance,
        "--application",
        &application,
    ]);
    if let Some(path) = &avm_instance {
        read.args(["--avm-instance", path]);
    }
    for (name, value) in &variables {
        let value = value
            .as_str()
            .expect("OXABL_OPENEDGE_PASOE_VARIABLES is a JSON object of texts");
        read.args(["--variable", &format!("{name}={value}")]);
    }
    let output = read.output().expect("oxabl runs");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let agent: Value = serde_json::from_slice(&output.stdout).expect("the agent as JSON");
    let propath: Vec<String> = agent["propath"]
        .as_array()
        .expect("a PROPATH")
        .iter()
        .map(|entry| entry.as_str().expect("a text").to_string())
        .collect();
    // A `-pf` file that this machine cannot read (it is in the container) hides its connections
    // from the reader. The count must then come from the person: with the reader's own count of 0
    // the test would pass when the agent's parameters are dropped.
    let unread = agent["parameterFiles"]
        .as_array()
        .expect("parameter files")
        .iter()
        .any(|file| file["readable"] == false);
    let databases = if unread {
        let count = std::env::var("OXABL_OPENEDGE_PASOE_DATABASES").unwrap_or_else(|_| {
            panic!(
                "the agent has a -pf file that this machine cannot read: set \
                 OXABL_OPENEDGE_PASOE_DATABASES to the number of databases it connects"
            )
        });
        count
            .trim()
            .parse::<usize>()
            .unwrap_or_else(|_| panic!("OXABL_OPENEDGE_PASOE_DATABASES is not a number: {count:?}"))
    } else {
        agent["connections"].as_array().expect("connections").len()
    };
    assert!(
        databases > 0,
        "the test needs an agent that connects a database"
    );

    let mut pasoe = json!({"instance": instance, "application": application});
    if let Some(path) = &avm_instance {
        pasoe["avmInstance"] = json!(path);
    }
    if !variables.is_empty() {
        pasoe["variables"] = Value::Object(variables);
    }
    // What a client shows the person: the launch goes on only with the files that were read.
    pasoe["expectSha256"] = agent["fileSha256"].clone();
    pasoe["expectParameterFiles"] = Value::Object(
        agent["parameterFiles"]
            .as_array()
            .expect("parameter files")
            .iter()
            .map(|file| {
                (
                    file["path"].as_str().expect("a path").to_string(),
                    file["sha256"].clone(),
                )
            })
            .collect(),
    );
    let mut arguments = setup.launch_arguments(json!({"program": setup.avm("pasoe_probe.p")}));
    // The environment's command may carry its own `-pf` file that connects databases. Then the
    // count of connected databases would be the same without the agent's parameters, and the test
    // could not fail. The connections must come from the agent alone.
    let mut kept = Vec::new();
    let mut words = arguments["command"]
        .as_array()
        .expect("a command")
        .iter()
        .map(|word| word.as_str().expect("a text").to_string());
    while let Some(word) = words.next() {
        if word == "-pf" {
            words.next();
        } else {
            kept.push(word);
        }
    }
    arguments["command"] = json!(kept);
    arguments["pasoe"] = pasoe;
    let mut dap = Dap::spawn();
    setup.start_with(&mut dap, arguments);
    let breakpoints = dap.set_breakpoints(&setup.avm("pasoe_probe.p"), &[4]);
    assert_eq!(breakpoints[0]["verified"], true, "{breakpoints}");
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames(), [frame("pasoe_probe.p", "pasoe_probe.p", 4)]);
    dap.ok("continue", json!({"threadId": 1}));
    dap.event("terminated");
    assert!(dap.output("stdout").contains("probe done"));
    assert!(dap.output("console").contains("the agent of"));
    dap.disconnect();

    let seen = fs::read_to_string(&probe).expect("the probe file");
    let mut lines = seen.lines();
    let avm_propath = lines.next().expect("the PROPATH");
    // The directory of the test comes first. The agent's entries follow in the agent's order. The
    // AVM puts libraries of its own after `$DLC/tty` and appends `$DLC` and `$DLC/bin`, so the
    // agent's entries are a subsequence of what it reports, not a prefix.
    // A Windows AVM writes its entries with `\`, so they are compared as paths.
    let seen_entries: Vec<&str> = avm_propath.split(',').collect();
    assert!(
        seen_entries
            .first()
            .is_some_and(|first| same_file(first, &setup.worker)),
        "{avm_propath}"
    );
    let mut rest = seen_entries[1..].iter();
    for entry in &propath {
        assert!(
            rest.any(|seen| same_file(seen, entry)),
            "{entry} is not in the order of the agent's PROPATH in {avm_propath}"
        );
    }
    assert_eq!(lines.next(), Some(databases.to_string().as_str()), "{seen}");
}
