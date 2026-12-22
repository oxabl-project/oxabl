//! `oxabl debug-adapter` with the agent of a PASOE instance (`docs/design/debugger.md`, "PASOE code
//! in a classic session"): a synthetic `openedge.properties` gives the PROPATH, the startup
//! parameters and the database connections that a launch passes to the AVM, with the sections
//! that inherit as the file shows them. The AVM is the fake, started through a shell that records
//! its arguments and its PROPATH.

use crate::common;

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use common::dap::{Dap, Project, copy_tree, frame};
use common::fake_avm;
use serde_json::{Value, json};
use tempfile::TempDir;

/// An instance directory with a synthetic `conf/openedge.properties`, a `-pf` file and the
/// programs of `tests/fixtures/debug` in `code`.
struct Instance {
    dir: TempDir,
}

const PROPERTIES: &str = "%% Update from a tool\n\
[AppServer]\n    applications=alpha,beta\n    collectMetrics=1\n\n\
[AppServer.SessMgr]\n    agentStartupParam=-T \"${catalina.base}/temp\" -db basedb -H basehost -S 1000\n    maxAgents=1\n\n\
[AppServer.Agent]\n    PROPATH=${CATALINA_BASE}/base_code,${CATALINA_BASE}/base_two\n    workDir=${CATALINA_BASE}/work\n\n\
[alpha]\n    sessionMgr=alpha\n    webApps=ROOT\n\n\
[AppServer.SessMgr.alpha]\n    agentStartupParam=-T \"/tmp/x y\" -pf {PF} -db direct -H directhost -S 2000 -U me -P secret\n\n\
[AppServer.Agent.alpha]\n    PROPATH=${CATALINA_BASE}/miss, ${CATALINA_BASE}/code ,/psc/dlc/tty\n\n\
[beta]\n    sessionMgr=shared\n\n\
[AppServer.SessMgr.shared]\n    maxAgents=2\n\n\
[AppServer.Agent.shared]\n    PROPATH=${CATALINA_BASE}/code\n\n\
[AppServer.Agent.beta]\n    PROPATH=/wrong\n\n\
[Odd]\n    stray words here\n";

const CONNECT_PF: &str = "# the connections\n-db fdm -H dbhost -S 61609\n\
-db other -H dbhost -S 63625 -1\n\n-s 50000\n-pf {NESTED}\n";

impl Instance {
    fn new() -> Instance {
        let dir = TempDir::new().expect("a temporary directory");
        fs::create_dir_all(dir.path().join("inst/conf")).expect("conf");
        fs::create_dir_all(dir.path().join("inst/code")).expect("code");
        let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/debug");
        copy_tree(&source, &dir.path().join("inst/code"));
        fs::write(
            dir.path().join("nested.pf"),
            "-db deep -H dh -S 7 -ld deeplog\n",
        )
        .expect("pf");
        let nested = dir.path().join("nested.pf").display().to_string();
        fs::write(
            dir.path().join("connect.pf"),
            CONNECT_PF.replace("{NESTED}", &nested),
        )
        .expect("pf");
        let instance = Instance { dir };
        instance.write(PROPERTIES);
        instance
    }

    fn root(&self) -> PathBuf {
        self.dir.path().join("inst")
    }

    fn path(&self, name: &str) -> String {
        self.dir.path().join(name).display().to_string()
    }

    fn write(&self, template: &str) {
        let text = template.replace("{PF}", &self.path("connect.pf"));
        fs::write(self.root().join("conf/openedge.properties"), text).expect("properties");
    }

    /// The properties with `from` replaced by `to`; the text must hold `from`.
    fn change(&self, from: &str, to: &str) {
        assert!(PROPERTIES.contains(from), "{from}");
        self.write(&PROPERTIES.replace(from, to));
    }

    /// Every file of the instance and its content, for a check that nothing changed.
    fn snapshot(&self) -> Vec<(String, String)> {
        let mut files = Vec::new();
        collect(self.dir.path(), self.dir.path(), &mut files);
        files.sort();
        files
    }
}

fn collect(root: &Path, dir: &Path, files: &mut Vec<(String, String)>) {
    for entry in fs::read_dir(dir).expect("a directory") {
        let path = entry.expect("an entry").path();
        if path.is_dir() {
            collect(root, &path, files);
        } else {
            let name = path
                .strip_prefix(root)
                .expect("below")
                .display()
                .to_string();
            files.push((
                name,
                String::from_utf8_lossy(&fs::read(&path).expect("a file")).into_owned(),
            ));
        }
    }
}

struct Read {
    ok: bool,
    json: Value,
    stderr: String,
}

fn read_pasoe(instance: &Instance, application: &str, more: &[&str]) -> Read {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["debug-adapter", "--read-pasoe"])
        .arg(instance.root())
        .args(["--application", application])
        .args(more)
        .output()
        .expect("oxabl runs");
    let stdout = String::from_utf8_lossy(&output.stdout);
    Read {
        ok: output.status.success(),
        json: serde_json::from_str(&stdout).unwrap_or(Value::Null),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

fn strings(value: &Value) -> Vec<String> {
    value
        .as_array()
        .expect("a list")
        .iter()
        .map(|item| item.as_str().expect("a string").to_string())
        .collect()
}

fn names(value: &Value) -> Vec<String> {
    value
        .as_array()
        .expect("a list")
        .iter()
        .map(|item| item["name"].as_str().expect("a name").to_string())
        .collect()
}

#[test]
fn an_application_with_its_own_sections_gives_its_propath_startup_parameters_and_connections() {
    let instance = Instance::new();
    let read = read_pasoe(&instance, "alpha", &[]);
    assert!(read.ok, "{}", read.stderr);
    let root = instance.root().display().to_string();
    assert_eq!(read.json["application"], "alpha");
    assert_eq!(read.json["sessionManager"], "alpha");
    assert_eq!(
        strings(&read.json["propath"]),
        [
            format!("{root}/miss"),
            format!("{root}/code"),
            "/psc/dlc/tty".to_string()
        ]
    );
    assert!(
        read.json["propathFrom"]
            .as_str()
            .unwrap()
            .contains("[AppServer.Agent.alpha] line")
    );
    let pf = instance.path("connect.pf");
    assert_eq!(
        strings(&read.json["startupParameters"]),
        [
            "-T",
            "/tmp/x y",
            "-pf",
            &pf,
            "-db",
            "direct",
            "-H",
            "directhost",
            "-S",
            "2000",
            "-U",
            "me",
            "-P",
            "****"
        ]
    );
    let connections: Vec<String> = read.json["connections"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| {
            format!(
                "{} <- {}",
                c["text"].as_str().unwrap(),
                c["source"].as_str().unwrap()
            )
        })
        .collect();
    let nested = instance.path("nested.pf");
    assert_eq!(
        connections,
        [
            format!("-db fdm -H dbhost -S 61609 <- {pf}"),
            format!("-db other -H dbhost -S 63625 -1 <- {pf}"),
            format!("-db deep -H dh -S 7 -ld deeplog <- {nested}"),
            "-db direct -H directhost -S 2000 <- agentStartupParam".to_string(),
        ]
    );
    let files: Vec<String> = read.json["parameterFiles"]
        .as_array()
        .unwrap()
        .iter()
        .map(|f| format!("{} {}", f["path"].as_str().unwrap(), f["readable"]))
        .collect();
    assert_eq!(files, [format!("{pf} true"), format!("{nested} true")]);
    assert_eq!(
        names(&read.json["sections"]),
        [
            "AppServer",
            "AppServer.SessMgr",
            "AppServer.Agent",
            "alpha",
            "AppServer.SessMgr.alpha",
            "AppServer.Agent.alpha"
        ]
    );
    // The line that no rule reads is named, outside the sections that are read.
    assert!(
        read.json["notes"][0]
            .as_str()
            .unwrap()
            .contains("stray words here")
    );
    assert!(!String::from_utf8_lossy(&serde_json::to_vec(&read.json).unwrap()).contains("secret"));
}

#[test]
fn a_session_manager_of_the_application_picks_the_agent_section_and_a_missing_key_is_inherited() {
    let instance = Instance::new();
    let read = read_pasoe(&instance, "beta", &[]);
    assert!(read.ok, "{}", read.stderr);
    let root = instance.root().display().to_string();
    assert_eq!(read.json["sessionManager"], "shared");
    // [AppServer.Agent.shared] sets the PROPATH; [AppServer.Agent.beta] is not the agent's.
    assert_eq!(strings(&read.json["propath"]), [format!("{root}/code")]);
    // [AppServer.SessMgr.shared] has no agentStartupParam, so the parent's holds.
    assert_eq!(
        strings(&read.json["startupParameters"]),
        [
            "-T",
            &format!("{root}/temp"),
            "-db",
            "basedb",
            "-H",
            "basehost",
            "-S",
            "1000"
        ]
    );
    assert!(
        read.json["startupFrom"]
            .as_str()
            .unwrap()
            .starts_with("[AppServer.SessMgr] line")
    );
    assert!(!names(&read.json["sections"]).contains(&"AppServer.Agent.beta".to_string()));
    assert_eq!(read.json["workDir"], "${CATALINA_BASE}/work");
}

#[test]
fn the_instance_directory_as_the_avm_sees_it_is_what_catalina_base_means() {
    let instance = Instance::new();
    let read = read_pasoe(&instance, "alpha", &["--avm-instance", "/psc/wrk/inst"]);
    assert!(read.ok, "{}", read.stderr);
    assert_eq!(read.json["propath"][0], "/psc/wrk/inst/miss");
    assert_eq!(read.json["variables"][0]["name"], "CATALINA_BASE");
    assert_eq!(read.json["variables"][0]["value"], "/psc/wrk/inst");
    assert_eq!(read.json["variables"][0]["from"], "instance");
}

// Each case changes the file in one place. The reader fails and says why: it names the line,
// the key, the variable or the word, and it never reads a value that it does not understand.
#[test]
fn what_the_reader_does_not_understand_is_named_and_stops_the_read() {
    let agent = "PROPATH=${CATALINA_BASE}/miss, ${CATALINA_BASE}/code ,/psc/dlc/tty";
    let startup = "-T \"/tmp/x y\" -pf {PF}";
    let cases: [(&str, &str, &str); 20] = [
        ("an unknown variable", agent, "PROPATH=${DLC}/tty"),
        ("a key in another case", agent, "PROPATH=/a\n    Propath=/b"),
        (
            "a line that is not a key",
            agent,
            "PROPATH=/a\n    not a key",
        ),
        ("a continued value", agent, "PROPATH=/a,\\"),
        ("a repeated key", agent, "PROPATH=/a\n    PROPATH=/b"),
        (
            "a repeated section",
            "[beta]",
            "[AppServer.Agent.alpha]\n    PROPATH=/z\n[beta]",
        ),
        ("a word the launch sets", startup, "-T /tmp/x -p other.p"),
        ("an open quote", startup, "-T \"/tmp/x"),
        ("an empty entry", agent, "PROPATH=/a,,/b"),
        (
            "a word the launch sets in a file",
            startup,
            "-pf {PF} -pf {BAD}",
        ),
        (
            "an unknown application",
            "applications=alpha,beta",
            "applications=gamma",
        ),
        (
            "a section in another case",
            "[AppServer.Agent.alpha]",
            "[AppServer.Agent.ALPHA]",
        ),
        (
            "a session manager with no section",
            "[alpha]\n    sessionMgr=alpha",
            "[alpha]\n    sessionMgr=nosuch",
        ),
        (
            "a default session manager that leaves out the sections of the application",
            "[alpha]\n    sessionMgr=alpha\n",
            "[alpha]\n",
        ),
        ("a registry reference", agent, "PROPATH=@{Startup\\DLC}/tty"),
        (
            "a header that is not closed",
            "[AppServer.Agent.alpha]",
            "[AppServer.Agent.alpha",
        ),
        (
            "a PROPATH in the parent of the sections",
            "collectMetrics=1",
            "collectMetrics=1\n    PROPATH=/x",
        ),
        (
            "a startup parameter in the parent of the sections",
            "collectMetrics=1",
            "collectMetrics=1\n    agentStartupParam=-T /x",
        ),
        (
            "a header that is not closed before the first section",
            "%% Update from a tool\n",
            "[AppServer\n",
        ),
        (
            "a quote in a comment of a parameter file",
            "-pf {PF}",
            "-pf {QUOTED}",
        ),
    ];
    let expected = [
        "${DLC}",
        "Propath",
        "not a key",
        "not understood",
        "PROPATH is in",
        "twice",
        "hold -p ",
        "quote",
        "does not guess what the agent reads",
        "hold -param (in",
        "not in applications=gamma",
        "[AppServer.Agent.ALPHA]",
        "sessionMgr=nosuch",
        "instance name (inst)",
        "@{",
        "not understood: [AppServer.Agent.alpha",
        "PROPATH in [AppServer]",
        "agentStartupParam in [AppServer]",
        "not understood: [AppServer",
        "quotes",
    ];
    for ((why, from, to), needle) in cases.iter().zip(expected) {
        let instance = Instance::new();
        fs::write(instance.path("bad.pf"), "-db x -H h -S 1\n-param oops\n").expect("pf");
        fs::write(instance.path("quoted.pf"), "-db x -H h -S 1 -P \"a#b\"\n").expect("pf");
        let to = to
            .replace("{BAD}", &instance.path("bad.pf"))
            .replace("{QUOTED}", &instance.path("quoted.pf"));
        instance.change(from, &to);
        let read = read_pasoe(&instance, "alpha", &[]);
        assert!(!read.ok, "{why}: the read passed: {}", read.json);
        assert!(read.stderr.contains(needle), "{why}: {}", read.stderr);
    }
}

#[test]
fn a_variable_that_the_file_needs_comes_from_the_launch_and_a_missing_file_is_named() {
    let instance = Instance::new();
    instance.change("/psc/dlc/tty", "${DLC}/tty");
    let read = read_pasoe(&instance, "alpha", &["--variable", "DLC=/opt/dlc"]);
    assert!(read.ok, "{}", read.stderr);
    assert_eq!(read.json["propath"][2], "/opt/dlc/tty");
    let from_launch = read.json["variables"]
        .as_array()
        .unwrap()
        .iter()
        .any(|v| v["name"] == "DLC" && v["from"] == "launch");
    assert!(from_launch, "{}", read.json["variables"]);

    fs::remove_file(instance.root().join("conf/openedge.properties")).expect("remove");
    let read = read_pasoe(&instance, "alpha", &[]);
    assert!(!read.ok);
    assert!(read.stderr.contains("cannot read"), "{}", read.stderr);
}

/// The launch arguments of the fake AVM behind a shell that records what it is given.
fn launch_arguments(project: &Project, pasoe: Value) -> Value {
    let log = project.path("avm");
    let script = "printf '%s\\n' \"$@\" > \"$0.argv\"; printf '%s' \"$PROPATH\" > \"$0.propath\"; exec \"$@\"";
    json!({
        "command": ["sh", "-c", script, log, fake_avm().to_string_lossy(), "-p", "{wrapper}"],
        "program": "main.p",
        "cwd": project.dir.path().to_string_lossy(),
        "propath": [project.dir.path().join("front").to_string_lossy()],
        "pasoe": pasoe,
        "wrapperPath": project.path("oxabl_debug_wrapper.p"),
        "startTimeoutSeconds": 20,
    })
}

#[test]
fn a_launch_runs_the_avm_with_the_agents_propath_and_parameters_and_changes_nothing() {
    let project = Project::new();
    let instance = Instance::new();
    // `main.p` is on the PROPATH of the agent only: its stop proves that the PROPATH reached the AVM.
    fs::remove_file(project.dir.path().join("main.p")).expect("remove");
    let before = instance.snapshot();
    // The hash that the person was shown: the launch reads the same file, so it goes on.
    let shown = read_pasoe(&instance, "alpha", &[]);
    let sha256 = shown.json["fileSha256"].as_str().expect("a hash");
    assert_eq!(sha256.len(), 64, "{sha256}");
    let pasoe = json!({
        "instance": instance.root().to_string_lossy(),
        "application": "alpha",
        "expectSha256": sha256,
    });
    let mut arguments = launch_arguments(&project, pasoe);
    // A command that connects a database too: the console says that its connection comes first.
    arguments["command"]
        .as_array_mut()
        .expect("a command")
        .extend([json!("-pf"), json!("none.pf")]);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    let main = instance.root().join("code/main.p").display().to_string();
    let breakpoints = dap.set_breakpoints(&main, &[16]);
    assert_eq!(breakpoints[0]["verified"], true, "{breakpoints}");
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames(), [frame("main.p", "main.p", 16)]);
    // The editor is told what was read, and the password is not in it.
    let told = dap.output("console");
    assert!(told.contains("the agent of alpha"), "{told}");
    assert!(
        told.contains("4 database connections found, 0 -pf files not read here"),
        "{told}"
    );
    assert!(!told.contains("secret"), "{told}");
    assert!(told.contains("the command's connection wins"), "{told}");

    let log = project.path("avm");
    let pf_path = instance.path("connect.pf");
    let root = instance.root().display().to_string();
    let propath = fs::read_to_string(format!("{log}.propath")).expect("the PROPATH");
    let front = project.dir.path().join("front").display().to_string();
    assert_eq!(
        propath,
        format!("{front},{root}/miss,{root}/code,/psc/dlc/tty")
    );
    let argv: Vec<String> = fs::read_to_string(format!("{log}.argv"))
        .expect("the arguments")
        .lines()
        .map(str::to_string)
        .collect();
    let at = |word: &str| {
        argv.iter()
            .position(|arg| arg == word)
            .unwrap_or_else(|| panic!("{word} in {argv:?}"))
    };
    // The startup parameters are exactly the agent's words (a quoted word stays one word), after
    // the command and before the debugger's own words.
    let wrapper_at = at("-p") + 1;
    let command_end = wrapper_at + 1 + 2; // the words that the test's command adds: -pf none.pf
    assert_eq!(argv[command_end - 2..command_end], ["-pf", "none.pf"]);
    let expected = [
        "-T",
        "/tmp/x y",
        "-pf",
        &pf_path,
        "-db",
        "direct",
        "-H",
        "directhost",
        "-S",
        "2000",
        "-U",
        "me",
        "-P",
        "secret",
    ];
    assert_eq!(
        argv[command_end..command_end + expected.len()],
        expected,
        "{argv:?}"
    );
    // The last `-p` is the wrapper again: a `-p` in a `-pf` file that nobody read cannot win.
    let wrapper = argv[wrapper_at].clone();
    let mut tail = &argv[command_end + expected.len()..];
    // A Windows AVM ignores the PROPATH variable: it gets the PROPATH from an ini file beside the
    // wrapper, named before it. The program is only on the agent's PROPATH, so the stop above
    // shows that the file reached the AVM.
    if cfg!(windows) {
        let ini = format!("{wrapper}.ini");
        assert_eq!(tail[..4], ["-basekey", "INI", "-ininame", &ini], "{argv:?}");
        tail = &tail[4..];
    }
    assert_eq!(tail[..2], ["-p".to_string(), wrapper], "{argv:?}");
    assert_eq!(tail[2], "-debugReady", "{argv:?}");
    assert_eq!(tail[4], "-param", "{argv:?}");
    assert_eq!(tail.len(), 6, "{argv:?}");
    dap.disconnect();
    assert_eq!(before, instance.snapshot(), "the instance was changed");
}

#[test]
fn a_method_of_a_class_on_the_agents_propath_is_launched() {
    let project = Project::new();
    let instance = Instance::new();
    fs::remove_dir_all(project.dir.path().join("calls")).expect("remove");
    let pasoe = json!({"instance": instance.root().to_string_lossy(), "application": "alpha"});
    let mut arguments = launch_arguments(&project, pasoe);
    arguments["program"] = json!("calls/Calc.cls");
    arguments["method"] = json!("Stat");
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    let class = instance.root().join("code/calls/Calc.cls");
    dap.set_breakpoints(&class.display().to_string(), &[9]);
    dap.ok("configurationDone", Value::Null);
    assert_eq!(dap.event("stopped")["reason"], "breakpoint");
    assert_eq!(dap.frames(), [frame("calls.Calc:Stat", "Calc.cls", 9)]);
    dap.disconnect();
}

#[test]
fn a_launch_that_names_an_agent_that_cannot_be_read_starts_no_avm() {
    let project = Project::new();
    let instance = Instance::new();
    let cases = [
        (
            json!({"instance": instance.root().to_string_lossy(), "application": "gamma"}),
            "gamma",
        ),
        (
            json!({"instance": instance.path("nowhere"), "application": "alpha"}),
            "cannot read",
        ),
        (
            json!({"instance": instance.root().to_string_lossy(), "application": "alpha", "paths": 1}),
            "pasoe",
        ),
        (
            json!({
                "instance": instance.root().to_string_lossy(),
                "application": "alpha",
                "expectSha256": "0".repeat(64),
            }),
            "not the file that was shown",
        ),
    ];
    for (pasoe, needle) in cases {
        let arguments = launch_arguments(&project, pasoe);
        let mut dap = Dap::spawn();
        dap.ok("initialize", json!({"adapterID": "oxabl"}));
        let response = dap.request("launch", arguments);
        assert_eq!(response["success"], false, "{response}");
        let message = response["message"].as_str().unwrap_or("");
        assert!(message.contains(needle), "{message}");
        assert!(
            !Path::new(&format!("{}.argv", project.path("avm"))).exists(),
            "an AVM was started"
        );
    }
}

#[test]
fn a_file_that_changed_after_the_question_stops_the_launch_and_a_shell_character_stops_ssh() {
    let project = Project::new();
    let instance = Instance::new();
    let sha256 = read_pasoe(&instance, "alpha", &[]).json["fileSha256"]
        .as_str()
        .expect("a hash")
        .to_string();
    // The question was answered for this text; the file is now another one.
    instance.change("/psc/dlc/tty", "/psc/dlc/tty,/added");
    let pasoe = json!({
        "instance": instance.root().to_string_lossy(),
        "application": "alpha",
        "expectSha256": sha256,
    });
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let response = dap.request("launch", launch_arguments(&project, pasoe));
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(message.contains("changed after the question"), "{message}");
    assert!(!Path::new(&format!("{}.argv", project.path("avm"))).exists());

    // `ssh` hands its words to a shell: the agent's quoted word with a space is refused, and
    // no process starts.
    let pasoe = json!({"instance": instance.root().to_string_lossy(), "application": "alpha"});
    let mut arguments = launch_arguments(&project, pasoe);
    arguments["command"] = json!(["ssh", "host", "{wrapper}"]);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let response = dap.request("launch", arguments);
    assert_eq!(response["success"], false, "{response}");
    let message = response["message"].as_str().unwrap_or("");
    assert!(
        message.contains("ssh") && message.contains("/tmp/x y"),
        "{message}"
    );
}

// The `-pf` files of the agent as a client shows them to the person: the hash of each that was
// read and `null` for each that was not.
fn shown_parameter_files(instance: &Instance) -> serde_json::Map<String, Value> {
    let read = read_pasoe(instance, "alpha", &[]);
    assert!(read.ok, "{}", read.stderr);
    read.json["parameterFiles"]
        .as_array()
        .expect("a list")
        .iter()
        .map(|file| {
            let path = file["path"].as_str().expect("a path").to_string();
            (path, file["sha256"].clone())
        })
        .collect()
}

fn refused_launch(project: &Project, instance: &Instance, expected: Value) -> String {
    let pasoe = json!({
        "instance": instance.root().to_string_lossy(),
        "application": "alpha",
        "expectParameterFiles": expected,
    });
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let response = dap.request("launch", launch_arguments(project, pasoe));
    assert_eq!(response["success"], false, "{response}");
    assert!(
        !Path::new(&format!("{}.argv", project.path("avm"))).exists(),
        "an AVM was started"
    );
    response["message"].as_str().unwrap_or("").to_string()
}

#[test]
fn a_parameter_file_that_is_not_the_one_that_was_shown_stops_the_launch() {
    let project = Project::new();
    let instance = Instance::new();
    let shown = shown_parameter_files(&instance);
    assert!(shown.len() >= 2, "{shown:?}");
    assert!(shown.values().all(Value::is_string), "{shown:?}");

    // The files are the ones that were shown: the launch goes on.
    let pasoe = json!({
        "instance": instance.root().to_string_lossy(),
        "application": "alpha",
        "expectParameterFiles": shown,
    });
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", launch_arguments(&project, pasoe));
    dap.disconnect();
    fs::remove_file(format!("{}.argv", project.path("avm"))).expect("the first launch ran");

    // A file with another hash.
    fs::write(instance.path("nested.pf"), "-db deep -H other -S 8\n").expect("change");
    let message = refused_launch(&project, &instance, json!(shown));
    assert!(
        message.contains("nested.pf") && message.contains("is not the file that was shown"),
        "{message}"
    );
    fs::write(
        instance.path("nested.pf"),
        "-db deep -H dh -S 7 -ld deeplog\n",
    )
    .expect("restore");

    // A file that was shown as read and cannot be read now.
    fs::remove_file(instance.path("nested.pf")).expect("remove");
    let message = refused_launch(&project, &instance, json!(shown));
    assert!(
        message.contains("shown as read and cannot be read now"),
        "{message}"
    );
    fs::write(
        instance.path("nested.pf"),
        "-db deep -H dh -S 7 -ld deeplog\n",
    )
    .expect("restore");

    // A file that was shown as not read and is read now.
    let mut unread = shown.clone();
    unread.insert(instance.path("nested.pf"), Value::Null);
    let message = refused_launch(&project, &instance, json!(unread));
    assert!(
        message.contains("shown as not read and is read now"),
        "{message}"
    );

    // A file that the agent names and the person was not shown, and one that was shown and the
    // agent no longer names.
    let mut fewer = shown.clone();
    fewer.remove(&instance.path("nested.pf"));
    let message = refused_launch(&project, &instance, json!(fewer));
    assert!(
        message.contains("nested.pf") && message.contains("was not shown for approval"),
        "{message}"
    );
    let mut more = shown.clone();
    more.insert("/not/named.pf".to_string(), Value::Null);
    let message = refused_launch(&project, &instance, json!(more));
    assert!(
        message.contains("/not/named.pf") && message.contains("does not name it now"),
        "{message}"
    );
}

#[test]
fn a_launch_says_what_the_words_around_the_agents_can_do() {
    let project = Project::new();
    let instance = Instance::new();
    fs::remove_file(project.dir.path().join("main.p")).expect("remove");
    // A `-pf` of the agent that this machine cannot read, a command with a user and a PROSTARTUP.
    instance.change("-pf {PF} -db direct", "-pf /nowhere/agent.pf -db direct");
    let pasoe = json!({"instance": instance.root().to_string_lossy(), "application": "alpha"});
    let mut arguments = launch_arguments(&project, pasoe);
    arguments["command"]
        .as_array_mut()
        .expect("a command")
        .extend([json!("-U"), json!("me")]);
    arguments["env"] = json!({"PROSTARTUP": "/some/start.pf"});
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    let main = instance.root().join("code/main.p").display().to_string();
    dap.set_breakpoints(&main, &[16]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    let told = dap.output("console");
    assert!(told.contains("1 -pf files not read here"), "{told}");
    assert!(told.contains("PROSTARTUP or --env-file words"), "{told}");
    assert!(told.contains("-U or -P words"), "{told}");
    assert!(
        told.contains("A -p in it cannot change the program"),
        "{told}"
    );
    assert!(
        !told.contains("the debugger would not stop"),
        "the text must say only what is still true: {told}"
    );
    // The words of the command that stay in front of the agent's: -U me is one of them.
    assert!(
        told.contains("stay in front of the agent's words")
            && told.contains("apply to the agent's first database")
            && told.contains("-U me"),
        "{told}"
    );
    dap.disconnect();
}

#[test]
fn a_launch_with_no_agent_ends_the_arguments_with_the_wrapper_the_port_and_the_target() {
    let project = Project::new();
    let mut arguments = launch_arguments(&project, Value::Null);
    arguments
        .as_object_mut()
        .expect("an object")
        .remove("pasoe");
    // A `-pf` of the command can hold a `-p`: the last `-p` must still be the wrapper.
    arguments["command"]
        .as_array_mut()
        .expect("a command")
        .extend([json!("-pf"), json!("none.pf")]);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    let main = project.path("main.p");
    dap.set_breakpoints(&main, &[1]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    let argv: Vec<String> = fs::read_to_string(project.path("avm.argv"))
        .expect("the arguments")
        .lines()
        .map(str::to_string)
        .collect();
    let tail = &argv[argv.len() - 6..];
    assert_eq!(tail[0], "-p", "{argv:?}");
    assert_eq!(tail[1], project.path("oxabl_debug_wrapper.p"), "{argv:?}");
    assert_eq!(tail[2], "-debugReady", "{argv:?}");
    assert_eq!(tail[4], "-param", "{argv:?}");
    assert_eq!(tail[5], "main.p", "{argv:?}");
    let pf_at = argv.iter().position(|word| word == "-pf").expect("-pf");
    assert!(pf_at < argv.len() - 6, "{argv:?}");
    dap.disconnect();
}

// A stand-in for `docker exec`: it takes the options of `exec`, drops the container name and runs
// the rest, so a command that starts with it has the shape of a container command.
#[cfg(unix)]
fn fake_docker(project: &Project) -> String {
    use std::os::unix::fs::PermissionsExt;
    let dir = project.dir.path().join("bin");
    fs::create_dir_all(&dir).expect("bin");
    let script = dir.join("docker");
    fs::write(
        &script,
        "#!/bin/sh\nshift\nwhile :; do case $1 in -i|-t) shift;; -u|-w|-e) shift 2;; *) break;; esac; done\nshift\nexec \"$@\"\n",
    )
    .expect("script");
    fs::set_permissions(&script, fs::Permissions::from_mode(0o755)).expect("mode");
    script.to_string_lossy().into_owned()
}

#[test]
#[cfg(unix)]
fn the_words_of_a_container_command_before_its_name_are_not_listed_and_a_value_less_prostartup_is_told()
 {
    let project = Project::new();
    let instance = Instance::new();
    fs::remove_file(project.dir.path().join("main.p")).expect("remove");
    let mut arguments = launch_arguments(
        &project,
        json!({"instance": instance.root().to_string_lossy(), "application": "alpha"}),
    );
    // `-e PROSTARTUP` has no value: the container takes the one of this machine.
    arguments["command"] = json!([
        fake_docker(&project),
        "exec",
        "-i",
        "-u",
        "root",
        "-e",
        "PROSTARTUP",
        "box",
        fake_avm().to_string_lossy(),
        "-b",
        "-p",
        "{wrapper}"
    ]);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    let main = instance.root().join("code/main.p").display().to_string();
    dap.set_breakpoints(&main, &[16]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    let told = dap.output("console");
    assert!(told.contains("PROSTARTUP or --env-file words"), "{told}");
    assert!(
        told.contains("apply to the agent's first database (the AVM gives an option that comes before a -db to that connection): -b\n"),
        "{told}"
    );
    for text in ["-u root", "-i box", "-e PROSTARTUP"] {
        assert!(!told.contains(text), "{text}: {told}");
    }
    dap.disconnect();
}

#[test]
fn a_launch_with_a_file_of_variables_in_its_command_is_told_that_it_may_set_prostartup() {
    let project = Project::new();
    let instance = Instance::new();
    fs::remove_file(project.dir.path().join("main.p")).expect("remove");
    let mut arguments = launch_arguments(
        &project,
        json!({"instance": instance.root().to_string_lossy(), "application": "alpha"}),
    );
    // The script ignores the option; only the adapter's warning is under test.
    arguments["command"] = json!([
        "sh",
        "-c",
        "exec \"$@\"",
        "sh",
        fake_avm().to_string_lossy(),
        "--env-file=/nowhere/vars",
        "-p",
        "{wrapper}"
    ]);
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    let main = instance.root().join("code/main.p").display().to_string();
    dap.set_breakpoints(&main, &[16]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    let told = dap.output("console");
    assert!(told.contains("PROSTARTUP or --env-file words"), "{told}");
    dap.disconnect();
}

#[test]
fn a_launch_with_no_command_words_around_the_agents_has_no_warning() {
    let project = Project::new();
    let instance = Instance::new();
    fs::remove_file(project.dir.path().join("main.p")).expect("remove");
    let pasoe = json!({"instance": instance.root().to_string_lossy(), "application": "alpha"});
    let mut dap = Dap::spawn();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", launch_arguments(&project, pasoe));
    dap.event("initialized");
    let main = instance.root().join("code/main.p").display().to_string();
    dap.set_breakpoints(&main, &[16]);
    dap.ok("configurationDone", Value::Null);
    dap.event("stopped");
    let told = dap.output("console");
    assert!(told.contains("0 -pf files not read here"), "{told}");
    for text in ["PROSTARTUP", "-U or -P", "a -p in it", "command also has"] {
        assert!(!told.contains(text), "{text}: {told}");
    }
    dap.disconnect();
}

#[test]
fn a_file_with_a_byte_order_mark_and_comments_in_a_parameter_file_is_read() {
    let instance = Instance::new();
    let text = fs::read_to_string(instance.root().join("conf/openedge.properties")).expect("read");
    fs::write(
        instance.root().join("conf/openedge.properties"),
        format!("\u{feff}{text}"),
    )
    .expect("write");
    fs::write(
        instance.path("connect.pf"),
        "-db fdm -H dbhost -S 61609 # -p other.p\n# -param x\n-s 5#0 # -db no -H no\n",
    )
    .expect("pf");
    let read = read_pasoe(&instance, "alpha", &[]);
    assert!(read.ok, "{}", read.stderr);
    let texts: Vec<&str> = read.json["connections"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["text"].as_str().unwrap())
        .collect();
    assert_eq!(
        texts,
        [
            "-db fdm -H dbhost -S 61609",
            "-db direct -H directhost -S 2000"
        ]
    );
}

#[test]
fn a_parameter_file_under_the_avms_instance_is_read_here_and_another_path_is_the_avms() {
    let instance = Instance::new();
    fs::write(instance.root().join("conf/x.pf"), "-db mapped -H h -S 5\n").expect("pf");
    instance.change(
        "-pf {PF} -db direct",
        "-pf /psc/wrk/inst/conf/x.pf -pf {PF} -pf /psc/wrk/inst-two.pf -db direct",
    );
    let read = read_pasoe(&instance, "alpha", &["--avm-instance", "/psc/wrk/inst"]);
    assert!(read.ok, "{}", read.stderr);
    let files: Vec<String> = read.json["parameterFiles"]
        .as_array()
        .unwrap()
        .iter()
        .map(|f| format!("{} {}", f["path"].as_str().unwrap(), f["readable"]))
        .collect();
    // The host path of connect.pf is not a path under the AVM's instance: the same name here
    // could be another file there, so it is not read.
    assert_eq!(
        files,
        [
            "/psc/wrk/inst/conf/x.pf true".to_string(),
            format!("{} false", instance.path("connect.pf")),
            "/psc/wrk/inst-two.pf false".to_string(),
        ]
    );
    assert!(
        read.json["parameterFiles"][0]["sha256"]
            .as_str()
            .unwrap()
            .len()
            == 64
    );
    assert!(
        read.json["parameterFiles"][1]["why"]
            .as_str()
            .unwrap()
            .contains("path of the AVM")
    );
    let texts: Vec<&str> = read.json["connections"]
        .as_array()
        .unwrap()
        .iter()
        .map(|c| c["text"].as_str().unwrap())
        .collect();
    assert_eq!(
        texts,
        ["-db mapped -H h -S 5", "-db direct -H directhost -S 2000"]
    );
}

#[test]
fn a_launch_variable_that_split_and_replace_would_read_differently_is_refused() {
    let instance = Instance::new();
    instance.change("/psc/dlc/tty", "${DLC}/tty");
    let read = read_pasoe(&instance, "alpha", &["--variable", "DLC=/a,/b"]);
    assert!(!read.ok, "{}", read.json);
    assert!(read.stderr.contains("comma"), "{}", read.stderr);
    instance.change("-T \"/tmp/x y\"", "-T ${TMP}/t");
    let read = read_pasoe(&instance, "alpha", &["--variable", "TMP=/a b"]);
    assert!(!read.ok, "{}", read.json);
    assert!(read.stderr.contains("white space"), "{}", read.stderr);
}
