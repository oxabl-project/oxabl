//! `oxabl debug-adapter` with the agent of a PASOE instance (`docs/design/debugger.md`, "PASOE code
//! in a classic session"): a synthetic `openedge.properties` gives the PROPATH, the startup
//! parameters and the database connections that a launch passes to the AVM, with the sections
//! that inherit as the file shows them. The AVM is the fake, started through a shell that records
//! its arguments and its PROPATH.

mod common;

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
[alpha]\n    webApps=ROOT\n\n\
[AppServer.SessMgr.alpha]\n    agentStartupParam=-T /tmp/x -pf {PF} -db direct -H directhost -S 2000 -U me -P secret\n\n\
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
            "/tmp/x",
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
    let startup = "-T /tmp/x -pf {PF}";
    let cases: [(&str, &str, &str); 11] = [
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
        "empty",
        "hold -param (in",
        "not in applications=gamma",
    ];
    for ((why, from, to), needle) in cases.iter().zip(expected) {
        let instance = Instance::new();
        fs::write(instance.path("bad.pf"), "-db x -H h -S 1\n-param oops\n").expect("pf");
        let to = to.replace("{BAD}", &instance.path("bad.pf"));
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
    let pasoe = json!({"instance": instance.root().to_string_lossy(), "application": "alpha"});
    let arguments = launch_arguments(&project, pasoe);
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

    let log = project.path("avm");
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
    // The startup parameters come after the command and before the debugger's own words.
    assert!(at("-p") < at("-T"), "{argv:?}");
    assert!(at("-T") < at("-debugReady"), "{argv:?}");
    assert!(at("-P") < at("-debugReady"), "{argv:?}");
    assert_eq!(argv[at("-P") + 1], "secret");
    assert_eq!(argv[at("-db") + 1], "direct");
    assert!(at("-pf") < at("-debugReady"), "{argv:?}");
    dap.disconnect();
    assert_eq!(before, instance.snapshot(), "the instance was changed");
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
