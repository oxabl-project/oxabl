//! Two debug sessions at once through `oxabl debug-adapter` (two launches of the editor, or a
//! compound launch): each has its own port, its own wrapper and its own output, and neither
//! disturbs the other. The AVM is the fake (`oxabl_fake_avm`).
//!
//! The adapters of a test share one temporary directory (`TMPDIR`), so the test sees every
//! wrapper directory and every claim on a port that they make.

use crate::common;

use std::fs;
use std::path::Path;

use common::dap::{Dap, Project};
use serde_json::{Value, json};
use tempfile::TempDir;

fn adapter(tmp: &Path) -> Dap {
    // Unix reads the temporary directory from `TMPDIR`, Windows from `TMP` and `TEMP`.
    let tmp = tmp.to_string_lossy();
    Dap::spawn_with_env(&[("TMPDIR", &tmp), ("TMP", &tmp), ("TEMP", &tmp)])
}

/// Launches `program` with the default wrapper directory and the default port, and returns the
/// debug port that the AVM printed.
fn launch(dap: &mut Dap, project: &Project, program: &str, extra: Value) -> u16 {
    let mut arguments = project.launch_arguments(program);
    arguments
        .as_object_mut()
        .expect("an object")
        .remove("wrapperPath");
    for (key, value) in extra.as_object().into_iter().flatten() {
        arguments[key] = value.clone();
    }
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    dap.ok("launch", arguments);
    dap.event("initialized");
    dap.wait_for_output("stdout", "Use port");
    let out = dap.output("stdout");
    let after = out.split("Use port ").nth(1).expect("the port line");
    after
        .split_whitespace()
        .next()
        .and_then(|port| port.parse().ok())
        .expect("a port number")
}

fn names(directory: &Path) -> Vec<String> {
    let mut found: Vec<String> = fs::read_dir(directory)
        .map(|entries| {
            entries
                .flatten()
                .map(|entry| entry.file_name().to_string_lossy().into_owned())
                .collect()
        })
        .unwrap_or_default();
    found.sort();
    found
}

fn wrapper_directories(tmp: &Path) -> Vec<String> {
    names(tmp)
        .into_iter()
        .filter(|name| name.starts_with("oxabl-debug-") && !name.starts_with("oxabl-debug-ports"))
        .collect()
}

fn claimed_ports(tmp: &Path) -> Vec<u16> {
    let mut ports: Vec<u16> = names(tmp)
        .into_iter()
        .filter(|name| name.starts_with("oxabl-debug-ports"))
        .flat_map(|directory| names(&tmp.join(directory)))
        .filter_map(|file| file.parse().ok())
        .collect();
    ports.sort_unstable();
    ports
}

fn run_to_the_end(dap: &mut Dap) {
    loop {
        let (name, _) = dap.event_of(&["stopped", "exited"]);
        if name == "exited" {
            return;
        }
        dap.ok("continue", json!({"threadId": 1}));
    }
}

#[test]
fn two_sessions_at_once_have_their_own_port_wrapper_and_output() {
    let tmp = TempDir::new().expect("a directory");
    let (project_a, project_b) = (Project::new(), Project::new());
    let (mut a, mut b) = (adapter(tmp.path()), adapter(tmp.path()));
    let port_a = launch(&mut a, &project_a, "cond.p", json!({}));
    let port_b = launch(&mut b, &project_b, "main.p", json!({}));

    assert_ne!(port_a, port_b);
    assert_eq!(
        wrapper_directories(tmp.path()).len(),
        2,
        "{:?}",
        names(tmp.path())
    );
    let mut both = vec![port_a, port_b];
    both.sort_unstable();
    assert_eq!(claimed_ports(tmp.path()), both);

    // Each stops at its own breakpoint, in its own program.
    a.set_breakpoints(&project_a.path("cond.p"), &[13]);
    a.ok("configurationDone", Value::Null);
    assert_eq!(a.event("stopped")["reason"], "breakpoint");
    b.set_breakpoints(&project_b.path("main.p"), &[16]);
    b.ok("configurationDone", Value::Null);
    assert_eq!(b.event("stopped")["reason"], "breakpoint");
    assert_eq!(a.frames()[0].1, "cond.p");
    assert_eq!(b.frames()[0].1, "main.p");

    // A runs to its end while B stays where it is, with its AVM and its wrapper.
    a.ok("continue", json!({"threadId": 1}));
    run_to_the_end(&mut a);
    a.event("terminated");
    a.disconnect();
    assert_eq!(
        wrapper_directories(tmp.path()).len(),
        1,
        "{:?}",
        names(tmp.path())
    );
    assert_eq!(claimed_ports(tmp.path()), [port_b]);
    assert_eq!(b.frames()[0].1, "main.p");

    b.ok("continue", json!({"threadId": 1}));
    b.event("exited");
    b.event("terminated");
    b.disconnect();

    // The output of each is its own.
    let (out_a, out_b) = (a.output("stdout"), b.output("stdout"));
    assert!(
        out_a.contains("cond done") && !out_a.contains("main done"),
        "{out_a}"
    );
    assert!(
        out_b.contains("main done") && !out_b.contains("cond done"),
        "{out_b}"
    );
    // Nothing is left behind.
    assert_eq!(wrapper_directories(tmp.path()), Vec::<String>::new());
    assert_eq!(claimed_ports(tmp.path()), Vec::<u16>::new());
}

#[test]
fn many_sessions_started_together_never_share_a_port() {
    let tmp = TempDir::new().expect("a directory");
    let project = Project::new();
    let mut sessions: Vec<(Dap, u16)> = (0..6)
        .map(|_| {
            let mut dap = adapter(tmp.path());
            let port = launch(&mut dap, &project, "loop.p", json!({}));
            (dap, port)
        })
        .collect();
    let mut ports: Vec<u16> = sessions.iter().map(|(_, port)| *port).collect();
    ports.sort_unstable();
    let claimed = claimed_ports(tmp.path());
    assert_eq!(claimed, ports);
    ports.dedup();
    assert_eq!(ports.len(), 6);
    for (dap, _) in &mut sessions {
        dap.disconnect();
    }
    assert_eq!(claimed_ports(tmp.path()), Vec::<u16>::new());
}

// A wrapper path that two launches name is one file: the second launch is refused while the
// first one runs, and the first one is not harmed.
#[test]
fn a_second_launch_with_the_wrapper_path_of_a_running_session_is_refused() {
    let tmp = TempDir::new().expect("a directory");
    let project = Project::new();
    let wrapper = project.path("shared_wrapper.p");
    let named = json!({"wrapperPath": wrapper});
    let (mut a, mut b) = (adapter(tmp.path()), adapter(tmp.path()));
    let mut arguments = project.launch_arguments("cond.p");
    arguments["wrapperPath"] = json!(wrapper);
    a.ok("initialize", json!({"adapterID": "oxabl"}));
    a.ok("launch", arguments.clone());
    a.event("initialized");
    assert!(Path::new(&wrapper).exists());

    b.ok("initialize", json!({"adapterID": "oxabl"}));
    let refused = b.request("launch", arguments);
    assert_eq!(refused["success"], false, "{refused}");
    let message = refused["message"].as_str().unwrap_or("");
    assert!(message.contains("another debug session"), "{message}");
    b.disconnect();

    // The first session still has its wrapper, and runs to its end.
    assert!(Path::new(&wrapper).exists());
    a.set_breakpoints(&project.path("cond.p"), &[13]);
    a.ok("configurationDone", Value::Null);
    assert_eq!(a.event("stopped")["reason"], "breakpoint");
    a.ok("continue", json!({"threadId": 1}));
    run_to_the_end(&mut a);
    a.event("terminated");
    a.disconnect();
    assert!(!Path::new(&wrapper).exists());

    // When it has ended, the path is free for the next session.
    let mut c = adapter(tmp.path());
    c.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut again = project.launch_arguments("cond.p");
    again["wrapperPath"] = named["wrapperPath"].clone();
    c.ok("launch", again);
    c.event("initialized");
    c.disconnect();
}

// A port that two launches name is one port: the second launch is refused while the first one
// runs, and the first one is not harmed.
#[test]
fn a_second_launch_with_the_port_of_a_running_session_is_refused() {
    let tmp = TempDir::new().expect("a directory");
    let (project_a, project_b) = (Project::new(), Project::new());
    let (mut a, mut b) = (adapter(tmp.path()), adapter(tmp.path()));
    let port = launch(&mut a, &project_a, "cond.p", json!({}));
    b.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut arguments = project_b.launch_arguments("main.p");
    arguments["port"] = json!(port);
    let refused = b.request("launch", arguments);
    assert_eq!(refused["success"], false, "{refused}");
    let message = refused["message"].as_str().unwrap_or("");
    assert!(message.contains("debug port"), "{message}");
    b.disconnect();

    a.set_breakpoints(&project_a.path("cond.p"), &[13]);
    a.ok("configurationDone", Value::Null);
    assert_eq!(a.event("stopped")["reason"], "breakpoint");
    assert_eq!(a.frames()[0].1, "cond.p");
    a.disconnect();
    assert_eq!(claimed_ports(tmp.path()), Vec::<u16>::new());
}

// A container that publishes its port has a proxy of the host listening on it, and the AVM that is
// reached is behind the proxy. So a named port that a program listens on is a warning. Here the
// fake cannot listen on the port either, so the start fails, but only after the warning, and the
// failure names the port and not a refusal of the adapter.
#[test]
fn a_named_port_that_a_program_listens_on_is_a_warning_and_not_a_refusal() {
    let tmp = TempDir::new().expect("a directory");
    let project = Project::new();
    let mut dap = adapter(tmp.path());
    let held = std::net::TcpListener::bind(("127.0.0.1", 0)).expect("a port");
    let port = held.local_addr().expect("an address").port();
    dap.ok("initialize", json!({"adapterID": "oxabl"}));
    let mut arguments = project.launch_arguments("cond.p");
    arguments["port"] = json!(port);
    let answer = dap.request("launch", arguments);
    let console = dap.output("console");
    assert!(
        console.contains("Another program listens on the debug port"),
        "{console}"
    );
    assert!(console.contains(&port.to_string()), "{console}");
    let message = answer["message"].as_str().unwrap_or("");
    assert!(
        !message.contains("another debug session"),
        "the adapter refused the launch: {answer}"
    );
    dap.disconnect();
    drop(held);
    assert_eq!(claimed_ports(tmp.path()), Vec::<u16>::new());
}
