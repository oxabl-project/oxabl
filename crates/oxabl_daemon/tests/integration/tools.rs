//! The tools of `oxabl/tool`, asked of the daemon in the process: the same
//! questions the MCP server forwards, with no transport in between. The cases
//! here are the ones that need a session an editor shares: its open buffers and
//! the configuration it installed.

use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc;
use std::thread;
use std::time::{Duration, Instant};

use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{ClientKind, HandshakeRequest, ToolResult, method};
use oxabl_pipeline::PipelineConfig;
use serde_json::{Value, json};

struct Daemon {
    dispatch: Dispatch,
    host: SessionHost,
    client: ClientContext,
    root: PathBuf,
}

impl Daemon {
    fn start(root: &Path) -> Daemon {
        let dispatch = default_dispatch();
        let host = SessionHost::new();
        let mut client = ClientContext::default();
        dispatch
            .call(
                &host,
                &mut client,
                method::HANDSHAKE,
                serde_json::to_value(HandshakeRequest::new(
                    ClientKind::Editor,
                    root.to_string_lossy(),
                ))
                .unwrap(),
            )
            .expect("the handshake");
        Daemon {
            dispatch,
            host,
            client,
            root: fs::canonicalize(root).unwrap(),
        }
    }

    fn tool(&mut self, arguments: Value) -> ToolResult {
        let answer = self
            .dispatch
            .call(&self.host, &mut self.client, method::TOOL, arguments)
            .unwrap_or_else(|error| panic!("the tool failed: {error}"));
        serde_json::from_value(answer).unwrap()
    }

    /// An editor opens a buffer: its text, not the disk's, is what the tools read.
    fn open(&self, name: &str, text: &str) {
        self.host.with(|sessions| {
            sessions.for_root(&self.root).set_buffer(
                name,
                text.to_string(),
                Some(self.root.join(name)),
            );
        });
    }

    fn config_generation(&self) -> u64 {
        self.host
            .with(|sessions| sessions.for_root(&self.root).config_generation())
    }
}

fn workspace(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in files {
        fs::write(dir.path().join(name), text).unwrap();
    }
    dir
}

#[test]
fn the_list_of_tools_names_what_the_call_takes() {
    let dir = workspace(&[]);
    let mut daemon = Daemon::start(dir.path());
    let tools = daemon
        .dispatch
        .call(&daemon.host, &mut daemon.client, method::TOOLS, Value::Null)
        .expect("the list");
    let names: Vec<&str> = tools
        .as_array()
        .unwrap()
        .iter()
        .map(|tool| tool["name"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        [
            "check",
            "definition",
            "references",
            "hover",
            "outline",
            "workspace_symbols",
            "explain",
            "expand",
            "effects"
        ]
    );
}

#[test]
fn a_tool_reads_the_open_buffer_of_an_editor() {
    let dir = workspace(&[(
        "a.p",
        "DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.\nMESSAGE iUsed.\n",
    )]);
    let mut daemon = Daemon::start(dir.path());
    let clean = daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert_eq!(clean.text, "No findings in a.p.\n");

    daemon.open(
        "a.p",
        "DEFINE VARIABLE iUsed AS INTEGER NO-UNDO.\nDEFINE VARIABLE iUnsaved AS INTEGER NO-UNDO.\nMESSAGE iUsed.\n",
    );
    let unsaved = daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert!(
        unsaved
            .text
            .contains("a.p:2:17: warning LINT0002: unused variable `iUnsaved`"),
        "got {}",
        unsaved.text
    );
    let outline = daemon.tool(json!({"tool": "outline", "path": "a.p"}));
    assert!(
        outline.text.contains("variable iUnsaved (INTEGER)  line 2"),
        "got {}",
        outline.text
    );
}

#[test]
fn a_tool_leaves_the_configuration_a_client_installed() {
    let dir = workspace(&[
        ("oxabl.toml", "[workspace]\nname = \"x\"\n"),
        ("a.p", "MESSAGE 1.\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    daemon.host.with(|sessions| {
        sessions
            .for_root(&daemon.root)
            .install_config(PipelineConfig::default());
    });
    let installed = daemon.config_generation();
    let result = daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert!(!result.is_error, "got {}", result.text);
    fs::write(dir.path().join("oxabl.toml"), "[workspace]\nname = \"y\"\n").unwrap();
    daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert_eq!(
        daemon.config_generation(),
        installed,
        "the tools must not replace the configuration of a client"
    );
}

#[test]
fn the_tools_install_a_configuration_once_and_again_when_its_files_change() {
    let dir = workspace(&[
        ("oxabl.toml", "[workspace]\nname = \"x\"\n"),
        ("a.p", "MESSAGE 1.\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    assert_eq!(daemon.config_generation(), 0);
    daemon.tool(json!({"tool": "check", "path": "a.p"}));
    let first = daemon.config_generation();
    assert_eq!(first, 1, "the first call installs one");
    daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert_eq!(
        daemon.config_generation(),
        first,
        "the second finds it current"
    );
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"changed, and longer\"\n",
    )
    .unwrap();
    daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert_eq!(
        daemon.config_generation(),
        first + 1,
        "a changed file installs again"
    );
}

#[test]
fn an_answer_that_is_cut_says_so_in_its_flag_and_its_text() {
    let many: String = (0..2000)
        .map(|n| format!("DEFINE VARIABLE viUnused{n:04} AS INTEGER NO-UNDO.\n"))
        .collect();
    let dir = workspace(&[("many.p", &many)]);
    let mut daemon = Daemon::start(dir.path());
    let result = daemon.tool(json!({"tool": "check", "path": "many.p"}));
    assert!(result.truncated);
    assert!(!result.is_error);
    assert!(result.text.len() < 33 * 1024, "{} bytes", result.text.len());
    assert!(
        result.text.contains("[output truncated:"),
        "got the tail {:?}",
        &result.text[result.text.len() - 160..]
    );
}

#[test]
fn an_answer_with_a_cut_line_says_so() {
    let long = "x".repeat(400);
    let source =
        format!("DEFINE VARIABLE cText AS CHARACTER INITIAL \"{long}\" NO-UNDO.\nMESSAGE cText.\n");
    let dir = workspace(&[("a.p", &source)]);
    let mut daemon = Daemon::start(dir.path());
    let result = daemon.tool(json!({"tool": "definition", "path": "a.p", "line": 2, "column": 10}));
    assert!(!result.is_error, "got {}", result.text);
    assert!(
        result.text.contains('…'),
        "the long line is cut: {}",
        result.text
    );
    assert!(
        result.truncated,
        "the answer lost text, so it must say so: {}",
        result.text
    );
}

#[test]
fn effects_stops_at_its_limit_and_says_so() {
    let source: String = (1..=3)
        .map(|n| {
            format!("PROCEDURE p{n}:\n    FIND FIRST Customer NO-LOCK NO-ERROR.\nEND PROCEDURE.\n")
        })
        .collect();
    let dir = workspace(&[("a.p", &source)]);
    let mut daemon = Daemon::start(dir.path());
    let all = daemon.tool(json!({"tool": "effects", "table": "customer"}));
    assert!(!all.is_error, "got {}", all.text);
    assert!(!all.truncated, "got {}", all.text);
    assert!(
        all.text.starts_with("3 routines in 1 file use `customer`"),
        "got {}",
        all.text
    );
    let two = daemon.tool(json!({"tool": "effects", "table": "customer", "limit": 2}));
    assert!(
        two.truncated,
        "a list cut at its limit must say so: {}",
        two.text
    );
    assert!(
        two.text.contains("Showing 2 of 3 routines"),
        "got {}",
        two.text
    );
    assert!(
        two.text.contains("a.p:1  procedure p1:"),
        "got {}",
        two.text
    );
    assert!(!two.text.contains("procedure p3:"), "got {}", two.text);
    let empty = daemon.tool(json!({"tool": "effects", "table": "  "}));
    assert!(empty.is_error, "got {}", empty.text);
}

#[test]
fn expand_names_each_include_it_could_not_read() {
    let dir = workspace(&[
        (
            "oxabl.toml",
            "[workspace]\nname = \"x\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
        ),
        ("a.p", "{missing.i}\nMESSAGE 1.\n"),
        ("b.p", "{ok.i}\nMESSAGE 2.\n"),
        ("ok.i", "DEFINE VARIABLE iOk AS INTEGER NO-UNDO.\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let reduced = daemon.tool(json!({"tool": "expand", "path": "a.p"}));
    assert!(!reduced.is_error, "got {}", reduced.text);
    assert!(
        reduced
            .text
            .contains("note: include `missing.i` was not found"),
        "got {}",
        reduced.text
    );
    let whole = daemon.tool(json!({"tool": "expand", "path": "b.p"}));
    assert!(
        whole.text.contains("DEFINE VARIABLE iOk"),
        "got {}",
        whole.text
    );
    assert!(!whole.text.contains("note:"), "got {}", whole.text);
}

#[test]
fn a_call_with_the_wrong_shape_is_an_invalid_params_error() {
    let dir = workspace(&[]);
    let mut daemon = Daemon::start(dir.path());
    for bad in [
        json!({"tool": "nope"}),
        json!({"tool": "outline"}),
        json!({"tool": "outline", "path": 3}),
    ] {
        let error = daemon
            .dispatch
            .call(&daemon.host, &mut daemon.client, method::TOOL, bad.clone())
            .expect_err("a wrong shape is refused");
        assert_eq!(error.code, -32602, "{bad} gave {error}");
    }
}

#[test]
fn a_configuration_an_editor_left_is_the_tools_own() {
    let dir = workspace(&[
        ("oxabl.toml", "[workspace]\nname = \"x\"\n"),
        ("a.p", "MESSAGE 1.\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    daemon.host.with(|sessions| {
        sessions
            .for_root(&daemon.root)
            .install_config(PipelineConfig::default());
    });
    let installed = daemon.config_generation();
    daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert_eq!(
        daemon.config_generation(),
        installed,
        "the editor is attached"
    );

    // The editor goes. The agent edits `oxabl.toml`, and no client says so.
    daemon
        .host
        .with(|sessions| sessions.for_root(&daemon.root).detach(true));
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"y\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    )
    .unwrap();
    daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert_eq!(
        daemon.config_generation(),
        installed + 1,
        "with no editor attached the tools resolve the configuration themselves"
    );
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"changed again\"\n",
    )
    .unwrap();
    daemon.tool(json!({"tool": "check", "path": "a.p"}));
    assert_eq!(
        daemon.config_generation(),
        installed + 2,
        "and follow its files from then on"
    );
}

#[test]
fn a_path_outside_the_workspace_is_refused() {
    let outside = workspace(&[("outside.p", "MESSAGE 1.\n")]);
    let library = workspace(&[("lib.p", "MESSAGE 2.\n")]);
    let toml = format!(
        "[workspace]\nname = \"x\"\n[workspace.sources]\ninclude_paths = [\"{}\"]\n",
        library.path().display()
    );
    let dir = workspace(&[("a.p", "MESSAGE 1.\n"), ("oxabl.toml", &toml)]);
    std::os::unix::fs::symlink(outside.path().join("outside.p"), dir.path().join("link.p"))
        .unwrap();
    let mut daemon = Daemon::start(dir.path());
    let absolute = outside.path().join("outside.p");
    let relative = format!(
        "../{}/outside.p",
        outside.path().file_name().unwrap().to_string_lossy()
    );
    for path in [
        absolute.to_string_lossy().to_string(),
        relative,
        "link.p".to_string(),
    ] {
        for tool in ["check", "outline"] {
            let result = daemon.tool(json!({"tool": tool, "path": path}));
            assert!(result.is_error, "{tool} {path}: {}", result.text);
            assert!(
                result.text.contains("outside the workspace"),
                "{tool} {path}: {}",
                result.text
            );
        }
    }
    let in_library = library.path().join("lib.p");
    for path in ["a.p", &in_library.to_string_lossy()] {
        let result = daemon.tool(json!({"tool": "outline", "path": path}));
        assert!(!result.is_error, "{path}: {}", result.text);
    }
}

/// How long a tool call or an editor's edit may take in the tests below before a
/// deadlock is the better reading. A call of the workspace takes seconds.
const DEADLOCK_LIMIT: Duration = Duration::from_secs(45);

/// A workspace of many small files. `Base.cls` has a method that every other
/// class calls, so a search for its references analyses them all.
fn crowded_workspace(classes: usize) -> tempfile::TempDir {
    let dir = workspace(&[
        (
            "oxabl.toml",
            "[workspace]\nname = \"x\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
        ),
        (
            "Base.cls",
            "CLASS Base:\n    METHOD PUBLIC VOID Calc():\n        MESSAGE \"x\".\n    END METHOD.\nEND CLASS.\n",
        ),
    ]);
    for n in 1..classes {
        fs::write(
            dir.path().join(format!("p{n}.p")),
            format!(
                "DEFINE VARIABLE oBase AS Base NO-UNDO.\noBase = NEW Base().\noBase:Calc().\nMESSAGE {n}.\n"
            ),
        )
        .unwrap();
    }
    dir
}

/// Ask `tool` of a daemon while another thread edits a buffer every few
/// milliseconds, as an editor does while its user types. Fails, and does not
/// hang, when the call or an edit does not end: both run on threads of their own
/// and the test waits on them with a limit.
fn call_while_an_editor_types(root: &Path, tool: Value) -> (ToolResult, Duration) {
    let dispatch = Arc::new(default_dispatch());
    let daemon = Daemon::start(root);
    let host = daemon.host.clone();
    let session_root = daemon.root.clone();
    let done = Arc::new(AtomicBool::new(false));
    let calling = Arc::new(AtomicBool::new(false));
    let (edits_tx, edits_rx) = mpsc::channel();
    let editor = {
        let (host, done, calling) = (host.clone(), Arc::clone(&done), Arc::clone(&calling));
        let root = session_root.clone();
        thread::spawn(move || {
            let mut slowest = Duration::ZERO;
            let (mut count, mut during) = (0_u32, 0_u32);
            while !done.load(Ordering::Relaxed) {
                count += 1;
                let started = Instant::now();
                host.with(|sessions| {
                    sessions.for_root(&root).set_buffer(
                        "p1.p",
                        format!("MESSAGE {count}.\n"),
                        Some(root.join("p1.p")),
                    );
                });
                slowest = slowest.max(started.elapsed());
                during +=
                    u32::from(calling.load(Ordering::Relaxed) && !done.load(Ordering::Relaxed));
                thread::sleep(Duration::from_millis(5));
            }
            edits_tx.send((during, slowest)).ok();
        })
    };
    let (answer_tx, answer_rx) = mpsc::channel();
    {
        let (dispatch, host, calling) = (Arc::clone(&dispatch), host.clone(), calling);
        let mut client = daemon.client;
        thread::spawn(move || {
            calling.store(true, Ordering::Relaxed);
            let answer = dispatch.call(&host, &mut client, method::TOOL, tool);
            answer_tx.send(answer).ok();
        });
    }
    let answer = answer_rx.recv_timeout(DEADLOCK_LIMIT);
    done.store(true, Ordering::Relaxed);
    let answer = answer.unwrap_or_else(|_| {
        panic!("the tool call did not end within {DEADLOCK_LIMIT:?} while an editor typed: the daemon is deadlocked")
    });
    let (during, slowest) = edits_rx.recv_timeout(DEADLOCK_LIMIT).unwrap_or_else(|_| {
        panic!(
            "an edit of the editor did not end within {DEADLOCK_LIMIT:?}: the daemon is deadlocked"
        )
    });
    editor.join().unwrap();
    assert!(
        during >= 3,
        "only {during} edits ended during the call: the test did not overlap them"
    );
    let result: ToolResult = serde_json::from_value(answer.expect("the tool")).unwrap();
    (result, slowest)
}

#[test]
fn an_edit_during_a_check_of_the_workspace_never_deadlocks_the_daemon() {
    let dir = crowded_workspace(400);
    let (result, slowest) = call_while_an_editor_types(dir.path(), json!({"tool": "check"}));
    assert!(!result.is_error, "got {}", result.text);
    assert!(
        result.text.contains("Checked 400 of 400 files"),
        "got {}",
        result.text
    );
    assert!(
        slowest < Duration::from_secs(10),
        "an edit waited {slowest:?} for the tool: it must wait for one file at most"
    );
}

#[test]
fn an_edit_during_a_search_of_references_never_deadlocks_the_daemon() {
    let dir = crowded_workspace(400);
    let (result, slowest) = call_while_an_editor_types(
        dir.path(),
        json!({"tool": "references", "path": "Base.cls", "line": 2, "column": 24}),
    );
    assert!(!result.is_error, "got {}", result.text);
    assert!(
        result.text.contains("oBase:Calc()"),
        "the search did not reach the other files: {}",
        &result.text[..result.text.len().min(300)]
    );
    assert!(
        slowest < Duration::from_secs(10),
        "an edit waited {slowest:?} for the tool"
    );
}
