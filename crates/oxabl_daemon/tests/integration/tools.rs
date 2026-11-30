//! The tools of `oxabl/tool`, asked of the daemon in the process: the same
//! questions the MCP server forwards, with no transport in between. The cases
//! here are the ones that need a session an editor shares: its open buffers and
//! the configuration it installed.

use std::fs;
use std::path::{Path, PathBuf};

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
            "explain"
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
