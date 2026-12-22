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
use std::time::Duration;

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
            root: oxabl_common::canonical_path(root).unwrap(),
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
    workspace_named("ws-", files)
}

/// A workspace whose directory name starts with `prefix`, so a marker in it
/// reaches the tools through the path of the root.
fn workspace_named(prefix: &str, files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::Builder::new().prefix(prefix).tempdir().unwrap();
    for (name, text) in files {
        let path = dir.path().join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    }
    dir
}

/// The schema and configuration of the workspaces that ask for usage: the usage
/// index needs the tables of a loaded schema.
const SHOP_CONFIG: &str = "[workspace]\nname = \"x\"\n[workspace.sources]\n\
    include_paths = [\".\"]\n[workspace.schema]\nfiles = [\"shop.df\"]\n";

const SHOP_DF: &str = "ADD TABLE \"Customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n  ORDER 10\n\n\
    ADD FIELD \"Name\" OF \"Customer\" AS character\n  ORDER 20\n\n\
    ADD INDEX \"CustNum\" ON \"Customer\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"CustNum\" ASCENDING\n\n\
    ADD INDEX \"Name\" ON \"Customer\"\n  AREA \"Data\"\n  INDEX-FIELD \"Name\" ASCENDING\n\n\
    ADD TABLE \"Order\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"OrderNum\" OF \"Order\" AS integer\n  ORDER 10\n\n\
    ADD INDEX \"OrderNum\" ON \"Order\"\n  AREA \"Data\"\n  UNIQUE\n  PRIMARY\n  \
    INDEX-FIELD \"OrderNum\" ASCENDING\n\n.\n";

/// A workspace with the shop schema, and `files` besides.
fn shop(files: &[(&str, &str)]) -> tempfile::TempDir {
    shop_named("ws-", files)
}

fn shop_named(prefix: &str, files: &[(&str, &str)]) -> tempfile::TempDir {
    let mut all = vec![("oxabl.toml", SHOP_CONFIG), ("shop.df", SHOP_DF)];
    all.extend_from_slice(files);
    workspace_named(prefix, &all)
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
            "effects",
            "table_usage",
            "field_usage",
            "index_usage",
            "schema_diff",
            "what_if"
        ]
    );
}

/// A test build asserts that no thread locks the sessions while it holds a
/// database snapshot, so each call here fails when its tool does that.
#[test]
fn every_tool_answers_without_a_lock_under_a_snapshot() {
    let dir = shop(&[
        (
            "Base.cls",
            "CLASS Base:\n    METHOD PUBLIC VOID Calc():\n        FIND FIRST Customer NO-LOCK NO-ERROR.\n    \
             END METHOD.\nEND CLASS.\n",
        ),
        (
            "a.p",
            "DEFINE VARIABLE oBase AS Base NO-UNDO.\noBase = NEW Base().\noBase:Calc().\n",
        ),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let calls = [
        json!({"tool": "check"}),
        json!({"tool": "check", "path": "a.p"}),
        json!({"tool": "definition", "path": "a.p", "line": 3, "column": 8}),
        json!({"tool": "references", "path": "Base.cls", "line": 2, "column": 24}),
        json!({"tool": "references", "path": "a.p", "line": 1, "column": 17}),
        json!({"tool": "hover", "path": "a.p", "line": 3, "column": 8}),
        json!({"tool": "outline", "path": "Base.cls"}),
        json!({"tool": "workspace_symbols", "query": "Calc"}),
        json!({"tool": "explain", "path": "Base.cls", "line": 3}),
        json!({"tool": "expand", "path": "a.p"}),
        json!({"tool": "effects", "table": "customer"}),
        json!({"tool": "table_usage", "table": "customer"}),
        json!({"tool": "field_usage", "table": "customer", "field": "name"}),
        json!({"tool": "index_usage", "table": "customer"}),
        json!({"tool": "schema_diff", "a": "shop.df", "b": "shop.df"}),
        json!({"tool": "what_if", "delta": "DROP TABLE \"Order\"\n.\n"}),
    ];
    let listed = daemon
        .dispatch
        .call(&daemon.host, &mut daemon.client, method::TOOLS, Value::Null)
        .expect("the list");
    for tool in listed.as_array().unwrap() {
        assert!(
            calls.iter().any(|call| call["tool"] == tool["name"]),
            "no call of {}",
            tool["name"]
        );
    }
    for call in calls {
        let result = daemon.tool(call.clone());
        assert!(!result.is_error, "{call}: got {}", result.text);
        // A panic in the unit of one file is contained and named in the answer.
        assert!(
            !result.text.contains("database snapshot"),
            "{call}: got {}",
            result.text
        );
    }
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
    let dir = shop(&[("a.p", &source)]);
    let mut daemon = Daemon::start(dir.path());
    let all = daemon.tool(json!({"tool": "effects", "table": "customer"}));
    assert!(!all.is_error, "got {}", all.text);
    assert!(!all.truncated, "got {}", all.text);
    assert!(
        all.text.starts_with("3 routines in 1 file use `Customer`"),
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

const CONFIG: &str = "[workspace]\nname = \"x\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";

/// Three programs that each read `Customer` in a routine of their own.
fn three_programs() -> tempfile::TempDir {
    let body = |n: u32| {
        format!("PROCEDURE p{n}:\n    FIND FIRST Customer NO-LOCK NO-ERROR.\nEND PROCEDURE.\n")
    };
    shop(&[("a.p", &body(1)), ("b.p", &body(2)), ("c.p", &body(3))])
}

#[test]
fn the_budget_of_a_walk_over_the_workspace_ends_it_and_says_so() {
    let dir = shop_named(
        "ws-OXABL-TEST-LIMIT=daemon.workspace-budget@0-",
        &[
            (
                "a.p",
                "PROCEDURE p1:\n    FIND FIRST Customer NO-LOCK NO-ERROR.\nEND PROCEDURE.\n",
            ),
            ("b.p", "MESSAGE 1.\n"),
        ],
    );
    let mut daemon = Daemon::start(dir.path());
    // The usage tools wait for the pass within the same budget. Past it they say
    // that the pass has not ended: never that nothing uses the table.
    for call in [
        json!({"tool": "effects", "table": "customer"}),
        json!({"tool": "table_usage", "table": "customer"}),
        json!({"tool": "field_usage", "table": "customer", "field": "name"}),
        json!({"tool": "index_usage", "table": "customer"}),
    ] {
        let late = daemon.tool(call.clone());
        assert!(!late.is_error, "{call}: got {}", late.text);
        assert!(
            late.text.contains("usage pass has not ended after 0 s"),
            "{call}: got {}",
            late.text
        );
        assert!(
            !late.text.contains("No routine") && !late.text.contains("No statement"),
            "{call}: a pass that has not ended is not an answer of no use: {}",
            late.text
        );
        assert!(late.truncated, "{call}: a late answer is a cut answer");
    }
    let check = daemon.tool(json!({"tool": "check"}));
    assert!(!check.is_error, "got {}", check.text);
    assert!(
        check.text.contains("Stopped after 0 files"),
        "got {}",
        check.text
    );
    assert!(check.truncated, "a stopped walk is a cut answer");
}

#[test]
fn a_check_of_the_workspace_does_not_count_a_file_that_edits_skipped() {
    // The marker makes each read of that file end as one that an edit cancelled.
    let skipped = "OXABL-TEST-FAULT=daemon.tool-read.p";
    let dir = workspace(&[("a.p", "MESSAGE 1.\n"), (skipped, "MESSAGE 2.\n")]);
    let mut daemon = Daemon::start(dir.path());
    let check = daemon.tool(json!({"tool": "check"}));
    assert!(!check.is_error, "got {}", check.text);
    assert!(
        check.text.contains("Checked 1 of 2 files"),
        "got {}",
        check.text
    );
    let note = format!(
        "1 file not analysed, because edits replaced the analysis 3 times in a row:\n{skipped}\n"
    );
    assert!(check.text.contains(&note), "got {}", check.text);
    assert!(!check.text.contains("Stopped after"), "got {}", check.text);
    assert!(check.truncated, "a skipped file makes a cut answer");
    let one = daemon.tool(json!({"tool": "check", "path": skipped}));
    assert!(one.is_error, "got {}", one.text);
    assert!(
        one.text.contains("an edit replaced the analysis 3 times"),
        "got {}",
        one.text
    );
}

#[test]
fn a_file_that_cannot_be_analysed_is_a_gap_and_the_list_says_it_can_miss_routines() {
    let dir = shop(&[(
        "a.p",
        "PROCEDURE p1:\n    FIND FIRST Customer NO-LOCK NO-ERROR.\nEND PROCEDURE.\n",
    )]);
    // Bytes that are no text: the file gives no unit.
    fs::write(dir.path().join("broken.p"), [0xFF_u8, 0xFE, b'M', 0xC3]).unwrap();
    let mut daemon = Daemon::start(dir.path());
    let effects = daemon.tool(json!({"tool": "effects", "table": "customer"}));
    assert!(!effects.is_error, "got {}", effects.text);
    assert!(
        effects
            .text
            .contains("Not known: 1 place can touch any table"),
        "got {}",
        effects.text
    );
    assert!(
        effects.text.contains("broken.p  not analysed"),
        "got {}",
        effects.text
    );
    assert!(
        effects.text.contains("a.p:1  procedure p1:"),
        "got {}",
        effects.text
    );
}

#[test]
fn a_cancelled_call_stops_at_its_next_file() {
    let dir = three_programs();
    let daemon = Daemon::start(dir.path());
    let ask = |call: Value, cancelled: bool| {
        let flag = AtomicBool::new(cancelled);
        let answer = oxabl_daemon::tools::answer(&daemon.host, &daemon.root, call, &flag)
            .unwrap_or_else(|error| panic!("the tool failed: {error}"));
        serde_json::from_value::<ToolResult>(answer).unwrap()
    };
    for call in [
        json!({"tool": "check"}),
        json!({"tool": "effects", "table": "customer"}),
        json!({"tool": "table_usage", "table": "customer"}),
        json!({"tool": "field_usage", "table": "customer", "field": "name"}),
        json!({"tool": "index_usage", "table": "customer"}),
    ] {
        let running = ask(call.clone(), false);
        assert!(!running.is_error, "{call}: got {}", running.text);
        let stopped = ask(call.clone(), true);
        assert!(stopped.is_error, "{call}: got {}", stopped.text);
        assert_eq!(stopped.text, "the call was cancelled", "{call}");
    }
    let place = json!({"tool": "references", "path": "a.p", "line": 1, "column": 11});
    let stopped = ask(place, true);
    assert!(stopped.is_error, "got {}", stopped.text);
    assert_eq!(stopped.text, "the call was cancelled");
}

#[test]
fn a_qualified_table_name_matches_and_an_include_routine_is_listed_once() {
    let routine = "PROCEDURE inc:\n    FIND FIRST Customer NO-LOCK NO-ERROR.\nEND PROCEDURE.\n";
    let dir = shop(&[
        ("lib.i", routine),
        ("a.p", "{lib.i}\nFIND FIRST Order NO-LOCK NO-ERROR.\n"),
        ("b.p", "{lib.i}\nMESSAGE 1.\n"),
        ("c.p", "{lib.i}\nMESSAGE 2.\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let order = daemon.tool(json!({"tool": "effects", "table": "shop.order"}));
    assert!(!order.is_error, "got {}", order.text);
    assert!(
        order.text.starts_with("1 routine in 1 file use `Order`"),
        "a database prefix of the name is ignored: {}",
        order.text
    );
    let customer = daemon.tool(json!({"tool": "effects", "table": "customer"}));
    assert!(
        customer
            .text
            .starts_with("1 routine in 1 file use `Customer`"),
        "three programs include the routine, and it is one routine: {}",
        customer.text
    );
    assert!(
        customer
            .text
            .contains("lib.i:1  procedure inc: read NO-LOCK"),
        "the routine is shown in the include file: {}",
        customer.text
    );
}

#[test]
fn expand_names_an_include_once_whichever_way_it_is_listed() {
    let dir = workspace(&[
        ("oxabl.toml", CONFIG),
        ("a.p", "{x.i}\n{y.i}\n{x.i}\n{y.i}\nMESSAGE 1.\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let reduced = daemon.tool(json!({"tool": "expand", "path": "a.p"}));
    assert!(!reduced.is_error, "got {}", reduced.text);
    for name in ["x.i", "y.i"] {
        let note = format!("note: include `{name}` was not found");
        assert_eq!(
            reduced.text.matches(&note).count(),
            1,
            "got {}",
            reduced.text
        );
    }
}

#[test]
fn an_exact_symbol_query_is_not_cut_by_longer_names() {
    let names: String = (0..60)
        .map(|n| format!("PROCEDURE get{n:02}:\nEND PROCEDURE.\n"))
        .collect();
    let dir = workspace(&[
        ("oxabl.toml", CONFIG),
        ("a.p", &format!("{names}PROCEDURE get:\nEND PROCEDURE.\n")),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let all = daemon.tool(json!({"tool": "workspace_symbols", "query": "get", "limit": 1}));
    assert!(
        all.truncated,
        "a one-row limit cuts the substring match: {}",
        all.text
    );
    let exact = daemon
        .tool(json!({"tool": "workspace_symbols", "query": "GET", "limit": 1, "exact": true}));
    assert!(!exact.is_error, "got {}", exact.text);
    assert!(!exact.truncated, "one name is one row: {}", exact.text);
    assert!(
        exact.text.contains("procedure get  a.p:"),
        "got {}",
        exact.text
    );
    assert!(!exact.text.contains("get01"), "got {}", exact.text);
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

// Unix only: the test makes a symlink, which Windows lets only some users make, and writes
// a path into a TOML string with its separators.
#[cfg(unix)]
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

#[test]
fn a_root_relative_include_path_opens_nothing_beside_the_workspace() {
    // `..` is resolved against the folder of each file, so for a file in a
    // subfolder it stays inside the workspace.
    let outside = workspace(&[("o.p", "MESSAGE 1.\n")]);
    let dir = workspace(&[
        (
            "oxabl.toml",
            "[workspace]\nname = \"x\"\n[workspace.sources]\n\
             root_relative_include_paths = [\"..\"]\n",
        ),
        ("src/a.p", "MESSAGE 1.\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let beside = outside.path().join("o.p").to_string_lossy().to_string();
    let refused = daemon.tool(json!({"tool": "outline", "path": beside}));
    assert!(refused.is_error, "got {}", refused.text);
    assert!(
        refused.text.contains("outside the workspace"),
        "got {}",
        refused.text
    );
    let inside = daemon.tool(json!({"tool": "outline", "path": "src/a.p"}));
    assert!(!inside.is_error, "got {}", inside.text);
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
fn call_while_an_editor_types(root: &Path, tool: Value) -> ToolResult {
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
            let (mut count, mut during) = (0_u32, 0_u32);
            while !done.load(Ordering::Relaxed) {
                count += 1;
                host.with(|sessions| {
                    sessions.for_root(&root).set_buffer(
                        "p1.p",
                        format!("MESSAGE {count}.\n"),
                        Some(root.join("p1.p")),
                    );
                });
                during +=
                    u32::from(calling.load(Ordering::Relaxed) && !done.load(Ordering::Relaxed));
                thread::sleep(Duration::from_millis(5));
            }
            edits_tx.send(during).ok();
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
    let during = edits_rx.recv_timeout(DEADLOCK_LIMIT).unwrap_or_else(|_| {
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
    result
}

#[test]
fn an_edit_during_a_check_of_the_workspace_never_deadlocks_the_daemon() {
    let dir = crowded_workspace(400);
    let result = call_while_an_editor_types(dir.path(), json!({"tool": "check"}));
    assert!(!result.is_error, "got {}", result.text);
    // The edits can replace the analysis of a file each time, and the answer then names the file.
    // So each file is either checked or named as not analysed.
    let count_before = |end: &str| -> usize {
        let line = result.text.lines().find(|line| line.contains(end));
        let words = line.and_then(|line| line.split(end).next()?.split(' ').next_back());
        words.map_or(0, |count| count.parse().unwrap())
    };
    let checked = count_before(" of 400 files");
    let skipped = count_before(" file not analysed") + count_before(" files not analysed");
    assert!(checked > 0, "got {}", result.text);
    assert_eq!(checked + skipped, 400, "got {}", result.text);
}

#[test]
fn an_edit_during_a_search_of_references_never_deadlocks_the_daemon() {
    let dir = crowded_workspace(400);
    let result = call_while_an_editor_types(
        dir.path(),
        json!({"tool": "references", "path": "Base.cls", "line": 2, "column": 24}),
    );
    assert!(!result.is_error, "got {}", result.text);
    assert!(
        result.text.contains("oBase:Calc()"),
        "the search did not reach the other files: {}",
        &result.text[..result.text.len().min(300)]
    );
}

/// Programs that touch `Customer` in a procedure, a main block, an include that
/// two programs run, and a dynamic query that can touch any table.
fn usage_files(dynamic: bool) -> Vec<(&'static str, &'static str)> {
    let mut files = vec![
        (
            "a.p",
            "PROCEDURE p1:\n    FIND FIRST Customer WHERE Customer.CustNum = 1 NO-LOCK NO-ERROR.\n    \
             DISPLAY Customer.Name.\nEND PROCEDURE.\nFOR EACH Customer EXCLUSIVE-LOCK:\n    \
             Customer.Name = \"x\".\nEND.\n",
        ),
        ("lib.i", "FIND FIRST Customer NO-LOCK NO-ERROR.\n"),
        ("b.p", "{lib.i}\n"),
        ("d.p", "{lib.i}\nMESSAGE 1.\n"),
    ];
    if dynamic {
        files.push((
            "c.p",
            "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\n\
             h:QUERY-PREPARE(\"FOR EACH \" + \"Customer\").\n",
        ));
    }
    files
}

#[test]
fn the_usage_tools_list_the_uses_and_what_is_not_known() {
    let dir = shop(&usage_files(true));
    let mut daemon = Daemon::start(dir.path());

    let table = daemon.tool(json!({"tool": "table_usage", "table": "customer"}));
    assert!(!table.is_error, "got {}", table.text);
    for line in [
        "a.p:2  procedure p1: read NO-LOCK, index CustNum",
        "a.p:5  main: read EXCLUSIVE-LOCK",
        "a.p:6  main: update",
        "lib.i:1 (include of b.p)  main: read NO-LOCK",
    ] {
        assert!(table.text.contains(line), "no `{line}` in {}", table.text);
    }
    assert!(
        table
            .text
            .contains("Not known: 1 place can touch any table")
            && table.text.contains("c.p:2  main: dynamic"),
        "the dynamic query is a gap: {}",
        table.text
    );
    // A table that nothing names is not "unused" while a gap can hide a use.
    let order = daemon.tool(json!({"tool": "table_usage", "table": "order"}));
    assert!(
        order
            .text
            .contains("No statement is known to touch `Order`"),
        "got {}",
        order.text
    );
    assert!(
        order.text.contains("c.p:2  main: dynamic"),
        "got {}",
        order.text
    );
    assert!(
        !order.text.contains("No gap hides a use"),
        "got {}",
        order.text
    );

    let field = daemon.tool(json!({"tool": "field_usage", "table": "customer", "field": "Name"}));
    assert!(!field.is_error, "got {}", field.text);
    for line in [
        "2 references to `Customer.Name`",
        "a.p:3  procedure p1: read `Name`",
        "a.p:6  main: write `Name`",
        "Not known: the list above can miss uses of `Customer.Name`",
    ] {
        assert!(field.text.contains(line), "no `{line}` in {}", field.text);
    }

    let index = daemon.tool(json!({"tool": "index_usage", "table": "customer"}));
    assert!(!index.is_error, "got {}", index.text);
    for line in [
        "CustNum (primary, unique): 4 searches",
        "Name: no known search uses it, but a search that is not known can have",
        "Places that can hold a search of any index (1):",
        "c.p:2  main: dynamic",
    ] {
        assert!(index.text.contains(line), "no `{line}` in {}", index.text);
    }
}

#[test]
fn without_a_gap_the_usage_tools_say_a_name_is_not_used() {
    // The control of the test above: the same programs with no dynamic query.
    let dir = shop(&usage_files(false));
    let mut daemon = Daemon::start(dir.path());
    let order = daemon.tool(json!({"tool": "table_usage", "table": "order"}));
    assert!(
        order
            .text
            .contains("No statement is known to touch `Order`")
            && order.text.contains("No gap hides a use"),
        "got {}",
        order.text
    );
    assert!(!order.text.contains("Not known"), "got {}", order.text);
    let field = daemon.tool(json!({"tool": "field_usage", "table": "order", "field": "OrderNum"}));
    assert!(
        field.text.contains("No gap hides a use"),
        "got {}",
        field.text
    );
    let index = daemon.tool(json!({"tool": "index_usage", "table": "customer"}));
    assert!(
        index
            .text
            .contains("Name: no search uses it, and every search of the workspace is known"),
        "got {}",
        index.text
    );
    let effects = daemon.tool(json!({"tool": "effects", "table": "order"}));
    assert!(
        effects
            .text
            .starts_with("No routine of the analysed code uses `Order`"),
        "got {}",
        effects.text
    );
}

#[test]
fn a_name_the_schema_does_not_have_is_neither_used_nor_unused() {
    let dir = shop(&usage_files(false));
    let mut daemon = Daemon::start(dir.path());
    for call in [
        json!({"tool": "table_usage", "table": "nosuch"}),
        json!({"tool": "index_usage", "table": "nosuch"}),
        json!({"tool": "effects", "table": "nosuch"}),
        json!({"tool": "field_usage", "table": "nosuch", "field": "x"}),
        json!({"tool": "field_usage", "table": "customer", "field": "nosuch"}),
    ] {
        let result = daemon.tool(call.clone());
        assert!(!result.is_error, "{call}: got {}", result.text);
        assert!(
            result
                .text
                .contains("the usage index knows nothing about it"),
            "{call}: got {}",
            result.text
        );
        assert!(!result.text.contains("No gap hides a use"), "{call}");
    }
    for call in [
        json!({"tool": "table_usage", "table": " "}),
        json!({"tool": "field_usage", "table": "customer", "field": " "}),
    ] {
        assert!(daemon.tool(call.clone()).is_error, "{call}");
    }
}

#[test]
fn a_workspace_with_no_schema_cannot_answer_usage() {
    let dir = workspace(&usage_files(false));
    let mut daemon = Daemon::start(dir.path());
    for call in [
        json!({"tool": "table_usage", "table": "customer"}),
        json!({"tool": "effects", "table": "customer"}),
    ] {
        let result = daemon.tool(call.clone());
        assert!(result.is_error, "{call}: got {}", result.text);
        assert!(
            result.text.contains("no schema is loaded"),
            "{call}: got {}",
            result.text
        );
    }
}

/// The `file:line  routine: operations` lines of an `effects` answer.
fn effect_lines(text: &str) -> Vec<(String, String)> {
    text.lines()
        .filter_map(|line| {
            let (place, rest) = line.split_once("  ")?;
            let (path, number) = place.rsplit_once(':')?;
            number.parse::<u32>().ok()?;
            let (routine, _) = rest.split_once(": ")?;
            Some((path.to_string(), routine.to_string()))
        })
        .collect()
}

#[test]
fn the_routines_of_effects_are_the_units_of_the_table_usage_answer() {
    let dir = shop(&usage_files(true));
    let mut daemon = Daemon::start(dir.path());
    let wire = daemon
        .dispatch
        .call(
            &daemon.host,
            &mut daemon.client,
            method::TABLE_USAGE,
            json!({"table": "customer", "limit": 1000}),
        )
        .expect("the usage of the table");
    let units = wire["value"]["units"].as_array().expect("units");
    // A routine that an include declares is one routine, however many roots run it.
    let mut expected: Vec<(String, String)> = Vec::new();
    for unit in units {
        let place = &unit["effects"][0]["place"];
        let root = unit["root"].as_str().unwrap();
        let file = if place["include"] == true {
            place["path"].as_str().unwrap()
        } else {
            root
        };
        let name = Path::new(file).file_name().unwrap().to_string_lossy();
        let routine = (name.to_string(), unit["unit"].as_str().unwrap().to_string());
        if !expected.contains(&routine) {
            expected.push(routine);
        }
    }
    let effects = daemon.tool(json!({"tool": "effects", "table": "customer"}));
    let mut listed = effect_lines(&effects.text);
    listed.sort();
    expected.sort();
    assert_eq!(listed, expected, "got {}", effects.text);
    assert!(
        units.len() > expected.len(),
        "the include is run by two roots and listed once: {} units, {} routines",
        units.len(),
        expected.len()
    );
    // The gaps are the same too.
    assert_eq!(wire["value"]["totalUnknowns"], 1);
    assert!(effects.text.contains("c.p:2  main: dynamic"));
}

#[test]
fn an_edit_during_a_usage_call_never_deadlocks_the_daemon() {
    let mut files = vec![
        ("oxabl.toml", SHOP_CONFIG.to_string()),
        ("shop.df", SHOP_DF.to_string()),
    ];
    for n in 1..60 {
        files.push((
            Box::leak(format!("p{n}.p").into_boxed_str()) as &str,
            "FIND FIRST Customer NO-LOCK NO-ERROR.\n".to_string(),
        ));
    }
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in &files {
        fs::write(dir.path().join(name), text).unwrap();
    }
    let result = call_while_an_editor_types(
        dir.path(),
        json!({"tool": "table_usage", "table": "customer"}),
    );
    assert!(!result.is_error, "got {}", result.text);
    assert!(
        result.text.contains("touch `Customer`"),
        "got {}",
        &result.text[..result.text.len().min(300)]
    );
}

/// `SHOP_DF` with a field added to `Customer`, a field renamed and `Order` gone.
fn shop_changed() -> String {
    SHOP_DF
        .replace(
            "ADD FIELD \"Name\" OF \"Customer\" AS character\n  ORDER 20\n",
            "ADD FIELD \"FullName\" OF \"Customer\" AS character\n  ORDER 20\n\n\
             ADD FIELD \"Region\" OF \"Customer\" AS character\n  ORDER 30\n",
        )
        .replace("INDEX-FIELD \"Name\"", "INDEX-FIELD \"FullName\"")
        .split("ADD TABLE \"Order\"")
        .next()
        .unwrap()
        .to_string()
        + ".\n"
}

#[test]
fn schema_diff_prints_the_changes_between_two_schemas() {
    let changed = shop_changed();
    let dir = workspace(&[
        ("a.df", SHOP_DF),
        ("b.df", &changed),
        ("same.df", SHOP_DF),
        ("renames.txt", "F,Customer,Name,FullName\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let same = daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": "same.df"}));
    assert!(!same.is_error, "got {}", same.text);
    assert_eq!(same.text, "The schemas are the same.\n");

    let plain = daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": "b.df"}));
    assert!(!plain.is_error, "got {}", plain.text);
    for line in [
        "- table Order",
        "- field Customer.Name",
        "+ field Customer.FullName",
        "+ field Customer.Region",
    ] {
        assert!(plain.text.contains(line), "no `{line}` in {}", plain.text);
    }
    // Two names are one renamed field only when the rename file says so.
    let renamed = daemon
        .tool(json!({"tool": "schema_diff", "a": "a.df", "b": "b.df", "renames": "renames.txt"}));
    assert!(!renamed.is_error, "got {}", renamed.text);
    assert!(
        renamed
            .text
            .contains("> field Customer.Name -> Customer.FullName"),
        "got {}",
        renamed.text
    );
    assert!(
        !renamed.text.contains("- field Customer.Name"),
        "got {}",
        renamed.text
    );
}

#[test]
fn schema_diff_takes_a_folder_and_reports_a_rename_hint_it_cannot_apply() {
    let changed = shop_changed();
    let dir = workspace(&[
        ("old/shop.df", SHOP_DF),
        ("new/shop.df", &changed),
        ("renames.txt", "F,Customer,Missing,FullName\nX,1\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    let result = daemon
        .tool(json!({"tool": "schema_diff", "a": "old", "b": "new", "renames": "renames.txt"}));
    assert!(!result.is_error, "got {}", result.text);
    assert!(
        result.text.contains("warning: rename hint, "),
        "a hint that names nothing is reported: {}",
        result.text
    );
    assert!(
        result.text.contains("- field Customer.Name"),
        "the diff never guesses a rename: {}",
        result.text
    );
}

#[test]
fn schema_diff_refuses_a_side_that_does_not_load_whole_or_does_not_exist() {
    let dir = workspace(&[
        ("a.df", SHOP_DF),
        ("bad.df", "ADD FIELD \"X\" OF \"Nowhere\" AS integer\n.\n"),
        ("empty/readme.txt", "no schema here\n"),
    ]);
    let mut daemon = Daemon::start(dir.path());
    for (b, wanted) in [
        ("bad.df", "did not load whole"),
        ("empty", "holds no .df file"),
        ("missing.df", "is not a file or a folder"),
    ] {
        let result = daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": b}));
        assert!(result.is_error, "{b}: got {}", result.text);
        assert!(
            result.text.contains(wanted),
            "{b}: wanted `{wanted}` in {}",
            result.text
        );
    }
}

#[test]
fn schema_diff_says_a_path_outside_the_workspace_is_outside_whether_or_not_it_exists() {
    // The check of the path itself, with no file behind it to refuse later: a
    // side that does not exist, and a folder that holds no `.df` file, would
    // otherwise be answered as missing or empty, which says nothing of the
    // workspace and hides that the path was never allowed.
    let outside = workspace(&[("empty/readme.txt", "no schema\n")]);
    let dir = workspace(&[("a.df", SHOP_DF)]);
    let mut daemon = Daemon::start(dir.path());
    let missing = outside.path().join("nowhere.df");
    let empty_folder = outside.path().join("empty");
    let relative = format!(
        "../{}/nowhere.df",
        outside.path().file_name().unwrap().to_string_lossy()
    );
    for b in [
        missing.to_string_lossy().to_string(),
        empty_folder.to_string_lossy().to_string(),
        relative,
    ] {
        let result = daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": b}));
        assert!(result.is_error, "{b}: got {}", result.text);
        assert!(
            result.text.contains("outside the workspace"),
            "{b}: got {}",
            result.text
        );
        // The same on the other side.
        let result = daemon.tool(json!({"tool": "schema_diff", "a": b, "b": "a.df"}));
        assert!(
            result.text.contains("outside the workspace"),
            "{b} as a: got {}",
            result.text
        );
    }
    // The control: a path inside the workspace that does not exist is missing,
    // which is another answer.
    let result = daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": "nowhere.df"}));
    assert!(
        result.text.contains("is not a file or a folder"),
        "got {}",
        result.text
    );
}

#[cfg(unix)]
#[test]
fn schema_diff_reads_nothing_outside_the_workspace() {
    let outside = workspace(&[("o.df", SHOP_DF), ("renames.txt", "T,a,b\n")]);
    let dir = workspace(&[("a.df", SHOP_DF), ("folder/a.df", SHOP_DF)]);
    std::os::unix::fs::symlink(
        outside.path().join("o.df"),
        dir.path().join("folder").join("link.df"),
    )
    .unwrap();
    std::os::unix::fs::symlink(outside.path().join("o.df"), dir.path().join("link.df")).unwrap();
    let mut daemon = Daemon::start(dir.path());
    let absolute = outside.path().join("o.df").to_string_lossy().to_string();
    let relative = format!(
        "../{}/o.df",
        outside.path().file_name().unwrap().to_string_lossy()
    );
    for b in [
        absolute,
        relative,
        "link.df".to_string(),
        "folder".to_string(),
    ] {
        let result = daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": b}));
        assert!(result.is_error, "{b}: got {}", result.text);
        assert!(
            result.text.contains("outside the workspace"),
            "{b}: got {}",
            result.text
        );
    }
    let renames = outside
        .path()
        .join("renames.txt")
        .to_string_lossy()
        .to_string();
    let result =
        daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": "a.df", "renames": renames}));
    assert!(result.is_error, "got {}", result.text);
    assert!(
        result.text.contains("outside the workspace"),
        "got {}",
        result.text
    );
    // The control: a side inside the workspace is read.
    let inside = daemon.tool(json!({"tool": "schema_diff", "a": "a.df", "b": "a.df"}));
    assert!(!inside.is_error, "got {}", inside.text);
}

/// How many waits for a usage pass the work of `label` started. A test build
/// counts them (`daemon.usage-prepare`).
fn usage_waits(label: &str) -> usize {
    oxabl_common::test_tally::counts()
        .expect("the test build counts events")
        .into_iter()
        .filter(|(name, event, _)| name == label && *event == "daemon.usage-prepare")
        .map(|(.., count)| count)
        .sum()
}

#[test]
fn the_what_if_tool_waits_for_the_pass_once_within_its_budget() {
    // A second wait would have no budget: an edit between the two would make the
    // call wait for a whole new pass.
    let dir = shop(&[(
        "a.p",
        "FIND FIRST Customer NO-LOCK.\nDISPLAY Customer.Name.\n",
    )]);
    let mut daemon = Daemon::start(dir.path());
    let result = oxabl_common::test_tally::within(
        || "what-if-tool".to_string(),
        || {
            daemon.tool(json!({
                "tool": "what_if",
                "delta": "RENAME TABLE \"Customer\" TO \"Client\"\n\n.\n"
            }))
        },
    );
    assert!(
        result.text.contains("unknown field `Name`"),
        "{}",
        result.text
    );
    assert_eq!(usage_waits("what-if-tool"), 1);
}
