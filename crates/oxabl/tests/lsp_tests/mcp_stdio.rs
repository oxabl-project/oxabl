//! `oxabl mcp` over stdio, with a small MCP client: the handshake, the list of
//! tools, each tool on a fixture workspace, the errors, the bounds, and that the
//! answers follow edits on disk with no file event. The server starts the daemon
//! of the workspace under a private runtime directory, and the test stops it.
//!
//! Run it with `TMPDIR` set to a short directory, as the other tests that start a
//! daemon: a socket path has a short limit.

use crate::common;
use crate::session;

use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
#[cfg(unix)]
use std::process::Command;
use std::process::{Child, ChildStdin, Stdio};
use std::sync::mpsc;
use std::thread;
use std::time::{Duration, Instant};

use common::built::Built;
use oxabl_daemon_protocol::{Registration, canonical_root, registration_path_in};
use serde_json::{Value, json};

const CONFIG: &str = "[workspace]\nname = \"shop\"\n\
    [workspace.sources]\ninclude_paths = [\".\", \"lib\"]\n\
    [workspace.schema]\nfiles = [\"db/shop.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"Customer\"\n  AREA \"Data\"\n\n\
    ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n  FORMAT \">>>>9\"\n\n\
    ADD FIELD \"Name\" OF \"Customer\" AS character\n  FORMAT \"x(30)\"\n\n";

/// Line 1 includes a file with an unused variable. `greet` is called on line 12.
const MAIN: &str = "{defs.i}\n\
    DEFINE VARIABLE gcName AS CHARACTER NO-UNDO.\n\
    \n\
    PROCEDURE greet:\n\
    \x20   DEFINE INPUT PARAMETER pcWho AS CHARACTER NO-UNDO.\n\
    \x20   MESSAGE \"Hello\" pcWho.\n\
    \x20   FOR EACH Customer NO-LOCK:\n\
    \x20       DISPLAY Customer.Name.\n\
    \x20   END.\n\
    END PROCEDURE.\n\
    \n\
    RUN greet (INPUT gcName).\n";

const DEFS: &str = "DEFINE VARIABLE giCount AS INTEGER NO-UNDO.\n";

const GREETER: &str = "CLASS Greeter:\n\
    \x20   METHOD PUBLIC VOID Greet():\n\
    \x20       MESSAGE \"hi\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const USER: &str = "DEFINE VARIABLE oGreeter AS Greeter NO-UNDO.\n\
    oGreeter = NEW Greeter().\n\
    oGreeter:Greet().\n";

const BASE: &str = "CLASS Base:\n\
    \x20   METHOD PUBLIC VOID CalcTotal():\n\
    \x20       MESSAGE \"total\".\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const BASE_WITHOUT_METHOD: &str = "CLASS Base:\n\
    END CLASS.\n";

const CHILD: &str = "CLASS Child INHERITS Base:\n\
    \x20   METHOD PUBLIC VOID RunIt():\n\
    \x20       CalcTotal().\n\
    \x20   END METHOD.\n\
    END CLASS.\n";

const BROKEN: &str = "DEFINE VARIABLE x AS .\n";

/// A program that includes a file that no include path reaches.
const NEEDS_INC: &str = "{shared.i}\nMESSAGE gcShared.\n";

const SHARED_INC: &str = "DEFINE VARIABLE gcShared AS CHARACTER NO-UNDO.\n";

/// The most bytes of text an answer holds: `oxabl_daemon::tools`.
const MAX_TEXT_BYTES: usize = 32 * 1024;

struct Workspace {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

impl Workspace {
    fn new() -> Workspace {
        Workspace::marked("")
    }

    /// A workspace whose root path ends in `marker`: a test build reads the time
    /// limits of `oxabl mcp` from it (`OXABL-TEST-LIMIT:<site>@<ms>`).
    fn marked(marker: &str) -> Workspace {
        let dir = tempfile::tempdir().unwrap();
        let root = oxabl_common::canonical_path(dir.path())
            .unwrap()
            .join(marker);
        std::fs::create_dir_all(&root).unwrap();
        let files: &[(&str, &str)] = &[
            ("oxabl.toml", CONFIG),
            ("db/shop.df", SCHEMA),
            ("main.p", MAIN),
            ("defs.i", DEFS),
            ("Greeter.cls", GREETER),
            ("user.p", USER),
            ("Base.cls", BASE),
            ("Child.cls", CHILD),
            ("broken.p", BROKEN),
            ("needs_inc.p", NEEDS_INC),
            ("inc/shared.i", SHARED_INC),
        ];
        for (name, text) in files {
            let path = root.join(name);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, text).unwrap();
        }
        // More findings than an answer holds.
        let many: String = (0..2000)
            .map(|n| format!("DEFINE VARIABLE viUnused{n:04} AS INTEGER NO-UNDO.\n"))
            .collect();
        std::fs::write(root.join("many.p"), many).unwrap();
        Workspace { _dir: dir, root }
    }

    fn write(&self, name: &str, text: &str) {
        std::fs::write(self.root.join(name), text).unwrap();
    }
}

/// One `oxabl mcp` process, and a client for it.
struct Mcp {
    child: Child,
    stdin: Option<ChildStdin>,
    messages: mpsc::Receiver<Value>,
    registration: PathBuf,
    stderr: PathBuf,
    next_id: u64,
    base: tempfile::TempDir,
    _cleanup: session::Cleanup,
}

impl Mcp {
    fn start(root: &Path) -> Mcp {
        Mcp::start_in(root, &["--root", &root.to_string_lossy()], root)
    }

    /// Start `oxabl mcp` with `args`, in the directory `cwd`.
    fn start_in(root: &Path, args: &[&str], cwd: &Path) -> Mcp {
        Mcp::start_with(root, args, cwd, &[])
    }

    /// Like [`Mcp::start_in`], with more environment variables for the server.
    fn start_with(root: &Path, args: &[&str], cwd: &Path, envs: &[(&str, &str)]) -> Mcp {
        let base = tempfile::tempdir().unwrap();
        let runtime = oxabl_common::canonical_path(base.path()).unwrap();
        let registration = registration_path_in(
            &runtime.join("oxabl").join("daemon"),
            &canonical_root(root).unwrap(),
        );
        let stderr = base.path().join("mcp.stderr");
        let mut command = session::oxabl_command("mcp");
        session::isolate(&mut command, &runtime);
        let mut child = command
            .args(args)
            .current_dir(cwd)
            .env("OXABL_DAEMON_IDLE_TIMEOUT", "2m")
            .env_remove("OXABL_SCHEMA_CACHE_DIR")
            .envs(envs.iter().copied())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::from(std::fs::File::create(&stderr).unwrap()))
            .spawn()
            .unwrap();
        let cleanup = session::cleanup_for(&child);
        let stdin = child.stdin.take();
        let stdout = child.stdout.take().unwrap();
        let (tx, messages) = mpsc::channel();
        thread::spawn(move || {
            for line in BufReader::new(stdout).lines() {
                let Ok(line) = line else { return };
                let value: Value = serde_json::from_str(&line).unwrap_or_else(|error| {
                    panic!("stdout holds a line that is no JSON: {error}: {line}")
                });
                if tx.send(value).is_err() {
                    return;
                }
            }
        });
        Mcp {
            child,
            stdin,
            messages,
            registration,
            stderr,
            next_id: 1,
            base,
            _cleanup: cleanup,
        }
    }

    fn send(&mut self, message: &Value) {
        self.send_raw(format!("{message}\n").as_bytes());
    }

    fn send_raw(&mut self, bytes: &[u8]) {
        let stdin = self.stdin.as_mut().expect("stdin is open");
        stdin.write_all(bytes).unwrap();
        stdin.flush().unwrap();
    }

    /// Close the input of the server, as a client that exits does.
    fn close_stdin(&mut self) {
        self.stdin = None;
    }

    /// Send a request and wait for its answer.
    fn request(&mut self, method: &str, params: Value) -> Value {
        self.request_with_progress(method, params).0
    }

    /// Send a request, and wait for its answer and the notifications that come
    /// before it.
    fn request_with_progress(&mut self, method: &str, params: Value) -> (Value, Vec<Value>) {
        let id = self.send_request(method, params);
        self.answer_to(id, Duration::from_secs(120))
    }

    fn send_request(&mut self, method: &str, params: Value) -> u64 {
        let id = self.next_id;
        self.next_id += 1;
        self.send(&json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params}));
        id
    }

    /// The answer to request `id`, and the notifications before it.
    fn answer_to(&mut self, id: u64, within: Duration) -> (Value, Vec<Value>) {
        let mut notifications = Vec::new();
        loop {
            match self.messages.recv_timeout(within) {
                Ok(message) if message["id"] == json!(id) => return (message, notifications),
                Ok(message) if message.get("id").is_none() => notifications.push(message),
                Ok(other) => panic!("a message that answers no request: {other}"),
                Err(error) => panic!(
                    "no answer to request {id} ({error}); stderr:\n{}",
                    std::fs::read_to_string(&self.stderr).unwrap_or_default()
                ),
            }
        }
    }

    /// Whether the server wrote a message within `wait`.
    /// The next message, which answers no request (an error with a null id).
    fn answer_to_null(&mut self, within: Duration) -> (Value, Vec<Value>) {
        let message = self
            .messages
            .recv_timeout(within)
            .expect("an error message");
        (message, Vec::new())
    }

    fn silent_for(&mut self, wait: Duration) -> bool {
        self.messages.recv_timeout(wait).is_err()
    }

    /// Wait until the daemon logged `count` calls that started (the marker
    /// `OXABL-TEST-COUNT:daemon.tool` in a call).
    fn wait_for_calls(&self, count: usize) {
        let deadline = Instant::now() + Duration::from_secs(60);
        while self.calls_started() < count {
            assert!(
                Instant::now() < deadline,
                "the daemon did not log {count} calls; stderr:\n{}",
                self.stderr().chars().take(2000).collect::<String>()
            );
            thread::sleep(Duration::from_millis(20));
        }
    }

    fn calls_started(&self) -> usize {
        self.stderr()
            .matches("oxabl-test: tool call started")
            .count()
    }

    fn initialize(&mut self) -> Value {
        let answer = self.request(
            "initialize",
            json!({
                "protocolVersion": "2025-06-18",
                "capabilities": {},
                "clientInfo": {"name": "test", "version": "1"}
            }),
        );
        self.send(&json!({"jsonrpc": "2.0", "method": "notifications/initialized"}));
        answer
    }

    /// Call a tool and return its whole result.
    fn call(&mut self, name: &str, arguments: Value) -> Value {
        let answer = self.request("tools/call", json!({"name": name, "arguments": arguments}));
        assert!(answer.get("error").is_none(), "{name} gave {answer}");
        answer["result"].clone()
    }

    /// Call a tool that must answer, and return its text.
    fn text(&mut self, name: &str, arguments: Value) -> String {
        let result = self.call(name, arguments);
        assert_eq!(result["isError"], false, "{name} failed: {result}");
        result["content"][0]["text"].as_str().unwrap().to_string()
    }

    fn daemon_pid(&self) -> Option<u32> {
        let bytes = std::fs::read(&self.registration).ok()?;
        serde_json::from_slice::<Registration>(&bytes)
            .ok()
            .map(|registration| registration.pid)
    }

    fn stderr(&self) -> String {
        std::fs::read_to_string(&self.stderr).unwrap_or_default()
    }
}

impl Drop for Mcp {
    /// Stop `oxabl mcp` and its daemon by pid, also when a test fails.
    fn drop(&mut self) {
        let mut daemons: Vec<u32> = self.daemon_pid().into_iter().collect();
        daemons.dedup();
        let _ = self.child.kill();
        let _ = self.child.wait();
        session::stop_processes(&daemons);
        let _ = &self.base;
    }
}

#[test]
fn initialize_names_the_server_and_lists_the_tools() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    let answer = mcp.initialize();
    assert_eq!(answer["result"]["protocolVersion"], "2025-06-18");
    assert_eq!(answer["result"]["serverInfo"]["name"], "oxabl");
    assert!(answer["result"]["capabilities"]["tools"].is_object());

    let listed = mcp.request("tools/list", json!({}));
    let tools = listed["result"]["tools"].as_array().unwrap();
    let mut names: Vec<&str> = tools.iter().map(|t| t["name"].as_str().unwrap()).collect();
    names.sort_unstable();
    assert_eq!(
        names,
        [
            "check",
            "definition",
            "effects",
            "expand",
            "explain",
            "field_usage",
            "hover",
            "index_usage",
            "outline",
            "references",
            "schema_diff",
            "table_usage",
            "what_if",
            "workspace_symbols"
        ]
    );
    for tool in tools {
        let name = &tool["name"];
        assert!(
            tool["description"].as_str().is_some_and(|d| d.len() > 20),
            "{name} has a description"
        );
        assert_eq!(tool["inputSchema"]["type"], "object", "{name} has a schema");
    }
    let ping = mcp.request("ping", json!({}));
    assert_eq!(ping["result"], json!({}));
}

#[test]
fn check_gives_the_findings_of_a_file_and_of_the_workspace() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    let main = mcp.text("check", json!({"path": "main.p"}));
    assert!(
        main.contains("defs.i:1:17: warning LINT0002: unused variable `giCount`"),
        "got {main}"
    );

    let broken = mcp.text("check", json!({"path": "broken.p"}));
    assert!(broken.contains("broken.p:1:"), "got {broken}");
    assert!(broken.contains("error"), "got {broken}");

    let all = mcp.text("check", json!({}));
    assert!(all.starts_with("Checked "), "got {all}");
    assert!(all.contains("broken.p:1:"), "got {all}");
    assert!(
        all.contains("main.p") || all.contains("defs.i:1:17"),
        "got {all}"
    );
}

/// A workspace with three classes under `dir` (the one include path) and a
/// `main.p` with a class type that no class declares.
fn unknown_type_workspace(dir: &str) -> tempfile::TempDir {
    let tmp = tempfile::tempdir().unwrap();
    let config = format!(
        "[workspace]\nname = \"types\"\n[workspace.sources]\ninclude_paths = [\"{dir}\"]\n"
    );
    std::fs::write(tmp.path().join("oxabl.toml"), config).unwrap();
    std::fs::create_dir_all(tmp.path().join(dir)).unwrap();
    for name in ["A", "B", "C"] {
        let class = format!("CLASS {name}:\nEND CLASS.\n");
        std::fs::write(tmp.path().join(dir).join(format!("{name}.cls")), class).unwrap();
    }
    std::fs::write(
        tmp.path().join("main.p"),
        "DEFINE VARIABLE n AS Nope NO-UNDO.\nMESSAGE STRING(n).\n",
    )
    .unwrap();
    tmp
}

// A finding for a class that no listed class declares needs a whole listing. A
// tool has none from a session, so it walks the include paths itself and
// reports only when the walk is whole.
#[test]
fn check_reports_an_unknown_class_type_only_for_a_whole_class_listing() {
    let whole = unknown_type_workspace("src");
    let root = oxabl_common::canonical_path(whole.path()).unwrap();
    let mut mcp = Mcp::start(&root);
    mcp.initialize();
    let text = mcp.text("check", json!({"path": "main.p"}));
    assert!(text.contains("LINT0001"), "got {text}");

    // `=` and not `:`: a directory name on Windows has no colon.
    let cut = unknown_type_workspace("OXABL-TEST-BOUND=daemon.class-listing-files@1");
    let root = oxabl_common::canonical_path(cut.path()).unwrap();
    let mut mcp = Mcp::start(&root);
    mcp.initialize();
    let text = mcp.text("check", json!({"path": "main.p"}));
    assert!(!text.contains("LINT0001"), "got {text}");
    let text = mcp.text("check", json!({}));
    assert!(!text.contains("LINT0001"), "got {text}");
}

#[test]
fn definition_references_and_hover_answer_by_position() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    // `greet` in `RUN greet` (line 12, column 5).
    let definition = mcp.text(
        "definition",
        json!({"path": "main.p", "line": 12, "column": 6}),
    );
    assert!(
        definition.contains("main.p:4:11  PROCEDURE greet:"),
        "got {definition}"
    );

    let references = mcp.text(
        "references",
        json!({"path": "main.p", "line": 12, "column": 6}),
    );
    assert!(references.starts_with("2 references:"), "got {references}");
    assert!(references.contains("main.p:4:11"), "got {references}");
    assert!(references.contains("main.p:12:5"), "got {references}");
    let without = mcp.text(
        "references",
        json!({"path": "main.p", "line": 12, "column": 6, "include_declaration": false}),
    );
    assert!(without.starts_with("1 reference:"), "got {without}");
    assert!(!without.contains("main.p:4:11"), "got {without}");

    // `Name` of `Customer.Name` (line 8) is a field of the schema.
    let hover = mcp.text("hover", json!({"path": "main.p", "line": 8, "column": 27}));
    assert!(hover.to_lowercase().contains("name"), "got {hover}");
    assert!(
        hover.contains("character") || hover.contains("CHARACTER"),
        "got {hover}"
    );

    let nothing = mcp.text(
        "definition",
        json!({"path": "main.p", "line": 3, "column": 1}),
    );
    assert!(nothing.starts_with("No definition found"), "got {nothing}");
}

#[test]
fn outline_symbols_and_explain_list_what_the_code_declares_and_does() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    let outline = mcp.text("outline", json!({"path": "main.p"}));
    assert!(
        outline.contains("variable gcName (CHARACTER)  line 2"),
        "got {outline}"
    );
    assert!(outline.contains("procedure greet  line 4"), "got {outline}");
    assert!(
        outline.contains("  parameter pcWho"),
        "the parameter is nested: {outline}"
    );

    let symbols = mcp.text("workspace_symbols", json!({"query": "greet"}));
    assert!(
        symbols.contains("class Greeter  Greeter.cls:1:7"),
        "got {symbols}"
    );
    let limited = mcp.text("workspace_symbols", json!({"query": "", "limit": 2}));
    assert!(limited.starts_with("2 of "), "got {limited}");
    let none = mcp.text("workspace_symbols", json!({"query": "zzzzqqq"}));
    assert!(none.starts_with("No symbol matches"), "got {none}");
    let table = mcp.text("workspace_symbols", json!({"query": "custom"}));
    assert!(
        table.contains("table customer  (database table)"),
        "got {table}"
    );

    let explain = mcp.text("explain", json!({"path": "main.p"}));
    assert!(explain.contains("unit procedure greet"), "got {explain}");
    assert!(
        explain.to_lowercase().contains("customer"),
        "the read is listed: {explain}"
    );
    let one = mcp.text("explain", json!({"path": "main.p", "line": 8}));
    assert!(one.contains("greet"), "got {one}");
}

#[test]
fn expand_and_effects_answer_from_the_same_analysis() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    let expanded = mcp.text("expand", json!({"path": "main.p"}));
    assert!(
        expanded.contains("DEFINE VARIABLE giCount AS INTEGER NO-UNDO."),
        "the include is in the text: {expanded}"
    );
    assert!(!expanded.contains("{defs.i}"), "got {expanded}");
    let reduced = mcp.text("expand", json!({"path": "needs_inc.p"}));
    assert!(
        reduced.contains("include `shared.i` was not found"),
        "got {reduced}"
    );

    let effects = mcp.text("effects", json!({"table": "customer"}));
    assert!(
        effects.contains("main.p:4  procedure greet: read NO-LOCK"),
        "got {effects}"
    );
    assert!(
        !effects.contains("  main:"),
        "the program that only calls the routine is not listed: {effects}"
    );
    let qualified = mcp.text("effects", json!({"table": "shop.Customer"}));
    assert!(
        qualified.contains("main.p:4  procedure greet: read NO-LOCK"),
        "a database prefix is ignored: {qualified}"
    );
    // A table that the schema lacks is neither used nor unused: nothing is known.
    let none = mcp.text("effects", json!({"table": "Order"}));
    assert!(
        none.contains("the usage index knows nothing about it"),
        "got {none}"
    );
}

#[test]
fn the_usage_tools_answer_the_first_call_of_a_session_and_list_what_they_found() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    // The first call of the session asks for the usage rows and waits for the pass.
    let table = mcp.text("table_usage", json!({"table": "customer"}));
    assert!(
        table.contains("main.p:7  procedure greet: read NO-LOCK"),
        "got {table}"
    );
    assert!(
        table.starts_with("1 unit touches `Customer`"),
        "got {table}"
    );
    let field = mcp.text(
        "field_usage",
        json!({"table": "Customer", "field": "Name", "limit": 5}),
    );
    assert!(
        field.contains("main.p:8  procedure greet: read `Name`"),
        "got {field}"
    );
    // Nothing names `CustNum`, but two files of the fixture cannot be read whole (an
    // include that does not expand, a parse that recovered): the use is not known,
    // and the answer does not say that the field is unused.
    let unused = mcp.text(
        "field_usage",
        json!({"table": "Customer", "field": "CustNum"}),
    );
    assert!(
        unused.contains("No statement is known to name `Customer.CustNum`")
            && unused.contains("an include did not expand")
            && unused.contains("the parse recovered from an error")
            && !unused.contains("No gap hides a use"),
        "got {unused}"
    );
    let index = mcp.text("index_usage", json!({"table": "customer"}));
    assert!(index.starts_with("Indexes of `Customer`"), "got {index}");
    let effects = mcp.text("effects", json!({"table": "customer"}));
    assert!(
        effects.contains("main.p:4  procedure greet: read NO-LOCK"),
        "the effects tool reads the same index: {effects}"
    );

    // The answers follow an edit on disk, with no file event.
    workspace.write(
        "main.p",
        &format!("{MAIN}PROCEDURE extra:\n    FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.\nEND PROCEDURE.\n"),
    );
    let after = mcp.text("table_usage", json!({"table": "customer"}));
    assert!(
        after.contains("procedure extra: read EXCLUSIVE-LOCK"),
        "got {after}"
    );
}

#[test]
fn a_usage_call_past_the_budget_says_the_pass_has_not_ended() {
    let workspace = Workspace::marked("OXABL-TEST-LIMIT=daemon.workspace-budget@0");
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    for (tool, arguments) in [
        ("table_usage", json!({"table": "customer"})),
        ("field_usage", json!({"table": "customer", "field": "name"})),
        ("index_usage", json!({"table": "customer"})),
        ("effects", json!({"table": "customer"})),
    ] {
        let text = mcp.text(tool, arguments);
        assert!(
            text.contains("usage pass has not ended after 0 s"),
            "{tool}: got {text}"
        );
        assert!(
            !text.contains("No statement") && !text.contains("No routine"),
            "{tool}: a pass that has not ended is not an answer of no use: {text}"
        );
    }
}

#[test]
fn schema_diff_diffs_two_schema_files_and_refuses_a_path_outside_the_root() {
    let workspace = Workspace::new();
    workspace.write(
        "db/next.df",
        &format!(
            "{SCHEMA}ADD FIELD \"Region\" OF \"Customer\" AS character\n  FORMAT \"x(8)\"\n\n"
        ),
    );
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    let diff = mcp.text("schema_diff", json!({"a": "db/shop.df", "b": "db/next.df"}));
    assert!(diff.contains("+ field Customer.Region"), "got {diff}");
    let same = mcp.text("schema_diff", json!({"a": "db/shop.df", "b": "db/shop.df"}));
    assert_eq!(same, "The schemas are the same.\n");

    let outside = tempfile::tempdir().unwrap();
    let elsewhere = outside.path().join("other.df");
    std::fs::write(&elsewhere, SCHEMA).unwrap();
    for b in [
        elsewhere.to_string_lossy().to_string(),
        "../other.df".to_string(),
    ] {
        let result = mcp.call("schema_diff", json!({"a": "db/shop.df", "b": b}));
        assert_eq!(result["isError"], true, "{b} gave {result}");
        let text = result["content"][0]["text"].as_str().unwrap();
        assert!(text.contains("outside the workspace"), "{b}: {text}");
    }
    let bad = mcp.request(
        "tools/call",
        json!({"name": "schema_diff", "arguments": {"a": "x"}}),
    );
    assert_eq!(bad["error"]["code"], -32602, "got {bad}");
}

#[test]
fn what_if_says_which_findings_a_proposed_schema_adds_and_what_it_cannot_see() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    // A delta that drops the field that `greet` displays.
    let dropped = mcp.text(
        "what_if",
        json!({"delta": "DROP FIELD \"Name\" OF \"Customer\"\n\n.\n"}),
    );
    assert!(
        dropped.contains("field Customer.Name: removed"),
        "got {dropped}"
    );
    assert!(
        dropped.contains("main.p:\n  new  main.p:8:"),
        "the reader gets a new finding at its place: {dropped}"
    );
    assert!(dropped.contains("unknown field `Name`"), "got {dropped}");
    assert!(
        dropped.contains("new finding"),
        "the summary counts the new findings: {dropped}"
    );
    // The new text of the configured file says the same.
    let proposed = SCHEMA.replace(
        "ADD FIELD \"Name\" OF \"Customer\" AS character\n  FORMAT \"x(30)\"\n\n",
        "",
    );
    let replaced = mcp.text(
        "what_if",
        json!({"files": [{"path": "db/shop.df", "text": format!("{proposed}.\n")}]}),
    );
    assert!(
        replaced.contains("field Customer.Name: removed"),
        "got {replaced}"
    );
    assert!(replaced.contains("unknown field `Name`"), "got {replaced}");
    // A change that no program reads says that no finding is new, and does not
    // call that a proof while the pass cannot read a file in full.
    let quiet = mcp.text(
        "what_if",
        json!({"delta": "UPDATE FIELD \"Name\" OF \"Customer\"\n  LABEL \"Who\"\n\n.\n"}),
    );
    assert!(
        quiet.contains("No new finding in the files compared. This is not a proof"),
        "got {quiet}"
    );
}

#[test]
fn what_if_gives_the_verdict_and_the_removals_before_a_long_list_of_additions() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    // Many added tables sort before the removal, and fill the old list.
    let mut delta = String::new();
    for number in 0..1100 {
        delta.push_str(&format!(
            "ADD TABLE \"Aaa{number:04}\"\n  AREA \"Data\"\n\n"
        ));
    }
    delta.push_str("DROP FIELD \"Name\" OF \"Customer\"\n\n.\n");
    let text = mcp.text("what_if", json!({"delta": delta}));
    assert!(
        !text.contains("[output truncated"),
        "the answer is not cut: {}",
        &text[..text.len().min(600)]
    );
    // The removal, the new finding and the verdict are in the text.
    assert!(text.contains("field Customer.Name: removed"), "got {text}");
    assert!(text.contains("unknown field `Name`"), "got {text}");
    assert!(text.contains("new finding"), "got {text}");
    // The verdict comes before the lists.
    let verdict = text.find("new finding").unwrap();
    let first_change = text.find("  table Aaa").unwrap();
    assert!(verdict < first_change, "verdict after the changes: {text}");
    assert!(
        text.contains("more difference"),
        "the long list says it is cut: {text}"
    );
}

#[test]
fn what_if_does_not_call_a_changed_data_type_safe() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    // `main.p` displays `Customer.Name`: after the change to integer, oxabl does
    // not type every expression, so it is not known whether the program compiles.
    let proposed = SCHEMA.replace(
        "\"Name\" OF \"Customer\" AS character",
        "\"Name\" OF \"Customer\" AS integer",
    );
    let text = mcp.text(
        "what_if",
        json!({"files": [{"path": "db/shop.df", "text": format!("{proposed}.\n")}]}),
    );
    assert!(
        text.contains("Customer.Name: the data type changes; oxabl does not type every expression"),
        "got {text}"
    );
    assert!(text.contains("main.p"), "got {text}");
    assert!(!text.contains("nothing hides one"), "got {text}");
}

#[test]
fn what_if_refuses_what_it_cannot_load_and_an_empty_question() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    let empty = mcp.call("what_if", json!({}));
    assert_eq!(empty["isError"], true, "got {empty}");
    assert!(
        empty["content"][0]["text"]
            .as_str()
            .unwrap()
            .contains("give a `delta`"),
        "got {empty}"
    );
    let stranger = mcp.call(
        "what_if",
        json!({"files": [{"path": "db/other.df", "text": ".\n"}]}),
    );
    assert_eq!(stranger["isError"], true, "got {stranger}");
    let text = stranger["content"][0]["text"].as_str().unwrap();
    assert!(text.contains("not a configured schema file"), "got {text}");
    // A delta that the loader refuses is no schema to judge the code by.
    let broken = mcp.call("what_if", json!({"delta": "DROP TABLE \"NoSuch\"\n\n.\n"}));
    assert!(broken["content"][0]["text"].is_string(), "got {broken}");
}

/// The same question asked through `oxabl mcp` and through the language server
/// (the route of an editor's language model tools), over one tree with no unsaved
/// buffer, gets the same text and the same error state.
#[test]
fn mcp_and_the_language_server_give_the_same_answers() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    let mut lsp = session::Session::start(&workspace.root);
    let place = json!({"path": "main.p", "line": 12, "column": 5});
    let calls = [
        json!({"tool": "check", "path": "main.p"}),
        json!({"tool": "check", "path": "broken.p"}),
        json!({"tool": "expand", "path": "main.p"}),
        json!({"tool": "expand", "path": "needs_inc.p"}),
        json!({"tool": "effects", "table": "customer"}),
        json!({"tool": "table_usage", "table": "customer"}),
        json!({"tool": "field_usage", "table": "customer", "field": "name"}),
        json!({"tool": "index_usage", "table": "customer"}),
        json!({"tool": "schema_diff", "a": "db/shop.df", "b": "db/shop.df"}),
        json!({"tool": "explain", "path": "main.p"}),
        json!({"tool": "outline", "path": "main.p"}),
        json!({"tool": "workspace_symbols", "query": "greet"}),
        json!({"tool": "definition", "path": place["path"], "line": 12, "column": 5}),
        json!({"tool": "references", "path": place["path"], "line": 12, "column": 5}),
        json!({"tool": "hover", "path": place["path"], "line": 12, "column": 5}),
        json!({"tool": "expand", "path": "gone.p"}),
    ];
    for call in calls {
        let name = call["tool"].as_str().unwrap();
        let mut arguments = call.clone();
        arguments.as_object_mut().unwrap().remove("tool");
        let through_mcp = mcp.call(name, arguments);
        let answer = lsp.request("oxabl/tool", call.clone());
        assert!(answer.get("error").is_none(), "{call}: {answer}");
        let through_lsp = &answer["result"];
        assert_eq!(
            through_mcp["content"][0]["text"], through_lsp["text"],
            "the text of {call} differs"
        );
        assert_eq!(
            through_mcp["isError"], through_lsp["is_error"],
            "the error state of {call} differs"
        );
    }
}

#[test]
fn an_unknown_tool_and_bad_arguments_are_mcp_errors() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    let unknown = mcp.request("tools/call", json!({"name": "build", "arguments": {}}));
    assert_eq!(unknown["error"]["code"], -32602, "got {unknown}");
    assert!(
        unknown["error"]["message"]
            .as_str()
            .unwrap()
            .contains("build")
    );

    for arguments in [
        json!({"path": "main.p", "line": 1}),
        json!({"path": "main.p", "line": "1", "column": 1}),
        json!({"path": "main.p", "line": 1, "column": 1, "colour": 2}),
        json!({"line": 1, "column": 1}),
    ] {
        let bad = mcp.request(
            "tools/call",
            json!({"name": "definition", "arguments": arguments}),
        );
        assert_eq!(bad["error"]["code"], -32602, "{arguments} gave {bad}");
    }
    let not_object = mcp.request("tools/call", json!({"name": "check", "arguments": [1]}));
    assert_eq!(not_object["error"]["code"], -32602, "got {not_object}");

    let method = mcp.request("resources/list", json!({}));
    assert_eq!(method["error"]["code"], -32601, "got {method}");

    // The server still answers after the errors.
    assert!(
        mcp.text("outline", json!({"path": "main.p"}))
            .contains("greet")
    );
}

#[test]
fn a_question_that_cannot_be_answered_is_a_tool_error_that_says_why() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    let cases = [
        ("outline", json!({"path": "missing.p"}), "is not a file"),
        (
            "definition",
            json!({"path": "main.p", "line": 99, "column": 1}),
            "line 99 is outside the file",
        ),
        (
            "hover",
            json!({"path": "main.p", "line": 1, "column": 80}),
            "column 80 is outside line 1",
        ),
        (
            "references",
            json!({"path": "main.p", "line": 0, "column": 1}),
            "count from 1",
        ),
        (
            "explain",
            json!({"path": "main.p", "line": 99}),
            "outside the file",
        ),
    ];
    for (tool, arguments, reason) in cases {
        let result = mcp.call(tool, arguments.clone());
        assert_eq!(result["isError"], true, "{tool} {arguments} gave {result}");
        let text = result["content"][0]["text"].as_str().unwrap();
        assert!(text.contains(reason), "{tool} {arguments}: {text}");
    }
}

#[test]
fn an_answer_is_bounded_and_says_when_it_is_cut() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    let text = mcp.text("check", json!({"path": "many.p"}));
    assert!(text.len() <= MAX_TEXT_BYTES, "{} bytes", text.len());
    assert!(
        text.contains("[output truncated:"),
        "the tail says it is cut"
    );
    assert!(
        text.starts_with("2000 findings"),
        "the first line counts every finding: {}",
        &text[..80]
    );
    let first = text.lines().nth(1).unwrap();
    assert!(
        first.starts_with("many.p:1:17: warning LINT0002"),
        "got {first}"
    );
}

#[test]
fn an_answer_follows_an_edit_on_disk_with_no_file_event() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();

    // `Greet` in `oGreeter:Greet()` is declared on line 2 of the class file.
    let at = json!({"path": "user.p", "line": 3, "column": 12});
    let before = mcp.text("definition", at.clone());
    assert!(before.contains("Greeter.cls:2:"), "got {before}");

    workspace.write("Greeter.cls", &format!("\n\n{GREETER}"));
    let after = mcp.text("definition", at.clone());
    assert!(
        after.contains("Greeter.cls:4:"),
        "the class file moved: {after}"
    );

    // A subclass calls what its parent class has. The index read the parent for
    // the first answer, and the parent loses the method on disk.
    let clean = mcp.text("check", json!({"path": "Child.cls"}));
    assert!(
        clean.starts_with("No findings"),
        "the parent has the method: {clean}"
    );
    workspace.write("Base.cls", BASE_WITHOUT_METHOD);
    let broken = mcp.text("check", json!({"path": "Child.cls"}));
    assert!(broken.contains("LINT0001"), "the method is gone: {broken}");

    // An include path that oxabl.toml gains is read on the next call.
    let unresolved = mcp.text("check", json!({"path": "needs_inc.p"}));
    assert!(unresolved.contains("PREPROC007"), "got {unresolved}");
    workspace.write(
        "oxabl.toml",
        &CONFIG.replace("[\".\", \"lib\"]", "[\".\", \"lib\", \"inc\"]"),
    );
    let resolved = mcp.text("check", json!({"path": "needs_inc.p"}));
    assert!(!resolved.contains("PREPROC007"), "got {resolved}");
}

#[test]
fn a_daemon_that_went_away_is_started_again() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    assert!(
        mcp.text("outline", json!({"path": "main.p"}))
            .contains("greet")
    );
    let first = mcp.daemon_pid().expect("the daemon registered");

    session::stop_processes(&[first]);
    assert!(!session::is_running(first), "the daemon stopped");

    let again = mcp.text("outline", json!({"path": "main.p"}));
    assert!(
        again.contains("procedure greet"),
        "got {again}\n{}",
        mcp.stderr()
    );
    let second = mcp.daemon_pid().expect("a daemon registered again");
    assert_ne!(first, second, "a new daemon serves the workspace");
}

#[test]
fn the_root_is_the_current_directory_without_a_flag() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start_in(&workspace.root, &[], &workspace.root);
    mcp.initialize();
    let outline = mcp.text("outline", json!({"path": "main.p"}));
    assert!(outline.contains("procedure greet"), "got {outline}");
}

#[test]
fn a_root_that_is_not_a_directory_stops_the_server() {
    let workspace = Workspace::new();
    let missing = workspace.root.join("nope");
    let mut mcp = Mcp::start_in(
        &workspace.root,
        &["--root", &missing.to_string_lossy()],
        &workspace.root,
    );
    let status = session_wait(&mut mcp.child);
    assert_eq!(status.code(), Some(1));
    assert!(
        mcp.stderr().contains("is not a directory"),
        "got {}",
        mcp.stderr()
    );
}

fn session_wait(child: &mut Child) -> std::process::ExitStatus {
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        if let Some(status) = child.try_wait().unwrap() {
            return status;
        }
        assert!(Instant::now() < deadline, "the server did not exit");
        thread::sleep(Duration::from_millis(20));
    }
}

/// The query of a call that the daemon logs when it starts and then holds for
/// `hold_ms`, so a test acts while the call is still running.
fn held_call(hold_ms: u64) -> Value {
    json!({"query": format!(
        "OXABL-TEST-COUNT:daemon.tool OXABL-TEST-HOLD:daemon.tool@{hold_ms}"
    )})
}

#[test]
fn a_path_outside_the_workspace_is_a_tool_error() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    let outside = tempfile::tempdir().unwrap();
    std::fs::write(outside.path().join("x.p"), "MESSAGE 1.\n").unwrap();
    let sibling = format!(
        "../{}/x.p",
        outside.path().file_name().unwrap().to_string_lossy()
    );
    let temporary = oxabl_common::canonical_path(outside.path())
        .unwrap()
        .join("x.p");
    for path in [
        "/etc/passwd".to_string(),
        "../x.p".to_string(),
        sibling,
        temporary.to_string_lossy().to_string(),
    ] {
        for (tool, arguments) in [
            ("outline", json!({"path": path})),
            ("check", json!({"path": path})),
            ("definition", json!({"path": path, "line": 1, "column": 1})),
        ] {
            let result = mcp.call(tool, arguments);
            assert_eq!(result["isError"], true, "{tool} {path} gave {result}");
            let text = result["content"][0]["text"].as_str().unwrap();
            assert!(
                text.contains("outside the workspace"),
                "{tool} {path}: {text}"
            );
        }
    }
    // A file of the workspace still answers.
    assert!(
        mcp.text("outline", json!({"path": "main.p"}))
            .contains("greet")
    );
}

#[test]
fn a_message_that_is_not_utf8_is_a_parse_error_and_the_server_goes_on() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    mcp.send_raw(b"{\"jsonrpc\":\"2.0\",\"id\":99,\"method\":\"\xff\"}\n");
    let (error, _) = mcp.answer_to_null(Duration::from_secs(30));
    assert_eq!(error["error"]["code"], -32700, "got {error}");
    assert!(
        mcp.text("outline", json!({"path": "main.p"}))
            .contains("greet"),
        "the server answers the next message"
    );
}

#[test]
fn a_cancelled_call_frees_the_server_for_the_next_call_and_gets_no_answer() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    let held = mcp.send_request(
        "tools/call",
        json!({"name": "workspace_symbols", "arguments": held_call(30_000)}),
    );
    mcp.wait_for_calls(1);
    mcp.send(&json!({
        "jsonrpc": "2.0",
        "method": "notifications/cancelled",
        "params": {"requestId": held}
    }));
    let started = Instant::now();
    let outline = mcp.text("outline", json!({"path": "main.p"}));
    assert!(outline.contains("greet"), "got {outline}");
    assert!(
        started.elapsed() < Duration::from_secs(20),
        "the next call waited {:?} for the cancelled one",
        started.elapsed()
    );
    assert!(
        mcp.silent_for(Duration::from_millis(500)),
        "a cancelled request gets no answer"
    );
}

#[test]
fn the_server_ends_at_the_end_of_its_input_while_a_call_waits() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    mcp.send_request(
        "tools/call",
        json!({"name": "workspace_symbols", "arguments": held_call(60_000)}),
    );
    mcp.wait_for_calls(1);
    mcp.close_stdin();
    let status = session_wait(&mut mcp.child);
    assert!(status.success(), "{status}");
}

#[test]
fn a_call_that_waits_sends_progress_when_the_client_gave_a_token() {
    let workspace = Workspace::marked("OXABL-TEST-LIMIT=mcp.progress@200");
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    let (answer, notifications) = mcp.request_with_progress(
        "tools/call",
        json!({
            "name": "workspace_symbols",
            "arguments": held_call(1_500),
            "_meta": {"progressToken": "p1"}
        }),
    );
    assert!(answer.get("error").is_none(), "got {answer}");
    assert!(
        notifications.len() >= 2,
        "expected progress notifications, got {notifications:?}"
    );
    let mut last = 0;
    for notification in &notifications {
        assert_eq!(notification["method"], "notifications/progress");
        assert_eq!(notification["params"]["progressToken"], "p1");
        let progress = notification["params"]["progress"].as_u64().unwrap();
        assert!(progress > last, "progress grows: {notifications:?}");
        last = progress;
    }
    let (_, none) = mcp.request_with_progress(
        "tools/call",
        json!({"name": "workspace_symbols", "arguments": held_call(700)}),
    );
    assert!(none.is_empty(), "no token, no progress: {none:?}");
}

#[test]
fn a_call_that_timed_out_is_not_sent_again() {
    let workspace = Workspace::marked("OXABL-TEST-LIMIT=mcp.answer@1000");
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    let (answer, _) = mcp.request_with_progress(
        "tools/call",
        json!({"name": "workspace_symbols", "arguments": held_call(6_000)}),
    );
    // A repeat would have reached the daemon by now.
    thread::sleep(Duration::from_millis(1_500));
    assert_eq!(
        mcp.calls_started(),
        1,
        "the daemon ran the call more than once"
    );
    assert_eq!(answer["error"]["code"], -32603, "got {answer}");
    let message = answer["error"]["message"].as_str().unwrap();
    assert!(message.contains("did not answer within"), "got {message}");
    assert!(
        mcp.text("outline", json!({"path": "main.p"}))
            .contains("greet"),
        "the next call connects again"
    );
}

#[test]
fn a_call_that_ended_the_daemon_is_not_sent_again() {
    let workspace = Workspace::new();
    let mut mcp = Mcp::start(&workspace.root);
    mcp.initialize();
    assert!(
        mcp.text("outline", json!({"path": "main.p"}))
            .contains("greet")
    );
    let first = mcp.daemon_pid().expect("the daemon registered");
    let (answer, _) = mcp.request_with_progress(
        "tools/call",
        json!({"name": "workspace_symbols", "arguments": {"query":
            "OXABL-TEST-COUNT:daemon.tool OXABL-TEST-ABORT:daemon.tool"}}),
    );
    assert_eq!(answer["error"]["code"], -32603, "got {answer}");
    let message = answer["error"]["message"].as_str().unwrap();
    assert!(
        message.contains("ended while it ran this request"),
        "got {message}"
    );
    assert_eq!(mcp.calls_started(), 1, "the call went to a second daemon");
    assert!(
        mcp.text("outline", json!({"path": "main.p"}))
            .contains("greet"),
        "the next call starts a new daemon"
    );
    assert_ne!(mcp.daemon_pid(), Some(first));
}

// The tools that start a worker: `build`, `xref`, `listing` and `debug_listing`,
// served only with `--allow-build`, against the fake AVM.

const WORKER_TOOLS: [&str; 4] = ["build", "debug_listing", "listing", "xref"];

/// A project that the fake AVM builds, in a directory whose name ends in
/// `marker` (a test build reads `OXABL-TEST-LIMIT:mcp.lock-wait@<ms>` from the root path).
struct Project {
    built: Built,
    _parent: tempfile::TempDir,
}

impl std::ops::Deref for Project {
    type Target = Built;

    fn deref(&self) -> &Built {
        &self.built
    }
}

fn project(marker: &str) -> Project {
    let parent = tempfile::Builder::new()
        .prefix(&format!("w{marker}-"))
        .tempdir()
        .unwrap();
    let built = Built::new_in(parent.path());
    built.write("src/inc/a.i", "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
    built.write("src/one.p", "{inc/a.i}\nMESSAGE \"one\".\n");
    built.write("src/two.p", "{inc/a.i}\n");
    built.write("src/three.p", "MESSAGE \"three\".\n");
    Project {
        built,
        _parent: parent,
    }
}

fn builder(built: &Built) -> Mcp {
    let root = oxabl_common::canonical_path(built.root()).unwrap();
    // The build cache is off, as in the `oxabl build` tests: a unit then compiles.
    let args = ["--root", &root.to_string_lossy(), "--allow-build"];
    let mut mcp = Mcp::start_with(&root, &args, &root, &[("OXABL_CACHE_MODE", "ci")]);
    mcp.initialize();
    mcp
}

fn listed(mcp: &mut Mcp) -> Vec<String> {
    let answer = mcp.request("tools/list", json!({}));
    let mut names: Vec<String> = answer["result"]["tools"]
        .as_array()
        .unwrap()
        .iter()
        .map(|tool| tool["name"].as_str().unwrap().to_string())
        .collect();
    names.sort_unstable();
    names
}

#[test]
fn the_worker_tools_are_off_without_the_option_and_listed_with_it() {
    let built = project("");
    let root = oxabl_common::canonical_path(built.root()).unwrap();
    let mut plain = Mcp::start(&root);
    plain.initialize();
    let names = listed(&mut plain);
    for tool in WORKER_TOOLS {
        assert!(
            !names.contains(&tool.to_string()),
            "{tool} is listed: {names:?}"
        );
    }
    let refused = plain.request("tools/call", json!({"name": "build", "arguments": {}}));
    assert_eq!(refused["error"]["code"], -32602, "{refused}");
    assert!(built.compiled().is_empty(), "no worker started");
    assert!(!built.exists("build/r/one.r"));

    let mut allowed = builder(&built);
    let names = listed(&mut allowed);
    for tool in WORKER_TOOLS {
        assert!(
            names.contains(&tool.to_string()),
            "{tool} is not listed: {names:?}"
        );
    }
    assert!(
        names.contains(&"check".to_string()),
        "the daemon's tools stay: {names:?}"
    );
}

#[test]
fn build_writes_rcode_and_a_second_call_compiles_nothing() {
    let built = project("");
    let mut mcp = builder(&built);

    let first = mcp.text("build", json!({}));

    assert!(first.contains("succeeded: 3 compiled"), "{first}");
    assert!(built.exists("build/r/one.r") && built.exists("build/r/three.r"));
    built.clear_log();

    let second = mcp.text("build", json!({}));

    assert!(second.contains("succeeded: 0 compiled"), "{second}");
    assert!(second.contains("3 up to date"), "{second}");
    assert!(built.compiled().is_empty(), "{:?}", built.compiled());
}

#[test]
fn build_compiles_the_units_that_reach_a_named_file() {
    let built = project("");
    let mut mcp = builder(&built);
    mcp.text("build", json!({}));
    built.clear_log();

    let text = mcp.text("build", json!({"files": ["src/inc/a.i"]}));

    assert!(text.contains("2 compiled"), "{text}");
    assert!(text.contains("1 named file treated as changed"), "{text}");
    let mut compiled = built.compiled();
    compiled.sort();
    assert_eq!(compiled, ["one.p", "two.p"]);
}

#[test]
fn build_lists_the_messages_of_a_failed_unit() {
    let built = project("");
    built.write("src/bad.p", "/* FAKE-FAIL */\nMESSAGE \"bad\".\n");
    let mut mcp = builder(&built);

    let text = mcp.text("build", json!({}));

    assert!(
        text.contains(" failed: 3 compiled") && text.contains("1 failed"),
        "{text}"
    );
    assert!(
        text.contains("failed: src/bad.p\n  src/bad.p:1:1: error: FAKE-FAIL (1234)"),
        "{text}"
    );
}

#[test]
fn build_lists_a_warning_again_when_its_unit_is_up_to_date() {
    let built = project("");
    built.write("src/warn.p", "/* FAKE-WARN */\nMESSAGE \"warn\".\n");
    let mut mcp = builder(&built);
    let warning = "messages: src/warn.p (compiled)\n  src/warn.p:1:1: warning: FAKE-WARN (2345)";

    let first = mcp.text("build", json!({}));

    assert!(first.contains(warning), "{first}");
    built.clear_log();
    let second = mcp.text("build", json!({}));
    assert!(second.contains("succeeded: 0 compiled"), "{second}");
    assert!(
        second.contains(
            "messages: src/warn.p (up to date)\n  src/warn.p:1:1: warning: FAKE-WARN (2345)"
        ),
        "{second}"
    );
}

#[test]
fn a_worker_tool_refuses_a_path_outside_the_root_before_it_starts_a_worker() {
    let built = project("");
    let outside = tempfile::tempdir().unwrap();
    std::fs::write(outside.path().join("secret.p"), "MESSAGE \"x\".\n").unwrap();
    // A link needs no privilege on Unix; on Windows a symbolic link does, so the
    // cases of a link run on Unix only.
    #[cfg(unix)]
    std::os::unix::fs::symlink(outside.path().join("secret.p"), built.path("src/link.p")).unwrap();
    let mut mcp = builder(&built);
    let mut cases = vec![
        ("build", json!({"files": ["/etc/passwd"]})),
        ("build", json!({"files": ["../outside.p"]})),
        ("build", json!({"files": ["src/gone/../../../x.p"]})),
        ("xref", json!({"path": "/etc/passwd"})),
        ("listing", json!({"path": "../secret.p"})),
    ];
    #[cfg(unix)]
    cases.extend([
        ("build", json!({"files": ["src/link.p"]})),
        ("debug_listing", json!({"path": "src/link.p"})),
    ]);
    #[cfg(windows)]
    cases.extend([
        ("build", json!({"files": [r"..\outside.p"]})),
        ("debug_listing", json!({"path": r"C:\Windows\win.ini"})),
    ]);
    for (tool, arguments) in cases {
        let answer = mcp.request("tools/call", json!({"name": tool, "arguments": arguments}));
        assert_eq!(
            answer["error"]["code"], -32602,
            "{tool} {arguments}: {answer}"
        );
        let message = answer["error"]["message"].as_str().unwrap();
        assert!(message.contains("outside the workspace"), "{message}");
    }
    assert!(built.compiled().is_empty(), "a worker started");
    assert!(!built.exists("build/r/three.r"), "something built");
}

#[test]
fn a_worker_tool_refuses_what_it_does_not_take() {
    let built = project("");
    let mut mcp = builder(&built);
    for (tool, arguments) in [
        ("build", json!({"fies": []})),
        ("build", json!({"files": "src/one.p"})),
        ("build", json!({"files": [3]})),
        ("xref", json!({})),
        ("xref", json!({"path": "src/nothing.p"})),
        ("listing", json!({"path": "src/one.p", "extra": 1})),
    ] {
        let answer = mcp.request("tools/call", json!({"name": tool, "arguments": arguments}));
        assert_eq!(
            answer["error"]["code"], -32602,
            "{tool} {arguments}: {answer}"
        );
    }
}

#[test]
fn a_cancelled_build_stops_and_frees_the_workspace() {
    let built = project("");
    built.workers("count = 1\ncancel_grace = \"5s\"");
    // A unit that never ends: only the signal of the cancel stops the build, within the grace.
    built.write("src/slow.p", "/* FAKE-HANG */\nMESSAGE \"slow\".\n");
    let mut mcp = builder(&built);
    let id = mcp.send_request("tools/call", json!({"name": "build", "arguments": {}}));
    let deadline = Instant::now() + Duration::from_secs(60);
    while built.compiled().is_empty() {
        assert!(Instant::now() < deadline, "the build never started");
        thread::sleep(Duration::from_millis(25));
    }

    mcp.send(&json!({"jsonrpc": "2.0", "method": "notifications/cancelled", "params": {"requestId": id}}));

    assert!(
        mcp.silent_for(Duration::from_secs(3)),
        "a cancelled call gets no answer"
    );
    let pids = common::started_pids(&built.log());
    assert!(!pids.is_empty(), "the log names the worker");
    common::assert_gone(&pids, Duration::from_secs(15));
    built.remove("src/slow.p");
    let after = mcp.text("build", json!({}));
    assert!(
        after.contains("succeeded"),
        "the lock is free again: {after}"
    );
}

#[test]
fn the_end_of_the_input_stops_a_running_build_and_its_workers() {
    let built = project("");
    built.workers("count = 1\ncancel_grace = \"1s\"");
    built.write("src/slow.p", "/* FAKE-HANG */\nMESSAGE \"slow\".\n");
    let mut mcp = builder(&built);
    mcp.send_request("tools/call", json!({"name": "build", "arguments": {}}));
    let deadline = Instant::now() + Duration::from_secs(60);
    while built.compiled().is_empty() {
        assert!(Instant::now() < deadline, "the build never started");
        thread::sleep(Duration::from_millis(25));
    }
    let pids = common::started_pids(&built.log());
    assert!(!pids.is_empty(), "the log names the worker");

    mcp.close_stdin();
    let status = session_wait(&mut mcp.child);

    assert!(status.success(), "{status}");
    // The server ended only after its build: nothing is left with no owner.
    common::assert_gone(&pids, Duration::from_secs(1));
    built.remove("src/slow.p");
    let next = built.build_with(&["--wait-lock", "0"]);
    assert_eq!(next.code, 0, "the lock is free again: {}", next.stderr);
}

#[test]
fn a_cancel_that_outlasts_the_grace_of_the_server_stops_the_workers_with_a_second_sigint() {
    // The grace of the project is far longer than the server's wait, so the build
    // is still stopping its workers the soft way when the wait ends.
    let built = project("-OXABL-TEST-LIMIT=mcp.stop-grace@1500");
    built.workers("count = 1\ncancel_grace = \"120s\"");
    built.write("src/slow.p", "/* FAKE-HANG */\nMESSAGE \"slow\".\n");
    let mut mcp = builder(&built);
    let id = mcp.send_request("tools/call", json!({"name": "build", "arguments": {}}));
    let deadline = Instant::now() + Duration::from_secs(60);
    while built.compiled().is_empty() {
        assert!(Instant::now() < deadline, "the build never started");
        thread::sleep(Duration::from_millis(25));
    }
    let pids = common::started_pids(&built.log());
    assert!(!pids.is_empty(), "the log names the worker");

    mcp.send(&json!({"jsonrpc": "2.0", "method": "notifications/cancelled", "params": {"requestId": id}}));

    // A `SIGKILL` of the build at the end of the wait would leave the worker alive.
    common::assert_gone(&pids, Duration::from_secs(20));
    built.remove("src/slow.p");
    let after = mcp.text("build", json!({}));
    assert!(
        after.contains("succeeded"),
        "the lock is free again: {after}"
    );
}

#[test]
fn a_build_of_a_server_that_was_killed_stops_with_its_workers() {
    let built = project("");
    built.workers("count = 1\ncancel_grace = \"1s\"");
    built.write("src/slow.p", "/* FAKE-HANG */\nMESSAGE \"slow\".\n");
    let mut mcp = builder(&built);
    mcp.send_request("tools/call", json!({"name": "build", "arguments": {}}));
    let deadline = Instant::now() + Duration::from_secs(60);
    while built.compiled().is_empty() {
        assert!(Instant::now() < deadline, "the build never started");
        thread::sleep(Duration::from_millis(25));
    }
    let pids = common::started_pids(&built.log());
    assert!(!pids.is_empty(), "the log names the worker");

    mcp.child.kill().unwrap();
    mcp.child.wait().unwrap();

    common::assert_gone(&pids, Duration::from_secs(15));
}

/// Waits until the fake worker of `built` has started and returns its pid.
fn hung_worker(built: &Built) -> u32 {
    let deadline = Instant::now() + Duration::from_secs(60);
    while built.compiled().is_empty() {
        assert!(Instant::now() < deadline, "the build never started");
        thread::sleep(Duration::from_millis(25));
    }
    *common::started_pids(&built.log())
        .first()
        .expect("the log names the worker")
}

#[test]
fn a_build_with_the_stdin_flag_stops_as_a_sigint_does_when_its_stdin_ends() {
    let built = project("");
    built.workers("count = 1\ncancel_grace = \"1s\"");
    built.write("src/slow.p", "/* FAKE-HANG */\nMESSAGE \"slow\".\n");
    let mut child = built
        .command(&["--stop-on-stdin-eof"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let worker = hung_worker(&built);
    // The workers get a stdin of their own, not the pipe of the build. Only Linux
    // shows the descriptors of another process.
    #[cfg(target_os = "linux")]
    {
        let own = std::fs::read_link(format!("/proc/{}/fd/0", child.id())).unwrap();
        let theirs = std::fs::read_link(format!("/proc/{worker}/fd/0")).unwrap();
        assert_ne!(own, theirs, "the worker holds the stdin of the build");
    }
    thread::sleep(Duration::from_millis(500));
    assert!(
        child.try_wait().unwrap().is_none(),
        "stopped with stdin open"
    );

    drop(child.stdin.take());
    let status = child.wait().unwrap();

    assert_eq!(status.code(), Some(130), "{status}");
    common::assert_gone(&[worker], Duration::from_secs(15));
}

#[test]
fn a_plain_build_with_stdin_at_its_end_does_not_stop() {
    let built = project("");
    built.workers("count = 1");
    built.write("src/slow.p", "/* FAKE-SLOW */\nMESSAGE \"slow\".\n");

    // `spawn` gives the build a stdin at its end.
    let output = built.spawn(&[]).wait_with_output().unwrap();

    assert_eq!(output.status.code(), Some(0), "{output:?}");
    assert!(built.compiled().len() > 1, "{:?}", built.compiled());
}

/// A build that the test started and that a failed assertion must not leave
/// behind: on drop it gets the stop of a `SIGINT`, and the workers it named are
/// killed when they outlive it. It runs with `--stop-on-stdin-eof` and a pipe on
/// its stdin: Windows cannot send it a `SIGINT`, and the end of that pipe is the
/// same stop.
struct StopOnDrop {
    child: Child,
    workers: Vec<u32>,
}

impl StopOnDrop {
    fn new(built: &Built) -> Self {
        let child = built
            .command(&["--stop-on-stdin-eof"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("oxabl starts");
        Self {
            child,
            workers: Vec::new(),
        }
    }

    /// Stop the build as a `SIGINT` does: it lets its workers end and exits 130.
    fn interrupt(&mut self) {
        #[cfg(unix)]
        Command::new("kill")
            .args(["-INT", &self.child.id().to_string()])
            .status()
            .unwrap();
        #[cfg(windows)]
        drop(self.child.stdin.take());
    }
}

impl Drop for StopOnDrop {
    fn drop(&mut self) {
        if self.child.try_wait().ok().flatten().is_none() {
            self.interrupt();
        }
        let deadline = Instant::now() + Duration::from_secs(10);
        while self.child.try_wait().ok().flatten().is_none() {
            if Instant::now() >= deadline {
                self.child.kill().ok();
                self.child.wait().ok();
                break;
            }
            thread::sleep(Duration::from_millis(50));
        }
        for pid in &self.workers {
            if common::is_fake_worker(*pid) {
                oxabl_sys::process::terminate_process(*pid, true).ok();
            }
        }
    }
}

#[test]
fn a_build_that_another_process_runs_is_not_started_a_second_time() {
    let built = project("-OXABL-TEST-LIMIT=mcp.lock-wait@0");
    built.workers("count = 1\ncancel_grace = \"1s\"");
    built.write("src/slow.p", "/* FAKE-HANG */\nMESSAGE \"slow\".\n");
    let mut holder = StopOnDrop::new(&built);
    // The worker logs a unit when it starts it, and `slow.p` never ends. Once the
    // log names it, the build holds the lock and its worker compiles nothing else,
    // so the log stays quiet after it is cleared. Any other unit may come before.
    let deadline = Instant::now() + Duration::from_secs(60);
    while !built.compiled().iter().any(|unit| unit == "slow.p") {
        assert!(Instant::now() < deadline, "the other build never started");
        thread::sleep(Duration::from_millis(25));
    }
    let workers = common::started_pids(&built.log());
    assert!(!workers.is_empty(), "the log names the worker");
    holder.workers = workers.clone();
    built.clear_log();
    let mut mcp = builder(&built);

    let answer = mcp.call("build", json!({}));

    // A `SIGINT` lets the build stop its workers; a kill would leave them running.
    holder.interrupt();
    holder.child.wait().unwrap();
    common::assert_gone(&workers, Duration::from_secs(15));
    assert_eq!(answer["isError"], true, "{answer}");
    let text = answer["content"][0]["text"].as_str().unwrap();
    assert!(
        text.contains("a build of this workspace is running"),
        "{text}"
    );
    assert!(
        built.compiled().is_empty(),
        "the second build compiled: {:?}",
        built.compiled()
    );
}

#[test]
fn the_views_show_the_compiler_output_and_write_no_rcode() {
    let built = project("");
    let mut mcp = builder(&built);

    let xref = mcp.text("xref", json!({"path": "src/one.p"}));
    let listing = mcp.text("listing", json!({"path": "src/one.p"}));
    let debug = mcp.text("debug_listing", json!({"path": "src/one.p"}));

    assert!(
        xref.starts_with("The compiler's xref view of src/one.p. No r-code was written.\n---\n"),
        "{xref}"
    );
    assert!(
        xref.contains("INCLUDE inc/a.i"),
        "the XREF is the compiler's: {xref}"
    );
    for text in [&xref, &listing, &debug] {
        assert!(text.contains("---"), "the view follows the header: {text}");
        assert!(text.lines().count() > 3, "{text}");
    }
    assert!(!built.exists("build/r/one.r"), "a view wrote r-code");
}

#[test]
fn the_worker_tools_take_the_inputs_of_the_tools_of_the_extension() {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../clients/vscode/package.json");
    let manifest: Value = serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
    let contributed = manifest["contributes"]["languageModelTools"]
        .as_array()
        .unwrap();
    let built = project("");
    let mut mcp = builder(&built);
    let listed = mcp.request("tools/list", json!({}));
    let served = listed["result"]["tools"].as_array().unwrap();
    for (mcp_name, extension_name) in [
        ("build", "oxabl_build"),
        ("xref", "oxabl_xref"),
        ("listing", "oxabl_listing"),
        ("debug_listing", "oxabl_debug_listing"),
    ] {
        let ours = &served.iter().find(|tool| tool["name"] == mcp_name).unwrap()["inputSchema"];
        let theirs = &contributed
            .iter()
            .find(|tool| tool["name"] == extension_name)
            .unwrap()["inputSchema"];
        for (input, wanted) in ours["properties"].as_object().unwrap() {
            let got = &theirs["properties"][input];
            for key in ["type", "maxItems"] {
                assert_eq!(
                    got.get(key),
                    wanted.get(key),
                    "{extension_name} `{input}` `{key}`"
                );
            }
            assert_eq!(
                got["items"], wanted["items"],
                "{extension_name} `{input}` items"
            );
        }
        let extra: Vec<&String> = theirs["properties"]
            .as_object()
            .unwrap()
            .keys()
            .filter(|input| ours["properties"].get(input.as_str()).is_none())
            .collect();
        assert_eq!(extra, ["folder"], "{extension_name} adds only the folder");
        let required = |schema: &Value| -> Vec<Value> {
            schema["required"].as_array().cloned().unwrap_or_default()
        };
        assert_eq!(
            required(ours),
            required(theirs),
            "{extension_name}: required inputs"
        );
        assert_eq!(ours["additionalProperties"], false);
    }
}

// Two databases.

/// A table with the integer field `field` and an index on it.
fn indexed_table(table: &str, field: &str) -> String {
    format!(
        "ADD TABLE \"{table}\"\n\nADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n\
         ADD INDEX \"by{field}\" ON \"{table}\"\n  INDEX-FIELD \"{field}\" ASCENDING\n\n"
    )
}

/// Two databases that both hold `acct`, and a program for each of the two.
fn two_databases() -> (tempfile::TempDir, std::path::PathBuf) {
    let dir = tempfile::tempdir().unwrap();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();
    let write = |name: &str, text: &str| {
        let path = root.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    };
    write(
        "oxabl.toml",
        "[workspace]\nname = \"p\"\n[workspace.sources]\ninclude_paths = [\".\"]\n\
         [workspace.schema]\nfiles = [\"dba.df\", \"dbb.df\"]\n\
         [workspace.preprocessor]\ndatabases = [\"dba\", \"dbb\"]\n",
    );
    let dba = indexed_table("acct", "ka") + &indexed_table("onlya", "a");
    let dbb = indexed_table("acct", "kb") + &indexed_table("onlyb", "b");
    write("dba.df", &dba);
    write("dbb.df", &dbb);
    write("ka.p", "FIND FIRST dba.acct.\nDISPLAY dba.acct.ka.\n");
    write("kb.p", "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.kb.\n");
    write("old/dba.df", &dba);
    write("old/dbb.df", &dbb);
    write("new/dba.df", &dba);
    write("new/DBB.df", &(dbb + &indexed_table("added", "c")));
    (dir, root)
}

fn two_database_mcp(root: &Path) -> Mcp {
    let args = ["--root", &root.to_string_lossy()];
    let envs = [("OXABL_TEST_MULTI_DATABASE", "1")];
    let mut mcp = Mcp::start_with(root, &args, root, &envs);
    mcp.initialize();
    mcp
}

#[test]
fn the_table_tools_answer_for_the_database_that_the_name_gives() {
    let (_dir, root) = two_databases();
    let mut mcp = two_database_mcp(&root);
    for (tool, arguments) in [
        ("effects", json!({"table": "DBB.acct"})),
        ("table_usage", json!({"table": "dbb.acct"})),
        ("field_usage", json!({"table": "dbb.acct", "field": "kb"})),
    ] {
        let text = mcp.text(tool, arguments);
        assert!(
            text.contains("kb.p") && text.contains("dbb.acct"),
            "{tool}: {text}"
        );
        assert!(!text.contains("ka.p"), "{tool}: {text}");
    }
    let indexes = mcp.text("index_usage", json!({"table": "dbb.acct"}));
    assert!(indexes.contains("Indexes of `dbb.acct`"), "got {indexes}");
    assert!(indexes.contains("bykb"), "got {indexes}");

    for tool in ["effects", "table_usage", "index_usage"] {
        let none = mcp.text(tool, json!({"table": "dba.onlyb"}));
        assert!(none.contains("no table `onlyb` in `dba`"), "{tool}: {none}");
        let either = mcp.text(tool, json!({"table": "acct"}));
        assert!(
            either.contains("`dba.acct`, `dbb.acct`"),
            "{tool}: {either}"
        );
        // A first part that names no database is not dropped from the name.
        let other = mcp.text(tool, json!({"table": "xx.onlyb"}));
        assert!(other.contains("no table `xx.onlyb`"), "{tool}: {other}");
    }
    let only = mcp.text("table_usage", json!({"table": "onlyb"}));
    assert!(only.contains("`dbb.onlyb`"), "got {only}");
}

#[test]
fn schema_diff_and_what_if_take_the_databases() {
    let (_dir, root) = two_databases();
    let mut mcp = two_database_mcp(&root);
    let diff = mcp.text(
        "schema_diff",
        json!({"a": "old", "b": "new", "databases": true}),
    );
    assert!(diff.contains("database DBB:\n+ table added"), "got {diff}");
    let same = mcp.text(
        "schema_diff",
        json!({"a": "old", "b": "old", "databases": true}),
    );
    assert_eq!(same, "The schemas are the same.\n");
    let file = mcp.call(
        "schema_diff",
        json!({"a": "old/dba.df", "b": "new", "databases": true}),
    );
    assert_eq!(file["isError"], true, "{file}");

    let delta = indexed_table("fresh", "f");
    let found = mcp.text(
        "what_if",
        json!({"delta": delta, "deltaDatabases": ["dbb"]}),
    );
    assert!(found.contains("dbb.fresh"), "got {found}");
    let refused = mcp.call("what_if", json!({"delta": delta}));
    assert_eq!(refused["isError"], true, "{refused}");
    let text = refused["content"][0]["text"].as_str().unwrap();
    assert!(text.contains("name the databases"), "{text}");
}
