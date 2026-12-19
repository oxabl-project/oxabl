//! The tools of `oxabl mcp` that start the worker command of `oxabl.toml`: `build`,
//! `xref`, `listing` and `debug_listing` (`docs/design/mcp-server.md`, "Tools that
//! start a worker").
//!
//! The worker command is code from the workspace folder, and MCP has no prompt to
//! ask the person, so these tools exist only when the server was started with
//! `--allow-build`. Each call runs `oxabl build` as a child process of this
//! server, so it has the configuration, the store, the cache and the workspace
//! lock of the command line, and a build that another process runs is never
//! started a second time.

use std::ffi::OsString;
use std::io::Read;
use std::path::{Component, Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

use oxabl_daemon::tools::Report;
use serde_json::{Value, json};

use super::{Control, INTERNAL_ERROR, INVALID_PARAMS, REQUEST_CANCELLED, RpcError};

/// The names of the tools, in the order they are listed.
const NAMES: [&str; 4] = ["build", "xref", "listing", "debug_listing"];

/// How long a build waits for the workspace lock that a build outside this
/// server holds.
const LOCK_WAIT: Duration = Duration::from_secs(30);

/// The most files one `build` call names.
const MAX_FILES: usize = 200;

/// The most bytes of standard output of the child that this server keeps. The
/// report of a build of tens of thousands of units is a few megabytes.
const MAX_STDOUT_BYTES: usize = 32 * 1024 * 1024;

/// The bytes of standard error that this server keeps, from its end.
const MAX_STDERR_BYTES: usize = 16 * 1024;

/// How long a stopped build gets to end on its own. A build lets its busy workers
/// finish their unit first, for the `cancel_grace` of the project (30 s by
/// default). After this time the build gets a second `SIGINT`, which makes it
/// stop its workers at once, so that they are not left behind.
const STOP_GRACE: Duration = Duration::from_secs(30);

/// How long the build gets after the second `SIGINT` before it is killed. It is
/// the last step: a killed `oxabl build` leaves its workers running.
const KILL_AFTER: Duration = Duration::from_secs(5);

// A call that ends the server waits for the build to stop (`super::EXIT_WAIT`).
const _: () = assert!(super::EXIT_WAIT.as_secs() > STOP_GRACE.as_secs() + KILL_AFTER.as_secs());

/// How often a running call looks at its cancellation and at its child.
const POLL: Duration = Duration::from_millis(50);

/// How often a running call tells the client that it still runs.
const HEARTBEAT: Duration = Duration::from_secs(5);

/// The most failed units, the most other units with messages, and the most messages of one
/// unit, that a build answer lists.
const MAX_FAILED_UNITS: usize = 20;
const MAX_UNIT_MESSAGES: usize = 20;
const MAX_NOTES: usize = 10;

/// The answer of a tool: the daemon's `ToolResult` as JSON.
type Answer = Result<Value, RpcError>;

pub(super) struct WorkerTools {
    root: PathBuf,
    program: PathBuf,
    lock_wait: Duration,
    stop_grace: Duration,
}

/// The descriptors of the tools that start a worker, in the shape of `oxabl/tools`.
pub(super) fn descriptors() -> Vec<Value> {
    let path = json!({
        "type": "string",
        "description": "An ABL file below the workspace root: absolute, or relative to the root."
    });
    let view = |name: &str, what: &str| {
        json!({
            "name": name,
            "description": format!(
                "{what} of one ABL file, from the OpenEdge compiler. Runs the worker command of \
                 oxabl.toml (an OpenEdge AVM, which can take a license seat) and writes no r-code. \
                 Needs [build.workers].command."
            ),
            "inputSchema": {
                "type": "object",
                "properties": {"path": path},
                "required": ["path"],
                "additionalProperties": false
            }
        })
    };
    vec![
        json!({
            "name": "build",
            "description": "Build the ABL project with `oxabl build`: compile the units that changed \
                and the units that depend on them, and write r-code to the project's output \
                ([build] in oxabl.toml). Runs the worker command of oxabl.toml (an OpenEdge AVM, \
                which can take a license seat). `files` names files to treat as changed; the units \
                that reach them compile too. The answer counts the units compiled, fetched from a \
                cache, up to date and failed, and lists the compiler messages of each failed unit. \
                A second call with nothing changed compiles nothing. Needs [build.workers].command.",
            "inputSchema": {
                "type": "object",
                "properties": {
                    "files": {
                        "type": "array",
                        "items": {"type": "string", "minLength": 1},
                        "maxItems": MAX_FILES,
                        "description": "Files to treat as changed: absolute, or relative to the \
                            workspace root. Default: only what changed on disk."
                    }
                },
                "additionalProperties": false
            }
        }),
        view("xref", "The XREF (text)"),
        view("listing", "The compiler listing"),
        view(
            "debug_listing",
            "The debug listing (the source with the includes expanded, each line numbered)",
        ),
    ]
}

/// Whether `name` is a tool that this module answers.
pub(super) fn handles(name: &str) -> bool {
    NAMES.contains(&name)
}

impl WorkerTools {
    /// The tools of the workspace at `root` (a canonical directory). They run this
    /// program as `oxabl build`.
    pub(super) fn new(root: PathBuf) -> Result<Self, String> {
        let program = std::env::current_exe()
            .map_err(|error| format!("cannot find the oxabl program to build with: {error}"))?;
        let marked = root.to_string_lossy();
        let lock_wait =
            oxabl_common::injected_limit_at(oxabl_common::panic_sites::MCP_LOCK_WAIT, &marked)
                .unwrap_or(LOCK_WAIT);
        let stop_grace =
            oxabl_common::injected_limit_at(oxabl_common::panic_sites::MCP_STOP_GRACE, &marked)
                .unwrap_or(STOP_GRACE);
        Ok(WorkerTools {
            lock_wait,
            stop_grace,
            root,
            program,
        })
    }

    /// Answer one call: `params` is `{"tool": name, ...arguments}`.
    pub(super) fn call(&self, params: &Value, control: &Control<'_>) -> Answer {
        let mut arguments = params.as_object().cloned().unwrap_or_default();
        let tool = arguments
            .remove("tool")
            .and_then(|tool| tool.as_str().map(str::to_string))
            .unwrap_or_default();
        match tool.as_str() {
            "build" => self.build(&arguments, control),
            "xref" => self.view("xref", &arguments, control),
            "listing" => self.view("listing", &arguments, control),
            "debug_listing" => self.view("debug-list", &arguments, control),
            other => Err(RpcError::new(
                INVALID_PARAMS,
                format!("unknown tool `{other}`"),
            )),
        }
    }

    fn build(&self, arguments: &serde_json::Map<String, Value>, control: &Control<'_>) -> Answer {
        let files = self.named_files(arguments)?;
        let mut args = self.base_args();
        args.extend(["--json", "--wait-lock"].map(OsString::from));
        args.push(self.lock_wait.as_secs().to_string().into());
        if !files.is_empty() {
            // `--files` takes every argument up to the next option, so it goes last.
            args.push("--files".into());
            args.extend(files.iter().map(OsString::from));
        }
        let finished = self.run(&args, control)?;
        Ok(answer(build_answer(&self.root, &finished, files.len())))
    }

    fn view(
        &self,
        kind: &str,
        arguments: &serde_json::Map<String, Value>,
        control: &Control<'_>,
    ) -> Answer {
        let file = self.view_file(arguments)?;
        let mut args = self.base_args();
        args.extend(["--view", kind, "--json"].map(OsString::from));
        args.push(file.into_os_string());
        let finished = self.run(&args, control)?;
        Ok(answer(view_answer(&finished)))
    }

    /// The child gets a pipe on its stdin and `--stop-on-stdin-eof`: the pipe
    /// closes when this server ends in any way, and the child then stops as a
    /// `SIGINT` does.
    fn base_args(&self) -> Vec<OsString> {
        vec![
            "build".into(),
            "--stop-on-stdin-eof".into(),
            "--root".into(),
            self.root.clone().into_os_string(),
        ]
    }

    /// The `files` argument, each file below the root. A file that is gone is
    /// allowed: a deleted file is a change.
    fn named_files(
        &self,
        arguments: &serde_json::Map<String, Value>,
    ) -> Result<Vec<PathBuf>, RpcError> {
        reject_unknown(arguments, &["files"])?;
        let Some(files) = arguments.get("files").filter(|files| !files.is_null()) else {
            return Ok(Vec::new());
        };
        let Some(files) = files.as_array() else {
            return Err(invalid("`files` must be a list of paths"));
        };
        if files.len() > MAX_FILES {
            return Err(invalid(format!(
                "`files` names {} files; the most is {MAX_FILES}",
                files.len()
            )));
        }
        files
            .iter()
            .map(|file| {
                let text = file
                    .as_str()
                    .filter(|text| !text.trim().is_empty())
                    .ok_or_else(|| invalid("`files` must be a list of paths"))?;
                inside(&self.root, text).map_err(invalid)
            })
            .collect()
    }

    /// The `path` argument of a view: an existing file below the root.
    fn view_file(&self, arguments: &serde_json::Map<String, Value>) -> Result<PathBuf, RpcError> {
        reject_unknown(arguments, &["path"])?;
        let Some(path) = arguments.get("path").and_then(Value::as_str) else {
            return Err(invalid("`path` is required"));
        };
        let file = inside(&self.root, path).map_err(invalid)?;
        if file.is_file() {
            Ok(file)
        } else {
            Err(invalid(format!("{path} is not a file")))
        }
    }

    /// Run `oxabl` with `args` in the root and wait for it. A cancellation sends
    /// the child `SIGINT`, as the command line's own cancel does, a second one
    /// after [`STOP_GRACE`], and kills it only when it still runs [`KILL_AFTER`]
    /// later.
    fn run(&self, args: &[OsString], control: &Control<'_>) -> Result<Finished, RpcError> {
        let mut command = Command::new(&self.program);
        command
            .args(args)
            .current_dir(&self.root)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        let mut child = command.spawn().map_err(|error| {
            RpcError::new(
                INTERNAL_ERROR,
                format!("cannot start {}: {error}", self.program.display()),
            )
        })?;
        let stdout = read_in_thread(child.stdout.take(), MAX_STDOUT_BYTES, Keep::Start);
        let stderr = read_in_thread(child.stderr.take(), MAX_STDERR_BYTES, Keep::End);
        let status = wait(&mut child, control, self.stop_grace);
        let (stdout, overflow) = stdout.recv().unwrap_or_default();
        let (stderr, _) = stderr.recv().unwrap_or_default();
        match status {
            Waited::Cancelled => Err(RpcError::new(REQUEST_CANCELLED, "the call was cancelled")),
            Waited::Failed(error) => Err(RpcError::new(INTERNAL_ERROR, error)),
            Waited::Ended(code) => Ok(Finished {
                code,
                stdout,
                stderr: String::from_utf8_lossy(&stderr).trim().to_string(),
                overflow,
            }),
        }
    }
}

fn invalid(message: impl Into<String>) -> RpcError {
    RpcError::new(INVALID_PARAMS, message)
}

fn reject_unknown(
    arguments: &serde_json::Map<String, Value>,
    known: &[&str],
) -> Result<(), RpcError> {
    match arguments.keys().find(|key| !known.contains(&key.as_str())) {
        Some(key) => Err(invalid(format!(
            "`{key}` is not an argument of this tool (arguments: {})",
            known.join(", ")
        ))),
        None => Ok(()),
    }
}

/// `path` as an absolute path below `root` with its links followed. Its last
/// part may be missing, but no `..` may stand in the part that is missing: a
/// path outside the root is refused before any file is read.
fn inside(root: &Path, path: &str) -> Result<PathBuf, String> {
    let joined = root.join(path);
    let mut existing = joined.as_path();
    let mut missing: Vec<&std::ffi::OsStr> = Vec::new();
    let real = loop {
        match oxabl_common::canonical_path(existing) {
            Ok(real) => break real,
            Err(_) => match (existing.file_name(), existing.parent()) {
                (Some(name), Some(parent)) if name != ".." => {
                    missing.push(name);
                    existing = parent;
                }
                _ => return Err(format!("{path} is outside the workspace")),
            },
        }
    };
    let mut full = real;
    full.extend(missing.iter().rev());
    let clean = full.components().all(|part| part != Component::ParentDir);
    if clean && full.starts_with(root) {
        Ok(full)
    } else {
        Err(format!("{path} is outside the workspace"))
    }
}

/// What a child printed and how it ended.
#[derive(Default)]
struct Finished {
    /// The exit code; `None` for a child that a signal ended.
    code: Option<i32>,
    stdout: Vec<u8>,
    stderr: String,
    /// Standard output was longer than [`MAX_STDOUT_BYTES`].
    overflow: bool,
}

enum Waited {
    Ended(Option<i32>),
    Cancelled,
    Failed(String),
}

/// Which end of a stream a reader keeps when it is longer than its limit.
#[derive(Clone, Copy)]
enum Keep {
    Start,
    End,
}

/// Read `stream` to its end on a thread of its own and send what it read, with
/// whether more was left out, so that a full pipe never stops the child.
fn read_in_thread(
    stream: Option<impl Read + Send + 'static>,
    limit: usize,
    keep: Keep,
) -> mpsc::Receiver<(Vec<u8>, bool)> {
    // The thread sends once, so one place keeps its send from ever waiting.
    let (sender, receiver) = mpsc::sync_channel(1);
    std::thread::spawn(move || {
        let mut kept = Vec::new();
        let mut cut = false;
        if let Some(mut stream) = stream {
            let mut buffer = [0_u8; 16 * 1024];
            while let Ok(count) = stream.read(&mut buffer) {
                if count == 0 {
                    break;
                }
                kept.extend_from_slice(&buffer[..count]);
                if kept.len() > limit {
                    cut = true;
                    match keep {
                        Keep::Start => kept.truncate(limit),
                        Keep::End => {
                            let extra = kept.len() - limit;
                            kept.drain(..extra);
                        }
                    }
                }
            }
        }
        sender.send((kept, cut)).ok();
    });
    receiver
}

/// Wait for `child`, looking at the cancellation of the call every [`POLL`].
fn wait(child: &mut Child, control: &Control<'_>, stop_grace: Duration) -> Waited {
    let started = Instant::now();
    let mut next_report = HEARTBEAT;
    let mut stopped_at: Option<Instant> = None;
    let mut second_at: Option<Instant> = None;
    loop {
        match child.try_wait() {
            Ok(Some(status)) => {
                return match stopped_at {
                    Some(_) => Waited::Cancelled,
                    None => Waited::Ended(status.code()),
                };
            }
            Ok(None) => {}
            Err(error) => return Waited::Failed(format!("cannot wait for the build: {error}")),
        }
        if control.is_cancelled() && stopped_at.is_none() {
            stopped_at = Some(Instant::now());
            interrupt(child);
        }
        stop_further(child, stopped_at, stop_grace, &mut second_at);
        if started.elapsed() >= next_report {
            control.waiting(started.elapsed());
            next_report += HEARTBEAT;
        }
        std::thread::sleep(POLL);
    }
}

/// The steps after the first stop: the second one after [`STOP_GRACE`], and a
/// kill [`KILL_AFTER`] after that.
fn stop_further(
    child: &mut Child,
    stopped_at: Option<Instant>,
    stop_grace: Duration,
    second_at: &mut Option<Instant>,
) {
    let Some(stopped_at) = stopped_at else {
        return;
    };
    match *second_at {
        None if stopped_at.elapsed() >= stop_grace => {
            *second_at = Some(Instant::now());
            interrupt_again(child);
        }
        Some(at) if at.elapsed() >= KILL_AFTER => {
            child.kill().ok();
        }
        _ => {}
    }
}

/// The stop of `child` that `oxabl build` answers by letting its busy workers
/// finish their unit and then stopping them. On Unix it is `SIGINT`. Windows
/// cannot send one to another process, so the pipe on the child's standard input
/// closes: the child watches it for the same stop (`--stop-on-stdin-eof`).
#[cfg(unix)]
fn interrupt(child: &mut Child) {
    let stopped = i32::try_from(child.id())
        .ok()
        .and_then(rustix::process::Pid::from_raw)
        .is_some_and(|pid| {
            rustix::process::kill_process(pid, rustix::process::Signal::INT).is_ok()
        });
    if !stopped {
        eprintln!(
            "oxabl mcp: cannot send SIGINT to the build (pid {})",
            child.id()
        );
    }
}

#[cfg(windows)]
fn interrupt(child: &mut Child) {
    drop(child.stdin.take());
}

/// The second stop, which makes `oxabl build` stop its workers at once. On Unix it
/// is a second `SIGINT`. On Windows a second close has no effect, so the build
/// ends here. Each worker is in a job of its own that ends with the build, so no
/// worker is left behind.
#[cfg(unix)]
fn interrupt_again(child: &mut Child) {
    interrupt(child);
}

#[cfg(windows)]
fn interrupt_again(child: &mut Child) {
    child.kill().ok();
}

/// The JSON of a `ToolResult`.
fn answer((text, truncated, is_error): (String, bool, bool)) -> Value {
    json!({"text": text, "truncated": truncated, "is_error": is_error})
}

/// What a tool says when its child did not do the work: the reason, as an error
/// result that the agent can read.
fn failure(finished: &Finished) -> (String, bool, bool) {
    let reason = if finished.stderr.is_empty() {
        match finished.code {
            Some(code) => format!("oxabl build exited with code {code} and no message"),
            None => "oxabl build was ended by a signal".to_string(),
        }
    } else {
        finished.stderr.clone()
    };
    let text = match finished.code {
        Some(3) if finished.stderr.contains("another oxabl build") => format!(
            "a build of this workspace is running, so this call did not build: {reason}\n\
             Ask again when it has ended."
        ),
        Some(130) => format!("the build was stopped by another build or a signal: {reason}"),
        _ => format!("the call did not run: {reason}"),
    };
    let mut report = Report::new();
    report.push(&text);
    let result = report.finish("Read the message.");
    (result.text, result.truncated, true)
}

fn json_of(finished: &Finished) -> Option<Value> {
    if finished.overflow {
        return None;
    }
    serde_json::from_slice(&finished.stdout).ok()
}

/// The answer of `build`: the counts, the messages of each failed unit, then
/// the messages of the other units, up-to-date units included.
fn build_answer(root: &Path, finished: &Finished, named: usize) -> (String, bool, bool) {
    let report = match finished.code {
        Some(0 | 1) => json_of(finished),
        _ => return failure(finished),
    };
    let Some(report) = report else {
        return (
            "the build ran, but its report is too large or unreadable; the compiled r-code is \
             in the project's output. Run `oxabl build` in a terminal to see it."
                .to_string(),
            true,
            true,
        );
    };
    let mut lines = Report::new();
    let summary = &report["summary"];
    let count = |name: &str| summary[name].as_u64().unwrap_or(0);
    lines.push(&format!(
        "Build of {} {}: {} compiled, {} fetched from a cache, {} up to date, {} failed{}.",
        root.display(),
        if finished.code == Some(0) {
            "succeeded"
        } else {
            "failed"
        },
        count("compiled"),
        count("fetched"),
        count("up_to_date"),
        count("failed"),
        match count("skipped") {
            0 => String::new(),
            skipped => format!(", {skipped} skipped (they cannot compile where they are)"),
        },
    ));
    if named > 0 {
        lines.push(&format!(
            "{named} named file{} treated as changed, with the units that reach {}.",
            if named == 1 { "" } else { "s" },
            if named == 1 { "it" } else { "them" },
        ));
    }
    push_notes(&mut lines, &report["notes"]);
    push_failed(&mut lines, &report["units"]);
    push_warnings(&mut lines, &report["units"]);
    let result = lines.finish("Fix the first failed units and build again.");
    (result.text, result.truncated, false)
}

fn push_notes(lines: &mut Report, notes: &Value) {
    let notes = notes.as_array().map_or(&[][..], Vec::as_slice);
    for note in notes.iter().take(MAX_NOTES) {
        lines.push(&format!("note: {}", note.as_str().unwrap_or_default()));
    }
    if notes.len() > MAX_NOTES {
        lines.mark_limited();
        lines.push(&format!(
            "note: {} more notes not shown",
            notes.len() - MAX_NOTES
        ));
    }
}

/// The failed units with their messages, bounded.
fn push_failed(lines: &mut Report, units: &Value) {
    let failed: Vec<&Value> = units
        .as_array()
        .into_iter()
        .flatten()
        .filter(|unit| unit["status"] == "fail")
        .collect();
    for unit in failed.iter().take(MAX_FAILED_UNITS) {
        lines.push(&format!("failed: {}", unit["path"].as_str().unwrap_or("?")));
        let messages = unit["messages"].as_array().map_or(&[][..], Vec::as_slice);
        for message in messages.iter().take(MAX_UNIT_MESSAGES) {
            lines.push(&format!("  {}", build_message(message)));
        }
        if messages.len() > MAX_UNIT_MESSAGES {
            lines.mark_limited();
            lines.push(&format!(
                "  {} more messages not shown",
                messages.len() - MAX_UNIT_MESSAGES
            ));
        }
    }
    if failed.len() > MAX_FAILED_UNITS {
        lines.mark_limited();
        lines.push(&format!(
            "{} more failed units not shown",
            failed.len() - MAX_FAILED_UNITS
        ));
    }
}

/// The units that did not fail and have compiler messages, with them,
/// bounded. An up-to-date unit keeps the messages of its last compile.
fn push_warnings(lines: &mut Report, units: &Value) {
    let warned: Vec<&Value> = units
        .as_array()
        .into_iter()
        .flatten()
        .filter(|unit| unit["status"] != "fail")
        .filter(|unit| unit["messages"].as_array().is_some_and(|m| !m.is_empty()))
        .collect();
    for unit in warned.iter().take(MAX_FAILED_UNITS) {
        let state = match unit["status"].as_str() {
            Some("up-to-date") => "up to date",
            Some("ok") if unit["source"] != "compiled" => "fetched",
            Some("ok") => "compiled",
            Some(other) => other,
            None => "?",
        };
        lines.push(&format!(
            "messages: {} ({state})",
            unit["path"].as_str().unwrap_or("?")
        ));
        let messages = unit["messages"].as_array().map_or(&[][..], Vec::as_slice);
        for message in messages.iter().take(MAX_UNIT_MESSAGES) {
            lines.push(&format!("  {}", build_message(message)));
        }
        if messages.len() > MAX_UNIT_MESSAGES {
            lines.mark_limited();
            lines.push(&format!(
                "  {} more messages not shown",
                messages.len() - MAX_UNIT_MESSAGES
            ));
        }
    }
    if warned.len() > MAX_FAILED_UNITS {
        lines.mark_limited();
        lines.push(&format!(
            "{} more units with messages not shown",
            warned.len() - MAX_FAILED_UNITS
        ));
    }
}

/// ` (number)` for a compiler message that has a number.
fn number_suffix(number: &Value) -> String {
    match number.as_u64() {
        Some(number) if number > 0 => format!(" ({number})"),
        _ => String::new(),
    }
}

/// `file:row:column: severity: text (number)`, as `oxabl_compile` writes a message.
fn build_message(message: &Value) -> String {
    let place = match (message["row"].as_u64(), message["column"].as_u64()) {
        (Some(row), Some(column)) if row > 0 => format!(":{row}:{column}"),
        _ => String::new(),
    };
    format!(
        "{}{place}: {}: {}{}",
        message["file"].as_str().unwrap_or("?"),
        message["type"].as_str().unwrap_or("error"),
        message["text"].as_str().unwrap_or_default(),
        number_suffix(&message["number"])
    )
}

/// The answer of a view: the notes and messages first, then the text of the view.
fn view_answer(finished: &Finished) -> (String, bool, bool) {
    let document = match finished.code {
        Some(0 | 1) => json_of(finished),
        _ => return failure(finished),
    };
    let Some(view) = document else {
        return (
            "the compile ran, but its output is too large or unreadable".to_string(),
            true,
            true,
        );
    };
    let unit = view["unit"].as_str().unwrap_or("?");
    let mut lines = Report::new();
    lines.push(&format!(
        "The compiler's {} view of {unit}. No r-code was written.",
        view["view"].as_str().unwrap_or("?")
    ));
    for note in view["notes"].as_array().into_iter().flatten() {
        lines.push(&format!("note: {}", note.as_str().unwrap_or_default()));
    }
    for message in view["messages"]
        .as_array()
        .into_iter()
        .flatten()
        .take(MAX_UNIT_MESSAGES)
    {
        lines.push(&view_message(message, unit));
    }
    match view["output"].as_str() {
        Some(text) => {
            lines.push("---");
            lines.push(text);
        }
        None => {
            lines.push(&format!("The compiler wrote no output for {unit}."));
        }
    }
    let result = lines.finish("Ask about a smaller file.");
    (result.text, result.truncated, false)
}

fn view_message(message: &Value, unit: &str) -> String {
    let place = match (message["line"].as_u64(), message["column"].as_u64()) {
        (Some(line), Some(column)) if line > 0 => format!(":{line}:{column}"),
        _ => String::new(),
    };
    let file = message["file"]
        .as_str()
        .filter(|file| !file.is_empty())
        .unwrap_or(unit);
    format!(
        "{file}{place}: {}: {}{}",
        message["severity"].as_str().unwrap_or("error"),
        message["text"].as_str().unwrap_or_default(),
        number_suffix(&message["number"])
    )
}
