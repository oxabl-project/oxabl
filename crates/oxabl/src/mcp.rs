//! `oxabl mcp`: a Model Context Protocol server over stdio, so a coding agent can
//! ask oxabl about ABL code with no editor (`docs/design/mcp-server.md`).
//!
//! This is only an adapter. The tools, their schemas and their answers live in the
//! daemon (`oxabl_daemon::tools`); the server speaks MCP to the agent and
//! `oxabl/tools` and `oxabl/tool` to the daemon, which it finds and starts as
//! `oxabl lsp` does.

use std::cell::Cell;
use std::collections::HashMap;
use std::io::{BufRead, Read, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, mpsc};
use std::time::Duration;

use serde_json::{Value, json};

#[cfg(unix)]
mod build;

/// The versions of the protocol this server speaks, newest first. The server
/// answers `initialize` with the version the client asked for when it is in the
/// list, and with the newest otherwise.
const PROTOCOL_VERSIONS: [&str; 3] = ["2025-06-18", "2025-03-26", "2024-11-05"];

/// The longest message the server reads, in bytes.
const MAX_MESSAGE_BYTES: u64 = 16 * 1024 * 1024;

/// JSON-RPC error codes.
const PARSE_ERROR: i64 = -32700;
const INVALID_REQUEST: i64 = -32600;
const METHOD_NOT_FOUND: i64 = -32601;
const INVALID_PARAMS: i64 = -32602;
const INTERNAL_ERROR: i64 = -32603;
/// The code of a request that its sender cancelled. The server sends no answer to
/// such a request, so only a backend's error carries it.
const REQUEST_CANCELLED: i64 = -32800;

/// The calls that wait for the worker, and the lines that wait for the protocol
/// thread. A client that sends more waits (its lines) or is refused (its calls).
const MAX_QUEUED_CALLS: usize = 256;
const MAX_QUEUED_LINES: usize = 256;

/// The longest the end of the input waits for the worker to stop its call. A
/// build gets a `SIGINT`, a second one and then `SIGKILL` (`mcp/build.rs`), and
/// the server ends only after the build, so that no build is left with no owner.
const EXIT_WAIT: Duration = Duration::from_secs(40);

/// What the agent is told about the tools, in the answer to `initialize`.
const INSTRUCTIONS: &str = "Questions about Progress ABL (OpenEdge 4GL) code. Give a path \
    absolute or relative to the workspace root. A line and a column count from 1. An answer \
    says when it is cut or can be incomplete.";

/// A JSON-RPC error that goes back to the client.
#[derive(Debug, PartialEq)]
struct RpcError {
    code: i64,
    message: String,
}

impl RpcError {
    fn new(code: i64, message: impl Into<String>) -> Self {
        RpcError {
            code,
            message: message.into(),
        }
    }
}

/// What a call may be told by the server, and what it tells back, while it waits.
struct Control<'a> {
    cancelled: &'a AtomicBool,
    waiting: &'a dyn Fn(Duration),
}

impl Control<'_> {
    /// The client cancelled the call, or went away: stop waiting and give no
    /// answer.
    fn is_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Relaxed)
    }

    /// The call has waited `elapsed` for the daemon and goes on waiting. The server
    /// turns it into a progress notification when the client asked for one.
    fn waiting(&self, elapsed: Duration) {
        (self.waiting)(elapsed);
    }
}

/// What the server asks of the daemon. It runs on one worker thread, one call at a
/// time, so the protocol thread can read a cancellation while a call waits.
trait Backend: Send {
    /// The tools, each with its name, description and input schema.
    fn tools(&mut self, control: &Control<'_>) -> Result<Vec<Value>, RpcError>;
    /// Answer one call: `params` is `{"tool": name, ...arguments}`, and the result is
    /// the daemon's `ToolResult`. Returns soon after `control` says the call was
    /// cancelled.
    fn call(&mut self, params: Value, control: &Control<'_>) -> Result<Value, RpcError>;
}

/// A request for the worker: it needs the daemon.
struct Job {
    id: Value,
    method: String,
    params: Value,
    cancelled: Arc<AtomicBool>,
}

/// The requests that wait for an answer, by the JSON text of their `id`.
type InFlight = Arc<Mutex<HashMap<String, Arc<AtomicBool>>>>;

/// The lines of stdout. Both threads write, so one lock keeps each line whole.
struct Output<W: Write> {
    writer: Mutex<W>,
}

impl<W: Write> Output<W> {
    fn send(&self, message: &Value) -> std::io::Result<()> {
        let mut writer = self
            .writer
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        // One line, with no line break inside: `to_string` writes none.
        writeln!(writer, "{message}")?;
        writer.flush()
    }
}

/// The tools methods, with the daemon behind them.
struct Tools<B: Backend> {
    backend: B,
    /// The tools, asked of the daemon once.
    tools: Option<Vec<Value>>,
}

impl<B: Backend> Tools<B> {
    fn dispatch(
        &mut self,
        method: &str,
        params: Value,
        control: &Control<'_>,
    ) -> Result<Value, RpcError> {
        match method {
            "tools/list" => Ok(json!({"tools": self.tools(control)?})),
            _ => self.call_tool(params, control),
        }
    }

    fn tools(&mut self, control: &Control<'_>) -> Result<&[Value], RpcError> {
        if self.tools.is_none() {
            self.tools = Some(self.backend.tools(control)?);
        }
        Ok(self.tools.as_deref().unwrap_or_default())
    }

    fn call_tool(&mut self, params: Value, control: &Control<'_>) -> Result<Value, RpcError> {
        let Some(name) = params.get("name").and_then(Value::as_str) else {
            return Err(RpcError::new(INVALID_PARAMS, "`name` is required"));
        };
        if !self.tools(control)?.iter().any(|tool| tool["name"] == name) {
            return Err(RpcError::new(
                INVALID_PARAMS,
                format!("unknown tool `{name}`"),
            ));
        }
        let mut call = match params.get("arguments") {
            None | Some(Value::Null) => serde_json::Map::new(),
            Some(Value::Object(arguments)) => arguments.clone(),
            Some(_) => {
                return Err(RpcError::new(
                    INVALID_PARAMS,
                    "`arguments` must be an object",
                ));
            }
        };
        // The tool name wins over an argument of the same name.
        call.insert("tool".to_string(), json!(name));
        let result = self.backend.call(Value::Object(call), control)?;
        let text = result["text"].as_str().unwrap_or_default();
        Ok(json!({
            "content": [{"type": "text", "text": text}],
            "isError": result["is_error"].as_bool().unwrap_or(false),
        }))
    }
}

fn failure(id: &Value, code: i64, message: &str) -> Value {
    json!({"jsonrpc": "2.0", "id": id, "error": {"code": code, "message": message}})
}

fn answer(id: &Value, result: Result<Value, RpcError>) -> Value {
    match result {
        Ok(result) => json!({"jsonrpc": "2.0", "id": id, "result": result}),
        Err(error) => failure(id, error.code, &error.message),
    }
}

fn initialize(params: &Value) -> Value {
    let wanted = params["protocolVersion"].as_str();
    let version = PROTOCOL_VERSIONS
        .iter()
        .find(|known| Some(**known) == wanted)
        .unwrap_or(&PROTOCOL_VERSIONS[0]);
    json!({
        "protocolVersion": version,
        "capabilities": {"tools": {"listChanged": false}},
        "serverInfo": {"name": "oxabl", "version": env!("CARGO_PKG_VERSION")},
        "instructions": INSTRUCTIONS,
    })
}

/// What the reading thread found on the input.
enum Incoming {
    Line(String),
    /// A line that is not UTF-8: the client gets a parse error and the server
    /// reads on.
    NotUtf8,
    /// The input ended: the client is gone, or asks the server to stop.
    End,
    /// The input cannot be read on: a line over [`MAX_MESSAGE_BYTES`] (its end
    /// cannot be found without reading it all), or an input error.
    Failed(String),
}

/// Read the next message: one line.
fn read_line(input: &mut impl BufRead) -> Incoming {
    let mut line = Vec::new();
    let read = match input
        .by_ref()
        .take(MAX_MESSAGE_BYTES + 1)
        .read_until(b'\n', &mut line)
    {
        Ok(read) => read,
        Err(error) => return Incoming::Failed(error.to_string()),
    };
    if read == 0 {
        return Incoming::End;
    }
    if line.len() as u64 > MAX_MESSAGE_BYTES {
        return Incoming::Failed(format!(
            "a message is longer than {MAX_MESSAGE_BYTES} bytes"
        ));
    }
    String::from_utf8(line).map_or(Incoming::NotUtf8, Incoming::Line)
}

/// The progress notification of a call that waits: `progress` grows with each one,
/// as the protocol wants.
fn progress_notification(token: &Value, progress: u64, elapsed: Duration) -> Value {
    json!({
        "jsonrpc": "2.0",
        "method": "notifications/progress",
        "params": {
            "progressToken": token,
            "progress": progress,
            "message": format!("waiting for oxabl: {} s", elapsed.as_secs()),
        }
    })
}

/// The worker: runs the requests that need the daemon, one at a time, and writes
/// their answers. A request that was cancelled gets no answer.
fn work<B: Backend, W: Write>(
    backend: B,
    jobs: &mpsc::Receiver<Job>,
    output: &Output<W>,
    in_flight: &InFlight,
) {
    let mut tools = Tools {
        backend,
        tools: None,
    };
    while let Ok(job) = jobs.recv() {
        if job.cancelled.load(Ordering::Relaxed) {
            forget(in_flight, &job.id);
            continue;
        }
        let token = job.params["_meta"]["progressToken"].clone();
        let beats = Cell::new(0_u64);
        let waiting = |elapsed: Duration| {
            if !token.is_null() {
                beats.set(beats.get() + 1);
                output
                    .send(&progress_notification(&token, beats.get(), elapsed))
                    .ok();
            }
        };
        let control = Control {
            cancelled: &job.cancelled,
            waiting: &waiting,
        };
        let result = tools.dispatch(&job.method, job.params.clone(), &control);
        forget(in_flight, &job.id);
        if !job.cancelled.load(Ordering::Relaxed) {
            output.send(&answer(&job.id, result)).ok();
        }
    }
}

/// The request `id` no longer waits.
fn forget(in_flight: &InFlight, id: &Value) {
    in_flight
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
        .remove(&id.to_string());
}

/// The protocol thread: reads each message at once, answers what needs no daemon,
/// and hands the rest to the worker. It never waits for a call, so it reads a
/// cancellation, a `ping` and the end of the input while a call runs.
struct Protocol<W: Write> {
    output: Arc<Output<W>>,
    jobs: mpsc::SyncSender<Job>,
    in_flight: InFlight,
}

impl<W: Write> Protocol<W> {
    fn handle(&self, line: &str) -> std::io::Result<()> {
        let message: Value = match serde_json::from_str(line) {
            Ok(message) => message,
            Err(error) => {
                return self
                    .output
                    .send(&failure(&Value::Null, PARSE_ERROR, &error.to_string()));
            }
        };
        let Some(object) = message.as_object() else {
            return self.output.send(&failure(
                &Value::Null,
                INVALID_REQUEST,
                "a message is one JSON object",
            ));
        };
        let id = object.get("id");
        let Some(method) = object.get("method").and_then(Value::as_str) else {
            // A response or a malformed message: this server sends no request.
            return match id {
                Some(id) => {
                    self.output
                        .send(&failure(id, INVALID_REQUEST, "a request has a method"))
                }
                None => Ok(()),
            };
        };
        let params = object.get("params").cloned().unwrap_or(Value::Null);
        match (method, id) {
            ("notifications/cancelled", _) => {
                self.cancel(&params["requestId"]);
                Ok(())
            }
            // A request that has no id is a notification: no answer, not even an
            // error.
            (_, None) => Ok(()),
            ("initialize", Some(id)) => self.output.send(&answer(id, Ok(initialize(&params)))),
            ("ping", Some(id)) => self.output.send(&answer(id, Ok(json!({})))),
            ("tools/list" | "tools/call", Some(id)) => {
                let cancelled = Arc::new(AtomicBool::new(false));
                self.in_flight
                    .lock()
                    .unwrap_or_else(|poisoned| poisoned.into_inner())
                    .insert(id.to_string(), Arc::clone(&cancelled));
                let job = Job {
                    id: id.clone(),
                    method: method.to_string(),
                    params,
                    cancelled,
                };
                // The queue is bounded, and the protocol thread must never wait on
                // it: a full queue refuses the call, so a cancellation is still read.
                match self.jobs.try_send(job) {
                    Ok(()) => Ok(()),
                    Err(mpsc::TrySendError::Full(job)) => {
                        forget(&self.in_flight, &job.id);
                        self.output.send(&failure(
                            &job.id,
                            INTERNAL_ERROR,
                            "too many calls wait for the oxabl daemon; ask again later",
                        ))
                    }
                    // The worker is gone only when the process ends.
                    Err(mpsc::TrySendError::Disconnected(_)) => Ok(()),
                }
            }
            (other, Some(id)) => self.output.send(&failure(
                id,
                METHOD_NOT_FOUND,
                &format!("method `{other}` is not supported"),
            )),
        }
    }

    /// `notifications/cancelled`: stop the request, and send no answer to it. An
    /// `id` that no request waits for is ignored.
    fn cancel(&self, request_id: &Value) {
        if let Some(flag) = self
            .in_flight
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .get(&request_id.to_string())
        {
            flag.store(true, Ordering::Relaxed);
        }
    }

    /// The client is gone: stop every call that waits.
    fn cancel_all(&self) {
        for flag in self
            .in_flight
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .values()
        {
            flag.store(true, Ordering::Relaxed);
        }
    }
}

/// Serve MCP on `input` and `output` until the input ends.
///
/// Three threads. One reads the input and never waits for anything else. This one
/// reads what the first found, answers `initialize` and `ping`, and passes
/// `tools/*` to the third, the worker, which asks the daemon, one call at a time.
/// So a client that gave up on a call can cancel it, and a client that went away
/// ends the server, while a call still waits. The end of the input cancels the
/// calls and ends the server when they have stopped (a call that runs a child
/// process stops it first, for at most [`EXIT_WAIT`]): no answer is sent to a
/// request that was not answered by then.
fn serve<B, R, W>(backend: B, mut input: R, output: W) -> std::io::Result<()>
where
    B: Backend + 'static,
    R: BufRead + Send + 'static,
    W: Write + Send + 'static,
{
    let output = Arc::new(Output {
        writer: Mutex::new(output),
    });
    let in_flight: InFlight = Arc::default();
    let (jobs, job_queue) = mpsc::sync_channel(MAX_QUEUED_CALLS);
    // The worker sends once when it ends.
    let (worker_ended, worker_end) = mpsc::sync_channel(1);
    {
        let (output, in_flight) = (Arc::clone(&output), Arc::clone(&in_flight));
        std::thread::spawn(move || {
            work(backend, &job_queue, &output, &in_flight);
            worker_ended.send(()).ok();
        });
    }
    let (found, incoming) = mpsc::sync_channel(MAX_QUEUED_LINES);
    std::thread::spawn(move || {
        loop {
            let next = read_line(&mut input);
            let last = matches!(next, Incoming::End | Incoming::Failed(_));
            if found.send(next).is_err() || last {
                return;
            }
        }
    });
    let protocol = Protocol {
        output,
        jobs,
        in_flight,
    };
    let served = protocol.serve(&incoming);
    // The calls stop, and the worker ends when its queue is closed. Wait for it, so
    // that a call that runs a child process stops the child before this one ends.
    protocol.cancel_all();
    drop(protocol);
    worker_end.recv_timeout(EXIT_WAIT).ok();
    served
}

impl<W: Write> Protocol<W> {
    /// Handle the lines of `incoming` until the input ends or fails.
    fn serve(&self, incoming: &mpsc::Receiver<Incoming>) -> std::io::Result<()> {
        while let Ok(next) = incoming.recv() {
            match next {
                Incoming::Line(line) => {
                    let line = line.trim();
                    if !line.is_empty() {
                        self.handle(line)?;
                    }
                }
                Incoming::NotUtf8 => self.output.send(&failure(
                    &Value::Null,
                    PARSE_ERROR,
                    "the message is not valid UTF-8",
                ))?,
                Incoming::End => break,
                Incoming::Failed(reason) => return Err(std::io::Error::other(reason)),
            }
        }
        Ok(())
    }
}

/// A backend that adds the tools that start a worker (`build`, `xref`, `listing`
/// and `debug_listing`) to the tools of the daemon. They are answered here and
/// never reach the daemon.
#[cfg(unix)]
struct WithWorkerTools<B: Backend> {
    daemon: B,
    worker: build::WorkerTools,
}

#[cfg(unix)]
impl<B: Backend> Backend for WithWorkerTools<B> {
    fn tools(&mut self, control: &Control<'_>) -> Result<Vec<Value>, RpcError> {
        let mut tools = self.daemon.tools(control)?;
        tools.extend(build::descriptors());
        Ok(tools)
    }

    fn call(&mut self, params: Value, control: &Control<'_>) -> Result<Value, RpcError> {
        match params["tool"].as_str() {
            Some(name) if build::handles(name) => self.worker.call(&params, control),
            _ => self.daemon.call(params, control),
        }
    }
}

/// `oxabl mcp`: serve MCP over stdio for the workspace at `root`, or at the
/// current directory. With `allow_build` the tools that start the worker command
/// of `oxabl.toml` are served too.
pub fn run(root: Option<&Path>, allow_build: bool) -> ExitCode {
    let root = match root {
        Some(root) => root.to_path_buf(),
        None => match std::env::current_dir() {
            Ok(cwd) => cwd,
            Err(error) => {
                eprintln!("oxabl mcp: cannot read the current directory: {error}");
                return ExitCode::FAILURE;
            }
        },
    };
    let root = match std::fs::canonicalize(&root) {
        Ok(root) if root.is_dir() => root,
        _ => {
            eprintln!("oxabl mcp: {} is not a directory", root.display());
            return ExitCode::FAILURE;
        }
    };
    let backend = match daemon::Daemon::new(root.clone()) {
        Ok(backend) => backend,
        Err(error) => {
            eprintln!("oxabl mcp: {error}");
            return ExitCode::FAILURE;
        }
    };
    let input = std::io::BufReader::new(std::io::stdin());
    let served = if allow_build {
        serve_with_workers(backend, root, input)
    } else {
        serve(backend, input, std::io::stdout())
    };
    match served {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("oxabl mcp: {error}");
            ExitCode::FAILURE
        }
    }
}

#[cfg(unix)]
fn serve_with_workers(
    daemon: daemon::Daemon,
    root: PathBuf,
    input: std::io::BufReader<std::io::Stdin>,
) -> std::io::Result<()> {
    let worker = build::WorkerTools::new(root).map_err(std::io::Error::other)?;
    serve(WithWorkerTools { daemon, worker }, input, std::io::stdout())
}

#[cfg(not(unix))]
fn serve_with_workers(
    _daemon: daemon::Daemon,
    _root: PathBuf,
    _input: std::io::BufReader<std::io::Stdin>,
) -> std::io::Result<()> {
    Err(std::io::Error::other(
        "--allow-build needs `oxabl build`, which is not available on Windows; run oxabl in WSL",
    ))
}

/// The daemon side: a connection to the daemon of the workspace, made when the
/// first question needs it and made again when the daemon went away.
#[cfg(unix)]
mod daemon {
    use std::os::unix::net::UnixStream;
    use std::time::{Duration, Instant};

    use lsp_server::{Connection, Message, Request, RequestId};
    use oxabl_daemon::listener::ClientThreads;
    use oxabl_daemon_protocol::{ClientKind, HandshakeRequest, method};

    use super::{
        Backend, Control, INTERNAL_ERROR, PathBuf, REQUEST_CANCELLED, RpcError, Value, json,
    };

    /// The longest wait for one answer. The first call of a large workspace can run
    /// a whole workspace pass.
    const ANSWER_LIMIT: Duration = Duration::from_secs(600);

    /// How often a waiting call looks at its cancellation.
    const POLL: Duration = Duration::from_millis(100);

    /// How long a request that never reached a live daemon is tried again, and the
    /// pause between tries.
    const RETRY_WINDOW: Duration = Duration::from_secs(5);
    const RETRY_PAUSE: Duration = Duration::from_millis(250);

    /// How often a waiting call reports that it still waits, so that a client that
    /// asked for progress keeps its own timeout from ending the call.
    const HEARTBEAT: Duration = Duration::from_secs(5);

    struct Link {
        connection: Connection,
        threads: ClientThreads,
        /// The process of the daemon that the link reaches.
        pid: u32,
    }

    impl Link {
        fn close(self) {
            drop(self.connection);
            self.threads.shutdown();
        }
    }

    pub(super) struct Daemon {
        root: PathBuf,
        link: Option<Link>,
        next_id: i32,
        answer_limit: Duration,
        heartbeat: Duration,
    }

    /// Why one attempt at a request failed.
    enum Failure {
        /// The request never reached a live daemon, so it ran nowhere: sending it
        /// again on a new connection cannot run it twice.
        NotRun(String),
        /// The daemon was alive when the request went out and the connection ended
        /// before the answer. The request may have run, and may be what stopped the
        /// daemon, so it is not sent again.
        Interrupted(String),
        /// The daemon did not answer within the limit.
        TimedOut,
        /// The client cancelled the call, or went away.
        Cancelled,
        /// The daemon answered with an error.
        Refused(RpcError),
    }

    /// Why no connection to a daemon was made.
    enum Unreachable {
        /// A daemon that is ending, such as one that was stopped, can still be
        /// found for a moment: look again.
        Ending(String),
        /// The daemon cannot be found or started, or it refused this client.
        Refused(String),
    }

    impl Daemon {
        pub(super) fn new(root: PathBuf) -> Result<Self, String> {
            if oxabl_daemon::socket_path_for(&root).is_err() {
                return Err(format!(
                    "no daemon socket can be named for {}",
                    root.display()
                ));
            }
            let marked = root.to_string_lossy();
            let limit =
                |site, default| oxabl_common::injected_limit_at(site, &marked).unwrap_or(default);
            Ok(Daemon {
                answer_limit: limit(oxabl_common::panic_sites::MCP_ANSWER_LIMIT, ANSWER_LIMIT),
                heartbeat: limit(oxabl_common::panic_sites::MCP_PROGRESS_INTERVAL, HEARTBEAT),
                root,
                link: None,
                next_id: 0,
            })
        }

        fn connect(&mut self, control: &Control<'_>) -> Result<(), Unreachable> {
            let registration = oxabl_lsp::locate_daemon(&self.root, "oxabl mcp")
                .map_err(|error| Unreachable::Refused(format!("{error:#}")))?;
            let stream = UnixStream::connect(&registration.socket_path).map_err(|error| {
                Unreachable::Ending(format!(
                    "could not connect to the oxabl daemon (pid {}) at {}: {error}",
                    registration.pid, registration.socket_path
                ))
            })?;
            let (connection, threads) = oxabl_daemon::connection_over(stream);
            self.link = Some(Link {
                connection,
                threads,
                pid: registration.pid,
            });
            let handshake = HandshakeRequest::new(ClientKind::Cli, self.root.to_string_lossy());
            let params = serde_json::to_value(handshake)
                .map_err(|error| Unreachable::Refused(error.to_string()))?;
            match self.attempt(method::HANDSHAKE, params, control) {
                Ok(_) => Ok(()),
                Err(Failure::NotRun(reason) | Failure::Interrupted(reason)) => {
                    Err(Unreachable::Ending(reason))
                }
                Err(Failure::TimedOut) => Err(Unreachable::Refused(
                    "the daemon did not answer the handshake".to_string(),
                )),
                Err(Failure::Cancelled) => Err(Unreachable::Refused("cancelled".to_string())),
                Err(Failure::Refused(error)) => Err(Unreachable::Refused(format!(
                    "the daemon refused the handshake: {}",
                    error.message
                ))),
            }
        }

        /// One request on the current link.
        fn attempt(
            &mut self,
            method: &str,
            params: Value,
            control: &Control<'_>,
        ) -> Result<Value, Failure> {
            let Some(link) = self.link.as_ref() else {
                return Err(Failure::NotRun("not connected".to_string()));
            };
            // A daemon that is gone before the request goes out never sees it.
            let closed = link
                .connection
                .receiver
                .try_recv()
                .is_err_and(|error| error.is_disconnected());
            if closed || has_ended(link.pid) {
                self.lose();
                return Err(Failure::NotRun("the daemon had exited".to_string()));
            }
            self.next_id += 1;
            let id = RequestId::from(self.next_id);
            let request = Request::new(id.clone(), method.to_string(), params);
            if link
                .connection
                .sender
                .send(Message::Request(request))
                .is_err()
            {
                self.lose();
                return Err(Failure::NotRun(
                    "the daemon closed the connection".to_string(),
                ));
            }
            self.await_answer(&id, control)
        }

        /// Wait for the answer to `id`, and look at the cancellation of the call
        /// each [`POLL`].
        fn await_answer(
            &mut self,
            id: &RequestId,
            control: &Control<'_>,
        ) -> Result<Value, Failure> {
            let started = Instant::now();
            let mut next_report = self.heartbeat;
            loop {
                let Some(link) = self.link.as_ref() else {
                    return Err(Failure::Interrupted("not connected".to_string()));
                };
                if control.is_cancelled() {
                    self.lose();
                    return Err(Failure::Cancelled);
                }
                let waited = started.elapsed();
                if waited >= self.answer_limit {
                    self.lose();
                    return Err(Failure::TimedOut);
                }
                if waited >= next_report {
                    control.waiting(waited);
                    next_report += self.heartbeat;
                }
                match link.connection.receiver.recv_timeout(POLL) {
                    Ok(Message::Response(response)) if response.id == *id => {
                        return match (response.result, response.error) {
                            (_, Some(error)) => Err(Failure::Refused(RpcError::new(
                                i64::from(error.code),
                                error.message,
                            ))),
                            (Some(result), None) => Ok(result),
                            (None, None) => Ok(Value::Null),
                        };
                    }
                    // The daemon sends a client of this kind nothing else, and the
                    // late answer of a request that this client gave up on.
                    Ok(_) => {}
                    Err(error) if error.is_timeout() => {}
                    Err(_) => {
                        self.lose();
                        return Err(Failure::Interrupted(
                            "the daemon closed the connection".to_string(),
                        ));
                    }
                }
            }
        }

        /// Drop the link after a failure, so the next request connects again. A
        /// request that the daemon still runs goes on there: its answer has no
        /// reader.
        fn lose(&mut self) {
            if let Some(link) = self.link.take() {
                link.close();
            }
        }

        /// A request, repeated on a new connection while it never reached a live
        /// daemon: one of another build that `oxabl lsp` replaced, one that exited,
        /// or one that is ending and still found for a moment. A request that was
        /// sent is never sent again: a timeout is not a lost connection, and a
        /// daemon that ended while it ran the request may have ended because of it.
        fn request(
            &mut self,
            method: &str,
            params: Value,
            control: &Control<'_>,
        ) -> Result<Value, RpcError> {
            let started = Instant::now();
            let mut refusals = 0;
            let mut last;
            loop {
                if self.link.is_none()
                    && let Err(reason) = self.connect(control)
                {
                    match reason {
                        Unreachable::Ending(reason) => last = reason,
                        Unreachable::Refused(reason) => {
                            refusals += 1;
                            last = reason;
                        }
                    }
                } else {
                    match self.attempt(method, params.clone(), control) {
                        Ok(result) => return Ok(result),
                        Err(Failure::NotRun(reason)) => last = reason,
                        Err(failure) => return Err(self.terminal(failure)),
                    }
                }
                if refusals >= 2 || started.elapsed() >= RETRY_WINDOW || control.is_cancelled() {
                    return Err(RpcError::new(
                        INTERNAL_ERROR,
                        format!("the oxabl daemon is not reachable: {last}"),
                    ));
                }
                std::thread::sleep(RETRY_PAUSE);
            }
        }

        /// The error for a request that was sent and not answered.
        fn terminal(&self, failure: Failure) -> RpcError {
            match failure {
                Failure::Refused(error) => error,
                Failure::Interrupted(reason) => RpcError::new(
                    INTERNAL_ERROR,
                    format!(
                        "the oxabl daemon ended while it ran this request ({reason}). The \
                         request is not sent again, because it may be what stopped the \
                         daemon. Ask again to start a new daemon."
                    ),
                ),
                Failure::TimedOut => RpcError::new(
                    INTERNAL_ERROR,
                    format!(
                        "the oxabl daemon did not answer within {} s. It may still run the \
                         request. Ask for less, such as one file or a longer query.",
                        self.answer_limit.as_secs()
                    ),
                ),
                Failure::Cancelled => RpcError::new(REQUEST_CANCELLED, "the request was cancelled"),
                Failure::NotRun(reason) => RpcError::new(INTERNAL_ERROR, reason),
            }
        }
    }

    /// Whether the process `pid` ended. A daemon that this process started and that
    /// waits to be reaped has ended, but `kill` still counts it as alive, so Linux
    /// reads its state too.
    fn has_ended(pid: u32) -> bool {
        if !oxabl_daemon::process_is_alive(pid) {
            return true;
        }
        #[cfg(target_os = "linux")]
        if let Ok(stat) = std::fs::read_to_string(format!("/proc/{pid}/stat")) {
            // The state is the first field after the command, which ends at the last `)`.
            let state = stat
                .rsplit_once(')')
                .and_then(|(_, rest)| rest.split_whitespace().next());
            return matches!(state, Some("Z" | "X"));
        }
        false
    }

    impl Backend for Daemon {
        fn tools(&mut self, control: &Control<'_>) -> Result<Vec<Value>, RpcError> {
            let answer = self.request(method::TOOLS, json!({}), control)?;
            match answer {
                Value::Array(tools) => Ok(tools),
                other => Err(RpcError::new(
                    INTERNAL_ERROR,
                    format!("the daemon listed its tools as {other}"),
                )),
            }
        }

        fn call(&mut self, params: Value, control: &Control<'_>) -> Result<Value, RpcError> {
            self.request(method::TOOL, params, control)
        }
    }
}

#[cfg(not(unix))]
mod daemon {
    use super::{Backend, Control, INTERNAL_ERROR, PathBuf, RpcError, Value};

    pub(super) struct Daemon;

    impl Daemon {
        pub(super) fn new(_root: PathBuf) -> Result<Self, String> {
            Err("the oxabl daemon needs Unix sockets and is not available on Windows yet; run oxabl in WSL".to_string())
        }
    }

    impl Backend for Daemon {
        fn tools(&mut self, _control: &Control<'_>) -> Result<Vec<Value>, RpcError> {
            Err(RpcError::new(INTERNAL_ERROR, "no daemon"))
        }

        fn call(&mut self, _params: Value, _control: &Control<'_>) -> Result<Value, RpcError> {
            Err(RpcError::new(INTERNAL_ERROR, "no daemon"))
        }
    }
}

#[cfg(test)]
mod tests {
    use std::io::BufReader;
    use std::time::Instant;

    use super::*;

    /// What a stub call does, by the tool it is asked for.
    struct Stub {
        /// Says that a `wait` call has started.
        started: mpsc::Sender<()>,
        /// Set when a `wait` call saw its cancellation.
        saw_cancel: Arc<AtomicBool>,
    }

    impl Backend for Stub {
        fn tools(&mut self, _control: &Control<'_>) -> Result<Vec<Value>, RpcError> {
            Ok(["echo", "wait", "beat"]
                .iter()
                .map(|name| json!({"name": name, "description": "d", "inputSchema": {}}))
                .collect())
        }

        fn call(&mut self, params: Value, control: &Control<'_>) -> Result<Value, RpcError> {
            match params["tool"].as_str() {
                // A daemon that does not answer: it ends only with the cancellation.
                Some("wait") => {
                    self.started.send(()).ok();
                    while !control.is_cancelled() {
                        std::thread::sleep(Duration::from_millis(5));
                    }
                    self.saw_cancel.store(true, Ordering::Relaxed);
                    Err(RpcError::new(REQUEST_CANCELLED, "cancelled"))
                }
                Some("beat") => {
                    control.waiting(Duration::from_secs(5));
                    control.waiting(Duration::from_secs(10));
                    Ok(json!({"text": "done", "truncated": false, "is_error": false}))
                }
                _ => Ok(json!({"text": params.to_string(), "truncated": false, "is_error": false})),
            }
        }
    }

    /// A reader that gets its bytes from a channel, and ends when the channel does.
    struct ChannelReader {
        chunks: mpsc::Receiver<Vec<u8>>,
        chunk: Vec<u8>,
        at: usize,
    }

    impl Read for ChannelReader {
        fn read(&mut self, out: &mut [u8]) -> std::io::Result<usize> {
            if self.at == self.chunk.len() {
                match self.chunks.recv() {
                    Ok(chunk) => (self.chunk, self.at) = (chunk, 0),
                    Err(_) => return Ok(0),
                }
            }
            let count = out.len().min(self.chunk.len() - self.at);
            out[..count].copy_from_slice(&self.chunk[self.at..self.at + count]);
            self.at += count;
            Ok(count)
        }
    }

    /// A writer that sends each line to a channel.
    struct ChannelWriter {
        lines: mpsc::Sender<String>,
        pending: Vec<u8>,
    }

    impl Write for ChannelWriter {
        fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
            self.pending.extend_from_slice(bytes);
            while let Some(end) = self.pending.iter().position(|byte| *byte == b'\n') {
                let line: Vec<u8> = self.pending.drain(..=end).collect();
                let line = String::from_utf8_lossy(&line[..end]).into_owned();
                self.lines.send(line).ok();
            }
            Ok(bytes.len())
        }

        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }

    /// A client of `serve` on channels.
    struct Wire {
        input: Option<mpsc::Sender<Vec<u8>>>,
        output: mpsc::Receiver<String>,
        ended: mpsc::Receiver<std::io::Result<()>>,
        started: mpsc::Receiver<()>,
        saw_cancel: Arc<AtomicBool>,
    }

    impl Wire {
        fn start() -> Wire {
            let (input, chunks) = mpsc::channel();
            let (lines, output) = mpsc::channel();
            let (started_tx, started) = mpsc::channel();
            let saw_cancel = Arc::new(AtomicBool::new(false));
            let backend = Stub {
                started: started_tx,
                saw_cancel: Arc::clone(&saw_cancel),
            };
            let reader = BufReader::new(ChannelReader {
                chunks,
                chunk: Vec::new(),
                at: 0,
            });
            let writer = ChannelWriter {
                lines,
                pending: Vec::new(),
            };
            let (done, ended) = mpsc::channel();
            std::thread::spawn(move || {
                done.send(serve(backend, reader, writer)).ok();
            });
            Wire {
                input: Some(input),
                output,
                ended,
                started,
                saw_cancel,
            }
        }

        fn send(&self, line: &str) {
            self.send_bytes(format!("{line}\n").into_bytes());
        }

        fn send_bytes(&self, bytes: Vec<u8>) {
            self.input
                .as_ref()
                .expect("the input is open")
                .send(bytes)
                .expect("the server reads");
        }

        /// The next message of the server.
        fn next(&self) -> Value {
            let line = self
                .output
                .recv_timeout(Duration::from_secs(10))
                .expect("the server wrote a line");
            serde_json::from_str(&line).expect("a JSON line")
        }

        /// Whether the server writes nothing for `wait`.
        fn silent_for(&self, wait: Duration) -> bool {
            self.output.recv_timeout(wait).is_err()
        }

        fn close(&mut self) {
            self.input = None;
        }

        /// Whether `serve` returned within `wait`.
        fn ended_within(&self, wait: Duration) -> Option<std::io::Result<()>> {
            self.ended.recv_timeout(wait).ok()
        }

        fn call(&self, id: u64, name: &str, extra: &Value) {
            let mut params = json!({"name": name, "arguments": {"path": "x"}});
            for (key, value) in extra.as_object().into_iter().flatten() {
                params[key] = value.clone();
            }
            self.send(
                &json!({"jsonrpc": "2.0", "id": id, "method": "tools/call", "params": params})
                    .to_string(),
            );
        }
    }

    #[test]
    fn initialize_names_the_version_and_the_tools_capability() {
        let wire = Wire::start();
        wire.send(
            r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2024-11-05"}}"#,
        );
        let answer = wire.next();
        assert_eq!(answer["id"], 1);
        assert_eq!(answer["result"]["protocolVersion"], "2024-11-05");
        assert!(answer["result"]["capabilities"]["tools"].is_object());
        wire.send(
            r#"{"jsonrpc":"2.0","id":2,"method":"initialize","params":{"protocolVersion":"1999-01-01"}}"#,
        );
        assert_eq!(
            wire.next()["result"]["protocolVersion"],
            PROTOCOL_VERSIONS[0]
        );
    }

    #[test]
    fn a_notification_gets_no_answer() {
        let wire = Wire::start();
        wire.send(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#);
        wire.send(r#"{"jsonrpc":"2.0","method":"nope"}"#);
        assert!(wire.silent_for(Duration::from_millis(200)));
        wire.send(r#"{"jsonrpc":"2.0","id":7,"method":"ping"}"#);
        assert_eq!(wire.next()["id"], 7, "the first answer is the ping's");
    }

    #[test]
    fn a_call_forwards_its_arguments_and_wraps_the_text() {
        let wire = Wire::start();
        wire.send(
            r#"{"jsonrpc":"2.0","id":"a","method":"tools/call","params":{"name":"echo","arguments":{"path":"x","tool":"other"}}}"#,
        );
        let answer = wire.next();
        assert_eq!(answer["id"], "a");
        assert_eq!(answer["result"]["isError"], false);
        let text = answer["result"]["content"][0]["text"]
            .as_str()
            .expect("text");
        let sent: Value = serde_json::from_str(text).expect("the params");
        assert_eq!(sent, json!({"tool": "echo", "path": "x"}));
    }

    #[test]
    fn a_bad_request_is_an_error_with_its_code() {
        let wire = Wire::start();
        let code = |line: &str| {
            wire.send(line);
            wire.next()["error"]["code"].as_i64()
        };
        assert_eq!(code("not json"), Some(PARSE_ERROR));
        assert_eq!(code("[1]"), Some(INVALID_REQUEST));
        assert_eq!(
            code(r#"{"jsonrpc":"2.0","id":1,"method":"nope"}"#),
            Some(METHOD_NOT_FOUND)
        );
        assert_eq!(
            code(r#"{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"nope"}}"#),
            Some(INVALID_PARAMS)
        );
        assert_eq!(
            code(r#"{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{}}"#),
            Some(INVALID_PARAMS)
        );
        assert_eq!(
            code(
                r#"{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"echo","arguments":[1]}}"#
            ),
            Some(INVALID_PARAMS)
        );
    }

    #[test]
    fn a_message_that_is_not_utf8_is_a_parse_error_and_the_server_reads_on() {
        let wire = Wire::start();
        wire.send_bytes(b"{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"\xff\xfe\"}\n".to_vec());
        let error = wire.next();
        assert_eq!(error["error"]["code"], PARSE_ERROR, "got {error}");
        assert_eq!(error["id"], Value::Null);
        wire.send(r#"{"jsonrpc":"2.0","id":2,"method":"ping"}"#);
        assert_eq!(wire.next()["id"], 2, "the server went on");
    }

    #[test]
    fn the_server_answers_each_line_and_stops_at_the_end_of_input() {
        let mut wire = Wire::start();
        wire.send(r#"{"jsonrpc":"2.0","id":1,"method":"ping"}"#);
        wire.send("");
        wire.send(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#);
        wire.send(r#"{"jsonrpc":"2.0","id":2,"method":"tools/list"}"#);
        assert_eq!(wire.next()["id"], 1);
        let list = wire.next();
        assert_eq!(list["result"]["tools"][0]["name"], "echo");
        wire.close();
        assert!(matches!(
            wire.ended_within(Duration::from_secs(5)),
            Some(Ok(()))
        ));
    }

    #[test]
    fn a_ping_is_answered_while_a_call_waits_and_a_cancelled_call_gets_no_answer() {
        let wire = Wire::start();
        wire.call(5, "wait", &json!({}));
        wire.started
            .recv_timeout(Duration::from_secs(10))
            .expect("the call started");
        wire.send(r#"{"jsonrpc":"2.0","id":6,"method":"ping"}"#);
        assert_eq!(wire.next()["id"], 6, "the ping does not wait for the call");

        wire.send(
            r#"{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":5}}"#,
        );
        // The next call is answered, so the worker is free; the cancelled one never is.
        wire.call(8, "echo", &json!({}));
        let answer = wire.next();
        assert_eq!(answer["id"], 8, "got {answer}");
        assert!(wire.saw_cancel.load(Ordering::Relaxed));
        assert!(
            wire.silent_for(Duration::from_millis(300)),
            "a cancelled request gets no answer"
        );
    }

    #[test]
    fn a_call_that_was_cancelled_while_it_queued_never_runs() {
        let wire = Wire::start();
        wire.call(1, "wait", &json!({}));
        wire.started
            .recv_timeout(Duration::from_secs(10))
            .expect("the call started");
        // Queued behind the call that waits, then cancelled before its turn.
        wire.call(2, "wait", &json!({}));
        wire.send(
            r#"{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":2}}"#,
        );
        wire.send(
            r#"{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}"#,
        );
        wire.call(3, "echo", &json!({}));
        assert_eq!(wire.next()["id"], 3);
        assert!(
            wire.started.try_recv().is_err(),
            "the cancelled call that queued must not start"
        );
    }

    #[test]
    fn the_end_of_the_input_cancels_the_calls_and_ends_the_server() {
        let mut wire = Wire::start();
        wire.call(1, "wait", &json!({}));
        wire.started
            .recv_timeout(Duration::from_secs(10))
            .expect("the call started");
        let closed = Instant::now();
        wire.close();
        let ended = wire.ended_within(Duration::from_secs(5));
        assert!(
            matches!(ended, Some(Ok(()))),
            "the server did not end at the end of the input"
        );
        assert!(closed.elapsed() < Duration::from_secs(5));
        let deadline = Instant::now() + Duration::from_secs(5);
        while !wire.saw_cancel.load(Ordering::Relaxed) {
            assert!(Instant::now() < deadline, "the waiting call was not told");
            std::thread::sleep(Duration::from_millis(5));
        }
    }

    #[test]
    fn a_full_queue_refuses_a_call_and_still_reads_a_cancellation() {
        let wire = Wire::start();
        wire.call(1, "wait", &json!({}));
        wire.started
            .recv_timeout(Duration::from_secs(10))
            .expect("the call started");
        // The worker is busy: these queue, and the ones past the bound are refused.
        for id in 2..(MAX_QUEUED_CALLS as u64 + 5) {
            wire.call(id, "wait", &json!({}));
        }
        let refused = wire.next();
        assert_eq!(refused["error"]["code"], INTERNAL_ERROR, "got {refused}");
        assert!(
            refused["error"]["message"]
                .as_str()
                .is_some_and(|text| text.contains("too many calls")),
            "got {refused}"
        );
        wire.send(
            r#"{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}"#,
        );
        wire.send(r#"{"jsonrpc":"2.0","id":9000,"method":"ping"}"#);
        loop {
            let message = wire.next();
            if message["id"] == 9000 {
                break;
            }
            assert_eq!(message["error"]["code"], INTERNAL_ERROR, "got {message}");
        }
    }

    #[test]
    fn a_call_that_waits_sends_progress_when_the_client_gave_a_token() {
        let wire = Wire::start();
        wire.call(1, "beat", &json!({"_meta": {"progressToken": "t1"}}));
        let first = wire.next();
        let second = wire.next();
        for (message, progress) in [(&first, 1), (&second, 2)] {
            assert_eq!(message["method"], "notifications/progress", "got {message}");
            assert_eq!(message["params"]["progressToken"], "t1");
            assert_eq!(message["params"]["progress"], progress);
            assert!(message.get("id").is_none());
        }
        assert_eq!(wire.next()["id"], 1, "the answer follows the progress");

        wire.call(2, "beat", &json!({}));
        let answer = wire.next();
        assert_eq!(answer["id"], 2, "no token, no progress: got {answer}");
    }
}
