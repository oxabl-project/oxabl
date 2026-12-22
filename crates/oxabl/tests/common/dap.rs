//! A client of the Debug Adapter Protocol for the tests of `oxabl debug-adapter`: it spawns the
//! binary, sends requests and reads responses and events with a time limit, and keeps a
//! transcript that a failed wait prints.

use std::collections::VecDeque;
use std::fs;
use std::io::{BufRead, BufReader, Write};
use std::path::Path;
use std::process::{Child, ChildStdin, Command, ExitStatus, Stdio};
use std::sync::mpsc::{Receiver, RecvTimeoutError, channel};
use std::thread;
use std::time::{Duration, Instant};

use serde_json::{Value, json};
use tempfile::TempDir;

use super::fake_avm;

/// The longest a test waits for one message.
pub const WAIT: Duration = Duration::from_secs(30);

pub struct Dap {
    child: Child,
    stdin: Option<ChildStdin>,
    messages: Receiver<Value>,
    seq: i64,
    /// Messages that were read and not asked for yet.
    pending: VecDeque<Value>,
    transcript: Vec<String>,
    /// The `output` events that were read, as (category, text).
    outputs: Vec<(String, String)>,
    /// The bodies of the same events, with the `source` and the `line` that a log message has.
    output_bodies: Vec<Value>,
}

fn read_frame<R: BufRead>(reader: &mut R) -> Option<Vec<u8>> {
    let mut length = None;
    loop {
        let mut line = String::new();
        if reader.read_line(&mut line).ok()? == 0 {
            return None;
        }
        let line = line.trim_end();
        if line.is_empty() {
            break;
        }
        if let Some(value) = line.strip_prefix("Content-Length:") {
            length = value.trim().parse::<usize>().ok();
        }
    }
    let mut body = vec![0; length?];
    reader.read_exact(&mut body).ok()?;
    Some(body)
}

impl Dap {
    /// Starts `oxabl debug-adapter`.
    pub fn spawn() -> Dap {
        Dap::spawn_with_env(&[])
    }

    /// Starts `oxabl debug-adapter` with more variables in its environment.
    pub fn spawn_with_env(env: &[(&str, &str)]) -> Dap {
        let mut child = Command::new(env!("CARGO_BIN_EXE_oxabl"))
            .arg("debug-adapter")
            .envs(env.iter().copied())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("oxabl debug-adapter starts");
        let stdout = child.stdout.take().expect("a piped stdout");
        let stdin = child.stdin.take();
        let (sender, messages) = channel();
        thread::spawn(move || {
            let mut reader = BufReader::new(stdout);
            while let Some(body) = read_frame(&mut reader) {
                let Ok(value) = serde_json::from_slice::<Value>(&body) else {
                    continue;
                };
                if sender.send(value).is_err() {
                    return;
                }
            }
        });
        Dap {
            child,
            stdin,
            messages,
            seq: 0,
            pending: VecDeque::new(),
            transcript: Vec::new(),
            outputs: Vec::new(),
            output_bodies: Vec::new(),
        }
    }

    /// Sends bytes as they are, for the tests of malformed input.
    pub fn send_raw(&mut self, bytes: &[u8]) {
        let stdin = self.stdin.as_mut().expect("the input is open");
        stdin.write_all(bytes).expect("the adapter reads its input");
        stdin.flush().expect("flush");
    }

    /// Sends one message with a body as given.
    pub fn send_body(&mut self, body: &str) {
        self.transcript.push(format!("=> {body}"));
        let message = format!("Content-Length: {}\r\n\r\n{body}", body.len());
        self.send_raw(message.as_bytes());
    }

    /// Sends a request and returns its `seq`.
    pub fn send(&mut self, command: &str, arguments: Value) -> i64 {
        self.seq += 1;
        let body = json!({
            "seq": self.seq,
            "type": "request",
            "command": command,
            "arguments": arguments,
        });
        self.send_body(&body.to_string());
        self.seq
    }

    fn read(&mut self, deadline: Instant) -> Option<Value> {
        let left = deadline.saturating_duration_since(Instant::now());
        match self.messages.recv_timeout(left) {
            Ok(message) => {
                self.transcript.push(format!("<= {message}"));
                if message["event"] == "output" {
                    self.output_bodies.push(message["body"].clone());
                    self.outputs.push((
                        message["body"]["category"]
                            .as_str()
                            .unwrap_or("")
                            .to_string(),
                        message["body"]["output"].as_str().unwrap_or("").to_string(),
                    ));
                }
                Some(message)
            }
            Err(RecvTimeoutError::Timeout | RecvTimeoutError::Disconnected) => None,
        }
    }

    fn fail(&self, what: &str) -> ! {
        panic!("{what}\n--- transcript ---\n{}", self.transcript.join("\n"));
    }

    /// Sends a request and waits for its response. Events that come first are kept for
    /// `event`.
    pub fn request(&mut self, command: &str, arguments: Value) -> Value {
        let seq = self.send(command, arguments);
        self.response(seq, command)
    }

    /// The response to the request with this `seq`.
    pub fn response(&mut self, seq: i64, command: &str) -> Value {
        let kept = self
            .pending
            .iter()
            .position(|message| message["type"] == "response" && message["request_seq"] == seq);
        if let Some(message) = kept.and_then(|at| self.pending.remove(at)) {
            return message;
        }
        let deadline = Instant::now() + WAIT;
        loop {
            let Some(message) = self.read(deadline) else {
                self.fail(&format!("no response to {command}"));
            };
            if message["type"] == "response" && message["request_seq"] == seq {
                return message;
            }
            self.pending.push_back(message);
        }
    }

    /// A request that must succeed. Gives its `body`.
    pub fn ok(&mut self, command: &str, arguments: Value) -> Value {
        let response = self.request(command, arguments);
        if response["success"] != true {
            self.fail(&format!("{command} failed: {}", response["message"]));
        }
        response["body"].clone()
    }

    /// The next event with this name, waiting for it. Other messages stay for later calls.
    pub fn event(&mut self, name: &str) -> Value {
        self.event_within(name, WAIT)
            .unwrap_or_else(|| self.fail(&format!("no {name} event")))
    }

    pub fn event_within(&mut self, name: &str, wait: Duration) -> Option<Value> {
        if let Some(at) = self
            .pending
            .iter()
            .position(|message| message["type"] == "event" && message["event"] == name)
        {
            return self
                .pending
                .remove(at)
                .map(|message| message["body"].clone());
        }
        let deadline = Instant::now() + wait;
        loop {
            let message = self.read(deadline)?;
            if message["type"] == "event" && message["event"] == name {
                return Some(message["body"].clone());
            }
            self.pending.push_back(message);
        }
    }

    /// The text of the `output` events of one category that have been read so far.
    pub fn output(&self, category: &str) -> String {
        self.outputs
            .iter()
            .filter(|(kind, _)| kind == category)
            .map(|(_, text)| text.as_str())
            .collect()
    }

    /// The bodies of the `output` events of one category that have been read so far.
    pub fn output_events(&self, category: &str) -> Vec<Value> {
        self.output_bodies
            .iter()
            .filter(|body| body["category"] == category)
            .cloned()
            .collect()
    }

    /// The next event with one of these names, waiting for it: its name and its body. Other
    /// messages stay for later calls.
    pub fn event_of(&mut self, names: &[&str]) -> (String, Value) {
        let wanted = |message: &Value| {
            message["type"] == "event"
                && names
                    .iter()
                    .any(|name| message["event"].as_str() == Some(name))
        };
        if let Some(at) = self.pending.iter().position(wanted)
            && let Some(message) = self.pending.remove(at)
        {
            return (
                message["event"].as_str().unwrap_or("").to_string(),
                message["body"].clone(),
            );
        }
        let deadline = Instant::now() + WAIT;
        loop {
            let Some(message) = self.read(deadline) else {
                self.fail(&format!("none of the events {names:?}"));
            };
            if wanted(&message) {
                return (
                    message["event"].as_str().unwrap_or("").to_string(),
                    message["body"].clone(),
                );
            }
            self.pending.push_back(message);
        }
    }

    /// Sets the breakpoints of one file, each given as the JSON of a `SourceBreakpoint`, and
    /// gives the `breakpoints` of the response.
    pub fn set_breakpoints_with(&mut self, path: &str, points: Vec<Value>) -> Value {
        let body = self.ok(
            "setBreakpoints",
            json!({"source": {"path": path}, "breakpoints": points}),
        );
        body["breakpoints"].clone()
    }

    /// Sets the breakpoints of one file and gives the `breakpoints` of the response.
    pub fn set_breakpoints(&mut self, path: &str, lines: &[u32]) -> Value {
        let points: Vec<Value> = lines.iter().map(|line| json!({"line": line})).collect();
        let body = self.ok(
            "setBreakpoints",
            json!({"source": {"path": path}, "breakpoints": points}),
        );
        body["breakpoints"].clone()
    }

    /// The frames of the stopped program, newest first: name, file name and line.
    pub fn frames(&mut self) -> Vec<(String, String, u64)> {
        let body = self.ok("stackTrace", json!({"threadId": 1}));
        body["stackFrames"]
            .as_array()
            .expect("frames")
            .iter()
            .map(|frame| {
                (
                    frame["name"].as_str().unwrap_or("").to_string(),
                    frame["source"]["name"].as_str().unwrap_or("").to_string(),
                    frame["line"].as_u64().unwrap_or(0),
                )
            })
            .collect()
    }

    /// Sends a step or a continue and waits for the stop that follows.
    pub fn step(&mut self, command: &str) -> Value {
        self.ok(command, json!({"threadId": 1}));
        self.event("stopped")
    }

    /// Reads messages until the output of one category holds `needle`.
    pub fn wait_for_output(&mut self, category: &str, needle: &str) {
        let deadline = Instant::now() + WAIT;
        while !self.output(category).contains(needle) {
            let Some(message) = self.read(deadline) else {
                self.fail(&format!("no {category} output with {needle:?}"));
            };
            self.pending.push_back(message);
        }
    }

    /// Ends the adapter from outside, as an editor that kills it does: no handler of it runs.
    pub fn kill(&mut self) {
        self.child.kill().expect("the adapter runs");
        self.child.wait().expect("the adapter ends");
    }

    /// Closes the input of the adapter and waits for it to exit.
    pub fn close_input(&mut self) -> ExitStatus {
        self.stdin = None;
        self.wait_exit()
    }

    pub fn wait_exit(&mut self) -> ExitStatus {
        let deadline = Instant::now() + WAIT;
        loop {
            if let Some(status) = self.child.try_wait().expect("try_wait") {
                return status;
            }
            if Instant::now() > deadline {
                self.child.kill().expect("kill");
                self.fail("the adapter did not exit");
            }
            thread::sleep(Duration::from_millis(20));
        }
    }

    /// Whether the output of the adapter ends within `wait`, as the editor sees it. A process
    /// that holds a copy of that pipe keeps it open after the adapter has exited.
    pub fn output_ends(&mut self, wait: Duration) -> bool {
        let deadline = Instant::now() + wait;
        loop {
            let left = deadline.saturating_duration_since(Instant::now());
            match self.messages.recv_timeout(left) {
                Ok(message) => self.pending.push_back(message),
                Err(RecvTimeoutError::Disconnected) => return true,
                Err(RecvTimeoutError::Timeout) => return false,
            }
        }
    }

    /// Asks the adapter to disconnect and waits for it to exit with success.
    pub fn disconnect(&mut self) {
        let response = self.request("disconnect", json!({}));
        assert_eq!(response["success"], true, "{response}");
        let status = self.wait_exit();
        assert!(status.success(), "the adapter exited with {status}");
    }
}

impl Drop for Dap {
    fn drop(&mut self) {
        // A test that failed leaves no adapter behind.
        if self.child.kill().is_err() {
            // Exited already.
        }
        if self.child.wait().is_err() {
            // Nothing more to do.
        }
    }
}

/// A frame as `Dap::frames` gives it.
pub fn frame(name: &str, file: &str, line: u64) -> (String, String, u64) {
    (name.to_string(), file.to_string(), line)
}

/// Copies the files of a directory and of its subdirectories.
pub fn copy_tree(from: &Path, to: &Path) {
    for entry in fs::read_dir(from).expect("the fixtures") {
        let entry = entry.expect("an entry");
        let target = to.join(entry.file_name());
        if entry.file_type().expect("a file type").is_dir() {
            fs::create_dir_all(&target).expect("a directory");
            copy_tree(&entry.path(), &target);
        } else {
            fs::copy(entry.path(), &target).expect("a copy");
        }
    }
}

/// The path as the system writes it: a `/` in `name` is a `\` on Windows, as in the paths that the
/// adapter answers with.
pub fn native(path: &Path) -> String {
    path.components()
        .collect::<std::path::PathBuf>()
        .to_string_lossy()
        .into_owned()
}

/// The programs of `tests/fixtures/debug`, copied into a directory of their own.
pub struct Project {
    pub dir: TempDir,
}

impl Project {
    pub fn new() -> Project {
        let dir = TempDir::new().expect("a temporary directory");
        let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/debug");
        copy_tree(&source, dir.path());
        Project { dir }
    }

    pub fn path(&self, name: &str) -> String {
        native(&self.dir.path().join(name))
    }

    pub fn launch_arguments(&self, program: &str) -> Value {
        json!({
            "command": [fake_avm().to_string_lossy(), "-p", "{wrapper}"],
            "program": self.path(program),
            "cwd": self.dir.path().to_string_lossy(),
            "wrapperPath": self.path("oxabl_debug_wrapper.p"),
            "startTimeoutSeconds": 20,
        })
    }
}
