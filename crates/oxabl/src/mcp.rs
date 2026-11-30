//! `oxabl mcp`: a Model Context Protocol server over stdio, so a coding agent can
//! ask oxabl about ABL code with no editor (`docs/design/mcp-server.md`).
//!
//! This is only an adapter. The tools, their schemas and their answers live in the
//! daemon (`oxabl_daemon::tools`); the server speaks MCP to the agent and
//! `oxabl/tools` and `oxabl/tool` to the daemon, which it finds and starts as
//! `oxabl lsp` does.

use std::io::{BufRead, Read, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use serde_json::{Value, json};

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

/// What the server asks of the daemon.
trait Backend {
    /// The tools, each with its name, description and input schema.
    fn tools(&mut self) -> Result<Vec<Value>, RpcError>;
    /// Answer one call: `params` is `{"tool": name, ...arguments}`, and the result is
    /// the daemon's `ToolResult`.
    fn call(&mut self, params: Value) -> Result<Value, RpcError>;
}

/// The MCP side: one method at a time, in the order they arrive.
struct Server<B: Backend> {
    backend: B,
    /// The tools, asked of the daemon once.
    tools: Option<Vec<Value>>,
}

impl<B: Backend> Server<B> {
    /// The answer to one line of input, or `None` for a notification.
    fn handle(&mut self, line: &str) -> Option<Value> {
        let message: Value = match serde_json::from_str(line) {
            Ok(message) => message,
            Err(error) => return Some(failure(&Value::Null, PARSE_ERROR, &error.to_string())),
        };
        let Some(object) = message.as_object() else {
            return Some(failure(
                &Value::Null,
                INVALID_REQUEST,
                "a message is one JSON object",
            ));
        };
        let id = object.get("id");
        let Some(method) = object.get("method").and_then(Value::as_str) else {
            // A response or a malformed message: this server sends no request.
            return id.map(|id| failure(id, INVALID_REQUEST, "a request has a method"));
        };
        let params = object.get("params").cloned().unwrap_or(Value::Null);
        let answer = self.dispatch(method, params);
        // A request that has no id is a notification: no answer, not even an error.
        let id = id?;
        Some(match answer {
            Ok(result) => json!({"jsonrpc": "2.0", "id": id, "result": result}),
            Err(error) => failure(id, error.code, &error.message),
        })
    }

    fn dispatch(&mut self, method: &str, params: Value) -> Result<Value, RpcError> {
        match method {
            "initialize" => Ok(initialize(&params)),
            "ping" => Ok(json!({})),
            "tools/list" => self.list_tools(),
            "tools/call" => self.call_tool(params),
            other => Err(RpcError::new(
                METHOD_NOT_FOUND,
                format!("method `{other}` is not supported"),
            )),
        }
    }

    fn tools(&mut self) -> Result<&[Value], RpcError> {
        if self.tools.is_none() {
            self.tools = Some(self.backend.tools()?);
        }
        Ok(self.tools.as_deref().unwrap_or_default())
    }

    fn list_tools(&mut self) -> Result<Value, RpcError> {
        Ok(json!({"tools": self.tools()?}))
    }

    fn call_tool(&mut self, params: Value) -> Result<Value, RpcError> {
        let Some(name) = params.get("name").and_then(Value::as_str) else {
            return Err(RpcError::new(INVALID_PARAMS, "`name` is required"));
        };
        if !self.tools()?.iter().any(|tool| tool["name"] == name) {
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
        let result = self.backend.call(Value::Object(call))?;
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

/// Read the next message: one line. `Ok(None)` at the end of the input. A line
/// over [`MAX_MESSAGE_BYTES`] is an error, because its end cannot be found
/// without reading it all.
fn read_line(input: &mut impl BufRead) -> std::io::Result<Option<String>> {
    let mut line = Vec::new();
    let read = input
        .by_ref()
        .take(MAX_MESSAGE_BYTES + 1)
        .read_until(b'\n', &mut line)?;
    if read == 0 {
        return Ok(None);
    }
    if line.len() as u64 > MAX_MESSAGE_BYTES {
        return Err(std::io::Error::other(format!(
            "a message is longer than {MAX_MESSAGE_BYTES} bytes"
        )));
    }
    String::from_utf8(line)
        .map(Some)
        .map_err(|error| std::io::Error::new(std::io::ErrorKind::InvalidData, error))
}

/// Serve MCP on `input` and `output` until the input ends.
fn serve<B: Backend>(
    backend: B,
    input: &mut impl BufRead,
    output: &mut impl Write,
) -> std::io::Result<()> {
    let mut server = Server {
        backend,
        tools: None,
    };
    while let Some(line) = read_line(input)? {
        let line = line.trim();
        if line.is_empty() {
            continue;
        }
        if let Some(answer) = server.handle(line) {
            // One line, with no line break inside: `to_string` writes none.
            writeln!(output, "{answer}")?;
            output.flush()?;
        }
    }
    Ok(())
}

/// `oxabl mcp`: serve MCP over stdio for the workspace at `root`, or at the
/// current directory.
pub fn run(root: Option<&Path>) -> ExitCode {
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
    let backend = match daemon::Daemon::new(root) {
        Ok(backend) => backend,
        Err(error) => {
            eprintln!("oxabl mcp: {error}");
            return ExitCode::FAILURE;
        }
    };
    let stdin = std::io::stdin();
    let stdout = std::io::stdout();
    match serve(backend, &mut stdin.lock(), &mut stdout.lock()) {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("oxabl mcp: {error}");
            ExitCode::FAILURE
        }
    }
}

/// The daemon side: a connection to the daemon of the workspace, made when the
/// first question needs it and made again when the daemon went away.
#[cfg(unix)]
mod daemon {
    use std::os::unix::net::UnixStream;
    use std::time::Duration;

    use lsp_server::{Connection, Message, Request, RequestId};
    use oxabl_daemon::listener::ClientThreads;
    use oxabl_daemon_protocol::{ClientKind, HandshakeRequest, method};

    use super::{Backend, INTERNAL_ERROR, PathBuf, RpcError, Value, json};

    /// The longest wait for one answer. The first call of a large workspace can run
    /// a whole workspace pass.
    const ANSWER_LIMIT: Duration = Duration::from_secs(600);

    struct Link {
        connection: Connection,
        threads: ClientThreads,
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
    }

    /// Why one attempt at a request failed.
    enum Attempt {
        /// The connection is gone or broken: connect again.
        Lost(String),
        /// The daemon answered with an error.
        Refused(RpcError),
    }

    impl Daemon {
        pub(super) fn new(root: PathBuf) -> Result<Self, String> {
            if oxabl_daemon::socket_path_for(&root).is_err() {
                return Err(format!(
                    "no daemon socket can be named for {}",
                    root.display()
                ));
            }
            Ok(Daemon {
                root,
                link: None,
                next_id: 0,
            })
        }

        fn connect(&mut self) -> Result<(), String> {
            let registration = oxabl_lsp::locate_daemon(&self.root, "oxabl mcp")
                .map_err(|error| format!("{error:#}"))?;
            let stream = UnixStream::connect(&registration.socket_path).map_err(|error| {
                format!(
                    "could not connect to the oxabl daemon (pid {}) at {}: {error}",
                    registration.pid, registration.socket_path
                )
            })?;
            let (connection, threads) = oxabl_daemon::connection_over(stream);
            self.link = Some(Link {
                connection,
                threads,
            });
            let handshake = HandshakeRequest::new(ClientKind::Cli, self.root.to_string_lossy());
            let params = serde_json::to_value(handshake).map_err(|error| error.to_string())?;
            match self.attempt(method::HANDSHAKE, params) {
                Ok(_) => Ok(()),
                Err(Attempt::Lost(reason)) => Err(reason),
                Err(Attempt::Refused(error)) => Err(format!(
                    "the daemon refused the handshake: {}",
                    error.message
                )),
            }
        }

        /// One request on the current link.
        fn attempt(&mut self, method: &str, params: Value) -> Result<Value, Attempt> {
            let Some(link) = self.link.as_ref() else {
                return Err(Attempt::Lost("not connected".to_string()));
            };
            self.next_id += 1;
            let id = RequestId::from(self.next_id);
            let request = Request::new(id.clone(), method.to_string(), params);
            if link
                .connection
                .sender
                .send(Message::Request(request))
                .is_err()
            {
                return Err(self.lose("the daemon closed the connection"));
            }
            loop {
                let Some(link) = self.link.as_ref() else {
                    return Err(Attempt::Lost("not connected".to_string()));
                };
                match link.connection.receiver.recv_timeout(ANSWER_LIMIT) {
                    Ok(Message::Response(response)) if response.id == id => {
                        return match (response.result, response.error) {
                            (_, Some(error)) => Err(Attempt::Refused(RpcError::new(
                                i64::from(error.code),
                                error.message,
                            ))),
                            (Some(result), None) => Ok(result),
                            (None, None) => Ok(Value::Null),
                        };
                    }
                    // The daemon sends a client of this kind nothing else.
                    Ok(_) => {}
                    Err(error) => {
                        let reason = if error.is_timeout() {
                            "the daemon did not answer within 10 minutes"
                        } else {
                            "the daemon closed the connection"
                        };
                        return Err(self.lose(reason));
                    }
                }
            }
        }

        /// Drop the link after a failure, so the next request connects again.
        fn lose(&mut self, reason: &str) -> Attempt {
            if let Some(link) = self.link.take() {
                link.close();
            }
            Attempt::Lost(reason.to_string())
        }

        /// A request, with one new connection when the daemon went away: a daemon
        /// of another build that `oxabl lsp` replaced, or one that exited idle.
        fn request(&mut self, method: &str, params: Value) -> Result<Value, RpcError> {
            let mut last = String::new();
            for _ in 0..2 {
                if self.link.is_none()
                    && let Err(reason) = self.connect()
                {
                    last = reason;
                    continue;
                }
                match self.attempt(method, params.clone()) {
                    Ok(result) => return Ok(result),
                    Err(Attempt::Refused(error)) => return Err(error),
                    Err(Attempt::Lost(reason)) => last = reason,
                }
            }
            Err(RpcError::new(
                INTERNAL_ERROR,
                format!("the oxabl daemon is not reachable: {last}"),
            ))
        }
    }

    impl Backend for Daemon {
        fn tools(&mut self) -> Result<Vec<Value>, RpcError> {
            let answer = self.request(method::TOOLS, json!({}))?;
            match answer {
                Value::Array(tools) => Ok(tools),
                other => Err(RpcError::new(
                    INTERNAL_ERROR,
                    format!("the daemon listed its tools as {other}"),
                )),
            }
        }

        fn call(&mut self, params: Value) -> Result<Value, RpcError> {
            self.request(method::TOOL, params)
        }
    }
}

#[cfg(not(unix))]
mod daemon {
    use super::{Backend, INTERNAL_ERROR, PathBuf, RpcError, Value};

    pub(super) struct Daemon;

    impl Daemon {
        pub(super) fn new(_root: PathBuf) -> Result<Self, String> {
            Err("the oxabl daemon needs Unix sockets, which this platform has not".to_string())
        }
    }

    impl Backend for Daemon {
        fn tools(&mut self) -> Result<Vec<Value>, RpcError> {
            Err(RpcError::new(INTERNAL_ERROR, "no daemon"))
        }

        fn call(&mut self, _params: Value) -> Result<Value, RpcError> {
            Err(RpcError::new(INTERNAL_ERROR, "no daemon"))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A backend with one tool that answers with the arguments it got.
    struct Echo;

    impl Backend for Echo {
        fn tools(&mut self) -> Result<Vec<Value>, RpcError> {
            Ok(vec![
                json!({"name": "echo", "description": "d", "inputSchema": {}}),
            ])
        }

        fn call(&mut self, params: Value) -> Result<Value, RpcError> {
            Ok(json!({"text": params.to_string(), "truncated": false, "is_error": false}))
        }
    }

    fn ask(line: &str) -> Option<Value> {
        Server {
            backend: Echo,
            tools: None,
        }
        .handle(line)
    }

    #[test]
    fn initialize_names_the_version_and_the_tools_capability() {
        let answer = ask(
            r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2024-11-05"}}"#,
        )
        .expect("an answer");
        assert_eq!(answer["id"], 1);
        assert_eq!(answer["result"]["protocolVersion"], "2024-11-05");
        assert!(answer["result"]["capabilities"]["tools"].is_object());
        let newest = ask(
            r#"{"jsonrpc":"2.0","id":2,"method":"initialize","params":{"protocolVersion":"1999-01-01"}}"#,
        )
        .expect("an answer");
        assert_eq!(newest["result"]["protocolVersion"], PROTOCOL_VERSIONS[0]);
    }

    #[test]
    fn a_notification_gets_no_answer() {
        assert_eq!(
            ask(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#),
            None
        );
        assert_eq!(ask(r#"{"jsonrpc":"2.0","method":"nope"}"#), None);
    }

    #[test]
    fn a_call_forwards_its_arguments_and_wraps_the_text() {
        let answer = ask(
            r#"{"jsonrpc":"2.0","id":"a","method":"tools/call","params":{"name":"echo","arguments":{"path":"x","tool":"other"}}}"#,
        )
        .expect("an answer");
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
        let code = |line: &str| ask(line).expect("an answer")["error"]["code"].as_i64();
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
    fn the_server_answers_each_line_and_stops_at_the_end_of_input() {
        let mut input: &[u8] = b"{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}\n\n\
            {\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}\n\
            {\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}";
        let mut output = Vec::new();
        serve(Echo, &mut input, &mut output).expect("serves");
        let lines: Vec<&str> = std::str::from_utf8(&output)
            .expect("utf8")
            .lines()
            .collect();
        assert_eq!(lines.len(), 2, "one answer for each request: {lines:?}");
        let list: Value = serde_json::from_str(lines[1]).expect("json");
        assert_eq!(list["result"]["tools"][0]["name"], "echo");
    }
}
