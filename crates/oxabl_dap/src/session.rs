//! A debug session: the connection to the AVM, and the state that the requests of the editor
//! need from one stop to the next.

use std::io::{self, Write};
use std::net::{SocketAddr, ToSocketAddrs};
use std::process::ChildStdin;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::SyncSender;
use std::thread;
use std::time::{Duration, Instant};

use oxabl_debug::{Client, Config, Encoding, SessionError, Stop, TcpLink};

use crate::book::Book;
use crate::debuggee::Debuggee;
use crate::inbound::Inbound;
use crate::sources::Sources;
use crate::vars::{Handles, Watches};

/// The key that the wrapper waits for.
const KEY: &[u8] = b"\r";

const CONNECT_ATTEMPT: Duration = Duration::from_secs(1);
const CONNECT_RETRY: Duration = Duration::from_millis(50);

pub const START_TIMEOUT_DEFAULT_SECONDS: u32 = 60;
pub const START_TIMEOUT_MAX_SECONDS: u32 = 3600;

/// What the thread that starts the session needs.
pub struct StartParams {
    pub host: String,
    pub port: u16,
    pub encoding: Encoding,
    pub timeout: Duration,
    /// The standard input of a launched AVM, for the key. `None` for an attach.
    pub key_to: Option<ChildStdin>,
}

/// The result of a start: the client, stopped at the first stop of the AVM.
pub struct Started {
    pub client: Client<TcpLink>,
    pub stop: Stop,
    /// Kept open: the wrapper has read its one key, and a closed input would end the AVM.
    pub stdin: Option<ChildStdin>,
}

/// Reads `encoding` of a request.
///
/// # Errors
///
/// The text that names the values that are allowed.
pub fn encoding_of(name: Option<&str>) -> Result<Encoding, String> {
    match name.map(str::to_ascii_lowercase).as_deref() {
        None | Some("utf-8" | "utf8") => Ok(Encoding::Utf8),
        Some("latin1" | "iso8859-1" | "iso-8859-1") => Ok(Encoding::Latin1),
        Some(other) => Err(format!("encoding {other}: use utf-8 or latin1")),
    }
}

/// The wait for the first stop that a request asks for, in seconds, within the limits.
///
/// # Errors
///
/// The text that names the limit.
pub fn timeout_of(seconds: Option<u32>) -> Result<Duration, String> {
    let seconds = seconds.unwrap_or(START_TIMEOUT_DEFAULT_SECONDS);
    if seconds == 0 || seconds > START_TIMEOUT_MAX_SECONDS {
        return Err(format!(
            "startTimeoutSeconds must be from 1 to {START_TIMEOUT_MAX_SECONDS}"
        ));
    }
    Ok(Duration::from_secs(u64::from(seconds)))
}

/// Connects and waits for the first stop, on a thread of its own, and sends the result to the
/// main loop. Setting `cancel` ends the wait to connect.
pub fn spawn_start(params: StartParams, cancel: Arc<AtomicBool>, sender: SyncSender<Inbound>) {
    thread::spawn(move || {
        let result = start(params, &cancel);
        if sender.send(Inbound::Started(Box::new(result))).is_err() {
            // The adapter has ended.
        }
    });
}

fn start(params: StartParams, cancel: &AtomicBool) -> Result<Started, String> {
    assert!(!params.timeout.is_zero());
    let deadline = Instant::now() + params.timeout;
    let link = connect(&params.host, params.port, deadline, cancel)?;
    let mut config = Config::new(params.encoding);
    config.start_timeout = deadline.saturating_duration_since(Instant::now());
    let mut client = Client::new(link, config);
    let mut stdin = params.key_to;
    let stop = client
        .start(|| match stdin.as_mut() {
            // A process that has ended cannot read its key. The wait for the first stop then
            // reports the end, which is the better message.
            Some(input) => match input.write_all(KEY).and_then(|()| input.flush()) {
                Err(error) if error.kind() == io::ErrorKind::BrokenPipe => Ok(()),
                other => other,
            },
            None => Ok(()),
        })
        .map_err(|error| match error {
            SessionError::Exited | SessionError::Disconnected => ended_before_the_first_stop(),
            SessionError::Io(error) if connection_is_gone(&error) => ended_before_the_first_stop(),
            other => other.to_string(),
        })?;
    Ok(Started {
        client,
        stop,
        stdin,
    })
}

fn ended_before_the_first_stop() -> String {
    "the program ended before its first stop: check its output".to_string()
}

// A process that ended before the first stop closes its sockets, and a write to them fails.
fn connection_is_gone(error: &io::Error) -> bool {
    matches!(
        error.kind(),
        io::ErrorKind::BrokenPipe
            | io::ErrorKind::ConnectionReset
            | io::ErrorKind::ConnectionAborted
    )
}

// The AVM listens a moment after it starts, so a refused connection is tried again until the
// deadline. After the first connection is made, only the second is tried again (`TcpLink::connect`).
fn connect(
    host: &str,
    port: u16,
    deadline: Instant,
    cancel: &AtomicBool,
) -> Result<TcpLink, String> {
    let address = resolve(host, port)?;
    let mut last = io::Error::other("no attempt");
    while Instant::now() < deadline {
        if cancel.load(Ordering::Relaxed) {
            return Err("cancelled".to_string());
        }
        let again = || {
            thread::sleep(CONNECT_RETRY);
            Instant::now() < deadline && !cancel.load(Ordering::Relaxed)
        };
        match TcpLink::connect(address, CONNECT_ATTEMPT, again) {
            Ok(link) => return Ok(link),
            Err(error) => last = error,
        }
        thread::sleep(CONNECT_RETRY);
    }
    Err(format!("cannot connect to {address}: {last}"))
}

fn resolve(host: &str, port: u16) -> Result<SocketAddr, String> {
    (host, port)
        .to_socket_addrs()
        .map_err(|error| format!("cannot resolve {host}: {error}"))?
        .next()
        .ok_or_else(|| format!("{host} has no address"))
}

/// Why the program last ran on, for the reason of the next stop.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RanBecause {
    Continue,
    Step,
}

/// The session between the first stop and the end of the program.
pub struct Session {
    pub client: Client<TcpLink>,
    /// The AVM process, for a launch.
    pub debuggee: Option<Debuggee>,
    /// Held open for the life of the AVM.
    pub stdin: Option<ChildStdin>,
    /// The file name of the wrapper, whose frames the editor does not see.
    pub wrapper: Option<String>,
    pub stop_on_entry: bool,
    /// The wrapper calls a method, after it has made the object of an instance method.
    pub runs_method: bool,
    pub book: Book,
    pub ran_because: RanBecause,
    pub pause_requested: bool,
    /// The editor has sent `configurationDone`.
    pub configured: bool,
    /// The streams of the AVM process that have not ended.
    pub outputs_open: u8,
    /// The references that the editor holds for the current stop.
    pub vars: Handles,
    /// The expressions that were handed to `watch`.
    pub watches: Watches,
    /// The files of the stops: the path map, and the files that have none.
    pub sources: Sources,
}

impl Session {
    #[must_use]
    pub fn is_launch(&self) -> bool {
        self.debuggee.is_some()
    }
}
