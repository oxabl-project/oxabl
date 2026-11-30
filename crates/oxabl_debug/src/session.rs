//! A debug session: the order of the start-up, the breakpoints, stop, step, continue, and the
//! questions that a stopped program answers.
//!
//! The AVM answers a question only while it is stopped, and drops the questions it gets while it
//! runs (`break` and `interrupt` excepted), so each call checks the state first: a call that
//! the AVM would leave without an answer is an error and not a wait.

use std::fmt;
use std::io;
use std::time::{Duration, Instant};

use crate::breakpoints::{self, Authority, Breakpoint};
use crate::command::{BreakpointRequest, Command, CommandError, PropSetting};
use crate::frame::{Encoding, FrameBuffer, FrameError};
use crate::link::Link;
use crate::reply::{
    ArrayItem, ClassInfo, Field, Listing, NamedKind, Parameter, ParseError, Reply, StackFrame,
    Status, StatusKind, Variable, Watchpoint, parse_frame,
};

const READ_CHUNK_BYTES: usize = 16 * 1024;

// A bound on the frames one wait reads, in addition to its time limit.
const FRAMES_PER_WAIT_MAX: u32 = 1_000_000;

#[derive(Debug, Clone, Copy)]
pub struct Config {
    pub encoding: Encoding,
    /// The wait for the answer to a command.
    pub reply_timeout: Duration,
    /// The wait for the first stop, after the program is released.
    pub start_timeout: Duration,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum State {
    /// The sockets are open and nothing is sent yet.
    Connected,
    Stopped,
    Running,
    /// `MSG_EXIT` came: the program ended.
    Exited,
    /// The connection is gone or no longer in step with the AVM.
    Closed,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Resume {
    Continue,
    /// Step over.
    Next,
    /// Step into.
    Step,
    StepOut,
}

/// A stop: the listing of its file and, for a breakpoint or an interrupt, the status.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Stop {
    pub listing: Listing,
    pub status: Option<Status>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Event {
    Stopped(Stop),
    Exited,
}

#[derive(Debug)]
pub enum SessionError {
    Io(io::Error),
    Frame(FrameError),
    Command(CommandError),
    /// A frame that cannot be read. It holds the frame text.
    Parse(ParseError),
    /// The call is not allowed in this state.
    State {
        operation: &'static str,
        state: State,
    },
    /// The AVM answered with an error.
    Avm {
        text: String,
        number: Option<u32>,
    },
    /// A frame that is not the answer to this call.
    Unexpected(Box<Reply>),
    Timeout {
        waiting_for: &'static str,
    },
    /// The AVM closed the connection before `MSG_EXIT`.
    Disconnected,
}

/// The client of one AVM. It does not start the AVM: the caller runs it with `-debugReady`, a
/// wrapper that waits for a key, and passes a way to write the key to `start`.
#[derive(Debug)]
pub struct Client<L: Link> {
    link: L,
    config: Config,
    buffer: FrameBuffer,
    chunk: Vec<u8>,
    state: State,
    breakpoints: Vec<Breakpoint>,
    // The status that came before the listing of the stop that is being read.
    status: Option<Status>,
}

impl<L: Link> Client<L> {
    pub fn new(link: L, config: Config) -> Client<L> {
        Client {
            link,
            config,
            buffer: FrameBuffer::new(),
            chunk: vec![0; READ_CHUNK_BYTES],
            state: State::Connected,
            breakpoints: Vec::new(),
            status: None,
        }
    }

    #[must_use]
    pub fn state(&self) -> State {
        self.state
    }

    /// What the AVM did with each breakpoint of the last `set_breakpoints`.
    #[must_use]
    pub fn breakpoints(&self) -> &[Breakpoint] {
        &self.breakpoints
    }

    /// Starts the program and waits for its first stop.
    ///
    /// The order is fixed. Two `SETPROP` commands go first: the AVM announces its stop only when
    /// it reads a second command. Then `release` writes the key that the wrapper waits for.
    /// Then the client waits for `MSG_ENTER` and its listing, and sends nothing before them: a
    /// `cont` at this point is an error, and the AVM drops the breakpoints at its first stop.
    /// Send the breakpoints with `set_breakpoints` after it returns.
    ///
    /// # Errors
    ///
    /// `State` when the session has started; `Io` when `release` fails.
    pub fn start(
        &mut self,
        release: impl FnOnce() -> io::Result<()>,
    ) -> Result<Stop, SessionError> {
        self.require(State::Connected, "start")?;
        self.send(&Command::SetProp(vec![PropSetting::Ide(true)]))?;
        self.send(&Command::SetProp(vec![
            PropSetting::RelPath(false),
            PropSetting::GenListing(true),
        ]))?;
        release().map_err(SessionError::Io)?;
        let deadline = Instant::now() + self.config.start_timeout;
        let mut entered = false;
        for _ in 0..FRAMES_PER_WAIT_MAX {
            match self.next_reply(deadline, "the first stop")? {
                Reply::Display => {}
                Reply::Enter => entered = true,
                Reply::Listing(listing) if entered => {
                    self.state = State::Stopped;
                    return Ok(Stop {
                        listing,
                        status: None,
                    });
                }
                other => return Err(self.unexpected(other)),
            }
        }
        Err(SessionError::Timeout {
            waiting_for: "the first stop",
        })
    }

    /// Sends the whole breakpoint set (a `break` replaces the AVM's set; an empty slice clears
    /// it) and reads the status of each one from the reply.
    ///
    /// # Errors
    ///
    /// `State` unless the program is stopped; `Avm` for an error frame.
    pub fn set_breakpoints(
        &mut self,
        requests: &[BreakpointRequest],
    ) -> Result<&[Breakpoint], SessionError> {
        let listing = self.request(
            "set_breakpoints",
            &Command::Break(requests.to_vec()),
            |reply| match reply {
                Reply::Listing(listing) => Ok(listing),
                other => Err(other),
            },
        )?;
        self.breakpoints = breakpoints::table_of(requests);
        breakpoints::apply_listing(&mut self.breakpoints, &listing, Authority::Reply);
        Ok(&self.breakpoints)
    }

    /// Runs the program on. The stop, or the end, comes with `wait_stop`.
    ///
    /// # Errors
    ///
    /// `State` unless the program is stopped.
    pub fn resume(&mut self, how: Resume) -> Result<(), SessionError> {
        self.require(State::Stopped, "resume")?;
        let command = match how {
            Resume::Continue => Command::Continue,
            Resume::Next => Command::Next,
            Resume::Step => Command::Step,
            Resume::StepOut => Command::StepOut,
        };
        self.send(&command)?;
        self.state = State::Running;
        Ok(())
    }

    /// Asks a running program to stop at its next statement.
    ///
    /// # Errors
    ///
    /// `State` unless the program runs.
    pub fn interrupt(&mut self) -> Result<(), SessionError> {
        self.require(State::Running, "interrupt")?;
        self.send(&Command::Interrupt)
    }

    /// Waits for the next stop or the end of the program.
    ///
    /// A breakpoint sends its status before the listing, so it is in the stop. An interrupt sends
    /// its status after the listing, and it is not.
    ///
    /// # Errors
    ///
    /// `State` unless the program runs; `Timeout` after `timeout`, and the state stays `Running`.
    pub fn wait_stop(&mut self, timeout: Duration) -> Result<Event, SessionError> {
        self.require(State::Running, "wait_stop")?;
        let deadline = Instant::now() + timeout;
        let mut entered = false;
        for _ in 0..FRAMES_PER_WAIT_MAX {
            match self.next_reply(deadline, "a stop")? {
                Reply::Display => {}
                // The status of an interrupt follows its listing, so one that comes before
                // `MSG_ENTER` belongs to the stop before.
                Reply::Status(status)
                    if !entered && matches!(status.kind, StatusKind::Interrupted { .. }) => {}
                Reply::Status(status) => self.status = Some(status),
                Reply::Enter => entered = true,
                Reply::Listing(listing) if entered => return Ok(self.stopped(listing)),
                Reply::Exit => {
                    self.state = State::Exited;
                    return Ok(Event::Exited);
                }
                other => return Err(self.unexpected(other)),
            }
        }
        Err(SessionError::Timeout {
            waiting_for: "a stop",
        })
    }

    /// The call stack, oldest caller first, the current frame last. Empty when no procedure runs.
    ///
    /// # Errors
    ///
    /// As every question: `State` unless stopped, `Avm`, `Timeout`.
    pub fn stack(&mut self) -> Result<Vec<StackFrame>, SessionError> {
        self.request("stack", &Command::ShowStackIde, |reply| match reply {
            Reply::StackIde(frames) => Ok(frames),
            Reply::Status(Status {
                kind: StatusKind::EmptyStack,
                ..
            }) => Ok(Vec::new()),
            other => Err(other),
        })
    }

    /// # Errors
    ///
    /// As `stack`.
    pub fn variables(&mut self) -> Result<Vec<Variable>, SessionError> {
        self.request("variables", &Command::ListVariables, |reply| match reply {
            Reply::Variables(rows) => Ok(rows),
            other => Err(other),
        })
    }

    /// # Errors
    ///
    /// As `stack`.
    pub fn parameters(&mut self) -> Result<Vec<Parameter>, SessionError> {
        self.request(
            "parameters",
            &Command::ListParameters,
            |reply| match reply {
                Reply::Parameters(rows) => Ok(rows),
                other => Err(other),
            },
        )
    }

    /// # Errors
    ///
    /// As `stack`.
    pub fn temp_tables(&mut self) -> Result<Vec<NamedKind>, SessionError> {
        self.request(
            "temp_tables",
            &Command::ListTempTables,
            |reply| match reply {
                Reply::TempTables(rows) => Ok(rows),
                other => Err(other),
            },
        )
    }

    /// # Errors
    ///
    /// As `stack`.
    pub fn buffers(&mut self) -> Result<Vec<NamedKind>, SessionError> {
        self.request("buffers", &Command::ListBuffers, |reply| match reply {
            Reply::Buffers(rows) => Ok(rows),
            other => Err(other),
        })
    }

    /// # Errors
    ///
    /// As `stack`.
    pub fn datasets(&mut self) -> Result<Vec<NamedKind>, SessionError> {
        self.request("datasets", &Command::ListDatasets, |reply| match reply {
            Reply::Datasets(rows) => Ok(rows),
            other => Err(other),
        })
    }

    /// The fields of the current record of a buffer.
    ///
    /// # Errors
    ///
    /// As `stack`; `Avm` for a name that is not a buffer.
    pub fn fields(&mut self, buffer: &str) -> Result<Vec<Field>, SessionError> {
        let command = Command::GetFields {
            buffer: buffer.to_owned(),
        };
        self.request("fields", &command, |reply| match reply {
            Reply::Fields { fields, .. } => Ok(fields),
            other => Err(other),
        })
    }

    /// # Errors
    ///
    /// As `stack`; `Avm` for a name that is not an object.
    pub fn class_info(
        &mut self,
        expression: &str,
        depth: Option<u32>,
    ) -> Result<ClassInfo, SessionError> {
        let command = Command::GetClassInfo {
            expression: expression.to_owned(),
            depth,
        };
        self.request("class_info", &command, |reply| match reply {
            Reply::ClassInfo(info) => Ok(info),
            other => Err(other),
        })
    }

    /// # Errors
    ///
    /// As `stack`; `Avm` for a name that is not an array.
    pub fn array(&mut self, name: &str) -> Result<Vec<ArrayItem>, SessionError> {
        let command = Command::GetArray {
            name: name.to_owned(),
        };
        self.request("array", &command, |reply| match reply {
            Reply::Array { items, .. } => Ok(items),
            other => Err(other),
        })
    }

    /// Adds a watch. The AVM does not answer: read it with `watchpoints`.
    ///
    /// # Errors
    ///
    /// `State` unless stopped.
    pub fn watch(&mut self, expression: &str) -> Result<(), SessionError> {
        self.require(State::Stopped, "watch")?;
        self.send(&Command::Watch {
            expression: expression.to_owned(),
        })
    }

    /// # Errors
    ///
    /// As `stack`.
    pub fn watchpoints(&mut self) -> Result<Vec<Watchpoint>, SessionError> {
        self.request("watchpoints", &Command::ShowWatch, |reply| match reply {
            Reply::Watchpoints(rows) => Ok(rows),
            other => Err(other),
        })
    }

    /// Gives back the link, which closes the sockets when it drops.
    pub fn into_link(self) -> L {
        self.link
    }

    fn require(&self, state: State, operation: &'static str) -> Result<(), SessionError> {
        if self.state == state {
            return Ok(());
        }
        Err(SessionError::State {
            operation,
            state: self.state,
        })
    }

    fn send(&mut self, command: &Command) -> Result<(), SessionError> {
        let bytes = command
            .to_bytes(self.config.encoding)
            .map_err(SessionError::Command)?;
        self.link.send(&bytes).map_err(SessionError::Io)
    }

    // Sends a question and reads frames until `accept` takes one.
    fn request<T>(
        &mut self,
        operation: &'static str,
        command: &Command,
        accept: fn(Reply) -> Result<T, Reply>,
    ) -> Result<T, SessionError> {
        self.require(State::Stopped, operation)?;
        self.send(command)?;
        let deadline = Instant::now() + self.config.reply_timeout;
        for _ in 0..FRAMES_PER_WAIT_MAX {
            let reply = self.next_reply(deadline, operation)?;
            match accept(reply) {
                Ok(answer) => return Ok(answer),
                Err(other) => self.skip_or_fail(other)?,
            }
        }
        Err(SessionError::Timeout {
            waiting_for: operation,
        })
    }

    // A frame that is not the answer. A stop notice belongs to the stop that the caller has
    // already got, so it is dropped: the other frames end the call.
    fn skip_or_fail(&mut self, reply: Reply) -> Result<(), SessionError> {
        match reply {
            Reply::Display => Ok(()),
            Reply::Status(status)
                if matches!(
                    status.kind,
                    StatusKind::Stopped { .. } | StatusKind::Interrupted { .. }
                ) =>
            {
                Ok(())
            }
            other => Err(self.unexpected(other)),
        }
    }

    fn stopped(&mut self, listing: Listing) -> Event {
        breakpoints::apply_listing(&mut self.breakpoints, &listing, Authority::Stop);
        self.state = State::Stopped;
        Event::Stopped(Stop {
            listing,
            status: self.status.take(),
        })
    }

    fn unexpected(&mut self, reply: Reply) -> SessionError {
        match reply {
            Reply::Error { text, number } => SessionError::Avm { text, number },
            Reply::FieldsError(text) | Reply::ClassInfoError(text) | Reply::ArrayError(text) => {
                SessionError::Avm { text, number: None }
            }
            other => SessionError::Unexpected(Box::new(other)),
        }
    }

    fn next_reply(
        &mut self,
        deadline: Instant,
        waiting_for: &'static str,
    ) -> Result<Reply, SessionError> {
        for _ in 0..FRAMES_PER_WAIT_MAX {
            if let Some(bytes) = self.next_frame()? {
                return parse_frame(&bytes, self.config.encoding).map_err(SessionError::Parse);
            }
            let now = Instant::now();
            if now >= deadline {
                return Err(SessionError::Timeout { waiting_for });
            }
            self.read_more(deadline - now)?;
        }
        Err(SessionError::Timeout { waiting_for })
    }

    fn next_frame(&mut self) -> Result<Option<Vec<u8>>, SessionError> {
        self.buffer.next_frame().map_err(|error| {
            self.state = State::Closed;
            SessionError::Frame(error)
        })
    }

    fn read_more(&mut self, wait: Duration) -> Result<(), SessionError> {
        match self.link.receive(&mut self.chunk, wait) {
            Ok(0) => {
                self.state = State::Closed;
                Err(SessionError::Disconnected)
            }
            Ok(count) => {
                assert!(count <= self.chunk.len());
                self.buffer.push(&self.chunk[..count]).map_err(|error| {
                    self.state = State::Closed;
                    SessionError::Frame(error)
                })
            }
            Err(error)
                if matches!(
                    error.kind(),
                    io::ErrorKind::TimedOut
                        | io::ErrorKind::WouldBlock
                        | io::ErrorKind::Interrupted
                ) =>
            {
                Ok(())
            }
            Err(error) => {
                self.state = State::Closed;
                Err(SessionError::Io(error))
            }
        }
    }
}

impl fmt::Display for SessionError {
    fn fmt(&self, out: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            SessionError::Io(error) => write!(out, "socket: {error}"),
            SessionError::Frame(error) => error.fmt(out),
            SessionError::Command(error) => error.fmt(out),
            SessionError::Parse(error) => error.fmt(out),
            SessionError::State { operation, state } => {
                write!(out, "{operation} is not possible in state {state:?}")
            }
            SessionError::Avm { text, number } => match number {
                Some(number) => write!(out, "the AVM says: {text} ({number})"),
                None => write!(out, "the AVM says: {text}"),
            },
            SessionError::Unexpected(reply) => write!(out, "unexpected frame {reply:?}"),
            SessionError::Timeout { waiting_for } => write!(out, "no answer for {waiting_for}"),
            SessionError::Disconnected => write!(out, "the AVM closed the connection"),
        }
    }
}

impl std::error::Error for SessionError {}
