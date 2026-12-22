//! A debug session: the order of the start-up, the breakpoints, stop, step, continue, and the
//! questions that a stopped program answers.
//!
//! The AVM answers a question only while it is stopped, and drops the questions it gets while it
//! runs (`break` and `interrupt` excepted), so each call checks the state first: a call that
//! the AVM would leave without an answer is an error and not a wait.
//!
//! A debug adapter drives the client from one thread: it calls `poll` with a short time limit
//! between the messages of its editor. The state that a stop needs is kept in the client, so a
//! `poll` that times out between two frames of a stop loses nothing. A `break` is allowed while
//! the program runs: the call returns at once and `poll` reports the reply.

use std::fmt;
use std::io;
use std::time::{Duration, Instant};

use crate::breakpoints::{self, Authority, Breakpoint};
use crate::command::{AssignKind, BreakpointRequest, Command, CommandError, PropSetting};
use crate::frame::{Encoding, FRAME_BYTES_MAX, FrameBuffer, FrameError};
use crate::link::Link;
use crate::reply::{
    ArrayItem, ClassInfo, Displayed, Field, Listing, NamedKind, Parameter, ParseError, Reply,
    StackFrame, Status, StatusKind, Variable, Watchpoint, parse_frame,
};

const READ_CHUNK_BYTES: usize = 16 * 1024;

/// The most names that one call of `displays` asks about.
pub const DISPLAYS_MAX: usize = 64;

/// What the AVM said to a batch of `assign` or `display` commands.
#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct Answers {
    /// The values, in the order that the AVM answered.
    pub displayed: Vec<Displayed>,
    /// The error frames: the text and the message number at its end. They are not tied to a
    /// command, because the AVM leaves some failures unanswered.
    pub errors: Vec<(String, Option<u32>)>,
}

impl Answers {
    /// The value that came back for a name, whatever the case of its letters (the AVM echoes the
    /// name as it was sent, but a client that compares them must not depend on that).
    #[must_use]
    pub fn value_of(&self, expression: &str) -> Option<&Displayed> {
        self.displayed
            .iter()
            .find(|shown| shown.expression.eq_ignore_ascii_case(expression))
    }
}

// The statuses of a refused `up` and `down`.
const REFUSED_UP_NUMBER: u32 = 3070;
const REFUSED_DOWN_NUMBER: u32 = 3067;

// A bound on the frames one wait reads, in addition to its time limit.
const FRAMES_PER_WAIT_MAX: u32 = 1_000_000;

#[derive(Debug, Clone, Copy)]
pub struct Config {
    pub encoding: Encoding,
    /// The wait for the answer to a command.
    pub reply_timeout: Duration,
    /// The wait for the first stop, after the program is released.
    pub start_timeout: Duration,
    /// The longest frame that is kept. A longer one is dropped up to its NUL and reported as
    /// `FrameError::TooLong`, and the session goes on.
    pub frame_bytes_max: usize,
}

/// The default `reply_timeout`. A stopped AVM answers a question in milliseconds, so a wait this
/// long means that it is gone. A question blocks the thread of the client for up to this time.
pub const REPLY_TIMEOUT_DEFAULT: Duration = Duration::from_secs(5);

/// The default `start_timeout`: the AVM starts, compiles the program if it must, and runs to its
/// first statement.
pub const START_TIMEOUT_DEFAULT: Duration = Duration::from_secs(60);

impl Config {
    /// The defaults for a session in `encoding`, the code page of the AVM's stream (the caller
    /// knows it; there is no default): `REPLY_TIMEOUT_DEFAULT`, `START_TIMEOUT_DEFAULT` and
    /// `FRAME_BYTES_MAX`.
    #[must_use]
    pub fn new(encoding: Encoding) -> Config {
        Config {
            encoding,
            reply_timeout: REPLY_TIMEOUT_DEFAULT,
            start_timeout: START_TIMEOUT_DEFAULT,
            frame_bytes_max: FRAME_BYTES_MAX,
        }
    }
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
    /// The reply to the newest `break` has been read, and the table changed: read
    /// `Client::breakpoints`. The reply may have been read by a question or by `wait_stop`; the
    /// next `poll` still reports it, once.
    BreakpointsChanged,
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
    /// A frame that is not the answer to this call. A question that gets one ends the session
    /// (`State::Closed`): the answers are no longer in step with the questions.
    Unexpected(Box<Reply>),
    /// `MSG_EXIT` came while the call waited: the program ended and the state is `Exited`.
    Exited,
    Timeout {
        waiting_for: &'static str,
    },
    /// The AVM closed the connection before `MSG_EXIT`.
    Disconnected,
    /// `select_frame` was asked for a frame that the stack does not have.
    NoSuchFrame {
        index: usize,
        depth: usize,
    },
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
    // `MSG_ENTER` came and its listing has not. It lives here and not in a call, so a wait that
    // times out between the two frames does not forget it.
    entered: bool,
    // The `break` commands that no reply has answered yet.
    break_replies_due: u32,
    // The table changed from a reply and `poll` has not reported it.
    breakpoints_changed: bool,
    // The reply to the last `break`, while it waits for the stack of the stop.
    waiting_reply: Option<Listing>,
}

impl<L: Link> Client<L> {
    pub fn new(link: L, config: Config) -> Client<L> {
        Client {
            link,
            config,
            buffer: FrameBuffer::with_limit(config.frame_bytes_max),
            chunk: vec![0; READ_CHUNK_BYTES],
            state: State::Connected,
            breakpoints: Vec::new(),
            status: None,
            entered: false,
            break_replies_due: 0,
            breakpoints_changed: false,
            waiting_reply: None,
        }
    }

    #[must_use]
    pub fn state(&self) -> State {
        self.state
    }

    /// What the AVM did with each breakpoint of the last `set_breakpoints`. Every one is
    /// `Pending` until the reply to that `break` has been read.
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
    /// A start that fails ends the session (`State::Closed`), because the sockets are in an
    /// unknown state and a second start would send the commands and the key again.
    ///
    /// # Errors
    ///
    /// `State` when the session has started; `Io` when `release` fails; `Exited` when the
    /// program ends before its first stop (it did not compile, or it has no executable
    /// statement); `Timeout` after `start_timeout`.
    pub fn start(
        &mut self,
        release: impl FnOnce() -> io::Result<()>,
    ) -> Result<Stop, SessionError> {
        self.require(State::Connected, "start")?;
        let outcome = self.first_stop(release);
        if outcome.is_err() && self.state == State::Connected {
            self.state = State::Closed;
        }
        outcome
    }

    fn first_stop(
        &mut self,
        release: impl FnOnce() -> io::Result<()>,
    ) -> Result<Stop, SessionError> {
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
                Reply::Exit => {
                    self.state = State::Exited;
                    return Err(SessionError::Exited);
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
    /// The table is replaced as soon as the command is sent, with every entry `Pending`, so a
    /// failed wait never leaves the old table in place of the set the AVM may hold.
    ///
    /// While the program is stopped the call waits for the reply. While it runs, the call
    /// returns at once and `poll` gives `Event::BreakpointsChanged` when the AVM has answered:
    /// the AVM applies a `break` at the next statement boundary, so the answer can be late.
    ///
    /// # Errors
    ///
    /// `State` unless the program is stopped or runs; `Avm` for an error frame; `Timeout`, which
    /// ends the session.
    pub fn set_breakpoints(
        &mut self,
        requests: &[BreakpointRequest],
    ) -> Result<&[Breakpoint], SessionError> {
        if self.state != State::Stopped && self.state != State::Running {
            return Err(SessionError::State {
                operation: "set_breakpoints",
                state: self.state,
            });
        }
        self.send(&Command::Break(requests.to_vec()))?;
        self.breakpoints = breakpoints::table_of(requests);
        self.waiting_reply = None;
        self.break_replies_due += 1;
        if self.state == State::Stopped {
            self.wait_break_replies()?;
            self.settle_break_reply()?;
            // The caller has the table from this call.
            self.breakpoints_changed = false;
        }
        Ok(&self.breakpoints)
    }

    /// Runs the program on. The stop, or the end, comes with `poll` or `wait_stop`.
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
        self.waiting_reply = None;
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

    /// Ends the program while it is stopped: the AVM runs no more statement, sends `MSG_EXIT`
    /// and ends (`docs/design/debugger.md`, "Ending the program"). It is not the same as closing
    /// the connection, after which the AVM runs the program to its end. The call returns when
    /// the command is sent; `poll` or `wait_stop` then gives `Event::Exited`.
    ///
    /// # Errors
    ///
    /// `State` unless the program is stopped; `Io` when the command cannot be sent.
    pub fn stop_program(&mut self) -> Result<(), SessionError> {
        self.require(State::Stopped, "stop_program")?;
        self.send(&Command::Stop)?;
        // The AVM answers with `MSG_EXIT` only, as it does to a `cont` that ends the program.
        self.state = State::Running;
        Ok(())
    }

    /// Reads the frames that the AVM has sent, for at most `timeout`, and gives the first event:
    /// a stop, the end of the program, or the reply to a `break` sent while the program ran.
    /// `None` is a time-out. Nothing is lost between two calls, also when a call ends between
    /// the frames of one stop.
    ///
    /// A breakpoint sends its status before the listing, so it is in the stop. An interrupt sends
    /// its status after the listing, and it is not.
    ///
    /// # Errors
    ///
    /// `State` unless the program runs or is stopped; `Avm` for an error frame; `Parse`.
    pub fn poll(&mut self, timeout: Duration) -> Result<Option<Event>, SessionError> {
        if self.state != State::Running && self.state != State::Stopped {
            return Err(SessionError::State {
                operation: "poll",
                state: self.state,
            });
        }
        self.poll_until(Instant::now() + timeout, true)
    }

    /// Waits for the next stop or the end of the program.
    ///
    /// # Errors
    ///
    /// `State` unless the program runs; `Timeout` after `timeout`, and the state stays `Running`.
    pub fn wait_stop(&mut self, timeout: Duration) -> Result<Event, SessionError> {
        self.require(State::Running, "wait_stop")?;
        let deadline = Instant::now() + timeout;
        // A change of the table stays for the next `poll`.
        self.poll_until(deadline, false)?
            .ok_or(SessionError::Timeout {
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

    /// Selects a frame of the stack, counted from the newest (0, which is where a stop starts).
    /// The questions that follow (`variables`, `parameters`, the buffers, `class_info`, `array`
    /// and `watch`) are about that frame. The AVM selects the newest frame again at the next
    /// stop, and a caller restores it with `select_frame(0)` when it wants the stop's own frame.
    ///
    /// The AVM answers each `up` and `down` with the `MSG_LISTING` of the file of the frame that
    /// it selected, and with a status (3070 or 3067) when the move is refused. So the call reads
    /// the stack, sends exactly the moves that reach `index`, takes the answer of each, and reads
    /// the stack again to check them. The listing describes the file of the frame and is not a
    /// stop: it changes nothing in the client.
    ///
    /// # Errors
    ///
    /// As `stack`; `NoSuchFrame` for an `index` beyond the stack; `Unexpected` when a move is
    /// refused or the stack that follows the moves does not select `index`.
    pub fn select_frame(&mut self, index: usize) -> Result<(), SessionError> {
        let before = self.stack()?;
        let depth = before.len();
        if index >= depth {
            return Err(SessionError::NoSuchFrame { index, depth });
        }
        let selected = selected_from_newest(&before);
        if selected == Some(index) {
            return Ok(());
        }
        let selected = selected.unwrap_or(0);
        let (command, moves) = match index.cmp(&selected) {
            std::cmp::Ordering::Greater => (Command::Up, index - selected),
            _ => (Command::Down, selected - index),
        };
        assert!(moves <= depth);
        for _ in 0..moves {
            if self.move_frame(&command)?.is_none() {
                let after = self.stack()?;
                return Err(SessionError::Unexpected(Box::new(Reply::StackIde(after))));
            }
        }
        let after = self.stack()?;
        if selected_from_newest(&after) == Some(index) {
            return Ok(());
        }
        Err(SessionError::Unexpected(Box::new(Reply::StackIde(after))))
    }

    // One `up` or `down`: the listing of the new frame's file, or `None` for a refused move.
    fn move_frame(&mut self, command: &Command) -> Result<Option<Listing>, SessionError> {
        self.request("select_frame", command, |reply| match reply {
            Reply::Listing(listing) => Ok(Some(listing)),
            Reply::Status(Status {
                number: Some(REFUSED_UP_NUMBER | REFUSED_DOWN_NUMBER),
                ..
            }) => Ok(None),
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

    /// Adds a watch and returns the watch list. The AVM does not answer a `watch` when it takes
    /// it, but D0 did not try every kind of expression, so an error frame may come. The client
    /// sends `show watch` straight after, and an error frame that comes before the list is the
    /// answer to the `watch`: the call then returns it as `Avm`, after the list has been read.
    ///
    /// # Errors
    ///
    /// `State` unless stopped; `Command` for an expression with a `;`, NUL or line break; `Avm`.
    pub fn watch(&mut self, expression: &str) -> Result<Vec<Watchpoint>, SessionError> {
        self.require(State::Stopped, "watch")?;
        let watch = Command::Watch {
            expression: expression.to_owned(),
        };
        // Check both before one is sent.
        watch.text().map_err(SessionError::Command)?;
        self.send(&watch)?;
        self.send(&Command::ShowWatch)?;
        let deadline = Instant::now() + self.config.reply_timeout;
        let mut failure = None;
        for _ in 0..FRAMES_PER_WAIT_MAX {
            match self.next_reply_or_close(deadline, "watch")? {
                Reply::Watchpoints(rows) => return failure.map_or(Ok(rows), Err),
                reply @ Reply::Error { .. } => {
                    if self.break_replies_due > 0 {
                        return Err(self.error_while_break_due(reply, false));
                    }
                    if failure.is_none() {
                        failure = Some(self.unexpected(reply));
                    }
                }
                other => self.absorb(other)?,
            }
        }
        Err(self.close_on_timeout("watch"))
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

    /// Sets a variable, a parameter, a field or an array item of the selected frame to a
    /// constant (`assign`). The AVM answers nothing when it takes the value and an error frame when
    /// it does not, and D6b saw that it can also answer nothing to a command that failed, so the
    /// call sends `show stack-ide` after it and reads up to that answer: an error frame before it
    /// is the answer to the `assign`.
    ///
    /// The AVM assigns a property too, and runs its setter. The caller must not name one.
    ///
    /// # Errors
    ///
    /// `State` unless stopped; `Command` for a target or a value that would split the command;
    /// `Avm` with the AVM's text when it refused the value.
    pub fn assign(
        &mut self,
        kind: Option<AssignKind>,
        target: &str,
        value: &str,
    ) -> Result<(), SessionError> {
        let command = Command::Assign {
            kind,
            target: target.to_owned(),
            value: value.to_owned(),
        };
        let answers = self.ask_all("assign", &[command])?;
        match answers.errors.into_iter().next() {
            Some((text, number)) => Err(SessionError::Avm { text, number }),
            None => Ok(()),
        }
    }

    /// Reads the values of names with `display`, in the selected frame, with no watch kept. Each
    /// value that the AVM gave comes back with the name as it was sent; a name that the AVM
    /// refused, and one that it left unanswered, has none. The AVM answers some failures with
    /// nothing at all (a path through a property whose handle is not valid), so the call reads up
    /// to the answer of a `show stack-ide` that follows the questions.
    ///
    /// `display` reads a property by running its getter. The caller names variables, parameters,
    /// fields and attributes of handles that are variables, and no property.
    ///
    /// # Errors
    ///
    /// As `assign`, and `Command` for more than `DISPLAYS_MAX` names.
    pub fn displays(&mut self, expressions: &[String]) -> Result<Answers, SessionError> {
        if expressions.len() > DISPLAYS_MAX {
            return Err(SessionError::Command(CommandError::InvalidArgument {
                command: "display",
                reason: "too many names in one call",
            }));
        }
        let commands: Vec<Command> = expressions
            .iter()
            .map(|expression| Command::Display {
                expression: expression.clone(),
            })
            .collect();
        self.ask_all("display", &commands)
    }

    // Sends the commands and then `show stack-ide`, and reads the frames up to the stack. What
    // came before it is the answer to the commands: values from `display`, and error texts.
    fn ask_all(
        &mut self,
        operation: &'static str,
        commands: &[Command],
    ) -> Result<Answers, SessionError> {
        self.require(State::Stopped, operation)?;
        // Check each before one is sent: a refused command would leave the others unanswered.
        for command in commands {
            command.text().map_err(SessionError::Command)?;
        }
        for command in commands {
            self.send(command)?;
        }
        self.send(&Command::ShowStackIde)?;
        let deadline = Instant::now() + self.config.reply_timeout;
        let mut answers = Answers::default();
        for _ in 0..FRAMES_PER_WAIT_MAX {
            match self.next_reply_or_close(deadline, operation)? {
                Reply::StackIde(_)
                | Reply::Status(Status {
                    kind: StatusKind::EmptyStack,
                    ..
                }) => return Ok(answers),
                Reply::Displayed(shown) => answers.displayed.push(shown),
                reply @ Reply::Error { .. } => {
                    if self.break_replies_due > 0 {
                        return Err(self.error_while_break_due(reply, false));
                    }
                    if let Reply::Error { text, number } = reply {
                        answers.errors.push((text, number));
                    }
                }
                other => self.absorb(other)?,
            }
        }
        Err(self.close_on_timeout(operation))
    }

    /// Ends the session: every later call fails with `State`. For a caller that knows that the
    /// AVM is in a state the client cannot repair, such as a selected frame that a move failed to
    /// restore, where the next answer would be about another frame than the one asked for.
    pub fn abandon(&mut self) {
        self.state = State::Closed;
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
        self.link.send(&bytes).map_err(|error| {
            self.state = State::Closed;
            SessionError::Io(error)
        })
    }

    // Sends a question and reads frames until `accept` takes one. A question that gets no answer
    // in time, or a frame that is not an answer, ends the session: the next answer would be
    // taken for the answer to the next question.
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
            let reply = self.next_reply_or_close(deadline, operation)?;
            match accept(reply) {
                Ok(answer) => {
                    self.settle_break_reply()?;
                    return Ok(answer);
                }
                Err(other) => self.absorb(other)?,
            }
        }
        Err(self.close_on_timeout(operation))
    }

    // Reads frames until every `break` that was sent has its reply.
    fn wait_break_replies(&mut self) -> Result<(), SessionError> {
        let deadline = Instant::now() + self.config.reply_timeout;
        for _ in 0..FRAMES_PER_WAIT_MAX {
            if self.break_replies_due == 0 {
                return Ok(());
            }
            match self.next_reply_or_close(deadline, "set_breakpoints")? {
                reply @ Reply::Error { .. } => {
                    // Only `break` replies are due, so an error answers one if it is the only
                    // one.
                    return Err(self.error_while_break_due(reply, true));
                }
                other => self.absorb(other)?,
            }
        }
        Err(self.close_on_timeout("set_breakpoints"))
    }

    // A frame that is not the answer of the call that reads it. A stop notice belongs to the
    // stop that the caller has already got, so it is dropped. The reply to an earlier `break`
    // is read. The end of the program ends the call. Anything else is not in step.
    fn absorb(&mut self, reply: Reply) -> Result<(), SessionError> {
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
            Reply::Listing(listing) if self.break_replies_due > 0 => {
                self.break_reply(&listing);
                Ok(())
            }
            Reply::Exit => {
                self.state = State::Exited;
                self.entered = false;
                Err(SessionError::Exited)
            }
            reply @ Reply::Error { .. } if self.break_replies_due > 0 => {
                Err(self.error_while_break_due(reply, false))
            }
            other => {
                let error = self.unexpected(other);
                if matches!(error, SessionError::Unexpected(_)) {
                    self.state = State::Closed;
                }
                Err(error)
            }
        }
    }

    // Only the reply to the newest `break` describes the table: the replies before it describe
    // sets that it replaced, and they change nothing.
    fn break_reply(&mut self, listing: &Listing) {
        assert!(self.break_replies_due > 0);
        self.break_replies_due -= 1;
        if self.break_replies_due > 0 {
            return;
        }
        if breakpoints::needs_stack(&self.breakpoints, listing) {
            // A running program has no stack to read: the breakpoints wait for a stop.
            if self.state == State::Stopped {
                self.waiting_reply = Some(listing.clone());
            }
            return;
        }
        breakpoints::apply_listing(&mut self.breakpoints, listing, Authority::Reply, &[]);
        self.breakpoints_changed = true;
    }

    // Applies the reply to a `break` that waited for the stack of the stop.
    fn settle_break_reply(&mut self) -> Result<(), SessionError> {
        if let Some(listing) = self.waiting_reply.take() {
            self.apply_stopped(&listing, Authority::Reply)?;
            self.breakpoints_changed = true;
        }
        Ok(())
    }

    // Applies a listing that the program is stopped at, with the stack when the listing needs it.
    fn apply_stopped(
        &mut self,
        listing: &Listing,
        authority: Authority,
    ) -> Result<(), SessionError> {
        let stack = if breakpoints::needs_stack(&self.breakpoints, listing) {
            self.stack()?
        } else {
            Vec::new()
        };
        breakpoints::apply_listing(&mut self.breakpoints, listing, authority, &stack);
        Ok(())
    }

    // An error frame while a `break` reply is due. The AVM numbers its errors no more than its
    // replies, so the frame belongs to the `break` only when `alone` (nothing else waits for an
    // answer) and exactly one reply is due. In any other case the answers are no longer in step
    // and the session ends.
    fn error_while_break_due(&mut self, reply: Reply, alone: bool) -> SessionError {
        if alone && self.break_replies_due == 1 {
            self.break_replies_due = 0;
        } else {
            self.state = State::Closed;
        }
        self.unexpected(reply)
    }

    // `report_changes` is false for a caller that waits for a stop only: it leaves a change of
    // the table for the next `poll`.
    fn poll_until(
        &mut self,
        deadline: Instant,
        report_changes: bool,
    ) -> Result<Option<Event>, SessionError> {
        for _ in 0..FRAMES_PER_WAIT_MAX {
            if report_changes && self.breakpoints_changed {
                self.breakpoints_changed = false;
                return Ok(Some(Event::BreakpointsChanged));
            }
            let reply = match self.next_reply(deadline, "an event") {
                Ok(reply) => reply,
                Err(SessionError::Timeout { .. }) => return Ok(None),
                Err(error) => return Err(self.stop_unreadable(error)),
            };
            if let Some(event) = self.on_event_frame(reply)? {
                return Ok(Some(event));
            }
        }
        Ok(None)
    }

    fn on_event_frame(&mut self, reply: Reply) -> Result<Option<Event>, SessionError> {
        match reply {
            Reply::Display => Ok(None),
            // The status of an interrupt follows its listing, so one that comes outside a stop
            // belongs to the stop before.
            Reply::Status(status)
                if !self.entered && matches!(status.kind, StatusKind::Interrupted { .. }) =>
            {
                Ok(None)
            }
            Reply::Status(_) if self.state == State::Stopped => Ok(None),
            Reply::Status(status) => {
                self.status = Some(status);
                Ok(None)
            }
            Reply::Enter if self.state == State::Running => {
                self.entered = true;
                Ok(None)
            }
            Reply::Listing(listing) if self.entered => self.stopped(listing).map(Some),
            Reply::Listing(listing) if self.break_replies_due > 0 => {
                self.break_reply(&listing);
                self.settle_break_reply()?;
                Ok(None)
            }
            Reply::Exit => {
                self.state = State::Exited;
                self.entered = false;
                self.status = None;
                Ok(Some(Event::Exited))
            }
            reply @ Reply::Error { .. } if self.break_replies_due > 0 => {
                Err(self.error_while_break_due(reply, true))
            }
            other => Err(self.unexpected(other)),
        }
    }

    // A frame that cannot be read inside a stop: the listing is lost, and the next listing, which
    // can be the reply to a `break`, would be taken for it. The session ends.
    fn stop_unreadable(&mut self, error: SessionError) -> SessionError {
        if self.entered && matches!(error, SessionError::Frame(_) | SessionError::Parse(_)) {
            self.entered = false;
            self.status = None;
            self.state = State::Closed;
        }
        error
    }

    fn stopped(&mut self, listing: Listing) -> Result<Event, SessionError> {
        self.entered = false;
        self.state = State::Stopped;
        let status = self.status.take();
        // A listing that the AVM wrote before it read a newer `break` describes the old set.
        if self.break_replies_due == 0 {
            self.apply_stopped(&listing, Authority::Stop)?;
        }
        Ok(Event::Stopped(Stop { listing, status }))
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

    fn close_on_timeout(&mut self, waiting_for: &'static str) -> SessionError {
        self.state = State::Closed;
        SessionError::Timeout { waiting_for }
    }

    fn next_reply_or_close(
        &mut self,
        deadline: Instant,
        waiting_for: &'static str,
    ) -> Result<Reply, SessionError> {
        match self.next_reply(deadline, waiting_for) {
            Err(SessionError::Timeout { .. }) => Err(self.close_on_timeout(waiting_for)),
            other => other,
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

    // A frame over the limit is dropped by the buffer, up to its NUL: that call fails and the
    // session goes on.
    fn next_frame(&mut self) -> Result<Option<Vec<u8>>, SessionError> {
        self.buffer.next_frame().map_err(SessionError::Frame)
    }

    fn read_more(&mut self, wait: Duration) -> Result<(), SessionError> {
        match self.link.receive(&mut self.chunk, wait) {
            Ok(0) => {
                self.state = State::Closed;
                Err(SessionError::Disconnected)
            }
            Ok(count) => {
                assert!(count <= self.chunk.len());
                self.buffer.push(&self.chunk[..count]);
                Ok(())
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

// The position of the selected row (`Y`) of a stack, counted from the newest row.
fn selected_from_newest(rows: &[StackFrame]) -> Option<usize> {
    rows.iter().rev().position(|row| row.current)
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
            SessionError::Exited => write!(out, "the program ended"),
            SessionError::Disconnected => write!(out, "the AVM closed the connection"),
            SessionError::NoSuchFrame { index, depth } => {
                write!(out, "frame {index} does not exist: the stack has {depth}")
            }
        }
    }
}

impl std::error::Error for SessionError {}
