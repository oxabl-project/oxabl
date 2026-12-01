//! The adapter: the phases of a debug session, and the loop that serves the editor and the AVM.
//!
//! One thread runs the loop. It owns the client of the AVM and the output to the editor, so no
//! lock guards either. The messages of the editor, the output of the AVM process and the result
//! of a start reach the loop through one bounded queue (`inbound`). While the program runs the
//! loop polls the AVM for a short time between two items of the queue, so a message of the
//! editor waits at most that long.

use std::io::Write;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{Receiver, RecvTimeoutError, SyncSender};
use std::time::{Duration, Instant};

use oxabl_debug::{Resume, State};
use serde_json::{Value, json};

use crate::args::{self, AttachArguments, DisconnectArguments, LaunchArguments};
use crate::book::Book;
use crate::debuggee::{self, Debuggee};
use crate::inbound::Inbound;
use crate::message::{Output, Request, parse_request};
use crate::session::{
    RanBecause, Session, StartParams, Started, encoding_of, spawn_start, timeout_of,
};
use crate::stops;

/// The longest that the loop waits for an item while the program is stopped or has ended.
const IDLE_WAIT: Duration = Duration::from_millis(50);
/// The wait of one poll of the AVM while the program runs: the latency of a message of the
/// editor in that time.
const RUNNING_POLL: Duration = Duration::from_millis(20);
const STOPPED_POLL: Duration = Duration::from_millis(1);
/// The items that the loop takes from the queue before it polls the AVM again.
const ITEMS_PER_TURN: u32 = 32;
/// How long the adapter waits, after the program ended, for the output of the process.
const OVER_WAIT: Duration = Duration::from_secs(5);

pub enum Phase {
    /// No launch or attach yet, or one that failed.
    Idle,
    Starting(Box<Starting>),
    Debugging(Box<Session>),
    /// The program ended. Only `disconnect` and `terminate` are served.
    Over(Box<Over>),
}

pub struct Starting {
    pub request: Request,
    pub cancel: Arc<AtomicBool>,
    pub debuggee: Option<Debuggee>,
    pub wrapper: Option<String>,
    pub stop_on_entry: bool,
    pub outputs_open: u8,
}

pub struct Over {
    pub debuggee: Option<Debuggee>,
    pub outputs_open: u8,
    pub since: Instant,
    pub reported: bool,
    /// A launch that failed: its response waits until the output of the process is read, so the
    /// editor gets the errors that say why.
    pub failure: Option<(Request, String)>,
}

pub struct Adapter<W: Write> {
    pub out: Output<W>,
    pub receiver: Receiver<Inbound>,
    pub sender: SyncSender<Inbound>,
    pub phase: Phase,
    pub done: bool,
    /// The input held bytes that cannot be framed.
    pub input_failed: bool,
}

impl<W: Write> Adapter<W> {
    pub fn new(out: Output<W>, receiver: Receiver<Inbound>, sender: SyncSender<Inbound>) -> Self {
        Adapter {
            out,
            receiver,
            sender,
            phase: Phase::Idle,
            done: false,
            input_failed: false,
        }
    }

    /// Serves until the editor disconnects or goes away.
    pub fn run(&mut self) {
        // The loop ends only through `done`, a closed queue or a broken output.
        while !self.done && !self.out.is_broken() {
            if !self.take_items() {
                break;
            }
            self.tick();
        }
        self.shut_down();
    }

    // Takes the items that wait, the first one after a wait. `false` when the queue is closed.
    fn take_items(&mut self) -> bool {
        let mut wait = self.wait();
        for _ in 0..ITEMS_PER_TURN {
            match self.receiver.recv_timeout(wait) {
                Ok(item) => self.handle(item),
                Err(RecvTimeoutError::Timeout) => return true,
                Err(RecvTimeoutError::Disconnected) => return false,
            }
            if self.done {
                return true;
            }
            wait = Duration::ZERO;
        }
        true
    }

    fn wait(&self) -> Duration {
        match &self.phase {
            Phase::Debugging(session) if session.client.state() == State::Running => Duration::ZERO,
            _ => IDLE_WAIT,
        }
    }

    fn handle(&mut self, item: Inbound) {
        match item {
            Inbound::Message(body) => match parse_request(&body) {
                Ok(request) => self.dispatch(request),
                Err(malformed) => self.out.reject(&malformed),
            },
            Inbound::InputEnded(error) => {
                if let Some(error) = error {
                    self.input_failed = true;
                    self.out.output("stderr", &format!("{error}\n"));
                }
                self.done = true;
            }
            Inbound::Output { category, text } => self.out.output(category, &text),
            Inbound::OutputClosed => self.output_closed(),
            Inbound::Started(result) => self.on_started(*result),
        }
    }

    fn output_closed(&mut self) {
        match &mut self.phase {
            Phase::Starting(starting) => {
                starting.outputs_open = starting.outputs_open.saturating_sub(1);
            }
            Phase::Debugging(session) => {
                session.outputs_open = session.outputs_open.saturating_sub(1);
            }
            Phase::Over(over) => over.outputs_open = over.outputs_open.saturating_sub(1),
            Phase::Idle => {}
        }
    }

    // Reads what the AVM sent, and looks whether the ended program has told its last.
    fn tick(&mut self) {
        let polled = match &mut self.phase {
            Phase::Debugging(session) => {
                let wait = match session.client.state() {
                    State::Running => RUNNING_POLL,
                    _ => STOPPED_POLL,
                };
                session.client.poll(wait)
            }
            Phase::Over(_) => {
                self.check_over();
                return;
            }
            _ => return,
        };
        match polled {
            Ok(Some(event)) => self.on_event(event),
            Ok(None) => {}
            Err(error) => {
                let text = self.fail(error);
                self.out.output("console", &format!("{text}\n"));
            }
        }
    }

    pub fn dispatch(&mut self, request: Request) {
        let result = match request.command.as_str() {
            "initialize" => Ok(capabilities()),
            "launch" => return self.launch(request),
            "attach" => return self.attach(request),
            "disconnect" => return self.disconnect(&request),
            "terminate" => self.terminate(),
            "configurationDone" => self.configuration_done(),
            "setBreakpoints" => self.set_breakpoints(&request.arguments),
            "setExceptionBreakpoints" => Ok(json!({})),
            "threads" => Ok(json!({"threads": [{"id": 1, "name": "main"}]})),
            "stackTrace" => self.stack_trace(&request.arguments),
            "scopes" => Ok(json!({"scopes": []})),
            "variables" => Ok(json!({"variables": []})),
            "continue" => self.resume(Resume::Continue, "continue"),
            "next" => self.resume(Resume::Next, "next"),
            "stepIn" => self.resume(Resume::Step, "stepIn"),
            "stepOut" => self.resume(Resume::StepOut, "stepOut"),
            "pause" => self.pause(),
            other => Err(format!("{other} is not supported")),
        };
        self.out.respond(&request, result);
    }

    fn launch(&mut self, request: Request) {
        match self.begin_launch(&request) {
            Ok(starting) => self.phase = Phase::Starting(Box::new(starting)),
            Err(text) => self.out.respond(&request, Err(text)),
        }
    }

    fn begin_launch(&mut self, request: &Request) -> Result<Starting, String> {
        self.require_idle()?;
        let arguments: LaunchArguments = args::read(&request.arguments)?;
        let encoding = encoding_of(arguments.encoding.as_deref())?;
        let timeout = timeout_of(arguments.start_timeout_seconds)?;
        let plan = debuggee::plan(&arguments)?;
        let (process, stdin) =
            debuggee::spawn(&plan, &self.sender).map_err(|error| error.to_string())?;
        let cancel = Arc::new(AtomicBool::new(false));
        let params = StartParams {
            host: plan.host.clone(),
            port: plan.port,
            encoding,
            timeout,
            key_to: Some(stdin),
        };
        spawn_start(params, Arc::clone(&cancel), self.sender.clone());
        Ok(Starting {
            request: request.clone(),
            cancel,
            debuggee: Some(process),
            wrapper: Some(plan.wrapper_name),
            stop_on_entry: arguments.stop_on_entry,
            outputs_open: 2,
        })
    }

    fn attach(&mut self, request: Request) {
        match self.begin_attach(&request) {
            Ok(starting) => self.phase = Phase::Starting(Box::new(starting)),
            Err(text) => self.out.respond(&request, Err(text)),
        }
    }

    fn begin_attach(&mut self, request: &Request) -> Result<Starting, String> {
        self.require_idle()?;
        let arguments: AttachArguments = args::read(&request.arguments)?;
        let port = arguments.port.ok_or("port is missing")?;
        let params = StartParams {
            host: arguments
                .host
                .clone()
                .unwrap_or_else(|| "127.0.0.1".to_string()),
            port,
            encoding: encoding_of(arguments.encoding.as_deref())?,
            timeout: timeout_of(arguments.start_timeout_seconds)?,
            key_to: None,
        };
        let cancel = Arc::new(AtomicBool::new(false));
        spawn_start(params, Arc::clone(&cancel), self.sender.clone());
        Ok(Starting {
            request: request.clone(),
            cancel,
            debuggee: None,
            wrapper: None,
            stop_on_entry: arguments.stop_on_entry,
            outputs_open: 0,
        })
    }

    fn require_idle(&self) -> Result<(), String> {
        match self.phase {
            Phase::Idle => Ok(()),
            _ => Err("a session is already running".to_string()),
        }
    }

    // The result of the start thread: the session is stopped at its first stop, or it failed.
    fn on_started(&mut self, result: Result<Started, String>) {
        let Phase::Starting(starting) = std::mem::replace(&mut self.phase, Phase::Idle) else {
            // The editor disconnected while the start ran.
            return;
        };
        let starting = *starting;
        // The first stop is in the wrapper when the target did not run: it did not compile, or
        // its name was not found.
        let result = result.and_then(|started| {
            match stops::is_wrapper(&started.stop.listing.file, starting.wrapper.as_deref()) {
                true => Err("the program did not start: its output says why".to_string()),
                false => Ok(started),
            }
        });
        match result {
            Ok(started) => self.start_succeeded(starting, started),
            Err(text) => self.start_failed(starting, text),
        }
    }

    fn start_failed(&mut self, starting: Starting, text: String) {
        if starting.debuggee.is_none() {
            self.out.respond(&starting.request, Err(text));
            return;
        }
        // The process may still say why: let its output come, then answer the launch.
        self.phase = Phase::Over(Box::new(Over {
            debuggee: starting.debuggee,
            outputs_open: starting.outputs_open,
            since: Instant::now(),
            reported: false,
            failure: Some((starting.request, text)),
        }));
    }

    fn start_succeeded(&mut self, starting: Starting, started: Started) {
        self.phase = Phase::Debugging(Box::new(Session {
            client: started.client,
            debuggee: starting.debuggee,
            stdin: started.stdin,
            wrapper: starting.wrapper,
            stop_on_entry: starting.stop_on_entry,
            book: Book::default(),
            ran_because: RanBecause::Continue,
            pause_requested: false,
            configured: false,
            outputs_open: starting.outputs_open,
        }));
        self.out.respond(&starting.request, Ok(Value::Null));
        // The AVM is stopped at its first stop, so the editor can send its breakpoints now.
        self.out.event("initialized", Value::Null);
    }

    fn disconnect(&mut self, request: &Request) {
        let arguments: DisconnectArguments = args::read(&request.arguments).unwrap_or_default();
        let launched = self.is_launch();
        let terminate = arguments.terminate_debuggee.unwrap_or(launched);
        self.cancel_start();
        if terminate {
            self.terminate_debuggee();
        }
        self.out.respond(request, Ok(Value::Null));
        self.done = true;
    }

    fn terminate(&mut self) -> Result<Value, String> {
        if !self.is_launch() {
            return Err("terminate is not possible for an attached AVM: disconnect".to_string());
        }
        self.terminate_debuggee();
        // Close the debug connection too. A process that the kill did not reach (an AVM behind
        // `docker exec`) then runs on to its end, as the AVM does when its client is lost,
        // and does not stay stopped for ever.
        self.end_program(Some("the program was terminated"));
        Ok(Value::Null)
    }

    fn is_launch(&self) -> bool {
        match &self.phase {
            Phase::Starting(starting) => starting.debuggee.is_some(),
            Phase::Debugging(session) => session.is_launch(),
            Phase::Over(over) => over.debuggee.is_some(),
            Phase::Idle => false,
        }
    }

    fn cancel_start(&self) {
        if let Phase::Starting(starting) = &self.phase {
            starting.cancel.store(true, Ordering::Relaxed);
        }
    }

    // Stops the AVM process of a launch. The sockets close with it, and the loop sees the end.
    fn terminate_debuggee(&mut self) {
        let process = match &mut self.phase {
            Phase::Starting(starting) => starting.debuggee.as_mut(),
            Phase::Debugging(session) => session.debuggee.as_mut(),
            Phase::Over(over) => over.debuggee.as_mut(),
            Phase::Idle => None,
        };
        if let Some(process) = process {
            process.terminate();
        }
    }

    // The editor is gone or has disconnected: the AVM process of a launch must not outlive it.
    fn shut_down(&mut self) {
        self.cancel_start();
        self.terminate_debuggee();
    }

    // The ended program reports its exit once its process and its output are done.
    fn check_over(&mut self) {
        let Phase::Over(over) = &mut self.phase else {
            return;
        };
        if over.reported {
            return;
        }
        let code = over.debuggee.as_mut().and_then(Debuggee::try_exit);
        let waiting = over.debuggee.is_some() && code.is_none();
        let late = over.since.elapsed() >= OVER_WAIT;
        if (waiting || over.outputs_open > 0) && !late {
            return;
        }
        over.reported = true;
        if let Some((request, text)) = over.failure.take() {
            if let Some(process) = over.debuggee.as_mut() {
                process.terminate();
            }
            self.out.output("stderr", &format!("{text}\n"));
            self.out.respond(&request, Err(text));
            return;
        }
        let exit_code = over.debuggee.is_some().then(|| code.unwrap_or(-1));
        if let Some(process) = over.debuggee.as_mut() {
            process.remove_wrapper();
        }
        if let Some(code) = exit_code {
            self.out.event("exited", json!({"exitCode": code}));
        }
        self.out.event("terminated", Value::Null);
    }
}

fn capabilities() -> Value {
    json!({
        "supportsConfigurationDoneRequest": true,
        "supportsTerminateRequest": true,
        "supportTerminateDebuggee": true,
        "supportsSetVariable": false,
        "supportsEvaluateForHovers": false,
        "supportsStepBack": false,
        "exceptionBreakpointFilters": []
    })
}
