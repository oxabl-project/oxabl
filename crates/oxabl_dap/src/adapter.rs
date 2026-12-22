//! The adapter: the phases of a debug session, and the loop that serves the editor and the AVM.
//!
//! One thread runs the loop. It owns the client of the AVM and the output to the editor, so no
//! lock guards either. The messages of the editor, the output of the AVM process and the result
//! of a start reach the loop through one bounded queue (`inbound`). While the program runs the
//! loop polls the AVM for a short time between two items of the queue, so a message of the
//! editor waits at most that long.

use std::io::Write;
use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::mpsc::{Receiver, RecvTimeoutError, SyncSender};
use std::time::{Duration, Instant};

use oxabl_debug::{Event, Resume, State};
use serde_json::{Value, json};

use crate::args::{self, AttachArguments, DisconnectArguments, LaunchArguments};
use crate::book::Book;
use crate::debuggee::{self, Debuggee, Ended};
use crate::inbound::Inbound;
use crate::message::{Output, Request, parse_request};
use crate::method;
use crate::pasoe;
use crate::pathmap::PathMap;
use crate::session::{
    AvmNotice, RanBecause, Session, StartParams, Started, encoding_of, spawn_start, timeout_of,
};
use crate::sources::Sources;
use crate::stops;
use crate::vars::{Handles, Watches};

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
/// How long a program that runs gets to stop at its next statement before the adapter ends it
/// another way. A program in a long statement does not read the debug connection.
const INTERRUPT_WAIT: Duration = Duration::from_secs(2);
/// How long the AVM gets to answer the `stop` command.
const STOP_WAIT: Duration = Duration::from_secs(3);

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
    pub runs_method: bool,
    pub outputs_open: u8,
    pub sources: Sources,
    /// What the AVM of a launch says before the connection.
    pub notice: Option<Arc<AvmNotice>>,
}

pub struct Over {
    pub debuggee: Option<Debuggee>,
    pub outputs_open: u8,
    pub since: Instant,
    pub reported: bool,
    /// A launch that failed: its response waits until the output of the process is read, so the
    /// editor gets the errors that say why.
    pub failure: Option<(Request, String)>,
    /// The editor asked for `terminate` during the start: it gets `terminated` after the failed
    /// launch.
    pub notify_terminated: bool,
    /// The AVM told that its program ended (`MSG_EXIT`). A lost connection does not show it.
    pub program_ended: bool,
}

pub struct Adapter<W: Write> {
    pub out: Output<W>,
    pub receiver: Receiver<Inbound>,
    pub sender: SyncSender<Inbound>,
    pub phase: Phase,
    pub done: bool,
    /// The input held bytes that cannot be framed.
    pub input_failed: bool,
    /// `disconnect` with `terminateDebuggee: false`: the AVM of a launch runs on.
    pub keep_debuggee: bool,
    /// The AVM was ended on a request, and the editor was told.
    pub avm_ended: bool,
    /// The path map of the session, for the paths in the output of the AVM.
    pub paths: PathMap,
    /// The editor said that it takes the `invalidated` event (`supportsInvalidatedEvent`).
    pub invalidated_event: bool,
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
            keep_debuggee: false,
            avm_ended: false,
            paths: PathMap::default(),
            invalidated_event: false,
        }
    }

    /// Serves until the editor disconnects or goes away.
    pub fn run(&mut self) {
        // The loop ends only through `done`, a closed queue or a broken output.
        while !self.done && !self.out.is_broken() {
            if !self.take_items() {
                break;
            }
            // A disconnect ends the program, and nothing is left to read from the session.
            if !self.done {
                self.tick();
            }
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
            Inbound::Output { category, text } => self.on_output(category, &text),
            Inbound::OutputClosed => self.output_closed(),
            Inbound::Started(result) => self.on_started(*result),
        }
    }

    // The wrapper writes its line with the process id of the AVM before the program runs, so the
    // first marker line of the standard output is the wrapper's, in whatever phase it arrives:
    // the thread that reads the output can deliver it after the start is over. The same text
    // later, from the program, is output (`Debuggee::take_pid_line`).
    fn on_output(&mut self, category: &'static str, text: &str) {
        if category == "stdout" {
            if let Phase::Starting(starting) = &self.phase {
                if let Some(notice) = &starting.notice {
                    notice.read(text);
                }
            }
            if self
                .debuggee_mut()
                .is_some_and(|process| process.take_pid_line(text))
            {
                self.on_wrapper_line();
                return;
            }
        }
        let text = self.paths.rewrite_output(text);
        self.out.output(category, &text);
    }

    // The wrapper runs and will wait for its key: the start thread may connect. An AVM that could
    // not open its port is ended instead, while its input is open, because the wrapper runs the
    // program when the input ends.
    fn on_wrapper_line(&mut self) {
        let Phase::Starting(starting) = &mut self.phase else {
            return;
        };
        let Some(mut text) = starting
            .notice
            .as_ref()
            .filter(|notice| !notice.wrapper_runs())
            .map(|notice| notice.taken_text())
        else {
            return;
        };
        if let Some(Ended::Unconfirmed(why)) = starting.debuggee.as_mut().map(Debuggee::kill) {
            text = format!("{text}; the AVM was not stopped ({why}): its program may run on");
        }
        starting.cancel.store(true, Ordering::Relaxed);
        let Phase::Starting(starting) = std::mem::replace(&mut self.phase, Phase::Idle) else {
            return;
        };
        self.start_failed(*starting, text);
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
            Phase::Starting(_) => {
                self.check_starting();
                return;
            }
            Phase::Idle => return,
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
            "initialize" => {
                self.invalidated_event = request.arguments["supportsInvalidatedEvent"] == true;
                Ok(capabilities())
            }
            "launch" => return self.launch(request),
            "attach" => return self.attach(request),
            "disconnect" => return self.disconnect(&request),
            "terminate" => self.terminate(),
            "configurationDone" => self.configuration_done(),
            "setBreakpoints" => self.set_breakpoints(&request.arguments),
            "source" => self.source(&request.arguments),
            "setExceptionBreakpoints" => Ok(json!({})),
            "threads" => Ok(json!({"threads": [{"id": 1, "name": "main"}]})),
            "stackTrace" => self.stack_trace(&request.arguments),
            "scopes" => self.scopes(&request.arguments),
            "variables" => self.variables(&request.arguments),
            "evaluate" => self.evaluate(&request.arguments),
            "setVariable" => self.set_variable(&request.arguments),
            "continue" => self.resume(Resume::Continue, "continue"),
            "next" => self.resume(Resume::Next, "next"),
            "stepIn" => self.resume(Resume::Step, "stepIn"),
            "stepOut" => self.resume(Resume::StepOut, "stepOut"),
            "pause" => self.pause(),
            other => Err(format!("{other} is not supported")),
        };
        // A value that was set can be the value of a variable in another frame too: the editor
        // asks for the variables again, and gets the lists that the set patched.
        let changed = request.command == "setVariable" && result.is_ok();
        self.out.respond(&request, result);
        if changed && self.invalidated_event {
            self.out
                .event("invalidated", json!({"areas": ["variables"]}));
        }
    }

    fn launch(&mut self, request: Request) {
        match self.begin_launch(&request) {
            Ok(starting) => self.phase = Phase::Starting(Box::new(starting)),
            Err(text) => self.out.respond(&request, Err(text)),
        }
    }

    fn begin_launch(&mut self, request: &Request) -> Result<Starting, String> {
        self.require_idle()?;
        let mut arguments: LaunchArguments = args::read(&request.arguments)?;
        let encoding = encoding_of(arguments.encoding.as_deref())?;
        let timeout = timeout_of(arguments.start_timeout_seconds)?;
        let remote_cwd = arguments.root.clone().or_else(|| arguments.cwd.clone());
        let paths = PathMap::new(&arguments.path_pairs()?, remote_cwd.as_deref())?;
        let program_given = arguments.program.clone();
        // A program named by its path in the editor runs as the AVM names it.
        if let Some(program) = arguments.program.as_mut() {
            if let Ok(remote) = paths.to_remote(program) {
                *program = remote;
            }
        }
        let startup = self.apply_pasoe(&mut arguments)?;
        check_method(&mut arguments, program_given.as_deref(), &paths)?;
        let mut plan = debuggee::plan_with(&arguments, &startup)?;
        match plan.claim_named_port() {
            Ok(Some(warning)) => self.out.output("console", &warning),
            Ok(None) => {}
            Err(text) => {
                plan.discard();
                return Err(text);
            }
        }
        let (process, stdin) =
            debuggee::spawn(&plan, encoding, &self.sender).map_err(|error| error.to_string())?;
        let cancel = Arc::new(AtomicBool::new(false));
        let notice = Arc::new(AvmNotice::new(plan.port));
        let params = StartParams {
            host: plan.host.clone(),
            port: plan.port,
            encoding,
            timeout,
            key_to: Some(stdin),
            notice: Some(Arc::clone(&notice)),
        };
        spawn_start(params, Arc::clone(&cancel), self.sender.clone());
        self.paths = paths.clone();
        Ok(Starting {
            request: request.clone(),
            cancel,
            debuggee: Some(process),
            wrapper: Some(plan.wrapper_name),
            stop_on_entry: arguments.stop_on_entry,
            runs_method: arguments.method_target.is_some(),
            outputs_open: 2,
            sources: Sources::new(paths, arguments.propath.clone()),
            notice: Some(notice),
        })
    }

    // Reads the agent that the launch names, puts its PROPATH after the entries of the launch and
    // gives its startup words. Tells the editor what was read.
    fn apply_pasoe(&mut self, arguments: &mut LaunchArguments) -> Result<Vec<String>, String> {
        let Some(pasoe) = arguments.pasoe.as_ref() else {
            return Ok(Vec::new());
        };
        let request = pasoe::Request {
            instance: Path::new(&pasoe.instance),
            application: &pasoe.application,
            avm_instance: pasoe.avm_instance.as_deref(),
            variables: &pasoe.variables,
            expect_sha256: pasoe.expect_sha256.as_deref(),
            expect_parameter_files: pasoe.expect_parameter_files.as_ref(),
        };
        let agent = pasoe::resolve(&request)?;
        self.out.output("console", &pasoe_summary(&agent));
        for warning in pasoe_warnings(arguments, &agent) {
            self.out.output("console", &warning);
        }
        arguments.propath.extend(agent.propath.iter().cloned());
        Ok(agent.startup)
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
        let paths = PathMap::new(&arguments.path_pairs()?, arguments.root.as_deref())?;
        let params = StartParams {
            host: arguments
                .host
                .clone()
                .unwrap_or_else(|| "127.0.0.1".to_string()),
            port,
            encoding: encoding_of(arguments.encoding.as_deref())?,
            timeout: timeout_of(arguments.start_timeout_seconds)?,
            key_to: None,
            notice: None,
        };
        let cancel = Arc::new(AtomicBool::new(false));
        spawn_start(params, Arc::clone(&cancel), self.sender.clone());
        self.paths = paths.clone();
        Ok(Starting {
            request: request.clone(),
            cancel,
            debuggee: None,
            wrapper: None,
            stop_on_entry: arguments.stop_on_entry,
            runs_method: false,
            outputs_open: 0,
            sources: Sources::new(paths, arguments.propath.clone()),
            notice: None,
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
        let Phase::Starting(_) = &self.phase else {
            // The start ended after the editor ended it, or after it failed: there is no one to
            // serve the session.
            return;
        };
        let Phase::Starting(starting) = std::mem::replace(&mut self.phase, Phase::Idle) else {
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

    // A launched process that has exited before the first stop will never connect: say so now,
    // not after `startTimeoutSeconds`.
    fn check_starting(&mut self) {
        let Phase::Starting(starting) = &mut self.phase else {
            return;
        };
        let Some(code) = starting.debuggee.as_mut().and_then(Debuggee::try_exit) else {
            return;
        };
        starting.cancel.store(true, Ordering::Relaxed);
        let Phase::Starting(starting) = std::mem::replace(&mut self.phase, Phase::Idle) else {
            return;
        };
        let text = format!("the AVM exited with {code} before its first stop: check its output");
        self.start_failed(*starting, text);
    }

    fn start_failed(&mut self, starting: Starting, text: String) {
        assert!(matches!(self.phase, Phase::Idle));
        assert!(starting.outputs_open <= 2);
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
            notify_terminated: false,
            program_ended: false,
        }));
    }

    fn start_succeeded(&mut self, starting: Starting, started: Started) {
        assert!(matches!(self.phase, Phase::Idle));
        assert!(starting.outputs_open <= 2);
        self.phase = Phase::Debugging(Box::new(Session {
            client: started.client,
            debuggee: starting.debuggee,
            stdin: started.stdin,
            wrapper: starting.wrapper,
            stop_on_entry: starting.stop_on_entry,
            runs_method: starting.runs_method,
            book: Book::default(),
            ran_because: RanBecause::Continue,
            pause_requested: false,
            configured: false,
            outputs_open: starting.outputs_open,
            vars: Handles::default(),
            watches: Watches::default(),
            sources: starting.sources,
        }));
        self.out.respond(&starting.request, Ok(Value::Null));
        // The AVM is stopped at its first stop, so the editor can send its breakpoints now.
        self.out.event("initialized", Value::Null);
    }

    fn disconnect(&mut self, request: &Request) {
        let arguments: DisconnectArguments = args::read(&request.arguments).unwrap_or_default();
        let terminate = arguments.terminate_debuggee.unwrap_or(self.is_launch());
        self.cancel_start();
        let result = match terminate {
            true => self.end_launch(),
            false => {
                self.keep_debuggee = true;
                self.release_debuggee()
            }
        };
        self.out.respond(request, result.map(|()| Value::Null));
        self.done = true;
    }

    fn terminate(&mut self) -> Result<Value, String> {
        if !self.is_launch() {
            return Err("terminate is not possible for an attached AVM: disconnect".to_string());
        }
        self.cancel_start();
        let result = self.end_launch();
        match &self.phase {
            Phase::Debugging(_) => {
                self.end_program(Some("the program was terminated"), result.is_ok());
            }
            Phase::Starting(_) => self.end_start_by_terminate(),
            Phase::Over(_) | Phase::Idle => {}
        }
        result.map(|()| Value::Null)
    }

    // The start does not finish: the launch fails, and the editor is told the end after it.
    fn end_start_by_terminate(&mut self) {
        let Phase::Starting(starting) = std::mem::replace(&mut self.phase, Phase::Idle) else {
            return;
        };
        self.start_failed(*starting, "the launch was terminated".to_string());
        if let Phase::Over(over) = &mut self.phase {
            over.notify_terminated = true;
        }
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

    fn debuggee_mut(&mut self) -> Option<&mut Debuggee> {
        match &mut self.phase {
            Phase::Starting(starting) => starting.debuggee.as_mut(),
            Phase::Debugging(session) => session.debuggee.as_mut(),
            Phase::Over(over) => over.debuggee.as_mut(),
            Phase::Idle => None,
        }
    }

    // The AVM keeps running after the adapter: the wrapper is not needed any more.
    fn release_debuggee(&mut self) -> Result<(), String> {
        let Some(process) = self.debuggee_mut() else {
            return Ok(());
        };
        process
            .keep()
            .map_err(|error| format!("the AVM ends with the adapter: {error}"))
    }

    // Ends the AVM and tells the editor when it cannot show that the AVM ended: an output event
    // of the category `important`, and the error that the caller answers the request with.
    fn end_launch(&mut self) -> Result<(), String> {
        self.avm_ended = true;
        match self.end_avm() {
            None => Ok(()),
            Some(why) => {
                let text =
                    format!("the AVM was not stopped ({why}): its program may run on to its end");
                self.out.output("important", &format!("{text}\n"));
                Err(text)
            }
        }
    }

    // `None` when the AVM has ended; else why the adapter cannot say so. The debug protocol
    // comes first: its `stop` ends the program with no further statement. When the program is in
    // a statement that does not read the connection, the process is ended from outside, unless
    // the program is known to have ended: its process id may be taken by another process then.
    fn end_avm(&mut self) -> Option<String> {
        let protocol = self.stop_by_protocol();
        let ended = matches!(&self.phase, Phase::Over(over) if over.program_ended);
        let unstarted_attach = matches!(&self.phase, Phase::Starting(s) if s.debuggee.is_none());
        let attached = matches!(&self.phase, Phase::Debugging(session) if !session.is_launch());
        let Some(process) = self.debuggee_mut() else {
            return match protocol {
                Err(step) if attached => Some(step.to_string()),
                Err(_) if unstarted_attach => {
                    Some("the session did not start, so the AVM was not stopped".to_string())
                }
                _ => None,
            };
        };
        match protocol {
            Err(step) if !ended => match process.kill() {
                Ended::Confirmed => None,
                Ended::Unconfirmed(why) => Some(format!("{step}; {why}")),
            },
            _ => {
                process.wait_for_end();
                process.discard();
                None
            }
        }
    }

    // `Ok` when the AVM sent `MSG_EXIT`: the program has ended. A running program is asked to
    // stop first (`interrupt`), because the AVM drops a `stop` that comes while it runs. The
    // error names the step that failed.
    fn stop_by_protocol(&mut self) -> Result<(), &'static str> {
        let Phase::Debugging(session) = &mut self.phase else {
            return Err("there is no connection to the AVM");
        };
        let client = &mut session.client;
        if client.state() == State::Running {
            client
                .interrupt()
                .map_err(|_| "the interrupt command could not be sent")?;
            match client.wait_stop(INTERRUPT_WAIT) {
                Ok(Event::Stopped(_)) => {}
                Ok(Event::Exited) => return Ok(()),
                _ => return Err("the program did not stop after the interrupt command"),
            }
        }
        match client.state() {
            State::Exited => Ok(()),
            State::Stopped => {
                client
                    .stop_program()
                    .map_err(|_| "the stop command could not be sent")?;
                match client.wait_stop(STOP_WAIT) {
                    Ok(Event::Exited) => Ok(()),
                    _ => Err("the AVM did not answer the stop command"),
                }
            }
            _ => Err("the connection to the AVM is lost"),
        }
    }

    // The editor is gone or has disconnected: the AVM process of a launch must not outlive it,
    // unless the editor asked to keep it.
    fn shut_down(&mut self) {
        self.cancel_start();
        if self.keep_debuggee || self.avm_ended {
            return;
        }
        if let Some(why) = self.end_avm() {
            self.out
                .output("important", &format!("the AVM was not stopped ({why})\n"));
        }
    }

    // The ended program reports its exit once its process and its output are done.
    fn check_over(&mut self) {
        let Phase::Over(over) = &mut self.phase else {
            return;
        };
        if over.reported {
            return;
        }
        assert!(over.outputs_open <= 2);
        let code = over.debuggee.as_mut().and_then(Debuggee::try_exit);
        let waiting = over.debuggee.is_some() && code.is_none();
        let late = over.since.elapsed() >= OVER_WAIT;
        if (waiting || over.outputs_open > 0) && !late {
            return;
        }
        over.reported = true;
        if let Some((request, text)) = over.failure.take() {
            let ended = over.debuggee.as_mut().map(Debuggee::kill);
            let notify = over.notify_terminated;
            let text = match ended {
                Some(Ended::Unconfirmed(why)) => {
                    format!("{text}; the AVM was not stopped ({why}): its program may run on")
                }
                _ => text,
            };
            self.out.output("stderr", &format!("{text}\n"));
            self.out.respond(&request, Err(text));
            if notify {
                self.out.event("terminated", Value::Null);
            }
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
        "supportsConditionalBreakpoints": true,
        "supportsHitConditionalBreakpoints": true,
        "supportsLogPoints": true,
        "supportsSetVariable": true,
        "supportsEvaluateForHovers": true,
        "supportsStepBack": false,
        "exceptionBreakpointFilters": []
    })
}

// The AVM keeps the first connection of a database and gives only a warning (1012) for a second
// `-db` of the same name, so a connection of the command (a `-db`, a `-pf` file or a `PROSTARTUP`
// file, which the AVM reads before the command line) would shadow the agent's.
const COMMAND_CONNECTS: &str = "oxabl: the command also has -db, -pf, PROSTARTUP or --env-file \
    words (or sets PROSTARTUP with no value), and they come before the agent's. The AVM keeps the \
    first connection of a database and only warns about the second, so the command's connection \
    wins over the agent's.\n";

// The AVM gives the options that come before a `-db` to that connection, so a user and a password
// of the command reach the first database of the agent.
const COMMAND_USER: &str = "oxabl: the command has -U or -P words, and they come before the \
    agent's. The AVM gives the options that come before a -db to that connection, so they can \
    reach the first database of the agent.\n";

// The debugger puts `-p <wrapper>` after the agent's words (`debuggee::plan_with`), and the AVM
// takes the last value of `-p`, so a `-p` in a file that this machine cannot read changes nothing.
// What such a file can still set is not known here.
const UNREAD_PARAMETER_FILE: &str = "oxabl: a -pf file of the agent was not read here, so its \
    connections are not in the number found, and the debugger cannot show what else it sets. A -p \
    in it cannot change the program: the debugger puts -p <wrapper> after the agent's words, and \
    the AVM takes the last -p.\n";

// The options of `docker exec` and `podman exec` that take the next word as their value.
const EXEC_VALUE_WORDS: [&str; 8] = [
    "-e",
    "--env",
    "-u",
    "--user",
    "-w",
    "--workdir",
    "--env-file",
    "--detach-keys",
];

// The index of the container name in a `docker exec` or `podman exec` command: the first word
// after the options of `exec`. `None` for any other command, or when no name follows.
fn container_name_at(command: &[String]) -> Option<usize> {
    let program = command.first()?.rsplit('/').next()?;
    if !matches!(program, "docker" | "podman") || command.get(1).map(String::as_str) != Some("exec")
    {
        return None;
    }
    let mut at = 2;
    while at < command.len() {
        let word = command[at].as_str();
        if !word.starts_with('-') {
            return Some(at);
        }
        at += if EXEC_VALUE_WORDS.contains(&word) {
            2
        } else {
            1
        };
    }
    None
}

// The options of a command that stay in front of the agent's words, each with its value, without
// the program (`-p <wrapper>`) and without the words of a container command before the container
// name (the options of `docker exec`, which the AVM does not see). The AVM gives an option that
// comes before a `-db` to that connection, so each can apply to the agent's first database.
fn options_before_agent(command: &[String]) -> Vec<String> {
    let mut options = Vec::new();
    let mut at = container_name_at(command).map_or(0, |name| name + 1);
    while at < command.len() {
        let word = &command[at];
        let value = command
            .get(at + 1)
            .filter(|next| !next.starts_with('-') && !next.is_empty());
        at += 1;
        if !word.starts_with('-') || word.len() < 2 {
            continue;
        }
        let Some(value) = value else {
            options.push(word.clone());
            continue;
        };
        at += 1;
        if word != "-p" {
            options.push(format!("{word} {value}"));
        }
    }
    options
}

// True when the words of a command can set `PROSTARTUP` for the AVM: a word `PROSTARTUP=<file>`,
// a `PROSTARTUP` with no value after `-e` or `--env`, the forms `--env=PROSTARTUP` and
// `-ePROSTARTUP`, and any `--env-file` (a file of variables that nothing reads here).
fn command_sets_prostartup(command: &[String]) -> bool {
    command.iter().enumerate().any(|(at, word)| {
        let after_env = at > 0 && matches!(command[at - 1].as_str(), "-e" | "--env");
        word.contains("PROSTARTUP=")
            || word.starts_with("--env=PROSTARTUP")
            || word.starts_with("-ePROSTARTUP")
            || (word == "PROSTARTUP" && after_env)
            || word == "--env-file"
            || word.starts_with("--env-file=")
    })
}

// What a launch with `pasoe` tells the editor about the words that come before or after the
// agent's and can change which database connects or which program runs.
fn pasoe_warnings(arguments: &LaunchArguments, agent: &pasoe::Agent) -> Vec<String> {
    let has = |wanted: &[&str]| {
        arguments
            .command
            .iter()
            .any(|word| wanted.contains(&word.as_str()))
    };
    let prostartup =
        arguments.env.contains_key("PROSTARTUP") || command_sets_prostartup(&arguments.command);
    let mut warnings = Vec::new();
    if has(&["-db", "-pf"]) || prostartup {
        warnings.push(COMMAND_CONNECTS.to_string());
    }
    if has(&["-U", "-P"]) {
        warnings.push(COMMAND_USER.to_string());
    }
    let options = options_before_agent(&arguments.command);
    if !options.is_empty() {
        warnings.push(format!(
            "oxabl: these words of the command stay in front of the agent's words and can apply \
             to the agent's first database (the AVM gives an option that comes before a -db to \
             that connection): {}\n",
            options.join(" ")
        ));
    }
    if agent.parameter_files.iter().any(|file| !file.readable) {
        warnings.push(UNREAD_PARAMETER_FILE.to_string());
    }
    warnings
}

// Sets the wrapper's target of a launch that names a `method`, after the check of the method. It
// comes after the settings of a PASOE agent, whose PROPATH the class may need.
fn check_method(
    arguments: &mut LaunchArguments,
    program_given: Option<&str>,
    paths: &PathMap,
) -> Result<(), String> {
    let (Some(name), Some(program_avm), Some(program), None) = (
        &arguments.method,
        &arguments.program,
        program_given,
        &arguments.class,
    ) else {
        return Ok(());
    };
    let target = method::target(&method::Query {
        program,
        program_avm,
        method: name,
        cwd: arguments.cwd.as_deref(),
        propath: &arguments.propath,
        paths,
    })?;
    arguments.method_target = Some(target);
    Ok(())
}

// What the editor is told about the agent that a launch read. A `-pf` file that this machine
// cannot read is counted: its connections are not in the number of connections found.
fn pasoe_summary(agent: &pasoe::Agent) -> String {
    let unread = agent
        .parameter_files
        .iter()
        .filter(|file| !file.readable)
        .count();
    format!(
        "oxabl: the agent of {} in {}: PROPATH of {} entries ({}), {} startup words ({}), \
         {} database connections found, {unread} -pf files not read here\n",
        agent.application,
        agent.file,
        agent.propath.len(),
        agent.propath_from,
        agent.startup.len(),
        agent.startup_from.as_deref().unwrap_or("none"),
        agent.connections.len()
    )
}
