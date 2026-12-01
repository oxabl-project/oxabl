//! The requests that need a running session, and the events that the AVM sends back.

use std::io::Write;
use std::time::Instant;

use oxabl_debug::{Event, Resume, SessionError, State, Stop};
use serde_json::{Value, json};

use crate::adapter::{Adapter, Over, Phase};
use crate::args::{self, SetBreakpointsArguments, StackTraceArguments};
use crate::session::{RanBecause, Session};
use crate::stops;

const NO_SESSION: &str = "no debug session: send launch or attach first";

impl<W: Write> Adapter<W> {
    // The session, or the reason there is none.
    fn session(&mut self) -> Result<&mut Session, String> {
        match &mut self.phase {
            Phase::Debugging(session) => Ok(session),
            Phase::Starting(_) => Err("the session is starting".to_string()),
            Phase::Over(_) => Err("the program has ended".to_string()),
            Phase::Idle => Err(NO_SESSION.to_string()),
        }
    }

    pub fn configuration_done(&mut self) -> Result<Value, String> {
        let session = self.session()?;
        session.configured = true;
        let stop_on_entry = session.stop_on_entry;
        if stop_on_entry {
            self.out.event(
                "stopped",
                json!({"reason": "entry", "threadId": 1, "allThreadsStopped": true}),
            );
            return Ok(Value::Null);
        }
        // The AVM stopped at its first statement; the breakpoints are set, so it runs on.
        self.resume(Resume::Continue, "configurationDone")
            .map(|_| Value::Null)
    }

    pub fn set_breakpoints(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: SetBreakpointsArguments = args::read(arguments)?;
        let path = arguments.source.path.ok_or("source.path is missing")?;
        let lines: Vec<u32> = match (arguments.breakpoints, arguments.lines) {
            (Some(list), _) => list.into_iter().map(|point| point.line).collect(),
            (None, Some(lines)) => lines,
            (None, None) => Vec::new(),
        };
        let session = self.session()?;
        let before = session.book.clone();
        session.book.set_file(&path, lines)?;
        let requests = session.book.requests();
        let answer = session.client.set_breakpoints(&requests).map(<[_]>::to_vec);
        match answer {
            Ok(table) => {
                let views = session.book.views(&table);
                session.book.tell(&views);
                let own: Vec<Value> = views
                    .iter()
                    .filter(|view| view.path == path)
                    .map(crate::book::View::to_json)
                    .collect();
                Ok(json!({"breakpoints": own}))
            }
            Err(error) => {
                session.book = before;
                Err(self.fail(error))
            }
        }
    }

    pub fn stack_trace(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: StackTraceArguments = args::read(arguments)?;
        let session = self.session()?;
        if session.client.state() != State::Stopped {
            return Err("the program is running".to_string());
        }
        let wrapper = session.wrapper.clone();
        let rows = match session.client.stack() {
            Ok(rows) => rows,
            Err(error) => return Err(self.fail(error)),
        };
        let all = stops::frames(&rows, wrapper.as_deref());
        let total = all.len();
        let from = usize::try_from(arguments.start_frame.unwrap_or(0)).unwrap_or(usize::MAX);
        let count = arguments
            .levels
            .filter(|&levels| levels > 0)
            .map_or(usize::MAX, |levels| {
                usize::try_from(levels).unwrap_or(usize::MAX)
            });
        let page: Vec<Value> = all.into_iter().skip(from).take(count).collect();
        Ok(json!({"stackFrames": page, "totalFrames": total}))
    }

    pub fn resume(&mut self, how: Resume, request: &str) -> Result<Value, String> {
        let session = self.session()?;
        if let Err(error) = session.client.resume(how) {
            return Err(self.fail(error));
        }
        session.ran_because = match how {
            Resume::Continue => RanBecause::Continue,
            _ => RanBecause::Step,
        };
        session.pause_requested = false;
        match request {
            "continue" | "configurationDone" => Ok(json!({"allThreadsContinued": true})),
            _ => Ok(Value::Null),
        }
    }

    pub fn pause(&mut self) -> Result<Value, String> {
        let session = self.session()?;
        if session.client.state() != State::Running {
            return Ok(Value::Null);
        }
        if let Err(error) = session.client.interrupt() {
            return Err(self.fail(error));
        }
        session.pause_requested = true;
        Ok(Value::Null)
    }

    /// The text of an error of the client. When it ended the session, the program is over.
    pub fn fail(&mut self, error: SessionError) -> String {
        let text = match &error {
            SessionError::Exited => "the program ended".to_string(),
            other => other.to_string(),
        };
        let ended = match &self.phase {
            Phase::Debugging(session) => {
                matches!(session.client.state(), State::Closed | State::Exited)
            }
            _ => false,
        };
        if ended {
            self.end_program(Some(&text));
        }
        text
    }

    pub fn on_event(&mut self, event: Event) {
        match event {
            Event::Stopped(stop) => self.on_stop(&stop),
            Event::Exited => self.end_program(None),
            Event::BreakpointsChanged => self.report_breakpoint_changes(),
        }
    }

    fn on_stop(&mut self, stop: &Stop) {
        let Phase::Debugging(session) = &mut self.phase else {
            return;
        };
        if stops::is_wrapper(&stop.listing.file, session.wrapper.as_deref()) {
            // The program left its last line and is back in the wrapper: let it end.
            if let Err(error) = session.client.resume(Resume::Continue) {
                self.fail(error);
            }
            return;
        }
        let reason = stops::reason(stop, false, session.pause_requested, session.ran_because);
        session.pause_requested = false;
        let changes = session.book.changes(session.client.breakpoints());
        for view in changes {
            self.out.event(
                "breakpoint",
                json!({"reason": "changed", "breakpoint": view.to_json()}),
            );
        }
        self.out.event(
            "stopped",
            json!({"reason": reason, "threadId": 1, "allThreadsStopped": true}),
        );
    }

    fn report_breakpoint_changes(&mut self) {
        let Phase::Debugging(session) = &mut self.phase else {
            return;
        };
        let changes = session.book.changes(session.client.breakpoints());
        for view in changes {
            self.out.event(
                "breakpoint",
                json!({"reason": "changed", "breakpoint": view.to_json()}),
            );
        }
    }

    /// The program has ended, or the AVM is gone. The adapter tells the editor once its process
    /// and its output are done (`check_over`).
    pub fn end_program(&mut self, note: Option<&str>) {
        let Phase::Debugging(session) = std::mem::replace(&mut self.phase, Phase::Idle) else {
            return;
        };
        if let Some(note) = note {
            self.out.output("console", &format!("{note}\n"));
        }
        let session = *session;
        self.phase = Phase::Over(Box::new(Over {
            debuggee: session.debuggee,
            outputs_open: session.outputs_open,
            since: Instant::now(),
            reported: false,
            failure: None,
        }));
    }
}
