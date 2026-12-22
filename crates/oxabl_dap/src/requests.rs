//! The requests that need a running session, and the events that the AVM sends back.

use std::io::Write;
use std::time::Instant;

use oxabl_debug::{Event, Resume, SessionError, State, Stop};
use serde_json::{Value, json};

use crate::adapter::{Adapter, Over, Phase};
use crate::args::{
    self, SetBreakpointsArguments, SourceArguments, SourceBreakpoint, StackTraceArguments,
};
use crate::book::{Line, StopAt};
use crate::rules::Rule;
use crate::session::{RanBecause, Session};
use crate::stops;

const CLASS_READ: &str = "A condition or a log message that reads a value is not set in a class file: the AVM runs the getter of every property of an object when it lists the variables of a method, and the adapter never runs program code to decide a stop. Use a hit count, or a message with no {value}, or set the breakpoint in a procedure.";

/// What the rules of the breakpoints make of a stop.
enum Decision {
    /// The editor sees the stop.
    Show,
    /// No rule shows it.
    Skip,
    /// The session ended.
    Ended,
}

const NO_SESSION: &str = "no debug session: send launch or attach first";

/// The most bytes of a file that the check of a breakpoint line reads.
const LINE_COUNT_MAX: u64 = 8 << 20;

// A breakpoint stop in r-code lists no breakpoint of its own: the program and the line of the
// newest frame say which breakpoint of the editor was hit. Only the source that the PROPATH gives
// for the r-code counts: another file with the same name may be another program. The answer is
// whether the newest frame is a line of a debug list; the stack decides that, because the title
// of an include of r-code (`x.inc`) looks like the title of a debug list.
fn confirm_in_rcode(session: &mut Session) -> Result<Option<Vec<StopAt>>, SessionError> {
    let rows = session.client.stack()?;
    let Some(row) = rows.iter().find(|row| row.current) else {
        return Ok(None);
    };
    if !crate::sources::is_debug_list(row) {
        return Ok(None);
    }
    // The breakpoint that the stop belongs to, when the source of the r-code is found and holds
    // one at the line: its rule decides the stop.
    let found = session
        .sources
        .rcode_source(row)
        .and_then(|source| session.book.confirm_in_rcode(&source, row.source_line));
    Ok(Some(found.into_iter().collect()))
}

// The lines of a file on this machine, or `None` when it cannot be read whole.
fn line_count(path: &str) -> Option<u32> {
    use std::io::Read;
    let mut bytes = Vec::new();
    crate::sources::open_regular(path)
        .ok()?
        .take(LINE_COUNT_MAX + 1)
        .read_to_end(&mut bytes)
        .ok()?;
    if u64::try_from(bytes.len()).ok()? > LINE_COUNT_MAX {
        return None;
    }
    let newlines = bytes.iter().filter(|&&byte| byte == b'\n').count();
    let open_last = bytes.last().is_some_and(|&byte| byte != b'\n');
    u32::try_from(newlines + usize::from(open_last)).ok()
}

// What the editor asked for on one line: the rule of the breakpoint, checked, or the reason that
// the line is not set.
fn line_of(path: &str, point: &SourceBreakpoint, count: Option<u32>) -> Line {
    let number = point.line;
    let rule = Rule::parse(
        point.condition.as_deref(),
        point.hit_condition.as_deref(),
        point.log_message.as_deref(),
    );
    let (rule, refusal) = match rule {
        Err(reason) => (None, Some(reason)),
        Ok(Some(rule)) if rule.reads() && is_class_file(path) => {
            (None, Some(CLASS_READ.to_string()))
        }
        Ok(rule) => (rule, None),
    };
    let past = count
        .filter(|&count| number > count)
        .map(|count| format!("Line {number} is past the end of the file ({count} lines)."));
    Line {
        number,
        refusal: refusal.or(past),
        rule,
    }
}

fn is_class_file(path: &str) -> bool {
    path.to_ascii_lowercase().ends_with(".cls")
}

impl<W: Write> Adapter<W> {
    // The session, or the reason there is none.
    pub(crate) fn session(&mut self) -> Result<&mut Session, String> {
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
        let asked: Vec<SourceBreakpoint> = match (arguments.breakpoints, arguments.lines) {
            (Some(list), _) => list,
            (None, Some(lines)) => lines.into_iter().map(SourceBreakpoint::at).collect(),
            (None, None) => Vec::new(),
        };
        let session = self.session()?;
        // A line that the AVM cannot take is not sent: the AVM moves a line past the end of an
        // include to a line of the unit, and says nothing.
        let remote = session.sources.paths().to_remote(&path);
        let count = match (&remote, asked.is_empty()) {
            (Ok(_), false) => line_count(&path),
            _ => None,
        };
        let extent = count;
        let lines: Vec<Line> = asked
            .iter()
            .map(|point| line_of(&path, point, count))
            .collect();
        let before = session.book.clone();
        session.book.set_file(&path, remote, lines, extent)?;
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

    /// `source`: the reason that a file of the AVM has no copy, or the text of a file.
    pub fn source(&mut self, arguments: &Value) -> Result<Value, String> {
        let arguments: SourceArguments = args::read(arguments)?;
        let source = arguments.source.unwrap_or_default();
        let reference = arguments
            .source_reference
            .or(source.source_reference)
            .unwrap_or(0);
        let session = self.session()?;
        session.sources.content(source.path.as_deref(), reference)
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
        let files: Vec<String> = session
            .book
            .editor_files()
            .into_iter()
            .map(str::to_string)
            .collect();
        let files: Vec<&str> = files.iter().map(String::as_str).collect();
        let all = stops::frames(&rows, wrapper.as_deref(), &mut session.sources, &files);
        let indexes = stops::visible_indexes(&rows, wrapper.as_deref());
        let methods = stops::method_indexes(&rows, wrapper.as_deref());
        if let Ok(session) = self.session() {
            session.vars.keep_visible_frames(indexes, methods);
        }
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
        session.vars.clear();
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
        let (gone, exited) = match &self.phase {
            Phase::Debugging(session) => (
                matches!(session.client.state(), State::Closed | State::Exited),
                session.client.state() == State::Exited,
            ),
            _ => (false, false),
        };
        if gone {
            self.end_program(Some(&text), exited);
        }
        text
    }

    pub fn on_event(&mut self, event: Event) {
        match event {
            Event::Stopped(stop) => self.on_stop(&stop),
            Event::Exited => self.end_program(None, true),
            Event::BreakpointsChanged => self.report_breakpoint_changes(),
        }
    }

    fn on_stop(&mut self, stop: &Stop) {
        let Phase::Debugging(session) = &mut self.phase else {
            return;
        };
        if stops::is_wrapper(&stop.listing.file, session.wrapper.as_deref()) {
            // The program left its last line and is back in the wrapper: let it end. A pause that
            // was asked for is lost with it, and must not mark the next stop. The wrapper of a
            // method launch may still have the method to call, so a step goes on into it.
            session.pause_requested = false;
            let how = match (session.ran_because, session.runs_method) {
                (RanBecause::Step, true) => Resume::Step,
                _ => Resume::Continue,
            };
            if let Err(error) = session.client.resume(how) {
                self.fail(error);
            }
            return;
        }
        let paused = session.pause_requested;
        let ran = session.ran_because;
        let reason = stops::reason(stop, false, paused, ran);
        session.pause_requested = false;
        session.vars.clear();
        let mut rcode: Option<Vec<StopAt>> = None;
        if reason == "breakpoint" && stops::is_debug_list(&stop.listing) {
            match confirm_in_rcode(session) {
                Ok(found) => rcode = found,
                Err(error) => {
                    self.fail(error);
                    return;
                }
            }
        }
        let in_debug_list = rcode.is_some();
        let mut reason = reason;
        // A stop on a breakpoint is decided by the rules of the breakpoints that may own it:
        // after `continue`, and after a step that landed on one (the AVM says it with a
        // `Stopped` status). A pause that comes with it is shown with no rule.
        if reason == "breakpoint" && !paused {
            match self.apply_rules(stop, rcode) {
                Decision::Show => {}
                Decision::Ended => return,
                Decision::Skip if ran == RanBecause::Continue => {
                    self.run_on();
                    return;
                }
                // The step ended here, on a breakpoint that the rules do not stop at: the editor
                // sees the end of the step, and the hit is counted and its message written.
                Decision::Skip => reason = "step",
            }
        }
        self.show_stop(stop, reason, in_debug_list);
    }

    // The editor is told about a stop.
    fn show_stop(&mut self, stop: &Stop, reason: &str, in_debug_list: bool) {
        let Phase::Debugging(session) = &mut self.phase else {
            return;
        };
        let unrequested = reason == "breakpoint"
            && !in_debug_list
            && stops::unrequested(stop, session.client.breakpoints());
        if unrequested {
            let shown = session
                .sources
                .paths()
                .to_local(&stop.listing.file)
                .unwrap_or_else(|| stop.listing.file.clone());
            let note = format!(
                "The program stopped at line {} of {shown}, where you set no breakpoint. The AVM matches a breakpoint by the name of its file, so a file with the same name in another directory stops it too.\n",
                stop.listing.stopped_line
            );
            self.out.output("console", &note);
        }
        self.report_breakpoint_changes();
        self.out.event(
            "stopped",
            json!({"reason": reason, "threadId": 1, "allThreadsStopped": true}),
        );
    }

    // Decides a stop on a breakpoint by the rules of the breakpoints that it may belong to.
    // The stop in the debug list of r-code has no row in the table: `rcode` names its breakpoint.
    fn apply_rules(&mut self, stop: &Stop, rcode: Option<Vec<StopAt>>) -> Decision {
        let Phase::Debugging(session) = &mut self.phase else {
            return Decision::Ended;
        };
        let at = match rcode {
            Some(found) => found,
            None => session.book.at_stop(
                session.client.breakpoints(),
                &stop.listing.file,
                stop.listing.stopped_line,
            ),
        };
        if at.is_empty() {
            return Decision::Show;
        }
        let decided = crate::stop_rules::decide(session, &at);
        for (path, line, text) in &decided.logs {
            self.out
                .output_at("console", &format!("{text}\n"), path, *line);
        }
        for note in &decided.notes {
            self.out.output("console", &format!("{note}\n"));
        }
        if let Some(error) = decided.failure {
            self.fail(error);
            return Decision::Ended;
        }
        if decided.show {
            Decision::Show
        } else {
            Decision::Skip
        }
    }

    // The program runs on after a stop that no rule shows. The breakpoints that the stop
    // confirmed are told first.
    fn run_on(&mut self) {
        self.report_breakpoint_changes();
        let Phase::Debugging(session) = &mut self.phase else {
            return;
        };
        if let Err(error) = session.client.resume(Resume::Continue) {
            self.fail(error);
        }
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
    /// and its output are done (`check_over`). `exited` is true when the AVM said that the
    /// program ended; a connection that is lost does not say it.
    pub fn end_program(&mut self, note: Option<&str>, exited: bool) {
        let Phase::Debugging(_) = &self.phase else {
            return;
        };
        let Phase::Debugging(session) = std::mem::replace(&mut self.phase, Phase::Idle) else {
            return;
        };
        if let Some(note) = note {
            self.out.output("console", &format!("{note}\n"));
        }
        let session = *session;
        assert!(session.outputs_open <= 2);
        self.phase = Phase::Over(Box::new(Over {
            debuggee: session.debuggee,
            outputs_open: session.outputs_open,
            since: Instant::now(),
            reported: false,
            failure: None,
            notify_terminated: false,
            program_ended: exited,
        }));
    }
}

#[cfg(test)]
mod tests {
    use std::io::{Read, Write};
    use std::net::{SocketAddr, TcpListener};
    use std::sync::mpsc::sync_channel;
    use std::thread::{self, JoinHandle};
    use std::time::Duration;

    use oxabl_debug::{Client, Config, Encoding, TcpLink};

    use super::*;
    use crate::book::Book;
    use crate::message::Output;

    const WRAPPER_STOP: &str = "MSG_DISPLAY\0MSG_ENTER;\0MSG_LISTING;/w/oxabl_debug_wrapper.p;oxabl_debug_wrapper.p (LOCAL);/w/oxabl_debug_wrapper.p;1;0;12\0";

    // An AVM that gives a first stop in the wrapper and then reads commands until the client
    // goes. It returns the commands that it read.
    fn scripted_avm() -> (SocketAddr, JoinHandle<Vec<String>>) {
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let address = listener.local_addr().unwrap();
        let handle = thread::spawn(move || {
            let (mut wire, _) = listener.accept().unwrap();
            let (mut commands, _) = listener.accept().unwrap();
            let mut pending: Vec<u8> = Vec::new();
            let mut seen: Vec<String> = Vec::new();
            let mut chunk = [0_u8; 1024];
            loop {
                let count = commands.read(&mut chunk).unwrap_or(0);
                if count == 0 {
                    return seen;
                }
                pending.extend_from_slice(&chunk[..count]);
                while let Some(end) = pending.iter().position(|&byte| byte == 0) {
                    let frame: Vec<u8> = pending.drain(..=end).collect();
                    seen.push(String::from_utf8_lossy(&frame[..end]).into_owned());
                    if seen.len() == 2 {
                        wire.write_all(WRAPPER_STOP.as_bytes()).unwrap();
                    }
                }
            }
        });
        (address, handle)
    }

    #[test]
    fn a_pause_that_is_lost_in_the_wrapper_does_not_stay_requested() {
        let (address, avm) = scripted_avm();
        let link = TcpLink::connect(address, Duration::from_secs(5), || false).unwrap();
        let mut client = Client::new(link, Config::new(Encoding::Utf8));
        let stop = client.start(|| Ok(())).unwrap();
        let (sender, receiver) = sync_channel(4);
        let mut adapter = Adapter::new(Output::new(Vec::new()), receiver, sender);
        adapter.phase = Phase::Debugging(Box::new(Session {
            client,
            debuggee: None,
            stdin: None,
            wrapper: Some("oxabl_debug_wrapper.p".to_string()),
            stop_on_entry: false,
            runs_method: false,
            book: Book::default(),
            ran_because: RanBecause::Step,
            pause_requested: true,
            configured: true,
            outputs_open: 0,
            vars: crate::vars::Handles::default(),
            watches: crate::vars::Watches::default(),
            sources: crate::sources::Sources::default(),
        }));
        adapter.on_event(Event::Stopped(stop));
        let Phase::Debugging(session) = &adapter.phase else {
            panic!("the session ended");
        };
        assert!(!session.pause_requested);
        drop(adapter);
        assert_eq!(
            avm.join().unwrap(),
            ["SETPROP IDE 1", "SETPROP RELPATH 0 GENLISTING 1", "cont"]
        );
    }

    #[test]
    fn a_stack_that_cannot_be_read_at_a_stop_in_rcode_ends_the_session() {
        let (address, avm) = scripted_avm();
        let link = TcpLink::connect(address, Duration::from_secs(5), || false).unwrap();
        let mut config = Config::new(Encoding::Utf8);
        config.reply_timeout = Duration::from_millis(200);
        let mut client = Client::new(link, config);
        let first = client.start(|| Ok(())).unwrap();
        let (sender, receiver) = sync_channel(4);
        let mut adapter = Adapter::new(Output::new(Vec::new()), receiver, sender);
        adapter.phase = Phase::Debugging(Box::new(Session {
            client,
            debuggee: None,
            stdin: None,
            wrapper: Some("oxabl_debug_wrapper.p".to_string()),
            stop_on_entry: false,
            runs_method: false,
            book: Book::default(),
            ran_because: RanBecause::Continue,
            pause_requested: false,
            configured: true,
            outputs_open: 0,
            vars: crate::vars::Handles::default(),
            watches: crate::vars::Watches::default(),
            sources: crate::sources::Sources::default(),
        }));
        // A stop on a breakpoint in r-code: the listing names the debug list, the title the r-code.
        let mut stop = first;
        stop.listing.file = "/w/rc/a.dbg".to_string();
        stop.listing.title = "/w/rc/a.r (LOCAL)".to_string();
        stop.status = Some(oxabl_debug::Status {
            text: String::new(),
            number: Some(3061),
            kind: oxabl_debug::StatusKind::Stopped {
                line: 5,
                location: "/w/rc/a.r".to_string(),
            },
        });
        adapter.on_event(Event::Stopped(stop));
        // The question for the stack timed out: the client is closed, and the program is over.
        assert!(
            matches!(adapter.phase, Phase::Over(_)),
            "the adapter went on after a failed question"
        );
        drop(adapter);
        let seen = avm.join().unwrap();
        assert!(
            seen.iter().any(|command| command == "show stack-ide"),
            "{seen:?}"
        );
    }
}
