//! The sockets and the command loop of the fake debugger. The order of the start-up is the one
//! that `docs/design/debugger.md` records, and the fake is as strict about it as the AVM is: it
//! stays silent when the commands or the key are missing, clears the breakpoints at its first
//! stop, and fails a `cont` that comes before that stop.

use std::io::{ErrorKind, Read, Write};
use std::net::{Shutdown, TcpListener, TcpStream};
use std::path::PathBuf;
use std::sync::mpsc::{Receiver, RecvTimeoutError, SyncSender, TryRecvError, sync_channel};
use std::thread;
use std::time::Duration;

use super::assign;
use super::inspect;
use super::machine::Machine;
use super::present;
use super::wire::{self, Breakpoint};

const INPUT_QUEUE: usize = 1024;
const POLL_SLICE: Duration = Duration::from_millis(20);
// The commands that must arrive before the key, so that the AVM announces its first stop.
const COMMANDS_BEFORE_KEY: u32 = 2;
const PROCESS_ID_MARKER: &str = "oxabl-debug-pid:";

pub struct Config {
    pub port: u16,
    pub target: String,
    pub wrapper: String,
    pub propath: Vec<PathBuf>,
}

enum Input {
    Command(String),
    Key,
    CommandsClosed,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Mode {
    Continue,
    Next,
    Step,
    Out,
}

enum Flow {
    Stopped,
    Ended,
    Disconnected,
}

struct Avm {
    machine: Machine,
    wire: TcpStream,
    inputs: Receiver<Input>,
    breakpoints: Vec<Breakpoint>,
    next_id: u32,
    wrapper: String,
    interrupt: bool,
    // The frame that the questions are about, counted from the newest. `up` and `down` move it,
    // and every stop starts at 0.
    selected: usize,
    // The moves that `up` and `down` were asked for, and the moves that the program's text says
    // to refuse: `FAKE-REFUSE-MOVE:<n>` refuses the n-th move only, `FAKE-REFUSE-MOVES-FROM:<n>`
    // the n-th and every one after it. A refused move answers as a move past the end does.
    moves: u32,
    refuse_move: Option<u32>,
    refuse_moves_from: Option<u32>,
    // `FAKE-SILENT-DISPLAY:<name>` makes `display <name>` give no answer, as the AVM does for a
    // name it fails to read without an error (`display` of a whole array).
    silent_display: Option<String>,
    // With `OXABL_FAKE_AVM_LATE_PROCESS_ID` set, the wrapper's line with the process id, written
    // at the first resume and not before the first stop: the adapter has ended its start by
    // then, as when the thread that reads the output delivers the line late.
    late_process_id: Option<String>,
}

// The word after a marker in the text of the program.
fn marker_word(text: &str, marker: &str) -> Option<String> {
    let rest = &text[text.find(marker)? + marker.len()..];
    let word: String = rest
        .chars()
        .take_while(|c| !c.is_whitespace() && *c != '*')
        .collect();
    (!word.is_empty()).then_some(word)
}

// The number after a marker in the text of the program.
fn marker_number(text: &str, marker: &str) -> Option<u32> {
    let rest = &text[text.find(marker)? + marker.len()..];
    let digits: String = rest.chars().take_while(char::is_ascii_digit).collect();
    digits.parse().ok()
}

pub fn serve(config: Config) -> Result<(), String> {
    let listener = TcpListener::bind(("127.0.0.1", config.port));
    // With `OXABL_FAKE_AVM_PID_FILE` set, a test learns the process id of the AVM, which the
    // adapter keeps from the editor.
    if let Some(path) = std::env::var_os("OXABL_FAKE_AVM_PID_FILE") {
        std::fs::write(path, std::process::id().to_string()).map_err(|e| e.to_string())?;
    }
    let listener = match listener {
        Ok(listener) => listener,
        Err(error) if error.kind() == ErrorKind::AddrInUse => {
            run_without_a_debugger(&config);
            return Ok(());
        }
        Err(error) => return Err(error.to_string()),
    };
    Avm::print(&format!(
        "Use port {} for the Debugger to connect to. (11725)",
        config.port
    ));
    let early = client_at_program_start(&listener)?;
    let process_id = process_id_line(&config.wrapper);
    let late_process_id = if std::env::var_os("OXABL_FAKE_AVM_LATE_PROCESS_ID").is_some() {
        process_id
    } else {
        if let Some(line) = &process_id {
            Avm::print(line);
        }
        None
    };
    // The client opens the receiving connection first and the sending one second.
    let debugger_at_start = early.is_some();
    let wire = match early {
        Some(wire) => wire,
        None => listener.accept().map_err(|e| e.to_string())?.0,
    };
    let (commands, _) = listener.accept().map_err(|e| e.to_string())?;
    // The AVM serves one client: the port is free for another AVM from here on.
    drop(listener);
    let program = match debugger_at_start {
        true => config.wrapper.clone(),
        false => program_to_run(&config),
    };
    let machine = Machine::start(&program, config.propath.clone())?;
    let text = std::fs::read_to_string(&config.target).unwrap_or_default();
    let (sender, inputs) = sync_channel(INPUT_QUEUE);
    spawn_key_reader(sender.clone());
    spawn_command_reader(commands, sender);
    let mut avm = Avm {
        machine,
        wire,
        inputs,
        breakpoints: Vec::new(),
        next_id: 1,
        wrapper: config.wrapper,
        interrupt: false,
        selected: 0,
        moves: 0,
        refuse_move: marker_number(&text, "FAKE-REFUSE-MOVE:"),
        refuse_moves_from: marker_number(&text, "FAKE-REFUSE-MOVES-FROM:"),
        silent_display: marker_word(&text, "FAKE-SILENT-DISPLAY:"),
        late_process_id,
    };
    let result = avm.run();
    // The sockets are shut down, not only dropped: the peer sees the end at once.
    if avm.wire.shutdown(Shutdown::Both).is_err() {
        // Already closed by the client.
    }
    result
}

// The real AVM looks for a debugger shortly after it opens its port, as it starts its program:
// one that is connected then gets the first stop in the startup procedure, which is the wrapper.
// `OXABL_FAKE_AVM_STARTUP_MS` sets the time from the port line to that look, long enough for a
// test to see an adapter that connects too early.
fn client_at_program_start(listener: &TcpListener) -> Result<Option<TcpStream>, String> {
    let Some(wait) = std::env::var("OXABL_FAKE_AVM_STARTUP_MS")
        .ok()
        .and_then(|wait| wait.parse().ok())
    else {
        return Ok(None);
    };
    std::thread::sleep(Duration::from_millis(wait));
    listener.set_nonblocking(true).map_err(|e| e.to_string())?;
    let found = match listener.accept() {
        Ok((client, _)) => {
            client.set_nonblocking(false).map_err(|e| e.to_string())?;
            Some(client)
        }
        Err(error) if error.kind() == ErrorKind::WouldBlock => None,
        Err(error) => return Err(error.to_string()),
    };
    listener.set_nonblocking(false).map_err(|e| e.to_string())?;
    Ok(found)
}

// The real AVM on a port that is taken says so, and its program runs with no debugger. The
// wrapper's `READKEY` returns for a key and for the end of the input alike.
fn run_without_a_debugger(config: &Config) {
    Avm::print("The port number you have specified for use with the Debugger is in use. (11653)");
    if let Some(line) = process_id_line(&config.wrapper) {
        Avm::print(&line);
    }
    let mut byte = [0_u8; 1];
    if std::io::stdin().read(&mut byte).is_err() {
        // A closed input releases the program as a key does.
    }
    record_end();
}

// A program that has the text `FAKE-COMPILE-ERROR` does not compile: the AVM prints the errors
// and the wrapper that was to run it has nothing to run, so the first stop is in the wrapper.
fn program_to_run(config: &Config) -> String {
    let text = std::fs::read_to_string(&config.target).unwrap_or_default();
    match text
        .lines()
        .position(|line| line.contains("FAKE-COMPILE-ERROR"))
    {
        Some(at) => {
            Avm::print(&format!(
                "** {} Could not understand line {}. (196)",
                config.target,
                at + 1
            ));
            config.wrapper.clone()
        }
        None => config.target.clone(),
    }
}

// The wrapper of the adapter writes its process id first, in the way that the AVM of this system
// can: from `/proc/self/stat` on Linux, and with `GetCurrentProcessId` of `kernel32.dll` on
// Windows. The fake runs no ABL, so it writes the line when the part of the wrapper that this
// system compiles asks for it in that way: a way in the part of another system does not count.
fn process_id_line(wrapper: &str) -> Option<String> {
    let source = std::fs::read_to_string(wrapper).unwrap_or_default();
    let (opsys, ways): (&str, &[&str]) = match (cfg!(windows), cfg!(target_os = "linux")) {
        (true, _) => ("WIN32", &["GetCurrentProcessId"]),
        (false, true) => (
            "UNIX",
            &[
                "SEARCH(\"/proc/self/stat\")",
                "INPUT FROM VALUE(\"/proc/self/stat\")",
            ],
        ),
        (false, false) => ("UNIX", &[]),
    };
    let block = compiled_block(&source, opsys);
    if !block.contains(PROCESS_ID_MARKER) {
        return None;
    }
    // The wrapper writes the marker with no id on a system where it has no way to read one.
    let known = !ways.is_empty() && ways.iter().all(|way| block.contains(way));
    let id = known.then(|| std::process::id().to_string());
    Some(format!("{PROCESS_ID_MARKER}{}", id.unwrap_or_default()))
}

// The text of the blocks `&IF "{&OPSYS}" = "<opsys>" &THEN` ... `&ENDIF` of a source.
fn compiled_block(source: &str, opsys: &str) -> String {
    let start = format!("&IF \"{{&OPSYS}}\" = \"{opsys}\" &THEN");
    let mut block = String::new();
    let mut inside = false;
    for line in source.lines() {
        if line.trim() == start {
            inside = true;
        } else if line.trim() == "&ENDIF" {
            inside = false;
        } else if inside {
            block.push_str(line);
            block.push('\n');
        }
    }
    block
}

// With `OXABL_FAKE_AVM_END_FILE` set, a program that ends with no client writes that file, so a
// test can tell that an AVM that was left running ran its program to the end.
fn record_end() {
    let Some(path) = std::env::var_os("OXABL_FAKE_AVM_END_FILE") else {
        return;
    };
    if std::fs::write(path, "ended").is_err() {
        // The test then fails at its wait for the file.
    }
}

fn spawn_key_reader(sender: SyncSender<Input>) {
    thread::spawn(move || {
        let mut byte = [0_u8; 1];
        let mut stdin = std::io::stdin();
        // Later bytes are never read by the program, so they are not read here.
        if matches!(stdin.read(&mut byte), Ok(1)) && sender.send(Input::Key).is_err() {
            // The program ended first.
        }
    });
}

// With `OXABL_FAKE_AVM_COMMAND_LOG` set, every command that arrives is appended to that file, so
// a test can see what a client sent.
fn log_command(text: &str) {
    let Some(path) = std::env::var_os("OXABL_FAKE_AVM_COMMAND_LOG") else {
        return;
    };
    let Ok(mut file) = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)
    else {
        return;
    };
    if writeln!(file, "{text}").is_err() {
        // A log that cannot be written is not an error of the AVM.
    }
}

fn spawn_command_reader(mut commands: TcpStream, sender: SyncSender<Input>) {
    thread::spawn(move || {
        let mut pending: Vec<u8> = Vec::new();
        let mut chunk = [0_u8; 4096];
        loop {
            match commands.read(&mut chunk) {
                Ok(0) | Err(_) => break,
                Ok(count) => pending.extend_from_slice(&chunk[..count]),
            }
            while let Some(end) = pending.iter().position(|&byte| byte == 0) {
                let frame: Vec<u8> = pending.drain(..=end).collect();
                let text = String::from_utf8_lossy(&frame[..end]).into_owned();
                log_command(&text);
                if sender.send(Input::Command(text)).is_err() {
                    return;
                }
            }
        }
        if sender.send(Input::CommandsClosed).is_err() {
            // The program ended first.
        }
    });
}

impl Avm {
    fn run(&mut self) -> Result<(), String> {
        if !self.await_release()? {
            return Ok(());
        }
        self.command_loop()
    }

    fn send(&mut self, text: &str) -> Result<(), String> {
        self.wire
            .write_all(present::out(text).as_bytes())
            .map_err(|error| error.to_string())
    }

    // The real AVM ends with exit code 0 at its first write to an output that nobody reads, and
    // runs no further statement.
    fn print(text: &str) {
        let mut out = std::io::stdout();
        if writeln!(out, "{}", present::out(text))
            .and_then(|()| out.flush())
            .is_err()
        {
            std::process::exit(0);
        }
    }

    // Waits until the key and two commands have come, then announces the first stop. `false`
    // when the program ended without one.
    fn await_release(&mut self) -> Result<bool, String> {
        let mut commands = 0;
        let mut key = false;
        while !(key && commands >= COMMANDS_BEFORE_KEY) {
            let Ok(input) = self.inputs.recv() else {
                return Ok(false);
            };
            match input {
                Input::Key => key = true,
                Input::CommandsClosed => return Ok(false),
                Input::Command(command) => {
                    commands += 1;
                    if self.before_first_stop(&command)? {
                        return Ok(false);
                    }
                }
            }
        }
        // The AVM clears every breakpoint at its first stop.
        self.breakpoints.clear();
        let listing = wire::listing(&self.machine, &self.breakpoints);
        self.send(&format!("MSG_DISPLAY\0MSG_ENTER;\0{listing}"))?;
        Ok(true)
    }

    // A command that comes before the first stop. `true` when the program ended.
    fn before_first_stop(&mut self, command: &str) -> Result<bool, String> {
        let word = first_word(command);
        if word == "break" {
            self.set_breakpoints(command);
            let listing = wire::listing(&self.machine, &self.breakpoints);
            self.send(&listing)?;
        } else if word == "cont" {
            let text = "The Debugger has no current procedure context.  You must RUN a procedure.";
            self.send(&wire::error(text, 11823))?;
            self.run_to_end()?;
            return Ok(true);
        }
        Ok(false)
    }

    // The program runs to its end, with no stop.
    fn run_to_end(&mut self) -> Result<(), String> {
        loop {
            let outcome = self.machine.execute();
            if let Some(text) = &outcome.printed {
                Avm::print(text);
            }
            if outcome.ended {
                return self.send("MSG_EXIT;\0");
            }
        }
    }

    fn command_loop(&mut self) -> Result<(), String> {
        loop {
            let Ok(input) = self.inputs.recv() else {
                return Ok(());
            };
            let command = match input {
                Input::Command(command) => command,
                Input::Key => continue,
                Input::CommandsClosed => {
                    self.lost_connection();
                    return Ok(());
                }
            };
            // The AVM runs no more statement, answers `MSG_EXIT` and ends. Closing the connection
            // is different: the AVM then runs the program to its end.
            if first_word(&command) == "stop" {
                return self.send("MSG_EXIT;\0");
            }
            let Some(mode) = self.stopped_command(&command)? else {
                continue;
            };
            if let Some(line) = self.late_process_id.take() {
                Avm::print(&line);
            }
            match self.resume(mode)? {
                Flow::Stopped => {}
                Flow::Ended | Flow::Disconnected => return Ok(()),
            }
        }
    }

    // The client is gone: the AVM runs the program to its end, with no stop, as the real one
    // does when its debug connection closes.
    fn lost_connection(&mut self) {
        Avm::print("Lost connection to Progress Debugger. (4348)");
        loop {
            let outcome = self.machine.execute();
            if let Some(text) = &outcome.printed {
                Avm::print(text);
            }
            if let Some(time) = outcome.pause.or(outcome.block) {
                thread::sleep(time);
            }
            if outcome.ended {
                record_end();
                return;
            }
        }
    }

    // One command while the program is stopped. `Some` is a command that runs the program on.
    fn stopped_command(&mut self, command: &str) -> Result<Option<Mode>, String> {
        match first_word(command).as_str() {
            "cont" => Ok(Some(Mode::Continue)),
            "next" => Ok(Some(Mode::Next)),
            "step" => Ok(Some(Mode::Step)),
            "step-out" => Ok(Some(Mode::Out)),
            // Sent while stopped, an interrupt gets no reply and does nothing.
            "interrupt" | "setprop" => Ok(None),
            "break" | "break;" => {
                self.set_breakpoints(command);
                let listing = wire::listing(&self.machine, &self.breakpoints);
                self.send(&listing)?;
                Ok(None)
            }
            "show" if command.to_ascii_lowercase().contains("stack-ide") => {
                let stack = wire::stack(&self.machine, &self.wrapper, self.selected);
                self.send(&stack)?;
                Ok(None)
            }
            word => {
                if !self.question(word, command)? {
                    let text = format!("Invalid debugger command: {command}");
                    self.send(&wire::error(&text, 2986))?;
                }
                Ok(None)
            }
        }
    }

    // The index in the stack of the machine of the selected frame; `None` for the wrapper, which
    // has no data.
    fn ctx(&self) -> Option<usize> {
        let depth = self.machine.stack.len();
        (self.selected < depth).then(|| depth - 1 - self.selected)
    }

    // A question about the data of the stopped program. `false` for a command that is not one.
    fn question(&mut self, word: &str, command: &str) -> Result<bool, String> {
        let words: Vec<&str> = command.split_whitespace().collect();
        let ctx = self.ctx();
        let machine = &self.machine;
        let answer = match (word, words.as_slice()) {
            ("list", [_, what]) => list(machine, ctx, what),
            ("list", [_]) => wire::error(
                "List what? Please specify PARAMETERS, BUFFERS, or VARIABLES.",
                3078,
            ),
            ("list", _) => wire::error("Invalid syntax for the LIST command.", 3079),
            ("get-fields", [_, buffer]) => inspect::get_fields(machine, ctx, buffer),
            ("get-fields", _) => {
                "MSG_ERROR;\nInvalid syntax for the ASSIGN command. (4354)\n\0".to_string()
            }
            ("get-array", [_, name]) => inspect::get_array(machine, ctx, name),
            ("get-class-info", [_, expression]) => {
                inspect::get_class_info(machine, ctx, expression, 0)
            }
            ("get-class-info", [_, expression, depth_word, depth])
                if depth_word.eq_ignore_ascii_case("DEPTH") =>
            {
                let depth = depth.parse().unwrap_or(0);
                inspect::get_class_info(machine, ctx, expression, depth)
            }
            ("watch", [_, ..]) => {
                let expression = command.trim_start()[word.len()..].trim();
                self.machine.world.watches.push(expression.to_string());
                return Ok(true);
            }
            ("show", [_, what]) if what.eq_ignore_ascii_case("watch") => {
                inspect::show_watch(machine, ctx)
            }
            ("assign", _) => {
                let rest = command.trim_start()[word.len()..].to_string();
                if let Some(reply) = assign::assign(&mut self.machine, ctx, &rest) {
                    self.send(&reply)?;
                }
                return Ok(true);
            }
            ("display", _) => {
                let rest = command.trim_start()[word.len()..].to_string();
                if self.silent_display.as_deref() == Some(rest.trim()) {
                    return Ok(true);
                }
                assign::display(machine, ctx, &rest)
            }
            ("up", [_]) => return self.move_frame(true).map(|()| true),
            ("down", [_]) => return self.move_frame(false).map(|()| true),
            _ => return Ok(false),
        };
        self.send(&answer)?;
        // The getters that the answer ran count now, after the rows that listed their counters.
        self.machine.settle_getters();
        Ok(true)
    }

    // `up` and `down` answer with the listing of the new frame's file, and with a status at the end
    // of the stack.
    fn move_frame(&mut self, up: bool) -> Result<(), String> {
        let total = self.machine.stack.len() + 1;
        self.moves += 1;
        let refused = self.refuse_move == Some(self.moves)
            || self
                .refuse_moves_from
                .is_some_and(|from| self.moves >= from);
        if refused {
            return self.send(if up {
                "MSG_STATUS;\nAlready at the top call level. (3070)\n\0"
            } else {
                "MSG_STATUS;\nAlready at the bottom call level. (3067)\n\0"
            });
        }
        match (up, self.selected) {
            (true, at) if at + 1 >= total => {
                self.send("MSG_STATUS;\nAlready at the top call level. (3070)\n\0")
            }
            (true, _) => {
                self.selected += 1;
                self.send_selected_listing()
            }
            (false, 0) => self.send("MSG_STATUS;\nAlready at the bottom call level. (3067)\n\0"),
            (false, _) => {
                self.selected -= 1;
                self.send_selected_listing()
            }
        }
    }

    // The answer to a move: the listing of the file of the frame that is selected now.
    fn send_selected_listing(&mut self) -> Result<(), String> {
        let listing =
            wire::listing_of_selected(&self.machine, self.ctx(), &self.wrapper, &self.breakpoints);
        self.send(&listing)
    }

    // Replaces the whole set. The counter of ids never resets and counts a request that sets
    // nothing too.
    fn set_breakpoints(&mut self, command: &str) {
        self.breakpoints.clear();
        for (path, line) in wire::parse_break(command) {
            let path = present::inn(&path);
            // The AVM drops a request for a line that it already holds a breakpoint on, and gives
            // it no id (observed for a line that it listed for a stop in a nested include).
            let held = self.breakpoints.iter().any(|bp| {
                bp.elsewhere
                    && wire::same_file(&bp.path, &path)
                    && self.machine.is_listed_elsewhere(&bp.path, bp.line, line)
            });
            if held {
                continue;
            }
            let id = self.next_id;
            self.next_id += 1;
            let Some((file, moved, elsewhere)) = self.machine.place_breakpoint(&path, line) else {
                continue;
            };
            self.breakpoints.push(Breakpoint {
                id,
                path: file,
                line: moved,
                elsewhere,
            });
        }
    }

    // Runs statements until the mode says stop, a breakpoint is hit, an interrupt comes, or the
    // program ends.
    fn resume(&mut self, mode: Mode) -> Result<Flow, String> {
        self.selected = 0;
        let start_depth = self.machine.depth();
        loop {
            if !self.read_running_commands()? {
                self.lost_connection();
                return Ok(Flow::Disconnected);
            }
            if self.interrupt {
                self.interrupt = false;
                let listing = wire::listing(&self.machine, &self.breakpoints);
                let status = wire::interrupted_status(&self.machine);
                self.send(&format!("MSG_ENTER;\0{listing}{status}"))?;
                return Ok(Flow::Stopped);
            }
            let outcome = self.machine.execute();
            if let Some(text) = &outcome.printed {
                Avm::print(text);
            }
            if let Some(pause) = outcome.pause {
                self.pause(pause)?;
            }
            // A statement that does not read the connection while it runs.
            if let Some(block) = outcome.block {
                thread::sleep(block);
            }
            if outcome.ended {
                self.send("MSG_EXIT;\0")?;
                return Ok(Flow::Ended);
            }
            if self.stops_here(mode, start_depth)? {
                return Ok(Flow::Stopped);
            }
        }
    }

    // Announces a stop when a breakpoint is on the new line or the mode ends here.
    fn stops_here(&mut self, mode: Mode, start_depth: usize) -> Result<bool, String> {
        let frame = self.machine.top().clone();
        let (file, line) = {
            let (file, line) = self.machine.source(frame.source).origin(frame.line);
            (file.to_string(), line)
        };
        let source = self.machine.source(frame.source);
        let on_breakpoint = self.breakpoints.iter().any(|bp| match bp.elsewhere {
            false => bp.line == line && wire::same_file(&bp.path, &file),
            true => source
                .places_elsewhere(&bp.path, bp.line)
                .iter()
                .any(|&(_, stop)| stop == Some(frame.line)),
        });
        let depth = self.machine.depth();
        let by_mode = match mode {
            Mode::Continue => false,
            Mode::Step => true,
            Mode::Next => depth <= start_depth,
            Mode::Out => depth < start_depth,
        };
        if !on_breakpoint && !by_mode {
            return Ok(false);
        }
        // A step that ends on a line with a breakpoint is a step: the AVM sends no status (seen
        // with `step` onto a breakpoint). A breakpoint that the program hits while it runs, in
        // `cont` or inside a call that `next` steps over, has the status.
        let status = match on_breakpoint && !by_mode {
            true => wire::stopped_status(&self.machine),
            false => String::new(),
        };
        // With no frame of the program, the stop is in the wrapper.
        let newest = self.machine.depth().checked_sub(1);
        let listing =
            wire::listing_of_selected(&self.machine, newest, &self.wrapper, &self.breakpoints);
        self.send(&format!("{status}MSG_ENTER;\0{listing}"))?;
        Ok(true)
    }

    // The program does not read the socket during a statement, only between them and in a
    // short `PAUSE`: sleep in slices and look at the commands between them.
    fn pause(&mut self, time: Duration) -> Result<(), String> {
        let mut left = time;
        while !left.is_zero() && !self.interrupt {
            let slice = left.min(POLL_SLICE);
            match self.inputs.recv_timeout(slice) {
                Ok(input) => self.running_input(input)?,
                Err(RecvTimeoutError::Timeout) => {}
                // The client is gone: the statement still takes its time.
                Err(RecvTimeoutError::Disconnected) => {
                    thread::sleep(left);
                    break;
                }
            }
            left = left.saturating_sub(slice);
        }
        Ok(())
    }

    // `false` when the client is gone.
    fn read_running_commands(&mut self) -> Result<bool, String> {
        loop {
            match self.inputs.try_recv() {
                Ok(Input::CommandsClosed) => return Ok(false),
                Ok(input) => self.running_input(input)?,
                Err(TryRecvError::Empty) => return Ok(true),
                Err(TryRecvError::Disconnected) => return Ok(false),
            }
        }
    }

    // While the program runs, `interrupt` and `break` work and every other command is dropped.
    fn running_input(&mut self, input: Input) -> Result<(), String> {
        let Input::Command(command) = input else {
            return Ok(());
        };
        match first_word(&command).as_str() {
            "interrupt" => self.interrupt = true,
            "break" | "break;" => {
                self.set_breakpoints(&command);
                let listing = wire::listing(&self.machine, &self.breakpoints);
                self.send(&listing)?;
            }
            _ => {}
        }
        Ok(())
    }
}

fn list(machine: &Machine, ctx: Option<usize>, what: &str) -> String {
    match what.to_ascii_lowercase().as_str() {
        "variables" => inspect::list_variables(machine, ctx),
        "parameters" => inspect::list_parameters(machine, ctx),
        "buffers" => inspect::list_buffers(machine, ctx),
        "temp-tables" => inspect::list_temp_tables(machine, ctx),
        "datasets" => inspect::list_datasets(machine, ctx),
        _ => wire::error("Please specify PARAMETERS, BUFFERS, or VARIABLES.", 3080),
    }
}

// The first word of a command, in lower case. `break;` is one word.
fn first_word(command: &str) -> String {
    command
        .split_whitespace()
        .next()
        .unwrap_or("")
        .to_ascii_lowercase()
}
