//! The sockets and the command loop of the fake debugger. The order of the start-up is the one
//! that `docs/design/debugger.md` records, and the fake is as strict about it as the AVM is: it
//! stays silent when the commands or the key are missing, clears the breakpoints at its first
//! stop, and fails a `cont` that comes before that stop.

use std::io::{Read, Write};
use std::net::{Shutdown, TcpListener, TcpStream};
use std::path::PathBuf;
use std::sync::mpsc::{Receiver, RecvTimeoutError, SyncSender, TryRecvError, sync_channel};
use std::thread;
use std::time::Duration;

use super::machine::Machine;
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
}

pub fn serve(config: Config) -> Result<(), String> {
    let listener = TcpListener::bind(("127.0.0.1", config.port)).map_err(|e| e.to_string())?;
    Avm::print(&format!(
        "Use port {} for the Debugger to connect to. (11725)",
        config.port
    ));
    announce_process_id(&config.wrapper);
    // The client opens the receiving connection first and the sending one second.
    let (wire, _) = listener.accept().map_err(|e| e.to_string())?;
    let (commands, _) = listener.accept().map_err(|e| e.to_string())?;
    let machine = Machine::start(&program_to_run(&config), config.propath.clone())?;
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
    };
    let result = avm.run();
    // The sockets are shut down, not only dropped: the peer sees the end at once.
    if avm.wire.shutdown(Shutdown::Both).is_err() {
        // Already closed by the client.
    }
    result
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

// The wrapper of the adapter writes its process id first. The fake runs no ABL, so it writes the
// line when the wrapper file asks for it.
fn announce_process_id(wrapper: &str) {
    let source = std::fs::read_to_string(wrapper).unwrap_or_default();
    if source.contains(PROCESS_ID_MARKER) {
        Avm::print(&format!("{PROCESS_ID_MARKER}{}", std::process::id()));
    }
}

fn flush_stdout() {
    if std::io::stdout().flush().is_err() {
        // Nobody reads the output.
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
            .write_all(text.as_bytes())
            .map_err(|error| error.to_string())
    }

    // A closed output does not end the AVM: it runs on with nobody to read it.
    fn print(text: &str) {
        let mut out = std::io::stdout();
        if writeln!(out, "{text}").is_err() {
            // Nobody reads the output.
        }
        flush_stdout();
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
                let stack = wire::stack(&self.machine, &self.wrapper);
                self.send(&stack)?;
                Ok(None)
            }
            _ => {
                let text = format!("Invalid debugger command: {command}");
                self.send(&wire::error(&text, 2986))?;
                Ok(None)
            }
        }
    }

    // Replaces the whole set. The counter of ids never resets and counts a request that sets
    // nothing too.
    fn set_breakpoints(&mut self, command: &str) {
        self.breakpoints.clear();
        for (path, line) in wire::parse_break(command) {
            let id = self.next_id;
            self.next_id += 1;
            let Some(source) = self.machine.resolve_path(&path) else {
                continue;
            };
            let source = self.machine.source(source);
            if let Some(moved) = source.first_exec_from(line) {
                self.breakpoints.push(Breakpoint {
                    id,
                    path: source.path.clone(),
                    line: moved,
                });
            }
        }
    }

    // Runs statements until the mode says stop, a breakpoint is hit, an interrupt comes, or the
    // program ends.
    fn resume(&mut self, mode: Mode) -> Result<Flow, String> {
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
        let path = self.machine.source(frame.source).path.clone();
        let on_breakpoint = self
            .breakpoints
            .iter()
            .any(|bp| bp.line == frame.line && wire::same_file(&bp.path, &path));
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
        let status = match on_breakpoint {
            true => wire::stopped_status(&self.machine),
            false => String::new(),
        };
        let listing = wire::listing(&self.machine, &self.breakpoints);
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

// The first word of a command, in lower case. `break;` is one word.
fn first_word(command: &str) -> String {
    command
        .split_whitespace()
        .next()
        .unwrap_or("")
        .to_ascii_lowercase()
}
