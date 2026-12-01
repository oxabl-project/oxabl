//! The AVM process that a `launch` request starts: the command line, the wrapper program that
//! makes the AVM wait for the debugger, and the threads that forward its output.
//!
//! `-debugReady <port>` alone does not make the AVM wait: a program that does not wait runs to
//! its end before a client can connect. The wrapper reads one key from the standard input of the
//! AVM, and then runs the target. The adapter connects, sends its first commands, and then
//! writes the key (`docs/design/debugger.md`, "Launch").

use std::io::{self, Read};
use std::net::TcpListener;
use std::path::PathBuf;
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::mpsc::SyncSender;
use std::thread;

use crate::args::LaunchArguments;
use crate::inbound::Inbound;

/// The file name of the wrapper. The adapter hides a frame of this file from the editor.
pub const WRAPPER_FILE_NAME: &str = "oxabl_debug_wrapper.p";

/// The target of a class is passed as `class:<type name>`.
pub const CLASS_PREFIX: &str = "class:";

const WRAPPER_SOURCE: &str = "/* The debug adapter runs the program of a launch request through this file. */\n\
DEFINE VARIABLE cTarget AS CHARACTER NO-UNDO.\n\
DEFINE VARIABLE oTarget AS Progress.Lang.Object NO-UNDO.\n\
cTarget = SESSION:PARAMETER.\n\
READKEY.\n\
IF cTarget BEGINS \"class:\" THEN\n\
    oTarget = DYNAMIC-NEW SUBSTRING(cTarget, 7) ().\n\
ELSE\n\
    RUN VALUE(cTarget).\n";

const LINE_BYTES_MAX: usize = 16 * 1024;
static DIRECTORIES: AtomicU32 = AtomicU32::new(0);

/// What a `launch` request asks for, checked and expanded.
#[derive(Debug, Clone)]
pub struct Plan {
    pub argv: Vec<String>,
    pub cwd: Option<PathBuf>,
    pub env: Vec<(String, String)>,
    /// Where the wrapper is written, on this machine.
    pub wrapper_file: PathBuf,
    /// The directory made for the wrapper, removed at the end. `None` when the caller named it.
    pub wrapper_dir_made: Option<PathBuf>,
    /// The file name of the wrapper, whose frames the editor does not see.
    pub wrapper_name: String,
    pub host: String,
    pub port: u16,
}

/// The file name of a wrapper path, for the frames to hide.
#[must_use]
pub fn wrapper_name(avm_path: &str) -> String {
    avm_path
        .rsplit(['/', '\\'])
        .next()
        .unwrap_or(avm_path)
        .to_string()
}

/// Checks the arguments of a launch and expands the command.
///
/// # Errors
///
/// The text that says what is wrong with the arguments.
pub fn plan(arguments: &LaunchArguments) -> Result<Plan, String> {
    let target = match (&arguments.program, &arguments.class) {
        (Some(program), None) => program.clone(),
        (None, Some(class)) => format!("{CLASS_PREFIX}{class}"),
        _ => return Err("give exactly one of program and class".to_string()),
    };
    if target.contains('\0') {
        return Err("the program has a NUL byte".to_string());
    }
    if arguments.command.is_empty() {
        return Err("command is empty: give the AVM command as a list".to_string());
    }
    let (wrapper_file, wrapper_dir_made) = wrapper_location(arguments);
    let wrapper_avm = arguments
        .wrapper_avm_path
        .clone()
        .unwrap_or_else(|| wrapper_file.to_string_lossy().into_owned());
    let host = arguments
        .host
        .clone()
        .unwrap_or_else(|| "127.0.0.1".to_string());
    let port = match arguments.port {
        Some(port) => port,
        None => free_port().map_err(|error| format!("no free port: {error}"))?,
    };
    let propath = arguments.propath.join(",");
    let root = arguments
        .root
        .clone()
        .or_else(|| arguments.cwd.clone())
        .unwrap_or_default();
    let mut argv: Vec<String> = arguments
        .command
        .iter()
        .map(|argument| expand(argument, &wrapper_avm, &root, &propath))
        .collect();
    argv.extend([
        "-debugReady".to_string(),
        port.to_string(),
        "-param".to_string(),
        target,
    ]);
    let mut env: Vec<(String, String)> = arguments
        .env
        .iter()
        .map(|(name, value)| (name.clone(), value.clone()))
        .collect();
    if !propath.is_empty() {
        env.push(("PROPATH".to_string(), propath));
    }
    Ok(Plan {
        wrapper_name: wrapper_name(&wrapper_avm),
        argv,
        cwd: arguments.cwd.as_ref().map(PathBuf::from),
        env,
        wrapper_file,
        wrapper_dir_made,
        host,
        port,
    })
}

fn expand(argument: &str, wrapper: &str, root: &str, propath: &str) -> String {
    argument
        .replace("{wrapper}", wrapper)
        .replace("{root}", root)
        .replace("{propath}", propath)
}

fn wrapper_location(arguments: &LaunchArguments) -> (PathBuf, Option<PathBuf>) {
    if let Some(path) = &arguments.wrapper_path {
        return (PathBuf::from(path), None);
    }
    let number = DIRECTORIES.fetch_add(1, Ordering::Relaxed);
    let directory =
        std::env::temp_dir().join(format!("oxabl-debug-{}-{number}", std::process::id()));
    (directory.join(WRAPPER_FILE_NAME), Some(directory))
}

/// A port that no process listens on now. Another process can take it before the AVM does: the
/// start then fails with an error that names the port.
fn free_port() -> io::Result<u16> {
    let listener = TcpListener::bind(("127.0.0.1", 0))?;
    Ok(listener.local_addr()?.port())
}

/// A running AVM that the adapter started.
#[derive(Debug)]
pub struct Debuggee {
    child: Child,
    wrapper_file: PathBuf,
    wrapper_dir_made: Option<PathBuf>,
}

/// Writes the wrapper and starts the AVM. The standard output and error of the process go to
/// `output` as `Inbound::Output`, and `Inbound::OutputClosed` follows each stream's end.
///
/// # Errors
///
/// The error of writing the wrapper or of starting the process.
pub fn spawn(plan: &Plan, output: &SyncSender<Inbound>) -> io::Result<(Debuggee, ChildStdin)> {
    if let Some(directory) = plan.wrapper_file.parent() {
        std::fs::create_dir_all(directory)?;
    }
    std::fs::write(&plan.wrapper_file, WRAPPER_SOURCE)?;
    let (program, arguments) = plan
        .argv
        .split_first()
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "an empty command"))?;
    let mut command = Command::new(program);
    command
        .args(arguments)
        .envs(plan.env.iter().map(|(name, value)| (name, value)))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    if let Some(cwd) = &plan.cwd {
        command.current_dir(cwd);
    }
    let mut child = command.spawn().map_err(|error| {
        io::Error::new(error.kind(), format!("cannot start {program}: {error}"))
    })?;
    let stdin = child
        .stdin
        .take()
        .ok_or_else(|| io::Error::other("the process has no standard input"))?;
    if let Some(stdout) = child.stdout.take() {
        forward_output(stdout, "stdout", output.clone());
    }
    if let Some(stderr) = child.stderr.take() {
        forward_output(stderr, "stderr", output.clone());
    }
    let debuggee = Debuggee {
        child,
        wrapper_file: plan.wrapper_file.clone(),
        wrapper_dir_made: plan.wrapper_dir_made.clone(),
    };
    Ok((debuggee, stdin))
}

impl Debuggee {
    /// The exit code once the process has ended; `None` while it runs. A process that a signal
    /// ended has no code: it reads as -1.
    pub fn try_exit(&mut self) -> Option<i32> {
        match self.child.try_wait() {
            Ok(Some(status)) => Some(status.code().unwrap_or(-1)),
            Ok(None) => None,
            // The state of the process is not known: treat it as gone.
            Err(_) => Some(-1),
        }
    }

    /// Stops the process and removes the wrapper. It is safe to call twice.
    pub fn terminate(&mut self) {
        if self.child.kill().is_err() {
            // The process has ended already.
        }
        if self.child.wait().is_err() {
            // The state of the process is not known; there is no more to do.
        }
        self.remove_wrapper();
    }

    /// Removes the wrapper and the directory that was made for it.
    pub fn remove_wrapper(&mut self) {
        if std::fs::remove_file(&self.wrapper_file).is_err() {
            // Not written, or removed already.
        }
        if let Some(directory) = self.wrapper_dir_made.take() {
            if std::fs::remove_dir(&directory).is_err() {
                // Not empty or gone: it is a temporary directory.
            }
        }
    }
}

// Forwards a stream in pieces that end at a line break or at `LINE_BYTES_MAX`.
fn forward_output<R: Read + Send + 'static>(
    mut stream: R,
    category: &'static str,
    sender: SyncSender<Inbound>,
) {
    thread::spawn(move || {
        let mut pending: Vec<u8> = Vec::new();
        let mut chunk = vec![0_u8; 4096];
        loop {
            let count = match stream.read(&mut chunk) {
                Ok(0) | Err(_) => break,
                Ok(count) => count,
            };
            pending.extend_from_slice(&chunk[..count]);
            if !send_lines(&mut pending, category, &sender) {
                return;
            }
        }
        if !pending.is_empty() {
            let text = String::from_utf8_lossy(&pending).into_owned();
            if sender.send(Inbound::Output { category, text }).is_err() {
                return;
            }
        }
        if sender.send(Inbound::OutputClosed).is_err() {
            // The adapter has ended.
        }
    });
}

// Sends each whole line of `pending`, and a piece of `LINE_BYTES_MAX` of a line that is too long.
// `false` when the adapter has ended.
fn send_lines(pending: &mut Vec<u8>, category: &'static str, sender: &SyncSender<Inbound>) -> bool {
    loop {
        let end = match pending.iter().position(|&byte| byte == b'\n') {
            Some(at) => at + 1,
            None if pending.len() >= LINE_BYTES_MAX => LINE_BYTES_MAX,
            None => return true,
        };
        let line: Vec<u8> = pending.drain(..end).collect();
        let text = String::from_utf8_lossy(&line).into_owned();
        if sender.send(Inbound::Output { category, text }).is_err() {
            return false;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn launch() -> LaunchArguments {
        LaunchArguments {
            command: vec![
                "_progres".into(),
                "-b".into(),
                "-p".into(),
                "{wrapper}".into(),
                "-w".into(),
                "{root}".into(),
            ],
            program: Some("/w/a.p".into()),
            cwd: Some("/host/w".into()),
            root: Some("/avm/w".into()),
            propath: vec!["/avm/w".into(), "/avm/lib".into()],
            wrapper_path: Some("/host/w/oxabl_debug_wrapper.p".into()),
            wrapper_avm_path: Some("/avm/w/oxabl_debug_wrapper.p".into()),
            port: Some(4321),
            ..LaunchArguments::default()
        }
    }

    #[test]
    fn the_command_is_expanded_and_the_debug_arguments_are_appended() {
        let plan = plan(&launch()).unwrap();
        assert_eq!(
            plan.argv,
            [
                "_progres",
                "-b",
                "-p",
                "/avm/w/oxabl_debug_wrapper.p",
                "-w",
                "/avm/w",
                "-debugReady",
                "4321",
                "-param",
                "/w/a.p"
            ]
        );
        assert_eq!(
            plan.env,
            vec![("PROPATH".to_string(), "/avm/w,/avm/lib".to_string())]
        );
        assert!(plan.wrapper_dir_made.is_none());
    }

    #[test]
    fn a_class_is_passed_with_its_prefix() {
        let mut arguments = launch();
        arguments.program = None;
        arguments.class = Some("App.Main".into());
        assert_eq!(
            plan(&arguments).unwrap().argv.last().map(String::as_str),
            Some("class:App.Main")
        );
    }

    #[test]
    fn a_bad_launch_says_what_is_wrong() {
        let mut arguments = launch();
        arguments.class = Some("X".into());
        assert!(plan(&arguments).unwrap_err().contains("exactly one"));
        let mut arguments = launch();
        arguments.command.clear();
        assert!(plan(&arguments).unwrap_err().contains("command"));
        let mut arguments = launch();
        arguments.program = Some("a\0b".into());
        assert!(plan(&arguments).unwrap_err().contains("NUL"));
    }

    #[test]
    fn the_wrapper_name_is_the_last_component_of_either_kind_of_path() {
        assert_eq!(
            wrapper_name("/avm/w/oxabl_debug_wrapper.p"),
            WRAPPER_FILE_NAME
        );
        assert_eq!(
            wrapper_name("C:\\w\\oxabl_debug_wrapper.p"),
            WRAPPER_FILE_NAME
        );
    }
}
