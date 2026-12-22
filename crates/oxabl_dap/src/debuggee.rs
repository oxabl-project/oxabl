//! The AVM process that a `launch` request starts: the command line, the wrapper program that
//! makes the AVM wait for the debugger, and the threads that forward its output.
//!
//! `-debugReady <port>` alone does not make the AVM wait: a program that does not wait runs to
//! its end before a client can connect. The wrapper reads one key from the standard input of the
//! AVM, and then runs the target. The adapter connects, sends its first commands, and then
//! writes the key (`docs/design/debugger.md`, "Launch").

use std::fs::{File, OpenOptions};
use std::io::{self, PipeReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::Arc;
use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::mpsc::SyncSender;
use std::thread;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

use oxabl_debug::Encoding;

use crate::args::LaunchArguments;
use crate::inbound::Inbound;
use crate::ports::{self, PortReservation};

/// The file name of the wrapper. The adapter hides a frame of this file from the editor.
pub const WRAPPER_FILE_NAME: &str = "oxabl_debug_wrapper.p";

/// The target of a class is passed as `class:<type name>`.
pub const CLASS_PREFIX: &str = "class:";

/// The arguments that make this executable read its standard input to the end and drop it.
pub const DISCARD_OUTPUT_ARGUMENTS: [&str; 2] = ["debug-adapter", "--discard-output"];

#[cfg(windows)]
const CREATE_NO_WINDOW: u32 = 0x0800_0000;

/// The first line that the wrapper writes to its standard output: the process id of the AVM, as
/// the AVM sees it. The adapter reads it and does not show it to the editor. It is what a kill of
/// an AVM behind `docker exec` needs.
pub const PROCESS_ID_MARKER: &str = "oxabl-debug-pid:";

// The wrapper writes the process id of the AVM first, in the way of the system that the AVM runs
// on, so no other system can decide it. On Unix it reads `/proc/self/stat`, and where there is no
// such file it writes the marker with no id: the first marker line is the wrapper's on every
// system, so a marker line of the program never names a process. On Windows the preprocessor
// keeps a call of `GetCurrentProcessId` in `kernel32.dll`, which a Unix compile never sees.
const WRAPPER_SOURCE: &str = "/* The debug adapter runs the program of a launch request through this file. */\n\
DEFINE VARIABLE cTarget AS CHARACTER NO-UNDO.\n\
DEFINE VARIABLE cStat AS CHARACTER NO-UNDO.\n\
DEFINE VARIABLE iPid AS INTEGER NO-UNDO.\n\
DEFINE VARIABLE oTarget AS Progress.Lang.Object NO-UNDO.\n\
cTarget = SESSION:PARAMETER.\n\
&IF \"{&OPSYS}\" = \"UNIX\" &THEN\n\
IF SEARCH(\"/proc/self/stat\") <> ? THEN DO:\n\
    INPUT FROM VALUE(\"/proc/self/stat\") NO-ECHO.\n\
    IMPORT UNFORMATTED cStat.\n\
    INPUT CLOSE.\n\
    MESSAGE \"oxabl-debug-pid:\" + ENTRY(1, cStat, \" \").\n\
END.\n\
ELSE\n\
    MESSAGE \"oxabl-debug-pid:\".\n\
&ENDIF\n\
&IF \"{&OPSYS}\" = \"WIN32\" &THEN\n\
RUN GetCurrentProcessId (OUTPUT iPid).\n\
MESSAGE \"oxabl-debug-pid:\" + STRING(iPid).\n\
&ENDIF\n\
READKEY.\n\
IF cTarget BEGINS \"class:\" THEN\n\
    oTarget = DYNAMIC-NEW SUBSTRING(cTarget, 7) ().\n\
ELSE IF cTarget BEGINS \"static-method:\" THEN\n\
    DYNAMIC-INVOKE(ENTRY(2, cTarget, \":\"), ENTRY(3, cTarget, \":\")).\n\
ELSE IF cTarget BEGINS \"new-method:\" THEN DO:\n\
    oTarget = DYNAMIC-NEW ENTRY(2, cTarget, \":\") ().\n\
    DYNAMIC-INVOKE(oTarget, ENTRY(3, cTarget, \":\")).\n\
END.\n\
ELSE\n\
    RUN VALUE(cTarget).\n\
&IF \"{&OPSYS}\" = \"WIN32\" &THEN\n\
PROCEDURE GetCurrentProcessId EXTERNAL \"kernel32.dll\":\n\
    DEFINE RETURN PARAMETER piPid AS LONG.\n\
END PROCEDURE.\n\
&ENDIF\n";

const LINE_BYTES_MAX: usize = 16 * 1024;
/// How long a try to end the AVM waits for the process to exit.
const EXIT_WAIT: Duration = Duration::from_secs(3);
const EXIT_POLL: Duration = Duration::from_millis(20);
/// The most tries to make a wrapper directory that no one else made.
const DIRECTORY_TRIES: u32 = 16;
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
    /// The claim on the port, held for the life of the AVM: no other session of this adapter
    /// takes the port.
    pub port_reservation: Option<Arc<PortReservation>>,
    /// The command that kills the AVM by its process id, with `{pid}` in it.
    pub terminate_command: Option<Vec<String>>,
    /// The ini file that gives a Windows AVM the PROPATH, beside the wrapper.
    pub propath_ini: Option<PropathIni>,
}

/// The ini file that gives a Windows AVM its PROPATH. `_progres.exe` on Windows reads the PROPATH
/// from the registry and ignores the `PROPATH` variable, unless `-basekey INI -ininame <file>`
/// names an ini file. `oxabl run` gives a Windows client its PROPATH the same way.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PropathIni {
    /// Where the file is written, on this machine: the wrapper file with `.ini` added.
    pub file: PathBuf,
    /// The file as the AVM sees it: the wrapper as the AVM sees it, with `.ini` added.
    pub avm_path: String,
    pub text: String,
}

/// The start of every ini file of this adapter.
const INI_HEADER: &str = "[Startup]\r\nPROPATH=";

/// The middle of every ini file of this adapter, between its two PROPATH values.
const INI_MIDDLE: &str = "\r\n[WinChar Startup]\r\nPROPATH=";

/// Whether `content` has the exact form that `propath_ini` writes: both sections, the same one
/// line PROPATH in each, and nothing else.
fn is_adapter_ini(content: &[u8]) -> bool {
    let Some(rest) = content.strip_prefix(INI_HEADER.as_bytes()) else {
        return false;
    };
    let Some(end) = rest.iter().position(|byte| matches!(byte, b'\r' | b'\n')) else {
        return false;
    };
    let (propath, rest) = rest.split_at(end);
    let Some(rest) = rest.strip_prefix(INI_MIDDLE.as_bytes()) else {
        return false;
    };
    rest.strip_prefix(propath)
        .is_some_and(|tail| tail == b"\r\n")
}

/// The most bytes that an old ini file of this adapter may have.
const INI_BYTES_MAX: u64 = 1024 * 1024;

/// The ini file for a launch: `None` when the AVM is not a Windows AVM (the path of the wrapper as
/// the AVM sees it has no drive and is no share) or there is no PROPATH to give. The client of
/// the console and of batch reads the `[WinChar Startup]` section, and the graphical client the
/// `[Startup]` section, so the file holds both, with the lines ended by CR LF.
fn propath_ini(wrapper_file: &Path, wrapper_avm: &str, propath: &str) -> Option<PropathIni> {
    if propath.is_empty() || !is_windows_path(wrapper_avm) {
        return None;
    }
    let mut file = wrapper_file.as_os_str().to_owned();
    file.push(".ini");
    Some(PropathIni {
        file: PathBuf::from(file),
        avm_path: format!("{wrapper_avm}.ini"),
        text: format!("{INI_HEADER}{propath}{INI_MIDDLE}{propath}\r\n"),
    })
}

/// Whether `path` starts with a drive (`C:\` or `C:/`) or is a share (`\\server\share`).
fn is_windows_path(path: &str) -> bool {
    let bytes = path.as_bytes();
    let drive = bytes.first().is_some_and(u8::is_ascii_alphabetic)
        && bytes.get(1) == Some(&b':')
        && matches!(bytes.get(2), Some(b'/' | b'\\'));
    drive || path.starts_with("\\\\")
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

/// Checks the arguments of a launch and expands the command. When the caller names no wrapper
/// path, it makes a private directory for the wrapper (mode 0700, never one that exists), so
/// `spawn` or `Plan::discard` must follow.
///
/// # Errors
///
/// The text that says what is wrong with the arguments, or why the directory was not made.
pub fn plan(arguments: &LaunchArguments) -> Result<Plan, String> {
    plan_with(arguments, &[])
}

/// As `plan`, with `startup` (the words of an agent's startup parameters) after the command and
/// before `-debugReady`. The words are never read as placeholders. The AVM takes the last `-p`, and
/// a `-pf` file (of the command or of the agent) can hold one, so the plan always ends with `-p
/// <wrapper> -debugReady <port> -param <target>`: the wrapper always runs.
///
/// # Errors
///
/// As `plan`.
pub fn plan_with(arguments: &LaunchArguments, startup: &[String]) -> Result<Plan, String> {
    let target = target_of(arguments)?;
    refuse_for_remote_shell(arguments, startup, &target)?;
    let host = arguments
        .host
        .clone()
        .unwrap_or_else(|| "127.0.0.1".to_string());
    let (port, port_reservation) = match arguments.port {
        Some(port) => (port, None),
        None => {
            let reservation = ports::reserve_free()?;
            (reservation.port(), Some(Arc::new(reservation)))
        }
    };
    // The last step that can fail: a directory that was made must not be left behind.
    let (wrapper_file, wrapper_dir_made) = wrapper_location(arguments)?;
    let wrapper_avm = arguments
        .wrapper_avm_path
        .clone()
        .unwrap_or_else(|| wrapper_file.to_string_lossy().into_owned());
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
    let terminate_command = arguments
        .terminate_command
        .clone()
        .or_else(|| default_terminate_command(&argv));
    argv.extend(startup.iter().cloned());
    let propath_ini = propath_ini(&wrapper_file, &wrapper_avm, &propath);
    if let Some(ini) = &propath_ini {
        argv.extend(["-basekey", "INI", "-ininame", &ini.avm_path].map(str::to_string));
    }
    argv.extend([
        "-p".to_string(),
        wrapper_avm.clone(),
        "-debugReady".to_string(),
        port.to_string(),
        "-param".to_string(),
        target,
    ]);
    Ok(Plan {
        wrapper_name: wrapper_name(&wrapper_avm),
        argv,
        cwd: arguments.cwd.as_ref().map(PathBuf::from),
        env: environment(arguments, &propath),
        wrapper_file,
        wrapper_dir_made,
        host,
        port,
        port_reservation,
        terminate_command,
        propath_ini,
    })
}

// The target that the wrapper runs, after the checks of the arguments.
fn target_of(arguments: &LaunchArguments) -> Result<String, String> {
    if arguments.method.is_some() && arguments.program.is_none() {
        return Err("method needs program, the .cls file of the class".to_string());
    }
    let target = match (&arguments.program, &arguments.class) {
        (Some(program), None) => arguments.method_target.as_ref().unwrap_or(program).clone(),
        (None, Some(class)) => format!("{CLASS_PREFIX}{class}"),
        _ => return Err("give exactly one of program and class".to_string()),
    };
    if target.contains('\0') {
        return Err("the program has a NUL byte".to_string());
    }
    if arguments.command.is_empty() {
        return Err("command is empty: give the AVM command as a list".to_string());
    }
    if arguments
        .terminate_command
        .as_ref()
        .is_some_and(Vec::is_empty)
    {
        return Err("terminateCommand is empty: give a command as a list".to_string());
    }
    Ok(target)
}

// `ssh` joins its arguments with spaces and gives the text to a shell on the other machine, so a
// word of a PASOE file with white space or a shell character would be split or run there. Every
// other command gets the words as separate arguments. A file that another person owns is as
// trusted as that person (`docs/design/debugger.md`, "PASOE code in a classic session").
const SHELL_CHARACTERS: &str = ";&|<>()$`\\\"'*?[]{}!~#^";

fn refuse_for_remote_shell(
    arguments: &LaunchArguments,
    startup: &[String],
    target: &str,
) -> Result<(), String> {
    let first = arguments
        .command
        .first()
        .map(|word| word.rsplit('/').next().unwrap_or(word));
    if first != Some("ssh") {
        return Ok(());
    }
    for word in startup {
        if !shell_safe(word, false) {
            return Err(format!(
                "the startup word {word:?} of the PASOE agent has white space or a shell \
                 character, and ssh gives the command line to a shell on the other machine: the \
                 word would be split or run there. Start the AVM through a command that takes \
                 separate arguments, or change the file"
            ));
        }
    }
    // The adapter adds `-p <wrapper>` and `-param <target>` to every launch. A backslash stays
    // allowed in them, so that a Windows path still works. The default wrapper is a file in a
    // directory of the temporary directory whose name has only letters, digits and `-`.
    let temp = std::env::temp_dir();
    let wrapper = arguments
        .wrapper_avm_path
        .as_deref()
        .or(arguments.wrapper_path.as_deref())
        .unwrap_or_else(|| temp.to_str().unwrap_or(""));
    for (field, word) in [("wrapperAvmPath", wrapper), ("program or class", target)] {
        if !shell_safe(word, true) {
            return Err(format!(
                "the {field} {word:?} has white space or a shell character, and ssh gives the \
                 command line to a shell on the other machine: it would be split or run there. \
                 Use a path without them, or start the AVM through a command that takes \
                 separate arguments"
            ));
        }
    }
    Ok(())
}

// Whether a word reaches a remote shell as one word that runs nothing.
fn shell_safe(word: &str, backslash: bool) -> bool {
    !word.is_empty()
        && !word.chars().any(|c| {
            c.is_whitespace()
                || c.is_control()
                || (SHELL_CHARACTERS.contains(c) && !(backslash && c == '\\'))
        })
}

fn environment(arguments: &LaunchArguments, propath: &str) -> Vec<(String, String)> {
    let mut env: Vec<(String, String)> = arguments
        .env
        .iter()
        .map(|(name, value)| (name.clone(), value.clone()))
        .collect();
    if !propath.is_empty() {
        env.push(("PROPATH".to_string(), propath.to_string()));
    }
    env
}

/// Whether a host is this machine, where a port can be checked and claimed.
fn is_this_machine(host: &str) -> bool {
    matches!(host, "127.0.0.1" | "localhost" | "::1" | "[::1]")
}

impl Plan {
    /// Claims the port that the caller named, when the AVM runs on this machine: no other debug
    /// session of this adapter may hold it. A port of another host says nothing here, so it is
    /// left to the AVM. A port that another program listens on is not refused: a container that
    /// publishes its port has a proxy of the host on it, and the AVM behind it is the one that
    /// is reached. The text that comes back is a warning for the person.
    ///
    /// # Errors
    ///
    /// The text that says that another session holds the port.
    pub fn claim_named_port(&mut self) -> Result<Option<String>, String> {
        if self.port_reservation.is_some() || !is_this_machine(&self.host) {
            return Ok(None);
        }
        let reservation = ports::reserve_named(self.port)?;
        let warning = (!ports::is_free(&self.host, self.port)).then(|| {
            format!(
                "Another program listens on the debug port {} of this machine. This is right when the AVM of a container is published on it. An AVM of this machine cannot open the port, and the launch then fails.\n",
                self.port
            )
        });
        self.port_reservation = Some(Arc::new(reservation));
        Ok(warning)
    }

    /// Removes the directory that `plan` made, for a launch that did not start.
    pub fn discard(&self) {
        if let Some(directory) = &self.wrapper_dir_made {
            if std::fs::remove_dir_all(directory).is_err() {
                // Gone already.
            }
        }
    }
}

// One pass over the argument: a value is copied as it is and never scanned again, so a `root`
// that holds `{propath}` stays text. The client shows the command the same way.
fn expand(argument: &str, wrapper: &str, root: &str, propath: &str) -> String {
    let mut out = String::with_capacity(argument.len());
    let mut rest = argument;
    while let Some(at) = rest.find('{') {
        out.push_str(&rest[..at]);
        rest = &rest[at..];
        let (name, value) = [
            ("{wrapper}", wrapper),
            ("{root}", root),
            ("{propath}", propath),
        ]
        .into_iter()
        .find(|(name, _)| rest.starts_with(name))
        .unwrap_or(("{", "{"));
        out.push_str(value);
        rest = &rest[name.len()..];
    }
    out.push_str(rest);
    out
}

// The options of `docker exec` that take a value in the next argument.
const DOCKER_EXEC_VALUE_OPTIONS: [&str; 6] = ["-w", "--workdir", "-u", "--user", "-e", "--env"];

/// The command that kills the AVM when the launch command is `docker exec <options> <container>
/// <program> ...`: a kill of the `docker exec` client does not reach the process in the
/// container. It runs `kill` there as the same user. `None` for any other command.
#[must_use]
pub fn default_terminate_command(argv: &[String]) -> Option<Vec<String>> {
    let program = argv.first()?.rsplit('/').next()?;
    if !matches!(program, "docker" | "podman") || argv.get(1).map(String::as_str) != Some("exec") {
        return None;
    }
    let mut user: Option<&str> = None;
    let mut rest = argv[2..].iter();
    while let Some(argument) = rest.next() {
        if let Some(name) = argument
            .strip_prefix("--user=")
            .or_else(|| argument.strip_prefix("-u="))
        {
            user = Some(name);
        } else if !argument.starts_with('-') {
            let mut command = vec![argv[0].clone(), "exec".to_string()];
            if let Some(user) = user {
                command.extend(["-u".to_string(), user.to_string()]);
            }
            command.extend([
                argument.clone(),
                "kill".into(),
                "-KILL".into(),
                "{pid}".into(),
            ]);
            return Some(command);
        } else if DOCKER_EXEC_VALUE_OPTIONS.contains(&argument.as_str()) {
            let value = rest.next()?;
            if matches!(argument.as_str(), "-u" | "--user") {
                user = Some(value);
            }
        }
    }
    None
}

// Makes the directory of the wrapper, or takes the path that the caller named.
fn wrapper_location(arguments: &LaunchArguments) -> Result<(PathBuf, Option<PathBuf>), String> {
    if let Some(path) = &arguments.wrapper_path {
        // The question of the editor shows the path as written: a relative one would be read from
        // the directory of this process, which the person cannot see.
        if !Path::new(path).is_absolute() {
            return Err(format!("wrapperPath must be an absolute path, not {path}"));
        }
        return Ok((PathBuf::from(path), None));
    }
    let mut last = io::Error::other("no attempt");
    for _ in 0..DIRECTORY_TRIES {
        let directory = std::env::temp_dir().join(directory_name());
        match make_private_directory(&directory) {
            Ok(()) => return Ok((directory.join(WRAPPER_FILE_NAME), Some(directory))),
            Err(error) if error.kind() == io::ErrorKind::AlreadyExists => last = error,
            Err(error) => return Err(format!("cannot make the wrapper directory: {error}")),
        }
    }
    Err(format!("cannot make the wrapper directory: {last}"))
}

// The name can be guessed in part (the process id), so it also holds the clock and a counter,
// and the directory is made with `create`, which fails on a name that exists.
pub(crate) fn directory_name() -> String {
    let number = DIRECTORIES.fetch_add(1, Ordering::Relaxed);
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |time| time.subsec_nanos());
    format!("oxabl-debug-{}-{number}-{nanos:x}", std::process::id())
}

fn make_private_directory(directory: &Path) -> io::Result<()> {
    oxabl_sys::security::create_private_dir(directory)
}

// Opens the file at `path` for one read, with no link followed. `NONBLOCK` keeps a FIFO from
// holding the open.
#[cfg(unix)]
pub(crate) fn open_for_check(path: &Path) -> io::Result<File> {
    use std::os::unix::fs::OpenOptionsExt;
    let flags = rustix::fs::OFlags::NOFOLLOW | rustix::fs::OFlags::NONBLOCK;
    OpenOptions::new()
        .read(true)
        .custom_flags(flags.bits().cast_signed())
        .open(path)
}

// A link or reparse point is refused. A FIFO does not exist on Windows.
#[cfg(not(unix))]
pub(crate) fn open_for_check(path: &Path) -> io::Result<File> {
    oxabl_sys::security::open_no_reparse(path)
}

// Removes the file at a path that the caller named, only when it is an old wrapper of this
// adapter: a regular file (not a link) with the content of the wrapper. Any other file is not
// ours, so the launch is refused and the file stays as it was. The file is opened once and read
// through that descriptor, so a link put there after a check is not followed, and a FIFO or a
// device cannot hold the adapter or fill its memory.
fn remove_old_wrapper(path: &Path) -> io::Result<()> {
    let refuse = || {
        io::Error::new(
            io::ErrorKind::AlreadyExists,
            format!(
                "wrapperPath {} exists and is not a wrapper of this adapter: it is left as it is",
                path.display()
            ),
        )
    };
    let file = match open_for_check(path) {
        Ok(file) => file,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
        Err(_) => return Err(refuse()),
    };
    let size = WRAPPER_SOURCE.len();
    let is_regular = file.metadata().is_ok_and(|meta| meta.is_file());
    if !is_regular {
        return Err(refuse());
    }
    let mut content = Vec::with_capacity(size + 1);
    if (&file)
        .take(size as u64 + 1)
        .read_to_end(&mut content)
        .is_err()
        || content != WRAPPER_SOURCE.as_bytes()
    {
        return Err(refuse());
    }
    // A wrapper that a running session of this adapter uses holds a lock: it is not old. Its
    // session would lose the file, and the next one would write over it.
    if !lock_unused(&file, path)? {
        return Err(io::Error::new(
            io::ErrorKind::AlreadyExists,
            format!(
                "wrapperPath {} is the wrapper of another debug session that is running: give each session its own wrapperPath, or none",
                path.display()
            ),
        ));
    }
    std::fs::remove_file(path)
}

// Takes the lock of a wrapper file that the caller holds open: `false` when another session holds
// it, or when the path no longer names this file (a session ended and another one wrote its own).
#[cfg(unix)]
fn lock_unused(file: &File, path: &Path) -> io::Result<bool> {
    use std::os::unix::fs::MetadataExt;
    match rustix::fs::flock(file, rustix::fs::FlockOperation::NonBlockingLockExclusive) {
        Ok(()) => {}
        Err(error) if error == rustix::io::Errno::WOULDBLOCK => return Ok(false),
        Err(error) => return Err(error.into()),
    }
    let held = file.metadata()?;
    let named = std::fs::symlink_metadata(path)?;
    Ok(held.dev() == named.dev() && held.ino() == named.ino())
}

// Windows has no advisory lock: a locked range of a file cannot be read by another process, and
// the AVM has to read the wrapper. A session of a named wrapper path holds a lock on a file next to
// it instead (see `hold_wrapper_path`), so an old wrapper that this function sees is not in use.
#[cfg(not(unix))]
fn lock_unused(_file: &File, _path: &Path) -> io::Result<bool> {
    Ok(true)
}

// What a session holds so that no other session of this adapter uses its wrapper path: the wrapper
// file itself on Unix, locked with `flock` (it is advisory, so the AVM reads the file all the
// same), and on Windows a file next to a named wrapper, which goes with the session.
#[derive(Debug)]
struct WrapperLock {
    _file: File,
    #[cfg(windows)]
    beside: PathBuf,
}

#[cfg(windows)]
impl Drop for WrapperLock {
    fn drop(&mut self) {
        // The file goes while the lock is held, so no session finds it unlocked and leaves it.
        if std::fs::remove_file(&self.beside).is_err() {
            // Gone already.
        }
    }
}

// Locks the wrapper file that this session just made. The lock is held until the session ends.
#[cfg(unix)]
fn lock_own(file: &File) -> io::Result<()> {
    rustix::fs::flock(file, rustix::fs::FlockOperation::NonBlockingLockExclusive)
        .map_err(io::Error::from)
}

#[cfg(windows)]
fn lock_own(_file: &File) -> io::Result<()> {
    Ok(())
}

// On Unix the lock is on the wrapper file, which `lock_own` takes.
#[cfg(unix)]
fn hold_wrapper_path(_wrapper: &Path) -> io::Result<Option<WrapperLock>> {
    Ok(None)
}

#[cfg(unix)]
fn held_by(file: File, _beside: Option<WrapperLock>) -> Option<WrapperLock> {
    Some(WrapperLock { _file: file })
}

#[cfg(windows)]
fn held_by(_file: File, beside: Option<WrapperLock>) -> Option<WrapperLock> {
    beside
}

// What one try to lock the file next to a wrapper path found.
#[cfg(windows)]
#[derive(Debug)]
enum Attempt {
    // This process holds the lock, on the file that the path names.
    Held(File),
    // Another session holds the lock.
    Busy,
    // The path no longer names the locked file: its holder deleted it while we opened it.
    Replaced,
}

// Locks `file`, which was opened at `beside`, and checks that `beside` still names it. A session
// that ends deletes its file by name before it closes the handle, so a lock can succeed on a file
// that no path names. Another session could then lock a new file at the same path, and both would
// think they hold the wrapper path (the same check as `ports::claim`).
#[cfg(windows)]
fn lock_named(file: File, beside: &Path) -> io::Result<Attempt> {
    match file.try_lock() {
        Ok(()) => {}
        Err(std::fs::TryLockError::WouldBlock) => return Ok(Attempt::Busy),
        Err(std::fs::TryLockError::Error(error)) => return Err(error),
    }
    let held = oxabl_sys::file_facts(&file)?;
    match oxabl_sys::file_facts_at(beside) {
        Ok(named)
            if (named.volume, named.file_id_high, named.file_id_low)
                == (held.volume, held.file_id_high, held.file_id_low) =>
        {
            Ok(Attempt::Held(file))
        }
        _ => Ok(Attempt::Replaced),
    }
}

// The tries that `hold_wrapper_path` makes while the file next to the path keeps going away. Each
// one follows the end of a session, so a few are enough.
#[cfg(windows)]
const HOLD_TRIES_MAX: u32 = 20;

// Takes the lock on the file next to the wrapper path of a launch that names one. A session that
// runs has it, so a second launch is refused, and the lock goes with the process of the adapter,
// also when it is killed. A private directory made for the launch needs none.
#[cfg(windows)]
fn hold_wrapper_path(wrapper: &Path) -> io::Result<Option<WrapperLock>> {
    let mut name = wrapper.as_os_str().to_owned();
    name.push(".lock");
    let beside = PathBuf::from(name);
    for attempt in 0..HOLD_TRIES_MAX {
        let file = match OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(&beside)
        {
            Ok(file) => file,
            // A session that ends has deleted the file, which another process cannot open until
            // the last handle of it is closed. On the last try the error is a real one (a
            // directory or a read-only file at the name), and the caller gets it.
            Err(error)
                if error.kind() == io::ErrorKind::PermissionDenied
                    && attempt + 1 < HOLD_TRIES_MAX =>
            {
                thread::sleep(Duration::from_millis(10));
                continue;
            }
            Err(error) => {
                return Err(io::Error::new(
                    error.kind(),
                    format!("cannot open {}: {error}", beside.display()),
                ));
            }
        };
        match lock_named(file, &beside)? {
            Attempt::Held(file) => {
                return Ok(Some(WrapperLock {
                    _file: file,
                    beside,
                }));
            }
            Attempt::Busy => {
                return Err(io::Error::new(
                    io::ErrorKind::AlreadyExists,
                    format!(
                        "wrapperPath {} is the wrapper of another debug session that is running: give each session its own wrapperPath, or none",
                        wrapper.display()
                    ),
                ));
            }
            Attempt::Replaced => {}
        }
    }
    Err(io::Error::new(
        io::ErrorKind::WouldBlock,
        format!(
            "cannot lock {}: the file went away {HOLD_TRIES_MAX} times in a row",
            beside.display()
        ),
    ))
}

// Says why a directory is not safe for the wrapper: the AVM reads the wrapper after the adapter
// writes it, so another user who can write the directory could replace it in between.
#[cfg(unix)]
fn unsafe_directory(owner: u32, user: u32, mode: u32) -> Option<&'static str> {
    if owner != user {
        Some("is not owned by you")
    } else if mode & 0o022 != 0 {
        Some("can be written by its group or by others")
    } else {
        None
    }
}

#[cfg(unix)]
fn check_wrapper_directory(directory: &Path) -> io::Result<()> {
    use std::os::unix::fs::MetadataExt;
    let meta = std::fs::metadata(directory)?;
    let user = rustix::process::geteuid().as_raw();
    match unsafe_directory(meta.uid(), user, meta.mode()) {
        Some(why) => Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            format!(
                "the directory {} of wrapperPath {why}: use a directory that only you can write",
                directory.display()
            ),
        )),
        None => Ok(()),
    }
}

#[cfg(not(unix))]
fn check_wrapper_directory(directory: &Path) -> io::Result<()> {
    if oxabl_sys::security::is_private_dir_owned_by_current_user(directory)? {
        Ok(())
    } else {
        Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            format!(
                "the directory {} of wrapperPath is not owned by you or can be used by others: use a directory that only you can use",
                directory.display()
            ),
        ))
    }
}

// Writes the wrapper to a file that did not exist. A path that the caller named may hold an old
// wrapper: it is removed first, so the write never follows a link. The directory of such a path
// must be one that only the user can write. The result is what the session holds so that no other
// session uses the path (`None` for a private directory that the plan made, on Windows).
//
// The session holds the path before it touches the ini file: on Unix it creates and locks the
// wrapper first, on Windows the lock file next to the path is taken first. Another launch of the
// same path is then refused before it can remove or replace the ini file of this one.
fn write_wrapper(plan: &Plan) -> io::Result<Option<WrapperLock>> {
    let mut lock = None;
    let named = plan.wrapper_dir_made.is_none();
    if named {
        if let Some(directory) = plan.wrapper_file.parent() {
            std::fs::create_dir_all(directory)?;
            check_wrapper_directory(directory)?;
        }
        lock = hold_wrapper_path(&plan.wrapper_file)?;
        remove_old_wrapper(&plan.wrapper_file)?;
    }
    let mut file = OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(&plan.wrapper_file)?;
    // Locked before it has its content: a session that finds the file while it is written finds
    // a file that is not a wrapper yet, and leaves it.
    let mut wrote_ini = false;
    let written = lock_own(&file)
        .and_then(|()| write_ini(plan, named, &mut wrote_ini))
        .and_then(|()| file.write_all(WRAPPER_SOURCE.as_bytes()));
    if let Err(error) = written {
        // This session made these files and holds the path, so it removes what it wrote. A
        // foreign ini file that the launch refused stays. The handle closes first: Windows
        // keeps a file that is open after it is removed.
        drop(file);
        if wrote_ini {
            if let Some(ini) = &plan.propath_ini {
                if std::fs::remove_file(&ini.file).is_err() {
                    // Gone already.
                }
            }
        }
        if std::fs::remove_file(&plan.wrapper_file).is_err() {
            // Gone already.
        }
        return Err(error);
    }
    Ok(held_by(file, lock))
}

// Writes the ini file of a launch that has one, and sets `wrote` once the file exists. Only a
// path that the caller named can hold an old file, and the session holds the path by now.
fn write_ini(plan: &Plan, named: bool, wrote: &mut bool) -> io::Result<()> {
    let Some(ini) = &plan.propath_ini else {
        return Ok(());
    };
    if named {
        remove_old_ini(&ini.file)?;
    }
    let mut file = OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(&ini.file)?;
    *wrote = true;
    file.write_all(ini.text.as_bytes())
}

// Removes the file at the ini path of a wrapper path that the caller named, only when it is an old
// ini file of this adapter: a regular file (not a link), not larger than `INI_BYTES_MAX`, with
// exactly the form that `propath_ini` writes. Any other file is not ours, so the launch is refused
// and the file stays as it was. The caller holds the wrapper path (see `write_wrapper`), so no
// running session uses an ini file that is there.
fn remove_old_ini(path: &Path) -> io::Result<()> {
    let refuse = || {
        io::Error::new(
            io::ErrorKind::AlreadyExists,
            format!(
                "{} exists and is not a PROPATH ini file of this adapter: it is left as it is",
                path.display()
            ),
        )
    };
    let file = match open_for_check(path) {
        Ok(file) => file,
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
        Err(_) => return Err(refuse()),
    };
    if !file.metadata().is_ok_and(|meta| meta.is_file()) {
        return Err(refuse());
    }
    let mut content = Vec::new();
    if (&file)
        .take(INI_BYTES_MAX + 1)
        .read_to_end(&mut content)
        .is_err()
        || content.len() as u64 > INI_BYTES_MAX
        || !is_adapter_ini(&content)
    {
        return Err(refuse());
    }
    drop(file);
    std::fs::remove_file(path)
}

/// What a try to end the AVM can say.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Ended {
    /// The AVM process is gone.
    Confirmed,
    /// The adapter could not show that the AVM ended. The text says why, for the editor.
    Unconfirmed(String),
}

/// A running AVM that the adapter started.
#[derive(Debug)]
pub struct Debuggee {
    child: Child,
    /// A second read end of each output pipe of the process, for `keep`: the reader of the
    /// adapter ends with the adapter.
    outputs: Vec<PipeReader>,
    /// Ends the process, and each process that it started, when the adapter ends for any reason.
    /// `None` when the process had ended before it could join.
    #[cfg(windows)]
    job: Option<oxabl_sys::job::JobObject>,
    wrapper_file: PathBuf,
    wrapper_dir_made: Option<PathBuf>,
    /// The ini file that gives the AVM its PROPATH, written beside the wrapper.
    propath_ini: Option<PathBuf>,
    /// The process id of the AVM as the AVM sees it, from the first line of the wrapper.
    pid_line: PidLine,
    terminate_command: Option<Vec<String>>,
    // The lock on the wrapper file, held until the session ends: no other session of this
    // adapter removes or replaces a wrapper that is in use.
    wrapper_lock: Option<WrapperLock>,
    // The claim on the debug port.
    port_reservation: Option<Arc<PortReservation>>,
}

/// Writes the wrapper and starts the AVM. The standard output and error of the process go to
/// `output` as `Inbound::Output`, decoded in `encoding`, and `Inbound::OutputClosed` follows each
/// stream's end.
///
/// # Errors
///
/// The error of writing the wrapper or of starting the process. The directory that the plan
/// made is removed.
pub fn spawn(
    plan: &Plan,
    encoding: Encoding,
    output: &SyncSender<Inbound>,
) -> io::Result<(Debuggee, ChildStdin)> {
    let started = start_process(plan, encoding, output);
    if started.is_err() {
        plan.discard();
    }
    started
}

fn start_process(
    plan: &Plan,
    encoding: Encoding,
    output: &SyncSender<Inbound>,
) -> io::Result<(Debuggee, ChildStdin)> {
    let wrapper_lock = write_wrapper(plan)?;
    let (program, arguments) = plan
        .argv
        .split_first()
        .ok_or_else(|| io::Error::new(io::ErrorKind::InvalidInput, "an empty command"))?;
    let (stdout, stdout_end) = io::pipe()?;
    let (stderr, stderr_end) = io::pipe()?;
    let outputs = vec![stdout.try_clone()?, stderr.try_clone()?];
    let mut command = Command::new(program);
    command
        .args(arguments)
        .envs(plan.env.iter().map(|(name, value)| (name, value)))
        .stdin(Stdio::piped())
        .stdout(stdout_end)
        .stderr(stderr_end);
    if let Some(cwd) = &plan.cwd {
        command.current_dir(cwd);
    }
    let mut child = command.spawn().map_err(|error| {
        io::Error::new(error.kind(), format!("cannot start {program}: {error}"))
    })?;
    // The command holds the write ends: with them open, the output would never end.
    drop(command);
    // Right after the spawn: a process that the child starts before it joins is not in the job.
    #[cfg(windows)]
    let job = hold_in_job(&mut child, program)?;
    let stdin = child
        .stdin
        .take()
        .ok_or_else(|| io::Error::other("the process has no standard input"))?;
    forward_output(stdout, "stdout", encoding, output.clone());
    forward_output(stderr, "stderr", encoding, output.clone());
    let debuggee = Debuggee {
        child,
        outputs,
        #[cfg(windows)]
        job,
        wrapper_file: plan.wrapper_file.clone(),
        wrapper_dir_made: plan.wrapper_dir_made.clone(),
        propath_ini: plan.propath_ini.as_ref().map(|ini| ini.file.clone()),
        pid_line: PidLine::default(),
        terminate_command: plan.terminate_command.clone(),
        wrapper_lock,
        port_reservation: plan.port_reservation.clone(),
    };
    Ok((debuggee, stdin))
}

// Puts the started process in a job that ends with the adapter. A process that no job holds would
// run on after a killed adapter, so it is stopped and the launch fails.
#[cfg(windows)]
fn hold_in_job(child: &mut Child, program: &str) -> io::Result<Option<oxabl_sys::job::JobObject>> {
    let held = oxabl_sys::job::JobObject::new_kill_on_close()
        .and_then(|job| job.assign_process(child).map(|()| job));
    let error = match held {
        Ok(job) => return Ok(Some(job)),
        Err(error) => error,
    };
    // A process that has ended cannot join a job, and its output says why it ended.
    if matches!(child.try_wait(), Ok(Some(_))) {
        return Ok(None);
    }
    if child.kill().is_err() {
        // Ended meanwhile.
    }
    if child.wait().is_err() {
        // Nothing more to do.
    }
    Err(io::Error::new(
        error.kind(),
        format!("cannot put {program} in a job that ends with the adapter: {error}"),
    ))
}

impl Debuggee {
    /// Lets the AVM run on after the adapter has ended. It removes the wrapper.
    ///
    /// # Errors
    ///
    /// No process can be started to read the output of the AVM, or, on Windows, the job of the
    /// process keeps its limit: the AVM then ends with the adapter or at its next output.
    pub fn keep(&mut self) -> io::Result<()> {
        self.remove_wrapper();
        self.discard_outputs_after_the_adapter()?;
        #[cfg(windows)]
        if let Some(job) = &self.job {
            job.release()?;
        }
        Ok(())
    }

    // The AVM ends at its first write to a pipe that nobody reads, and it writes when its debugger
    // leaves. So each output pipe gets a reader that outlives the adapter and ends with the pipe.
    fn discard_outputs_after_the_adapter(&mut self) -> io::Result<()> {
        if self.outputs.is_empty() {
            return Ok(());
        }
        let executable = std::env::current_exe()?;
        for output in self.outputs.drain(..) {
            let mut command = Command::new(&executable);
            command
                .args(DISCARD_OUTPUT_ARGUMENTS)
                .stdin(output)
                .stdout(Stdio::null())
                .stderr(Stdio::null());
            #[cfg(windows)]
            std::os::windows::process::CommandExt::creation_flags(&mut command, CREATE_NO_WINDOW);
            command.spawn()?;
        }
        Ok(())
    }

    /// The debug port that this session claimed on this machine, if it did.
    #[must_use]
    pub fn claimed_port(&self) -> Option<u16> {
        self.port_reservation.as_ref().map(|claim| claim.port())
    }

    /// Whether the wrapper file is locked for this session.
    #[must_use]
    pub fn holds_wrapper_lock(&self) -> bool {
        self.wrapper_lock.is_some()
    }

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

    /// Waits up to `wait` for the process to exit by itself.
    pub fn wait_exit(&mut self, wait: Duration) -> Option<i32> {
        let deadline = Instant::now() + wait;
        loop {
            if let Some(code) = self.try_exit() {
                return Some(code);
            }
            if Instant::now() >= deadline {
                return None;
            }
            thread::sleep(EXIT_POLL);
        }
    }

    /// Waits for the process to exit by itself, as it does once the AVM has ended.
    pub fn wait_for_end(&mut self) -> bool {
        self.wait_exit(EXIT_WAIT).is_some()
    }

    /// Reads a line of the standard output as the wrapper's line with the process id of the AVM
    /// (`PidLine::take`). `true` when the line is the wrapper's and is not to be shown.
    pub fn take_pid_line(&mut self, line: &str) -> bool {
        self.pid_line.take(line)
    }

    /// Ends the AVM when the debug connection cannot: the terminate command with the process id
    /// of the AVM, then the process that was started. A kill of that process reaches the AVM
    /// only when it is the AVM (`Ended::Confirmed` then). Behind `docker exec`, `sh` or `ssh` it
    /// does not, and the result is `Unconfirmed`. It removes the wrapper. Safe to call twice.
    pub fn kill(&mut self) -> Ended {
        let ended = self.kill_steps();
        self.remove_wrapper();
        ended
    }

    /// Stops the process that was started, with no terminate command: the AVM has ended, and
    /// its process id may be taken by another process. Removes the wrapper.
    pub fn discard(&mut self) {
        self.reap();
        self.remove_wrapper();
    }

    // Kills the process that was started and waits a bounded time for it to be gone: a process
    // that a kill does not end (it waits in the kernel) must not stop the adapter.
    fn reap(&mut self) {
        if self.child.kill().is_err() {
            // The process has ended already.
        }
        if self.wait_exit(EXIT_WAIT).is_none() {
            // It is not gone after a kill; there is no more to do.
        }
    }

    fn kill_steps(&mut self) -> Ended {
        if self.try_exit().is_some() {
            return Ended::Confirmed;
        }
        let mut failure = None;
        let mut ran = false;
        if let Some(command) = self.kill_command() {
            failure = run_bounded(&command).err();
            ran = failure.is_none();
            if self.wait_for_end() {
                return Ended::Confirmed;
            }
        }
        let local_pid = self.child.id();
        self.reap();
        // The process id of the AVM is in the namespace of the AVM, and the id of the process
        // that was started is in ours: they are the same process only when no command carries
        // the kill to another place.
        if self.terminate_command.is_none() && self.pid_line.pid == Some(local_pid) {
            return Ended::Confirmed;
        }
        Ended::Unconfirmed(match failure {
            Some(failure) => format!("terminateCommand failed: {failure}"),
            None if ran => format!(
                "terminateCommand ran, but the process did not exit in {} s",
                EXIT_WAIT.as_secs()
            ),
            None if self.terminate_command.is_some() => {
                "the process id of the AVM is not known, so terminateCommand did not run"
                    .to_string()
            }
            None => "the AVM is not the process that was started, and no terminateCommand is set"
                .to_string(),
        })
    }

    // The terminate command with the process id in place, when both are known.
    fn kill_command(&self) -> Option<Vec<String>> {
        let command = self.terminate_command.as_ref()?;
        let pid = self.pid_line.pid?.to_string();
        Some(
            command
                .iter()
                .map(|argument| argument.replace("{pid}", &pid))
                .collect(),
        )
    }

    /// Removes the wrapper, its ini file and the directory that was made for them.
    pub fn remove_wrapper(&mut self) {
        // The ini file goes first, while the lock holds the path: a session that takes the path
        // after the wrapper is gone would otherwise write an ini file that this one removes.
        if let Some(ini) = self.propath_ini.take() {
            if std::fs::remove_file(ini).is_err() {
                // Not written, or removed already.
            }
        }
        if std::fs::remove_file(&self.wrapper_file).is_err() {
            // Not written, or removed already.
        }
        // The path is free for another session as soon as the wrapper is gone.
        self.wrapper_lock = None;
        if let Some(directory) = self.wrapper_dir_made.take() {
            if std::fs::remove_dir(&directory).is_err() {
                // Not empty or gone: it is a temporary directory.
            }
        }
    }
}

// Runs a command with no input and no output, and fails when it does not end well in
// `EXIT_WAIT`.
fn run_bounded(command: &[String]) -> Result<(), String> {
    let (program, arguments) = command
        .split_first()
        .ok_or_else(|| "the command is empty".to_string())?;
    let mut child = Command::new(program)
        .args(arguments)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .map_err(|error| format!("cannot start {program}: {error}"))?;
    let deadline = Instant::now() + EXIT_WAIT;
    loop {
        match child.try_wait() {
            Ok(Some(status)) if status.success() => return Ok(()),
            Ok(Some(status)) => return Err(format!("{program} ended with {status}")),
            Ok(None) if Instant::now() < deadline => thread::sleep(EXIT_POLL),
            Ok(None) => {
                if child.kill().is_err() {
                    // Ended meanwhile.
                }
                if child.wait().is_err() {
                    // Nothing more to do.
                }
                return Err(format!(
                    "{program} did not end in {} s",
                    EXIT_WAIT.as_secs()
                ));
            }
            Err(error) => return Err(format!("cannot wait for {program}: {error}")),
        }
    }
}

// Forwards a stream in pieces that end at a line break or at `LINE_BYTES_MAX`.
fn forward_output<R: Read + Send + 'static>(
    mut stream: R,
    category: &'static str,
    encoding: Encoding,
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
            if !send_lines(&mut pending, category, encoding, &sender) {
                return;
            }
        }
        if !pending.is_empty() {
            let text = decode(&pending, encoding);
            if sender.send(Inbound::Output { category, text }).is_err() {
                return;
            }
        }
        if sender.send(Inbound::OutputClosed).is_err() {
            // The adapter has ended.
        }
    });
}

// Sends each whole line of `pending`, and a piece of up to `LINE_BYTES_MAX` of a line that is too
// long. `false` when the adapter has ended.
fn send_lines(
    pending: &mut Vec<u8>,
    category: &'static str,
    encoding: Encoding,
    sender: &SyncSender<Inbound>,
) -> bool {
    while let Some(end) = piece_end(pending, encoding) {
        let line: Vec<u8> = pending.drain(..end).collect();
        let text = decode(&line, encoding);
        if sender.send(Inbound::Output { category, text }).is_err() {
            return false;
        }
    }
    true
}

// The end of the next piece of `pending`: after a line feed, or at the limit, moved back to the
// start of a character so that a character is never cut in two. `None` when no piece is ready.
fn piece_end(pending: &[u8], encoding: Encoding) -> Option<usize> {
    if let Some(at) = pending.iter().position(|&byte| byte == b'\n') {
        return Some(at + 1);
    }
    if pending.len() < LINE_BYTES_MAX {
        return None;
    }
    let mut end = LINE_BYTES_MAX;
    if encoding == Encoding::Utf8 {
        // A UTF-8 character is at most 4 bytes: a continuation byte is 0b10xxxxxx.
        let floor = end.saturating_sub(3);
        while end > floor && pending.get(end).is_some_and(|&byte| byte & 0xC0 == 0x80) {
            end -= 1;
        }
    }
    Some(end)
}

fn decode(bytes: &[u8], encoding: Encoding) -> String {
    match encoding {
        Encoding::Utf8 => String::from_utf8_lossy(bytes).into_owned(),
        Encoding::Latin1 => bytes.iter().map(|&byte| char::from(byte)).collect(),
    }
}

/// The wrapper's marker line, as far as it has come. The wrapper writes it before the program
/// runs, and the standard output is one ordered stream, so the first marker line is the
/// wrapper's: it decides, with an id or with none, and a later one is the program's. The line
/// can come after the start is over, because a thread of its own reads the output.
#[derive(Debug, Default)]
struct PidLine {
    seen: bool,
    pid: Option<u32>,
}

impl PidLine {
    /// `true` when `line` is the first marker line.
    fn take(&mut self, line: &str) -> bool {
        if self.seen || !line.trim_end().starts_with(PROCESS_ID_MARKER) {
            return false;
        }
        self.seen = true;
        self.pid = process_id_of(line);
        true
    }
}

fn process_id_of(line: &str) -> Option<u32> {
    line.trim_end()
        .strip_prefix(PROCESS_ID_MARKER)?
        .trim()
        .parse()
        .ok()
}

#[cfg(test)]
mod tests {
    use super::*;

    // `Path::is_absolute` wants a drive on Windows.
    #[cfg(unix)]
    const HOST_DIR: &str = "/host/w";
    #[cfg(windows)]
    const HOST_DIR: &str = "C:/host/w";

    // A command that starts, ends with success and reads nothing.
    fn quick_command() -> Vec<String> {
        if cfg!(windows) {
            vec!["cmd".into(), "/C".into(), "exit 0".into()]
        } else {
            vec!["true".into()]
        }
    }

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
            cwd: Some(HOST_DIR.into()),
            root: Some("/avm/w".into()),
            propath: vec!["/avm/w".into(), "/avm/lib".into()],
            wrapper_path: Some(format!("{HOST_DIR}/oxabl_debug_wrapper.p")),
            wrapper_avm_path: Some("/avm/w/oxabl_debug_wrapper.p".into()),
            port: Some(4321),
            ..LaunchArguments::default()
        }
    }

    #[test]
    fn startup_words_with_shell_characters_are_refused_behind_ssh_only() {
        let startup =
            |words: &[&str]| -> Vec<String> { words.iter().map(|w| w.to_string()).collect() };
        let mut arguments = launch();
        arguments.command = startup(&["ssh", "host", "_progres", "-b", "-p", "{wrapper}"]);
        for word in [
            "/a b", "x;rm", "$(id)", "`id`", "a|b", "", "q\"", "~x", "a\nb",
        ] {
            let error = plan_with(&arguments, &startup(&["-T", word])).unwrap_err();
            assert!(error.contains("ssh"), "{word}: {error}");
        }
        let plan = plan_with(&arguments, &startup(&["-T", "/tmp/x_y-1.2", "-db", "demo"])).unwrap();
        assert_eq!(plan.argv[6..10], ["-T", "/tmp/x_y-1.2", "-db", "demo"]);
        plan.discard();
        arguments.command = startup(&["/usr/bin/ssh", "host", "_progres", "-p", "{wrapper}"]);
        assert!(plan_with(&arguments, &startup(&["a b"])).is_err());
        arguments.command = startup(&["_progres", "-p", "{wrapper}"]);
        let plan = plan_with(&arguments, &startup(&["-T", "/a b/x;y"])).unwrap();
        assert!(plan.argv.contains(&"/a b/x;y".to_string()));
        plan.discard();
    }

    #[test]
    fn a_wrapper_path_or_a_target_that_a_remote_shell_would_split_is_refused_behind_ssh() {
        let words =
            |words: &[&str]| -> Vec<String> { words.iter().map(|w| w.to_string()).collect() };
        let mut arguments = launch();
        arguments.command = words(&["ssh", "host", "_progres", "-b"]);
        arguments.wrapper_avm_path = Some("/work/my tools/oxabl_debug_wrapper.p".into());
        let error = plan_with(&arguments, &[]).unwrap_err();
        assert!(error.contains("wrapperAvmPath"), "{error}");
        arguments.wrapper_avm_path = Some("/avm/w/oxabl_debug_wrapper.p".into());
        for program in ["/w/a b.p", "/w/a;id.p", "/w/$(id).p"] {
            arguments.program = Some(program.into());
            let error = plan_with(&arguments, &[]).unwrap_err();
            assert!(error.contains("program or class"), "{program}: {error}");
        }
        // A Windows path keeps its backslashes.
        arguments.wrapper_avm_path = Some("C:\\work\\oxabl_debug_wrapper.p".into());
        arguments.program = Some("C:\\work\\a.p".into());
        plan_with(&arguments, &[]).unwrap().discard();
        // Without ssh the words reach the AVM as separate arguments.
        arguments.command = words(&["_progres", "-b"]);
        arguments.wrapper_avm_path = Some("/work/my tools/oxabl_debug_wrapper.p".into());
        arguments.program = Some("/w/a b.p".into());
        plan_with(&arguments, &[]).unwrap().discard();
    }

    #[test]
    fn the_argv_always_ends_with_the_wrapper_the_port_and_the_target() {
        let mut arguments = launch();
        let words: Vec<String> = ["-T", "/tmp", "-pf", "/unread.pf"]
            .iter()
            .map(|word| word.to_string())
            .collect();
        let plan = plan_with(&arguments, &words).unwrap();
        assert_eq!(
            plan.argv[6..],
            [
                "-T",
                "/tmp",
                "-pf",
                "/unread.pf",
                "-p",
                "/avm/w/oxabl_debug_wrapper.p",
                "-debugReady",
                "4321",
                "-param",
                "/w/a.p"
            ]
        );
        let last_p = plan.argv.iter().rposition(|word| word == "-p").unwrap();
        assert_eq!(plan.argv[last_p + 1], "/avm/w/oxabl_debug_wrapper.p");
        plan.discard();
        // With no startup words the tail is the same, after the command's own `-p {wrapper}`.
        arguments.port = Some(4321);
        let plain = plan_with(&arguments, &[]).unwrap();
        assert_eq!(
            plain.argv[plain.argv.len() - 6..],
            [
                "-p",
                "/avm/w/oxabl_debug_wrapper.p",
                "-debugReady",
                "4321",
                "-param",
                "/w/a.p"
            ]
        );
        plain.discard();
    }

    #[test]
    fn a_relative_wrapper_path_is_refused() {
        let mut arguments = launch();
        arguments.wrapper_path = Some("rel/oxabl_debug_wrapper.p".into());
        assert!(plan(&arguments).unwrap_err().contains("absolute"));
    }

    #[cfg(unix)]
    #[test]
    fn a_directory_is_safe_only_when_the_user_owns_it_and_no_one_else_writes_it() {
        assert_eq!(unsafe_directory(1000, 1000, 0o40755), None);
        assert_eq!(unsafe_directory(1000, 1000, 0o40700), None);
        assert!(unsafe_directory(0, 1000, 0o40755).is_some_and(|why| why.contains("owned")));
        assert!(unsafe_directory(1000, 1000, 0o40775).is_some_and(|why| why.contains("group")));
        assert!(unsafe_directory(1000, 1000, 0o40757).is_some_and(|why| why.contains("others")));
        assert!(unsafe_directory(1000, 1000, 0o41777).is_some());
    }

    #[test]
    fn a_value_is_never_expanded_again() {
        let mut arguments = launch();
        arguments.command = vec!["sh".into(), "-c".into(), "{root} {wrapper} {nope} {".into()];
        arguments.root = Some("{propath}".into());
        arguments.wrapper_avm_path = Some("{root}".into());
        let plan = plan(&arguments).unwrap();
        assert_eq!(plan.argv[2], "{propath} {root} {nope} {");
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
                "-p",
                "/avm/w/oxabl_debug_wrapper.p",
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

    #[test]
    fn a_windows_path_of_the_avm_is_passed_as_it_is() {
        let mut arguments = launch();
        arguments.root = Some("C:\\w".into());
        arguments.wrapper_avm_path = Some("C:\\w\\oxabl_debug_wrapper.p".into());
        arguments.propath = vec!["C:\\w".into(), "D:/lib".into()];
        arguments.program = Some("C:/w/a.p".into());
        let plan = plan(&arguments).unwrap();
        assert_eq!(plan.argv[3], "C:\\w\\oxabl_debug_wrapper.p");
        assert_eq!(plan.argv[5], "C:\\w");
        assert_eq!(plan.argv.last().map(String::as_str), Some("C:/w/a.p"));
        assert_eq!(
            plan.env,
            vec![("PROPATH".to_string(), "C:\\w,D:/lib".to_string())]
        );
        assert_eq!(plan.wrapper_name, WRAPPER_FILE_NAME);
    }

    /// `_progres.exe` on Windows ignores the `PROPATH` variable: a Windows AVM gets the PROPATH
    /// in an ini file beside the wrapper, named just before the wrapper. A Unix AVM gets none.
    #[test]
    fn a_windows_avm_gets_the_propath_in_an_ini_file_beside_the_wrapper() {
        let mut arguments = launch();
        arguments.wrapper_avm_path = Some("C:/w/oxabl_debug_wrapper.p".into());
        arguments.propath = vec!["C:\\w".into(), "D:/lib".into()];
        let plan = plan(&arguments).unwrap();
        let at = plan.argv.len() - 6;
        assert_eq!(
            plan.argv[at - 4..at],
            [
                "-basekey",
                "INI",
                "-ininame",
                "C:/w/oxabl_debug_wrapper.p.ini"
            ]
        );
        assert_eq!(plan.argv[at], "-p");
        let ini = plan.propath_ini.as_ref().expect("an ini file");
        assert_eq!(
            ini.file,
            Path::new(HOST_DIR).join("oxabl_debug_wrapper.p.ini")
        );
        assert_eq!(
            ini.text,
            "[Startup]\r\nPROPATH=C:\\w,D:/lib\r\n[WinChar Startup]\r\nPROPATH=C:\\w,D:/lib\r\n"
        );
        // The variable stays, for a command that passes it on.
        assert_eq!(
            plan.env,
            [("PROPATH".to_string(), "C:\\w,D:/lib".to_string())]
        );

        let unix = super::plan(&launch()).unwrap();
        assert!(unix.propath_ini.is_none());
        assert!(
            !unix.argv.iter().any(|word| word == "-ininame"),
            "{:?}",
            unix.argv
        );
        arguments.propath.clear();
        let empty = super::plan(&arguments).unwrap();
        assert!(empty.propath_ini.is_none());
        assert!(!empty.argv.iter().any(|word| word == "-ininame"));
    }

    #[test]
    fn the_ini_file_is_written_beside_the_wrapper_and_goes_with_it() {
        let directory = scratch("ini");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        let ini = directory.join("oxabl_debug_wrapper.p.ini");
        let mut arguments = launch();
        arguments.command = quick_command();
        arguments.cwd = None;
        arguments.wrapper_path = Some(wrapper.to_string_lossy().into_owned());
        arguments.wrapper_avm_path = Some("C:/w/oxabl_debug_wrapper.p".into());
        let plan = plan(&arguments).unwrap();
        let text = plan.propath_ini.as_ref().expect("an ini file").text.clone();
        let (sender, _receiver) = std::sync::mpsc::sync_channel(8);
        let (mut process, _stdin) = spawn(&plan, Encoding::Utf8, &sender).unwrap();
        assert_eq!(std::fs::read_to_string(&ini).unwrap(), text);
        process.remove_wrapper();
        assert!(!ini.exists());

        // An old ini file of this adapter is replaced; any other file is left, and the launch
        // is refused.
        std::fs::write(
            &ini,
            "[Startup]\r\nPROPATH=old\r\n[WinChar Startup]\r\nPROPATH=old\r\n",
        )
        .unwrap();
        let (mut process, _stdin) = spawn(&plan, Encoding::Utf8, &sender).unwrap();
        assert_eq!(std::fs::read_to_string(&ini).unwrap(), text);
        process.remove_wrapper();
        std::fs::write(&ini, "not ours").unwrap();
        assert!(spawn(&plan, Encoding::Utf8, &sender).is_err());
        assert_eq!(std::fs::read_to_string(&ini).unwrap(), "not ours");
        assert!(!wrapper.exists(), "nothing is written for a refused launch");

        // A person's own ini file that starts like ours and holds more is left as it is.
        let own = "[Startup]\r\nPROPATH=old\r\n[WinChar Startup]\r\nPROPATH=old\r\n";
        for foreign in [
            format!("{own}DLC=C:/dlc\r\n"),
            "[Startup]\r\nPROPATH=old\r\nDLC=C:/dlc\r\n".to_string(),
            "[Startup]\r\nPROPATH=old\r\n[WinChar Startup]\r\nPROPATH=other\r\n".to_string(),
            "[Startup]\r\nPROPATH=old\r\n".to_string(),
            "[Startup]\r\nPROPATH=old".to_string(),
        ] {
            std::fs::write(&ini, &foreign).unwrap();
            let error = spawn(&plan, Encoding::Utf8, &sender).unwrap_err();
            assert!(error.to_string().contains("not a PROPATH ini"), "{error}");
            assert_eq!(std::fs::read_to_string(&ini).unwrap(), foreign);
            assert!(!wrapper.exists(), "nothing is written for a refused launch");
        }
        // The same file in the exact form is ours and is replaced.
        std::fs::write(&ini, own).unwrap();
        let (mut process, _stdin) = spawn(&plan, Encoding::Utf8, &sender).unwrap();
        assert_eq!(std::fs::read_to_string(&ini).unwrap(), text);
        process.remove_wrapper();
        assert!(!ini.exists());
        std::fs::remove_dir(&directory).unwrap();
    }

    /// Two sessions that name one `wrapperPath` race on its files. A session that starts must
    /// find its own PROPATH in the ini file for as long as it runs, or be refused.
    #[test]
    fn two_launches_of_one_wrapper_path_never_share_an_ini_file() {
        const LAUNCHES: usize = 1500;
        let directory = scratch("ini-race");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        let ini = directory.join("oxabl_debug_wrapper.p.ini");
        let (started, wrong) = (AtomicU32::new(0), AtomicU32::new(0));
        thread::scope(|scope| {
            for session in 0..2 {
                let (wrapper, ini, started, wrong) = (&wrapper, &ini, &started, &wrong);
                scope.spawn(move || {
                    let mut arguments = launch();
                    arguments.command = quick_command();
                    arguments.cwd = None;
                    arguments.wrapper_path = Some(wrapper.to_string_lossy().into_owned());
                    arguments.wrapper_avm_path = Some("C:/w/oxabl_debug_wrapper.p".into());
                    arguments.propath = vec![format!("C:/session{session}")];
                    let plan = plan(&arguments).unwrap();
                    let own = plan.propath_ini.as_ref().expect("an ini file").text.clone();
                    let (sender, _receiver) = std::sync::mpsc::sync_channel(8);
                    for _ in 0..LAUNCHES {
                        let Ok((mut process, _stdin)) = spawn(&plan, Encoding::Utf8, &sender)
                        else {
                            continue;
                        };
                        started.fetch_add(1, Ordering::Relaxed);
                        if std::fs::read_to_string(ini).ok().as_deref() != Some(own.as_str()) {
                            wrong.fetch_add(1, Ordering::Relaxed);
                        }
                        process.remove_wrapper();
                    }
                });
            }
        });
        assert!(started.load(Ordering::Relaxed) > 20, "the race did not run");
        assert_eq!(
            wrong.load(Ordering::Relaxed),
            0,
            "a session ran with another ini file"
        );
        std::fs::remove_dir_all(&directory).unwrap();
    }

    #[cfg(windows)]
    #[test]
    fn a_wrapper_path_on_windows_needs_a_drive() {
        let mut arguments = launch();
        arguments.wrapper_path = Some("\\w\\oxabl_debug_wrapper.p".into());
        assert!(plan(&arguments).unwrap_err().contains("absolute"));
        arguments.wrapper_path = Some("C:\\w\\oxabl_debug_wrapper.p".into());
        assert!(plan(&arguments).is_ok());
    }

    #[cfg(windows)]
    #[test]
    fn the_wrapper_directory_is_private_and_unique_on_windows() {
        let mut arguments = launch();
        arguments.wrapper_path = None;
        arguments.wrapper_avm_path = None;
        let first = plan(&arguments).unwrap();
        let second = plan(&arguments).unwrap();
        let directory = first.wrapper_dir_made.clone().unwrap();
        assert_ne!(first.wrapper_file, second.wrapper_file);
        assert!(oxabl_sys::security::is_private_dir_owned_by_current_user(&directory).unwrap());
        first.discard();
        second.discard();
        assert!(!directory.exists());
    }

    fn argv(text: &[&str]) -> Vec<String> {
        text.iter().map(|word| (*word).to_string()).collect()
    }

    #[test]
    fn a_docker_exec_command_gets_a_kill_inside_the_container() {
        let command = argv(&[
            "docker", "exec", "-i", "-w", "/w", "box", "_progres", "-b", "-p", "x.p",
        ]);
        assert_eq!(
            default_terminate_command(&command),
            Some(argv(&["docker", "exec", "box", "kill", "-KILL", "{pid}"]))
        );
        // The user of the exec is the user of the kill, and `-u` takes the next argument.
        let command = argv(&[
            "docker", "exec", "-u", "app", "-e", "A=1", "box", "_progres",
        ]);
        assert_eq!(
            default_terminate_command(&command),
            Some(argv(&[
                "docker", "exec", "-u", "app", "box", "kill", "-KILL", "{pid}"
            ]))
        );
        let command = argv(&["/usr/bin/docker", "exec", "--user=app", "box", "_progres"]);
        assert_eq!(
            default_terminate_command(&command),
            Some(argv(&[
                "/usr/bin/docker",
                "exec",
                "-u",
                "app",
                "box",
                "kill",
                "-KILL",
                "{pid}"
            ]))
        );
    }

    #[test]
    fn any_other_command_gets_no_default_kill() {
        assert_eq!(default_terminate_command(&argv(&["_progres", "-b"])), None);
        assert_eq!(
            default_terminate_command(&argv(&["docker", "run", "box"])),
            None
        );
        assert_eq!(
            default_terminate_command(&argv(&["docker", "exec", "-i"])),
            None
        );
        assert_eq!(default_terminate_command(&[]), None);
    }

    #[test]
    fn the_wrapper_writes_the_marker_that_the_adapter_reads() {
        assert!(WRAPPER_SOURCE.contains(PROCESS_ID_MARKER));
        assert_eq!(process_id_of("oxabl-debug-pid:4242\n"), Some(4242));
        assert_eq!(process_id_of("oxabl-debug-pid:x"), None);
        assert_eq!(process_id_of("Use port 1 for the Debugger"), None);
    }

    #[test]
    fn only_the_first_marker_line_names_the_avm() {
        let mut line = PidLine::default();
        assert!(!line.take("Use port 1 for the Debugger to connect to. (11725)"));
        assert!(line.take("oxabl-debug-pid:4242\n"));
        assert!(
            !line.take("oxabl-debug-pid:7\n"),
            "a later marker line is the program's"
        );
        assert_eq!(line.pid, Some(4242));

        // A wrapper that knows no id writes the marker alone: it is not shown, and a marker line
        // of the program after it names nothing.
        let mut line = PidLine::default();
        assert!(line.take("oxabl-debug-pid:"));
        assert!(!line.take("oxabl-debug-pid:4242"));
        assert_eq!(line.pid, None);
    }

    #[test]
    fn a_piece_is_cut_at_a_line_feed_or_at_the_start_of_a_character() {
        assert_eq!(piece_end(b"ab\ncd", Encoding::Utf8), Some(3));
        assert_eq!(piece_end(b"abcd", Encoding::Utf8), None);
        // A character of two bytes that starts one byte before the limit is not cut.
        let mut text = vec![b'a'; LINE_BYTES_MAX - 1];
        text.extend("é".as_bytes());
        text.extend(b"tail");
        assert_eq!(piece_end(&text, Encoding::Utf8), Some(LINE_BYTES_MAX - 1));
        // In Latin-1 every byte is a character, so the cut stays at the limit.
        assert_eq!(piece_end(&text, Encoding::Latin1), Some(LINE_BYTES_MAX));
    }

    #[test]
    fn output_is_decoded_in_the_encoding_of_the_session() {
        assert_eq!(decode(b"caf\xe9", Encoding::Latin1), "café");
        assert_eq!(decode("café".as_bytes(), Encoding::Utf8), "café");
        assert_eq!(decode(b"caf\xe9", Encoding::Utf8), "caf\u{fffd}");
    }

    fn scratch(name: &str) -> PathBuf {
        let directory = std::env::temp_dir().join(format!(
            "oxabl-dap-test-{name}-{}-{}",
            std::process::id(),
            directory_name()
        ));
        // The product refuses a wrapper directory that others can use, and the temporary
        // directory of a Windows runner is one, so the test makes its own private one.
        oxabl_sys::security::create_private_dir(&directory).unwrap();
        directory
    }

    #[cfg(unix)]
    #[test]
    fn the_wrapper_directory_is_private_and_unique() {
        use std::os::unix::fs::PermissionsExt;
        let mut arguments = launch();
        arguments.wrapper_path = None;
        arguments.wrapper_avm_path = None;
        let first = plan(&arguments).unwrap();
        let second = plan(&arguments).unwrap();
        let directory = first.wrapper_dir_made.clone().unwrap();
        assert_ne!(first.wrapper_file, second.wrapper_file);
        let mode = std::fs::metadata(&directory).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o700);
        first.discard();
        second.discard();
        assert!(!directory.exists());
    }

    #[test]
    fn a_directory_that_someone_else_made_first_is_refused_and_not_reused() {
        let directory = scratch("exists");
        let error = make_private_directory(&directory).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::AlreadyExists);
        std::fs::remove_dir(&directory).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn a_link_at_the_wrapper_path_is_refused_and_its_target_is_left() {
        let directory = scratch("link");
        let victim = directory.join("victim.txt");
        std::fs::write(&victim, WRAPPER_SOURCE).unwrap();
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        std::os::unix::fs::symlink(&victim, &wrapper).unwrap();
        let mut arguments = launch();
        arguments.command = quick_command();
        arguments.cwd = None;
        arguments.wrapper_path = Some(wrapper.to_string_lossy().into_owned());
        let plan = plan(&arguments).unwrap();
        let (sender, _receiver) = std::sync::mpsc::sync_channel(8);
        let error = spawn(&plan, Encoding::Utf8, &sender).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::AlreadyExists);
        assert!(std::fs::symlink_metadata(&wrapper).unwrap().is_symlink());
        assert_eq!(std::fs::read_to_string(&victim).unwrap(), WRAPPER_SOURCE);
        std::fs::remove_file(&wrapper).unwrap();
        std::fs::remove_file(&victim).unwrap();
        std::fs::remove_dir(&directory).unwrap();
    }

    #[test]
    fn an_old_wrapper_is_replaced_and_any_other_file_is_left() {
        let directory = scratch("old");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        std::fs::write(&wrapper, WRAPPER_SOURCE).unwrap();
        let mut arguments = launch();
        arguments.command = quick_command();
        arguments.cwd = None;
        arguments.wrapper_path = Some(wrapper.to_string_lossy().into_owned());
        let plan = plan(&arguments).unwrap();
        let (sender, _receiver) = std::sync::mpsc::sync_channel(8);
        let (mut process, _stdin) = spawn(&plan, Encoding::Utf8, &sender).unwrap();
        process.remove_wrapper();
        assert!(!wrapper.exists());

        std::fs::write(&wrapper, format!("{WRAPPER_SOURCE}more")).unwrap();
        assert!(spawn(&plan, Encoding::Utf8, &sender).is_err());
        assert_eq!(
            std::fs::read_to_string(&wrapper).unwrap(),
            format!("{WRAPPER_SOURCE}more")
        );
        std::fs::remove_file(&wrapper).unwrap();
        std::fs::remove_dir(&directory).unwrap();
    }

    #[test]
    fn a_wrapper_that_another_session_uses_is_not_replaced_and_is_free_when_that_session_ends() {
        let directory = scratch("lock");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        let mut arguments = launch();
        arguments.command = quick_command();
        arguments.cwd = None;
        arguments.wrapper_path = Some(wrapper.to_string_lossy().into_owned());
        let plan = plan(&arguments).unwrap();
        let (sender, _receiver) = std::sync::mpsc::sync_channel(8);
        let (mut first, _stdin) = spawn(&plan, Encoding::Utf8, &sender).unwrap();
        assert!(first.holds_wrapper_lock());

        // The same path for a second session while the first one runs: refused, and the file stays.
        let error = spawn(&plan, Encoding::Utf8, &sender).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::AlreadyExists);
        assert!(
            error.to_string().contains("another debug session"),
            "{error}"
        );
        assert_eq!(std::fs::read_to_string(&wrapper).unwrap(), WRAPPER_SOURCE);

        // When the first one ends, the path is free.
        first.remove_wrapper();
        drop(first);
        let (mut second, _stdin) = spawn(&plan, Encoding::Utf8, &sender).unwrap();
        assert_eq!(std::fs::read_to_string(&wrapper).unwrap(), WRAPPER_SOURCE);
        second.remove_wrapper();
        drop(second);
        std::fs::remove_dir(&directory).unwrap();
    }

    // A session that ends deletes its lock file by name and then closes its handle. A session that
    // opened the file before that gets the lock of a file that no path names: it must not count as
    // held, or a third session could lock a new file at the same path.
    #[cfg(windows)]
    #[test]
    fn a_lock_on_a_file_that_its_holder_deleted_is_not_held() {
        let directory = scratch("lock-replaced");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        let first = hold_wrapper_path(&wrapper).unwrap().unwrap();
        let beside = first.beside.clone();

        // The second session opens the file while the first one still holds it.
        let opened = OpenOptions::new()
            .read(true)
            .write(true)
            .open(&beside)
            .unwrap();
        // The first one ends: the name goes, then the lock.
        drop(first);
        assert!(!beside.exists());

        assert!(matches!(
            lock_named(opened, &beside).unwrap(),
            Attempt::Replaced
        ));

        // A third session that makes the file anew gets it.
        let third = hold_wrapper_path(&wrapper).unwrap().unwrap();
        drop(third);
        std::fs::remove_dir(&directory).unwrap();
    }

    // The lock of a file that another session holds is busy, not replaced.
    #[cfg(windows)]
    #[test]
    fn a_lock_file_that_another_session_holds_is_busy() {
        let directory = scratch("lock-busy");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        let first = hold_wrapper_path(&wrapper).unwrap().unwrap();
        let opened = OpenOptions::new()
            .read(true)
            .write(true)
            .open(&first.beside)
            .unwrap();
        assert!(matches!(
            lock_named(opened, &first.beside).unwrap(),
            Attempt::Busy
        ));
        drop(first);
        std::fs::remove_dir(&directory).unwrap();
    }

    // A name that cannot be opened for a lasting reason gives its own error, not the one of a
    // file that keeps going away.
    #[cfg(windows)]
    #[test]
    fn a_lock_name_that_is_a_directory_gives_the_open_error() {
        let directory = scratch("lock-directory");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        let beside = directory.join("oxabl_debug_wrapper.p.lock");
        std::fs::create_dir(&beside).unwrap();
        let error = hold_wrapper_path(&wrapper).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::PermissionDenied, "{error}");
        assert!(!error.to_string().contains("went away"), "{error}");
        assert!(
            error.to_string().contains(&beside.display().to_string()),
            "{error}"
        );
        std::fs::remove_dir(&beside).unwrap();
        std::fs::remove_dir(&directory).unwrap();
    }

    #[test]
    fn an_old_wrapper_that_no_session_uses_is_replaced_though_it_was_locked_once() {
        // The lock of a session that ended is gone with its descriptor, whatever way it ended: a
        // file with the content of the wrapper and no lock is old.
        let directory = scratch("stale");
        let wrapper = directory.join("oxabl_debug_wrapper.p");
        std::fs::write(&wrapper, WRAPPER_SOURCE).unwrap();
        let mut arguments = launch();
        arguments.command = quick_command();
        arguments.cwd = None;
        arguments.wrapper_path = Some(wrapper.to_string_lossy().into_owned());
        let plan = plan(&arguments).unwrap();
        let (sender, _receiver) = std::sync::mpsc::sync_channel(8);
        let (mut session, _stdin) = spawn(&plan, Encoding::Utf8, &sender).unwrap();
        session.remove_wrapper();
        drop(session);
        std::fs::remove_dir(&directory).unwrap();
    }

    fn local_launch(port: u16) -> LaunchArguments {
        let mut arguments = launch();
        arguments.port = Some(port);
        arguments.host = None;
        arguments
    }

    #[test]
    fn two_plans_that_name_the_same_port_cannot_both_claim_it_and_a_free_port_is_never_given_twice()
    {
        let port = ports::probe_port().unwrap();
        let mut first = plan(&local_launch(port)).unwrap();
        first.claim_named_port().unwrap();
        let mut second = plan(&local_launch(port)).unwrap();
        let error = second.claim_named_port().unwrap_err();
        assert!(error.contains("another debug session"), "{error}");
        first.discard();
        second.discard();

        // Plans with no port claim one each, and they differ while both are held.
        let mut arguments = launch();
        arguments.port = None;
        let claims: Vec<Plan> = (0..8).map(|_| plan(&arguments).unwrap()).collect();
        let mut seen: Vec<u16> = claims.iter().map(|one| one.port).collect();
        seen.sort_unstable();
        seen.dedup();
        assert_eq!(seen.len(), claims.len());
        for claim in &claims {
            claim.discard();
        }
        // The claim of the first plan ends with it: the port can be named again.
        drop(first);
        let mut again = plan(&local_launch(port)).unwrap();
        again.claim_named_port().unwrap();
        again.discard();
    }

    #[test]
    fn a_named_port_that_another_program_listens_on_is_a_warning_and_a_port_of_another_host_is_left_to_the_avm()
     {
        let listener = std::net::TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let taken = listener.local_addr().unwrap().port();
        let mut busy = plan(&local_launch(taken)).unwrap();
        let warning = busy.claim_named_port().unwrap().expect("a warning");
        assert!(warning.contains("Another program listens"), "{warning}");
        assert!(warning.contains(&taken.to_string()), "{warning}");
        // The claim is kept: another session cannot take the port while this one holds it.
        let mut other = plan(&local_launch(taken)).unwrap();
        let error = other.claim_named_port().unwrap_err();
        assert!(error.contains("another debug session"), "{error}");
        other.discard();
        busy.discard();

        // A free port gives no warning. Another program can take a port between
        // the probe and the claim, so one quiet port of several is enough.
        let quiet = (0..8).any(|_| {
            let free = ports::probe_port().unwrap();
            let mut quiet = plan(&local_launch(free)).unwrap();
            let warning = quiet.claim_named_port();
            quiet.discard();
            warning == Ok(None)
        });
        assert!(quiet, "each free port gave a warning");

        // A container: the port is the container's, so nothing is checked or claimed here.
        let mut arguments = local_launch(taken);
        arguments.host = Some("10.1.2.3".into());
        let mut container = plan(&arguments).unwrap();
        assert_eq!(container.claim_named_port().unwrap(), None);
        assert!(container.port_reservation.is_none());
        container.discard();
    }
}
