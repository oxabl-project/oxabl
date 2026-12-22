//! The log of a daemon beside its registration, so that a client can say why the
//! daemon exited when the stderr that got the reason has no reader any more.
//!
//! One file for each root, `<registration name>.log`, in the registration directory
//! and with its checks, mode 0600. The daemon that holds the start lock of the root
//! writes it: a line that names its pid, then its own log lines, its panic messages
//! and, once the reader of its stderr has gone, everything written to stderr (Unix).
//! A client that stops a daemon adds one line, because a signal gives the daemon no
//! chance to. The file stays after the daemon exits.
//!
//! The file holds at most [`CAP`] bytes after each write of this module, and keeps the
//! newer half. Text that reaches it through stderr is trimmed by [`trim`], which the
//! daemon calls on its root watch interval.
//!
//! Every failure here is dropped: a log must not stop or slow the daemon.

use std::fs::{self, OpenOptions};
use std::io::{self, Read, Seek, SeekFrom, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Mutex, OnceLock};

use crate::registry;

/// The most bytes the file holds after a write.
const CAP: u64 = 16 * 1024;
/// The bytes a trim keeps.
const KEEP: usize = 8 * 1024;
/// The most bytes of one entry, so that a message with a long text in it cannot push
/// every other line out.
const ENTRY_MAX: usize = 2 * 1024;
/// The most bytes a reader takes from the end. More than [`CAP`], because the stderr of
/// an aborting process can be far over it before anything trims the file.
const READ_MAX: u64 = 1024 * 1024;
/// The most lines and the most bytes of each that a client repeats.
const TAIL_LINES: usize = 12;
const LINE_MAX: usize = 512;

/// The start of the line that names the daemon whose lines follow it.
const HEADER: &str = "== oxabl daemon pid ";

struct Log {
    path: PathBuf,
    file: fs::File,
}

/// The log of this process, when it is a daemon.
static LOG: OnceLock<Log> = OnceLock::new();
static TRIMMING: Mutex<()> = Mutex::new(());
static STDERR_IS_LOG: AtomicBool = AtomicBool::new(false);

/// Open the log of this daemon for `workspace_root`, and copy its panics there. Call
/// it only while holding the start lock of the root.
pub fn start(workspace_root: &Path) -> io::Result<()> {
    let path = registry::log_path_for(workspace_root)?;
    registry::ensure_registration_dir()?;
    let file = open(&path, OpenOptions::new().append(true).create(true))?;
    if LOG.set(Log { path, file }).is_err() {
        return Ok(());
    }
    append(&format!("{HEADER}{} ==", std::process::id()));
    let previous = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        let thread = std::thread::current();
        let name = thread.name().unwrap_or("<unnamed>");
        record(&format!("oxabl daemon: thread '{name}' {info}"));
        previous(info);
    }));
    Ok(())
}

/// Add `message` to the log, unless stderr is the log and the caller writes it there.
pub(crate) fn record(message: &str) {
    if !STDERR_IS_LOG.load(Ordering::SeqCst) {
        append(message);
    }
}

fn append(message: &str) {
    if let Some(log) = LOG.get() {
        write_entry(&log.file, message);
        trim();
    }
}

/// One write call, so that two writers cannot interleave inside an entry.
fn write_entry(mut file: &fs::File, message: &str) {
    let mut entry = message[..floor_char_boundary(message, ENTRY_MAX)].to_owned();
    entry.push('\n');
    if let Err(error) = file.write_all(entry.as_bytes()) {
        oxabl_common::stderr_line(format_args!("cannot write the log of the daemon: {error}"));
    }
}

fn floor_char_boundary(text: &str, at: usize) -> usize {
    let mut at = at.min(text.len());
    while !text.is_char_boundary(at) {
        at -= 1;
    }
    at
}

/// Make the log the stderr of this process, so that the messages the runtime writes as
/// it aborts are kept. Returns whether it did.
#[cfg(unix)]
pub(crate) fn take_stderr() -> bool {
    let Some(log) = LOG.get() else {
        return false;
    };
    // Set first: an entry that is written twice is better than a write to a dead pipe.
    let taken = rustix::stdio::dup2_stderr(&log.file).is_ok();
    STDERR_IS_LOG.store(taken, Ordering::SeqCst);
    taken
}

/// Cut the log back to its newer part when it is over [`CAP`].
pub(crate) fn trim() {
    if let Some(log) = LOG.get()
        && let Ok(_one_at_a_time) = TRIMMING.try_lock()
        && let Err(error) = trim_file(&log.path)
    {
        write_entry(&log.file, &format!("cannot trim this log: {error}"));
    }
}

fn trim_file(path: &Path) -> io::Result<()> {
    if fs::symlink_metadata(path)?.len() <= CAP {
        return Ok(());
    }
    // A handle of its own: an append handle cannot set the length on Windows.
    let mut file = open(path, OpenOptions::new().read(true).write(true))?;
    let length = file.metadata()?.len();
    file.seek(SeekFrom::Start(length.saturating_sub(READ_MAX)))?;
    let mut bytes = Vec::new();
    (&file).take(READ_MAX).read_to_end(&mut bytes)?;
    let kept = keep_newer(&bytes);
    file.set_len(0)?;
    file.seek(SeekFrom::Start(0))?;
    file.write_all(&kept)
}

/// The last [`KEEP`] bytes of `bytes` from a line start, after the header that named
/// the daemon of their first line.
fn keep_newer(bytes: &[u8]) -> Vec<u8> {
    let from = bytes.len().saturating_sub(KEEP);
    let from = bytes[from..]
        .iter()
        .position(|&byte| byte == b'\n')
        .map_or(from, |newline| from + newline + 1);
    let header = bytes[..from]
        .split(|&byte| byte == b'\n')
        .rfind(|line| line.starts_with(HEADER.as_bytes()));
    let mut kept = header.map_or_else(Vec::new, |line| [line, b"\n"].concat());
    kept.extend_from_slice(&bytes[from..]);
    kept
}

/// Add one line about the daemon of `workspace_root` from another process, when that
/// daemon has a log.
pub(crate) fn note(workspace_root: &Path, message: &str) {
    let Ok(path) = registry::log_path_for(workspace_root) else {
        return;
    };
    if registry::verify_registration_dir_of(&path).is_err() {
        return;
    }
    if let Ok(file) = open(&path, OpenOptions::new().append(true)) {
        write_entry(&file, message);
    }
}

/// The last lines that the daemon `pid` left in the log at `path`; empty when it left
/// none, or the log cannot be read.
pub fn tail(path: &Path, pid: u32) -> Vec<String> {
    let read = || -> io::Result<Vec<u8>> {
        registry::verify_registration_dir_of(path)?;
        let mut file = open(path, OpenOptions::new().read(true))?;
        let length = file.metadata()?.len();
        file.seek(SeekFrom::Start(length.saturating_sub(READ_MAX)))?;
        let mut bytes = Vec::new();
        file.take(READ_MAX).read_to_end(&mut bytes)?;
        Ok(bytes)
    };
    read().map_or_else(|_| Vec::new(), |bytes| lines_of(&bytes, pid))
}

fn lines_of(bytes: &[u8], pid: u32) -> Vec<String> {
    let text = String::from_utf8_lossy(bytes);
    let own = format!("{HEADER}{pid} ==");
    let lines: Vec<&str> = text.lines().collect();
    let Some(at) = lines.iter().rposition(|line| *line == own) else {
        return Vec::new();
    };
    let section: Vec<&str> = lines[at + 1..]
        .iter()
        .take_while(|line| !line.starts_with(HEADER))
        .copied()
        .collect();
    section[section.len().saturating_sub(TAIL_LINES)..]
        .iter()
        .map(|line| line[..floor_char_boundary(line, LINE_MAX)].to_owned())
        .collect()
}

/// Open the log at `path`: a regular file and no link, made for this user alone.
fn open(path: &Path, options: &mut OpenOptions) -> io::Result<fs::File> {
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        let flags = rustix::fs::OFlags::NOFOLLOW | rustix::fs::OFlags::NONBLOCK;
        options.mode(0o600).custom_flags(flags.bits().cast_signed());
    }
    let file = options.open(path)?;
    if !file.metadata()?.is_file() {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            format!("{} is not a regular file", path.display()),
        ));
    }
    Ok(file)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn header(pid: u32) -> String {
        format!("{HEADER}{pid} ==")
    }

    #[test]
    fn a_log_loop_leaves_the_file_bounded_with_its_newest_lines() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("root.log");
        let file = open(&path, OpenOptions::new().append(true).create(true)).unwrap();
        write_entry(&file, &header(7));
        for index in 0..10_000 {
            write_entry(&file, &format!("line {index}"));
            trim_file(&path).unwrap();
            assert!(fs::metadata(&path).unwrap().len() <= CAP);
        }
        let lines = lines_of(&fs::read(&path).unwrap(), 7);
        assert_eq!(lines.last().unwrap(), "line 9999");
    }

    #[test]
    fn a_long_entry_is_cut_at_a_character() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("root.log");
        let file = open(&path, OpenOptions::new().append(true).create(true)).unwrap();
        write_entry(&file, &"é".repeat(ENTRY_MAX));
        let text = fs::read_to_string(&path).unwrap();
        assert!(text.len() <= ENTRY_MAX + 1, "{}", text.len());
    }

    /// Lines written past the module, as the stderr of an abort is, still belong to
    /// their daemon after a trim.
    #[test]
    fn a_trim_keeps_the_header_of_the_lines_it_keeps() {
        let mut bytes = format!("{}\nold\n{}\n", header(1), header(2)).into_bytes();
        bytes.extend("filler\n".repeat(4 * KEEP).bytes());
        bytes.extend(b"the last line\n");
        let kept = keep_newer(&bytes);
        assert!(kept.len() <= KEEP + 64);
        assert_eq!(lines_of(&kept, 2).last().unwrap(), "the last line");
        assert!(lines_of(&kept, 1).is_empty());
    }

    #[test]
    fn each_daemon_reads_its_own_lines() {
        let text = format!("{}\nfirst\n{}\nsecond\n", header(1), header(2));
        assert_eq!(lines_of(text.as_bytes(), 1), ["first"]);
        assert_eq!(lines_of(text.as_bytes(), 2), ["second"]);
        assert!(lines_of(text.as_bytes(), 3).is_empty());
    }

    #[cfg(unix)]
    #[test]
    fn the_file_is_private_and_a_link_is_refused() {
        use std::os::unix::fs::PermissionsExt;

        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("root.log");
        open(&path, OpenOptions::new().append(true).create(true)).unwrap();
        let mode = fs::metadata(&path).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o600);
        let link = dir.path().join("link.log");
        std::os::unix::fs::symlink(&path, &link).unwrap();
        assert!(open(&link, OpenOptions::new().append(true)).is_err());
    }
}
