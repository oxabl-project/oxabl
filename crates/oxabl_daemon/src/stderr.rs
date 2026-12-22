//! The daemon's stderr after the reader of it has gone.
//!
//! A daemon outlives the client that started it, and its stderr is that client's
//! (often a pipe to an editor). When the reader of that pipe closes, a write fails
//! with `EPIPE`, and `eprintln!` panics on a failed write: a log line in a shared
//! path would then end the session of every other client. [`watch`] starts a thread
//! that waits until the reader has gone (`POLLERR` or `POLLHUP` on stderr) and then
//! points stderr at the log of the daemon ([`crate::exit_log`]), or at `/dev/null`
//! when it has none, so later writes cannot fail.
//!
//! [`log`] also writes each line to that log, so that a client of the daemon can
//! read it. On Windows the log gets those lines and the panics, and stderr goes to
//! `NUL`.
//!
//! Until then, stderr stays the original descriptor and every write is synchronous,
//! so the last message of a daemon that aborts (a stack overflow, a failed
//! allocation) reaches the reader. Two limits remain:
//!
//! * A write in the short time between the reader's close and the watcher's switch
//!   can still fail. The daemon's own log lines ignore a failed write for that reason.
//! * A reader that is alive and does not read blocks a write when the pipe is full,
//!   as it does for any process.
//!
//! # Windows
//!
//! Nothing can wait for the reader of a pipe to go, as `poll` does on Unix, so
//! [`watch`] starts no thread. A write that fails because the reader has gone
//! (`ERROR_BROKEN_PIPE`, `ERROR_NO_DATA`) points stderr at `NUL`
//! (`oxabl_sys::console::redirect_stderr_to_null`), and every write after it
//! succeeds. [`log`] does this for the daemon's own log lines. Until a write fails,
//! stderr stays the original handle, so the last message of a daemon that aborts
//! reaches an editor that still reads. The cost is the same short window as on Unix:
//! the line that finds the pipe closed is lost.

use std::io;
#[cfg(unix)]
use std::os::fd::{AsFd, OwnedFd};

/// Write one line to stderr. A failed write is dropped: it can only mean that the
/// reader has gone, and a log line must not end a thread for that.
pub fn log(message: &str) {
    use std::io::Write;
    crate::exit_log::record(message);
    if let Err(error) = writeln!(io::stderr(), "{message}") {
        reader_failed(&error);
    }
}

/// Tell the stderr of the daemon that a write of it failed with `error`. On Windows a
/// write that failed because the reader has gone points stderr at `NUL` (once), so no
/// later write fails. Returns whether it did. On Unix the watcher thread
/// ([`watch`]) does that, and this does nothing.
pub fn reader_failed(error: &io::Error) -> bool {
    #[cfg(windows)]
    {
        use std::sync::atomic::{AtomicBool, Ordering};
        static REDIRECTED: AtomicBool = AtomicBool::new(false);
        if !reader_has_gone(error) || REDIRECTED.swap(true, Ordering::SeqCst) {
            return false;
        }
        if oxabl_sys::console::redirect_stderr_to_null().is_err() {
            // The next failed write tries again.
            REDIRECTED.store(false, Ordering::SeqCst);
            return false;
        }
        true
    }
    #[cfg(not(windows))]
    {
        let _ = error;
        false
    }
}

/// Whether a failed write to a pipe says that nobody reads the other end: the broken
/// pipe error `109` (`ERROR_BROKEN_PIPE`), `232` (`ERROR_NO_DATA`, a pipe that is
/// closing) and `233` (`ERROR_PIPE_NOT_CONNECTED`) on Windows, and the kind that the
/// standard library gives them.
#[cfg(any(windows, test))]
fn reader_has_gone(error: &io::Error) -> bool {
    const ERROR_BROKEN_PIPE: i32 = 109;
    const ERROR_NO_DATA: i32 = 232;
    const ERROR_PIPE_NOT_CONNECTED: i32 = 233;
    error.kind() == io::ErrorKind::BrokenPipe
        || matches!(
            error.raw_os_error(),
            Some(ERROR_BROKEN_PIPE | ERROR_NO_DATA | ERROR_PIPE_NOT_CONNECTED)
        )
}

/// Windows has no wait for the reader to go (see the module): a failed write is what
/// shows it, and [`reader_failed`] reacts to that.
#[cfg(windows)]
pub fn watch() -> io::Result<()> {
    Ok(())
}

/// Start the watcher thread of stderr. An error means stderr is not watched.
#[cfg(unix)]
pub fn watch() -> io::Result<()> {
    let original = io::stderr().as_fd().try_clone_to_owned()?;
    std::thread::Builder::new()
        .name("oxabl-stderr".to_string())
        .spawn(move || {
            if reader_gone(&original) {
                // The log of the daemon takes over, when it has one. `/dev/null` is
                // opened only now, so the watcher holds no other descriptor while
                // it waits.
                if !crate::exit_log::take_stderr()
                    && let Ok(null) = std::fs::File::open("/dev/null")
                {
                    let _ = rustix::stdio::dup2_stderr(&null);
                }
            }
        })?;
    Ok(())
}

/// Wait until `fd` reports that its reader has gone. `false` when the wait fails or
/// the descriptor is not valid.
#[cfg(unix)]
fn reader_gone(fd: &OwnedFd) -> bool {
    use rustix::event::{PollFd, PollFlags, poll};
    loop {
        // No events are asked for: `POLLERR`, `POLLHUP` and `POLLNVAL` are always
        // reported, and a regular file or `/dev/null` reports none of them.
        let mut fds = [PollFd::new(fd, PollFlags::empty())];
        match poll(&mut fds, None) {
            Ok(_) => {
                let revents = fds[0].revents();
                if revents.contains(PollFlags::NVAL) {
                    return false;
                }
                if revents.intersects(PollFlags::ERR | PollFlags::HUP) {
                    return true;
                }
            }
            Err(rustix::io::Errno::INTR) => {}
            Err(_) => return false,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_broken_pipe_says_the_reader_has_gone() {
        assert!(reader_has_gone(&io::ErrorKind::BrokenPipe.into()));
        for code in [109, 232, 233] {
            assert!(
                reader_has_gone(&io::Error::from_raw_os_error(code)),
                "{code}"
            );
        }
    }

    /// A full disk, a refused write and an interrupted one say nothing about the
    /// reader: redirecting stderr for them would lose a log line that could still go.
    #[test]
    fn other_errors_do_not() {
        for error in [
            io::Error::from(io::ErrorKind::PermissionDenied),
            io::Error::from(io::ErrorKind::Interrupted),
            io::Error::other("the disk is full"),
            io::Error::from_raw_os_error(5),
        ] {
            assert!(!reader_has_gone(&error), "{error}");
        }
    }
}
