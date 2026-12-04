//! The named pipe implementation of [`super`].
//!
//! The pipe name is `\\.\pipe\oxabl-<user hash>-<directory hash>-<root hash>` (`oxabl_daemon_protocol::
//! pipe_name_for`), and the pipe is made for the current user only. Every call into the
//! operating system is in `oxabl_sys::pipe`: this module is a thin wrapper that gives
//! the names and the signatures of `unix.rs`, and holds no `unsafe`.
//!
//! A pipe leaves no file behind, so there is nothing to unlink or to clean up after a
//! daemon that died: the name goes with the last handle. The access control is the
//! pipe's own security descriptor, and a client refuses a pipe that another user owns
//! (`oxabl_sys::pipe::PipeStream::connect`).

use std::io::{self, Read, Write};
use std::path::Path;
use std::time::Duration;

use oxabl_sys::pipe::{self, PipeListener, PipeStream};

use super::{Endpoint, ProbeResult};

/// One connection, read and written as bytes.
#[derive(Debug)]
pub struct Stream {
    pipe: PipeStream,
}

/// The name of the pipe, which must be text.
fn pipe_name(endpoint: &Endpoint) -> io::Result<&str> {
    endpoint.as_path().to_str().ok_or_else(|| {
        io::Error::new(
            io::ErrorKind::InvalidInput,
            "the name of a named pipe must be valid UTF-8",
        )
    })
}

impl Stream {
    /// Connect to the daemon at `endpoint`. A busy pipe is waited for up to five seconds.
    pub fn connect(endpoint: &Endpoint) -> io::Result<Self> {
        PipeStream::connect(pipe_name(endpoint)?).map(|pipe| Stream { pipe })
    }

    /// Another handle to the same connection. The framing threads read on one handle and
    /// write on another.
    pub fn try_clone(&self) -> io::Result<Self> {
        Ok(Stream {
            pipe: self.pipe.clone(),
        })
    }

    /// How long a read waits before it fails with `TimedOut`; `None` waits for ever. A
    /// zero duration is an error.
    pub fn set_read_timeout(&self, timeout: Option<Duration>) -> io::Result<()> {
        self.pipe.set_read_timeout(timeout)
    }

    /// How long a write waits, as [`Stream::set_read_timeout`].
    pub fn set_write_timeout(&self, timeout: Option<Duration>) -> io::Result<()> {
        self.pipe.set_write_timeout(timeout)
    }

    /// Close both directions of the connection, for every handle of it. A read that waits
    /// on any clone returns, which is how a teardown wakes a blocked reader.
    pub fn shutdown_both(&self) -> io::Result<()> {
        self.pipe.shutdown_both()
    }

    /// The pid of the process at the other end.
    pub fn peer_pid(&self) -> Option<u32> {
        self.pipe.peer_pid()
    }
}

impl Read for Stream {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        self.pipe.read(buffer)
    }
}

impl Write for Stream {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.pipe.write(bytes)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.pipe.flush()
    }
}

/// A bound pipe that accepts clients.
#[derive(Debug)]
pub struct Listener {
    pipe: PipeListener,
}

impl Listener {
    /// Make the first instance of the pipe of `endpoint`, for this user only.
    ///
    /// It fails with `AddrInUse` when an instance of the name exists, whoever made it:
    /// the first instance is the one that cannot be squatted.
    pub fn bind(endpoint: &Endpoint) -> io::Result<Self> {
        PipeListener::bind(pipe_name(endpoint)?).map(|pipe| Listener { pipe })
    }

    /// Wait at most `timeout` for a client.
    ///
    /// `Ok(Some(stream))` is a client. `Ok(None)` means no client now, and the caller looks
    /// at its stop flag and its idle timeout before it asks again. `Err` is a failed
    /// accept: the caller should not spin on it.
    pub fn accept_timeout(&self, timeout: Duration) -> io::Result<Option<Stream>> {
        Ok(self
            .pipe
            .accept_timeout(timeout)?
            .map(|pipe| Stream { pipe }))
    }
}

/// A pipe has no file, so there is nothing to remove. The name goes with the last handle.
pub fn unlink(_endpoint: &Endpoint) {}

/// Ask the endpoint itself whether a daemon is behind it.
///
/// The connection is dropped at once. It reaches the daemon as a client that connects and
/// leaves. A pipe that another user owns is `Undecided`, and never `Gone`.
pub fn probe(endpoint: &Endpoint) -> ProbeResult {
    let Ok(name) = pipe_name(endpoint) else {
        // Nothing could have bound a name that is not text.
        return ProbeResult::Gone;
    };
    match pipe::probe(name) {
        pipe::ProbeResult::Alive { pid } => ProbeResult::Alive { pid },
        pipe::ProbeResult::Saturated => ProbeResult::Saturated,
        pipe::ProbeResult::Gone => ProbeResult::Gone,
        pipe::ProbeResult::Undecided(error) => ProbeResult::Undecided(error),
    }
}

/// A pipe leaves no stale file: the name is gone when its daemon is. Nothing to remove.
pub fn remove_stale(_parent_dir: &Path, _endpoint: &Endpoint) -> io::Result<()> {
    Ok(())
}

/// Whether `advertised`, the pipe a registration names, is the pipe of this user for
/// `expected_root`.
///
/// A registration that names another pipe is a planted one, and connecting to it would
/// hand a local attacker the buffers this client is about to send. The name is derived
/// from the user's SID, the registration directory and the canonical root, so the
/// one name that passes is the one this user's daemon for this root binds. Windows compares pipe names without regard
/// to the case of ASCII letters, so this does too. `expected_root` must be canonical.
pub fn validate_endpoint_location(
    registration_dir: &Path,
    advertised: &Path,
    expected_root: &Path,
) -> bool {
    let Ok(user) = oxabl_sys::security::current_user_sid() else {
        // The user is unknown, so no name can be shown to be theirs.
        return false;
    };
    let expected = oxabl_daemon_protocol::pipe_name_for(&user, registration_dir, expected_root);
    advertised
        .to_str()
        .is_some_and(|name| name.eq_ignore_ascii_case(&expected))
}
