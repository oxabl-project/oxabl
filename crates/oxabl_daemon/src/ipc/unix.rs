//! The Unix domain socket implementation of [`super`].
//!
//! No port to allocate, and filesystem permissions do the access control: the socket is
//! bound inside the 0700 registration directory and set to 0600, so it is reachable only by
//! the uid that owns it. See `registry` for why the directory rather than the file mode is
//! the load-bearing half.

use std::fs;
use std::io::{self, Read, Write};
use std::net::Shutdown;
use std::os::fd::{AsFd, OwnedFd};
use std::os::unix::fs::PermissionsExt;
use std::os::unix::net::{UnixListener, UnixStream};
use std::path::Path;
use std::time::Duration;

use rustix::io::Errno;

use super::{Endpoint, ProbeResult};

/// One connection, read and written as bytes.
#[derive(Debug)]
pub struct Stream {
    socket: UnixStream,
}

impl Stream {
    /// Connect to the daemon at `endpoint`, waiting as long as a blocking connect waits.
    pub fn connect(endpoint: &Endpoint) -> io::Result<Self> {
        UnixStream::connect(endpoint.as_path()).map(|socket| Stream { socket })
    }

    /// Another handle to the same connection. The framing threads read on one handle and
    /// write on another.
    pub fn try_clone(&self) -> io::Result<Self> {
        self.socket.try_clone().map(|socket| Stream { socket })
    }

    /// How long a read waits before it fails with `WouldBlock` or `TimedOut`; `None` waits
    /// for ever. A zero duration is an error.
    pub fn set_read_timeout(&self, timeout: Option<Duration>) -> io::Result<()> {
        self.socket.set_read_timeout(timeout)
    }

    /// How long a write waits, as [`Stream::set_read_timeout`].
    pub fn set_write_timeout(&self, timeout: Option<Duration>) -> io::Result<()> {
        self.socket.set_write_timeout(timeout)
    }

    /// Close both directions of the connection, for every handle of it. A read that waits
    /// on any clone returns, which is how a teardown wakes a blocked reader.
    pub fn shutdown_both(&self) -> io::Result<()> {
        self.socket.shutdown(Shutdown::Both)
    }

    /// The pid of the process at the other end, where the system reports it (Linux).
    pub fn peer_pid(&self) -> Option<u32> {
        peer_pid_of(&self.socket)
    }
}

impl Read for Stream {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        self.socket.read(buffer)
    }
}

impl Write for Stream {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.socket.write(bytes)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.socket.flush()
    }
}

/// The pid of the peer of a connected socket.
#[cfg(target_os = "linux")]
fn peer_pid_of(socket: &impl AsFd) -> Option<u32> {
    let credentials = rustix::net::sockopt::socket_peercred(socket).ok()?;
    u32::try_from(credentials.pid.as_raw_pid()).ok()
}

/// No portable call names the peer, so there is no pid to compare.
#[cfg(not(target_os = "linux"))]
fn peer_pid_of(_socket: &impl AsFd) -> Option<u32> {
    None
}

/// A bound socket that accepts clients.
#[derive(Debug)]
pub struct Listener {
    socket: UnixListener,
}

impl Listener {
    /// Bind `endpoint` and make it reachable by this user only.
    ///
    /// The socket file takes the ambient umask at `bind`, and on Linux the connect
    /// permission is its write bit, so the 0600 set here is the control that still holds
    /// if the directory's mode is ever loosened from outside. The file of a bound listener stays
    /// until the caller calls [`unlink`].
    pub fn bind(endpoint: &Endpoint) -> io::Result<Self> {
        let socket = UnixListener::bind(endpoint.as_path())?;
        // Best effort: the directory is the access control and this is the second layer.
        fs::set_permissions(endpoint.as_path(), fs::Permissions::from_mode(0o600)).ok();
        // `accept_timeout` is a poll followed by a non-blocking accept. The bind made the
        // file, so a failure here removes it: no guard owns it yet.
        if let Err(error) = socket.set_nonblocking(true) {
            unlink(endpoint);
            return Err(error);
        }
        Ok(Listener { socket })
    }

    /// Wait at most `timeout` for a client.
    ///
    /// `Ok(Some(stream))` is a client. `Ok(None)` means no client now, and the caller looks
    /// at its stop flag and its idle timeout before it asks again. It also covers a client
    /// that could not be made ready, which is dropped and so reads as a disconnect. `Err`
    /// is a failed accept: `Interrupted` is a retry, and anything else is a fault of this
    /// listener that the caller should not spin on.
    pub fn accept_timeout(&self, timeout: Duration) -> io::Result<Option<Stream>> {
        match self.socket.accept() {
            // A socket that a non-blocking listener accepts can inherit the mode.
            Ok((socket, _)) => match socket.set_nonblocking(false) {
                Ok(()) => Ok(Some(Stream { socket })),
                Err(_) => Ok(None),
            },
            // Nothing to accept yet. The wait ends after `timeout` whether or not a client
            // came, so a stop is seen even when its throwaway connection cannot reach a
            // socket file that was removed.
            Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                wait_readable(&self.socket, timeout);
                Ok(None)
            }
            Err(error) => Err(error),
        }
    }
}

/// Block until `socket` has a client to accept, or until `timeout`.
fn wait_readable(socket: &UnixListener, timeout: Duration) {
    use rustix::event::{PollFd, PollFlags, Timespec, poll};
    let timeout = Timespec {
        tv_sec: timeout.as_secs() as _,
        tv_nsec: timeout.subsec_nanos() as _,
    };
    let mut fds = [PollFd::new(socket, PollFlags::IN)];
    // An interrupted or failed wait only makes the loop look again.
    poll(&mut fds, Some(&timeout)).ok();
}

/// Remove the file of a socket this process bound, when its listener ends. A file that is
/// already gone is not an error worth a report.
pub fn unlink(endpoint: &Endpoint) {
    fs::remove_file(endpoint.as_path()).ok();
}

/// Ask the endpoint itself whether a daemon is behind it.
///
/// Non-blocking, and that is the whole reason this is not [`Stream::connect`]: a listener
/// whose backlog is full makes a blocking connect wait, so the probe that exists to avoid
/// stalling a client would stall it. Non-blocking turns that case into `EAGAIN`, which is a
/// *statement about the server*: alive and busy.
///
/// The connection is dropped immediately. It reaches the daemon as a real accepted client
/// that disconnects at once, which is why the accept loop reaps finished client threads on
/// every pass.
pub fn probe(endpoint: &Endpoint) -> ProbeResult {
    let Ok(address) = rustix::net::SocketAddrUnix::new(endpoint.as_path()) else {
        // Too long for `sun_path`, or holding a NUL. Nothing could have bound it.
        return ProbeResult::Gone;
    };
    let socket = match rustix::net::socket_with(
        rustix::net::AddressFamily::UNIX,
        rustix::net::SocketType::STREAM,
        rustix::net::SocketFlags::CLOEXEC | rustix::net::SocketFlags::NONBLOCK,
        None,
    ) {
        Ok(socket) => socket,
        // We could not even make a socket, which says nothing about the daemon, and in
        // particular says nothing about whether anything exists at the path.
        Err(errno) => return ProbeResult::Undecided(io::Error::from(errno)),
    };
    match rustix::net::connect(&socket, &address) {
        Ok(()) => ProbeResult::Alive {
            pid: peer_pid_of(&socket),
        },
        Err(errno) => classify_connect_failure(errno),
    }
}

/// Read a failed connect as a statement about the owner of the socket.
///
/// The arms are the whole correctness of the probe, so they are separate from the syscall
/// and named one by one.
fn classify_connect_failure(errno: Errno) -> ProbeResult {
    match errno {
        // Nothing at the path at all.
        Errno::NOENT => ProbeResult::Gone,
        // The one arm that means "stale artifact": the file exists, and the kernel has no
        // listener to hand the connection to.
        Errno::CONNREFUSED => ProbeResult::Unanswered,
        // `EAGAIN` (`EWOULDBLOCK` is the same value) is a full accept queue and
        // `ETIMEDOUT` is a server too slow to answer: both are live servers. `EINPROGRESS`
        // means the connection is being set up, which needs a listener to be set up with,
        // and `EINTR` left it in progress too.
        Errno::AGAIN | Errno::TIMEDOUT | Errno::INPROGRESS | Errno::INTR => ProbeResult::Saturated,
        // Everything else (`EACCES`, `EMFILE`, `ENOMEM`) is about this process. Reported as
        // undecided, never as absent: absent is what starts a rival daemon, and a
        // descriptor limit is no reason to do that.
        _ => ProbeResult::Undecided(io::Error::from(errno)),
    }
}

/// Remove a socket file whose owner is gone, and refuse to remove anything else.
///
/// Cleanup is a delete, which makes it the operation worth steering, so the unlink is
/// fenced four ways: the endpoint must sit directly inside `parent_dir`, `parent_dir` must
/// be a directory this user owns with mode 0700 (checked on the descriptor that is used,
/// opened without following a symlink), the entry is looked up **relative to that
/// descriptor** rather than by path again, and it must be a socket: not a file, not a
/// directory, and not a symlink to somebody's data.
///
/// The caller verifies the path *above* `parent_dir` (the registry walks it without
/// following a symlink below its owned components); this function owns the checks that
/// make the delete itself safe.
///
/// A path that is already gone is success: the goal is "no stale socket remains".
pub fn remove_stale(parent_dir: &Path, endpoint: &Endpoint) -> io::Result<()> {
    let socket_path = endpoint.as_path();
    let name = match (socket_path.parent(), socket_path.file_name()) {
        (Some(parent), Some(name)) if parent == parent_dir => name,
        _ => {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                format!(
                    "refusing to remove {}: only a socket directly inside {} is the \
                     daemon's to clean up.",
                    socket_path.display(),
                    parent_dir.display()
                ),
            ));
        }
    };
    let parent = open_private_dir(parent_dir)?;

    let stat = match rustix::fs::statat(&parent, name, rustix::fs::AtFlags::SYMLINK_NOFOLLOW) {
        Ok(stat) => stat,
        Err(Errno::NOENT) => return Ok(()),
        Err(errno) => return Err(refuse(socket_path, "it could not be inspected", errno)),
    };
    if rustix::fs::FileType::from_raw_mode(stat.st_mode) != rustix::fs::FileType::Socket {
        return Err(io::Error::new(
            io::ErrorKind::InvalidInput,
            format!(
                "refusing to remove {}: it is not a socket, and the daemon only \
                 cleans up a socket left by a daemon that died. Move it aside.",
                socket_path.display()
            ),
        ));
    }
    rustix::fs::unlinkat(&parent, name, rustix::fs::AtFlags::empty())
        .map_err(|errno| refuse(socket_path, "it could not be removed", errno))
}

/// Open `path` as a directory without following a symlink at its last component, and
/// require that it is this user's and exactly 0700.
///
/// The same rule the registry applies to its directory leaf, applied here to the
/// descriptor that the delete uses, so the delete never depends on a path that was
/// verified earlier and could have been swapped since.
fn open_private_dir(path: &Path) -> io::Result<OwnedFd> {
    use rustix::fs::{Mode, OFlags};
    let directory = rustix::fs::open(
        path,
        OFlags::RDONLY | OFlags::DIRECTORY | OFlags::NOFOLLOW | OFlags::CLOEXEC | OFlags::NONBLOCK,
        Mode::empty(),
    )
    .map_err(|errno| refuse(path, "it could not be opened as a directory", errno))?;
    let stat = rustix::fs::fstat(&directory)
        .map_err(|errno| refuse(path, "it could not be inspected", errno))?;
    let mode = stat.st_mode & 0o777;
    let uid = rustix::process::getuid().as_raw();
    if stat.st_uid != uid || mode != 0o700 {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            format!(
                "refusing to use {}: it has mode {mode:04o} owned by uid {}, and the \
                 daemon requires mode 0700 owned by this user (uid {uid}).",
                path.display(),
                stat.st_uid
            ),
        ));
    }
    Ok(directory)
}

/// Whether `advertised`, the address a registration names, is one this client may connect
/// to: directly inside `registration_dir`, the verified directory.
///
/// A registration that names a socket somewhere else is a planted one, and connecting to
/// it would hand a local attacker the buffers this client is about to send. The address
/// does not depend on the workspace root on this platform, so `expected_root` is unused.
pub fn validate_endpoint_location(
    registration_dir: &Path,
    advertised: &Path,
    _expected_root: &Path,
) -> bool {
    advertised.parent() == Some(registration_dir)
}

/// Refusal with the path named, the reason given, and the underlying errno kept so the
/// kind survives for a caller that matches on it.
fn refuse(path: &Path, why: &str, errno: Errno) -> io::Error {
    let source = io::Error::from(errno);
    io::Error::new(
        source.kind(),
        format!("refusing to use {}: {why} ({source})", path.display()),
    )
}
