//! The transport between a client and the daemon, behind one platform-neutral API.
//!
//! Everything that depends on the kind of channel is in this module: the address
//! ([`Endpoint`]), the byte stream ([`Stream`]), the bound listener ([`Listener`]), the
//! liveness probe ([`probe`]), the cleanup of a dead daemon's address ([`remove_stale`],
//! [`unlink`]) and the rule for where an advertised address may be
//! ([`validate_endpoint_location`]). Callers (the accept loop, the registry, the language
//! server proxy and the MCP server) name nothing of a socket, a poll or a pipe.
//!
//! The implementation is `unix.rs`, a Unix domain socket in the 0700 registration
//! directory, or `windows.rs`, a named pipe that only the current user can open (the
//! pipe calls are in `oxabl_sys::pipe`, so this crate has no `unsafe`). Both provide the
//! same names, and no caller changes. What each name must keep true:
//!
//! - [`Stream`] is a `Read + Write` byte stream. `try_clone` gives a handle to the same
//!   connection, because the framing threads of `transport` read on one handle and write on
//!   another. `shutdown_both` makes a read that waits on any clone return.
//! - [`Listener::accept_timeout`] waits at most `timeout` for a client and then returns, so
//!   the accept loop checks its stop flag and its idle timeout between waits. It never
//!   waits on a stop flag itself.
//! - [`probe`] never blocks on a listener that is busy, and gives the five answers of
//!   [`ProbeResult`] and no other. A probe that could not be made is `Undecided`, never
//!   `Gone`: `Gone` starts a second daemon.
//! - [`remove_stale`] removes only the address of a daemon that is gone, and nothing else.

use std::fmt;
use std::path::{Path, PathBuf};

#[cfg(unix)]
mod unix;

#[cfg(unix)]
pub use unix::{Listener, Stream, probe, remove_stale, unlink, validate_endpoint_location};

#[cfg(windows)]
mod windows;

#[cfg(windows)]
pub use windows::{Listener, Stream, probe, remove_stale, unlink, validate_endpoint_location};

/// Where a daemon listens.
///
/// A Unix socket path, or on Windows the name of a pipe (`\\.\pipe\oxabl-...`). The
/// registration stores it as the text `socket_path`, so an endpoint is made from a path
/// at each place that reads a registration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Endpoint {
    path: PathBuf,
}

impl Endpoint {
    /// The endpoint at `path`.
    pub fn from_path(path: &Path) -> Self {
        Endpoint {
            path: path.to_path_buf(),
        }
    }

    /// The address as a path.
    pub fn as_path(&self) -> &Path {
        &self.path
    }

    /// The address as text for a message.
    pub fn display(&self) -> impl fmt::Display + '_ {
        self.path.display()
    }
}

/// What a connection attempt to an endpoint said about its owner.
#[derive(Debug)]
pub enum ProbeResult {
    /// The connection was accepted, or queued for a listener that exists. Carries the
    /// listener's pid where the system reports it.
    Alive { pid: Option<u32> },
    /// A live listener that could not take it now.
    Saturated,
    /// There is nothing at the address.
    Gone,
    /// The address is there and nobody is listening on it.
    Unanswered,
    /// The attempt failed for a reason about this process, not about the owner. The error
    /// is kept because the caller has to name a descriptor limit as a descriptor limit.
    Undecided(std::io::Error),
}
