//! The oxabl session core: one salsa instance per workspace root, serving several
//! clients at once.
//!
//! # Why this crate exists
//!
//! Two clients on one workspace used to mean two indexes. An editor's language
//! client held a salsa instance and its memoized facts; a second client on the same
//! tree would parse all of it again and hold all of it again. The purpose here is
//! resource sharing — one cache instead of one per client — not a value layer. The
//! daemon gates nothing: it withholds nothing from the editor that it serves to any
//! other client.
//!
//! # Where it sits
//!
//! Above the shared run, and it is the **only** crate that may know about salsa.
//! `oxabl_index` and `oxabl_pipeline` are forbidden a salsa edge, because the
//! umbrella re-exports the pipeline unconditionally and the browser bundle builds
//! through the umbrella. So incremental recomputation and cancellation live here,
//! and every question they answer is still the shared pipeline's.
//!
//! # What lives here
//!
//! - [`db`] — the salsa substrate: one input per open buffer, one per workspace file
//!   a lookup has reached, the two-phase expansion and diagnostics queries, and the
//!   `WorkspaceIndex` implementation that memoizes the shared seam per file.
//! - [`session`] — one [`Session`] per workspace root, held in a
//!   map, plus the four disciplines that decide whether a completed background
//!   computation is worth publishing. Those disciplines are the load-bearing part:
//!   two copies of them would drift, and drifting means publishing a stale answer.
//! - [`dispatch`] — one table for every method served, so an LSP method and an
//!   `oxabl/*` method register the same way and share one panic-containment wrapper.
//! - [`server`] — the message loop, transport-agnostic so a second transport is a
//!   second caller rather than a second loop.
//! - [`tools`] — the questions of a coding agent about ABL code (`oxabl/tools` and
//!   `oxabl/tool`), shared by the MCP server and any other client that offers them.
//! - [`transport`] — the reader and writer threads of one connection; the reader
//!   never waits on the consumer, so neither direction waits on the other.
//!
//! # Cancellation is not failure
//!
//! `salsa::Cancelled` travels as a panic payload in this workspace. A guard around
//! a query would turn a cancelled recompute into a reported error and freeze a
//! client on stale results, so the queries carry their own
//! `salsa::Cancelled::catch` and the panic guards sit strictly outside it. A
//! cancelled request re-arms; a genuine panic fails one request and is never
//! retried.

// The daemon's stderr can be a file on a full disk, where `eprintln!` panics.
#![cfg_attr(not(test), deny(clippy::print_stderr))]

pub mod completion;
pub mod db;
pub mod dispatch;
pub mod exit_log;
pub mod handshake;
pub mod hierarchy;
pub mod idle;
pub mod invariants;
pub mod ipc;
pub mod listener;
pub mod marker;
pub mod methods;
mod pass;
pub mod references;
pub mod registry;
pub mod relations;
pub mod rename;
#[cfg(unix)]
pub mod root_watch;
pub mod schema_tree;
// Windows holds no handle to the root, and compares file ids (see the module).
#[cfg(windows)]
#[path = "root_watch_windows.rs"]
pub mod root_watch;
// The Windows rules of the root watch, built on Unix in test builds so that their
// tests run there too (`oxabl_sys::file_facts_at` gives the device and inode).
#[cfg(all(unix, test))]
#[path = "root_watch_windows.rs"]
pub mod root_watch_by_id;
pub mod server;
pub mod session;
pub mod stderr;
mod subtypes;
pub mod tools;
pub mod transaction_blocks;
pub mod transport;
pub mod usage;
mod watched;
pub mod what_if;

pub use dispatch::{ClientContext, Dispatch, MethodError, MethodResult};
pub use handshake::{default_dispatch, register_handshake};
pub use idle::{Activity, Busy, DEFAULT_IDLE_TIMEOUT, IDLE_TIMEOUT_VARIABLE, parse_idle_timeout};
pub use listener::{Listener, Stopper, connection_over, forwarding_connection_over};
pub use methods::register_methods;
pub use pass::store::{IndexStore, flush_index_store, set_index_store};
pub use registry::{
    DaemonState, Discovery, daemon_state, discover, process_is_alive, register,
    registration_path_for, socket_path_for, stop_daemon, unregister,
};
pub use schema_tree::register_schema_tree;
pub use server::{serve, serve_stdio, serve_with_first};
pub use session::{
    Analysis, CompletedWork, Disposition, Session, SessionHost, Sessions, analyze_guarded,
    canonical_path, canonical_root, dispose,
};

/// This crate's version.
pub const DAEMON_VERSION: &str = env!("CARGO_PKG_VERSION");

static BUILD_VERSION: std::sync::OnceLock<&'static str> = std::sync::OnceLock::new();

/// Name the build of the running binary, before any daemon or client starts.
///
/// A daemon also runs the code of the crates above this one (the language server,
/// the binary), so the identity a registration carries is the binary's version.
/// The first call wins.
pub fn set_build_version(version: &'static str) {
    let _ = BUILD_VERSION.set(version);
}

/// The build a daemon registers and a client compares: the version given to
/// [`set_build_version`], or this crate's name and version when none was given.
/// The fallback is not a binary version, so no client orders it against one.
pub fn build_version() -> &'static str {
    BUILD_VERSION
        .get()
        .copied()
        .unwrap_or(concat!("oxabl_daemon ", env!("CARGO_PKG_VERSION")))
}

/// Who built the running executable: a hash of its bytes and when it was written.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BuildIdentity {
    /// Sixteen hex digits of a BLAKE3 hash of the executable, or empty when it could
    /// not be read.
    pub id: String,
    /// When the executable was written, in milliseconds since the Unix epoch, or 0.
    pub modified_ms: u64,
}

/// The identity of the executable this process runs, read once.
///
/// A version number does not tell two development builds apart, so a daemon
/// registers this and a client compares it with its own. The bytes come from the
/// running executable itself (`/proc/self/exe` on Linux), not from the path it had
/// at start, so a binary replaced on disk after start does not change the answer.
pub fn build_identity() -> &'static BuildIdentity {
    static IDENTITY: std::sync::OnceLock<BuildIdentity> = std::sync::OnceLock::new();
    IDENTITY.get_or_init(|| {
        read_build_identity().unwrap_or(BuildIdentity {
            id: String::new(),
            modified_ms: 0,
        })
    })
}

fn read_build_identity() -> std::io::Result<BuildIdentity> {
    use std::io::Read;
    let mut file = if cfg!(target_os = "linux") {
        std::fs::File::open("/proc/self/exe")?
    } else {
        std::fs::File::open(std::env::current_exe()?)?
    };
    let modified_ms = file
        .metadata()?
        .modified()?
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |since| u64::try_from(since.as_millis()).unwrap_or(0));
    let mut hasher = blake3::Hasher::new();
    let mut buffer = vec![0u8; 1 << 20];
    loop {
        let read = file.read(&mut buffer)?;
        if read == 0 {
            break;
        }
        hasher.update(&buffer[..read]);
    }
    let hash = hasher.finalize();
    Ok(BuildIdentity {
        id: hash.to_hex()[..16].to_string(),
        modified_ms,
    })
}

/// Whether the executable of process `pid` was replaced or removed on disk after it
/// started.
///
/// Linux says so itself: `/proc/<pid>/exe` ends in ` (deleted)`. On Windows the
/// process image has a path (`oxabl_sys::process::process_image`), and the answer is
/// `true` when no file is at that path any more. Elsewhere the answer is `false`, and the
/// registered identity is the only evidence.
///
/// Windows cannot delete or overwrite a running executable, but it can rename it. An
/// update renames the executable of a running daemon aside, and the image path then
/// follows the rename or not, as the system decides: this function reports the first
/// case only. In the second the new file at the old path has another modification
/// time than the daemon registered, which `older_than_this_build` of the language
/// server compares. A path comparison with the executable of the client would make
/// two installs of one build replace the daemon of each other in turn, so it is not
/// made.
pub fn executable_replaced(pid: u32) -> bool {
    #[cfg(target_os = "linux")]
    {
        use std::os::unix::ffi::OsStrExt;
        std::fs::read_link(format!("/proc/{pid}/exe"))
            .is_ok_and(|target| target.as_os_str().as_bytes().ends_with(b" (deleted)"))
    }
    #[cfg(windows)]
    {
        oxabl_sys::process::process_image(pid).is_some_and(|image| path_is_missing(&image))
    }
    #[cfg(not(any(target_os = "linux", windows)))]
    {
        let _ = pid;
        false
    }
}

/// Whether nothing is at `path`. Any other answer (a file, or an error that is not
/// "not found") is `false`: a failed look never proves a replacement.
#[cfg(any(windows, test))]
fn path_is_missing(path: &std::path::Path) -> bool {
    std::fs::metadata(path).is_err_and(|error| error.kind() == std::io::ErrorKind::NotFound)
}

/// Whether process `pid` has ended: it is gone, or it exited and its parent has not
/// collected it yet (a zombie on Linux). Where the system cannot tell a running
/// process from an ended one that is not collected, only "gone" counts as ended.
///
/// A client that started a daemon and a daemon that closed a connection use this: a
/// zombie answers `kill` and `OpenProcess` like a live process, and it is not one.
pub fn process_has_ended(pid: u32) -> bool {
    match oxabl_sys::process::wait_process_exited(pid) {
        Some(ended) => ended,
        None => !registry::process_is_alive(pid),
    }
}

#[cfg(test)]
mod build_identity_tests {
    #[test]
    fn the_running_executable_has_an_identity() {
        let identity = super::build_identity();
        assert_eq!(identity.id.len(), 16);
        assert!(identity.id.bytes().all(|byte| byte.is_ascii_hexdigit()));
        assert_ne!(identity.modified_ms, 0);
    }
}

#[cfg(test)]
mod process_tests {
    #[test]
    fn this_process_has_not_ended() {
        assert!(!super::process_has_ended(std::process::id()));
    }

    #[cfg(any(target_os = "linux", windows))]
    #[test]
    fn a_child_that_exited_has_ended_before_it_is_collected() {
        let mut child = std::process::Command::new(std::env::current_exe().unwrap())
            .arg("--list")
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .spawn()
            .unwrap();
        let pid = child.id();
        // `wait` is not called: on Linux the child is a zombie until it is.
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(20);
        while !super::process_has_ended(pid) {
            assert!(
                std::time::Instant::now() < deadline,
                "the child did not end"
            );
            std::thread::sleep(std::time::Duration::from_millis(20));
        }
        child.wait().unwrap();
        assert!(super::process_has_ended(pid));
    }

    #[test]
    fn a_path_with_no_file_is_missing_and_a_file_is_not() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("oxabl.exe");
        assert!(super::path_is_missing(&file));
        std::fs::write(&file, b"x").unwrap();
        assert!(!super::path_is_missing(&file));
        std::fs::remove_file(&file).unwrap();
        assert!(super::path_is_missing(&file));
    }
}

/// For the fuzz target `index_store`: decode `bytes` as the facts of the workspace index store
/// and encode what they give. The outer `None` says that they do not decode, the inner one that
/// the facts cannot be written again.
#[doc(hidden)]
pub fn reencode_index_store(bytes: &[u8]) -> Option<Option<Vec<u8>>> {
    pass::codec::reencode(bytes)
}
