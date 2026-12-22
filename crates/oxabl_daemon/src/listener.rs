//! The local listener (a Unix socket, or a named pipe on Windows) and its own accept loop
//! (KTD17, KTD18).
//!
//! # Why the daemon owns the loop
//!
//! The transport crate's `Connection::listen` binds and accepts **exactly once**,
//! and its socket transport is crate-private and TCP-only. What *is* public is what
//! matters: `Message::read`, `Message::write`, and `Connection`'s `sender` and
//! `receiver` fields. So the daemon keeps the LSP framing and the request ids and
//! owns the listener, one reader/writer thread pair per accepted client.
//!
//! # Why a local endpoint
//!
//! No port to allocate, and the operating system does the access control. The kind of
//! endpoint, and every call that depends on it, is in [`crate::ipc`]: this loop names no
//! socket. See `registry` for why the registration directory is the load-bearing half.
//!
//! # One client's slowness is one client's slowness
//!
//! A thread per client, and the session lock is held only to write or to clone a
//! snapshot — never across a query. A handler that respects that leaves every other
//! client free; one that queries under the lock serialises the daemon, which is why
//! the rule is stated on [`SessionHost`] rather than left to habit.

use std::io;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::thread;
use std::time::Duration;

use crossbeam_channel::bounded;
use lsp_server::Connection;

use crate::dispatch::Dispatch;
use crate::idle::Activity;
use crate::ipc::{self, Endpoint};
use crate::registry;
use crate::root_watch::{self, RootState, RootWatch};
use crate::server;
use crate::session::SessionHost;
use crate::transport;

/// The test-hold and test-panic site just before a starting daemon registers.
pub const READY_SITE: &str = "daemon.ready";

/// One routed client service behind the shared listener.
pub type ConnectionService = dyn Fn(&Connection, &SessionHost) + Send + Sync;

/// A bound listener for one workspace root, with its registration written.
pub struct Listener {
    listener: ipc::Listener,
    endpoint: Endpoint,
    workspace_root: PathBuf,
    /// Set when the loop should stop accepting, so a test — or a shutdown request —
    /// can end the loop without killing the process.
    stopping: Arc<AtomicBool>,
    /// How long the accept loop runs with no client and no background work before it
    /// ends. `None` runs until stopped.
    idle_timeout: Option<Duration>,
    /// Exclusive ownership of this root, held for exactly as long as the listener.
    ///
    /// Releasing it is what lets the next daemon start, and the kernel does that for
    /// us if this process is killed. An `Option` only so `Drop` can remove its file
    /// before the release.
    lock: Option<registry::RootLock>,
    /// The registration file of this daemon. A named pipe is not a file beside it, so the
    /// path is kept from the start, while the root is still on disk, and removed on drop.
    #[cfg(windows)]
    registration: PathBuf,
    /// The event that ends this daemon: `oxabl_daemon::stop_daemon` of a client opens it
    /// by name and signals it. It exists from before the registration, so a client that
    /// finds the registration finds the event too.
    #[cfg(windows)]
    stop_event: Arc<oxabl_sys::named_event::NamedEvent>,
}

/// The name of the event that stops the daemon with process id `pid`
/// (`registry::stop_daemon` opens the same name).
#[cfg(windows)]
pub fn stop_event_name(pid: u32) -> String {
    format!("Local\\oxabl-daemon-stop-{pid}")
}

impl Listener {
    /// Bind the socket for `workspace_root` and register this process as its daemon.
    ///
    /// A leftover socket file is removed first, but **only after the socket itself
    /// says nobody is listening on it**: a socket whose owner is alive belongs to that
    /// daemon, and unlinking it would leave the running daemon unreachable while this
    /// one served a second index over the same workspace — exactly the duplication
    /// the daemon exists to prevent. So a socket that answers is refused rather than
    /// stolen, and the check is made *after* the lock is held, because the lock is
    /// what stops a rival from binding between the probe and the bind.
    pub fn bind(workspace_root: impl AsRef<Path>) -> io::Result<Self> {
        let workspace_root = workspace_root.as_ref().to_path_buf();

        // The lock, before anything observable is touched. `discover` alone is a
        // check without a claim: two daemons could both see `Absent`, both unlink
        // the socket path, and — because unlinking makes `EADDRINUSE` impossible —
        // both bind. One would then be orphaned, and on exit its unconditional
        // cleanup would delete the winner's registration and socket, leaving a live
        // daemon nothing could reach and a client that starts a third.
        //
        // Holding the lock for the listener's lifetime makes the rest of this
        // function safe: no rival can be between the unlink and the bind.
        // A lock this call could not *open* is a different failure from a lock
        // somebody holds, and `acquire_root_lock` keeps them apart: only the second
        // is `Ok(None)`. So the refusal below is never printed over a transient lock
        // failure — that one propagates with its own cause.
        let Some(lock) = registry::acquire_root_lock(&workspace_root)? else {
            // The lock says somebody holds the root. It does not say they are serving
            // yet, and the two are different sentences: a refusal that claims a daemon
            // already serves the workspace sends its reader looking for a daemon that
            // may still be binding. So the state is probed and reported as observed.
            let refusal = match registry::daemon_state(&workspace_root) {
                registry::DaemonState::Running(existing)
                | registry::DaemonState::Saturated(existing)
                | registry::DaemonState::Undecided(existing) => format!(
                    "a daemon (pid {}) already serves {}",
                    existing.pid,
                    workspace_root.display()
                ),
                registry::DaemonState::Starting(existing) => format!(
                    "a daemon (pid {}) is starting for {} and holds the start lock. \
                     Wait for it rather than starting a second one.",
                    existing.pid,
                    workspace_root.display()
                ),
                // The registration is there and could not be read, which is a fault of
                // its own and not evidence about the holder. Reported as it was found,
                // because the cause the reader needs is the one the read path named.
                registry::DaemonState::Unreadable(reason) => format!(
                    "another process holds the start lock for {}, and its registration \
                     could not be read: {reason}. Fix that cause and start again.",
                    workspace_root.display()
                ),
                // The holder has the lock and has registered nothing readable yet, so
                // there is no pid to name and claiming one would be a guess.
                registry::DaemonState::Crashed(_) | registry::DaemonState::Absent => format!(
                    "another process holds the start lock {} for {} and has not \
                     registered a daemon yet. Wait for it: the lock is released when \
                     the process that holds it exits. Never remove the lock file while \
                     that process runs.",
                    // Only a sentence is at stake here: `acquire_root_lock` resolved
                    // this same path a moment ago to open the lock it just found held,
                    // so the error arm is unreachable — and a refusal must not be
                    // replaced by a second, unrelated failure over a message.
                    registry::lock_path_for(&workspace_root)
                        .map(|path| path.display().to_string())
                        .unwrap_or_else(|error| error.to_string()),
                    workspace_root.display(),
                ),
            };
            return Err(io::Error::new(
                io::ErrorKind::AddrInUse,
                StartLockHeld(refusal),
            ));
        };

        let socket_path = registry::socket_path_for(&workspace_root)?;
        // The naming rule budgets for `sun_path`, so a failure here means the
        // registration directory itself is too long — which no name can rescue.
        // Reported with the limit and the path, rather than as a bare
        // `ENAMETOOLONG` from `bind` with neither.
        oxabl_daemon_protocol::check_socket_path_fits(&socket_path)
            .map_err(|error| io::Error::new(io::ErrorKind::InvalidInput, error))?;
        // A 0700 directory is the access control, and it is the race-free half:
        // the socket is unreachable from the moment it exists, because nobody else
        // can traverse into the directory to reach it.
        registry::ensure_registration_dir()?;
        // The lock is ours, and it is still not a licence to unlink: between a
        // client's probe and its lock another process can take the lock, bind, start
        // serving and release nothing — and a socket bound by anything that skipped
        // the lock answers too. Unlinking one that answers would leave a live server
        // unreachable, so the socket is probed once more and a live one is refused.
        //
        // Three answers, not two. A probe that could not be *made* used to be folded in
        // with a probe that answered, so a low descriptor limit refused the start with
        // "something is already listening on this path" for a path that may not exist —
        // sending its reader to hunt for a daemon over an `EMFILE`. The generosity is
        // kept (nothing is unlinked when the answer is unknown); only the sentence
        // changes.
        match registry::socket_owner(&socket_path) {
            registry::SocketOwner::Answering => {
                return Err(io::Error::new(
                    io::ErrorKind::AddrInUse,
                    format!(
                        "something is already listening on {}, although no daemon holds \
                         the start lock for {}. Refusing to unlink a socket that \
                         answers: stop whatever owns it first.",
                        socket_path.display(),
                        workspace_root.display()
                    ),
                ));
            }
            registry::SocketOwner::Unprobeable(cause) => {
                return Err(io::Error::new(
                    cause.kind(),
                    format!(
                        "the socket {} could not be probed ({cause}), so the daemon for \
                         {} will not start: it is leaving that path alone rather than \
                         unlinking a socket that may still be serving. Clear the cause \
                         — a descriptor limit is the usual one — and start again.",
                        socket_path.display(),
                        workspace_root.display()
                    ),
                ));
            }
            // Nothing answers it, so the previous owner is gone and its socket file is
            // debris. Removed through the checked path, which refuses to unlink
            // anything that is not a socket sitting in the verified registration
            // directory.
            registry::SocketOwner::Debris => registry::remove_stale_socket(&socket_path)?,
        }
        // The `Listener` is built the moment the socket file exists, before any step
        // that can still fail — because `Drop for Listener` is what unlinks it. When
        // the registration below was written first and the guard second, an early
        // return from a failing `register` left a bound socket nothing owned: the next
        // start found a socket that answers no connection, and the daemon refuses to
        // unlink a socket rather than steal a live one, so the failure was sticky and
        // the fix was a manual `rm`. Now the `?` on the last step drops the guard,
        // which removes the socket, releases the lock and clears a stale registration.
        let endpoint = Endpoint::from_path(&socket_path);
        #[cfg(windows)]
        let registration = registry::registration_path_for(&workspace_root)?;
        // A name that exists was made by another process, so it is not ours: the pid is
        // ours alone, and a daemon that cannot take its own event does not start.
        #[cfg(windows)]
        let stop_event = Arc::new(oxabl_sys::named_event::NamedEvent::create(
            &stop_event_name(std::process::id()),
        )?);
        let listener = Listener {
            listener: ipc::Listener::bind(&endpoint)?,
            endpoint,
            workspace_root,
            stopping: Arc::new(AtomicBool::new(false)),
            idle_timeout: None,
            lock: Some(lock),
            #[cfg(windows)]
            registration,
            #[cfg(windows)]
            stop_event,
        };
        // Test builds only: a root whose path names the site makes the start slow, or
        // ends it, at the moment before the daemon becomes ready.
        let root_text = listener.workspace_root().to_string_lossy();
        oxabl_common::hold_if_injected(READY_SITE, &root_text);
        oxabl_common::panic_if_injected(READY_SITE, &root_text);
        registry::register(
            listener.workspace_root(),
            listener.socket_path(),
            std::process::id(),
        )?;
        // After the registration, so that an older client finds one of the two.
        crate::marker::release(listener.workspace_root());

        Ok(listener)
    }

    pub fn socket_path(&self) -> &Path {
        self.endpoint.as_path()
    }

    pub fn workspace_root(&self) -> &Path {
        &self.workspace_root
    }

    /// End the accept loop once no client has been connected and no background work
    /// has run for `timeout`; `None` serves until stopped. See [`crate::idle`].
    pub fn set_idle_timeout(&mut self, timeout: Option<Duration>) {
        self.idle_timeout = timeout;
    }

    /// A handle that ends the accept loop.
    pub fn stopper(&self) -> Stopper {
        Stopper {
            stopping: Arc::clone(&self.stopping),
            endpoint: self.endpoint.clone(),
        }
    }

    /// Accept clients until stopped, serving each on its own thread.
    ///
    /// `dispatch` and `host` are shared, which is what makes two clients on one
    /// workspace root share one session and one index.
    ///
    /// A client that disconnects mid-request ends its own thread and nothing else: the
    /// send fails, the loop over its receiver ends, and the session it was using stays
    /// exactly as it was for every other client.
    pub fn accept_loop(&self, dispatch: Arc<Dispatch>, host: Arc<SessionHost>) -> io::Result<()> {
        self.accept_loop_with(
            Arc::new(move |connection, host| {
                server::serve(connection, &dispatch, host);
            }),
            host,
        )
    }

    /// Accept clients and pass each complete framed connection to `serve`.
    ///
    /// The umbrella binary uses this hook to route an LSP `initialize` frame to
    /// the editor frontend and an `oxabl/handshake` frame to the query dispatch,
    /// while both routes retain this listener's one-client-per-thread isolation.
    pub fn accept_loop_with(
        &self,
        serve: Arc<ConnectionService>,
        host: Arc<SessionHost>,
    ) -> io::Result<()> {
        // The listener is the only place that knows which root this daemon was
        // started for, and the handshake is the only place that can refuse one. So
        // the root is carried across here, once, before the first client is
        // accepted (R26). A root that will not resolve fails the loop rather than
        // starting one: an unresolvable bound root matches no handshake, so the
        // daemon would hold this root's lock and refuse every client of it.
        host.bind_root(&self.workspace_root)?;
        let activity = Arc::clone(host.activity());
        // The root the host is bound to is the canonical one, so the watch follows
        // the directory and not a link to it.
        let root = host.bound_root().unwrap_or(&self.workspace_root);
        let root_watch = RootWatch::new(root)?;
        // Set when the daemon must end without waiting for its clients: its root is
        // gone, or a client asked it to stop.
        let root_gone = Arc::new(AtomicBool::new(false));
        // Declared before the idle watcher, so a failed spawn of the watcher still
        // ends the thread.
        let _root_thread = RootThread::spawn(
            root_watch,
            Arc::clone(&activity),
            self.stopper(),
            Arc::clone(&root_gone),
        )?;
        #[cfg(windows)]
        let _stop_thread = StopThread::spawn(
            Arc::clone(&self.stop_event),
            self.stopper(),
            Arc::clone(&root_gone),
        )?;
        let watcher = match self.idle_timeout {
            Some(timeout) => {
                let activity = Arc::clone(&activity);
                let stopper = self.stopper();
                Some(
                    thread::Builder::new()
                        .name("oxabl-idle".to_string())
                        .spawn(move || {
                            if activity.wait_until_idle(timeout) {
                                crate::stderr::log(&format!(
                                    "oxabl daemon: no client and no background work for \
                                     {timeout:?}, so this daemon exits"
                                ));
                                stopper.stop();
                            }
                        })?,
                )
            }
            None => None,
        };
        let mut clients = Vec::new();
        let mut reported_spawn_failure = false;
        loop {
            if self.stopping.load(Ordering::SeqCst) {
                break;
            }
            let stream = match self.listener.accept_timeout(root_watch::CHECK_INTERVAL) {
                Ok(Some(stream)) => stream,
                // Nothing to accept. The wait ends after one interval, so a stop is seen
                // even when its throwaway connection cannot reach a socket file that
                // was removed.
                Ok(None) => continue,
                Err(error) if error.kind() == io::ErrorKind::Interrupted => continue,
                // One failed accept is not a reason to stop serving the clients
                // already connected. The pause keeps a lasting failure from spinning.
                Err(_) => {
                    thread::sleep(Duration::from_millis(50));
                    continue;
                }
            };
            // The daemon has decided to exit. The stream closes unread, which its
            // client reads as "no daemon here" and looks again.
            let Some(busy) = activity.admit() else {
                // The wake-up connection of a stop is no client.
                if !self.stopping.load(Ordering::SeqCst) {
                    crate::stderr::log(
                        "oxabl daemon: a client arrived while this daemon was exiting; \
                         it was not served",
                    );
                }
                break;
            };
            // Every liveness probe is a real accepted connection that disconnects at
            // once (see `registry::socket_owner`), and a client poll loop makes
            // one every 20ms. Without this the finished handles accumulate for the
            // daemon's whole life — thousands of them for an editor that polled while
            // starting. The join below still waits for whatever is still serving.
            clients.retain(|client: &thread::JoinHandle<()>| !client.is_finished());
            let serve = Arc::clone(&serve);
            let host = Arc::clone(&host);
            // `thread::spawn` **panics** when the thread cannot be created, and that is
            // reachable here rather than theoretical: every liveness probe is a real
            // accepted connection, so a container `pids.max` is met by a client polling
            // every 20ms. The panic unwound the accept loop, `Drop for Listener` cleared
            // the socket, the registration and the lock, every client then discovered
            // `Absent` and started a daemon, and the new daemon met the same probe
            // traffic — a restart loop out of one thread that could not be made. One
            // client we cannot serve is one client: the stream is dropped, which the
            // peer sees as a disconnect, and the loop keeps serving everybody else.
            // The client's requests parse and analyse on this thread.
            let client = oxabl_common::stack::builder().spawn(move || {
                let _busy = busy;
                let (connection, threads) = connection_over(stream);
                serve(&connection, &host);
                // Dropping the sender lets the writer thread finish.
                drop(connection);
                threads.shutdown();
            });
            match client {
                Ok(client) => clients.push(client),
                Err(error) => {
                    // Once per loop, not once per refused client: the condition lasts as
                    // long as the pressure that caused it, and a line per rejected probe
                    // would be the flood the daemon is already under.
                    if !reported_spawn_failure {
                        reported_spawn_failure = true;
                        crate::stderr::log(&format!(
                            "oxabl daemon: refusing a client on {} because a thread \
                             could not be started ({error}). Still serving the clients \
                             already connected; raise the process or thread limit.",
                            self.endpoint.display()
                        ));
                    }
                }
            }
        }
        activity.end();
        if let Some(watcher) = watcher {
            let _ = watcher.join();
        }
        // Let every client finish in flight rather than cutting responses off. A root
        // that is gone has no client worth waiting for, and a client that asked the
        // daemon to stop is not waited for either: the process ends them.
        if !root_gone.load(Ordering::SeqCst) {
            for client in clients {
                let _ = client.join();
            }
        }
        Ok(())
    }
}

/// The thread that watches the root of a daemon, so that a hung mount blocks it and
/// not the accept loop. Dropping the guard ends the thread at its next wakeup; a thread
/// blocked in a file system call is left to finish alone.
struct RootThread {
    done: Arc<AtomicBool>,
    thread: thread::Thread,
}

impl RootThread {
    fn spawn(
        watch: RootWatch,
        activity: Arc<Activity>,
        stopper: Stopper,
        root_gone: Arc<AtomicBool>,
    ) -> io::Result<RootThread> {
        let done = Arc::new(AtomicBool::new(false));
        let flag = Arc::clone(&done);
        let handle = thread::Builder::new()
            .name("oxabl-root-watch".to_string())
            .spawn(move || {
                let mut reported_replaced = false;
                while !flag.load(Ordering::SeqCst) {
                    thread::park_timeout(root_watch::CHECK_INTERVAL);
                    crate::exit_log::trim();
                    if flag.load(Ordering::SeqCst) {
                        break;
                    }
                    let reason = match watch.check() {
                        RootState::Gone(reason) => reason,
                        // A client is a reason to trust the path less than the open
                        // directory; with none, a restart costs little.
                        RootState::Replaced(reason) if activity.close_if_no_client() => reason,
                        RootState::Replaced(reason) => {
                            if !std::mem::replace(&mut reported_replaced, true) {
                                crate::stderr::log(&format!(
                                    "oxabl daemon: {reason}; the daemon keeps running \
                                     because a client is connected"
                                ));
                            }
                            continue;
                        }
                        RootState::Present => {
                            reported_replaced = false;
                            continue;
                        }
                        RootState::Unknown(_) => continue,
                    };
                    // The check may have blocked past the end of the accept loop.
                    if flag.load(Ordering::SeqCst) {
                        break;
                    }
                    crate::stderr::log(&format!("oxabl daemon: {reason}, so this daemon exits"));
                    root_gone.store(true, Ordering::SeqCst);
                    stopper.stop();
                    break;
                }
            })?;
        Ok(RootThread {
            done,
            thread: handle.thread().clone(),
        })
    }
}

/// The thread that waits for the stop event of the daemon (Windows). A client that
/// stops the daemon signals the event by name, and this thread then ends the accept loop
/// at once: the loop would otherwise see the stop only at its next poll, and the client
/// waits for the exit only for `registry::STOP_GRACE`. The daemon ends without waiting
/// for its clients, as it does when its root is gone.
#[cfg(windows)]
struct StopThread {
    done: Arc<AtomicBool>,
    event: Arc<oxabl_sys::named_event::NamedEvent>,
    thread: Option<thread::JoinHandle<()>>,
}

#[cfg(windows)]
impl StopThread {
    fn spawn(
        event: Arc<oxabl_sys::named_event::NamedEvent>,
        stopper: Stopper,
        abandon_clients: Arc<AtomicBool>,
    ) -> io::Result<StopThread> {
        let done = Arc::new(AtomicBool::new(false));
        let thread = thread::Builder::new()
            .name("oxabl-stop-event".to_string())
            .spawn({
                let (done, event) = (Arc::clone(&done), Arc::clone(&event));
                move || match event.wait(None) {
                    // The guard signals the event itself when the accept loop ended.
                    Ok(true) if done.load(Ordering::SeqCst) => {}
                    Ok(true) => {
                        crate::stderr::log("oxabl daemon: asked to stop, so this daemon exits");
                        abandon_clients.store(true, Ordering::SeqCst);
                        stopper.stop();
                    }
                    Ok(false) => {}
                    Err(error) => crate::stderr::log(&format!(
                        "oxabl daemon: the stop event cannot be waited for ({error}); a \
                         client can still end this daemon with TerminateProcess"
                    )),
                }
            })?;
        Ok(StopThread {
            done,
            event,
            thread: Some(thread),
        })
    }
}

#[cfg(windows)]
impl Drop for StopThread {
    fn drop(&mut self) {
        self.done.store(true, Ordering::SeqCst);
        // The event is ours, and it stays set: nobody waits on it after this.
        let _ = self.event.signal();
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

impl Drop for RootThread {
    fn drop(&mut self) {
        self.done.store(true, Ordering::SeqCst);
        self.thread.unpark();
    }
}

impl Drop for Listener {
    /// Remove the socket and the registration, so a crashed-looking registration is
    /// not left behind by an orderly exit.
    ///
    /// This is also the cleanup for a start that fails *after* the bind: `bind`
    /// constructs the guard as soon as the socket file exists, so a later failure
    /// unwinds through here rather than leaving a socket nobody listens on. Removing a
    /// registration on that path is safe because the lock this guard holds is what
    /// admits one daemon per root — anything registered under it is debris from a
    /// daemon that is already gone.
    ///
    /// The lock file goes last and the lock is released after it, so no other daemon
    /// can register for this root before the registration here is gone.
    fn drop(&mut self) {
        ipc::unlink(&self.endpoint);
        #[cfg(unix)]
        let _ = registry::unregister_beside_socket(self.endpoint.as_path());
        #[cfg(windows)]
        registry::unregister_at(&self.registration).ok();
        if let Some(lock) = self.lock.take() {
            lock.remove();
        }
    }
}

/// The exit status of `oxabl daemon` when another process holds the start lock of its
/// root (`EX_TEMPFAIL`). That holder may be a daemon that is still exiting, so a client
/// that started this daemon may start another; every other failure repeats.
pub const EXIT_START_LOCK_HELD: u8 = 75;

/// The refusal of [`Listener::bind`] when another process holds the start lock.
#[derive(Debug)]
struct StartLockHeld(String);

impl std::fmt::Display for StartLockHeld {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for StartLockHeld {}

/// Whether a [`Listener::bind`] error says another process holds the start lock.
pub fn is_start_lock_held(error: &io::Error) -> bool {
    error
        .get_ref()
        .is_some_and(|inner| inner.is::<StartLockHeld>())
}

/// Ends an accept loop from another thread.
pub struct Stopper {
    stopping: Arc<AtomicBool>,
    endpoint: Endpoint,
}

impl Stopper {
    /// Stop accepting.
    ///
    /// The flag alone is not enough: the accept loop waits for a client, so a
    /// throwaway connection wakes it at once. When that connection cannot reach the
    /// socket (its file was removed with the runtime directory), the loop still sees
    /// the flag within [`root_watch::CHECK_INTERVAL`].
    pub fn stop(&self) {
        self.stopping.store(true, Ordering::SeqCst);
        let _ = ipc::Stream::connect(&self.endpoint);
    }
}

/// Handles for one client's framing threads.
pub struct ClientThreads {
    threads: transport::Threads,
    control: Option<ipc::Stream>,
}

impl ClientThreads {
    /// Whether this side closed the connection because a queue passed the mark; see
    /// [`transport::Threads::over_limit`].
    pub fn over_limit(&self) -> Arc<AtomicBool> {
        self.threads.over_limit()
    }

    /// Wait for the framing threads, so a response is not cut off by an early return.
    pub fn join(self) {
        self.threads.join();
    }

    /// Let the writer write the frames already sent (for a short time at most), then
    /// close both socket directions and wait for the framing threads.
    ///
    /// Dropping the channel pair cannot wake a reader blocked on the socket. The
    /// control clone makes that read return, which lets both peers observe the
    /// disconnect and prevents a teardown deadlock.
    pub fn shutdown(mut self) {
        self.threads.finish();
        if let Some(stream) = self.control.take() {
            let _ = stream.shutdown_both();
        }
        self.join();
    }
}

/// Build a [`Connection`] over `stream`, with its framing threads.
///
/// This is the part the transport crate keeps to itself for TCP. `Message::read` and
/// `Message::write` are public, and `Connection`'s channel fields are public, so the
/// framing is reused rather than reimplemented — only the socket type differs.
/// Neither a read nor a send waits on the other side; see [`transport`].
pub fn connection_over(stream: ipc::Stream) -> (Connection, ClientThreads) {
    connection_with(stream, transport::Inbound::Messages)
}

/// [`connection_over`] for a peer whose frames are only forwarded: each frame it sends
/// comes as [`transport::raw_frame`], with no parse. Send the frames to a connection
/// of the [`transport`] module; they mean nothing to other code.
pub fn forwarding_connection_over(stream: ipc::Stream) -> (Connection, ClientThreads) {
    connection_with(stream, transport::Inbound::Frames)
}

fn connection_with(
    stream: ipc::Stream,
    inbound: transport::Inbound,
) -> (Connection, ClientThreads) {
    let (write_half, control, overflow) =
        match (stream.try_clone(), stream.try_clone(), stream.try_clone()) {
            (Ok(write_half), Ok(control), Ok(overflow)) => (write_half, control, overflow),
            // A stream that cannot be cloned cannot be served. Hand back a connection
            // whose channels are already closed so the caller's loop ends immediately,
            // rather than panicking a thread that is holding no lock.
            _ => return closed_connection(),
        };
    let peer = peer_name(&stream);
    let close: transport::Close = Arc::new(move || {
        let _ = overflow.shutdown_both();
    });
    match transport::spawn(
        stream,
        write_half,
        transport::Framing {
            outbound: transport::Outbound::Queued,
            inbound,
        },
        close,
        peer,
    ) {
        Ok((connection, threads)) => (
            connection,
            ClientThreads {
                threads,
                control: Some(control),
            },
        ),
        Err(_) => closed_connection(),
    }
}

/// The process at the other end of `stream`, for a log line.
fn peer_name(stream: &ipc::Stream) -> String {
    match stream.peer_pid() {
        Some(pid) => format!("the peer with pid {pid}"),
        None => "a peer whose pid is not known".to_string(),
    }
}

/// A connection whose channels are already closed, for the unserveable stream above.
fn closed_connection() -> (Connection, ClientThreads) {
    let (sender, _dead_rx) = bounded(0);
    let (_dead_tx, receiver) = bounded(0);
    (
        Connection { sender, receiver },
        ClientThreads {
            threads: transport::Threads::ended(),
            control: None,
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The accept loop waits for a client, so a stop that only set its flag would be
    /// seen at the next poll. The connection that the stop makes wakes the loop.
    #[test]
    fn a_stop_wakes_the_accept_with_a_connection() {
        let directory = tempfile::tempdir().unwrap();
        #[cfg(unix)]
        let endpoint = Endpoint::from_path(&directory.path().join("s.sock"));
        #[cfg(windows)]
        let endpoint = Endpoint::from_path(Path::new(&format!(
            r"\\.\pipe\oxabl-stop-test-{}-{}",
            std::process::id(),
            directory.path().file_name().unwrap().to_string_lossy()
        )));
        let listener = ipc::Listener::bind(&endpoint).unwrap();
        let stopper = Stopper {
            stopping: Arc::new(AtomicBool::new(false)),
            endpoint,
        };

        stopper.stop();

        assert!(stopper.stopping.load(Ordering::SeqCst));
        assert!(
            listener.accept_timeout(Duration::ZERO).unwrap().is_some(),
            "no connection waits for the accept loop"
        );
    }
}
