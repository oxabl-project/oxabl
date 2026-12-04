//! Named pipes for the daemon's local transport (`docs/design/windows.md`, "The daemon
//! transport"). All the pipe calls of the workspace are here, so the daemon needs no
//! `unsafe`.
//!
//! # Why every handle is overlapped
//!
//! The framing threads of one connection share one handle: a reader thread waits in
//! `read` while a writer thread calls `write`. A synchronous handle serialises the
//! calls of all threads in the kernel, so a read that waits for the peer would block the
//! write of an answer, and both peers could wait for each other. Every handle here is
//! opened with `FILE_FLAG_OVERLAPPED`. Each call has its own `OVERLAPPED` and its own
//! event, so a blocked read and a write run at the same time.
//!
//! # The rule that keeps the memory safe
//!
//! The kernel writes to the `OVERLAPPED` and to the caller's buffer until the call is
//! finished. No function here returns while a call is in flight. A call that times out
//! is cancelled with `CancelIoEx` and then drained with `GetOverlappedResult(.., TRUE)`.
//! The [`Operation`] guard does the same on drop, also when a panic unwinds. A cancel
//! that is the only exit of a wait cannot hang: a cancelled call on a pipe ends at once.
//!
//! # A connection that ends
//!
//! `shutdown_both` sets a flag and cancels every call in flight on the handle. A call
//! that starts later sees the flag. The server does not call `DisconnectNamedPipe`: it
//! discards the data that the client has not read yet, and the writer thread of the
//! daemon has just written the last answers. The handle closes when the last clone is
//! dropped, and the client reads what is left and then sees the end of the stream.

use crate::security::handle_owner_is_current_user;
use crate::win::{PrivateAttributes, owned_or_last_error, wide_text};
use std::fmt;
use std::io::{self, Read, Write};
use std::os::windows::io::{AsRawHandle, HandleOrInvalid, OwnedHandle};
use std::ptr::{null, null_mut};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError};
use std::time::{Duration, Instant};
use windows_sys::Win32::Foundation::{
    ERROR_ACCESS_DENIED, ERROR_BROKEN_PIPE, ERROR_FILE_NOT_FOUND, ERROR_IO_INCOMPLETE,
    ERROR_IO_PENDING, ERROR_NO_DATA, ERROR_NOT_FOUND, ERROR_OPERATION_ABORTED,
    ERROR_PATH_NOT_FOUND, ERROR_PIPE_BUSY, ERROR_PIPE_CONNECTED, ERROR_PIPE_NOT_CONNECTED,
    GENERIC_READ, GENERIC_WRITE, HANDLE, WAIT_OBJECT_0, WAIT_TIMEOUT,
};
use windows_sys::Win32::Storage::FileSystem::{
    CreateFileW, FILE_FLAG_FIRST_PIPE_INSTANCE, FILE_FLAG_OVERLAPPED, OPEN_EXISTING,
    PIPE_ACCESS_DUPLEX, ReadFile, SECURITY_IDENTIFICATION, SECURITY_SQOS_PRESENT, WriteFile,
};
use windows_sys::Win32::System::IO::{CancelIoEx, GetOverlappedResult, OVERLAPPED};
use windows_sys::Win32::System::Pipes::{
    ConnectNamedPipe, CreateNamedPipeW, GetNamedPipeClientProcessId, GetNamedPipeServerProcessId,
    PIPE_READMODE_BYTE, PIPE_REJECT_REMOTE_CLIENTS, PIPE_TYPE_BYTE, PIPE_UNLIMITED_INSTANCES,
    PIPE_WAIT, WaitNamedPipeW,
};
use windows_sys::Win32::System::Threading::{CreateEventW, INFINITE, WaitForSingleObject};

/// The start of the name of every named pipe.
const PIPE_PREFIX: &str = r"\\.\pipe\";
/// The size of the buffer of each direction of an instance.
const BUFFER_BYTES: u32 = 65_536;
/// How long [`PipeStream::connect`] waits for a busy pipe in all.
const CONNECT_BUDGET: Duration = Duration::from_secs(5);
/// How long one `WaitNamedPipeW` waits. A longer wait would hide the budget.
const BUSY_WAIT_STEP: Duration = Duration::from_millis(250);
/// The longest wait in milliseconds that is not `INFINITE`.
const WAIT_MS_MAX: u32 = INFINITE - 1;

const _: () = assert!(BUFFER_BYTES.is_power_of_two());
const _: () = assert!(BUSY_WAIT_STEP.as_millis() < CONNECT_BUDGET.as_millis());

/// What a connection attempt to a pipe said about its owner. The same five answers as
/// the daemon's `ProbeResult` on Unix, except that a pipe has no stale file to find, so
/// there is no `Unanswered`.
#[derive(Debug)]
pub enum ProbeResult {
    /// A server instance accepted the connection. Carries the pid of the process that
    /// made the pipe.
    Alive { pid: Option<u32> },
    /// A server exists and every instance of it is busy.
    Saturated,
    /// No pipe has this name.
    Gone,
    /// The attempt failed for a reason that says nothing about the owner: another user
    /// owns the pipe, or the system refused. The error is kept.
    Undecided(io::Error),
}

/// The number of a Windows error in an `io::Error`, or 0 for an error of another kind.
fn code_of(error: &io::Error) -> u32 {
    error
        .raw_os_error()
        .and_then(|code| u32::try_from(code).ok())
        .unwrap_or(0)
}

fn last_code() -> u32 {
    code_of(&io::Error::last_os_error())
}

/// A wait in milliseconds for a system call. `None` is no limit.
fn wait_ms(timeout: Option<Duration>) -> u32 {
    match timeout {
        None => INFINITE,
        Some(limit) => {
            u32::try_from(limit.as_millis()).map_or(WAIT_MS_MAX, |ms| ms.min(WAIT_MS_MAX))
        }
    }
}

/// Takes ownership of a handle that `CreateNamedPipeW` or `CreateFileW` returned, where
/// `INVALID_HANDLE_VALUE` is failure.
///
/// # Safety
///
/// `handle` is `INVALID_HANDLE_VALUE`, or a handle that nothing else owns or closes.
unsafe fn owned_or_invalid(handle: HANDLE) -> io::Result<OwnedHandle> {
    // SAFETY: the caller states that a valid `handle` is ours alone.
    let candidate = unsafe { HandleOrInvalid::from_raw_handle(handle) };
    OwnedHandle::try_from(candidate).map_err(|_| io::Error::last_os_error())
}

/// What `start` found: the call ended at once, or it runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Started {
    Completed,
    Pending,
}

/// How a call ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Status {
    Done,
    TimedOut,
    Failed(u32),
}

/// A call that ended, and the bytes it moved before it ended. A call that a cancel
/// stopped may have moved some, and those bytes count.
#[derive(Debug, Clone, Copy)]
struct Finished {
    transferred: u32,
    status: Status,
}

/// One overlapped call. It owns the `OVERLAPPED` and its event, and it does not move
/// after `start`: the methods take `&mut self` and nothing returns it by value.
///
/// Dropping it while the call runs cancels the call and waits for the kernel to finish
/// with the `OVERLAPPED`, so the memory that the kernel writes to stays valid.
struct Operation {
    handle: HANDLE,
    overlapped: OVERLAPPED,
    event: OwnedHandle,
    in_flight: bool,
}

impl Operation {
    fn new(handle: HANDLE) -> io::Result<Self> {
        assert!(!handle.is_null());
        // SAFETY: no attributes and no name, so the system makes a new unnamed event
        // (manual reset, not signalled). A non-null result is a handle that only this
        // value closes.
        let event = unsafe { owned_or_last_error(CreateEventW(null(), 1, 0, null())) }?;
        let overlapped = OVERLAPPED {
            hEvent: event.as_raw_handle(),
            ..OVERLAPPED::default()
        };
        Ok(Self {
            handle,
            overlapped,
            event,
            in_flight: false,
        })
    }

    /// Runs `issue` with the pointer of this operation's `OVERLAPPED`. `issue` calls
    /// `ReadFile`, `WriteFile` or `ConnectNamedPipe` and returns its `BOOL`.
    ///
    /// A call that fails at once is the error. `ERROR_IO_PENDING` is not a failure: the
    /// call runs, and [`Operation::finish`] waits for it.
    fn start(&mut self, issue: impl FnOnce(*mut OVERLAPPED) -> i32) -> io::Result<Started> {
        assert!(!self.in_flight);
        let ok = issue(&raw mut self.overlapped);
        if ok != 0 {
            return Ok(Started::Completed);
        }
        let error = io::Error::last_os_error();
        if code_of(&error) == ERROR_IO_PENDING {
            self.in_flight = true;
            return Ok(Started::Pending);
        }
        Err(error)
    }

    /// Asks the kernel to end this call. A call that is already over is not an error.
    fn cancel(&self) {
        // SAFETY: `handle` is open (the caller of `Operation::new` keeps it open for the
        // life of this value) and the `OVERLAPPED` is the one `start` gave the call.
        // `CancelIoEx` only reads them. A failure means that no call needs cancelling
        // (`ERROR_NOT_FOUND`).
        unsafe { CancelIoEx(self.handle, &raw const self.overlapped) };
    }

    /// Reads the result of the call. With `wait` it blocks until the call has ended.
    fn collect(&mut self, wait: bool) -> Finished {
        let mut transferred: u32 = 0;
        // SAFETY: `handle` is open, the `OVERLAPPED` is the one the call used, and
        // `transferred` is a writable `u32`. With `wait` the call blocks until the kernel
        // has finished with the `OVERLAPPED`.
        let ok = unsafe {
            GetOverlappedResult(
                self.handle,
                &raw const self.overlapped,
                &raw mut transferred,
                i32::from(wait),
            )
        };
        let code = if ok == 0 { last_code() } else { 0 };
        if wait || code != ERROR_IO_INCOMPLETE {
            self.in_flight = false;
        }
        let status = if ok != 0 {
            Status::Done
        } else {
            Status::Failed(code)
        };
        Finished {
            transferred,
            status,
        }
    }

    /// Waits for the call to end, at most `timeout`. On a timeout the call is cancelled
    /// and drained before this returns, so no call is in flight afterwards.
    fn finish(&mut self, timeout: Option<Duration>) -> Finished {
        if !self.in_flight {
            return self.collect(false);
        }
        // SAFETY: `event` is an open event that only this value closes.
        let state = unsafe { WaitForSingleObject(self.event.as_raw_handle(), wait_ms(timeout)) };
        if state == WAIT_OBJECT_0 {
            return self.collect(false);
        }
        // A timeout, or a wait that failed. Either way the call still runs, and the
        // kernel still owns the `OVERLAPPED`.
        let wait_error = last_code();
        self.cancel();
        let mut finished = self.collect(true);
        if finished.status == Status::Failed(ERROR_OPERATION_ABORTED) {
            finished.status = if state == WAIT_TIMEOUT {
                Status::TimedOut
            } else {
                Status::Failed(wait_error)
            };
        }
        assert!(!self.in_flight);
        finished
    }
}

impl Drop for Operation {
    fn drop(&mut self) {
        if self.in_flight {
            self.cancel();
            // The result is not wanted. The wait is what keeps the memory valid.
            self.collect(true);
        }
        assert!(!self.in_flight);
    }
}

/// A new instance of the pipe, in the state that waits for a client.
fn create_instance(wide_name: &[u16], first: bool) -> io::Result<OwnedHandle> {
    assert!(wide_name.last() == Some(&0));
    let attributes = PrivateAttributes::new()?;
    let first_flag = if first {
        FILE_FLAG_FIRST_PIPE_INSTANCE
    } else {
        0
    };
    // SAFETY: `wide_name` is a NUL-terminated wide string and `attributes` holds a valid
    // security descriptor; both outlive the call. The other arguments are values. A
    // valid result is a new handle that only this function's caller owns.
    let handle = unsafe {
        owned_or_invalid(CreateNamedPipeW(
            wide_name.as_ptr(),
            PIPE_ACCESS_DUPLEX | FILE_FLAG_OVERLAPPED | first_flag,
            PIPE_TYPE_BYTE | PIPE_READMODE_BYTE | PIPE_WAIT | PIPE_REJECT_REMOTE_CLIENTS,
            PIPE_UNLIMITED_INSTANCES,
            BUFFER_BYTES,
            BUFFER_BYTES,
            0,
            attributes.as_ptr(),
        ))
    };
    handle.map_err(|error| {
        let code = code_of(&error);
        if first && (code == ERROR_ACCESS_DENIED || code == ERROR_PIPE_BUSY) {
            return io::Error::new(
                io::ErrorKind::AddrInUse,
                format!("a named pipe with this name already exists ({error})"),
            );
        }
        error
    })
}

/// A bound pipe name that accepts clients. It always holds one instance that waits for
/// the next client, except for a moment while it makes the next one.
pub struct PipeListener {
    wide_name: Vec<u16>,
    name: String,
    /// The instance that waits for a client, kept across a timeout of
    /// [`PipeListener::accept_timeout`]. `None` only after the system refused to make
    /// the next instance; the next accept makes it again.
    waiting: Mutex<Option<OwnedHandle>>,
}

impl fmt::Debug for PipeListener {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("PipeListener")
            .field("name", &self.name)
            .finish_non_exhaustive()
    }
}

impl PipeListener {
    /// Makes the first instance of the pipe `name`, for this user only.
    ///
    /// # Errors
    ///
    /// `AddrInUse` when an instance of this name exists, whoever made it
    /// (`FILE_FLAG_FIRST_PIPE_INSTANCE`): a pipe that is already there is another
    /// daemon's, or a squatter's. `InvalidInput` for a name that does not start with
    /// `\\.\pipe\`. Otherwise the operating system's error.
    pub fn bind(name: &str) -> io::Result<Self> {
        if !name.starts_with(PIPE_PREFIX) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "a pipe name starts with \\\\.\\pipe\\",
            ));
        }
        let wide_name = wide_text(name)?;
        let first = create_instance(&wide_name, true)?;
        Ok(Self {
            wide_name,
            name: name.to_owned(),
            waiting: Mutex::new(Some(first)),
        })
    }

    /// The name this listener is bound to.
    #[must_use]
    pub fn name(&self) -> &str {
        &self.name
    }

    /// Waits at most `timeout` for a client.
    ///
    /// `Ok(Some(stream))` is a client. `Ok(None)` is a timeout, and the waiting instance
    /// stays for the next call. A client that connected and left before this call is a
    /// stream that reads as the end of the input, as on Unix.
    ///
    /// The instance for the next client is made before this returns, so a client finds a
    /// listening instance. If the system refuses to make it, the client that is already
    /// here is still returned, and the next call makes it again.
    ///
    /// # Errors
    ///
    /// The operating system's error. The caller should not spin on it.
    pub fn accept_timeout(&self, timeout: Duration) -> io::Result<Option<PipeStream>> {
        let mut waiting = self.waiting.lock().unwrap_or_else(PoisonError::into_inner);
        if waiting.is_none() {
            *waiting = Some(create_instance(&self.wide_name, false)?);
        }
        let Some(instance) = waiting.as_ref() else {
            return Err(io::Error::other("no pipe instance to wait on"));
        };
        if !wait_for_client(instance.as_raw_handle(), timeout)? {
            return Ok(None);
        }
        let Some(connected) = waiting.take() else {
            return Err(io::Error::other("no pipe instance to hand out"));
        };
        *waiting = create_instance(&self.wide_name, false).ok();
        Ok(Some(PipeStream::new(connected, true)))
    }
}

/// Waits for a client on one instance. `false` is a timeout, with nothing left in flight.
fn wait_for_client(instance: HANDLE, timeout: Duration) -> io::Result<bool> {
    let mut operation = Operation::new(instance)?;
    // SAFETY: `instance` is an open overlapped pipe instance that the caller keeps open
    // for the whole call, and the `OVERLAPPED` is the operation's own, which outlives
    // the call because `finish` or the drop of the operation drains it.
    let started = operation.start(|overlapped| unsafe { ConnectNamedPipe(instance, overlapped) });
    match started {
        Ok(Started::Completed) => Ok(true),
        Ok(Started::Pending) => {
            let finished = operation.finish(Some(timeout));
            match finished.status {
                Status::Done => Ok(true),
                Status::TimedOut => Ok(false),
                Status::Failed(code) => connected_or(code),
            }
        }
        Err(error) => connected_or(code_of(&error)).map_err(|_| error),
    }
}

/// Reads the error of `ConnectNamedPipe`. A client that is already connected, or one
/// that connected and left, is a client for the caller.
fn connected_or(code: u32) -> io::Result<bool> {
    match code {
        ERROR_PIPE_CONNECTED | ERROR_NO_DATA => Ok(true),
        _ => Err(io::Error::from_raw_os_error(
            i32::try_from(code).unwrap_or(i32::MAX),
        )),
    }
}

/// The state that the clones of a stream share.
struct PipeInner {
    handle: OwnedHandle,
    server: bool,
    shutdown: AtomicBool,
    /// Milliseconds, 0 for no limit.
    read_timeout_ms: AtomicU64,
    write_timeout_ms: AtomicU64,
}

/// One end of a connection. A clone is another handle to the same connection: the
/// framing threads read on one and write on another.
#[derive(Clone)]
pub struct PipeStream {
    inner: Arc<PipeInner>,
}

impl fmt::Debug for PipeStream {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("PipeStream")
            .field("server", &self.inner.server)
            .field("shutdown", &self.inner.shutdown.load(Ordering::SeqCst))
            .finish_non_exhaustive()
    }
}

/// Opens the pipe as a client. The error is the system's; the caller reads the code.
fn open_client(wide_name: &[u16]) -> io::Result<OwnedHandle> {
    assert!(wide_name.last() == Some(&0));
    // SAFETY: `wide_name` is a NUL-terminated wide string that outlives the call, and
    // the other pointers are null. `SECURITY_IDENTIFICATION` lets the server read who
    // this is and never act as this user. A valid result is a new handle that only the
    // caller owns.
    unsafe {
        owned_or_invalid(CreateFileW(
            wide_name.as_ptr(),
            GENERIC_READ | GENERIC_WRITE,
            0,
            null(),
            OPEN_EXISTING,
            FILE_FLAG_OVERLAPPED | SECURITY_SQOS_PRESENT | SECURITY_IDENTIFICATION,
            null_mut(),
        ))
    }
}

/// Refuses a pipe that another user made.
fn require_own_pipe(handle: &OwnedHandle) -> io::Result<()> {
    if handle_owner_is_current_user(handle.as_raw_handle() as isize)? {
        return Ok(());
    }
    Err(io::Error::new(
        io::ErrorKind::PermissionDenied,
        "the named pipe is not owned by the current user",
    ))
}

/// The pid of the process at the other end of a pipe handle.
fn peer_pid_of(handle: HANDLE, server_side: bool) -> Option<u32> {
    let mut pid: u32 = 0;
    // SAFETY: `handle` is an open pipe handle and `pid` is a writable `u32`.
    let ok = unsafe {
        if server_side {
            GetNamedPipeClientProcessId(handle, &raw mut pid)
        } else {
            GetNamedPipeServerProcessId(handle, &raw mut pid)
        }
    };
    (ok != 0 && pid != 0).then_some(pid)
}

impl PipeStream {
    fn new(handle: OwnedHandle, server: bool) -> Self {
        Self {
            inner: Arc::new(PipeInner {
                handle,
                server,
                shutdown: AtomicBool::new(false),
                read_timeout_ms: AtomicU64::new(0),
                write_timeout_ms: AtomicU64::new(0),
            }),
        }
    }

    /// Connects to the pipe `name`, and waits up to five seconds for a busy pipe.
    ///
    /// The server can read who connects and cannot act as this user. The pipe must
    /// belong to the current user: a pipe that another user made first is refused before
    /// a byte is sent.
    ///
    /// # Errors
    ///
    /// `NotFound` when no pipe has the name, `PermissionDenied` for a pipe of another
    /// user, `TimedOut` when the pipe stays busy. Otherwise the operating system's error.
    pub fn connect(name: &str) -> io::Result<Self> {
        let wide_name = wide_text(name)?;
        let deadline = Instant::now() + CONNECT_BUDGET;
        loop {
            let error = match open_client(&wide_name) {
                Ok(handle) => {
                    require_own_pipe(&handle)?;
                    return Ok(Self::new(handle, false));
                }
                Err(error) => error,
            };
            if code_of(&error) != ERROR_PIPE_BUSY {
                return Err(error);
            }
            let left = deadline.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return Err(io::Error::new(
                    io::ErrorKind::TimedOut,
                    "the named pipe stayed busy",
                ));
            }
            // SAFETY: `wide_name` is a NUL-terminated wide string that outlives the call.
            // A failure (the wait ended with no free instance) only makes the loop look
            // again, and the deadline ends it.
            unsafe { WaitNamedPipeW(wide_name.as_ptr(), wait_ms(Some(left.min(BUSY_WAIT_STEP)))) };
        }
    }

    /// How long a read waits before it fails with `TimedOut`; `None` waits for ever.
    ///
    /// # Errors
    ///
    /// `InvalidInput` for a zero duration, as on a socket.
    pub fn set_read_timeout(&self, timeout: Option<Duration>) -> io::Result<()> {
        store_timeout(&self.inner.read_timeout_ms, timeout)
    }

    /// How long a write waits, as [`PipeStream::set_read_timeout`].
    ///
    /// # Errors
    ///
    /// `InvalidInput` for a zero duration.
    pub fn set_write_timeout(&self, timeout: Option<Duration>) -> io::Result<()> {
        store_timeout(&self.inner.write_timeout_ms, timeout)
    }

    /// Ends the connection for every clone: a read or a write that waits returns now, and
    /// later calls end at once. A read gives the end of the input. The pipe handle closes
    /// with the last clone.
    ///
    /// # Errors
    ///
    /// The operating system's error. A connection with no call in flight is not an error.
    pub fn shutdown_both(&self) -> io::Result<()> {
        // The flag comes first. A call that starts after the cancel below sees it when it
        // checks after its start, and a call that started before is cancelled.
        self.inner.shutdown.store(true, Ordering::SeqCst);
        // SAFETY: the handle is open while `self` lives. A null `OVERLAPPED` cancels every
        // call that this process has in flight on the handle, and only reads the handle.
        let ok = unsafe { CancelIoEx(self.raw(), null()) };
        if ok == 0 && last_code() != ERROR_NOT_FOUND {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    /// The pid of the process at the other end.
    #[must_use]
    pub fn peer_pid(&self) -> Option<u32> {
        peer_pid_of(self.raw(), self.inner.server)
    }

    /// The raw handle, for a check such as `security::handle_owner_is_current_user`. It
    /// stays valid while a clone lives. The caller must not close it.
    #[must_use]
    pub fn raw_handle(&self) -> isize {
        self.raw() as isize
    }

    fn raw(&self) -> HANDLE {
        self.inner.handle.as_raw_handle()
    }

    fn is_shutdown(&self) -> bool {
        self.inner.shutdown.load(Ordering::SeqCst)
    }

    /// One read. See the module doc for the rule about calls in flight.
    fn read_some(&self, buffer: &mut [u8]) -> io::Result<usize> {
        if buffer.is_empty() || self.is_shutdown() {
            return Ok(0);
        }
        let length = u32::try_from(buffer.len()).unwrap_or(u32::MAX);
        let handle = self.raw();
        let pointer = buffer.as_mut_ptr();
        let mut operation = Operation::new(handle)?;
        // SAFETY: `handle` is open while `self` lives. `pointer` is valid for `length`
        // writable bytes, because `length` is at most the length of `buffer`, which the
        // caller borrows for this whole call. No bytes are returned by address. The
        // `OVERLAPPED` is the operation's own, and `finish` or the drop of the operation
        // drains the call before `buffer` is released.
        let started = operation.start(|overlapped| unsafe {
            ReadFile(handle, pointer, length, null_mut(), overlapped)
        });
        let finished = match started {
            Ok(Started::Pending) => {
                self.cancel_if_shut_down(&operation);
                operation.finish(read_timeout(&self.inner))
            }
            Ok(Started::Completed) => operation.finish(None),
            Err(error) => return self.read_failed(code_of(&error), error),
        };
        self.read_finished(finished)
    }

    fn cancel_if_shut_down(&self, operation: &Operation) {
        if self.is_shutdown() {
            operation.cancel();
        }
    }

    fn read_finished(&self, finished: Finished) -> io::Result<usize> {
        if finished.transferred > 0 {
            return Ok(usize::try_from(finished.transferred).unwrap_or(usize::MAX));
        }
        match finished.status {
            Status::Done => Ok(0),
            Status::TimedOut => Err(timed_out("read")),
            Status::Failed(code) => {
                self.read_failed(code, io::Error::from_raw_os_error(raw_code(code)))
            }
        }
    }

    /// A read that failed: the end of the stream, or an error.
    fn read_failed(&self, code: u32, error: io::Error) -> io::Result<usize> {
        match code {
            ERROR_BROKEN_PIPE | ERROR_PIPE_NOT_CONNECTED => Ok(0),
            ERROR_OPERATION_ABORTED if self.is_shutdown() => Ok(0),
            ERROR_OPERATION_ABORTED => Err(io::Error::new(
                io::ErrorKind::ConnectionAborted,
                "the read was cancelled",
            )),
            _ => Err(error),
        }
    }

    /// One write. The same rule as [`PipeStream::read_some`].
    fn write_some(&self, bytes: &[u8]) -> io::Result<usize> {
        if bytes.is_empty() {
            return Ok(0);
        }
        if self.is_shutdown() {
            return Err(shut_down());
        }
        let length = u32::try_from(bytes.len()).unwrap_or(u32::MAX);
        let handle = self.raw();
        let pointer = bytes.as_ptr();
        let mut operation = Operation::new(handle)?;
        // SAFETY: as in `read_some`: `pointer` is valid for `length` readable bytes that
        // the caller borrows for the whole call, and the call is drained before return.
        let started = operation.start(|overlapped| unsafe {
            WriteFile(handle, pointer, length, null_mut(), overlapped)
        });
        let finished = match started {
            Ok(Started::Pending) => {
                self.cancel_if_shut_down(&operation);
                operation.finish(write_timeout(&self.inner))
            }
            Ok(Started::Completed) => operation.finish(None),
            Err(error) => return Err(self.write_error(code_of(&error), error)),
        };
        if finished.transferred > 0 {
            return Ok(usize::try_from(finished.transferred).unwrap_or(usize::MAX));
        }
        match finished.status {
            Status::Done => Ok(0),
            Status::TimedOut => Err(timed_out("write")),
            Status::Failed(code) => {
                Err(self.write_error(code, io::Error::from_raw_os_error(raw_code(code))))
            }
        }
    }

    /// A write that failed. A peer that has gone is a broken pipe.
    fn write_error(&self, code: u32, error: io::Error) -> io::Error {
        match code {
            ERROR_BROKEN_PIPE | ERROR_NO_DATA | ERROR_PIPE_NOT_CONNECTED => {
                io::Error::new(io::ErrorKind::BrokenPipe, error)
            }
            ERROR_OPERATION_ABORTED if self.is_shutdown() => shut_down(),
            _ => error,
        }
    }
}

fn raw_code(code: u32) -> i32 {
    i32::try_from(code).unwrap_or(i32::MAX)
}

fn timed_out(what: &str) -> io::Error {
    io::Error::new(io::ErrorKind::TimedOut, format!("the {what} timed out"))
}

fn shut_down() -> io::Error {
    io::Error::new(io::ErrorKind::BrokenPipe, "the connection was shut down")
}

fn store_timeout(slot: &AtomicU64, timeout: Option<Duration>) -> io::Result<()> {
    let milliseconds = match timeout {
        None => 0,
        Some(limit) if limit.is_zero() => {
            return Err(io::Error::new(
                io::ErrorKind::InvalidInput,
                "a zero timeout is not allowed",
            ));
        }
        // A limit under a millisecond rounds up: 0 would mean no limit.
        Some(limit) => u64::try_from(limit.as_millis()).unwrap_or(u64::MAX).max(1),
    };
    slot.store(milliseconds, Ordering::SeqCst);
    Ok(())
}

fn load_timeout(slot: &AtomicU64) -> Option<Duration> {
    match slot.load(Ordering::SeqCst) {
        0 => None,
        milliseconds => Some(Duration::from_millis(milliseconds)),
    }
}

fn read_timeout(inner: &PipeInner) -> Option<Duration> {
    load_timeout(&inner.read_timeout_ms)
}

fn write_timeout(inner: &PipeInner) -> Option<Duration> {
    load_timeout(&inner.write_timeout_ms)
}

impl Read for PipeStream {
    fn read(&mut self, buffer: &mut [u8]) -> io::Result<usize> {
        self.read_some(buffer)
    }
}

impl Write for PipeStream {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.write_some(bytes)
    }

    /// A write on a pipe is in the pipe's buffer when it returns, so there is nothing
    /// to flush.
    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// Asks the pipe `name` whether a server is behind it, and closes the connection at
/// once. The server sees a client that connects and leaves, as it does on Unix.
///
/// A pipe whose owner is not the current user is `Undecided`, never `Gone`: `Gone`
/// starts a second daemon.
#[must_use]
pub fn probe(name: &str) -> ProbeResult {
    let Ok(wide_name) = wide_text(name) else {
        // A name with a NUL: nothing could have bound it.
        return ProbeResult::Gone;
    };
    match open_client(&wide_name) {
        Ok(handle) => {
            if let Err(error) = require_own_pipe(&handle) {
                return ProbeResult::Undecided(error);
            }
            ProbeResult::Alive {
                pid: peer_pid_of(handle.as_raw_handle(), false),
            }
        }
        Err(error) => match code_of(&error) {
            ERROR_FILE_NOT_FOUND | ERROR_PATH_NOT_FOUND => ProbeResult::Gone,
            ERROR_PIPE_BUSY => ProbeResult::Saturated,
            _ => ProbeResult::Undecided(error),
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::mpsc::sync_channel;
    use std::thread;

    const LIMIT: Duration = Duration::from_secs(20);

    fn unique(tag: &str) -> String {
        format!(r"\\.\pipe\oxabl-sys-test-{tag}-{}", std::process::id())
    }

    /// A connected pair: the client and the server end of one connection.
    fn pair(tag: &str) -> (PipeListener, PipeStream, PipeStream) {
        let listener = PipeListener::bind(&unique(tag)).unwrap();
        let client = PipeStream::connect(listener.name()).unwrap();
        let server = listener
            .accept_timeout(LIMIT)
            .unwrap()
            .expect("the client that connected is accepted");
        (listener, client, server)
    }

    /// Runs `work` on a thread and fails the test when it does not end, so a deadlock is
    /// a failure and not a hung test run.
    fn within<T: Send + 'static>(work: impl FnOnce() -> T + Send + 'static) -> T {
        let (sender, receiver) = sync_channel(1);
        thread::spawn(move || {
            sender.send(work()).ok();
        });
        receiver
            .recv_timeout(LIMIT)
            .expect("the call did not end: a deadlock")
    }

    #[test]
    fn bytes_go_both_ways() {
        let (_listener, mut client, mut server) = pair("echo");
        client.write_all(b"ping").unwrap();
        let mut buffer = [0_u8; 4];
        server.read_exact(&mut buffer).unwrap();
        assert_eq!(&buffer, b"ping");
        server.write_all(b"pong").unwrap();
        client.read_exact(&mut buffer).unwrap();
        assert_eq!(&buffer, b"pong");
        assert_eq!(server.peer_pid(), Some(std::process::id()));
        assert_eq!(client.peer_pid(), Some(std::process::id()));
    }

    /// The reason every handle is overlapped: a read that waits for the peer must not
    /// stop a write on a clone. With a synchronous handle this test hangs.
    #[test]
    fn a_blocked_read_does_not_block_a_write_on_a_clone() {
        const SIZE: usize = 1 << 20;
        let (_listener, mut client, server) = pair("deadlock");
        let mut reader = server.clone();
        let mut writer = server.clone();
        let blocked = thread::spawn(move || {
            let mut byte = [0_u8; 1];
            reader.read(&mut byte).map(|count| (count, byte[0]))
        });
        let wrote = thread::spawn(move || writer.write_all(&vec![7_u8; SIZE]));
        // The client reads everything that the writer sends: a megabyte is far over the
        // buffer of the pipe, so the write ends only when the client has read it.
        let received = within(move || {
            let mut total = 0;
            let mut chunk = vec![0_u8; 65_536];
            while total < SIZE {
                let count = client.read(&mut chunk).unwrap();
                assert!(count > 0, "the stream ended early");
                assert!(chunk[..count].iter().all(|byte| *byte == 7));
                total += count;
            }
            client.write_all(&[42]).unwrap();
            total
        });
        assert_eq!(received, SIZE);
        wrote.join().unwrap().unwrap();
        assert_eq!(blocked.join().unwrap().unwrap(), (1, 42));
    }

    #[test]
    fn shutdown_wakes_a_blocked_read_and_stops_later_calls() {
        let (_listener, _client, server) = pair("shutdown");
        let mut reader = server.clone();
        let blocked = thread::spawn(move || {
            let mut byte = [0_u8; 1];
            reader.read(&mut byte)
        });
        // Let the reader start its call. A shutdown that comes first is also correct, and
        // the read then ends at once, so this wait only makes the test mean something.
        thread::sleep(Duration::from_millis(200));
        server.shutdown_both().unwrap();
        let count = within(move || blocked.join().unwrap().unwrap());
        assert_eq!(count, 0, "a shutdown is the end of the input");
        let mut writer = server.clone();
        assert_eq!(
            writer.write(b"x").unwrap_err().kind(),
            io::ErrorKind::BrokenPipe
        );
        let mut byte = [0_u8; 1];
        assert_eq!(writer.read(&mut byte).unwrap(), 0);
    }

    #[test]
    fn a_second_bind_of_the_same_name_is_refused() {
        let name = unique("squat");
        let _first = PipeListener::bind(&name).unwrap();
        let error = PipeListener::bind(&name).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::AddrInUse);
    }

    #[test]
    fn a_pipe_of_this_user_has_this_user_as_its_owner() {
        let (_listener, client, server) = pair("owner");
        assert!(handle_owner_is_current_user(client.raw_handle()).unwrap());
        assert!(handle_owner_is_current_user(server.raw_handle()).unwrap());
    }

    #[test]
    fn a_name_that_is_not_a_pipe_name_is_refused() {
        let error = PipeListener::bind(r"C:\temp\x").unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::InvalidInput);
    }

    #[test]
    fn probe_says_gone_without_a_listener_and_alive_with_one() {
        let name = unique("probe");
        assert!(matches!(probe(&name), ProbeResult::Gone));
        let listener = PipeListener::bind(&name).unwrap();
        match probe(&name) {
            ProbeResult::Alive { pid } => assert_eq!(pid, Some(std::process::id())),
            other => panic!("expected Alive, got {other:?}"),
        }
        // The probe is a client that connected and left. It is accepted and reads as the
        // end of the input.
        let mut accepted = listener.accept_timeout(LIMIT).unwrap().unwrap();
        let mut byte = [0_u8; 1];
        assert_eq!(accepted.read(&mut byte).unwrap(), 0);
        // The name goes with its last instance.
        drop(accepted);
        drop(listener);
        assert!(matches!(probe(&name), ProbeResult::Gone));
    }

    #[test]
    fn accept_times_out_without_a_client_and_keeps_listening() {
        let listener = PipeListener::bind(&unique("timeout")).unwrap();
        assert!(
            listener
                .accept_timeout(Duration::from_millis(50))
                .unwrap()
                .is_none()
        );
        let client = PipeStream::connect(listener.name()).unwrap();
        assert!(listener.accept_timeout(LIMIT).unwrap().is_some());
        drop(client);
    }

    #[test]
    fn a_second_client_connects_while_the_first_is_served() {
        let (listener, _first, _served) = pair("two");
        let second = PipeStream::connect(listener.name()).unwrap();
        assert!(listener.accept_timeout(LIMIT).unwrap().is_some());
        drop(second);
    }

    #[test]
    fn a_read_that_times_out_leaves_the_stream_usable() {
        let (_listener, mut client, mut server) = pair("readtimeout");
        server
            .set_read_timeout(Some(Duration::from_millis(50)))
            .unwrap();
        let mut buffer = [0_u8; 4];
        let error = server.read(&mut buffer).unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::TimedOut);
        // The cancelled call left nothing behind: the next bytes arrive whole.
        client.write_all(b"data").unwrap();
        server.read_exact(&mut buffer).unwrap();
        assert_eq!(&buffer, b"data");
    }

    #[test]
    fn a_zero_timeout_is_refused() {
        let (_listener, _client, server) = pair("zerotimeout");
        assert_eq!(
            server
                .set_read_timeout(Some(Duration::ZERO))
                .unwrap_err()
                .kind(),
            io::ErrorKind::InvalidInput
        );
    }

    #[test]
    fn a_closed_peer_is_the_end_of_the_input_and_a_broken_pipe_for_a_write() {
        let (_listener, client, mut server) = pair("close");
        drop(client);
        let mut byte = [0_u8; 1];
        assert_eq!(server.read(&mut byte).unwrap(), 0);
        let error = server.write(b"x").unwrap_err();
        assert_eq!(error.kind(), io::ErrorKind::BrokenPipe);
    }

    #[test]
    fn the_last_answers_are_read_after_the_server_closes() {
        let (_listener, mut client, mut server) = pair("drain");
        server.write_all(b"last answer").unwrap();
        server.shutdown_both().unwrap();
        drop(server);
        let mut text = Vec::new();
        client.read_to_end(&mut text).unwrap();
        assert_eq!(text, b"last answer");
    }
}
