//! The wait helper of this test tree. A wait for an event goes through it, so that one file
//! reads a clock for it (`test-timing-ratchet.txt`).

use std::process::{Child, ExitStatus, Output};
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// How long a wait takes before its test fails as hung. It is never the property under test,
/// so it is far above what a loaded machine needs.
pub const HANG_LIMIT: Duration = Duration::from_secs(120);

/// Waits until `condition` is true, and fails with `what` after [`HANG_LIMIT`].
pub fn until(what: &str, condition: impl FnMut() -> bool) {
    assert!(poll(condition), "not after {HANG_LIMIT:?}, so hung: {what}");
}

/// Waits until `condition` is true. False after [`HANG_LIMIT`], for a caller that has to clean
/// up or say more before it fails.
pub fn poll(condition: impl FnMut() -> bool) -> bool {
    poll_within(HANG_LIMIT, condition)
}

/// Waits until `condition` is true, for `window` at most: for a window in which the test says
/// what may happen. A wait for an event takes [`poll`] or [`until`].
pub fn poll_within(window: Duration, mut condition: impl FnMut() -> bool) -> bool {
    let deadline = Instant::now() + window;
    loop {
        if condition() {
            return true;
        }
        if Instant::now() >= deadline {
            return false;
        }
        std::thread::sleep(Duration::from_millis(10));
    }
}

/// The exit status of `child` once it exits, or `None` when `window` passes first.
pub fn exited_within(child: &mut Child, window: Duration) -> Option<ExitStatus> {
    let mut status = None;
    poll_within(window, || {
        status = child.try_wait().expect("poll a process");
        status.is_some()
    });
    status
}

/// The end of a wait for messages.
#[derive(Clone, Copy)]
pub struct Deadline(Instant);

impl Deadline {
    /// The end of a wait that begins now and takes `limit` at most.
    pub fn after(limit: Duration) -> Deadline {
        Deadline(Instant::now() + limit)
    }

    /// What a receive may still wait: zero once the wait is over, so that it still takes
    /// what has come.
    pub fn left(&self) -> Duration {
        self.0.saturating_duration_since(Instant::now())
    }

    /// For a receive that takes the end of the wait.
    pub fn at(&self) -> Instant {
        self.0
    }

    pub fn passed(&self) -> bool {
        self.left().is_zero()
    }
}

/// The output of `child`. Kills it and fails after [`HANG_LIMIT`].
pub fn output(what: &str, child: Child) -> Output {
    let pid = child.id();
    let (send, receive) = mpsc::sync_channel(1);
    std::thread::spawn(move || send.send(child.wait_with_output()).ok());
    let Ok(output) = receive.recv_timeout(HANG_LIMIT) else {
        oxabl_sys::process::terminate_process(pid, true).ok();
        panic!("not after {HANG_LIMIT:?}, so hung: {what}");
    };
    output.expect("the output of the child")
}
