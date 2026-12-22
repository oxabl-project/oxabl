//! The wait helper of this test tree. A wait for an event goes through it, so that one file
//! reads a clock for it (`test-timing-ratchet.txt`).

use std::process::{Child, Output};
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
pub fn poll(mut condition: impl FnMut() -> bool) -> bool {
    let deadline = Instant::now() + HANG_LIMIT;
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
