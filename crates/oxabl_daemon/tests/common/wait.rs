//! The wait helper of this test tree. A wait for an event goes through it, so that one file
//! reads a clock for it (`test-timing-ratchet.txt`).

use std::time::{Duration, Instant};

/// How long a wait takes before its test fails as hung. It is never the property under test,
/// so it is far above what a loaded machine needs.
pub const HANG_LIMIT: Duration = Duration::from_secs(120);

/// Waits until `condition` is true, and fails with `what` after [`HANG_LIMIT`].
pub fn until(what: &str, mut condition: impl FnMut() -> bool) {
    let deadline = Instant::now() + HANG_LIMIT;
    while !condition() {
        assert!(
            Instant::now() < deadline,
            "not after {HANG_LIMIT:?}, so hung: {what}"
        );
        std::thread::sleep(Duration::from_millis(10));
    }
}
