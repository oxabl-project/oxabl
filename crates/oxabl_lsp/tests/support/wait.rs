//! The wait helper of this test tree. A wait for an event goes through it, so that one file
//! reads a clock for it (`test-timing-ratchet.txt`).

use std::time::{Duration, Instant};

/// How long a wait for a message takes before its test fails as hung. It is never the
/// property under test, so it is far above what a loaded machine needs.
pub const HANG_LIMIT: Duration = Duration::from_secs(120);

/// The end of a wait for messages.
pub struct Deadline(Instant);

impl Deadline {
    /// The end of a wait that begins now and takes `limit` at most.
    pub fn after(limit: Duration) -> Deadline {
        Deadline(Instant::now() + limit)
    }

    /// What a receive may still wait, or `None` when the wait is over.
    pub fn left(&self) -> Option<Duration> {
        self.0
            .checked_duration_since(Instant::now())
            .filter(|left| !left.is_zero())
    }
}
