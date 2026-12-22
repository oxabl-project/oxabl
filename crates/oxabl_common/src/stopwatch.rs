//! The timer of a phase that `oxabl build` reports.
//!
//! In a test build (the `test-panics` feature), `OXABL_TEST_PHASE_CLOCK=requests` makes
//! each timer count the requests sent to the AVM instead of milliseconds. A test then
//! reads which work a phase covers, and compares no time.

use std::time::{Duration, Instant};

#[cfg(feature = "test-panics")]
mod requests {
    use std::sync::OnceLock;
    use std::sync::atomic::{AtomicU64, Ordering};

    static SENT: AtomicU64 = AtomicU64::new(0);

    pub(super) fn counted() -> bool {
        static COUNTED: OnceLock<bool> = OnceLock::new();
        *COUNTED.get_or_init(|| {
            std::env::var_os("OXABL_TEST_PHASE_CLOCK").is_some_and(|value| value == "requests")
        })
    }

    pub(super) fn sent() -> u64 {
        SENT.load(Ordering::SeqCst)
    }

    pub(super) fn add() {
        SENT.fetch_add(1, Ordering::SeqCst);
    }
}

/// Note that one request was sent to an AVM.
#[inline]
pub fn request_sent() {
    #[cfg(feature = "test-panics")]
    requests::add();
}

/// Measures from its start.
#[derive(Debug, Clone, Copy)]
pub struct Stopwatch {
    started: Instant,
    #[cfg(feature = "test-panics")]
    sent: u64,
}

impl Stopwatch {
    pub fn start() -> Self {
        Stopwatch {
            started: Instant::now(),
            #[cfg(feature = "test-panics")]
            sent: requests::sent(),
        }
    }

    /// The time since the start. With the clock of requests, one millisecond for each
    /// request since the start.
    pub fn elapsed(&self) -> Duration {
        #[cfg(feature = "test-panics")]
        if requests::counted() {
            return Duration::from_millis(requests::sent() - self.sent);
        }
        self.started.elapsed()
    }

    pub fn elapsed_ms(&self) -> u64 {
        u64::try_from(self.elapsed().as_millis()).unwrap_or(u64::MAX)
    }
}
