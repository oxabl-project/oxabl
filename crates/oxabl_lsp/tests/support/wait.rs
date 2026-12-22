//! The wait limit of this test tree.

use std::time::Duration;

/// How long a wait for a message takes before its test fails as hung. It is never the
/// property under test, so it is far above what a loaded machine needs.
pub const HANG_LIMIT: Duration = Duration::from_secs(120);
