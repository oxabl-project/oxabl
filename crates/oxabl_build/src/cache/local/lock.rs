//! The lock file of the cache.

use std::fs::{File, OpenOptions};

use super::layout::Layout;

/// The lock file of the cache, locked for the length of one value. The size, the index and
/// eviction need it; a read of an entry and the rename of a new entry do not.
pub struct Guard {
    file: File,
}

impl Guard {
    /// Waits for the exclusive lock.
    pub fn exclusive(layout: &Layout) -> Option<Guard> {
        let file = OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(layout.lock())
            .ok()?;
        file.lock().ok()?;
        Some(Guard { file })
    }
}

impl Drop for Guard {
    fn drop(&mut self) {
        let _ = self.file.unlock();
    }
}
