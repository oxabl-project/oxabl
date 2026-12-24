//! A value for each path, computed once also when threads ask at the same time.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};

pub(crate) struct OncePerPath<V>(Mutex<HashMap<PathBuf, Arc<OnceLock<V>>>>);

impl<V> Default for OncePerPath<V> {
    fn default() -> Self {
        OncePerPath(Mutex::new(HashMap::new()))
    }
}

impl<V: Clone> OncePerPath<V> {
    /// The value of `path`, or `None` when the lock of the map is poisoned.
    /// `compute` runs in the first caller only; the others wait for its value.
    /// It must not ask for `path` again.
    pub(crate) fn get_or_compute(&self, path: &Path, compute: impl FnOnce() -> V) -> Option<V> {
        let slot = Arc::clone(self.0.lock().ok()?.entry(path.to_path_buf()).or_default());
        // The lock of the map is free here, so other paths are not held up.
        Some(slot.get_or_init(compute).clone())
    }
}

#[cfg(test)]
mod tests {
    use std::path::Path;
    use std::sync::Arc;
    use std::sync::atomic::{AtomicUsize, Ordering};

    use super::OncePerPath;

    #[test]
    fn a_thread_that_asks_during_the_computation_waits_for_its_value() {
        let cache = OncePerPath::<u32>::default();
        let path = Path::new("shared.i");
        let second = AtomicUsize::new(0);
        std::thread::scope(|threads| {
            let first = cache.get_or_compute(path, || {
                let slot = Arc::clone(&cache.0.lock().expect("no panic")[path]);
                let held = Arc::strong_count(&slot);
                threads.spawn(|| {
                    let value = cache.get_or_compute(path, || {
                        second.fetch_add(1, Ordering::SeqCst);
                        2
                    });
                    assert_eq!(value, Some(1));
                });
                // The other thread has the slot, so it is in its call.
                while Arc::strong_count(&slot) == held {
                    std::thread::yield_now();
                }
                1
            });
            assert_eq!(first, Some(1));
        });
        assert_eq!(second.load(Ordering::SeqCst), 0);
    }
}
