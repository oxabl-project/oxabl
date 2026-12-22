//! `measure_here` counts the calling thread, and `measure` every thread. The test harness
//! allocates on a thread of its own while a test runs, so a test that compares a count exactly
//! needs the first one.

use std::hint::black_box;
use std::sync::atomic::{AtomicBool, Ordering::SeqCst};

use oxabl_bench::alloc::{Counting, measure, measure_here};

#[global_allocator]
static ALLOCATOR: Counting = Counting;

/// Runs `measured` with a call that makes another thread allocate 100 boxes and waits for it.
fn beside_a_thread<T>(measured: impl FnOnce(&dyn Fn()) -> T) -> T {
    let go = AtomicBool::new(false);
    let done = AtomicBool::new(false);
    std::thread::scope(|scope| {
        scope.spawn(|| {
            while !go.load(SeqCst) {
                std::thread::yield_now();
            }
            for _ in 0..100 {
                black_box(Box::new([0u8; 64]));
            }
            done.store(true, SeqCst);
        });
        measured(&|| {
            go.store(true, SeqCst);
            while !done.load(SeqCst) {
                std::thread::yield_now();
            }
        })
    })
}

#[test]
fn a_measure_of_one_thread_leaves_out_the_others() {
    let ((), every) = beside_a_thread(|other| measure(other));
    assert!(every.allocations >= 100, "{every:?}");

    let ((), here) = beside_a_thread(|other| measure_here(other));
    assert_eq!((here.allocations, here.bytes), (0, 0), "{here:?}");
    assert_eq!((here.peak, here.retained), (0, 0), "{here:?}");

    let (kept, here) = measure_here(|| {
        drop(black_box(vec![0u8; 1000]));
        let mut kept = vec![0u8; 10];
        kept.reserve_exact(90);
        kept
    });
    assert_eq!(kept.capacity(), 100);
    assert_eq!((here.allocations, here.bytes), (3, 1110), "{here:?}");
    assert_eq!((here.peak, here.retained), (1000, 100), "{here:?}");
}
