//! A counting global allocator over the system allocator.
//!
//! A bench or test binary installs it with
//! `#[global_allocator] static A: Counting = Counting;`. [`measure`] then gives
//! the allocations, the bytes requested and the peak live bytes of one call.
//! The counters are global, so measure on one thread at a time. A test that
//! compares a count exactly uses [`measure_here`], which counts the calling
//! thread only: the test harness allocates on a thread of its own.

use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};

/// The allocator. It counts and forwards every call to [`System`].
pub struct Counting;

static ALLOCATIONS: AtomicU64 = AtomicU64::new(0);
static BYTES: AtomicU64 = AtomicU64::new(0);
static LIVE: AtomicU64 = AtomicU64::new(0);
static PEAK: AtomicU64 = AtomicU64::new(0);

/// What one thread allocated since it started.
#[derive(Clone, Copy)]
struct Here {
    allocations: u64,
    bytes: u64,
    live: i64,
    peak: i64,
}

thread_local! {
    // A constant with no destructor, so an access never allocates and works while the thread ends.
    static HERE: Cell<Here> = const {
        Cell::new(Here { allocations: 0, bytes: 0, live: 0, peak: 0 })
    };
}

/// The size of a layout is at most `isize::MAX`.
fn signed(size: usize) -> i64 {
    i64::try_from(size).unwrap_or(i64::MAX)
}

fn count(size: usize, freed: usize) {
    ALLOCATIONS.fetch_add(1, Relaxed);
    BYTES.fetch_add(size as u64, Relaxed);
    HERE.with(|cell| {
        let mut here = cell.get();
        here.allocations += 1;
        here.bytes += size as u64;
        here.live += signed(size) - signed(freed);
        here.peak = here.peak.max(here.live);
        cell.set(here);
    });
}

fn grow(by: u64) {
    let live = LIVE.fetch_add(by, Relaxed) + by;
    PEAK.fetch_max(live, Relaxed);
}

// SAFETY: every call forwards to `System` with the caller's arguments.
unsafe impl GlobalAlloc for Counting {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        count(layout.size(), 0);
        grow(layout.size() as u64);
        unsafe { System.alloc(layout) }
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        count(layout.size(), 0);
        grow(layout.size() as u64);
        unsafe { System.alloc_zeroed(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        LIVE.fetch_sub(layout.size() as u64, Relaxed);
        HERE.with(|cell| {
            let mut here = cell.get();
            here.live -= signed(layout.size());
            cell.set(here);
        });
        unsafe { System.dealloc(ptr, layout) }
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        count(new_size, layout.size());
        LIVE.fetch_sub(layout.size() as u64, Relaxed);
        grow(new_size as u64);
        unsafe { System.realloc(ptr, layout, new_size) }
    }
}

/// What one call allocated.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct Usage {
    /// Calls of `alloc`, `alloc_zeroed` and `realloc`.
    pub allocations: u64,
    /// Bytes requested by those calls.
    pub bytes: u64,
    /// The most bytes live at one time during the call, above the live bytes
    /// at its start.
    pub peak: u64,
    /// Bytes still live after the call, above the live bytes at its start.
    /// Negative when the call freed more than it allocated.
    pub retained: i64,
}

/// Whether [`Counting`] is the global allocator of this binary: it is when an
/// allocation moves its counter.
pub fn installed() -> bool {
    let before = ALLOCATIONS.load(Relaxed);
    drop(std::hint::black_box(Box::new(0u64)));
    ALLOCATIONS.load(Relaxed) != before
}

/// Run `f` once and count what it allocates.
///
/// # Panics
///
/// When [`Counting`] is not the global allocator, because every count would
/// then read as zero.
pub fn measure<T>(f: impl FnOnce() -> T) -> (T, Usage) {
    assert!(
        installed(),
        "oxabl_bench::alloc::Counting is not the global allocator of this binary"
    );
    let allocations = ALLOCATIONS.load(Relaxed);
    let bytes = BYTES.load(Relaxed);
    let live = LIVE.load(Relaxed);
    PEAK.store(live, Relaxed);
    let value = f();
    let usage = Usage {
        allocations: ALLOCATIONS.load(Relaxed) - allocations,
        bytes: BYTES.load(Relaxed) - bytes,
        peak: PEAK.load(Relaxed).saturating_sub(live),
        retained: LIVE.load(Relaxed) as i64 - live as i64,
    };
    (value, usage)
}

/// [`measure`] for the calling thread only. Work that `f` gives to another
/// thread is not in the count.
///
/// # Panics
///
/// When [`Counting`] is not the global allocator, as [`measure`].
pub fn measure_here<T>(f: impl FnOnce() -> T) -> (T, Usage) {
    assert!(
        installed(),
        "oxabl_bench::alloc::Counting is not the global allocator of this binary"
    );
    let before = HERE.with(|cell| {
        let mut here = cell.get();
        here.peak = here.live;
        cell.set(here);
        here
    });
    let value = f();
    let after = HERE.with(Cell::get);
    let usage = Usage {
        allocations: after.allocations - before.allocations,
        bytes: after.bytes - before.bytes,
        peak: u64::try_from(after.peak - before.live).unwrap_or(0),
        retained: after.live - before.live,
    };
    (value, usage)
}
