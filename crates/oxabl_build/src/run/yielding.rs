//! How a build that yields to a newer one is told to stop.
//!
//! On Unix the newer build sends `SIGINT` to the holder of the workspace lock,
//! after it checked the command line of the pid. A process cannot send
//! `SIGINT` to another process on Windows. There the yielding build makes the
//! event `Local\oxabl-build-yield-<pid>` and a thread of it waits on the
//! event. A newer build that reads the pid from the holder file opens the
//! event and sets it. Only a live yielding build owns the event, so a pid that
//! was reused finds no event and nothing is stopped.

use crate::worker::Cancel;

/// The name of the event of the yielding build with process id `pid`.
#[cfg_attr(not(windows), allow(dead_code))]
pub(super) fn event_name(pid: u32) -> String {
    format!("Local\\oxabl-build-yield-{pid}")
}

/// The wait of the watcher between two looks at its stop flag.
#[cfg(windows)]
const WATCH_STEP: std::time::Duration = std::time::Duration::from_millis(100);

/// Holds the event of a yielding build and the thread that waits on it, for
/// as long as the build runs. Dropping it stops the thread and closes the
/// event.
pub(super) struct Watch {
    #[cfg(windows)]
    stop: std::sync::Arc<std::sync::atomic::AtomicBool>,
    #[cfg(windows)]
    thread: Option<std::thread::JoinHandle<()>>,
}

impl Watch {
    /// Starts to watch for a newer build when `yielding`. The first stop
    /// request cancels the build, as the first `SIGINT` does. `None` where
    /// `SIGINT` does the work, and when the event cannot be made: then a
    /// newer build finds no event and leaves this one alone.
    #[cfg(unix)]
    pub(super) fn start(_cancel: &Cancel, _yielding: bool) -> Option<Watch> {
        None
    }

    #[cfg(windows)]
    pub(super) fn start(cancel: &Cancel, yielding: bool) -> Option<Watch> {
        use std::sync::Arc;
        use std::sync::atomic::{AtomicBool, Ordering};

        if !yielding {
            return None;
        }
        let name = event_name(std::process::id());
        let event = match oxabl_sys::named_event::NamedEvent::create(&name) {
            Ok(event) => Arc::new(event),
            Err(error) => {
                {
                    use std::io::Write as _;
                    let _ = writeln!(
                        std::io::stderr(),
                        "warning: cannot make {name}; a newer build cannot stop this one: {error}"
                    );
                };
                return None;
            }
        };
        let stop = Arc::new(AtomicBool::new(false));
        let cancel = cancel.clone();
        let thread = std::thread::Builder::new()
            .name("yield-watch".to_string())
            .spawn({
                let stop = Arc::clone(&stop);
                move || {
                    while !stop.load(Ordering::SeqCst) {
                        match event.wait(Some(WATCH_STEP)) {
                            Ok(true) => {
                                cancel.cancel();
                                return;
                            }
                            Ok(false) => {}
                            Err(_) => return,
                        }
                    }
                }
            })
            .ok()?;
        Some(Watch {
            stop,
            thread: Some(thread),
        })
    }
}

#[cfg(windows)]
impl Drop for Watch {
    fn drop(&mut self) {
        self.stop.store(true, std::sync::atomic::Ordering::SeqCst);
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

/// Tells the yielding build `pid` to stop, once. `true` when the request was
/// made.
#[cfg(unix)]
pub(super) fn stop_build(pid: u32) -> bool {
    if !is_yielding_build(pid) {
        return false;
    }
    let Some(pid) = i32::try_from(pid)
        .ok()
        .and_then(rustix::process::Pid::from_raw)
    else {
        return false;
    };
    rustix::process::kill_process(pid, rustix::process::Signal::INT).is_ok()
}

#[cfg(windows)]
pub(super) fn stop_build(pid: u32) -> bool {
    oxabl_sys::named_event::NamedEvent::open(&event_name(pid))
        .and_then(|event| event.signal())
        .is_ok()
}

/// Whether `pid` runs `oxabl build --yield`, by its command line.
#[cfg(unix)]
fn is_yielding_build(pid: u32) -> bool {
    std::fs::read(format!("/proc/{pid}/cmdline")).is_ok_and(|bytes| {
        let args: Vec<&[u8]> = bytes.split(|b| *b == 0).collect();
        let program = args.first().and_then(|a| a.rsplit(|b| *b == b'/').next());
        program.is_some_and(|name| name.starts_with(b"oxabl"))
            && args.contains(&&b"build"[..])
            && args.contains(&&b"--yield"[..])
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_event_of_a_build_is_named_by_its_pid_in_the_session_namespace() {
        assert_eq!(event_name(4242), "Local\\oxabl-build-yield-4242");
    }

    #[cfg(unix)]
    #[test]
    fn a_pid_that_runs_no_yielding_build_is_left_alone() {
        // This test process is no `oxabl build --yield`, so no signal is sent.
        assert!(!stop_build(std::process::id()));
    }

    #[cfg(unix)]
    #[test]
    fn a_unix_build_needs_no_watcher() {
        assert!(Watch::start(&Cancel::new(), true).is_none());
    }
}

/// These run on Windows only, in the `windows-binary` job.
#[cfg(all(test, windows))]
mod windows_tests {
    use std::sync::{Mutex, MutexGuard};
    use std::time::{Duration, Instant};

    use super::*;

    /// Both tests use the event of this process, whose name holds the pid. The
    /// tests of one binary run on several threads, so one test would find the
    /// event of the other. Each test holds this lock for its whole run.
    static ONE_EVENT_AT_A_TIME: Mutex<()> = Mutex::new(());

    fn exclusive() -> MutexGuard<'static, ()> {
        ONE_EVENT_AT_A_TIME
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn wait_for(cancel: &Cancel) -> bool {
        let deadline = Instant::now() + Duration::from_secs(5);
        while Instant::now() < deadline {
            if cancel.is_cancelled() {
                return true;
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        false
    }

    #[test]
    fn a_signal_to_the_event_of_a_yielding_build_cancels_it() {
        let _exclusive = exclusive();
        let cancel = Cancel::new();
        let watch = Watch::start(&cancel, true).expect("the event of this process");
        assert!(!cancel.is_cancelled());
        assert!(stop_build(std::process::id()));
        assert!(wait_for(&cancel), "the watcher did not cancel the build");
        drop(watch);
    }

    #[test]
    fn a_build_that_does_not_yield_has_no_event_and_a_closed_event_stops_nothing() {
        let _exclusive = exclusive();
        let cancel = Cancel::new();
        assert!(Watch::start(&cancel, false).is_none());
        assert!(!stop_build(std::process::id()));
        let watch = Watch::start(&cancel, true).expect("the event of this process");
        drop(watch);
        assert!(
            !stop_build(std::process::id()),
            "the event outlived its build"
        );
        assert!(!cancel.is_cancelled());
    }
}
