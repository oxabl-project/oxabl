//! The stop event of a daemon on Windows (`docs/design/windows.md`, "The lifecycle of the
//! daemon"): a client that cannot send a signal opens `Local\oxabl-daemon-stop-<pid>` by
//! name and signals it, and the daemon leaves its accept loop at once.
//!
//! Windows only. The tests signal the event of the daemon in this process and never call
//! `stop_daemon`, which would end the test process after its grace.

use std::sync::Arc;
use std::sync::mpsc;
use std::time::{Duration, Instant};

use oxabl_daemon::listener::stop_event_name;
use oxabl_daemon::{Listener, SessionHost, default_dispatch};
use oxabl_sys::named_event::NamedEvent;

/// Run `body` with the registration directory in a private temporary directory. The
/// environment is process-wide, so the tests of this file run one at a time.
fn with_base_dir<T>(body: impl FnOnce() -> T) -> T {
    static LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());
    let _guard = LOCK.lock().unwrap_or_else(|poisoned| poisoned.into_inner());
    let base = tempfile::tempdir().expect("a temporary base directory");
    let previous = std::env::var_os("XDG_RUNTIME_DIR");
    // SAFETY: the lock above makes this the only thread of the test that changes the
    // environment.
    unsafe { std::env::set_var("XDG_RUNTIME_DIR", base.path()) };
    let out = body();
    // SAFETY: as above.
    unsafe {
        match previous {
            Some(value) => std::env::set_var("XDG_RUNTIME_DIR", value),
            None => std::env::remove_var("XDG_RUNTIME_DIR"),
        }
    }
    out
}

/// The daemon creates its stop event when it binds, so a client that finds the
/// registration finds the event, and no second process can take the name.
#[test]
fn a_bound_daemon_has_its_stop_event_and_it_goes_with_the_daemon() {
    with_base_dir(|| {
        let workspace = tempfile::tempdir().expect("a workspace root");
        let name = stop_event_name(std::process::id());
        assert_eq!(
            NamedEvent::open(&name).expect_err("no daemon yet").kind(),
            std::io::ErrorKind::NotFound
        );

        let listener = Listener::bind(workspace.path()).expect("the pipe binds");

        let event = NamedEvent::open(&name).expect("the event exists after the bind");
        assert!(!event.wait(Some(Duration::ZERO)).expect("a wait"));
        assert_eq!(
            NamedEvent::create(&name)
                .expect_err("the name is taken")
                .kind(),
            std::io::ErrorKind::AlreadyExists
        );
        drop(event);
        drop(listener);
        assert_eq!(
            NamedEvent::open(&name)
                .expect_err("the daemon is gone")
                .kind(),
            std::io::ErrorKind::NotFound
        );
    });
}

/// With no idle timeout and no client, only the event can end the loop. The loop would
/// otherwise look again after one second, so the bound is below that.
#[test]
fn a_signal_of_the_stop_event_ends_the_accept_loop_at_once() {
    with_base_dir(|| {
        let workspace = tempfile::tempdir().expect("a workspace root");
        let mut listener = Listener::bind(workspace.path()).expect("the pipe binds");
        listener.set_idle_timeout(None);
        let (ended, end) = mpsc::sync_channel(1);
        let serving = std::thread::spawn(move || {
            let result =
                listener.accept_loop(Arc::new(default_dispatch()), Arc::new(SessionHost::new()));
            drop(listener);
            let _ = ended.send(result.is_ok());
        });
        // The loop is running once the event can be opened and nothing has ended it.
        let event = NamedEvent::open(&stop_event_name(std::process::id())).expect("the event");
        std::thread::sleep(Duration::from_millis(200));
        assert!(end.try_recv().is_err(), "the loop ended with no stop");

        let signalled = Instant::now();
        event.signal().expect("a signal");

        let ok = end
            .recv_timeout(Duration::from_secs(10))
            .expect("the daemon leaves its accept loop");
        assert!(ok, "the accept loop failed");
        assert!(
            signalled.elapsed() < Duration::from_millis(900),
            "the stop waited for the next poll: {:?}",
            signalled.elapsed()
        );
        serving.join().expect("the serving thread");
    });
}
