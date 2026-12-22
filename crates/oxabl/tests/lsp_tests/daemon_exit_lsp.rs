//! When the daemon that `oxabl lsp` starts exits: when its workspace root is gone or
//! replaced, and when no client has been connected for the idle timeout. A daemon that
//! serves a connected client never exits for either idle reason, and a client that
//! comes after an idle exit gets a new daemon. A test that panics also stops its daemon
//! (the `Session` helper), and the helper stops only an `oxabl daemon` of the build
//! under test. See the `oxabl daemon` entry of `docs/overview.md`.

use crate::session;

use std::path::Path;
use std::time::{Duration, Instant};

use serde_json::{Value, json};
use session::{Launch, Session, file_uri, is_running};

const MAIN: &str = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\ncName = \"x\".\n";

/// The idle timeout of the daemons below, short enough for a test.
const SHORT_IDLE: &[(&str, &str)] = &[("OXABL_DAEMON_IDLE_TIMEOUT", "1s")];

fn workspace(parent: &Path, name: &str) -> std::path::PathBuf {
    let root = parent.join(name);
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(root.join("oxabl.toml"), "[workspace]\nname = \"exit\"\n").unwrap();
    std::fs::write(root.join("main.p"), MAIN).unwrap();
    root
}

fn exits_within(pid: u32, limit: Duration) -> bool {
    let deadline = Instant::now() + limit;
    while is_running(pid) {
        if Instant::now() >= deadline {
            return false;
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    true
}

/// The document symbols of `main.p`: the proof that a daemon serves the session.
fn symbols(session: &mut Session, root: &Path) -> Value {
    let path = root.join("main.p");
    session.open(&path, MAIN);
    session.request(
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": file_uri(&path)}}),
    )
}

fn assert_serves(session: &mut Session, root: &Path) {
    let answer = symbols(session, root);
    assert!(
        answer["result"].to_string().contains("cName"),
        "the daemon serves the session: {answer}"
    );
}

#[test]
fn a_daemon_exits_when_the_root_of_its_session_is_removed() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let mut session = Session::start(&root);
    assert_serves(&mut session, &root);
    let pid = session.daemon_pid().expect("a daemon serves the session");

    std::fs::remove_dir_all(&root).unwrap();
    assert!(
        exits_within(pid, Duration::from_secs(10)),
        "the daemon of a removed root still runs after 10 s"
    );
    assert!(
        !session.registration_path().exists(),
        "the daemon removed its registration"
    );
    // The editor sees its server end with an error, and the line says why.
    let status = session
        .wait_exit(Duration::from_secs(10))
        .expect("`oxabl lsp` ends when its daemon ends");
    assert!(!status.success(), "`oxabl lsp` ended with {status}");
    assert!(
        session
            .stderr()
            .contains("the daemon exited during the editor session"),
        "stderr of `oxabl lsp`:\n{}",
        session.stderr()
    );
}

/// A changed device or inode number alone does not end a daemon that serves a client:
/// some file systems do not keep these numbers. When the client leaves, it ends.
#[test]
fn a_replaced_root_ends_the_daemon_only_when_its_client_has_left() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let mut session = Session::start(&root);
    assert_serves(&mut session, &root);
    let pid = session.daemon_pid().expect("a daemon serves the session");

    let other = workspace(parent.path(), "other");
    std::fs::rename(&root, parent.path().join("aside")).unwrap();
    std::fs::rename(&other, &root).unwrap();
    assert!(
        !exits_within(pid, Duration::from_secs(4)),
        "the daemon exited with a client connected after only its identity changed"
    );

    session.end_client();
    assert!(
        exits_within(pid, Duration::from_secs(10)),
        "the daemon of a replaced root still runs 10 s after its last client left"
    );
}

#[test]
fn a_daemon_exits_when_the_root_of_its_session_moves_away() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let mut session = Session::start(&root);
    assert_serves(&mut session, &root);
    let pid = session.daemon_pid().expect("a daemon serves the session");

    std::fs::rename(&root, parent.path().join("aside")).unwrap();
    assert!(
        exits_within(pid, Duration::from_secs(10)),
        "the daemon of a root that moved away still runs after 10 s"
    );
}

#[test]
fn an_idle_daemon_exits_and_the_next_client_starts_a_new_one() {
    let parent = tempfile::tempdir().unwrap();
    let runtime = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let launch = || Launch {
        runtime: Some(runtime.path()),
        env: SHORT_IDLE,
        ..Launch::default()
    };
    let (mut first, _) =
        Session::launch_with(&root, json!({}), launch(), |_| {}).await_initialize();
    assert_serves(&mut first, &root);
    let pid = first.daemon_pid().expect("a daemon serves the session");
    let registration = first.registration_path().to_path_buf();

    first.end_client();
    assert!(
        exits_within(pid, Duration::from_secs(15)),
        "the daemon with no client still runs after its idle timeout of 1 s"
    );
    assert!(
        !registration.exists(),
        "the idle daemon removed its registration"
    );

    let (mut second, _) =
        Session::launch_with(&root, json!({}), launch(), |_| {}).await_initialize();
    assert_serves(&mut second, &root);
    let replacement = second
        .daemon_pid()
        .expect("a daemon serves the new session");
    assert_ne!(replacement, pid, "a new daemon serves the new client");
}

/// A daemon that decided to exit still serves its connected clients, so the process
/// alone does not show the decision. A client that comes later does: a daemon that
/// decided to exit refuses it.
#[test]
fn a_daemon_with_a_connected_client_does_not_exit_idle() {
    let parent = tempfile::tempdir().unwrap();
    let runtime = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let launch = || Launch {
        runtime: Some(runtime.path()),
        env: SHORT_IDLE,
        ..Launch::default()
    };
    let (mut first, _) =
        Session::launch_with(&root, json!({}), launch(), |_| {}).await_initialize();
    let pid = first.daemon_pid().expect("a daemon serves the session");

    // Four idle timeouts, with no request.
    std::thread::sleep(Duration::from_secs(4));
    assert!(is_running(pid), "the daemon exited with a client connected");
    assert_serves(&mut first, &root);
    let (mut second, _) =
        Session::launch_with(&root, json!({}), launch(), |_| {}).await_initialize();
    assert_eq!(
        second.daemon_pid(),
        Some(pid),
        "the daemon with a client still takes new clients"
    );
    assert_serves(&mut second, &root);
}

/// The idle exit does not need the socket file: a daemon whose runtime directory was
/// deleted still exits when it is idle. Unix only: on Windows the daemon has its
/// registration directory as its working directory, so the system refuses to delete
/// the directory while the daemon runs (`docs/design/windows.md`, "The lifecycle of
/// the daemon").
#[cfg(unix)]
#[test]
fn an_idle_daemon_exits_after_its_runtime_directory_was_removed() {
    let parent = tempfile::tempdir().unwrap();
    let runtime = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let launch = Launch {
        runtime: Some(runtime.path()),
        env: &[("OXABL_DAEMON_IDLE_TIMEOUT", "2s")],
        ..Launch::default()
    };
    let (mut session, _) =
        Session::launch_with(&root, json!({}), launch, |_| {}).await_initialize();
    let pid = session.daemon_pid().expect("a daemon serves the session");

    session.end_client();
    std::fs::remove_dir_all(runtime.path()).unwrap();
    assert!(
        exits_within(pid, Duration::from_secs(20)),
        "the idle daemon without a runtime directory still runs after 20 s"
    );
}

/// The helper stops a daemon by a pid from a registration, which can be stale: the
/// system can give the pid of a daemon that aborted to another process.
#[test]
fn the_session_helper_leaves_a_process_that_is_no_daemon_alone() {
    #[cfg(unix)]
    let mut bystander = std::process::Command::new("sleep");
    #[cfg(unix)]
    bystander.arg("60");
    #[cfg(windows)]
    let mut bystander = std::process::Command::new("ping");
    #[cfg(windows)]
    bystander.args(["-n", "60", "127.0.0.1"]);
    let mut bystander = bystander
        .stdout(std::process::Stdio::null())
        .spawn()
        .expect("a bystander process");
    session::stop_processes(&[bystander.id()]);
    let alive = is_running(bystander.id());
    let _ = bystander.kill();
    let _ = bystander.wait();
    assert!(
        alive,
        "the helper stopped a process that is no oxabl daemon"
    );
}

/// A failed test drops its `Session` while it unwinds, and that must stop the daemon.
#[test]
fn a_test_that_panics_leaves_no_daemon() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let pid = std::sync::atomic::AtomicU32::new(0);
    let outcome = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        let mut session = Session::start(&root);
        assert_serves(&mut session, &root);
        pid.store(
            session.daemon_pid().expect("a daemon serves the session"),
            std::sync::atomic::Ordering::SeqCst,
        );
        panic!("the test fails with its session open");
    }));
    assert!(outcome.is_err(), "the closure panics");
    let pid = pid.load(std::sync::atomic::Ordering::SeqCst);
    assert_ne!(pid, 0, "the daemon was running before the panic");
    assert!(
        !is_running(pid),
        "the daemon of a test that panicked still runs"
    );
}

/// A first client that starts the daemon and a second one that joins it, both under
/// `runtime`.
fn starter_and_joiner(root: &Path, runtime: &Path) -> (Session, Session) {
    let launch = |stderr_pipe| Launch {
        runtime: Some(runtime),
        stderr_pipe,
        ..Launch::default()
    };
    let (mut starter, _) =
        Session::launch_with(root, json!({}), launch(true), |_| {}).await_initialize();
    assert_serves(&mut starter, root);
    let (mut joiner, _) =
        Session::launch_with(root, json!({}), launch(false), |_| {}).await_initialize();
    assert_serves(&mut joiner, root);
    assert_eq!(starter.daemon_pid(), joiner.daemon_pid(), "one daemon");
    (starter, joiner)
}

/// What the client says of its daemon's exit, once it has ended.
fn exit_report(session: &mut Session) -> String {
    session
        .wait_exit(Duration::from_secs(20))
        .expect("`oxabl lsp` ends when its daemon ends");
    let stderr = session.stderr();
    assert!(
        stderr.contains("the daemon exited during the editor session"),
        "stderr of `oxabl lsp`:\n{stderr}"
    );
    stderr
}

/// The stderr of the daemon is that of the client that started it. When that client
/// has gone, a later client still says why the daemon exited.
#[test]
fn a_client_names_why_its_daemon_exited_after_the_starter_has_gone() {
    let parent = tempfile::tempdir().unwrap();
    let runtime = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let (mut starter, mut joiner) = starter_and_joiner(&root, runtime.path());
    starter.end_client();

    std::fs::remove_dir_all(&root).unwrap();
    let report = exit_report(&mut joiner);
    assert!(
        report.contains("was removed, so this daemon exits"),
        "the report names the reason: {report}"
    );
}

#[test]
fn the_report_of_a_daemon_exit_holds_an_earlier_panic() {
    let parent = tempfile::tempdir().unwrap();
    let runtime = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let (_starter, mut joiner) = starter_and_joiner(&root, runtime.path());
    let path = root.join("panics.p");
    joiner.open(&path, "/* OXABL-TEST-PANIC:outline */\n");
    let answer = joiner.request(
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": file_uri(&path)}}),
    );
    assert!(
        answer.get("error").is_some(),
        "the request panics: {answer}"
    );

    std::fs::remove_dir_all(&root).unwrap();
    let report = exit_report(&mut joiner);
    assert!(
        report.contains("panicked at") && report.contains("injected test panic at outline"),
        "the report holds the panic: {report}"
    );
    // The starter still reads stderr, so this line reached the log on its own.
    assert!(
        report.contains("was removed, so this daemon exits"),
        "the report names the reason: {report}"
    );
}

/// An abort runs no code of the daemon after its message, so the message itself has
/// to reach the log.
#[cfg(target_os = "linux")]
#[test]
fn a_client_names_the_abort_of_its_daemon_after_the_starter_has_gone() {
    let parent = tempfile::tempdir().unwrap();
    let runtime = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let (mut starter, mut joiner) = starter_and_joiner(&root, runtime.path());
    let pid = joiner.daemon_pid().expect("a daemon serves the session");
    starter.end_client();
    // The daemon moves its stderr when it sees that the reader has gone.
    let deadline = Instant::now() + Duration::from_secs(10);
    while std::fs::read_link(format!("/proc/{pid}/fd/2"))
        .is_ok_and(|target| target.to_string_lossy().starts_with("pipe:"))
    {
        assert!(Instant::now() < deadline, "the daemon kept the dead pipe");
        std::thread::sleep(Duration::from_millis(20));
    }

    joiner.open(
        &root.join("aborts.p"),
        "/* OXABL-TEST-ABORT:lsp.diagnostics */\n",
    );
    let report = exit_report(&mut joiner);
    assert!(
        report.contains("injected test abort at lsp.diagnostics"),
        "the report names the abort: {report}"
    );
}
