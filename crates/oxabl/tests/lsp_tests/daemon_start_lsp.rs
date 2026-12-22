//! The start of the daemon through the real `oxabl lsp`. A start that is slow, as on a
//! loaded machine, still gives a working server and shows itself to the editor; a
//! daemon that exits during the start is reported at once.
//!
//! A workspace root whose path holds `OXABL-TEST-HOLD=daemon.ready@<ms>` makes the
//! daemon wait before it registers, and `OXABL-TEST-PANIC=daemon.ready` makes it
//! exit there, `OXABL-TEST-HOLD=daemon.initialize@<ms>` makes it keep the connection
//! and not answer `initialize`, `OXABL-TEST-LIMIT@<ms>` shortens the limit of the
//! start wait, `OXABL-TEST-LIMIT=lsp.initialize@<ms>` that of the wait for the
//! answer to `initialize`, and `OXABL-TEST-LIMIT=lsp.slow-start@<ms>` sets how long
//! a start takes before the editor sees it, in test builds only.

use crate::common::wait;
use crate::session;

use std::path::Path;
use std::time::Duration;

use serde_json::{Value, json};
use session::{Launch, Session, file_uri};

/// Longer than the fixed two-second wait the server once had.
const SLOW: &str = "OXABL-TEST-HOLD=daemon.ready@3500";

/// A daemon that stays in its start for longer than a test waits, with a short limit
/// of the start wait.
const HUNG: &str = "OXABL-TEST-HOLD=daemon.ready@600000-OXABL-TEST-LIMIT@4000";

/// A daemon that serves the root but does not answer `initialize` for longer than a
/// test waits, with a short limit of that answer.
const SILENT: &str =
    "OXABL-TEST-HOLD=daemon.initialize@600000-OXABL-TEST-LIMIT=lsp.initialize@4000";

/// What a test build of `oxabl lsp` logs when its wait for the daemon ends by its
/// time, not by the exit of the daemon.
const RAN_OUT: &str = "oxabl-test: the wait for the daemon ran out";

const MAIN: &str = "DEFINE VARIABLE cName AS CHARACTER NO-UNDO.\ncName = \"x\".\n";

fn workspace(parent: &Path, name: &str) -> std::path::PathBuf {
    let root = parent.join(name);
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(root.join("oxabl.toml"), "[workspace]\nname = \"start\"\n").unwrap();
    std::fs::write(root.join("main.p"), MAIN).unwrap();
    root
}

fn is_start_log(message: &Value) -> bool {
    message["method"] == "window/logMessage"
        && message["params"]["message"]
            .as_str()
            .is_some_and(|text| text.contains("still starting"))
}

fn progress(early: &[Value], kind: &str) -> usize {
    early
        .iter()
        .filter(|m| m["method"] == "$/progress" && m["params"]["value"]["kind"] == kind)
        .count()
}

/// The document symbols of `main.p`: the proof that the daemon serves the session.
fn symbols(session: &mut Session, root: &Path) -> Value {
    let path = root.join("main.p");
    session.open(&path, MAIN);
    session.request(
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": file_uri(&path)}}),
    )
}

#[test]
fn a_slow_daemon_start_gives_a_working_server_and_reports_progress() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), &format!("ws-{SLOW}"));
    let (mut session, early) =
        Session::start_with_params(&root, json!({"workDoneToken": "daemon-start"}));

    assert!(
        session.initialized["result"]["capabilities"].is_object(),
        "the server answers `initialize` after a slow start: {}",
        session.initialized
    );
    assert!(
        early.iter().any(is_start_log),
        "a slow start is written to the editor's log: {early:?}"
    );
    assert_eq!(
        progress(&early, "begin"),
        1,
        "a slow start begins one progress report on the client's token: {early:?}"
    );
    assert_eq!(
        progress(&early, "end"),
        1,
        "the progress report ends before the answer to `initialize`: {early:?}"
    );
    assert!(
        early
            .iter()
            .filter(|m| m["method"] == "$/progress")
            .all(|m| m["params"]["token"] == "daemon-start"),
        "the progress uses the token from `initialize`: {early:?}"
    );

    let answer = symbols(&mut session, &root);
    assert!(
        answer["result"].to_string().contains("cName"),
        "the daemon answers a request with the right result: {answer}"
    );
}

#[test]
fn a_slow_start_without_a_progress_token_is_written_to_the_log() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), &format!("ws-{SLOW}"));
    let (mut session, early) = Session::start_with_params(&root, json!({}));

    assert!(
        early.iter().any(is_start_log),
        "a slow start is written to the editor's log: {early:?}"
    );
    assert_eq!(
        progress(&early, "begin") + progress(&early, "end"),
        0,
        "no progress is sent without a token from the client: {early:?}"
    );
    let answer = symbols(&mut session, &root);
    assert!(
        answer["result"].to_string().contains("cName"),
        "the daemon answers a request with the right result: {answer}"
    );
}

/// The start is shown only when it is slow. A test build takes what is slow from
/// the path of the root: this start holds for longer than the second that the
/// server waits, and shorter than what the path says.
#[test]
fn a_start_that_is_not_slow_is_not_shown() {
    let parent = tempfile::tempdir().unwrap();
    let name = format!("ws-{SLOW}-OXABL-TEST-LIMIT=lsp.slow-start@600000");
    let root = workspace(parent.path(), &name);
    let (_session, early) =
        Session::start_with_params(&root, json!({"workDoneToken": "daemon-start"}));
    let shown = early.iter().any(is_start_log) || progress(&early, "begin") > 0;
    assert!(!shown, "a start below the limit was shown: {early:?}");
}

#[test]
fn a_daemon_that_answers_initialize_late_gives_a_working_server() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws-OXABL-TEST-HOLD=daemon.initialize@3500");
    let mut session = Session::start(&root);
    let answer = symbols(&mut session, &root);
    assert!(
        answer["result"].to_string().contains("cName"),
        "the daemon answers a request with the right result: {answer}"
    );
}

#[test]
fn a_daemon_that_exits_during_a_slow_start_is_reported_at_once() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(
        parent.path(),
        &format!("ws-{SLOW}-OXABL-TEST-PANIC=daemon.ready-OXABL-TEST-LIMIT@600000"),
    );
    let mut session = Session::launch(&root, json!({}));
    // The limit of the start wait is longer than this wait for the exit.
    let status = session
        .wait_exit(wait::HANG_LIMIT)
        .expect("`oxabl lsp` exits when its daemon exits during the start");
    let stderr = session.stderr();

    assert!(!status.success(), "the start failed: {stderr}");
    assert!(
        !stderr.contains(RAN_OUT),
        "the exit ends the wait, not its time: {stderr}"
    );
    assert!(
        stderr.contains("exited") && stderr.contains("before it served the root"),
        "the message names the daemon's exit: {stderr}"
    );
    assert!(
        !stderr.contains("did not become ready"),
        "the message names the exit, not a timeout: {stderr}"
    );
}

/// The pid that the message names after `pid `.
fn named_pid(stderr: &str) -> u32 {
    let tail = &stderr[stderr.find("(pid ").expect("the message names a pid") + 5..];
    tail[..tail.find(')').unwrap()].parse().expect("a pid")
}

fn alive(pid: u32) -> bool {
    oxabl_sys::process::process_alive(pid)
}

fn kill(pid: u32) {
    let _ = oxabl_sys::process::terminate_process(pid, false);
}

/// The command that the message of `oxabl lsp` gives for ending the daemon `pid`.
fn stop_command(pid: u32) -> String {
    if cfg!(windows) {
        format!("taskkill /PID {pid} /F")
    } else {
        format!("kill {pid}")
    }
}

/// Stops the held daemon that a message names, also when an assertion fails first.
struct KillOnDrop(u32);

impl Drop for KillOnDrop {
    fn drop(&mut self) {
        kill(self.0);
    }
}

/// The daemon that the stderr of `oxabl lsp` names, if it names one.
fn named_daemon(stderr: &str) -> Option<KillOnDrop> {
    stderr
        .contains("(pid ")
        .then(|| KillOnDrop(named_pid(stderr)))
}

/// Takes the start lock of the root whose registration file is `registration`, before
/// `oxabl lsp` starts, and frees it after `seconds`.
fn hold_start_lock(registration: &Path, seconds: u64) -> std::thread::JoinHandle<()> {
    let lock_path = registration.with_extension("lock");
    let directory = lock_path.parent().unwrap();
    private_directories(directory);
    let mut options = std::fs::OpenOptions::new();
    options.write(true).create(true).truncate(false);
    #[cfg(unix)]
    std::os::unix::fs::OpenOptionsExt::mode(&mut options, 0o600);
    let file = options.open(&lock_path).unwrap();
    file.lock().expect("take the lock");
    std::thread::spawn(move || {
        std::thread::sleep(Duration::from_secs(seconds));
        drop(file);
    })
}

/// The registration directory and the one above it, as the daemon makes them: only
/// the current user may reach them.
fn private_directories(directory: &Path) {
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::create_dir_all(directory).unwrap();
        for level in [directory.parent().unwrap(), directory] {
            std::fs::set_permissions(level, std::fs::Permissions::from_mode(0o700)).unwrap();
        }
    }
    #[cfg(windows)]
    for level in [directory.parent().unwrap(), directory] {
        if !level.exists() {
            oxabl_sys::security::create_private_dir(level).unwrap();
        }
    }
}

#[test]
fn a_daemon_that_never_serves_ends_the_wait_at_the_limit_and_is_named() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), &format!("ws-{HUNG}"));
    let mut session = Session::launch(&root, json!({}));
    // The daemon holds for longer than this wait for the exit.
    let status = session.wait_exit(wait::HANG_LIMIT);
    let stderr = session.stderr();
    let daemon = named_daemon(&stderr);

    let status = status.unwrap_or_else(|| {
        panic!("`oxabl lsp` is still waiting long after a limit of 4 s: {stderr}")
    });
    assert!(!status.success(), "the start failed: {stderr}");
    assert!(stderr.contains(RAN_OUT), "the wait ran out: {stderr}");
    let pid = daemon.as_ref().expect("the message names the daemon").0;
    assert!(
        stderr.contains("still runs after 4 s")
            && stderr.contains(&format!("`{}`", stop_command(pid))),
        "the message names the daemon and how to stop it: {stderr}"
    );
    assert!(
        alive(pid),
        "the daemon is left running, as the message says"
    );
}

/// A daemon that accepts the connection and never answers `initialize` ends the wait
/// at the limit, with the daemon named, and is not asked again.
#[test]
fn a_daemon_that_never_answers_initialize_ends_the_wait_at_the_limit_and_is_named() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), &format!("ws-{SILENT}"));
    let mut session = Session::launch(&root, json!({}));
    // The daemon holds for longer than this wait for the exit.
    let status = session.wait_exit(wait::HANG_LIMIT);
    let stderr = session.stderr();
    let daemon = named_daemon(&stderr);

    let status = status.unwrap_or_else(|| {
        panic!("`oxabl lsp` is still waiting long after a limit of 4 s: {stderr}")
    });
    assert!(!status.success(), "the wait failed: {stderr}");
    let pid = daemon.as_ref().expect("the message names the daemon").0;
    assert!(
        stderr.contains("did not answer `initialize` within 4 s")
            && stderr.contains(&format!("`{}`", stop_command(pid))),
        "the message names the daemon and how to stop it: {stderr}"
    );
    assert_eq!(
        stderr.matches("did not answer `initialize`").count(),
        1,
        "a daemon that did not answer is not asked again: {stderr}"
    );
    assert!(
        alive(pid),
        "the daemon is left running, as the message says"
    );
}

#[cfg(unix)]
/// A client that cannot read the registration of a daemon that is starting says so
/// when the wait ends, and does not only say that the daemon runs.
#[test]
fn a_wait_that_ends_with_a_running_daemon_names_what_the_client_could_not_read() {
    use std::os::unix::fs::PermissionsExt;

    // The limit is far longer than the start needs on any machine; the wait ends a
    // short time after the directory changes.
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(
        parent.path(),
        "ws-OXABL-TEST-HOLD=daemon.ready@60000-OXABL-TEST-LIMIT@10000",
    );
    let mut session = Session::launch(&root, json!({}));
    // The daemon has bound its socket and waits before it registers.
    let socket = session.registration_path().with_extension("sock");
    wait::until("the daemon binds its socket", || socket.exists());
    // A directory that the daemon would not have created makes every look for it
    // undecided.
    let directory = socket.parent().unwrap();
    std::fs::set_permissions(directory, std::fs::Permissions::from_mode(0o755)).unwrap();
    assert!(
        session.wait_exit(Duration::ZERO).is_none(),
        "the wait ended before the directory changed: {}",
        session.stderr()
    );

    let status = session.wait_exit(wait::HANG_LIMIT);
    let stderr = session.stderr();
    let _daemon = named_daemon(&stderr);

    assert!(status.is_some_and(|status| !status.success()), "{stderr}");
    let verdict = stderr
        .lines()
        .find(|line| line.contains("still runs after"))
        .unwrap_or_else(|| panic!("the wait ends with the daemon still running: {stderr}"));
    assert!(
        verdict.contains("ignoring any daemon registration"),
        "the final message gives the reason that the registration was not read: {verdict}"
    );
}

#[cfg(unix)]
/// A started daemon that exits while the client cannot read the registration is
/// reported at once, with its exit, and not as a wait that ran out.
#[test]
fn a_daemon_that_exits_while_its_registration_is_unreadable_is_reported_at_once() {
    use std::os::unix::fs::PermissionsExt;

    let parent = tempfile::tempdir().unwrap();
    let root = workspace(
        parent.path(),
        "ws-OXABL-TEST-HOLD=daemon.ready@4000-OXABL-TEST-PANIC=daemon.ready-OXABL-TEST-LIMIT@30000",
    );
    let mut session = Session::launch(&root, json!({}));
    let socket = session.registration_path().with_extension("sock");
    wait::until("the daemon binds its socket", || socket.exists());
    let directory = socket.parent().unwrap();
    std::fs::set_permissions(directory, std::fs::Permissions::from_mode(0o755)).unwrap();
    // The daemon holds for 4 s, then writes its panic and exits.
    assert!(
        !session.stderr().contains("injected test panic"),
        "the daemon panicked before the directory changed: {}",
        session.stderr()
    );

    let status = session.wait_exit(wait::HANG_LIMIT);
    let stderr = session.stderr();
    assert!(status.is_some_and(|status| !status.success()), "{stderr}");
    assert!(
        !stderr.contains(RAN_OUT),
        "the exit ends the wait, not its time: {stderr}"
    );
    let verdict = stderr
        .lines()
        .rfind(|line| line.starts_with("oxabl lsp: "))
        .unwrap_or_default();
    assert!(
        verdict.contains("exited (exit status: 101) before it served the root"),
        "the final message names the exit of the daemon: {stderr}"
    );
    assert!(
        verdict.contains("ignoring any daemon registration"),
        "the final message gives what the last look said: {verdict}"
    );
    assert!(
        stderr.contains("injected test panic"),
        "the error of the daemon is shown: {stderr}"
    );
}

/// While another process holds the start lock, the daemons that `oxabl lsp` starts
/// lose it. Only the first one writes to the editor's log, and the server is served
/// once the lock is free.
#[test]
fn a_wait_for_the_start_lock_writes_its_refusal_once() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let holder = std::cell::RefCell::new(None);
    let mut session = Session::launch_after(&root, json!({}), |registration| {
        *holder.borrow_mut() = Some(hold_start_lock(registration, 4));
    });
    session.initialized = session.wait_for(|m| m["id"] == json!(0) && m.get("method").is_none());
    assert!(
        session.initialized["result"]["capabilities"].is_object(),
        "the server answers once the lock is free: {}",
        session.initialized
    );
    holder.borrow_mut().take().unwrap().join().unwrap();
    let refusals = session.stderr().matches("holds the start lock").count();
    assert_eq!(
        refusals,
        1,
        "the refusal of the daemon is written once, not for each restart: {}",
        session.stderr()
    );
}

/// The daemon that `oxabl lsp` restarts once the lock is free can fail for a reason of
/// its own. Its error is shown, and the first daemon's refusal does not stand in for it.
#[test]
fn a_restarted_daemon_that_fails_shows_its_own_error() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws-OXABL-TEST-PANIC=daemon.ready");
    let holder = std::cell::RefCell::new(None);
    let mut session = Session::launch_after(&root, json!({}), |registration| {
        *holder.borrow_mut() = Some(hold_start_lock(registration, 2));
    });
    let status = session.wait_exit(wait::HANG_LIMIT);
    let stderr = session.stderr();
    holder.borrow_mut().take().unwrap().join().unwrap();

    assert!(status.is_some_and(|status| !status.success()), "{stderr}");
    assert!(
        stderr.contains("injected test panic"),
        "the error of the restarted daemon is shown: {stderr}"
    );
    assert!(
        !stderr.contains("if you are sure nothing is starting"),
        "no text advises to remove a lock that a process holds: {stderr}"
    );
}

/// A daemon that a restart started serves other editors after the editor that started
/// it has closed, also when it writes to stderr then: the read end of its stderr was
/// that editor's and is closed.
#[test]
fn a_restarted_daemon_outlives_the_client_that_started_it() {
    let parent = tempfile::tempdir().unwrap();
    let runtime = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let launch = || Launch {
        runtime: Some(runtime.path()),
        ..Launch::default()
    };

    // Client A finds the start lock held, so the daemon that serves it is a restart.
    let holder = std::cell::RefCell::new(None);
    let mut first = Session::launch_with(
        &root,
        json!({}),
        Launch {
            stderr_pipe: true,
            ..launch()
        },
        |registration| *holder.borrow_mut() = Some(hold_start_lock(registration, 2)),
    );
    first.initialized = first.wait_for(|m| m["id"] == json!(0) && m.get("method").is_none());
    holder.borrow_mut().take().unwrap().join().unwrap();
    let pid = first.daemon_pid().expect("a daemon serves client A");
    let _daemon = KillOnDrop(pid);
    #[cfg(target_os = "linux")]
    let log = first.registration_path().with_extension("log");
    first.end_client();
    drop(first);
    // The daemon sees that the reader of its stderr has gone and writes to its log
    // from then on.
    #[cfg(target_os = "linux")]
    {
        let fd = format!("/proc/{pid}/fd/2");
        wait::until("the daemon moves its stderr to its log", || {
            std::fs::read_link(&fd).ok() == Some(log.clone())
        });
    }

    let (mut second, _) =
        Session::launch_with(&root, json!({}), launch(), |_| {}).await_initialize();
    assert_eq!(
        second.daemon_pid(),
        Some(pid),
        "client B is served by the daemon that client A started"
    );
    // The analysis of this buffer panics, and the daemon writes that to stderr.
    let failing = root.join("fails.p");
    second.open(
        &failing,
        &format!("/* OXABL-TEST-PANIC:lsp.diagnostics */\n{MAIN}"),
    );
    let main = root.join("main.p");
    second.open(&main, MAIN);
    let published = second.wait_for(|m| m["method"] == "textDocument/publishDiagnostics");
    assert_eq!(
        published["params"]["uri"],
        json!(file_uri(&main)),
        "the buffer whose analysis panics publishes nothing"
    );
    let answer = second.request(
        "textDocument/documentSymbol",
        json!({"textDocument": {"uri": file_uri(&main)}}),
    );
    assert!(
        answer["result"].to_string().contains("cName"),
        "client B is still served after the daemon wrote to a closed stderr: {answer}"
    );
    assert!(alive(pid), "the daemon still runs");
}

/// A daemon that aborts, as on a stack overflow that no panic guard can stop, still
/// gets its last line to the editor's log, also when the editor reads slowly: stderr
/// is written at once, not through a copy that the abort ends.
#[test]
fn the_last_line_of_a_daemon_that_aborts_reaches_the_editor() {
    let parent = tempfile::tempdir().unwrap();
    let root = workspace(parent.path(), "ws");
    let launch = Launch {
        stderr_pipe: true,
        ..Launch::default()
    };
    let (mut session, _) =
        Session::launch_with(&root, json!({}), launch, |_| {}).await_initialize();
    let path = root.join("aborts.p");
    session.open(
        &path,
        &format!("/* OXABL-TEST-ABORT:lsp.diagnostics */\n{MAIN}"),
    );
    let stderr = session.read_stderr_slowly(Duration::from_secs(30));
    let status = session.wait_exit(wait::HANG_LIMIT);
    let tail = &stderr[stderr.len().saturating_sub(400)..];
    assert!(
        status.is_some_and(|status| !status.success()),
        "`oxabl lsp` ends when its daemon aborts: {tail}"
    );
    assert!(
        stderr.contains("injected test abort at lsp.diagnostics"),
        "the last line of the daemon reaches the editor ({} bytes read): {tail}",
        stderr.len()
    );
}
