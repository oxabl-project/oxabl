//! End-to-end smoke test for the launchable `oxabl daemon` artifact (U7).

use crate::common::wait;
use crate::session::{self, Session};

use std::io::{BufRead, BufReader, ErrorKind, Read, Write};
use std::path::Path;
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::Duration;

use oxabl_daemon::ipc::{Endpoint, Stream};
use oxabl_daemon_protocol::{
    CONTRACT_VERSION, ClientKind, HandshakeRequest, HandshakeResponse, Registration, method,
};
use serde_json::{Value, json};

const OXABL_BIN: &str = env!("CARGO_BIN_EXE_oxabl");

struct ChildGuard(Child);

impl Drop for ChildGuard {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

/// Every base-directory variable, pointed at one temporary directory.
///
/// A spawned daemon inherits this process's environment, so overriding only
/// `XDG_CACHE_HOME` would leave it registering under the developer's real
/// `XDG_RUNTIME_DIR` — which now wins — and these tests would spawn daemons that
/// register outside the sandbox they think they are in.
fn isolated_base(base: &std::path::Path) -> [(&'static str, &std::path::Path); 5] {
    [
        ("XDG_RUNTIME_DIR", base),
        ("XDG_CACHE_HOME", base),
        ("HOME", base),
        // What Windows reads in their place.
        ("LOCALAPPDATA", base),
        ("USERPROFILE", base),
    ]
}

/// A connection to the daemon that `registration` names: a socket on Unix and a
/// named pipe on Windows.
pub(crate) fn connect(registration: &Registration) -> std::io::Result<Stream> {
    Stream::connect(&Endpoint::from_path(std::path::Path::new(
        &registration.socket_path,
    )))
}

/// The message that the daemon of `session` answers `oxabl/impact` with, for
/// each of `subjects`, on a connection of its own.
pub(crate) fn daemon_impacts(session: &Session, root: &Path, subjects: &[Value]) -> Vec<Value> {
    let bytes = std::fs::read(session.registration_path()).expect("a registration");
    let registration: Registration = serde_json::from_slice(&bytes).expect("a registration");
    let mut stream = connect(&registration).expect("connect to the daemon");
    stream
        .set_read_timeout(Some(Duration::from_secs(60)))
        .expect("set a bounded read");
    send_handshake(&mut stream, 0, root);
    let mut reader = BufReader::new(stream);
    let answer_to = |reader: &mut BufReader<_>, id: usize| -> Value {
        loop {
            let frame = try_read_frame(reader).expect("an answer of the daemon");
            let message: Value = serde_json::from_str(&frame).expect("JSON");
            if message["id"] == json!(id) && message.get("method").is_none() {
                return message;
            }
        }
    };
    answer_to(&mut reader, 0);
    let ask = |(index, subject): (usize, &Value)| {
        let request = json!({
            "jsonrpc": "2.0", "id": index + 1, "method": method::IMPACT,
            "params": {"subject": subject}
        });
        write_frame(reader.get_mut(), &request.to_string());
        answer_to(&mut reader, index + 1)
    };
    subjects.iter().enumerate().map(ask).collect()
}

/// The command that a message names for ending the process `pid`.
fn stop_command(pid: u32) -> String {
    if cfg!(windows) {
        format!("taskkill /PID {pid}")
    } else {
        format!("kill {pid}")
    }
}

#[test]
fn a_client_with_no_daemon_launches_the_artifact_and_connects() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());

    assert!(
        !registration_path.exists(),
        "the test starts without a daemon"
    );
    let child = Command::new(OXABL_BIN)
        .arg("daemon")
        .arg(root.path())
        .envs(isolated_base(cache.path()))
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .expect("launch `oxabl daemon`");
    let _child = ChildGuard(child);

    wait::poll(|| registration_path.exists());
    let registration: Registration = serde_json::from_slice(
        &std::fs::read(&registration_path).expect("the daemon writes its registration"),
    )
    .expect("the registration is valid JSON");

    let mut stream = connect(&registration).expect("connect to the launched daemon's socket");
    stream
        .set_read_timeout(Some(Duration::from_secs(10)))
        .expect("set a bounded read");
    let request = serde_json::json!({
        "jsonrpc": "2.0",
        "id": 1,
        "method": method::HANDSHAKE,
        "params": HandshakeRequest::new(ClientKind::Desktop, root.path().to_string_lossy()),
    });
    write_frame(&mut stream, &request.to_string());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut stream)).expect("a JSON-RPC response");
    let handshake: HandshakeResponse =
        serde_json::from_value(response["result"].clone()).expect("a handshake response");

    assert_eq!(handshake.contract_version, CONTRACT_VERSION);
    assert_eq!(handshake.connected_clients, 1);
    // The daemon names its root in the canonical form.
    let canonical = oxabl_common::canonical_path(root.path()).expect("the root exists");
    assert_eq!(handshake.workspace_root, canonical.to_string_lossy());
}

#[test]
fn the_editor_joins_the_existing_daemon_and_leaves_desktop_connected() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());

    let daemon = Command::new(OXABL_BIN)
        .arg("daemon")
        .arg(root.path())
        .envs(isolated_base(cache.path()))
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .expect("launch the daemon");
    let daemon = ChildGuard(daemon);
    let registration = wait_for_registration(&registration_path);

    let mut desktop = connect(&registration).expect("connect desktop");
    desktop
        .set_read_timeout(Some(Duration::from_secs(10)))
        .expect("bound desktop reads");
    send_handshake(&mut desktop, 1, root.path());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut desktop)).expect("desktop handshake response");
    assert_eq!(response["result"]["connected_clients"], 1);

    let mut editor = Command::new(OXABL_BIN)
        .arg("lsp")
        .envs(isolated_base(cache.path()))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("launch the editor shim");
    let mut editor_in = editor.stdin.take().expect("editor stdin");
    let mut editor_out = editor.stdout.take().expect("editor stdout");
    let initialize = serde_json::json!({
        "jsonrpc": "2.0",
        "id": 10,
        "method": "initialize",
        "params": {
            "processId": null,
            "rootUri": session::file_uri(root.path()),
            "capabilities": {}
        }
    });
    write_frame(&mut editor_in, &initialize.to_string());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut editor_out)).expect("LSP initialize response");
    assert_eq!(response["id"], 10);
    let initialized = serde_json::json!({"jsonrpc": "2.0", "method": "initialized", "params": {}});
    write_frame(&mut editor_in, &initialized.to_string());
    let registration_request: serde_json::Value =
        serde_json::from_str(&read_frame(&mut editor_out))
            .expect("dynamic file-watcher registration request");
    let registration_response = serde_json::json!({
        "jsonrpc": "2.0",
        "id": registration_request["id"],
        "result": null
    });
    write_frame(&mut editor_in, &registration_response.to_string());

    let mut observer = connect(&registration).expect("connect observer");
    observer
        .set_read_timeout(Some(Duration::from_secs(10)))
        .expect("bound observer reads");
    send_handshake(&mut observer, 2, root.path());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut observer)).expect("observer handshake response");
    assert_eq!(response["result"]["connected_clients"], 3);
    assert_eq!(
        registration.pid,
        daemon.0.id(),
        "no second daemon was started"
    );
    drop(observer);
    assert!(editor.try_wait().expect("check editor shim").is_none());

    let shutdown = serde_json::json!({
        "jsonrpc": "2.0",
        "id": 11,
        "method": "shutdown",
        "params": null
    });
    write_frame(&mut editor_in, &shutdown.to_string());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut editor_out)).expect("LSP shutdown response");
    assert_eq!(response["id"], 11);
    let exit = serde_json::json!({"jsonrpc": "2.0", "method": "exit", "params": null});
    write_frame(&mut editor_in, &exit.to_string());
    drop(editor_in);
    assert!(editor.wait().expect("wait for editor shim").success());

    let freshness = serde_json::json!({
        "jsonrpc": "2.0",
        "id": 3,
        "method": method::FRESHNESS,
        "params": {}
    });
    write_frame(&mut desktop, &freshness.to_string());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut desktop)).expect("freshness response");
    assert_eq!(
        response["id"], 3,
        "desktop remains served after editor exit"
    );
}

/// Two daemon *processes* racing for one root: one serves it and the other exits with
/// a message that names the state it actually found.
///
/// Across processes, so the lock is doing the work the kernel does for it rather than
/// something a single process could have arranged. The loser must not claim the root
/// is free, and it must not claim a daemon serves it when the winner is still binding
/// — either sentence is fine, a wrong one is not.
#[test]
fn two_daemon_processes_racing_for_one_root_leave_one_serving() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());

    let launch = || {
        Command::new(OXABL_BIN)
            .arg("daemon")
            .arg(root.path())
            .envs(isolated_base(cache.path()))
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::piped())
            .spawn()
            .expect("launch a daemon")
    };
    let first = ChildGuard(launch());
    let second = ChildGuard(launch());

    // Exactly one of the two is still running once the dust settles, and the other
    // has failed with a refusal.
    let mut candidates = [first, second];
    let mut exited = None;
    wait::until("one of two daemons racing for one root is refused", || {
        exited = candidates
            .iter_mut()
            .position(|child| child.0.try_wait().expect("poll a daemon").is_some());
        exited.is_some()
    });
    let loser = exited.expect("the wait ends with a loser");

    let status = candidates[loser].0.wait().expect("reap the loser");
    assert!(!status.success(), "the refused daemon must fail");
    let mut stderr = String::new();
    candidates[loser]
        .0
        .stderr
        .take()
        .expect("the loser's stderr")
        .read_to_string(&mut stderr)
        .expect("read the loser's stderr");
    assert!(
        stderr.contains("already serves")
            || stderr.contains("is starting")
            || stderr.contains("start lock"),
        "the refusal must name the state it found: {stderr}"
    );

    let winner = 1 - loser;
    assert!(
        candidates[winner]
            .0
            .try_wait()
            .expect("poll the winner")
            .is_none(),
        "the winner must still be serving"
    );
    let registration = wait_for_registration(&registration_path);
    assert_eq!(
        registration.pid,
        candidates[winner].0.id(),
        "the registration must belong to the daemon that is still running"
    );
}

#[test]
fn a_daemon_exit_mid_session_is_reported_by_the_editor_shim() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());

    let mut daemon = Command::new(OXABL_BIN)
        .arg("daemon")
        .arg(root.path())
        .envs(isolated_base(cache.path()))
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .expect("launch the daemon");
    let _registration = wait_for_registration(&registration_path);

    let mut editor = Command::new(OXABL_BIN)
        .arg("lsp")
        .envs(isolated_base(cache.path()))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("launch the editor shim");
    let mut editor_in = editor.stdin.take().expect("editor stdin");
    let mut editor_out = editor.stdout.take().expect("editor stdout");
    let initialize = serde_json::json!({
        "jsonrpc": "2.0",
        "id": 20,
        "method": "initialize",
        "params": {
            "processId": null,
            "rootUri": session::file_uri(root.path()),
            "capabilities": {}
        }
    });
    write_frame(&mut editor_in, &initialize.to_string());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut editor_out)).expect("LSP initialize response");
    assert_eq!(response["id"], 20);

    daemon.kill().expect("stop the daemon mid-session");
    daemon.wait().expect("reap the daemon");
    let status = wait::exited_within(&mut editor, wait::HANG_LIMIT)
        .expect("the editor shim reports that the daemon exited");
    let mut stderr = String::new();
    editor
        .stderr
        .take()
        .expect("editor stderr")
        .read_to_string(&mut stderr)
        .expect("read editor stderr");
    assert!(!status.success());
    assert!(
        stderr.contains("daemon exited during the editor session"),
        "the failure names the daemon exit: {stderr}"
    );
    // A killed daemon wrote nothing about it, and the report says where it looked.
    assert!(
        stderr.contains("It wrote no reason to") && stderr.contains(".log"),
        "the report names the empty log: {stderr}"
    );
}

/// No daemon can bind a socket path over the limit, so a client says so itself, with
/// the path, its length and what to change, and starts no daemon.
#[cfg(unix)]
#[test]
fn a_socket_path_over_the_limit_ends_the_client_at_once() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let base = cache.path().join("d".repeat(120));
    std::fs::create_dir(&base).expect("a long base directory");

    let mut editor = Editor::start(root.path(), &base);
    let status = wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT)
        .expect("the editor shim gives up");
    assert!(!status.success());
    let stderr = editor.stderr(Duration::from_secs(5));
    let registration = registration_path_in(root.path(), &base);
    let socket = registration.with_extension("sock");
    for part in [
        format!("{} bytes and the limit is 107", socket.as_os_str().len()),
        socket.display().to_string(),
        "XDG_RUNTIME_DIR".to_string(),
        "TMPDIR".to_string(),
    ] {
        assert!(stderr.contains(&part), "the error names `{part}`: {stderr}");
    }
    assert!(
        !stderr.contains("oxabl daemon:"),
        "the client starts no daemon: {stderr}"
    );
}

/// An upgrade leaves the old daemon running: the editor's new language server must
/// stop it and serve the root from a daemon of its own build. The old daemon read
/// `oxabl.toml` with its own rules, so joining it rejected settings the new build
/// knows.
#[test]
fn an_editor_replaces_a_daemon_of_an_older_version() {
    editor_replaces_an_older_daemon("0.0.1", |registration| {
        registration["daemon_version"] = serde_json::json!("0.0.1");
    });
}

/// The same for a daemon older than the version in the registration: its
/// registration has no `daemon_version`, and it speaks contract 4.
#[test]
fn an_editor_replaces_a_daemon_older_than_the_build_field() {
    editor_replaces_an_older_daemon("unknown, older version", |registration| {
        let fields = registration.as_object_mut().expect("a registration object");
        fields.remove("daemon_version");
        fields.insert("contract_version".to_string(), serde_json::json!(4));
    });
}

/// Start a real daemon, rewrite its registration the way an older build wrote it,
/// then start `oxabl lsp` on the root as an editor does after an upgrade. The old
/// daemon stays unreaped until the editor is answered, as under a parent that does
/// not wait for it.
fn editor_replaces_an_older_daemon(
    old_version: &str,
    as_older_build: impl FnOnce(&mut serde_json::Value),
) {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());
    let mut old = ChildGuard(launch_daemon(root.path(), cache.path()));
    let old_pid = old.0.id();
    assert_eq!(wait_for_registration(&registration_path).pid, old_pid);
    rewrite_registration(&registration_path, as_older_build);

    let editor = Editor::start(root.path(), cache.path());
    let (notifications, response) =
        editor.initialize_with_notifications(&registration_path, old_pid);
    assert_eq!(response["id"], 10);
    assert!(
        notifications.iter().any(|notification| {
            notification["method"] == "window/logMessage"
                && notification["params"]["message"]
                    .as_str()
                    .is_some_and(|message| {
                        message.contains(old_version)
                            && message.contains(env!("CARGO_PKG_VERSION"))
                            && message.contains("Stopped it")
                    })
        }),
        "the editor's log names the replaced daemon and both versions: {notifications:?}"
    );

    let replacement = wait_for_registration(&registration_path);
    let _replacement = (replacement.pid != old_pid).then(|| PidGuard(replacement.pid));
    assert!(
        wait::exited_within(&mut old.0, wait::HANG_LIMIT).is_some(),
        "the daemon of the older build must be stopped"
    );
    assert_ne!(
        replacement.pid, old_pid,
        "a daemon of this build serves the root"
    );
    assert_eq!(replacement.contract_version, CONTRACT_VERSION);
    assert_eq!(
        replacement.daemon_version,
        env!("CARGO_PKG_VERSION"),
        "the replacement names the binary's version"
    );
}

/// A copy of the `oxabl` binary under `dir`, written `age` ago, with `padding`
/// appended. The padding changes the bytes and so the build; an executable ignores
/// bytes after its last segment, so every copy runs as `oxabl` does.
fn binary_copy(
    dir: &std::path::Path,
    name: &str,
    padding: &[u8],
    age: Duration,
) -> std::path::PathBuf {
    binary_copy_at(dir, name, padding, std::time::SystemTime::now() - age)
}

/// As `binary_copy`, written at the given time.
fn binary_copy_at(
    dir: &std::path::Path,
    name: &str,
    padding: &[u8],
    written: std::time::SystemTime,
) -> std::path::PathBuf {
    // Windows runs a file only with an executable extension.
    let path = if cfg!(windows) {
        dir.join(format!("{name}.exe"))
    } else {
        dir.join(name)
    };
    std::fs::copy(OXABL_BIN, &path).expect("copy the oxabl binary");
    let mut file = std::fs::OpenOptions::new()
        .append(true)
        .open(&path)
        .expect("open the copy");
    file.write_all(padding).expect("pad the copy");
    file.set_modified(written).expect("date the copy");
    drop(file);
    crate::common::wait_until_startable(&path);
    path
}

/// The notifications of an editor's log that name the replaced daemon's build, the
/// client's build and that the daemon was stopped.
fn log_names_both_builds(
    notifications: &[serde_json::Value],
    old_build: &str,
    new_build: &str,
) -> bool {
    notifications.iter().any(|notification| {
        notification["method"] == "window/logMessage"
            && notification["params"]["message"]
                .as_str()
                .is_some_and(|message| {
                    message.contains(&format!("(build {old_build})"))
                        && message.contains(&format!("(build {new_build})"))
                        && message.contains("Stopped it")
                })
    })
}

/// An upgrade that keeps the version number, as every development build does: the
/// editor's new language server must stop the daemon of the old build. A second
/// editor still on the old build then leaves the new daemon alone, so two editors on
/// two builds do not replace each other's daemon in turn.
#[test]
fn an_editor_replaces_a_daemon_of_another_build_of_the_same_version() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let binaries = tempfile::tempdir().expect("a directory for the binaries");
    let old_binary = binary_copy(
        binaries.path(),
        "oxabl-old",
        b"old",
        Duration::from_secs(7200),
    );
    let new_binary = binary_copy(
        binaries.path(),
        "oxabl-new",
        b"new",
        Duration::from_secs(60),
    );
    let registration_path = registration_path_in(root.path(), cache.path());
    let mut old = ChildGuard(launch_daemon_from(&old_binary, root.path(), cache.path()));
    let old_pid = old.0.id();
    let old_registration = wait_for_registration(&registration_path);
    assert_eq!(old_registration.pid, old_pid);
    assert_eq!(old_registration.daemon_version, env!("CARGO_PKG_VERSION"));
    assert!(
        !old_registration.build.is_empty(),
        "a daemon names its build"
    );

    let editor = Editor::start_binary(&new_binary, root.path(), cache.path(), &[]);
    let (notifications, response) =
        editor.initialize_with_notifications(&registration_path, old_pid);
    assert_eq!(response["id"], 10);
    let replacement = wait_for_registration(&registration_path);
    let _replacement = (replacement.pid != old_pid).then(|| PidGuard(replacement.pid));
    assert_ne!(
        replacement.pid, old_pid,
        "a daemon of the new build serves the root"
    );
    assert_ne!(replacement.build, old_registration.build);
    assert_eq!(replacement.daemon_version, old_registration.daemon_version);
    assert!(
        log_names_both_builds(&notifications, &old_registration.build, &replacement.build),
        "the editor's log names both builds: {notifications:?}"
    );
    assert!(
        wait::exited_within(&mut old.0, wait::HANG_LIMIT).is_some(),
        "the daemon of the old build must be stopped"
    );
    // The old daemon's other clients read why it ended: a signal left it no line.
    let log = std::fs::read_to_string(registration_path.with_extension("log"))
        .expect("the daemon keeps a log");
    assert!(
        log.contains("stopped this daemon"),
        "the log names who stopped the daemon: {log}"
    );

    let mut stale_editor = Editor::start_binary(&old_binary, root.path(), cache.path(), &[]);
    let status = wait::exited_within(&mut stale_editor.child.0, wait::HANG_LIMIT)
        .expect("an editor on the old build gives up");
    assert!(!status.success());
    let stderr = stale_editor.stderr(Duration::from_secs(5));
    assert!(
        stderr.contains("not older") && stderr.contains(&replacement.build),
        "the refusal names the newer build: {stderr}"
    );
    assert_eq!(
        wait_for_registration(&registration_path).pid,
        replacement.pid,
        "the daemon of the newer build stays"
    );
}

/// Two builds of the `oxabl` binary and one root whose path holds the client of the
/// newer build for some seconds at one step of a take-over.
struct TwoBuilds {
    _parent: tempfile::TempDir,
    cache: tempfile::TempDir,
    root: std::path::PathBuf,
    old_binary: std::path::PathBuf,
    new_binary: std::path::PathBuf,
    registration_path: std::path::PathBuf,
}

impl TwoBuilds {
    /// `hold` is the site and the time, such as `lsp.takeover@5000`.
    fn new(hold: &str) -> Self {
        let parent = tempfile::tempdir().expect("a parent directory");
        let cache = tempfile::tempdir().expect("a cache root");
        // A Windows file name cannot hold `:`.
        let separator = if cfg!(windows) { '=' } else { ':' };
        let root = parent
            .path()
            .join(format!("ws-OXABL-TEST-HOLD{separator}{hold}"));
        std::fs::create_dir(&root).expect("create the workspace root");
        let age = Duration::from_secs;
        let old_binary = binary_copy(parent.path(), "oxabl-old", b"old", age(7200));
        let new_binary = binary_copy(parent.path(), "oxabl-new", b"new", age(60));
        let registration_path = registration_path_in(&root, cache.path());
        TwoBuilds {
            _parent: parent,
            cache,
            root,
            old_binary,
            new_binary,
            registration_path,
        }
    }

    fn editor(&self, binary: &std::path::Path) -> Editor {
        Editor::start_binary(binary, &self.root, self.cache.path(), &[])
    }

    /// An editor of the older build with its session, then one of the newer build.
    /// Returns once the older one has ended, because its daemon was stopped.
    fn take_over(&self) -> (Registration, Editor) {
        let mut old = self.editor(&self.old_binary);
        assert!(old.answer()["result"]["capabilities"].is_object());
        let old_daemon = wait_for_registration(&self.registration_path);
        let newer = self.editor(&self.new_binary);
        assert!(
            wait::exited_within(&mut old.child.0, wait::HANG_LIMIT).is_some(),
            "the newer build stops the older daemon"
        );
        let said = old.stderr(Duration::from_secs(5));
        assert!(
            said.contains("reload the window"),
            "the running older client says to reload: {said}"
        );
        (old_daemon, newer)
    }
}

/// An update leaves one window on the old build and one on the new, on one root. The
/// old window's editor starts its server again as soon as its daemon is stopped. The
/// newer build keeps the root, and the older client says to reload.
#[test]
fn a_newer_build_keeps_the_root_when_the_older_client_restarts() {
    let builds = TwoBuilds::new("lsp.takeover@5000");
    let (old_daemon, newer) = builds.take_over();

    let mut restarted = builds.editor(&builds.old_binary);
    let (notifications, response) = restarted.frames(wait::HANG_LIMIT);
    let response = response.expect("the older client answers initialize");
    assert_eq!(
        response["error"]["data"]["oxablReason"], "newerBuild",
        "the older client is told of the newer build: {response}"
    );
    let message = response["error"]["message"].as_str().unwrap_or_default();
    assert!(
        message.contains("reload the window") && message.contains("(build "),
        "{message}"
    );
    assert!(
        notifications
            .iter()
            .any(|notification| notification["method"] == "window/showMessage"),
        "an editor that does not show the error itself gets a message: {notifications:?}"
    );
    let status = wait::exited_within(&mut restarted.child.0, wait::HANG_LIMIT)
        .expect("the older client ends");
    assert!(!status.success());

    let answer = newer.answer();
    assert!(
        answer["result"]["capabilities"].is_object(),
        "the newer client has its session: {answer}"
    );
    let replacement = wait_for_registration(&builds.registration_path);
    let _replacement = PidGuard(replacement.pid);
    assert_ne!(replacement.build, old_daemon.build);
    assert!(
        !builds.registration_path.with_extension("marker").exists(),
        "the daemon of the newer build removes the marker"
    );

    // Later, against the registered daemon, and from an editor that shows the error
    // itself: the same answer, and no second message.
    let shows = Editor::initializing(
        &builds.old_binary,
        &builds.root,
        builds.cache.path(),
        &[],
        serde_json::json!({"showsNewerBuild": true}),
    );
    let (notifications, response) = shows.frames(wait::HANG_LIMIT);
    let response = response.expect("the older client answers initialize");
    assert_eq!(response["error"]["data"]["oxablReason"], "newerBuild");
    assert!(
        !notifications
            .iter()
            .any(|notification| notification["method"] == "window/showMessage"),
        "one message, shown by the editor: {notifications:?}"
    );
}

/// A released older build reads no marker, so its restarted client can start its
/// daemon first. The newer client stops that one too and keeps the root.
#[test]
fn a_newer_build_takes_over_again_from_a_client_that_knows_no_marker() {
    let builds = TwoBuilds::new("lsp.takeover@5000");
    let (old_daemon, newer) = builds.take_over();
    // What such a client sees: no marker.
    let _ = std::fs::remove_file(builds.registration_path.with_extension("marker"));
    let mut restarted = builds.editor(&builds.old_binary);
    assert!(
        restarted.answer()["result"]["capabilities"].is_object(),
        "a client that knows no marker takes the start lock first"
    );

    let answer = newer.answer();
    assert!(
        answer["result"]["capabilities"].is_object(),
        "the newer client has its session: {answer}"
    );
    let replacement = wait_for_registration(&builds.registration_path);
    let _replacement = PidGuard(replacement.pid);
    assert_ne!(replacement.build, old_daemon.build);
    assert!(
        wait::exited_within(&mut restarted.child.0, wait::HANG_LIMIT).is_some(),
        "the second older daemon is stopped"
    );
}

/// Two windows reload after an update, so two clients of the newer build find the
/// older daemon. One replaces it before the other signals it: the other joins the new
/// daemon and does not report the old one as one that it could not stop.
#[test]
fn a_second_newer_client_joins_when_the_older_daemon_is_already_replaced() {
    let builds = TwoBuilds::new("lsp.stop@5000");
    let mut old = builds.editor(&builds.old_binary);
    assert!(old.answer()["result"]["capabilities"].is_object());
    let old_daemon = wait_for_registration(&builds.registration_path);

    let first = builds.editor(&builds.new_binary);
    // The first client claims the root just before it holds.
    let marker = builds.registration_path.with_extension("marker");
    wait::until("the newer client claims the root", || marker.exists());
    let second = builds.editor(&builds.new_binary);

    let answer = first.answer();
    assert!(answer["result"]["capabilities"].is_object(), "{answer}");
    let replacement = wait_for_registration(&builds.registration_path);
    let _replacement = PidGuard(replacement.pid);
    assert_ne!(replacement.build, old_daemon.build);
    let (_, response) = second.frames(wait::HANG_LIMIT);
    let response = response.unwrap_or_else(|| {
        panic!(
            "the second client has no session: {}",
            second.stderr(Duration::from_secs(5))
        )
    });
    assert!(response["result"]["capabilities"].is_object(), "{response}");
    assert!(wait::exited_within(&mut old.child.0, wait::HANG_LIMIT).is_some());
}

/// A released client tries three times in one process, and its editor starts it four
/// more times. So one old window can start thirteen daemons while the newer client
/// takes over, and the newer client outlasts all of them. The newer client
/// starts its own daemon only after this test has seen the registration of the older one,
/// so the older daemon wins the root on a slow machine too.
#[test]
fn a_newer_build_outlasts_every_daemon_one_older_window_can_start() {
    let builds = TwoBuilds::new("lsp.takeover@30000");
    // The hold ends when the file names the registered daemon.
    let end_hold = |text: &str| {
        let written = builds.root.join("takeover-hold.new");
        std::fs::write(&written, text).expect("write the file that ends the hold");
        std::fs::rename(&written, builds.root.join("takeover-hold")).expect("end the hold");
    };
    let start_old = || {
        let launch = || {
            ChildGuard(launch_daemon_from(
                &builds.old_binary,
                &builds.root,
                builds.cache.path(),
            ))
        };
        let mut daemon = launch();
        let mut stopped = false;
        wait::until("the older daemon registers", || {
            let registered = std::fs::read(&builds.registration_path)
                .ok()
                .and_then(|body| serde_json::from_slice::<Registration>(&body).ok())
                .is_some_and(|registration| registration.pid == daemon.0.id());
            if registered {
                return true;
            }
            if let Some(status) = daemon.0.try_wait().expect("the state of the daemon") {
                match status.code() {
                    // Windows can release the lock of the daemon before it only after its
                    // end. A client starts its daemon again then.
                    Some(code)
                        if code == i32::from(oxabl_daemon::listener::EXIT_START_LOCK_HELD) =>
                    {
                        daemon = launch();
                    }
                    // The newer client found this daemon while it still waited for the one
                    // before, and stopped it at once. A stop ends the process with code 0
                    // on Windows, where the registration goes too, and with a signal on Unix.
                    Some(0) | None => stopped = true,
                    Some(code) => panic!("the older daemon ends with {code}"),
                }
            }
            stopped
        });
        if stopped {
            return daemon;
        }
        end_hold(&daemon.0.id().to_string());
        daemon
    };
    let mut old = start_old();
    let newer = builds.editor(&builds.new_binary);
    for count in 1..13 {
        assert!(
            wait::exited_within(&mut old.0, wait::HANG_LIMIT).is_some(),
            "older daemon {count} is stopped"
        );
        old = start_old();
    }
    assert!(
        wait::exited_within(&mut old.0, wait::HANG_LIMIT).is_some(),
        "the last older daemon is stopped"
    );
    end_hold("");
    let answer = newer.answer();
    assert!(answer["result"]["capabilities"].is_object(), "{answer}");
    let replacement = wait_for_registration(&builds.registration_path);
    let _replacement = PidGuard(replacement.pid);
}

/// A marker of a newer build holds a start back only while its writer lives, so a
/// take-over that ended half way never locks a root.
#[test]
fn only_a_marker_with_a_live_writer_holds_a_start_back() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    // Leaves the registration directory as a daemon makes it.
    let registration_path = registration_path_in(root.path(), cache.path());
    let first = ChildGuard(launch_daemon(root.path(), cache.path()));
    wait_for_registration(&registration_path);
    let now = std::fs::metadata(&registration_path)
        .and_then(|file| file.modified())
        .expect("the time of the registration");
    drop(first);
    let marker = registration_path.with_extension("marker");
    let write_marker = |pid: u32| {
        let written_ms = now
            .duration_since(std::time::UNIX_EPOCH)
            .expect("a time after 1970")
            .as_millis();
        let body = serde_json::json!({
            "daemon_version": "999.0.0",
            "contract_version": 1,
            "build": "a-newer-build",
            "build_modified_ms": 0,
            "pid": pid,
            "written_ms": u64::try_from(written_ms).expect("milliseconds"),
        });
        std::fs::write(&marker, body.to_string()).expect("write the marker");
    };

    write_marker(std::process::id());
    let held = Editor::start(root.path(), cache.path());
    let (_, response) = held.frames(wait::HANG_LIMIT);
    let response = response.expect("an answer to initialize");
    assert_eq!(
        response["error"]["data"]["oxablReason"], "newerBuild",
        "a live claim is honoured: {response}"
    );

    let mut ended = Command::new(OXABL_BIN)
        .arg("--version")
        .stdout(Stdio::null())
        .spawn()
        .expect("start a process");
    ended.wait().expect("it ends");
    write_marker(ended.id());
    let editor = Editor::start(root.path(), cache.path());
    let answer = editor.answer();
    let started = wait_for_registration(&registration_path);
    let _started = PidGuard(started.pid);
    assert!(
        answer["result"]["capabilities"].is_object(),
        "a claim of an ended process is not: {answer}"
    );
}

/// Two builds whose executables carry the same time do not say which is older, so an
/// editor leaves the other build's daemon alone, in both directions: they must not
/// stop each other's daemon in turn.
#[test]
fn an_editor_leaves_a_daemon_of_another_build_with_the_same_time_alone() {
    let binaries = tempfile::tempdir().expect("a directory for the binaries");
    let written = std::time::SystemTime::now() - Duration::from_secs(3600);
    let first = binary_copy_at(binaries.path(), "oxabl-first", b"first", written);
    let second = binary_copy_at(binaries.path(), "oxabl-second", b"second", written);

    for (daemon_binary, editor_binary) in [(&first, &second), (&second, &first)] {
        let root = tempfile::tempdir().expect("a workspace root");
        let cache = tempfile::tempdir().expect("a cache root");
        let registration_path = registration_path_in(root.path(), cache.path());
        let mut daemon = ChildGuard(launch_daemon_from(daemon_binary, root.path(), cache.path()));
        let daemon_pid = daemon.0.id();
        assert_eq!(wait_for_registration(&registration_path).pid, daemon_pid);

        let mut editor = Editor::start_binary(editor_binary, root.path(), cache.path(), &[]);
        let status = wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT)
            .expect("an editor on a build with the same time gives up");
        assert!(!status.success());
        let stderr = editor.stderr(Duration::from_secs(5));
        assert!(
            stderr.contains("not older"),
            "the refusal says the daemon is not older: {stderr}"
        );
        assert_eq!(
            wait_for_registration(&registration_path).pid,
            daemon_pid,
            "the daemon of the other build stays"
        );
        assert!(
            daemon.0.try_wait().expect("poll the daemon").is_none(),
            "the daemon is still running"
        );
    }
}

/// A daemon whose executable was replaced on disk is another build, even when the
/// new file holds the same bytes and is dated before the daemon's.
#[cfg(target_os = "linux")]
#[test]
fn an_editor_replaces_a_daemon_whose_executable_was_replaced_on_disk() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let binaries = tempfile::tempdir().expect("a directory for the binaries");
    let binary = binary_copy(binaries.path(), "oxabl", b"", Duration::from_secs(60));
    let registration_path = registration_path_in(root.path(), cache.path());
    let mut old = ChildGuard(launch_daemon_from(&binary, root.path(), cache.path()));
    let old_pid = old.0.id();
    let old_registration = wait_for_registration(&registration_path);
    assert_eq!(old_registration.pid, old_pid);

    let replacement_file = binary_copy(
        binaries.path(),
        "oxabl.next",
        b"",
        Duration::from_secs(7200),
    );
    std::fs::rename(&replacement_file, &binary).expect("replace the executable on disk");

    let editor = Editor::start_binary(&binary, root.path(), cache.path(), &[]);
    let (notifications, response) =
        editor.initialize_with_notifications(&registration_path, old_pid);
    assert_eq!(response["id"], 10);
    let replacement = wait_for_registration(&registration_path);
    let _replacement = (replacement.pid != old_pid).then(|| PidGuard(replacement.pid));
    assert_ne!(replacement.pid, old_pid, "a new daemon serves the root");
    assert_eq!(
        replacement.build, old_registration.build,
        "the bytes did not change: only the replacement on disk tells the builds apart"
    );
    assert!(
        notifications.iter().any(|notification| {
            notification["method"] == "window/logMessage"
                && notification["params"]["message"]
                    .as_str()
                    .is_some_and(|message| {
                        message.contains("replaced on disk") && message.contains("Stopped it")
                    })
        }),
        "the editor's log says the executable was replaced: {notifications:?}"
    );
    assert!(
        wait::exited_within(&mut old.0, wait::HANG_LIMIT).is_some(),
        "the daemon of the replaced executable must be stopped"
    );
}

/// A newer daemon is left alone: replacing it would let two builds that both stay in
/// use stop each other's daemon on every restart of their editors.
#[test]
fn an_editor_leaves_a_newer_daemon_alone() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());
    let mut newer = ChildGuard(launch_daemon(root.path(), cache.path()));
    let newer_pid = newer.0.id();
    wait_for_registration(&registration_path);
    rewrite_registration(&registration_path, |registration| {
        registration["daemon_version"] = serde_json::json!("999.0.0");
    });

    let mut editor = Editor::start(root.path(), cache.path());
    let exited = wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT);
    let registered = wait_for_registration(&registration_path);
    let _started = (registered.pid != newer_pid).then(|| PidGuard(registered.pid));
    let status = exited.expect("the editor shim must give up");
    let (notifications, response) = editor.frames(Duration::from_secs(5));
    let response = response.expect("the shim answers initialize with an error");
    assert_eq!(
        response["error"]["data"]["oxablReason"], "newerBuild",
        "{response}"
    );
    let shown = notifications
        .iter()
        .find(|notification| notification["method"] == "window/showMessage")
        .unwrap_or_else(|| panic!("the editor is shown the mismatch: {notifications:?}"));
    assert_eq!(shown["params"]["type"], 2, "a warning: {shown}");
    let shown = shown["params"]["message"].as_str().expect("a message");
    for part in [
        "999.0.0",
        env!("CARGO_PKG_VERSION"),
        &stop_command(newer_pid),
    ] {
        assert!(shown.contains(part), "the warning names `{part}`: {shown}");
    }
    let stderr = editor.stderr(Duration::from_secs(5));
    assert!(!status.success());
    assert!(
        stderr.contains("999.0.0") && stderr.contains("not older"),
        "the refusal names the newer build: {stderr}"
    );
    assert!(
        newer.0.try_wait().expect("poll the daemon").is_none(),
        "a newer daemon must not be stopped"
    );
}

#[cfg(unix)]
/// A pid read from a registration is not proof of the daemon: here it belongs to an
/// unrelated process, and another process listens on the socket. Nothing may signal
/// the unrelated process.
#[test]
fn a_registered_pid_that_does_not_listen_is_never_signalled() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let (registration_path, socket) = registration_left_behind(root.path(), cache.path());
    let _listener = StandIn::start(&socket, StandInMode::Listen);
    let mut bystander = ChildGuard(
        Command::new("sleep")
            .arg("300")
            .spawn()
            .expect("start an unrelated process"),
    );
    let bystander_pid = bystander.0.id();
    rewrite_registration(&registration_path, |registration| {
        registration["pid"] = serde_json::json!(bystander_pid);
        registration["daemon_version"] = serde_json::json!("0.0.1");
    });

    let mut editor = Editor::start(root.path(), cache.path());
    wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT)
        .expect("the editor shim must give up on a socket another process holds");
    assert!(
        bystander
            .0
            .try_wait()
            .expect("poll the bystander")
            .is_none(),
        "the process that reused the registered pid must not be signalled"
    );
}

#[cfg(unix)]
/// A daemon of an older build that ignores `SIGTERM` is killed after the grace period,
/// and the editor is served by a daemon of its own build.
#[test]
fn an_older_daemon_that_ignores_sigterm_is_killed() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let (registration_path, socket) = registration_left_behind(root.path(), cache.path());
    let mut stubborn = StandIn::start(&socket, StandInMode::IgnoreTerm);
    let stubborn_pid = stubborn.0.0.id();
    rewrite_registration(&registration_path, |registration| {
        registration["pid"] = serde_json::json!(stubborn_pid);
        registration["daemon_version"] = serde_json::json!("0.0.1");
    });

    let editor = Editor::start(root.path(), cache.path());
    let response = editor.initialize_response(&registration_path, stubborn_pid);
    assert_eq!(response["id"], 10);
    let replacement = wait_for_registration(&registration_path);
    let _replacement = (replacement.pid != stubborn_pid).then(|| PidGuard(replacement.pid));
    let status = wait::exited_within(&mut stubborn.0.0, wait::HANG_LIMIT)
        .expect("the stubborn daemon must be stopped");
    use std::os::unix::process::ExitStatusExt;
    assert_eq!(status.signal(), Some(9), "it ends by SIGKILL");
}

#[cfg(unix)]
/// A daemon of an older build too busy to take a connection: the kernel cannot name
/// its listener, so the registered pid, here an unrelated process, is not signalled
/// and the editor says why.
#[test]
fn a_busy_socket_never_lends_its_registration_a_signal() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let (registration_path, socket) = registration_left_behind(root.path(), cache.path());
    let _listener = StandIn::start(&socket, StandInMode::Busy);
    let mut bystander = ChildGuard(
        Command::new("sleep")
            .arg("300")
            .spawn()
            .expect("start an unrelated process"),
    );
    let bystander_pid = bystander.0.id();
    rewrite_registration(&registration_path, |registration| {
        registration["pid"] = serde_json::json!(bystander_pid);
        registration["daemon_version"] = serde_json::json!("0.0.1");
    });

    let mut editor = Editor::start(root.path(), cache.path());
    wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT)
        .expect("the editor shim must give up on a busy socket");
    let stderr = editor.stderr(Duration::from_secs(5));
    assert!(
        bystander
            .0
            .try_wait()
            .expect("poll the bystander")
            .is_none(),
        "a pid the kernel did not name as the listener must not be signalled"
    );
    assert!(
        stderr.contains("could not be stopped") && stderr.contains(&stop_command(bystander_pid)),
        "the editor names the daemon it could not stop: {stderr}"
    );
}

/// A daemon exits once it has had no client for its idle timeout, and removes its
/// registration, its socket and its lock file. A connected client keeps it, however
/// long the client stays.
#[test]
fn an_idle_daemon_exits_and_removes_its_registration() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());
    let mut daemon = ChildGuard(
        Command::new(OXABL_BIN)
            .arg("daemon")
            .arg(root.path())
            .args(["--idle-timeout", "2s"])
            .envs(isolated_base(cache.path()))
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()
            .expect("launch the daemon"),
    );
    let registration = wait_for_registration(&registration_path);
    let mut client = connect(&registration).expect("connect a client");
    client
        .set_read_timeout(Some(Duration::from_secs(10)))
        .expect("bound the reads");
    send_handshake(&mut client, 1, root.path());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut client)).expect("a handshake response");
    assert_eq!(response["result"]["connected_clients"], 1);

    assert!(
        wait::exited_within(&mut daemon.0, Duration::from_secs(4)).is_none(),
        "a daemon with a connected client is not idle"
    );
    let mut second = connect(&registration).expect("connect again");
    second
        .set_read_timeout(Some(Duration::from_secs(10)))
        .expect("bound the reads");
    send_handshake(&mut second, 2, root.path());
    let response: serde_json::Value =
        serde_json::from_str(&read_frame(&mut second)).expect("a second handshake response");
    assert_eq!(
        response["result"]["connected_clients"], 2,
        "a daemon with a connected client still takes new clients"
    );
    drop(second);
    drop(client);

    let status = wait::exited_within(&mut daemon.0, wait::HANG_LIMIT)
        .expect("the daemon exits after its idle timeout");
    assert!(status.success(), "an idle exit is a clean exit: {status}");
    for artifact in registration_artifacts(&registration_path) {
        assert!(
            !artifact.exists(),
            "the idle daemon left {} behind",
            artifact.display()
        );
    }
}

/// The daemon an editor starts inherits the idle timeout from the environment, and
/// exits after the editor has gone.
#[test]
fn a_daemon_started_by_an_editor_exits_after_the_editor_leaves() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());

    let editor = Editor::start_with(
        root.path(),
        cache.path(),
        &[("OXABL_DAEMON_IDLE_TIMEOUT", "1s")],
    );
    let response = editor.answer();
    assert_eq!(response["id"], 10);
    let registration = wait_for_registration(&registration_path);
    let _daemon = PidGuard(registration.pid);

    std::thread::sleep(Duration::from_secs(2));
    assert!(
        registration_path.exists() && process_exists(registration.pid),
        "the daemon serves its editor past the idle timeout"
    );

    editor.leave();
    wait::until("the daemon exits after its editor left", || {
        !process_exists(registration.pid) && !registration_path.exists()
    });
    for artifact in registration_artifacts(&registration_path) {
        assert!(
            !artifact.exists(),
            "the idle daemon left {} behind",
            artifact.display()
        );
    }
}

/// An idle timeout that does not parse is not replaced by the default: the daemon
/// refuses to start and names the variable.
#[test]
fn an_idle_timeout_that_does_not_parse_refuses_the_start() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let mut daemon = ChildGuard(
        Command::new(OXABL_BIN)
            .arg("daemon")
            .arg(root.path())
            .envs(isolated_base(cache.path()))
            .env("OXABL_DAEMON_IDLE_TIMEOUT", "soon")
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::piped())
            .spawn()
            .expect("run the daemon"),
    );
    let status = wait::exited_within(&mut daemon.0, wait::HANG_LIMIT)
        .expect("a daemon with an idle timeout that does not parse must not start");
    let mut stderr = String::new();
    daemon
        .0
        .stderr
        .take()
        .expect("the daemon's stderr")
        .read_to_string(&mut stderr)
        .expect("read the daemon's stderr");
    assert!(!status.success());
    assert!(
        stderr.contains("OXABL_DAEMON_IDLE_TIMEOUT") && stderr.contains("`soon`"),
        "the refusal names the variable and its value: {stderr}"
    );
    assert!(
        !registration_path_in(root.path(), cache.path()).exists(),
        "a daemon that refused to start registers nothing"
    );
}

#[cfg(unix)]
/// A daemon that decided to exit closes a client's connection before it answers. The
/// editor reads that as "no daemon here", starts one and is served by it.
#[test]
fn an_editor_refused_by_an_exiting_daemon_starts_another() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let (registration_path, socket) = registration_left_behind(root.path(), cache.path());
    let exiting = StandIn::start(&socket, StandInMode::RefuseAndExit);
    let exiting_pid = exiting.0.0.id();
    rewrite_registration(&registration_path, |registration| {
        registration["pid"] = serde_json::json!(exiting_pid);
    });

    let editor = Editor::start(root.path(), cache.path());
    let response = editor.initialize_response(&registration_path, exiting_pid);
    assert_eq!(response["id"], 10);
    let replacement = wait_for_registration(&registration_path);
    let _replacement = PidGuard(replacement.pid);
    assert_ne!(
        replacement.pid, exiting_pid,
        "a daemon the editor started serves the root"
    );
}

#[cfg(unix)]
/// A daemon an editor starts while another daemon of the root is still exiting loses
/// the start lock and exits. The editor starts another once the lock is free.
#[test]
fn an_editor_starts_another_daemon_when_its_first_loses_the_start_lock() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());
    let lock_path = registration_path.with_extension("lock");
    let directory = lock_path.parent().expect("a registration directory");
    std::fs::create_dir_all(directory).expect("the registration directory");
    for level in [directory.parent().expect("the oxabl directory"), directory] {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(level, std::fs::Permissions::from_mode(0o700))
            .expect("a private directory");
    }
    // An exiting daemon holds the lock for a moment after its registration is gone.
    let _holder = StandIn::start(&lock_path, StandInMode::HoldLock);

    let editor = Editor::start(root.path(), cache.path());
    let response = editor.initialize_response(&registration_path, 0);
    assert_eq!(response["id"], 10);
    let registration = wait_for_registration(&registration_path);
    let _daemon = PidGuard(registration.pid);
    assert!(
        lock_path.with_extension("released").exists(),
        "the lock was held while the editor started"
    );
}

#[cfg(unix)]
/// A daemon another client started holds the start lock for longer than the old fixed
/// wait of two seconds before it registers. The editor keeps waiting while the lock is
/// held, starts its own daemon once it is free, and is served.
#[test]
fn an_editor_waits_while_another_daemon_holds_the_start_lock() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let registration_path = registration_path_in(root.path(), cache.path());
    let lock_path = registration_path.with_extension("lock");
    let directory = lock_path.parent().expect("a registration directory");
    std::fs::create_dir_all(directory).expect("the registration directory");
    for level in [directory.parent().expect("the oxabl directory"), directory] {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(level, std::fs::Permissions::from_mode(0o700))
            .expect("a private directory");
    }
    let _holder = StandIn::start(&lock_path, StandInMode::HoldLockLong);

    let editor = Editor::start(root.path(), cache.path());
    let response = editor.initialize_response(&registration_path, 0);
    assert_eq!(response["id"], 10);
    let registration = wait_for_registration(&registration_path);
    let _daemon = PidGuard(registration.pid);
    assert!(
        lock_path.with_extension("released").exists(),
        "the lock was held until the editor's daemon started"
    );
}

/// A daemon that fails to start for a reason that repeats is started once, and the
/// editor is told at once rather than after five starts.
#[test]
fn an_editor_starts_a_daemon_that_cannot_start_only_once() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let mut editor = Editor::start_with(
        root.path(),
        cache.path(),
        &[("OXABL_DAEMON_IDLE_TIMEOUT", "soon")],
    );
    let status = wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT)
        .expect("the editor shim gives up");
    let stderr = editor.stderr(Duration::from_secs(5));
    assert!(!status.success());
    assert_eq!(
        stderr.matches("is not an idle timeout").count(),
        1,
        "one daemon was started, and its error is shown: {stderr}"
    );
    assert!(
        stderr.contains("exited") && !stderr.contains("did not become ready"),
        "the editor names the exit, not a timeout: {stderr}"
    );
}

#[cfg(unix)]
/// A daemon that closes the editor's connection and stays is not exiting. The editor
/// says so at once instead of asking it again.
#[test]
fn an_editor_refused_by_a_daemon_that_stays_fails_at_once() {
    let root = tempfile::tempdir().expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let (registration_path, socket) = registration_left_behind(root.path(), cache.path());
    let refusing = StandIn::start(&socket, StandInMode::Refuse);
    let refusing_pid = refusing.0.0.id();
    rewrite_registration(&registration_path, |registration| {
        registration["pid"] = serde_json::json!(refusing_pid);
    });

    let mut editor = Editor::start(root.path(), cache.path());
    let status = wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT)
        .expect("the editor shim gives up");
    let stderr = editor.stderr(Duration::from_secs(5));
    assert!(!status.success());
    assert!(
        stderr.contains("not exiting") && stderr.contains(&stop_command(refusing_pid)),
        "the editor names the daemon that stays: {stderr}"
    );
    assert!(
        !stderr.contains("attempt 2"),
        "a daemon that stays is not asked again: {stderr}"
    );
}

#[cfg(unix)]
/// The limit of the wait is one for every attempt. A daemon that refuses the editor
/// after the limit has passed leaves no time for another start: the editor says so
/// and starts no daemon.
#[test]
fn an_editor_starts_no_daemon_after_the_shared_limit_has_passed() {
    let parent = tempfile::tempdir().expect("a workspace root");
    let root = parent.path().join("ws-OXABL-TEST-LIMIT@2000");
    std::fs::create_dir_all(&root).expect("a workspace root");
    let cache = tempfile::tempdir().expect("a cache root");
    let (registration_path, socket) = registration_left_behind(&root, cache.path());
    let exiting = StandIn::start(&socket, StandInMode::RefuseLateAndExit);
    let exiting_pid = exiting.0.0.id();
    rewrite_registration(&registration_path, |registration| {
        registration["pid"] = serde_json::json!(exiting_pid);
    });

    // A daemon that this editor wrongly started would exit soon after it had no client.
    let mut editor =
        Editor::start_with(&root, cache.path(), &[("OXABL_DAEMON_IDLE_TIMEOUT", "1s")]);
    let status = wait::exited_within(&mut editor.child.0, wait::HANG_LIMIT)
        .expect("the editor shim gives up");
    let stderr = editor.stderr(Duration::from_secs(5));
    assert!(!status.success());
    assert!(
        stderr.contains("the limit of 2 s ended before"),
        "the editor says that the limit ended: {stderr}"
    );
    assert!(
        !stderr.contains("still runs after"),
        "the editor started no daemon after the limit: {stderr}"
    );
}

/// The registration file and the two files beside it.
fn registration_artifacts(registration_path: &std::path::Path) -> [std::path::PathBuf; 3] {
    [
        registration_path.to_path_buf(),
        registration_path.with_extension("sock"),
        registration_path.with_extension("lock"),
    ]
}

fn process_exists(pid: u32) -> bool {
    oxabl_sys::process::process_alive(pid)
}

/// What the stand-in daemon does on its socket. The stand-in listens on a Unix
/// socket and takes a `flock`, so the tests that use it run on Unix only.
#[cfg(unix)]
#[derive(Clone, Copy)]
enum StandInMode {
    /// Accepts and drops each connection.
    Listen,
    /// The same, and ignores `SIGTERM`.
    IgnoreTerm,
    /// Takes no connection, with a full queue, so a connect is refused as busy.
    Busy,
    /// Lets liveness probes go; closes the first connection that sends a frame without
    /// an answer, removes its socket and exits, as a daemon that decided to exit idle.
    RefuseAndExit,
    /// The same, after holding the connection for four seconds.
    RefuseLateAndExit,
    /// The same without the exit: closes every connection that sends a frame.
    Refuse,
    /// Takes the start lock at the path given in place of the socket, holds it for half
    /// a second and exits, as a daemon that is still exiting.
    HoldLock,
    /// The same for four seconds, as a daemon another client started that is slow to
    /// register.
    HoldLockLong,
}

/// Stands in for a daemon in another process, on `OXABL_STAND_IN_SOCKET`, in the
/// mode `OXABL_STAND_IN_MODE` names. Started by the tests above through this test
/// binary; it exits after a minute in case its test is killed.
#[cfg(unix)]
#[test]
#[ignore = "a helper process the daemon tests start, not a test"]
fn stand_in_daemon() {
    let Ok(socket) = std::env::var("OXABL_STAND_IN_SOCKET") else {
        return;
    };
    let mode = std::env::var("OXABL_STAND_IN_MODE").unwrap_or_default();
    std::thread::spawn(|| {
        std::thread::sleep(Duration::from_secs(60));
        std::process::exit(0);
    });
    unsafe extern "C" {
        fn signal(signum: i32, handler: usize) -> usize;
        fn listen(fd: i32, backlog: i32) -> i32;
    }
    if mode == "hold-lock" || mode == "hold-lock-long" {
        use std::os::fd::AsRawFd;
        use std::os::unix::fs::OpenOptionsExt;
        unsafe extern "C" {
            fn flock(fd: i32, operation: i32) -> i32;
        }
        let file = std::fs::OpenOptions::new()
            .write(true)
            .create(true)
            .truncate(false)
            .mode(0o600)
            .open(&socket)
            .expect("open the lock file");
        // SAFETY: a valid descriptor this function owns; LOCK_EX is 2.
        assert_eq!(unsafe { flock(file.as_raw_fd(), 2) }, 0, "take the lock");
        println!("stand-in ready");
        std::thread::sleep(Duration::from_millis(if mode == "hold-lock" {
            500
        } else {
            4000
        }));
        // The lock goes with the process, after this file says that the hold is over.
        std::fs::write(std::path::Path::new(&socket).with_extension("released"), "")
            .expect("say the hold is over");
        std::process::exit(0);
    }
    if mode == "ignore-term" {
        // SAFETY: SIG_IGN (1) for SIGTERM (15) installs no handler code.
        unsafe { signal(15, 1) };
    }
    let listener =
        std::os::unix::net::UnixListener::bind(&socket).expect("bind the stand-in socket");
    if mode == "busy" {
        use std::os::fd::AsRawFd;
        // SAFETY: a valid listening descriptor; a second listen only sets the backlog.
        assert_eq!(unsafe { listen(listener.as_raw_fd(), 0) }, 0);
        // One queued connection fills a backlog of 0.
        let _queued = std::os::unix::net::UnixStream::connect(&socket).expect("fill the queue");
        println!("stand-in ready");
        loop {
            std::thread::sleep(Duration::from_secs(1));
        }
    }
    if mode == "refuse-and-exit" || mode == "refuse-late-and-exit" || mode == "refuse" {
        for stream in listener.incoming() {
            let Ok(mut stream) = stream else { continue };
            let _ = stream.set_read_timeout(Some(Duration::from_secs(10)));
            if stream.read(&mut [0; 1]).is_ok_and(|read| read > 0) && mode != "refuse" {
                if mode == "refuse-late-and-exit" {
                    std::thread::sleep(Duration::from_secs(4));
                }
                drop(stream);
                let _ = std::fs::remove_file(&socket);
                std::process::exit(0);
            }
        }
    }
    for stream in listener.incoming() {
        drop(stream);
    }
}

#[cfg(unix)]
struct StandIn(ChildGuard);

#[cfg(unix)]
impl StandIn {
    fn start(socket: &std::path::Path, mode: StandInMode) -> Self {
        // The test name without the crate of the test binary: `--exact` needs the module path.
        let module = module_path!().split_once("::").map_or("", |(_, rest)| rest);
        let test = if module.is_empty() {
            "stand_in_daemon".to_owned()
        } else {
            format!("{module}::stand_in_daemon")
        };
        let mut command = Command::new(std::env::current_exe().expect("this test binary"));
        command
            .args([
                test.as_str(),
                "--exact",
                "--ignored",
                "--test-threads=1",
                "--nocapture",
            ])
            .env("OXABL_STAND_IN_SOCKET", socket)
            .env(
                "OXABL_STAND_IN_MODE",
                match mode {
                    StandInMode::Listen => "listen",
                    StandInMode::IgnoreTerm => "ignore-term",
                    StandInMode::Busy => "busy",
                    StandInMode::RefuseAndExit => "refuse-and-exit",
                    StandInMode::RefuseLateAndExit => "refuse-late-and-exit",
                    StandInMode::Refuse => "refuse",
                    StandInMode::HoldLock => "hold-lock",
                    StandInMode::HoldLockLong => "hold-lock-long",
                },
            )
            .stdin(Stdio::null())
            .stdout(match mode {
                StandInMode::Busy | StandInMode::HoldLock | StandInMode::HoldLockLong => {
                    Stdio::piped()
                }
                _ => Stdio::null(),
            })
            .stderr(Stdio::null());
        let mut child = command.spawn().expect("start the stand-in");
        let output = child.stdout.take();
        let stand_in = StandIn(ChildGuard(child));
        if let Some(output) = output {
            // A connect would wait on the full queue, and a lock has no connect, so the
            // stand-in says when it is ready.
            let (ready, wait) = mpsc::channel();
            std::thread::spawn(move || {
                for line in BufReader::new(output).lines() {
                    if line.is_ok_and(|line| line.contains("stand-in ready")) {
                        let _ = ready.send(());
                        return;
                    }
                }
            });
            wait.recv_timeout(Duration::from_secs(10))
                .expect("the stand-in must get ready");
            return stand_in;
        }
        wait::until("the stand-in listens", || {
            std::os::unix::net::UnixStream::connect(socket).is_ok()
        });
        stand_in
    }
}

/// A registration directory and file as a killed daemon leaves them, with its socket
/// removed so another process can listen there.
#[cfg(unix)]
fn registration_left_behind(
    root: &std::path::Path,
    base: &std::path::Path,
) -> (std::path::PathBuf, std::path::PathBuf) {
    let registration_path = registration_path_in(root, base);
    let daemon = ChildGuard(launch_daemon(root, base));
    let registration = wait_for_registration(&registration_path);
    drop(daemon);
    let socket = std::path::PathBuf::from(registration.socket_path);
    std::fs::remove_file(&socket).expect("remove the killed daemon's socket");
    (registration_path, socket)
}

fn launch_daemon(root: &std::path::Path, base: &std::path::Path) -> Child {
    launch_daemon_from(std::path::Path::new(OXABL_BIN), root, base)
}

fn launch_daemon_from(
    binary: &std::path::Path,
    root: &std::path::Path,
    base: &std::path::Path,
) -> Child {
    Command::new(binary)
        .arg("daemon")
        .arg(root)
        .envs(isolated_base(base))
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .expect("launch a daemon")
}

/// Rewrite a registration in place, keeping its mode.
fn rewrite_registration(path: &std::path::Path, change: impl FnOnce(&mut serde_json::Value)) {
    let mut body: serde_json::Value =
        serde_json::from_slice(&std::fs::read(path).expect("read the registration"))
            .expect("a JSON registration");
    change(&mut body);
    std::fs::write(path, body.to_string()).expect("rewrite the registration");
}

/// `oxabl lsp` with `initialize` sent, its first answer and its stderr read on
/// threads so a stuck shim fails the test rather than hang it.
struct Editor {
    child: ChildGuard,
    _input: std::process::ChildStdin,
    answer: mpsc::Receiver<String>,
    stderr: mpsc::Receiver<String>,
}

impl Editor {
    fn start(root: &std::path::Path, base: &std::path::Path) -> Self {
        Editor::start_with(root, base, &[])
    }

    fn start_with(
        root: &std::path::Path,
        base: &std::path::Path,
        environment: &[(&str, &str)],
    ) -> Self {
        Editor::start_binary(std::path::Path::new(OXABL_BIN), root, base, environment)
    }

    fn start_binary(
        binary: &std::path::Path,
        root: &std::path::Path,
        base: &std::path::Path,
        environment: &[(&str, &str)],
    ) -> Self {
        Editor::initializing(binary, root, base, environment, serde_json::Value::Null)
    }

    fn initializing(
        binary: &std::path::Path,
        root: &std::path::Path,
        base: &std::path::Path,
        environment: &[(&str, &str)],
        options: serde_json::Value,
    ) -> Self {
        // Another test that forks while this one writes its copy of the binary holds the
        // copy open until its child execs. A start in that window is ETXTBSY.
        let mut started = None;
        wait::until("the copied binary can run", || {
            match Command::new(binary)
                .arg("lsp")
                .envs(isolated_base(base))
                .envs(environment.iter().copied())
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
            {
                Err(error) if error.kind() == ErrorKind::ExecutableFileBusy => false,
                result => {
                    started = Some(result.expect("launch the editor shim"));
                    true
                }
            }
        });
        let mut child = started.expect("a started editor shim");
        let mut input = child.stdin.take().expect("editor stdin");
        let mut output = child.stdout.take().expect("editor stdout");
        let mut error = child.stderr.take().expect("editor stderr");
        let (stderr_sent, stderr) = mpsc::channel();
        std::thread::spawn(move || {
            let mut text = String::new();
            let _ = error.read_to_string(&mut text);
            let _ = stderr_sent.send(text);
        });
        let initialize = serde_json::json!({
            "jsonrpc": "2.0",
            "id": 10,
            "method": "initialize",
            "params": {
                "processId": null,
                "rootUri": session::file_uri(root),
                "capabilities": {},
                "initializationOptions": options
            }
        });
        write_frame(&mut input, &initialize.to_string());
        // Every frame up to and including the first response: the notifications the
        // shim sends before it answers come first.
        let (answered, answer) = mpsc::channel();
        std::thread::spawn(move || {
            let mut reader = BufReader::new(&mut output);
            loop {
                let Some(frame) = try_read_frame(&mut reader) else {
                    return;
                };
                let response = serde_json::from_str::<serde_json::Value>(&frame)
                    .is_ok_and(|frame| frame.get("id").is_some());
                if answered.send(frame).is_err() || response {
                    return;
                }
            }
        });
        Editor {
            child: ChildGuard(child),
            _input: input,
            answer,
            stderr,
        }
    }

    /// The notifications the shim sent before the frame that ends the wait, and that
    /// frame: the response, or `None` when the shim closed its output first.
    fn frames(&self, limit: Duration) -> (Vec<serde_json::Value>, Option<serde_json::Value>) {
        let mut notifications = Vec::new();
        while let Ok(frame) = self.answer.recv_timeout(limit) {
            let frame: serde_json::Value = serde_json::from_str(&frame).expect("a JSON frame");
            if frame.get("id").is_some() {
                return (notifications, Some(frame));
            }
            notifications.push(frame);
        }
        (notifications, None)
    }

    /// The answer to `initialize`, or a failure with the shim's stderr. On failure the
    /// daemon the shim registered is stopped first: it inherits the shim's stderr.
    #[cfg(unix)]
    fn initialize_response(
        self,
        registration_path: &std::path::Path,
        old_pid: u32,
    ) -> serde_json::Value {
        self.initialize_with_notifications(registration_path, old_pid)
            .1
    }

    /// [`Editor::initialize_response`] with the notifications sent before it.
    fn initialize_with_notifications(
        self,
        registration_path: &std::path::Path,
        old_pid: u32,
    ) -> (Vec<serde_json::Value>, serde_json::Value) {
        match self.frames(wait::HANG_LIMIT) {
            (notifications, Some(response)) => (notifications, response),
            (_, None) => {
                let started = std::fs::read(registration_path)
                    .ok()
                    .and_then(|body| serde_json::from_slice::<Registration>(&body).ok())
                    .filter(|registration| registration.pid != old_pid);
                drop(started.map(|registration| PidGuard(registration.pid)));
                drop(self.child);
                let stderr = self
                    .stderr
                    .recv_timeout(Duration::from_secs(5))
                    .unwrap_or_else(|_| "<stderr still open>".to_string());
                panic!("the editor shim did not answer initialize: {stderr}");
            }
        }
    }

    /// The answer to `initialize`, for an editor that stays.
    fn answer(&self) -> serde_json::Value {
        // A slow start sends a log message first.
        self.frames(wait::HANG_LIMIT)
            .1
            .unwrap_or_else(|| panic!("the editor shim did not answer initialize"))
    }

    /// Close the editor's side, as a closed window does, and wait for the shim to end.
    fn leave(self) {
        let Editor {
            mut child, _input, ..
        } = self;
        drop(_input);
        assert!(
            wait::exited_within(&mut child.0, wait::HANG_LIMIT).is_some(),
            "the editor shim ends when the editor leaves"
        );
    }

    fn stderr(&self, limit: Duration) -> String {
        self.stderr
            .recv_timeout(limit)
            .unwrap_or_else(|_| "<stderr still open>".to_string())
    }
}

/// Kills a daemon the editor shim started, which no test owns as a child.
struct PidGuard(u32);

impl Drop for PidGuard {
    fn drop(&mut self) {
        let _ = oxabl_sys::process::terminate_process(self.0, false);
    }
}

fn wait_for_registration(path: &std::path::Path) -> Registration {
    wait::poll(|| path.exists());
    serde_json::from_slice(&std::fs::read(path).expect("the daemon writes its registration"))
        .expect("the registration is valid JSON")
}

/// The registration path a daemon under `base` writes for `root`.
///
/// Calls the protocol crate's own naming rule with the directory and the canonical
/// root supplied, so this test cannot drift from it. It used to reach the same rule by
/// setting `XDG_CACHE_HOME` around the call, which needed a lock and two `unsafe`
/// blocks to keep one process-wide variable from racing every other test in the binary.
///
/// The root is canonicalised because the naming rule is: one tree is one name, however
/// a client spelled it. A temporary directory is often reached through a symlink, so a
/// test that skipped this step would derive a name no daemon writes.
fn registration_path_in(root: &std::path::Path, base: &std::path::Path) -> std::path::PathBuf {
    oxabl_daemon_protocol::registration_path_in(
        &base.join("oxabl").join("daemon"),
        &oxabl_daemon_protocol::canonical_root(root).expect("the workspace root exists"),
    )
}

pub(crate) fn send_handshake(stream: &mut Stream, id: u32, root: &std::path::Path) {
    let request = serde_json::json!({
        "jsonrpc": "2.0",
        "id": id,
        "method": method::HANDSHAKE,
        "params": HandshakeRequest::new(ClientKind::Desktop, root.to_string_lossy()),
    });
    write_frame(stream, &request.to_string());
}

pub(crate) fn write_frame(stream: &mut impl Write, body: &str) {
    write!(stream, "Content-Length: {}\r\n\r\n{body}", body.len()).expect("write request");
    stream.flush().expect("flush request");
}

/// One frame, or `None` when the stream ends before a frame starts.
pub(crate) fn try_read_frame(reader: &mut impl BufRead) -> Option<String> {
    let mut content_length = None;
    loop {
        let mut line = String::new();
        if reader.read_line(&mut line).ok()? == 0 {
            return None;
        }
        if line == "\r\n" {
            break;
        }
        if let Some(value) = line.strip_prefix("Content-Length:") {
            content_length = Some(value.trim().parse::<usize>().ok()?);
        }
    }
    let mut body = vec![0; content_length?];
    reader.read_exact(&mut body).ok()?;
    String::from_utf8(body).ok()
}

fn read_frame(stream: &mut impl Read) -> String {
    let mut reader = BufReader::new(stream);
    let mut content_length = None;
    loop {
        let mut line = String::new();
        let read = reader.read_line(&mut line).expect("read response header");
        assert!(read > 0, "connection closed before a complete response");
        if line == "\r\n" {
            break;
        }
        if let Some(value) = line.strip_prefix("Content-Length:") {
            content_length = Some(value.trim().parse::<usize>().expect("content length"));
        }
    }
    let mut body = vec![0; content_length.expect("a Content-Length header")];
    reader.read_exact(&mut body).expect("read response body");
    String::from_utf8(body).expect("a UTF-8 response")
}
