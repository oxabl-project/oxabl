//! Black-box tests of `oxabl_daemon::ipc`: what a caller can observe of an endpoint, a
//! stream, a listener, a probe and the removal of a dead daemon's address.
//!
//! The tests at the top level run on every system. `unix_only` holds what only a socket
//! file has (its mode, a stale file, the removal of one). `windows_only` holds what only
//! a named pipe has: the read and the write of one connection that run at the same time,
//! the rule of the first instance, and the name that a registration may advertise.

use std::io::{Read, Write};
use std::thread;
use std::time::{Duration, Instant};

use oxabl_daemon::ipc::{Endpoint, Listener, ProbeResult, Stream};

/// An endpoint that no other test uses, and what keeps its directory alive.
struct Fixture {
    endpoint: Endpoint,
    _directory: Option<tempfile::TempDir>,
}

/// A private directory with a socket path inside it, as the registration directory is.
#[cfg(unix)]
fn fixture() -> Fixture {
    use std::os::unix::fs::PermissionsExt;
    let dir = tempfile::tempdir().expect("a directory");
    std::fs::set_permissions(dir.path(), std::fs::Permissions::from_mode(0o700))
        .expect("mode 0700");
    Fixture {
        endpoint: Endpoint::from_path(&dir.path().join("d.sock")),
        _directory: Some(dir),
    }
}

/// A pipe name that no other test of this process uses.
#[cfg(windows)]
fn fixture() -> Fixture {
    use std::sync::atomic::{AtomicU32, Ordering};
    static NEXT: AtomicU32 = AtomicU32::new(0);
    let name = format!(
        r"\\.\pipe\oxabl-daemon-test-{}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::SeqCst)
    );
    Fixture {
        endpoint: Endpoint::from_path(std::path::Path::new(&name)),
        _directory: None,
    }
}

/// Accept one client within a bound, so a failure is a failed assertion and not a hang.
fn accept_within(listener: &Listener, limit: Duration) -> Option<Stream> {
    let deadline = Instant::now() + limit;
    while Instant::now() < deadline {
        if let Some(stream) = listener
            .accept_timeout(Duration::from_millis(50))
            .expect("an accept")
        {
            return Some(stream);
        }
    }
    None
}

/// A connected pair on a fresh endpoint: the client end and the served end, with what
/// keeps the endpoint alive.
fn connected() -> (Fixture, Listener, Stream, Stream) {
    let fixture = fixture();
    let listener = Listener::bind(&fixture.endpoint).expect("bind");
    let client = Stream::connect(&fixture.endpoint).expect("connect");
    let served = accept_within(&listener, Duration::from_secs(5)).expect("a client");
    (fixture, listener, client, served)
}

#[test]
fn accept_timeout_waits_for_the_timeout_and_then_hands_over_a_client() {
    let fixture = fixture();
    let endpoint = &fixture.endpoint;
    let listener = Listener::bind(endpoint).expect("bind");

    let started = Instant::now();
    let none = listener
        .accept_timeout(Duration::from_millis(150))
        .expect("an accept");
    assert!(none.is_none(), "no client is connected yet");
    assert!(
        started.elapsed() >= Duration::from_millis(100),
        "the call waits for a client instead of returning at once: {:?}",
        started.elapsed()
    );

    let mut client = Stream::connect(endpoint).expect("connect");
    let mut served = accept_within(&listener, Duration::from_secs(5)).expect("a client");
    client.write_all(b"ping").expect("write");
    let mut received = [0_u8; 4];
    served.read_exact(&mut received).expect("read");
    assert_eq!(&received, b"ping");
    served.write_all(b"pong").expect("write back");
    client.read_exact(&mut received).expect("read back");
    assert_eq!(&received, b"pong");
}

#[cfg(any(target_os = "linux", windows))]
#[test]
fn each_side_names_the_process_at_the_other_end() {
    let (_fixture, _listener, client, served) = connected();
    assert_eq!(client.peer_pid(), Some(std::process::id()));
    assert_eq!(served.peer_pid(), Some(std::process::id()));
}

#[test]
fn a_shutdown_wakes_a_read_that_waits_on_a_clone() {
    let (_fixture, _listener, client, _served) = connected();

    let mut reader = client.try_clone().expect("a clone");
    let waiting = thread::spawn(move || {
        let mut byte = [0_u8; 1];
        reader.read(&mut byte)
    });
    thread::sleep(Duration::from_millis(100));
    client.shutdown_both().expect("shutdown");

    let deadline = Instant::now() + Duration::from_secs(5);
    while !waiting.is_finished() {
        assert!(
            Instant::now() < deadline,
            "the read must return after the shutdown"
        );
        thread::sleep(Duration::from_millis(10));
    }
    assert_eq!(waiting.join().expect("the reader").expect("a read"), 0);
}

#[test]
fn a_read_timeout_ends_a_read_with_no_data() {
    let (_fixture, _listener, mut client, _served) = connected();

    client
        .set_read_timeout(Some(Duration::from_millis(50)))
        .expect("a timeout");
    let mut byte = [0_u8; 1];
    let error = client.read(&mut byte).expect_err("nothing was sent");
    assert!(
        matches!(
            error.kind(),
            std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
        ),
        "{error:?}"
    );
}

/// A client that writes while another thread of the same stream waits in a read: the two
/// directions of one connection are independent, as the framing threads need.
#[test]
fn a_read_that_waits_does_not_stop_a_write_on_a_clone_of_the_same_stream() {
    const SIZE: usize = 1 << 20;
    let (_fixture, _listener, client, served) = connected();
    let mut waiting_reader = served.try_clone().expect("a clone for the reader");
    let mut writer = served.try_clone().expect("a clone for the writer");
    let mut peer = client;

    let reader = thread::spawn(move || {
        let mut byte = [0_u8; 1];
        waiting_reader.read(&mut byte).map(|count| (count, byte[0]))
    });
    let writing = thread::spawn(move || writer.write_all(&vec![9_u8; SIZE]));

    // The peer drains the megabyte, which is far over the buffer of a pipe or a socket,
    // so the write ends only when it has been read. It then wakes the waiting reader.
    let mut received = 0;
    let mut chunk = vec![0_u8; 1 << 16];
    let deadline = Instant::now() + Duration::from_secs(30);
    while received < SIZE {
        assert!(Instant::now() < deadline, "the write did not finish");
        let count = peer.read(&mut chunk).expect("a read");
        assert!(count > 0, "the stream ended early");
        received += count;
    }
    peer.write_all(&[42]).expect("wake the reader");

    writing.join().expect("the writer").expect("the write");
    assert_eq!(reader.join().expect("the reader").expect("a read"), (1, 42));
    served.shutdown_both().expect("shutdown");
}

#[test]
fn a_probe_tells_a_live_listener_from_nothing() {
    let fixture = fixture();
    let endpoint = &fixture.endpoint;
    assert!(matches!(
        oxabl_daemon::ipc::probe(endpoint),
        ProbeResult::Gone
    ));

    let listener = Listener::bind(endpoint).expect("bind");
    match oxabl_daemon::ipc::probe(endpoint) {
        ProbeResult::Alive { pid } => {
            #[cfg(any(target_os = "linux", windows))]
            assert_eq!(pid, Some(std::process::id()));
            #[cfg(not(any(target_os = "linux", windows)))]
            assert_eq!(pid, None);
        }
        other => panic!("a bound endpoint is alive, not {other:?}"),
    }

    drop(listener);
    // A socket file stays behind and nobody answers it. A pipe leaves nothing.
    #[cfg(unix)]
    {
        assert!(
            endpoint.as_path().exists(),
            "a dropped listener leaves its file"
        );
        assert!(matches!(
            oxabl_daemon::ipc::probe(endpoint),
            ProbeResult::Unanswered
        ));
    }
    #[cfg(windows)]
    assert!(matches!(
        oxabl_daemon::ipc::probe(endpoint),
        ProbeResult::Gone
    ));
}

#[cfg(unix)]
mod unix_only {
    use super::*;
    use std::fs;
    use std::os::unix::fs::PermissionsExt;
    use std::path::{Path, PathBuf};

    /// A private directory, as the registration directory is.
    fn private_dir() -> tempfile::TempDir {
        let dir = tempfile::tempdir().expect("a directory");
        fs::set_permissions(dir.path(), fs::Permissions::from_mode(0o700)).expect("mode 0700");
        dir
    }

    fn endpoint_in(dir: &Path) -> Endpoint {
        Endpoint::from_path(&dir.join("d.sock"))
    }

    #[test]
    fn a_bound_socket_is_private_to_its_owner() {
        let dir = private_dir();
        let endpoint = endpoint_in(dir.path());
        let _listener = Listener::bind(&endpoint).expect("bind");
        let mode = fs::metadata(endpoint.as_path())
            .expect("the socket file")
            .permissions()
            .mode()
            & 0o777;
        assert_eq!(mode, 0o600, "mode {mode:o}");
    }

    #[test]
    fn a_path_too_long_for_a_socket_is_gone_and_not_undecided() {
        let long = PathBuf::from(format!("/{}", "x".repeat(300)));
        assert!(matches!(
            oxabl_daemon::ipc::probe(&Endpoint::from_path(&long)),
            ProbeResult::Gone
        ));
    }

    #[test]
    fn remove_stale_removes_a_dead_socket_and_accepts_a_missing_one() {
        let dir = private_dir();
        let endpoint = endpoint_in(dir.path());
        drop(Listener::bind(&endpoint).expect("bind"));
        assert!(endpoint.as_path().exists());

        oxabl_daemon::ipc::remove_stale(dir.path(), &endpoint).expect("debris is removable");
        assert!(!endpoint.as_path().exists());
        oxabl_daemon::ipc::remove_stale(dir.path(), &endpoint).expect("gone is success");
    }

    #[test]
    fn remove_stale_refuses_what_is_not_a_socket_and_what_is_outside_the_directory() {
        let dir = private_dir();
        let file = dir.path().join("data");
        fs::write(&file, b"precious").expect("a file");
        let error = oxabl_daemon::ipc::remove_stale(dir.path(), &Endpoint::from_path(&file))
            .expect_err("a file is not debris");
        assert!(error.to_string().contains("not a socket"), "{error}");
        assert_eq!(fs::read(&file).expect("still there"), b"precious");

        let link = dir.path().join("link");
        std::os::unix::fs::symlink(&file, &link).expect("a symlink");
        let error = oxabl_daemon::ipc::remove_stale(dir.path(), &Endpoint::from_path(&link))
            .expect_err("a symlink is not a socket");
        assert!(error.to_string().contains("not a socket"), "{error}");
        assert!(file.exists(), "the target of the link is untouched");

        let other = private_dir();
        let theirs = endpoint_in(other.path());
        let _listener = Listener::bind(&theirs).expect("bind");
        let error =
            oxabl_daemon::ipc::remove_stale(dir.path(), &theirs).expect_err("not in the directory");
        assert_eq!(error.kind(), std::io::ErrorKind::InvalidInput);
        assert!(theirs.as_path().exists());
    }

    #[test]
    fn remove_stale_refuses_a_directory_that_is_not_private_or_is_a_link() {
        let dir = private_dir();
        let endpoint = endpoint_in(dir.path());
        drop(Listener::bind(&endpoint).expect("bind"));

        fs::set_permissions(dir.path(), fs::Permissions::from_mode(0o755)).expect("widen");
        let error = oxabl_daemon::ipc::remove_stale(dir.path(), &endpoint)
            .expect_err("a directory others can enter is refused");
        assert_eq!(
            error.kind(),
            std::io::ErrorKind::PermissionDenied,
            "{error}"
        );
        assert!(endpoint.as_path().exists(), "nothing was removed");
        fs::set_permissions(dir.path(), fs::Permissions::from_mode(0o700)).expect("narrow");

        let holder = private_dir();
        let linked = holder.path().join("via-link");
        std::os::unix::fs::symlink(dir.path(), &linked).expect("a link to the directory");
        let through_link = Endpoint::from_path(&linked.join("d.sock"));
        let error = oxabl_daemon::ipc::remove_stale(&linked, &through_link)
            .expect_err("a directory that is a link is refused");
        assert!(error.to_string().contains("refusing to use"), "{error}");
        assert!(endpoint.as_path().exists(), "nothing was removed");
    }

    #[test]
    fn an_advertised_endpoint_must_sit_directly_inside_the_registration_directory() {
        let dir = Path::new("/run/user/1/oxabl/daemon");
        let root = Path::new("/work");
        let inside = dir.join("a.sock");
        assert!(oxabl_daemon::ipc::validate_endpoint_location(
            dir, &inside, root
        ));
        let deeper = dir.join("sub").join("a.sock");
        assert!(!oxabl_daemon::ipc::validate_endpoint_location(
            dir, &deeper, root
        ));
        let elsewhere = Path::new("/tmp/a.sock");
        assert!(!oxabl_daemon::ipc::validate_endpoint_location(
            dir, elsewhere, root
        ));
    }
}

#[cfg(windows)]
mod windows_only {
    use super::*;
    use std::path::Path;

    /// The first instance of a pipe name cannot be taken twice. A process that made the
    /// name first owns it, and a daemon that finds it taken does not start.
    #[test]
    fn a_second_bind_of_one_pipe_name_is_refused() {
        let fixture = fixture();
        let _first = Listener::bind(&fixture.endpoint).expect("the first bind");
        let error = Listener::bind(&fixture.endpoint).expect_err("the name is taken");
        assert_eq!(error.kind(), std::io::ErrorKind::AddrInUse, "{error}");
        // The refusal costs the first listener nothing.
        assert!(matches!(
            oxabl_daemon::ipc::probe(&fixture.endpoint),
            ProbeResult::Alive { .. }
        ));
    }

    /// A pipe that nobody made is not found, and a client that tries to connect to it
    /// is told so and does not wait.
    #[test]
    fn a_missing_pipe_is_not_found() {
        let fixture = fixture();
        let started = Instant::now();
        let error = Stream::connect(&fixture.endpoint).expect_err("no pipe");
        assert_eq!(error.kind(), std::io::ErrorKind::NotFound, "{error}");
        assert!(started.elapsed() < Duration::from_secs(2));
    }

    /// Two clients are served in turn: the listener has a waiting instance again by the
    /// time the first one is handed over.
    #[test]
    fn a_second_client_connects_while_the_first_is_served() {
        let fixture = fixture();
        let listener = Listener::bind(&fixture.endpoint).expect("bind");
        let first = Stream::connect(&fixture.endpoint).expect("first");
        let _first_served = accept_within(&listener, Duration::from_secs(5)).expect("first");
        let mut second = Stream::connect(&fixture.endpoint).expect("second");
        let mut second_served = accept_within(&listener, Duration::from_secs(5)).expect("second");
        second.write_all(b"hi").expect("write");
        let mut received = [0_u8; 2];
        second_served.read_exact(&mut received).expect("read");
        assert_eq!(&received, b"hi");
        drop(first);
    }

    /// What the server wrote before it closed is read by the client, and then the client
    /// sees the end of the stream: the last answers of a daemon are not cut off.
    #[test]
    fn the_last_answers_are_read_after_the_server_shuts_down() {
        let (_fixture, _listener, mut client, mut served) = connected();
        served.write_all(b"last answer").expect("write");
        served.shutdown_both().expect("shutdown");
        drop(served);
        let mut text = Vec::new();
        client.read_to_end(&mut text).expect("read to the end");
        assert_eq!(text, b"last answer");
    }

    /// A peer that has gone is the end of the input for a read, and an error for a write.
    #[test]
    fn a_closed_client_is_the_end_of_the_input_for_the_server() {
        let (_fixture, _listener, client, mut served) = connected();
        drop(client);
        let mut byte = [0_u8; 1];
        assert_eq!(served.read(&mut byte).expect("the end of the input"), 0);
        let error = served.write(b"x").expect_err("nobody reads");
        assert_eq!(error.kind(), std::io::ErrorKind::BrokenPipe, "{error}");
    }

    /// The name a registration advertises must be the pipe of this user for this root.
    #[test]
    fn an_advertised_pipe_must_be_the_pipe_of_this_user_for_this_root() {
        let dir = Path::new(r"C:\Users\x\AppData\Local\oxabl\daemon");
        let root = Path::new(r"C:\work\proj");
        let user = oxabl_sys::security::current_user_sid().expect("a user");
        let name = oxabl_daemon_protocol::pipe_name_for(&user, dir, root);
        let validate = |advertised: &str, root: &Path| {
            oxabl_daemon::ipc::validate_endpoint_location(dir, Path::new(advertised), root)
        };

        assert!(validate(&name, root), "the derived name is accepted");
        assert!(
            validate(&name.to_ascii_uppercase(), root),
            "pipe names do not depend on the case of ASCII letters"
        );
        assert!(
            validate(&name, Path::new(r"c:\WORK\proj\")),
            "another spelling of the root is the same root"
        );
        assert!(
            !validate(&name, Path::new(r"C:\work\other")),
            "the pipe of another root is refused"
        );
        let another_user = oxabl_daemon_protocol::pipe_name_for("S-1-5-21-1-2-3-1001", dir, root);
        assert!(
            !validate(&another_user, root),
            "the pipe of another user is refused"
        );
        let another_dir = oxabl_daemon_protocol::pipe_name_for(
            &user,
            Path::new(r"C:\Users\x\AppData\Local\Temp\other\oxabl\daemon"),
            root,
        );
        assert!(
            !validate(&another_dir, root),
            "the pipe of another registration directory is refused"
        );
        assert!(!validate(r"\\.\pipe\somebody-else", root));
        assert!(
            !validate(r"C:\Users\x\AppData\Local\oxabl\daemon\a.sock", root),
            "a path is not a pipe"
        );
    }

    /// A pipe leaves no file, so the removal of a stale address has nothing to do and
    /// never fails.
    #[test]
    fn nothing_is_left_to_remove_for_a_pipe() {
        let fixture = fixture();
        let dir = Path::new(r"C:\anywhere");
        oxabl_daemon::ipc::remove_stale(dir, &fixture.endpoint).expect("nothing to remove");
        oxabl_daemon::ipc::unlink(&fixture.endpoint);
    }
}
