//! The binaries under comparison are stubs that differ in one behaviour each.

use super::*;

/// What a stub does in a run.
struct Stub {
    stdout: &'static str,
    status: i32,
    /// The content of `written.txt`, which every stub writes.
    written: &'static str,
    /// A second file, below the run directory, with its content.
    extra: Option<(&'static str, &'static str)>,
}

const PLAIN: Stub = Stub {
    stdout: "3 findings",
    status: 1,
    written: "a := 1.",
    extra: None,
};

struct Scratch(PathBuf);

impl Scratch {
    fn new(name: &str) -> Scratch {
        let path = std::env::temp_dir().join(format!("xtask-cmp-{name}-{}", std::process::id()));
        remove_dir(&path).unwrap();
        fs::create_dir_all(path.join("template/src")).unwrap();
        fs::write(path.join("template/src/a.p"), "a = 1.\n").unwrap();
        Scratch(path)
    }

    fn stub(&self, name: &str, stub: &Stub) -> PathBuf {
        let extra = stub.extra.map_or(String::new(), |(path, text)| {
            format!(
                "std::fs::create_dir_all(std::path::Path::new({path:?}).parent().unwrap()).unwrap();\n\
                 std::fs::write({path:?}, {text:?}).unwrap();\n"
            )
        });
        let source = format!(
            "fn main() {{\n\
             println!(\"{{}}\", {stdout:?});\n\
             std::fs::write(\"written.txt\", {written:?}).unwrap();\n\
             {extra}std::process::exit({status});\n}}\n",
            stdout = stub.stdout,
            written = stub.written,
            status = stub.status,
        );
        let file = self.0.join(format!("{name}.rs"));
        fs::write(&file, source).unwrap();
        let binary = self
            .0
            .join(format!("{name}{}", std::env::consts::EXE_SUFFIX));
        let status = Command::new("rustc")
            .args(["--edition", "2021", "-o"])
            .arg(&binary)
            .arg(&file)
            .status()
            .unwrap();
        assert!(status.success(), "cannot compile the stub {name}");
        binary
    }

    /// Compare the plain stub with `other` in one case that expects the status 1.
    fn compare_with(&self, other: &Stub) -> Vec<String> {
        let case = Case {
            name: "case".to_owned(),
            template: self.0.join("template"),
            setup: Setup::Nothing,
            runner: Runner::Oxabl(Vec::new()),
            statuses: vec![1],
        };
        let a = self.stub("a", &PLAIN);
        let b = self.stub("b", other);
        compare(&a, &b, &[case], &self.0.join("out")).unwrap()
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        if let Err(message) = remove_dir(&self.0) {
            eprintln!("{message}");
        }
    }
}

fn one_failure(name: &str, other: Stub, wanted: &str) {
    let failures = Scratch::new(name).compare_with(&other);
    assert_eq!(failures.len(), 1, "{failures:?}");
    assert!(failures[0].contains(wanted), "{failures:?}");
}

#[test]
fn binaries_that_behave_the_same_are_identical() {
    let failures = Scratch::new("same").compare_with(&PLAIN);
    assert_eq!(failures, Vec::<String>::new());
}

#[test]
fn a_difference_in_output_fails() {
    let other = Stub {
        stdout: "4 findings",
        ..PLAIN
    };
    one_failure(
        "output",
        other,
        "stdout: line 1: `3 findings` and `4 findings`",
    );
}

#[test]
fn a_difference_in_exit_status_fails() {
    let other = Stub { status: 0, ..PLAIN };
    one_failure("status", other, "exit status Some(1) and Some(0)");
}

#[test]
fn a_difference_in_a_written_file_fails() {
    let other = Stub {
        written: "a := 2.",
        ..PLAIN
    };
    one_failure(
        "written",
        other,
        "file written.txt: line 1: `a := 1.` and `a := 2.`",
    );
}

#[test]
fn a_file_that_only_one_binary_writes_fails() {
    let other = Stub {
        extra: Some(("build/r/a.r", "rcode")),
        ..PLAIN
    };
    one_failure("extra", other, "file build/: only the second binary has it");
}

#[test]
fn a_skipped_directory_is_not_compared() {
    let other = Stub {
        extra: Some((".oxabl/store", "another time")),
        ..PLAIN
    };
    let failures = Scratch::new("skipped").compare_with(&other);
    assert_eq!(failures, Vec::<String>::new());
}

#[test]
fn a_case_that_both_binaries_fail_alike_did_not_run() {
    let scratch = Scratch::new("unrun");
    let broken = Stub { status: 2, ..PLAIN };
    let binary = scratch.stub("broken", &broken);
    let case = Case {
        name: "case".to_owned(),
        template: scratch.0.join("template"),
        setup: Setup::Nothing,
        runner: Runner::Oxabl(Vec::new()),
        statuses: vec![1],
    };
    let failures = compare(&binary, &binary, &[case], &scratch.0.join("out")).unwrap();
    assert_eq!(failures.len(), 1, "{failures:?}");
    assert!(failures[0].contains("did not run"), "{failures:?}");
}

#[test]
fn parse_wants_two_binaries_that_exist() {
    let root = Path::new("/r");
    let words = |list: &[&str]| list.iter().map(|w| (*w).to_owned()).collect::<Vec<_>>();
    assert!(parse(&words(&["one"]), root).is_err());
    assert!(parse(&words(&["absent-a", "absent-b"]), root).is_err());
    assert!(parse(&words(&["--bogus"]), root).is_err());
}

/// A language server that publishes the diagnostics of an edit after a delay, as a debounce does.
#[cfg(unix)]
const LATE_SERVER: &str = r#"#!/usr/bin/env python3
import json, os, sys, threading

lock = threading.Lock()


def send(message):
    body = json.dumps(dict(message, jsonrpc="2.0")).encode()
    with lock:
        sys.stdout.buffer.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        sys.stdout.buffer.flush()


def publish(document):
    params = {"uri": document["uri"], "version": document["version"], "diagnostics": []}
    send({"method": "textDocument/publishDiagnostics", "params": params})


while True:
    length = int(sys.stdin.buffer.readline().split(b":")[1])
    sys.stdin.buffer.readline()
    message = json.loads(sys.stdin.buffer.read(length))
    method = message.get("method")
    if method == "textDocument/didOpen":
        publish(message["params"]["textDocument"])
    elif method == "textDocument/didChange":
        threading.Timer(1.0, publish, [message["params"]["textDocument"]]).start()
    elif method == "exit":
        os._exit(0)
    elif "id" in message:
        send({"id": message["id"], "result": None})
"#;

/// Without the wait, two runs of one binary record different diagnostics.
#[cfg(unix)]
#[test]
fn the_session_waits_for_the_diagnostics_of_each_edit() {
    use std::os::unix::fs::PermissionsExt;

    let scratch = Scratch::new("late");
    let server = scratch.0.join("server");
    fs::write(&server, LATE_SERVER).unwrap();
    fs::set_permissions(&server, fs::Permissions::from_mode(0o755)).unwrap();
    let transcript = scratch.0.join("transcript.jsonl");
    let script = Path::new(env!("CARGO_MANIFEST_DIR")).join("../scripts/bench/pgo-train-lsp.py");
    let status = Command::new("python3")
        .arg("-I")
        .arg(script)
        .arg("--transcript")
        .arg(&transcript)
        .arg(&server)
        .arg(scratch.0.join("template"))
        .arg(scratch.0.join("runtime"))
        .status()
        .unwrap();
    assert!(status.success());
    let read = fs::read_to_string(&transcript).unwrap();
    assert!(read.contains("\"version\": 101"), "{read}");
}
