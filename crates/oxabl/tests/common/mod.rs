//! Shared fixtures for the `oxabl build` tests: a workspace whose worker
//! command is `oxabl_fake_avm`, and the identities the spec derives.

#![allow(dead_code)]

pub mod built;
pub mod builtin_classes_ws;
pub mod cache;
pub mod dap;
pub mod fake_binary;
pub mod fake_exe;
pub mod fake_github;
pub mod fake_runtime;
pub mod include_cases;
pub mod key_spec;
pub mod keyed;
pub mod method_cases;
pub mod openedge;
pub mod parity;
pub mod path_text;
#[cfg(feature = "remote-cache")]
pub mod remote;
pub mod remote_double;
pub mod rule_cases;
pub mod runtime_cases;
pub mod two_databases;
pub mod variable_cases;
pub mod zip_writer;

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use serde_json::{Value, json};
use tempfile::TempDir;

pub use fake_binary::fake_avm;

/// A workspace root in a temporary directory.
pub struct Workspace {
    pub dir: TempDir,
}

impl Workspace {
    /// A workspace with `[workspace.preprocessor] proversion = "12.8"` and
    /// the fake AVM as the worker command. `workers` is the rest of
    /// `[build.workers]`; `extra_args` follow `{program}` in the command.
    pub fn new(workers: &str, extra_args: &[&str]) -> Workspace {
        let workspace = Workspace::bare();
        let mut command = vec![
            fake_avm().to_string_lossy().into_owned(),
            "{program}".to_string(),
        ];
        command.extend(extra_args.iter().map(|arg| arg.to_string()));
        let quoted: Vec<String> = command.iter().map(|arg| format!("{arg:?}")).collect();
        workspace.write(
            "oxabl.toml",
            &format!(
                "[workspace]\nname = \"probe\"\n\n[workspace.preprocessor]\nproversion = \"12.8\"\n\n[build.workers]\ncommand = [{}]\n{workers}\n",
                quoted.join(", ")
            ),
        );
        workspace
    }

    /// Adds a line to `[workspace.preprocessor]`.
    pub fn preprocessor_line(&self, line: &str) {
        let config = fs::read_to_string(self.path("oxabl.toml")).unwrap();
        self.write(
            "oxabl.toml",
            &config.replace(
                "proversion = \"12.8\"",
                &format!("proversion = \"12.8\"\n{line}"),
            ),
        );
    }

    /// Names the databases the workers connect, as `[workspace.preprocessor]`.
    pub fn declare_databases(&self, names: &[&str]) {
        let list: Vec<String> = names.iter().map(|name| format!("{name:?}")).collect();
        self.preprocessor_line(&format!("databases = [{}]", list.join(", ")));
    }

    /// An empty root with no `oxabl.toml`.
    pub fn bare() -> Workspace {
        Workspace {
            dir: TempDir::new().expect("a temporary directory"),
        }
    }

    pub fn root(&self) -> &Path {
        // A real path: oxabl resolves links, and the worker reports its working directory.
        self.dir.path()
    }

    pub fn write(&self, relative: &str, contents: &str) -> PathBuf {
        let path = self.root().join(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(&path, contents).unwrap();
        path
    }

    pub fn path(&self, relative: &str) -> PathBuf {
        self.root().join(relative)
    }

    /// Writes a fake AVM environment file and returns its name under the root.
    pub fn env_file(&self, name: &str, env: &Value) -> String {
        self.write(name, &env.to_string());
        name.to_string()
    }

    /// `oxabl build --probe` in this workspace.
    pub fn probe(&self, args: &[&str]) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_oxabl"));
        command
            .current_dir(self.root())
            .args(["build", "--probe"])
            .args(args);
        command
    }

    /// The fake AVM log written by workers that run with `FAKE_AVM_LOG`.
    pub fn fake_log(&self) -> PathBuf {
        self.path("fake-avm.log")
    }

    /// Every worker log of every build, concatenated.
    pub fn worker_logs(&self) -> String {
        let logs = self.path(".oxabl/build/logs");
        let mut text = String::new();
        let Ok(builds) = fs::read_dir(logs) else {
            return text;
        };
        for build in builds.flatten() {
            for log in fs::read_dir(build.path()).into_iter().flatten().flatten() {
                text.push_str(&fs::read_to_string(log.path()).unwrap_or_default());
            }
        }
        text
    }
}

/// Whether the file system of `dir` finds a file by a name that differs only in case (Windows, and
/// macOS by default). The probe writes a file in `dir` and removes it.
pub fn ignores_case(dir: &Path) -> bool {
    let probe = dir.join(format!("OxablCaseProbe{}", std::process::id()));
    fs::write(&probe, "").expect("a probe file");
    let found = dir
        .join(format!("oxablcaseprobe{}", std::process::id()))
        .exists();
    fs::remove_file(&probe).expect("the probe file goes");
    found
}

/// Runs a command and returns its output.
/// A process of another program that runs for a minute and that the caller ends: the stand-in
/// for a holder of a lock that the test does not own.
pub fn bystander() -> std::process::Child {
    let mut command = if cfg!(windows) {
        let mut command = Command::new("powershell.exe");
        command.args([
            "-NoProfile",
            "-NonInteractive",
            "-Command",
            "Start-Sleep -Seconds 60",
        ]);
        command
    } else {
        let mut command = Command::new("sleep");
        command.arg("60");
        command
    };
    command
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .spawn()
        .expect("a process that sleeps")
}

pub fn run(mut command: Command) -> Output {
    command.output().expect("the command runs")
}

pub fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

pub fn stderr(output: &Output) -> String {
    String::from_utf8_lossy(&output.stderr).into_owned()
}

/// Runs `oxabl build --probe --json` with the environment and parses the answer.
pub fn probe_json(workspace: &Workspace, envs: &[(&str, &str)]) -> Value {
    let mut command = workspace.probe(&["--json"]);
    command.envs(envs.iter().copied());
    let output = run(command);
    assert_eq!(
        output.status.code(),
        Some(0),
        "probe failed: {}",
        stderr(&output)
    );
    serde_json::from_str(&stdout(&output)).expect("the probe prints one JSON document")
}

pub fn identity(report: &Value) -> String {
    report["environment"]["identity"]
        .as_str()
        .expect("an identity")
        .to_string()
}

/// A fake AVM environment with one database and the given schema records.
pub fn env_with_schema(records: Vec<Vec<String>>) -> Value {
    json!({ "databases": [{ "ldb": "ledger", "schema": records }] })
}

/// The schema identity as the spec derives it. Each record belongs to an
/// entry: the database record, the system tables (an entry that is always
/// there, with no records when none are given), a table (with its fields,
/// indexes and triggers) or a sequence. An entry's text is its records, each field
/// percent-encoded and joined with TAB, each record ended by LF. The identity
/// is BLAKE3 derive-key over the sorted encoded entries
/// (kind, name, record count, SHA-256 of the text).
pub fn schema_identity(records: &[Vec<String>]) -> String {
    use sha2::{Digest, Sha256};

    fn u64_le(out: &mut Vec<u8>, value: usize) {
        out.extend_from_slice(&(value as u64).to_le_bytes());
    }
    fn str_enc(out: &mut Vec<u8>, text: &str) {
        u64_le(out, text.len());
        out.extend_from_slice(text.as_bytes());
    }
    fn percent(field: &str) -> String {
        field
            .bytes()
            .map(|b| {
                if (0x20..=0x7E).contains(&b) && b != b'%' {
                    (b as char).to_string()
                } else {
                    format!("%{b:02X}")
                }
            })
            .collect()
    }
    let mut entries: Vec<(String, String, usize, String)> =
        vec![("system".to_string(), String::new(), 0, String::new())];
    for record in records {
        let name = record.get(1).cloned().unwrap_or_default();
        let (kind, name) = match record[0].as_str() {
            "db" => ("db", String::new()),
            "system-table" => ("system", String::new()),
            "sequence" => ("sequence", name),
            _ => ("table", name),
        };
        let at = entries
            .iter()
            .position(|e| e.0 == kind && e.1 == name)
            .unwrap_or_else(|| {
                entries.push((kind.to_string(), name.clone(), 0, String::new()));
                entries.len() - 1
            });
        entries[at].2 += 1;
        let fields: Vec<String> = record.iter().map(|f| percent(f)).collect();
        entries[at].3.push_str(&format!("{}\n", fields.join("\t")));
    }
    let mut encoded: Vec<Vec<u8>> = entries
        .iter()
        .map(|(kind, name, count, text)| {
            let sha: String = Sha256::digest(text.as_bytes())
                .iter()
                .map(|b| format!("{b:02x}"))
                .collect();
            let mut bytes = Vec::new();
            str_enc(&mut bytes, kind);
            str_enc(&mut bytes, name);
            u64_le(&mut bytes, *count);
            str_enc(&mut bytes, &sha);
            bytes
        })
        .collect();
    encoded.sort();
    let mut material = Vec::new();
    u64_le(&mut material, encoded.len());
    for entry in encoded {
        material.extend_from_slice(&entry);
    }
    let mut hasher = blake3::Hasher::new_derive_key("oxabl 2026-11 schema image v3");
    hasher.update(&material);
    hasher.finalize().to_hex().to_string()
}

/// Process ids that fake workers wrote to the log at start.
pub fn started_pids(log: &Path) -> Vec<u32> {
    fs::read_to_string(log)
        .unwrap_or_default()
        .lines()
        .filter_map(|line| {
            let (pid, what) = line.split_once(' ')?;
            (what == "start").then(|| pid.parse().ok()).flatten()
        })
        .collect()
}

/// Waits until none of `pids` exists, or fails after `within`. A fake worker that
/// is still there then is killed, so that a failed test leaves no process behind.
pub fn assert_gone(pids: &[u32], within: std::time::Duration) {
    let deadline = std::time::Instant::now() + within;
    while pids.iter().any(|pid| process_exists(*pid)) {
        if std::time::Instant::now() >= deadline {
            let alive: Vec<u32> = pids
                .iter()
                .copied()
                .filter(|pid| process_exists(*pid))
                .collect();
            for pid in &alive {
                if is_fake_worker(*pid) {
                    oxabl_sys::process::terminate_process(*pid, true).ok();
                }
            }
            panic!("a worker is still alive after {within:?}: {alive:?}");
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
}

/// Whether the process `pid` exists. A process that ended and waits for its parent
/// still exists, on Unix as in `/proc`.
pub fn process_exists(pid: u32) -> bool {
    oxabl_sys::process::process_alive(pid)
}

/// Whether `pid` is a fake worker. A process id can be reused, so a test that kills
/// a worker that outlived it checks the program first.
pub fn is_fake_worker(pid: u32) -> bool {
    let by_image = oxabl_sys::process::process_image(pid)
        .and_then(|image| image.file_name().map(std::ffi::OsStr::to_owned))
        .is_some_and(|name| name.to_string_lossy().contains("oxabl_fake_avm"));
    // The command line also names a fake that a shell or a copy started.
    #[cfg(target_os = "linux")]
    let by_command = fs::read(format!("/proc/{pid}/cmdline"))
        .is_ok_and(|bytes| String::from_utf8_lossy(&bytes).contains("oxabl_fake_avm"));
    #[cfg(not(target_os = "linux"))]
    let by_command = false;
    by_image || by_command
}

/// Waits until `program`, a file that this test has just written, can be started.
///
/// A test thread that forks while the file is open for writing gives its child a copy of the
/// descriptor. Until the child calls `exec`, each start of the file fails with `ETXTBSY`. The
/// file is closed when this function is called, so after one good start no later start fails.
pub fn wait_until_startable(program: &std::path::Path) {
    const TRIES: u32 = 500;
    for _ in 0..TRIES {
        match std::process::Command::new(program)
            .arg("--version")
            .output()
        {
            Ok(_) => return,
            Err(error) if error.kind() == std::io::ErrorKind::ExecutableFileBusy => {
                std::thread::sleep(std::time::Duration::from_millis(20));
            }
            Err(error) => panic!("{} does not start: {error}", program.display()),
        }
    }
    panic!("{} is still open for writing", program.display());
}
