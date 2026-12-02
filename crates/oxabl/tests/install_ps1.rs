//! `scripts/install.ps1` against a fake GitHub on a loopback port. The "binary"
//! is a real executable that prints its version. It runs in every PowerShell
//! the machine has: `OXABL_TEST_PWSH` names one (a path), else `pwsh`, and on
//! Windows also `powershell` (5.1). With none the tests fail. They are ignored
//! in a plain `cargo test`, so a machine with no PowerShell stays green:
//! `cargo test -p oxabl --test install_ps1 -- --ignored` runs them.

#[path = "common/fake_exe.rs"]
mod fake_exe;
#[path = "common/fake_github.rs"]
mod fake_github;
#[path = "common/zip_writer.rs"]
mod zip_writer;

use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};
use std::sync::OnceLock;

use fake_github::{Reply, Server, WINDOWS_ASSET};
use tempfile::TempDir;
use zip_writer::{DEFLATED, Member, STORED, build};

const ENTRY: &str = "oxabl.exe";

fn script() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../../scripts/install.ps1")
        .canonicalize()
        .unwrap()
}

/// The PowerShells to run, each as a program name or path. Probed once per test process.
fn shells() -> &'static [String] {
    static SHELLS: OnceLock<Vec<String>> = OnceLock::new();
    SHELLS.get_or_init(|| {
        if let Ok(path) = std::env::var("OXABL_TEST_PWSH") {
            return vec![path];
        }
        let mut found = Vec::new();
        for name in ["pwsh", "powershell"] {
            if name == "powershell" && !cfg!(windows) {
                continue;
            }
            let runs = Command::new(name)
                .args(["-NoProfile", "-Command", "exit 0"])
                .output()
                .is_ok_and(|output| output.status.success());
            if runs {
                found.push(name.to_string());
            }
        }
        assert!(
            !found.is_empty(),
            "no PowerShell found: put pwsh on PATH or set OXABL_TEST_PWSH"
        );
        found
    })
}

/// A release archive with the fake executable of `version`.
fn archive(version: &str) -> Vec<u8> {
    build(&[
        Member::new("README.txt", b"oxabl", DEFLATED),
        Member::new(ENTRY, &fake_exe::bytes(version), DEFLATED),
    ])
}

struct Fixture {
    dir: TempDir,
    server: Server,
    shell: String,
}

impl Fixture {
    fn new(shell: &str) -> Fixture {
        Fixture {
            dir: TempDir::new().unwrap(),
            server: Server::start(),
            shell: shell.to_string(),
        }
    }

    /// A folder with a space in its name: a `Program Files` of its own.
    fn bin_dir(&self) -> PathBuf {
        self.dir.path().join("bin dir")
    }

    fn target(&self) -> PathBuf {
        self.bin_dir().join(ENTRY)
    }

    fn record(&self) -> PathBuf {
        self.dir.path().join("data/oxabl/install.json")
    }

    fn release(&self, version: &str) {
        self.server
            .release_asset(WINDOWS_ASSET, version, &archive(version), None);
    }

    fn install(&self, extra: &[(&str, &str)]) -> Output {
        let temp = self.dir.path().join("temp");
        std::fs::create_dir_all(&temp).unwrap();
        let mut command = Command::new(&self.shell);
        command
            .args([
                "-NoProfile",
                "-NonInteractive",
                "-ExecutionPolicy",
                "Bypass",
                "-File",
            ])
            .arg(script())
            .env("HOME", self.dir.path().join("home"))
            .env("USERPROFILE", self.dir.path().join("home"))
            .env("OXABL_INSTALL_DIR", self.bin_dir())
            .env("XDG_DATA_HOME", self.dir.path().join("data"))
            .env("OXABL_UPDATE_API_URL", self.server.url())
            .env("TMPDIR", &temp)
            .env("TEMP", &temp)
            .env("TMP", &temp)
            .env("OXABL_INSTALL_DEBUG", "1")
            .env_remove("OXABL_VERSION");
        for (name, value) in extra {
            command.env(name, value);
        }
        command.output().unwrap()
    }

    /// Files in the install directory, the temporary files included.
    fn installed_files(&self) -> Vec<String> {
        let mut names: Vec<String> = std::fs::read_dir(self.bin_dir())
            .map(|entries| {
                entries
                    .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
                    .collect()
            })
            .unwrap_or_default();
        names.sort();
        names
    }

    fn version_of_installed(&self) -> String {
        let output = Command::new(self.target()).output().unwrap();
        String::from_utf8_lossy(&output.stdout).trim().to_string()
    }

    fn record_json(&self) -> serde_json::Value {
        serde_json::from_str(&std::fs::read_to_string(self.record()).unwrap()).unwrap()
    }
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}

fn each_shell(test: impl Fn(&str) + Sync) {
    let available = shells();
    if available.len() == 1 {
        test(&available[0]);
        return;
    }
    std::thread::scope(|scope| {
        for shell in available {
            scope.spawn(|| test(shell));
        }
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn it_installs_the_newest_release_and_writes_the_record() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.1.0");

        let output = fixture.install(&[]);

        let (out, err) = (text(&output.stdout), text(&output.stderr));
        assert!(output.status.success(), "{shell}: {err}");
        assert_eq!(fixture.version_of_installed(), "oxabl 99.1.0", "{shell}");
        assert_eq!(fixture.installed_files(), [ENTRY], "{shell}");
        // The record is JSON that names the binary as the installer wrote it.
        let record = fixture.record_json();
        assert_eq!(record["format"], 1, "{shell}");
        assert_eq!(record["installer"], "install.ps1", "{shell}");
        assert_eq!(record["version"], "99.1.0", "{shell}");
        let named = PathBuf::from(record["path"].as_str().unwrap());
        assert_eq!(
            named.canonicalize().unwrap(),
            fixture.target().canonicalize().unwrap(),
            "{shell}"
        );
        assert!(
            out.contains("oxabl 99.1.0 was installed to"),
            "{shell}: {out}"
        );
        assert!(out.contains("not on your PATH"), "{shell}: {out}");
        assert!(
            out.lines()
                .any(|line| line == "To teach coding agents oxabl: oxabl skill install"),
            "{shell}: {out}"
        );
        assert_eq!(err, "", "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_bad_checksum_installs_nothing() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.server.release_asset(
            WINDOWS_ASSET,
            "99.1.0",
            &archive("99.1.0"),
            Some(&"0".repeat(64)),
        );

        let output = fixture.install(&[]);

        assert!(!output.status.success(), "{shell}");
        assert!(
            text(&output.stderr).contains("SHA-256"),
            "{shell}: {}",
            text(&output.stderr)
        );
        assert!(
            !text(&output.stdout).contains("oxabl skill install"),
            "{shell}"
        );
        assert!(
            fixture.installed_files().is_empty(),
            "{shell}: {:?}",
            fixture.installed_files()
        );
        assert!(!fixture.record().exists(), "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_download_that_names_another_version_installs_nothing() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture
            .server
            .release_asset(WINDOWS_ASSET, "99.1.0", &archive("99.9.9"), None);

        let output = fixture.install(&[]);

        assert!(!output.status.success(), "{shell}");
        assert!(
            text(&output.stderr).contains("oxabl 99.1.0"),
            "{shell}: {}",
            text(&output.stderr)
        );
        assert!(fixture.installed_files().is_empty(), "{shell}");
        assert!(!fixture.record().exists(), "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn an_archive_without_the_exe_at_its_top_level_installs_nothing() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        let exe = fake_exe::bytes("99.1.0");
        let nested = build(&[Member::new("bin/oxabl.exe", &exe, STORED)]);
        fixture
            .server
            .release_asset(WINDOWS_ASSET, "99.1.0", &nested, None);

        let output = fixture.install(&[]);

        assert!(!output.status.success(), "{shell}");
        assert!(
            text(&output.stderr).contains("entries named oxabl.exe"),
            "{shell}: {}",
            text(&output.stderr)
        );
        assert!(fixture.installed_files().is_empty(), "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn an_incomplete_release_installs_nothing() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.1.0");
        fixture
            .server
            .release_json("99.1.0", false, false, &[WINDOWS_ASSET]);

        let output = fixture.install(&[]);

        assert!(!output.status.success(), "{shell}");
        assert!(
            text(&output.stderr).contains("incomplete"),
            "{shell}: {}",
            text(&output.stderr)
        );
        assert!(fixture.installed_files().is_empty(), "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_draft_or_a_pre_release_installs_nothing() {
    each_shell(|shell| {
        for (draft, prerelease, word) in [(true, false, "draft"), (false, true, "pre-release")] {
            let fixture = Fixture::new(shell);
            fixture.release("99.1.0");
            fixture.server.release_json(
                "99.1.0",
                draft,
                prerelease,
                &[WINDOWS_ASSET, &format!("{WINDOWS_ASSET}.sha256")],
            );

            let output = fixture.install(&[]);

            assert!(!output.status.success(), "{shell} {word}");
            assert!(
                text(&output.stderr).contains(word),
                "{shell}: {}",
                text(&output.stderr)
            );
            assert!(fixture.installed_files().is_empty(), "{shell} {word}");
        }
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_second_run_updates_the_binary_in_place() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.1.0");
        assert!(fixture.install(&[]).status.success());
        fixture.release("99.2.0");

        let output = fixture.install(&[]);

        assert!(output.status.success(), "{shell}: {}", text(&output.stderr));
        assert_eq!(fixture.version_of_installed(), "oxabl 99.2.0", "{shell}");
        assert_eq!(fixture.installed_files(), [ENTRY], "{shell}");
        assert_eq!(fixture.record_json()["version"], "99.2.0", "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_failed_second_run_keeps_the_first_binary() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.1.0");
        assert!(fixture.install(&[]).status.success());
        fixture.server.release_asset(
            WINDOWS_ASSET,
            "99.2.0",
            &archive("99.2.0"),
            Some(&"f".repeat(64)),
        );

        let output = fixture.install(&[]);

        assert!(!output.status.success(), "{shell}");
        assert_eq!(fixture.version_of_installed(), "oxabl 99.1.0", "{shell}");
        assert_eq!(fixture.installed_files(), [ENTRY], "{shell}");
        assert_eq!(fixture.record_json()["version"], "99.1.0", "{shell}");
    });
}

/// A running executable cannot be overwritten on Windows. The installer moves it
/// aside, and a later run deletes it.
#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_running_binary_is_replaced_and_its_leftover_goes_with_the_next_run() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.1.0");
        assert!(fixture.install(&[]).status.success());
        let mut running: Child = Command::new(fixture.target())
            .arg("wait")
            .stdout(Stdio::null())
            .spawn()
            .unwrap();
        fixture.release("99.2.0");

        let output = fixture.install(&[]);

        let replaced = output.status.success();
        let files = fixture.installed_files();
        running.kill().unwrap();
        running.wait().unwrap();
        assert!(replaced, "{shell}: {}", text(&output.stderr));
        assert_eq!(fixture.version_of_installed(), "oxabl 99.2.0", "{shell}");
        assert!(
            files
                .iter()
                .all(|name| name == ENTRY || name.starts_with(".oxabl-old-")),
            "{shell}: {files:?}"
        );
        fixture.release("99.3.0");
        assert!(fixture.install(&[]).status.success(), "{shell}");
        assert_eq!(fixture.installed_files(), [ENTRY], "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_pinned_version_wins_over_the_newest() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.2.0");
        fixture.release("99.1.0");
        fixture
            .server
            .tags(&["refs/tags/oxabl-v99.1.0", "refs/tags/oxabl-v99.2.0"]);

        let output = fixture.install(&[("OXABL_VERSION", "v99.1.0")]);

        assert!(output.status.success(), "{shell}: {}", text(&output.stderr));
        assert_eq!(fixture.version_of_installed(), "oxabl 99.1.0", "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn the_newest_plain_version_is_found_across_pages_and_pre_release_tags() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.10.0");
        let second = format!("{}/page2", fixture.server.url());
        fixture.server.route(
            "/repos/oxabl-project/oxabl/git/matching-refs/tags/oxabl-v",
            Reply::Linked(
                b"[{\"ref\":\"refs/tags/oxabl-v99.9.0\"},{\"ref\":\"refs/tags/oxabl-v100.0.0-rc1\"}]"
                    .to_vec(),
                format!("<{second}>; rel=\"next\""),
            ),
        );
        fixture.server.route(
            "/page2",
            Reply::Ok(b"[{\"ref\":\"refs/tags/oxabl-v99.10.0\"}]".to_vec()),
        );

        let output = fixture.install(&[]);

        assert!(output.status.success(), "{shell}: {}", text(&output.stderr));
        assert_eq!(fixture.version_of_installed(), "oxabl 99.10.0", "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn an_api_url_with_userinfo_is_not_loopback() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.1.0");
        // The host of this URL is the fake server, but the text before the `@`
        // reads like a loopback host. The invalid version ends a run that
        // fell back to the real API, before any request.
        let url = format!("http://localhost:1@127.0.0.1:{}", fixture.server.port);

        let output = fixture.install(&[("OXABL_UPDATE_API_URL", &url), ("OXABL_VERSION", "x")]);

        assert!(!output.status.success(), "{shell}");
        assert!(
            text(&output.stderr).contains("not a loopback URL; ignored"),
            "{shell}: {}",
            text(&output.stderr)
        );
        assert!(fixture.server.requests().is_empty(), "{shell}");
    });
}

#[test]
#[ignore = "needs PowerShell; the install-script and windows-binary jobs run it with --ignored"]
fn a_redirect_to_http_installs_nothing() {
    each_shell(|shell| {
        let fixture = Fixture::new(shell);
        fixture.release("99.1.0");
        let elsewhere = format!("http://127.0.0.1:{}/elsewhere", fixture.server.port);
        fixture.server.route(
            "/repos/oxabl-project/oxabl/releases/tags/oxabl-v99.1.0",
            Reply::Redirect(elsewhere),
        );
        fixture
            .server
            .route("/elsewhere", Reply::Ok(b"[]".to_vec()));

        let output = fixture.install(&[("OXABL_VERSION", "99.1.0")]);

        assert!(!output.status.success(), "{shell}");
        assert!(
            text(&output.stderr).contains("not https"),
            "{shell}: {}",
            text(&output.stderr)
        );
        assert!(
            !fixture.server.requests().iter().any(|p| p == "/elsewhere"),
            "{shell}"
        );
        assert!(!fixture.target().exists(), "{shell}");
    });
}
