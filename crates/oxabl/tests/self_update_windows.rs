//! `oxabl self-update` on Windows: the binary finds the zip asset of its own
//! target, unpacks `oxabl.exe`, and replaces itself while it runs. The "new
//! binary" is a real executable that prints its version. Other systems take the
//! Linux asset, which `self_update.rs` covers.

#![cfg(windows)]

#[path = "common/fake_exe.rs"]
mod fake_exe;
#[path = "common/fake_github.rs"]
mod fake_github;
#[path = "common/zip_writer.rs"]
mod zip_writer;

use std::path::PathBuf;
use std::process::{Command, Output};

use fake_github::{INSTALLED, Server, WINDOWS_ASSET};
use tempfile::TempDir;
use zip_writer::{DEFLATED, Member, build};

const NEWER: &str = "99.1.0";

struct Fixture {
    dir: TempDir,
    server: Server,
}

impl Fixture {
    /// A copy of the binary in a directory of its own, with its own data and
    /// state directories, so no test touches the binary cargo built.
    fn new() -> Fixture {
        let dir = TempDir::new().unwrap();
        std::fs::create_dir_all(dir.path().join("bin")).unwrap();
        std::fs::copy(
            env!("CARGO_BIN_EXE_oxabl"),
            dir.path().join("bin").join("oxabl.exe"),
        )
        .unwrap();
        Fixture {
            dir,
            server: Server::start(),
        }
    }

    fn binary(&self) -> PathBuf {
        self.dir
            .path()
            .join("bin/oxabl.exe")
            .canonicalize()
            .unwrap()
    }

    fn data(&self) -> PathBuf {
        self.dir.path().join("data/oxabl")
    }

    /// The install record as `install.ps1` writes it: a plain path, with
    /// backslashes.
    fn manage(&self) {
        std::fs::create_dir_all(self.data()).unwrap();
        let plain = self.binary().display().to_string();
        let plain = plain.strip_prefix(r"\\?\").unwrap_or(&plain).to_string();
        let record = serde_json::json!({
            "format": 1,
            "installer": "install.ps1",
            "path": plain,
            "version": INSTALLED,
        });
        std::fs::write(self.data().join("install.json"), record.to_string()).unwrap();
    }

    fn run(&self, args: &[&str]) -> Output {
        Command::new(self.dir.path().join("bin/oxabl.exe"))
            .args(args)
            .env("XDG_DATA_HOME", self.dir.path().join("data"))
            .env("XDG_STATE_HOME", self.dir.path().join("state"))
            .env("OXABL_UPDATE_API_URL", self.server.url())
            .env_remove("CI")
            .env_remove("OXABL_NO_SELF_UPDATE")
            .output()
            .unwrap()
    }

    fn release(&self, version: &str) {
        let archive = build(&[Member::new(
            "oxabl.exe",
            &fake_exe::bytes(version),
            DEFLATED,
        )]);
        self.server
            .release_asset(WINDOWS_ASSET, version, &archive, None);
    }
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}

#[test]
fn a_check_finds_the_windows_asset() {
    let fixture = Fixture::new();
    fixture.release(NEWER);

    let output = fixture.run(&["self-update", "--check", "--json"]);

    assert!(output.status.success(), "{}", text(&output.stderr));
    let verdict: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(verdict["latest"], NEWER);
    assert_eq!(verdict["update"], true);
    assert!(
        fixture
            .server
            .requests()
            .iter()
            .any(|path| path.ends_with("releases/tags/oxabl-v99.1.0")),
        "{:?}",
        fixture.server.requests()
    );
}

#[test]
fn an_update_replaces_the_running_binary_and_keeps_the_record_plain() {
    let fixture = Fixture::new();
    fixture.manage();
    fixture.release(NEWER);

    let output = fixture.run(&["self-update"]);

    assert!(output.status.success(), "{}", text(&output.stderr));
    assert!(
        text(&output.stdout).contains(&format!("updated from {INSTALLED} to {NEWER}")),
        "{}",
        text(&output.stdout)
    );
    let installed = std::fs::read(fixture.dir.path().join("bin/oxabl.exe")).unwrap();
    assert_eq!(installed, fake_exe::bytes(NEWER));
    let record: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(fixture.data().join("install.json")).unwrap(),
    )
    .unwrap();
    assert_eq!(record["version"], NEWER);
    assert_eq!(record["installer"], "self-update");
    let path = record["path"].as_str().unwrap();
    assert!(!path.starts_with(r"\\?\"), "{path}");
    assert_eq!(
        PathBuf::from(path).canonicalize().unwrap(),
        fixture.binary()
    );
    // The running binary could not be deleted: it waits for a later update.
    for entry in std::fs::read_dir(fixture.dir.path().join("bin")).unwrap() {
        let name = entry.unwrap().file_name().to_string_lossy().into_owned();
        assert!(
            name == "oxabl.exe" || name.starts_with(".oxabl-old-"),
            "{name}"
        );
    }
}

#[test]
fn a_binary_the_record_does_not_name_is_not_updated() {
    let fixture = Fixture::new();
    fixture.release(NEWER);
    let before = std::fs::read(fixture.dir.path().join("bin/oxabl.exe")).unwrap();

    let output = fixture.run(&["self-update"]);

    assert_eq!(output.status.code(), Some(2), "{}", text(&output.stderr));
    assert_eq!(
        std::fs::read(fixture.dir.path().join("bin/oxabl.exe")).unwrap(),
        before
    );
}
