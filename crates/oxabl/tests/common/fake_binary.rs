//! The path of the fake AVM binary. `build_support` includes this file on its own.

use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::OnceLock;

/// The `oxabl_fake_avm` binary, built next to the `oxabl` binary on first use.
pub fn fake_avm() -> &'static Path {
    static PATH: OnceLock<PathBuf> = OnceLock::new();
    PATH.get_or_init(|| {
        let exe = std::env::var_os("NEXTEST_BIN_EXE_oxabl")
            .map(PathBuf::from)
            .unwrap_or_else(|| PathBuf::from(env!("CARGO_BIN_EXE_oxabl")));
        let profile_dir = exe.parent().expect("the oxabl binary has a directory");
        let fake = profile_dir.join(format!("oxabl_fake_avm{}", std::env::consts::EXE_SUFFIX));
        if std::env::var_os("OXABL_FAKE_AVM_PREBUILT").is_some() && fake.exists() {
            return fake;
        }
        let target_dir = profile_dir
            .parent()
            .expect("a profile directory has a parent");
        let mut cargo = Command::new(env!("CARGO"));
        cargo
            .args(["build", "--quiet", "-p", "oxabl_fake_avm", "--target-dir"])
            .arg(target_dir);
        let profile = profile_dir
            .file_name()
            .and_then(|name| name.to_str())
            .unwrap_or("debug");
        if profile != "debug" {
            cargo.args(["--profile", profile]);
        }
        let status = cargo.status().expect("cargo runs");
        assert!(status.success(), "building oxabl_fake_avm failed");
        assert!(fake.exists(), "{} was not built", fake.display());
        fake
    })
}
