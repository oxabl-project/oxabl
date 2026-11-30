//! A real executable that stands in for a release binary on any system: it
//! prints `oxabl <version>` and exits 0 whatever it is asked, and with the
//! argument `wait` it first waits for 60 s. It is built with `rustc` once for
//! each version in a test process.

#![allow(dead_code)]

use std::collections::HashMap;
use std::path::PathBuf;
use std::process::Command;
use std::sync::Mutex;

static BUILT: Mutex<Option<HashMap<String, Vec<u8>>>> = Mutex::new(None);

/// The bytes of an executable that says `oxabl <version>`.
pub fn bytes(version: &str) -> Vec<u8> {
    let mut built = BUILT.lock().unwrap();
    built
        .get_or_insert_with(HashMap::new)
        .entry(version.to_string())
        .or_insert_with(|| compile(version))
        .clone()
}

fn compile(version: &str) -> Vec<u8> {
    let dir = tempfile::TempDir::new().unwrap();
    let source = dir.path().join("fake.rs");
    std::fs::write(
        &source,
        format!(
            "fn main() {{\n\
             if std::env::args().nth(1).as_deref() == Some(\"wait\") {{\n\
             std::thread::sleep(std::time::Duration::from_secs(60));\n\
             }}\n\
             println!(\"oxabl {version}\");\n\
             }}\n"
        ),
    )
    .unwrap();
    let out: PathBuf = dir.path().join("fake.exe");
    let rustc = std::env::var("RUSTC").unwrap_or_else(|_| "rustc".into());
    let status = Command::new(rustc)
        .args([
            "--edition",
            "2021",
            "-C",
            "opt-level=0",
            "-C",
            "debuginfo=0",
            "-o",
        ])
        .arg(&out)
        .arg(&source)
        .status()
        .expect("rustc must be on PATH to build the fake executable");
    assert!(status.success(), "rustc failed on the fake executable");
    std::fs::read(out).unwrap()
}
