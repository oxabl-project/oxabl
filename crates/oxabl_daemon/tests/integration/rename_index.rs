//! A rename refuses when the workspace index is out of date: another file can
//! name the routine in a way that the dated index does not show.

use std::fs;
use std::path::Path;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_daemon::SessionHost;
use oxabl_daemon::tools::rename_place;

use crate::common::wait;

const LIB: &str = "PROCEDURE doWork:\n    MESSAGE \"w\".\nEND PROCEDURE.\n";
const MAIN: &str = "DEFINE VARIABLE hLib AS HANDLE NO-UNDO.\n\
    RUN lib.p PERSISTENT SET hLib.\nRUN doWork IN hLib.\n";

/// A workspace whose pass is long enough that a change lands in the middle of
/// it.
fn workspace() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"rename\"\n[workspace.sources]\ninclude_paths = [\".\"]\n",
    )
    .unwrap();
    fs::write(dir.path().join("lib.p"), LIB).unwrap();
    fs::write(dir.path().join("main.p"), MAIN).unwrap();
    for index in 0..200 {
        fs::write(
            dir.path().join(format!("widen-{index}.p")),
            "MESSAGE \"x\".\n",
        )
        .unwrap();
    }
    dir
}

/// Writes a file of the workspace in a tight loop, so each pass is dated by the
/// write that follows it.
struct DiskWriter {
    stop: Arc<AtomicBool>,
    thread: Option<std::thread::JoinHandle<()>>,
}

impl DiskWriter {
    fn start(file: &Path) -> Self {
        let stop = Arc::new(AtomicBool::new(false));
        let thread = {
            let (stop, file) = (stop.clone(), file.to_path_buf());
            std::thread::spawn(move || {
                let mut length = 0usize;
                while !stop.load(Ordering::Relaxed) {
                    length += 1;
                    let _ = fs::write(&file, format!("MESSAGE \"{}\".\n", "x".repeat(length)));
                }
            })
        };
        DiskWriter {
            stop,
            thread: Some(thread),
        }
    }
}

impl Drop for DiskWriter {
    fn drop(&mut self) {
        self.stop.store(true, Ordering::Relaxed);
        if let Some(thread) = self.thread.take() {
            let _ = thread.join();
        }
    }
}

#[test]
fn a_rename_refuses_while_the_index_is_out_of_date_and_goes_through_when_it_is_current() {
    let dir = workspace();
    let root = oxabl_common::canonical_path(dir.path()).unwrap();

    let host = SessionHost::new();
    let outcome = rename_place(&host, &root, ("lib.p", 1, 11), "doTask")
        .expect("the analysis ran")
        .expect("the rename of a routine with a current index");
    assert!(outcome.files.len() >= 2, "{outcome:?}");

    // A write that lands between the end of a pass and the check that follows
    // it dates the index. The writer never stops, but a write misses that
    // window on some attempts, so ask until one is dated.
    let writer = DiskWriter::start(&root.join("widen-0.p"));
    let mut refused = None;
    wait::until(
        "a rename over an index that each write dates is refused",
        || {
            let host = SessionHost::new();
            refused = rename_place(&host, &root, ("lib.p", 1, 11), "doTask")
                .expect("the analysis ran")
                .err();
            refused.is_some()
        },
    );
    drop(writer);
    let refused = refused.expect("the wait ended with a refusal");
    assert!(
        refused
            .reasons
            .iter()
            .any(|reason| reason.contains("not ready or is out of date")),
        "{refused:?}"
    );
}
