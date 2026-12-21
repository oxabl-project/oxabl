//! The ratchet over a synthetic workspace with real clippy runs.

use super::*;

const UNWRAP: &str = "pub fn take(x: Option<u32>) -> u32 {\n    x.unwrap()\n}\n";
const NEWER_THAN_ANY: &str = "0.1.9999";
const UNWRAP_USED: &str = "clippy::unwrap_used";

/// A workspace of two crates, `alpha` with one finding and `beta` with none.
struct Workspace(PathBuf);

impl Workspace {
    fn new(name: &str) -> Workspace {
        let root =
            std::env::temp_dir().join(format!("xtask-ratchet-{name}-{}", std::process::id()));
        std::fs::remove_dir_all(&root).ok();
        let workspace = Workspace(root);
        workspace.write(
            "Cargo.toml",
            "[workspace]\nresolver = \"3\"\nmembers = [\"alpha\", \"beta\"]\n",
        );
        for name in ["alpha", "beta"] {
            workspace.write(
                &format!("{name}/Cargo.toml"),
                &format!("[package]\nname = \"{name}\"\nversion = \"0.0.0\"\nedition = \"2024\"\n"),
            );
        }
        workspace.write(&format!("{CLIPPY_CONF_SUBDIR}/clippy.toml"), "");
        workspace.write("alpha/src/lib.rs", UNWRAP);
        workspace.write("beta/src/lib.rs", "pub fn nothing() {}\n");
        workspace
    }

    fn write(&self, file: &str, text: &str) {
        let path = self.0.join(file);
        let parent = path.parent().expect("a file has a parent");
        std::fs::create_dir_all(parent).expect("create directory");
        std::fs::write(path, text).expect("write file");
    }

    fn ratchet(&self) -> String {
        std::fs::read_to_string(self.0.join(RATCHET_FILE)).expect("read the ratchet")
    }

    fn counts(&self) -> Counts {
        collect_counts(&self.0).expect("clippy counts the workspace")
    }
}

impl Drop for Workspace {
    fn drop(&mut self) {
        std::fs::remove_dir_all(&self.0).ok();
    }
}

fn key(package: &str) -> (String, String) {
    (package.to_owned(), UNWRAP_USED.to_owned())
}

#[test]
fn a_cached_run_and_a_run_after_an_unrelated_change_count_as_a_clean_run() {
    let workspace = Workspace::new("cache");
    let first = workspace.counts();
    assert_eq!(first, Counts::from([(key("alpha"), 1)]));
    assert_eq!(workspace.counts(), first, "a second run reads the cache");

    workspace.write("beta/src/lib.rs", UNWRAP);
    let changed = workspace.counts();
    assert_eq!(
        changed,
        Counts::from([(key("alpha"), 1), (key("beta"), 1)]),
        "alpha keeps its count while beta is checked again"
    );
    std::fs::remove_dir_all(workspace.0.join("target")).expect("remove the cache");
    assert_eq!(workspace.counts(), changed, "a clean run");
}

#[test]
fn an_older_clippy_cannot_check_the_ratchet() {
    let workspace = Workspace::new("older-check");
    workspace.write(
        RATCHET_FILE,
        &format!("# clippy: {NEWER_THAN_ANY}\nalpha {UNWRAP_USED} 1\n"),
    );
    let message = check_ratchet_at(&workspace.0).expect_err("the counts are not established");
    assert!(message.contains("cannot establish"), "{message}");
    assert!(message.contains(NEWER_THAN_ANY), "{message}");
}

#[test]
fn an_older_clippy_cannot_update_the_ratchet() {
    let workspace = Workspace::new("older-update");
    // The newer release counted a finding that this one does not report.
    let written = format!("# clippy: {NEWER_THAN_ANY}\nalpha {UNWRAP_USED} 1\n");
    workspace.write(RATCHET_FILE, &written);
    workspace.write("alpha/src/lib.rs", "pub fn nothing() {}\n");
    let message = update_ratchet(&workspace.0).expect_err("the update is refused");
    assert!(message.contains(NEWER_THAN_ANY), "{message}");
    assert_eq!(workspace.ratchet(), written, "the file is left as it was");
}

#[test]
fn an_update_records_the_clippy_that_counted_and_the_check_wants_it() {
    let workspace = Workspace::new("record");
    update_ratchet(&workspace.0).expect("the first update writes the file");
    let written = workspace.ratchet();
    let running = release::running(&workspace.0).expect("clippy has a release");
    assert!(
        written.contains(&format!("# clippy: {running}\n")),
        "{written}"
    );
    check_ratchet_at(&workspace.0).expect("the counts of the update pass");

    workspace.write(RATCHET_FILE, &format!("alpha {UNWRAP_USED} 1\n"));
    let message = check_ratchet_at(&workspace.0).expect_err("no release is recorded");
    assert!(message.contains("cannot establish"), "{message}");
}

#[test]
fn a_difference_under_another_clippy_names_both_releases() {
    let workspace = Workspace::new("newer");
    workspace.write(
        RATCHET_FILE,
        &format!("# clippy: 0.1.1\nalpha {UNWRAP_USED} 2\n"),
    );
    let message = check_ratchet_at(&workspace.0).expect_err("the count went down");
    let running = release::running(&workspace.0).expect("clippy has a release");
    assert!(message.contains("2 -> 1"), "{message}");
    assert!(message.contains("0.1.1"), "{message}");
    assert!(message.contains(&running.to_string()), "{message}");
}
