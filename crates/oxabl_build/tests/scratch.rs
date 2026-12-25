//! The scratch database without a worker: its configuration, its directory,
//! the create command and the removal of what an earlier run left. The tests
//! that start workers on a scratch database are in the umbrella crate
//! (`build_tests/schema_workers.rs`), against the fake AVM.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_build::config::BuildWorkspace;
use oxabl_build::error::BuildError;
use oxabl_build::scratch::{ScratchDb, ScratchError};
use oxabl_build::worker::Cancel;

fn open(root: &Path, scratch_table: &str) -> Result<BuildWorkspace, BuildError> {
    fs::write(
        root.join("oxabl.toml"),
        format!(
            "[workspace]\nname = \"t\"\n\n[workspace.preprocessor]\nproversion = \"12.8\"\n\n{scratch_table}"
        ),
    )
    .unwrap();
    BuildWorkspace::open(Some(root))
}

fn scratch_dir(workspace: &BuildWorkspace) -> PathBuf {
    workspace.settings.state_dir.join("scratch")
}

/// A scratch table whose create command is `command`.
fn table(command: &[&str]) -> String {
    let quoted: Vec<String> = command.iter().map(|arg| format!("{arg:?}")).collect();
    format!(
        "[build.scratch]\ncreate = [{}]\ncommand = [\"worker\", \"{{program}}\", \"{{db}}\"]\n",
        quoted.join(", ")
    )
}

#[test]
fn a_placeholder_that_a_scratch_key_does_not_take_is_a_usage_error() {
    let dir = tempfile::tempdir().unwrap();
    for (config, key) in [
        (
            "[build.scratch]\ncreate = [\"prodb\", \"{root}\"]\n",
            "[build.scratch].create",
        ),
        (
            "[build.scratch]\ncommand = [\"w\", \"{worker}\"]\n",
            "[build.scratch].command",
        ),
        (
            "[build.scratch]\ncommand = [\"w\", \"{nope}\"]\n",
            "[build.scratch].command",
        ),
        (
            "[build.scratch]\ncreate = [\"\"]\n",
            "[build.scratch].create",
        ),
    ] {
        let error = open(dir.path(), config).err().unwrap_or_else(|| {
            panic!("`{config}` must be refused");
        });
        assert!(matches!(error, BuildError::Usage(_)), "{error:?}");
        assert!(error.to_string().contains(key), "{error}");
    }
    let accepted = open(
        dir.path(),
        "[build.scratch]\ncreate = [\"prodb\", \"{db}\", \"empty\"]\ncommand = [\"w\", \"{db}\", \"{root}\", \"{program}\"]\n",
    );
    assert!(accepted.is_ok(), "{:?}", accepted.err());
}

#[test]
fn a_misspelt_scratch_key_is_refused() {
    let dir = tempfile::tempdir().unwrap();
    let error = open(dir.path(), "[build.scratch]\ncreat = [\"x\"]\n").expect_err("an unknown key");
    assert!(error.to_string().contains("creat"), "{error}");
}

// A scratch database is Unix only: on Windows `ScratchDb::create` refuses
// before it reads the keys.
#[cfg(unix)]
#[test]
fn both_scratch_keys_are_needed_and_none_is_guessed() {
    let dir = tempfile::tempdir().unwrap();
    for config in [
        String::new(),
        "[build.scratch]\ncreate = [\"prodb\", \"{db}\", \"empty\"]\n".to_string(),
        "[build.scratch]\ncommand = [\"w\", \"{db}\"]\n".to_string(),
    ] {
        let workspace = open(dir.path(), &config).unwrap();
        let error = ScratchDb::create(&workspace, &Cancel::new())
            .err()
            .expect("an incomplete configuration");
        assert!(matches!(error, ScratchError::NotConfigured(_)), "{error:?}");
        assert!(
            error.to_string().contains("[build.scratch].create"),
            "{error}"
        );
        assert!(
            !scratch_dir(&workspace).exists(),
            "nothing is made before the configuration is complete"
        );
    }
}

#[cfg(unix)]
#[test]
fn a_directory_that_exists_is_not_taken_for_new_databases() {
    let dir = tempfile::tempdir().unwrap();
    let workspace = open(dir.path(), &table(&["true", "{db}"])).unwrap();
    let existing = dir.path().join("existing");
    fs::create_dir(&existing).unwrap();
    fs::write(existing.join("db.db"), "data").unwrap();

    let made = ScratchDb::create_in(&workspace, existing.clone(), "marker", &[], &Cancel::new());

    let error = made.err().expect("an existing directory");
    assert!(matches!(error, ScratchError::Create(_)), "{error:?}");
    assert_eq!(fs::read_to_string(existing.join("db.db")).unwrap(), "data");
    assert!(!existing.join("marker").exists());
}

#[cfg(not(unix))]
#[test]
fn a_system_with_no_scratch_databases_says_so_and_makes_nothing() {
    let dir = tempfile::tempdir().unwrap();
    let workspace = open(dir.path(), &table(&["true"])).unwrap();
    let error = ScratchDb::create(&workspace, &Cancel::new())
        .err()
        .expect("scratch databases are Unix only");
    assert_eq!(error, ScratchError::Unsupported);
    assert!(error.to_string().contains("Unix only"));
    assert!(!scratch_dir(&workspace).exists());
    assert_eq!(BuildError::from(error).exit_code(), 2);
}

#[cfg(unix)]
mod unix {
    use super::*;
    use oxabl_build::scratch;

    const OLD_A: &str = "0123456789abcdef";
    const OLD_B: &str = "fedcba9876543210";

    fn names(directory: &Path) -> Vec<String> {
        let mut names: Vec<String> = fs::read_dir(directory)
            .map(|entries| {
                entries
                    .flatten()
                    .map(|entry| entry.file_name().to_string_lossy().into_owned())
                    .collect()
            })
            .unwrap_or_default();
        names.sort();
        names
    }

    #[test]
    fn the_directory_holds_the_database_and_goes_with_the_value() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = open(dir.path(), &table(&["touch", "{db}.db"])).unwrap();
        let made = ScratchDb::create(&workspace, &Cancel::new()).expect("the create command works");
        let target = made.target().paths()[0].to_string();
        let directory = made.dir().to_path_buf();
        assert!(directory.starts_with(scratch_dir(&workspace)));
        assert!(Path::new(&format!("{target}.db")).is_file());
        assert_eq!(Path::new(&target), directory.join("db"));
        let mode = fs::metadata(&directory).unwrap().permissions();
        assert_eq!(
            std::os::unix::fs::PermissionsExt::mode(&mode) & 0o077,
            0,
            "the directory is private"
        );
        drop(made);
        assert!(
            !directory.exists(),
            "the drop removes the directory by its name"
        );
    }

    #[test]
    fn a_failed_create_command_leaves_no_directory_and_shows_its_output() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = open(
            dir.path(),
            &table(&["sh", "-c", "echo no-licence-for-prodb >&2; exit 3"]),
        )
        .unwrap();
        let error = ScratchDb::create(&workspace, &Cancel::new())
            .err()
            .expect("the create command fails");
        let ScratchError::Create(message) = &error else {
            panic!("{error:?}");
        };
        assert!(message.contains("no-licence-for-prodb"), "{message}");
        assert!(message.contains("[build.scratch].create"), "{message}");
        assert_eq!(BuildError::from(error).exit_code(), 3);
        assert_eq!(
            names(&scratch_dir(&workspace)),
            ["registry.lock"],
            "no run directory is left"
        );
    }

    #[test]
    fn a_create_command_that_is_not_there_is_a_failure_and_not_a_hang() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = open(dir.path(), &table(&["/nonexistent/prodb"])).unwrap();
        let error = ScratchDb::create(&workspace, &Cancel::new())
            .err()
            .expect("no such program");
        assert!(error.to_string().contains("/nonexistent/prodb"), "{error}");
    }

    #[test]
    fn a_cancel_stops_a_create_command_that_does_not_end() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = open(dir.path(), &table(&["sleep", "600"])).unwrap();
        let cancel = Cancel::new();
        let stopper = cancel.clone();
        let thread = std::thread::spawn(move || {
            std::thread::sleep(std::time::Duration::from_millis(200));
            stopper.cancel();
        });
        let error = ScratchDb::create(&workspace, &cancel)
            .err()
            .expect("the cancel stops the command");
        thread.join().unwrap();
        assert_eq!(error, ScratchError::Cancelled);
        assert_eq!(BuildError::from(error).exit_code(), 130);
        assert_eq!(names(&scratch_dir(&workspace)), ["registry.lock"]);
    }

    fn leave_old_directories(root: &Path) {
        for name in [OLD_A, OLD_B] {
            let old = root.join(name);
            fs::create_dir_all(old.join("inner")).unwrap();
            fs::write(old.join("db.db"), b"left by a run that was killed").unwrap();
        }
        fs::write(root.join("a-file.txt"), b"not a run directory").unwrap();
        fs::create_dir_all(root.join("keep-me")).unwrap();
        fs::write(root.join("keep-me").join("note"), b"not an id").unwrap();
        std::os::unix::fs::symlink("keep-me", root.join("fedcba9876543211")).unwrap();
    }

    #[test]
    fn directories_of_earlier_runs_are_listed_and_removed_by_name() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = open(dir.path(), &table(&["touch", "{db}.db"])).unwrap();
        let root = scratch_dir(&workspace);
        fs::create_dir_all(&root).unwrap();
        leave_old_directories(&root);

        let made = ScratchDb::create(&workspace, &Cancel::new()).unwrap();

        assert_eq!(made.stale(), [OLD_A, OLD_B]);
        let left = names(&root);
        assert!(!left.contains(&OLD_A.to_string()) && !left.contains(&OLD_B.to_string()));
        for kept in ["a-file.txt", "keep-me", "fedcba9876543211"] {
            assert!(left.contains(&kept.to_string()), "{kept} stays: {left:?}");
        }
        assert!(
            root.join("keep-me").join("note").is_file(),
            "a link is not followed"
        );
        assert!(made.dir().is_dir(), "the new directory is not stale");
    }

    #[test]
    fn a_directory_that_another_run_still_holds_is_not_removed() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = open(dir.path(), &table(&["touch", "{db}.db"])).unwrap();
        let first = ScratchDb::create(&workspace, &Cancel::new()).unwrap();
        let abandoned = scratch_dir(&workspace).join(OLD_A);
        fs::create_dir_all(&abandoned).unwrap();

        let second = ScratchDb::create(&workspace, &Cancel::new()).unwrap();

        assert_eq!(second.stale(), [OLD_A], "only the abandoned directory");
        assert!(first.dir().is_dir(), "the directory of a live run stays");
        assert!(Path::new(&format!("{}.db", first.target().paths()[0])).is_file());
        assert_ne!(first.dir(), second.dir());
        let listed = scratch::remove_stale(&workspace.settings.state_dir).unwrap();
        assert!(listed.is_empty(), "both runs are live: {listed:?}");
        drop(first);
        let after = scratch::remove_stale(&workspace.settings.state_dir).unwrap();
        assert!(
            after.is_empty(),
            "a dropped run removed its own directory: {after:?}"
        );
        assert!(second.dir().is_dir());
    }

    #[test]
    fn a_directory_of_a_killed_run_is_stale_though_its_lock_file_is_there() {
        let dir = tempfile::tempdir().unwrap();
        let workspace = open(dir.path(), &table(&["touch", "{db}.db"])).unwrap();
        let root = scratch_dir(&workspace);
        let killed = root.join(OLD_B);
        fs::create_dir_all(&killed).unwrap();
        fs::write(killed.join("scratch.lock"), b"").unwrap();
        fs::write(killed.join("scratch.lock.holder"), b"1").unwrap();

        let listed = scratch::remove_stale(&workspace.settings.state_dir).unwrap();

        assert_eq!(listed, [OLD_B]);
        assert!(!killed.exists());
        assert!(
            scratch::remove_stale(&workspace.settings.state_dir)
                .unwrap()
                .is_empty(),
            "a second call finds nothing"
        );
    }
}
