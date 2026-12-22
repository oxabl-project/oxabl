//! `oxabl clean` (`docs/design/rcode-hygiene.md`): what it lists, what it
//! removes and, above all, what it keeps. Every fixture is synthetic and in a
//! temporary directory, and the times of the files are set, so no test waits.

use std::collections::BTreeMap;
use std::fs::{self, File};
use std::path::Path;
use std::process::Command;
use std::time::{Duration, SystemTime};

use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"p\"\n\n\
                      [workspace.sources]\ninclude_paths = [\"src\", \"rcode\"]\n";

const STATE: &str = ".oxabl/build";

fn at(age: u64) -> SystemTime {
    SystemTime::UNIX_EPOCH + Duration::from_secs(1_700_000_000 - age)
}

fn set_time(path: &Path, time: SystemTime) {
    let file = File::options().write(true).open(path).unwrap();
    file.set_modified(time).unwrap();
}

fn write(path: &Path, contents: &str, age: u64) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).unwrap();
    }
    fs::write(path, contents).unwrap();
    set_time(path, at(age));
}

/// A workspace at `<temp>/ws` with these files, each with the age 0.
fn workspace(config: &str, files: &[&str]) -> TempDir {
    let dir = TempDir::new().unwrap();
    write(&dir.path().join("ws/oxabl.toml"), config, 0);
    // An entry of `include_paths` that holds nothing keeps all r-code.
    write(&dir.path().join("ws/src/present.p"), "", 0);
    for file in files {
        write(&dir.path().join("ws").join(file), "r", 0);
    }
    dir
}

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

fn clean(dir: &TempDir, args: &[&str]) -> Run {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path().join("ws"))
        .env_remove("OXABL_DLC_SOURCES")
        .env_remove("OXABL_BUILD_OVERLAY")
        .arg("clean")
        .args(args)
        .output()
        .unwrap();
    Run {
        code: output.status.code(),
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

/// The `--json` document of a run that ended with exit 0.
fn report(dir: &TempDir, args: &[&str]) -> serde_json::Value {
    let run = clean(dir, &[args, &["--json"]].concat());
    assert_eq!(run.code, Some(0), "{}\n{}", run.stdout, run.stderr);
    serde_json::from_str(&run.stdout).unwrap()
}

/// The rows of `key`, each as `path reason`.
fn rows(report: &serde_json::Value, key: &str) -> Vec<String> {
    let text = |value: &serde_json::Value| value.as_str().unwrap().to_string();
    let rows = report[key].as_array().unwrap();
    rows.iter()
        .map(|row| format!("{} {}", text(&row["path"]), text(&row["reason"])))
        .collect()
}

fn removed(report: &serde_json::Value) -> Vec<String> {
    let removed = report["removed"].as_array().unwrap();
    removed
        .iter()
        .map(|path| path.as_str().unwrap().to_string())
        .collect()
}

/// Every file below `directory` with its bytes, the state directory left out.
fn files(directory: &Path) -> BTreeMap<String, Vec<u8>> {
    let mut found = BTreeMap::new();
    let mut folders = vec![directory.to_path_buf()];
    while let Some(folder) = folders.pop() {
        for entry in fs::read_dir(folder).unwrap() {
            let path = entry.unwrap().path();
            if path.ends_with(".oxabl") {
                continue;
            }
            if path.is_dir() {
                folders.push(path);
            } else {
                let name = path.strip_prefix(directory).unwrap();
                let name = name.to_string_lossy().replace('\\', "/");
                found.insert(name, fs::read(path).unwrap());
            }
        }
    }
    found
}

#[test]
fn a_list_names_each_file_and_changes_none() {
    let dir = workspace(CONFIG, &["rcode/gone.r", "rcode/old.r", "loose/away.r"]);
    let ws = dir.path().join("ws");
    write(&ws.join("src/old.p"), "MESSAGE \"1\".\n", 0);
    write(&ws.join("rcode/old.r"), "r", 60);
    let before = files(dir.path());

    let plain = report(&dir, &[]);
    assert_eq!(rows(&plain, "candidates"), ["rcode/gone.r orphan"]);
    assert_eq!(rows(&plain, "not_judged"), ["loose/away.r off-propath"]);

    let stale = report(&dir, &["--stale"]);
    assert_eq!(
        rows(&stale, "candidates"),
        ["rcode/gone.r orphan", "rcode/old.r stale"]
    );
    assert_eq!(stale["candidates"][1]["input"], "src/old.p");

    let text = clean(&dir, &["--stale"]);
    assert_eq!(
        text.stdout,
        "orphan  rcode/gone.r\n\
         stale  rcode/old.r (older than src/old.p)\n\
         not judged  loose/away.r (off-propath)\n\
         2 to remove, 1 not judged\n\
         `oxabl clean --remove` removes the files of this list\n"
    );
    assert_eq!(files(dir.path()), before);
    let ignored = fs::read_to_string(ws.join(".oxabl/.gitignore")).unwrap();
    assert!(ignored.ends_with("*\n"), "{ignored}");
}

#[test]
fn a_removal_takes_the_files_of_the_list_and_no_other() {
    let dir = workspace(CONFIG, &["rcode/a/gone.r", "rcode/old.r"]);
    let ws = dir.path().join("ws");
    write(&ws.join("src/old.p"), "MESSAGE \"1\".\n", 0);
    write(&ws.join("rcode/old.r"), "r", 60);
    report(&dir, &["--stale"]);
    write(&ws.join("rcode/later.r"), "r", 0);

    let removal = report(&dir, &["--remove"]);
    assert_eq!(removed(&removal), ["rcode/a/gone.r", "rcode/old.r"]);
    assert_eq!(rows(&removal, "new"), ["rcode/later.r orphan"]);
    assert!(!ws.join("rcode/a/gone.r").exists());
    assert!(!ws.join("rcode/old.r").exists());
    assert!(ws.join("rcode/a").is_dir(), "no directory is removed");
    assert!(ws.join("rcode/later.r").exists());
    assert!(ws.join("src/old.p").exists());

    // The list is used up.
    let again = clean(&dir, &["--remove"]);
    assert_eq!(again.code, Some(2), "{}", again.stdout);
    assert!(again.stderr.contains("no list"), "{}", again.stderr);
    assert!(ws.join("rcode/later.r").exists());
}

#[test]
fn a_file_that_changed_after_the_list_stays() {
    let names = ["bytes", "time", "source", "deleted", "aged", "kept"];
    let listed: Vec<String> = names.iter().map(|n| format!("rcode/{n}.r")).collect();
    let listed: Vec<&str> = listed.iter().map(String::as_str).collect();
    let dir = workspace(CONFIG, &listed);
    let ws = dir.path().join("ws");
    write(&ws.join("rcode/aged.r"), "r", 60);
    assert_eq!(rows(&report(&dir, &["--stale"]), "candidates").len(), 6);

    // Other bytes of the same length and time.
    write(&ws.join("rcode/bytes.r"), "s", 0);
    set_time(&ws.join("rcode/time.r"), at(1));
    write(&ws.join("src/source.p"), "MESSAGE \"1\".\n", 60);
    fs::remove_file(ws.join("rcode/deleted.r")).unwrap();
    // No orphan now, and stale: not what the list showed.
    write(&ws.join("src/aged.p"), "MESSAGE \"1\".\n", 0);

    let removal = report(&dir, &["--remove"]);
    assert_eq!(removed(&removal), ["rcode/kept.r"]);
    assert_eq!(
        rows(&removal, "kept"),
        [
            "rcode/aged.r reason-changed",
            "rcode/bytes.r changed",
            "rcode/deleted.r gone",
            "rcode/source.r no-longer-a-candidate",
            "rcode/time.r changed",
        ]
    );
    for name in ["aged", "bytes", "source", "time"] {
        assert!(ws.join(format!("rcode/{name}.r")).exists(), "{name}");
    }
}

#[cfg(unix)]
#[test]
fn a_file_or_a_folder_that_became_a_link_stays() {
    use std::os::unix::fs::symlink;

    let dir = workspace(CONFIG, &["rcode/file.r", "rcode/folder/in.r"]);
    let ws = dir.path().join("ws");
    let outside = dir.path().join("outside");
    write(&outside.join("file.r"), "r", 0);
    write(&outside.join("in.r"), "r", 0);
    report(&dir, &[]);

    fs::remove_file(ws.join("rcode/file.r")).unwrap();
    symlink(outside.join("file.r"), ws.join("rcode/file.r")).unwrap();
    fs::remove_dir_all(ws.join("rcode/folder")).unwrap();
    symlink(&outside, ws.join("rcode/folder")).unwrap();

    let removal = report(&dir, &["--remove"]);
    assert_eq!(removed(&removal), Vec::<String>::new());
    assert!(ws.join("rcode/file.r").is_symlink());
    assert!(outside.join("file.r").exists() && outside.join("in.r").exists());
}

#[test]
fn what_the_project_delivers_or_oxabl_owns_is_not_listed() {
    let config = format!("{CONFIG}rcode_only = [\"rcode/vendor\"]\ndlc = \"dlc\"\n");
    let dir = workspace(
        &config,
        &[
            "rcode/vendor/a.r",
            "dlc/b.r",
            "out/c.r",
            "rcode/installed.r",
            "rcode/gone.r",
        ],
    );
    let ws = dir.path().join("ws");
    write(&ws.join("out/.oxabl-output"), "", 0);
    let manifest = "{\"path\":\"rcode/installed.r\"}\n";
    write(&ws.join(STATE).join("installed"), manifest, 0);

    let listing = report(&dir, &["--stale"]);
    assert_eq!(rows(&listing, "candidates"), ["rcode/gone.r orphan"]);
    assert_eq!(rows(&listing, "not_judged"), Vec::<String>::new());
    let removal = report(&dir, &["--remove"]);
    assert_eq!(removed(&removal), ["rcode/gone.r"]);
}

#[test]
fn rcode_outside_the_root_is_named_and_never_removed() {
    let config = "[workspace]\nname = \"p\"\n\n\
                  [workspace.sources]\ninclude_paths = [\"../shared\"]\n";
    let dir = workspace(config, &[]);
    write(&dir.path().join("shared/a.r"), "r", 0);

    let listing = report(&dir, &[]);
    assert_eq!(rows(&listing, "candidates"), Vec::<String>::new());
    let not_judged = rows(&listing, "not_judged");
    assert!(
        not_judged.len() == 1 && not_judged[0].ends_with("a.r outside-root"),
        "{not_judged:?}"
    );
    let removal = report(&dir, &["--remove"]);
    assert_eq!(removed(&removal), Vec::<String>::new());
    assert!(dir.path().join("shared/a.r").exists());
}

#[test]
fn a_build_that_holds_the_workspace_stops_both_runs() {
    let dir = workspace(CONFIG, &["rcode/gone.r"]);
    let ws = dir.path().join("ws");
    report(&dir, &[]);
    let held = oxabl_common::lock::try_acquire(&ws.join(STATE));
    assert!(matches!(held, oxabl_common::lock::LockOutcome::Held(_)));

    for args in [&[][..], &["--remove"]] {
        let run = clean(&dir, args);
        assert_eq!(run.code, Some(3), "{args:?}: {}", run.stderr);
        assert!(run.stderr.contains("holds"), "{}", run.stderr);
    }
    assert!(ws.join("rcode/gone.r").exists());
    drop(held);
    assert_eq!(removed(&report(&dir, &["--remove"])), ["rcode/gone.r"]);
}

#[test]
fn a_usage_error_removes_nothing() {
    let dir = workspace(CONFIG, &["rcode/gone.r"]);
    let ws = dir.path().join("ws");
    report(&dir, &[]);

    let both = clean(&dir, &["--stale", "--remove"]);
    assert_eq!(both.code, Some(2), "{}", both.stderr);

    fs::write(ws.join(STATE).join("clean.json"), "{}").unwrap();
    let damaged = clean(&dir, &["--remove"]);
    assert_eq!(damaged.code, Some(2), "{}", damaged.stderr);
    assert!(damaged.stderr.contains("not a list"), "{}", damaged.stderr);
    assert!(ws.join("rcode/gone.r").exists());

    let bare = TempDir::new().unwrap();
    fs::create_dir_all(bare.path().join("ws")).unwrap();
    let none = clean(&bare, &[]);
    assert_eq!(none.code, Some(2), "{}", none.stderr);
}

#[cfg(unix)]
#[test]
fn a_file_that_cannot_be_removed_ends_with_exit_3() {
    use std::os::unix::fs::PermissionsExt as _;

    let dir = workspace(CONFIG, &["rcode/locked/a.r", "rcode/b.r"]);
    let locked = dir.path().join("ws/rcode/locked");
    report(&dir, &[]);
    fs::set_permissions(&locked, fs::Permissions::from_mode(0o555)).unwrap();
    let run = clean(&dir, &["--remove"]);
    fs::set_permissions(&locked, fs::Permissions::from_mode(0o755)).unwrap();

    assert_eq!(run.code, Some(3), "{}\n{}", run.stdout, run.stderr);
    assert!(
        run.stdout
            .contains("removed  rcode/b.r\nfailed  rcode/locked/a.r: "),
        "{}",
        run.stdout
    );
    assert!(locked.join("a.r").exists());
}

#[test]
fn a_source_that_only_the_overlay_of_the_build_names_keeps_its_rcode() {
    let config = CONFIG.replace("\"src\", ", "");
    let dir = workspace(&config, &["rcode/kept.r", "rcode/tool.p"]);
    let ws = dir.path().join("ws");
    write(&dir.path().join("sources/kept.p"), "MESSAGE \"1\".\n", 0);
    let overlay = "[workspace.sources]\ninclude_paths = [\"rcode\", \"../sources\"]\n";
    write(&ws.join("ci.toml"), overlay, 0);
    let with = report(&dir, &["--config-overlay", "ci.toml"]);
    assert_eq!(rows(&with, "candidates"), Vec::<String>::new());
    let without = report(&dir, &[]);
    assert_eq!(rows(&without, "candidates"), ["rcode/kept.r orphan"]);
    // The list was made without the overlay: the new judgment has the last word.
    let removal = report(&dir, &["--remove", "--config-overlay", "ci.toml"]);
    assert_eq!(removed(&removal), Vec::<String>::new());
    assert!(ws.join("rcode/kept.r").exists());
}
