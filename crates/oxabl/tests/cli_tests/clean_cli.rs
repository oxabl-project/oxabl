//! `oxabl clean` (`docs/design/rcode-hygiene.md`): what it lists. Every fixture is synthetic and in a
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
         2 to remove, 1 not judged\n"
    );
    assert_eq!(files(dir.path()), before);
    let ignored = fs::read_to_string(ws.join(".oxabl/.gitignore")).unwrap();
    assert!(ignored.ends_with("*\n"), "{ignored}");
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
}

#[test]
fn rcode_outside_the_root_is_named_and_never_listed_to_remove() {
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
}

#[test]
fn a_build_that_holds_the_workspace_stops_the_list() {
    let dir = workspace(CONFIG, &["rcode/gone.r"]);
    let ws = dir.path().join("ws");
    let held = oxabl_common::lock::try_acquire(&ws.join(STATE));
    assert!(matches!(held, oxabl_common::lock::LockOutcome::Held(_)));

    let run = clean(&dir, &[]);
    assert_eq!(run.code, Some(3), "{}", run.stderr);
    assert!(run.stderr.contains("holds"), "{}", run.stderr);
    drop(held);
    assert_eq!(
        rows(&report(&dir, &[]), "candidates"),
        ["rcode/gone.r orphan"]
    );
}

#[test]
fn a_directory_with_no_configuration_is_a_usage_error() {
    let bare = TempDir::new().unwrap();
    fs::create_dir_all(bare.path().join("ws")).unwrap();
    let none = clean(&bare, &[]);
    assert_eq!(none.code, Some(2), "{}", none.stderr);
}
