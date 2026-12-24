//! A run reads each include once, and looks each path up once.
//!
//! A test build of the binary counts the reads and the existence checks of
//! each path, and prints the counts when `OXABL_TEST_TALLY` and
//! `OXABL_TEST_FS_TALLY` are set. A path is
//! counted as the reader spelled it, so the counts of one file are summed over
//! its spellings.
//!
//! All fixtures are synthetic ABL written for this file.

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

const ROOTS: usize = 40;

/// The count of `event` for the paths that end in `name`, and the output.
fn counted(dir: &Path, args: &[&str], event: &str, name: &str) -> (usize, String) {
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir)
        .env("OXABL_TEST_TALLY", "1")
        .env("OXABL_TEST_FS_TALLY", "1")
        .args(args)
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    let count = String::from_utf8_lossy(&out.stderr)
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: tally "))
        .filter_map(|line| line.strip_prefix(event)?.strip_prefix(' '))
        .filter_map(|line| line.split_once(' '))
        .filter(|(_, path)| path.ends_with(name))
        .map(|(count, _)| count.parse::<usize>().unwrap())
        .sum();
    (count, stdout)
}

/// [`ROOTS`] programs under `src` that each include `lib/shared.i` twice.
fn workspace(dir: &Path) {
    let (src, lib) = (dir.join("src"), dir.join("lib"));
    fs::create_dir_all(&src).unwrap();
    fs::create_dir_all(&lib).unwrap();
    fs::write(
        dir.join("oxabl.toml"),
        "[workspace]\nname = \"reads\"\n\n[workspace.sources]\ninclude_paths = [\"lib\", \"src\"]\n",
    )
    .unwrap();
    fs::write(lib.join("shared.i"), "MESSAGE \"shared\".\n").unwrap();
    for n in 0..ROOTS {
        fs::write(
            src.join(format!("root{n}.p")),
            "{shared.i}\n{shared.i}\nMESSAGE \"root\".\n",
        )
        .unwrap();
    }
}

#[test]
fn effects_reads_an_include_of_many_programs_once() {
    let tmp = TempDir::new().unwrap();
    workspace(tmp.path());
    fs::write(tmp.path().join("app.df"), "ADD TABLE \"item\"\n").unwrap();
    let args = [
        "effects",
        "--index-report",
        "--schema",
        "app.df",
        "-j",
        "8",
        "src",
    ];
    let (reads, stdout) = counted(tmp.path(), &args, "fs.read", "shared.i");
    assert!(
        !stdout.is_empty(),
        "the fixture must give a report: {stdout}"
    );
    assert_eq!(reads, 1, "reads of the include");
}

#[test]
fn a_build_refresh_reads_an_include_of_many_programs_once() {
    let tmp = TempDir::new().unwrap();
    workspace(tmp.path());
    let args = ["build", "--plan"];
    let (reads, stdout) = counted(tmp.path(), &args, "fs.read", "shared.i");
    assert!(
        stdout.contains(&format!("{ROOTS} to rebuild")),
        "the plan must hold each program: {stdout}"
    );
    assert_eq!(reads, 1, "reads of the include");
}

#[test]
fn check_reads_an_include_of_many_programs_once() {
    let tmp = TempDir::new().unwrap();
    workspace(tmp.path());
    for jobs in ["1", "8"] {
        let args = ["check", "-j", jobs, "--no-format", "src"];
        let (reads, stdout) = counted(tmp.path(), &args, "fs.read", "shared.i");
        assert!(
            stdout.contains(&format!("checked {ROOTS} files: no findings")),
            "-j {jobs}: the fixture must be clean and its include found: {stdout}"
        );
        assert_eq!(reads, 1, "-j {jobs}: reads of the include");
    }
    // One thread, so no two threads can ask at the same time.
    let args = ["check", "-j", "1", "--no-format", "src"];
    let (lookups, _) = counted(tmp.path(), &args, "fs.exists", "shared.i");
    assert_eq!(lookups, 1, "existence checks of the include");
}
