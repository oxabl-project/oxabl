//! `oxabl check` and `oxabl format --check` with the paths of Windows: a drive
//! letter, backslashes, forward slashes, a space, and names whose case differs
//! from the file's. It also pins what the commands that need a Unix system say.
//! The tests run on Windows only, in the `windows-binary` job.

#![cfg(windows)]

use std::fs;
use std::path::Path;
use std::process::Command;

use tempfile::TempDir;

/// A variable declared and never referenced: one LINT0002 at 1:17.
const UNUSED: &str = "DEFINE VARIABLE v-total AS INTEGER NO-UNDO.\n";
const CLEAN: &str = "MESSAGE \"hi\".\n";
const MIS_INDENTED: &str = "DO:\nMESSAGE \"x\".\nEND.\n";

struct Run {
    code: Option<i32>,
    stdout: String,
    stderr: String,
}

fn oxabl(args: &[&std::ffi::OsStr]) -> Run {
    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(args)
        .env("OXABL_NO_SELF_UPDATE", "1")
        .output()
        .unwrap();
    Run {
        code: output.status.code(),
        stdout: String::from_utf8_lossy(&output.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
    }
}

fn run(command: &str, rest: &[&Path]) -> Run {
    let mut args: Vec<&std::ffi::OsStr> = vec![command.as_ref()];
    args.extend(rest.iter().map(|p| p.as_os_str()));
    oxabl(&args)
}

/// A folder with a space in its name, holding `files`.
fn project(files: &[(&str, &str)]) -> TempDir {
    let dir = TempDir::new().unwrap();
    let root = dir.path().join("a project");
    fs::create_dir_all(&root).unwrap();
    for (name, text) in files {
        fs::write(root.join(name), text).unwrap();
    }
    dir
}

#[test]
fn a_path_with_a_drive_letter_and_backslashes_is_checked() {
    let dir = project(&[("unused.p", UNUSED)]);
    let file = dir.path().join("a project").join("unused.p");
    let text = file.display().to_string();
    assert!(text.contains(":\\") && text.contains('\\'), "{text}");

    let result = run("check", &[&file]);

    assert_eq!(result.code, Some(1), "{}{}", result.stdout, result.stderr);
    assert!(result.stdout.contains("LINT0002"), "{}", result.stdout);
    assert!(result.stdout.contains("unused.p:1:17"), "{}", result.stdout);
}

#[test]
fn forward_slashes_and_mixed_separators_reach_the_same_file() {
    let dir = project(&[("unused.p", UNUSED)]);
    let file = dir.path().join("a project").join("unused.p");
    let slashes = file.display().to_string().replace('\\', "/");
    let mixed = {
        let text = file.display().to_string();
        let last = text.rfind('\\').unwrap();
        format!("{}/{}", &text[..last], &text[last + 1..])
    };

    for spelling in [slashes, mixed] {
        let result = run("check", &[Path::new(&spelling)]);

        assert_eq!(
            result.code,
            Some(1),
            "{spelling}: {}{}",
            result.stdout,
            result.stderr
        );
        assert!(
            result.stdout.contains("unused.p:1:17"),
            "{spelling}: {}",
            result.stdout
        );
    }
}

#[test]
fn a_folder_is_walked_through_its_drive_letter_path() {
    let dir = project(&[("a.p", CLEAN), ("b.p", CLEAN)]);
    let root = dir.path().join("a project");

    let result = run("check", &[&root]);

    assert_eq!(result.code, Some(0), "{}{}", result.stdout, result.stderr);
    assert!(
        result.stdout.contains("checked 2 files"),
        "{}",
        result.stdout
    );
}

#[test]
fn a_name_in_another_case_reaches_the_file() {
    let dir = project(&[("Unused.p", UNUSED)]);
    let file = dir.path().join("a project").join("UNUSED.P");

    let result = run("check", &[&file]);

    assert_eq!(result.code, Some(1), "{}{}", result.stdout, result.stderr);
    assert!(result.stdout.contains("LINT0002"), "{}", result.stdout);
}

#[test]
fn an_include_is_found_when_its_name_has_another_case() {
    let config = "[workspace]\nname = \"t\"\n[workspace.sources]\ninclude_paths = [\".\"]\n";
    let dir = project(&[
        ("main.p", "{Inc.I}\n"),
        ("inc.i", CLEAN),
        ("oxabl.toml", config),
    ]);
    let root = dir.path().join("a project");

    let result = run("check", &[&root.join("main.p")]);

    assert_eq!(result.code, Some(0), "{}{}", result.stdout, result.stderr);
    assert!(!result.stdout.contains("PREPROC"), "{}", result.stdout);
    assert!(!result.stderr.contains("PREPROC"), "{}", result.stderr);
}

#[test]
fn format_check_reads_a_windows_path_and_reports_drift_by_exit_code() {
    let dir = project(&[("clean.p", CLEAN), ("messy.p", MIS_INDENTED)]);
    let root = dir.path().join("a project");

    let clean = run("format", &[Path::new("--check"), &root.join("clean.p")]);
    let messy = run("format", &[Path::new("--check"), &root.join("messy.p")]);

    assert_eq!(clean.code, Some(0), "{}{}", clean.stdout, clean.stderr);
    assert_eq!(messy.code, Some(1), "{}{}", messy.stdout, messy.stderr);
    assert_eq!(
        fs::read_to_string(root.join("messy.p")).unwrap(),
        MIS_INDENTED
    );
}

#[test]
fn explain_reads_a_windows_path() {
    let dir = project(&[("find.p", "FIND FIRST customer NO-LOCK NO-ERROR.\n")]);
    let file = dir.path().join("a project").join("find.p");

    let result = run("explain", &[&file]);

    assert_eq!(result.code, Some(0), "{}{}", result.stdout, result.stderr);
    assert!(
        result.stdout.contains("read ?:customer no-lock"),
        "{}",
        result.stdout
    );
}

#[test]
fn the_commands_that_need_a_unix_system_say_so() {
    let dir = project(&[]);
    let root = dir.path().join("a project");
    let root = root.to_str().unwrap();

    // `build` and `daemon` exit with 2, and `mcp` and `lsp` with 1, the code of their
    // start errors. `lsp` reads no input: the test gives it none.
    let cases = [
        (vec!["build"], 2),
        (vec!["daemon", root], 2),
        (vec!["mcp", "--root", root], 1),
        (vec!["lsp"], 1),
    ];
    for (args, code) in cases {
        let args: Vec<&std::ffi::OsStr> = args.iter().map(|a| a.as_ref()).collect();
        let result = oxabl(&args);

        assert_eq!(result.code, Some(code), "{args:?}: {}", result.stderr);
        assert!(result.stderr.contains("WSL"), "{args:?}: {}", result.stderr);
    }
}
