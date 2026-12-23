//! Which `oxabl.toml` `check` and `format` use: with a path, the nearest one at
//! or above the path; with none, the whole project of the current directory.

use std::fs;
use std::path::Path;
use std::process::{Command, Output};

use tempfile::TempDir;

/// The indentation is wrong, and `v-root` is never read.
const UNTIDY: &str = "DEFINE VARIABLE v-root AS INTEGER NO-UNDO.\nDO:\nv-root = 1.\nEND.\n";

fn run(cwd: &Path, args: &[&str]) -> (Option<i32>, String, String) {
    let Output {
        status,
        stdout,
        stderr,
    } = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(args)
        .current_dir(cwd)
        .output()
        .unwrap();
    (
        status.code(),
        String::from_utf8_lossy(&stdout).into_owned(),
        String::from_utf8_lossy(&stderr).into_owned(),
    )
}

/// A project with a file at the root and one below a nested `oxabl.toml`, which
/// turns formatting off.
fn nested_project() -> TempDir {
    let tmp = TempDir::new().unwrap();
    let nested = tmp.path().join("nested");
    fs::create_dir_all(nested.join("deep")).unwrap();
    fs::create_dir_all(tmp.path().join("plain")).unwrap();
    fs::write(tmp.path().join("oxabl.toml"), "[workspace]\nname = \"t\"\n").unwrap();
    fs::write(
        nested.join("oxabl.toml"),
        "[workspace]\nname = \"n\"\n[workspace.features]\nformat = false\n",
    )
    .unwrap();
    fs::write(tmp.path().join("root.p"), UNTIDY).unwrap();
    fs::write(nested.join("n.p"), UNTIDY).unwrap();
    tmp
}

#[test]
fn check_with_no_path_checks_the_project_of_the_current_directory() {
    let tmp = nested_project();
    let root = tmp.path();

    let named = run(root, &["check", "."]);
    assert_eq!(named.0, Some(1), "{}", named.2);
    assert!(named.1.contains("root.p"), "{}", named.1);
    assert_eq!(run(root, &["check"]), named);

    // From a subdirectory, the whole project and not the subdirectory alone.
    let (code, out, err) = run(&root.join("plain"), &["check"]);
    assert_eq!(code, Some(1), "{err}");
    assert!(out.contains("root.p") && out.contains("n.p"), "{out}");

    // The nearest `oxabl.toml` names the project: the nested one formats nothing.
    let (code, out, err) = run(&root.join("nested/deep"), &["check"]);
    assert_eq!(code, Some(1), "{err}");
    assert!(out.contains("n.p") && !out.contains("root.p"), "{out}");
    assert!(err.contains("formatting is off"), "{err}");
}

#[test]
fn a_named_file_takes_the_oxabl_toml_nearest_to_it() {
    let tmp = nested_project();

    let (_, _, err) = run(tmp.path(), &["check", "nested/n.p"]);
    assert!(err.contains("formatting is off"), "{err}");

    let (code, _, err) = run(tmp.path(), &["format", "--check", "nested/n.p"]);
    assert_eq!(code, Some(2), "{err}");
    assert!(err.contains("formatting is off"), "{err}");

    let (code, _, err) = run(
        &tmp.path().join("nested"),
        &["format", "--check", "../root.p"],
    );
    assert_eq!(code, Some(1), "{err}");
}

#[test]
fn format_with_no_path_checks_the_project_and_writes_nothing() {
    let tmp = nested_project();
    let plain = tmp.path().join("plain");

    let (code, _, err) = run(&plain, &["format", "--check"]);
    assert_eq!(code, Some(1), "{err}");
    assert!(err.contains("root.p: would reformat"), "{err}");

    for cwd in [tmp.path(), &plain] {
        let (code, _, err) = run(cwd, &["format"]);
        assert_eq!(code, Some(2), "{err}");
        assert!(err.contains("`oxabl format .`"), "{err}");
    }
    let (code, _, err) = run(tmp.path(), &["check", "--fix"]);
    assert_eq!(code, Some(2), "{err}");
    assert!(err.contains("`oxabl check --fix .`"), "{err}");

    let (code, _, err) = run(tmp.path(), &["format", "--stdout"]);
    assert_eq!(code, Some(2), "{err}");

    let untouched = fs::read_to_string(tmp.path().join("root.p")).unwrap();
    assert_eq!(untouched, UNTIDY);
}

/// The command in the hint must work as it is printed, so the test runs it.
#[test]
fn the_format_hint_of_check_names_a_command_that_formats_the_files() {
    let tmp = nested_project();
    let spaced = tmp.path().join("two words");
    fs::create_dir_all(&spaced).unwrap();
    fs::write(spaced.join("s.p"), UNTIDY).unwrap();

    for (cwd, args, file) in [
        (
            tmp.path().join("plain"),
            &["check", "--no-lint"][..],
            "root.p",
        ),
        (
            tmp.path().to_path_buf(),
            &["check", "--no-lint", "two words"],
            "two words/s.p",
        ),
    ] {
        let file = tmp.path().join(file);
        fs::write(&file, UNTIDY).unwrap();

        let (code, out, err) = run(&cwd, args);
        assert_eq!(code, Some(1), "{err}");
        let (_, hint) = out.split_once("run `oxabl format ").expect(&out);
        let (path, _) = hint.split_once('`').expect(&out);
        assert_eq!(path.contains(' '), path.starts_with('"'), "{out}");

        let (code, _, err) = run(&cwd, &["format", path.trim_matches('"')]);
        assert_eq!(code, Some(0), "{err}");
        assert_ne!(fs::read_to_string(&file).unwrap(), UNTIDY);
        assert_eq!(run(&cwd, args).0, Some(0));
    }
}

#[test]
fn a_command_with_no_path_and_no_oxabl_toml_says_so() {
    let tmp = TempDir::new().unwrap();
    fs::write(tmp.path().join("a.p"), UNTIDY).unwrap();

    for args in [&["check"][..], &["format", "--check"]] {
        let (code, out, err) = run(tmp.path(), args);
        assert_eq!(code, Some(2), "{out}{err}");
        assert!(err.contains("no oxabl.toml was found at or above"), "{err}");
    }
}
