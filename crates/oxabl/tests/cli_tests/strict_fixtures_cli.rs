//! `oxabl check` with the strict rules and a schema on every ABL file that the
//! repository tracks for its tests: broken, half-typed and rare code, which no
//! rule may answer with a panic.

use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

use tempfile::TempDir;

const SCHEMA: &str = "crates/oxabl_effects/tests/fixtures/schema.df";
const PLACES: [&str; 3] = ["crates", "clients/vscode/test", "resources"];
const EXTENSIONS: [&str; 4] = ["p", "w", "cls", "i"];

fn abl_files(directory: &Path, found: &mut Vec<PathBuf>) {
    for entry in fs::read_dir(directory).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            // Neither holds a tracked file, and each can hold thousands of others.
            if !path.ends_with("node_modules") && !path.ends_with("target") {
                abl_files(&path, found);
            }
        } else if path.extension().is_some_and(|extension| {
            EXTENSIONS
                .iter()
                .any(|known| extension.eq_ignore_ascii_case(known))
        }) {
            found.push(path);
        }
    }
}

#[test]
fn a_strict_check_of_every_abl_fixture_has_no_internal_error() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut files = Vec::new();
    for place in PLACES {
        abl_files(&root.join(place), &mut files);
    }
    files.sort();
    assert!(files.len() > 300, "found only {} ABL files", files.len());

    let dir = TempDir::new().unwrap();
    fs::copy(root.join(SCHEMA), dir.path().join("schema.df")).unwrap();
    // One folder for each file: many fixtures have the same name.
    let mut names = String::new();
    for (index, file) in files.iter().enumerate() {
        let folder = dir.path().join("src").join(index.to_string());
        fs::create_dir_all(&folder).unwrap();
        fs::copy(file, folder.join(file.file_name().unwrap())).unwrap();
        writeln!(names, "{index}: {}", file.display()).unwrap();
    }
    fs::write(
        dir.path().join("oxabl.toml"),
        "[workspace]\nname = \"fixtures\"\n[workspace.schema]\nfiles = [\"schema.df\"]\n\
         [workspace.lint]\nenable = [\"strict\"]\n",
    )
    .unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--no-format", "src"])
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    let failed: Vec<&str> = stderr
        .lines()
        .filter(|line| line.contains("internal error") || line.contains("panicked at"))
        .collect();
    assert!(failed.is_empty(), "{failed:#?}\n{names}");
    assert!(
        matches!(output.status.code(), Some(0 | 1)),
        "{:?}: {stderr}",
        output.status
    );
}
