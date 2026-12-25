//! ABL workspaces made from the files of the repository, for the training of `build-pgo` and for
//! `compare-binaries`.

use std::collections::BTreeSet;
use std::fs;
use std::path::Path;

/// The directories of the checkout that hold ABL fixtures. They are walked, not listed with
/// git: the container that builds the released binary has no git.
const FIXTURE_ROOTS: [&str; 5] = [
    "clients/vscode/test",
    "crates",
    "fuzz/findings",
    "resources",
    "scripts",
];
const ABL_EXTENSIONS: [&str; 5] = ["p", "w", "cls", "i", "df"];
/// The schema that the programs of the fixtures corpus are checked against.
const FIXTURE_SCHEMA: &str = "crates/oxabl_effects/tests/fixtures/schema.df";

/// Copy every `.p`, `.w`, `.cls`, `.i` and `.df` file of the fixture directories to `to`, with
/// an `oxabl.toml` for them and an empty `empty.df`, and give their paths.
pub(crate) fn copy_fixtures(root: &Path, to: &Path) -> Result<Vec<String>, String> {
    let files = fixture_files(root)?;
    let mut include_paths = BTreeSet::from([".".to_owned()]);
    for file in &files {
        let target = to.join(file);
        create_dir(target.parent().unwrap_or(to))?;
        copy_file(&root.join(file), &target)?;
        if let Some((directory, _)) = file.rsplit_once('/')
            && file.ends_with(".i")
        {
            include_paths.insert(directory.to_owned());
        }
    }
    let quoted: Vec<String> = include_paths
        .iter()
        .map(|path| format!("{path:?}"))
        .collect();
    let config = format!(
        "[workspace]\nname = \"fixtures\"\n\n[workspace.sources]\ninclude_paths = [{}]\n\n\
         [workspace.schema]\nfiles = [{FIXTURE_SCHEMA:?}]\n",
        quoted.join(", ")
    );
    write(&to.join("oxabl.toml"), &config)?;
    write(&to.join("empty.df"), "")?;
    Ok(files)
}

/// The ABL files of the fixture directories, relative to `root` with `/`, sorted. Hidden
/// directories and `node_modules` hold what tools wrote, not fixtures.
fn fixture_files(root: &Path) -> Result<Vec<String>, String> {
    let mut files = Vec::new();
    let mut directories: Vec<String> = FIXTURE_ROOTS.map(str::to_owned).to_vec();
    while let Some(directory) = directories.pop() {
        for (name, is_directory) in entries(&root.join(&directory))? {
            let path = format!("{directory}/{name}");
            if is_directory {
                if !name.starts_with('.') && name != "node_modules" && name != "target" {
                    directories.push(path);
                }
            } else if is_abl(&path) {
                files.push(path);
            }
        }
    }
    if files.is_empty() {
        return Err("the checkout has no ABL file".to_owned());
    }
    files.sort();
    Ok(files)
}

/// The benchmark inputs of `resources` as programs of one workspace.
pub(crate) fn copy_parser_inputs(root: &Path, to: &Path) -> Result<(), String> {
    let resources = root.join("resources");
    let sources = to.join("src");
    create_dir(&sources)?;
    let mut programs = 0;
    for (name, is_directory) in entries(&resources)? {
        let program = match name.strip_suffix(".abl") {
            Some(stem) if stem.starts_with("bench_") => format!("{stem}.p"),
            _ if name == "lsp_bench.p" || name.ends_with(".i") => name.clone(),
            _ => continue,
        };
        if !is_directory {
            copy_file(&resources.join(&name), &sources.join(program))?;
            programs += 1;
        }
    }
    if programs == 0 {
        return Err(format!("no benchmark input in {}", resources.display()));
    }
    write(
        &to.join("oxabl.toml"),
        "[workspace]\nname = \"parser\"\n\n[workspace.sources]\ninclude_paths = [\"src\"]\n",
    )
}

/// Add a `[workspace.lint]` table with these groups to the `oxabl.toml` of `workspace`.
pub(crate) fn enable_lints(workspace: &Path, groups: &[&str]) -> Result<(), String> {
    let path = workspace.join("oxabl.toml");
    let read = fs::read_to_string(&path)
        .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
    write(
        &path,
        &format!("{read}\n[workspace.lint]\nenable = {groups:?}\n"),
    )
}

/// The name of each entry of `directory`, and whether it is a directory.
fn entries(directory: &Path) -> Result<Vec<(String, bool)>, String> {
    let failed = |error: std::io::Error| format!("cannot read {}: {error}", directory.display());
    let mut entries = Vec::new();
    for entry in fs::read_dir(directory).map_err(failed)? {
        let entry = entry.map_err(failed)?;
        let is_directory = entry.file_type().map_err(failed)?.is_dir();
        entries.push((
            entry.file_name().to_string_lossy().into_owned(),
            is_directory,
        ));
    }
    Ok(entries)
}

fn is_abl(path: &str) -> bool {
    Path::new(path)
        .extension()
        .and_then(|extension| extension.to_str())
        .is_some_and(|extension| {
            ABL_EXTENSIONS
                .iter()
                .any(|known| extension.eq_ignore_ascii_case(known))
        })
}

pub(crate) fn create_dir(path: &Path) -> Result<(), String> {
    fs::create_dir_all(path).map_err(|error| format!("cannot create {}: {error}", path.display()))
}

pub(crate) fn copy_file(from: &Path, to: &Path) -> Result<(), String> {
    fs::copy(from, to)
        .map(drop)
        .map_err(|error| format!("cannot copy {}: {error}", from.display()))
}

fn write(path: &Path, text: &str) -> Result<(), String> {
    fs::write(path, text).map_err(|error| format!("cannot write {}: {error}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::process::Command;

    /// A fixture directory that `FIXTURE_ROOTS` does not name would leave the training and the
    /// comparison without its files, and nothing would say so.
    #[test]
    fn the_walk_finds_every_abl_file_that_git_tracks() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
        let output = Command::new("git")
            .current_dir(&root)
            .args(["ls-files", "-z"])
            .output()
            .expect("git ls-files runs");
        assert!(output.status.success());
        let found = fixture_files(&root).expect("the walk");
        let listed = String::from_utf8_lossy(&output.stdout).into_owned();
        let missed: Vec<&str> = listed
            .split_terminator('\0')
            .filter(|path| is_abl(path) && !found.iter().any(|known| known == path))
            .collect();
        assert!(
            missed.is_empty(),
            "not below a directory of FIXTURE_ROOTS: {missed:?}"
        );
    }
}
