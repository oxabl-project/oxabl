//! Ratchet of the clock reads in test code (`docs/TIGER_STYLE.md`, "Behaviour, never time").
//!
//! A test checks behaviour and never time, so test code reads no clock of its own: a wait goes
//! through the wait helper of its test tree. The check counts the reads that are left, per crate,
//! and compares them with `test-timing-ratchet.txt` as the tigerstyle ratchet does: a higher
//! count fails, and a lower one fails until `--update` writes it. The file also names the wait
//! helpers, which the scan does not count. A file that git ignores, such as the output of an
//! end-to-end run, is no test of the repository and is not counted either.

mod code;

use crate::Context;
use crate::checks::Outcome;
use crate::tigerstyle::allows::rust_files;
use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode};

const RATCHET_FILE: &str = "test-timing-ratchet.txt";
const USAGE: &str = "usage: cargo xtask test-timing [--update]";
const VSCODE: &str = "clients/vscode";

/// Clock reads by package name.
type Counts = BTreeMap<String, usize>;

#[derive(Default)]
struct Ratchet {
    /// Paths from the root, with `/`.
    helpers: BTreeSet<String>,
    counts: Counts,
}

/// CLI entry point for `cargo xtask test-timing [--update]`.
pub fn run(arguments: &[String]) -> ExitCode {
    let update = match arguments {
        [] => false,
        [flag] if flag == "--update" => true,
        _ => {
            eprintln!("{USAGE}");
            return ExitCode::from(2);
        }
    };
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let root = root.canonicalize().unwrap_or(root);
    let result = if update {
        update_ratchet(&root)
    } else {
        check_ratchet_at(&root)
    };
    match result {
        Ok(report) => {
            print!("{report}");
            ExitCode::SUCCESS
        }
        Err(err) => {
            eprint!("{err}");
            ExitCode::FAILURE
        }
    }
}

/// CI check entry point called from `xtask/src/jobs.rs`.
pub fn check_ratchet(context: &Context) -> Outcome {
    check_ratchet_at(&context.root)
}

fn check_ratchet_at(root: &Path) -> Outcome {
    let baseline = read_ratchet(root)?;
    let current = collect_counts(root, &baseline.helpers)?;
    compare(&baseline.counts, &current)
}

fn update_ratchet(root: &Path) -> Outcome {
    let helpers = read_ratchet(root)?.helpers;
    let counts = collect_counts(root, &helpers)?;
    let total: usize = counts.values().sum();
    let path = root.join(RATCHET_FILE);
    std::fs::write(&path, format_ratchet(&Ratchet { helpers, counts }))
        .map_err(|err| format!("cannot write {}: {err}\n", path.display()))?;
    Ok(format!(
        "updated {} ({total} clock reads)\n",
        path.display()
    ))
}

fn read_ratchet(root: &Path) -> Result<Ratchet, String> {
    let path = root.join(RATCHET_FILE);
    let text = std::fs::read_to_string(&path)
        .map_err(|err| format!("cannot read {}: {err}\n", path.display()))?;
    let mut ratchet = Ratchet::default();
    for (index, line) in text.lines().enumerate() {
        let parts: Vec<&str> = line.split_whitespace().collect();
        let wrong = || {
            format!(
                "{RATCHET_FILE}:{}: expected `<crate> clock <count>` or `helper <path>`\n",
                index + 1
            )
        };
        match parts.as_slice() {
            [] => {}
            [first, ..] if first.starts_with('#') => {}
            ["helper", file] => {
                if !root.join(file).is_file() {
                    return Err(format!("{RATCHET_FILE}:{}: no file {file}\n", index + 1));
                }
                ratchet.helpers.insert((*file).to_owned());
            }
            [package, "clock", count] => {
                let count = count.parse().map_err(|_| wrong())?;
                ratchet.counts.insert((*package).to_owned(), count);
            }
            _ => return Err(wrong()),
        }
    }
    Ok(ratchet)
}

fn format_ratchet(ratchet: &Ratchet) -> String {
    let mut out = String::from(
        "# Clock reads in test code (see docs/TIGER_STYLE.md, \"Behaviour, never time\").\n\
         # A `helper` line names the wait helper of a test tree, which the scan does not count.\n\
         # Regenerate after lowering counts with: cargo xtask test-timing --update\n",
    );
    for helper in &ratchet.helpers {
        out.push_str(&format!("helper {helper}\n"));
    }
    for (package, count) in &ratchet.counts {
        out.push_str(&format!("{package} clock {count}\n"));
    }
    out
}

fn compare(baseline: &Counts, current: &Counts) -> Outcome {
    let packages: BTreeSet<&String> = baseline.keys().chain(current.keys()).collect();
    let mut message = String::new();
    for package in packages {
        let base = baseline.get(package).copied().unwrap_or(0);
        let now = current.get(package).copied().unwrap_or(0);
        if now > base {
            message.push_str(&format!(
                "  {package}: {base} -> {now} clock reads in test code. A test checks behaviour, \
                 never time, and waits through the wait helper of its tree.\n"
            ));
        } else if now < base {
            message.push_str(&format!(
                "  {package}: {base} -> {now}: run `cargo xtask test-timing --update` and commit \
                 {RATCHET_FILE} in this change, so the gain stays.\n"
            ));
        }
    }
    if !message.is_empty() {
        return Err(format!("test timing ratchet failed:\n{message}"));
    }
    let total: usize = current.values().sum();
    Ok(format!("test timing ratchet ok ({total} clock reads)\n"))
}

/// What the scan leaves out.
struct Skipped<'a> {
    /// Paths from the root, with `/`.
    helpers: &'a BTreeSet<String>,
    /// The files and whole directories that git ignores.
    ignored: Vec<PathBuf>,
}

impl Skipped<'_> {
    fn ignored(&self, path: &Path) -> bool {
        self.ignored.iter().any(|ignored| path.starts_with(ignored))
    }

    fn file(&self, root: &Path, file: &Path) -> bool {
        is_helper(root, file, self.helpers) || self.ignored(file)
    }
}

/// The ignored paths of the trees that are scanned. `--directory` names an ignored directory once
/// and does not list `node_modules` or a build directory file by file.
fn ignored_paths(root: &Path) -> Result<Vec<PathBuf>, String> {
    let output = Command::new("git")
        .args([
            "ls-files",
            "-z",
            "--others",
            "--ignored",
            "--exclude-standard",
            "--directory",
            "--",
            "crates",
            "xtask",
            VSCODE,
        ])
        .current_dir(root)
        .output()
        .map_err(|err| format!("cannot run git: {err}\n"))?;
    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        return Err(format!("git ls-files failed:\n{stderr}"));
    }
    Ok(String::from_utf8_lossy(&output.stdout)
        .split_terminator('\0')
        .map(|path| root.join(path))
        .collect())
}

fn collect_counts(root: &Path, helpers: &BTreeSet<String>) -> Result<Counts, String> {
    let skipped = Skipped {
        helpers,
        ignored: ignored_paths(root)?,
    };
    let mut counts = Counts::new();
    let crates = root.join("crates");
    let entries = std::fs::read_dir(&crates)
        .map_err(|err| format!("cannot list {}: {err}\n", crates.display()))?;
    let mut packages = vec![("xtask".to_owned(), root.join("xtask"))];
    for entry in entries {
        let entry = entry.map_err(|err| format!("cannot list {}: {err}\n", crates.display()))?;
        let name = entry.file_name().to_string_lossy().into_owned();
        packages.push((name, entry.path()));
    }
    for (name, dir) in packages {
        let count = count_rust_package(root, &dir, &skipped)?;
        if count > 0 {
            counts.insert(name, count);
        }
    }
    let count = count_vscode(root, &skipped)?;
    if count > 0 {
        counts.insert(VSCODE.to_owned(), count);
    }
    // No package at all would read as zero everywhere and pass an empty file.
    if !crates.is_dir() {
        return Err(format!("no directory {}\n", crates.display()));
    }
    Ok(counts)
}

fn is_helper(root: &Path, file: &Path, helpers: &BTreeSet<String>) -> bool {
    file.strip_prefix(root).is_ok_and(|relative| {
        let parts: Vec<_> = relative
            .components()
            .map(|part| part.as_os_str().to_string_lossy())
            .collect();
        helpers.contains(&parts.join("/"))
    })
}

fn read(file: &Path) -> Result<String, String> {
    std::fs::read_to_string(file).map_err(|err| format!("cannot read {}: {err}\n", file.display()))
}

/// Every `.rs` file below `tests/`, and the `cfg(test)` items of `src/`.
fn count_rust_package(root: &Path, dir: &Path, skipped: &Skipped) -> Result<usize, String> {
    let mut count = 0;
    let tests = dir.join("tests");
    let mut whole: BTreeSet<PathBuf> = BTreeSet::new();
    if tests.is_dir() {
        whole.extend(rust_files(&tests)?);
    }
    let source = dir.join("src");
    let files = if source.is_dir() {
        rust_files(&source)?
    } else {
        Vec::new()
    };
    let mut partial = Vec::new();
    for file in &files {
        let code = code::rust(&read(file)?);
        let items = code::test_items(&code);
        for module in &items.modules {
            whole.extend(module_files(file, module)?);
        }
        partial.push((file, items.clock_reads));
    }
    for (file, reads) in partial {
        if !whole.contains(file) && !skipped.file(root, file) {
            count += reads;
        }
    }
    for file in &whole {
        if !skipped.file(root, file) {
            count += code::rust_clock_reads(&code::rust(&read(file)?));
        }
    }
    Ok(count)
}

/// The files of the module `name` that `parent` declares.
fn module_files(parent: &Path, name: &str) -> Result<Vec<PathBuf>, String> {
    let stem = parent.file_stem().unwrap_or_default().to_string_lossy();
    let mut dir = parent.parent().unwrap_or(parent).to_path_buf();
    if !matches!(stem.as_ref(), "lib" | "main" | "mod") {
        dir.push(stem.as_ref());
    }
    let mut files = Vec::new();
    let file = dir.join(format!("{name}.rs"));
    if file.is_file() {
        files.push(file);
    }
    let nested = dir.join(name);
    if nested.is_dir() {
        files.extend(rust_files(&nested)?);
    }
    Ok(files)
}

/// `test/` and the `*.test.ts` files of `src/`.
fn count_vscode(root: &Path, skipped: &Skipped) -> Result<usize, String> {
    let package = root.join(VSCODE);
    let mut count = 0;
    let mut pending = vec![package.join("test"), package.join("src")];
    while let Some(dir) = pending.pop() {
        if !dir.is_dir() || skipped.ignored(&dir) {
            continue;
        }
        let entries = std::fs::read_dir(&dir)
            .map_err(|err| format!("cannot list {}: {err}\n", dir.display()))?;
        for entry in entries {
            let path = entry
                .map_err(|err| format!("cannot list {}: {err}\n", dir.display()))?
                .path();
            let name = path.file_name().unwrap_or_default().to_string_lossy();
            if path.is_dir() {
                if name != "node_modules" {
                    pending.push(path);
                }
                continue;
            }
            let script = [".ts", ".js", ".mjs", ".cjs"]
                .iter()
                .any(|suffix| name.ends_with(suffix));
            let test = path.starts_with(package.join("test")) || name.ends_with(".test.ts");
            if script && test && !skipped.file(root, &path) {
                count += code::script_clock_reads(&code::script(&read(&path)?));
            }
        }
    }
    Ok(count)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write(root: &Path, file: &str, text: &str) {
        let path = root.join(file);
        std::fs::create_dir_all(path.parent().expect("a parent")).expect("a directory");
        std::fs::write(path, text).expect("a file");
    }

    /// An empty git repository of the test's own.
    fn repository(name: &str) -> PathBuf {
        let root = std::env::temp_dir().join(format!("xtask-timing-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&root).expect("a directory");
        let init = Command::new("git")
            .args(["init", "--quiet"])
            .current_dir(&root)
            .status()
            .expect("git");
        assert!(init.success());
        root
    }

    #[test]
    fn a_file_that_git_ignores_is_not_counted() {
        let root = repository("ignored");
        write(&root, ".gitignore", ".work/\nout.rs\n");
        write(&root, RATCHET_FILE, "");
        write(
            &root,
            "clients/vscode/test/e2e/.work/a/b.js",
            "Date.now();\n",
        );
        write(
            &root,
            "crates/a/tests/out.rs",
            "fn t() { Instant::now(); }\n",
        );
        write(
            &root,
            "crates/a/src/out.rs",
            "#[cfg(test)]\nfn t() { Instant::now(); }\n",
        );
        check_ratchet_at(&root).expect("nothing that is left counts");

        // A test that is not added yet counts.
        write(&root, "clients/vscode/test/e2e/new.mjs", "Date.now();\n");
        let failed = check_ratchet_at(&root).expect_err("a new file");
        assert!(failed.contains("clients/vscode: 0 -> 1"), "{failed}");
        std::fs::remove_dir_all(&root).expect("removed");
    }

    #[test]
    fn a_new_clock_read_in_a_test_fails_and_one_in_the_helper_does_not() {
        let root = repository("ratchet");
        write(
            &root,
            "crates/a/tests/wait.rs",
            "fn w() { Instant::now(); }\n",
        );
        write(&root, "crates/a/tests/t.rs", "fn t() {}\n");
        write(
            &root,
            "crates/a/src/lib.rs",
            "fn now() { Instant::now(); }\n",
        );
        write(&root, RATCHET_FILE, "helper crates/a/tests/wait.rs\n");
        check_ratchet_at(&root).expect("the helper and product code are not counted");

        for (file, text) in [
            ("crates/a/tests/t.rs", "fn t() { Instant::now(); }\n"),
            (
                "crates/a/src/lib.rs",
                "#[cfg(test)]\nmod tests {\n    fn t(s: Instant) { s.elapsed(); }\n}\n",
            ),
            (
                "clients/vscode/src/a.test.ts",
                "const t = `${Date.now()}`;\n",
            ),
        ] {
            write(&root, file, text);
            let failed = check_ratchet_at(&root).expect_err(file);
            assert!(failed.contains("0 -> 1"), "{failed}");
            write(&root, file, "");
        }

        write(&root, "crates/a/src/lib.rs", "#[cfg(test)]\nmod later;\n");
        write(
            &root,
            "crates/a/src/later.rs",
            "fn t() { SystemTime::now(); }\n",
        );
        check_ratchet_at(&root).expect_err("a test module in a file of its own");
        update_ratchet(&root).expect("an update");
        check_ratchet_at(&root).expect("the written count");
        write(&root, "crates/a/src/later.rs", "");
        let lower = check_ratchet_at(&root).expect_err("a lower count");
        assert!(lower.contains("1 -> 0"), "{lower}");
        assert!(lower.contains("--update"), "{lower}");
        std::fs::remove_dir_all(&root).expect("removed");
    }
}
