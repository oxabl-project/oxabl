//! The base schema of `oxabl db check --against <base>` (`docs/design/schema-check.md`).
//!
//! `<base>` is a `.df` file, a folder of `.df` files, or a git revision. A name
//! that is a file or a folder on disk is a path; anything else is a revision.
//! A revision is read with `git` as a process (no shell, no new dependency):
//! the schema files that the `oxabl.toml` at the revision names, as they were
//! at the revision.

use std::io::Read;
use std::path::{Component, Path, PathBuf};
use std::process::{Command, Stdio};

use oxabl_common::{Diagnostic, Severity};
use oxabl_pipeline::PipelineConfig;
use oxabl_schema::{SCHEMA0020, Schema, SchemaLoader, df_files_in_dir};
use oxabl_workspace::{FileSystem, InMemoryFileSystem, WorkspaceConfig};

/// A schema file is a few hundred kilobytes at most. A blob over this size is
/// not read: the limit keeps a wrong path from filling memory.
const BLOB_BYTES_MAX: u64 = 256 * 1024 * 1024;

/// What git says on its error stream is a line or two. The rest is dropped.
const SAID_BYTES_MAX: u64 = 64 * 1024;

/// The base schema, loaded.
pub struct Base {
    /// What the base is, as the report names it.
    pub label: String,
    /// The schema, loaded as the workspace loads its own (with the built-in
    /// tables), so that the usage of the code resolves against it.
    pub schema: Schema,
}

/// Load the base that `spec` names for the workspace of `config`, at `root`.
///
/// # Errors
///
/// The reason, when the base cannot be read, or when it did not load whole:
/// a load error, or a directive that the loader does not apply, can hide a
/// difference, so no check of it is true.
pub fn load(spec: &str, root: &Path, config: &PipelineConfig) -> Result<Base, String> {
    let mut base = read(spec, root, config)?;
    // The base files may have other names than the configured ones, and the
    // databases of the code are those of the project.
    let preprocessor = &config.preprocessor;
    if let Some(names) = preprocessor
        .databases
        .as_ref()
        .or(preprocessor.inferred_databases.as_ref())
    {
        base.schema.state_databases(names);
    }
    Ok(base)
}

fn read(spec: &str, root: &Path, config: &PipelineConfig) -> Result<Base, String> {
    let path = Path::new(spec);
    if path.is_dir() {
        let files = df_files_in_dir(path)
            .map_err(|e| format!("cannot read the folder {}: {e}", path.display()))?;
        if files.is_empty() {
            return Err(format!("the folder {} holds no .df file", path.display()));
        }
        return from_files(spec.to_string(), &files, &config.file_system());
    }
    if path.is_file() {
        return from_files(
            spec.to_string(),
            &[path.to_path_buf()],
            &config.file_system(),
        );
    }
    let (overlay, files) = read_revision(spec, root)?;
    from_files(format!("revision {spec}"), &files, &overlay)
}

fn from_files(label: String, files: &[PathBuf], fs: &dyn FileSystem) -> Result<Base, String> {
    let (schema, diagnostics) = SchemaLoader::load_files(files, fs);
    let mut failed = false;
    for diagnostic in &diagnostics {
        failed |= is_blocking(diagnostic);
        eprintln!("{}", describe(diagnostic, files));
    }
    if failed {
        return Err(format!(
            "the base {label} did not load whole (an error, or a directive that the loader does \
             not apply, can hide a difference), so no check is made"
        ));
    }
    Ok(Base { label, schema })
}

/// Whether a load diagnostic makes the schema untrue to its files.
pub fn is_blocking(diagnostic: &Diagnostic) -> bool {
    diagnostic.severity == Severity::Error || diagnostic.code.0 == SCHEMA0020
}

/// The diagnostic as a line, with the file it came from when the span says.
pub fn describe(diagnostic: &Diagnostic, files: &[PathBuf]) -> String {
    let at = usize::try_from(diagnostic.span.file.raw())
        .ok()
        .and_then(|n| n.checked_sub(1))
        .and_then(|n| files.get(n));
    let level = match diagnostic.severity {
        Severity::Error => "error",
        _ => "warning",
    };
    let place = at.map_or_else(String::new, |p| format!("{}: ", p.display()));
    format!(
        "{level}[{}]: {place}{}",
        diagnostic.code.0, diagnostic.message
    )
}

/// The schema files that the `oxabl.toml` at the revision names, as they were at
/// the revision, at their paths below `root`. The files of the base are the
/// configured schema of the base, so a delta file that the change adds is not
/// in it.
fn read_revision(rev: &str, root: &Path) -> Result<(InMemoryFileSystem, Vec<PathBuf>), String> {
    let inside = git(root, &["rev-parse", "--is-inside-work-tree"])
        .map_err(|_| format!("{} is not in a git work tree", root.display()))?;
    if inside.trim() != "true" {
        return Err(format!("{} is not in a git work tree", root.display()));
    }
    // The commit, so that every file is read from one state even when a branch
    // moves while the command runs. The suffix makes the argument a revision
    // for git, never an option.
    let commit = git(
        root,
        &[
            "rev-parse",
            "--verify",
            "--quiet",
            &format!("{rev}^{{commit}}"),
        ],
    )
    .map_err(|_| format!("`{rev}` is not a file, a folder or a git revision of this workspace"))?;
    let commit = commit.trim().to_string();
    let top = git(root, &["rev-parse", "--show-toplevel"])?;
    let top = oxabl_common::canonical_path(top.trim())
        .map_err(|e| format!("cannot read the top of the git work tree: {e}"))?;
    let root = oxabl_common::canonical_path(root)
        .map_err(|e| format!("cannot read the workspace root {}: {e}", root.display()))?;
    let revision = Revision { rev, commit, top };
    let config = revision.config(&root)?;
    let decoding = config.workspace.sources.decoding();
    let mut files: Vec<PathBuf> = Vec::new();
    for entry in &config.workspace.schema.files {
        for file in revision.expand(&root, entry)? {
            // The last place of a file that two entries name is its place.
            files.retain(|kept| *kept != file);
            files.push(file);
        }
    }
    if files.is_empty() {
        return Err(format!(
            "the oxabl.toml at the revision {rev} names no schema file"
        ));
    }
    let mut overlay = InMemoryFileSystem::new();
    for file in &files {
        let relative = revision.path_of(file)?;
        let bytes = revision.blob(&relative)?;
        let text = decoding
            .decode(bytes)
            .map_err(|e| format!("cannot read {relative} at {rev}: {e}"))?
            .text;
        overlay.insert(file.clone(), text);
    }
    Ok((overlay, files))
}

/// One commit of the work tree whose top is `top`.
struct Revision<'a> {
    /// The revision as the user wrote it, for messages.
    rev: &'a str,
    commit: String,
    top: PathBuf,
}

impl Revision<'_> {
    /// The `oxabl.toml` of the workspace at the revision.
    fn config(&self, root: &Path) -> Result<WorkspaceConfig, String> {
        let relative = self.path_of(&root.join("oxabl.toml"))?;
        let bytes = self.blob(&relative).map_err(|_| {
            format!(
                "the revision {} has no {relative}, so the schema files of the base are not \
                 known: name a .df file or a folder as the base",
                self.rev
            )
        })?;
        let text = String::from_utf8(bytes)
            .map_err(|_| format!("{relative} at {} is not UTF-8 text", self.rev))?;
        WorkspaceConfig::from_toml(&text).map_err(|e| format!("{relative} at {}: {e}", self.rev))
    }

    /// The `.df` files that one entry of `[workspace.schema].files` names at the
    /// revision: the file, or the `.df` files of the folder in the order of their
    /// names, as the workspace expands them.
    fn expand(&self, root: &Path, entry: &Path) -> Result<Vec<PathBuf>, String> {
        let path = lexical(&root.join(entry));
        let relative = self.path_of(&path)?;
        let kind = git(
            &self.top,
            &["cat-file", "-t", &format!("{}:{relative}", self.commit)],
        )
        .map_err(|_| format!("the revision {} has no schema file {relative}", self.rev))?;
        if kind.trim() != "tree" {
            return Ok(vec![path]);
        }
        let listing = git(
            &self.top,
            &[
                "ls-tree",
                "--name-only",
                "-z",
                &format!("{}:{relative}", self.commit),
            ],
        )?;
        let mut files: Vec<PathBuf> = listing
            .split('\0')
            .filter(|name| {
                Path::new(name)
                    .extension()
                    .is_some_and(|ext| ext.eq_ignore_ascii_case("df"))
            })
            .map(|name| path.join(name))
            .collect();
        files.sort();
        Ok(files)
    }

    /// The bytes of the file `relative` at the revision.
    fn blob(&self, relative: &str) -> Result<Vec<u8>, String> {
        git_bytes(
            &self.top,
            &["cat-file", "blob", &format!("{}:{relative}", self.commit)],
        )
        .map_err(|reason| {
            format!(
                "the revision {} has no schema file {relative}: {}",
                self.rev,
                reason.lines().next().unwrap_or_default()
            )
        })
    }

    /// The path of `file` below the top of the work tree, as git writes it:
    /// names joined by `/`.
    fn path_of(&self, file: &Path) -> Result<String, String> {
        let below = file.strip_prefix(&self.top).map_err(|_| {
            format!(
                "the file {} is not in the git work tree {}",
                file.display(),
                self.top.display()
            )
        })?;
        let names: Vec<String> = below
            .components()
            .map(|part| part.as_os_str().to_string_lossy().into_owned())
            .collect();
        Ok(names.join("/"))
    }
}

/// `path` with its `.` and `..` names resolved, with no read of the disk: the
/// file may exist only at the revision.
fn lexical(path: &Path) -> PathBuf {
    let mut out = PathBuf::new();
    for part in path.components() {
        match part {
            Component::CurDir => {}
            Component::ParentDir => {
                out.pop();
            }
            other => out.push(other),
        }
    }
    out
}

/// The output of `git -C <dir> <args>` as text. The error is the first line of
/// what git said on its error stream.
fn git(dir: &Path, args: &[&str]) -> Result<String, String> {
    let bytes = git_bytes(dir, args)?;
    Ok(String::from_utf8_lossy(&bytes).into_owned())
}

fn git_bytes(dir: &Path, args: &[&str]) -> Result<Vec<u8>, String> {
    let mut child = Command::new("git")
        .arg("-C")
        .arg(dir)
        .args(args)
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|e| format!("cannot run git: {e}"))?;
    let (mut out, mut err) = (Vec::new(), Vec::new());
    if let (Some(stdout), Some(stderr)) = (child.stdout.take(), child.stderr.take()) {
        // The error stream is read on a thread of its own, so that a git that
        // fills it cannot wait on us while we wait on its output.
        std::thread::scope(|scope| {
            let said = scope.spawn(|| {
                let mut stderr = stderr;
                stderr.by_ref().take(SAID_BYTES_MAX).read_to_end(&mut err)?;
                // The rest is read and dropped: a git that fills the pipe would
                // wait for us while we wait for the end of its output.
                std::io::copy(&mut stderr, &mut std::io::sink())
            });
            let read = stdout.take(BLOB_BYTES_MAX + 1).read_to_end(&mut out);
            // A failed read of what git said leaves the message empty.
            said.join().ok();
            read
        })
        .map_err(|e| format!("cannot read what git wrote: {e}"))?;
    }
    if u64::try_from(out.len()).unwrap_or(u64::MAX) > BLOB_BYTES_MAX {
        // Closing the pipes ends git; its status no longer matters.
        child.kill().ok();
        child.wait().ok();
        return Err(format!("git gave more than {BLOB_BYTES_MAX} bytes"));
    }
    let status = child
        .wait()
        .map_err(|e| format!("cannot wait for git: {e}"))?;
    if !status.success() {
        return Err(String::from_utf8_lossy(&err).trim().to_string());
    }
    Ok(out)
}
