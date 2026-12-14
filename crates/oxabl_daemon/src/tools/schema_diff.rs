//! The `schema_diff` tool: the structural difference of two schemas, as
//! `oxabl db diff` prints it (`docs/design/schema-diff.md`).
//!
//! Each side is a `.df` file or a folder of `.df` files below the workspace root.
//! The tool reads the files from disk and ignores open buffers: a `.df` document is
//! never a buffer of the session. It loads each side without the built-in OpenEdge
//! tables, as the command does, and refuses a side that did not load whole, because
//! an error or a directive that the loader does not apply can hide a difference.

use std::path::{Path, PathBuf};

use oxabl_common::{Diagnostic, Severity};
use oxabl_daemon_protocol::ToolResult;
use oxabl_schema::{
    RenameHints, SCHEMA0020, Schema, SchemaLoader, df_files_in_dir, diff, read_rename_hints,
};

use super::text::Report;
use super::unit::Unit;
use super::{CANCELLED, usage::plural};

/// The most `.df` files one side holds, and the most bytes of them. A side that
/// is larger is not a schema of a project.
const MAX_FILES_PER_SIDE: usize = 1000;
const MAX_BYTES_PER_SIDE: u64 = 64 * 1024 * 1024;

/// A rename file is a few lines for each renamed object. Beyond this size it is
/// not a rename file.
const MAX_RENAMES_BYTES: u64 = 16 * 1024 * 1024;

pub(super) fn schema_diff(
    unit: &Unit<'_>,
    a: &str,
    b: &str,
    renames: Option<&str>,
) -> Result<ToolResult, String> {
    let mut report = Report::new();
    let (hints, mut problems) = match renames {
        Some(path) => read_rename_hints(&rename_text(unit, path)?),
        None => (RenameHints::default(), Vec::new()),
    };
    let first = load_side(unit, "a", a, &mut report)?;
    let second = load_side(unit, "b", b, &mut report)?;
    if unit.cancelled() {
        return Err(CANCELLED.to_string());
    }
    let mut result = diff(&first, &second, &hints);
    problems.append(&mut result.hint_problems);
    for problem in &problems {
        report.push(&format!("warning: rename hint, {problem}"));
    }
    let text = result.to_text();
    if result.is_empty() {
        report.push("The schemas are the same.");
    } else {
        let changes = text.lines().count();
        report.push(&format!(
            "{changes} change{} between `{a}` and `{b}`:",
            plural(changes)
        ));
        for line in text.lines() {
            if !report.push(line) {
                break;
            }
        }
    }
    Ok(report.finish("The first lines are the most useful; diff one table's file to see more."))
}

/// The text of the rename file, which must be a small file of the workspace.
fn rename_text(unit: &Unit<'_>, path: &str) -> Result<String, String> {
    let file = unit.file(path)?;
    let size = std::fs::metadata(&file)
        .map_err(|error| format!("cannot read the rename file {path}: {error}"))?
        .len();
    if size > MAX_RENAMES_BYTES {
        return Err(format!(
            "the rename file {path} is larger than {MAX_RENAMES_BYTES} bytes"
        ));
    }
    Ok(unit.read(&file)?.to_string())
}

/// The schema one side names. Warnings of the load go in `report`.
fn load_side(
    unit: &Unit<'_>,
    side: &str,
    path: &str,
    report: &mut Report,
) -> Result<Schema, String> {
    let files = side_files(unit, side, path)?;
    let (schema, diagnostics) =
        SchemaLoader::load_files_without_metaschema(&files, &*unit.config.fs);
    let mut failed = false;
    for diagnostic in &diagnostics {
        failed |= diagnostic.severity == Severity::Error || diagnostic.code.0 == SCHEMA0020;
        report.push(&describe(unit, diagnostic, &files));
    }
    if failed {
        return Err(format!(
            "{path} did not load whole (an error, or a directive that the loader does not apply, \
             can hide a difference), so no diff is made.\n{}",
            report_text(report)
        ));
    }
    Ok(schema)
}

/// What `report` holds so far, for an error that carries the diagnostics.
fn report_text(report: &mut Report) -> String {
    std::mem::take(report).finish("").text
}

/// The files of one side, below the workspace root, in the order the loader
/// merges them.
fn side_files(unit: &Unit<'_>, side: &str, path: &str) -> Result<Vec<PathBuf>, String> {
    let given = unit.inside(path)?;
    let files = if given.is_dir() {
        let listed = df_files_in_dir(&given)
            .map_err(|error| format!("cannot read the folder {path}: {error}"))?;
        if listed.is_empty() {
            return Err(format!("the folder {path} holds no .df file"));
        }
        listed
    } else if given.is_file() {
        vec![given]
    } else {
        return Err(format!("{path} (side {side}) is not a file or a folder"));
    };
    if files.len() > MAX_FILES_PER_SIDE {
        return Err(format!(
            "{path} holds {} .df files: a side holds at most {MAX_FILES_PER_SIDE}",
            files.len()
        ));
    }
    let mut bytes = 0u64;
    let mut inside = Vec::with_capacity(files.len());
    for file in files {
        // A link in the folder can leave the workspace: each file is checked as
        // the path of the call was.
        let file = unit.inside(&file.to_string_lossy())?;
        let size = std::fs::metadata(&file)
            .map_err(|error| format!("cannot read {}: {error}", unit.display(&file)))?
            .len();
        bytes = bytes.saturating_add(size);
        if bytes > MAX_BYTES_PER_SIDE {
            return Err(format!(
                "{path} holds more than {MAX_BYTES_PER_SIDE} bytes of .df files, the most a \
                 side holds"
            ));
        }
        inside.push(file);
    }
    Ok(inside)
}

fn describe(unit: &Unit<'_>, diagnostic: &Diagnostic, files: &[PathBuf]) -> String {
    let at: Option<&Path> = usize::try_from(diagnostic.span.file.raw())
        .ok()
        .and_then(|n| n.checked_sub(1))
        .and_then(|n| files.get(n))
        .map(PathBuf::as_path);
    let level = match diagnostic.severity {
        Severity::Error => "error",
        _ => "warning",
    };
    let place = at.map_or_else(String::new, |path| format!("{}: ", unit.display(path)));
    format!(
        "{level}[{}]: {place}{}",
        diagnostic.code.0, diagnostic.message
    )
}
