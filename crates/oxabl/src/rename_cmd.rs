//! `oxabl rename`: rename the name at a place of a file, in every file of the
//! workspace, from the command line (`docs/design/rename.md`).
//!
//! The edits are the language server's: `oxabl_daemon::tools::rename_place`
//! over a session in this process that reads the disk. The command fails
//! closed. A refusal writes nothing and exits 1 with each reason. The files are
//! written only when every one of them still holds the text that was analysed.
//! Every new file is written next to its old one first. The renames then run
//! in a tight loop, and a failed one puts the files renamed before it back. A
//! crash inside that loop can leave part of the files renamed. The file of a
//! renamed class moves last, and a failed move puts every text back.

use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_pipeline::{ConfigOverrides, PipelineConfig};
use oxabl_workspace::SourceDecoding;

use crate::{Staged, stage_atomic, write_atomic};

pub(crate) struct Options<'a> {
    /// `FILE:LINE:COLUMN`, the line and the column counted from 1.
    pub place: &'a str,
    pub new_name: &'a str,
    pub root: Option<&'a Path>,
    pub check: bool,
}

/// The directory of the nearest `oxabl.toml` above `file`, else its directory.
fn workspace_root(file: &Path) -> PathBuf {
    let start = file.parent().unwrap_or(Path::new("."));
    start
        .ancestors()
        .find(|dir| dir.join("oxabl.toml").is_file())
        .unwrap_or(start)
        .to_path_buf()
}

/// The workspace root: the one asked for, or the one above `file`.
fn root_of(asked: Option<&Path>, file: &Path) -> Result<PathBuf, String> {
    match asked.map(oxabl_common::canonical_path) {
        Some(Ok(root)) => Ok(root),
        Some(Err(error)) => Err(format!("cannot read the workspace root: {error}")),
        None => Ok(workspace_root(file)),
    }
}

/// `FILE:LINE:COLUMN` as its three parts.
fn parse_place(place: &str) -> Result<(&str, u32, u32), String> {
    let mut parts = place.rsplitn(3, ':');
    let (column, line, file) = (parts.next(), parts.next(), parts.next());
    match (file, line.map(str::parse), column.map(str::parse)) {
        (Some(file), Some(Ok(line)), Some(Ok(column))) if !file.is_empty() => {
            Ok((file, line, column))
        }
        _ => Err(format!("`{place}` is not FILE:LINE:COLUMN")),
    }
}

/// The text of each file with the spans replaced, in the encoding the file is
/// stored in.
struct Planned {
    path: PathBuf,
    original: Vec<u8>,
    renamed: Vec<u8>,
}

fn plan(
    edits: &oxabl_daemon::rename::RenameEdits,
    new_name: &str,
    decoding: SourceDecoding,
) -> Result<Vec<Planned>, String> {
    let mut planned = Vec::new();
    for (path, changes) in &edits.changes(new_name) {
        let analysed = edits
            .texts
            .get(path)
            .ok_or_else(|| format!("the text of {} is not known", path.display()))?;
        let stored = decoding
            .read_file(path)
            .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
        if stored.text != **analysed {
            return Err(format!(
                "{} changed on disk during the rename: nothing was written",
                path.display()
            ));
        }
        let original = std::fs::read(path)
            .map_err(|error| format!("cannot read {}: {error}", path.display()))?;
        let mut text = stored.text.clone();
        for (span, new_text) in changes.iter().rev() {
            text.replace_range(span.start as usize..span.end as usize, new_text);
        }
        let renamed = stored
            .encode(&text)
            .map_err(|error| format!("cannot encode {}: {error}", path.display()))?;
        planned.push(Planned {
            path: path.clone(),
            original,
            renamed,
        });
    }
    Ok(planned)
}

/// Write every planned file. All new files are written next to the old ones
/// first, so a failure there changes no file. The renames then run in a tight
/// loop; one that fails puts the files renamed before it back. A crash inside
/// that loop is the one case that can leave part of the files renamed. `moved`
/// is the file that gets another name after its text is written.
fn write_all(planned: &[Planned], moved: Option<&(PathBuf, PathBuf)>) -> Result<(), String> {
    if let Some((_, to)) = moved
        && to.symlink_metadata().is_ok()
    {
        return Err(format!("{} exists: nothing was changed", to.display()));
    }
    let mut staged = Vec::with_capacity(planned.len());
    for file in planned {
        match stage_atomic(&file.path, &file.renamed) {
            Ok(next) => staged.push(next),
            Err(error) => {
                staged.iter().for_each(Staged::discard);
                return Err(format!(
                    "cannot write {}: {error}: nothing was changed",
                    file.path.display()
                ));
            }
        }
    }
    let mut staged = staged.into_iter();
    let mut done = 0;
    while let Some(next) = staged.next() {
        if let Err(error) = next.commit() {
            let failed = format!("cannot write {}: {error}", planned[done].path.display());
            staged.for_each(|rest| rest.discard());
            return Err(restore(&planned[..done], failed));
        }
        done += 1;
    }
    if let Some((from, to)) = moved
        && let Err(error) = std::fs::rename(from, to)
    {
        let failed = format!(
            "cannot rename {} to {}: {error}",
            from.display(),
            to.display()
        );
        return Err(restore(planned, failed));
    }
    Ok(())
}

/// Put the old text of each of `written` back, and give `failed` with what
/// could not be restored.
fn restore(written: &[Planned], mut failed: String) -> String {
    for file in written {
        if let Err(undo) = write_atomic(&file.path, &file.original) {
            failed.push_str(&format!(
                "; and cannot restore {}: {undo}",
                file.path.display()
            ));
        }
    }
    failed
}

/// Print the reasons of a refusal, and every blocking workspace file when the
/// reasons name only the first few.
fn print_refusal(new_name: &str, refused: oxabl_daemon::rename::RenameRefusal) {
    eprintln!("refused: cannot rename to `{new_name}`:");
    for reason in refused.reasons {
        eprintln!("  - {reason}");
    }
    if refused.blocking_files.len() > oxabl_pipeline::MAX_SHOWN_BLOCKERS {
        eprintln!(
            "blocking workspace files ({}):",
            refused.blocking_files.len()
        );
        for entry in refused.blocking_files {
            eprintln!("  {entry}");
        }
    }
}

/// Warn of the calls with a computed name, which the rename did not change.
fn print_computed(edits: &oxabl_daemon::rename::RenameEdits) {
    if edits.computed_total == 0 {
        return;
    }
    eprintln!(
        "warning: {} call(s) with a computed name can reach `{}` at run time and are not \
         changed:",
        edits.computed_total, edits.old_name
    );
    for place in &edits.computed {
        let line = place.line.map_or(String::new(), |line| format!(":{line}"));
        eprintln!("  {}{line}: {}", place.path.display(), place.what);
    }
    if edits.computed_total > edits.computed.len() {
        eprintln!("  and {} more", edits.computed_total - edits.computed.len());
    }
}

/// Print what a rename of a database table or field did to the `.df`, the places
/// that can name the object at run time and that it did not change, and the text
/// of the schema that it left.
fn print_schema(edits: &oxabl_daemon::rename::RenameEdits) {
    let Some(change) = &edits.schema else {
        return;
    };
    eprintln!("schema: {}", change.summary(&edits.old_name));
    if let Some(summary) = change.dynamic_summary() {
        eprintln!("not changed: {summary}:");
        for place in &change.dynamic {
            match place.line {
                Some(line) => eprintln!("  {}:{line}: {}", place.path.display(), place.what),
                None => eprintln!("  {}: {}", place.path.display(), place.what),
            }
        }
        if change.dynamic_total > change.dynamic.len() {
            eprintln!("  and {} more", change.dynamic_total - change.dynamic.len());
        }
    }
    for line in &change.untouched {
        eprintln!("not changed: {line}");
    }
}

/// Print the files that a rename skipped because oxabl cannot read them.
fn print_skipped(skipped: &[String]) {
    if skipped.is_empty() {
        return;
    }
    eprintln!(
        "skipped {} file(s) that oxabl cannot read in full; a use of the name there is not \
         changed:",
        skipped.len()
    );
    for entry in skipped {
        eprintln!("  {entry}");
    }
}

/// Print the files that change, and on stderr what was renamed and moved.
fn print_renamed(
    options: &Options<'_>,
    edits: &oxabl_daemon::rename::RenameEdits,
    planned: &[Planned],
    places: usize,
) {
    for file in planned {
        let new_path = edits
            .moved
            .as_ref()
            .filter(|(from, _)| !options.check && *from == file.path);
        println!("{}", new_path.map_or(&file.path, |(_, to)| to).display());
    }
    let verb = if options.check {
        "would rename"
    } else {
        "renamed"
    };
    eprintln!(
        "{verb} `{}` to `{}`: {places} place(s) in {} file(s)",
        edits.old_name,
        options.new_name,
        planned.len()
    );
    if let Some((from, to)) = &edits.moved {
        let verb = if options.check { "would move" } else { "moved" };
        eprintln!("{verb} {} to {}", from.display(), to.display());
    }
}

/// Exit codes: 0 renamed (or, with `--check`, renamable), 1 refused, 2 usage
/// or an I/O or analysis failure.
pub(crate) fn run(options: &Options<'_>) -> ExitCode {
    let (file, line, column) = match parse_place(options.place) {
        Ok(parts) => parts,
        Err(message) => {
            eprintln!("error: {message}");
            return ExitCode::from(2);
        }
    };
    let file_path = oxabl_common::canonical_path(file).unwrap_or_else(|_| PathBuf::from(file));
    let root = match root_of(options.root, &file_path) {
        Ok(root) => root,
        Err(message) => {
            eprintln!("error: {message}");
            return ExitCode::from(2);
        }
    };
    // The session would run on the defaults and index nothing of this workspace.
    let (config, warnings) =
        PipelineConfig::resolve_style_only(&root, &ConfigOverrides::from_environment());
    if let Some(message) = crate::config_error(&warnings) {
        eprintln!("error: {message}");
        return ExitCode::from(2);
    }
    let host = oxabl_daemon::SessionHost::new();
    let place = (file_path.to_string_lossy().into_owned(), line, column);
    let outcome = oxabl_daemon::tools::rename_place(
        &host,
        &root,
        (&place.0, place.1, place.2),
        options.new_name,
    );
    let edits = match outcome {
        Err(reason) => {
            eprintln!("error: {reason}");
            return ExitCode::from(2);
        }
        Ok(Err(refused)) => {
            print_refusal(options.new_name, refused);
            return ExitCode::from(1);
        }
        Ok(Ok(edits)) => edits,
    };
    let planned = match plan(&edits, options.new_name, config.decoding) {
        Ok(planned) => planned,
        Err(message) => {
            eprintln!("error: {message}");
            return ExitCode::from(2);
        }
    };
    let places: usize = edits.changes(options.new_name).values().map(Vec::len).sum();
    if !options.check
        && let Err(message) = write_all(&planned, edits.moved.as_ref())
    {
        eprintln!("error: {message}");
        return ExitCode::from(2);
    }
    print_renamed(options, &edits, &planned, places);
    print_computed(&edits);
    print_schema(&edits);
    print_skipped(&edits.skipped);
    ExitCode::SUCCESS
}
