//! `oxabl db diff A B`: the structural difference of two schemas
//! (`docs/design/schema-diff.md`).

use std::fs;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{
    SCHEMA0020, Schema, SchemaDiff, SchemaLoader, df_files_in_dir, diff, read_rename_hints,
};
use oxabl_workspace::RealFileSystem;

/// A rename file is a few lines for each renamed object. Beyond this size it
/// is not a rename file.
const RENAMES_BYTES_MAX: u64 = 16 * 1024 * 1024;

#[derive(Clone, Copy, clap::ValueEnum)]
pub enum Format {
    Text,
    Json,
}

#[derive(clap::Args)]
pub struct DiffArgs {
    /// The first schema: a `.df` file or a folder of `.df` files.
    a: PathBuf,
    /// The second schema.
    b: PathBuf,
    /// A rename file in the form of `prodict/dump_inc.p`.
    #[arg(long, value_name = "FILE")]
    renames: Option<PathBuf>,
    /// Output format.
    #[arg(long, value_enum, default_value = "text")]
    format: Format,
}

pub fn run(args: &DiffArgs) -> ExitCode {
    match make(args) {
        Ok(code) => code,
        Err(message) => {
            eprintln!("error: {message}");
            ExitCode::from(2)
        }
    }
}

fn make(args: &DiffArgs) -> Result<ExitCode, String> {
    let (a_paths, a) = load_side(&args.a)?;
    let (b_paths, b) = load_side(&args.b)?;
    let (hints, mut problems) = match &args.renames {
        Some(path) => read_rename_hints(&read_renames(path)?),
        None => (Default::default(), Vec::new()),
    };
    let mut result: SchemaDiff = diff(&a, &b, &hints);
    problems.append(&mut result.hint_problems);
    result.hint_problems = problems;
    for problem in &result.hint_problems {
        eprintln!("warning: rename hint, {problem}");
    }
    match args.format {
        Format::Text => print!("{}", result.to_text()),
        Format::Json => println!("{}", result.to_json(&a_paths, &b_paths)),
    }
    Ok(if result.is_empty() {
        ExitCode::SUCCESS
    } else {
        ExitCode::from(1)
    })
}

/// The files of one side as strings, and the schema they make. A load error,
/// and a directive that the loader read and did not apply, make a schema that
/// is not what the files say: no diff of it is true, so the side is refused.
fn load_side(path: &Path) -> Result<(Vec<String>, Schema), String> {
    let files = if path.is_dir() {
        let files = df_files_in_dir(path)
            .map_err(|e| format!("cannot read the folder {}: {e}", path.display()))?;
        if files.is_empty() {
            return Err(format!("the folder {} holds no .df file", path.display()));
        }
        files
    } else if path.is_file() {
        vec![path.to_path_buf()]
    } else {
        return Err(format!("{} is not a file or a folder", path.display()));
    };
    let (schema, diagnostics) =
        SchemaLoader::load_files_without_metaschema(&files, &RealFileSystem);
    let mut failed = false;
    for diagnostic in &diagnostics {
        failed |= diagnostic.severity == Severity::Error || diagnostic.code.0 == SCHEMA0020;
        eprintln!("{}", describe(diagnostic, &files));
    }
    if failed {
        return Err(format!(
            "{} did not load whole (an error, or a directive that the loader does not apply, can hide a difference), so no diff is made",
            path.display()
        ));
    }
    Ok((
        files.iter().map(|f| f.display().to_string()).collect(),
        schema,
    ))
}

fn describe(diagnostic: &Diagnostic, files: &[PathBuf]) -> String {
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

fn read_renames(path: &Path) -> Result<String, String> {
    let meta = fs::metadata(path)
        .map_err(|e| format!("cannot read the rename file {}: {e}", path.display()))?;
    if meta.len() > RENAMES_BYTES_MAX {
        return Err(format!(
            "the rename file {} is larger than {RENAMES_BYTES_MAX} bytes",
            path.display()
        ));
    }
    fs::read_to_string(path)
        .map_err(|e| format!("cannot read the rename file {}: {e}", path.display()))
}
