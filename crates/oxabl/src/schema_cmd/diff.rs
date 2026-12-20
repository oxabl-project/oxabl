//! `oxabl db diff A B`: the structural difference of two schemas
//! (`docs/design/schema-diff.md`).

use std::fs;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{
    DeltaError, DeltaOptions, LineEnd, PrintOptions, RenameHints, SCHEMA0020, Schema, SchemaDiff,
    SchemaLoader, df_files_in_dir, diff, read_rename_hints, write_delta_with,
};
use oxabl_workspace::RealFileSystem;

/// A rename file is a few lines for each renamed object. Beyond this size it
/// is not a rename file.
const RENAMES_BYTES_MAX: u64 = 16 * 1024 * 1024;

#[derive(Clone, Copy, clap::ValueEnum)]
pub enum Format {
    Text,
    Json,
    /// The delta `.df` that turns A into B.
    Df,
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
    /// Swap the two sides: the change that turns B into A, with each rename
    /// hint reversed.
    #[arg(long)]
    reverse: bool,
    /// With `--format df`, end the delta with the trailer of a dump for this
    /// code page (`cpstream=NAME`). The default writes no trailer.
    #[arg(long, value_name = "NAME")]
    codepage: Option<String>,
    /// With `--format df`, write the changes of physical attributes (areas,
    /// buffer pools, LOB storage) too. The default writes the logical changes
    /// only, as `build --schema-drift` compares them.
    #[arg(long)]
    physical: bool,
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
    let (mut a_paths, mut a) = load_side(&args.a)?;
    let (mut b_paths, mut b) = load_side(&args.b)?;
    let (mut hints, mut problems) = match &args.renames {
        Some(path) => read_rename_hints(&read_renames(path)?),
        None => (RenameHints::default(), Vec::new()),
    };
    if args.reverse {
        std::mem::swap(&mut a, &mut b);
        std::mem::swap(&mut a_paths, &mut b_paths);
        hints = hints.reversed();
    }
    let mut result: SchemaDiff = diff(&a, &b, &hints);
    problems.append(&mut result.hint_problems);
    result.hint_problems = problems;
    for problem in &result.hint_problems {
        eprintln!("warning: rename hint, {problem}");
    }
    let options = PrintOptions {
        codepage: args.codepage.clone(),
        line_end: LineEnd::Lf,
    };
    match args.format {
        Format::Text => print!("{}", result.to_text()),
        Format::Json => println!(
            "{}",
            json(
                &result,
                &a,
                &b,
                (&a_paths, &b_paths),
                &options,
                args.physical
            )
        ),
        Format::Df => {
            if let Err(error) = write_df(&result, &a, &b, &options, args.physical) {
                eprintln!("error: {error}");
                return Ok(ExitCode::from(2));
            }
            // The exit code says whether the delta has a change to make.
            if !args.physical {
                return Ok(exit_code(&result.logical_only()));
            }
        }
    }
    Ok(exit_code(&result))
}

fn exit_code(result: &SchemaDiff) -> ExitCode {
    if result.is_empty() {
        ExitCode::SUCCESS
    } else {
        ExitCode::from(1)
    }
}

/// The delta on stdout, and each line of lost data on stderr.
fn write_df(
    result: &SchemaDiff,
    a: &Schema,
    b: &Schema,
    options: &PrintOptions,
    physical: bool,
) -> Result<(), DeltaError> {
    let delta = write_delta_with(result, a, b, options, DeltaOptions { physical })?;
    for line in &delta.data_loss {
        eprintln!("warning: data loss, {line}");
    }
    print!("{}", delta.text);
    Ok(())
}

/// The JSON of the diff with what the delta would lose (`dataLoss`) and what
/// it cannot write (`notWritable`), each a list of lines.
fn json(
    result: &SchemaDiff,
    a: &Schema,
    b: &Schema,
    paths: (&[String], &[String]),
    options: &PrintOptions,
    physical: bool,
) -> String {
    let delta = write_delta_with(result, a, b, options, DeltaOptions { physical });
    let (data_loss, not_writable) = match delta {
        Ok(delta) => (delta.data_loss, Vec::new()),
        Err(DeltaError::NotWritable(lines)) => (Vec::new(), lines),
    };
    let mut text = result.to_json(paths.0, paths.1);
    // The diff's JSON is one object: its last byte closes it.
    assert_eq!(text.pop(), Some('}'));
    let lines = |lines: &[String]| serde_json::to_string(lines).unwrap_or_else(|_| "[]".into());
    text.push_str(&format!(
        ",\"dataLoss\":{},\"notWritable\":{}}}",
        lines(&data_loss),
        lines(&not_writable)
    ));
    text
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

pub(super) fn read_renames(path: &Path) -> Result<String, String> {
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
