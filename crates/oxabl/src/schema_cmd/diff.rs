//! `oxabl db diff A B`: the structural difference of two schemas
//! (`docs/design/schema-diff.md`).

use std::collections::BTreeMap;
use std::fs;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::ExitCode;
use std::sync::Arc;

use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{
    DatabaseDiff, DeltaError, DeltaOptions, LineEnd, PrintOptions, RenameHints, SCHEMA0010,
    SCHEMA0011, SCHEMA0020, Schema, SchemaDiff, SchemaLoader, database_hint_problems,
    df_files_in_dir, diff, diff_databases_with_hints, read_rename_hints, trailer,
    trailer_count_of_len, write_delta_with,
};
use oxabl_workspace::{FileSystem, SourceDecoding, SourceEncoding};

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
    /// With `--format df`, write the delta in this code page and end it with
    /// the trailer of a dump (`cpstream=NAME`), with the count of the bytes
    /// written. A name that oxabl does not know, and a character that the code
    /// page cannot hold, are an error. The default writes UTF-8 and no trailer.
    #[arg(long, value_name = "NAME")]
    codepage: Option<String>,
    /// With `--format df`, write the changes of physical attributes (areas,
    /// buffer pools, LOB storage) too. The default writes the logical changes
    /// only, as `build --schema-drift` compares them.
    #[arg(long)]
    physical: bool,
    /// Compare two folders database by database: the stem of each `.df` file
    /// names its database (`sports.df` is `sports`), without case. Each
    /// database gets a section. There is no delta for more than one database.
    #[arg(long)]
    databases: bool,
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
    let codepage = match &args.codepage {
        Some(name) => Some((
            name.as_str(),
            SourceEncoding::from_code_page(name)
                .ok_or_else(|| format!("unknown code page `{name}` for --codepage"))?,
        )),
        None => None,
    };
    if args.databases {
        return make_databases(args);
    }
    let (mut a_paths, mut a) = load_side(&args.a)?;
    let (mut b_paths, mut b) = load_side(&args.b)?;
    let (mut hints, mut problems) = rename_hints(args)?;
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
    let pair = Pair {
        result: &result,
        a: &a,
        b: &b,
    };
    match args.format {
        Format::Text => print!("{}", result.to_text()),
        Format::Json => println!("{}", json(&pair, (&a_paths, &b_paths), args.physical)),
        Format::Df => {
            if let Err(error) = write_df(&pair, args.physical, codepage) {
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

fn rename_hints(args: &DiffArgs) -> Result<(RenameHints, Vec<String>), String> {
    Ok(match &args.renames {
        Some(path) => read_rename_hints(&read_renames(path)?),
        None => (RenameHints::default(), Vec::new()),
    })
}

/// One side of `--databases`: each database with its files and its schema.
#[derive(Default)]
struct Side {
    files: Vec<Vec<String>>,
    databases: Vec<(String, Schema)>,
}

impl Side {
    fn load(folder: &Path) -> Result<Side, String> {
        if !folder.is_dir() {
            return Err(format!(
                "--databases compares two folders: {} is not one",
                folder.display()
            ));
        }
        // Keyed by the folded stem: `a.df` and `A.df` are one database.
        let mut stems: BTreeMap<String, (String, Vec<PathBuf>)> = BTreeMap::new();
        for file in side_files(folder)? {
            let stem = file.file_stem().unwrap_or_default().to_string_lossy();
            let stem = stem.into_owned();
            let held = stems.entry(stem.to_ascii_lowercase());
            held.or_insert_with(|| (stem, Vec::new())).1.push(file);
        }
        let mut side = Side::default();
        for (name, files) in stems.into_values() {
            let (paths, schema) = load_files(folder, &files)?;
            side.files.push(paths);
            side.databases.push((name, schema));
        }
        Ok(side)
    }

    /// The files and the schema of `database`, if this side has it.
    fn database(&self, database: &str) -> Option<(&[String], &Schema)> {
        let at = self
            .databases
            .iter()
            .position(|(name, _)| name.eq_ignore_ascii_case(database))?;
        Some((&self.files[at], &self.databases[at].1))
    }
}

fn make_databases(args: &DiffArgs) -> Result<ExitCode, String> {
    if matches!(args.format, Format::Df) {
        return Err(
            "--databases writes no delta: run `db diff --format df` on the two files of one \
             database"
                .to_string(),
        );
    }
    let mut a = Side::load(&args.a)?;
    let mut b = Side::load(&args.b)?;
    let (mut hints, mut problems) = rename_hints(args)?;
    if args.reverse {
        std::mem::swap(&mut a, &mut b);
        hints = hints.reversed();
    }
    let diffs = diff_databases_with_hints(&a.databases, &b.databases, &hints);
    problems.extend(database_hint_problems(&diffs));
    for problem in &problems {
        eprintln!("warning: rename hint, {problem}");
    }
    match args.format {
        Format::Json => println!(
            "{}",
            databases_json(&diffs, (&a, &b), &problems, args.physical)
        ),
        Format::Text | Format::Df => {
            for database in &diffs {
                let side = match (database.in_old, database.in_new) {
                    (false, _) => " (only in the second)",
                    (_, false) => " (only in the first)",
                    _ => "",
                };
                print!(
                    "database {}{side}:\n{}",
                    database.name,
                    database.diff.to_text()
                );
            }
        }
    }
    let same = diffs
        .iter()
        .all(|d| d.in_old && d.in_new && d.diff.is_empty());
    Ok(if same {
        ExitCode::SUCCESS
    } else {
        ExitCode::from(1)
    })
}

/// `{"version":1,"databases":[...],"hintProblems":[...]}`: each database is
/// the object of a diff with its `name`, `inA` and `inB`.
fn databases_json(
    diffs: &[DatabaseDiff],
    (a, b): (&Side, &Side),
    problems: &[String],
    physical: bool,
) -> String {
    let empty = Schema::empty();
    let sections: Vec<String> = diffs
        .iter()
        .map(|database| {
            let (a_paths, a) = a.database(&database.name).unwrap_or((&[], &empty));
            let (b_paths, b) = b.database(&database.name).unwrap_or((&[], &empty));
            let pair = Pair {
                result: &database.diff,
                a,
                b,
            };
            let object = json(&pair, (a_paths, b_paths), physical);
            // The object of one diff, with the members of the database first.
            let members = object.strip_prefix('{').unwrap_or(&object);
            format!(
                "{{\"name\":{},\"inA\":{},\"inB\":{},{members}",
                serde_json::Value::from(database.name.as_str()),
                database.in_old,
                database.in_new
            )
        })
        .collect();
    format!(
        "{{\"version\":1,\"databases\":[{}],\"hintProblems\":{}}}",
        sections.join(","),
        serde_json::Value::from(problems)
    )
}

fn exit_code(result: &SchemaDiff) -> ExitCode {
    if result.is_empty() {
        ExitCode::SUCCESS
    } else {
        ExitCode::from(1)
    }
}

/// Two schemas and their diff.
struct Pair<'a> {
    result: &'a SchemaDiff,
    a: &'a Schema,
    b: &'a Schema,
}

impl Pair<'_> {
    /// The delta of the two. The trailer is written by the caller, with the
    /// count of the bytes that are written.
    fn delta(&self, physical: bool) -> Result<oxabl_schema::Delta, DeltaError> {
        let options = PrintOptions {
            codepage: None,
            line_end: LineEnd::Lf,
        };
        write_delta_with(
            self.result,
            self.a,
            self.b,
            &options,
            DeltaOptions { physical },
        )
    }
}

/// The delta on stdout, and each line of lost data on stderr.
fn write_df(
    pair: &Pair<'_>,
    physical: bool,
    codepage: Option<(&str, SourceEncoding)>,
) -> Result<(), String> {
    let delta = pair.delta(physical).map_err(|e| e.to_string())?;
    let mut bytes = delta.text.clone().into_bytes();
    if let Some((name, encoding)) = codepage {
        // The delta is in the code page of its trailer, and the count is of the
        // bytes written.
        let (encoded, lost) = encoding.encode_lossy(&delta.text);
        if lost {
            return Err(format!(
                "the delta has a character that the code page {name} cannot hold"
            ));
        }
        bytes = encoded;
        let count = trailer_count_of_len(bytes.len());
        bytes.extend_from_slice(trailer(name, count, LineEnd::Lf).as_bytes());
    }
    for line in &delta.data_loss {
        eprintln!("warning: data loss, {line}");
    }
    io::stdout()
        .write_all(&bytes)
        .map_err(|e| format!("cannot write the delta: {e}"))
}

/// The JSON of the diff with what the delta would lose (`dataLoss`) and what
/// it cannot write (`notWritable`), each a list of lines.
fn json(pair: &Pair<'_>, paths: (&[String], &[String]), physical: bool) -> String {
    let (data_loss, not_writable) = match pair.delta(physical) {
        Ok(delta) => (delta.data_loss, Vec::new()),
        Err(DeltaError::NotWritable(lines)) => (Vec::new(), lines),
    };
    let mut text = pair.result.to_json(paths.0, paths.1);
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

/// Reads a `.df` file as text. A file that is not UTF-8 is read in the code
/// page that its trailer names (`cpstream=NAME`), as a dump of a database
/// writes it: the bytes of a dump are in that code page.
struct DfFiles;

impl FileSystem for DfFiles {
    fn read(&self, path: &Path) -> io::Result<Arc<str>> {
        let bytes = fs::read(path)?;
        let decoding = match trailer_code_page(&bytes) {
            Some(encoding) => SourceDecoding::new(SourceEncoding::Utf8, Some(encoding)),
            None => SourceDecoding::default(),
        };
        let source = decoding.decode(bytes).map_err(|e| {
            if e.kind() == io::ErrorKind::InvalidData && !oxabl_workspace::is_encrypted(&e) {
                io::Error::new(
                    io::ErrorKind::InvalidData,
                    "not valid UTF-8, and its trailer (`cpstream=NAME`) names no code page that oxabl knows",
                )
            } else {
                e
            }
        })?;
        if source.text.contains(char::REPLACEMENT_CHARACTER) {
            return Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!(
                    "a byte is undefined in the code page {}",
                    source.encoding.name()
                ),
            ));
        }
        Ok(Arc::from(source.text))
    }

    fn exists(&self, path: &Path) -> bool {
        path.exists()
    }
}

/// The code page that the trailer of a dump names, when the end of `bytes` has
/// one that oxabl knows.
fn trailer_code_page(bytes: &[u8]) -> Option<SourceEncoding> {
    const TAIL_BYTES: usize = 512;
    const KEY: &[u8] = b"cpstream=";
    let tail = &bytes[bytes.len().saturating_sub(TAIL_BYTES)..];
    let at = tail.windows(KEY.len()).rposition(|w| w == KEY)? + KEY.len();
    let line = tail[at..]
        .split(|&b| b == b'\n' || b == b'\r')
        .next()
        .unwrap_or_default();
    SourceEncoding::from_code_page(std::str::from_utf8(line).ok()?)
}

/// The `.df` files of one side: the file, or those of the folder.
fn side_files(path: &Path) -> Result<Vec<PathBuf>, String> {
    if path.is_dir() {
        let files = df_files_in_dir(path)
            .map_err(|e| format!("cannot read the folder {}: {e}", path.display()))?;
        if files.is_empty() {
            return Err(format!("the folder {} holds no .df file", path.display()));
        }
        Ok(files)
    } else if path.is_file() {
        Ok(vec![path.to_path_buf()])
    } else {
        Err(format!("{} is not a file or a folder", path.display()))
    }
}

fn load_side(path: &Path) -> Result<(Vec<String>, Schema), String> {
    load_files(path, &side_files(path)?)
}

/// The files of one side as strings, and the schema they make. A load error,
/// and a directive that the loader read and did not apply, make a schema that
/// is not what the files say: no diff of it is true, so the side is refused.
fn load_files(side: &Path, files: &[PathBuf]) -> Result<(Vec<String>, Schema), String> {
    let (schema, diagnostics) = SchemaLoader::load_files_without_metaschema(files, &DfFiles);
    let mut failed = false;
    for diagnostic in &diagnostics {
        failed |= diagnostic.severity == Severity::Error
            || [SCHEMA0010, SCHEMA0011, SCHEMA0020].contains(&diagnostic.code.0);
        eprintln!("{}", describe(diagnostic, files));
    }
    if failed {
        return Err(format!(
            "{} did not load whole (an error, a directive that the loader does not apply, or an object that is added twice, which OpenEdge refuses, can hide a difference), so no diff is made",
            side.display()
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
