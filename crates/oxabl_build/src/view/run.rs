//! One view compile on one worker.

use std::path::{Path, PathBuf};

use super::ViewKind;
use super::links::{Link, text_links, xml_links};
use super::messages::{Message, Naming, map};
use super::place::{place_unit, worker_entries};
use super::stream::{Decoded, Stream};
use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::output::{OutputLayout, Stage};
use crate::paths::{PathMap, windows};
use crate::run::compile_options;
use crate::worker::compile::{CompiledUnit, Limits};
use crate::worker::{Cancel, Definitions, Pool, PoolSpec, View as WorkerView, WorkerError, random};

/// The text of an unsaved buffer.
#[derive(Clone, Copy, Debug)]
pub enum Text<'a> {
    /// Bytes in the stream code page of the worker, which the compiler reads
    /// as they are: the text of a file.
    Bytes(&'a [u8]),
    /// Text that an editor holds. It goes to the compiler in the stream code
    /// page of the worker, and the compiler reads the file on disk instead
    /// when that gives the same bytes.
    Editor(&'a str),
}

/// What a caller asks for.
pub struct Request<'a> {
    /// The file to compile: absolute, or relative to the current directory. It
    /// must be below the workspace root, with no link in its path that the
    /// root does not have: resolve it first.
    pub file: &'a Path,
    /// The text to compile in place of the file's own: an unsaved buffer.
    pub text: Option<Text<'a>>,
    pub kind: ViewKind,
    pub cancel: Cancel,
}

/// The answer of a view compile.
#[derive(Clone, Debug)]
pub struct View {
    pub kind: ViewKind,
    /// The compiled file, root-relative.
    pub unit: String,
    /// Whether the compile had no error.
    pub ok: bool,
    /// The text of the view; `None` for check syntax, and when the compiler
    /// wrote no output file.
    pub output: Option<String>,
    pub messages: Vec<Message>,
    /// The lines of an XREF that name a source line.
    pub links: Vec<Link>,
    pub notes: Vec<String>,
}

/// Deletes the stage of a view when it goes out of scope.
struct StageGuard(PathBuf);

impl Drop for StageGuard {
    fn drop(&mut self) {
        match std::fs::remove_dir_all(&self.0) {
            Err(error) if error.kind() != std::io::ErrorKind::NotFound => {
                eprintln!("warning: cannot remove {}: {error}", self.0.display());
            }
            _ => {}
        }
    }
}

fn worker_failure(error: WorkerError) -> BuildError {
    match error {
        WorkerError::Cancelled => BuildError::Cancelled,
        other => BuildError::Infrastructure(other.to_string()),
    }
}

/// The root-relative path of `file`.
fn unit_of(paths: &PathMap, file: &Path) -> Result<String, BuildError> {
    let absolute = std::path::absolute(file).map_err(|error| {
        BuildError::Usage(format!("cannot resolve {}: {error}", file.display()))
    })?;
    let unit = paths.canonical(&absolute);
    match windows::is_library_or_absolute(&unit) {
        true => Err(BuildError::Usage(format!(
            "{} is not below the workspace root {}",
            file.display(),
            paths.root().display()
        ))),
        false => Ok(unit),
    }
}

/// The bytes of the file on disk.
fn disk_text(paths: &PathMap, unit: &str) -> Result<Vec<u8>, BuildError> {
    let path = paths.absolute(unit);
    std::fs::read(&path)
        .map_err(|error| BuildError::Usage(format!("cannot read {}: {error}", path.display())))
}

/// What the compiler reads in place of the file: the bytes of an unsaved
/// buffer, or `None` when the file on disk is what it reads.
fn buffer_bytes(
    text: Option<Text<'_>>,
    disk: Option<&[u8]>,
    stream: &Stream,
) -> (Option<Vec<u8>>, Option<String>) {
    match text {
        None => (None, None),
        Some(Text::Bytes(bytes)) => (Some(bytes.to_vec()), None),
        Some(Text::Editor(text)) => {
            let encoded = stream.encode(text);
            match disk == Some(encoded.bytes.as_slice()) {
                true => (None, None),
                false => (Some(encoded.bytes), encoded.note),
            }
        }
    }
}

/// The compile options that change what a view shows. The others (the
/// languages, `MIN-SIZE`, `GENERATE-MD5`) change r-code only.
fn view_options(workspace: &BuildWorkspace) -> Result<Vec<(String, String)>, BuildError> {
    let pairs = compile_options(&workspace.config.build)?;
    Ok(pairs
        .into_iter()
        .filter(|(name, _)| matches!(name.as_str(), "stream-io" | "v6frame" | "options"))
        .collect())
}

/// Compiles `request.file` on one worker and returns the view and the
/// messages of the compiler. The worker is the one `[build.workers]` starts;
/// it makes no r-code and writes only below `<state>/view`.
pub fn compile_view(workspace: &BuildWorkspace, request: &Request<'_>) -> Result<View, BuildError> {
    let settings = &workspace.settings;
    let paths = PathMap::new(&settings.root, settings.dlc.as_deref());
    let unit = unit_of(&paths, request.file)?;
    let disk = match (disk_text(&paths, &unit), request.text) {
        (Ok(bytes), _) => Some(bytes),
        (Err(error), None) => return Err(error),
        (Err(_), Some(_)) => None,
    };
    let id = random::build_id();
    let mut spec = PoolSpec::from_config(workspace, Some(1), id.clone())?;
    spec.count = 1;
    let (mut pool, profile, warnings) = Pool::start_one(&spec, &request.cancel)?;
    let defaults = profile
        .libraries
        .iter()
        .map(|library| library.entry.clone())
        .collect();
    let stream = Stream::named(profile.facts.get("cpstream"));
    let windows = windows::is_windows_worker(&spec.worker_root, profile.facts.get("dlc"));
    let (buffer, note) = buffer_bytes(request.text, disk.as_deref(), &stream);
    let source = match (&buffer, &disk) {
        (Some(bytes), _) | (None, Some(bytes)) => String::from_utf8_lossy(bytes).into_owned(),
        (None, None) => String::new(),
    };
    let job = Prepared {
        unit: &unit,
        id: &id,
        text: &source,
        buffer: buffer.as_deref(),
        defaults,
        stream,
        windows,
    };
    let made = make((workspace, &paths, &spec), request, job, &mut pool);
    // A failed or cancelled view may leave its worker in the middle of a
    // compile, which `QUIT` would wait for.
    match made {
        Ok(_) => pool.shutdown(),
        Err(_) => pool.kill(),
    }
    let mut view = made?;
    view.notes.extend(warnings);
    view.notes.extend(note);
    Ok(view)
}

/// What `make` needs beyond the request.
struct Prepared<'a> {
    unit: &'a str,
    /// The id of the view: its stage and its worker logs.
    id: &'a str,
    /// The text the compile reads, to place the unit.
    text: &'a str,
    /// The bytes of an unsaved buffer, in the stream code page.
    buffer: Option<&'a [u8]>,
    /// The library entries of the worker's own PROPATH.
    defaults: Vec<String>,
    stream: Stream,
    /// The worker runs on Windows.
    windows: bool,
}

fn make(
    (workspace, paths, spec): (&BuildWorkspace, &PathMap, &PoolSpec),
    request: &Request<'_>,
    prepared: Prepared<'_>,
    pool: &mut Pool,
) -> Result<View, BuildError> {
    let settings = &workspace.settings;
    let unit = prepared.unit;
    let placed = place_unit(workspace, paths, unit, prepared.text, prepared.defaults)?;
    let layout = OutputLayout::lower(&workspace.config, &settings.root).ok();
    let rcode = layout.as_ref().and_then(OutputLayout::rcode_directory);
    let mut entries = worker_entries(workspace, &placed.propath, rcode);
    let stage = Stage::for_view(&settings.state_dir, &settings.root, prepared.id);
    let _guard = StageGuard(stage.host().to_path_buf());
    let mut shadow = String::new();
    if let Some(bytes) = prepared.buffer {
        write_shadow(&stage.host().join("shadow").join(&placed.name), bytes)?;
        shadow = format!("{}/shadow", stage.worker_path());
        entries.insert(0, shadow.clone());
    }
    let job = Job {
        name: &placed.name,
        kind: request.kind,
        entries: &entries,
        stage: &stage,
    };
    let done = ask_worker(pool, (workspace, spec), &job)?;
    let naming = Naming {
        unit,
        name: &placed.name,
        shadow: shadow.strip_prefix("./").unwrap_or(&shadow),
        host_root: &settings.root.to_string_lossy(),
        worker_root: &spec.worker_root,
        windows: prepared.windows,
    };
    let read = read_output(&stage, request.kind, &placed.name, &prepared.stream);
    let decode_note = read.as_ref().and_then(|read| read.note.clone());
    let output = read.map(|read| match request.kind {
        ViewKind::Listing => naming.listing(&read.text),
        _ => naming.text(&read.text),
    });
    let links = match (&output, request.kind) {
        (Some(text), ViewKind::Xref) => text_links(text, &naming),
        (Some(text), ViewKind::XrefXml) => xml_links(text, &naming),
        _ => Vec::new(),
    };
    Ok(View {
        kind: request.kind,
        unit: unit.to_string(),
        ok: done.ok,
        output,
        messages: map(&done.messages, &naming),
        links,
        notes: placed.note.into_iter().chain(decode_note).collect(),
    })
}

/// What the worker is asked to compile.
struct Job<'a> {
    /// The compile name.
    name: &'a str,
    kind: ViewKind,
    /// The PROPATH as the worker sees it.
    entries: &'a [String],
    stage: &'a Stage,
}

/// Sends the view to the one worker of the pool and waits for its answer.
fn ask_worker(
    pool: &mut Pool,
    (workspace, spec): (&BuildWorkspace, &PoolSpec),
    job: &Job<'_>,
) -> Result<CompiledUnit, BuildError> {
    let pairs = view_options(workspace)?;
    let worker = &mut pool.workers_mut()[0];
    for path in [job.stage.worker_path(), job.name] {
        worker.check_encoding(path).map_err(BuildError::Usage)?;
    }
    worker.use_stage(job.stage.clone());
    let limits = Limits {
        unit_timeout: spec.unit_timeout,
        // A cancelled view has no answer that anybody wants.
        cancel_grace: std::time::Duration::ZERO,
    };
    let view = WorkerView {
        req: 1,
        definitions: Definitions {
            propath: 1,
            entries: job.entries,
            options: 1,
            pairs: &pairs,
        },
        kind: job.kind.worker_name(),
        unit: job.name,
    };
    worker.view(&view, limits).map_err(worker_failure)
}

fn write_shadow(file: &Path, text: &[u8]) -> Result<(), BuildError> {
    let write = || -> std::io::Result<()> {
        if let Some(parent) = file.parent() {
            std::fs::create_dir_all(parent)?;
        }
        std::fs::write(file, text)
    };
    write().map_err(|error| {
        BuildError::Infrastructure(format!("cannot write {}: {error}", file.display()))
    })
}

/// The output file of the compile, as text.
fn read_output(stage: &Stage, kind: ViewKind, name: &str, stream: &Stream) -> Option<Decoded> {
    if kind == ViewKind::CheckSyntax {
        return None;
    }
    let file = stage
        .host()
        .join("out")
        .join(kind.name())
        .join(format!("{name}.out"));
    std::fs::read(file).ok().map(|bytes| stream.decode(&bytes))
}
