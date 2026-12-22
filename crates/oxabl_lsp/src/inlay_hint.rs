//! `textDocument/inlayHint`: the database facts that ABL code does not show
//! and the strict database rules read, at the code they are about. The lock
//! a read takes with no lock phrase, the index oxabl expects a search to use,
//! and where a raised buffer scope or an implicit transaction starts and
//! ends. The parameter-name hints before the arguments of a call are in the
//! same answer. See `docs/design/inlay-hints.md` and
//! `docs/design/signature-help.md`.
//!
//! A file shows hints when `diagnostics` is on in `[workspace.features]`. The
//! index kind needs no rule; each other kind shows only where its rule (from
//! `strict.locks`, `strict.transactions` or `strict.access`) is on. An
//! include with a selected context shows the hints of that root. The client turns
//! each kind off on its own with the `inlayHints` object of its
//! initialization options or of `workspace/didChangeConfiguration`
//! (`settings.oxabl.inlayHints`).
//!
//! One worker thread answers the requests in order and sends each answer
//! itself. The database hints hold no database snapshot while they analyse, so
//! an edit never waits for the analysis and no edit of another file cancels
//! it. For a file read alone they first read the expanded unit of its buffer
//! on a short snapshot, whose parse stops when an edit waits. The parameter-name
//! hints read other files, so the worker takes a snapshot for them: a write
//! waits until it is dropped, and a write cancels the analysis that holds it.
//! The analysis then runs again on a new snapshot, with the open buffers read
//! again, while the text of the file is the same, and a few times at most. An
//! edit of an open file does not ask the client for new hints: the hints of
//! other open files may be stale until their next request. The hints of the whole file are kept
//! per file until its text, its include context, the configuration, the
//! schema, a file on disk or the kinds change (the parameter-name hints: any
//! open buffer or file on disk); a request renders only the hints in its
//! range. A request whose file changed before the worker reached it, or while
//! it ran, answers `ContentModified`: the client asks again for the new text.
//!
//! `oxabl/transactionBlocks` (`crate::transaction_blocks`) reads the same
//! worker and the same cache entry, so one text is analysed once for both.

use std::collections::HashMap;
use std::ops::RangeInclusive;
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use lsp_types::{
    InlayHint, InlayHintKind, InlayHintLabel, InlayHintParams, InlayHintTooltip,
    PositionEncodingKind, Uri,
};
use oxabl_daemon::SessionHost;
use oxabl_daemon::db::{
    Buffer, HintSource, buffer_unit, compute_buffer_parameter_hints, compute_parameter_hints,
};
use oxabl_pipeline::{ExpandedUnit, HintKinds, TransactionView};
use serde_json::Value;

use crate::Server;
use crate::navigation::reads_unsaved_include;
use crate::position::{byte_to_position, position_to_byte};
use crate::uri::ClientUriMap;

/// What the client said about inlay hints.
pub(crate) struct Options {
    /// The client takes `textDocument/inlayHint`.
    pub supported: bool,
    /// The client takes `workspace/inlayHint/refresh`.
    pub refresh: bool,
    /// The kinds the client wants.
    pub kinds: HintKinds,
    /// The client wants the parameter-name hints. Off until it says so.
    pub parameters: bool,
    shared: Arc<Shared>,
    /// The canonical path of each open file, resolved once when it opens:
    /// resolving is a file system call, and an edit asks for it on every key.
    canonical: HashMap<Uri, PathBuf>,
    /// The worker's queue, once started.
    jobs: Option<crossbeam_channel::Sender<Work>>,
}

impl Options {
    pub(crate) fn from_client(
        caps: &lsp_types::ClientCapabilities,
        initialization: Option<&Value>,
    ) -> Self {
        Self {
            supported: caps
                .text_document
                .as_ref()
                .is_some_and(|c| c.inlay_hint.is_some()),
            refresh: caps
                .workspace
                .as_ref()
                .and_then(|c| c.inlay_hint.as_ref())
                .and_then(|c| c.refresh_support)
                .unwrap_or(false),
            kinds: initialization
                .and_then(|o| o.get("inlayHints"))
                .map_or(HintKinds::ALL, |v| kinds_from(v, HintKinds::ALL)),
            parameters: initialization
                .and_then(|o| o.get("inlayHints"))
                .is_some_and(|v| parameters_from(v, false)),
            shared: Arc::default(),
            canonical: HashMap::new(),
            jobs: None,
        }
    }
}

/// The kinds an `inlayHints` settings object turns on. A key that is absent
/// or not a boolean keeps its value in `current`.
pub(crate) fn kinds_from(value: &Value, current: HintKinds) -> HintKinds {
    let flag = |key: &str, now: bool| value.get(key).and_then(Value::as_bool).unwrap_or(now);
    HintKinds {
        locks: flag("locks", current.locks),
        index: flag("index", current.index),
        scope: flag("scope", current.scope),
        transactions: flag("transactions", current.transactions),
    }
}

/// Whether an `inlayHints` settings object turns the parameter-name hints on.
/// A key that is absent or not a boolean keeps `current`.
pub(crate) fn parameters_from(value: &Value, current: bool) -> bool {
    value
        .get("parameters")
        .and_then(Value::as_bool)
        .unwrap_or(current)
}

impl Server<'_> {
    /// Apply `workspace/didChangeConfiguration`. Settings without an
    /// `inlayHints` object change nothing.
    pub(crate) fn handle_configuration_change(&mut self, params: Value) {
        let settings = &params["settings"];
        let Some(value) = settings
            .get("oxabl")
            .and_then(|s| s.get("inlayHints"))
            .or_else(|| settings.get("inlayHints"))
        else {
            return;
        };
        let kinds = kinds_from(value, self.inlay.kinds);
        let parameters = parameters_from(value, self.inlay.parameters);
        if kinds != self.inlay.kinds || parameters != self.inlay.parameters {
            self.inlay.kinds = kinds;
            self.inlay.parameters = parameters;
            self.refresh_inlay_hints();
        }
    }

    /// Ask the client to ask again: the hints of a file may change without an
    /// edit to it (the configuration, the schema, an include).
    pub(crate) fn refresh_inlay_hints(&mut self) {
        self.refresh_semantic_tokens();
        self.send_inlay_refresh();
    }

    fn send_inlay_refresh(&mut self) {
        if self.inlay.supported && self.inlay.refresh {
            request_refresh(&self.inlay.shared, &self.connection.sender);
        }
    }

    /// The open files `uris` settled after an edit or an open, or closed: ask
    /// the worker whether that changed a parameter list that the hints of
    /// another file were read from. The worker answers after the requests
    /// queued before this, so it sees what they read.
    pub(crate) fn note_declarations_changed(&mut self, uris: &[Uri]) {
        if self.inlay.jobs.is_none() {
            return;
        }
        let paths: Vec<PathBuf> = uris.iter().filter_map(|uri| self.inlay_path(uri)).collect();
        let Some((files, fs)) = self.host.with(|sessions| {
            let session = sessions.get(&self.session_root)?;
            let files: Vec<Changed> = paths
                .into_iter()
                .map(|path| Changed {
                    text: session
                        .buffer_for_path(&path)
                        .map(|buffer| Arc::from(buffer.text(session.database()).as_str())),
                    path,
                })
                .collect();
            Some((files, Arc::clone(&session.database().config().fs)))
        }) else {
            return;
        };
        let refresh = self.inlay.supported && self.inlay.refresh;
        if let Some(jobs) = &self.inlay.jobs
            && jobs.send(Work::Changed { files, fs, refresh }).is_err()
        {
            self.inlay.jobs = None;
        }
    }

    /// The client cancelled a request: a queued one is dropped.
    pub(crate) fn cancel_inlay(&mut self, id: &RequestId) {
        if let Some(cancelled) = lock(&self.inlay.shared.queued).get_mut(id) {
            *cancelled = true;
        }
    }

    pub(crate) fn handle_inlay_hint(&mut self, req: Request) -> anyhow::Result<()> {
        let params: InlayHintParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => {
                return self.respond(Response::new_err(
                    req.id,
                    ErrorCode::InvalidParams as i32,
                    error.to_string(),
                ));
            }
        };
        let uri = params.text_document.uri;
        let kinds = self.inlay.kinds;
        let path = crate::uri_to_path(&uri).filter(|path| {
            oxabl_workspace::is_root_file(path) || oxabl_workspace::is_include_fragment(path)
        });
        let none = || Response::new_ok(req.id.clone(), Vec::<InlayHint>::new());
        let parameters = self.inlay.parameters;
        let (Some(path), true, false) = (path, self.inlay.supported, kinds.none() && !parameters)
        else {
            return self.respond(none());
        };
        let Some(mut job) = self.database_job(req.id.clone(), &uri, path.clone()) else {
            return self.respond(none());
        };
        let parameter_source = parameters.then(|| Box::new(self.parameter_source(&job, &path)));
        let from = position_to_byte(&job.rope, params.range.start, &job.encoding) as u32;
        let to = position_to_byte(&job.rope, params.range.end, &job.encoding) as u32;
        job.wanted = Wanted::Hints {
            parameters: parameter_source,
            range: from..=to,
        };
        self.queue(job)
    }

    /// A request of the worker for the open file `uri` at `path`, with what
    /// the database facts are computed from. It wants the transaction blocks
    /// until the caller says otherwise. `None` when the file is not open or
    /// the session is gone.
    pub(crate) fn database_job(&self, id: RequestId, uri: &Uri, path: PathBuf) -> Option<Job> {
        let doc = self.documents.get(uri)?;
        let root = self.contexts.selected(uri).cloned();
        let root_version = root.as_ref().and_then(|r| self.inlay.shared.version_of(r));
        let (config, generations, overlay, buffer) = self.host.with(|sessions| {
            let session = sessions.get(&self.session_root)?;
            let generations = (session.config_generation(), session.schema_revision());
            // A file read in a context is analysed in its root, not in its buffer.
            let buffer = root
                .is_none()
                .then(|| session.buffer(uri.as_str()))
                .flatten();
            Some((
                session.database().config().clone(),
                generations,
                root.as_ref().map(|_| session.buffer_overlay()),
                buffer,
            ))
        })?;
        let key = Key {
            text: 0,
            context: root.clone(),
            config: generations.0,
            schema: generations.1,
            disk: self.inlay.shared.disk.load(Ordering::SeqCst),
            kinds: self.inlay.kinds,
        };
        Some(Job {
            id,
            uri: uri.clone(),
            version: doc.version,
            root_version,
            source: HintSource {
                config,
                file: path,
                text: Arc::from(doc.text()),
                context: root.zip(overlay),
            },
            unit: buffer.map(|buffer| UnitSource {
                host: self.host.clone(),
                session_root: self.session_root.clone(),
                buffer,
                config_generation: generations.0,
            }),
            key,
            wanted: Wanted::Blocks,
            rope: doc.rope.clone(),
            encoding: self.encoding.clone(),
            uris: self.client_uris.clone(),
        })
    }

    /// What the worker needs to give the parameter-name hints of the file of `job`.
    fn parameter_source(&self, job: &Job, path: &std::path::Path) -> ParameterSource {
        let root = job.key.context.clone();
        ParameterSource {
            key: ParameterKey {
                version: job.version,
                root: root.clone(),
                root_version: job.root_version,
                config: job.key.config,
                schema: job.key.schema,
                disk: job.key.disk,
            },
            host: self.host.clone(),
            session_root: self.session_root.clone(),
            root: root.unwrap_or_else(|| oxabl_daemon::canonical_path(path)),
            file: oxabl_daemon::canonical_path(path),
            buffer: job.unit.as_ref().map(|unit| unit.buffer),
        }
    }

    /// Hand `job` to the worker, which answers it.
    pub(crate) fn queue(&mut self, job: Job) -> anyhow::Result<()> {
        let id = job.id.clone();
        match self.inlay.worker(&self.connection.sender) {
            Ok(worker) => {
                lock(&self.inlay.shared.queued).insert(job.id.clone(), false);
                if worker.send(Work::Answer(Box::new(job))).is_ok() {
                    return Ok(());
                }
                self.inlay.jobs = None;
                self.respond(Response::new_err(
                    id,
                    ErrorCode::InternalError as i32,
                    "oxabl-lsp: the inlay hint worker stopped".to_string(),
                ))
            }
            Err(error) => self.respond(Response::new_err(
                id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: cannot start the inlay hint worker: {error}"),
            )),
        }
    }

    /// Record the version of an open file, or forget a closed one.
    pub(crate) fn note_inlay_version(&mut self, uri: &Uri, version: Option<i32>) {
        let path = match version {
            Some(_) => self.inlay_path(uri),
            None => self.inlay.canonical.remove(uri),
        };
        if let Some(path) = path {
            self.schedule_inlay_readers(uri, &path);
            let mut paths = self
                .inlay
                .shared
                .paths
                .lock()
                .unwrap_or_else(|e| e.into_inner());
            match version {
                Some(version) => paths.insert(path, version),
                None => paths.remove(&path),
            };
        }
        let mut versions = self
            .inlay
            .shared
            .versions
            .lock()
            .unwrap_or_else(|e| e.into_inner());
        match version {
            Some(version) => {
                versions.insert(uri.clone(), version);
            }
            None => {
                versions.remove(uri);
                self.inlay
                    .shared
                    .cache
                    .lock()
                    .unwrap_or_else(|e| e.into_inner())
                    .remove(uri);
                lock(&self.inlay.shared.parameters).remove(uri);
            }
        }
    }

    /// The canonical path of an open file, resolved on its first use.
    pub(crate) fn inlay_path(&mut self, uri: &Uri) -> Option<PathBuf> {
        if let Some(path) = self.inlay.canonical.get(uri) {
            return Some(path.clone());
        }
        let path = oxabl_daemon::canonical_path(&crate::uri_to_path(uri)?);
        self.inlay.canonical.insert(uri.clone(), path.clone());
        Some(path)
    }

    /// Schedule the debounced analysis of each include whose cached hints
    /// were read in a root that reads `uri`'s file (a nested or sibling
    /// include, or the root). Its due analysis then asks the client again
    /// (see `fire_due_debounces`), as an edit of the root does.
    fn schedule_inlay_readers(&mut self, uri: &Uri, path: &std::path::Path) {
        let readers: Vec<Uri> = self
            .inlay
            .shared
            .cache
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .iter()
            .filter(|(reader, c)| {
                *reader != uri && c.key.context.is_some() && c.read.iter().any(|p| p == path)
            })
            .map(|(reader, _)| reader.clone())
            .collect();
        let now = std::time::Instant::now();
        for reader in readers {
            if self.contexts.selected(&reader).is_some() {
                self.debouncer.schedule(reader, now);
            }
        }
    }

    /// A file on disk changed: an include may now expand to other text.
    pub(crate) fn inlay_disk_changed(&mut self) {
        self.inlay.shared.disk.fetch_add(1, Ordering::SeqCst);
        self.refresh_inlay_hints();
    }
}

/// What a file's hints were computed from: its text, its selected include
/// context, the configuration and schema generations, the generation of
/// files on disk, and the kinds. In a context, the cache entry also holds
/// the files the root's analysis read and the open-buffer text of them.
#[derive(Clone, PartialEq, Eq)]
struct Key {
    text: u64,
    context: Option<PathBuf>,
    config: u64,
    schema: u32,
    disk: u64,
    kinds: HintKinds,
}

/// The hints of a whole file.
type Hints = Arc<Vec<oxabl_pipeline::InlayHint>>;

/// What a file's parameter-name hints were computed from, apart from the other
/// files they read ([`KeptParameters::reads`]).
#[derive(Clone, PartialEq, Eq)]
struct ParameterKey {
    version: i32,
    root: Option<PathBuf>,
    root_version: Option<i32>,
    config: u64,
    schema: u32,
    disk: u64,
}

/// One file's kept parameter-name hints.
struct KeptParameters {
    key: ParameterKey,
    hints: Hints,
    /// The other files the hints were read from, by canonical path, with the
    /// text that was read. The entry is dropped when a parameter list of one
    /// of them changes.
    reads: Vec<(PathBuf, Arc<str>)>,
}

/// One entry of the worker's queue.
enum Work {
    Answer(Box<Job>),
    /// Open files settled after an edit or an open, or closed.
    Changed {
        files: Vec<Changed>,
        fs: Arc<dyn oxabl_workspace::FileSystem>,
        /// The client takes `workspace/inlayHint/refresh`.
        refresh: bool,
    },
}

struct Changed {
    /// Canonical.
    path: PathBuf,
    /// The text of the open buffer; `None` for the file on disk.
    text: Option<Arc<str>>,
}

/// What one request's parameter-name hints are computed from, when none are
/// kept for its key.
struct ParameterSource {
    key: ParameterKey,
    /// The session's snapshot is taken when the worker reaches the request,
    /// not before: a snapshot that waits in the queue would make a write wait
    /// for it.
    host: SessionHost,
    session_root: PathBuf,
    /// The file that is analysed: the selected context, or the file itself.
    root: PathBuf,
    /// The file the hints are for.
    file: PathBuf,
    /// The open buffer of `file` when it is read alone: its cached analysis
    /// serves while it reads no unsaved include.
    buffer: Option<Buffer>,
}

/// The open buffer of a file read alone, whose expanded unit the database hints
/// read. The snapshot is taken when the worker reaches the request, as for
/// [`ParameterSource`].
struct UnitSource {
    host: SessionHost,
    session_root: PathBuf,
    buffer: Buffer,
    config_generation: u64,
}

impl UnitSource {
    /// The expansion and the unit of the buffer when its text is `text` and
    /// the session's configuration has not changed since the job was built.
    /// The snapshot is dropped before the caller analyses them, so an edit
    /// waits at most for the parse of the unit, which stops at the next
    /// statement.
    fn unit(&self, text: &str) -> Option<(oxabl_pipeline::Expansion, Arc<ExpandedUnit>)> {
        let snapshot = self.host.with(|sessions| {
            let session = sessions.get(&self.session_root)?;
            if session.config_generation() != self.config_generation {
                return None;
            }
            Some(session.database().clone())
        })?;
        buffer_unit(&snapshot, self.buffer, text)
    }
}

/// How many times the analysis of the parameter-name hints runs for one
/// request, when writes to other files cancel it.
const MAX_ATTEMPTS: u32 = 4;

fn lock<T>(mutex: &Mutex<T>) -> std::sync::MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(|e| e.into_inner())
}

/// One file's cached hints.
struct Cached {
    key: Key,
    /// The files a context's analysis read (canonical), and the fingerprint
    /// of their open-buffer text then.
    read: Vec<PathBuf>,
    overlay: u64,
    facts: Facts,
}

/// The database hints and the transaction view of a whole file.
#[derive(Clone)]
struct Facts {
    hints: Hints,
    view: Arc<TransactionView>,
}

impl Shared {
    fn version_of(&self, path: &std::path::Path) -> Option<i32> {
        self.paths
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .get(path)
            .copied()
    }
}

/// What a request wants of the worker.
enum Wanted {
    /// The inlay hints in `range`, with the parameter-name hints when the
    /// client wants them.
    Hints {
        parameters: Option<Box<ParameterSource>>,
        range: RangeInclusive<u32>,
    },
    /// The transaction blocks of the file.
    Blocks,
}

/// One request, queued for the worker.
pub(crate) struct Job {
    id: RequestId,
    uri: Uri,
    version: i32,
    /// The version of the selected root, when it is open.
    root_version: Option<i32>,
    source: HintSource,
    /// Where the expanded unit of the open buffer is, for a file read alone.
    unit: Option<UnitSource>,
    key: Key,
    wanted: Wanted,
    rope: ropey::Rope,
    encoding: PositionEncodingKind,
    uris: ClientUriMap,
}

/// What the worker and the server's main loop share.
#[derive(Default)]
pub(crate) struct Shared {
    /// The version of each open file, as the main loop last saw it.
    versions: Mutex<HashMap<Uri, i32>>,
    /// The version of each open file, by its canonical path.
    paths: Mutex<HashMap<PathBuf, i32>>,
    /// The last hints of each open file, for the whole file.
    cache: Mutex<HashMap<Uri, Cached>>,
    /// The last parameter-name hints of each open file, for the whole file.
    parameters: Mutex<HashMap<Uri, KeptParameters>>,
    /// The requests in the worker's queue, and whether each was cancelled.
    queued: Mutex<HashMap<RequestId, bool>>,
    /// Refresh requests sent, for their ids.
    refreshes: AtomicU64,
    /// Bumped on each watched-file change.
    disk: AtomicU64,
}

impl Options {
    /// The queue of the one worker thread, started on first use. One worker
    /// bounds the work to one analysis at a time; a request whose file has
    /// changed since is answered without one.
    fn worker(
        &mut self,
        sender: &crossbeam_channel::Sender<Message>,
    ) -> std::io::Result<crossbeam_channel::Sender<Work>> {
        if let Some(jobs) = &self.jobs {
            return Ok(jobs.clone());
        }
        let (jobs, queue) = crossbeam_channel::unbounded::<Work>();
        let shared = Arc::clone(&self.shared);
        let sender = sender.clone();
        oxabl_common::stack::builder()
            .name("oxabl-inlay-hints".to_string())
            .spawn(move || {
                for work in queue {
                    match work {
                        Work::Answer(job) => {
                            let cancelled = lock(&shared.queued).remove(&job.id) == Some(true);
                            let response = if cancelled {
                                Response::new_err(
                                    job.id,
                                    ErrorCode::RequestCanceled as i32,
                                    "oxabl-lsp: the request was cancelled".to_string(),
                                )
                            } else {
                                answer(&shared, &sender, *job)
                            };
                            let _ = sender.send(Message::Response(response));
                        }
                        Work::Changed { files, fs, refresh } => {
                            if drop_stale_parameters(&shared, &files, fs.as_ref()) && refresh {
                                request_refresh(&shared, &sender);
                            }
                        }
                    }
                }
            })?;
        self.jobs = Some(jobs.clone());
        Ok(jobs)
    }
}

fn request_refresh(shared: &Shared, sender: &crossbeam_channel::Sender<Message>) {
    let number = shared.refreshes.fetch_add(1, Ordering::SeqCst) + 1;
    let id = format!("oxabl-inlay-refresh-{number}");
    let _ = sender.send(Message::Request(Request::new(
        id.into(),
        "workspace/inlayHint/refresh".into(),
        Value::Null,
    )));
}

/// Drop the kept parameter-name hints that were read from another text of one
/// of `files`, when the two texts declare other parameter lists. Whether any
/// entry was dropped.
fn drop_stale_parameters(
    shared: &Shared,
    files: &[Changed],
    fs: &dyn oxabl_workspace::FileSystem,
) -> bool {
    let mut stale = Vec::new();
    for changed in files {
        let readers: Vec<(Uri, Arc<str>)> = lock(&shared.parameters)
            .iter()
            .filter_map(|(uri, kept)| {
                let read = kept.reads.iter().find(|(path, _)| *path == changed.path)?;
                Some((uri.clone(), Arc::clone(&read.1)))
            })
            .collect();
        if readers.is_empty() {
            continue;
        }
        // A file that is gone now declares nothing.
        let now = match &changed.text {
            Some(text) => Arc::clone(text),
            None => fs.read(&changed.path).unwrap_or_else(|_| Arc::from("")),
        };
        let fragment = !oxabl_workspace::is_root_file(&changed.path);
        // Most readers read the same text, so it is compared once.
        let mut last: Option<(Arc<str>, bool)> = None;
        for (uri, read) in readers {
            let same = match &last {
                Some((text, same)) if *text == read => *same,
                _ => oxabl_pipeline::same_declarations(&read, &now, fragment),
            };
            if !same {
                stale.push(uri);
            }
            last = Some((read, same));
        }
    }
    let mut kept = lock(&shared.parameters);
    let before = kept.len();
    for uri in &stale {
        kept.remove(uri);
    }
    kept.len() != before
}

fn answer(shared: &Shared, sender: &crossbeam_channel::Sender<Message>, job: Job) -> Response {
    let current = shared
        .versions
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .get(&job.uri)
        .copied();
    // The file, or the root it is read in, changed after the request: the
    // client asks again for the new text (a refresh follows the debounced
    // analysis of a context), so no analysis is spent on the old one.
    let root_now = job
        .source
        .context
        .as_ref()
        .and_then(|(root, _)| shared.version_of(root));
    if current != Some(job.version) || root_now != job.root_version {
        return Response::new_err(
            job.id,
            ErrorCode::ContentModified as i32,
            "oxabl-lsp: an edit replaced this text".to_string(),
        );
    }
    match &job.wanted {
        Wanted::Hints { parameters, range } => {
            answer_hints(shared, sender, &job, parameters.as_deref(), range)
        }
        Wanted::Blocks => answer_blocks(shared, &job),
    }
}

fn answer_hints(
    shared: &Shared,
    sender: &crossbeam_channel::Sender<Message>,
    job: &Job,
    parameters: Option<&ParameterSource>,
    range: &RangeInclusive<u32>,
) -> Response {
    let cancelled = std::cell::Cell::new(false);
    let computed = oxabl_common::catch_panic(|| {
        if !job.source.enabled() {
            return Vec::new();
        }
        let mut hints: Vec<oxabl_pipeline::InlayHint> = if job.key.kinds.none() {
            Vec::new()
        } else {
            database_facts(shared, job)
                .hints
                .iter()
                .filter(|h| range.contains(&h.at))
                .cloned()
                .collect()
        };
        if let Some(source) = parameters {
            let mut attempts = 0;
            let kept = loop {
                attempts += 1;
                let kept = parameter_hints(shared, sender, job, source);
                // A write to another file cancels the analysis. The text of
                // this file is the same, and the client does not ask again
                // after `ContentModified`, so it runs again.
                let same = lock(&shared.versions).get(&job.uri) == Some(&job.version);
                // An edit that came while the analysis ran leaves hints of
                // the old text, even when the analysis finished.
                if !same {
                    break None;
                }
                if kept.is_some() || attempts == MAX_ATTEMPTS {
                    break kept;
                }
            };
            match kept {
                Some(kept) => {
                    hints.extend(kept.iter().filter(|h| range.contains(&h.at)).cloned());
                    hints.sort_by_key(|h| h.at);
                }
                None => cancelled.set(true),
            }
        }
        hints
    });
    let id = job.id.clone();
    if cancelled.get() {
        return Response::new_err(
            id,
            ErrorCode::ContentModified as i32,
            "oxabl-lsp: an edit replaced this analysis".to_string(),
        );
    }
    match computed {
        Ok(hints) => Response::new_ok(id, render(&hints, &job.rope, &job.encoding)),
        Err(panic) => Response::new_err(
            id,
            ErrorCode::InternalError as i32,
            format!("oxabl-lsp: the inlay hints failed: {panic}"),
        ),
    }
}

fn answer_blocks(shared: &Shared, job: &Job) -> Response {
    let computed = oxabl_common::catch_panic(|| {
        job.source
            .enabled()
            .then(|| database_facts(shared, job).view)
    });
    let id = job.id.clone();
    match computed {
        Ok(Some(view)) => Response::new_ok(
            id,
            crate::transaction_blocks::render(&view, &job.rope, (&job.encoding, &job.uris)),
        ),
        Ok(None) => Response::new_err(
            id,
            ErrorCode::RequestFailed as i32,
            format!(
                "oxabl-lsp: {}",
                oxabl_daemon::transaction_blocks::DIAGNOSTICS_OFF
            ),
        ),
        Err(panic) => Response::new_err(
            id,
            ErrorCode::InternalError as i32,
            format!("oxabl-lsp: the transaction blocks failed: {panic}"),
        ),
    }
}

/// The database facts of the whole file, from the cache when its text,
/// context and settings are those of the last request.
fn database_facts(shared: &Shared, job: &Job) -> Facts {
    let key = Key {
        text: hash(&job.source.text),
        ..job.key.clone()
    };
    let cached = lock(&shared.cache)
        .get(&job.uri)
        .filter(|c| c.key == key && c.overlay == job.source.overlay_fingerprint(&c.read))
        .map(|c| c.facts.clone());
    cached.unwrap_or_else(|| {
        let unit = job
            .unit
            .as_ref()
            .and_then(|unit| unit.unit(&job.source.text));
        let (hints, view, read) = job.source.facts(key.kinds, unit, true);
        let read: Vec<PathBuf> = read
            .iter()
            .map(|p| oxabl_daemon::canonical_path(p))
            .collect();
        let facts = Facts {
            hints: Arc::new(hints),
            view: Arc::new(view),
        };
        let overlay = job.source.overlay_fingerprint(&read);
        lock(&shared.cache).insert(
            job.uri.clone(),
            Cached {
                key,
                read,
                overlay,
                facts: facts.clone(),
            },
        );
        facts
    })
}

/// The parameter-name hints of the whole file. `None` when an edit cancelled
/// the analysis. A file whose analysis fails has no hints, which is only a
/// missing decoration.
fn parameter_hints(
    shared: &Shared,
    sender: &crossbeam_channel::Sender<Message>,
    job: &Job,
    source: &ParameterSource,
) -> Option<Hints> {
    let uri = &job.uri;
    // Looked up here and not with the request, so that the checks of the
    // declarations queued before it have dropped what is stale.
    if let Some(kept) = lock(&shared.parameters)
        .get(uri)
        .filter(|kept| kept.key == source.key)
    {
        return Some(Arc::clone(&kept.hints));
    }
    // The open buffers are read with the snapshot, on each attempt: an edit
    // that cancelled an earlier one is in them.
    let (snapshot, schema, overlay) = source.host.with(|sessions| {
        let session = sessions.get(&source.session_root)?;
        Some((
            session.database().clone(),
            session.schema_handle(),
            session.buffer_overlay(),
        ))
    })?;
    oxabl_common::hold_if_injected_with(
        oxabl_common::panic_sites::LSP_PARAMETER_HINTS,
        &job.source.text,
        || signal_hold(sender, oxabl_common::panic_sites::LSP_PARAMETER_HINTS),
    );
    let cached = source
        .buffer
        .filter(|buffer| !reads_unsaved_include(&snapshot, *buffer, &source.root, &overlay));
    let hints = match cached {
        Some(buffer) => compute_buffer_parameter_hints(&snapshot, buffer, schema, overlay)?,
        None => compute_parameter_hints(&snapshot, schema, &source.root, &source.file, overlay)?,
    };
    let found = hints.unwrap_or_default();
    let hints = Arc::new(found.hints);
    lock(&shared.parameters).insert(
        uri.clone(),
        KeptParameters {
            key: source.key.clone(),
            hints: Arc::clone(&hints),
            reads: found.reads,
        },
    );
    Some(hints)
}

/// Tell a test that a hold site started to wait, in test builds. The log
/// message is sent before the wait, so a test can act while it lasts.
fn signal_hold(sender: &crossbeam_channel::Sender<Message>, site: &str) {
    let _ = sender.send(Message::Notification(lsp_server::Notification::new(
        "window/logMessage".to_string(),
        serde_json::json!({"type": 4, "message": format!("OXABL-TEST-HOLD started: {site}")}),
    )));
}

fn hash(text: &str) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut hasher = std::collections::hash_map::DefaultHasher::new();
    text.hash(&mut hasher);
    hasher.finish()
}

fn render(
    hints: &[oxabl_pipeline::InlayHint],
    rope: &ropey::Rope,
    encoding: &PositionEncodingKind,
) -> Vec<InlayHint> {
    hints
        .iter()
        .map(|h| InlayHint {
            position: byte_to_position(rope, h.at as usize, encoding),
            label: InlayHintLabel::String(h.label.clone()),
            kind: (h.kind == oxabl_pipeline::InlayKind::Parameter)
                .then_some(InlayHintKind::PARAMETER),
            text_edits: None,
            tooltip: Some(InlayHintTooltip::String(h.tooltip.clone())),
            padding_left: Some(h.after),
            padding_right: Some(!h.after),
            data: None,
        })
        .collect()
}
