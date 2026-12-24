//! Reference-count code lenses: "N references" above each procedure, function,
//! method, class, interface and property, and "used by N files" above a
//! program. `textDocument/codeLens` gives only the ranges; `codeLens/resolve`
//! runs the search that find references runs (`docs/design/references.md`) and
//! counts its locations. The effect lenses (`code_lens.rs`) are a different
//! kind with their own configuration.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};

use lsp_server::RequestId;
use lsp_server::{ErrorCode, Message, Request, Response};
use lsp_types::{CodeLens, Command, Location, Position, PositionEncodingKind, Range, Uri};
use oxabl_daemon::hierarchy::may_override_each;
use oxabl_daemon::references::{
    Pass, ReferenceAnswer, ReferenceError, ReferenceQuery, answer_batch,
};
use oxabl_daemon::{SessionHost, canonical_path};
use oxabl_pipeline::{OutlineKind, OutlineSymbol};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::code_lens::lens_file;
use crate::position::byte_to_position;
use crate::references::{InFlight, LineCache, locations_with, with_dropped};
use crate::uri::ClientUriMap;
use crate::{Server, uri_to_path};

/// The client command a resolved lens runs. Its arguments are the `uri` and
/// `position` that anchor the list, and the `locations` the count counts, so
/// the list is the count and costs no second search.
pub(crate) const COMMAND: &str = "oxabl.showReferences";

/// What a count shows for a member that overrides or implements another.
const SUPERTYPE_SHORT: &str = "calls through a supertype are not counted";

/// The longest gap text a title shows, in characters.
const REASON_LIMIT: usize = 60;

/// The most titles kept.
const CACHE_LIMIT: usize = 4096;

/// The most places the kept titles hold together: each title holds every
/// place of its answer.
const LOCATION_LIMIT: usize = 100_000;

/// The generations of the session a title was made at: buffers, configuration
/// and schema.
type Generations = (u64, u64, u32);

/// What tells two resolves of one lens apart: the file, the unit that asked,
/// the kind, the name's byte and the version of the text.
#[derive(Clone, Hash, PartialEq, Eq)]
struct CacheKey {
    uri: String,
    root: PathBuf,
    kind: Kind,
    offset: u32,
    version: i32,
}

/// A kept title, and the workspace pass its search read.
struct Entry {
    title: Title,
    pass: Option<Pass>,
}

#[derive(Default)]
struct Titles {
    /// The generations every entry was made at. An entry of other generations
    /// is dead, so there are none.
    generations: Option<Generations>,
    entries: HashMap<CacheKey, Entry>,
    /// The places the entries hold together.
    locations: usize,
}

impl Titles {
    fn clear(&mut self) {
        self.entries.clear();
        self.locations = 0;
    }
}

/// The titles of resolved lenses, shared with the resolve workers. A title is
/// used again only at the session generations it was made at, so an edit of
/// any open file, a change of the configuration or schema, or a change of a
/// file on disk (which empties the cache) makes a new search. A title that
/// read a workspace pass is used only while that pass is the current one.
#[derive(Clone, Default)]
pub(crate) struct ResolveCache {
    titles: Arc<Mutex<Titles>>,
    /// Moved by every [`clear`](Self::clear), so an answer that a clear
    /// overtook is not kept.
    epoch: Arc<AtomicU64>,
}

impl ResolveCache {
    fn lock(&self) -> std::sync::MutexGuard<'_, Titles> {
        self.titles
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// The epoch to give [`put`](Self::put) for an answer that starts now.
    fn epoch(&self) -> u64 {
        self.epoch.load(Ordering::SeqCst)
    }

    /// The kept title of `key` at the generations `now`, and the pass it read.
    /// The entries of older generations are dead and go.
    fn get(&self, key: &CacheKey, now: Generations) -> Option<(Title, Option<Pass>)> {
        let mut titles = self.lock();
        if titles.generations != Some(now) {
            titles.clear();
            titles.generations = Some(now);
        }
        titles
            .entries
            .get(key)
            .map(|entry| (entry.title.clone(), entry.pass.clone()))
    }

    /// Keep a title that an answer made at `made`, unless a clear came after
    /// `epoch`, the session has moved on, or the title is too big. The other
    /// versions of the same file are dead and go.
    fn put(&self, key: CacheKey, made: Generations, epoch: u64, title: Title, pass: Option<Pass>) {
        let mut titles = self.lock();
        if epoch != self.epoch() || titles.generations != Some(made) {
            return;
        }
        let places = title.locations.len();
        if places > LOCATION_LIMIT {
            return;
        }
        let dead: Vec<CacheKey> = titles
            .entries
            .keys()
            .filter(|held| held.uri == key.uri && held.version != key.version)
            .cloned()
            .collect();
        for held in dead {
            if let Some(entry) = titles.entries.remove(&held) {
                titles.locations -= entry.title.locations.len();
            }
        }
        if let Some(entry) = titles.entries.remove(&key) {
            titles.locations -= entry.title.locations.len();
        }
        if titles.entries.len() >= CACHE_LIMIT || titles.locations + places > LOCATION_LIMIT {
            titles.clear();
        }
        titles.locations += places;
        titles.entries.insert(key, Entry { title, pass });
    }

    pub(crate) fn clear(&self) {
        let mut titles = self.lock();
        self.epoch.fetch_add(1, Ordering::SeqCst);
        titles.clear();
    }
}

/// How many debounce windows the lenses wait after a change before the client
/// is asked for them again: a burst of saves or edits asks once.
const REFRESH_WINDOWS: u32 = 5;

/// The debounced `workspace/codeLens/refresh` after a change that can make a
/// count old.
pub(crate) struct Refresh {
    window: std::time::Duration,
    /// The files whose lenses the client asked for.
    files: HashSet<Uri>,
    due: Option<std::time::Instant>,
}

impl Refresh {
    pub(crate) fn new(debounce_window: std::time::Duration) -> Self {
        Refresh {
            window: debounce_window * REFRESH_WINDOWS,
            files: HashSet::new(),
            due: None,
        }
    }

    pub(crate) fn due(&self) -> Option<std::time::Instant> {
        self.due
    }

    pub(crate) fn forget(&mut self, uri: &Uri) {
        self.files.remove(uri);
    }
}

/// The `enable` flag of a `referenceLenses` settings value: a boolean, or an
/// object with a boolean `enable`.
pub(crate) fn enabled_in(value: &Value) -> Option<bool> {
    value
        .as_bool()
        .or_else(|| value.get("enable").and_then(Value::as_bool))
}

/// What a lens carries from `textDocument/codeLens` to `codeLens/resolve`.
#[derive(Serialize, Deserialize)]
struct LensData {
    /// A marker, so data of another feature is never read as this one's.
    oxabl: String,
    kind: Kind,
    uri: String,
    /// The version of the text the offsets are measured on.
    version: i32,
    /// The byte of the name, or `0` for a program.
    offset: u32,
    position: Position,
}

const DATA_TAG: &str = "references";

#[derive(Serialize, Deserialize, Clone, Copy, PartialEq, Eq, Hash)]
#[serde(rename_all = "lowercase")]
enum Kind {
    Program,
    Symbol,
}

impl Server<'_> {
    pub(crate) fn reference_lenses_on(&self) -> bool {
        self.lenses.supported() && self.lenses.reference_lenses()
    }

    /// Whether reference lenses are on and `uri` is a file that can have them.
    pub(crate) fn reference_lenses_apply(&self, uri: &Uri) -> bool {
        self.reference_lenses_on() && uri_to_path(uri).is_some_and(|path| lens_file(&path))
    }

    /// Ask the client for the lenses again once changes stop. A count and its
    /// list of places come from the other files too, and the client asks again
    /// for a file only when that file changes.
    pub(crate) fn schedule_lens_refresh(&mut self) {
        if self.reference_lenses_on() && self.lenses.refresh_supported() {
            self.lens_refresh.due = Some(std::time::Instant::now() + self.lens_refresh.window);
        }
    }

    /// [`schedule_lens_refresh`](Self::schedule_lens_refresh) for an edit of
    /// `uri`, when the lenses of another file were asked for: the client asks
    /// again for the file that changed by itself.
    pub(crate) fn schedule_lens_refresh_for_edit(&mut self, uri: &Uri) {
        if self.lens_refresh.files.iter().any(|other| other != uri) {
            self.schedule_lens_refresh();
        }
    }

    /// Send the refresh when it is due.
    pub(crate) fn fire_lens_refresh(&mut self) {
        let Some(due) = self.lens_refresh.due else {
            return;
        };
        if due > std::time::Instant::now() {
            return;
        }
        self.lens_refresh.due = None;
        if self.reference_lenses_on() && self.lenses.refresh_supported() {
            let _ = self.connection.sender.send(Message::Request(Request::new(
                self.lenses.request_id(),
                "workspace/codeLens/refresh".into(),
                Value::Null,
            )));
        }
    }

    /// Apply the `referenceLenses` setting of `workspace/didChangeConfiguration`
    /// and ask the client for the lenses again when it changed.
    pub(crate) fn handle_reference_lens_settings(&mut self, params: &Value) {
        let settings = &params["settings"];
        let Some(enabled) = settings
            .get("oxabl")
            .and_then(|s| s.get("referenceLenses"))
            .or_else(|| settings.get("referenceLenses"))
            .and_then(enabled_in)
        else {
            return;
        };
        if self.lenses.set_reference_lenses(enabled) == enabled {
            return;
        }
        self.update_lens_registration();
        if self.lenses.supported() && self.lenses.refresh_supported() {
            let _ = self.connection.sender.send(Message::Request(Request::new(
                self.lenses.request_id(),
                "workspace/codeLens/refresh".into(),
                Value::Null,
            )));
        }
    }

    /// The lenses of `uri`, without a count: the outline of the open text.
    pub(crate) fn reference_lens_ranges(&mut self, uri: &Uri) -> Vec<CodeLens> {
        if !self.reference_lenses_apply(uri) {
            return Vec::new();
        }
        let Some(path) = uri_to_path(uri) else {
            return Vec::new();
        };
        let Some(doc) = self.documents.get(uri) else {
            return Vec::new();
        };
        let units = self.raw_units();
        let outline = self
            .outlines
            .get_or_compute(uri, doc.version, || units.outline(uri, &doc.text()));
        // An outline that failed is unknown, not empty: no lens.
        let Ok(symbols) = outline else {
            return Vec::new();
        };
        self.lens_refresh.files.insert(uri.clone());
        let mut lenses = Vec::new();
        let at = |offset: u32| byte_to_position(&doc.rope, offset as usize, &self.encoding);
        let lens = |kind, start: u32, name: u32| {
            let position = at(start);
            let named = at(name);
            CodeLens {
                range: Range::new(position, position),
                command: None,
                data: serde_json::to_value(LensData {
                    oxabl: DATA_TAG.to_string(),
                    kind,
                    uri: uri.as_str().to_string(),
                    version: doc.version,
                    offset: name,
                    position: named,
                })
                .ok(),
            }
        };
        for (kind, start, name) in lens_sites(&path, symbols) {
            lenses.push(lens(kind, start, name));
        }
        lenses
    }

    /// `codeLens/resolve`: count the references of a reference lens. The
    /// lens joins the batch of its file ([`Batches`]): one search counts every
    /// lens of the file, and the lenses that arrive while it runs wait in it
    /// with no thread of their own. A lens of another kind comes back as it is.
    pub(crate) fn handle_code_lens_resolve(&mut self, req: Request) -> anyhow::Result<()> {
        let asked = match self.asked_lens(req) {
            Ok(asked) => asked,
            Err(response) => return self.respond(response),
        };
        let selected = self
            .contexts
            .selected(&asked.uri)
            .cloned()
            .unwrap_or_else(|| asked.path.clone());
        let root = match asked.data.kind {
            Kind::Program => asked.path.clone(),
            Kind::Symbol => selected.clone(),
        };
        let generations = self.session_generations();
        let key = CacheKey {
            uri: asked.data.uri.clone(),
            root: root.clone(),
            kind: asked.data.kind,
            offset: asked.data.offset,
            version: asked.data.version,
        };
        let epoch = self.reference_cache.epoch();
        let kept = generations.and_then(|now| self.reference_cache.get(&key, now));
        let kept = match kept {
            // No other file is read: nothing can have made it old.
            Some((title, None)) => {
                let lens = resolved(asked.lens, &asked.data, title);
                return self.respond(Response::new_ok(asked.id, lens));
            }
            Some((title, Some(pass))) => Some((title, pass)),
            None => None,
        };
        let batch_key = BatchKey {
            uri: asked.data.uri.clone(),
            version: asked.data.version,
            root,
            generations,
            epoch,
        };
        let plan = self.lens_plan(&asked, batch_key, &selected);
        let cancel = self.references.start(&asked.id);
        let waiter = Waiter {
            id: asked.id,
            lens: asked.lens,
            data: asked.data,
            cancel,
        };
        let job = self.batch_job();
        match kept {
            Some((title, pass)) => self.lens_batches.check(
                Check {
                    waiter,
                    title,
                    pass,
                    plan,
                },
                job,
            ),
            None => self.lens_batches.join(plan, waiter, &job),
        }
        Ok(())
    }

    /// What a batch and a check need of the server.
    fn batch_job(&self) -> BatchJob {
        BatchJob {
            host: self.host.clone(),
            session_root: self.session_root.clone(),
            encoding: self.encoding.clone(),
            uris: self.client_uris.clone(),
            sender: self.connection.sender.clone(),
            in_flight: self.references.clone(),
            cache: self.reference_cache.clone(),
            max_runners: max_runners(&self.session_root),
        }
    }

    /// The generations of the session now, or `None` when it has none.
    fn session_generations(&self) -> Option<Generations> {
        self.host.with(|sessions| {
            sessions.get(&self.session_root).map(|session| {
                (
                    session.buffer_generation(),
                    session.config_generation(),
                    session.schema_revision(),
                )
            })
        })
    }

    /// The reference lens that `req` asks to resolve, or the answer to give
    /// at once: the lens as it is when it is of another kind, or an error.
    fn asked_lens(&self, req: Request) -> Result<AskedLens, Response> {
        let invalid = |id, message| Response::new_err(id, ErrorCode::InvalidParams as i32, message);
        let lens: CodeLens = serde_json::from_value(req.params).map_err(|error| {
            invalid(
                req.id.clone(),
                format!("oxabl-lsp: invalid codeLens: {error}"),
            )
        })?;
        let data = lens
            .data
            .clone()
            .and_then(|data| serde_json::from_value::<LensData>(data).ok())
            .filter(|data| data.oxabl == DATA_TAG);
        let Some(data) = data else {
            return Err(Response::new_ok(req.id, lens));
        };
        let Ok(uri) = data.uri.parse::<Uri>() else {
            return Err(invalid(
                req.id,
                "oxabl-lsp: the lens names no file".to_string(),
            ));
        };
        let Some(path) = uri_to_path(&uri).map(|path| canonical_path(&path)) else {
            return Err(invalid(
                req.id,
                format!("oxabl-lsp: {} is not a file", data.uri),
            ));
        };
        // Offsets of other text mean another place: the client asks again.
        if self
            .documents
            .get(&uri)
            .is_none_or(|doc| doc.version != data.version)
        {
            return Err(Response::new_err(
                req.id,
                ErrorCode::ContentModified as i32,
                "oxabl-lsp: the text changed since the lens was made".to_string(),
            ));
        }
        Ok(AskedLens {
            id: req.id,
            lens,
            data,
            uri,
            path,
        })
    }

    /// The batch that `asked` joins: the lenses of its file that the same
    /// unit counts, made as `textDocument/codeLens` makes them, from the same
    /// outline. It is made before any lock of the batches, so no lock waits
    /// for a parse.
    fn lens_plan(&mut self, asked: &AskedLens, key: BatchKey, selected: &Path) -> Plan {
        let root_of = |kind: Kind| match kind {
            Kind::Program => asked.path.as_path(),
            Kind::Symbol => selected,
        };
        let wanted = (asked.data.kind, asked.data.offset);
        let units = self.raw_units();
        let mut lenses: Vec<(Kind, u32)> = match self.documents.get(&asked.uri) {
            Some(doc) => self
                .outlines
                .get_or_compute(&asked.uri, doc.version, || {
                    units.outline(&asked.uri, &doc.text())
                })
                .map(|symbols| lens_sites(&asked.path, symbols))
                .unwrap_or_default(),
            None => Vec::new(),
        }
        .into_iter()
        .map(|(kind, _, name)| (kind, name))
        .filter(|(kind, _)| root_of(*kind) == key.root.as_path())
        .collect();
        if !lenses.contains(&wanted) {
            lenses.push(wanted);
        }
        // The text, to hold the search in a test that asks for it.
        let hold_text = oxabl_common::INJECTION_ENABLED
            .then(|| {
                self.documents
                    .get(&asked.uri)
                    .map(|doc| doc.text().to_string())
            })
            .flatten();
        Plan {
            key,
            path: asked.path.clone(),
            lenses,
            hold_text,
        }
    }

    /// `$/cancelRequest` for `id`: a resolve that waits for a batch or for
    /// the check of its kept title is answered at once, and a batch that no
    /// resolve waits for stops.
    pub(crate) fn cancel_reference_lens(&mut self, id: &RequestId) {
        for waiter in self.lens_batches.cancel(id) {
            self.references.finish(&waiter.id);
            let _ = self.respond(Response::new_err(
                waiter.id,
                ErrorCode::RequestCanceled as i32,
                CANCELLED.to_string(),
            ));
        }
    }
}

/// A reference lens that a `codeLens/resolve` asks for, with the file it
/// names.
struct AskedLens {
    id: RequestId,
    lens: CodeLens,
    data: LensData,
    uri: Uri,
    path: PathBuf,
}

/// The lenses of a file: the kind, the byte the lens stands on and the byte of
/// the name, in the order of the outline.
fn lens_sites(path: &Path, symbols: &[OutlineSymbol]) -> Vec<(Kind, u32, u32)> {
    let mut sites = Vec::new();
    if is_program(path) {
        sites.push((Kind::Program, 0, 0));
    }
    let mut stack: Vec<&OutlineSymbol> = symbols.iter().rev().collect();
    while let Some(symbol) = stack.pop() {
        if lensed(symbol.kind) {
            sites.push((Kind::Symbol, symbol.span.start, symbol.selection_span.start));
        }
        stack.extend(symbol.children.iter().rev());
    }
    sites
}

/// The most batches of one client that run at one time. Each batch has a
/// runner of its own up to this bound, so a short batch does not wait for a
/// long one. The analyses of the other files of every search share the pool
/// of the daemon, but the analysis of the unit that asks, the override check
/// of its members and its dependency graph run on the runner: up to this
/// many of each run at one time.
const MAX_RUNNERS: usize = 16;

/// [`MAX_RUNNERS`], or the bound that a test build finds in the path of the
/// workspace root ([`oxabl_common::injected_bound`]).
fn max_runners(session_root: &Path) -> usize {
    if !oxabl_common::INJECTION_ENABLED {
        return MAX_RUNNERS;
    }
    oxabl_common::injected_bound(
        oxabl_common::panic_sites::LSP_REFERENCE_LENS_RUNNERS,
        &session_root.to_string_lossy(),
    )
    .filter(|&bound| bound > 0)
    .unwrap_or(MAX_RUNNERS)
}

/// What a cancelled resolve is told.
const CANCELLED: &str = "oxabl-lsp: the request was cancelled";

/// What tells two batches apart: the file, the version of its text, the unit
/// that is analysed, and the state of the session. A resolve made after an
/// edit, a change of the configuration or a change on disk joins a new batch.
#[derive(Clone, Hash, PartialEq, Eq)]
struct BatchKey {
    uri: String,
    version: i32,
    root: PathBuf,
    generations: Option<Generations>,
    epoch: u64,
}

/// A resolve that waits for its batch.
struct Waiter {
    id: RequestId,
    lens: CodeLens,
    data: LensData,
    cancel: Arc<AtomicBool>,
}

/// The batch a resolve joins, or starts when no open batch has its key.
struct Plan {
    key: BatchKey,
    /// The file of the lenses.
    path: PathBuf,
    /// The kind and name byte of each lens of the file.
    lenses: Vec<(Kind, u32)>,
    hold_text: Option<String>,
}

/// A resolve with a kept title that read a workspace pass. The title holds
/// while that pass is the one that find references reads now; otherwise the
/// resolve joins the batch of `plan`.
struct Check {
    waiter: Waiter,
    title: Title,
    pass: Pass,
    plan: Plan,
}

/// What a batch needs of the server.
#[derive(Clone)]
struct BatchJob {
    host: SessionHost,
    session_root: PathBuf,
    encoding: PositionEncodingKind,
    uris: ClientUriMap,
    sender: crossbeam_channel::Sender<Message>,
    in_flight: InFlight,
    cache: ResolveCache,
    /// The most runners of the client ([`max_runners`]).
    max_runners: usize,
}

impl BatchJob {
    fn send(&self, waiter: Waiter, outcome: &Outcome) {
        self.in_flight.finish(&waiter.id);
        let response = match outcome {
            Outcome::Title(title) => Response::new_ok(
                waiter.id,
                resolved(waiter.lens, &waiter.data, title.clone()),
            ),
            Outcome::Error(code, message) => Response::new_err(waiter.id, *code, message.clone()),
        };
        let _ = self.sender.send(Message::Response(response));
    }
}

/// The answer of one lens.
#[derive(Clone)]
enum Outcome {
    Title(Title),
    Error(i32, String),
}

fn cancelled() -> Outcome {
    Outcome::Error(ErrorCode::RequestCanceled as i32, CANCELLED.to_string())
}

/// What a resolve is told when the thread that had it ended with a panic
/// that no guard of a search caught.
fn thread_failed() -> Outcome {
    Outcome::Error(
        ErrorCode::InternalError as i32,
        "oxabl-lsp: the reference lens thread failed".to_string(),
    )
}

/// One search for the lenses of a file.
struct Batch {
    key: BatchKey,
    /// The file of the lenses.
    path: PathBuf,
    /// The kind and name byte of each lens.
    lenses: Vec<(Kind, u32)>,
    hold_text: Option<String>,
    state: Mutex<BatchState>,
}

#[derive(Default)]
struct BatchState {
    waiters: Vec<Waiter>,
    /// The answer of each lens, once it is known.
    outcomes: Vec<Option<Outcome>>,
    /// No resolve joins a closed batch.
    closed: bool,
}

impl Batch {
    fn lock(&self) -> MutexGuard<'_, BatchState> {
        self.state
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }
}

/// The batches and kept titles of a client. Each entry of `waiting`,
/// `checks` and `checking` holds a resolve in flight, so their lengths are
/// bounded by the resolves the client has in flight: a batch that waits for
/// a runner and loses its last resolve to a cancel goes.
#[derive(Default)]
struct Queue {
    /// The batches that resolves can join, by key.
    open: HashMap<BatchKey, Arc<Batch>>,
    /// The batches that wait for a runner.
    waiting: std::collections::VecDeque<Arc<Batch>>,
    runners: usize,
    /// The kept titles that wait for the next check of the workspace pass.
    checks: Vec<Check>,
    /// The kept titles of the check that runs, the last one first.
    checking: Vec<Check>,
    /// Whether a thread checks the kept titles.
    checker: bool,
}

/// The lens batches of a client, and the runners that work them off: a
/// thread for each batch, at most [`MAX_RUNNERS`], whatever the number of
/// resolves. Kept titles are checked apart, so they never wait for a batch.
#[derive(Clone, Default)]
pub(crate) struct Batches {
    queue: Arc<Mutex<Queue>>,
}

impl Batches {
    fn lock(&self) -> MutexGuard<'_, Queue> {
        self.queue
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// Put `waiter` in the open batch of `plan`'s key, or in a new one.
    fn join(&self, plan: Plan, waiter: Waiter, job: &BatchJob) {
        let wanted = (waiter.data.kind, waiter.data.offset);
        let mut queue = self.lock();
        // A cancel that came while the checker had this resolve in hand found
        // it nowhere; under the lock, the flag tells.
        if waiter.cancel.load(Ordering::Relaxed) {
            drop(queue);
            job.send(waiter, &cancelled());
            return;
        }
        if let Some(batch) = queue.open.get(&plan.key).cloned() {
            let mut state = batch.lock();
            if !state.closed
                && let Some(at) = batch.lenses.iter().position(|lens| *lens == wanted)
            {
                assert_eq!(state.outcomes.len(), batch.lenses.len());
                match state.outcomes[at].clone() {
                    // A title that was not kept is not given to a request that
                    // comes after the search: that request searches again.
                    Some(Outcome::Title(title)) if !title.settled => {}
                    Some(outcome) => {
                        drop(state);
                        drop(queue);
                        job.send(waiter, &outcome);
                        return;
                    }
                    None => {
                        state.waiters.push(waiter);
                        return;
                    }
                }
            }
        }
        let batch = Arc::new(Batch {
            key: plan.key.clone(),
            path: plan.path,
            state: Mutex::new(BatchState {
                waiters: vec![waiter],
                outcomes: vec![None; plan.lenses.len()],
                closed: false,
            }),
            lenses: plan.lenses,
            hold_text: plan.hold_text,
        });
        queue.open.insert(plan.key, Arc::clone(&batch));
        queue.waiting.push_back(batch);
        self.start_runner(queue, job);
    }

    /// Start a runner for the batches that wait, unless the most runners
    /// run. With no thread and no runner, the batches that wait are answered
    /// with an error, since no runner will take them.
    fn start_runner(&self, mut queue: MutexGuard<'_, Queue>, job: &BatchJob) {
        assert!(job.max_runners > 0);
        assert!(queue.runners <= job.max_runners);
        if queue.waiting.is_empty() || queue.runners == job.max_runners {
            return;
        }
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-reference-lens".to_string())
            .spawn({
                let batches = self.clone();
                let job = job.clone();
                move || batches.run(&job)
            });
        let error = match spawned {
            Ok(_) => {
                queue.runners += 1;
                return;
            }
            Err(error) => error,
        };
        let stranded: Vec<Arc<Batch>> = if queue.runners == 0 {
            queue.waiting.drain(..).collect()
        } else {
            Vec::new()
        };
        for batch in &stranded {
            queue.open.remove(&batch.key);
        }
        drop(queue);
        let outcome = Outcome::Error(
            ErrorCode::InternalError as i32,
            format!("oxabl-lsp: cannot start the analysis: {error}"),
        );
        for batch in stranded {
            let waiters = {
                let mut state = batch.lock();
                state.closed = true;
                std::mem::take(&mut state.waiters)
            };
            for waiter in waiters {
                job.send(waiter, &outcome);
            }
        }
    }

    /// Answer `check` with its kept title when its workspace pass is still
    /// the current one, or put it in a batch. One thread checks the kept
    /// titles of a client, and ends when none is left.
    fn check(&self, check: Check, job: BatchJob) {
        let mut queue = self.lock();
        queue.checks.push(check);
        self.start_checker(queue, &job);
    }

    /// Start the thread that checks the kept titles, unless it runs or no
    /// title waits. With no thread, the titles are counted again.
    fn start_checker(&self, mut queue: MutexGuard<'_, Queue>, job: &BatchJob) {
        if queue.checker || queue.checks.is_empty() {
            return;
        }
        assert!(queue.checking.is_empty());
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-reference-lens-check".to_string())
            .spawn({
                let batches = self.clone();
                let job = job.clone();
                move || batches.run_checks(&job)
            });
        if spawned.is_ok() {
            queue.checker = true;
            return;
        }
        let checks = std::mem::take(&mut queue.checks);
        drop(queue);
        for check in checks {
            self.join(check.plan, check.waiter, job);
        }
    }

    /// Check the kept titles in rounds: one look at the workspace pass for
    /// every title that waits when the round starts.
    fn run_checks(&self, job: &BatchJob) {
        let mut exit = CheckerExit {
            batches: self,
            job,
            done: false,
        };
        loop {
            let texts: Vec<String> = {
                let mut queue = self.lock();
                assert!(queue.checker);
                assert!(queue.checking.is_empty());
                if queue.checks.is_empty() {
                    queue.checker = false;
                    exit.done = true;
                    return;
                }
                let mut round = std::mem::take(&mut queue.checks);
                round.reverse();
                let texts = round
                    .iter()
                    .filter_map(|check| check.plan.hold_text.clone())
                    .collect();
                queue.checking = round;
                texts
            };
            let site = oxabl_common::panic_sites::LSP_REFERENCE_LENS_CHECK;
            for text in &texts {
                oxabl_common::hold_if_injected(site, text);
            }
            // Every resolve of the round cancelled: no need to know.
            let stop = || self.lock().checking.is_empty();
            let current =
                oxabl_common::catch_panic(|| Pass::current(&job.host, &job.session_root, &stop))
                    .ok()
                    .flatten();
            for text in &texts {
                oxabl_common::panic_if_injected(site, text);
            }
            // One at a time, so a cancel finds the resolves still to answer.
            loop {
                let Some(check) = self.lock().checking.pop() else {
                    break;
                };
                if current
                    .as_ref()
                    .is_some_and(|current| check.pass.same(current))
                {
                    job.send(check.waiter, &Outcome::Title(check.title));
                } else {
                    self.join(check.plan, check.waiter, job);
                }
            }
        }
    }

    /// Take the resolve `id` out of the check or batch it waits in. A batch
    /// that no resolve waits for closes, and a closed batch that waits for a
    /// runner goes.
    fn cancel(&self, id: &RequestId) -> Vec<Waiter> {
        let mut guard = self.lock();
        let queue = &mut *guard;
        let mut gone = Vec::new();
        for checks in [&mut queue.checks, &mut queue.checking] {
            let (out, kept): (Vec<Check>, Vec<Check>) = std::mem::take(checks)
                .into_iter()
                .partition(|check| check.waiter.id == *id);
            *checks = kept;
            gone.extend(out.into_iter().map(|check| check.waiter));
        }
        for batch in queue.open.values() {
            let mut state = batch.lock();
            let Some(at) = state.waiters.iter().position(|waiter| waiter.id == *id) else {
                continue;
            };
            gone.push(state.waiters.remove(at));
            if state.waiters.is_empty() {
                state.closed = true;
            }
        }
        // Only a cancel takes a resolve out of a batch that no runner has.
        for batch in &queue.waiting {
            let state = batch.lock();
            assert!(state.closed || !state.waiters.is_empty());
        }
        let reaped: Vec<Arc<Batch>> = queue
            .waiting
            .iter()
            .filter(|batch| batch.lock().closed)
            .cloned()
            .collect();
        queue.waiting.retain(|batch| !batch.lock().closed);
        for batch in reaped {
            if queue
                .open
                .get(&batch.key)
                .is_some_and(|open| Arc::ptr_eq(open, &batch))
            {
                queue.open.remove(&batch.key);
            }
        }
        assert!(gone.len() <= 1, "two resolves with one id");
        gone
    }

    /// Work off the waiting batches, then end.
    fn run(&self, job: &BatchJob) {
        let mut exit = RunnerExit {
            batches: self,
            job,
            batch: None,
            done: false,
        };
        loop {
            let batch = {
                let mut queue = self.lock();
                assert!(queue.runners > 0 && queue.runners <= job.max_runners);
                match queue.waiting.pop_front() {
                    Some(batch) => batch,
                    None => {
                        queue.runners -= 1;
                        exit.done = true;
                        return;
                    }
                }
            };
            exit.batch = Some(Arc::clone(&batch));
            if let Some(text) = &batch.hold_text {
                oxabl_common::panic_if_injected(
                    oxabl_common::panic_sites::LSP_REFERENCE_LENS_THREAD,
                    text,
                );
            }
            if oxabl_common::catch_panic(|| run_batch(&batch, job)).is_err() {
                let outcome = Outcome::Title(unknown("the analysis failed"));
                let waiters = std::mem::take(&mut batch.lock().waiters);
                for waiter in waiters {
                    job.send(waiter, &outcome);
                }
            }
            if let Some(text) = &batch.hold_text {
                oxabl_common::hold_if_injected(
                    oxabl_common::panic_sites::LSP_REFERENCE_LENS_CLOSING,
                    text,
                );
            }
            // A resolve that joined after the last answer of its lens.
            self.close(&batch, job, &cancelled());
            exit.batch = None;
        }
    }

    /// Close `batch`, take it out of the open batches, and answer each
    /// resolve still in it with `outcome`.
    fn close(&self, batch: &Arc<Batch>, job: &BatchJob, outcome: &Outcome) {
        let mut queue = self.lock();
        batch.lock().closed = true;
        if queue
            .open
            .get(&batch.key)
            .is_some_and(|open| Arc::ptr_eq(open, batch))
        {
            queue.open.remove(&batch.key);
        }
        drop(queue);
        let left = std::mem::take(&mut batch.lock().waiters);
        for waiter in left {
            job.send(waiter, outcome);
        }
    }
}

/// The end of a runner by a panic that no guard of a search caught: its
/// batch is answered with an error and its place goes to a new runner, so
/// the batches that wait still run.
struct RunnerExit<'a> {
    batches: &'a Batches,
    job: &'a BatchJob,
    batch: Option<Arc<Batch>>,
    /// The runner ended as it should.
    done: bool,
}

impl Drop for RunnerExit<'_> {
    fn drop(&mut self) {
        if self.done {
            return;
        }
        if let Some(batch) = self.batch.take() {
            self.batches.close(&batch, self.job, &thread_failed());
        }
        let mut queue = self.batches.lock();
        assert!(queue.runners > 0);
        queue.runners -= 1;
        self.batches.start_runner(queue, self.job);
    }
}

/// The end of the checker by a panic that no guard caught: the titles of
/// its round are answered with an error and a new checker takes the rest.
struct CheckerExit<'a> {
    batches: &'a Batches,
    job: &'a BatchJob,
    /// The checker ended as it should.
    done: bool,
}

impl Drop for CheckerExit<'_> {
    fn drop(&mut self) {
        if self.done {
            return;
        }
        let mut queue = self.batches.lock();
        queue.checker = false;
        let lost = std::mem::take(&mut queue.checking);
        self.batches.start_checker(queue, self.job);
        for check in lost {
            self.job.send(check.waiter, &thread_failed());
        }
    }
}

/// Answer the resolves of a cancelled waiter, and say whether none is left. A
/// batch with no resolve left closes, so no resolve joins a stopped search.
fn reap(batch: &Batch, job: &BatchJob) -> bool {
    let (gone, empty) = {
        let mut state = batch.lock();
        let (gone, kept): (Vec<Waiter>, Vec<Waiter>) = std::mem::take(&mut state.waiters)
            .into_iter()
            .partition(|waiter| waiter.cancel.load(Ordering::Relaxed));
        state.waiters = kept;
        let empty = state.waiters.is_empty();
        if empty {
            state.closed = true;
        }
        (gone, empty)
    };
    for waiter in gone {
        job.send(waiter, &cancelled());
    }
    empty
}

/// Count every lens of `batch` with one search, and answer each waiter.
fn run_batch(batch: &Batch, job: &BatchJob) {
    let (host, session_root) = (&job.host, job.session_root.as_path());
    let stop = || reap(batch, job);
    if stop() {
        return;
    }
    if let Some(text) = &batch.hold_text {
        oxabl_common::hold_if_injected(oxabl_common::panic_sites::LSP_REFERENCE_LENS, text);
    }
    let root = batch.key.root.as_path();
    let queries: Vec<ReferenceQuery> = batch
        .lenses
        .iter()
        .map(|&(kind, offset)| match kind {
            Kind::Program => ReferenceQuery::Program,
            Kind::Symbol => ReferenceQuery::References {
                file: batch.path.clone(),
                offset,
                include_declaration: false,
            },
        })
        .collect();
    let answered =
        oxabl_common::catch_panic(|| answer_batch(host, session_root, root, &queries, &stop));
    let mut answers: Vec<Option<Result<ReferenceAnswer, ReferenceError>>> = match answered {
        Ok(batched) => {
            if let Some(text) = &batch.hold_text {
                report_analysed(job, text, batch.lenses.len(), &batched.analysed);
            }
            batched.answers.into_iter().map(Some).collect()
        }
        Err(panic) => {
            let outcome = Outcome::Title(unknown(&format!("the analysis failed: {panic}")));
            finish(batch, job, |_| Some(outcome.clone()));
            return;
        }
    };
    assert_eq!(answers.len(), batch.lenses.len());
    if let Some(text) = &batch.hold_text
        && answers.iter().any(|answer| matches!(answer, Some(Ok(_))))
    {
        oxabl_common::hold_if_injected(oxabl_common::panic_sites::LSP_REFERENCE_LENS_ANSWER, text);
    }
    let mut overrides = member_overrides(batch, job, &answers);
    let mut lines = LineCache::default();
    finish(batch, job, |at| {
        let answer = answers[at].take()?;
        let overrides = overrides.remove(&at).unwrap_or(Ok(false));
        Some(lens_outcome(
            batch,
            job,
            at,
            (answer, overrides),
            &mut lines,
        ))
    });
}

/// Whether each member lens of `batch` overrides or implements another, by
/// the index of its lens. Such a member is also called through its
/// supertype, which the search does not read. Any failure to tell counts as
/// an override.
fn member_overrides(
    batch: &Batch,
    job: &BatchJob,
    answers: &[Option<Result<ReferenceAnswer, ReferenceError>>],
) -> HashMap<usize, Result<bool, ReferenceError>> {
    let members: Vec<usize> = (0..batch.lenses.len())
        .filter(|&at| {
            batch.lenses[at].0 == Kind::Symbol
                && matches!(&answers[at], Some(Ok(answer)) if answer.member)
        })
        .collect();
    let mut overrides = HashMap::new();
    if members.is_empty() {
        return overrides;
    }
    let offsets: Vec<u32> = members.iter().map(|&at| batch.lenses[at].1).collect();
    let each = oxabl_common::catch_panic(|| {
        may_override_each(
            &job.host,
            &job.session_root,
            &batch.key.root,
            &batch.path,
            &offsets,
        )
    });
    if let Ok(Ok(each)) = &each {
        assert_eq!(each.len(), offsets.len());
    }
    for (n, &at) in members.iter().enumerate() {
        let overrides_at = match &each {
            Ok(Ok(each)) => match each.get(n) {
                Some(Ok(overrides)) => Ok(*overrides),
                Some(Err(error @ (ReferenceError::Cancelled | ReferenceError::Modified))) => {
                    Err(error.clone())
                }
                _ => Ok(true),
            },
            Ok(Err(error @ (ReferenceError::Cancelled | ReferenceError::Modified))) => {
                Err(error.clone())
            }
            _ => Ok(true),
        };
        overrides.insert(at, overrides_at);
    }
    overrides
}

/// The answer of lens `at` of `batch` from its search and its override
/// check. A title that holds is kept for the next resolve.
fn lens_outcome(
    batch: &Batch,
    job: &BatchJob,
    at: usize,
    (answer, overrides): (
        Result<ReferenceAnswer, ReferenceError>,
        Result<bool, ReferenceError>,
    ),
    lines: &mut LineCache,
) -> Outcome {
    let (kind, offset) = batch.lenses[at];
    match (answer, overrides) {
        (Ok(answer), Ok(overrides)) => {
            crate::references::log_standing(
                &job.sender,
                &job.in_flight,
                "references and calls",
                &answer.gaps,
            );
            let volatile = answer.volatile;
            let pass = answer.pass.clone();
            let mut title = title(answer, kind, overrides, (&job.encoding, &job.uris, lines));
            title.settled = !volatile && title.opens;
            if title.settled
                && let Some(made) = batch.key.generations
            {
                let key = CacheKey {
                    uri: batch.key.uri.clone(),
                    root: batch.key.root.clone(),
                    kind,
                    offset,
                    version: batch.key.version,
                };
                job.cache
                    .put(key, made, batch.key.epoch, title.clone(), pass);
            }
            Outcome::Title(title)
        }
        (Ok(_), Err(error)) | (Err(error), _) => match error {
            ReferenceError::Cancelled => cancelled(),
            ReferenceError::Modified => Outcome::Error(
                ErrorCode::ContentModified as i32,
                "oxabl-lsp: an edit replaced this analysis".to_string(),
            ),
            ReferenceError::Failed(reason) | ReferenceError::Refused(reason) => {
                Outcome::Title(unknown(&format!("the file gives no answer: {reason}")))
            }
        },
    }
}

/// Tell a test that asks for it ([`oxabl_common::count_requested`]) which
/// files the search of a batch analysed: one log line for each batch.
fn report_analysed(job: &BatchJob, text: &str, lenses: usize, analysed: &[PathBuf]) {
    if !oxabl_common::count_requested(oxabl_common::panic_sites::LSP_REFERENCE_LENS, text) {
        return;
    }
    let files: Vec<String> = analysed
        .iter()
        .map(|path| path.display().to_string())
        .collect();
    let _ = job
        .sender
        .send(Message::Notification(lsp_server::Notification {
            method: "window/logMessage".to_string(),
            params: serde_json::json!({
                "type": lsp_types::MessageType::LOG,
                "message": format!(
                    "oxabl-test: {lenses} reference lenses searched {}",
                    files.join("|")
                ),
            }),
        }));
}

/// Give each lens of `batch` its outcome from `outcome`, the lenses that a
/// resolve waits for first, and answer the waiters of each.
fn finish(batch: &Batch, job: &BatchJob, mut outcome: impl FnMut(usize) -> Option<Outcome>) {
    let mut done = vec![false; batch.lenses.len()];
    loop {
        let next = {
            let state = batch.lock();
            let waited = state.waiters.iter().find_map(|waiter| {
                let wanted = (waiter.data.kind, waiter.data.offset);
                batch
                    .lenses
                    .iter()
                    .position(|lens| *lens == wanted)
                    .filter(|&at| !done[at])
            });
            waited.or_else(|| done.iter().position(|done| !done))
        };
        let Some(at) = next else {
            return;
        };
        done[at] = true;
        let Some(outcome) = outcome(at) else {
            continue;
        };
        let ready: Vec<Waiter> = {
            let mut state = batch.lock();
            state.outcomes[at] = Some(outcome.clone());
            let (ready, rest): (Vec<Waiter>, Vec<Waiter>) = std::mem::take(&mut state.waiters)
                .into_iter()
                .partition(|waiter| batch.lenses[at] == (waiter.data.kind, waiter.data.offset));
            state.waiters = rest;
            ready
        };
        for waiter in ready {
            job.send(waiter, &outcome);
        }
    }
}

/// A title, whether it opens the references, and the places it counts.
#[derive(Clone)]
struct Title {
    text: String,
    opens: bool,
    locations: Vec<Location>,
    /// Whether the title is kept for the next resolve. A title that is not
    /// kept (a failure, a title that opens nothing, an answer that a later
    /// request can change) goes only to the resolves that wait for it. A
    /// resolve that comes after the search never takes it from its batch.
    settled: bool,
}

fn resolved(mut lens: CodeLens, data: &LensData, title: Title) -> CodeLens {
    lens.command = Some(Command {
        title: title.text,
        command: if title.opens {
            COMMAND.to_string()
        } else {
            String::new()
        },
        arguments: title.opens.then(|| {
            vec![
                Value::String(data.uri.clone()),
                serde_json::json!(data.position),
                serde_json::json!(title.locations),
            ]
        }),
    });
    lens
}

/// A count that is not known, so there is none to show.
fn unknown(reason: &str) -> Title {
    Title {
        text: format!("references not known: {}", shorten(reason)),
        opens: false,
        locations: Vec::new(),
        settled: false,
    }
}

/// The title for an answer: an exact count, or a count that says it can be
/// short. A gap of the referent marks a count, and so does a call of the
/// workspace that no search follows and that can reach it
/// ([`ReferenceAnswer::count_reasons`]). A standing gap holds for every request
/// of the workspace and is only logged.
fn title(
    answer: ReferenceAnswer,
    kind: Kind,
    overrides: bool,
    (encoding, uris, lines): (&PositionEncodingKind, &ClientUriMap, &mut LineCache),
) -> Title {
    if !answer.resolved {
        return unknown("oxabl does not resolve this name");
    }
    let gaps = answer.gaps.clone();
    let count_reasons = answer.count_reasons.clone();
    let wanted = answer.locations.len();
    let files: HashSet<PathBuf> = answer
        .locations
        .iter()
        .map(|target| canonical_path(&target.path))
        .collect();
    let places = locations_with(answer, encoding, uris, lines);
    let shown = places.len();
    // The gaps of this answer come first: they can date or cut the search.
    let mut reasons: Vec<String> = with_dropped(&gaps, wanted - shown)
        .iter()
        .filter(|gap| !gap.standing)
        .map(|gap| gap.reason.clone())
        .collect();
    reasons.extend(count_reasons);
    if overrides {
        reasons.push(SUPERTYPE_SHORT.to_string());
    }
    let incomplete = !reasons.is_empty();
    let plus = if incomplete { "+" } else { "" };
    let mut text = format!(
        "{shown}{plus} reference{}",
        if shown == 1 && !incomplete { "" } else { "s" }
    );
    if kind == Kind::Program {
        text += &format!(
            " · used by {}{plus} file{}",
            files.len(),
            if files.len() == 1 && !incomplete {
                ""
            } else {
                "s"
            }
        );
    }
    if incomplete {
        text += &format!(" · incomplete: {}", shorten(&reasons[0]));
        if reasons.len() > 1 {
            text += &format!(" (+{} more)", reasons.len() - 1);
        }
    }
    Title {
        text,
        opens: true,
        locations: places,
        settled: true,
    }
}

fn shorten(reason: &str) -> String {
    let reason = reason.lines().next().unwrap_or_default().trim();
    if reason.chars().count() <= REASON_LIMIT {
        return reason.to_string();
    }
    let cut: String = reason.chars().take(REASON_LIMIT).collect();
    format!("{}…", cut.trim_end())
}

fn lensed(kind: OutlineKind) -> bool {
    matches!(
        kind,
        OutlineKind::Class
            | OutlineKind::Interface
            | OutlineKind::Procedure
            | OutlineKind::Function
            | OutlineKind::Method
            | OutlineKind::Property
    )
}

/// A root file that is a program: not a class, not an include.
fn is_program(path: &std::path::Path) -> bool {
    oxabl_workspace::is_root_file(path)
        && !oxabl_workspace::is_include_fragment(path)
        && !path
            .extension()
            .is_some_and(|ext| ext.eq_ignore_ascii_case("cls"))
}

#[cfg(test)]
mod tests {
    use super::*;

    const NOW: Generations = (1, 1, 1);

    fn key(uri: &str, version: i32, offset: u32) -> CacheKey {
        CacheKey {
            uri: uri.to_string(),
            root: PathBuf::from(uri),
            kind: Kind::Symbol,
            offset,
            version,
        }
    }

    fn title_of(places: usize) -> Title {
        let place = Location::new(
            "file:///a.p".parse().unwrap(),
            Range::new(Position::new(0, 0), Position::new(0, 1)),
        );
        Title {
            text: format!("{places} references"),
            opens: true,
            locations: vec![place; places],
            settled: true,
        }
    }

    fn held(cache: &ResolveCache) -> (usize, usize) {
        let titles = cache.lock();
        (titles.entries.len(), titles.locations)
    }

    /// A cache synced to `NOW`, as the first resolve of a session leaves it.
    fn cache() -> ResolveCache {
        let cache = ResolveCache::default();
        cache.get(&key("file:///a.p", 1, 0), NOW);
        cache
    }

    #[test]
    fn a_title_is_kept_for_the_generations_it_was_made_at() {
        let cache = cache();
        let epoch = cache.epoch();
        cache.put(key("file:///a.p", 1, 0), NOW, epoch, title_of(2), None);
        assert!(cache.get(&key("file:///a.p", 1, 0), NOW).is_some());
        assert!(cache.get(&key("file:///a.p", 1, 0), (2, 1, 1)).is_none());
        // The entries of the old generations are gone, not only unused.
        assert_eq!(held(&cache), (0, 0));
    }

    #[test]
    fn a_clear_after_the_search_began_keeps_no_title() {
        let cache = cache();
        let epoch = cache.epoch();
        cache.clear();
        cache.put(key("file:///a.p", 1, 0), NOW, epoch, title_of(1), None);
        assert_eq!(held(&cache), (0, 0));
        // A search that began after the clear is kept.
        cache.put(
            key("file:///a.p", 1, 0),
            NOW,
            cache.epoch(),
            title_of(1),
            None,
        );
        assert_eq!(held(&cache), (1, 1));
    }

    #[test]
    fn a_title_of_older_generations_is_not_kept() {
        let cache = cache();
        cache.put(
            key("file:///a.p", 1, 0),
            (0, 1, 1),
            cache.epoch(),
            title_of(1),
            None,
        );
        assert_eq!(held(&cache), (0, 0));
    }

    #[test]
    fn the_titles_of_other_versions_of_a_file_are_dropped() {
        let cache = cache();
        for version in 1..=3 {
            cache.put(
                key("file:///a.p", version, 0),
                NOW,
                cache.epoch(),
                title_of(4),
                None,
            );
            cache.put(
                key("file:///a.p", version, 9),
                NOW,
                cache.epoch(),
                title_of(4),
                None,
            );
        }
        cache.put(
            key("file:///b.p", 1, 0),
            NOW,
            cache.epoch(),
            title_of(4),
            None,
        );
        // Version 3 of `a.p` (two lenses) and the one of `b.p`.
        assert_eq!(held(&cache), (3, 12));
        assert!(cache.get(&key("file:///a.p", 1, 0), NOW).is_none());
        assert!(cache.get(&key("file:///a.p", 3, 9), NOW).is_some());
    }

    #[test]
    fn the_places_that_the_titles_hold_are_bounded() {
        let cache = cache();
        let big = LOCATION_LIMIT / 2 + 1;
        cache.put(
            key("file:///a.p", 1, 0),
            NOW,
            cache.epoch(),
            title_of(big),
            None,
        );
        cache.put(
            key("file:///b.p", 1, 0),
            NOW,
            cache.epoch(),
            title_of(big),
            None,
        );
        // The second does not fit beside the first: the cache starts again.
        let (entries, places) = held(&cache);
        assert!(places <= LOCATION_LIMIT, "{places} places held");
        assert_eq!(entries, 1);
        // A title of more places than the limit is not kept.
        cache.put(
            key("file:///c.p", 1, 0),
            NOW,
            cache.epoch(),
            title_of(LOCATION_LIMIT + 1),
            None,
        );
        assert!(cache.get(&key("file:///c.p", 1, 0), NOW).is_none());
    }
}
