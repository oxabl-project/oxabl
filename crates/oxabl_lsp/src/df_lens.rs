//! Reference lenses of a `.df` document (`docs/design/reference-lenses.md`, "On
//! a `.df` document"): above each `ADD TABLE`, `ADD FIELD`, `ADD INDEX` and
//! `ADD SEQUENCE` of a configured schema file, how the last workspace pass uses
//! it.
//!
//! The counts come from the usage index of that pass, one lookup for each lens
//! (`oxabl_pipeline::schema_document::object_use`), never from a search. The
//! loop builds nothing: a resolve is queued to a thread of its own that reads
//! only an index that is built. A resolve with no built index answers `usage not
//! known yet`, and a second thread (one at a time) waits for a current pass and
//! its index, and asks the client for the lenses again when the pass it built
//! is not the one the last answers read.
//!
//! The index has no rows for a sequence. The second thread also counts the
//! places of every sequence, in one references search for the pass, and keeps
//! the counts with the id of the pass; the lens thread reads them like the
//! index and runs no search.

use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError};

use crossbeam_channel::{Receiver, Sender};
use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use lsp_types::{CodeLens, Command, Position, PositionEncodingKind, Range, Uri};
use oxabl_daemon::references::SequenceUses;
use oxabl_daemon::usage::Latest;
use oxabl_daemon::{SessionHost, canonical_path};
use oxabl_pipeline::schema_document::{
    GapSummary, ObjectUse, ObjectUseKind, SchemaObject, document_databases, lens_sites, object_use,
    sequence_names, sequence_use,
};
use oxabl_pipeline::{PipelineConfig, Span};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};

use crate::df_document::{DfAnswer, DfEvent};
use crate::position::byte_to_position;
use crate::reference_lens::COMMAND;
use crate::references::Positions;
use crate::uri::ClientUriMap;
use crate::{Server, uri_to_path};

/// Marks the `data` of a lens of this module, so a lens of another feature is
/// never read as one of these.
const DATA_TAG: &str = "df-references";

/// How long the search for the places of the sequences runs, off the lens
/// thread, before the lenses of the pass stay `usage not known yet`.
const SEQUENCE_SEARCH: std::time::Duration = std::time::Duration::from_secs(60);

/// The longest gap text a title shows, in characters.
const REASON_LIMIT: usize = 60;

/// What a lens carries from `textDocument/codeLens` to `codeLens/resolve`.
#[derive(Serialize, Deserialize)]
struct LensData {
    oxabl: String,
    /// `table`, `field`, `index` or `sequence`.
    kind: String,
    /// The table; the name of the sequence for a sequence.
    table: String,
    /// The field or the index; absent for a table.
    name: Option<String>,
    uri: String,
    /// The version of the text the lens was made for.
    version: i32,
    /// The anchor of the list a click opens.
    position: Position,
}

impl LensData {
    fn object(&self) -> Option<SchemaObject> {
        let table = self.table.clone();
        match (self.kind.as_str(), self.name.clone()) {
            ("table", _) => Some(SchemaObject::Table { table }),
            ("field", Some(field)) => Some(SchemaObject::Field { table, field }),
            ("index", Some(index)) => Some(SchemaObject::Index { table, index }),
            ("sequence", _) => Some(SchemaObject::Sequence { sequence: table }),
            _ => None,
        }
    }
}

fn data_of(object: &SchemaObject, uri: &Uri, version: i32, position: Position) -> Option<Value> {
    let (kind, table, name) = match object {
        SchemaObject::Table { table } => ("table", table, None),
        SchemaObject::Field { table, field } => ("field", table, Some(field)),
        SchemaObject::Index { table, index } => ("index", table, Some(index)),
        SchemaObject::Sequence { sequence } => ("sequence", sequence, None),
    };
    serde_json::to_value(LensData {
        oxabl: DATA_TAG.to_string(),
        kind: kind.to_string(),
        table: table.clone(),
        name: name.cloned(),
        uri: uri.as_str().to_string(),
        version,
        position,
    })
    .ok()
}

/// One lens that waits for its title.
struct Job {
    id: RequestId,
    lens: CodeLens,
    data: LensData,
    object: SchemaObject,
}

/// What the lens thread needs of the session.
struct Context {
    host: SessionHost,
    root: PathBuf,
    encoding: PositionEncodingKind,
    uris: ClientUriMap,
    sender: Sender<Message>,
    events: Sender<DfEvent>,
}

/// What the lens thread and the thread that builds the index share.
#[derive(Default)]
struct Shared {
    /// The id of the pass the last answers read; 0 when the last answer had no
    /// index.
    answered: AtomicU64,
    /// A thread waits for a current pass and its index.
    building: AtomicBool,
    /// The places of each sequence, for one pass.
    sequences: Mutex<Option<SequenceCounts>>,
    /// A lens of a sequence was answered with no count: the client is asked
    /// again when the counts are made.
    waiting_for_sequences: AtomicBool,
    /// The lens thread has ended: the connection is gone and no wait is of use.
    closed: AtomicBool,
}

/// The places of the sequences for one pass, by folded name. `None` for a
/// sequence whose search did not end.
struct SequenceCounts {
    pass: u64,
    by_name: HashMap<String, Option<SequenceUses>>,
}

/// The lens thread of one client, started with its first resolve.
#[derive(Default)]
pub(crate) struct Lens {
    jobs: Option<Sender<Job>>,
    shared: Arc<Shared>,
}

impl Server<'_> {
    /// Whether `uri` is one of the schema files that `oxabl.toml` names. A
    /// `.df` file that no configuration names may not be the schema of the
    /// code, so its counts would say nothing.
    pub(crate) fn is_schema_file(&self, uri: &Uri) -> bool {
        let Some(path) = uri_to_path(uri).map(|path| canonical_path(&path)) else {
            return false;
        };
        let files = self.host.with(|sessions| {
            sessions
                .get(&self.session_root)
                .map(|session| session.database().config().pipeline.schema_files.clone())
        });
        files
            .unwrap_or_default()
            .iter()
            .any(|file| canonical_path(file) == path)
    }

    /// The lenses of a `.df` document: one for each `ADD TABLE`, `ADD FIELD` and
    /// `ADD INDEX`, with no title. None when the setting is off or the file is
    /// not a configured schema file.
    pub(crate) fn df_code_lens(&mut self, _req: &Request, uri: &Uri) -> Option<DfAnswer> {
        let none = || Some(DfAnswer::Value(json!([])));
        if !self.reference_lenses_on() || !self.is_schema_file(uri) {
            return none();
        }
        let Some(document) = self.df.document(uri) else {
            return none();
        };
        let (rope, version) = (document.rope.clone(), document.version);
        let tree = match self.tree_for_request(uri) {
            Ok(tree) => tree,
            Err(reply) => return reply,
        };
        let lenses: Vec<CodeLens> = lens_sites(&tree)
            .into_iter()
            .map(|site| {
                let at = byte_to_position(&rope, site.start as usize, &self.encoding);
                let name = byte_to_position(&rope, site.name as usize, &self.encoding);
                CodeLens {
                    range: Range::new(at, at),
                    command: None,
                    data: data_of(&site.object, uri, version, name),
                }
            })
            .collect();
        serde_json::to_value(lenses).ok().map(DfAnswer::Value)
    }

    /// `codeLens/resolve` of a `.df` lens: queue it to the lens thread. The loop
    /// reads no index and waits for nothing.
    pub(crate) fn handle_df_lens_resolve(&mut self, req: Request) -> anyhow::Result<()> {
        let invalid = |id: RequestId, why: &str| {
            Response::new_err(
                id,
                ErrorCode::InvalidParams as i32,
                format!("oxabl-lsp: invalid codeLens: {why}"),
            )
        };
        let lens: CodeLens = match serde_json::from_value(req.params) {
            Ok(lens) => lens,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let data: Option<LensData> = lens
            .data
            .clone()
            .and_then(|data| serde_json::from_value(data).ok());
        let Some(data) = data.filter(|data| data.oxabl == DATA_TAG) else {
            return self.respond(Response::new_ok(req.id, lens));
        };
        let object = data.object();
        let uri = data.uri.parse::<Uri>().ok();
        let (Some(object), Some(uri)) = (object, uri) else {
            return self.respond(invalid(req.id, "the lens names no object"));
        };
        // Offsets of other text mean another place: the client asks again.
        if self
            .df
            .document(&uri)
            .is_none_or(|document| document.version != data.version)
        {
            return self.respond(Response::new_err(
                req.id,
                ErrorCode::ContentModified as i32,
                "oxabl-lsp: the text changed since the lens was made".to_string(),
            ));
        }
        if !self.reference_lenses_on() {
            return self.respond(Response::new_ok(req.id, lens));
        }
        let job = Job {
            id: req.id,
            lens,
            data,
            object,
        };
        let events = self.df.events_sender();
        let context = || Context {
            host: self.host.clone(),
            root: self.session_root.clone(),
            encoding: self.encoding.clone(),
            uris: self.client_uris.clone(),
            sender: self.connection.sender.clone(),
            events,
        };
        match self.df.lens.submit(job, context) {
            Ok(()) => Ok(()),
            Err(id) => self.respond(Response::new_err(
                id,
                ErrorCode::InternalError as i32,
                "oxabl-lsp: cannot start the lens thread".to_string(),
            )),
        }
    }

    /// The client asked for the lenses again, because the index of a newer pass
    /// is built.
    pub(crate) fn refresh_df_lenses(&mut self) {
        if self.reference_lenses_on() && self.lenses.refresh_supported() {
            // A client that has gone has no use for the refresh.
            self.connection
                .sender
                .send(Message::Request(Request::new(
                    self.lenses.request_id(),
                    "workspace/codeLens/refresh".into(),
                    Value::Null,
                )))
                .ok();
        }
    }
}

/// Whether a `codeLens/resolve` request is for a lens of this module.
pub(crate) fn is_df_lens(req: &Request) -> bool {
    req.params
        .get("data")
        .and_then(|data| data.get("oxabl"))
        .and_then(Value::as_str)
        == Some(DATA_TAG)
}

impl Lens {
    /// Queue `job` to the lens thread, started when it is not running. Gives
    /// the id of the request back when no thread can take the job.
    fn submit(&mut self, job: Job, context: impl FnOnce() -> Context) -> Result<(), RequestId> {
        let id = job.id.clone();
        let job = match &self.jobs {
            Some(jobs) => match jobs.send(job) {
                Ok(()) => return Ok(()),
                Err(failed) => failed.into_inner(),
            },
            None => job,
        };
        let (jobs, queue) = crossbeam_channel::unbounded::<Job>();
        let context = context();
        let shared = Arc::clone(&self.shared);
        let started = oxabl_common::stack::builder()
            .name("oxabl-df-lens".to_string())
            .spawn(move || {
                serve(&queue, &context, &shared);
                shared.closed.store(true, Ordering::Release);
            });
        if started.is_err() {
            return Err(id);
        }
        let sent = jobs.send(job).is_ok();
        self.jobs = Some(jobs);
        if sent { Ok(()) } else { Err(id) }
    }
}

/// The lens thread: a title for each queued lens, from the index that is built.
fn serve(queue: &Receiver<Job>, context: &Context, shared: &Arc<Shared>) {
    let kept = Kept::default();
    for job in queue {
        let id = job.id.clone();
        let lens = job.lens.clone();
        let answered = oxabl_common::catch_panic(|| {
            let label = || format!("df-lens {}", job.data.uri);
            let title = oxabl_common::test_tally::within(label, || {
                title_for(context, shared, &kept, (&job.data.uri, &job.object))
            });
            oxabl_daemon::references::report_tally(&label());
            title.map(|found| (found, job))
        });
        let response = match answered {
            Ok(found) => Response::new_ok(id, resolved(context, lens, found)),
            Err(panic) => Response::new_err(
                id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: the lens failed: {panic}"),
            ),
        };
        if context.sender.send(Message::Response(response)).is_err() {
            return;
        }
        ensure_current(context, shared);
    }
}

/// The use of the object of one database, with the name of the database when
/// the schema has two or more.
struct DatabaseUse {
    database: Option<String>,
    found: ObjectUse,
}

/// What the lens thread keeps between titles.
#[derive(Default)]
struct Kept {
    /// The gaps of the pass the last title read, found once for the pass.
    gaps: Mutex<Option<(u64, GapSummary)>>,
    databases: Mutex<DocumentDatabases>,
}

/// The databases of each `.df` document that a title asked about, for one
/// configuration. A document has many lenses, and each look reads the path of
/// each schema file.
#[derive(Default)]
struct DocumentDatabases {
    config: Option<Arc<PipelineConfig>>,
    of_uri: HashMap<String, Vec<String>>,
}

impl DocumentDatabases {
    fn of(&mut self, config: &Arc<PipelineConfig>, uri: &str) -> Option<&[String]> {
        let current = self.config.as_ref();
        if !current.is_some_and(|made_for| Arc::ptr_eq(made_for, config)) {
            self.config = Some(Arc::clone(config));
            self.of_uri.clear();
        }
        if !self.of_uri.contains_key(uri) {
            let path = canonical_path(&uri_to_path(&uri.parse().ok()?)?);
            let found = document_databases(config, &path);
            let found = found.into_iter().map(str::to_string).collect();
            self.of_uri.insert(uri.to_string(), found);
        }
        self.of_uri.get(uri).map(Vec::as_slice)
    }
}

/// What a lens shows for an object: the count of the last built pass, one for
/// each database of the document that holds it, or nothing when no index is
/// built or the pass does not have the object.
fn title_for(
    context: &Context,
    shared: &Shared,
    kept: &Kept,
    (uri, object): (&str, &SchemaObject),
) -> Option<Vec<DatabaseUse>> {
    let Some(latest) = oxabl_daemon::usage::latest_built(&context.host, &context.root) else {
        shared.answered.store(0, Ordering::Relaxed);
        return None;
    };
    let pass = latest.pass_id();
    shared.answered.store(pass, Ordering::Relaxed);
    let objects = if latest.schema().is_multi() {
        let pipeline = context.host.with(|sessions| {
            let config = sessions.get(&context.root)?.database().config();
            Some(Arc::clone(&config.pipeline))
        })?;
        let mut databases = kept
            .databases
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        databases
            .of(&pipeline, uri)?
            .iter()
            .map(|database| object.in_database(database))
            .collect()
    } else {
        vec![object.clone()]
    };
    let found: Vec<DatabaseUse> = objects
        .iter()
        .filter_map(|object| {
            let found = match object {
                SchemaObject::Sequence { sequence } => sequence_count(shared, pass, sequence),
                SchemaObject::Table { .. }
                | SchemaObject::Field { .. }
                | SchemaObject::Index { .. } => object_use(
                    latest.index(),
                    latest.schema(),
                    &summary(&kept.gaps, pass, &latest),
                    object,
                ),
            }?;
            let database = object.apart().0.map(str::to_string);
            Some(DatabaseUse { database, found })
        })
        .collect();
    (!found.is_empty()).then_some(found)
}

/// The gaps of the pass `latest`, kept for the next title of the same pass.
fn summary(gaps: &Mutex<Option<(u64, GapSummary)>>, pass: u64, latest: &Latest) -> GapSummary {
    let mut kept = gaps.lock().unwrap_or_else(PoisonError::into_inner);
    match kept.as_ref() {
        Some((made_for, summary)) if *made_for == pass => summary.clone(),
        _ => {
            let summary = GapSummary::of(latest.index());
            *kept = Some((pass, summary.clone()));
            summary
        }
    }
}

/// The count of the sequence `sequence`. The index has no rows for a sequence:
/// the other thread counts their places for each pass. Until it has, ask the
/// client again when it has.
fn sequence_count(shared: &Shared, pass: u64, sequence: &str) -> Option<ObjectUse> {
    let counts = shared
        .sequences
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    let Some(counts) = counts.as_ref().filter(|counts| counts.pass == pass) else {
        shared.waiting_for_sequences.store(true, Ordering::Release);
        return None;
    };
    let found = counts
        .by_name
        .get(&sequence.to_ascii_lowercase())?
        .as_ref()?;
    Some(sequence_use(found.places.clone(), found.incomplete.clone()))
}

/// The lens with its title and, when the count has places, the command that
/// shows them.
fn resolved(
    context: &Context,
    mut lens: CodeLens,
    found: Option<(Vec<DatabaseUse>, Job)>,
) -> CodeLens {
    let Some((found, job)) = found else {
        lens.command = Some(Command {
            title: "usage not known yet".to_string(),
            command: String::new(),
            arguments: None,
        });
        return lens;
    };
    // A file that two databases share counts each on its own: a unit that uses
    // both copies is one unit of each.
    let shared = found.len() > 1;
    let mut titles = Vec::with_capacity(found.len());
    let mut places: Vec<lsp_types::Location> = Vec::new();
    for DatabaseUse { database, found } in &found {
        let title = title_text(found);
        titles.push(match database {
            Some(database) if shared => format!("{database}: {title}"),
            _ => title,
        });
        for place in locations_of(context, found) {
            if !places.contains(&place) {
                places.push(place);
            }
        }
    }
    let title = titles.join("; ");
    let opens = !places.is_empty();
    lens.command = Some(Command {
        title,
        command: if opens {
            COMMAND.to_string()
        } else {
            String::new()
        },
        arguments: opens.then(|| {
            vec![
                Value::String(job.data.uri.clone()),
                json!(job.data.position),
                json!(places),
            ]
        }),
    });
    lens
}

/// The places of `found` as LSP locations. A place whose file cannot be read is
/// left out: the count says how many there are.
fn locations_of(context: &Context, found: &ObjectUse) -> Vec<lsp_types::Location> {
    let paths: Vec<PathBuf> = found
        .places
        .iter()
        .map(|place| place.path.clone())
        .collect();
    let texts = oxabl_daemon::usage::read_texts(&context.host, &context.root, &paths);
    let mut positions = Positions::new(&texts);
    found
        .places
        .iter()
        .filter_map(|place| {
            let uri = context.uris.uri_for_path(&canonical_path(&place.path))?;
            let span = Span {
                start: place.start,
                end: place.end,
            };
            let range = positions.range(&place.path, span, &context.encoding)?;
            Some(lsp_types::Location { uri, range })
        })
        .collect()
}

/// The title of a lens: `14 references, 3 writers` for a field, `used in 14
/// units, 3 writing` for a table, `used by 22 searches` for an index. A count
/// that the pass can have missed uses is a lower bound and says so: `14+`, and
/// the first reason.
fn title_text(found: &ObjectUse) -> String {
    let exact = found.incomplete.is_empty();
    let plus = if exact { "" } else { "+" };
    let n = found.count;
    let w = found.writers;
    let plural = |count: u32, one: &'static str, many: &'static str| {
        if count == 1 && exact { one } else { many }
    };
    let mut text = match found.kind {
        ObjectUseKind::Table => format!(
            "used in {n}{plus} {}, {w}{plus} writing",
            plural(n, "unit", "units")
        ),
        ObjectUseKind::Field => format!(
            "{n}{plus} {}, {w}{plus} {}",
            plural(n, "reference", "references"),
            plural(w, "writer", "writers")
        ),
        ObjectUseKind::Index => {
            format!("used by {n}{plus} {}", plural(n, "search", "searches"))
        }
        ObjectUseKind::Sequence => {
            format!("{n}{plus} {}", plural(n, "reference", "references"))
        }
    };
    if let Some(first) = found.incomplete.first() {
        text += &format!(" · incomplete: {}", shorten(first));
        if found.incomplete.len() > 1 {
            text += &format!(" (+{} more)", found.incomplete.len() - 1);
        }
    }
    text
}

fn shorten(reason: &str) -> String {
    let reason = reason.lines().next().unwrap_or_default().trim();
    if reason.chars().count() <= REASON_LIMIT {
        return reason.to_string();
    }
    let cut: String = reason.chars().take(REASON_LIMIT).collect();
    format!("{}…", cut.trim_end())
}

/// Start the thread that waits for a current pass and its index, unless one
/// runs. When the pass it ends with is not the one the last titles read, the
/// client is asked for the lenses again. So a title made before the index was
/// built, or from a pass that an edit has replaced, is replaced by a title of
/// the current pass, and a client that already has the current titles is not
/// asked again.
fn ensure_current(context: &Context, shared: &Arc<Shared>) {
    if shared.building.swap(true, Ordering::AcqRel) {
        return;
    }
    let host = context.host.clone();
    let root = context.root.clone();
    let events = context.events.clone();
    let shared = Arc::clone(shared);
    let started = oxabl_common::stack::builder()
        .name("oxabl-df-lens-index".to_string())
        .spawn({
            let shared = Arc::clone(&shared);
            move || {
                let stop = || shared.closed.load(Ordering::Acquire);
                // A server that has gone has no use for a refresh.
                let refresh = || events.send(DfEvent::RefreshLenses).ok();
                let built = oxabl_common::catch_panic(|| {
                    oxabl_daemon::usage::wait_for_index(&host, &root, &stop)
                })
                .ok()
                .flatten();
                if built.is_some_and(|pass| pass != shared.answered.load(Ordering::Relaxed)) {
                    refresh();
                }
                if let Some(pass) = built {
                    // The counts of the sequences take a search, so the titles
                    // of the index are shown first.
                    oxabl_common::catch_panic(|| {
                        count_sequences(&host, &root, pass, &shared, &stop);
                    })
                    .ok();
                }
                shared.building.store(false, Ordering::Release);
                if shared.waiting_for_sequences.swap(false, Ordering::AcqRel) && built.is_some() {
                    refresh();
                }
            }
        });
    if started.is_err() {
        shared.building.store(false, Ordering::Release);
    }
}

/// Count the places of every sequence of the schema of `pass`, in one search,
/// unless that is done. A search that is stopped or that does not end in time
/// is kept as not known, so the lenses of the pass say so and the search is not
/// run again until a newer pass.
fn count_sequences(
    host: &SessionHost,
    root: &std::path::Path,
    pass: u64,
    shared: &Shared,
    stop: &dyn Fn() -> bool,
) {
    let kept = |shared: &Shared| {
        let counts = shared
            .sequences
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        counts.as_ref().is_some_and(|counts| counts.pass == pass)
    };
    if kept(shared) {
        return;
    }
    let Some(latest) = oxabl_daemon::usage::latest_built(host, root) else {
        return;
    };
    if latest.pass_id() != pass {
        return;
    }
    let names = sequence_names(latest.schema());
    drop(latest);
    if names.is_empty() {
        let mut counts = shared
            .sequences
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        *counts = Some(SequenceCounts {
            pass,
            by_name: HashMap::new(),
        });
        return;
    }
    let started = std::time::Instant::now();
    let limited = || stop() || started.elapsed() >= SEQUENCE_SEARCH;
    let found = oxabl_daemon::references::sequences_uses(host, root, &names, &limited);
    let by_name = names
        .iter()
        .map(|name| name.to_ascii_lowercase())
        .zip(found)
        .collect();
    let mut counts = shared
        .sequences
        .lock()
        .unwrap_or_else(PoisonError::into_inner);
    *counts = Some(SequenceCounts { pass, by_name });
}
