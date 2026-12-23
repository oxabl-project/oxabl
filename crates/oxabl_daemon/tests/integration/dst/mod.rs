//! Seeded, in-process Deterministic Simulation Testing (DST) harness for `oxabl_daemon`.
//!
//! Drives randomized sequences of buffer edits, filesystem mutations, delayed/reordered/
//! duplicate watcher events, workspace queries, and in-flight cancellations from a `u64`
//! seed. A seed also restarts the daemon, which then starts from the store of the workspace
//! index ([`store`]), and compares it with a cold daemon at once. After every step, verifies internal daemon invariants (kept-path table bounds and
//! compaction, graph-edge vs. read consistency, completion/subtype state, `WatchScope`
//! transitive include retention). Periodically and at the end of each seed, compares the
//! incremental daemon against a fresh cold daemon over the exact same workspace and open
//! buffers.
//!
//! Replay any seed deterministically:
//!   OXABL_DST_SEED=<seed> cargo test -p oxabl_daemon --test integration dst:: -- --nocapture
//!
//! Tune seed budget and steps (e.g. for nightly sweeps):
//!   OXABL_DST_SEEDS=200 OXABL_DST_STEPS=80 cargo test -p oxabl_daemon --test integration dst::

mod ops;
mod rng;
mod store;
mod world;

use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;
use std::thread;
use std::time::Duration;

use oxabl_daemon::completion::{BaseKey, CompletionQuery, compute_completion};
use oxabl_daemon::db::{buffer_dependencies, compute_diagnostics};
use oxabl_daemon::hierarchy::{HierarchyQuery, answer_hierarchy};
use oxabl_daemon::invariants::{BuiltinFact, InvariantReport};
use oxabl_daemon::references::{ReferenceError, ReferenceQuery, answer_references};
use oxabl_daemon::{ClientContext, Dispatch, SessionHost, default_dispatch};
use oxabl_daemon_protocol::{
    ClientKind, HandshakeRequest, ImpactRequest, ImpactResponse, ReindexRequest, ReindexResponse,
    Sourced, Subject, SymbolSearchRequest, SymbolSearchResponse, ToolResult, method,
};
use oxabl_pipeline::PipelineConfig;
use oxabl_pipeline::completion::CallArguments;
use serde::Serialize;
use serde::de::DeserializeOwned;
use serde_json::{Value, json};

use self::ops::{CancelKind, SimOp, WatchDelivery, generate_op};
use self::rng::SimRng;
use self::world::{FileSlot, SimWorld, WatchEvent, WatchEventKind};

const DEFAULT_SEED_BASE: u64 = 0x0CAB_0704;
const DEFAULT_SEEDS: usize = 12;
const DEFAULT_STEPS: usize = 40;
const ORACLE_INTERVAL: usize = 10;
/// Upper bound on kept-path table entries for a 14-slot simulated workspace.
const KEPT_PATH_BOUND: usize = 256;
/// The program whose edit starts a pass in the oracle.
const PROBE: &str = "probe.p";
/// Built-in type names that the workspace files write, and the file that writes each.
const BUILT_IN_PROBES: [(FileSlot, &str); 3] = [
    (FileSlot::AlphaP, "AppError"),
    (FileSlot::CommonI, "ProError"),
    (FileSlot::SubACls, "SysError"),
];

fn call<P: Serialize, R: DeserializeOwned>(
    dispatch: &Dispatch,
    host: &SessionHost,
    context: &mut ClientContext,
    name: &str,
    params: &P,
) -> Result<R, String> {
    let payload = serde_json::to_value(params).map_err(|e| e.to_string())?;
    let value = dispatch
        .call(host, context, name, payload)
        .map_err(|e| format!("{name} failed: {e}"))?;
    serde_json::from_value(value).map_err(|e| format!("{name} decode failed: {e}"))
}

fn available<T>(answer: Sourced<T>, label: &str) -> Result<T, String> {
    match answer {
        Sourced::Available { value } => Ok(value),
        Sourced::Unavailable { reason } => Err(format!("{label} unavailable: {reason}")),
    }
}

struct SimDaemon {
    dispatch: Dispatch,
    host: SessionHost,
    client: ClientContext,
    root: PathBuf,
}

impl SimDaemon {
    fn start(root: &Path, ext_inc: &Path, watching_files: bool) -> Self {
        let dispatch = default_dispatch();
        let host = SessionHost::new();
        let mut client = ClientContext::default();
        let _: Value = call(
            &dispatch,
            &host,
            &mut client,
            method::HANDSHAKE,
            &HandshakeRequest::new(ClientKind::Editor, root.to_string_lossy()),
        )
        .expect("handshake succeeds");
        let canonical_root = oxabl_common::canonical_path(root).expect("canonicalize root");
        let probe = canonical_root.join(PROBE);
        if !probe.exists() {
            fs::write(&probe, "MESSAGE 1.\n").expect("write the probe");
        }
        let canonical_ext = oxabl_common::canonical_path(ext_inc).expect("canonicalize ext_inc");
        let pipeline = PipelineConfig {
            include_paths: vec![canonical_root.clone(), canonical_ext],
            ..PipelineConfig::default()
        };
        host.with(|sessions| {
            let session = sessions.for_root(&canonical_root);
            session.install_config(pipeline);
            if watching_files {
                session.watch_files();
            }
        });
        SimDaemon {
            dispatch,
            host,
            client,
            root: canonical_root,
        }
    }

    fn set_buffer(&self, slot: FileSlot, text: String) {
        let path = slot.abs_path(&self.root);
        self.host.with(|sessions| {
            sessions
                .for_root(&self.root)
                .set_buffer(slot.buffer_key(), text, Some(path));
        });
    }

    fn close_buffer(&self, slot: FileSlot) {
        self.host.with(|sessions| {
            sessions
                .for_root(&self.root)
                .close_buffer(slot.buffer_key());
        });
    }

    /// The symbols after an edit of [`PROBE`], a file that no operation
    /// touches. A changed file alone starts no pass, so this is the pass that
    /// the next edit of an editor runs.
    fn symbols_after_an_edit(&mut self) -> Result<Vec<(String, String, String, String)>, String> {
        let path = self.root.join(PROBE);
        self.host.with(|sessions| {
            let session = sessions.for_root(&self.root);
            session.set_buffer(PROBE, "MESSAGE 2.\n".to_owned(), Some(path));
        });
        let symbols = self.symbols("");
        self.host
            .with(|sessions| sessions.for_root(&self.root).close_buffer(PROBE));
        symbols
    }

    fn set_watching_files(&self, watching: bool) {
        self.host.with(|sessions| {
            let session = sessions.for_root(&self.root);
            if watching && !session.files_watched() {
                session.watch_files();
            } else if !watching && session.files_watched() {
                session.unwatch_files();
            }
        });
    }

    /// Mirror `oxabl_lsp`'s `workspace/didChangeWatchedFiles` handling.
    fn deliver_watch_events(&self, events: &[WatchEvent], open_slots: &[FileSlot]) {
        if events.is_empty() {
            return;
        }
        let all_paths: Vec<PathBuf> = events.iter().map(|e| e.path.clone()).collect();
        let created_or_deleted_classes: Vec<PathBuf> = events
            .iter()
            .filter(|e| {
                e.slot.is_class()
                    && matches!(e.kind, WatchEventKind::Created | WatchEventKind::Deleted)
            })
            .map(|e| e.path.clone())
            .collect();
        let changed_classes: Vec<PathBuf> = events
            .iter()
            .filter(|e| e.slot.is_class() && e.kind == WatchEventKind::Changed)
            .map(|e| e.path.clone())
            .collect();
        let include_changed = events.iter().any(|e| e.slot.is_include());
        let came_or_went = events.iter().any(|e| e.kind != WatchEventKind::Changed);

        let bases = self.host.with(|sessions| {
            let session = sessions.for_root(&self.root);
            for path in &all_paths {
                session.note_path_changed(path);
            }
            if came_or_went {
                session.note_files_changed();
            }
            let index = Arc::clone(&session.database().config().index);
            for path in &all_paths {
                index.bump(session.database_mut(), path);
            }
            if include_changed {
                for &slot in open_slots {
                    session.retrigger_buffer(slot.buffer_key());
                }
            }
            session.completion_bases()
        });
        bases.forget_listings(&all_paths);
        // The event is the editor's word that a file changed: a pass that reads
        // the same disk keeps its graph, so the stamp of the kept subtype index
        // does not show a file whose facts the index read before the change.
        oxabl_daemon::hierarchy::forget_subtype_index(&self.host, &self.root);
        if !created_or_deleted_classes.is_empty() {
            bases.forget_classes(&created_or_deleted_classes);
        }
        if !changed_classes.is_empty() {
            bases.refresh_classes(&changed_classes);
        }
    }

    fn reindex(&mut self) -> Result<(), String> {
        let answer: Sourced<ReindexResponse> = call(
            &self.dispatch,
            &self.host,
            &mut self.client,
            method::REINDEX,
            &ReindexRequest {},
        )?;
        available(answer, "reindex")?;
        Ok(())
    }

    fn impact(&mut self, slot: FileSlot) -> Result<Vec<(String, String)>, String> {
        let answer: Sourced<ImpactResponse> = call(
            &self.dispatch,
            &self.host,
            &mut self.client,
            method::IMPACT,
            &ImpactRequest {
                subject: Subject::File {
                    path: slot.abs_path(&self.root).to_string_lossy().into_owned(),
                },
            },
        )?;
        let response = available(answer, "impact")?;
        let mut rows: Vec<(String, String)> = response
            .groups
            .iter()
            .flat_map(|group| {
                group.files.iter().map(move |file| {
                    let name = Path::new(&file.path)
                        .file_name()
                        .map(|n| n.to_string_lossy().into_owned())
                        .unwrap_or_default();
                    (format!("{:?}", group.cause), name)
                })
            })
            .collect();
        rows.sort();
        Ok(rows)
    }

    /// The name, kind, file and span of each row. The span is compared too:
    /// a kept row of a file whose text moved would hold an old place.
    fn symbols(&mut self, needle: &str) -> Result<Vec<(String, String, String, String)>, String> {
        let response: SymbolSearchResponse = call(
            &self.dispatch,
            &self.host,
            &mut self.client,
            method::SYMBOL_SEARCH,
            &SymbolSearchRequest {
                query: needle.to_owned(),
                limit: 500,
            },
        )?;
        let mut rows: Vec<(String, String, String, String)> = response
            .symbols
            .into_iter()
            .map(|row| {
                let file = row
                    .file
                    .as_deref()
                    .and_then(|p| Path::new(p).file_name())
                    .map(|n| n.to_string_lossy().into_owned())
                    .unwrap_or_default();
                (
                    row.name,
                    format!("{:?}", row.kind),
                    file,
                    format!("{:?}", row.span),
                )
            })
            .collect();
        rows.sort();
        Ok(rows)
    }

    fn program_references(
        &self,
        slot: FileSlot,
        cancel: &AtomicBool,
    ) -> Result<Vec<(String, u32, u32)>, ReferenceError> {
        self.reference_rows(slot, &ReferenceQuery::Program, cancel)
    }

    /// The places that name what the name at byte `offset` of `slot` refers to, with no
    /// declaration. For the name of a built-in type the search reads the built-in facts of the
    /// kept files.
    fn references_at(
        &self,
        slot: FileSlot,
        offset: u32,
        cancel: &AtomicBool,
    ) -> Result<Vec<(String, u32, u32)>, ReferenceError> {
        let file = slot.abs_path(&self.root);
        let query = ReferenceQuery::References {
            file,
            offset,
            include_declaration: false,
        };
        self.reference_rows(slot, &query, cancel)
    }

    fn reference_rows(
        &self,
        slot: FileSlot,
        query: &ReferenceQuery,
        cancel: &AtomicBool,
    ) -> Result<Vec<(String, u32, u32)>, ReferenceError> {
        let path = slot.abs_path(&self.root);
        let answer = answer_references(&self.host, &self.root, &path, query, cancel)?;
        let mut rows: Vec<(String, u32, u32)> = answer
            .locations
            .into_iter()
            .map(|loc| {
                let name = loc
                    .path
                    .file_name()
                    .map(|n| n.to_string_lossy().into_owned())
                    .unwrap_or_default();
                let (start, end) = loc.span.map_or((0, 0), |s| (s.start, s.end));
                (name, start, end)
            })
            .collect();
        rows.sort();
        rows.dedup();
        Ok(rows)
    }

    fn incoming_calls(
        &self,
        slot: FileSlot,
        cancel: &AtomicBool,
    ) -> Result<Vec<String>, ReferenceError> {
        let path = slot.abs_path(&self.root);
        let prepared = answer_references(
            &self.host,
            &self.root,
            &path,
            &ReferenceQuery::Prepare {
                file: path.clone(),
                offset: 0,
            },
            cancel,
        )?;
        let mut found = Vec::new();
        for item in prepared.items {
            let incoming = answer_references(
                &self.host,
                &self.root,
                &path,
                &ReferenceQuery::Incoming(item.clone()),
                cancel,
            )?;
            for call in incoming.incoming {
                let caller_file = call
                    .from
                    .path
                    .file_name()
                    .map(|n| n.to_string_lossy().into_owned())
                    .unwrap_or_default();
                found.push(format!("{}<-{}:{caller_file}", item.name, call.from.name));
            }
        }
        found.sort();
        Ok(found)
    }

    fn subtypes(&self, slot: FileSlot, cancel: &AtomicBool) -> Result<Vec<String>, ReferenceError> {
        let path = slot.abs_path(&self.root);
        let prepared = answer_hierarchy(
            &self.host,
            &self.root,
            &path,
            &HierarchyQuery::Prepare {
                file: path.clone(),
                offset: 7,
            },
            cancel,
            &oxabl_daemon::hierarchy::NoProgress,
        )?;
        let mut found = Vec::new();
        for item in prepared.items {
            let subs = answer_hierarchy(
                &self.host,
                &self.root,
                &path,
                &HierarchyQuery::Subtypes(item.key),
                cancel,
                &oxabl_daemon::hierarchy::NoProgress,
            )?;
            for sub in subs.items {
                found.push(sub.key.name);
            }
        }
        found.sort();
        found.dedup();
        Ok(found)
    }

    fn completion_labels(
        &self,
        slot: FileSlot,
        text: &str,
        settle: bool,
    ) -> Result<Vec<String>, String> {
        let path = slot.abs_path(&self.root);
        let offset = u32::try_from(text.len()).unwrap_or(u32::MAX);
        let (bases, config, overlay, generation, watched) = self.host.with(|sessions| {
            let session = sessions.for_root(&self.root);
            (
                session.completion_bases(),
                session.database().config().clone(),
                session.buffer_overlay(),
                (session.config_generation(), session.schema_revision()),
                session.files_watched().then(|| self.root.clone()),
            )
        });
        let query = CompletionQuery {
            key: BaseKey {
                document: slot.buffer_key().to_owned(),
                root: None,
            },
            path,
            text: Arc::from(text),
            offset,
            snippets: false,
            call_arguments: CallArguments::None,
            trigger: None,
            overlay,
            config,
            generation,
            watched,
            usage: None,
        };
        let mut answer = compute_completion(&bases, &query)?;
        if settle {
            // A stale base starts a background refresh; wait briefly and re-query
            // so oracle comparisons see a fresh base matching a cold daemon.
            let initial_base = answer.base;
            for _ in 0..40 {
                let next = compute_completion(&bases, &query)?;
                let changed = next.base != initial_base;
                answer = next;
                if changed {
                    break;
                }
                thread::sleep(Duration::from_millis(5));
            }
        }
        let mut labels: Vec<String> = answer
            .list
            .map(|list| list.items.into_iter().map(|i| i.label).collect())
            .unwrap_or_default();
        labels.sort();
        Ok(labels)
    }

    fn outline(&mut self, slot: FileSlot) -> Result<String, String> {
        let result: ToolResult = call(
            &self.dispatch,
            &self.host,
            &mut self.client,
            method::TOOL,
            &json!({
                "tool": "outline",
                "path": slot.rel_path(),
            }),
        )?;
        Ok(result.text)
    }

    fn check_invariants(&self) -> Result<InvariantReport, String> {
        self.host
            .with(|sessions| sessions.for_root(&self.root).check_invariants())
    }
}

/// Apply one `SimOp` to both `world` and `daemon`.
fn apply_op(daemon: &mut SimDaemon, world: &mut SimWorld, op: &SimOp) -> Result<(), String> {
    let never_cancel = AtomicBool::new(false);
    match op {
        SimOp::OpenBuffer {
            slot,
            unsaved_variant,
        } => {
            let text = match unsaved_variant {
                Some(v) => slot.render(*v),
                None => world
                    .disk
                    .get(slot)
                    .cloned()
                    .unwrap_or_else(|| slot.render(0)),
            };
            world.buffers.insert(*slot, text.clone());
            daemon.set_buffer(*slot, text);
        }
        SimOp::EditBuffer { slot, variant } => {
            let text = slot.render(*variant);
            world.buffers.insert(*slot, text.clone());
            daemon.set_buffer(*slot, text);
        }
        SimOp::SaveBuffer { slot } => {
            if let Some(text) = world.buffers.get(slot).cloned() {
                let path = slot.abs_path(&world.root);
                let existed = world.disk.contains_key(slot);
                fs::write(&path, &text).map_err(|e| format!("save {}: {e}", path.display()))?;
                world.disk.insert(*slot, text);
                world.pending_watch.push(WatchEvent {
                    slot: *slot,
                    path,
                    kind: if existed {
                        WatchEventKind::Changed
                    } else {
                        WatchEventKind::Created
                    },
                });
            }
        }
        SimOp::CloseBuffer { slot } => {
            world.buffers.remove(slot);
            daemon.close_buffer(*slot);
        }
        SimOp::WriteDisk { slot, variant } => {
            let text = slot.render(*variant);
            let path = slot.abs_path(&world.root);
            let existed = world.disk.contains_key(slot);
            fs::write(&path, &text).map_err(|e| format!("write {}: {e}", path.display()))?;
            world.disk.insert(*slot, text);
            world.pending_watch.push(WatchEvent {
                slot: *slot,
                path,
                kind: if existed {
                    WatchEventKind::Changed
                } else {
                    WatchEventKind::Created
                },
            });
        }
        SimOp::DeleteDisk { slot } => {
            if world.disk.remove(slot).is_some() {
                let path = slot.abs_path(&world.root);
                let _ = fs::remove_file(&path);
                world.pending_watch.push(WatchEvent {
                    slot: *slot,
                    path,
                    kind: WatchEventKind::Deleted,
                });
            }
        }
        SimOp::RenameDisk { from, to } => {
            if let Some(text) = world.disk.remove(from) {
                let from_path = from.abs_path(&world.root);
                let to_path = to.abs_path(&world.root);
                fs::rename(&from_path, &to_path).map_err(|e| {
                    format!(
                        "rename {} -> {}: {e}",
                        from_path.display(),
                        to_path.display()
                    )
                })?;
                world.disk.insert(*to, text);
                world.pending_watch.push(WatchEvent {
                    slot: *from,
                    path: from_path,
                    kind: WatchEventKind::Deleted,
                });
                world.pending_watch.push(WatchEvent {
                    slot: *to,
                    path: to_path,
                    kind: WatchEventKind::Created,
                });
            }
        }
        SimOp::DeliverWatch { mode } => {
            let open_slots: Vec<FileSlot> = world.buffers.keys().copied().collect();
            let batch = take_watch_batch(&mut world.pending_watch, *mode);
            daemon.deliver_watch_events(&batch, &open_slots);
        }
        SimOp::ToggleFileWatch => {
            world.watching_files = !world.watching_files;
            daemon.set_watching_files(world.watching_files);
        }
        SimOp::QueryImpact { slot } => {
            if world.effective_text(*slot).is_some() {
                let _ = daemon.impact(*slot)?;
            }
        }
        SimOp::QuerySymbols { needle } => {
            let _ = daemon.symbols(needle)?;
        }
        SimOp::QueryReferences { slot } => {
            if world.effective_text(*slot).is_some() {
                match daemon.program_references(*slot, &never_cancel) {
                    Ok(_) | Err(ReferenceError::Modified) => {}
                    Err(other) => return Err(format!("references failed: {other:?}")),
                }
            }
        }
        SimOp::QueryIncomingCalls { slot } => {
            if world.effective_text(*slot).is_some() {
                match daemon.incoming_calls(*slot, &never_cancel) {
                    Ok(_) | Err(ReferenceError::Modified) => {}
                    Err(other) => return Err(format!("incoming calls failed: {other:?}")),
                }
            }
        }
        SimOp::QuerySubtypes { slot } => {
            if world.effective_text(*slot).is_some() {
                match daemon.subtypes(*slot, &never_cancel) {
                    Ok(_) | Err(ReferenceError::Modified) => {}
                    Err(other) => return Err(format!("subtypes failed: {other:?}")),
                }
            }
        }
        SimOp::QueryCompletion { slot } => {
            if let Some(text) = world.buffers.get(slot) {
                let _ = daemon.completion_labels(*slot, text, false)?;
            }
        }
        SimOp::QueryOutline { slot } => {
            if world.effective_text(*slot).is_some() && slot.is_in_root() {
                let _ = daemon.outline(*slot)?;
            }
        }
        SimOp::CancelInFlight { kind } => {
            exercise_cancellation(daemon, world, *kind)?;
        }
        SimOp::Reindex => {
            daemon.reindex()?;
        }
        SimOp::Restart { keep_buffers } => {
            // What the old daemon stores is whole before the new one reads it.
            oxabl_daemon::flush_index_store();
            world.pending_watch.clear();
            if !keep_buffers {
                world.buffers.clear();
            }
            *daemon = SimDaemon::start(&world.root, &world.ext_inc, world.watching_files);
            for (&slot, text) in &world.buffers {
                daemon.set_buffer(slot, text.clone());
            }
        }
    }
    Ok(())
}

fn take_watch_batch(pending: &mut Vec<WatchEvent>, mode: WatchDelivery) -> Vec<WatchEvent> {
    if pending.is_empty() {
        return Vec::new();
    }
    match mode {
        WatchDelivery::All => std::mem::take(pending),
        WatchDelivery::PartialFirst => vec![pending.remove(0)],
        WatchDelivery::Reversed => {
            let mut batch = std::mem::take(pending);
            batch.reverse();
            batch
        }
        WatchDelivery::Duplicated => {
            let mut batch = std::mem::take(pending);
            let copy = batch.clone();
            batch.extend(copy);
            batch
        }
    }
}

fn exercise_cancellation(
    daemon: &mut SimDaemon,
    world: &SimWorld,
    kind: CancelKind,
) -> Result<(), String> {
    match kind {
        CancelKind::PassEditRace => {
            // Put a brief hold marker on `alpha.p`, trigger a workspace pass on a
            // background thread, then race a buffer edit on the main thread to
            // displace/invalidate the pass and restore the original buffer state.
            let original_buffer = world.buffers.get(&FileSlot::AlphaP).cloned();
            let base_text = world
                .effective_text(FileSlot::AlphaP)
                .unwrap_or("MESSAGE 1.\n")
                .to_owned();
            let held_text = format!("/* OXABL-TEST-HOLD:daemon.pass-file@25 */\n{base_text}");
            daemon.set_buffer(FileSlot::AlphaP, held_text);
            let host = daemon.host.clone();
            let root = daemon.root.clone();
            let worker = thread::spawn(move || {
                let dispatch = default_dispatch();
                let mut client = ClientContext::default();
                let _: Value = call(
                    &dispatch,
                    &host,
                    &mut client,
                    method::HANDSHAKE,
                    &HandshakeRequest::new(ClientKind::Cli, root.to_string_lossy()),
                )
                .expect("worker handshake");
                let _: Sourced<ImpactResponse> = call(
                    &dispatch,
                    &host,
                    &mut client,
                    method::IMPACT,
                    &ImpactRequest {
                        subject: Subject::File {
                            path: FileSlot::AlphaP
                                .abs_path(&root)
                                .to_string_lossy()
                                .into_owned(),
                        },
                    },
                )
                .expect("worker impact");
            });
            thread::sleep(Duration::from_millis(8));
            match original_buffer {
                Some(text) => daemon.set_buffer(FileSlot::AlphaP, text),
                None => daemon.close_buffer(FileSlot::AlphaP),
            }
            worker
                .join()
                .map_err(|_| "background pass worker panicked during cancel race".to_owned())?;
        }
        CancelKind::CancelledReferences => {
            let cancelled = AtomicBool::new(true);
            match daemon.program_references(FileSlot::AlphaP, &cancelled) {
                Ok(_) | Err(ReferenceError::Cancelled) | Err(ReferenceError::Modified) => {}
                Err(other) => return Err(format!("cancelled references errored: {other:?}")),
            }
        }
        CancelKind::CancelledSubtypes => {
            let cancelled = AtomicBool::new(true);
            match daemon.subtypes(FileSlot::BaseCls, &cancelled) {
                Ok(_) | Err(ReferenceError::Cancelled) | Err(ReferenceError::Modified) => {}
                Err(other) => return Err(format!("cancelled subtypes errored: {other:?}")),
            }
        }
        CancelKind::SalsaWriteCancel => {
            // Take a snapshot on a worker thread while the main thread writes
            // to the database (flagging cancellation), then verify the database
            // stays healthy on the next read.
            let target = FileSlot::CallerP;
            let original = world.buffers.get(&target).cloned();
            let (snapshot, buffer, schema) = daemon.host.with(|sessions| {
                let session = sessions.for_root(&daemon.root);
                let text = world
                    .effective_text(target)
                    .unwrap_or("MESSAGE 1.\n")
                    .to_owned();
                let buffer = session.set_buffer(
                    target.buffer_key(),
                    text,
                    Some(target.abs_path(&daemon.root)),
                );
                (session.database().clone(), buffer, session.schema_handle())
            });
            let reader = thread::spawn(move || {
                let _ = compute_diagnostics(&snapshot, buffer, schema);
            });
            daemon.set_buffer(target, "MESSAGE \"cancel-probe\".\n".to_owned());
            reader
                .join()
                .map_err(|_| "salsa snapshot reader panicked during cancel".to_owned())?;
            match original {
                Some(text) => daemon.set_buffer(target, text),
                None => daemon.close_buffer(target),
            }
        }
    }
    Ok(())
}

/// Assert internal daemon invariants and `WatchScope` transitive include retention.
fn verify_step_invariants(
    daemon: &SimDaemon,
    world: &SimWorld,
    prev_generations: &mut (u64, u64, u32),
) -> Result<(), String> {
    let report = daemon.check_invariants()?;
    if report.workspace_pass_in_progress {
        return Err("workspace_progress slot remained occupied after step completed".to_owned());
    }
    if report.generations < *prev_generations {
        return Err(format!(
            "session generations moved backwards: {:?} -> {:?}",
            *prev_generations, report.generations
        ));
    }
    *prev_generations = report.generations;
    if report.kept_path_count > KEPT_PATH_BOUND {
        return Err(format!(
            "kept path table exceeded bound: {} > {KEPT_PATH_BOUND}",
            report.kept_path_count
        ));
    }
    if report.open_buffer_count != world.buffers.len() {
        return Err(format!(
            "daemon open_buffer_count ({}) != world.buffers.len() ({})",
            report.open_buffer_count,
            world.buffers.len()
        ));
    }
    verify_watch_scope_dependencies(daemon, world)?;
    Ok(())
}

fn verify_watch_scope_dependencies(daemon: &SimDaemon, world: &SimWorld) -> Result<(), String> {
    // When an include changed on disk but its watch event has not been delivered
    // yet, open buffers have not been retriggered to re-expand that include.
    if world.pending_watch.iter().any(|e| e.slot.is_include()) {
        return Ok(());
    }
    for &slot in world.buffers.keys() {
        let expected = world.expected_buffer_dependencies(slot);
        if expected.is_empty() {
            continue;
        }
        let (deps, index) = daemon.host.with(|sessions| {
            let session = sessions.for_root(&daemon.root);
            let buffer = session
                .buffer(slot.buffer_key())
                .expect("open buffer exists");
            let schema = session.schema_handle();
            let db = session.database();
            let _ = compute_diagnostics(db, buffer, schema);
            let deps = buffer_dependencies(db, buffer).unwrap_or_default();
            (deps, Arc::clone(&db.config().index))
        });
        let dep_set: BTreeSet<PathBuf> = deps
            .into_iter()
            .map(|p| oxabl_common::canonical_path(&p).unwrap_or(p))
            .collect();
        for expected_path in expected {
            let canonical_expected =
                oxabl_common::canonical_path(&expected_path).unwrap_or(expected_path);
            if !dep_set.contains(&canonical_expected) {
                return Err(format!(
                    "open buffer `{}` missed transitive include `{}` in buffer_dependencies (got {dep_set:?})",
                    slot.rel_path(),
                    canonical_expected.display()
                ));
            }
            let retained = world.watch_scope_retains(&canonical_expected, &|p| {
                index.has_read(p) || dep_set.contains(p)
            });
            if !retained {
                return Err(format!(
                    "WatchScope failed to retain transitive dependency `{}` of `{}`",
                    canonical_expected.display(),
                    slot.rel_path()
                ));
            }
        }
    }
    Ok(())
}

/// Flush any undelivered watcher events, then compare incremental daemon answers
/// against a brand-new cold daemon over the exact same workspace and open buffers.
fn verify_oracle_equivalence(daemon: &mut SimDaemon, world: &mut SimWorld) -> Result<(), String> {
    if !world.pending_watch.is_empty() {
        let open_slots: Vec<FileSlot> = world.buffers.keys().copied().collect();
        let batch = std::mem::take(&mut world.pending_watch);
        daemon.deliver_watch_events(&batch, &open_slots);
    }
    let inc_syms = daemon.symbols_after_an_edit()?;

    // A cold daemon neither starts from the store nor writes to it.
    let _paused = store::pause(&world.root);
    let mut cold = SimDaemon::start(&world.root, &world.ext_inc, true);
    for (&slot, text) in &world.buffers {
        cold.set_buffer(slot, text.clone());
    }

    let never_cancel = AtomicBool::new(false);

    // 1. Workspace symbols (catches phantom rows from deleted/renamed files).
    let cold_syms = cold.symbols("")?;
    if inc_syms != cold_syms {
        return Err(format!(
            "workspace symbols diverged from cold oracle:\n  incremental: {inc_syms:?}\n  cold:        {cold_syms:?}"
        ));
    }

    // 2. Impact graph for every existing file (procedures, classes, includes).
    for slot in world.existing_slots() {
        let inc_impact = daemon.impact(slot)?;
        let cold_impact = cold.impact(slot)?;
        if inc_impact != cold_impact {
            return Err(format!(
                "impact({}) diverged from cold oracle:\n  incremental: {inc_impact:?}\n  cold:        {cold_impact:?}",
                slot.rel_path()
            ));
        }
    }

    // 3. Program references for existing procedures.
    for slot in FileSlot::PROCEDURES {
        if world.effective_text(slot).is_none() {
            continue;
        }
        let inc_refs = daemon
            .program_references(slot, &never_cancel)
            .map_err(|e| format!("incremental references({}) failed: {e:?}", slot.rel_path()))?;
        let cold_refs = cold
            .program_references(slot, &never_cancel)
            .map_err(|e| format!("cold references({}) failed: {e:?}", slot.rel_path()))?;
        if inc_refs != cold_refs {
            return Err(format!(
                "program_references({}) diverged:\n  incremental: {inc_refs:?}\n  cold:        {cold_refs:?}",
                slot.rel_path()
            ));
        }
    }

    // 4. Subtype hierarchy for Base and SubA.
    for slot in [FileSlot::BaseCls, FileSlot::SubACls] {
        let inc_subs = daemon
            .subtypes(slot, &never_cancel)
            .map_err(|e| format!("incremental subtypes({}) failed: {e:?}", slot.rel_path()))?;
        let cold_subs = cold
            .subtypes(slot, &never_cancel)
            .map_err(|e| format!("cold subtypes({}) failed: {e:?}", slot.rel_path()))?;
        if inc_subs != cold_subs {
            return Err(format!(
                "subtypes({}) diverged:\n  incremental: {inc_subs:?}\n  cold:        {cold_subs:?}",
                slot.rel_path()
            ));
        }
    }

    // 5. Outline and completion on open non-include buffers.
    let open_buffers: Vec<(FileSlot, String)> = world
        .buffers
        .iter()
        .filter(|(slot, _)| !slot.is_include() && slot.is_in_root())
        .map(|(&slot, text)| (slot, text.clone()))
        .collect();
    for (slot, text) in open_buffers {
        let inc_outline = daemon.outline(slot)?;
        let cold_outline = cold.outline(slot)?;
        if inc_outline != cold_outline {
            return Err(format!(
                "outline({}) diverged:\n  incremental: {inc_outline}\n  cold:        {cold_outline}",
                slot.rel_path()
            ));
        }
        let inc_comp = daemon.completion_labels(slot, &text, true)?;
        let cold_comp = cold.completion_labels(slot, &text, false)?;
        if inc_comp != cold_comp {
            return Err(format!(
                "completion({}) diverged:\n  incremental: {inc_comp:?}\n  cold:        {cold_comp:?}",
                slot.rel_path()
            ));
        }
    }

    // 6. Find references of a built-in type name: the search reads the built-in facts of the
    // kept files through the index that it builds from them.
    for (slot, needle) in BUILT_IN_PROBES {
        let Some(offset) = world
            .effective_text(slot)
            .and_then(|text| text.find(needle))
            .and_then(|at| u32::try_from(at).ok())
        else {
            continue;
        };
        let inc_refs = daemon.references_at(slot, offset, &never_cancel);
        let cold_refs = cold.references_at(slot, offset, &never_cancel);
        if format!("{inc_refs:?}") != format!("{cold_refs:?}") {
            return Err(format!(
                "references of `{needle}` in {} diverged:\n  incremental: {inc_refs:?}\n  cold:        {cold_refs:?}",
                slot.rel_path()
            ));
        }
    }

    // 7. The built-in uses that the workspace pass keeps for each file (the cold daemon ran its
    // pass for the queries above). Both daemons share the code that makes a fact, so the files
    // that keep one are also compared with the files whose text names a built-in type.
    let inc_facts = sorted_facts(daemon.check_invariants()?.builtin_facts);
    let cold_facts = sorted_facts(cold.check_invariants()?.builtin_facts);
    if inc_facts != cold_facts {
        return Err(format!(
            "built-in facts of the kept files diverged from cold oracle:\n  incremental: {inc_facts:?}\n  cold:        {cold_facts:?}"
        ));
    }
    let keeping: BTreeSet<PathBuf> = inc_facts.iter().map(|fact| fact.file.clone()).collect();
    let expected: BTreeSet<PathBuf> = world
        .expected_built_in_users()
        .into_iter()
        .map(|slot| slot.abs_path(&world.root))
        .collect();
    if keeping != expected {
        return Err(format!(
            "the files that keep a built-in fact are not the files that name a built-in type:\n  keep:     {keeping:?}\n  expected: {expected:?}"
        ));
    }

    // Re-check invariants after the full query battery.
    let report = daemon.check_invariants()?;
    if report.workspace_pass_in_progress {
        return Err("workspace_progress slot remained occupied after oracle check".to_owned());
    }
    Ok(())
}

fn sorted_facts(mut facts: Vec<BuiltinFact>) -> Vec<BuiltinFact> {
    facts.sort_by(|a, b| a.file.cmp(&b.file));
    facts
}

struct Failure {
    step: usize,
    reason: String,
    ops: Vec<SimOp>,
}

fn replay_ops(ops: &[SimOp], check_oracle_every: usize) -> Result<(), (usize, String)> {
    let dir = tempfile::tempdir().expect("create dst tempdir");
    let base = oxabl_common::canonical_path(dir.path()).expect("canonicalize tempdir");
    let mut world = SimWorld::initialize(&base);
    store::keep(&world.root);
    let mut daemon = SimDaemon::start(&world.root, &world.ext_inc, world.watching_files);
    let mut prev_generations = (0, 0, 0);

    for (idx, op) in ops.iter().enumerate() {
        apply_op(&mut daemon, &mut world, op).map_err(|e| (idx, e))?;
        // A new daemon counts its generations again.
        if matches!(op, SimOp::Restart { .. }) {
            prev_generations = (0, 0, 0);
        }
        verify_step_invariants(&daemon, &world, &mut prev_generations).map_err(|e| (idx, e))?;
        if (idx + 1) % check_oracle_every == 0 || matches!(op, SimOp::Restart { .. }) {
            verify_oracle_equivalence(&mut daemon, &mut world).map_err(|e| (idx, e))?;
        }
    }
    verify_oracle_equivalence(&mut daemon, &mut world).map_err(|e| (ops.len(), e))?;
    Ok(())
}

fn run_seed(seed: u64, steps: usize) -> Result<(), Failure> {
    let dir = tempfile::tempdir().expect("create dst tempdir");
    let base = oxabl_common::canonical_path(dir.path()).expect("canonicalize tempdir");
    let mut world = SimWorld::initialize(&base);
    store::keep(&world.root);
    let mut daemon = SimDaemon::start(&world.root, &world.ext_inc, world.watching_files);
    let mut rng = SimRng::new(seed);
    let mut history = Vec::with_capacity(steps);
    let mut prev_generations = (0, 0, 0);

    for step in 0..steps {
        let op = generate_op(&mut rng, &world);
        history.push(op.clone());
        if let Err(reason) = apply_op(&mut daemon, &mut world, &op) {
            return Err(Failure {
                step,
                reason,
                ops: history,
            });
        }
        // A new daemon counts its generations again.
        if matches!(op, SimOp::Restart { .. }) {
            prev_generations = (0, 0, 0);
        }
        if let Err(reason) = verify_step_invariants(&daemon, &world, &mut prev_generations) {
            return Err(Failure {
                step,
                reason,
                ops: history,
            });
        }
        if ((step + 1) % ORACLE_INTERVAL == 0 || matches!(op, SimOp::Restart { .. }))
            && let Err(reason) = verify_oracle_equivalence(&mut daemon, &mut world)
        {
            return Err(Failure {
                step,
                reason,
                ops: history,
            });
        }
    }
    if let Err(reason) = verify_oracle_equivalence(&mut daemon, &mut world) {
        return Err(Failure {
            step: steps,
            reason,
            ops: history,
        });
    }
    Ok(())
}

/// Greedy 1-minimal shrinker that removes unnecessary operations while keeping
/// the failure reproducible.
fn shrink_ops(failing: &[SimOp]) -> Vec<SimOp> {
    let mut current = failing.to_vec();
    for _ in 0..3 {
        let mut improved = false;
        let mut idx = 0;
        while idx < current.len() {
            let mut candidate = current.clone();
            candidate.remove(idx);
            if replay_ops(&candidate, ORACLE_INTERVAL).is_err() {
                current = candidate;
                improved = true;
            } else {
                idx += 1;
            }
        }
        if !improved {
            break;
        }
    }
    current
}

fn format_ops(ops: &[SimOp]) -> String {
    ops.iter()
        .enumerate()
        .map(|(i, op)| format!("  {i:03}: {op:?}"))
        .collect::<Vec<_>>()
        .join("\n")
}

fn env_u64(name: &str) -> Option<u64> {
    std::env::var(name).ok().and_then(|v| {
        if let Some(hex) = v.strip_prefix("0x").or_else(|| v.strip_prefix("0X")) {
            u64::from_str_radix(hex, 16).ok()
        } else {
            v.parse().ok()
        }
    })
}

fn env_usize(name: &str, default: usize) -> usize {
    std::env::var(name)
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(default)
}

#[test]
fn seeded_daemon_simulation() {
    let steps = env_usize("OXABL_DST_STEPS", DEFAULT_STEPS);
    let shrink = std::env::var("OXABL_DST_SHRINK").is_ok_and(|v| v == "1" || v == "true");
    let seeds: Vec<u64> = if let Some(single) = env_u64("OXABL_DST_SEED") {
        vec![single]
    } else {
        let base = env_u64("OXABL_DST_SEED_BASE").unwrap_or(DEFAULT_SEED_BASE);
        let count = env_usize("OXABL_DST_SEEDS", DEFAULT_SEEDS);
        (0..count)
            .map(|offset| base.wrapping_add(u64::try_from(offset).expect("offset fits u64")))
            .collect()
    };

    let many = seeds.len() > 1;
    for seed in seeds {
        if let Err(failure) = run_seed(seed, steps) {
            let mut report = format!(
                "DST FAILURE on seed={seed} (0x{seed:016x}) at step {}:\n{}\n\n\
                 Replay command:\n  OXABL_DST_SEED={seed} OXABL_DST_STEPS={steps} \
                 cargo test -p oxabl_daemon --test integration dst::seeded_daemon_simulation -- --nocapture\n\n\
                 Operation trace ({} ops):\n{}",
                failure.step,
                failure.reason,
                failure.ops.len(),
                format_ops(&failure.ops)
            );
            if shrink {
                let shrunk = shrink_ops(&failure.ops);
                report.push_str(&format!(
                    "\n\nShrunk trace ({} ops):\n{}",
                    shrunk.len(),
                    format_ops(&shrunk)
                ));
            }
            panic!("{report}");
        }
    }
    assert!(
        !many || store::loads() > 0,
        "no restarted daemon read the store"
    );
}

#[test]
fn cancellation_leaves_no_partial_state() {
    let ops = vec![
        SimOp::OpenBuffer {
            slot: FileSlot::AlphaP,
            unsaved_variant: Some(1),
        },
        SimOp::OpenBuffer {
            slot: FileSlot::CallerP,
            unsaved_variant: Some(2),
        },
        SimOp::QueryImpact {
            slot: FileSlot::AlphaP,
        },
        SimOp::CancelInFlight {
            kind: CancelKind::PassEditRace,
        },
        SimOp::CancelInFlight {
            kind: CancelKind::CancelledReferences,
        },
        SimOp::CancelInFlight {
            kind: CancelKind::CancelledSubtypes,
        },
        SimOp::CancelInFlight {
            kind: CancelKind::SalsaWriteCancel,
        },
        SimOp::EditBuffer {
            slot: FileSlot::AlphaP,
            variant: 2,
        },
        SimOp::QuerySubtypes {
            slot: FileSlot::BaseCls,
        },
    ];
    if let Err((step, reason)) = replay_ops(&ops, 4) {
        panic!("cancellation replay failed at step {step}: {reason}");
    }
}

/// The names of the files that keep a built-in fact, sorted.
fn files_with_built_in_facts(daemon: &SimDaemon) -> Result<Vec<String>, String> {
    let mut names: Vec<String> = daemon
        .check_invariants()?
        .builtin_facts
        .iter()
        .map(|fact| {
            let name = fact.file.file_name().unwrap_or_default();
            name.to_string_lossy().into_owned()
        })
        .collect();
    names.sort();
    Ok(names)
}

/// The built-in uses of a file come from its own text and from the include files that it
/// expands, and they follow an edit of either. The seeds above reach the same state at random;
/// this test names it, so that a fact that stays after its use is gone fails here.
#[test]
fn built_in_facts_follow_the_edits_of_a_file_and_of_its_include() {
    let dir = tempfile::tempdir().expect("create dst tempdir");
    let base = oxabl_common::canonical_path(dir.path()).expect("canonicalize tempdir");
    let mut world = SimWorld::initialize(&base);
    let mut daemon = SimDaemon::start(&world.root, &world.ext_inc, world.watching_files);
    let steps = |daemon: &mut SimDaemon, world: &mut SimWorld, ops: &[SimOp]| {
        for op in ops {
            apply_op(daemon, world, op).expect("the operation applies");
        }
    };

    // `alpha.p` and `SubA.cls` name a built-in type, and `caller.p` reaches one through the
    // include `common.i`.
    steps(
        &mut daemon,
        &mut world,
        &[SimOp::QuerySymbols { needle: "" }],
    );
    assert_eq!(
        files_with_built_in_facts(&daemon).unwrap(),
        ["SubA.cls", "alpha.p", "caller.p"]
    );
    // The search for the type name that the include writes finds it in the file that holds it
    // and in the root that expands it.
    let at = world
        .effective_text(FileSlot::CommonI)
        .and_then(|text| text.find("ProError"))
        .and_then(|at| u32::try_from(at).ok())
        .expect("common.i names a built-in type");
    let places = daemon
        .references_at(FileSlot::CommonI, at, &AtomicBool::new(false))
        .expect("the references search answers");
    assert!(
        places.iter().any(|(file, _, _)| file == "common.i"),
        "the type name in the include is a reference: {places:?}"
    );
    verify_oracle_equivalence(&mut daemon, &mut world).unwrap();

    // The include drops its use: the includer loses its fact, and the files that name a type
    // themselves keep theirs.
    steps(
        &mut daemon,
        &mut world,
        &[
            SimOp::WriteDisk {
                slot: FileSlot::CommonI,
                variant: 2,
            },
            SimOp::DeliverWatch {
                mode: WatchDelivery::All,
            },
            SimOp::QuerySymbols { needle: "" },
        ],
    );
    // A changed file starts no pass: the next edit does.
    daemon.symbols_after_an_edit().unwrap();
    assert_eq!(
        files_with_built_in_facts(&daemon).unwrap(),
        ["SubA.cls", "alpha.p"]
    );
    verify_oracle_equivalence(&mut daemon, &mut world).unwrap();

    // A file drops its own use, and another gets one.
    steps(
        &mut daemon,
        &mut world,
        &[
            SimOp::WriteDisk {
                slot: FileSlot::AlphaP,
                variant: 3,
            },
            SimOp::WriteDisk {
                slot: FileSlot::CommonI,
                variant: 0,
            },
            SimOp::DeliverWatch {
                mode: WatchDelivery::All,
            },
            SimOp::QuerySymbols { needle: "" },
        ],
    );
    // A changed file starts no pass: the next edit does.
    daemon.symbols_after_an_edit().unwrap();
    assert_eq!(
        files_with_built_in_facts(&daemon).unwrap(),
        ["SubA.cls", "caller.p"]
    );
    verify_oracle_equivalence(&mut daemon, &mut world).unwrap();
}

#[test]
fn rng_is_deterministic_across_runs() {
    let mut a = SimRng::new(DEFAULT_SEED_BASE);
    let mut b = SimRng::new(DEFAULT_SEED_BASE);
    let seq_a: Vec<u64> = (0..8).map(|_| a.next_u64()).collect();
    let seq_b: Vec<u64> = (0..8).map(|_| b.next_u64()).collect();
    assert_eq!(seq_a, seq_b);
    assert_ne!(seq_a[0], seq_a[1]);
}
