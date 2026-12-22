//! `oxabl/relations`: the relations between the tables of the schema, with the
//! evidence of each (`docs/design/schema-usage.md`, "Relations").
//!
//! The relations are made from the join rows of the stored workspace pass and
//! the schema, once for each pass and each state of `oxabl-relations.toml`:
//! the slot of the pass keeps them with the stamp of the file, and a request
//! that finds the file changed makes them again with no new pass.

use std::path::Path;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, PoisonError, TryLockError};

use oxabl_daemon_protocol::{
    RelationEvidence, RelationPair, RelationRow, RelationsRequest, RelationsResponse, Sourced,
    method,
};
use oxabl_pipeline::relations::{Evidence, Relation, Relations, read_overrides};
use oxabl_pipeline::usage::UsageIndex;
use oxabl_pipeline::usage::resolve_table_name;
use oxabl_workspace::{RELATIONS_FILE, RealFileSystem};

use crate::dispatch::{Dispatch, MethodError};
use crate::session::{FileStamp, SessionHost, WorkspaceSnapshot};
use crate::usage::{Prepared, WAIT_POLL, clamp_u32, hold_for_tests, place, prepare};

/// Relations an answer holds at most.
const MAX_ROWS: usize = 5_000;

/// The relations of one workspace pass, made on first use and made again when
/// the overrides file changes.
#[derive(Default)]
pub struct RelationsSlot {
    cached: Mutex<Option<Cached>>,
    /// Held by the thread that makes the relations, so that two threads do not
    /// make them twice. A reader of `cached` never takes it: the build does
    /// not hold `cached`.
    building: Mutex<()>,
}

struct Cached {
    stamp: FileStamp,
    relations: Arc<Relations>,
}

impl RelationsSlot {
    /// The relations that were made for the pass, and whether the overrides
    /// file is still as it was when they were made. Never makes them and never
    /// waits for a thread that does.
    pub(crate) fn built(&self) -> Option<(Arc<Relations>, bool)> {
        let cached = self.cached.lock().unwrap_or_else(PoisonError::into_inner);
        let held = cached.as_ref()?;
        Some((Arc::clone(&held.relations), !held.stamp.differs()))
    }

    /// Whether a thread makes the relations now. For a test.
    pub(crate) fn is_building(&self) -> bool {
        matches!(self.building.try_lock(), Err(TryLockError::WouldBlock))
    }

    /// The relations of `index` under the overrides file as it is now, made on
    /// the calling thread when they are not built. The stamp is taken before the
    /// file is read, so an edit that lands during the build is seen by the next
    /// call. For a request that answers with them and for the job that makes
    /// them in the background; the thread of a completion never calls it.
    ///
    /// A thread that waits for another one's build looks at `cancel` while it
    /// waits and gives `None` when it is set, so a cancelled request does not
    /// wait for the whole build. The thread that builds does not stop: the
    /// build is bounded.
    pub(crate) fn get(
        &self,
        workspace: &WorkspaceSnapshot,
        index: &UsageIndex,
        cancel: &AtomicBool,
    ) -> Option<Arc<Relations>> {
        if let Some((relations, true)) = self.built() {
            return Some(relations);
        }
        let _building = loop {
            if cancel.load(Ordering::Relaxed) {
                return None;
            }
            match self.building.try_lock() {
                Ok(held) => break held,
                Err(TryLockError::Poisoned(poisoned)) => break poisoned.into_inner(),
                Err(TryLockError::WouldBlock) => std::thread::sleep(WAIT_POLL),
            }
        };
        // Another thread may have made them while this one waited.
        if let Some((relations, true)) = self.built() {
            return Some(relations);
        }
        let dir = overrides_dir(workspace);
        let stamp = FileStamp::capture(dir.join(RELATIONS_FILE));
        hold_build_for_tests(&dir);
        let (overrides, warnings) = read_overrides(&RealFileSystem, &dir);
        let relations = Arc::new(
            Relations::infer(&workspace.config.schema, index.join_evidence(), &overrides)
                .with_warnings(warnings),
        );
        *self.cached.lock().unwrap_or_else(PoisonError::into_inner) = Some(Cached {
            stamp,
            relations: Arc::clone(&relations),
        });
        Some(relations)
    }
}

/// Test builds only: the build of the relations of a pass waits here when the
/// text of `oxabl-relations.toml` or the path of its directory carries
/// `OXABL-TEST-HOLD:daemon.relations@<ms>`.
fn hold_build_for_tests(dir: &Path) {
    hold_at_site("daemon.relations", dir);
}

/// Test builds only: the background job of a pass waits here, before it looks
/// at the pass, on `OXABL-TEST-HOLD:daemon.usage-job@<ms>` in the same places.
pub(crate) fn hold_job_for_tests(workspace: &WorkspaceSnapshot) {
    hold_at_site("daemon.usage-job", &overrides_dir(workspace));
}

/// Test builds only: the build of the usage index of a pass waits here, in the
/// thread that makes it, on `OXABL-TEST-HOLD:daemon.usage-index@<ms>` in the
/// same places.
///
/// The hold writes `oxabl-test: usage index build held` to stderr when it
/// begins, so a test acts while the build is sure to be on.
pub(crate) fn hold_index_for_tests(workspace: &WorkspaceSnapshot) {
    let held = || crate::stderr::log("oxabl-test: usage index build held");
    hold_at_site_with("daemon.usage-index", &overrides_dir(workspace), held);
}

fn hold_at_site(site: &str, dir: &Path) {
    hold_at_site_with(site, dir, || {});
}

fn hold_at_site_with(site: &str, dir: &Path, started: impl Fn()) {
    if !oxabl_common::INJECTION_ENABLED {
        return;
    }
    oxabl_common::hold_if_injected_with(site, &dir.to_string_lossy(), &started);
    if let Ok(text) = std::fs::read_to_string(dir.join(RELATIONS_FILE)) {
        oxabl_common::hold_if_injected_with(site, &text, &started);
    }
}

/// The directory of `oxabl.toml`, where the overrides file is.
pub(crate) fn overrides_dir(workspace: &WorkspaceSnapshot) -> std::path::PathBuf {
    workspace
        .config_stamps
        .config_root
        .clone()
        .unwrap_or_else(|| workspace.root.clone())
}

/// A session that completion asks for the relations of: the host, which it
/// reads the last workspace pass from, and the root of the session.
#[derive(Clone)]
pub struct UsageSource {
    pub host: SessionHost,
    pub root: std::path::PathBuf,
}

/// The relations that name matches alone give, for a session with no usage:
/// kept for one schema revision and one state of the overrides file.
#[derive(Default)]
pub struct NameRelationsSlot {
    cached: Mutex<Option<NameCached>>,
}

struct NameCached {
    revision: u32,
    stamp: FileStamp,
    relations: Arc<Relations>,
}

impl NameRelationsSlot {
    /// The name matches for `revision` and the overrides file as it is now.
    /// They are made outside the lock and then kept, so a thread that finds
    /// the slot never waits for another one to make them; two threads that
    /// find it empty at once both make them, and the later one is kept.
    fn get(&self, schema: &oxabl_schema::Schema, revision: u32, dir: &Path) -> Arc<Relations> {
        {
            let cached = self.cached.lock().unwrap_or_else(PoisonError::into_inner);
            if let Some(held) = cached.as_ref()
                && held.revision == revision
                && !held.stamp.differs()
            {
                return Arc::clone(&held.relations);
            }
        }
        let stamp = FileStamp::capture(dir.join(RELATIONS_FILE));
        let (overrides, warnings) = read_overrides(&RealFileSystem, dir);
        let relations = Arc::new(
            Relations::infer(schema, std::iter::empty(), &overrides).with_warnings(warnings),
        );
        *self.cached.lock().unwrap_or_else(PoisonError::into_inner) = Some(NameCached {
            revision,
            stamp,
            relations: Arc::clone(&relations),
        });
        relations
    }
}

/// The relations a completion request reads: those of the last workspace pass
/// when a background job has made them, else the name matches of the schema
/// (and the previous relations of the pass while the overrides file is read
/// again). It asks the session to keep usage for the next pass, starts the job
/// when the pass has usage and no job has run, and never builds the usage
/// index or the relations of a pass and never waits for a pass or a job.
pub(crate) fn for_completion(
    source: &UsageSource,
    names: &NameRelationsSlot,
    config: &oxabl_pipeline::PipelineConfig,
    revision: u32,
) -> Option<Arc<Relations>> {
    if !config.schema_loaded {
        return None;
    }
    source
        .host
        .with(|sessions| sessions.for_root(&source.root).want_usage());
    match crate::usage::latest_relations(&source.host, &source.root) {
        Some((relations, true)) => return Some(relations),
        Some((relations, false)) => {
            crate::usage::start_job(&source.host, &source.root);
            return Some(relations);
        }
        None => crate::usage::start_job(&source.host, &source.root),
    }
    let dir = oxabl_pipeline::ConfigInputs::discover_root(&source.root)
        .unwrap_or_else(|| source.root.clone());
    Some(names.get(&config.schema, revision, &dir))
}

/// Register `oxabl/relations` on `dispatch`.
pub fn register_relations(dispatch: &mut Dispatch) {
    dispatch.register(method::RELATIONS, |host, context, params| {
        let request: RelationsRequest =
            serde_json::from_value(params).map_err(MethodError::invalid_params)?;
        let root = context.workspace_root()?.to_path_buf();
        match answer_relations(host, &root, &request, &AtomicBool::new(false))? {
            Some(answer) => serde_json::to_value(answer).map_err(MethodError::internal),
            // A socket client cannot cancel, so this does not happen.
            None => Ok(serde_json::Value::Null),
        }
    });
}

/// The answer to `oxabl/relations`. `None` when `cancel` stopped the wait for
/// the pass.
pub fn answer_relations(
    host: &SessionHost,
    root: &Path,
    request: &RelationsRequest,
    cancel: &AtomicBool,
) -> Result<Option<Sourced<RelationsResponse>>, MethodError> {
    hold_for_tests(root, request);
    let ready = match prepare(host, root, cancel)? {
        Prepared::Stopped => return Ok(None),
        Prepared::Unavailable(reason) => return Ok(Some(Sourced::unavailable(reason))),
        Prepared::Ready(ready) => *ready,
    };
    let Some(relations) =
        ready
            .workspace
            .usage
            .relations()
            .get(&ready.workspace, &ready.index, cancel)
    else {
        return Ok(None);
    };
    let mut response = RelationsResponse {
        schema: ready.schema.clone(),
        freshness: ready.freshness.clone(),
        provenance: ready.provenance.clone(),
        table: None,
        relations: Vec::new(),
        total: 0,
        truncated: relations.truncated(),
        warnings: relations.warnings().to_vec(),
    };
    let schema = &ready.workspace.config.schema;
    let rows: Vec<&Relation> = match &request.table {
        None => relations.all().iter().collect(),
        Some(name) => {
            let found = resolve_table_name(schema, None, name);
            let Some(table) = found.and_then(|id| schema.get_by_id(id)) else {
                return Ok(Some(Sourced::Available { value: response }));
            };
            response.table = Some(table.display_name.clone());
            relations.of_table(&table.display_name).collect()
        }
    };
    response.total = clamp_u32(rows.len());
    response.truncated |= rows.len() > MAX_ROWS;
    response.relations = rows.into_iter().take(MAX_ROWS).map(row).collect();
    Ok(Some(Sourced::Available { value: response }))
}

fn row(relation: &Relation) -> RelationRow {
    RelationRow {
        from: relation.from.clone(),
        to: relation.to.clone(),
        pairs: relation
            .pairs
            .iter()
            .map(|(from, to)| RelationPair {
                from: from.clone(),
                to: to.clone(),
            })
            .collect(),
        key: relation.key.clone(),
        confidence: relation.confidence,
        state: relation.state.as_str().to_string(),
        evidence: relation.evidence.iter().map(evidence).collect(),
        evidence_count: relation.evidence_count,
    }
}

fn evidence(found: &Evidence) -> RelationEvidence {
    let placed = found.place();
    RelationEvidence {
        kind: found.as_str().to_string(),
        weight: found.weight(),
        root: placed.map(|at| at.root.clone()),
        place: placed.map(|at| place(at.place.clone())),
    }
}
