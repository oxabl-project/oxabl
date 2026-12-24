use std::collections::HashSet;
use std::path::PathBuf;

use oxabl_pipeline::{ConfigOverrides, configured_schema_files, resolve_from_config_deferred};
use oxabl_workspace::{CachedFileSystem, ObservingFileSystem, StatedEnvironment};
use rustc_hash::{FxHashMap, FxHashSet};

use super::RefreshError;
use super::assemble::{Parts, assemble};
use super::binary::executable_hash;
use super::cutoff::Cutoff;
use super::files::{Current, Files, Job};
use super::identity::analysis_identity;
use super::intern::Interner;
use super::listing::Listings;
use super::outcome::{Delta, Observed, Outcome};
use super::probe::now_ns;
use super::settle::{Analyses, Settle};
use super::snapshot::SnapshotFs;
use super::walk::walk_units;
use crate::config::BuildWorkspace;
use crate::paths::PathMap;
use crate::store::{Analysis, FileRow, Loaded, Reading, StoreError, tracked};
use oxabl_pipeline::tokens::TokenKey;

/// What a caller needs from a refresh besides the store changes.
#[derive(Debug, Clone, Copy, Default)]
pub struct Request {
    /// Load the graph even when nothing changed.
    pub need_graph: bool,
    /// Load the graph and the analyses, and report the content of every
    /// tracked path: what the compile keys are made from.
    pub need_keys: bool,
}

/// Bring the graph up to date with the working tree. `reading` is the store
/// snapshot to start from; `None` starts from nothing. Nothing is written: the
/// outcome holds the changes for the caller to commit.
pub fn run(
    workspace: &BuildWorkspace,
    reading: Option<&Reading<'_>>,
    request: Request,
) -> Result<Outcome, RefreshError> {
    let settings = &workspace.settings;
    let config = &workspace.config;
    let observed_ns = now_ns();
    let paths = PathMap::new(&settings.root, settings.dlc.as_deref());
    // The build already resolved `OXABL_DLC_SOURCES` into its settings; the
    // analysis uses the same directory.
    let overrides = ConfigOverrides {
        dlc_sources: settings.dlc.clone(),
        ..ConfigOverrides::from_environment()
    };
    let (mut pipeline, config_warnings) =
        resolve_from_config_deferred(config, &settings.root, &overrides);
    // A build keys a unit only after the worker reported the same OPSYS,
    // WINDOW-SYSTEM, BATCH-MODE and PROCESS-ARCHITECTURE as the configuration
    // (`key::predefined`), also where a key keeps its default. So a branch that
    // reads one of them is decided.
    pipeline.preprocessor.stated = StatedEnvironment {
        opsys: true,
        window_system: true,
        batch_mode: true,
        process_architecture: true,
    };
    let (schema_files, schema_warnings) =
        configured_schema_files(config, &settings.root, &overrides);
    let mut warnings: Vec<String> = config_warnings
        .iter()
        .chain(&schema_warnings)
        .map(ToString::to_string)
        .collect();
    // The walk needs the configuration only, so it runs while the store loads.
    let (loaded, units) = std::thread::scope(|scope| {
        let walk = scope.spawn(|| walk_units(settings, &paths, &pipeline.root_extensions));
        let loaded = match reading {
            Some(reading) => reading.load(),
            None => Ok(Loaded::empty()),
        };
        let units = walk
            .join()
            .unwrap_or_else(|panic| std::panic::resume_unwind(panic));
        (loaded, units)
    });
    let loaded = loaded?;
    let generation = loaded.generation + 1;
    let (binary, binary_row) = executable_hash(loaded.binary.as_ref(), observed_ns);
    let layout = &pipeline.schema_layout;
    let identity = analysis_identity(&binary, config, settings, &schema_files, layout);
    let identity_changed = loaded.identity != Some(identity);

    let interner = Interner::from_names(loaded.paths);
    let mut old_rows: FxHashMap<u32, FileRow> = loaded.files.into_iter().collect();
    let old_units: FxHashSet<u32> = old_rows
        .iter()
        .filter(|(_, row)| row.tracked_by & tracked::UNIT != 0)
        .map(|(id, _)| *id)
        .collect();

    let units = units?;
    let unit_ids: Vec<u32> = units
        .iter()
        .map(|u| interner.intern(&u.canonical))
        .collect();
    let unit_set: FxHashSet<u32> = unit_ids.iter().copied().collect();
    let mut removed_units: Vec<u32> = old_units.difference(&unit_set).copied().collect();
    removed_units.sort_unstable();
    let new_units: FxHashSet<u32> = unit_set.difference(&old_units).copied().collect();

    let mut observed: FxHashMap<u32, Observed> = FxHashMap::default();
    let mut observed_deleted = Vec::new();
    for (unit, closure) in loaded.observed {
        if !unit_set.contains(&unit) {
            observed_deleted.push(unit);
            continue;
        }
        let ids = |names: &[String]| names.iter().map(|name| interner.intern(name)).collect();
        observed.insert(
            unit,
            Observed {
                files: ids(&closure.files),
                absent: ids(&closure.absent),
                classes: ids(&closure.classes),
            },
        );
    }
    let untracked: FxHashSet<u32> = observed
        .values()
        .flat_map(|closure| {
            closure
                .files
                .iter()
                .chain(&closure.absent)
                .chain(&closure.classes)
        })
        .copied()
        .filter(|id| !unit_set.contains(id) && !old_rows.contains_key(id))
        .collect();

    let words = StoredWords::read(reading, identity_changed, request.need_keys)?;
    let snapshot = SnapshotFs::new(pipeline.decoding, TokenKey::new(&identity), words.hashes);
    let others: Vec<(u32, PathBuf)> = old_rows
        .keys()
        .chain(&untracked)
        .filter(|id| !unit_set.contains(id))
        .map(|id| {
            let name = interner.name_of(*id).unwrap_or_default();
            (*id, paths.absolute(&name))
        })
        .collect();
    let jobs: Vec<Job<'_>> = unit_ids
        .iter()
        .zip(&units)
        .map(|(id, unit)| Job {
            id: *id,
            path: &unit.path,
            stat: Some(unit.probe),
        })
        .chain(others.iter().map(|(id, path)| Job {
            id: *id,
            path,
            stat: None,
        }))
        .collect();
    let mut files = Files::new(observed_ns, generation);
    // A request for the graph or the keys reads every analysis, so they are
    // read while the files are probed.
    let early = std::thread::scope(|scope| {
        let probing = scope.spawn(|| files.probe_all(jobs, &mut old_rows, &snapshot));
        let early = (request.need_graph || request.need_keys).then(|| read_analyses(reading));
        if let Err(panic) = probing.join() {
            std::panic::resume_unwind(panic);
        }
        early
    });
    let orphan_rows: Vec<u32> = old_rows.keys().copied().collect();

    let mut listings = Listings::check(
        loaded.listings,
        |id| paths.absolute(&interner.name_of(id).unwrap_or_default()),
        observed_ns,
        generation,
    );

    let analysed: FxHashSet<u32> = loaded.analysis_heads.iter().map(|(id, _, _)| *id).collect();
    let units_lack_analysis = unit_ids.iter().any(|id| !analysed.contains(id));
    let unchanged = files.changed.is_empty()
        && listings.changed.is_empty()
        && !identity_changed
        && removed_units.is_empty()
        && !units_lack_analysis;
    let skipped = unchanged && !request.need_graph && !request.need_keys;

    // One read of each include for a round of analyses; [`Settle::run`] drops
    // the kept texts before it analyses again.
    let fs = ObservingFileSystem::new(CachedFileSystem::new(snapshot));
    let mut analyses = Analyses::default();
    if !skipped {
        let old = early.unwrap_or_else(|| read_analyses(reading))?;
        let cutoff = Cutoff::new(&files, &interner, &pipeline.preprocessor);
        let affected: FxHashSet<u32> = files
            .changed
            .iter()
            .chain(&listings.changed)
            .copied()
            .filter(|id| !cutoff.token_equal.contains(id))
            .collect();
        let stale: Vec<u32> = old
            .iter()
            .filter(|(id, analysis)| {
                identity_changed
                    || !matches!(
                        files.get(**id).map(|t| t.current),
                        Some(Current::Present { hash, .. }) if hash == analysis.content_hash
                    )
                    || analysis
                        .observations
                        .iter()
                        .any(|o| affected.contains(&o.path))
                    || (analysis
                        .observations
                        .iter()
                        .any(|o| cutoff.token_equal.contains(&o.path))
                        && !cutoff.holds(**id, analysis, &files))
            })
            .map(|(id, _)| *id)
            .collect();
        analyses = Analyses::new(old);
        for id in stale {
            analyses.invalidate(id);
        }
        let pending: Vec<u32> = unit_ids
            .iter()
            .copied()
            .filter(|id| analyses.get(*id).is_none())
            .collect();
        if !pending.is_empty() {
            let schema_warnings = pipeline.load_schema(config, &settings.root, &overrides);
            warnings.extend(schema_warnings.iter().map(ToString::to_string));
        }
        Settle {
            config: &pipeline,
            fs: &fs,
            paths: &paths,
            interner: &interner,
            files: &mut files,
            listings: &mut listings,
            generation,
        }
        .run(&mut analyses, pending)?;
    }

    let mut outcome = assemble(Parts {
        generation,
        loaded_generation: loaded.generation,
        identity: identity_changed.then_some(identity),
        binary: binary_row,
        unit_ids,
        orphan_rows,
        interner,
        files,
        listings,
        analyses,
        delta: Delta {
            new_units,
            removed_units,
            ..Delta::default()
        },
        observed,
        observed_deleted,
        skipped,
        need_keys: request.need_keys,
        need_generations: request.need_graph,
    });
    outcome.warnings = warnings;
    let made = fs.inner().inner().take_words();
    if request.need_keys {
        outcome.file_words = words.encoded;
        outcome.file_words.extend(made.iter().cloned());
    }
    outcome.changes.words = made;
    Ok(outcome)
}

/// The words of file contents that the store holds.
#[derive(Default)]
struct StoredWords {
    hashes: HashSet<[u8; 32]>,
    /// Only for a refresh that keys the units.
    encoded: FxHashMap<[u8; 32], Vec<u8>>,
}

impl StoredWords {
    /// Another analysis identity decodes texts another way: nothing holds.
    fn read(
        reading: Option<&Reading<'_>>,
        identity_changed: bool,
        need_keys: bool,
    ) -> Result<StoredWords, StoreError> {
        let Some(reading) = reading.filter(|_| !identity_changed) else {
            return Ok(StoredWords::default());
        };
        if !need_keys {
            return Ok(StoredWords {
                hashes: reading.word_hashes()?.into_iter().collect(),
                encoded: FxHashMap::default(),
            });
        }
        let encoded: FxHashMap<_, _> = reading.file_words()?.into_iter().collect();
        Ok(StoredWords {
            hashes: encoded.keys().copied().collect(),
            encoded,
        })
    }
}

/// Every analysis of the store, decoded.
fn read_analyses(reading: Option<&Reading<'_>>) -> Result<FxHashMap<u32, Analysis>, StoreError> {
    let mut old = FxHashMap::default();
    if let Some(reading) = reading {
        for (id, stored) in reading.analyses()? {
            old.insert(id, stored.decode()?);
        }
    }
    Ok(old)
}
