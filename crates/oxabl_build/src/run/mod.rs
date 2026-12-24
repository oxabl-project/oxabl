//! `oxabl build`: plan, compile in dependency order, install, record.

mod complete;
mod context;
mod coordinate;
mod fetch;
mod finish;
mod installed;
mod log;
mod message_names;
mod pass;
mod prepare;
pub(crate) use prepare::lock;
mod record;
mod release;
pub mod report;
pub mod request;
mod sample;
mod shared;
mod slot;
mod types;
mod upload;
mod yielding;

use oxabl_common::stopwatch::Stopwatch;
use std::collections::HashSet;
use std::sync::Mutex;
use std::sync::atomic::AtomicU64;
use std::time::Duration;

use oxabl_common::catch_panic;
use rustc_hash::{FxHashMap, FxHashSet};

use self::context::{Ctx, FetchPlan, Imaging, State, Verify};
use self::pass::PassEnd;
use self::prepare::{Prepared, prepare};
use self::record::Recorder;
pub use self::report::{
    BuildReport, Difference, Listing, SampleReport, SchemaImages, Setup, Summary, UnitReport,
    UnitStatus,
};
pub use self::request::BuildRequest;
use self::types::UnitInfo;
use self::upload::Upload;
use crate::cache::{
    ArtifactPath, CompileKey, FetchRequest, NotStoredReason, StoreOutcome, set_key,
};
use crate::config::BuildWorkspace;
use crate::error::BuildError;
use crate::events::Event;
use crate::graph::Scratch;
use crate::key::compute::{Keyed, UnitKey};
use crate::key::tree::ReadsKind;
use crate::observe::{Observer, Places};
use crate::output::{OutputLayout, in_place, prune, stage};
use crate::paths::PathMap;
use crate::paths::propath::{OUT, library_name};
use crate::plan::{Kept, Plan, PlanKeys};
use crate::refresh::Outcome;
use crate::store::{KeptResult, ResultBatch, StoredEnvironment};
use crate::verify::policy::Policy;
use crate::verify::reads::{Reads, trim_slash};
use crate::verify::rehash::Rehasher;
use crate::verify::release::{Releaser, Settings};
use crate::worker::compile::{CompilerMessage, Limits};

/// Compiles what the plan says must compile. The report says how it went; an
/// error is a build that could not run at all.
pub fn build(
    workspace: &BuildWorkspace,
    request: BuildRequest<'_>,
) -> Result<BuildReport, BuildError> {
    let started_at = Stopwatch::start();
    let started_ns = crate::refresh::now_ns();
    let options = compile_options(&workspace.config.build)?;
    let policy = Policy::resolve(request.mode, &workspace.config.build.verify)?;
    let prepared = prepare(workspace, &request)?;
    let BuildRequest {
        fail_fast,
        cancel,
        sink,
        cache,
        ..
    } = request;
    let Prepared {
        spec,
        layout,
        committed,
        started,
        plan,
        mut notes,
        mut setup,
        _locks,
        _yield,
    } = prepared;
    let crate::plan::run::Committed {
        outcome,
        results,
        store,
        ..
    } = committed;
    let crate::worker::Started {
        mut pool,
        environment,
        origin,
        ..
    } = started;
    let settings = &workspace.settings;
    let root = settings.root.as_path();
    let paths = PathMap::new(root, settings.dlc.as_deref());
    let keys = plan.keys.as_ref().expect("a build computes keys");

    let pruning = Stopwatch::start();
    let mut recorder = Recorder::new(store, root);
    // The plan's identity holds the files the startup program reads.
    let identity = keys
        .keyed
        .environment
        .unwrap_or_else(|| environment.identity());
    let environment_record = keys.keyed.environment_record.clone().unwrap_or_default();
    recorder.batch().environment = Some(StoredEnvironment {
        identity: *identity.as_bytes(),
        record: environment_record,
        at: crate::plan::time::now_rfc3339(),
    });
    recorder.batch().refreshed = plan.restat.clone();
    let id_of: FxHashMap<&str, u32> = outcome
        .units
        .iter()
        .map(|unit| (outcome.name(*unit), *unit))
        .collect();
    let skipped: FxHashSet<&str> = plan.skipped.iter().map(String::as_str).collect();
    let compiling: FxHashSet<u32> = outcome
        .units
        .iter()
        .copied()
        .filter(|unit| !skipped.contains(outcome.name(*unit)))
        .collect();
    recorder.batch().deletes = results
        .by_unit
        .keys()
        .filter(|unit| !compiling.contains(unit))
        .copied()
        .collect();
    let installed = match installed::begin(
        settings, &layout, &plan, &outcome, &results, &compiling, &mut notes,
    ) {
        Ok(installed) => installed,
        Err(error) => {
            pool.shutdown();
            return Err(error);
        }
    };
    let owned: HashSet<String> = results
        .outputs
        .iter()
        .filter(|(unit, _)| compiling.contains(unit))
        .flat_map(|(_, rows)| rows.iter().map(|row| row.path.clone()))
        .collect();
    prune::prune(root, &layout.directories(), &owned);
    if let Err(error) = recorder.flush() {
        pool.shutdown();
        return Err(error);
    }
    setup.prune_ms = pruning.elapsed_ms();

    let info_of = |path: &str| {
        let key = keys.get(path).expect("every unit has a key state");
        info(&layout, path, key)
    };
    let mut infos: FxHashMap<u32, UnitInfo> = plan
        .rebuild
        .iter()
        .map(|entry| (id_of[entry.path.as_str()], info_of(&entry.path)))
        .collect();
    if layout.beside_source()
        && let Err(error) = clear_in_place(root, &plan, &outcome, &infos)
    {
        pool.shutdown();
        return Err(error);
    }
    let propaths: Vec<Vec<String>> = keys
        .keyed
        .propaths
        .iter()
        .map(|propath| {
            propath
                .iter()
                .map(|(entry, _)| {
                    worker_entry(
                        entry,
                        layout.rcode_directory(),
                        &workspace.config.build.libraries,
                    )
                })
                .collect()
        })
        .collect();
    let weights = results
        .by_unit
        .iter()
        .map(|(unit, row)| (*unit, row.duration_ms.max(1)))
        .collect();
    let verify_config = &workspace.config.build.verify;
    if verify_config.batch_units.is_some() || verify_config.batch_interval.is_some() {
        notes.push(
            "[build.verify] batch_units and batch_interval are ignored; imaging_budget paces the schema checks"
                .to_string(),
        );
    }
    let verifying = policy.verifies(cache.writes(), &mut notes);
    let baseline: Vec<(String, blake3::Hash)> = environment
        .databases
        .iter()
        .map(|database| (database.info.ldb.clone(), database.schema.identity()))
        .collect();
    let raw_baseline: Option<Vec<String>> = origin.raw.iter().cloned().collect();
    let imaging = (verifying && !baseline.is_empty()).then(|| Imaging {
        databases: baseline.iter().map(|(ldb, _)| ldb.clone()).collect(),
        timeout: spec.unit_timeout,
        raw: raw_baseline.is_some(),
    });
    let verify = verifying.then(|| Verify {
        rehasher: Rehasher::new(root, &outcome, &keys.keyed.dlc, spec.unit_timeout)
            .with_sets(&keys.keyed.read_sets, keys.keyed.tree.as_deref()),
        reads: Reads::new(
            &outcome.names,
            environment.facts.get("dlc"),
            &spec.worker_root,
            layout.rcode_directory(),
        ),
        sets: &keys.keyed.read_sets,
    });
    let observer = observer(
        &plan,
        &outcome,
        &layout,
        &paths,
        &keys.keyed,
        Facts {
            worker_dlc: environment.facts.get("dlc"),
            worker_root: &spec.worker_root,
            started_ns,
            excluded: &settings.source_excludes,
        },
    );
    // A key made from declared reads leaves out every undeclared file, so a set
    // under it is right for this machine and may be wrong for another.
    let declared: Vec<CompileKey> = keys
        .keyed
        .units
        .iter()
        .filter(|unit| unit.reads == Some(ReadsKind::Declared))
        .filter_map(|unit| unit.key.as_ref().map(set_key))
        .collect();
    cache.keep_local(&declared);
    let fetch = fetch_plan(&infos, &settings.state_dir, &spec.build_id);
    // The sample check compiles some units that a signature or a schema key
    // kept, so they need what a compile needs, but no lookup, no first pass and, beside the
    // source, their r-code stays.
    let candidates: Vec<(u32, &Kept)> = plan
        .kept
        .iter()
        .map(|(path, kept)| (id_of[path.as_str()], kept))
        .collect();
    let sampled = policy.sample.of(candidates.len());
    for path in plan.kept.keys().filter(|_| sampled > 0) {
        infos.insert(id_of[path.as_str()], info_of(path));
    }
    let ctx = Ctx {
        root,
        windows_worker: crate::paths::windows::is_windows_worker(
            &spec.worker_root,
            environment.facts.get("dlc"),
        ),
        outcome: &outcome,
        infos,
        propaths,
        options,
        xref: private_xref(verifying, &layout),
        observed_xref: private_xref(verifying || observer.is_some(), &layout),
        debug_list: layout.debug_list.is_some(),
        listing: layout.listing.is_some(),
        limits: Limits {
            unit_timeout: spec.unit_timeout,
            cancel_grace: workspace.config.build.workers.cancel_grace.0,
        },
        cancel: &cancel,
        cache: &*cache,
        fetch,
        message_names: message_names::MessageNames::new(
            environment.facts.get("dlc"),
            &workspace.config.build.libraries,
        ),
        messages_stage: settings
            .state_dir
            .join("stage")
            .join(&spec.build_id)
            .join("messages"),
        verify,
        observer,
        user_xref: layout.xref.as_ref().map(|(_, format)| *format),
        imaging,
        fail_fast,
        generation: plan.generation,
        weights,
        lost: Mutex::new(FxHashMap::default()),
        next_request: AtomicU64::new(1),
    };
    let mut state = State {
        recorder,
        sink,
        upload: verifying.then(|| Upload::start(cache.uploader())),
        release: verifying.then(|| {
            let check_ms = match raw_baseline {
                Some(_) => setup.raw_digest_ms,
                None => setup.imaging_ms,
            };
            let releaser = Releaser::new(
                baseline,
                Settings {
                    budget: policy.imaging_budget,
                    imaging: Duration::from_millis(check_ms.max(1)),
                },
            );
            match raw_baseline {
                Some(raw) => releaser.with_raw(raw),
                None => releaser,
            }
        }),
        units: FxHashMap::default(),
        failed: FxHashSet::default(),
        withheld: FxHashSet::default(),
        notes,
        fatal: None,
        scratch: Scratch::new(outcome.names.len()),
    };
    let setup_ms = started_at.elapsed_ms();
    state.emit(&Event::BuildStarted {
        build: &spec.build_id,
        units: outcome.units.len(),
        rebuild: plan.rebuild.len(),
        workers: pool.len(),
    });

    let kept = kept_messages(&plan, &id_of, &results);
    let checking = |path: &str| sampled > 0 && plan.kept.contains_key(path);
    emit_up_to_date(&mut state, &kept, |path| !checking(path));

    let mut targets: Vec<u32> = plan
        .rebuild
        .iter()
        .map(|entry| id_of[entry.path.as_str()])
        .collect();
    targets.sort_unstable();
    let mut end = compile(&ctx, &mut state, &mut pool, &targets, true);
    let mut sample_report = None;
    let mut again: FxHashMap<u32, String> = FxHashMap::default();
    let mut unchecked: FxHashSet<u32> = FxHashSet::default();
    if end == PassEnd::Complete && sampled > 0 {
        // A unit that reads a failed one would bind what is not this build's.
        let (held, clean): (Vec<_>, Vec<_>) = candidates.iter().partition(|(unit, _)| {
            closure_of(&outcome, &ctx.infos[unit], *unit, &mut state.scratch)
                .iter()
                .any(|node| state.failed.contains(node))
        });
        unchecked.extend(held.iter().map(|(unit, _)| *unit));
        let databases: Vec<String> = environment
            .databases
            .iter()
            .map(|database| database.info.ldb.clone())
            .collect();
        let sample = sample::Sample {
            candidates: &clean,
            rate: policy.sample,
            salt: &spec.build_id,
            databases: &databases,
        };
        match sample::check(&ctx, &mut pool, &sample) {
            sample::End::Cancelled => end = PassEnd::Cancelled,
            sample::End::Done(report, mut units) => {
                state.notes.extend(report.warnings());
                if report.different.is_some() {
                    units.extend(held.iter().map(|(unit, _)| *unit));
                    state.withheld.extend(units.iter().copied());
                    // A build that stops now leaves no r-code that it doubts.
                    for unit in &units {
                        let expected = &ctx.infos[unit].expected;
                        if let Err(why) = crate::output::promote::remove(root, expected) {
                            state.notes.push(why);
                        }
                    }
                }
                again = units
                    .iter()
                    .map(|unit| (*unit, ctx.infos[unit].path.clone()))
                    .collect();
                end = compile(&ctx, &mut state, &mut pool, &units, false);
                sample_report = (report.candidates > 0).then_some(report);
            }
        }
    }
    emit_up_to_date(&mut state, &kept, |path| {
        checking(path) && !again.contains_key(&id_of[path])
    });
    // A kept unit that no check could reach is checked again by the next
    // build.
    if sampled == 0 || end == PassEnd::Complete {
        let held = plan
            .kept
            .iter()
            .map(|(path, kept)| (id_of[path.as_str()], path.as_str(), kept))
            .filter(|(unit, ..)| !unchecked.contains(unit) && !again.contains_key(unit));
        record_kept(state.recorder.batch(), held, outcome.generation, keys);
    }

    release::finish(&mut state, &mut pool, end);
    let State {
        recorder,
        mut sink,
        upload,
        release,
        units,
        mut notes,
        fatal,
        ..
    } = state;
    let uploaded = upload.map(Upload::finish).unwrap_or_default();
    if uploaded.broken {
        notes.push("the cache failed while taking a set; no more sets are offered".to_string());
    }
    notes.extend(catch_panic(|| cache.notes()).unwrap_or_default());
    let cache_report = cache_report(
        cache.label(),
        verifying,
        uploaded.pushed,
        &uploaded.outcomes,
        release,
        policy,
        &mut notes,
    );
    let manifest = installed.finish(&results.outputs, recorder.installed());
    let closed = recorder.close();
    pool.shutdown();
    stage::remove_stale(&settings.state_dir);
    if let Some(error) = fatal {
        return Err(error);
    }
    closed?;
    manifest?;
    let mut report = finish::report(
        &plan,
        &id_of,
        units,
        kept,
        end,
        notes,
        finish::Facts {
            build: spec.build_id.clone(),
            environment: identity.to_hex().to_string(),
            setup_ms,
            setup,
            elapsed_ms: started_at.elapsed_ms(),
            sample: sample_report,
            again,
            strict: policy.mode == crate::cache::Mode::Ci,
        },
    );
    report.cache = cache_report;
    report.schema_images = SchemaImages {
        reused: origin.reused,
        imaged: origin.imaged,
    };
    match log::write(&settings.state_dir, &report) {
        Ok(written) => {
            report.log = Some(written.path);
            if let Some(error) = written.latest_error {
                report
                    .notes
                    .push(format!("cannot update {}: {error}", log::LATEST));
            }
        }
        Err(error) => report
            .notes
            .push(format!("cannot write the log of the build: {error}")),
    }
    if let Some(sink) = &mut sink {
        let summary = &report.summary;
        sink(&Event::Summary {
            compiled: summary.compiled,
            fetched: summary.fetched,
            failed: summary.failed,
            skipped: summary.skipped,
            exit: report.exit,
        });
    }
    Ok(report)
}

/// Compiles `targets`, and the ones that fail once more.
fn compile(
    ctx: &Ctx<'_>,
    state: &mut State<'_>,
    pool: &mut crate::worker::Pool,
    targets: &[u32],
    fetching: bool,
) -> PassEnd {
    if targets.is_empty() {
        return PassEnd::Complete;
    }
    let mut end = pass::run(ctx, state, pool, targets, fetching);
    if end == PassEnd::Complete {
        let mut retry: Vec<u32> = targets
            .iter()
            .copied()
            .filter(|unit| state.failed.contains(unit))
            .filter(|unit| state.units.get(unit).is_some_and(|s| !s.lost))
            .collect();
        retry.sort_unstable();
        if !retry.is_empty() {
            end = pass::run(ctx, state, pool, &retry, false);
        }
    }
    end
}

/// Tells the events the up-to-date units that `which` takes, with their
/// messages.
fn emit_up_to_date(
    state: &mut State<'_>,
    kept: &[(String, Vec<CompilerMessage>)],
    which: impl Fn(&str) -> bool,
) {
    for (path, messages) in kept.iter().filter(|(path, _)| which(path)) {
        for message in messages {
            state.emit(&Event::Message { path, message });
        }
        state.emit(&Event::UnitUpToDate { path });
    }
}

/// Records that the results of `held` hold for this build, so that the next
/// one does not check them again.
fn record_kept<'a>(
    batch: &mut ResultBatch,
    held: impl Iterator<Item = (u32, &'a str, &'a Kept)>,
    generation: u64,
    keys: &PlanKeys,
) {
    for (unit, path, kept) in held {
        let components = match kept.schema {
            true => keys.components_of(path),
            false => None,
        };
        batch.kept.push(KeptResult {
            unit,
            generation,
            components,
        });
    }
}

/// The up-to-date units whose last compile gave messages, with them, sorted
/// by path.
fn kept_messages(
    plan: &Plan,
    id_of: &FxHashMap<&str, u32>,
    results: &crate::store::Results,
) -> Vec<(String, Vec<CompilerMessage>)> {
    plan.unchanged
        .iter()
        .filter_map(|path| {
            let row = results.by_unit.get(id_of.get(path.as_str())?)?;
            (!row.messages.is_empty()).then(|| (path.clone(), row.messages.clone()))
        })
        .collect()
}

/// The `[build.compile]` pairs for the worker. The worker writes `languages`
/// and `options` into source text, so they hold only plain words.
pub(crate) fn compile_options(
    build: &oxabl_workspace::BuildConfig,
) -> Result<Vec<(String, String)>, BuildError> {
    let pairs = crate::key::options::CompileSettings::lower(build);
    let mut options = Vec::new();
    for (name, value) in pairs.pairs() {
        let plain = value
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || "-_:,.".contains(c));
        if !plain {
            return Err(BuildError::Usage(format!(
                "[build.compile] {name} = \"{value}\" may hold only letters, digits and `-_:,.`"
            )));
        }
        options.push((name.to_string(), value.clone()));
    }
    Ok(options)
}

fn info(layout: &OutputLayout, path: &str, key: &UnitKey) -> UnitInfo {
    let name = key
        .compile_name
        .clone()
        .expect("a compiling unit has a name");
    let output = key
        .output_name
        .as_deref()
        .expect("a compiling unit has an output name");
    UnitInfo {
        path: path.to_string(),
        expected: layout.expected(&name, output),
        messages_artifact: crate::output::messages_artifact(output),
        name,
        propath: key.propath.expect("a compiling unit has a PROPATH"),
        key: key.key,
        components: key.components,
        observable: key.observable,
        observed: key.observed,
        observed_closure: key.observed_closure.clone(),
        read_set: key.read_set,
        after_classes: key.after_classes,
    }
}

/// Before anything compiles in place: refuses a build that cannot write a
/// directory it must install into, and deletes the r-code beside each skipped
/// unit and each class unit of the build. The runtime runs r-code beside a
/// source before the source, and a user binds class r-code it finds first.
fn clear_in_place(
    root: &std::path::Path,
    plan: &Plan,
    outcome: &Outcome,
    infos: &FxHashMap<u32, UnitInfo>,
) -> Result<(), BuildError> {
    let installs: Vec<String> = infos
        .values()
        .flat_map(|info| &info.expected)
        .filter(|expected| expected.in_place)
        .map(|expected| expected.dest.clone())
        .collect();
    let unwritable = in_place::unwritable(root, &installs);
    if !unwritable.is_empty() {
        return Err(BuildError::Infrastructure(format!(
            "cannot write r-code beside the source in {}",
            shown(&unwritable)
        )));
    }
    let skipped: HashSet<&str> = plan.skipped.iter().map(String::as_str).collect();
    let compiling: Vec<String> = outcome
        .units
        .iter()
        .map(|unit| outcome.name(*unit))
        .filter(|path| !skipped.contains(path))
        .map(in_place::rcode_path)
        .collect();
    let classes: Vec<String> = infos
        .values()
        .filter(|info| crate::paths::propath::is_class_unit(&info.path))
        .flat_map(|info| &info.expected)
        .filter(|expected| expected.in_place)
        .map(|expected| expected.dest.clone())
        .collect();
    let clear = in_place::Clear {
        skipped: &plan.skipped,
        compiling: &compiling,
        classes: &classes,
    };
    match in_place::clear(root, &clear) {
        Ok(_) => Ok(()),
        Err(failed) => Err(BuildError::Infrastructure(format!(
            "cannot delete the r-code beside the source of {}; the runtime would run it",
            shown(&failed)
        ))),
    }
}

/// The first items of `items`, and how many more there are.
fn shown(items: &[String]) -> String {
    let first: Vec<&str> = items.iter().take(5).map(String::as_str).collect();
    match items.len() > first.len() {
        true => format!(
            "{} and {} more",
            first.join(", "),
            items.len() - first.len()
        ),
        false => first.join(", "),
    }
}

/// A PROPATH entry as the worker sees it.
pub(crate) fn worker_entry(
    entry: &str,
    rcode_directory: Option<&str>,
    libraries: &std::collections::BTreeMap<String, String>,
) -> String {
    if entry == OUT
        && let Some(directory) = rcode_directory
    {
        return directory.to_string();
    }
    match library_name(entry).and_then(|name| libraries.get(name)) {
        Some(path) => path.clone(),
        None => entry.to_string(),
    }
}

/// The XREF mode of a request: the user's, or the private text `XREF` when
/// something reads it and the user asked for none.
fn private_xref(read: bool, layout: &OutputLayout) -> &'static str {
    match (read, layout.xref.is_some()) {
        (true, false) => "private",
        _ => layout.xref_mode(),
    }
}

/// The closure that a unit's key holds: the one the compiler reported at the
/// last compile, or the one the analysis found.
pub(crate) fn closure_of(
    outcome: &Outcome,
    info: &UnitInfo,
    unit: u32,
    scratch: &mut Scratch,
) -> Vec<u32> {
    match info.observed || info.read_set.is_some() {
        true => info.observed_closure.clone(),
        false => outcome.after.closure(unit, scratch),
    }
}

/// Where the workers are, and when the build started.
struct Facts<'a> {
    worker_dlc: &'a str,
    worker_root: &'a str,
    started_ns: i64,
    /// `[workspace.sources].exclude`: sources that no listing holds.
    excluded: &'a crate::config::Excludes,
}

/// What observes the closure of the units that oxabl cannot read, when the
/// plan compiles one.
fn observer<'a>(
    plan: &Plan,
    outcome: &'a Outcome,
    layout: &'a OutputLayout,
    paths: &'a PathMap,
    keyed: &'a Keyed,
    facts: Facts<'a>,
) -> Option<Observer<'a>> {
    let keys = plan.keys.as_ref()?;
    let observable = plan
        .rebuild
        .iter()
        .filter(|entry| keys.get(&entry.path).is_some_and(|key| key.observable))
        .count();
    if observable == 0 {
        return None;
    }
    Some(Observer {
        places: Places {
            paths,
            worker_dlc: trim_slash(facts.worker_dlc),
            worker_root: trim_slash(facts.worker_root),
            rcode: layout.rcode_directory(),
        },
        outcome,
        base: keyed.base.as_ref()?,
        classes: &keyed.classes,
        excluded: facts.excluded,
        class_units: outcome
            .units
            .iter()
            .map(|unit| outcome.name(*unit))
            .filter(|name| crate::paths::propath::is_class_unit(name))
            .collect(),
        ids: outcome
            .names
            .iter()
            .enumerate()
            .map(|(id, name)| (name.as_str(), id as u32))
            .collect(),
        started_ns: facts.started_ns,
    })
}

/// The lookups of the first pass: every keyable unit of the rebuild set.
fn fetch_plan(
    infos: &FxHashMap<u32, UnitInfo>,
    state_dir: &std::path::Path,
    build_id: &str,
) -> Option<FetchPlan> {
    let mut keyed: Vec<(&u32, &UnitInfo)> = infos
        .iter()
        .filter(|(_, info)| info.key.is_some())
        .collect();
    if keyed.is_empty() {
        return None;
    }
    keyed.sort_by(|a, b| a.1.path.cmp(&b.1.path));
    let mut requests = Vec::with_capacity(keyed.len());
    let mut unit_of = FxHashMap::default();
    for (unit, info) in keyed {
        let key = set_key(info.key.as_ref().expect("filtered on a key"));
        requests.push(FetchRequest {
            key,
            expect: info
                .artifacts()
                .map(|artifact| ArtifactPath(artifact.to_string()))
                .collect(),
        });
        unit_of.insert(key, *unit);
    }
    Some(FetchPlan {
        requests,
        unit_of,
        stage: state_dir.join("stage").join(build_id).join("fetch"),
    })
}

/// What the caches did, and the notes about what verification kept out.
fn cache_report(
    label: &str,
    writes: bool,
    pushed: usize,
    outcomes: &[(CompileKey, StoreOutcome)],
    release: Option<Releaser>,
    policy: Policy,
    notes: &mut Vec<String>,
) -> report::CacheReport {
    let mut cache = report::CacheReport {
        label: label.to_string(),
        writes,
        offered: pushed,
        policy: Some(policy),
        ..Default::default()
    };
    let mut refused: Vec<(NotStoredReason, usize)> = Vec::new();
    for (_, outcome) in outcomes {
        match outcome {
            StoreOutcome::Stored => cache.stored += 1,
            StoreOutcome::AlreadyPresent => cache.already_present += 1,
            StoreOutcome::NotStored(reason) => {
                match refused.iter_mut().find(|(r, _)| r == reason) {
                    Some((_, count)) => *count += 1,
                    None => refused.push((*reason, 1)),
                }
            }
        }
    }
    cache.not_stored = refused;
    if let Some(release) = release {
        cache.imaging_rounds = release.rounds;
        let dropped = release.dropped;
        cache.changed_inputs = dropped.inputs.len();
        cache.schema_dropped = dropped.schema.len();
        if let Some((path, file)) = dropped.inputs.first() {
            notes.push(format!(
                "{} units are not cached because a file changed while they compiled, for example {file} for {path}",
                dropped.inputs.len()
            ));
        }
        if let Some(reason) = dropped.schema_reason {
            notes.push(format!(
                "{reason}: {} units compiled after it are not cached",
                dropped.schema.len()
            ));
        }
    }
    cache
}
