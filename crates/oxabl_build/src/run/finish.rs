//! The report of a finished build.

use rustc_hash::FxHashMap;

use super::context::UnitState;
use super::pass::PassEnd;
use super::report::{BuildReport, SampleReport, Setup, Summary, UnitReport, UnitStatus};
use crate::plan::Plan;
use crate::store::is_cap_notice;
use crate::worker::compile::CompilerMessage;

/// What the report holds besides the units.
pub struct Facts {
    pub build: String,
    pub environment: String,
    pub setup_ms: u64,
    pub setup: Setup,
    pub elapsed_ms: u64,
    pub sample: Option<SampleReport>,
    /// The units that the sample check made the build compile, by id.
    pub again: FxHashMap<u32, String>,
    /// A difference fails the build.
    pub strict: bool,
}

/// The exit code: 130 after a cancel, 3 when no worker was left, 1 when a unit
/// failed, else 0.
fn exit_code(end: PassEnd, failed: usize) -> u8 {
    match end {
        PassEnd::Cancelled => 130,
        PassEnd::NoWorkers => 3,
        _ if failed > 0 => 1,
        _ => 0,
    }
}

/// An up-to-date unit with the messages of the compile that made its
/// outputs.
fn up_to_date((path, messages): (String, Vec<CompilerMessage>)) -> UnitReport {
    assert!(!messages.is_empty());
    UnitReport {
        path,
        status: UnitStatus::UpToDate,
        reason: String::new(),
        duration_ms: 0,
        messages,
        tainted: false,
        note: None,
    }
}

/// The warnings of the units of a report.
fn warnings(reports: &[UnitReport]) -> usize {
    reports
        .iter()
        .flat_map(|unit| &unit.messages)
        .filter(|message| message.kind == "warning" && !is_cap_notice(message))
        .count()
}

/// Turns the final state of the units into the report. `kept` holds the
/// up-to-date units whose last compile gave messages.
pub fn report(
    plan: &Plan,
    id_of: &FxHashMap<&str, u32>,
    mut units: FxHashMap<u32, UnitState>,
    kept: Vec<(String, Vec<CompilerMessage>)>,
    end: PassEnd,
    notes: Vec<String>,
    facts: Facts,
) -> BuildReport {
    let mut reports: Vec<UnitReport> = Vec::new();
    let up_to_date_paths: Vec<String> = plan
        .unchanged
        .iter()
        .filter(|path| !facts.again.contains_key(&id_of[path.as_str()]))
        .cloned()
        .collect();
    let mut summary = Summary {
        up_to_date: up_to_date_paths.len(),
        skipped: plan.skipped.len(),
        ..Summary::default()
    };
    let mut again: Vec<(&u32, &String)> = facts.again.iter().collect();
    again.sort_unstable_by_key(|(_, path)| *path);
    let compiling = plan
        .rebuild
        .iter()
        .map(|entry| {
            let reason = entry.reasons.first().map(|reason| reason.describe());
            (&entry.path, reason.unwrap_or_default())
        })
        .chain(
            again
                .into_iter()
                .map(|(_, path)| (path, "the sample check".to_string())),
        );
    for (path, reason) in compiling {
        let state = units.remove(&id_of[path.as_str()]);
        let report = match state {
            Some(state) => UnitReport {
                path: path.clone(),
                status: match (state.ok, state.fetched) {
                    (true, Some(origin)) => UnitStatus::Fetched(origin),
                    (true, None) => UnitStatus::Compiled,
                    (false, _) => UnitStatus::Failed,
                },
                reason,
                duration_ms: state.ms,
                messages: state.messages,
                tainted: state.tainted,
                note: state.note,
            },
            None => UnitReport {
                path: path.clone(),
                status: UnitStatus::NotRun,
                reason,
                duration_ms: 0,
                messages: Vec::new(),
                tainted: false,
                note: None,
            },
        };
        match report.status {
            UnitStatus::Compiled => summary.compiled += 1,
            UnitStatus::Fetched(_) => summary.fetched += 1,
            UnitStatus::Failed => summary.failed += 1,
            UnitStatus::NotRun => summary.not_run += 1,
            UnitStatus::Skipped(_) | UnitStatus::UpToDate => {}
        }
        summary.tainted += usize::from(report.tainted);
        reports.push(report);
    }
    let keys = plan.keys.as_ref();
    for path in &plan.skipped {
        let why = keys
            .and_then(|keys| keys.get(path))
            .and_then(|state| state.unkeyable.first().cloned())
            .unwrap_or_default();
        reports.push(UnitReport {
            path: path.clone(),
            status: UnitStatus::Skipped(why),
            reason: String::new(),
            duration_ms: 0,
            messages: Vec::new(),
            tainted: false,
            note: None,
        });
    }
    reports.extend(
        kept.into_iter()
            .filter(|(path, _)| !facts.again.contains_key(&id_of[path.as_str()]))
            .map(up_to_date),
    );
    reports.sort_by(|a, b| a.path.cmp(&b.path));
    summary.warnings = warnings(&reports);
    let different = facts
        .sample
        .as_ref()
        .is_some_and(|sample| sample.different.is_some());
    let exit = match exit_code(end, summary.failed) {
        0 if different && facts.strict => 1,
        exit => exit,
    };
    BuildReport {
        exit,
        build: facts.build,
        generation: plan.generation,
        environment: Some(facts.environment),
        units: reports,
        summary,
        notes,
        cache: Default::default(),
        setup_ms: facts.setup_ms,
        setup: facts.setup,
        elapsed_ms: facts.elapsed_ms,
        schema_images: Default::default(),
        up_to_date: up_to_date_paths,
        sample: facts.sample,
        log: None,
    }
}
