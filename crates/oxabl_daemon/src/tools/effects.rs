//! The `effects` tool: which routines of the workspace read, write or lock a table.

use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::time::Instant;

use oxabl_daemon_protocol::ToolResult;

use super::text::{Lines, Report};
use super::unit::Unit;
use super::{CANCELLED, workspace_budget};
use crate::db::compute_file_effects;

/// The most routines an `effects` call lists, and its default.
const MAX_ROUTINES: u32 = 200;
const DEFAULT_ROUTINES: u32 = 50;

/// What the walk over the workspace found.
struct Walk {
    rows: Vec<String>,
    files: usize,
    with_uses: usize,
    analysed: usize,
    unreadable: usize,
    budget_secs: u64,
}

pub(super) fn effects(
    unit: &Unit<'_>,
    table: &str,
    limit: Option<u32>,
) -> Result<ToolResult, String> {
    let name = table.rsplit('.').next().unwrap_or(table).trim();
    if name.is_empty() {
        return Err("the table name is empty".to_string());
    }
    let limit = limit.unwrap_or(DEFAULT_ROUTINES).clamp(1, MAX_ROUTINES) as usize;
    let walk = walk(unit, name)?;
    let mut report = Report::new();
    for warning in unit.warnings.iter() {
        report.push(&format!("configuration warning: {warning}"));
    }
    if walk.rows.is_empty() && walk.analysed == walk.files && walk.unreadable == 0 {
        report.push(&format!(
            "No routine of the {} files uses `{name}`.",
            walk.files
        ));
        return Ok(report.finish(""));
    }
    describe(&mut report, &walk, name, limit);
    Ok(report.finish("Ask for fewer routines with `limit`."))
}

/// The routines of every program of the workspace that use `name`, each once.
fn walk(unit: &Unit<'_>, name: &str) -> Result<Walk, String> {
    let extensions = &unit.config.pipeline.root_extensions;
    let files = oxabl_workspace::discover_path_in_excluding(
        &unit.root,
        extensions,
        unit.config.pipeline.exclude_root(&unit.root),
        &unit.config.pipeline.source_excludes,
    )?;
    let started = Instant::now();
    let budget = workspace_budget(&unit.root);
    let mut walk = Walk {
        rows: Vec::new(),
        files: files.len(),
        with_uses: 0,
        analysed: 0,
        unreadable: 0,
        budget_secs: budget.as_secs(),
    };
    // An include that declares a routine is read by every root that includes it.
    let mut from_includes: HashSet<(PathBuf, String)> = HashSet::new();
    for file in &files {
        if unit.cancelled() {
            return Err(CANCELLED.to_string());
        }
        if started.elapsed() >= budget {
            break;
        }
        walk.analysed += 1;
        let Some(uses) = uses_in(unit, file, name, &mut from_includes) else {
            walk.unreadable += 1;
            continue;
        };
        walk.with_uses += usize::from(!uses.is_empty());
        walk.rows.extend(uses);
    }
    assert!(walk.analysed <= walk.files);
    assert!(walk.with_uses <= walk.analysed);
    Ok(walk)
}

fn describe(report: &mut Report, walk: &Walk, name: &str, limit: usize) {
    let total = walk.rows.len();
    report.push(&format!(
        "{total} routine{} in {} file{} use `{name}` (checked {} of {} files):",
        plural(total),
        walk.with_uses,
        plural(walk.with_uses),
        walk.analysed,
        walk.files
    ));
    if total > limit {
        report.push(&format!(
            "Showing {limit} of {total} routines (raise `limit`, at most {MAX_ROUTINES})."
        ));
        report.mark_limited();
    }
    for row in walk.rows.iter().take(limit) {
        report.push(row);
    }
    if walk.analysed < walk.files {
        report.push(&format!(
            "Stopped after {} files (the limit is {} s): the list can miss routines.",
            walk.analysed, walk.budget_secs
        ));
        report.mark_limited();
    }
    if walk.unreadable > 0 {
        report.push(&format!(
            "{} file{} could not be analysed (preprocessing failed or no program): the list can \
             miss routines.",
            walk.unreadable,
            plural(walk.unreadable)
        ));
    }
    report.push(
        "Each line is a routine's own statements; a routine that reaches the table only through a \
         call is not listed, but the routine it calls is.",
    );
}

fn plural(count: usize) -> &'static str {
    if count == 1 { "" } else { "s" }
}

/// The lines for the routines of `file` that use `table`, or `None` when the file
/// gives no effects. A routine that an include declares is listed once for the
/// run, at its place in the include file: `from_includes` holds the ones listed.
fn uses_in(
    unit: &Unit<'_>,
    file: &Path,
    table: &str,
    from_includes: &mut HashSet<(PathBuf, String)>,
) -> Option<Vec<String>> {
    let buffer = unit.buffer(file);
    let (effects, spelled) = unit
        .settle(|snapshot| {
            compute_file_effects(&snapshot.db, snapshot.schema, file, buffer).map(Ok)
        })
        .ok()?;
    let found = effects.file(&spelled)?.table_uses(table);
    if found.is_empty() {
        return Some(Vec::new());
    }
    let lines = unit.read(file).ok().map(Lines::new);
    let mut rows = Vec::new();
    for usage in found {
        let place = match (&usage.include, &lines, usage.at) {
            (Some((include, offset)), _, _) => {
                if !from_includes.insert((include.clone(), usage.routine.clone())) {
                    continue;
                }
                let shown = unit.display(include);
                match unit.read(include) {
                    Ok(text) => format!("{shown}:{}", Lines::new(text).position(*offset).0),
                    Err(_) => shown,
                }
            }
            (None, Some(lines), Some(at)) => {
                format!("{}:{}", unit.display(file), lines.position(at).0)
            }
            (None, _, _) => unit.display(file),
        };
        rows.push(format!(
            "{place}  {}: {}",
            usage.routine,
            usage.operations.join(", ")
        ));
    }
    Some(rows)
}
