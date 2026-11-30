//! The `effects` tool: which routines of the workspace read, write or lock a table.

use std::time::{Duration, Instant};

use oxabl_daemon_protocol::ToolResult;

use super::text::{Lines, Report};
use super::unit::Unit;
use crate::db::compute_file_effects;

/// The most routines an `effects` call lists, and its default.
const MAX_ROUTINES: u32 = 200;
const DEFAULT_ROUTINES: u32 = 50;

/// The longest the walk over the workspace runs before it stops and says how far it got.
const WORKSPACE_BUDGET: Duration = Duration::from_secs(25);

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
    let extensions = &unit.config.pipeline.root_extensions;
    let files = oxabl_workspace::discover_path_in(&unit.root, extensions)?;
    let started = Instant::now();
    let mut rows: Vec<String> = Vec::new();
    let mut with_uses = 0;
    let mut analysed = 0;
    let mut unreadable = 0;
    for file in &files {
        if started.elapsed() > WORKSPACE_BUDGET {
            break;
        }
        analysed += 1;
        let Some(uses) = uses_in(unit, file, name) else {
            unreadable += 1;
            continue;
        };
        with_uses += usize::from(!uses.is_empty());
        rows.extend(uses);
    }
    let total = rows.len();
    let mut report = Report::new();
    for warning in unit.warnings.iter() {
        report.push(&format!("configuration warning: {warning}"));
    }
    if total == 0 && analysed == files.len() && unreadable == 0 {
        report.push(&format!(
            "No routine of the {} files uses `{name}`.",
            files.len()
        ));
        return Ok(report.finish(""));
    }
    report.push(&format!(
        "{total} routine{} in {with_uses} file{} use `{name}` (checked {analysed} of {} files):",
        plural(total),
        plural(with_uses),
        files.len()
    ));
    if total > limit {
        report.push(&format!(
            "Showing {limit} of {total} routines (raise `limit`, at most {MAX_ROUTINES})."
        ));
        report.mark_limited();
    }
    for row in rows.iter().take(limit) {
        report.push(row);
    }
    if analysed < files.len() {
        report.push(&format!(
            "Stopped after {analysed} files (the limit is {} s): the list can miss routines.",
            WORKSPACE_BUDGET.as_secs()
        ));
        report.mark_limited();
    }
    if unreadable > 0 {
        report.push(&format!(
            "{unreadable} file{} could not be analysed (preprocessing failed or no program): the \
             list can miss routines.",
            plural(unreadable)
        ));
    }
    report.push(
        "Each line is a routine's own statements; a routine that reaches the table only through a \
         call is not listed, but the routine it calls is.",
    );
    Ok(report.finish("Ask for fewer routines with `limit`."))
}

fn plural(count: usize) -> &'static str {
    if count == 1 { "" } else { "s" }
}

/// The lines for the routines of `file` that use `table`, or `None` when the file
/// gives no effects.
fn uses_in(unit: &Unit<'_>, file: &std::path::Path, table: &str) -> Option<Vec<String>> {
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
    let shown = unit.display(file);
    Some(
        found
            .into_iter()
            .map(|usage| {
                let place = match (&lines, usage.at) {
                    (Some(lines), Some(at)) => format!("{shown}:{}", lines.position(at).0),
                    _ => shown.clone(),
                };
                format!(
                    "{place}  {}: {}",
                    usage.routine,
                    usage.operations.join(", ")
                )
            })
            .collect(),
    )
}
