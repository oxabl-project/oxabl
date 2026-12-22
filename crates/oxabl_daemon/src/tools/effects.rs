//! The `effects` tool: which routines of the workspace read, write or lock a table.
//!
//! It reads the usage index of the workspace pass, the one `oxabl/tableUsage`
//! reads, and groups the statements of each unit into one line for the routine
//! (`docs/design/mcp-server.md`). It walks no file. Like the usage tools it says
//! what is not known: a gap of the pass can hide a routine, and an answer with
//! gaps never says that no routine uses the table.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use oxabl_daemon_protocol::ToolResult;
use oxabl_pipeline::usage::{PlaceUsage, UnitUsage, UsageIndex, Window};

use super::text::Report;
use super::unit::Unit;
use super::usage::{
    MAX_LISTED, Places, Wait, configuration_warnings, find_table, listed, no_such, pass_files,
    plural, push_gaps, ready, table_name,
};

/// The most units of the index an `effects` call reads. The routines of a table
/// that more units touch are counted from this many, and the answer says so.
const MAX_UNITS_READ: usize = 5000;

/// One routine, once, with where it starts.
struct Routine {
    place: PlaceUsage,
    name: String,
    operations: Vec<String>,
}

pub(super) fn effects(
    unit: &Unit<'_>,
    table: &str,
    limit: Option<u32>,
) -> Result<ToolResult, String> {
    let name = table_name(&unit.config.pipeline.schema, table)?;
    let limit = listed(limit);
    let ready = match ready(unit, &format!("`{name}`"))? {
        Wait::Done(result) => return Ok(result),
        Wait::Ready(ready) => *ready,
    };
    let schema = &ready.workspace.config.schema;
    let id = match find_table(schema, name) {
        Ok(id) => id,
        Err(answer) => return Ok(answer),
    };
    let window = Window {
        offset: 0,
        limit: MAX_UNITS_READ,
    };
    let Some(usage) = ready.index.table_usage(schema, id, window) else {
        return Ok(no_such(&format!("table `{name}`"), schema));
    };
    let routines = routines(&ready.index, &usage.units.rows);
    let mut report = Report::new();
    configuration_warnings(unit, &mut report);
    let mut places = Places::new(unit);
    let files = pass_files(&ready);
    if routines.is_empty() && usage.gaps.total == 0 && usage.units.total == 0 {
        report.push(&format!(
            "No routine of the analysed code uses `{}` ({files}).",
            usage.table
        ));
        return Ok(report.finish(""));
    }
    heading(&mut report, &routines, &usage.table, &files);
    if routines.len() > limit {
        report.push(&format!(
            "Showing {limit} of {} routines (raise `limit`, at most {MAX_LISTED}).",
            routines.len()
        ));
        report.mark_limited();
    }
    for routine in routines.iter().take(limit) {
        if report.is_full() {
            break;
        }
        let place = places.at(&routine.place);
        report.push(&format!(
            "{place}  {}: {}",
            routine.name,
            routine.operations.join(", ")
        ));
    }
    if usage.units.total > usage.units.rows.len() {
        report.push(&format!(
            "Read the first {} of {} units: the list can miss routines.",
            usage.units.rows.len(),
            usage.units.total
        ));
        report.mark_limited();
    }
    push_gaps(
        &mut report,
        &mut places,
        &usage.gaps.rows,
        usage.gaps.total,
        &usage.table,
    );
    report.push(
        "Each line is a routine's own statements, at the line where the routine starts; a \
         routine that reaches the table only through a call is not listed, but the routine it \
         calls is.",
    );
    Ok(report.finish("Ask for fewer routines with `limit`."))
}

fn heading(report: &mut Report, routines: &[Routine], table: &str, files: &str) {
    let in_files: HashSet<&Path> = routines
        .iter()
        .map(|routine| routine.place.path.as_path())
        .collect();
    if routines.is_empty() {
        report.push(&format!("No routine is known to use `{table}` ({files})."));
        return;
    }
    report.push(&format!(
        "{} routine{} in {} file{} use `{table}` ({files}):",
        routines.len(),
        plural(routines.len()),
        in_files.len(),
        plural(in_files.len())
    ));
}

/// The routines of `units`, each once, in the order of the units. A routine that
/// an include declares is listed once, at its place in the include file: every
/// root that includes the file has it.
fn routines(index: &UsageIndex, units: &[UnitUsage]) -> Vec<Routine> {
    let roots: HashMap<&Path, &oxabl_pipeline::usage::FileUsage> = index
        .parts()
        .iter()
        .filter_map(|part| Some((part.root()?, part.as_ref())))
        .collect();
    let mut seen: HashSet<(PathBuf, String, u32)> = HashSet::new();
    let mut found = Vec::new();
    for unit in units {
        let Some(first) = unit.effects.first() else {
            continue;
        };
        let place = roots
            .get(unit.root.as_path())
            .and_then(|part| unit_start(part, unit, &first.place))
            .unwrap_or_else(|| first.place.clone());
        let key = (place.path.clone(), unit.unit.clone(), place.start);
        if place.include && !seen.insert(key) {
            continue;
        }
        found.push(Routine {
            place,
            name: unit.unit.clone(),
            operations: operations(unit),
        });
    }
    debug_assert!(found.len() <= units.len());
    found
}

/// Each operation of the unit's statements once: `read NO-LOCK`, `update`.
fn operations(unit: &UnitUsage) -> Vec<String> {
    let mut operations: Vec<String> = Vec::new();
    for effect in &unit.effects {
        let text = super::usage::operation(effect);
        if !operations.contains(&text) {
            operations.push(text);
        }
    }
    operations
}

/// Where the unit starts: the span of the unit of the part that has the label
/// and holds `first`, in the file that wrote it. `None` when the part keeps no
/// such unit, and the caller shows the statement.
fn unit_start(
    part: &oxabl_pipeline::usage::FileUsage,
    unit: &UnitUsage,
    first: &PlaceUsage,
) -> Option<PlaceUsage> {
    let candidates: Vec<_> = part
        .units
        .iter()
        .filter(|row| !row.place.is_none() && row.label() == unit.unit)
        .collect();
    let resolve = |row: &oxabl_pipeline::usage::UnitRow| {
        let path = part.files.get(usize::from(row.place.file))?.clone();
        Some(PlaceUsage {
            path,
            start: row.place.start,
            end: row.place.end,
            include: row.place.file != 0,
        })
    };
    let holds = |place: &PlaceUsage| {
        place.path == first.path && place.start <= first.start && first.start <= place.end
    };
    candidates
        .iter()
        .filter_map(|row| resolve(row))
        .find(holds)
        .or_else(|| {
            candidates
                .iter()
                .filter_map(|row| resolve(row))
                .find(|place| place.path == first.path)
        })
}
