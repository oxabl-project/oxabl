//! The `expand` tool: a file's compilation unit after preprocessing.

use std::collections::BTreeSet;

use oxabl_daemon_protocol::ToolResult;

use super::check::inspect;
use super::text::Report;
use super::unit::Unit;

pub(super) fn expand(unit: &Unit<'_>, path: &str) -> Result<ToolResult, String> {
    let file = unit.file(path)?;
    let inspected = inspect(unit, &file)?;
    let Some(expanded) = inspected.expansion.expanded() else {
        return Err(format!(
            "{} gives no expanded unit: its preprocessing failed",
            unit.display(&file)
        ));
    };
    // One note for each include, whichever list names it and in whatever order.
    let mut notes = BTreeSet::new();
    for include in expanded
        .unresolved_includes()
        .iter()
        .chain(expanded.nested_unresolved_includes())
    {
        notes.insert(format!("include `{}` was not found", include.name));
    }
    for include in expanded.unreadable_includes() {
        notes.insert(format!(
            "include `{}` could not be read ({})",
            include.name,
            unit.display(&include.path)
        ));
    }
    let mut report = Report::new();
    report.push(&format!(
        "Expanded compilation unit of {}: includes, `&IF` branches and `{{&name}}` references \
         are resolved as the compiler reads them.",
        unit.display(&file)
    ));
    for note in &notes {
        report.push(&format!(
            "note: {note}; its text is missing, so the unit is reduced."
        ));
    }
    report.push("---");
    report.push(&expanded.text);
    Ok(report.finish("Expand a file with fewer includes, or read the include files themselves."))
}
