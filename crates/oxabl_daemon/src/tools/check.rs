//! The `check` tool: the diagnostics of one file or of the workspace, as text.

use std::path::Path;
use std::sync::Arc;
use std::time::Instant;

use oxabl_common::{Diagnostic, Severity};
use oxabl_daemon_protocol::ToolResult;
use oxabl_pipeline::completion::ClassCatalog;

use super::text::{Lines, Report};
use super::unit::{ATTEMPTS, Unit, edited};
use super::{CANCELLED, workspace_budget};
use crate::db::{ExpansionInspection, compute_expansion_inspection};

/// More finding lines than any answer holds: a check of the workspace stops
/// analysing once it has them.
const ENOUGH_LINES: usize = 1_000;

/// What the findings of some files add up to.
#[derive(Default)]
struct Tally {
    errors: usize,
    warnings: usize,
    others: usize,
}

impl Tally {
    fn add(&mut self, severity: Severity) {
        match severity {
            Severity::Error => self.errors += 1,
            Severity::Warning => self.warnings += 1,
            Severity::Info | Severity::Hint => self.others += 1,
        }
    }

    fn total(&self) -> usize {
        self.errors + self.warnings + self.others
    }

    fn describe(&self) -> String {
        format!(
            "{} finding{} ({} error{}, {} warning{}, {} other)",
            self.total(),
            plural(self.total()),
            self.errors,
            plural(self.errors),
            self.warnings,
            plural(self.warnings),
            self.others
        )
    }
}

fn plural(count: usize) -> &'static str {
    if count == 1 { "" } else { "s" }
}

pub(super) fn check(unit: &Unit<'_>, path: Option<&str>) -> Result<ToolResult, String> {
    match path {
        Some(path) => check_file(unit, path),
        None => check_workspace(unit),
    }
}

fn check_file(unit: &Unit<'_>, path: &str) -> Result<ToolResult, String> {
    let file = unit.file(path)?;
    let inspected = inspect(unit, &file)?;
    let mut tally = Tally::default();
    let lines = findings(unit, &inspected, &mut tally);
    let mut report = Report::new();
    for warning in unit.warnings.iter() {
        report.push(&format!("configuration warning: {warning}"));
    }
    if lines.is_empty() {
        report.push(&format!("No findings in {}.", unit.display(&file)));
    } else {
        report.push(&format!(
            "{} in {} and the include files it expands:",
            tally.describe(),
            unit.display(&file)
        ));
    }
    for line in &lines {
        report.push(line);
    }
    if inspected.diagnostics.parse_recovered {
        report.push("note: the parser recovered from a syntax error, so findings can be missing.");
    }
    Ok(report.finish("Check one file at a time, or fix the first findings and ask again."))
}

fn check_workspace(unit: &Unit<'_>) -> Result<ToolResult, String> {
    let extensions = &unit.config.pipeline.root_extensions;
    let files = oxabl_workspace::discover_path_in_excluding(
        &unit.root,
        extensions,
        unit.config.pipeline.exclude_root(&unit.root),
        &unit.config.pipeline.source_excludes,
    )?;
    let started = Instant::now();
    let budget = workspace_budget(&unit.root);
    let mut report = Report::new();
    let mut tally = Tally::default();
    let (mut checked, mut with_findings) = (0, 0);
    let mut unreadable: Vec<String> = Vec::new();
    let mut skipped: Vec<String> = Vec::new();
    let mut body = Vec::new();
    for file in &files {
        if unit.cancelled() {
            return Err(CANCELLED.to_string());
        }
        if started.elapsed() >= budget {
            break;
        }
        match inspect_unless_edited(unit, file) {
            Some(Ok(inspected)) => {
                checked += 1;
                let lines = findings(unit, &inspected, &mut tally);
                with_findings += usize::from(!lines.is_empty());
                body.extend(lines);
            }
            Some(Err(reason)) => {
                checked += 1;
                unreadable.push(format!("{}: {reason}", unit.display(file)));
            }
            None => skipped.push(unit.display(file)),
        }
        // Past the report's size, more analysis cannot add a line to it.
        if body.len() > ENOUGH_LINES {
            break;
        }
    }
    for warning in unit.warnings.iter() {
        report.push(&format!("configuration warning: {warning}"));
    }
    report.push(&format!(
        "Checked {checked} of {} files: {} in {with_findings} file{}.",
        files.len(),
        tally.describe(),
        plural(with_findings)
    ));
    let reached = checked + skipped.len();
    if reached < files.len() {
        report.push(&format!(
            "Stopped after {reached} files (a limit of {} s or of the answer's size). Check a \
             subfolder's files one at a time for the rest.",
            budget.as_secs()
        ));
        report.mark_limited();
    }
    report_skipped(&mut report, &skipped);
    for line in unreadable.iter().chain(&body) {
        report.push(line);
    }
    Ok(report.finish("Check one file at a time."))
}

/// The files of the workspace that edits kept a check from analysing.
fn report_skipped(report: &mut Report, skipped: &[String]) {
    if skipped.is_empty() {
        return;
    }
    report.push(&format!(
        "{} file{} not analysed, because edits replaced the analysis {ATTEMPTS} times in a row:",
        skipped.len(),
        plural(skipped.len())
    ));
    for name in skipped {
        report.push(name);
    }
    report.mark_limited();
}

/// One file analysed as its own root, over the open buffers. A finding that
/// needs a whole class listing stays only when the listing of the include paths
/// is whole.
pub(super) fn inspect(unit: &Unit<'_>, file: &Path) -> Result<ExpansionInspection, String> {
    inspect_unless_edited(unit, file).unwrap_or_else(|| Err(edited()))
}

/// [`inspect`], with `None` when edits cancelled each read.
fn inspect_unless_edited(
    unit: &Unit<'_>,
    file: &Path,
) -> Option<Result<ExpansionInspection, String>> {
    let inspected = unit.settle_unless_edited(|snapshot| {
        let site = oxabl_common::panic_sites::DAEMON_TOOL_READ;
        if oxabl_common::INJECTION_ENABLED
            && oxabl_common::fault_injected(site, &file.to_string_lossy())
        {
            return None;
        }
        compute_expansion_inspection(
            &snapshot.db,
            snapshot.schema,
            file,
            snapshot.overlay.clone(),
        )
        .map(|answer| {
            answer.map_err(|reason| format!("cannot check {}: {reason}", unit.display(file)))
        })
    })?;
    Some(inspected.map(|inspected| whole_listing_only(unit, file, inspected)))
}

/// Drops the findings that need a class listing when it is not whole.
fn whole_listing_only(
    unit: &Unit<'_>,
    file: &Path,
    mut inspected: ExpansionInspection,
) -> ExpansionInspection {
    if inspected.diagnostics.needs_class_listing() {
        // The entries come from the text of the root. With no text they are
        // unknown, and so is the listing: the findings go.
        let whole = inspected.sources.get(&inspected.root).is_some_and(|text| {
            let entries = unit
                .config
                .pipeline
                .class_listing_paths_for(Some(file), text.as_ref());
            ClassCatalog::classes(&unit.classes, &entries).complete
        });
        if !whole {
            inspected.diagnostics.drop_class_listing_findings();
        }
    }
    inspected
}

/// The findings of one analysis, one line each (a second line for its help), in
/// the file where each sits. A finding in an include names the include.
fn findings(unit: &Unit<'_>, inspected: &ExpansionInspection, tally: &mut Tally) -> Vec<String> {
    let mut out = Vec::new();
    let root_text = inspected.sources.get(&inspected.root);
    let root_lines = root_text.map(|text| Lines::new(Arc::clone(text)));
    for found in inspected.diagnostics.all() {
        tally.add(found.diagnostic.severity);
        out.push(line(
            &unit.display(&inspected.root),
            root_lines.as_ref(),
            &found.diagnostic,
        ));
    }
    for found in &inspected.diagnostics.include_origin {
        tally.add(found.diagnostic.severity);
        let lines = inspected
            .sources
            .get(&found.path)
            .map(|text| Lines::new(Arc::clone(text)));
        out.push(line(
            &unit.display(&found.path),
            lines.as_ref(),
            &found.diagnostic,
        ));
    }
    out
}

fn line(file: &str, lines: Option<&Lines>, found: &Diagnostic) -> String {
    let place = match lines {
        Some(lines) => {
            let (line, column) = lines.position(found.span.span.start);
            format!("{file}:{line}:{column}")
        }
        None => file.to_string(),
    };
    let mut text = format!(
        "{place}: {} {}: {}",
        found.severity.as_str(),
        found.code.0,
        found.message
    );
    if let Some(help) = &found.help {
        text.push_str(&format!("\n  help: {help}"));
    }
    text
}
