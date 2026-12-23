//! The `what_if` tool: what changes in the findings of the code if the schema
//! changes this way (`docs/design/what-if.md`). It is `oxabl/whatIf` as text.
//!
//! The call proposes a delta (the text of a `.df` of changes) and the new texts of
//! configured schema files. The answer lists the differences of the two schemas,
//! and for each root that the change can affect, the findings that only the
//! proposed schema gives and the ones that only the current schema gives.
//!
//! A finding that is not there is not a proof: the text says what it cannot see (a
//! file the pass could not read, a dynamic query, a root past the limit, a root
//! whose comparison failed), and never says "nothing breaks" when something of that
//! kind exists.

use std::collections::HashMap;
use std::path::{Path, PathBuf};

use oxabl_daemon_protocol::{
    DiagnosticRow, ProposedFile, Sourced, ToolResult, UsageUnknown, WhatIfFile, WhatIfRequest,
    WhatIfResponse,
};

use super::CANCELLED;
use super::text::{Lines, Report};
use super::unit::Unit;
use super::usage::{Wait, plural, ready};

/// The most unknowns of each kind that the text lists.
const MAX_UNKNOWN_LINES: usize = 20;

/// The most differences of the schemas that the text lists.
const MAX_CHANGE_LINES: usize = 50;

/// The most lines of one root that the text lists.
const MAX_ROWS_PER_ROOT: usize = 20;

pub(super) fn what_if(
    unit: &Unit<'_>,
    delta: Option<&str>,
    files: &[ProposedFile],
    delta_databases: Vec<String>,
) -> Result<ToolResult, String> {
    if delta.is_none() && files.is_empty() {
        return Err(
            "give a `delta` (the text of a .df of changes) or `files` (the new text of a \
             configured schema file)"
                .to_string(),
        );
    }
    // The first call of a session waits for a pass with usage, within the budget
    // of the workspace tools: past it the answer says so and lists nothing.
    let pass = match ready(unit, "the effect of the change")? {
        Wait::Done(result) => return Ok(result),
        Wait::Ready(pass) => pass,
    };
    let request = WhatIfRequest {
        files: files.iter().map(|file| rooted(unit, file)).collect(),
        delta: delta.map(str::to_string),
        delta_databases,
        limit: None,
    };
    let answer =
        crate::what_if::answer_what_if_ready(unit.host, &unit.root, &request, &pass, unit.cancel)
            .map_err(|error| error.message)?;
    match answer {
        None => Err(CANCELLED.to_string()),
        Some(Sourced::Unavailable { reason }) => Ok(ToolResult {
            text: format!("The effect of the change is not available: {reason}.\n"),
            truncated: false,
            is_error: true,
        }),
        Some(Sourced::Available { value }) => Ok(describe(unit, &value)),
    }
}

/// The proposed file with a relative path made absolute under the root. Whether
/// the path is a configured schema file is the question of `oxabl/whatIf`.
fn rooted(unit: &Unit<'_>, file: &ProposedFile) -> ProposedFile {
    let path = if file.path.is_absolute() {
        file.path.clone()
    } else {
        unit.root.join(&file.path)
    };
    ProposedFile {
        path,
        text: file.text.clone(),
    }
}

fn describe(unit: &Unit<'_>, answer: &WhatIfResponse) -> ToolResult {
    let mut report = Report::new();
    // What a reader needs comes first, so that the limit of the text cuts the
    // long lists and never the answer.
    let cut = if answer.changes_truncated {
        " (the list is cut)"
    } else {
        ""
    };
    let at_least = if answer.changes_truncated {
        "at least "
    } else {
        ""
    };
    report.push(&format!(
        "The proposed schema has {} table{} and {} sequence{}, and {at_least}{} difference{} from \
         the current one{cut}.",
        answer.proposed.tables,
        plural(answer.proposed.tables as usize),
        answer.proposed.sequences,
        plural(answer.proposed.sequences as usize),
        answer.changes.len(),
        plural(answer.changes.len()),
    ));
    report.push(&format!(
        "{} file{} can be affected; {} compared.",
        answer.affected,
        plural(answer.affected as usize),
        answer.analysed
    ));
    let (added, removed, failed) = totals(&answer.files);
    let caveat = caveats(answer, failed);
    match (added, caveat) {
        (0, None) => report.push("No new finding in the files compared, and nothing hides one."),
        (0, Some(why)) => report.push(&format!(
            "No new finding in the files compared. This is not a proof that nothing breaks: {why}."
        )),
        (n, _) => report.push(&format!(
            "{n} new finding{} in the files compared, {removed} gone.",
            plural(n)
        )),
    };
    change_lines(&mut report, answer);
    let mut texts = Texts::new(unit);
    for file in &answer.files {
        file_lines(&mut report, &mut texts, file);
    }
    unknowns(&mut report, unit, answer);
    if !answer.not_analysed.is_empty() || answer.changes_truncated {
        report.mark_limited();
    }
    report.finish("Propose a smaller change, or ask about one table.")
}

/// The differences of the schemas, the removed and renamed objects first (the
/// answer lists them in that order), at most [`MAX_CHANGE_LINES`].
fn change_lines(report: &mut Report, answer: &WhatIfResponse) {
    for change in answer.changes.iter().take(MAX_CHANGE_LINES) {
        let attributes = if change.attributes.is_empty() {
            String::new()
        } else {
            format!(": {}", change.attributes.join("; "))
        };
        report.push(&format!(
            "  {} {}: {}{attributes}",
            change.object, change.name, change.change
        ));
    }
    if answer.changes.len() > MAX_CHANGE_LINES {
        report.mark_limited();
        report.push(&format!(
            "  and {} more difference{}, not listed",
            answer.changes.len() - MAX_CHANGE_LINES,
            plural(answer.changes.len() - MAX_CHANGE_LINES)
        ));
    }
}

/// The new and the gone findings of one root, and why it could not be compared.
fn file_lines(report: &mut Report, texts: &mut Texts<'_, '_>, file: &WhatIfFile) {
    if file.added.is_empty() && file.removed.is_empty() && file.failed.is_none() {
        return;
    }
    report.push(&format!("{}:", texts.unit.display(&file.path)));
    if let Some(why) = &file.failed {
        report.push(&format!("  not compared: {why}"));
        return;
    }
    for (label, rows) in [("new ", &file.added), ("gone", &file.removed)] {
        for row in rows.iter().take(MAX_ROWS_PER_ROOT) {
            report.push(&format!(
                "  {label} {} {} {}: {}",
                texts.place(&file.path, row),
                row.severity,
                row.code,
                row.message
            ));
        }
        if rows.len() > MAX_ROWS_PER_ROOT {
            report.mark_limited();
            report.push(&format!(
                "  and {} more {} finding{}",
                rows.len() - MAX_ROWS_PER_ROOT,
                label.trim(),
                plural(rows.len() - MAX_ROWS_PER_ROOT)
            ));
        }
    }
}

/// The findings that are new, the ones that are gone, and the roots that failed.
fn totals(files: &[WhatIfFile]) -> (usize, usize, usize) {
    let added = files.iter().map(|file| file.added.len()).sum();
    let removed = files.iter().map(|file| file.removed.len()).sum();
    let failed = files.iter().filter(|file| file.failed.is_some()).count();
    (added, removed, failed)
}

/// What the answer cannot see, as lines. Each list is bounded.
fn unknowns(report: &mut Report, unit: &Unit<'_>, answer: &WhatIfResponse) {
    unknown_list(
        report,
        unit,
        "Files the usage pass could not read in full, which can use a changed name",
        &answer.unanalysed,
    );
    unknown_list(
        report,
        unit,
        "Code that can use a changed name, or that reads a field of a changed data type, and that no finding shows",
        &answer.dynamic,
    );
    if !answer.not_analysed.is_empty() {
        report.push(&format!(
            "{} affected file{} were not compared, because the limit was reached:",
            answer.not_analysed.len(),
            plural(answer.not_analysed.len())
        ));
        for path in answer.not_analysed.iter().take(MAX_UNKNOWN_LINES) {
            report.push(&format!("  {}", unit.display(path)));
        }
    }
}

fn unknown_list(report: &mut Report, unit: &Unit<'_>, title: &str, rows: &[UsageUnknown]) {
    if rows.is_empty() {
        return;
    }
    report.push(&format!("{title} ({}):", rows.len()));
    for row in rows.iter().take(MAX_UNKNOWN_LINES) {
        report.push(&format!("  {}: {}", unit.display(&row.root), row.reason));
    }
    if rows.len() > MAX_UNKNOWN_LINES {
        report.mark_limited();
        report.push(&format!("  and {} more", rows.len() - MAX_UNKNOWN_LINES));
    }
}

/// Why "no new finding" is not "nothing breaks", or `None` when nothing hides one.
fn caveats(answer: &WhatIfResponse, failed: usize) -> Option<String> {
    let mut why: Vec<String> = Vec::new();
    if !answer.unanalysed.is_empty() {
        why.push("a file could not be read in full".to_string());
    }
    if !answer.dynamic.is_empty() {
        why.push(
            "code that oxabl cannot read can use a changed table or sequence, or reads a field \
             whose data type changes"
                .to_string(),
        );
    }
    if !answer.not_analysed.is_empty() {
        why.push("some affected files were not compared".to_string());
    }
    if failed > 0 {
        why.push("a comparison failed".to_string());
    }
    (!why.is_empty()).then(|| why.join(", and "))
}

/// The text of the files that a call names, read once for each: the open buffer,
/// else the disk.
struct Texts<'u, 'h> {
    unit: &'u Unit<'h>,
    lines: HashMap<PathBuf, Option<Lines>>,
}

impl<'u, 'h> Texts<'u, 'h> {
    fn new(unit: &'u Unit<'h>) -> Self {
        Texts {
            unit,
            lines: HashMap::new(),
        }
    }

    /// `path:line:column` of a finding of the root `root`, in the include that
    /// holds it when the row names one. The place is the file alone when its text
    /// cannot be read.
    fn place(&mut self, root: &Path, row: &DiagnosticRow) -> String {
        let file = row.path.as_deref().unwrap_or(root).to_path_buf();
        let shown = self.unit.display(&file);
        let unit = self.unit;
        let lines = self
            .lines
            .entry(file.clone())
            .or_insert_with(|| unit.read(&file).ok().map(Lines::new));
        match lines {
            Some(lines) => {
                let (line, column) = lines.position(row.span.start);
                format!("{shown}:{line}:{column}")
            }
            None => shown,
        }
    }
}
