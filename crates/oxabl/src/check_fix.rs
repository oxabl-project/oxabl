//! `oxabl check --fix`: apply the preferred fix of each reported finding and
//! write the files (`docs/design/quick-fixes.md`, "`oxabl check --fix`").
//!
//! The fix phase runs on an analysis of its own. It reads the rows of that
//! analysis, which are the findings the run reports (a baselined finding is not
//! a row, and the fixes of a file that another unit includes are already
//! dropped), applies the fixes of each file together or not at all, and writes
//! the files that it can. The ordinary analysis then runs on the files as they
//! are on disk, so its findings, its format channel and its exit code describe
//! what a person finds after the run.

use std::path::Path;

use oxabl_pipeline::LintPipeline;
use oxabl_pipeline::fix::{FixRequest, Replacement, apply_fixes};
use oxabl_workspace::SourceDecoding;
use serde::Serialize;

use crate::{CheckJsonDiagnostic, CheckJsonFailure, Totals, write_atomic};

/// What `--fix` may change.
pub(crate) struct Mode {
    /// The codes of the rules whose fixes are applied. Empty: every rule.
    pub only: Vec<&'static str>,
}

impl Mode {
    fn allows(&self, code: &str) -> bool {
        self.only.is_empty() || self.only.contains(&code)
    }
}

/// The codes that `--fix-only` names, each a code or a kebab-case rule name.
/// An unknown name is an error that lists it.
pub(crate) fn resolve_only(names: &[String]) -> Result<Vec<&'static str>, String> {
    let registry = oxabl_lint::Registry::builtin_shared();
    let mut codes = Vec::new();
    for name in names {
        let found = registry.rules().map(|rule| rule.meta()).find(|meta| {
            meta.code.eq_ignore_ascii_case(name) || meta.name.eq_ignore_ascii_case(name)
        });
        match found {
            Some(meta) => codes.push(meta.code),
            None => return Err(format!("--fix-only: no rule named `{name}`")),
        }
    }
    Ok(codes)
}

/// What the fix phase did, for the `not fixed` and `fixed` lines and the JSON
/// report.
#[derive(Default)]
pub(crate) struct Report {
    /// Each written file and the number of fixes in it.
    fixed: Vec<(String, usize)>,
    /// Each file with fixes that was left as it is, and why.
    not_fixed: Vec<(String, String)>,
    /// Failures of the run: a defect, or a file that could not be written.
    pub failures: Vec<CheckJsonFailure>,
}

/// The `fix` object of the JSON report.
#[derive(Serialize)]
pub(crate) struct JsonReport {
    fixed: Vec<JsonFixed>,
    not_fixed: Vec<JsonNotFixed>,
}

#[derive(Serialize)]
struct JsonFixed {
    path: String,
    fixes: usize,
}

#[derive(Serialize)]
struct JsonNotFixed {
    path: String,
    reason: String,
}

impl Report {
    /// One line on stderr for each file with fixes, in file order.
    pub(crate) fn print(&self) {
        let mut lines: Vec<(&str, String)> = Vec::new();
        for (path, fixes) in &self.fixed {
            let noun = if *fixes == 1 { "fix" } else { "fixes" };
            lines.push((path, format!("fixed {path}: {fixes} {noun}")));
        }
        for (path, reason) in &self.not_fixed {
            lines.push((path, format!("not fixed {path}: {reason}")));
        }
        for (_, line) in lines {
            eprintln!("{line}");
        }
    }

    pub(crate) fn json(&self) -> JsonReport {
        JsonReport {
            fixed: self
                .fixed
                .iter()
                .map(|(path, fixes)| JsonFixed {
                    path: path.clone(),
                    fixes: *fixes,
                })
                .collect(),
            not_fixed: self
                .not_fixed
                .iter()
                .map(|(path, reason)| JsonNotFixed {
                    path: path.clone(),
                    reason: reason.clone(),
                })
                .collect(),
        }
    }
}

/// The preferred fixes of the rows of one file, as requests for the engine.
/// Only the fixes of a rule that `mode` allows.
fn requests(rows: &[&CheckJsonDiagnostic], mode: &Mode) -> Vec<FixRequest> {
    rows.iter()
        .filter(|row| mode.allows(&row.code))
        .filter_map(|row| {
            let fix = row.fixes.iter().find(|fix| fix.preferred)?;
            Some(FixRequest {
                rule: row.code.clone(),
                finding_start: row.span.start as usize,
                title: fix.title.clone(),
                edits: fix
                    .edits
                    .iter()
                    .map(|edit| Replacement {
                        start: edit.span.start as usize,
                        end: edit.span.end as usize,
                        new_text: edit.new_text.clone(),
                    })
                    .collect(),
            })
        })
        .collect()
}

/// Fix each file of `totals` that has preferred fixes.
pub(crate) fn apply(
    mode: &Mode,
    totals: &Totals,
    lint: &LintPipeline<'_>,
    decoding: SourceDecoding,
) -> Report {
    let mut report = Report::default();
    let mut rows = totals.diagnostics.iter();
    for (file, count) in &totals.row_files {
        let rows: Vec<&CheckJsonDiagnostic> = rows.by_ref().take(*count).collect();
        let (Some(file), Some(source)) =
            (file, file.as_ref().and_then(|f| totals.fix_sources.get(f)))
        else {
            continue;
        };
        let requests = requests(&rows, mode);
        let Some(display) = rows.first().map(|row| row.path.clone()) else {
            continue;
        };
        if requests.is_empty() {
            continue;
        }
        let target = Target {
            file,
            display: &display,
            source,
        };
        fix_file(&mut report, lint, decoding, &target, requests);
    }
    report
}

/// The file to fix: its path, the path as the report spells it, and the text
/// that the findings came from.
#[derive(Clone, Copy)]
struct Target<'a> {
    file: &'a Path,
    display: &'a str,
    source: &'a str,
}

/// Fix one file: apply, check the fixed text, and write it. A refusal leaves
/// the file as it is and says why in `report`.
fn fix_file(
    report: &mut Report,
    lint: &LintPipeline<'_>,
    decoding: SourceDecoding,
    target: &Target<'_>,
    requests: Vec<FixRequest>,
) {
    let Target {
        file,
        display,
        source,
    } = *target;
    let applied = match oxabl_common::catch_panic(|| apply_fixes(source, source, requests)) {
        Ok(Ok(applied)) => applied,
        Ok(Err(refusal)) => {
            report
                .not_fixed
                .push((display.to_string(), refusal.reason().to_string()));
            return;
        }
        Err(panic) => {
            eprintln!("error: fixing failed on {display}: {panic}");
            report.failures.push(CheckJsonFailure {
                path: display.to_string(),
                reason: panic.to_string(),
            });
            return;
        }
    };
    if let Some(reason) = still_wrong(lint, file, &applied) {
        report
            .not_fixed
            .push((display.to_string(), reason.to_string()));
        return;
    }
    oxabl_common::hold_if_injected(oxabl_common::panic_sites::FIX_WRITE, source);
    let stored = match decoding.read_file(file) {
        Ok(stored) => stored,
        Err(e) => {
            eprintln!("error: cannot read {display}: {e}");
            report.failures.push(CheckJsonFailure {
                path: display.to_string(),
                reason: format!("cannot read: {e}"),
            });
            return;
        }
    };
    if stored.text != source {
        report.not_fixed.push((
            display.to_string(),
            "the file changed on disk during the run".to_string(),
        ));
        return;
    }
    if let Err(e) = stored
        .encode(&applied.text)
        .and_then(|bytes| write_atomic(file, &bytes))
    {
        eprintln!("error: cannot write {display}: {e}");
        report.failures.push(CheckJsonFailure {
            path: display.to_string(),
            reason: format!("cannot write: {e}"),
        });
        return;
    }
    report.fixed.push((display.to_string(), applied.fixes));
}

/// Analyse the fixed text again: it must parse, and no fixed finding may be
/// there again. Other findings may come and go. `None` when the text is fine.
fn still_wrong(
    lint: &LintPipeline<'_>,
    file: &Path,
    applied: &oxabl_pipeline::fix::Applied,
) -> Option<&'static str> {
    let result = lint.with_file(file).run(&applied.text);
    if result.failure().is_some() {
        return Some("the fixed text cannot be analysed");
    }
    if result
        .by_source(oxabl_analyze::DiagnosticSource::Parse)
        .next()
        .is_some()
    {
        return Some("the fixed text does not parse");
    }
    let again = result.all().any(|found| {
        applied.resolved.iter().any(|(rule, start)| {
            found.diagnostic.code.0 == rule.as_str()
                && found.diagnostic.span.span.start as usize == *start
        })
    });
    again.then_some("a fixed finding is still reported")
}
