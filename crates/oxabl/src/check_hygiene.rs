//! The rules of the group `rcode` in `oxabl check` of a directory: one
//! judgment of the project, after the files (`docs/design/rcode-hygiene.md`).

use std::path::{Path, PathBuf};

use oxabl_analyze::{CollectedDiagnostic, CollectedDiagnostics, DiagnosticSource};
use oxabl_build::config::BuildWorkspace;
use oxabl_build::hygiene::{Ask, Hygiene, judge};
use oxabl_common::{Diagnostic, canonical_path};
use oxabl_lint::{Registry, rcode};
use oxabl_pipeline::{PipelineConfig, ROOT_FILE_ID};

use super::{CheckJsonFailure, CheckPass, Lines, Unit, report_findings};

/// The rules that some file of the project can report, when `path` is a
/// directory of a project. `None` when there is nothing to judge.
pub(crate) fn wanted(path: &Path, config: &PipelineConfig) -> Option<Ask> {
    if !path.is_dir() || config.config_root.is_none() {
        return None;
    }
    let registry = Registry::builtin_shared();
    let on = |code: &str| {
        registry
            .rule(code)
            .is_some_and(|rule| registry.may_enable(rule, &config.lint_severities))
    };
    let ask = Ask {
        hidden: on(rcode::BL001),
        orphans: on(rcode::BL002),
        stale: on(rcode::BL003),
    };
    (ask.hidden || ask.orphans || ask.stale).then_some(ask)
}

/// The findings on the files below `path`, one unit for each.
pub(crate) fn units(
    pass: &CheckPass<'_>,
    path: &Path,
    config: &PipelineConfig,
    ask: Ask,
) -> Vec<Unit> {
    let Some(root) = config.config_root.as_deref() else {
        return Vec::new();
    };
    let dlc = oxabl_workspace::dlc_sources_from_environment();
    let judged =
        BuildWorkspace::open_with(Some(root), None, dlc.as_deref()).and_then(|workspace| {
            let hygiene = judge(&workspace, config, ask)?;
            Ok((workspace.settings.root, hygiene))
        });
    match judged {
        Ok((root, hygiene)) => report(pass, path, config, &root, hygiene),
        Err(error) => {
            let mut unit = Unit::default();
            unit.output.err(format!("error: {error}\n"));
            unit.failures.push(CheckJsonFailure {
                path: path.display().to_string(),
                reason: error.to_string(),
            });
            vec![unit]
        }
    }
}

fn findings(root: &Path, hygiene: Hygiene) -> Vec<(PathBuf, Diagnostic)> {
    let shown = |path: &Path| {
        let below = path.strip_prefix(root).unwrap_or(path);
        below.to_string_lossy().replace('\\', "/")
    };
    let mut findings = Vec::new();
    for hidden in hygiene.hidden {
        let diagnostic = rcode::shadowed_file(ROOT_FILE_ID, &shown(&hidden.by));
        findings.push((hidden.path, diagnostic));
    }
    for orphan in hygiene.orphans {
        findings.push((orphan.path, rcode::orphan_rcode(ROOT_FILE_ID)));
    }
    for stale in hygiene.stale {
        let diagnostic = rcode::stale_rcode(ROOT_FILE_ID, &shown(&stale.input));
        findings.push((stale.path, diagnostic));
    }
    findings.sort_by(|a, b| a.0.cmp(&b.0));
    findings
}

fn report(
    pass: &CheckPass<'_>,
    path: &Path,
    config: &PipelineConfig,
    root: &Path,
    hygiene: Hygiene,
) -> Vec<Unit> {
    let Ok(checked) = canonical_path(path) else {
        return Vec::new();
    };
    let registry = Registry::builtin_shared();
    let mut units = Vec::new();
    for (file, mut diagnostic) in findings(root, hygiene) {
        // The folder is resolved and the file is not: a link stays where it is.
        let Some((Ok(folder), Some(name))) = file
            .parent()
            .map(|folder| (canonical_path(folder), file.file_name()))
        else {
            continue;
        };
        let resolved = folder.join(name);
        let Ok(below) = resolved.strip_prefix(&checked) else {
            continue;
        };
        let severities = config.lint_severities.for_path(&file);
        let Some(severity) = registry
            .rule(diagnostic.code.0)
            .and_then(|rule| registry.severity_for(rule, &severities))
        else {
            continue;
        };
        diagnostic.severity = severity;
        let collected = vec![CollectedDiagnostic {
            diagnostic,
            source: DiagnosticSource::Lint,
        }];
        let mut unit = Unit::default();
        // No text: r-code is not text, and a finding is about the whole file.
        report_findings(
            pass,
            &path.join(below).display().to_string(),
            &file,
            &Lines::new(String::new()),
            CollectedDiagnostics::new(collected),
            None,
            &mut unit,
        );
        units.push(unit);
    }
    units
}
