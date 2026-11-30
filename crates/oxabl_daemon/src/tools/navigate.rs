//! The tools that answer about the name at a position: `definition`, `hover` and
//! `references`.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::AtomicBool;

use oxabl_ast::Span;
use oxabl_daemon_protocol::ToolResult;

use super::text::{Lines, Report};
use super::unit::Unit;
use crate::db::{NavigationAnswer, NavigationQuery, compute_navigation};
use crate::references::{ReferenceError, ReferenceQuery, answer_references};

/// A place the tools were asked about: the file, its text, and the byte offset.
struct Asked {
    file: PathBuf,
    offset: u32,
    line: u32,
    column: u32,
}

fn asked(unit: &Unit<'_>, path: &str, line: u32, column: u32) -> Result<Asked, String> {
    let file = unit.file(path)?;
    let text = unit.read(&file)?;
    let offset = Lines::new(text).offset(line, column)?;
    Ok(Asked {
        file,
        offset,
        line,
        column,
    })
}

fn navigate(
    unit: &Unit<'_>,
    at: &Asked,
    query: &NavigationQuery,
) -> Result<NavigationAnswer, String> {
    unit.settle(|snapshot| {
        compute_navigation(
            &snapshot.db,
            snapshot.schema,
            &at.file,
            snapshot.overlay.clone(),
            query,
        )
        .map(|answer| {
            answer.map_err(|reason| format!("{} gives no answer: {reason}", unit.display(&at.file)))
        })
    })
}

pub(super) fn definition(
    unit: &Unit<'_>,
    path: &str,
    line: u32,
    column: u32,
) -> Result<ToolResult, String> {
    let at = asked(unit, path, line, column)?;
    let query = NavigationQuery::Definition {
        file: at.file.clone(),
        offset: at.offset,
    };
    let answer = navigate(unit, &at, &query)?;
    let mut report = Report::new();
    if answer.definitions.is_empty() {
        report.push(&format!(
            "No definition found for the name at {}:{}:{}.",
            unit.display(&at.file),
            at.line,
            at.column
        ));
        return Ok(report.finish(""));
    }
    let mut places = Places::new(unit, &answer.texts);
    report.push(&format!(
        "{} definition{}:",
        answer.definitions.len(),
        if answer.definitions.len() == 1 {
            ""
        } else {
            "s"
        }
    ));
    for target in &answer.definitions {
        report.push(&places.describe(&target.path, target.span));
    }
    Ok(report.finish("Ask about a narrower name."))
}

pub(super) fn hover(
    unit: &Unit<'_>,
    path: &str,
    line: u32,
    column: u32,
) -> Result<ToolResult, String> {
    let at = asked(unit, path, line, column)?;
    let buffer = unit.buffer(&at.file);
    let query = NavigationQuery::Hover {
        file: at.file.clone(),
        offset: at.offset,
        buffer,
    };
    let answer = navigate(unit, &at, &query)?;
    let mut report = Report::new();
    match answer.hover {
        Some((_, hover)) => {
            report.push(&hover.contents);
        }
        None => {
            report.push(&format!(
                "No information for the name at {}:{}:{}.",
                unit.display(&at.file),
                at.line,
                at.column
            ));
        }
    }
    Ok(report.finish(""))
}

pub(super) fn references(
    unit: &Unit<'_>,
    path: &str,
    line: u32,
    column: u32,
    include_declaration: bool,
) -> Result<ToolResult, String> {
    let at = asked(unit, path, line, column)?;
    let query = ReferenceQuery::References {
        file: at.file.clone(),
        offset: at.offset,
        include_declaration,
    };
    let cancel = AtomicBool::new(false);
    // No snapshot is held here: the search takes its own.
    let answer = unit.attempts(|| {
        match answer_references(unit.host, &unit.root, &at.file, &query, &cancel) {
            Ok(answer) => Some(Ok(answer)),
            // An edit replaced the unit that asked: read again.
            Err(ReferenceError::Modified) => None,
            Err(ReferenceError::Failed(reason)) => Some(Err(format!(
                "{} gives no answer: {reason}",
                unit.display(&at.file)
            ))),
            Err(ReferenceError::Cancelled) => Some(Err("the search was cancelled".to_string())),
        }
    })?;
    let mut report = Report::new();
    if !answer.resolved {
        report.push(&format!(
            "The name at {}:{}:{} refers to nothing that references can follow.",
            unit.display(&at.file),
            at.line,
            at.column
        ));
    } else {
        let mut places = Places::new(unit, &answer.texts);
        report.push(&format!(
            "{} reference{}:",
            answer.locations.len(),
            if answer.locations.len() == 1 { "" } else { "s" }
        ));
        for target in &answer.locations {
            report.push(&places.describe(&target.path, target.span));
        }
    }
    for gap in &answer.gaps {
        report.push(&format!("incomplete: {}", gap.reason));
    }
    Ok(report.finish("Ask about a name that has fewer uses."))
}

/// Describes places: `file:line:column` and the line of source there. Each file's
/// lines are built once.
struct Places<'a> {
    unit: &'a Unit<'a>,
    texts: &'a HashMap<PathBuf, Arc<str>>,
    lines: HashMap<PathBuf, Option<Lines>>,
}

impl<'a> Places<'a> {
    fn new(unit: &'a Unit<'a>, texts: &'a HashMap<PathBuf, Arc<str>>) -> Self {
        Places {
            unit,
            texts,
            lines: HashMap::new(),
        }
    }

    fn describe(&mut self, path: &Path, span: Option<Span>) -> String {
        let name = self.unit.display(path);
        let Some(span) = span else {
            return name;
        };
        let lines = self.lines.entry(path.to_path_buf()).or_insert_with(|| {
            let text = match self.texts.get(path) {
                Some(text) => Some(Arc::clone(text)),
                None => self.unit.read(path).ok(),
            };
            text.map(Lines::new)
        });
        let Some(lines) = lines else {
            return name;
        };
        let (line, column) = lines.position(span.start);
        format!("{name}:{line}:{column}  {}", lines.line(line).trim())
    }
}
