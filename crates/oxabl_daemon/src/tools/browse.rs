//! The tools that list what the code declares or does: `outline`,
//! `workspace_symbols` and `explain`.

use std::sync::Arc;

use oxabl_daemon_protocol::{SymbolKind, ToolResult};
use oxabl_pipeline::OutlineSymbol;

use super::text::{Lines, Report};
use super::unit::Unit;
use crate::db::compute_file_effects;
use crate::methods::search_symbols_current;

/// The most symbols a `workspace_symbols` call returns, and its default.
const MAX_SYMBOLS: u32 = 200;
const DEFAULT_SYMBOLS: u32 = 50;

pub(super) fn outline(unit: &Unit<'_>, path: &str) -> Result<ToolResult, String> {
    let file = unit.file(path)?;
    let text = unit.read(&file)?;
    let symbols = oxabl_pipeline::outline(&text)
        .map_err(|panic| format!("the outline of {} failed: {panic}", unit.display(&file)))?;
    let lines = Lines::new(text);
    let mut report = Report::new();
    if symbols.is_empty() {
        report.push(&format!("No declarations in {}.", unit.display(&file)));
        return Ok(report.finish(""));
    }
    report.push(&format!("Declarations in {}:", unit.display(&file)));
    for symbol in &symbols {
        render_symbol(&mut report, &lines, symbol, 0);
    }
    Ok(report.finish("Ask about one file with fewer declarations."))
}

fn render_symbol(report: &mut Report, lines: &Lines, symbol: &OutlineSymbol, depth: usize) {
    let (line, _) = lines.position(symbol.selection_span.start);
    let detail = symbol
        .detail
        .as_deref()
        .map(|detail| format!(" ({detail})"))
        .unwrap_or_default();
    report.push(&format!(
        "{}{} {}{detail}  line {line}",
        "  ".repeat(depth),
        kind_label(&format!("{:?}", symbol.kind)),
        symbol.name
    ));
    if report.is_full() {
        return;
    }
    for child in &symbol.children {
        render_symbol(report, lines, child, depth + 1);
    }
}

/// `TempTable` as `temp-table`.
fn kind_label(debug: &str) -> String {
    let mut label = String::new();
    for (at, ch) in debug.chars().enumerate() {
        if ch.is_uppercase() && at > 0 {
            label.push('-');
        }
        label.extend(ch.to_lowercase());
    }
    label
}

pub(super) fn workspace_symbols(
    unit: &Unit<'_>,
    query: &str,
    limit: Option<u32>,
    exact: bool,
) -> Result<ToolResult, String> {
    let limit = limit.unwrap_or(DEFAULT_SYMBOLS).clamp(1, MAX_SYMBOLS);
    let found = search_symbols_current(unit.host, &unit.root, query, limit as usize, exact)
        .map_err(|error| error.message)?;
    let mut report = Report::new();
    if found.symbols.is_empty() {
        report.push(&format!("No symbol matches `{query}`."));
        return Ok(report.finish(""));
    }
    let shown = found.symbols.len();
    if (found.total_matches as usize) > shown {
        report.push(&format!(
            "{shown} of {} matches (raise `limit`, at most {MAX_SYMBOLS}, or make the query longer):",
            found.total_matches
        ));
        report.mark_limited();
    } else {
        report.push(&format!(
            "{shown} match{}:",
            if shown == 1 { "" } else { "es" }
        ));
    }
    for (row, text) in &found.symbols {
        let kind = match row.kind {
            SymbolKind::File => "program",
            SymbolKind::Class => "class",
            SymbolKind::Interface => "interface",
            SymbolKind::Procedure => "procedure",
            SymbolKind::Function => "function",
            SymbolKind::Table => "table",
            SymbolKind::SharedVariable => "shared-variable",
        };
        let place = match (&row.file, row.span, text) {
            (Some(file), Some(span), Some(text)) => {
                let (line, column) = Lines::new(Arc::clone(text)).position(span.start);
                format!(
                    "{}:{line}:{column}",
                    unit.display(std::path::Path::new(file))
                )
            }
            (Some(file), _, _) => unit.display(std::path::Path::new(file)),
            (None, _, _) => "(database table)".to_string(),
        };
        report.push(&format!("{kind} {}  {place}", row.name));
    }
    Ok(report.finish("Make the query longer."))
}

pub(super) fn explain(
    unit: &Unit<'_>,
    path: &str,
    line: Option<u32>,
) -> Result<ToolResult, String> {
    let file = unit.file(path)?;
    let root_offset = match line {
        Some(line) => Some(line_start(unit, &file, line)?),
        None => None,
    };
    let buffer = unit.buffer(&file);
    let (effects, spelled) = unit.settle(|snapshot| {
        compute_file_effects(&snapshot.db, snapshot.schema, &file, buffer).map(Ok)
    })?;
    let Some(summary) = effects.file(&spelled) else {
        return Err(format!(
            "no effects were produced for {}: its preprocessing failed or it is not a program",
            unit.display(&file)
        ));
    };
    let text = summary
        .explain(&unit.display(&file), root_offset, false)
        .map_err(|error| format!("cannot render the effects: {error}"))?;
    let mut report = Report::new();
    report.push(&text);
    Ok(report.finish("Ask about one routine with `line`."))
}

/// The offset of the first character after the indent of `line`, as `oxabl explain
/// FILE:LINE` takes it.
fn line_start(unit: &Unit<'_>, file: &std::path::Path, line: u32) -> Result<u32, String> {
    if line == 0 {
        return Err("line counts from 1".to_string());
    }
    let text = unit.read(file)?;
    let lines = Lines::new(Arc::clone(&text));
    if line as usize > lines.count() {
        return Err(format!(
            "line {line} is outside the file, which has {} lines",
            lines.count()
        ));
    }
    let start = lines.offset(line, 1)?;
    let indent = text.as_bytes()[start as usize..]
        .iter()
        .take_while(|byte| matches!(byte, b' ' | b'\t' | b'\r'))
        .count();
    let indent = u32::try_from(indent).map_err(|_| "the line is too long".to_string())?;
    Ok(start + indent)
}
