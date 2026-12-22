//! `oxabl check --format sarif|github`: the report of a run in the formats a CI
//! system reads.
//!
//! Both are made from the report that `--json` prints, so the three always hold
//! the same findings. The report counts byte offsets; these formats count lines
//! and UTF-16 code units, so each file with a finding is read once more.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use oxabl_common::SourceMap;
use oxabl_lint::{Registry, Rule};
use oxabl_workspace::SourceDecoding;
use serde_json::{Value, json};

use super::{
    CheckJsonDiagnostic, CheckJsonIncluders, CheckJsonRelated, CheckJsonReport, CheckJsonSpan,
    canonical_or_self, read_source,
};
use crate::baseline;

const INFORMATION_URI: &str = "https://github.com/oxabl-project/oxabl";
const SCHEMA_URI: &str =
    "https://docs.oasis-open.org/sarif/sarif/v2.1.0/errata01/os/schemas/sarif-schema-2.1.0.json";
/// The `uriBaseId` of a path below the workspace root.
const ROOT_ID: &str = "%SRCROOT%";

/// One finding of the report, whichever list it came from.
struct Item<'a> {
    path: &'a str,
    code: &'a str,
    severity: &'a str,
    source: &'a str,
    message: &'a str,
    help: Option<&'a str>,
    /// In the bytes of `path`; `None` when the position is in another text.
    span: Option<&'a CheckJsonSpan>,
    related: &'a [CheckJsonRelated],
    row: Option<&'a CheckJsonDiagnostic>,
    includers: Option<&'a CheckJsonIncluders>,
    /// For a finding in an include: the checked files whose units have it.
    roots: Vec<&'a str>,
}

/// The findings of `report`. A finding in an include is one item, whatever the
/// number of programs that include the file, as `--summary` counts it.
fn items(report: &CheckJsonReport) -> Vec<Item<'_>> {
    let mut items: Vec<Item<'_>> = report
        .diagnostics
        .iter()
        .map(|row| Item {
            path: &row.path,
            code: &row.code,
            severity: row.severity,
            source: row.source,
            message: &row.message,
            help: row.help.as_deref(),
            span: row.start.as_ref().map(|_| &row.span),
            related: &row.related,
            row: Some(row),
            includers: row.includers.as_ref(),
            roots: Vec::new(),
        })
        .collect();
    if report.include_diagnostics.is_empty() {
        return items;
    }
    type Key<'a> = (PathBuf, &'a str, u32, u32, &'a str);
    fn key<'a>(path: &str, code: &'a str, span: &CheckJsonSpan, message: &'a str) -> Key<'a> {
        (
            canonical_or_self(Path::new(path)),
            code,
            span.start,
            span.end,
            message,
        )
    }
    // The include's own run can report the same finding.
    let own: HashSet<Key<'_>> = report
        .diagnostics
        .iter()
        .map(|row| key(&row.path, &row.code, &row.span, &row.message))
        .collect();
    let mut merged: HashMap<Key<'_>, usize> = HashMap::new();
    for row in &report.include_diagnostics {
        let found = key(&row.path, &row.code, &row.span, &row.message);
        if own.contains(&found) {
            continue;
        }
        let at = *merged.entry(found).or_insert_with(|| {
            items.push(Item {
                path: &row.path,
                code: &row.code,
                severity: row.severity,
                source: row.source,
                message: &row.message,
                help: row.help.as_deref(),
                span: row.start.as_ref().map(|_| &row.span),
                related: &row.related,
                row: None,
                includers: None,
                roots: Vec::new(),
            });
            items.len() - 1
        });
        if !items[at].roots.contains(&&*row.root) {
            items[at].roots.push(&row.root);
        }
    }
    items
}

/// The message, with the help line and, for a finding in an include, the units.
fn text_of(item: &Item<'_>) -> String {
    let mut text = item.message.to_string();
    if let Some((first, rest)) = item.roots.split_first() {
        match rest.len() {
            0 => text.push_str(&format!(" (in the compilation unit of {first})")),
            n => text.push_str(&format!(
                " (in the compilation units of {first} and {n} more)"
            )),
        }
    }
    if let Some(help) = item.help {
        text.push('\n');
        text.push_str(help);
    }
    text
}

/// A range in lines and UTF-16 code units, all from 1; the end is exclusive.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Region {
    start_line: usize,
    start_column: usize,
    end_line: usize,
    end_column: usize,
}

/// The line and UTF-16 column of byte `at` of `text`, whose lines `map` holds.
fn locate(text: &str, map: &SourceMap, at: u32) -> (usize, usize) {
    let mut at = (at as usize).min(text.len());
    while !text.is_char_boundary(at) {
        at -= 1;
    }
    // Between the `\r` and the `\n` of a line end is the end of the line.
    if text[..at].ends_with('\r') && text[at..].starts_with('\n') {
        at -= 1;
    }
    let (line, byte_column) = map.lookup(at);
    let line_start = at - (byte_column - 1);
    (line, text[line_start..at].encode_utf16().count() + 1)
}

/// The source texts and path spellings of the files that the report names,
/// each worked out once.
struct Files {
    decoding: SourceDecoding,
    texts: HashMap<String, Option<(String, SourceMap)>>,
}

impl Files {
    fn new(decoding: SourceDecoding) -> Self {
        Files {
            decoding,
            texts: HashMap::new(),
        }
    }

    /// `span` of the file at `path`, or `None` when the file cannot be read.
    fn region(&mut self, path: &str, span: &CheckJsonSpan) -> Option<Region> {
        if !self.texts.contains_key(path) {
            let text = read_source(Path::new(path), self.decoding).ok();
            let entry = text.map(|text| {
                let map = SourceMap::new(&text);
                (text, map)
            });
            self.texts.insert(path.to_string(), entry);
        }
        let (text, map) = self.texts.get(path)?.as_ref()?;
        let (start_line, start_column) = locate(text, map, span.start);
        let (end_line, end_column) = locate(text, map, span.end.max(span.start));
        Some(Region {
            start_line,
            start_column,
            end_line,
            end_column,
        })
    }
}

/// Percent-encode a `/`-separated path: every byte outside the unreserved set.
fn encode(path: &str) -> String {
    let mut out = String::with_capacity(path.len());
    for byte in path.bytes() {
        if byte.is_ascii_alphanumeric() || b"-._~/".contains(&byte) {
            out.push(byte as char);
        } else {
            out.push_str(&format!("%{byte:02X}"));
        }
    }
    out
}

/// The `file:` URI of an absolute path, in the Unix form or a Windows one.
fn file_uri(path: &str) -> String {
    let path = path.replace('\\', "/");
    // A canonical Windows path has a verbatim prefix.
    let path = match path.strip_prefix("//?/UNC/") {
        Some(share) => format!("//{share}"),
        None => path.strip_prefix("//?/").unwrap_or(&path).to_string(),
    };
    // The server of a UNC path is the authority of the URI.
    if let Some(share) = path.strip_prefix("//") {
        return format!("file://{}", encode(share));
    }
    match path.as_bytes() {
        // A drive letter keeps its colon.
        [drive, b':', ..] if drive.is_ascii_alphabetic() => {
            format!("file:///{}:{}", *drive as char, encode(&path[2..]))
        }
        _ => format!("file://{}", encode(&path)),
    }
}

/// The SARIF `artifactLocation` of each path, relative to the workspace root
/// when the file is below it.
struct Locations<'a> {
    root: &'a Path,
    found: HashMap<String, Value>,
}

impl Locations<'_> {
    fn of(&mut self, path: &str) -> Value {
        if let Some(found) = self.found.get(path) {
            return found.clone();
        }
        let file = Path::new(path);
        let found = match baseline::relative_path(self.root, file) {
            Some(relative) => json!({ "uri": encode(&relative), "uriBaseId": ROOT_ID }),
            None => json!({ "uri": file_uri(&canonical_or_self(file).to_string_lossy()) }),
        };
        self.found.insert(path.to_string(), found.clone());
        found
    }
}

/// The SARIF `level` of a diagnostic severity.
fn level(severity: &str) -> &'static str {
    match severity {
        "error" => "error",
        "warning" => "warning",
        _ => "note",
    }
}

fn region_json(region: Region) -> Value {
    json!({
        "startLine": region.start_line,
        "startColumn": region.start_column,
        "endLine": region.end_line,
        "endColumn": region.end_column,
    })
}

struct Sarif<'a> {
    files: Files,
    locations: Locations<'a>,
}

impl Sarif<'_> {
    fn physical(&mut self, path: &str, span: Option<&CheckJsonSpan>) -> Value {
        let mut physical = json!({ "artifactLocation": self.locations.of(path) });
        if let Some(region) = span.and_then(|span| self.files.region(path, span)) {
            physical["region"] = region_json(region);
        }
        physical
    }

    fn result(&mut self, item: &Item<'_>, rule_index: usize) -> Value {
        let mut result = json!({
            "ruleId": item.code,
            "ruleIndex": rule_index,
            "level": level(item.severity),
            "message": { "text": text_of(item) },
            "locations": [{ "physicalLocation": self.physical(item.path, item.span) }],
        });
        if let Some(print) = item.row.and_then(|row| row.fingerprint.as_ref()) {
            result["partialFingerprints"] = json!({ "oxablFinding/v1": print });
        }
        if !item.related.is_empty() {
            let related = item.related.iter().enumerate().map(|(id, related)| {
                let span = related.start.as_ref().map(|_| &related.span);
                json!({
                    "id": id,
                    "physicalLocation": self.physical(&related.path, span),
                    "message": { "text": related.message },
                })
            });
            result["relatedLocations"] = related.collect();
        }
        let fixes: Vec<Value> = item
            .row
            .into_iter()
            .flat_map(|row| &row.fixes)
            .filter_map(|fix| self.fix(fix))
            .collect();
        if !fixes.is_empty() {
            result["fixes"] = fixes.into();
        }
        if let Some(includers) = item.includers {
            result["properties"] = json!({ "includers": includers });
        } else if !item.roots.is_empty() {
            result["properties"] = json!({ "roots": item.roots });
        }
        result
    }

    /// A quick fix, or `None` when a file it edits cannot be read.
    fn fix(&mut self, fix: &super::CheckJsonFix) -> Option<Value> {
        let mut changes: Vec<(&str, Vec<Value>)> = Vec::new();
        for edit in &fix.edits {
            let region = self.files.region(&edit.path, &edit.span)?;
            let replacement = json!({
                "deletedRegion": region_json(region),
                "insertedContent": { "text": edit.new_text },
            });
            match changes.iter_mut().find(|(path, _)| *path == edit.path) {
                Some((_, replacements)) => replacements.push(replacement),
                None => changes.push((&edit.path, vec![replacement])),
            }
        }
        let changes: Vec<Value> = changes
            .into_iter()
            .map(|(path, replacements)| {
                json!({
                    "artifactLocation": self.locations.of(path),
                    "replacements": replacements,
                })
            })
            .collect();
        Some(json!({ "description": { "text": fix.title }, "artifactChanges": changes }))
    }

    /// A problem of the run that is not a finding.
    fn notification(
        &mut self,
        level: &str,
        text: &str,
        path: Option<&str>,
        span: Option<&CheckJsonSpan>,
    ) -> Value {
        let mut notification = json!({ "level": level, "message": { "text": text } });
        if let Some(path) = path {
            notification["locations"] = json!([{ "physicalLocation": self.physical(path, span) }]);
        }
        notification
    }
}

fn rule_descriptor(rule: &dyn Rule) -> Value {
    let meta = rule.meta();
    let mut tags = vec![meta.group];
    if meta.stability == oxabl_lint::Stability::Preview {
        tags.push("preview");
    }
    let mut descriptor = json!({
        "id": meta.code,
        "name": meta.name,
        "shortDescription": { "text": meta.description },
        "help": { "text": meta.help.unwrap_or(meta.description) },
        "defaultConfiguration": { "level": level(meta.default_severity.as_str()) },
        "properties": { "tags": tags },
    });
    // Code scanning shows a rule as a security alert when it has this property.
    if let Some(severity) = meta.security_severity {
        descriptor["properties"]["security-severity"] = json!(severity.score());
    }
    descriptor
}

/// Every rule of the registry, then one bare entry for each other code a
/// finding has (parse, semantic and preprocessor errors), with each code's
/// place in the list.
fn rules<'a>(items: &[Item<'a>]) -> (Vec<Value>, HashMap<&'a str, usize>) {
    let registry = Registry::builtin_shared();
    let mut rules: Vec<Value> = Vec::new();
    let mut known: HashMap<&str, usize> = HashMap::new();
    for rule in registry.rules() {
        known.insert(rule.meta().code, rules.len());
        rules.push(rule_descriptor(rule));
    }
    let mut others: Vec<(&str, &str, &str)> = items
        .iter()
        .filter(|item| !known.contains_key(item.code))
        .map(|item| (item.code, item.source, item.severity))
        .collect();
    others.sort_unstable();
    others.dedup_by_key(|other| other.0);
    let mut index = HashMap::new();
    for item in items {
        if let Some(at) = known.get(item.code) {
            index.insert(item.code, *at);
        }
    }
    for (code, source, severity) in others {
        index.insert(code, rules.len());
        rules.push(json!({
            "id": code,
            "shortDescription": { "text": format!("oxabl {source} diagnostic {code}") },
            "defaultConfiguration": { "level": level(severity) },
        }));
    }
    (rules, index)
}

/// The directory that the paths of a run over `target` are relative to: the
/// workspace root, or the current directory when no `oxabl.toml` names one.
pub(super) fn root_of(target: &Path) -> PathBuf {
    let target = std::path::absolute(target).unwrap_or_else(|_| target.to_path_buf());
    let start = if target.is_dir() {
        target.as_path()
    } else {
        target.parent().unwrap_or(&target)
    };
    oxabl_workspace::find_workspace_root(start)
        .or_else(|| std::env::current_dir().ok())
        .unwrap_or_else(|| start.to_path_buf())
}

/// The report as one SARIF 2.1.0 log with one run. `root` is the workspace
/// root, which the paths are relative to; `warnings` are those of `oxabl.toml`.
pub(super) fn sarif(
    report: &CheckJsonReport,
    root: &Path,
    decoding: SourceDecoding,
    warnings: &[String],
) -> Value {
    let mut writer = Sarif {
        files: Files::new(decoding),
        locations: Locations {
            root,
            found: HashMap::new(),
        },
    };
    let items = items(report);
    let (rules, index) = rules(&items);
    let results: Vec<Value> = items
        .iter()
        .map(|item| writer.result(item, index[item.code]))
        .collect();

    let mut notifications = Vec::new();
    for warning in warnings {
        notifications.push(writer.notification("warning", warning, None, None));
    }
    for failure in &report.failures {
        let path = Some(failure.path.as_str());
        notifications.push(writer.notification("error", &failure.reason, path, None));
    }
    for row in &report.preproc {
        let span = row.start.as_ref().map(|_| &row.span);
        let text = format!("{} {}", row.code, row.message);
        notifications.push(writer.notification("warning", &text, Some(&row.path), span));
    }
    for path in &report.format.drifted {
        let text = "the file would be reformatted; run `oxabl format`";
        notifications.push(writer.notification("error", text, Some(path), None));
    }
    if let Some(baseline) = &report.baseline {
        for entry in &baseline.stale_entries {
            let file = baseline.root.join(&entry.path);
            let path = file.to_string_lossy();
            let text = stale_text(entry);
            notifications.push(writer.notification("error", &text, Some(&path), None));
        }
    }

    let mut invocation = json!({ "executionSuccessful": report.failures.is_empty() });
    if !notifications.is_empty() {
        invocation["toolExecutionNotifications"] = notifications.into();
    }
    let root_uri = file_uri(&canonical_or_self(root).to_string_lossy());
    let root_uri = format!("{}/", root_uri.trim_end_matches('/'));
    json!({
        "$schema": SCHEMA_URI,
        "version": "2.1.0",
        "runs": [{
            "tool": { "driver": {
                "name": "oxabl",
                "version": env!("CARGO_PKG_VERSION"),
                "semanticVersion": env!("CARGO_PKG_VERSION"),
                "informationUri": INFORMATION_URI,
                "rules": rules,
            } },
            "columnKind": "utf16CodeUnits",
            "originalUriBaseIds": { ROOT_ID: { "uri": root_uri } },
            "invocations": [invocation],
            "results": results,
        }],
    })
}

fn stale_text(entry: &baseline::Entry) -> String {
    format!(
        "stale baseline entry: {} {} is fixed; run `oxabl check` with --update-baseline",
        entry.code, entry.message
    )
}

/// The data of a workflow command.
fn escape_data(text: &str) -> String {
    text.replace('%', "%25")
        .replace('\r', "%0D")
        .replace('\n', "%0A")
}

/// The value of a property of a workflow command.
fn escape_property(text: &str) -> String {
    escape_data(text).replace(':', "%3A").replace(',', "%2C")
}

/// The order of the annotation types. GitHub shows only some of each type, and
/// the errors come first.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Level {
    Error,
    Warning,
    Notice,
}

impl Level {
    fn of(severity: &str) -> Self {
        match severity {
            "error" => Level::Error,
            "warning" => Level::Warning,
            _ => Level::Notice,
        }
    }

    fn command(self) -> &'static str {
        match self {
            Level::Error => "error",
            Level::Warning => "warning",
            Level::Notice => "notice",
        }
    }
}

fn annotation(
    level: Level,
    file: &str,
    region: Option<Region>,
    title: &str,
    message: &str,
) -> (Level, String) {
    let mut line = format!("::{} file={}", level.command(), escape_property(file));
    if let Some(r) = region {
        line.push_str(&format!(",line={}", r.start_line));
        // GitHub takes columns only for a range on one line.
        if r.start_line == r.end_line {
            line.push_str(&format!(
                ",col={},endLine={},endColumn={}",
                r.start_column, r.end_line, r.end_column
            ));
        } else {
            line.push_str(&format!(",endLine={}", r.end_line));
        }
    }
    line.push_str(&format!(
        ",title={}::{}\n",
        escape_property(title),
        escape_data(message)
    ));
    (level, line)
}

/// The path GitHub knows a file by: relative to the checkout of the job, else
/// to the workspace root, else as `check` spells it.
fn github_path(roots: &[&Path], path: &str) -> String {
    roots
        .iter()
        .find_map(|root| baseline::relative_path(root, Path::new(path)))
        .unwrap_or_else(|| path.to_string())
}

/// The report as GitHub workflow commands, one annotation for each line,
/// errors before warnings.
pub(super) fn github(report: &CheckJsonReport, root: &Path, decoding: SourceDecoding) -> String {
    let checkout = std::env::var_os("GITHUB_WORKSPACE")
        .filter(|value| !value.is_empty())
        .map(PathBuf::from);
    let roots: Vec<&Path> = checkout
        .iter()
        .map(PathBuf::as_path)
        .chain([root])
        .collect();
    let mut spelled: HashMap<String, String> = HashMap::new();
    let mut spell = |path: &str| {
        spelled
            .entry(path.to_string())
            .or_insert_with(|| github_path(&roots, path))
            .clone()
    };
    let mut files = Files::new(decoding);
    let mut lines = Vec::new();
    for failure in &report.failures {
        let file = spell(&failure.path);
        lines.push(annotation(
            Level::Error,
            &file,
            None,
            "oxabl",
            &failure.reason,
        ));
    }
    for item in items(report) {
        let region = item.span.and_then(|span| files.region(item.path, span));
        let title = match Registry::builtin_shared().rule(item.code) {
            Some(rule) => format!("{} {}", item.code, rule.meta().name),
            None => item.code.to_string(),
        };
        let file = spell(item.path);
        let level = Level::of(item.severity);
        lines.push(annotation(level, &file, region, &title, &text_of(&item)));
    }
    for path in &report.format.drifted {
        let message = "the file would be reformatted; run `oxabl format`";
        let file = spell(path);
        lines.push(annotation(Level::Error, &file, None, "format", message));
    }
    if let Some(baseline) = &report.baseline {
        for entry in &baseline.stale_entries {
            let file = spell(&baseline.root.join(&entry.path).to_string_lossy());
            let title = "stale baseline entry";
            let message = stale_text(entry);
            lines.push(annotation(Level::Error, &file, None, title, &message));
        }
    }
    // A stable sort: the order of the report stays within one type.
    lines.sort_by_key(|(level, _)| *level);
    lines.into_iter().map(|(_, line)| line).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_file_uri_knows_drive_letters_and_unc_paths() {
        for (path, uri) in [
            ("/w s/repo#1", "file:///w%20s/repo%231"),
            ("C:\\src\\my repo", "file:///C:/src/my%20repo"),
            ("\\\\?\\C:\\src", "file:///C:/src"),
            ("\\\\server\\share\\a.p", "file://server/share/a.p"),
            ("\\\\?\\UNC\\server\\share", "file://server/share"),
        ] {
            assert_eq!(file_uri(path), uri, "{path}");
        }
    }

    #[test]
    fn a_position_counts_utf16_units_and_leaves_out_the_line_end() {
        let text = "a\r\nb\u{1F600}c\r\n";
        let map = SourceMap::new(text);
        let c = text.find('c').unwrap() as u32;
        assert_eq!(locate(text, &map, c), (2, 4));
        // After the `\r`, before the `\n`.
        assert_eq!(locate(text, &map, c + 2), (2, 5));
        assert_eq!(locate(text, &map, 2), (1, 2));
        assert_eq!(locate(text, &map, 999), (3, 1));
    }

    #[test]
    fn a_workflow_command_escapes_its_data_and_its_properties() {
        assert_eq!(escape_data("50%\r\n:,"), "50%25%0D%0A:,");
        assert_eq!(escape_property("50%\r\n:,"), "50%25%0D%0A%3A%2C");
    }
}
