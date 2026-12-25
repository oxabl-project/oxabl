use std::fmt;

use crate::{FileId, FileSpan, SourceMap};

/// Severity level for a diagnostic.
///
/// Serializes (under the `serde` feature) to a lowercase string —
/// `"error"`/`"warning"`/`"info"`/`"hint"` — matching the diagnostic wire
/// shape shared across clients.
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[cfg_attr(feature = "serde", serde(rename_all = "lowercase"))]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Severity {
    Error,
    Warning,
    Info,
    Hint,
}

impl Severity {
    /// The lowercase wire spelling — `"error"`, `"warning"`, `"info"`, `"hint"`.
    /// This is the non-serde way to get the same string the `serde` derive
    /// produces, so text rendering doesn't need `format!("{:?}").to_lowercase()`.
    pub fn as_str(&self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Info => "info",
            Severity::Hint => "hint",
        }
    }
}

impl fmt::Display for Severity {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

/// Machine-readable diagnostic code (e.g. `"ABL0001"`, `"PARSE001"`).
///
/// Serializes as its inner string (newtype), so a `DiagnosticCode` becomes
/// `"PARSE001"` rather than a wrapper object.
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DiagnosticCode(pub &'static str);

/// A secondary annotation pointing to a related source location.
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Label {
    pub span: FileSpan,
    pub message: String,
}

// A finding can carry several.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Label>() <= 40);

/// A structured diagnostic: typed error codes, severity, multi-span labels.
///
/// Designed to map 1:1 to LSP `Diagnostic` and Rust's `ariadne`/`miette`
/// rendering. This is the project-wide error vocabulary — all components
/// (parser, preprocessor, semantic layer, linter) emit these.
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    pub severity: Severity,
    pub code: DiagnosticCode,
    pub message: String,
    pub span: FileSpan,
    pub labels: Vec<Label>,
    pub help: Option<String>,
    /// What the author probably meant, or a fact that helps to see it
    /// (`docs/design/finding-hints.md`). `help` starts with it. It is never
    /// part of `message`, which a baseline and the include fold compare.
    #[cfg_attr(feature = "serde", serde(skip))]
    pub hint: Option<String>,
    /// The fixes of this finding, preferred first. Empty for most findings.
    #[cfg_attr(feature = "serde", serde(skip_serializing_if = "Vec::is_empty"))]
    pub fixes: Vec<Fix>,
    /// Whether this finding holds only when the workspace's class listing is
    /// complete. A client with a class catalog drops it when the listing is
    /// incomplete.
    #[cfg_attr(feature = "serde", serde(skip))]
    pub needs_complete_class_listing: bool,
    /// A name that makes this finding unproven when a branch that the
    /// preprocessor did not take holds it as a whole word: another compile of
    /// the file can take that branch. The collector drops such a finding.
    #[cfg_attr(feature = "serde", serde(skip))]
    pub unless_skipped_text_holds: Option<String>,
}

// A run holds each finding until it prints them.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Diagnostic>() <= 176);

/// A set of text edits that removes a finding (`docs/design/quick-fixes.md`).
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Fix {
    /// The text a client shows, for example "Add NO-UNDO".
    pub title: String,
    /// The edits, sorted by start, not overlapping.
    pub edits: Vec<Edit>,
    /// Whether `--fix` applies this fix and the editor marks it preferred.
    pub preferred: bool,
    /// What the edits must keep true before a client can see the fix.
    #[cfg_attr(feature = "serde", serde(skip_serializing_if = "Vec::is_empty"))]
    pub conditions: Vec<FixCondition>,
    /// A fix whose edits the pipeline makes. `edits` is empty until then; the
    /// pipeline fills the edits or drops the fix, so no client sees one.
    #[cfg_attr(feature = "serde", serde(skip_serializing_if = "Option::is_none"))]
    pub deferred: Option<Deferred>,
}

// A finding can carry several.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Fix>() <= 104);

impl Fix {
    /// A fix with one edit and no conditions.
    pub fn new(title: impl Into<String>, edit: Edit, preferred: bool) -> Self {
        Fix {
            title: title.into(),
            edits: vec![edit],
            preferred,
            conditions: Vec::new(),
            deferred: None,
        }
    }

    /// A fix with no edit yet: the pipeline makes the edits from `deferred`,
    /// or drops the fix. `title` stands in until then.
    pub fn deferred(title: impl Into<String>, deferred: Deferred, preferred: bool) -> Self {
        Fix {
            title: title.into(),
            edits: Vec::new(),
            preferred,
            conditions: Vec::new(),
            deferred: Some(deferred),
        }
    }

    /// Add a condition the edits must keep true.
    pub fn with_condition(mut self, condition: FixCondition) -> Self {
        self.conditions.push(condition);
        self
    }
}

/// A fix whose edits the pipeline makes, because the rule cannot see what they
/// need.
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Deferred {
    /// Add `USING <the one class of this simple name>.`.
    AddUsing { name: String },
}

/// One text edit of a fix: a byte range and its new text. An empty range is
/// an insertion.
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Edit {
    /// While the rule runs: a span of the expanded text. After the collector:
    /// a span of the own text of one file.
    pub span: FileSpan,
    /// The new text. A rule writes keywords in upper case and a line break as
    /// `\n`; the pipeline writes the project's keyword case and the file's
    /// line break.
    pub new_text: String,
    /// The statement or phrase that the edit changes, in the same coordinates
    /// as `span`.
    pub statement: FileSpan,
}

/// A fact a fix needs beyond its own edits.
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FixCondition {
    /// No edit lies in an `&IF` branch, taken or not.
    OutsideConditionalBranch,
    /// No text in a branch that was not taken holds this word
    /// (case-insensitive, whole word), in the analysed file or an include.
    NotInSkippedText(String),
    /// The expansion lost no text.
    WholeExpansion,
}

impl Diagnostic {
    /// Create an error diagnostic with no secondary labels or help.
    pub fn error(code: &'static str, message: String, span: FileSpan) -> Self {
        Diagnostic {
            severity: Severity::Error,
            code: DiagnosticCode(code),
            message,
            span,
            labels: Vec::new(),
            help: None,
            hint: None,
            fixes: Vec::new(),
            needs_complete_class_listing: false,
            unless_skipped_text_holds: None,
        }
    }

    /// Create a warning diagnostic with no secondary labels or help.
    pub fn warning(code: &'static str, message: String, span: FileSpan) -> Self {
        Diagnostic {
            severity: Severity::Warning,
            code: DiagnosticCode(code),
            message,
            span,
            labels: Vec::new(),
            help: None,
            hint: None,
            fixes: Vec::new(),
            needs_complete_class_listing: false,
            unless_skipped_text_holds: None,
        }
    }

    /// Create an info diagnostic with no secondary labels or help.
    pub fn info(code: &'static str, message: String, span: FileSpan) -> Self {
        Diagnostic {
            severity: Severity::Info,
            code: DiagnosticCode(code),
            message,
            span,
            labels: Vec::new(),
            help: None,
            hint: None,
            fixes: Vec::new(),
            needs_complete_class_listing: false,
            unless_skipped_text_holds: None,
        }
    }

    /// Mark that this finding holds only when the workspace's class listing is
    /// complete.
    pub fn requiring_complete_class_listing(mut self) -> Self {
        self.needs_complete_class_listing = true;
        self
    }

    /// Mark that this finding holds only when no branch that the preprocessor
    /// did not take holds `word`.
    pub fn unless_skipped_text_holds(mut self, word: impl Into<String>) -> Self {
        self.unless_skipped_text_holds = Some(word.into());
        self
    }

    /// Add a fix. A rule adds its preferred fix first.
    pub fn with_fix(mut self, fix: Fix) -> Self {
        self.fixes.push(fix);
        self
    }

    /// Add a secondary label to this diagnostic.
    pub fn with_label(mut self, span: FileSpan, message: String) -> Self {
        self.labels.push(Label { span, message });
        self
    }

    /// Add a help/suggestion string to this diagnostic.
    pub fn with_help(mut self, help: String) -> Self {
        self.help = Some(help);
        self
    }

    /// Set the hint, a whole sentence, and put it at the start of `help`. Call
    /// it once, after [`with_help`](Self::with_help).
    pub fn with_hint(mut self, hint: String) -> Self {
        debug_assert!(self.hint.is_none());
        self.help = Some(match self.help.take() {
            Some(help) => format!("{hint} {help}"),
            None => hint.clone(),
        });
        self.hint = Some(hint);
        self
    }

    /// Remove the hint, also from `help`.
    pub fn drop_hint(&mut self) {
        let Some(hint) = self.hint.take() else {
            return;
        };
        self.help = self
            .help
            .take()
            .and_then(|help| {
                help.strip_prefix(&hint)
                    .map(|rest| rest.trim_start().to_string())
            })
            .filter(|rest| !rest.is_empty());
    }
}

/// One-line form: `severity[code]: message`, e.g. `error[PARSE001]: unexpected token`.
///
/// This is position-free — a bare [`Diagnostic`] carries a byte-offset [`FileSpan`]
/// but no [`SourceMap`], so it cannot resolve line/col on its own. Use
/// [`render_diagnostics`] with a [`SourceResolver`] for the
/// `path:line:col:`-prefixed, snippet-bearing form.
impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}[{}]: {}", self.severity, self.code.0, self.message)
    }
}

/// Resolves diagnostics against a single **root** file's source: its
/// [`FileId`], display path, and [`SourceMap`].
///
/// v1 is deliberately single-file (scope-guardian review): a diagnostic whose
/// `span.file` matches [`file`](Self::file) is rendered with a `path:line:col`
/// prefix and a source snippet; a diagnostic from any other file (e.g. an
/// expanded include) is rendered without a root-relative position, matching the
/// CLI's existing include-origin behavior. A generic multi-file resolver is
/// deferred until a consumer needs it.
pub struct SourceResolver<'a> {
    file: FileId,
    path: String,
    source: &'a str,
    map: Lines<'a>,
    /// Other files that labels may point into: id, display path, and the line
    /// table of the text when it is known.
    others: Vec<(FileId, String, Option<Lines<'a>>)>,
}

/// A line table the resolver built, or one the caller shares between resolvers.
enum Lines<'a> {
    Built(SourceMap),
    Shared(&'a SourceMap),
}

impl std::ops::Deref for Lines<'_> {
    type Target = SourceMap;

    fn deref(&self) -> &SourceMap {
        match self {
            Lines::Built(map) => map,
            Lines::Shared(map) => map,
        }
    }
}

impl<'a> SourceResolver<'a> {
    /// Build a resolver for `source`, identified by `file` and displayed as `path`.
    pub fn new(file: FileId, path: impl Into<String>, source: &'a str) -> Self {
        SourceResolver {
            file,
            path: path.into(),
            source,
            map: Lines::Built(SourceMap::new(source)),
            others: Vec::new(),
        }
    }

    /// [`new`](Self::new) with the line table of `source` already built, so a
    /// caller that renders many resolvers over one text scans it once.
    pub fn with_map(
        file: FileId,
        path: impl Into<String>,
        source: &'a str,
        map: &'a SourceMap,
    ) -> Self {
        SourceResolver {
            file,
            path: path.into(),
            source,
            map: Lines::Shared(map),
            others: Vec::new(),
        }
    }

    /// Name another file, so a label in it renders with its path, and with a
    /// line and column when its `source` is known.
    pub fn with_file(
        mut self,
        file: FileId,
        path: impl Into<String>,
        source: Option<&str>,
    ) -> Self {
        self.others.push((
            file,
            path.into(),
            source.map(|text| Lines::Built(SourceMap::new(text))),
        ));
        self
    }

    /// [`with_file`](Self::with_file) with the line table of the file's text
    /// already built.
    pub fn with_file_map(
        mut self,
        file: FileId,
        path: impl Into<String>,
        map: Option<&'a SourceMap>,
    ) -> Self {
        self.others
            .push((file, path.into(), map.map(Lines::Shared)));
        self
    }

    /// Where `span` is, as `path:line:col`, `path`, or `None` for a file the
    /// resolver does not know.
    fn place(&self, span: &FileSpan) -> Option<String> {
        let at = span.span.start as usize;
        if span.file == self.file {
            let (line, col) = self.map.lookup(at);
            return Some(format!("{}:{line}:{col}", self.path));
        }
        let (_, path, map) = self.others.iter().find(|(file, ..)| *file == span.file)?;
        Some(match map {
            Some(map) => {
                let (line, col) = map.lookup(at);
                format!("{path}:{line}:{col}")
            }
            None => path.clone(),
        })
    }

    /// The root file this resolver renders positions for.
    pub fn file(&self) -> FileId {
        self.file
    }

    /// The trimmed text of a 1-indexed line, for snippet display.
    fn line_text(&self, line: usize) -> Option<&str> {
        if self.source.is_empty() {
            return None;
        }
        let start = self.map.line_start(line)?;
        let end = self.map.line_start(line + 1).unwrap_or(self.source.len());
        Some(self.source[start..end].trim_end_matches(['\n', '\r']))
    }
}

/// The longest snippet line shown whole.
const MAX_SNIPPET: usize = 160;

/// `line`, or for a longer line than [`MAX_SNIPPET`] a window of it around
/// byte `at`, marked `…` where it is cut. Showing the whole line made the
/// output, and the memory it takes, grow with diagnostics times line length: a
/// one-line file of 1 MB with 20,000 findings asked for gigabytes.
fn snippet(line: &str, at: usize) -> std::borrow::Cow<'_, str> {
    if line.len() <= MAX_SNIPPET {
        return line.into();
    }
    let mut start = at.min(line.len()).saturating_sub(MAX_SNIPPET / 2);
    while !line.is_char_boundary(start) {
        start -= 1;
    }
    let mut end = (start + MAX_SNIPPET).min(line.len());
    while !line.is_char_boundary(end) {
        end -= 1;
    }
    let before = if start > 0 { "…" } else { "" };
    let after = if end < line.len() { "…" } else { "" };
    format!("{before}{}{after}", &line[start..end]).into()
}

/// Render diagnostics to the familiar `path:line:col: severity[code]: message`
/// form with a source snippet, using `resolver` for positions.
///
/// Root-file diagnostics get a resolved position and a snippet line; diagnostics
/// from other files render without a root-relative position (see
/// [`SourceResolver`]). Diagnostics are rendered in the given order. Each
/// label follows on a `note:` line with its place, and a `help` string, when
/// present, on its own line after them.
pub fn render_diagnostics(diagnostics: &[Diagnostic], resolver: &SourceResolver) -> String {
    let mut out = String::new();
    for d in diagnostics {
        if d.span.file == resolver.file {
            let (line, col) = resolver.map.lookup(d.span.span.start as usize);
            out.push_str(&format!("{}:{}:{}: {}\n", resolver.path, line, col, d));
            if let Some(text) = resolver.line_text(line) {
                out.push_str(&format!("{line:>5} | {}\n", snippet(text, col - 1)));
            }
        } else {
            out.push_str(&format!("{}: {} (in included file)\n", resolver.path, d));
        }
        for label in &d.labels {
            match resolver.place(&label.span) {
                Some(place) => out.push_str(&format!("  note: {place}: {}\n", label.message)),
                None => out.push_str(&format!("  note: {} (in included file)\n", label.message)),
            }
        }
        if let Some(help) = &d.help {
            out.push_str(&format!("  help: {help}\n"));
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use oxabl_ast::Span;

    use super::*;
    use crate::FileId;

    #[test]
    fn a_diagnostic_in_an_empty_source_shows_no_source_line() {
        let span = FileSpan {
            file: FileId::new(1),
            span: Span { start: 0, end: 0 },
        };
        let resolver = SourceResolver::new(FileId::new(1), "e.p", "");
        let diag = Diagnostic::warning("X001", "note".to_string(), span);
        assert_eq!(
            render_diagnostics(&[diag], &resolver),
            "e.p:1:1: warning[X001]: note\n"
        );
    }

    #[test]
    fn error_constructor() {
        let span = FileSpan {
            file: FileId::new(1),
            span: Span { start: 0, end: 10 },
        };
        let diag = Diagnostic::error("PARSE001", "unexpected token".to_string(), span);

        assert_eq!(diag.severity, Severity::Error);
        assert_eq!(diag.code.0, "PARSE001");
        assert_eq!(diag.message, "unexpected token");
        assert!(diag.labels.is_empty());
        assert!(diag.help.is_none());
    }

    #[test]
    fn warning_with_label_and_help() {
        let primary = FileSpan {
            file: FileId::new(1),
            span: Span { start: 0, end: 10 },
        };
        let secondary = FileSpan {
            file: FileId::new(1),
            span: Span { start: 20, end: 30 },
        };
        let diag = Diagnostic::warning("ABL0005", "unused variable".to_string(), primary)
            .with_label(secondary, "defined here".to_string())
            .with_help("remove or prefix with _".to_string());

        assert_eq!(diag.severity, Severity::Warning);
        assert_eq!(diag.labels.len(), 1);
        assert_eq!(diag.labels[0].message, "defined here");
        assert_eq!(diag.help.as_deref(), Some("remove or prefix with _"));
    }

    #[test]
    fn diagnostic_display_is_one_line_form() {
        let span = FileSpan {
            file: FileId::new(1),
            span: Span { start: 0, end: 4 },
        };
        let diag = Diagnostic::error("PARSE001", "unexpected token".to_string(), span);
        assert_eq!(format!("{diag}"), "error[PARSE001]: unexpected token");
    }

    #[test]
    fn render_root_diagnostic_has_position_and_snippet() {
        let source = "MESSAGE \"a\".\nDEFINE VARIABLE .";
        let root = FileId::new(1);
        // Error on line 2 (the empty variable name after the second period-less define).
        let span = FileSpan {
            file: root,
            span: Span { start: 29, end: 30 },
        };
        let diag = Diagnostic::error("PARSE001", "Expected variable name".to_string(), span);
        let resolver = SourceResolver::new(root, "foo.p", source);
        let out = render_diagnostics(std::slice::from_ref(&diag), &resolver);

        assert!(
            out.starts_with("foo.p:2:"),
            "expected root-relative position, got: {out}"
        );
        assert!(out.contains("error[PARSE001]: Expected variable name"));
        // Snippet shows the offending source line.
        assert!(
            out.contains("DEFINE VARIABLE ."),
            "expected snippet, got: {out}"
        );
    }

    #[test]
    fn render_include_origin_diagnostic_has_no_root_position() {
        let source = "MESSAGE \"a\".";
        let root = FileId::new(1);
        let other = FileId::new(2);
        let span = FileSpan {
            file: other,
            span: Span { start: 3, end: 4 },
        };
        let diag = Diagnostic::error("PARSE001", "bad token".to_string(), span);
        let resolver = SourceResolver::new(root, "foo.p", source);
        let out = render_diagnostics(std::slice::from_ref(&diag), &resolver);

        assert!(out.contains("(in included file)"), "got: {out}");
        assert!(
            !out.contains("foo.p:1:"),
            "should not have root line/col: {out}"
        );
    }

    #[test]
    fn render_labels_as_notes_before_help() {
        let source = "AAA\nBBB\n";
        let root = FileId::new(1);
        let include = FileId::new(2);
        let span = |file, start| FileSpan {
            file,
            span: Span {
                start,
                end: start + 1,
            },
        };
        let diag = Diagnostic::warning("X", "here".to_string(), span(root, 0))
            .with_label(span(root, 4), "in the root".to_string())
            .with_label(span(include, 2), "in the include".to_string())
            .with_label(span(FileId::new(3), 0), "nowhere known".to_string())
            .with_help("fix it".to_string());
        let resolver =
            SourceResolver::new(root, "f.p", source).with_file(include, "inc.i", Some("x\nyz"));
        let out = render_diagnostics(std::slice::from_ref(&diag), &resolver);
        assert_eq!(
            out,
            "f.p:1:1: warning[X]: here\n    1 | AAA\n  note: f.p:2:1: in the root\n  \
             note: inc.i:2:1: in the include\n  note: nowhere known (in included file)\n  \
             help: fix it\n"
        );
    }

    #[test]
    fn render_multiple_diagnostics_in_order() {
        let source = "AAA\nBBB\nCCC";
        let root = FileId::new(1);
        let mk = |start: u32, msg: &str| {
            Diagnostic::error(
                "X",
                msg.to_string(),
                FileSpan {
                    file: root,
                    span: Span {
                        start,
                        end: start + 1,
                    },
                },
            )
        };
        let diags = [mk(0, "first"), mk(8, "second")];
        let resolver = SourceResolver::new(root, "f.p", source);
        let out = render_diagnostics(&diags, &resolver);
        let first = out.find("first").unwrap();
        let second = out.find("second").unwrap();
        assert!(first < second, "diagnostics should render in order: {out}");
    }

    #[cfg(feature = "serde")]
    #[test]
    fn diagnostic_serializes_with_lowercase_severity() {
        let span = FileSpan {
            file: FileId::new(1),
            span: Span { start: 0, end: 10 },
        };
        let diag = Diagnostic::warning("PREPROC007", "unresolvable include".to_string(), span);
        let v = serde_json::to_value(&diag).unwrap();

        assert_eq!(v["code"], "PREPROC007");
        assert_eq!(v["message"], "unresolvable include");
        // Severity serializes to the lowercase form the CLI previously produced
        // via `format!("{:?}", severity).to_lowercase()`.
        assert_eq!(v["severity"], "warning");
        // The span carries file + byte offsets (not pre-resolved line/col).
        assert_eq!(v["span"]["file"], 1);
        assert_eq!(v["span"]["span"]["start"], 0);
        assert_eq!(v["span"]["span"]["end"], 10);
    }

    #[cfg(feature = "serde")]
    #[test]
    fn severity_variants_serialize_lowercase() {
        for (sev, want) in [
            (Severity::Error, "error"),
            (Severity::Warning, "warning"),
            (Severity::Info, "info"),
            (Severity::Hint, "hint"),
        ] {
            assert_eq!(serde_json::to_value(sev).unwrap(), want);
        }
    }

    #[cfg(feature = "serde")]
    #[test]
    fn file_span_round_trips_through_value() {
        let fs = FileSpan {
            file: FileId::new(3),
            span: Span { start: 4, end: 9 },
        };
        let v = serde_json::to_value(fs).unwrap();
        assert_eq!(v["file"], 3);
        assert_eq!(v["span"]["start"], 4);
        assert_eq!(v["span"]["end"], 9);
    }
}
