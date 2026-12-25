//! Shared full-file diagnostics collector (KTD3).
//!
//! [`collect_diagnostics`] is the single source of truth for the set of
//! diagnostics a file produces: it runs the existing pure pipeline
//! (preprocess → tokenize → parse-with-recovery → semantic → lint), merges
//! parse errors, loud preprocessor diagnostics, semantic diagnostics, and lint
//! diagnostics, resolves every span back to the **root buffer's** coordinate
//! space, and drops any diagnostic whose origin is not the root buffer (R8). A
//! semantic or lint finding in an include is kept apart, in
//! [`CollectedDiagnostics::include_origin`].
//!
//! Both the LSP's salsa `diagnostics` query and the CLI `analyze` path call
//! this pipeline, so the two cannot drift (R7).
//!
//! ## Split for salsa (KTD2/KTD3)
//!
//! The pipeline is split at the preprocessor boundary into two reusable halves:
//!
//! - [`expand_source`] preprocesses the root buffer and returns an
//!   [`ExpandedFile`] — the expanded text plus a **flat** virtual→real offset
//!   table and the loud, root-origin preprocessor diagnostics. This is owned,
//!   `Update`-trivial data (no rich `PreprocessedFile`), so the LSP can memoize
//!   it as a salsa `expanded_text` query and get early-cutoff on downstream
//!   diagnostics when an edit produces byte-identical expansion.
//! - [`collect_from_expanded`] runs tokenize → `parse_program` → semantic →
//!   lint over the expanded text and resolves every span through the flat table,
//!   dropping include-origin diagnostics (R8).
//!
//! Parsing uses [`Parser::parse_program`] (error recovery) rather than
//! `parse_statements` (abort-on-first-error): an editing buffer almost always
//! has a parse error, and recovery is required to still surface semantic/lint
//! diagnostics (R6).

use std::collections::{BTreeMap, HashMap, HashSet};
use std::io;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};

use oxabl_ast::{AstPools, Span, StmtList};
use oxabl_common::{
    Diagnostic, FileId, FileSpan, LintSeverityMap, Severity, SourceMap, VirtualSpan,
};
use oxabl_lexer::{Kind, Token, TokenCache};
use oxabl_parser::{Parser, Program, StatementCache};
use oxabl_preprocessor::{
    BranchState, DefineDirective, IfBranch, IncludeArguments, Preprocessor, ResolvedInclude,
    SkippedInclude, SkippedText, SpanNode, TextLoss, UnreadableInclude, UnresolvedInclude,
};
use oxabl_schema::Schema;
use oxabl_semantic::{
    AnalysisContext, IncludedSources, NullIndex, Semantic, SourceContext, WorkspaceIndex,
    analyze_file, analyze_file_untyped,
};
use oxabl_workspace::{FileSystem, PreprocessorConfig, is_include_fragment};
use rustc_hash::FxHashMap;

mod fixes;

/// Which pipeline stage produced a diagnostic. Lets the CLI route preprocessor
/// diagnostics to its own JSON channel while parse/semantic/lint feed the
/// versioned `diagnostics` envelope section.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DiagnosticSource {
    Parse,
    Preproc,
    Semantic,
    Lint,
}

impl DiagnosticSource {
    /// Stable lowercase tag used in the `analyze` JSON envelope.
    pub fn as_str(self) -> &'static str {
        match self {
            DiagnosticSource::Parse => "parse",
            DiagnosticSource::Preproc => "preproc",
            DiagnosticSource::Semantic => "semantic",
            DiagnosticSource::Lint => "lint",
        }
    }
}

/// A diagnostic whose span has already been resolved to root-buffer
/// coordinates, tagged with the pipeline stage that produced it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CollectedDiagnostic {
    pub diagnostic: Diagnostic,
    pub source: DiagnosticSource,
}

/// The complete, root-resolved diagnostic set for a file.
///
/// Other crates cannot build it with a struct expression; use
/// [`CollectedDiagnostics::new`].
///
/// ```compile_fail,E0639
/// let _ = oxabl_analyze::CollectedDiagnostics {
///     diagnostics: Vec::new(),
///     parse_recovered: false,
///     include_findings: Vec::new(),
/// };
/// ```
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct CollectedDiagnostics {
    pub diagnostics: Vec<CollectedDiagnostic>,
    /// Whether the parser recovered from at least one error, wherever in the
    /// expansion it occurred.
    ///
    /// Not derivable from `diagnostics`: a parse error at the end of an include
    /// fragment is not in that list, and neither is one that a rule selection
    /// other than `All` leaves out, while the statements it skipped are gone
    /// from the model all the same.
    pub parse_recovered: bool,
    /// Semantic, lint and parse findings that sit in an include, with the
    /// include chain that produced each. They are not in `diagnostics`, which
    /// keeps only the findings in the root's own bytes. A parse error here is
    /// also in `diagnostics`, at the include's site in the root. Each is a
    /// finding about this one root after expansion; see
    /// [`IncludeOriginDiagnostic`].
    pub include_origin: Vec<IncludeOriginDiagnostic>,
    /// Findings of a use-site rule ([`RuleMeta::use_site_in_includer`]) that sit
    /// in an include. They are not in `diagnostics`: the includer's own run
    /// reports one only when the include's own run cannot.
    ///
    /// [`RuleMeta::use_site_in_includer`]: oxabl_lint::RuleMeta::use_site_in_includer
    pub include_findings: Vec<IncludeFinding>,
    /// The physical include file of each label that points into an include,
    /// by the file id of the label's span, each id once, with its text as the
    /// expansion read it. A label in the root has the root's id and no row
    /// here. A label in text that no file on disk wrote (a `{&name}` value) is
    /// dropped.
    pub label_files: Vec<LabelFile>,
    /// The true end of each finding in `diagnostics` whose reported span stops
    /// short at a `{...}` reference, by code and reported span.
    whole_ends: BTreeMap<(&'static str, u32, u32), u32>,
}

/// A file that a label points into, with the text its byte offsets are in.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LabelFile {
    pub file: FileId,
    pub path: PathBuf,
    /// The text the analysis read; `None` when it is not known.
    pub text: Option<Arc<str>>,
}

/// A finding whose anchor is in an include file, with where it would show.
///
/// ```compile_fail,E0639
/// fn build(
///     diagnostic: oxabl_common::Diagnostic,
///     span: oxabl_ast::Span,
/// ) -> oxabl_analyze::IncludeFinding {
///     oxabl_analyze::IncludeFinding { diagnostic, path: Default::default(), span }
/// }
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct IncludeFinding {
    /// The finding at the root's `{...}` site that brought the include in.
    /// Its labels are placed as [`CollectedDiagnostics::label_files`] says.
    pub diagnostic: Diagnostic,
    /// The include file that holds the anchor.
    pub path: PathBuf,
    /// The anchor, in the include file's own bytes.
    pub span: Span,
}

impl CollectedDiagnostics {
    /// A set of `diagnostics` from a run that recovered from no parse error and
    /// has no include findings or findings of include origin.
    pub const fn new(diagnostics: Vec<CollectedDiagnostic>) -> Self {
        Self {
            diagnostics,
            parse_recovered: false,
            include_origin: Vec::new(),
            include_findings: Vec::new(),
            label_files: Vec::new(),
            whole_ends: BTreeMap::new(),
        }
    }

    /// The span of `d`, a finding of this set, with its whole extent in the
    /// root's bytes.
    ///
    /// A reported span ends where the first `{...}` reference in it starts,
    /// since the bytes that reference expands to are not the root's. This span
    /// runs on to the finding's end, each reference it reaches counted as the
    /// text written in the root.
    pub fn whole_span(&self, d: &Diagnostic) -> Span {
        let reported = d.span.span;
        let end = self
            .whole_ends
            .get(&(d.code.0, reported.start, reported.end));
        Span {
            start: reported.start,
            end: end.copied().unwrap_or(reported.end),
        }
    }

    /// Keep the whole end of `d`, resolved from `expanded_span`, when the
    /// reported span is shorter.
    fn note_whole_end(&mut self, d: &Diagnostic, expanded_span: Span, expanded: &ExpandedFile) {
        let reported = d.span.span;
        let Some(end) = expanded.whole_end(expanded_span) else {
            return;
        };
        if end > reported.end {
            let key = (d.code.0, reported.start, reported.end);
            let kept = self.whole_ends.entry(key).or_insert(end);
            *kept = (*kept).max(end);
        }
    }

    /// Whether a finding holds only when the workspace's class listing is
    /// complete ([`Diagnostic::needs_complete_class_listing`]).
    pub fn needs_class_listing(&self) -> bool {
        self.diagnostics
            .iter()
            .any(|d| d.diagnostic.needs_complete_class_listing)
            || self
                .include_origin
                .iter()
                .any(|d| d.diagnostic.needs_complete_class_listing)
            || self
                .include_findings
                .iter()
                .any(|d| d.diagnostic.needs_complete_class_listing)
    }

    /// Drop every finding that holds only when the workspace's class listing is
    /// complete.
    pub fn drop_class_listing_findings(&mut self) {
        self.diagnostics
            .retain(|d| !d.diagnostic.needs_complete_class_listing);
        self.include_origin
            .retain(|d| !d.diagnostic.needs_complete_class_listing);
        self.include_findings
            .retain(|d| !d.diagnostic.needs_complete_class_listing);
    }

    /// Every diagnostic (all stages), in pipeline order.
    pub fn all(&self) -> impl Iterator<Item = &CollectedDiagnostic> {
        self.diagnostics.iter()
    }

    /// Only the diagnostics from a given stage.
    pub fn by_source(
        &self,
        source: DiagnosticSource,
    ) -> impl Iterator<Item = &CollectedDiagnostic> {
        self.diagnostics.iter().filter(move |d| d.source == source)
    }

    /// Every diagnostic *except* those from `source`, as an owned set.
    ///
    /// The same filter [`LintResult::excluding_source`] applies, but on the set
    /// rather than the result, so a client that has to drop **two** stages —
    /// `check` under `--no-lint`, which reports neither the preprocessor's own
    /// coverage warnings nor the lint findings — chains two calls instead of
    /// hand-rolling a second predicate that could disagree with this one.
    ///
    /// [`LintResult::excluding_source`]: https://docs.rs/oxabl_pipeline
    #[must_use]
    pub fn excluding_source(&self, source: DiagnosticSource) -> CollectedDiagnostics {
        CollectedDiagnostics {
            diagnostics: self
                .diagnostics
                .iter()
                .filter(|d| d.source != source)
                .cloned()
                .collect(),
            parse_recovered: self.parse_recovered,
            include_origin: self
                .include_origin
                .iter()
                .filter(|d| d.source != source)
                .cloned()
                .collect(),
            include_findings: if source == DiagnosticSource::Lint {
                Vec::new()
            } else {
                self.include_findings.clone()
            },
            label_files: self.label_files.clone(),
            whole_ends: self.whole_ends.clone(),
        }
    }
}

/// The *loud* preprocessor surfacing rule (moved here from the CLI so both
/// consumers share it): all errors, plus the always-loud warnings PREPROC007
/// (unresolvable include — symbol loss), PREPROC008 (unterminated include
/// reference), PREPROC009 (predefined name without a value in a condition),
/// PREPROC010 (condition part the evaluator does not model), PREPROC013 (a
/// substituted value ending with `~`) and PREPROC002 (unclosed `&IF`), and
/// SOURCE001 (encrypted source, which is not checked).
/// PREPROC012 (an unclosed `~{` in an include argument) is an error.
pub fn is_loud(d: &Diagnostic) -> bool {
    matches!(d.severity, Severity::Error)
        || matches!(
            d.code.0,
            "PREPROC002"
                | "PREPROC007"
                | "PREPROC008"
                | "PREPROC009"
                | "PREPROC010"
                | "PREPROC013"
                | oxabl_workspace::ENCRYPTED_CODE
        )
}

/// One include a file names itself, and where it names it.
///
/// The site is in the including file's own bytes, which is what lets a client open
/// an editor at the `{...}` that creates the dependency.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DirectInclude {
    /// The path the preprocessor resolved the include to.
    pub path: PathBuf,
    /// The `{...}` reference in the including file.
    pub site: Span,
}

/// One flattened leaf of the preprocessor span tree: a contiguous run of
/// expanded text `[virt_start, virt_start+len)` that maps to `real_start..` in
/// origin file `file`.
#[derive(Debug, Clone, PartialEq, Eq)]
struct ExpandedChunk {
    virt_start: u32,
    len: u32,
    file: u32,
    real_start: u32,
    origin: ChunkOrigin,
}

/// Whose bytes a chunk is, as far as a physical source location goes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ChunkOrigin {
    /// The root file, or an expansion with no include table.
    Root,
    /// An index into [`ExpandedFile::included`].
    Include(u32),
    /// Text a `{&name}` or `{N}` substitution spliced in. It has no file on
    /// disk, so no physical location.
    Substitution,
}

/// One expansion of an include file, in expansion order.
///
/// Every `{file.i}` that resolves is its own entry, so one file included twice has
/// two. The entry says where it sits in the include tree, which is what lets a
/// finding inside it name its chain.
#[derive(Debug, Clone, PartialEq, Eq)]
struct IncludedFile {
    path: PathBuf,
    /// The preprocessor's id for this expansion's text. `None` until a chunk of
    /// it is seen; an include that expanded to nothing never gets one.
    file: Option<FileId>,
    /// The enclosing include, `None` for one the root writes itself.
    parent: Option<u32>,
    /// The reference that brought it in, in its parent's own bytes. `None` when
    /// the reference sits in substitution text.
    site: Option<Span>,
    /// The expanded text it and everything it includes became.
    virt: Span,
}

impl IncludedSources for ExpandedFile {
    fn included_path(&self, offset: u32) -> Option<&Path> {
        // An expansion's region holds those of the includes it names, and it
        // comes before them in the list.
        self.included
            .iter()
            .rev()
            .filter(|entry| entry.virt.start <= offset && offset < entry.virt.end)
            .min_by_key(|entry| entry.virt.end - entry.virt.start)
            .map(|entry| entry.path.as_path())
    }
}

/// One expansion of an include file, as [`ExpandedFile::include_expansions`]
/// lists it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct IncludeExpansion<'a> {
    pub path: &'a Path,
    /// The preprocessor's id for this expansion's own text. `None` when it
    /// expanded to no text of its own.
    pub file: Option<FileId>,
    /// The enclosing expansion, `None` for an include the root writes.
    pub parent: Option<usize>,
    /// The `{...}` reference, in the parent's own bytes (the root's for a
    /// top-level include). `None` when it sits in substitution text.
    pub site: Option<Span>,
    /// The expanded text this expansion and its own includes became. Empty for
    /// an include that expanded to nothing.
    pub expanded: Span,
}

/// One step of an include chain.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IncludeStep {
    /// The file this step includes.
    pub path: PathBuf,
    /// The `{...}` reference, in the bytes of the file that wrote it: the root for
    /// the first step, the previous step's `path` after that. `None` when the
    /// reference sits in `{&name}` substitution text, which has no bytes of its
    /// own.
    pub site: Option<Span>,
}

/// One expansion of an include file that produced a finding.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IncludeOccurrence {
    /// The include chain from the root down to the file holding the finding.
    /// Never empty. The last step's `path` is [`IncludeOriginDiagnostic::path`].
    pub chain: Vec<IncludeStep>,
    /// Which expansion of that file this is, counted from 1 in expansion order.
    pub occurrence: u32,
    /// How many times the root's expansion includes that file in all.
    pub occurrences: u32,
}

/// A semantic, lint or parse finding that sits in an include file, kept with the
/// compilation unit that produced it.
///
/// The finding is a fact about *one root after expansion*: an unused variable
/// here means unused in that root, not unused in the workspace. Another root
/// that includes the same file can read the variable.
///
/// `diagnostic.span.span` is in the **include file's own bytes** and
/// `diagnostic.span.file` is the preprocessor's id for the first expansion
/// listed in `expansions`. Labels are kept only when they point into the root's own
/// bytes, and are then in those bytes.
///
/// # One row per distinct finding
///
/// Each expansion of an include is analysed on its own, so a file included twice
/// can state the same finding twice. Findings that agree on path, span, code,
/// severity and message are one row, and `expansions` lists every expansion that
/// produced it, in expansion order. A finding that differs in any of those stays
/// a row of its own, so nothing distinct merges and nothing repeats.
///
/// Rows are never also in [`CollectedDiagnostics::diagnostics`], and no finding
/// is in two rows. The one exception is a parse error: its row is in the
/// include's own bytes, and `diagnostics` also holds a copy of it at the
/// include's site in the root, so that the gate cannot lose it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IncludeOriginDiagnostic {
    pub diagnostic: Diagnostic,
    pub source: DiagnosticSource,
    /// The physical include file holding the finding.
    pub path: PathBuf,
    /// The expansions that produced it. Never empty.
    pub expansions: Vec<IncludeOccurrence>,
}

/// The expanded text one root-origin include site pulled in, `[virt_start,
/// virt_end)`, and that site in the root file's own bytes.
#[derive(Debug, Clone, PartialEq, Eq)]
struct IncludeRegion {
    virt_start: u32,
    virt_end: u32,
    site: Span,
}

/// One include file the root pulls in at any depth, and the first `{...}` or
/// `{&var}` the root itself writes through which it arrives.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IncludeOrigin {
    /// The path the preprocessor resolved the include to.
    pub path: PathBuf,
    /// The outermost site of the chain that reached it, in the root's own bytes.
    pub site: Span,
}

/// One `&GLOBAL-DEFINE`, `&SCOPED-DEFINE` or `&UNDEFINE` the expansion
/// carried out, placed in the expanded text.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PlacedDefine {
    /// The name as written.
    pub name: String,
    pub directive: DefineDirective,
    /// The value after expansion; empty for `&UNDEFINE`.
    pub value: String,
    /// The directive, in the bytes of the file that writes it.
    pub site: FileSpan,
    /// Where the directive lies in the expanded text.
    pub offset: u32,
    /// Where the directive stops to hold in the expanded text: the end of
    /// the file that writes a `&SCOPED-DEFINE`, `u32::MAX` for the root and
    /// for the other directives.
    pub scope_end: u32,
}

/// The preprocessed root buffer in owned, `Update`-trivial form.
///
/// Holds the expanded text, a flattened virtual→real offset table (the only
/// span-provenance state kept — the rich `PreprocessedFile` is deliberately not
/// retained, KTD3), the loud root-origin preprocessor diagnostics, and the
/// transitive include dependency set (for the U8 watcher). `PartialEq`/`Eq`
/// enable salsa backdating so an edit with unchanged expansion cuts off the
/// downstream diagnostics query early.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExpandedFile {
    /// Expanded source text fed to the lexer.
    pub text: String,
    /// Flattened span-tree leaves in expansion order. Empty means the identity
    /// mapping (preprocessing was off): virtual == real, origin == root.
    chunks: Vec<ExpandedChunk>,
    /// The text each `{file.i}` the root writes itself expanded to, in expansion
    /// order. Everything nested below one of these lies inside its region, so
    /// this is how a span from any include depth is traced to the root-file site
    /// that brought it in.
    include_regions: Vec<IncludeRegion>,
    /// Every resolved include expansion, in expansion order, with its place in
    /// the include tree. Empty when preprocessing was off.
    included: Vec<IncludedFile>,
    /// Loud, root-origin preprocessor diagnostics (already in real coords).
    preproc: Vec<Diagnostic>,
    /// Loud preprocessor diagnostics written in an include, in the coordinates
    /// of the expansion that wrote them.
    nested_preproc: Vec<Diagnostic>,
    /// Transitively included files (for change-tracking / invalidation).
    dependencies: Vec<FileId>,
    /// Absolute paths of every include file read during expansion — the
    /// path-level dependency set the LSP watcher matches changed `*.i` files
    /// against (R17).
    dependency_paths: Vec<PathBuf>,
    /// The includes this file names *itself*, at include depth 1.
    ///
    /// Their paths are a subset of `dependency_paths`, each once, in the order the
    /// include sites appear. Captured here because this is the last place the
    /// nesting is visible: the span tree is not retained, and `dependency_paths`
    /// is flat and transitive, so "direct or transitive?" is unanswerable
    /// downstream.
    direct_includes: Vec<DirectInclude>,
    /// Every include file the expansion read through a resolved include node, each
    /// once, with the root-level site of the chain that reached it.
    include_origins: Vec<IncludeOrigin>,
    /// The path of each include file the expansion read, by the file id its
    /// chunks carry.
    file_paths: Vec<(u32, PathBuf)>,
    /// The text of each file of `file_paths`, as the expansion read it.
    file_texts: Vec<(FileId, Arc<str>)>,
    /// Include references that resolved to no file and that the root names itself:
    /// written in the root, or reached only through `{&var}` substitutions the root
    /// writes. For the second kind `site` is the substitution, in the root's own
    /// bytes, and `via` is empty. An edge set that dropped these would
    /// under-report impact silently.
    unresolved_includes: Vec<UnresolvedInclude>,
    /// Include references written in an *included* file that resolved to no file.
    /// The root cannot render their own sites, so each keeps the chain of sites
    /// that led to it.
    nested_unresolved_includes: Vec<UnresolvedInclude>,
    /// Include references, at any depth, that resolved to a path whose content
    /// could not be read. As with [`Self::unresolved_includes`], one reached only
    /// through the root's own `{&var}` substitutions carries the substitution as
    /// its site.
    unreadable_includes: Vec<UnreadableInclude>,
    /// Include references, at any depth, that resolved to a file, with the
    /// name as written.
    resolved_includes: Vec<ResolvedInclude>,
    /// Include references, at any depth, written in a branch that was not taken.
    /// Never expanded.
    skipped_includes: Vec<SkippedInclude>,
    /// Stretches of text, at any depth, in a branch that was not taken.
    skipped_text: Vec<SkippedText>,
    /// Every `&IF` chain of every processed source.
    conditional_chains: Vec<FileSpan>,
    /// The text of each file that holds a stretch of `skipped_text`.
    skipped_sources: Vec<(FileId, Arc<str>)>,
    /// Every branch of every `&IF` chain, at any depth.
    branches: Vec<IfBranch>,
    /// The path of each include expansion, by the file id of its text.
    include_files: Vec<(FileId, PathBuf)>,
    /// The preprocessor's id for each entry of `included`, also for an
    /// expansion that kept no text. Equal to the ids of `included` where
    /// those are known.
    expansion_ids: Vec<Option<FileId>>,
    /// The text of each expansion in `include_files`.
    include_texts: Vec<(FileId, Arc<str>)>,
    /// Whether an include the compiler may expand was not expanded.
    missed_expansion: bool,
    /// Places, at any depth, where the preprocessor dropped text or decided a
    /// branch without the facts to decide it.
    text_losses: Vec<TextLoss>,
    /// Offsets in `text` where the expansion replaced a reference with no
    /// text, sorted.
    elided_offsets: Vec<u32>,
    /// The offsets of `elided_offsets` that are includes that did not
    /// arrive, sorted.
    elided_include_offsets: Vec<u32>,
    /// The defines and undefines, at any depth, in the order they were met.
    defines: Vec<PlacedDefine>,
    /// The arguments of each include expansion that has any.
    include_arguments: Vec<IncludeArguments>,
    /// Whether the expansion recorded the `&IF` branches and what it missed
    /// ([`PreprocessMode::TrackBranches`]). Without it, `branches` and
    /// `missed_expansion` say nothing.
    branches_tracked: bool,
    /// The root file id, used for identity resolution and origin checks.
    root: FileId,
    /// Whether `text` is the root's text as written: the expansion copied the
    /// whole root as one chunk and changed nothing.
    identity: bool,
}

impl oxabl_semantic::BuildChoices for ExpandedFile {
    fn chosen(&self, offset: u32) -> bool {
        self.chunk_at(offset).is_some_and(|chunk| {
            if matches!(chunk.origin, ChunkOrigin::Substitution) {
                return true;
            }
            let at = chunk.real_start + (offset - chunk.virt_start);
            self.conditional_chains.iter().any(|chain| {
                chain.file.raw() == chunk.file && chain.span.start <= at && at < chain.span.end
            })
        })
    }

    fn chain_between(&self, after: u32, before: u32) -> bool {
        let written = |offset: u32| {
            let chunk = self.chunk_at(offset)?;
            (!matches!(chunk.origin, ChunkOrigin::Substitution))
                .then(|| (chunk.file, chunk.real_start + (offset - chunk.virt_start)))
        };
        let (Some((file, from)), Some((other, to))) = (written(after), written(before)) else {
            return false;
        };
        let between = |boundary: u32| from < boundary && boundary <= to;
        file == other
            && self.conditional_chains.iter().any(|chain| {
                chain.file.raw() == file && (between(chain.span.start) || between(chain.span.end))
            })
    }
}

impl ExpandedFile {
    /// Whether the expanded text is the text that was expanded, byte for byte.
    /// True when preprocessing was off, and when the expansion found no include,
    /// directive or reference to act on. The tokens and the tree of the text as
    /// written are then the tokens and the tree of this text.
    pub fn is_identity(&self) -> bool {
        self.identity
    }

    /// The tokens of [`text`](Self::text), ending in the `Eof` token. The text
    /// of an include that another expansion lexed is copied, not lexed
    /// ([`TokenCache`]).
    pub fn tokenize(&self) -> Vec<Token> {
        let includes = self
            .included
            .iter()
            .map(|include| include.virt.start..include.virt.end);
        TokenCache::shared().tokenize(&self.text, includes)
    }

    /// A parser of [`tokenize`](Self::tokenize)'s `tokens` that reads no
    /// comment table. The statements of an include that another expansion
    /// parsed are copied, not parsed ([`StatementCache`]).
    pub fn parser<'a>(&'a self, tokens: &'a [Token]) -> Parser<'a> {
        let includes = self
            .included
            .iter()
            .map(|include| include.virt.start..include.virt.end);
        Parser::new(tokens, &self.text)
            .without_comments()
            .with_shared_regions(StatementCache::shared(), includes)
    }

    /// Whether a `{&name}` or an include argument wrote a byte of `span`, which
    /// is a span of the expanded text.
    pub fn is_substituted(&self, span: Span) -> bool {
        let first = self
            .chunks
            .partition_point(|chunk| chunk.virt_start + chunk.len <= span.start);
        self.chunks[first..]
            .iter()
            .take_while(|chunk| chunk.virt_start < span.end)
            .any(|chunk| matches!(chunk.origin, ChunkOrigin::Substitution))
    }

    /// Whether the expansion may have chosen a branch: it met an `&IF` chain, or
    /// it did not record them ([`PreprocessMode::TrackBranches`]).
    pub fn may_have_conditionals(&self) -> bool {
        !self.branches_tracked || !self.conditional_chains.is_empty()
    }

    /// Whether an include the compiler may expand was not expanded.
    pub fn missed_expansion(&self) -> bool {
        self.missed_expansion
    }

    /// Transitively included files this expansion read (R17 watcher input).
    pub fn dependencies(&self) -> &[FileId] {
        &self.dependencies
    }

    /// Absolute paths of the include files this expansion read (R17 watcher).
    pub fn dependency_paths(&self) -> &[PathBuf] {
        &self.dependency_paths
    }

    /// The includes this file names itself — include depth 1, each once.
    ///
    /// Pairs with [`ExpandedFile::dependency_paths`], which is the transitive set.
    /// The difference between the two is what lets a dependency edge say *direct
    /// include* rather than merely *include*.
    pub fn direct_includes(&self) -> &[DirectInclude] {
        &self.direct_includes
    }

    /// Include references the root names itself that named no locatable file:
    /// written in the root, or reached only through its `{&var}` substitutions.
    pub fn unresolved_includes(&self) -> &[UnresolvedInclude] {
        &self.unresolved_includes
    }

    /// Include references written in an included file that named no locatable
    /// file, at any depth below the root.
    /// Whether some include text is missing from the expansion: an include
    /// that does not resolve or cannot be read, a lossy decode, or an elided
    /// include.
    pub fn lost_include_text(&self) -> bool {
        !self.unresolved_includes().is_empty()
            || !self.nested_unresolved_includes().is_empty()
            || !self.unreadable_includes().is_empty()
            || !self.text_losses().is_empty()
            || !self.elided_include_offsets().is_empty()
    }

    pub fn nested_unresolved_includes(&self) -> &[UnresolvedInclude] {
        &self.nested_unresolved_includes
    }

    /// Every include file this expansion read through a resolved include node, each
    /// once, with the root-level site of the chain that reached it.
    ///
    /// For a direct include that is its own site. Pairs with
    /// [`ExpandedFile::dependency_paths`]: a path that is read and absent here was
    /// read through no include node, and has no site.
    pub fn include_origins(&self) -> &[IncludeOrigin] {
        &self.include_origins
    }

    /// Include references, at any depth, that resolved to a path whose content
    /// could not be read. The file exists, but what it includes is unknown.
    pub fn unreadable_includes(&self) -> &[UnreadableInclude] {
        &self.unreadable_includes
    }

    /// Include references, at any depth, that resolved to a file, with the
    /// name each was written with, in the order they were met.
    pub fn resolved_includes(&self) -> &[ResolvedInclude] {
        &self.resolved_includes
    }

    /// Include references, at any depth, written in a branch the preprocessor did
    /// not take. They are not expanded and have no resolved path. A reference in
    /// an included file carries the chain of sites that reached it.
    pub fn skipped_includes(&self) -> &[SkippedInclude] {
        &self.skipped_includes
    }

    /// Stretches of text, at any depth, inside a branch the preprocessor did not
    /// take. Read each one with [`Self::skipped_text_of`].
    pub fn skipped_text(&self) -> &[SkippedText] {
        &self.skipped_text
    }

    /// The bytes of `skipped`, one of [`Self::skipped_text`].
    pub fn skipped_text_of(&self, skipped: &SkippedText) -> Option<&str> {
        let (_, source) = self
            .skipped_sources
            .iter()
            .find(|(file, _)| *file == skipped.site.file)?;
        source.get(skipped.site.span.start as usize..skipped.site.span.end as usize)
    }

    /// The text of the `&IF` branches that are not compiled, in the root's own
    /// bytes. Empty unless the expansion tracked branches
    /// ([`expand_source_tracking`]). Only a branch the preprocessor decided is listed; see
    /// [`oxabl_preprocessor::BranchState`]. Sorted, with overlaps merged.
    pub fn inactive_regions(&self) -> Vec<Span> {
        inactive_regions(
            self.branches
                .iter()
                .filter(|branch| branch.body.file == self.root),
        )
    }

    /// The text of the `&IF` branches that the preprocessor did not take in the
    /// expansion with id `file` (the root or one include), in that file's own
    /// bytes, sorted and merged. A branch it chose on a guess is not listed
    /// (see [`oxabl_preprocessor::BranchState`]). Empty unless the expansion
    /// tracked branches.
    pub fn not_taken_regions(&self, file: FileId) -> Vec<Span> {
        inactive_regions(
            self.branches
                .iter()
                .filter(|branch| branch.body.file == file),
        )
    }

    /// The preprocessor's id for each of [`Self::include_expansions`], in the
    /// same order, also for an expansion that kept no text of its own. `None`
    /// when the preprocessor did not list it (branch tracking was off).
    pub fn expansion_ids(&self) -> &[Option<FileId>] {
        &self.expansion_ids
    }

    /// The text of the expansion with id `file`, the one the preprocessor read:
    /// also when the expansion kept no text of its own. `None` for the root and
    /// for an id this expansion did not list.
    pub fn source_text(&self, file: FileId) -> Option<&Arc<str>> {
        self.file_text(file).or_else(|| {
            self.include_texts
                .iter()
                .find(|(known, _)| *known == file)
                .map(|(_, text)| text)
        })
    }

    /// [`Self::inactive_regions`] in the bytes of the include files whose path
    /// `is_file` accepts. A branch is listed only when it is not compiled, as a
    /// decided fact, in every expansion of the include.
    ///
    /// Empty when the run did not expand an include that the compiler may
    /// expand (`PreprocessedFile::missed_expansion`): that expansion could be
    /// one more of the include, one that compiles the branch.
    pub fn inactive_regions_in(&self, is_file: impl Fn(&Path) -> bool) -> Vec<Span> {
        if self.missed_expansion {
            return Vec::new();
        }
        // `is_file` may ask the file system, so once per path, not per expansion.
        let mut verdicts: HashMap<&Path, bool> = HashMap::new();
        let files: std::collections::HashSet<FileId> = self
            .include_files
            .iter()
            .filter(|(_, path)| *verdicts.entry(path).or_insert_with(|| is_file(path)))
            .map(|(file, _)| *file)
            .collect();
        inactive_regions(
            self.branches
                .iter()
                .filter(|branch| files.contains(&branch.body.file)),
        )
    }

    /// Where the preprocessor dropped text or chose a branch on a guess: an
    /// include past the depth limit, an `&IF` that never closes, a condition on a
    /// predefined name with no value. Whatever the lost text referenced is
    /// unknown, so the absence of an edge proves nothing for this file.
    pub fn text_losses(&self) -> &[TextLoss] {
        &self.text_losses
    }

    /// Offsets in the expanded text where a reference was replaced with no
    /// text: an include that did not arrive, a `{&name}` with no value, a
    /// `{N}` with no argument. Sorted. What the compiler would see there is
    /// not known.
    pub fn elided_offsets(&self) -> &[u32] {
        &self.elided_offsets
    }

    /// The offsets of [`Self::elided_offsets`] where an include did not
    /// arrive. Sorted. Statements the include held may sit there.
    pub fn elided_include_offsets(&self) -> &[u32] {
        &self.elided_include_offsets
    }

    /// The defines and undefines the expansion carried out, at any depth, in
    /// the order they were met. Empty unless the expansion recorded them
    /// ([`ExpandOptions::record_defines`]).
    pub fn defines(&self) -> &[PlacedDefine] {
        &self.defines
    }

    /// The arguments of the include expansion whose text has id `file`.
    /// `None` for an expansion with no argument, and for the root.
    pub fn include_arguments(&self, file: FileId) -> Option<&IncludeArguments> {
        self.include_arguments.iter().find(|args| args.file == file)
    }

    /// The root file's id. A span or offset in this id is in the root's own bytes.
    pub fn root_file(&self) -> FileId {
        self.root
    }

    /// Every resolved include expansion, at any depth, in expansion order. An
    /// expansion's `parent` indexes this list.
    pub fn include_expansions(&self) -> Vec<IncludeExpansion<'_>> {
        self.included
            .iter()
            .map(|included| IncludeExpansion {
                path: &included.path,
                file: included.file,
                parent: included.parent.map(|parent| parent as usize),
                site: included.site,
                expanded: included.virt,
            })
            .collect()
    }

    /// Where a byte of file `file` (the root, or one include expansion) lies in
    /// the **expanded** buffer. `None` for a byte the expansion did not keep.
    pub fn expanded_offset(&self, file: FileId, real: u32) -> Option<u32> {
        if self.chunks.is_empty() {
            return (file == self.root).then_some(real);
        }
        self.chunks
            .iter()
            .find(|chunk| {
                chunk.file == file.raw()
                    && real >= chunk.real_start
                    && real < chunk.real_start + chunk.len
            })
            .map(|chunk| chunk.virt_start + (real - chunk.real_start))
    }

    /// Every place in the **expanded** buffer of a byte of file `file`, in
    /// expansion order. Empty for a byte the expansion did not keep (text in an
    /// `&IF` branch that was not taken). An include that the unit reads twice
    /// has one id per expansion: ask for each.
    pub fn expanded_offsets(&self, file: FileId, real: u32) -> Vec<u32> {
        if self.chunks.is_empty() {
            return if file == self.root {
                vec![real]
            } else {
                Vec::new()
            };
        }
        self.chunks
            .iter()
            .filter(|chunk| {
                chunk.file == file.raw()
                    && real >= chunk.real_start
                    && real < chunk.real_start + chunk.len
            })
            .map(|chunk| chunk.virt_start + (real - chunk.real_start))
            .collect()
    }

    /// The path of an include expansion's file id. `None` for the root and for
    /// an id this expansion did not read.
    pub fn file_path(&self, file: FileId) -> Option<&Path> {
        self.file_paths
            .iter()
            .find(|(known, _)| *known == file.raw())
            .map(|(_, path)| path.as_path())
    }

    /// The text of an include expansion's file id, as the expansion read it.
    /// `None` for the root and for an id this expansion did not read.
    pub fn file_text(&self, file: FileId) -> Option<&Arc<str>> {
        self.file_texts
            .iter()
            .find(|(known, _)| *known == file)
            .map(|(_, text)| text)
    }

    /// The loud preprocessor diagnostics written in includes, such as a cyclic
    /// include or the depth limit, each in the id of the expansion that wrote it.
    pub fn nested_preprocessor_diagnostics(&self) -> &[Diagnostic] {
        &self.nested_preproc
    }

    /// The loud preprocessor diagnostics written in the root, in its own bytes.
    pub fn preprocessor_diagnostics(&self) -> &[Diagnostic] {
        &self.preproc
    }

    /// Map a span in the **expanded** buffer back to the root file's own bytes.
    ///
    /// `None` when the span originates inside an include rather than in the root
    /// file, which is the same origin rule diagnostics follow (R8). A consumer
    /// that wants to open an editor at a reference needs this: every span the
    /// semantic model carries is in post-expansion coordinates, and only the
    /// expansion knows the mapping back.
    pub fn resolve_root_span(&self, span: Span) -> Option<Span> {
        self.resolve_span(span).map(|fs| fs.span)
    }

    /// The `{...}` site in the root file's own bytes through which a span in the
    /// **expanded** buffer arrived, when it originates in an include.
    ///
    /// The outermost site, at any include depth: a span from an include nested
    /// three deep is attributed to the root-level `{...}` that started the chain,
    /// since that is the one coordinate the root file owns. `None` for a span
    /// written in the root file itself.
    pub fn resolve_include_site(&self, span: Span) -> Option<Span> {
        let found = self
            .include_regions
            .binary_search_by(|region| {
                if span.start < region.virt_start {
                    std::cmp::Ordering::Greater
                } else if span.start >= region.virt_end {
                    std::cmp::Ordering::Less
                } else {
                    std::cmp::Ordering::Equal
                }
            })
            .ok()?;
        Some(self.include_regions[found].site)
    }

    /// Where the text that the `{...}` site `site` in the root brought in
    /// starts in the **expanded** buffer. `None` when no site in the root is
    /// `site`. A site that brings in nothing has an empty start.
    pub fn include_site_start(&self, site: Span) -> Option<u32> {
        self.include_regions
            .iter()
            .find(|region| region.site == site)
            .map(|region| region.virt_start)
    }

    /// Where a span in the **expanded** buffer lies in the include file that
    /// wrote it: the file's path, the span in that file's own bytes, and the
    /// `{...}` site in the root file's bytes through which it arrived.
    ///
    /// `None` for a span written in the root file, and for one whose text no
    /// file on disk wrote (a `{&var}` value).
    pub fn resolve_include_span(&self, span: Span) -> Option<(&Path, Span, Span)> {
        let (file, real_start) = self.resolve(span.start)?;
        if file == self.root {
            return None;
        }
        let path = &self
            .file_paths
            .iter()
            .find(|(known, _)| *known == file.raw())?
            .1;
        let chunk = self.chunk_at(span.start)?;
        let last = span.end.saturating_sub(1).max(span.start);
        let last = last.min(chunk.virt_start + chunk.len - 1);
        let real_end = chunk.real_start + (last - chunk.virt_start) + 1;
        let site = self.resolve_include_site(span)?;
        Some((
            path,
            Span {
                start: real_start,
                end: real_end.max(real_start),
            },
            site,
        ))
    }

    /// The spans in an include file's own bytes that each expansion of it
    /// kept, one entry per kept chunk, for the files whose path `is_file`
    /// accepts. A byte that `n` expansions kept lies in `n` of them.
    pub fn include_kept_spans(&self, is_file: impl Fn(&Path) -> bool) -> Vec<Span> {
        let ids: std::collections::HashSet<u32> = self
            .file_paths
            .iter()
            .filter(|(_, path)| is_file(path))
            .map(|(id, _)| *id)
            .collect();
        self.chunks
            .iter()
            .filter(|chunk| {
                chunk.origin != ChunkOrigin::Substitution
                    && chunk.file != self.root.raw()
                    && ids.contains(&chunk.file)
            })
            .map(|chunk| Span {
                start: chunk.real_start,
                end: chunk.real_start + chunk.len,
            })
            .collect()
    }

    /// The parts of the expanded text that include files wrote, in order.
    pub fn include_spans(&self) -> Vec<Span> {
        self.include_regions
            .iter()
            .map(|r| Span {
                start: r.virt_start,
                end: r.virt_end,
            })
            .collect()
    }

    /// The chunk containing virtual offset `virt`, or `None` past the end of the
    /// expansion.
    ///
    /// A binary search, because the chunks are emitted in strictly increasing virtual
    /// order by `flatten_tree` — it walks the span tree in expansion order and hands
    /// each leaf the running cursor. This used to be a linear scan of an already
    /// ordered table, which is a binary search written the long way: a diagnostic in a
    /// file with many include sites paid a walk of every chunk before it, per span,
    /// per label.
    ///
    /// The ordering is asserted rather than assumed. If the flattening ever emits out
    /// of order the search would return a wrong chunk silently, and a wrong chunk maps
    /// a span into the bytes of a different file.
    fn chunk_at(&self, virt: u32) -> Option<&ExpandedChunk> {
        debug_assert!(
            self.chunks
                .windows(2)
                .all(|pair| pair[0].virt_start + pair[0].len <= pair[1].virt_start),
            "the chunk table must be sorted and non-overlapping for the search below"
        );
        let found = self
            .chunks
            .binary_search_by(|chunk| {
                if virt < chunk.virt_start {
                    std::cmp::Ordering::Greater
                } else if virt >= chunk.virt_start + chunk.len {
                    std::cmp::Ordering::Less
                } else {
                    std::cmp::Ordering::Equal
                }
            })
            .ok()?;
        self.chunks.get(found)
    }

    /// The file that wrote a byte of the **expanded** buffer, and its offset
    /// in that file's own bytes. `None` past the end of the expansion.
    pub fn resolve_offset(&self, offset: u32) -> Option<(FileId, u32)> {
        self.resolve(offset)
    }

    /// Resolve a virtual (expanded) offset to `(origin file, real offset)`.
    /// Returns `None` when the offset is past the end of the expansion.
    fn resolve(&self, virt: u32) -> Option<(FileId, u32)> {
        if self.chunks.is_empty() {
            // Identity mapping (no preprocessing): every offset is root-relative.
            return Some((self.root, virt));
        }
        let chunk = self.chunk_at(virt)?;
        Some((
            FileId::new(chunk.file),
            chunk.real_start + (virt - chunk.virt_start),
        ))
    }

    /// Resolve a virtual span to a root-buffer [`FileSpan`], or `None` if its
    /// origin is not the root buffer (R8).
    ///
    /// # Boundary convention
    ///
    /// Spans are **half-open**: `start` is the first byte and `end` is one past the
    /// last. The offset table is a map over *bytes*, so only `start` and `end - 1` are
    /// offsets it can answer for — `end` itself names the byte after the span, which
    /// routinely belongs to something else.
    ///
    /// That distinction was the defect (R17). `end` was resolved as though it were a
    /// byte of the span, so a span ending exactly where the next chunk begins resolved
    /// *into that chunk*. When the next chunk came from an include — which is the
    /// common case, since a chunk boundary is usually an include site — the origin
    /// check failed and the span collapsed to zero width. The token immediately before
    /// an include therefore reported a caret with no extent, and a client asked to jump
    /// to it landed on an empty range. `end` past the very end of the expansion failed
    /// the same way, for the same reason.
    ///
    /// The span is resolved **within the chunk its start falls in**. A span that
    /// reaches beyond that chunk is truncated at the chunk's end rather than collapsed:
    /// the bytes past the boundary are not the root file's contiguous bytes at all, so
    /// there is no honest longer answer, and a truncated extent is strictly better than
    /// no extent. A zero-length span stays zero-length.
    fn resolve_span(&self, span: Span) -> Option<FileSpan> {
        let (start_file, real_start) = self.resolve(span.start)?;
        if start_file != self.root {
            return None;
        }
        Some(FileSpan {
            file: self.root,
            span: self.real_span(span, real_start),
        })
    }

    /// Where `span` of the **expanded** buffer ends in the root's own bytes,
    /// with each `{...}` reference it reaches into counted whole. `None` for an
    /// empty span and for one whose last byte the root does not account for.
    fn whole_end(&self, span: Span) -> Option<u32> {
        if span.end <= span.start {
            return None;
        }
        let last = span.end - 1;
        let at_last = Span {
            start: last,
            end: span.end,
        };
        if let Some(site) = self.resolve_include_site(at_last) {
            return Some(site.end);
        }
        let chunk = self.chunk_at(last)?;
        (chunk.origin == ChunkOrigin::Root && FileId::new(chunk.file) == self.root)
            .then(|| chunk.real_start + (last - chunk.virt_start) + 1)
    }

    /// The empty span at the end of the root buffer. When the expansion ends
    /// in an include, the end of the root's last bytes: the later of its last
    /// chunk and its last include site.
    fn resolve_end(&self) -> FileSpan {
        let end = if self.chunks.is_empty() {
            self.text.len() as u32
        } else {
            let chunk_end = self
                .chunks
                .iter()
                .rev()
                .find(|chunk| {
                    chunk.origin == ChunkOrigin::Root && FileId::new(chunk.file) == self.root
                })
                .map_or(0, |chunk| chunk.real_start + chunk.len);
            let site_end = self.include_regions.iter().map(|r| r.site.end).max();
            chunk_end.max(site_end.unwrap_or(0))
        };
        FileSpan {
            file: self.root,
            span: Span { start: end, end },
        }
    }

    /// `span` in the bytes of the file that holds its start, which maps to
    /// `real_start`. See [`Self::resolve_span`] for the boundary convention.
    fn real_span(&self, span: Span, real_start: u32) -> Span {
        // An empty span has no last byte to map, so it keeps its point.
        if span.end <= span.start {
            return Span {
                start: real_start,
                end: real_start,
            };
        }

        let real_end = match self.chunk_at(span.start) {
            // The last byte of the span, clamped into the chunk the start belongs to,
            // then turned back into an exclusive end by adding one.
            Some(chunk) => {
                let chunk_last = chunk.virt_start + chunk.len - 1;
                let last = (span.end - 1).min(chunk_last);
                chunk.real_start + (last - chunk.virt_start) + 1
            }
            // No chunk table: the identity mapping, where virtual is real.
            None => span.end,
        };

        Span {
            start: real_start,
            end: real_end.max(real_start),
        }
    }

    /// Where a span in the **expanded** buffer sits in the include file that
    /// holds it, or `None` for a span in the root file, in `{&name}` or `{N}`
    /// substitution text, or past the end.
    ///
    /// The span is in the include's own bytes and the file is the physical one,
    /// whichever arguments the include was expanded with. The boundary
    /// convention is [`Self::resolve_span`]'s.
    fn resolve_include_origin(&self, span: Span) -> Option<(u32, FileId, Span)> {
        let chunk = self.chunk_at(span.start)?;
        let ChunkOrigin::Include(include) = chunk.origin else {
            return None;
        };
        let real_start = chunk.real_start + (span.start - chunk.virt_start);
        Some((
            include,
            FileId::new(chunk.file),
            self.real_span(span, real_start),
        ))
    }

    /// The include chain, root first, down to include expansion `include`.
    fn include_chain(&self, include: u32) -> Vec<IncludeStep> {
        let mut chain = Vec::new();
        let mut next = Some(include);
        while let Some(index) = next {
            let entry = &self.included[index as usize];
            chain.push(IncludeStep {
                path: entry.path.clone(),
                site: entry.site,
            });
            next = entry.parent;
        }
        chain.reverse();
        chain
    }

    /// For each include expansion, which expansion of its file it is (from 1),
    /// how many expansions that file has, and a number for the file that is the
    /// same for every expansion of it.
    fn include_occurrences(&self) -> Vec<(u32, u32, u32)> {
        let mut files: FxHashMap<&Path, (u32, u32)> = FxHashMap::default();
        let nth: Vec<(u32, u32)> = self
            .included
            .iter()
            .map(|entry| {
                let next_file = files.len() as u32;
                let (file, count) = files.entry(entry.path.as_path()).or_insert((next_file, 0));
                *count += 1;
                (*file, *count)
            })
            .collect();
        self.included
            .iter()
            .zip(nth)
            .map(|(entry, (file, nth))| (nth, files[entry.path.as_path()].1, file))
            .collect()
    }
}

/// Preprocess `source` (the content of `root`) into an [`ExpandedFile`].
///
/// When `preprocess` is `false` the source is returned verbatim with an identity
/// offset table (the CLI `--preprocess`-off path). On a *fatal* preprocessing
/// failure, returns the loud root-origin error diagnostics via `Err`.
pub fn expand_source(
    root: FileId,
    source: &str,
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    preprocess: bool,
) -> Result<ExpandedFile, Vec<Diagnostic>> {
    expand_source_with(
        root,
        None,
        source,
        fs,
        include_paths,
        &PreprocessorConfig::default(),
        preprocess,
    )
}

/// [`expand_source`] with the compile environment spelled out.
///
/// `predefined` answers the AVM's predefined names (`{&OPSYS}` and friends), and
/// `name` is what `{&FILE-NAME}` expands to in the root file. `expand_source` is
/// this with [`PreprocessorConfig::default`] and no name.
pub fn expand_source_with(
    root: FileId,
    name: Option<&str>,
    source: &str,
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    predefined: &PreprocessorConfig,
    preprocess: bool,
) -> Result<ExpandedFile, Vec<Diagnostic>> {
    let mode = if preprocess {
        PreprocessMode::Expand
    } else {
        PreprocessMode::Off
    };
    expand_source_tracking(root, name, source, fs, include_paths, predefined, mode)
}

/// How [`expand_source_tracking`] preprocesses.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PreprocessMode {
    /// The source as written, with no preprocessing.
    Off,
    /// Expand includes and directives.
    Expand,
    /// Expand, and record what is known of each `&IF` branch, for
    /// [`ExpandedFile::inactive_regions`]. It costs a lookup per name a
    /// condition or a define reads, so only a client that shows the regions
    /// asks for it.
    TrackBranches,
}

/// [`expand_source_with`] with a [`PreprocessMode`]. Without
/// [`PreprocessMode::TrackBranches`] the inactive regions are empty.
pub fn expand_source_tracking(
    root: FileId,
    name: Option<&str>,
    source: &str,
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    predefined: &PreprocessorConfig,
    mode: PreprocessMode,
) -> Result<ExpandedFile, Vec<Diagnostic>> {
    expand_source_recording(
        root,
        name,
        source,
        fs,
        include_paths,
        predefined,
        ExpandOptions {
            mode,
            record_defines: false,
        },
    )
}

/// How [`expand_source_recording`] expands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ExpandOptions {
    pub mode: PreprocessMode,
    /// Record the defines and the include arguments
    /// ([`ExpandedFile::defines`], [`ExpandedFile::include_arguments`]). Only
    /// code completion reads them, so only its expansion pays for them.
    pub record_defines: bool,
}

/// [`expand_source_tracking`] with [`ExpandOptions`].
pub fn expand_source_recording(
    root: FileId,
    name: Option<&str>,
    source: &str,
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    predefined: &PreprocessorConfig,
    ExpandOptions {
        mode,
        record_defines,
    }: ExpandOptions,
) -> Result<ExpandedFile, Vec<Diagnostic>> {
    if mode == PreprocessMode::Off {
        return Ok(ExpandedFile {
            text: source.to_string(),
            chunks: Vec::new(),
            include_regions: Vec::new(),
            included: Vec::new(),
            preproc: Vec::new(),
            nested_preproc: Vec::new(),
            dependencies: Vec::new(),
            dependency_paths: Vec::new(),
            direct_includes: Vec::new(),
            include_origins: Vec::new(),
            file_paths: Vec::new(),
            unresolved_includes: Vec::new(),
            nested_unresolved_includes: Vec::new(),
            unreadable_includes: Vec::new(),
            resolved_includes: Vec::new(),
            skipped_includes: Vec::new(),
            skipped_text: Vec::new(),
            conditional_chains: Vec::new(),
            skipped_sources: Vec::new(),
            branches: Vec::new(),
            include_files: Vec::new(),
            expansion_ids: Vec::new(),
            include_texts: Vec::new(),
            missed_expansion: false,
            file_texts: Vec::new(),
            text_losses: Vec::new(),
            elided_offsets: Vec::new(),
            elided_include_offsets: Vec::new(),
            defines: Vec::new(),
            include_arguments: Vec::new(),
            branches_tracked: false,
            root,
            identity: true,
        });
    }

    // Wrap the filesystem to record every include path read during expansion,
    // giving the LSP watcher a precise `*.i` → buffer dependency set (R17).
    let recorder = RecordingFileSystem::new(fs);
    // An include opened by itself has no includer to set its names.
    let pp = Preprocessor::new(&recorder, include_paths)
        .with_predefined(predefined)
        .with_branch_tracking(mode == PreprocessMode::TrackBranches)
        .with_define_record(record_defines)
        .with_includer_unknown(name.is_some_and(|name| is_include_fragment(Path::new(name))));
    let processed = match name {
        Some(name) => pp.process_named(root, name, source),
        None => pp.process(root, source),
    };
    match processed {
        Ok(pf) => {
            let mut chunks = Vec::new();
            let mut include_regions = Vec::new();
            let mut included = Vec::new();
            let mut cursor = 0u32;
            flatten_tree(
                &pf.tree,
                &mut cursor,
                &mut chunks,
                &mut RegionTracker {
                    root,
                    inside: false,
                    out: &mut include_regions,
                    files: &mut included,
                    current: None,
                    substituted: false,
                },
            );
            // Loud, root-origin preprocessor diagnostics carry real spans
            // already, so they are filtered by origin directly.
            let mut preproc: Vec<Diagnostic> = pf
                .diagnostics
                .iter()
                .filter(|d| is_loud(d) && d.span.file == root && !is_encrypted_note(d))
                .cloned()
                .collect();
            // An unresolvable include *below* the root elides symbols from this
            // analysis exactly as a root-origin one does, so its explanation has
            // to reach this file's reader. Its own span belongs to an include's
            // buffer, which no consumer of this expansion can render, so it is
            // re-anchored on the root-origin `{...}` site that led to it.
            preproc.extend(nested_unresolved_include_diagnostics(
                &pf.unresolved_includes,
                root,
            ));
            let nested_preproc = pf
                .diagnostics
                .iter()
                .filter(|d| is_loud(d) && d.span.file != root && !is_encrypted_note(d))
                .cloned()
                .collect();
            let mut direct_includes = Vec::new();
            collect_direct_includes(&pf.tree, root, None, &mut direct_includes);
            let mut include_origins = Vec::new();
            collect_include_origins(
                &pf.tree,
                root,
                None,
                &mut std::collections::HashSet::new(),
                &mut include_origins,
            );
            let mut file_paths = Vec::new();
            collect_file_paths(
                &pf.tree,
                &mut std::collections::HashSet::new(),
                &mut file_paths,
            );
            let mut substitutions = HashSet::new();
            collect_substitution_sites(&pf.tree, &mut substitutions);
            // An include that failed to resolve deeper down is that file's gap to
            // report, not this one's — the same origin rule diagnostics follow. A
            // `{&var}` the root writes is not deeper down: its value is the root's
            // own text, so the reference is the root's and sits at the substitution.
            let mut unresolved_includes = Vec::new();
            let mut nested_unresolved_includes = Vec::new();
            for include in &pf.unresolved_includes {
                if include.site.file == root {
                    unresolved_includes.push(include.clone());
                } else if let Some(site) = substitution_site(&include.via, root, &substitutions) {
                    unresolved_includes.push(UnresolvedInclude {
                        site,
                        via: Vec::new(),
                        ..include.clone()
                    });
                } else {
                    nested_unresolved_includes.push(include.clone());
                }
            }
            let unreadable_includes: Vec<UnreadableInclude> = pf
                .unreadable_includes
                .iter()
                .map(
                    |include| match substitution_site(&include.via, root, &substitutions) {
                        Some(site) if include.site.file != root => UnreadableInclude {
                            site,
                            via: Vec::new(),
                            ..include.clone()
                        },
                        _ => include.clone(),
                    },
                )
                .collect();
            let file_texts = file_paths
                .iter()
                .filter_map(|(file, _)| {
                    let file = FileId::new(*file);
                    Some((file, Arc::clone(pf.source(file)?)))
                })
                .collect();
            preproc.extend(encrypted_include_note(&unreadable_includes, root));
            // The expansions are listed in the same order by both: the
            // preprocessor as it opens each include, the flattening as it meets
            // each include node. Trust the pairing only when it agrees on the
            // path of every expansion and on every id that a chunk gave.
            let paired = pf.include_files.len() == included.len()
                && included
                    .iter()
                    .zip(&pf.include_files)
                    .all(|(known, (id, path))| {
                        known.path == *path && known.file.is_none_or(|file| file == *id)
                    });
            let expansion_ids: Vec<Option<FileId>> = if paired {
                pf.include_files.iter().map(|(id, _)| Some(*id)).collect()
            } else {
                included.iter().map(|known| known.file).collect()
            };
            let include_texts: Vec<(FileId, Arc<str>)> = pf
                .include_files
                .iter()
                .filter_map(|(id, _)| Some((*id, Arc::clone(pf.source(*id)?))))
                .collect();
            let mut skipped_sources: Vec<(FileId, Arc<str>)> = Vec::new();
            for skipped in &pf.skipped_text {
                let file = skipped.site.file;
                if !skipped_sources.iter().any(|(id, _)| *id == file)
                    && let Some(source) = pf.source(file)
                {
                    skipped_sources.push((file, Arc::clone(source)));
                }
            }
            // One chunk that is the whole root: the text is a copy of `source`.
            let identity = matches!(
                chunks.as_slice(),
                [only] if only.file == root.raw()
                    && only.real_start == 0
                    && only.len as usize == source.len()
            ) || (chunks.is_empty() && source.is_empty());
            let text = pf.to_text();
            debug_assert!(
                !identity || text == source,
                "an identity expansion differs from its source"
            );
            Ok(ExpandedFile {
                text,
                chunks,
                include_regions,
                included,
                preproc,
                nested_preproc,
                dependencies: pf.dependencies.clone(),
                dependency_paths: recorder.into_reads(),
                direct_includes,
                include_origins,
                file_paths,
                unresolved_includes,
                nested_unresolved_includes,
                unreadable_includes,
                resolved_includes: pf.resolved_includes.clone(),
                skipped_includes: pf.skipped_includes.clone(),
                skipped_text: pf.skipped_text.clone(),
                conditional_chains: pf.conditional_chains.clone(),
                skipped_sources,
                branches: pf.branches.clone(),
                include_files: pf.include_files.clone(),
                expansion_ids,
                include_texts,
                missed_expansion: pf.missed_expansion,
                file_texts,
                text_losses: pf.text_losses.clone(),
                elided_offsets: pf.elided_offsets(),
                elided_include_offsets: pf.elided_include_offsets(),
                defines: pf
                    .defines
                    .iter()
                    .zip(pf.define_offsets())
                    .map(|(define, (offset, file_end))| PlacedDefine {
                        name: define.name.clone(),
                        directive: define.directive,
                        value: define.value.clone(),
                        site: define.site,
                        offset,
                        scope_end: match define.directive {
                            DefineDirective::Scoped => file_end,
                            DefineDirective::Global | DefineDirective::Undefine => u32::MAX,
                        },
                    })
                    .collect(),
                include_arguments: pf.include_arguments.clone(),
                branches_tracked: mode == PreprocessMode::TrackBranches,
                root,
                identity,
            })
        }
        // A unit that reaches encrypted source is reported as that alone.
        Err(diags) => match diags.iter().find(|d| is_encrypted_note(d)) {
            Some(note) => {
                let mut note = note.clone();
                if note.span.file != root {
                    // No include chain here, so the note sits at the start of
                    // the root. A nested note has only been seen through the
                    // `Ok` arm, which anchors it from the chain.
                    note.span = FileSpan {
                        file: root,
                        span: Span { start: 0, end: 0 },
                    };
                }
                Err(vec![note])
            }
            None => Err(diags
                .into_iter()
                .filter(|d| is_loud(d) && d.span.file == root)
                .collect()),
        },
    }
}

/// The bodies of `branches` that are not taken in every branch listed with the
/// same body, sorted and merged.
fn inactive_regions<'a>(branches: impl Iterator<Item = &'a IfBranch>) -> Vec<Span> {
    let mut bodies: Vec<(u32, u32, bool)> = branches
        .filter(|branch| branch.body.span.start < branch.body.span.end)
        .map(|branch| {
            (
                branch.body.span.start,
                branch.body.span.end,
                branch.state == BranchState::NotTaken,
            )
        })
        .collect();
    bodies.sort_unstable();
    let mut out: Vec<Span> = Vec::new();
    for same in bodies.chunk_by(|a, b| (a.0, a.1) == (b.0, b.1)) {
        if !same.iter().all(|(_, _, not_taken)| *not_taken) {
            continue;
        }
        let (start, end, _) = same[0];
        match out.last_mut() {
            Some(last) if start <= last.end => last.end = last.end.max(end),
            _ => out.push(Span { start, end }),
        }
    }
    out
}

/// Re-anchored `PREPROC007`s for unresolvable includes found below the root.
///
/// A root-origin unresolvable include already reports itself, so only nested
/// ones are synthesized here. Each is attributed to the outermost enclosing
/// `{...}` site, which is the one coordinate that lies in the root file's own
/// bytes — the same origin rule every other diagnostic in this expansion obeys.
/// A chain whose outermost site is not the root cannot be rendered against it
/// and is left to the file that owns it.
///
/// One unresolvable include reached through several paths is reported once per
/// distinct root-origin site: the dedup key is that site plus the missing name,
/// mirroring how `collect_direct_includes` folds a shared include into a single
/// row rather than one per expansion of it.
fn nested_unresolved_include_diagnostics(
    unresolved: &[UnresolvedInclude],
    root: FileId,
) -> Vec<Diagnostic> {
    let mut out: Vec<Diagnostic> = Vec::new();
    let mut seen: Vec<(Span, &str)> = Vec::new();
    for include in unresolved {
        // Root-origin references are already carried by the preprocessor's own
        // diagnostics; this is only about the ones that filter drops.
        if include.site.file == root {
            continue;
        }
        let Some(anchor) = include.via.first().filter(|site| site.file == root) else {
            continue;
        };
        if seen.contains(&(anchor.span, include.name.as_str())) {
            continue;
        }
        seen.push((anchor.span, include.name.as_str()));
        out.push(
            Diagnostic::warning(
                "PREPROC007",
                format!(
                    "unresolvable include '{}' — symbols it declares cannot be checked \
                     (reached through this include)",
                    include.name
                ),
                *anchor,
            )
            .with_help(
                "add its directory to include_paths (oxabl.toml [workspace.sources]) or pass -I"
                    .to_string(),
            ),
        );
    }
    out
}

/// A [`FileSystem`] decorator that records the path of every `read` of a file
/// that exists, used to capture an expansion's include dependency set.
///
/// A read that fails on an existing path is recorded too: the file is still a
/// dependency, and a watcher has to re-run the dependent once it is fixed.
struct RecordingFileSystem<'a> {
    inner: &'a dyn FileSystem,
    reads: Mutex<Vec<PathBuf>>,
}

impl<'a> RecordingFileSystem<'a> {
    fn new(inner: &'a dyn FileSystem) -> Self {
        RecordingFileSystem {
            inner,
            reads: Mutex::new(Vec::new()),
        }
    }

    fn into_reads(self) -> Vec<PathBuf> {
        self.reads.into_inner().unwrap_or_default()
    }
}

impl FileSystem for RecordingFileSystem<'_> {
    fn read(&self, path: &Path) -> Result<Arc<str>, io::Error> {
        let result = self.inner.read(path);
        if (result.is_ok() || self.inner.exists(path))
            && let Ok(mut reads) = self.reads.lock()
        {
            reads.push(path.to_path_buf());
        }
        result
    }

    fn exists(&self, path: &Path) -> bool {
        self.inner.exists(path)
    }

    fn resolve_existing_in(&self, dir: &Path, relative: &Path) -> Option<PathBuf> {
        self.inner.resolve_existing_in(dir, relative)
    }
}

/// Where [`flatten_tree`] records root-origin include regions, and whether the
/// walk is already inside one.
struct RegionTracker<'a> {
    root: FileId,
    inside: bool,
    out: &'a mut Vec<IncludeRegion>,
    /// Every resolved include expansion met so far.
    files: &'a mut Vec<IncludedFile>,
    /// The innermost resolved include the walk is inside.
    current: Option<u32>,
    /// Whether the walk is inside substitution text that sits below
    /// `current`, where no byte has a physical location.
    substituted: bool,
}

/// Walk the span tree in expansion order, emitting a flat chunk per leaf, and a
/// region per outermost `{file.i}` the root writes.
///
/// A `{&var}` the root writes opens a region as well, so what its value includes is
/// attributed to the reference. A `{N}` substitution only occurs inside an include,
/// which is already inside a region.
fn flatten_tree(
    nodes: &[SpanNode],
    cursor: &mut u32,
    out: &mut Vec<ExpandedChunk>,
    regions: &mut RegionTracker<'_>,
) {
    for node in nodes {
        match node {
            SpanNode::Chunk { file, start, end } => {
                let len = end - start;
                let origin = match regions.current {
                    _ if regions.substituted => ChunkOrigin::Substitution,
                    Some(include) => {
                        regions.files[include as usize].file.get_or_insert(*file);
                        ChunkOrigin::Include(include)
                    }
                    None => ChunkOrigin::Root,
                };
                out.push(ExpandedChunk {
                    virt_start: *cursor,
                    len,
                    file: file.raw(),
                    real_start: *start,
                    origin,
                });
                *cursor += len;
            }
            SpanNode::Include {
                site,
                path,
                children,
            } => {
                let (saved_current, saved_substituted) = (regions.current, regions.substituted);
                let virt_start = *cursor;
                let expansion = match path {
                    Some(path) => {
                        regions.files.push(IncludedFile {
                            path: path.clone(),
                            file: None,
                            parent: regions.current,
                            site: (!regions.substituted).then_some(site.span),
                            virt: Span {
                                start: virt_start,
                                end: virt_start,
                            },
                        });
                        regions.current = Some(regions.files.len() as u32 - 1);
                        regions.substituted = false;
                        regions.current
                    }
                    None => {
                        regions.substituted = true;
                        None
                    }
                };
                let opens = !regions.inside && site.file == regions.root;
                if opens {
                    regions.inside = true;
                }
                flatten_tree(children, cursor, out, regions);
                if let Some(expansion) = expansion {
                    regions.files[expansion as usize].virt.end = *cursor;
                }
                regions.current = saved_current;
                regions.substituted = saved_substituted;
                if !opens {
                    continue;
                }
                regions.inside = false;
                // An include that expanded to nothing covers no span, and an empty
                // region would break the search's ordering for nothing.
                if *cursor > virt_start {
                    regions.out.push(IncludeRegion {
                        virt_start,
                        virt_end: *cursor,
                        site: site.span,
                    });
                }
            }
        }
    }
}

/// The file id and path of every resolved include in the tree, at any depth.
fn collect_file_paths(
    nodes: &[SpanNode],
    seen: &mut std::collections::HashSet<u32>,
    out: &mut Vec<(u32, PathBuf)>,
) {
    for node in nodes {
        let SpanNode::Include { path, children, .. } = node else {
            continue;
        };
        let file = children.iter().find_map(|child| match child {
            SpanNode::Chunk { file, .. } => Some(file.raw()),
            SpanNode::Include { .. } => None,
        });
        if let (Some(path), Some(file)) = (path, file)
            && seen.insert(file)
        {
            out.push((file, path.clone()));
        }
        collect_file_paths(children, seen, out);
    }
}

/// Every `{&var}` substitution in the tree, as the file and span that wrote it.
fn collect_substitution_sites(nodes: &[SpanNode], out: &mut HashSet<FileSpan>) {
    for node in nodes {
        if let SpanNode::Include {
            site,
            path: None,
            children,
        } = node
        {
            out.insert(*site);
            collect_substitution_sites(children, out);
        } else if let SpanNode::Include { children, .. } = node {
            collect_substitution_sites(children, out);
        }
    }
}

/// The substitution in the root's own bytes through which a reference arrived,
/// when the whole chain that led to it is `{&var}` substitutions and none is a
/// file include.
fn substitution_site(
    via: &[FileSpan],
    root: FileId,
    substitutions: &HashSet<FileSpan>,
) -> Option<FileSpan> {
    let first = via.first().filter(|site| site.file == root)?;
    via.iter()
        .all(|step| substitutions.contains(step))
        .then_some(*first)
}

/// Every resolved include in the tree, at any depth, each path once in tree order,
/// with the outermost site the root writes that led to it.
///
/// `anchor` is that outermost site once the walk is inside one. A node whose site
/// is not in `root` and that has no anchor cannot be placed in the root's bytes
/// and is skipped.
fn collect_include_origins(
    nodes: &[SpanNode],
    root: FileId,
    anchor: Option<Span>,
    seen: &mut std::collections::HashSet<PathBuf>,
    out: &mut Vec<IncludeOrigin>,
) {
    for node in nodes {
        let SpanNode::Include {
            site,
            path,
            children,
        } = node
        else {
            continue;
        };
        let origin = anchor.or((site.file == root).then_some(site.span));
        if let (Some(path), Some(site)) = (path, origin)
            && seen.insert(path.clone())
        {
            out.push(IncludeOrigin {
                path: path.clone(),
                site,
            });
        }
        collect_include_origins(children, root, origin, seen, out);
    }
}

/// Collect the depth-1 includes from a span tree, each path once, in site order.
///
/// Only a node carrying a path is a file include; a `{&var}` or `{N}` substitution
/// reuses the same variant with `path: None`. Those are walked *through* rather
/// than counted, because their spliced text sits at the parent's own depth — and a
/// real include reached that way is still one this file names itself. A resolved
/// include's own children are not walked: everything below it is transitive.
///
/// An include whose site is not in `root` is one a `{&var}` value names. Its
/// site is the substitution's, the nearest place in the root's own bytes. With no
/// such place the node is skipped: the alternative is reporting a site that points
/// at bytes of another file as though they were the root's.
fn collect_direct_includes(
    nodes: &[SpanNode],
    root: FileId,
    anchor: Option<Span>,
    out: &mut Vec<DirectInclude>,
) {
    for node in nodes {
        if let SpanNode::Include {
            site,
            path,
            children,
        } = node
        {
            let own = (site.file == root).then_some(site.span);
            match path {
                Some(path) => {
                    if let Some(site) = own.or(anchor)
                        && !out.iter().any(|d| d.path == *path)
                    {
                        out.push(DirectInclude {
                            path: path.clone(),
                            site,
                        });
                    }
                }
                None => collect_direct_includes(children, root, own.or(anchor), out),
            }
        }
    }
}

/// Run tokenize → `parse_program` → semantic → lint over an already-expanded
/// buffer and return every diagnostic resolved to root-buffer coordinates,
/// plus the [`Semantic`] model (for the CLI's non-diagnostic envelope sections).
///
/// This is the half the LSP's salsa `diagnostics` query calls — its input is
/// the memoized [`ExpandedFile`], so unchanged expansion → memo hit.
///
/// `index` answers the cross-file questions the resolve pass may ask. It is a
/// borrowed handle rather than an `Option` because absence already has a
/// representation — [`NullIndex`](oxabl_semantic::NullIndex), whose revision is
/// `ABSENT` — and one that resolution code can call unconditionally. Pass that
/// to get exactly the single-file answers this function gave before there was an
/// index at all; pass a real one and the caller's own file must already be
/// excluded from it, which is the *caller's* knowledge and not something
/// derivable from an expansion.
pub fn collect_from_expanded(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    lint_severities: &LintSeverityMap,
    index: &dyn WorkspaceIndex,
) -> (Option<Semantic>, CollectedDiagnostics) {
    collect_from_expanded_with_source_context(
        expanded,
        schema,
        schema_loaded,
        lint_severities,
        index,
        SourceContext::CompilationUnit,
    )
}

/// [`collect_from_expanded`] with an explicit root-source classification.
///
/// The compatibility entry point above keeps compilation-unit behavior for
/// callers without a root path. The shared pipeline uses this entry point when
/// it knows that an explicitly opened root is an include fragment.
pub fn collect_from_expanded_with_source_context(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    lint_severities: &LintSeverityMap,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
) -> (Option<Semantic>, CollectedDiagnostics) {
    collect_from_expanded_selecting(
        expanded,
        schema,
        schema_loaded,
        lint_severities,
        index,
        source_context,
        RuleSelection::All,
    )
}

/// Which findings a run reports.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RuleSelection {
    /// Every preprocessor, parse, semantic and lint finding.
    All,
    /// Only the findings of context-free lint rules
    /// ([`RuleMeta::context_free`](oxabl_lint::RuleMeta::context_free)). Nothing
    /// else is reported, so a buffer that does not parse or resolve alone, such
    /// as an include fragment, yields no noise.
    ContextFree,
}

/// [`collect_from_expanded_with_source_context`] with a choice of what to
/// report.
///
/// With [`RuleSelection::ContextFree`] the analysis still runs in full, because
/// the rules take the semantic model, but only the lint findings of
/// context-free rules that the configuration enables come back.
pub fn collect_from_expanded_selecting(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    lint_severities: &LintSeverityMap,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
    selection: RuleSelection,
) -> (Option<Semantic>, CollectedDiagnostics) {
    collect_from_expanded_with_summaries(
        expanded,
        schema,
        schema_loaded,
        lint_severities,
        index,
        source_context,
        selection,
        None,
    )
}

/// Collect with callee summaries in expanded byte coordinates.
#[allow(clippy::too_many_arguments)]
pub fn collect_from_expanded_with_summaries(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    lint_severities: &LintSeverityMap,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
    selection: RuleSelection,
    summaries: Option<&dyn oxabl_lint::CalleeSummaries>,
) -> (Option<Semantic>, CollectedDiagnostics) {
    collect_from_expanded_with_settings(
        expanded,
        index,
        &CollectSettings {
            schema,
            schema_loaded,
            lint_severities,
            source_context,
            selection,
            summaries,
            deprecations: None,
            external_packages: &[],
            workspace_class_listing_opaque: false,
            builtin_catalog_behind: false,
            sink: None,
            class_file: None,
        },
    )
}

/// [`collect_from_parsed`] when the caller has not lexed or parsed `expanded`
/// yet.
pub fn collect_from_expanded_with_settings(
    expanded: &ExpandedFile,
    index: &dyn WorkspaceIndex,
    settings: &CollectSettings<'_>,
) -> (Option<Semantic>, CollectedDiagnostics) {
    let tokens = expanded.tokenize();
    index.checkpoint();
    let mut parser = expanded.parser(&tokens);
    let program = parser.parse_program_between(|| index.checkpoint());
    index.checkpoint();
    collect_from_parsed(expanded, &tokens, &program, index, settings)
}

/// What a collection reads besides the expansion, the tokens, the tree and the
/// index.
pub struct CollectSettings<'a> {
    pub schema: &'a Schema,
    /// Whether `schema` came from files, so a miss in it is a fact.
    pub schema_loaded: bool,
    pub lint_severities: &'a LintSeverityMap,
    pub source_context: SourceContext,
    pub selection: RuleSelection,
    pub summaries: Option<&'a dyn oxabl_lint::CalleeSummaries>,
    /// Set by a client that reads doc comments, for `deprecated-use`.
    pub deprecations: Option<&'a dyn oxabl_lint::DeprecatedUses>,
    /// Lower-cased class name prefixes from `[build.external_packages]`.
    pub external_packages: &'a [String],
    /// Whether the workspace names .NET assemblies or unlisted include paths.
    pub workspace_class_listing_opaque: bool,
    /// Whether the project's OpenEdge is newer than the catalog of built-in types.
    pub builtin_catalog_behind: bool,
    /// Reads the run's shared facts once the rules ran, so a client can keep
    /// what they computed (the database effects) with no second analysis.
    pub sink: Option<&'a dyn SharedFactsSink>,
    /// Where the root class file sits on the include paths.
    pub class_file: Option<&'a oxabl_semantic::ClassFile>,
}

/// What a collection hands its shared facts to. The facts are computed on
/// first use and kept for the run, so a sink that asks for one the rules did
/// not need pays for it, and one the rules needed pays nothing.
pub trait SharedFactsSink {
    /// Called once for each collection, after the rules ran, with the tree, the
    /// context and the semantic model they read.
    fn collect(
        &self,
        shared: &oxabl_lint::RunShared<'_>,
        program: StmtList,
        ctx: &AnalysisContext<'_>,
        semantic: &Semantic,
    );
}

/// [`collect_from_expanded_with_summaries`] for a caller that holds the tokens
/// and the tree of `expanded.text`, so the text is not lexed or parsed again.
///
/// `tokens` must be `tokenize(&expanded.text)` and `program` the parse of them.
/// The statements and pools of a parse that keeps its comment table equal those
/// of a parse that drops it, so either one serves. The caller owns the proof
/// that they belong to this text; the check here is only that the tokens end at
/// the end of the text.
pub fn collect_from_parsed(
    expanded: &ExpandedFile,
    tokens: &[Token],
    program: &Program,
    index: &dyn WorkspaceIndex,
    settings: &CollectSettings<'_>,
) -> (Option<Semantic>, CollectedDiagnostics) {
    let CollectSettings {
        schema,
        schema_loaded,
        lint_severities,
        source_context,
        selection,
        summaries,
        deprecations,
        external_packages,
        workspace_class_listing_opaque,
        builtin_catalog_behind,
        sink,
        class_file,
    } = *settings;
    assert_tokens_end(tokens, expanded);
    let root = expanded.root;
    let mut out = CollectedDiagnostics::default();
    let everything = selection == RuleSelection::All;

    for d in expanded.preproc.iter().filter(|_| everything) {
        out.diagnostics.push(CollectedDiagnostic {
            diagnostic: d.clone(),
            source: DiagnosticSource::Preproc,
        });
    }

    out.parse_recovered = !program.errors.is_empty();

    let mut include_rows = IncludeRows::default();
    let mut include_maps = Vec::new();
    for err in program.errors.iter().filter(|_| everything).cloned() {
        let at_end = err.span.start as usize >= expanded.text.len();
        let mut d = err.into_diagnostic(root);
        let expanded_span = d.span.span;
        let resolved = resolve_diagnostic(&mut d, expanded)
            // An error at the end of the text (a block that is not closed) has
            // no byte to map: it is reported at the end of the root buffer. An
            // include fragment is partial by nature and is exempt.
            || (at_end && !source_context.is_include_fragment() && {
                d.span = expanded.resolve_end();
                true
            });
        if resolved {
            out.note_whole_end(&d, expanded_span, expanded);
            out.diagnostics.push(CollectedDiagnostic {
                diagnostic: d,
                source: DiagnosticSource::Parse,
            });
        } else if !at_end {
            // The error is inside an include, so it has no root position of
            // its own. It is never dropped: it is reported at the include's
            // site in the root and in the include file.
            out.diagnostics.push(CollectedDiagnostic {
                diagnostic: include_parse_error_at_site(&d, expanded, &mut include_maps),
                source: DiagnosticSource::Parse,
            });
            include_rows.add(d, DiagnosticSource::Parse, expanded, &mut out);
        }
    }

    // Built through the builders rather than as a struct literal, so
    // `index_loaded` comes from `with_index`'s single derivation — restating
    // "loaded means the revision is not ABSENT" here would be a second copy of
    // the rule that decides whether a cross-file miss is a fact about the
    // workspace or merely "we did not look". Only `schema_loaded` is assigned
    // directly: `new` infers it from an empty schema, and this path is handed the
    // caller's explicit answer, which is the whole point of the flag.
    let include_spans = expanded.include_spans();
    let ctx = lint_context(
        expanded,
        program,
        tokens,
        &include_spans,
        schema,
        schema_loaded,
        source_context,
    )
    .with_external_packages(external_packages)
    .with_class_file(class_file)
    .with_workspace_class_listing_opaque(workspace_class_listing_opaque)
    .with_builtin_catalog_behind(builtin_catalog_behind)
    .with_parse_recovered(out.parse_recovered)
    .with_unclosed_blocks(&program.unclosed_blocks)
    .with_lint_severities(lint_severities.clone())
    .with_index(index);
    let sem = analyze_file(program.statements, &ctx);
    let skipped_words = fixes::SkippedWords::new(expanded);
    let fixes = fixes::FixMapper::new(
        expanded,
        tokens,
        &skipped_words,
        source_context.is_include_fragment(),
        out.parse_recovered,
    );

    for d in sem.diagnostics.iter().filter(|_| everything) {
        let mut d = d.clone();
        let expanded_span = d.span.span;
        if resolve_diagnostic(&mut d, expanded) {
            d.fixes = fixes.map(std::mem::take(&mut d.fixes));
            out.note_whole_end(&d, expanded_span, expanded);
            out.diagnostics.push(CollectedDiagnostic {
                diagnostic: d,
                source: DiagnosticSource::Semantic,
            });
        } else {
            include_rows.add(d, DiagnosticSource::Semantic, expanded, &mut out);
        }
    }

    let shared = oxabl_lint::RunShared::default();
    let shared = match summaries {
        Some(provider) => shared.with_summaries(provider),
        None => shared,
    };
    let shared = match deprecations {
        Some(provider) => shared.with_deprecations(provider),
        None => shared,
    };
    let linted = oxabl_lint::Registry::builtin_shared().run_where_shared(
        program.statements,
        &sem,
        &ctx,
        |meta| everything || meta.context_free,
        &shared,
    );
    if let Some(sink) = sink {
        sink.collect(&shared, program.statements, &ctx, &sem);
    }
    let registry = oxabl_lint::Registry::builtin_shared();
    // The registry is shared by the process, so the codes of its use-site
    // rules are read once: a file with thousands of findings must not walk
    // every rule for each one.
    static USE_SITE_CODES: OnceLock<Vec<&'static str>> = OnceLock::new();
    for mut d in linted {
        // Another compile of the file can take a branch that this one skipped.
        if d.unless_skipped_text_holds
            .as_deref()
            .is_some_and(|word| skipped_words.may_hold(word))
        {
            continue;
        }
        // The class name findings are about the file that is compiled, so a
        // name that an include wrote is reported where the file includes it.
        if matches!(d.code.0, oxabl_lint::LINT0009 | oxabl_lint::LINT0010)
            && let Some(found) = include_finding(&d, expanded)
        {
            out.diagnostics.push(CollectedDiagnostic {
                diagnostic: found.diagnostic,
                source: DiagnosticSource::Lint,
            });
            continue;
        }
        if everything
            && USE_SITE_CODES
                .get_or_init(|| {
                    registry
                        .rules()
                        .map(|rule| rule.meta())
                        .filter(|meta| meta.use_site_in_includer)
                        .map(|meta| meta.code)
                        .collect()
                })
                .contains(&d.code.0)
            && let Some(found) = include_finding(&d, expanded)
        {
            out.include_findings.push(found);
            continue;
        }
        let expanded_span = d.span.span;
        if resolve_diagnostic(&mut d, expanded) {
            d.fixes = fixes.map(std::mem::take(&mut d.fixes));
            out.note_whole_end(&d, expanded_span, expanded);
            out.diagnostics.push(CollectedDiagnostic {
                diagnostic: d,
                source: DiagnosticSource::Lint,
            });
        } else if everything {
            include_rows.add(d, DiagnosticSource::Lint, expanded, &mut out);
        }
    }
    out.label_files = label_files(&out, expanded);

    (
        Some(sem),
        without_findings_of_encrypted_reach(out, expanded),
    )
}

/// An expanded file together with its pre-lexed tokens and parsed program.
#[derive(Clone, Copy)]
pub struct ParsedExpanded<'a> {
    pub expanded: &'a ExpandedFile,
    pub tokens: &'a [Token],
    pub program: &'a Program,
}

/// The one check a `*_from_parsed` function makes of the tokens it is given:
/// that they end at the end of the expanded text.
fn assert_tokens_end(tokens: &[Token], expanded: &ExpandedFile) {
    assert!(
        tokens
            .last()
            .is_some_and(|t| t.kind == Kind::Eof && t.end as usize == expanded.text.len()),
        "the tokens do not end at the end of the expanded text"
    );
}

fn is_encrypted_note(d: &Diagnostic) -> bool {
    d.code.0 == oxabl_workspace::ENCRYPTED_CODE
}

/// The one `SOURCE001` finding of a unit that reaches encrypted source, at any
/// include depth, or `None` when it reaches none.
///
/// It names the first encrypted include, and is anchored on the `{...}`
/// reference in the root's own bytes that leads to it: the reference itself, or
/// for a nested include the outermost reference of its chain.
fn encrypted_include_note(unreadable: &[UnreadableInclude], root: FileId) -> Option<Diagnostic> {
    let mut encrypted = unreadable.iter().filter(|include| include.encrypted);
    let first = encrypted.next()?;
    let more = encrypted
        .map(|include| &include.path)
        .filter(|path| **path != first.path)
        .collect::<HashSet<_>>()
        .len();
    let nested = first.site.file != root;
    let anchor = if nested {
        first.via.first().copied().filter(|site| site.file == root)
    } else {
        Some(first.site)
    }
    .unwrap_or(FileSpan {
        file: root,
        span: Span { start: 0, end: 0 },
    });
    let mut message = oxabl_workspace::encrypted_include_note(&first.name);
    if nested {
        message.push_str(" (reached through this include)");
    }
    if more > 0 {
        message.push_str(&format!(" (and {more} more encrypted)"));
    }
    Some(Diagnostic::warning(
        oxabl_workspace::ENCRYPTED_CODE,
        message,
        anchor,
    ))
}

/// A unit that reaches encrypted source reports that and nothing else.
///
/// An encrypted include is not read, so any finding of the unit may depend on
/// it: it may declare names, define temp-tables and preprocessor names, and
/// read or write the variables of its includer. A finding in the readable text
/// can be false, and its absence proves nothing. The unit is withheld whole:
/// parse, semantic and lint findings, and findings of readable includes.
fn without_findings_of_encrypted_reach(
    found: CollectedDiagnostics,
    expanded: &ExpandedFile,
) -> CollectedDiagnostics {
    match expanded.preproc.iter().find(|d| is_encrypted_note(d)) {
        Some(note) => CollectedDiagnostics::new(vec![CollectedDiagnostic {
            diagnostic: note.clone(),
            source: DiagnosticSource::Preproc,
        }]),
        None => found,
    }
}

/// The context the lint rules read for an expanded file. The inlay hints
/// build theirs here too, so the strict rules and the hints analyse the same
/// input.
fn lint_context<'a>(
    expanded: &'a ExpandedFile,
    program: &'a Program,
    tokens: &'a [oxabl_lexer::Token],
    include_spans: &'a [Span],
    schema: &'a Schema,
    schema_loaded: bool,
    source_context: SourceContext,
) -> AnalysisContext<'a> {
    let mut ctx = AnalysisContext::new(expanded.root, &expanded.text, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_include_regions(include_spans)
        .with_included_sources(expanded)
        .with_source_context(source_context)
        .with_tokens(tokens)
        .with_elided(expanded.elided_offsets())
        .with_elided_includes(expanded.elided_include_offsets())
        .with_build_choices(expanded);
    ctx.schema_loaded = schema_loaded;
    ctx
}

/// What the database inlay hints read besides the expanded file: the context
/// of the lint run.
pub struct HintSettings<'a> {
    pub schema: &'a Schema,
    /// Whether `schema` came from files, so a miss in it is a fact.
    pub schema_loaded: bool,
    pub source_context: SourceContext,
    /// The index the lint run reads: a class whose base class it cannot read
    /// gets no hint for a table the base class may shadow, as it gets no
    /// finding.
    pub index: &'a dyn WorkspaceIndex,
}

/// The database inlay hints of an expanded file, in its expanded coordinates:
/// the facts the strict database rules read, selected as they select them
/// ([`oxabl_lint::hints`]). No lint rule runs.
pub fn database_hints_from_expanded(
    expanded: &ExpandedFile,
    settings: &HintSettings<'_>,
    kinds: oxabl_lint::hints::HintKinds,
) -> Vec<oxabl_lint::hints::DatabaseHint> {
    if kinds.none() {
        return Vec::new();
    }
    let tokens = expanded.tokenize();
    let program = expanded.parser(&tokens).parse_program();
    database_hints_from_parsed(
        ParsedExpanded {
            expanded,
            tokens: &tokens,
            program: &program,
        },
        settings,
        kinds,
    )
}

/// [`database_hints_from_expanded`] for a caller that holds the tokens and
/// the tree of `expanded.text`, with the contract of [`collect_from_parsed`].
pub fn database_hints_from_parsed(
    parsed: ParsedExpanded<'_>,
    settings: &HintSettings<'_>,
    kinds: oxabl_lint::hints::HintKinds,
) -> Vec<oxabl_lint::hints::DatabaseHint> {
    let ParsedExpanded {
        expanded,
        tokens,
        program,
    } = parsed;
    let HintSettings {
        schema,
        schema_loaded,
        source_context,
        index,
    } = *settings;
    if kinds.none() {
        return Vec::new();
    }
    assert_tokens_end(tokens, expanded);
    let include_spans = expanded.include_spans();
    let ctx = lint_context(
        expanded,
        program,
        tokens,
        &include_spans,
        schema,
        schema_loaded,
        source_context,
    )
    .with_index(index)
    .with_parse_recovered(!program.errors.is_empty());
    let shared = oxabl_lint::RunShared::default();
    oxabl_lint::hints::database_hints(program.statements, &ctx, &shared, kinds)
}

/// Where a finding sits and what it is, apart from its message: the fold key of
/// [`IncludeRows`]. It holds plain data, so a lookup hashes a few integers and
/// two short static strings and allocates nothing.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
struct RowKey {
    /// The number of the include file, the same for each expansion of it.
    file: u32,
    start: u32,
    end: u32,
    code: &'static str,
    severity: &'static str,
}

/// Builds [`CollectedDiagnostics::include_origin`], folding findings that agree
/// on path, span, code, severity and message into one row.
#[derive(Default)]
struct IncludeRows {
    /// The newest row of each key. Rows of one key differ in their message, and
    /// are linked through `older`.
    newest: FxHashMap<RowKey, usize>,
    /// For each row of `include_origin`, the next older row of its key.
    older: Vec<Option<usize>>,
    /// Per include expansion, which expansion of its file it is, how many that
    /// file has, and the number of that file. Counted on the first row.
    occurrences: Vec<(u32, u32, u32)>,
}

impl IncludeRows {
    /// Add `d`, whose span is in the expanded buffer, when it sits in an include
    /// file. A finding in no file on disk is dropped, like any finding that is not
    /// in the root.
    fn add(
        &mut self,
        mut d: Diagnostic,
        source: DiagnosticSource,
        expanded: &ExpandedFile,
        out: &mut CollectedDiagnostics,
    ) {
        let Some((include, file, span)) = expanded.resolve_include_origin(d.span.span) else {
            return;
        };
        if self.occurrences.is_empty() {
            self.occurrences = expanded.include_occurrences();
        }
        let (occurrence, occurrences, path_id) = self.occurrences[include as usize];
        let occurrence = IncludeOccurrence {
            chain: expanded.include_chain(include),
            occurrence,
            occurrences,
        };
        let key = RowKey {
            file: path_id,
            start: span.start,
            end: span.end,
            code: d.code.0,
            severity: d.severity.as_str(),
        };
        let mut candidate = self.newest.get(&key).copied();
        while let Some(row) = candidate {
            let found = &mut out.include_origin[row];
            if found.diagnostic.message == d.message {
                // Two expansions can see different names.
                if found.diagnostic.hint != d.hint {
                    found.diagnostic.drop_hint();
                }
                found.expansions.push(occurrence);
                return;
            }
            candidate = self.older[row];
        }
        d.span = FileSpan { file, span };
        d.labels.retain_mut(|label| resolve_label(label, expanded));
        // A fix never edits an include file.
        d.fixes.clear();
        let row = out.include_origin.len();
        self.older.push(self.newest.insert(key, row));
        out.include_origin.push(IncludeOriginDiagnostic {
            diagnostic: d,
            source,
            path: expanded.included[include as usize].path.clone(),
            expansions: vec![occurrence],
        });
    }
}

/// Parse and analyze `expanded` and return the semantic model and whether the
/// parse recovered an error, with no lint rule run and no finding collected.
///
/// What a client needs when it reads the model and nothing else, such as one
/// that builds a dependency edge set. It does the work of
/// [`collect_from_expanded_with_source_context`] up to the model and stops there.
/// The model is that one, bar the type of each expression: the type-check pass is
/// skipped (see [`analyze_file_untyped`]).
pub fn analyze_from_expanded(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
) -> (Semantic, bool) {
    analyze_from_expanded_inspecting(
        expanded,
        schema,
        schema_loaded,
        index,
        source_context,
        |_, _, _, _| (),
    )
    .0
}

/// [`analyze_from_expanded`], and what `inspect` makes of the parsed program
/// of the expanded text, its text and its tokens, so a caller reads the parse
/// without a second one.
pub fn analyze_from_expanded_inspecting<T>(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
    inspect: impl FnOnce(StmtList, &AstPools, &str, &[Token]) -> T,
) -> ((Semantic, bool), T) {
    let env = AnalysisEnv {
        schema,
        schema_loaded,
        index,
        source_context,
    };
    analyze_from_expanded_sinking(expanded, env, inspect, None)
}

/// What an analysis of one expanded file runs against.
#[derive(Clone, Copy)]
pub struct AnalysisEnv<'a> {
    pub schema: &'a Schema,
    pub schema_loaded: bool,
    pub index: &'a dyn WorkspaceIndex,
    pub source_context: SourceContext,
}

/// [`analyze_from_expanded_inspecting`] that also hands the run's shared facts
/// to `sink`, with no lint rule run: the sink asks for the facts it wants
/// (the database effects, say) and nothing else is computed.
pub fn analyze_from_expanded_sinking<T>(
    expanded: &ExpandedFile,
    env: AnalysisEnv<'_>,
    inspect: impl FnOnce(StmtList, &AstPools, &str, &[Token]) -> T,
    sink: Option<&dyn SharedFactsSink>,
) -> ((Semantic, bool), T) {
    let mut inspect = Some(inspect);
    let mut inspected = None;
    let (semantic, first_error) = analyze_expanded(
        expanded,
        env,
        false,
        &mut |program, pools, text, tokens| {
            if let Some(inspect) = inspect.take() {
                inspected = Some(inspect(program, pools, text, tokens));
            }
        },
        sink,
    );
    (
        (semantic, first_error.is_some()),
        inspected.expect("the parsed program was inspected"),
    )
}

/// [`analyze_from_expanded`] with the navigation sites recorded
/// ([`SymbolTable::sites`](oxabl_semantic::SymbolTable::sites)), for go to
/// definition and document links.
pub fn analyze_for_navigation(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
) -> Semantic {
    analyze_for_navigation_checked(expanded, schema, schema_loaded, index, source_context).0
}

/// [`analyze_for_navigation`] and where the parser first recovered from an
/// error, in expanded coordinates: the sites of a damaged statement can be
/// missing.
pub fn analyze_for_navigation_checked(
    expanded: &ExpandedFile,
    schema: &Schema,
    schema_loaded: bool,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
) -> (Semantic, Option<VirtualSpan>) {
    let env = AnalysisEnv {
        schema,
        schema_loaded,
        index,
        source_context,
    };
    analyze_expanded(expanded, env, true, &mut |_, _, _, _| (), None)
}

/// [`analyze_for_navigation_checked`] for a caller that holds the tokens and
/// the tree of `expanded.text`, with the contract of [`collect_from_parsed`].
pub fn analyze_for_navigation_parsed(
    parsed: ParsedExpanded<'_>,
    schema: &Schema,
    schema_loaded: bool,
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
) -> (Semantic, Option<VirtualSpan>) {
    let ParsedExpanded {
        expanded,
        tokens,
        program,
    } = parsed;
    assert_tokens_end(tokens, expanded);
    analyze_program(
        (expanded, program),
        (schema, schema_loaded),
        index,
        source_context,
        true,
    )
}

/// What reads the parse of an analysis: the statements with their pools, the
/// text and the tokens.
type ParseInspector<'a> = dyn FnMut(StmtList, &AstPools, &str, &[Token]) + 'a;

fn analyze_expanded(
    expanded: &ExpandedFile,
    env: AnalysisEnv<'_>,
    record_sites: bool,
    inspect: &mut ParseInspector<'_>,
    sink: Option<&dyn SharedFactsSink>,
) -> (Semantic, Option<VirtualSpan>) {
    let AnalysisEnv {
        schema,
        schema_loaded,
        index,
        source_context,
    } = env;
    let timing = std::env::var_os("OXABL_EDGE_PROFILE").map(|_| std::time::Instant::now());
    let tokens = expanded.tokenize();
    let lexed = timing.map(|t| t.elapsed());
    let mut parser = expanded.parser(&tokens);
    let program = parser.parse_program();
    let parsed = timing.map(|t| t.elapsed());
    inspect(program.statements, &program.pools, &expanded.text, &tokens);
    let (sem, recovered) = analyze_program(
        (expanded, &program),
        (schema, schema_loaded),
        index,
        source_context,
        record_sites,
    );
    if let Some(sink) = sink {
        let include_spans = expanded.include_spans();
        let ctx = lint_context(
            expanded,
            &program,
            &tokens,
            &include_spans,
            schema,
            schema_loaded,
            source_context,
        )
        .with_index(index);
        sink.collect(
            &oxabl_lint::RunShared::default(),
            program.statements,
            &ctx,
            &sem,
        );
    }
    let analyzed = timing.map(|t| t.elapsed());
    drop(program);
    drop(tokens);
    if let Some(t) = timing {
        eprintln!(
            "PHASE lex={} parse={} semantic={} drop={}",
            lexed.unwrap().as_nanos(),
            (parsed.unwrap() - lexed.unwrap()).as_nanos(),
            (analyzed.unwrap() - parsed.unwrap()).as_nanos(),
            (t.elapsed() - analyzed.unwrap()).as_nanos()
        );
    }
    (sem, recovered)
}

/// The untyped semantic pass over a parsed expansion, and where the parser
/// first recovered from an error.
fn analyze_program(
    (expanded, program): (&ExpandedFile, &Program),
    (schema, schema_loaded): (&Schema, bool),
    index: &dyn WorkspaceIndex,
    source_context: SourceContext,
    record_sites: bool,
) -> (Semantic, Option<VirtualSpan>) {
    let elided_includes = expanded.elided_include_offsets();
    let mut ctx = AnalysisContext::new(expanded.root, &expanded.text, schema, &program.pools)
        .with_index(index)
        .with_source_context(source_context)
        .with_sites(record_sites)
        .with_unclosed_blocks(&program.unclosed_blocks)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_elided_includes(elided_includes)
        .with_parse_recovered(!program.errors.is_empty());
    ctx.schema_loaded = schema_loaded;
    let sem = analyze_file_untyped(program.statements, &ctx);
    let recovered = program
        .errors
        .first()
        .map(|error| VirtualSpan::new(error.span.start, error.span.end));
    (sem, recovered)
}

/// The parse error `d`, whose span is not in the root's own bytes, as a
/// diagnostic at the `{...}` site in the root that brought the text in. Its
/// message says where the error is: in an include file, or in the value of a
/// preprocessor name or an include argument. When no site leads to the text,
/// it sits at the end of the root, so it is never dropped. `maps` keeps the
/// line table of each include text, so many errors in one include scan it once.
fn include_parse_error_at_site(
    d: &Diagnostic,
    expanded: &ExpandedFile,
    maps: &mut Vec<(FileId, SourceMap)>,
) -> Diagnostic {
    let place = expanded
        .resolve_include_span(d.span.span)
        .map(|(path, span, _)| {
            let name = path.file_name().map_or_else(
                || path.display().to_string(),
                |name| name.to_string_lossy().into_owned(),
            );
            let line_col = expanded
                .resolve_include_origin(d.span.span)
                .and_then(|(_, file, _)| {
                    let text = expanded.file_text(file)?;
                    let at = match maps.iter().position(|(known, _)| *known == file) {
                        Some(at) => at,
                        None => {
                            maps.push((file, SourceMap::new(text)));
                            maps.len() - 1
                        }
                    };
                    Some(maps[at].1.lookup(span.start as usize))
                })
                .map(|(line, column)| format!(":{line}:{column}"))
                .unwrap_or_default();
            format!("{name}{line_col}")
        })
        .unwrap_or_else(|| "the value of a preprocessor name or an include argument".to_string());
    let mut at_site = d.clone();
    at_site.fixes.clear();
    at_site.message = format!("{} (in {place})", d.message);
    at_site.span = match expanded.resolve_include_site(d.span.span) {
        Some(site) => FileSpan {
            file: expanded.root,
            span: site,
        },
        None => expanded.resolve_end(),
    };
    at_site.labels.clear();
    at_site
}

/// `d` as a finding at the `{...}` site of the include that holds its anchor,
/// or `None` when its anchor is in the root file or in no file on disk.
fn include_finding(d: &Diagnostic, expanded: &ExpandedFile) -> Option<IncludeFinding> {
    let (path, span, site) = expanded.resolve_include_span(d.span.span)?;
    let mut diagnostic = d.clone();
    diagnostic.fixes.clear();
    diagnostic.span = FileSpan {
        file: expanded.root,
        span: site,
    };
    diagnostic
        .labels
        .retain_mut(|label| resolve_label(label, expanded));
    Some(IncludeFinding {
        diagnostic,
        path: path.to_path_buf(),
        span,
    })
}

/// Place `label` in the bytes of the file that wrote it: the root, or the
/// physical include file. `false` for text that no file on disk wrote.
fn resolve_label(label: &mut oxabl_common::Label, expanded: &ExpandedFile) -> bool {
    let at = label.span.span;
    if let Some(fs) = expanded.resolve_span(at) {
        label.span = fs;
        return true;
    }
    match expanded.resolve_include_origin(at) {
        Some((_, file, span)) if expanded.file_path(file).is_some() => {
            label.span = FileSpan { file, span };
            true
        }
        _ => false,
    }
}

/// The [`CollectedDiagnostics::label_files`] of `out`.
fn label_files(out: &CollectedDiagnostics, expanded: &ExpandedFile) -> Vec<LabelFile> {
    let mut files: Vec<LabelFile> = Vec::new();
    let labels = out
        .diagnostics
        .iter()
        .map(|c| &c.diagnostic)
        .chain(out.include_origin.iter().map(|c| &c.diagnostic))
        .chain(out.include_findings.iter().map(|c| &c.diagnostic))
        .flat_map(|d| &d.labels);
    for label in labels {
        let file = label.span.file;
        if file == expanded.root || files.iter().any(|known| known.file == file) {
            continue;
        }
        if let Some(path) = expanded.file_path(file) {
            files.push(LabelFile {
                file,
                path: path.to_path_buf(),
                text: expanded.file_text(file).cloned(),
            });
        }
    }
    files
}

/// Resolve a diagnostic's expanded span (and label spans) to root coordinates.
/// `false`, with `d` unchanged, when its origin is not the root buffer (R8).
fn resolve_diagnostic(d: &mut Diagnostic, expanded: &ExpandedFile) -> bool {
    let Some(span) = expanded.resolve_span(d.span.span) else {
        return false;
    };
    d.span = span;
    d.labels.retain_mut(|label| resolve_label(label, expanded));
    true
}

/// Run the full pipeline for `source` and return every diagnostic, resolved to
/// root-buffer coordinates. See the module docs for the meaning of each
/// argument; `preprocess` mirrors the CLI `--preprocess` toggle (the LSP always
/// passes `true`, R6).
#[allow(clippy::too_many_arguments)]
pub fn collect_diagnostics(
    root: FileId,
    source: &str,
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    schema: &Schema,
    schema_loaded: bool,
    lint_severities: &LintSeverityMap,
    preprocess: bool,
) -> CollectedDiagnostics {
    collect_with_model(
        root,
        source,
        fs,
        include_paths,
        schema,
        schema_loaded,
        lint_severities,
        preprocess,
    )
    .1
}

/// Like [`collect_diagnostics`], but also returns the [`Semantic`] model so the
/// CLI `analyze` dump can render the non-diagnostic envelope sections without a
/// second analysis pass. The model is `None` only when preprocessing failed
/// fatally (no parse possible).
///
/// # No cross-file index
///
/// This composition and [`collect_diagnostics`] predate the workspace index and
/// answer **single-file**, passing [`NullIndex`]. That is deliberate rather than
/// pending work: an index needs the asking file's own identity so it can be
/// excluded from its own lookups, and these two take a source string and an
/// include-path list — nothing that says *which file* the string is. The client
/// that does know is `oxabl_pipeline::LintPipeline` (named in prose because it
/// sits *above* this crate), which is why it drives [`expand_source`] and
/// [`collect_from_expanded`] directly and passes a real index.
#[allow(clippy::too_many_arguments)]
pub fn collect_with_model(
    root: FileId,
    source: &str,
    fs: &dyn FileSystem,
    include_paths: &[PathBuf],
    schema: &Schema,
    schema_loaded: bool,
    lint_severities: &LintSeverityMap,
    preprocess: bool,
) -> (Option<Semantic>, CollectedDiagnostics) {
    match expand_source(root, source, fs, include_paths, preprocess) {
        Ok(expanded) => collect_from_expanded(
            &expanded,
            schema,
            schema_loaded,
            lint_severities,
            &NullIndex,
        ),
        Err(preproc_errors) => {
            let mut out = CollectedDiagnostics::default();
            for d in preproc_errors {
                out.diagnostics.push(CollectedDiagnostic {
                    diagnostic: d,
                    source: DiagnosticSource::Preproc,
                });
            }
            (None, out)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_schema::test_support::customer_schema;
    use oxabl_workspace::InMemoryFileSystem;

    const ROOT: FileId = FileId::new(1);

    /// Collect diagnostics for a single root buffer with an empty schema and no
    /// include search path, preprocessing on.
    fn collect_simple(source: &str) -> CollectedDiagnostics {
        let fs = InMemoryFileSystem::new();
        let schema = Schema::empty();
        collect_diagnostics(
            ROOT,
            source,
            &fs,
            &[],
            &schema,
            false,
            &LintSeverityMap::new(),
            true,
        )
    }

    fn codes(c: &CollectedDiagnostics) -> Vec<&str> {
        c.all().map(|d| d.diagnostic.code.0).collect()
    }

    /// An expansion whose chunk table is supplied directly.
    ///
    /// Built rather than preprocessed, because the boundary cases below are about the
    /// offset table's shape and a source fixture reaches them only by coincidence.
    /// `chunks` is `(virt_start, len, file, real_start)` in expansion order.
    fn expansion_with(chunks: &[(u32, u32, u32, u32)]) -> ExpandedFile {
        ExpandedFile {
            text: String::new(),
            chunks: chunks
                .iter()
                .map(|(virt_start, len, file, real_start)| ExpandedChunk {
                    virt_start: *virt_start,
                    len: *len,
                    file: *file,
                    real_start: *real_start,
                    origin: ChunkOrigin::Root,
                })
                .collect(),
            include_regions: Vec::new(),
            included: Vec::new(),
            preproc: Vec::new(),
            nested_preproc: Vec::new(),
            dependencies: Vec::new(),
            dependency_paths: Vec::new(),
            direct_includes: Vec::new(),
            include_origins: Vec::new(),
            file_paths: Vec::new(),
            unresolved_includes: Vec::new(),
            nested_unresolved_includes: Vec::new(),
            unreadable_includes: Vec::new(),
            resolved_includes: Vec::new(),
            skipped_includes: Vec::new(),
            skipped_text: Vec::new(),
            conditional_chains: Vec::new(),
            skipped_sources: Vec::new(),
            branches: Vec::new(),
            include_files: Vec::new(),
            expansion_ids: Vec::new(),
            include_texts: Vec::new(),
            missed_expansion: false,
            file_texts: Vec::new(),
            text_losses: Vec::new(),
            elided_offsets: Vec::new(),
            elided_include_offsets: Vec::new(),
            defines: Vec::new(),
            include_arguments: Vec::new(),
            branches_tracked: false,
            root: ROOT,
            identity: false,
        }
    }

    /// The root's own text, then an include's, then the root's again: the shape every
    /// file with an include site has.
    fn root_include_root() -> ExpandedFile {
        expansion_with(&[
            (0, 10, ROOT.raw(), 0),
            (10, 20, 2, 0),
            (30, 10, ROOT.raw(), 10),
        ])
    }

    #[test]
    fn each_include_expansion_knows_which_of_its_files_expansions_it_is() {
        let mut expanded = root_include_root();
        expanded.included = ["a.i", "b.i", "a.i", "a.i"]
            .into_iter()
            .map(|path| IncludedFile {
                path: PathBuf::from(path),
                file: None,
                parent: None,
                site: None,
                virt: Span { start: 0, end: 0 },
            })
            .collect();
        assert_eq!(
            expanded.include_occurrences(),
            [(1, 3, 0), (1, 1, 1), (2, 3, 0), (3, 3, 0)]
        );
    }

    /// A span ending exactly where the next chunk begins keeps its extent (R17).
    ///
    /// The defect: `end` is exclusive, so it names the byte *after* the span, but it
    /// was resolved as though it were a byte of the span. At a chunk boundary that byte
    /// belongs to the next chunk — an include — so the origin check failed and the span
    /// collapsed to zero width. The token immediately before an include site is exactly
    /// this case, and a client asked to jump to it landed on an empty range.
    #[test]
    fn a_span_ending_on_a_chunk_boundary_keeps_its_extent() {
        let expanded = root_include_root();

        let resolved = expanded
            .resolve_root_span(Span { start: 4, end: 10 })
            .expect("a span that starts in the root resolves");

        assert_eq!(
            resolved,
            Span { start: 4, end: 10 },
            "a span ending where the include begins must keep its six bytes"
        );
    }

    /// The same failure at the other boundary: a span ending at the very end of the
    /// expansion had no offset past it to resolve at all.
    #[test]
    fn a_span_ending_at_the_end_of_the_expansion_keeps_its_extent() {
        let expanded = root_include_root();

        let resolved = expanded
            .resolve_root_span(Span { start: 34, end: 40 })
            .expect("a span in the trailing root chunk resolves");

        assert_eq!(resolved, Span { start: 14, end: 20 });
    }

    /// A span wholly inside one chunk was never broken, and must stay that way.
    #[test]
    fn a_span_inside_one_chunk_is_unaffected() {
        let expanded = root_include_root();

        assert_eq!(
            expanded.resolve_root_span(Span { start: 32, end: 36 }),
            Some(Span { start: 12, end: 16 })
        );
    }

    /// A zero-length span is a caret, and stays one — it must not become negative,
    /// panic on the `end - 1`, or acquire width it never had.
    #[test]
    fn a_zero_length_span_at_a_boundary_stays_zero_length() {
        let expanded = root_include_root();

        // The first and last byte of each root chunk, so both edges of the boundary
        // arithmetic are covered.
        for (virt, real) in [(0, 0), (9, 9), (30, 10), (39, 19)] {
            assert_eq!(
                expanded.resolve_root_span(Span {
                    start: virt,
                    end: virt
                }),
                Some(Span {
                    start: real,
                    end: real
                }),
                "a caret at {virt} must stay a caret at {real}"
            );
        }
    }

    /// A span reaching past its start chunk is truncated at that chunk, not collapsed.
    ///
    /// The bytes beyond the boundary are not the root file's contiguous bytes, so there
    /// is no honest longer answer — and the previous behaviour, collapsing to zero
    /// width, threw away the extent that *was* known.
    #[test]
    fn a_span_crossing_a_chunk_boundary_is_truncated_rather_than_collapsed() {
        let expanded = root_include_root();

        let resolved = expanded
            .resolve_root_span(Span { start: 6, end: 35 })
            .expect("the start is in the root");

        assert_eq!(
            resolved,
            Span { start: 6, end: 10 },
            "the extent must stop at the chunk boundary rather than vanish"
        );
    }

    /// A span whose start is inside an include is not the root's to report (R8).
    #[test]
    fn a_span_starting_inside_an_include_has_no_root_span() {
        let expanded = root_include_root();
        assert_eq!(
            expanded.resolve_root_span(Span { start: 12, end: 18 }),
            None
        );
    }

    /// The search and the scan it replaced agree on every offset.
    ///
    /// Pinned over a deep table rather than a two-chunk one, because a binary search
    /// that is wrong at a boundary is right everywhere else — the fixture has to have
    /// enough boundaries for a wrong one to show.
    #[test]
    fn the_binary_search_agrees_with_a_linear_scan_at_every_offset() {
        let chunks: Vec<(u32, u32, u32, u32)> = (0..16)
            .map(|index| {
                let file = if index % 2 == 0 {
                    ROOT.raw()
                } else {
                    index + 10
                };
                (index * 7, 7, file, index * 3)
            })
            .collect();
        let expanded = expansion_with(&chunks);

        for virt in 0..(16 * 7 + 4) {
            let scanned = expanded
                .chunks
                .iter()
                .find(|chunk| virt >= chunk.virt_start && virt < chunk.virt_start + chunk.len)
                .map(|chunk| {
                    (
                        FileId::new(chunk.file),
                        chunk.real_start + (virt - chunk.virt_start),
                    )
                });
            assert_eq!(
                expanded.resolve(virt),
                scanned,
                "the search and the scan disagree at {virt}"
            );
        }
    }

    /// The identity mapping — preprocessing off, so no chunk table — is untouched.
    #[test]
    fn an_expansion_with_no_chunks_maps_a_span_to_itself() {
        let expanded = expansion_with(&[]);
        assert_eq!(
            expanded.resolve_root_span(Span { start: 3, end: 11 }),
            Some(Span { start: 3, end: 11 })
        );
    }

    /// The invariant the search rests on, over a table a real expansion produced.
    #[test]
    fn the_chunk_table_is_emitted_in_increasing_order() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            std::path::PathBuf::from("./outer.i"),
            "{inner.i}\nDEFINE VARIABLE a AS INTEGER.\n",
        );
        fs.insert(
            std::path::PathBuf::from("./inner.i"),
            "DEFINE VARIABLE b AS INTEGER.\n",
        );
        let expanded = expand_source(
            ROOT,
            "{outer.i}\nMESSAGE a.\n{outer.i}\nMESSAGE b.\n",
            &fs,
            &[std::path::PathBuf::from(".")],
            true,
        )
        .expect("the fixture expands");

        assert!(
            expanded.chunks.len() > 2,
            "a nested include must produce several chunks, got {}",
            expanded.chunks.len()
        );
        for pair in expanded.chunks.windows(2) {
            assert!(
                pair[0].virt_start + pair[0].len <= pair[1].virt_start,
                "chunks must not overlap or go backwards: {:?} then {:?}",
                pair[0],
                pair[1]
            );
        }
    }

    #[test]
    fn an_include_read_twice_has_a_place_in_each_expansion() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(std::path::PathBuf::from("./use.i"), "x = 1.\n");
        let expanded = expand_source(
            ROOT,
            "PROCEDURE a:\n{use.i}\nEND.\nPROCEDURE b:\n{use.i}\nEND.\n",
            &fs,
            &[std::path::PathBuf::from(".")],
            true,
        )
        .expect("the fixture expands");
        let ids: Vec<FileId> = expanded
            .include_expansions()
            .iter()
            .filter_map(|expansion| expansion.file)
            .collect();
        assert_eq!(ids.len(), 2, "one id per expansion");
        let places: Vec<u32> = ids
            .iter()
            .flat_map(|id| expanded.expanded_offsets(*id, 0))
            .collect();
        assert_eq!(places.len(), 2, "{places:?}");
        assert_ne!(places[0], places[1]);
        for place in &places {
            assert_eq!(
                &expanded.text[*place as usize..*place as usize + 6],
                "x = 1."
            );
        }
        assert_eq!(expanded.expanded_offset(ids[0], 0), Some(places[0]));
        assert!(expanded.expanded_offsets(ids[0], 500).is_empty());
    }

    #[test]
    fn unused_variable_fires() {
        let c = collect_simple("DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
        assert!(codes(&c).contains(&"LINT0002"), "got {:?}", codes(&c));
    }

    // Covers R6: parse-error recovery still yields semantic/lint diagnostics.
    #[test]
    fn parse_error_recovery_still_lints() {
        let src =
            "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n@ @ @\nDEFINE VARIABLE y AS INTEGER NO-UNDO.\n";
        let c = collect_simple(src);
        let cs = codes(&c);
        assert!(
            cs.contains(&"PARSE001"),
            "expected a parse error, got {cs:?}"
        );
        assert!(
            cs.contains(&"LINT0002"),
            "expected lint despite parse error, got {cs:?}"
        );
        assert!(c.diagnostics.len() >= 2, "got {cs:?}");
    }

    // Covers R9: include-resident symbol used in root is not flagged undefined.
    #[test]
    fn include_resident_symbol_not_undefined() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            "/proj/defs.i".into(),
            "DEFINE VARIABLE fromInclude AS INTEGER NO-UNDO.\n",
        );
        let schema = Schema::empty();
        let src = "{defs.i}\nfromInclude = 5.\n";
        let c = collect_diagnostics(
            ROOT,
            src,
            &fs,
            &["/proj".into()],
            &schema,
            false,
            &LintSeverityMap::new(),
            true,
        );
        assert!(
            !codes(&c).contains(&"LINT0001"),
            "include-resident symbol must not be undefined, got {:?}",
            codes(&c)
        );
    }

    // Covers R8: a diagnostic whose origin is inside an expanded include is
    // dropped from the root buffer's set.
    #[test]
    fn include_origin_diagnostic_dropped() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            "/proj/defs.i".into(),
            "DEFINE VARIABLE onlyInInclude AS INTEGER NO-UNDO.\n",
        );
        let schema = Schema::empty();
        let src = "{defs.i}\nMESSAGE \"hi\".\n";
        let c = collect_diagnostics(
            ROOT,
            src,
            &fs,
            &["/proj".into()],
            &schema,
            false,
            &LintSeverityMap::new(),
            true,
        );
        assert!(
            !codes(&c).contains(&"LINT0002"),
            "include-origin diagnostic must be dropped, got {:?}",
            codes(&c)
        );
    }

    // Covers R10: schema-gated LINT0003 is dark without a schema, live with one.
    #[test]
    fn schema_gated_unknown_field() {
        let fs = InMemoryFileSystem::new();
        let src = "FIND FIRST Customer.\nMESSAGE Customer.NoSuchField.\n";

        let empty = Schema::empty();
        let dark = collect_diagnostics(
            ROOT,
            src,
            &fs,
            &[],
            &empty,
            false,
            &LintSeverityMap::new(),
            true,
        );
        assert!(
            !codes(&dark).contains(&"LINT0003"),
            "LINT0003 must be dark without a schema, got {:?}",
            codes(&dark)
        );

        let schema = customer_schema();
        let live = collect_diagnostics(
            ROOT,
            src,
            &fs,
            &[],
            &schema,
            true,
            &LintSeverityMap::new(),
            true,
        );
        assert!(
            codes(&live).contains(&"LINT0003"),
            "LINT0003 must fire on a bad field under a loaded schema, got {:?}",
            codes(&live)
        );
    }

    // A missing include or an undefined `{&name}` after the record phrase
    // may be the lock phrase: LK001 does not call the lock the default.
    #[test]
    fn an_elided_reference_in_a_read_hides_its_lock_from_lk001() {
        let mut map = LintSeverityMap::new();
        map.base_mut().enable_group("strict.locks");
        let schema = customer_schema();
        let lk001 = |src: &str| {
            let fs = InMemoryFileSystem::new();
            let out = collect_diagnostics(ROOT, src, &fs, &[], &schema, true, &map, true);
            codes(&out).iter().filter(|c| **c == "LK001").count()
        };
        assert_eq!(
            lk001("FIND FIRST Customer WHERE Customer.CustNum = 1.\n"),
            1
        );
        assert_eq!(lk001("FIND FIRST Customer {missing.i}.\n"), 0);
        assert_eq!(lk001("FIND FIRST Customer {&lock}.\n"), 0);
        assert_eq!(
            lk001("&SCOPED-DEFINE lock NO-LOCK\nFIND FIRST Customer {&lock}.\n"),
            0
        );
    }

    // A missing include anywhere in a file leaves it unjudged by the lock
    // rules: the text may write or release the record, or hold a block, a
    // buffer or a transaction. A file that has no such include is judged as
    // before.
    #[test]
    fn a_missing_include_hides_a_write_from_the_lock_rules() {
        let mut map = LintSeverityMap::new();
        map.base_mut().enable_group("strict.locks");
        let schema = customer_schema();
        let run = |src: &str| {
            let fs = InMemoryFileSystem::new();
            collect_diagnostics(ROOT, src, &fs, &[], &schema, true, &map, true)
        };
        let lk001 = |src: &str| codes(&run(src)).iter().filter(|c| **c == "LK001").count();
        let lk002 = |src: &str| codes(&run(src)).iter().filter(|c| **c == "LK002").count();

        let read = "DO FOR Customer:\n  FIND FIRST Customer WHERE Customer.CustNum = 1.\n";
        let tail = "  MESSAGE Customer.Name.\nEND.\n";
        assert_eq!(lk001(&format!("{read}  MESSAGE \"a\".\n{tail}")), 1);
        assert_eq!(lk001(&format!("{read}  {{missing.i}}\n{tail}")), 0);
        assert_eq!(
            lk001(&format!(
                "DO FOR Customer:\n  {{missing.i}}\n{}{tail}",
                &read[17..]
            )),
            0
        );

        let tx =
            "DO TRANSACTION:\n  FIND FIRST Customer WHERE Customer.CustNum = 1 EXCLUSIVE-LOCK.\n";
        assert_eq!(
            lk002(&format!("{tx}  MESSAGE \"a\".\nEND.\nMESSAGE \"b\".\n")),
            1
        );
        assert_eq!(
            lk002(&format!("{tx}  {{missing.i}}\nEND.\nMESSAGE \"b\".\n")),
            0
        );
        assert_eq!(
            lk002(&format!(
                "DO TRANSACTION:\n  {{missing.i}}\n{}  MESSAGE \"a\".\nEND.\nMESSAGE \"b\".\n",
                &tx[16..]
            )),
            0
        );
    }

    // `c = {&none}` followed by a line `d = "x".` reads as `c = (d = "x")`
    // once the name expands to nothing: LINT0004 does not judge text that
    // joined across the gap, and still judges the same text when it is there.
    #[test]
    fn lint0004_skips_an_assignment_that_an_elided_reference_joins() {
        let schema = Schema::empty();
        let lint0004 = |src: &str| {
            let fs = InMemoryFileSystem::new();
            let out = collect_diagnostics(
                ROOT,
                src,
                &fs,
                &[],
                &schema,
                false,
                &LintSeverityMap::new(),
                true,
            );
            codes(&out).iter().filter(|c| **c == "LINT0004").count()
        };
        let decls =
            "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\nDEFINE VARIABLE d AS CHARACTER NO-UNDO.\n";
        assert_eq!(lint0004(&format!("{decls}c = d = \"x\".\n")), 1);
        assert_eq!(lint0004(&format!("{decls}c = {{&none}}\nd = \"x\".\n")), 0);
        assert_eq!(
            lint0004(&format!("{decls}ASSIGN\n  c = {{&none}}\n  d = \"x\".\n")),
            0
        );
        assert_eq!(lint0004(&format!("{decls}c = d = \"x\".\n{{&none}}\n")), 1);
    }

    // Loud filter: an unresolvable include surfaces PREPROC007 as a Preproc
    // diagnostic.
    #[test]
    fn unresolvable_include_surfaces_preproc007() {
        let fs = InMemoryFileSystem::new();
        let schema = Schema::empty();
        let c = collect_diagnostics(
            ROOT,
            "{missing.i}\nMESSAGE \"hi\".\n",
            &fs,
            &[],
            &schema,
            false,
            &LintSeverityMap::new(),
            true,
        );
        assert!(
            c.by_source(DiagnosticSource::Preproc)
                .any(|d| d.diagnostic.code.0 == "PREPROC007"),
            "expected PREPROC007, got {:?}",
            codes(&c)
        );
    }

    // Off-by-config lint rule is skipped; remap changes severity.
    #[test]
    fn lint_severities_applied() {
        let fs = InMemoryFileSystem::new();
        let schema = Schema::empty();
        let src = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n";

        let mut off = LintSeverityMap::new();
        off.set("LINT0002", None);
        let c = collect_diagnostics(ROOT, src, &fs, &[], &schema, false, &off, true);
        assert!(
            !codes(&c).contains(&"LINT0002"),
            "off rule must be skipped, got {:?}",
            codes(&c)
        );

        let mut info = LintSeverityMap::new();
        info.set("LINT0002", Some(Severity::Info));
        let c = collect_diagnostics(ROOT, src, &fs, &[], &schema, false, &info, true);
        let d = c
            .all()
            .find(|d| d.diagnostic.code.0 == "LINT0002")
            .expect("LINT0002 present");
        assert_eq!(d.diagnostic.severity, Severity::Info);
    }

    // The expansion table resolves include-origin vs root-origin correctly and
    // exposes include dependencies for the watcher.
    #[test]
    fn expand_source_tracks_dependencies() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert("/proj/defs.i".into(), "MESSAGE \"from include\".\n");
        let expanded = expand_source(
            ROOT,
            "{defs.i}\nMESSAGE \"root\".\n",
            &fs,
            &["/proj".into()],
            true,
        )
        .expect("expansion succeeds");
        assert!(
            !expanded.dependencies().is_empty(),
            "include dependency must be tracked"
        );
    }

    /// Expand `source` as the root buffer against an in-memory `/proj` tree.
    fn expand_in_proj(files: &[(&str, &str)], source: &str) -> ExpandedFile {
        let mut fs = InMemoryFileSystem::new();
        for (name, content) in files {
            fs.insert(format!("/proj/{name}").into(), *content);
        }
        expand_source(ROOT, source, &fs, &["/proj".into()], true).expect("expansion succeeds")
    }

    // The flag says that the expansion copied the root and changed nothing, so
    // the tokens and the tree of the root as written serve the analysis. It is
    // false as soon as anything is expanded or removed, and the expanded text
    // is the source exactly when it is true.
    #[test]
    fn an_expansion_is_the_identity_only_when_it_copied_the_root() {
        let files = [("a.i", "MESSAGE \"a\".\n")];
        let identical = [
            "",
            "MESSAGE \"hi\".\n",
            "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n/* a comment */\nx = 1.\n",
            "MESSAGE \"a ~~{ escaped brace\".\n",
        ];
        for source in identical {
            let expanded = expand_in_proj(&files, source);
            assert!(expanded.is_identity(), "{source:?}");
            assert_eq!(expanded.text, source);
        }
        let changed = [
            "{a.i}\nMESSAGE \"root\".\n",
            "&SCOPED-DEFINE n 1\nMESSAGE \"{&n}\".\n",
            "&SCOPED-DEFINE n 1\nMESSAGE \"hi\".\n",
            "&IF 1 = 1 &THEN\nMESSAGE \"a\".\n&ENDIF\n",
            "MESSAGE \"hi\".\n{a.i}",
            "{missing.i}\nMESSAGE \"hi\".\n",
        ];
        for source in changed {
            let expanded = expand_in_proj(&files, source);
            assert!(!expanded.is_identity(), "{source:?}");
            assert_ne!(expanded.text, source);
        }
    }

    // With preprocessing off the text is the source by construction.
    #[test]
    fn an_expansion_with_preprocessing_off_is_the_identity() {
        let fs = InMemoryFileSystem::new();
        let source = "{a.i}\n&SCOPED-DEFINE n 1\n";
        let expanded = expand_source(ROOT, source, &fs, &[], false).expect("no expansion fails");
        assert!(expanded.is_identity());
        assert_eq!(expanded.text, source);
    }

    fn direct_names(expanded: &ExpandedFile) -> Vec<String> {
        expanded
            .direct_includes()
            .iter()
            .map(|d| d.path.file_name().unwrap().to_string_lossy().into_owned())
            .collect()
    }

    // A file with one include reports exactly that include as direct.
    #[test]
    fn one_include_is_the_whole_direct_set() {
        let expanded = expand_in_proj(&[("a.i", "MESSAGE \"a\".\n")], "{a.i}\nMESSAGE \"root\".\n");
        assert_eq!(direct_names(&expanded), vec!["a.i"]);
    }

    // Text from any include depth traces to the root-level `{...}` that pulled it
    // in; the root's own text traces to no include at all.
    #[test]
    fn an_include_span_traces_to_its_outermost_root_site() {
        let source = "MESSAGE 1.\n{a.i}\nMESSAGE 2.\n";
        let expanded = expand_in_proj(
            &[("a.i", "MESSAGE 3.\n{b.i}\n"), ("b.i", "MESSAGE 4.\n")],
            source,
        );
        let at = |needle: &str| {
            let start = expanded.text.find(needle).expect("in the expansion") as u32;
            Span {
                start,
                end: start + needle.len() as u32,
            }
        };
        let site = Span { start: 11, end: 16 };
        assert_eq!(&source[11..16], "{a.i}");
        assert_eq!(expanded.resolve_include_site(at("MESSAGE 1.")), None);
        assert_eq!(expanded.resolve_include_site(at("MESSAGE 2.")), None);
        assert_eq!(expanded.resolve_include_site(at("MESSAGE 3.")), Some(site));
        assert_eq!(
            expanded.resolve_include_site(at("MESSAGE 4.")),
            Some(site),
            "a nested include is attributed to the root-level site"
        );
    }

    // `a.i` includes `b.i`: only `a.i` is direct, but both are transitive.
    #[test]
    fn nested_include_is_transitive_not_direct() {
        let expanded = expand_in_proj(
            &[
                ("a.i", "{b.i}\nMESSAGE \"a\".\n"),
                ("b.i", "MESSAGE \"b\".\n"),
            ],
            "{a.i}\n",
        );
        assert_eq!(direct_names(&expanded), vec!["a.i"]);
        let transitive: Vec<_> = expanded
            .dependency_paths()
            .iter()
            .map(|p| p.file_name().unwrap().to_string_lossy().into_owned())
            .collect();
        assert!(
            transitive.contains(&"a.i".to_string()) && transitive.contains(&"b.i".to_string()),
            "transitive set must hold both, got {transitive:?}"
        );
    }

    // Including the same file twice reports it once.
    #[test]
    fn repeated_include_appears_once_in_the_direct_set() {
        let expanded = expand_in_proj(&[("a.i", "MESSAGE \"a\".\n")], "{a.i}\n{a.i}\n");
        assert_eq!(direct_names(&expanded), vec!["a.i"]);
    }

    // An include cycle terminates and each participant appears at most once.
    #[test]
    fn include_cycle_terminates_with_each_participant_once() {
        let expanded = expand_in_proj(
            &[
                ("a.i", "{b.i}\nMESSAGE \"a\".\n"),
                ("b.i", "{a.i}\nMESSAGE \"b\".\n"),
            ],
            "{a.i}\n{b.i}\n",
        );
        let mut names = direct_names(&expanded);
        names.sort();
        assert_eq!(names, vec!["a.i", "b.i"]);
    }

    // Past the include depth cap, the direct includes found are still reported and
    // nothing panics. The cap is 64, so a 70-deep chain crosses it.
    #[test]
    fn include_depth_cap_reports_what_it_found() {
        let mut files: Vec<(String, String)> = Vec::new();
        for level in 0..70 {
            files.push((format!("d{level}.i"), format!("{{d{}.i}}\n", level + 1)));
        }
        let borrowed: Vec<(&str, &str)> = files
            .iter()
            .map(|(n, c)| (n.as_str(), c.as_str()))
            .collect();
        let expanded = expand_in_proj(&borrowed, "{d0.i}\n");
        assert_eq!(direct_names(&expanded), vec!["d0.i"]);
    }

    // Preprocessing off yields an empty direct set rather than an error.
    #[test]
    fn preprocessing_disabled_yields_an_empty_direct_set() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert("/proj/a.i".into(), "MESSAGE \"a\".\n");
        let expanded = expand_source(ROOT, "{a.i}\n", &fs, &["/proj".into()], false)
            .expect("no preprocessing still expands");
        assert!(expanded.direct_includes().is_empty());
    }

    // Each direct include carries the site of its own `{...}` in the root file, so
    // a client can open an editor at the reference that creates the dependency.
    #[test]
    fn a_direct_include_carries_its_site_in_the_root_file() {
        let src = "MESSAGE \"before\".\n{a.i}\n";
        let expanded = expand_in_proj(&[("a.i", "MESSAGE \"a\".\n")], src);
        let site = expanded.direct_includes()[0].site;
        assert_eq!(&src[site.start as usize..site.end as usize], "{a.i}");
    }

    // An include that resolves to no file is reported as its own row, not dropped.
    // A missing edge nobody mentions is the failure this data exists to prevent.
    #[test]
    fn an_unresolvable_include_is_reported_rather_than_dropped() {
        let expanded = expand_in_proj(&[], "{nowhere.i}\nMESSAGE \"root\".\n");
        assert!(expanded.direct_includes().is_empty());
        let unresolved = expanded.unresolved_includes();
        assert_eq!(unresolved.len(), 1, "got {unresolved:?}");
        assert_eq!(unresolved[0].name, "nowhere.i");
        assert_eq!(unresolved[0].site.file, ROOT);
    }

    // An include that fails to resolve *inside* another include is that file's gap
    // to report, matching the origin rule diagnostics follow.
    #[test]
    fn an_unresolvable_include_below_the_root_is_not_the_roots_row() {
        let expanded = expand_in_proj(&[("a.i", "{nowhere.i}\n")], "{a.i}\n");
        assert!(expanded.unresolved_includes().is_empty());
    }

    // Two expansions of identical input compare equal, so salsa can still backdate
    // and cut off the downstream diagnostics query.
    #[test]
    fn identical_expansions_still_compare_equal() {
        let files = [
            ("a.i", "{b.i}\nMESSAGE \"a\".\n"),
            ("b.i", "MESSAGE \"b\".\n"),
        ];
        let src = "{a.i}\nMESSAGE \"root\".\n";
        assert_eq!(expand_in_proj(&files, src), expand_in_proj(&files, src));
    }

    /// Collect diagnostics for a single root buffer against the canonical
    /// `Customer(CustNum, Name)` schema, preprocessing on.
    fn collect_with_customer(source: &str) -> CollectedDiagnostics {
        let fs = InMemoryFileSystem::new();
        let schema = customer_schema();
        collect_diagnostics(
            ROOT,
            source,
            &fs,
            &[],
            &schema,
            true,
            &LintSeverityMap::new(),
            true,
        )
    }

    // #107: a break field named bare inside FIRST-OF must resolve against the
    // FOR EACH block's implicit buffer, not be flagged undefined.
    #[test]
    fn unqualified_first_of_break_field_not_undefined() {
        let src = "FOR EACH Customer NO-LOCK BREAK BY Customer.Name:\n\
                   IF FIRST-OF(Name) THEN DISPLAY Customer.CustNum.\nEND.\n";
        let c = collect_with_customer(src);
        assert!(
            !codes(&c).contains(&"LINT0001"),
            "bare break field in FIRST-OF must resolve, got {:?}",
            codes(&c)
        );
    }

    // Control for #107: the qualified form already resolved; keep it green.
    #[test]
    fn qualified_first_of_break_field_not_undefined() {
        let src = "FOR EACH Customer NO-LOCK BREAK BY Customer.Name:\n\
                   IF FIRST-OF(Customer.Name) THEN DISPLAY Customer.CustNum.\nEND.\n";
        let c = collect_with_customer(src);
        assert!(
            !codes(&c).contains(&"LINT0001"),
            "qualified break field in FIRST-OF must resolve, got {:?}",
            codes(&c)
        );
    }

    // True-positive guard for #107: a bare name inside FIRST-OF that is not a
    // field of any block buffer must still be flagged undefined.
    #[test]
    fn unknown_bare_name_in_first_of_still_undefined() {
        let src = "FOR EACH Customer NO-LOCK BREAK BY Customer.Name:\n\
                   IF FIRST-OF(NoSuchField) THEN DISPLAY Customer.CustNum.\nEND.\n";
        let c = collect_with_customer(src);
        assert!(
            codes(&c).contains(&"LINT0001"),
            "unknown bare name in FIRST-OF must still be undefined, got {:?}",
            codes(&c)
        );
    }

    // Another crate must carry a fallback arm for a kind of loss the preprocessor
    // learns later. The denied lint fails if the attribute that requires it goes.
    #[test]
    fn text_loss_kinds_are_non_exhaustive() {
        use oxabl_preprocessor::TextLossKind;

        #[deny(unreachable_patterns)]
        fn is_depth_limit(kind: TextLossKind) -> bool {
            match kind {
                TextLossKind::IncludeDepthLimit => true,
                TextLossKind::ExpansionLimit
                | TextLossKind::UnclosedConditional
                | TextLossKind::UnknownPredefinedName
                | TextLossKind::UnmodelledCondition => false,
                _ => false,
            }
        }
        assert!(is_depth_limit(TextLossKind::IncludeDepthLimit));
    }
}
