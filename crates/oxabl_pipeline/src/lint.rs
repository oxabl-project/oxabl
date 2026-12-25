//! The shared lint run: one handle, two phases, one result (R1, R2, R3).
//!
//! [`LintPipeline`] is the object every client drives. It owns the orchestration
//! that the CLI, the language server, and the browser each used to hand-roll:
//! expand the root buffer through the preprocessor, then tokenize → parse →
//! semantic → lint over the expansion and resolve every span back to the root
//! buffer's coordinate space.
//!
//! # Why two phases stay visible (KTD2)
//!
//! The obvious API is one `run`, and two of the three clients want exactly that.
//! The language server does not: it needs the intermediate expansion for two
//! things a one-shot call cannot give it.
//!
//! * **Watcher matching.** [`Expansion::dependency_paths`] is how a changed
//!   include file is matched to the open buffers that read it.
//! * **Early cutoff.** The expansion is memoized, so an edit whose expanded text
//!   is byte-identical skips the expensive parse, semantic, and lint work
//!   entirely.
//!
//! A pipeline that exposed only the convenience would force the language server
//! to keep its own orchestration — which is the exact duplication this crate
//! exists to remove. So [`LintPipeline::expand`] and [`LintPipeline::collect`]
//! are first-class operations and [`LintPipeline::run`] is their composition.
//!
//! # Why only `run` is guarded (KTD6, R20)
//!
//! Panic containment is not invented here: [`oxabl_common::catch_panic`] is the
//! one guard every client shares, and [`LintPipeline::run`] calls it *directly*.
//! It must not reach for `oxabl::try_analyze` instead — this crate sits beneath
//! the `oxabl` umbrella, whose `try_*` bodies are re-pointed at this pipeline, so
//! calling them from here is a package cycle Cargo rejects and would be
//! self-recursive even if it linked.
//!
//! [`expand`](LintPipeline::expand) and [`collect`](LintPipeline::collect) are
//! deliberately **unguarded**, and that is load-bearing rather than an
//! oversight. The language server runs them inside `salsa::Cancelled::catch`,
//! and a salsa cancellation travels as a panic payload: a guard inside these two
//! would swallow it, turning "this snapshot is stale, abandon it" into "this file
//! failed to analyze" and publishing stale diagnostics. Telling the two apart
//! would require this crate to recognize salsa's payload type — i.e. to depend on
//! the exact-pinned `salsa`, which the umbrella re-exports into the browser
//! bundle. Leaving these two raw is what lets the language server layer its own
//! guard *outside* its cancellation catch, which is where it belongs.
//!
//! # Cross-file resolution, and why the file's identity is a builder (KTD7)
//!
//! The pipeline owns the run's cross-file index: it is built from the *same*
//! [`FileSystem`] handle and the *same* resolved include paths this handle
//! already has, never a second filesystem. That matters because the CLI reads
//! sources with real `std::fs` calls while holding a trait object here — an index
//! built over the wrong one would have the command line and the language server
//! searching different trees for the same name (R7).
//!
//! The three phases still take a source string, so the asking file's identity —
//! needed at minimum so a file cannot resolve a name to its own copy on disk —
//! arrives through [`LintPipeline::with_file`] rather than a signature change.
//! Every phase signature and every client compiles unchanged, and the identity
//! stays *optional*, which is correct rather than merely convenient: the browser
//! has no path for its buffer, and a file with no identity cannot collide with
//! itself.
//!
//! `with_file` borrows rather than consuming, and that is the load-bearing part.
//! One index must span a whole **run** — that is what makes the shared-dependency
//! dedup pay, since a hundred files inheriting one base must read that base
//! once — while the exclusion varies per **file**. So a multi-file walk stands up
//! one pipeline and derives a per-file handle from it for each file, all of them
//! sharing the one index behind [`ExcludingFile`](oxabl_index::ExcludingFile).
//!
//! # Byte spans only (KTD5)
//!
//! Nothing here bakes line/column. The language server's only correct position
//! oracle is the same `Rope` it uses for incremental sync, so a pipeline that
//! built its own `SourceMap` would hand it a second source of truth. Byte-offset
//! clients (CLI text output, the browser wire shape) share one position helper
//! instead.

use std::borrow::Cow;
use std::cell::RefCell;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};

use oxabl_analyze::{
    AnalysisEnv, BranchDirective, CollectSettings, CollectedDiagnostic, CollectedDiagnostics,
    DiagnosticSource, DirectInclude, ExpandOptions, ExpandedFile, IncludeOrigin,
    IncludeOriginDiagnostic, PreprocessMode, RuleSelection, SharedFactsSink, SkippedText,
    UnresolvedInclude, analyze_from_expanded, analyze_from_expanded_sinking,
    collect_from_expanded_with_settings, collect_from_parsed, expand_source_recording,
    expand_source_with,
};

use crate::navigate::{FileOf, LazyUses, ReadUses, SilentFiles};
use crate::once_per_path::OncePerPath;
use crate::search_outlines::SearchOutlines;
use crate::unit::{ExpandedUnit, LazyRawUnit};

/// The unit that a collection may read instead of a lex and a parse of its
/// own.
fn resolve_units<'a>(
    expanded: &oxabl_analyze::ExpandedFile,
    units: Units<'a, '_>,
) -> Result<
    Option<(&'a [oxabl_lexer::Token], &'a oxabl_parser::Program)>,
    oxabl_common::InternalPanic,
> {
    match units {
        Units::None => Ok(None),
        Units::Raw(raw) => match expanded.is_identity().then_some(raw).map(LazyRawUnit::make) {
            Some(Ok(unit)) => Ok(Some(unit)
                .filter(|unit| unit.serves(expanded))
                .map(|unit| (unit.tokens(), unit.program()))),
            // The lex or the parse of the text panicked: the analysis of the
            // same text would panic the same way.
            Some(Err(panic)) => Err(panic.clone()),
            None => Ok(None),
        },
        Units::Expanded(unit) => Ok(Some((unit.tokens(), unit.program()))),
    }
}

#[derive(Clone, Copy)]
enum Units<'u, 't> {
    None,
    /// The text as written, read when the expansion is the identity.
    Raw(&'u LazyRawUnit<'t>),
    /// The unit of the expansion.
    Expanded(&'u ExpandedUnit),
}
use oxabl_common::{
    Diagnostic, FileId, InternalPanic, SourceMap, catch_panic, panic_if_injected, panic_sites,
};
use oxabl_index::calls::{DynamicCalls, FileCalls};
use oxabl_index::{
    BatchIndex, BranchKind, ClosureExpansions, ClosureReference, ClosureTarget, ConditionalBranch,
    ConditionalInclude, ConditionalIncludeName, ConditionalReference, DeferredProducers,
    DirectIncludeInput, EdgeInputs, EdgeKind, EdgeTarget, IncludeOriginInput,
    NestedUnresolvedIncludeInput, ReferenceSyntax, SharedFacts, SharedProducers,
    UnreadableIncludeInput, UnresolvedIncludeInput, WrittenReference, build_edge_set,
    conditional_include_closure_cached, conditional_include_closure_with, written_imports,
    written_references,
};
use oxabl_lint::DeprecatedUses;
use oxabl_semantic::{
    ClassDescriptor, ClassMembers, IndexAnswer, IndexName, IndexRevision, IndexedFileId,
    LocateKind, Located, ScopeId, Semantic, Signature, SourceContext, SymbolKind, UnresolvedReason,
    WorkspaceIndex,
};
use oxabl_workspace::{FileSystem, Observations, Observed, is_include_fragment};

use crate::usage::FileUsage;
use crate::{PipelineConfig, ROOT_FILE_ID};
use oxabl_schema::Schema;

/// The preprocessed root buffer — the output of the first phase.
///
/// Wraps `oxabl_analyze`'s expansion *including its failure arm*: a fatal
/// preprocessing failure is an expansion outcome, not an error the caller has to
/// handle before it can ask a question. Every accessor answers on both arms
/// (empty dependencies, no text), and [`LintPipeline::collect`] turns the fatal
/// arm into a [`LintResult`] carrying the preprocessor's own diagnostics — the
/// same shape `collect_with_model` produces today.
///
/// `Clone`/`PartialEq`/`Eq` are derived on purpose: they are what let a client
/// memoize an expansion and get early cutoff when an edit leaves the expanded
/// text unchanged (KTD2).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Expansion {
    inner: Result<ExpandedFile, Vec<Diagnostic>>,
    /// The directory the root-relative paths were resolved against; see
    /// [`PipelineConfig::search_base`].
    search_base: Option<PathBuf>,
    /// The root's own text, which the fixes of its findings edit.
    source: Arc<str>,
}

impl Expansion {
    /// The root's own text, as [`LintPipeline::expand`] read it.
    pub fn source(&self) -> &str {
        &self.source
    }

    /// The directory the root-relative paths were resolved against: the
    /// file's own directory, or for a class its package root. `None` with no
    /// file or no root-relative path.
    pub fn search_base(&self) -> Option<&Path> {
        self.search_base.as_deref()
    }

    /// Absolute paths of every include file this expansion read — the watcher's
    /// changed-file → buffer matching input (R17). Empty when preprocessing was
    /// off or failed fatally.
    pub fn dependency_paths(&self) -> &[PathBuf] {
        match &self.inner {
            Ok(expanded) => expanded.dependency_paths(),
            Err(_) => &[],
        }
    }

    /// The includes the root file names itself — include depth 1, with the site
    /// of each `{...}` in the root file's own bytes.
    ///
    /// Their paths are a subset of [`Expansion::dependency_paths`], which is
    /// transitive. The difference between the two is what lets a dependency edge
    /// distinguish a direct include from one pulled in several levels down. Empty
    /// when preprocessing was off or failed fatally.
    pub fn direct_includes(&self) -> &[DirectInclude] {
        match &self.inner {
            Ok(expanded) => expanded.direct_includes(),
            Err(_) => &[],
        }
    }

    /// Root-origin include references that resolved to no file, so a consumer can
    /// report the edges it could not follow rather than silently missing them.
    pub fn unresolved_includes(&self) -> &[UnresolvedInclude] {
        match &self.inner {
            Ok(expanded) => expanded.unresolved_includes(),
            Err(_) => &[],
        }
    }

    /// The transitively included [`FileId`]s, for invalidation keyed on file id
    /// rather than path. Empty on a fatal preprocessing failure.
    pub fn dependencies(&self) -> &[FileId] {
        match &self.inner {
            Ok(expanded) => expanded.dependencies(),
            Err(_) => &[],
        }
    }

    /// The expanded source text the lexer will see, or `None` when preprocessing
    /// failed fatally and there is no text to parse.
    pub fn text(&self) -> Option<&str> {
        self.expanded().map(|e| e.text.as_str())
    }

    /// Whether preprocessing failed fatally, meaning no parse was possible. The
    /// resulting [`LintResult`] still carries the preprocessor's diagnostics but
    /// no [`Semantic`] model — the distinction the CLI reports as its own exit
    /// code.
    pub fn preprocessing_failed(&self) -> bool {
        self.inner.is_err()
    }

    /// The underlying `oxabl_analyze` expansion, for a client that memoizes it
    /// directly. `None` on a fatal preprocessing failure.
    pub fn expanded(&self) -> Option<&ExpandedFile> {
        self.inner.as_ref().ok()
    }

    /// A fatally-failed expansion, for the test that pins how
    /// [`LintPipeline::collect`] maps that arm.
    ///
    /// White-box on purpose: the preprocessor only fails fatally when it emits an
    /// error *and* produces an empty span tree, and no input in this repo
    /// reaches that combination — the loud cases (unresolvable include, unclosed
    /// `&IF`) all still yield text. The arm is nonetheless live in the LSP and the
    /// CLI, which report it distinctly, so it is worth pinning even though only a
    /// fabricated expansion can get there.
    #[cfg(test)]
    fn fatally_failed(diagnostics: Vec<Diagnostic>) -> Self {
        Expansion {
            inner: Err(diagnostics),
            search_base: None,
            source: Arc::from(""),
        }
    }
}

/// The one finding of an encrypted root: no parse, preprocessor or lint finding
/// follows, since the text is not ABL.
fn encrypted_diagnostic() -> Diagnostic {
    Diagnostic::warning(
        oxabl_workspace::ENCRYPTED_CODE,
        oxabl_workspace::EncryptedSource.to_string(),
        oxabl_common::FileSpan {
            file: ROOT_FILE_ID,
            span: oxabl_ast::Span { start: 0, end: 0 },
        },
    )
    .with_help("the XCODE key is needed to read this file".to_string())
}

/// What a run reports for a root that is encrypted: the one `SOURCE001`
/// finding, as [`LintPipeline::run`] gives it. A client that already knows the
/// file is encrypted, from its bytes, reports this without a second detection.
pub fn encrypted_root_diagnostics() -> CollectedDiagnostics {
    CollectedDiagnostics::new(vec![CollectedDiagnostic {
        diagnostic: encrypted_diagnostic(),
        source: DiagnosticSource::Preproc,
    }])
}

/// Turns the effects that the run's shared analyses made into the compact rows
/// of [`LintResult::usage`], so the effects themselves are not kept.
struct UsageSlot<'a> {
    root: &'a Path,
    expanded: &'a ExpandedFile,
    schema: &'a Schema,
    kept: RefCell<Option<Arc<FileUsage>>>,
}

impl SharedFactsSink for UsageSlot<'_> {
    fn collect(
        &self,
        shared: &oxabl_lint::RunShared<'_>,
        program: oxabl_ast::StmtList,
        ctx: &oxabl_semantic::AnalysisContext<'_>,
        semantic: &oxabl_semantic::Semantic,
    ) {
        // The run keeps the table level only when no enabled rule reads field
        // facts, and the usage rows are made of them: analyse again, with a
        // run of its own, rather than read what was not computed.
        let fresh;
        let effects = match shared.effects(program, ctx) {
            kept if !kept.tables_only() => kept,
            _ => {
                fresh = oxabl_lint::RunShared::default();
                fresh.effects(program, ctx)
            }
        };
        let usage = FileUsage::of(
            self.root,
            self.expanded,
            effects,
            self.schema,
            Some(semantic),
        );
        *self.kept.borrow_mut() = Some(Arc::new(usage));
    }
}

/// The usage rows of an analysis with no lint rules. Its sink reads a context
/// that does not say that the parse recovered from an error, so the run says it
/// afterwards: such a parse is a gap of the file.
fn kept_usage(slot: Option<UsageSlot<'_>>, parse_recovered: bool) -> Option<Arc<FileUsage>> {
    let mut usage = slot?.kept.take()?;
    if parse_recovered {
        // The sink made the only handle, so this copies nothing.
        Arc::make_mut(&mut usage).note_recovered_parse();
    }
    Some(usage)
}

/// One lint run's outcome, kept private so a [`LintResult`] cannot be built into
/// a contradictory state (diagnostics *and* a panic).
enum Outcome {
    /// The run completed. `semantic` is `None` only when preprocessing failed
    /// fatally, in which case `diagnostics` holds the loud preprocessor errors.
    ///
    /// The model is boxed so the failed arm does not pay for it: a `Semantic`
    /// carries several side tables and is by far the largest thing here, and this
    /// enum is returned by value from every run.
    Computed {
        diagnostics: CollectedDiagnostics,
        semantic: Option<Box<Semantic>>,
        dependency_paths: Vec<PathBuf>,
        /// The names of the include references the run did not read.
        unread_includes: Vec<String>,
        /// The usage rows of the file, kept when the run was asked for them
        /// ([`LintPipeline::with_usage`]).
        usage: Option<Arc<FileUsage>>,
        /// The files that were read for a doc comment.
        comment_reads: Vec<PathBuf>,
    },
    /// The run never produced a result: a contained panic (R3, R20).
    Failed(InternalPanic),
}

/// The result of a lint run: diagnostics in **byte spans**, the include
/// dependency paths, the optional semantic model, and whether the run happened
/// at all (R3).
///
/// Three states are deliberately distinct, because collapsing any pair of them
/// loses something a client reports differently:
///
/// | state | `failure()` | `semantic()` | meaning |
/// |---|---|---|---|
/// | clean | `None` | `Some` | ran, found nothing — the file is fine |
/// | fatal preprocessing | `None` | `None` | ran, no parse was possible |
/// | failed | `Some` | `None` | an internal panic; we never got to look |
///
/// A clean file and a file we never managed to analyze must not be the same
/// value: silence has to mean silence.
///
/// Cancellation is **not** a state here. It is the language server's concern and
/// is represented there as an absent result — the shared type must not learn
/// about salsa (KTD6).
///
/// Diagnostics keep their `labels` and `help` intact. The language server drops
/// both when it maps to `lsp_types::Diagnostic`, and that mapping is unchanged
/// for now, but the shared result carries them so surfacing them later is a
/// rendering change rather than a re-plumbing.
pub struct LintResult {
    outcome: Outcome,
}

impl LintResult {
    /// A completed run.
    fn computed(
        semantic: Option<Box<Semantic>>,
        diagnostics: CollectedDiagnostics,
        dependency_paths: Vec<PathBuf>,
    ) -> Self {
        LintResult {
            outcome: Outcome::Computed {
                diagnostics,
                semantic,
                dependency_paths,
                unread_includes: Vec::new(),
                usage: None,
                comment_reads: Vec::new(),
            },
        }
    }

    /// The result with the usage rows of the file.
    fn with_usage(mut self, kept: Option<Arc<FileUsage>>) -> Self {
        if let Outcome::Computed { usage, .. } = &mut self.outcome {
            *usage = kept;
        }
        self
    }

    /// The usage rows of the file: what its database effects read and write,
    /// in the places of the files that wrote them. `None` on a failed run, on
    /// a fatal preprocessing failure, with no schema loaded, and when the run
    /// was not asked for them ([`LintPipeline::with_usage`]).
    pub fn usage(&self) -> Option<&Arc<FileUsage>> {
        match &self.outcome {
            Outcome::Computed { usage, .. } => usage.as_ref(),
            Outcome::Failed(_) => None,
        }
    }

    fn with_comment_reads(mut self, files: Vec<PathBuf>) -> Self {
        if let Outcome::Computed { comment_reads, .. } = &mut self.outcome {
            *comment_reads = files;
        }
        self
    }

    /// The other files that `deprecated-use` read for a doc comment. A client
    /// that keeps a result must compute it again when one of them changes.
    pub fn comment_reads(&self) -> &[PathBuf] {
        match &self.outcome {
            Outcome::Computed { comment_reads, .. } => comment_reads,
            Outcome::Failed(_) => &[],
        }
    }

    /// The result with the include names of `expanded` that the run did not
    /// read: unresolved, unreadable, or in a branch that was not taken.
    fn with_unread_includes(mut self, expanded: &ExpandedFile) -> Self {
        if let Outcome::Computed {
            unread_includes, ..
        } = &mut self.outcome
        {
            unread_includes.extend(
                expanded
                    .unresolved_includes()
                    .iter()
                    .chain(expanded.nested_unresolved_includes())
                    .map(|include| include.name.clone())
                    .chain(
                        expanded
                            .unreadable_includes()
                            .iter()
                            .map(|include| include.name.clone()),
                    )
                    .chain(
                        expanded
                            .skipped_includes()
                            .iter()
                            .map(|include| include.name.clone()),
                    ),
            );
        }
        self
    }

    /// The names, as written, of the include references the run did not read:
    /// those that did not resolve or could not be read, and those in an `&IF`
    /// branch that was not taken. Empty on a failed run.
    pub fn unread_includes(&self) -> &[String] {
        match &self.outcome {
            Outcome::Computed {
                unread_includes, ..
            } => unread_includes,
            Outcome::Failed(_) => &[],
        }
    }

    /// A run contained by the panic guard (R20).
    fn failed(panic: InternalPanic) -> Self {
        LintResult {
            outcome: Outcome::Failed(panic),
        }
    }

    /// The diagnostics of a completed run, to change them in place.
    pub(crate) fn diagnostics_mut(&mut self) -> Option<&mut CollectedDiagnostics> {
        match &mut self.outcome {
            Outcome::Computed { diagnostics, .. } => Some(diagnostics),
            Outcome::Failed(_) => None,
        }
    }

    /// The contained panic, if the run failed.
    ///
    /// Carrying it — rather than reducing a failure to a bare flag — is what
    /// lets a client report *which* internal error happened; the CLI prints
    /// `analysis failed on <path>: <message>` from it.
    pub fn failure(&self) -> Option<&InternalPanic> {
        match &self.outcome {
            Outcome::Failed(panic) => Some(panic),
            Outcome::Computed { .. } => None,
        }
    }

    /// Whether the run failed rather than completing.
    pub fn failed_run(&self) -> bool {
        self.failure().is_some()
    }

    /// Whether the run completed but preprocessing failed fatally, so there is
    /// no model and the diagnostics are the preprocessor's alone.
    pub fn preprocessing_failed(&self) -> bool {
        matches!(&self.outcome, Outcome::Computed { semantic: None, .. })
    }

    /// Every diagnostic the run produced, root-resolved and byte-spanned. Empty
    /// on a failed run — check [`failure`](Self::failure) before reading silence
    /// as cleanliness.
    pub fn diagnostics(&self) -> &CollectedDiagnostics {
        static NONE: &CollectedDiagnostics = &CollectedDiagnostics::new(Vec::new());
        match &self.outcome {
            Outcome::Computed { diagnostics, .. } => diagnostics,
            Outcome::Failed(_) => NONE,
        }
    }

    /// The semantic and lint findings that sit in an include, each with the
    /// include chain of this run's root that produced it. Empty on a failed run.
    ///
    /// They are results for **this root after expansion**, kept apart from
    /// [`all`](Self::all) so a client that renders only root-origin findings
    /// is unchanged. A declaration unused here can be read by another root that
    /// includes the same file. See [`IncludeOriginDiagnostic`] for the
    /// repeated-expansion policy.
    pub fn include_origin(&self) -> &[IncludeOriginDiagnostic] {
        &self.diagnostics().include_origin
    }

    /// Every diagnostic, in pipeline order.
    pub fn all(&self) -> impl Iterator<Item = &CollectedDiagnostic> {
        self.diagnostics().all()
    }

    /// Only the diagnostics a given stage produced — how a client routes
    /// preprocessor diagnostics to its own channel instead of dropping them.
    pub fn by_source(
        &self,
        source: DiagnosticSource,
    ) -> impl Iterator<Item = &CollectedDiagnostic> {
        self.diagnostics().by_source(source)
    }

    /// Every diagnostic *except* those from `source`, as an owned set.
    ///
    /// This is the shared form of a filter each client had written for itself:
    /// the CLI rebuilt a `CollectedDiagnostics` by hand to honor `--no-lint`,
    /// and the analyze envelope split preprocessor diagnostics out separately.
    /// One method, so the two cannot disagree about what "excluding" means.
    ///
    /// Delegates to [`CollectedDiagnostics::excluding_source`], which is the
    /// chainable form for a client that drops more than one stage.
    pub fn excluding_source(&self, source: DiagnosticSource) -> CollectedDiagnostics {
        self.diagnostics().excluding_source(source)
    }

    /// Take the diagnostics, for a client that needs to own them without
    /// cloning the set.
    ///
    /// The language server memoizes exactly this value per buffer and recomputes
    /// it per keystroke, so the difference between this and
    /// `diagnostics().clone()` is a whole diagnostic vector's worth of
    /// allocation on the hottest path in the product. Empty on a failed run,
    /// with the same caveat as [`diagnostics`](Self::diagnostics).
    pub fn into_diagnostics(self) -> CollectedDiagnostics {
        match self.outcome {
            Outcome::Computed { diagnostics, .. } => diagnostics,
            Outcome::Failed(_) => CollectedDiagnostics::default(),
        }
    }

    /// Whether the run produced any diagnostic. `false` on a failed run too, so
    /// pair it with [`failure`](Self::failure) when the question is "is this file
    /// clean?".
    pub fn has_diagnostics(&self) -> bool {
        !self.diagnostics().diagnostics.is_empty()
    }

    /// The semantic model, for the clients that render more than diagnostics.
    /// `None` on a failed run and on a fatal preprocessing failure.
    pub fn semantic(&self) -> Option<&Semantic> {
        match &self.outcome {
            Outcome::Computed { semantic, .. } => semantic.as_deref(),
            Outcome::Failed(_) => None,
        }
    }

    /// Take the semantic model, for a client that needs to own it (the analyze
    /// dump borrows the model across its whole render).
    pub fn into_semantic(self) -> Option<Semantic> {
        match self.outcome {
            Outcome::Computed { semantic, .. } => semantic.map(|model| *model),
            Outcome::Failed(_) => None,
        }
    }

    /// Take both the model and the diagnostics in one move.
    ///
    /// [`into_semantic`](Self::into_semantic) and
    /// [`into_diagnostics`](Self::into_diagnostics) each consume the result, so a
    /// caller wanting both had to clone one of them. The `oxabl` umbrella's
    /// `analyze` surface returns exactly this tuple, and it is the browser's
    /// per-keystroke path, so that clone would have been a whole diagnostic vector
    /// per edit for no reason.
    ///
    /// A failed run yields `(None, empty)` — the same silence-is-not-cleanliness
    /// caveat as the individual accessors applies.
    pub fn into_parts(self) -> (Option<Semantic>, CollectedDiagnostics) {
        match self.outcome {
            Outcome::Computed {
                semantic,
                diagnostics,
                ..
            } => (semantic.map(|model| *model), diagnostics),
            Outcome::Failed(_) => (None, CollectedDiagnostics::default()),
        }
    }

    /// Absolute paths of the include files this run read (R17). Empty on a
    /// failed run.
    pub fn dependency_paths(&self) -> &[PathBuf] {
        match &self.outcome {
            Outcome::Computed {
                dependency_paths, ..
            } => dependency_paths,
            Outcome::Failed(_) => &[],
        }
    }
}

/// `Semantic` is not `Debug`, so the model is summarized rather than dumped —
/// enough for a test failure message to say which state a result is in.
impl std::fmt::Debug for LintResult {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.outcome {
            Outcome::Failed(panic) => f.debug_tuple("LintResult::Failed").field(panic).finish(),
            Outcome::Computed {
                diagnostics,
                semantic,
                dependency_paths,
                unread_includes,
                usage,
                comment_reads,
            } => f
                .debug_struct("LintResult::Computed")
                .field("diagnostics", diagnostics)
                .field("semantic", &semantic.as_ref().map(|_| "<Semantic>"))
                .field("dependency_paths", dependency_paths)
                .field("unread_includes", unread_includes)
                .field("comment_reads", comment_reads)
                .field("usage", &usage.as_ref().map(|_| "<FileUsage>"))
                .finish(),
        }
    }
}

/// The edge set of one root and what it observed; see
/// [`LintPipeline::edges_of_observed`].
#[derive(Debug)]
pub struct ObservedEdges {
    /// What [`LintPipeline::edge_set`] answers.
    pub edges: Result<oxabl_index::DependencyEdges, String>,
    /// The file system inputs of the analysis, whether it succeeded or not.
    pub observations: Observations,
}

/// The run's file system does not observe; see
/// [`LintPipeline::edges_of_observed`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct NotObserving;

impl std::fmt::Display for NotObserving {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("the run's file system does not observe")
    }
}

impl std::error::Error for NotObserving {}

/// Where the rules of one collect read what the callees of a file do.
enum Callees<'h> {
    /// No rule asks, or the file has no answer.
    Unasked,
    /// A lint run reads a callee when a finding asks.
    OnDemand(crate::effects::RunCallees<'h, 'h>),
    /// The summaries of the file and of every program that it reaches.
    Whole(Arc<crate::WorkspaceEffects>),
}

impl Callees<'_> {
    fn provider(&self, file: Option<&Path>) -> Option<&dyn oxabl_lint::CalleeSummaries> {
        match self {
            Callees::Unasked => None,
            Callees::OnDemand(run) => Some(run),
            Callees::Whole(summaries) => summaries
                .file(file.unwrap_or(Path::new("")))
                .map(|found| found as &dyn oxabl_lint::CalleeSummaries),
        }
    }
}

/// The shared lint run, constructed once from resolved configuration and reused
/// across many files or many edits of one buffer (R1).
///
/// Configuration and the filesystem are borrowed rather than owned: a
/// [`PipelineConfig`] holds a whole [`Schema`](oxabl_schema::Schema), and a
/// client that recomputes per keystroke must be able to stand this handle up
/// without cloning it.
pub struct LintPipeline<'a> {
    config: &'a PipelineConfig,
    fs: &'a dyn FileSystem,
    preprocess: bool,
    /// See [`LintPipeline::with_branch_tracking`].
    track_branches: bool,
    /// See [`LintPipeline::with_define_record`].
    record_defines: bool,
    /// The run's cross-file index.
    index: RunIndex<'a>,
    /// The file being analysed, when the client knows which one that is.
    file: Option<PathBuf>,
    /// Whether an edge set carries the closure of its conditional includes.
    conditional_closure: bool,
    /// What each include file shows when it is run alone, shared by the
    /// handles of one run (see [`report_include_findings`]).
    ///
    /// [`report_include_findings`]: LintPipeline::report_include_findings
    include_runs: IncludeRuns,
    /// See [`LintPipeline::with_search_outlines`].
    search_outlines: SearchOutlines,
    summaries: Arc<Mutex<Option<Arc<crate::WorkspaceEffects>>>>,
    /// Set by a lint run, which reads a callee only when a finding asks.
    run_summaries: Option<Arc<crate::RunSummaries>>,
    known_files: &'a [PathBuf],
    /// The analyses of conditional include targets, kept across the files of a
    /// [`SharedRun`]; `None` for any other handle, which analyses each target
    /// once per file.
    closures: Option<&'a ClosureCache>,
    /// See [`LintPipeline::with_class_catalog`].
    class_catalog: Option<&'a (dyn crate::completion::ClassCatalog + Sync)>,
    /// See [`LintPipeline::with_doc_comments`].
    doc_comments: Option<(ReadUses, Option<FileOf<'a>>)>,
    /// Shared by the handles of one run.
    silent_files: SilentFiles,
    /// See [`LintPipeline::with_deferred_class_listing`].
    defer_class_listing: bool,
    /// See [`LintPipeline::with_usage`].
    usage: bool,
}

/// What the run handles of one walk share across threads: one cross-file index
/// and one cache of conditional include analyses.
///
/// A [`LintPipeline::new`] handle owns its index, and the index is what makes a
/// walk read each dependency once. A walk on several threads needs one handle
/// per thread, so each thread used to index every file its share of the walk
/// reached, and every thread reached nearly all of them. Build one `SharedRun`
/// instead and give each thread a [`handle`](Self::handle): a file is then
/// indexed once for the whole walk, by the first thread to reach it.
///
/// The handles also keep what [`edges_of`](LintPipeline::edges_of) finds in the
/// target of a conditional include (with
/// [`with_conditional_include_closure`](LintPipeline::with_conditional_include_closure)),
/// so a target many files name conditionally is analysed once per search path,
/// not once per file.
///
/// Like the index, the cache assumes that no file changes during the walk.
/// The edge set of each file is the one a [`LintPipeline::new`] handle gives.
pub struct SharedRun<'a> {
    config: &'a PipelineConfig,
    fs: &'a dyn FileSystem,
    index: BatchIndex<'a>,
    closures: ClosureCache,
    known_files: &'a [PathBuf],
}

impl<'a> SharedRun<'a> {
    /// The shared state of a walk over `config`, reading through `fs`. Reads
    /// nothing yet.
    pub fn new(config: &'a PipelineConfig, fs: &'a dyn FileSystem) -> Self {
        SharedRun {
            config,
            fs,
            index: batch_index(config, fs),
            closures: ClosureCache::default(),
            known_files: &[],
        }
    }

    /// Answer `SHARED` producer questions from `producers`, as
    /// [`LintPipeline::with_shared_producers`] does. Apply before any handle
    /// is made.
    #[must_use]
    pub fn with_shared_producers(mut self, producers: &'a SharedProducers) -> Self {
        self.index = self.index.with_shared_producers(producers);
        self
    }

    /// Answer `SHARED` producer questions from `producers`, built on the first
    /// question, as [`LintPipeline::with_deferred_producers`] does. Apply
    /// before any handle is made.
    #[must_use]
    pub fn with_deferred_producers(mut self, producers: &'a DeferredProducers) -> Self {
        self.index = self.index.with_deferred_producers(producers);
        self
    }

    /// Answer `SHARED` producer questions from `files`, as
    /// [`LintPipeline::with_known_files`] does. Apply before any handle is
    /// made.
    #[must_use]
    pub fn with_known_files(mut self, files: &'a [PathBuf]) -> Self {
        self.index = self.index.seeded_with(files);
        self.known_files = files;
        self
    }

    /// A run handle over this shared state, with preprocessing on. Make one
    /// per thread, then one per file with [`LintPipeline::with_file`].
    pub fn handle(&'a self) -> LintPipeline<'a> {
        LintPipeline {
            config: self.config,
            fs: self.fs,
            preprocess: true,
            track_branches: false,
            record_defines: false,
            index: RunIndex::Shared(&self.index),
            file: None,
            conditional_closure: false,
            include_runs: IncludeRuns::default(),
            search_outlines: SearchOutlines::default(),
            summaries: Arc::default(),
            run_summaries: None,
            known_files: self.known_files,
            closures: Some(&self.closures),
            class_catalog: None,
            doc_comments: None,
            silent_files: SilentFiles::default(),
            defer_class_listing: false,
            usage: false,
        }
    }

    /// The path the shared index assigned to `id`; see
    /// [`LintPipeline::indexed_path`].
    pub fn indexed_path(&self, id: IndexedFileId) -> Option<PathBuf> {
        self.index.indexed_path(id)
    }
}

/// The batch index a run handle over `config` owns.
pub(crate) fn batch_index<'a>(
    config: &'a PipelineConfig,
    fs: &'a dyn FileSystem,
) -> BatchIndex<'a> {
    BatchIndex::new(fs, &config.include_paths)
        .with_root_relative_paths(&config.root_relative_include_paths)
        .with_run_extensions(&config.run_extensions)
        .with_case_insensitive_lookup(config.case_insensitive_lookup)
        .with_preprocessor(&config.preprocessor)
        .with_dotnet(config.dotnet.as_ref().map(|types| types.catalog()))
}

/// What conditional include targets read, and the class and program names
/// they write, by target. A target is analysed once: a file that needs it
/// while another file's handle analyses it waits for that analysis.
#[derive(Default)]
struct ClosureCache {
    expansions: ClosureExpansions,
    entries: Mutex<HashMap<ClosureKey, Arc<OnceLock<Observed<ClosureEntry>>>>>,
}

/// One target as one file's handle analyses it: the file and the name it is
/// included by, the search path, and the directory a root-relative path is
/// resolved against.
#[derive(PartialEq, Eq, Hash)]
struct ClosureKey {
    path: PathBuf,
    name: String,
    include_paths: Vec<PathBuf>,
    directory: Option<PathBuf>,
}

/// The names one target writes, resolved with no file excluded, and every file
/// a lookup answered with; `None` when the analysis asked a question whose file
/// it could not note. The names hold for any file the lookups did not reach,
/// since excluding a file changes only the answers that name it.
struct ClosureEntry {
    references: Vec<ClosureReference>,
    reached: Option<Vec<PathBuf>>,
}

/// An index view that records the file of every answer it gives.
///
/// It must not change the state of the view it wraps (such as the files that
/// view has reached): the cached analysis has to ask exactly the questions an
/// uncached one asks.
struct Recording<'v> {
    inner: &'v dyn WorkspaceIndex,
    /// The files noted; `None` once an answer named a file it could not note.
    files: Mutex<Option<Vec<IndexedFileId>>>,
}

impl<'v> Recording<'v> {
    fn new(inner: &'v dyn WorkspaceIndex) -> Self {
        Recording {
            inner,
            files: Mutex::new(Some(Vec::new())),
        }
    }

    fn note(&self, file: IndexedFileId) {
        if let Some(files) = &mut *self.files.lock().unwrap_or_else(|e| e.into_inner()) {
            files.push(file);
        }
    }

    /// Record that an answer may have named any file.
    fn note_unknown(&self) {
        *self.files.lock().unwrap_or_else(|e| e.into_inner()) = None;
    }

    fn noted<T>(
        &self,
        answer: IndexAnswer<T>,
        file: impl Fn(&T) -> IndexedFileId,
    ) -> IndexAnswer<T> {
        if let IndexAnswer::Found(found) = &answer {
            self.note(file(found));
        }
        answer
    }

    fn into_files(self) -> Option<Vec<IndexedFileId>> {
        self.files.into_inner().unwrap_or_else(|e| e.into_inner())
    }
}

impl WorkspaceIndex for Recording<'_> {
    fn class(&self, name: &IndexName) -> IndexAnswer<Arc<ClassDescriptor>> {
        self.noted(self.inner.class(name), |class| class.file)
    }

    fn class_members(&self, class: &IndexName) -> IndexAnswer<Arc<ClassMembers>> {
        if let IndexAnswer::Found(descriptor) = self.inner.class(class) {
            self.note(descriptor.file);
        }
        self.inner.class_members(class)
    }

    fn program(&self, target: &IndexName) -> IndexAnswer<IndexedFileId> {
        self.noted(self.inner.program(target), |file| *file)
    }

    fn shared_producer(&self, name: &IndexName) -> IndexAnswer<IndexedFileId> {
        self.noted(self.inner.shared_producer(name), |file| *file)
    }

    fn located(&self, kind: LocateKind, name: &IndexName) -> Located {
        let answer = self.inner.located(kind, name);
        if let Located::In(file) = answer {
            self.note(file);
        }
        answer
    }

    fn signature(
        &self,
        program: &IndexName,
        procedure: Option<&IndexName>,
    ) -> Option<Arc<Signature>> {
        // Finding the program's file would be a lookup of its own, which an
        // uncached analysis does not make; the entry then holds for no file.
        self.note_unknown();
        self.inner.signature(program, procedure)
    }

    fn workspace_defines_procedure(&self, name: &IndexName) -> Option<bool> {
        self.inner.workspace_defines_procedure(name)
    }

    fn revision(&self) -> IndexRevision {
        self.inner.revision()
    }

    fn searches_any_path(&self) -> bool {
        self.inner.searches_any_path()
    }

    fn dotnet(&self) -> Option<&oxabl_dotnet::DotnetCatalog> {
        self.inner.dotnet()
    }
}

/// Where a handle's index lives: owned by the handle that built it, borrowed
/// from the run handle by a per-file sibling, or supplied whole by a client with
/// a cache of its own.
///
/// The first two arms are what let "one index per run" and "one exclusion per
/// file" both be true. [`LintPipeline::new`] builds the
/// [`Owned`](RunIndex::Owned) arm; [`LintPipeline::with_file`] hands out siblings
/// on the [`Shared`](RunIndex::Shared) one, which is a pointer copy and reads
/// nothing.
///
/// [`External`](RunIndex::External) is the incremental client's arm. A language
/// server cannot use a [`BatchIndex`]: that cache grows for the life of the
/// value that owns it and never sees an edit, which is exactly wrong for a
/// process that outlives many edits to the files it indexed. Its own cache is
/// keyed and invalidated per file, and it arrives here as the trait object the
/// semantic layer already takes — so the *questions* stay shared (R7) while the
/// memoization differs, which is the whole shape of KTD2.
enum RunIndex<'a> {
    Owned(Box<BatchIndex<'a>>),
    Shared(&'a BatchIndex<'a>),
    External(&'a dyn WorkspaceIndex),
}

impl<'a> LintPipeline<'a> {
    /// A pipeline over `config`, reading include files through `fs`, with
    /// preprocessing **on** — the setting every client but the CLI's
    /// `--preprocess=false` escape hatch wants.
    ///
    /// This is the **run** handle, and it owns the run's cross-file index: build
    /// it once and reuse it, either across many edits of one buffer or — via
    /// [`with_file`](Self::with_file) — across every file of a walk.
    pub fn new(config: &'a PipelineConfig, fs: &'a dyn FileSystem) -> Self {
        LintPipeline {
            config,
            fs,
            preprocess: true,
            track_branches: false,
            record_defines: false,
            // The index reads nothing until a name is looked up (R6), so building
            // it here costs a pair of borrows and no I/O — which is what lets it
            // be unconditional rather than another thing a client can forget.
            index: RunIndex::Owned(Box::new(batch_index(config, fs))),
            file: None,
            conditional_closure: false,
            include_runs: IncludeRuns::default(),
            search_outlines: SearchOutlines::default(),
            summaries: Arc::default(),
            run_summaries: None,
            known_files: &[],
            closures: None,
            class_catalog: None,
            doc_comments: None,
            silent_files: SilentFiles::default(),
            defer_class_listing: false,
            usage: false,
        }
    }

    /// Turn preprocessing off, so the source is analyzed verbatim with an
    /// identity span mapping. Only the CLI's debugging toggle wants this; a
    /// formatter must never see expanded text, which is why the format pipeline
    /// has no such switch at all (KTD4).
    #[must_use]
    pub fn with_preprocess(mut self, preprocess: bool) -> Self {
        self.preprocess = preprocess;
        self
    }

    /// Make [`expand`](Self::expand) record what is known of each `&IF` branch,
    /// for [`ExpandedFile::inactive_regions`]. Off by default: it costs a lookup
    /// per name a condition or a define reads, and only the language server
    /// shows the regions.
    #[must_use]
    pub fn with_branch_tracking(mut self, track: bool) -> Self {
        self.track_branches = track;
        self
    }

    /// Fill the `USING` fixes of the findings from the classes that `catalog`
    /// lists under the include paths of the file, and keep a finding that needs
    /// a whole class listing only when `catalog` says its listing is whole. The
    /// catalog may be asked once for each file with such a finding, so it
    /// should keep its listing.
    ///
    /// A pipeline with no catalog drops those findings, as it cannot know that
    /// a class is missing: see also
    /// [`with_deferred_class_listing`](Self::with_deferred_class_listing).
    #[must_use]
    pub fn with_class_catalog(
        mut self,
        catalog: &'a (dyn crate::completion::ClassCatalog + Sync),
    ) -> Self {
        self.class_catalog = Some(catalog);
        self
    }

    /// Read the doc comments of the declarations that a file uses, for the
    /// rule `deprecated-use`, which reports nothing without it. `file_of`
    /// names the files of a supplied index. A build that never calls this
    /// links no reader of doc comments.
    pub fn with_doc_comments(mut self, file_of: Option<FileOf<'a>>) -> Self {
        self.doc_comments = Some((crate::navigate::read_uses, file_of));
        self
    }

    /// The files that need no second read for a doc comment. A supplied index
    /// sees edits, so a run with one keeps none.
    pub(crate) fn silent_files(&self) -> Option<&SilentFiles> {
        match self.index {
            RunIndex::External(_) => None,
            RunIndex::Owned(_) | RunIndex::Shared(_) => Some(&self.silent_files),
        }
    }

    /// Keep the findings that need a whole class listing
    /// ([`oxabl_common::Diagnostic::needs_complete_class_listing`]) and leave the check of
    /// the listing to the caller, which must drop them
    /// ([`oxabl_analyze::CollectedDiagnostics::drop_class_listing_findings`]) when its listing
    /// is not whole. Only a client that has a listing it cannot hand over as a
    /// [`ClassCatalog`](crate::completion::ClassCatalog) (the language server
    /// keeps one that walks on other threads) turns this on. Off by default: a
    /// pipeline with no catalog and no gate drops these findings, so that no
    /// client reports a missing class from the path search alone.
    #[must_use]
    pub fn with_deferred_class_listing(mut self) -> Self {
        self.defer_class_listing = true;
        self
    }

    /// Keep the usage rows of each analysed file on its [`LintResult`]
    /// ([`LintResult::usage`]): made from the effects that the strict rules
    /// read, taken from the run's shared analyses, so no second analysis runs.
    /// Off by default, because a client that wants no usage pays for the
    /// scope and effects analyses of every file only when it asks. A run with
    /// no schema loaded keeps none.
    #[must_use]
    pub fn with_usage(mut self, usage: bool) -> Self {
        self.usage = usage;
        self
    }

    /// Make [`expand`](Self::expand) record the defines and the include
    /// arguments ([`ExpandedFile::defines`]). Off by default: only code
    /// completion reads them.
    #[must_use]
    pub fn with_define_record(mut self, record: bool) -> Self {
        self.record_defines = record;
        self
    }

    /// Make each edge set carry what its conditional includes would read, and
    /// the class and program names their targets write
    /// ([`DependencyEdges::conditional_include_closure`](oxabl_index::DependencyEdges::conditional_include_closure)).
    /// Off by default: it reads, expands and analyses every conditional
    /// include's target once per file.
    #[must_use]
    pub fn with_conditional_include_closure(mut self, enabled: bool) -> Self {
        self.conditional_closure = enabled;
        self
    }

    /// Tell the run's index which files this run already knows it will read.
    ///
    /// Only one cross-file question needs it: a `SHARED` name maps onto no path,
    /// so `shared_producer` can answer only from these files and from the files
    /// the analysed file's own lookups reached, in practice a program it `RUN`s.
    /// Never from what the run reached for other files, so one file's edges do
    /// not depend on which files the pipeline analysed before it. A walk already
    /// enumerated every file it is about to read, so handing that list over makes
    /// the producer link work on the command line without a directory scan or a
    /// whole-workspace walk — the list is the walk's own, and the index reads
    /// from it lazily, on the first `SHARED` lookup.
    ///
    /// A client with no such list (the language server, the browser) does not
    /// call this and behaves exactly as before. Apply it to the **run** handle,
    /// before any lookup: a per-file sibling shares the run's already-seeded
    /// index, so there is nothing left for it to seed.
    #[must_use]
    pub fn with_known_files(mut self, files: &'a [PathBuf]) -> Self {
        self.known_files = files;
        self.index = match self.index {
            RunIndex::Owned(index) => RunIndex::Owned(Box::new((*index).seeded_with(files))),
            // A sibling does not own the index it answers from, so it cannot
            // change what that index knows — and must not, since the run handle
            // has already told it. Explicit arm rather than a catch-all so a
            // future third arm is a compile error here.
            RunIndex::Shared(index) => RunIndex::Shared(index),
            // A supplied index owns its own file set — the language server
            // learns about a file when a lookup reaches it, and has no walk to
            // enumerate. Explicit arm rather than a catch-all so a future
            // fourth arm is a compile error here.
            RunIndex::External(index) => RunIndex::External(index),
        };
        self
    }

    /// Answer this run's `SHARED` producer questions from a map built once for
    /// the whole file set, instead of scanning that set in this run's own index.
    ///
    /// A client that analyses on several threads has one run handle per thread,
    /// because the index is not `Sync`. [`with_known_files`](Self::with_known_files)
    /// on each makes every thread scan the whole file set, each on every core.
    /// Build the map once with
    /// [`shared_producers`](Self::shared_producers), then give every thread's
    /// handle a borrow of it. The answers are the same as the seeded ones.
    ///
    /// A file in the set that is nothing but includes and directives produces
    /// what its includes define. A file with code of its own produces only what
    /// its text as written defines: a `DEFINE NEW SHARED` it gets from an include
    /// is not found, and a consumer of that name gets no edge to it.
    ///
    /// Apply to the **run** handle, before any lookup.
    #[must_use]
    pub fn with_shared_producers(mut self, producers: &'a SharedProducers) -> Self {
        self.index = match self.index {
            RunIndex::Owned(index) => {
                RunIndex::Owned(Box::new((*index).with_shared_producers(producers)))
            }
            // As `with_known_files`: only the run handle owns an index to change,
            // and a supplied index owns its own file set.
            RunIndex::Shared(index) => RunIndex::Shared(index),
            RunIndex::External(index) => RunIndex::External(index),
        };
        self
    }

    /// Index each file once for the whole run, in `facts`, which the handles of
    /// the run's other threads share, instead of once in each thread's index.
    ///
    /// A client that analyses on several threads has one run handle per thread,
    /// each with an index of its own. Give each the same `facts`: a file that
    /// many files reach is then read, parsed and declared once, and the
    /// answers do not change ([`SharedFacts`]). Build `facts` from the same
    /// configuration and file system as the handles.
    ///
    /// Apply to the **run** handle, before any lookup.
    #[must_use]
    pub fn with_shared_facts(mut self, facts: &'a SharedFacts) -> Self {
        self.index = match self.index {
            RunIndex::Owned(index) => RunIndex::Owned(Box::new((*index).with_shared_facts(facts))),
            // As `with_shared_producers`: only the run handle owns an index to
            // change, and a supplied index keeps its own facts.
            RunIndex::Shared(index) => RunIndex::Shared(index),
            RunIndex::External(index) => RunIndex::External(index),
        };
        self
    }

    /// [`with_shared_producers`](Self::with_shared_producers) with a map that
    /// the first `SHARED` question of any handle that borrows it builds (see
    /// [`deferred_producers`](Self::deferred_producers)). The answers are the
    /// same; a file that asks no such question does not wait for the scan.
    ///
    /// Apply to the **run** handle, before any lookup.
    #[must_use]
    pub fn with_deferred_producers(mut self, producers: &'a DeferredProducers) -> Self {
        self.index = match self.index {
            RunIndex::Owned(index) => {
                RunIndex::Owned(Box::new((*index).with_deferred_producers(producers)))
            }
            RunIndex::Shared(index) => RunIndex::Shared(index),
            RunIndex::External(index) => RunIndex::External(index),
        };
        self
    }

    /// The map of the `SHARED` names that `files` may produce, scanned on
    /// `threads` threads when a handle first asks for a producer, not now. The
    /// scan reads through the asking index's filesystem, include paths and
    /// preprocessor configuration, which are this run's
    /// ([`index_includes`](Self::index_includes)).
    pub fn deferred_producers(&self, files: &[PathBuf], threads: usize) -> DeferredProducers {
        DeferredProducers::new(files, threads)
    }

    /// Scan `files` for the `SHARED` names they produce, under this run's
    /// preprocessor configuration. The map is `Sync`: build it once and pass it to
    /// every run handle with [`with_shared_producers`](Self::with_shared_producers).
    ///
    /// Reads every file once. A client that scans on several threads can do the
    /// per-file work itself with [`oxabl_index::definitions_in`] over
    /// [`index_includes`](Self::index_includes) and join the results with
    /// [`SharedProducers::from_definitions`].
    pub fn shared_producers(&self, files: &[PathBuf]) -> SharedProducers {
        SharedProducers::build(files, &self.index_includes())
    }

    /// [`shared_producers`](Self::shared_producers) scanned on `threads` threads.
    /// The map is the same for any thread count.
    pub fn shared_producers_parallel(&self, files: &[PathBuf], threads: usize) -> SharedProducers {
        SharedProducers::build_parallel(files, &self.index_includes(), threads)
    }

    /// Where the index reads an indexed file and the includes it is expanded
    /// through: this run's filesystem, include paths and preprocessor
    /// configuration.
    pub fn index_includes(&self) -> oxabl_index::IncludeContext<'_> {
        oxabl_index::IncludeContext {
            fs: self.fs,
            include_paths: &self.config.include_paths,
            root_relative_paths: &self.config.root_relative_include_paths,
            predefined: &self.config.preprocessor,
        }
    }

    /// Answer this run's cross-file questions from `index` instead of building a
    /// batch cache.
    ///
    /// For a client that memoizes across edits rather than across a walk: the
    /// language server's salsa-backed index, whose entries are keyed and
    /// invalidated per file. The questions are the same four — that is the point
    /// of handing over a [`WorkspaceIndex`] rather than a narrower handle.
    ///
    /// **The supplied index owns its own self-exclusion.** A batch index is
    /// excluded through [`with_file`](Self::with_file), which needs the memo to
    /// have already minted an id for the analysed path; a client with its own
    /// cache already knows which file it is analysing and can decline earlier and
    /// more directly. So this arm applies no exclusion of its own, and
    /// [`file`](Self::file) is not consulted for it.
    #[must_use]
    pub fn with_index(mut self, index: &'a dyn WorkspaceIndex) -> Self {
        self.index = RunIndex::External(index);
        self
    }

    /// A handle for analysing the file at `path`, sharing this run's index.
    ///
    /// The identity does exactly one thing today: it excludes `path` from its own
    /// cross-file lookups, so a buffer cannot inherit from — or be linked to as
    /// the `SHARED` producer of — its own copy on disk, which for an editor is a
    /// stale revision of the very text being analysed.
    ///
    /// # Why this borrows instead of consuming
    ///
    /// Unlike [`with_preprocess`](Self::with_preprocess) this is not a
    /// configuration tweak on one handle; it is how a walk asks the *same* run,
    /// with its one index and its one memo, about the next file. Consuming
    /// `self` would force a walk to rebuild the index per file, and re-reading
    /// every shared dependency once per file is the cost the index exists to
    /// avoid. Single-file clients simply bind the run handle first:
    ///
    /// ```ignore
    /// let run = LintPipeline::new(&config, &fs);
    /// let result = run.with_file(path).run(&source);
    /// ```
    #[must_use]
    pub fn with_file(&'a self, path: impl Into<PathBuf>) -> LintPipeline<'a> {
        LintPipeline {
            config: self.config,
            fs: self.fs,
            preprocess: self.preprocess,
            track_branches: self.track_branches,
            record_defines: self.record_defines,
            index: match &self.index {
                // A sibling shares the run's memo rather than building a second
                // one — that is what makes the shared-dependency dedup pay.
                RunIndex::Owned(index) => RunIndex::Shared(index),
                RunIndex::Shared(index) => RunIndex::Shared(index),
                // A supplied index is already shared by construction, and it
                // applies its own exclusion, so the identity below is recorded
                // but not consulted for this arm.
                RunIndex::External(index) => RunIndex::External(*index),
            },
            file: Some(path.into()),
            conditional_closure: self.conditional_closure,
            include_runs: self.include_runs.clone(),
            search_outlines: self.search_outlines.clone(),
            summaries: Arc::clone(&self.summaries),
            run_summaries: self.run_summaries.clone(),
            known_files: self.known_files,
            closures: self.closures,
            class_catalog: self.class_catalog,
            doc_comments: self.doc_comments,
            silent_files: self.silent_files.clone(),
            defer_class_listing: self.defer_class_listing,
            usage: self.usage,
        }
    }

    /// Share the include runs of `runs`. A run answers for every handle that
    /// shares it, so those handles must be configured alike.
    pub fn with_include_runs(mut self, runs: &IncludeRuns) -> Self {
        self.include_runs = runs.clone();
        self
    }

    /// Share the outlines of `outlines` with the other units of one search.
    pub fn with_search_outlines(mut self, outlines: &SearchOutlines) -> Self {
        self.search_outlines = outlines.clone();
        self
    }

    pub(crate) fn search_outlines(&self) -> &SearchOutlines {
        &self.search_outlines
    }

    /// Share the summaries of a lint run with each of its handles. They read
    /// a callee from disk when a finding first asks for it.
    pub fn with_run_summaries(mut self, summaries: Arc<crate::RunSummaries>) -> Self {
        self.run_summaries = Some(summaries);
        self
    }

    /// Supply an incremental client's cached summaries.
    pub fn with_effect_summaries(self, summaries: Arc<crate::WorkspaceEffects>) -> Self {
        *self.summaries.lock().unwrap_or_else(|e| e.into_inner()) = Some(summaries);
        self
    }

    /// Whether a strict rule that reads database effects is enabled for this file
    /// and diagnostics are on in `[workspace.features]`.
    pub fn effect_lenses_enabled(&self) -> bool {
        if !self.config.features.diagnostics {
            return false;
        }
        let severities = self
            .file()
            .map(|p| self.config.lint_severities.for_path(p))
            .unwrap_or_else(|| self.config.lint_severities.clone());
        let registry = oxabl_lint::Registry::builtin_shared();
        registry.rules().any(|r| {
            matches!(r.meta().code, "DB001" | "TX004")
                && registry.severity_for(r, &severities).is_some()
        })
    }

    /// Whether the rule `code` is enabled for this file and diagnostics are on
    /// in `[workspace.features]`.
    pub fn rule_enabled(&self, code: &str) -> bool {
        if !self.config.features.diagnostics {
            return false;
        }
        let severities = self
            .file()
            .map(|p| self.config.lint_severities.for_path(p))
            .unwrap_or_else(|| self.config.lint_severities.clone());
        let registry = oxabl_lint::Registry::builtin_shared();
        registry
            .rules()
            .any(|r| r.meta().code == code && registry.severity_for(r, &severities).is_some())
    }

    /// Whether TX004 is enabled for this file. This query computes no effects.
    pub fn callee_summaries_enabled(&self) -> bool {
        let severities = self
            .file()
            .map(|p| self.config.lint_severities.for_path(p))
            .unwrap_or_else(|| self.config.lint_severities.clone());
        let registry = oxabl_lint::Registry::builtin_shared();
        registry
            .rules()
            .any(|r| r.meta().code == "TX004" && registry.severity_for(r, &severities).is_some())
    }

    fn effect_summaries(&self, expansion: &Expansion) -> Arc<crate::WorkspaceEffects> {
        let mut cache = self.summaries.lock().unwrap_or_else(|e| e.into_inner());
        let path = self.file().unwrap_or(Path::new(""));
        if cache
            .as_ref()
            .and_then(|s| s.file(path))
            .is_some_and(|f| !f.matches(expansion))
        {
            *cache = None;
        }
        cache
            .get_or_insert_with(|| {
                Arc::new(self.build_lint_effect_summaries(expansion, self.known_files))
            })
            .clone()
    }

    /// What the rules of one collect may ask of the callees of its file.
    fn callees(&self, expansion: &Expansion, source_context: SourceContext) -> Callees<'_> {
        if !self.callee_summaries_enabled() {
            return Callees::Unasked;
        }
        match &self.run_summaries {
            // An include checked alone has no summaries: its bare names may be
            // routines of its includer.
            Some(_) if source_context == SourceContext::IncludeFragment => Callees::Unasked,
            Some(summaries) => Callees::OnDemand(crate::effects::RunCallees {
                summaries,
                pipeline: self,
            }),
            None => Callees::Whole(self.effect_summaries(expansion)),
        }
    }

    /// The batch index that resolves effect callees: this run's own, or
    /// `fallback` when the run answers from an external index.
    pub(crate) fn effect_index<'s>(&'s self, fallback: &'s BatchIndex<'s>) -> &'s BatchIndex<'s> {
        match &self.index {
            RunIndex::Owned(index) => index,
            RunIndex::Shared(index) => index,
            RunIndex::External(_) => fallback,
        }
    }

    pub(crate) fn effect_program_path(
        index: &BatchIndex<'_>,
        name: &str,
    ) -> Result<PathBuf, oxabl_index::calls::UnknownCall> {
        use oxabl_index::calls::{ProgramAnswer, UnknownCall};
        match oxabl_index::calls::resolve_program(index, name) {
            ProgramAnswer::Found(id) => index.indexed_path(id).ok_or(UnknownCall::Unusable),
            ProgramAnswer::Unknown(reason) => Err(reason),
        }
    }

    /// The configuration this pipeline runs under.
    pub fn config(&self) -> &PipelineConfig {
        self.config
    }

    /// Whether this pipeline preprocesses.
    pub fn preprocess(&self) -> bool {
        self.preprocess
    }

    /// The file being analysed, or `None` when the client has no path for its
    /// buffer.
    pub fn file(&self) -> Option<&Path> {
        self.file.as_deref()
    }

    /// The filesystem this run reads through, so a walk over this run's own index
    /// reads files the same way its includes are read.
    pub fn file_system(&self) -> &'a dyn FileSystem {
        self.fs
    }

    /// The path this run's index assigned to `id`, or `None` when the id came from
    /// somewhere this run cannot ask.
    ///
    /// An [`IndexedFileId`](oxabl_semantic::IndexedFileId) on a dependency edge is
    /// opaque outside the index that minted it. A run answering from a supplied
    /// index — the language server's cache — has no mapping to offer, and inventing
    /// one would name the wrong file.
    pub fn indexed_path(&self, id: oxabl_semantic::IndexedFileId) -> Option<PathBuf> {
        match &self.index {
            RunIndex::Owned(index) => index.indexed_path(id),
            RunIndex::Shared(index) => index.indexed_path(id),
            RunIndex::External(_) => None,
        }
    }

    /// The typed dependency edge set for `source`, analysed as this handle's file.
    ///
    /// Runs the preprocessor and the semantic analysis and no lint rule, since an
    /// edge needs the model and nothing a rule reports; see
    /// [`analyze`](Self::analyze). Of the edge kinds, a
    /// [`SharedProducer`](oxabl_index::EdgeKind::SharedProducer) edge is complete
    /// only when the run's index knows the files that can produce the name: seed
    /// it with [`with_known_files`](Self::with_known_files) or
    /// [`with_shared_producers`](Self::with_shared_producers). An unseeded index
    /// answers only from the files this file's own lookups reached, such as a
    /// program it `RUN`s. Either way the edge set does not depend on which files
    /// the run analysed before.
    ///
    /// A producer that is nothing but includes and directives is found through
    /// them. A producer with code of its own is judged by its text as written, so
    /// a `DEFINE NEW SHARED` it gets only from an include gives no edge, and the
    /// edge set's [`Completeness`](oxabl_index::Completeness) does not record that
    /// gap.
    ///
    /// The whole-workspace reverse pass calls this per file. Guarded, unlike
    /// [`expand`](Self::expand) and [`collect`](Self::collect): one unparseable or
    /// panicking file out of fourteen thousand must cost that file's edges and
    /// nothing else. `Err` carries a short reason so the caller can record the file
    /// as unanalysed rather than as depending on nothing.
    ///
    /// The guard contains a *panic*. It does not contain a cancellation: this
    /// crate cannot depend on the incremental engine (see the manifest note), so
    /// it cannot place that engine's own catch inside this guard. Instead
    /// [`oxabl_common::catch_panic`] re-raises a payload it cannot describe, and a
    /// cancelled recompute travels out of here to the caller that understands it.
    /// A caller driving this from a cancellable index owns that catch. Containing
    /// one would file the cancelled file as unanalysed — permanently, for that
    /// pass — which is the confident wrong answer this type exists to avoid.
    pub fn edge_set(&self, source: &str) -> Result<oxabl_index::DependencyEdges, String> {
        self.edge_set_with(source, |_, _| ())
    }

    /// Build the edge set and let a workspace pass inspect the same analysis.
    ///
    /// The callback runs inside the per-file panic guard. This lets the daemon
    /// collect searchable declarations without analysing every workspace file a
    /// second time, while one bad file still costs only that file's rows. The
    /// result it receives is [`analyze`](Self::analyze)'s: the model, and no lint
    /// finding.
    pub fn edge_set_with(
        &self,
        source: &str,
        inspect: impl FnOnce(&Expansion, &LintResult),
    ) -> Result<oxabl_index::DependencyEdges, String> {
        self.edge_set_reading(source, inspect, |_, _, _, _| ())
            .map(|(edges, ())| edges)
    }

    /// [`edge_set_with`](Self::edge_set_with), and the calls of the file that
    /// no static search follows ([`DynamicCalls`]), read from the parse the
    /// analysis ran on.
    pub fn edge_set_with_calls(
        &self,
        source: &str,
        inspect: impl FnOnce(&Expansion, &LintResult),
    ) -> Result<(oxabl_index::DependencyEdges, DynamicCalls), String> {
        self.edge_set_reading(source, inspect, |program, pools, text, tokens| {
            FileCalls::extract(program, pools, text, tokens).dynamic
        })
    }

    fn edge_set_reading<T: Default>(
        &self,
        source: &str,
        inspect: impl FnOnce(&Expansion, &LintResult),
        read: impl FnOnce(oxabl_ast::StmtList, &oxabl_ast::AstPools, &str, &[oxabl_lexer::Token]) -> T,
    ) -> Result<(oxabl_index::DependencyEdges, T), String> {
        let outcome = catch_panic(|| {
            let expansion = self.expand(source);
            let (result, read) = self.analyze_inspecting(&expansion, read);
            let edges = self.edges_of(&expansion, &result)?;
            inspect(&expansion, &result);
            Ok((edges, read))
        });
        outcome.map_err(|panic| format!("analysis panicked: {panic}"))?
    }

    /// [`edge_set`](Self::edge_set), with the file system inputs the analysis
    /// observed.
    ///
    /// The observations are everything the analysis took from the file
    /// system, whether it read it or took it from the run's shared state:
    /// the include files at any depth, the class and program sources whose
    /// facts it took from the index, and the paths it looked for and did not
    /// find, such as the search directories before the one that held an
    /// include. An entry that [`SharedRun`] or the index computed for another
    /// file is observed again by every file that uses it. They hold also when
    /// the analysis failed. The root's own bytes are `source`, the caller's
    /// input, and are not observed.
    ///
    /// Two inputs are not observed, as no one file owns them: the files that
    /// `SHARED` producer and workspace procedure questions are answered from
    /// when the run is seeded with a file list.
    ///
    /// The run must read through a file system that observes (see
    /// [`ObservingFileSystem`](oxabl_workspace::ObservingFileSystem)), the
    /// outermost of any wrappers, and every handle of a [`SharedRun`] must
    /// share it. Any other file system is [`NotObserving`].
    pub fn edges_of_observed(&self, source: &str) -> Result<ObservedEdges, NotObserving> {
        self.edges_of_observed_with(source, |_| ())
    }

    /// [`edges_of_observed`](Self::edges_of_observed), and `inspect` sees the
    /// expansion that the analysis ran on, inside the same panic guard.
    pub fn edges_of_observed_with(
        &self,
        source: &str,
        inspect: impl FnOnce(&Expansion),
    ) -> Result<ObservedEdges, NotObserving> {
        let mut inspect = Some(inspect);
        let mut edges = None;
        let observations = self.fs.observe(&mut || {
            let inspect = inspect.take();
            edges = Some(self.edge_set_with(source, |expansion, _| {
                if let Some(inspect) = inspect {
                    inspect(expansion);
                }
            }));
        });
        match (edges, observations) {
            (Some(edges), Some(observations)) => Ok(ObservedEdges {
                edges,
                observations: Arc::unwrap_or_clone(observations),
            }),
            _ => Err(NotObserving),
        }
    }

    /// The edge set for an expansion and result this handle already produced.
    ///
    /// For a caller that has run the two phases for its own reasons — the CLI
    /// `analyze` dump needs the model *and* the edges — so it pays for one analysis
    /// rather than two. Unguarded, like the phases it takes: a caller holding a
    /// result has already decided how it contains failure.
    pub fn edges_of(
        &self,
        expansion: &Expansion,
        result: &LintResult,
    ) -> Result<oxabl_index::DependencyEdges, String> {
        let expanded = expansion
            .expanded()
            .ok_or_else(|| "preprocessing failed fatally".to_string())?;
        let semantic = result
            .semantic()
            .ok_or_else(|| "no semantic model was produced".to_string())?;

        let direct: Vec<DirectIncludeInput<'_>> = expanded
            .direct_includes()
            .iter()
            .map(|include| DirectIncludeInput {
                path: include.path.as_path(),
                site: include.site,
            })
            .collect();
        let origins: Vec<IncludeOriginInput<'_>> = expanded
            .include_origins()
            .iter()
            .map(|origin| IncludeOriginInput {
                path: origin.path.as_path(),
                site: origin.site,
            })
            .collect();
        let unresolved_includes: Vec<UnresolvedIncludeInput<'_>> = expanded
            .unresolved_includes()
            .iter()
            .map(|include| UnresolvedIncludeInput {
                name: include.name.as_str(),
                site: include.site.span,
                unterminated: include.unterminated,
                computed: include.computed,
            })
            .collect();
        // The chain's first site is the one coordinate in the root's own bytes.
        let chain_site = |via: &[oxabl_common::FileSpan]| {
            via.first()
                .filter(|site| site.file == ROOT_FILE_ID)
                .map(|site| site.span)
        };
        let nested_unresolved: Vec<NestedUnresolvedIncludeInput<'_>> = expanded
            .nested_unresolved_includes()
            .iter()
            .map(|include| NestedUnresolvedIncludeInput {
                name: include.name.as_str(),
                include_site: chain_site(&include.via),
                unknowable: include.unterminated || include.computed,
            })
            .collect();
        // An unreadable include written at the root has a site in the root's
        // bytes; a nested one does not, and is a transitive edge.
        let unreadable: Vec<UnreadableIncludeInput<'_>> = expanded
            .unreadable_includes()
            .iter()
            .map(|include| UnreadableIncludeInput {
                name: include.name.as_str(),
                path: include.path.as_path(),
                site: (include.site.file == ROOT_FILE_ID).then_some(include.site.span),
                include_site: chain_site(&include.via),
            })
            .collect();
        // The model's spans are post-expansion; an edge must carry the dependent
        // file's own bytes, and only the expansion knows the mapping.
        let resolve_span = |span: oxabl_common::VirtualSpan| {
            expanded.resolve_root_span(oxabl_ast::Span {
                start: span.start,
                end: span.end,
            })
        };
        let include_site = |span: oxabl_common::VirtualSpan| {
            expanded.resolve_include_site(oxabl_ast::Span {
                start: span.start,
                end: span.end,
            })
        };
        let root_path = self.file();
        let root_text = expansion.source();
        let resolve_unmodelled_site = unmodelled_site_resolver(expanded, root_path, root_text);

        // A skipped include written in the root has a site in the root's bytes; one
        // in an include is placed by the chain that reached it.
        let conditional: Vec<ConditionalInclude> = expanded
            .skipped_includes()
            .iter()
            .map(|skipped| ConditionalInclude {
                name: skipped.name.clone(),
                span: (skipped.site.file == ROOT_FILE_ID).then_some(skipped.site.span),
                include_site: chain_site(&skipped.via),
                branches: conditional_branches(&skipped.branches),
                computed_name: skipped.computed_name,
                decided: skipped.decided,
            })
            .collect();
        let references = self.conditional_references(expanded, semantic);
        let closure = self.conditional_closure.then(|| {
            let names: Vec<ConditionalIncludeName<'_>> = conditional
                .iter()
                .map(|c| ConditionalIncludeName {
                    name: c.name.as_str(),
                    computed_name: c.computed_name,
                    decided: c.decided,
                })
                .collect();
            let includes = self.index_includes();
            let base = expansion.search_base();
            let paths = self.config.include_paths_from(base);
            let includes = oxabl_index::IncludeContext {
                include_paths: &paths,
                root_relative_paths: &[],
                ..includes
            };
            let mut references =
                |target: ClosureTarget<'_>| self.closure_references_cached(target, &paths, base);
            match self.closures {
                Some(cache) => conditional_include_closure_cached(
                    &names,
                    &includes,
                    &cache.expansions,
                    &mut references,
                ),
                None => conditional_include_closure_with(&names, &includes, &mut references),
            }
        });

        let edges = build_edge_set(&EdgeInputs {
            semantic,
            schema: &self.config.schema,
            direct_includes: &direct,
            transitive_includes: expansion.dependency_paths(),
            include_origins: &origins,
            unresolved_includes: &unresolved_includes,
            nested_unresolved_includes: &nested_unresolved,
            unreadable_includes: &unreadable,
            parse_recovered: result.diagnostics().parse_recovered,
            preprocessor_loss: !expanded.text_losses().is_empty(),
            resolve_span: &resolve_span,
            include_site: &include_site,
            resolve_unmodelled_site: &resolve_unmodelled_site,
        });
        let edges = edges
            .with_conditional_includes(conditional)
            .with_conditional_references(references)
            .with_include_names(expanded.resolved_includes().iter().map(|include| {
                oxabl_index::IncludeName {
                    path: include.path.clone(),
                    name: include.name.clone(),
                }
            }));
        Ok(match closure {
            Some(closure) => edges.with_conditional_include_closure(closure),
            None => edges,
        })
    }

    /// The class and program names written in the branches the expansion did not
    /// take, resolved through this handle's index.
    fn conditional_references(
        &self,
        expanded: &ExpandedFile,
        semantic: &Semantic,
    ) -> Vec<ConditionalReference> {
        if expanded.skipped_text().is_empty() {
            return Vec::new();
        }
        self.with_run_index(|index| conditional_references_in(expanded, semantic, index))
    }

    /// The class and program names a conditional include's target writes, from
    /// its expansion on its own under `include_paths`: the edges an analysis of
    /// the taken text finds, as a fragment, and the names written in the
    /// branches it did not take.
    ///
    /// Resolved through this handle's index, so a name of the file being
    /// analysed is not listed, as it is never an edge of its own.
    fn closure_references(
        &self,
        target: ClosureTarget<'_>,
        include_paths: &[PathBuf],
    ) -> Vec<ClosureReference> {
        self.with_run_index(|analysis| {
            self.with_run_index(|skipped| {
                self.closure_references_in(target, include_paths, analysis, skipped)
            })
        })
    }

    /// [`closure_references`](Self::closure_references) from a
    /// [`SharedRun`]'s cache when the handle has one. An entry holds for this
    /// file unless one of its lookups reached this file, which this handle
    /// would have excluded.
    fn closure_references_cached(
        &self,
        target: ClosureTarget<'_>,
        include_paths: &[PathBuf],
        base: Option<&Path>,
    ) -> Vec<ClosureReference> {
        let (Some(cache), RunIndex::Shared(index)) = (self.closures, &self.index) else {
            return self.closure_references(target, include_paths);
        };
        let key = ClosureKey {
            path: oxabl_index::search::normalize_lexically(target.path),
            name: target.name.to_string(),
            include_paths: include_paths.to_vec(),
            directory: base.map(Path::to_path_buf),
        };
        let slot = Arc::clone(
            cache
                .entries
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .entry(key)
                .or_default(),
        );
        let entry = slot
            .get_or_init(|| {
                Observed::capture(self.fs, || {
                    let (first, second) = (
                        index.searching_from(self.file()),
                        index.searching_from(self.file()),
                    );
                    let (analysis, names) = (Recording::new(&first), Recording::new(&second));
                    let references =
                        self.closure_references_in(target, include_paths, &analysis, &names);
                    let reached =
                        analysis
                            .into_files()
                            .zip(names.into_files())
                            .map(|(analysis, names)| {
                                analysis
                                    .into_iter()
                                    .chain(names)
                                    .filter_map(|file| index.indexed_path(file))
                                    .collect()
                            });
                    ClosureEntry {
                        references,
                        reached,
                    }
                })
            })
            .attributed(self.fs);
        let analysed = self.file().map(oxabl_index::search::normalize_lexically);
        let holds = match &entry.reached {
            Some(reached) => analysed.is_none_or(|file| !reached.contains(&file)),
            None => false,
        };
        if !holds {
            return self.closure_references(target, include_paths);
        }
        entry.references.clone()
    }

    /// [`closure_references`](Self::closure_references), analysing the target
    /// through `analysis` and resolving the names of its not-taken branches
    /// through `skipped`.
    fn closure_references_in(
        &self,
        target: ClosureTarget<'_>,
        include_paths: &[PathBuf],
        analysis: &dyn WorkspaceIndex,
        skipped: &dyn WorkspaceIndex,
    ) -> Vec<ClosureReference> {
        let Ok(expanded) = expand_source_with(
            ROOT_FILE_ID,
            Some(target.name),
            target.source,
            self.fs,
            include_paths,
            &self.config.preprocessor,
            true,
        ) else {
            return Vec::new();
        };
        let (semantic, parse_recovered) = analyze_from_expanded(
            &expanded,
            &self.config.schema,
            self.config.schema_loaded,
            analysis,
            SourceContext::IncludeFragment,
        );
        let no_site = |_: oxabl_common::VirtualSpan| None;
        let no_unmodelled_site = |_: oxabl_common::VirtualSpan| None;
        let edges = build_edge_set(&EdgeInputs {
            semantic: &semantic,
            schema: &self.config.schema,
            direct_includes: &[],
            transitive_includes: &[],
            include_origins: &[],
            unresolved_includes: &[],
            nested_unresolved_includes: &[],
            unreadable_includes: &[],
            parse_recovered,
            preprocessor_loss: false,
            resolve_span: &no_site,
            include_site: &no_site,
            resolve_unmodelled_site: &no_unmodelled_site,
        });
        let names =
            |kind: EdgeKind| matches!(kind, EdgeKind::ClassReference | EdgeKind::ProgramReference);
        let mut out: Vec<ClosureReference> = edges
            .edges()
            .iter()
            .filter(|edge| names(edge.kind))
            .map(|edge| {
                ClosureReference::new(
                    edge.kind,
                    false,
                    edge.target.key().to_string(),
                    Some(edge.target.clone()),
                )
            })
            .collect();
        out.extend(
            edges
                .unresolved()
                .iter()
                // A located file that could not be used is an edge already.
                .filter(|row| names(row.kind) && row.reason != UnresolvedReason::PresentButUnusable)
                .map(|row| ClosureReference::new(row.kind, false, row.name.clone(), None)),
        );
        out.extend(
            conditional_references_in(&expanded, &semantic, skipped)
                .into_iter()
                .map(|r| ClosureReference::new(r.kind, true, r.name, r.target)),
        );
        out
    }

    /// Run `with` against this handle's index, viewed as the file being analysed.
    ///
    /// The three arms differ only in where the index lives and who applies the
    /// self-exclusion, and every one of them ends up as the same `&dyn
    /// WorkspaceIndex` the semantic layer takes. Written as one closure applied
    /// three ways rather than three copies of the collect call, so a change to
    /// what `collect` passes cannot be made in two arms and forgotten in the
    /// third.
    pub(crate) fn with_run_index<T>(&self, with: impl FnOnce(&dyn WorkspaceIndex) -> T) -> T {
        match &self.index {
            // The exclusion is applied here, per handle, while the memo behind it
            // stays the run's. With no identity nothing is excluded, which is the
            // browser's case.
            RunIndex::Owned(index) => with(&index.excluding(self.file())),
            RunIndex::Shared(index) => with(&index.excluding(self.file())),
            // A supplied index excludes the analysed file itself — see
            // [`with_index`](Self::with_index).
            RunIndex::External(index) => with(*index),
        }
    }

    /// Phase one: preprocess `source` into an [`Expansion`].
    ///
    /// **Unguarded on purpose** (KTD6): a caller that runs this inside a
    /// cancellation catch needs the unwind to reach it. See the module docs.
    pub fn expand(&self, source: &str) -> Expansion {
        // The test-only injection seam (inert unless a dev-dependency enables
        // `oxabl_common/test-panics`). It sits here, in the unguarded phase that
        // `run` also calls, so one marker exercises both halves of KTD6: a panic
        // through `run` must be contained, and the same panic through `expand`
        // must escape.
        panic_if_injected(panic_sites::ANALYZE, source);
        if oxabl_workspace::looks_encrypted(source.as_bytes()) {
            return Expansion {
                inner: Err(vec![encrypted_diagnostic()]),
                search_base: None,
                source: Arc::from(""),
            };
        }
        let search_base = self.config.search_base(self.file(), source);
        Expansion {
            inner: expand_source_recording(
                ROOT_FILE_ID,
                self.file().and_then(Path::to_str),
                source,
                self.fs,
                &self.config.include_paths_from(search_base.as_deref()),
                &self.config.preprocessor,
                ExpandOptions {
                    mode: match (self.preprocess, self.track_branches) {
                        (false, _) => PreprocessMode::Off,
                        (true, false) => PreprocessMode::Expand,
                        (true, true) => PreprocessMode::TrackBranches,
                    },
                    record_defines: self.record_defines,
                },
            ),
            search_base,
            source: Arc::from(source),
        }
    }

    /// Phase two: parse, analyze, and lint an [`Expansion`] into a
    /// [`LintResult`].
    ///
    /// **Unguarded on purpose** (KTD6), for the same reason as
    /// [`expand`](Self::expand).
    pub fn collect(&self, expansion: &Expansion) -> LintResult {
        self.collect_selecting(expansion, RuleSelection::All, Units::None)
    }

    /// [`collect`](Self::collect) over the tokens and the tree of `unit`, the
    /// unit of `expansion`, which is not lexed or parsed again.
    ///
    /// **Unguarded on purpose** (KTD6), like [`collect`](Self::collect).
    pub fn collect_unit(&self, expansion: &Expansion, unit: &ExpandedUnit) -> LintResult {
        if let Ok(expanded) = &expansion.inner {
            assert!(
                unit.expanded().text == expanded.text,
                "the unit is not the unit of the expansion"
            );
        }
        self.collect_selecting(expansion, RuleSelection::All, Units::Expanded(unit))
    }

    /// Phase two without the findings: parse and analyze an [`Expansion`] into a
    /// [`LintResult`] that holds the semantic model and the parse state, with no
    /// lint rule run and no diagnostic collected.
    ///
    /// For a client that reads the model alone, such as the dependency edge set
    /// ([`edge_set`](Self::edge_set)). The model is the one
    /// [`collect`](Self::collect) builds, except that no expression has a type:
    /// the type-check pass is skipped, and an edge does not read it.
    /// [`LintResult::all`] is empty, whatever the source holds, so do not read it
    /// as "no findings".
    ///
    /// **Unguarded on purpose** (KTD6), like [`collect`](Self::collect).
    pub fn analyze(&self, expansion: &Expansion) -> LintResult {
        self.analyze_inspecting(expansion, |_, _, _, _| ()).0
    }

    /// [`analyze`](Self::analyze), and what `inspect` makes of the parse it
    /// ran on (the statements, the expanded text and its tokens). `T::default()`
    /// when preprocessing failed fatally.
    fn analyze_inspecting<T: Default>(
        &self,
        expansion: &Expansion,
        inspect: impl FnOnce(
            oxabl_ast::StmtList,
            &oxabl_ast::AstPools,
            &str,
            &[oxabl_lexer::Token],
        ) -> T,
    ) -> (LintResult, T) {
        let dependency_paths = expansion.dependency_paths().to_vec();
        let Ok(expanded) = &expansion.inner else {
            return (
                LintResult::computed(None, CollectedDiagnostics::default(), dependency_paths),
                T::default(),
            );
        };
        let source_context = if self.file().is_some_and(is_include_fragment) {
            SourceContext::IncludeFragment
        } else {
            SourceContext::CompilationUnit
        };
        let usage_slot = self.usage_slot(expanded);
        let ((semantic, parse_recovered), inspected) = self.with_run_index(|index| {
            let env = AnalysisEnv {
                schema: &self.config.schema,
                schema_loaded: self.config.schema_loaded,
                index,
                source_context,
            };
            analyze_from_expanded_sinking(
                expanded,
                env,
                inspect,
                usage_slot.as_ref().map(|slot| slot as &dyn SharedFactsSink),
            )
        });
        let mut diagnostics = CollectedDiagnostics::new(Vec::new());
        diagnostics.parse_recovered = parse_recovered;
        let usage = kept_usage(usage_slot, parse_recovered);
        (
            LintResult::computed(Some(Box::new(semantic)), diagnostics, dependency_paths)
                .with_usage(usage),
            inspected,
        )
    }

    /// The collector of the usage rows of `expanded`, when the run was asked
    /// for them and a schema is loaded.
    fn usage_slot<'e>(&'e self, expanded: &'e ExpandedFile) -> Option<UsageSlot<'e>> {
        (self.usage && self.config.schema_loaded).then(|| UsageSlot {
            root: self.file().unwrap_or(Path::new("")),
            expanded,
            schema: &self.config.schema,
            kept: RefCell::new(None),
        })
    }

    /// Whether any context-free rule is enabled for this handle's file.
    ///
    /// A walk asks before it reads an include file: with every context-free
    /// rule off there is nothing to find, and the file costs a full analysis.
    /// A handle with no file asks about the global settings alone.
    pub fn context_free_rules_enabled(&self) -> bool {
        let severities = match self.file() {
            Some(path) => Cow::Owned(self.config.lint_severities.for_path(path)),
            None => Cow::Borrowed(&self.config.lint_severities),
        };
        let registry = oxabl_lint::Registry::builtin_shared();
        registry
            .rules()
            .filter(|rule| rule.meta().context_free)
            .any(|rule| registry.severity_for(rule, &severities).is_some())
    }

    /// [`run`](Self::run), reporting only the findings of context-free lint
    /// rules.
    ///
    /// For an include file checked as a file of its own: those rules answer
    /// from the file's own tokens, so the finding is the same whichever file
    /// includes it, and is reported here once. Preprocessor, parse, semantic and
    /// context-dependent findings are left out, since an include fragment often
    /// does not parse or resolve alone.
    ///
    /// A fragment is expanded with no arguments and no includer defines, so a
    /// finding whose statement holds a `{...}` reference or sits under an `&IF`
    /// can differ from what an includer compiles. Such a finding has the
    /// generic help and is not autofixable
    /// ([`oxabl_lint::fragment`]).
    pub fn run_context_free(&self, source: &str) -> LintResult {
        match catch_panic(|| {
            let expansion = self.expand(source);
            let result =
                self.collect_selecting(&expansion, RuleSelection::ContextFree, Units::None);
            lower_includer_dependent(result, source, &expansion, self.fs)
        }) {
            Ok(result) => result,
            Err(panic) => LintResult::failed(panic),
        }
    }

    /// Drop the findings that hold only when the class listing is complete,
    /// unless the caller gates them itself or the catalog says it is whole.
    /// Then write the keyword case and line breaks of the fixes of
    /// `diagnostics`, fill their `USING` edits from the class catalog, and drop
    /// each fix that fails the token guard.
    fn place_fixes(&self, expansion: &Expansion, diagnostics: &mut CollectedDiagnostics) {
        let entries = self.class_catalog.map(|_| {
            self.config
                .class_listing_paths_for(self.file(), expansion.source())
        });
        if diagnostics.needs_class_listing() {
            let keep = match (self.class_catalog, entries.as_deref()) {
                (Some(catalog), Some(entries)) => catalog.classes(entries).complete,
                _ => self.defer_class_listing,
            };
            if !keep {
                diagnostics.drop_class_listing_findings();
            }
        }
        let using = self
            .class_catalog
            .zip(entries.as_deref())
            .map(|(catalog, entries)| crate::fix::UsingLookup { catalog, entries });
        crate::fix::place_fixes(
            diagnostics
                .diagnostics
                .iter_mut()
                .map(|c| &mut c.diagnostic),
            expansion.source(),
            self.config.style.keyword_case,
            using,
        );
    }

    /// [`collect`](Self::collect) with a choice of what to report.
    ///
    /// With `raw`, an expansion that is the identity reads the tokens and the
    /// tree of the unit and lexes and parses nothing. Any other expansion, and
    /// a unit that does not serve the expansion, run on the expanded text as
    /// before.
    fn collect_selecting(
        &self,
        expansion: &Expansion,
        selection: RuleSelection,
        units: Units<'_, '_>,
    ) -> LintResult {
        let dependency_paths = expansion.dependency_paths().to_vec();
        match &expansion.inner {
            Ok(expanded) => {
                let unit = match resolve_units(expanded, units) {
                    Ok(unit) => unit,
                    Err(panic) => return LintResult::failed(panic),
                };
                let source_context = if self.file().is_some_and(is_include_fragment) {
                    SourceContext::IncludeFragment
                } else {
                    SourceContext::CompilationUnit
                };
                // Per-directory lint overrides apply only once the file is known.
                let lint_severities = match self.file() {
                    Some(path) => Cow::Owned(self.config.lint_severities.for_path(path)),
                    None => Cow::Borrowed(&self.config.lint_severities),
                };
                let callees = self.callees(expansion, source_context);
                let usage_slot = self.usage_slot(expanded);
                let uses = self.doc_comments.map(|(read, file_of)| LazyUses {
                    run: self,
                    expansion,
                    read,
                    file_of,
                    files: RefCell::default(),
                });
                let class_file = self.file().and_then(|file| self.config.class_file(file));
                let settings = CollectSettings {
                    schema: &self.config.schema,
                    schema_loaded: self.config.schema_loaded,
                    lint_severities: &lint_severities,
                    source_context,
                    selection,
                    summaries: callees.provider(self.file()),
                    deprecations: uses.as_ref().map(|uses| uses as &dyn DeprecatedUses),
                    external_packages: &self.config.external_packages,
                    workspace_class_listing_opaque: self.config.class_listing_opaque(),
                    builtin_catalog_behind: self.config.builtin_catalog_behind(),
                    sink: usage_slot.as_ref().map(|slot| slot as &dyn SharedFactsSink),
                    class_file: class_file.as_ref(),
                };
                let (semantic, mut diagnostics) = self.with_run_index(|index| match unit {
                    Some((tokens, program)) => {
                        collect_from_parsed(expanded, tokens, program, index, &settings)
                    }
                    None => collect_from_expanded_with_settings(expanded, index, &settings),
                });
                self.place_fixes(expansion, &mut diagnostics);
                LintResult::computed(semantic.map(Box::new), diagnostics, dependency_paths)
                    .with_unread_includes(expanded)
                    .with_usage(usage_slot.and_then(|slot| slot.kept.take()))
                    .with_comment_reads(
                        uses.map(|uses| uses.files.into_inner()).unwrap_or_default(),
                    )
            }
            // Fatal preprocessing failure: no model, and the preprocessor's own
            // loud errors are the whole diagnostic set.
            Err(preproc_errors) => {
                let diagnostics = CollectedDiagnostics::new(
                    preproc_errors
                        .iter()
                        .filter(|_| selection == RuleSelection::All)
                        .map(|d| CollectedDiagnostic {
                            diagnostic: d.clone(),
                            source: DiagnosticSource::Preproc,
                        })
                        .collect(),
                );
                LintResult::computed(None, diagnostics, dependency_paths)
            }
        }
    }

    /// Both phases, with panic containment — for the clients that have no
    /// incremental needs (the CLI and the browser).
    ///
    /// A contained panic becomes [`LintResult::failed_run`] carrying the message,
    /// never an unwind past the caller. The guard is
    /// [`oxabl_common::catch_panic`], called directly (KTD6, R20).
    ///
    /// A cancellation is not a panic and is not contained here. The guard
    /// re-raises a payload it cannot describe, so a caller driving this from a
    /// cancellable index sees the unwind and owns the catch for it — see
    /// [`edge_set`](Self::edge_set), which carries the same contract for the same
    /// reason.
    ///
    /// # Platform caveat
    ///
    /// `catch_panic` is a documented pass-through on `wasm32-unknown-unknown`,
    /// where stable Rust builds `-Cpanic=abort`. In the browser this method is
    /// therefore *unprotected*; that client's recovery is a panic hook plus
    /// instance reset, which lives outside this crate.
    pub fn run(&self, source: &str) -> LintResult {
        self.run_with_include_origins(source).0
    }

    /// [`run`](Self::run), and the include files the expansion read with the
    /// root-level site of each. `None` when the includes are not all known: on
    /// a failed run, a fatal preprocessing failure, with preprocessing off, and
    /// when an include did not resolve, could not be read or was elided.
    pub fn run_with_include_origins(
        &self,
        source: &str,
    ) -> (LintResult, Option<Vec<IncludeOrigin>>) {
        self.run_reading(source, None)
    }

    /// [`run_with_include_origins`](Self::run_with_include_origins) for a
    /// caller that may hold the [`RawUnit`] of `raw.text()`, which is the text
    /// to analyse. When the expansion is the identity the run reads the unit's
    /// tokens and tree, so the text is lexed and parsed once for the run and
    /// the caller's other stages. The result is the one the plain run gives.
    /// A panic of the lex or the parse of the unit is the failure of the run.
    pub fn run_with_unit(&self, raw: &LazyRawUnit<'_>) -> (LintResult, Option<Vec<IncludeOrigin>>) {
        self.run_reading(raw.text(), Some(raw))
    }

    fn run_reading(
        &self,
        source: &str,
        raw: Option<&LazyRawUnit<'_>>,
    ) -> (LintResult, Option<Vec<IncludeOrigin>>) {
        match catch_panic(|| {
            let expansion = self.expand(source);
            let units = raw.map_or(Units::None, Units::Raw);
            let result = self.collect_selecting(&expansion, RuleSelection::All, units);
            let result = if self.file().is_some_and(is_include_fragment) {
                lower_includer_dependent(result, source, &expansion, self.fs)
            } else {
                result
            };
            let origins = expansion
                .expanded()
                .filter(|expanded| {
                    self.preprocess
                        && expanded.unresolved_includes().is_empty()
                        && expanded.nested_unresolved_includes().is_empty()
                        && expanded.unreadable_includes().is_empty()
                        && expanded.elided_include_offsets().is_empty()
                })
                .map(|expanded| expanded.include_origins().to_vec());
            (self.report_include_findings(result), origins)
        }) {
            Ok(run) => run,
            Err(panic) => (LintResult::failed(panic), None),
        }
    }
}

/// The class and program names written in the branches `expanded` did not
/// take, resolved through `index`.
/// A variable or parameter of the main block of a compile unit: where its
/// name is written, in the file that wrote it, and the place in the root
/// file's own bytes where it arrived.
struct DeclaredValue {
    name: String,
    file: FileId,
    offset: u32,
    /// The root `{...}` site of the include that wrote it; `None` in the root.
    root_site: Option<oxabl_ast::Span>,
    /// Its offset in the root, or the start of `root_site`.
    root_at: u32,
}

/// A resolver of the places of unmodelled statements, with one line table for
/// each file that holds one: a file with several is read once.
///
/// A place is the path of the root or of the include that wrote it and its
/// 1-based line and column. A span past the end of the expansion, a root with no
/// path, and an include with no path or text give `None`; the site is then left
/// out, and the edge set is still degraded.
fn unmodelled_site_resolver<'a>(
    expanded: &'a ExpandedFile,
    root_path: Option<&'a Path>,
    root_text: &'a str,
) -> impl Fn(oxabl_common::VirtualSpan) -> Option<(PathBuf, u32, u32)> + 'a {
    let maps = std::cell::RefCell::new(Vec::<(FileId, SourceMap)>::new());
    move |span| {
        let (file, offset) = expanded.resolve_offset(span.start)?;
        let (path, text) = if file == ROOT_FILE_ID {
            (root_path?.to_path_buf(), root_text)
        } else {
            (
                expanded.file_path(file)?.to_path_buf(),
                expanded.file_text(file)?.as_ref(),
            )
        };
        let mut maps = maps.borrow_mut();
        let at = match maps.iter().position(|(known, _)| *known == file) {
            Some(at) => at,
            None => {
                maps.push((file, SourceMap::new(text)));
                maps.len() - 1
            }
        };
        let (line, column) = maps[at].1.lookup(offset as usize);
        Some((path, u32::try_from(line).ok()?, u32::try_from(column).ok()?))
    }
}

fn declared_values(expanded: &ExpandedFile, semantic: &Semantic) -> Vec<DeclaredValue> {
    semantic
        .symbols
        .iter()
        .filter(|(_, symbol)| {
            symbol.declared_in == ScopeId::ROOT
                && matches!(symbol.kind, SymbolKind::Variable | SymbolKind::Parameter)
        })
        .filter_map(|(_, symbol)| {
            let span = oxabl_ast::Span {
                start: symbol.name_span.start,
                end: symbol.name_span.end,
            };
            let (file, offset) = expanded.resolve_offset(span.start)?;
            let root_site = expanded.resolve_include_site(span);
            let root_at = match root_site {
                Some(site) => site.start,
                None if file == ROOT_FILE_ID => offset,
                None => return None,
            };
            Some(DeclaredValue {
                name: symbol.name.as_str().to_ascii_lowercase(),
                file,
                offset,
                root_site,
                root_at,
            })
        })
        .collect()
}

/// Whether `name:member`, written at `at` in the file of `skipped`, names a
/// variable or parameter of the main block that comes before it: the compiler
/// resolves the name to that value, not to a class.
fn names_a_value(values: &[DeclaredValue], skipped: &SkippedText, name: &str, at: u32) -> bool {
    if name.contains('.') {
        return false;
    }
    let in_root = skipped.site.file == ROOT_FILE_ID;
    let root_site = match in_root {
        true => None,
        false => match skipped.via.first().filter(|site| site.file == ROOT_FILE_ID) {
            Some(site) => Some(site.span),
            None => return false,
        },
    };
    let root_at = root_site.map_or(at, |site| site.start);
    let name = name.to_ascii_lowercase();
    values.iter().any(|value| {
        value.name == name
            && ((value.file == skipped.site.file
                && value.root_site == root_site
                && value.offset < at)
                || value.root_at < root_at)
    })
}

fn conditional_references_in(
    expanded: &ExpandedFile,
    semantic: &Semantic,
    index: &dyn WorkspaceIndex,
) -> Vec<ConditionalReference> {
    if expanded.skipped_text().is_empty() {
        return Vec::new();
    }
    let mut values: Option<Vec<DeclaredValue>> = None;
    let mut imports: Option<Vec<String>> = None;
    let mut out = Vec::new();
    for skipped in expanded.skipped_text() {
        let Some(text) = expanded.skipped_text_of(skipped) else {
            continue;
        };
        let in_root = skipped.site.file == ROOT_FILE_ID;
        let include_site = if in_root {
            None
        } else {
            skipped
                .via
                .first()
                .filter(|site| site.file == ROOT_FILE_ID)
                .map(|site| site.span)
        };
        let mut branches = None;
        for written in written_references(text) {
            let at = skipped.site.span.start + written.span.start;
            if written.syntax == ReferenceSyntax::StaticAccess {
                let values = values.get_or_insert_with(|| declared_values(expanded, semantic));
                if names_a_value(values, skipped, &written.name, at) {
                    continue;
                }
            }
            let target = match written.kind {
                EdgeKind::ProgramReference => resolve_program(index, &written.name),
                _ => {
                    let imports = imports.get_or_insert_with(|| written_imports(&expanded.text));
                    resolve_class(index, imports, &written.name)
                }
            };
            if target.is_none() && !keeps_unresolved(&written) {
                continue;
            }
            let start = skipped.site.span.start;
            out.push(ConditionalReference {
                kind: written.kind,
                syntax: written.syntax,
                target,
                span: in_root.then_some(oxabl_ast::Span {
                    start: start + written.span.start,
                    end: start + written.span.end,
                }),
                include_site,
                branches: branches
                    .get_or_insert_with(|| conditional_branches(&skipped.branches))
                    .clone(),
                name: written.name,
            });
        }
    }
    out
}

/// The enclosing branches of a skipped reference, as the edge set names them.
fn conditional_branches(branches: &[oxabl_analyze::SkippedBranch]) -> Vec<ConditionalBranch> {
    branches
        .iter()
        .map(|branch| ConditionalBranch {
            kind: match branch.directive {
                BranchDirective::If => BranchKind::If,
                BranchDirective::ElseIf => BranchKind::ElseIf,
                BranchDirective::Else => BranchKind::Else,
            },
            condition: branch.condition.clone(),
        })
        .collect()
}

/// Whether a skipped reference that resolves to no file is still listed: its
/// syntax names only a class, or it is a `RUN` target written as a file.
fn keeps_unresolved(written: &WrittenReference) -> bool {
    match written.syntax {
        ReferenceSyntax::Run => written.name.contains(['.', '/', '\\']),
        syntax => syntax.names_only_a_class(),
    }
}

/// The file a `RUN` target in skipped text names.
fn resolve_program(index: &dyn WorkspaceIndex, name: &str) -> Option<EdgeTarget> {
    let name = IndexName::new(name);
    let file = match index.program(&name) {
        IndexAnswer::Found(file) => file,
        IndexAnswer::Unusable => match index.located(LocateKind::Program, &name) {
            Located::In(file) => file,
            Located::Nowhere | Located::Itself => return None,
        },
        IndexAnswer::NotFound | IndexAnswer::Unknowable => return None,
    };
    Some(EdgeTarget::IndexedFile { file, name })
}

/// The file a class name in skipped text names, tried as the AVM would: a
/// dotted name as written, then the file's explicit imports, its package
/// imports, and the bare name.
fn resolve_class(index: &dyn WorkspaceIndex, imports: &[String], raw: &str) -> Option<EdgeTarget> {
    let dotted = raw.contains('.');
    let explicit = imports.iter().filter(|import| {
        !dotted
            && !import.ends_with(".*")
            && import
                .rsplit('.')
                .next()
                .is_some_and(|simple| simple.eq_ignore_ascii_case(raw))
    });
    let packages = imports
        .iter()
        .filter_map(|import| import.strip_suffix('*'))
        .filter(|_| !dotted);
    let candidates = dotted
        .then(|| raw.to_string())
        .into_iter()
        .chain(explicit.cloned())
        .chain(packages.map(|prefix| format!("{prefix}{raw}")))
        .chain((!dotted).then(|| raw.to_string()));
    for candidate in candidates {
        let name = IndexName::new(&candidate);
        let file = match index.class(&name) {
            IndexAnswer::Found(descriptor) => descriptor.file,
            IndexAnswer::Unusable => match index.located(LocateKind::Class, &name) {
                Located::In(file) => file,
                Located::Nowhere | Located::Itself => return None,
            },
            IndexAnswer::NotFound => continue,
            IndexAnswer::Unknowable => return None,
        };
        return Some(EdgeTarget::IndexedFile { file, name });
    }
    None
}

/// What include files show when each is run alone. Handles that share one, with
/// [`LintPipeline::with_include_runs`], run each include once between them.
#[derive(Clone, Default)]
pub struct IncludeRuns(Arc<OncePerPath<Option<Arc<IncludeAlone>>>>);

/// An include file's text, and the `(rule, anchor start, anchor end)` of the
/// findings its own run produces.
struct IncludeAlone {
    text: String,
    own: Vec<(&'static str, u32, u32)>,
}

impl LintPipeline<'_> {
    /// What the include at `path` shows when it is run alone, or `None` when
    /// its own configuration has no context-free rule on. Run once per include
    /// for all handles of one run.
    fn run_include_alone(&self, path: &Path) -> Option<Arc<IncludeAlone>> {
        let run = || self.include_alone(path);
        self.include_runs.0.get_or_compute(path, run).flatten()
    }

    fn include_alone(&self, path: &Path) -> Option<Arc<IncludeAlone>> {
        oxabl_common::test_tally::within(
            || path.display().to_string(),
            || oxabl_common::test_tally::count("lint.include_alone"),
        );
        let handle = self.with_file(path);
        handle.context_free_rules_enabled().then(|| {
            let text = self.fs.read(path).map(|t| t.to_string());
            let own = text
                .as_deref()
                .map(|text| handle.run_context_free(text))
                .map(|run| {
                    run.all()
                        .map(|d| {
                            let at = d.diagnostic.span.span;
                            (d.diagnostic.code.0, at.start, at.end)
                        })
                        .collect()
                })
                .unwrap_or_default();
            Arc::new(IncludeAlone {
                text: text.unwrap_or_default(),
                own,
            })
        })
    }

    /// Report the findings that sit in an include at the `{...}` site, except
    /// the ones that the include's own run reports.
    ///
    /// A finding of a use-site rule whose anchor is in an include is not in the
    /// includer's diagnostics. The include is run alone, as a walk runs it. When
    /// that run produces the finding (same rule, same anchor), the include
    /// reports it and the includer stays silent. Otherwise the include cannot
    /// see it (it depends on the includer, or the include does not parse
    /// alone), and it is reported here with a lower-confidence note. An include whose
    /// own configuration has no context-free rule on is never run, so the
    /// finding is dropped with it.
    fn report_include_findings(&self, mut result: LintResult) -> LintResult {
        let Outcome::Computed { diagnostics, .. } = &mut result.outcome else {
            return result;
        };
        let found = std::mem::take(&mut diagnostics.include_findings);
        if found.is_empty() {
            return result;
        }
        let cwd = std::env::current_dir().ok();
        for finding in found {
            let Some(alone) = self.run_include_alone(&finding.path) else {
                continue;
            };
            let IncludeAlone { text, own } = &*alone;
            let anchor = (
                finding.diagnostic.code.0,
                finding.span.start,
                finding.span.end,
            );
            if own.contains(&anchor) {
                continue;
            }
            let line = text
                .get(..finding.span.start as usize)
                .map_or(0, |before| before.matches('\n').count() + 1);
            // Without `.` components, and relative to the working directory when
            // it is below it.
            let clean: PathBuf = finding.path.components().collect();
            let shown = cwd
                .as_deref()
                .and_then(|cwd| clean.strip_prefix(cwd).ok())
                .unwrap_or(&clean);
            let location = if line > 0 {
                format!("{}:{line}", shown.display())
            } else {
                shown.display().to_string()
            };
            let reported = oxabl_lint::fragment::at_use_site(finding.diagnostic, &location);
            let duplicate = diagnostics.diagnostics.iter().any(|d| {
                d.source == DiagnosticSource::Lint
                    && d.diagnostic.code == reported.code
                    && d.diagnostic.span == reported.span
                    && d.diagnostic.message == reported.message
            });
            if !duplicate {
                diagnostics.diagnostics.push(CollectedDiagnostic {
                    diagnostic: reported,
                    source: DiagnosticSource::Lint,
                });
            }
        }
        result
    }
}

/// Lower the confidence of the context-free findings of an include fragment
/// whose statement can change with the includer.
fn lower_includer_dependent(
    mut result: LintResult,
    source: &str,
    expansion: &Expansion,
    fs: &dyn FileSystem,
) -> LintResult {
    let Outcome::Computed { diagnostics, .. } = &mut result.outcome else {
        return result;
    };
    let registry = oxabl_lint::Registry::builtin_shared();
    let context_free = |code: &str| {
        registry
            .rules()
            .any(|rule| rule.meta().context_free && rule.meta().code == code)
    };
    let may_depend = |found: &CollectedDiagnostic| {
        found.source == DiagnosticSource::Lint
            && found.diagnostic.span.file == ROOT_FILE_ID
            && context_free(found.diagnostic.code.0)
    };
    // The scan lexes the whole fragment.
    if !diagnostics.diagnostics.iter().any(may_depend) {
        return result;
    }
    let dependence = oxabl_lint::fragment::IncludeDependence::scan(source);
    if dependence.is_empty() {
        return result;
    }
    let probe = ExpansionProbe {
        source,
        expansion,
        fs,
        texts: RefCell::default(),
    };
    for found in diagnostics.diagnostics.iter_mut().filter(|d| may_depend(d)) {
        let d = &found.diagnostic;
        if let Some(depends) = dependence.dependence(d.code.0, d.span.span, &probe) {
            found.diagnostic = oxabl_lint::fragment::lower_confidence(d.clone(), depends);
        }
    }
    result
}

/// Answers the fragment scan's questions about argument-less includes from the
/// expansion that was run and the files it read.
pub(crate) struct ExpansionProbe<'a> {
    source: &'a str,
    expansion: &'a Expansion,
    fs: &'a dyn FileSystem,
    /// Per include file: whether its own text has a reference or an `&IF`.
    texts: RefCell<HashMap<PathBuf, bool>>,
}

impl<'a> ExpansionProbe<'a> {
    pub(crate) fn new(source: &'a str, expansion: &'a Expansion, fs: &'a dyn FileSystem) -> Self {
        ExpansionProbe {
            source,
            expansion,
            fs,
            texts: RefCell::default(),
        }
    }
}

impl oxabl_lint::fragment::IncludeProbe for ExpansionProbe<'_> {
    fn depends_on_includer(&self, site: oxabl_ast::Span) -> bool {
        // An include that did not resolve is unknown.
        if self
            .expansion
            .unresolved_includes()
            .iter()
            .any(|u| u.site.file == ROOT_FILE_ID && u.site.span.start == site.start)
        {
            return true;
        }
        // A direct include is listed once per file, at its first site: match
        // that site, else the name as written.
        let name = self
            .source
            .get(site.start as usize..site.end as usize)
            .map(|text| text.trim_matches(['{', '}', ' ', '\t', '"', '\'']))
            .unwrap_or_default();
        let direct = self.expansion.direct_includes();
        let found = direct
            .iter()
            .find(|d| d.site == site)
            .or_else(|| direct.iter().find(|d| d.path.ends_with(name)));
        // No record of it: it came some way this scan does not follow.
        let Some(found) = found else { return true };
        *self
            .texts
            .borrow_mut()
            .entry(found.path.clone())
            .or_insert_with(|| match self.fs.read(&found.path) {
                Ok(text) => oxabl_lint::fragment::IncludeDependence::scan(&text).has_reference(),
                Err(_) => true,
            })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_common::{FileSpan, LintSeverityMap, Severity};
    use oxabl_schema::Schema;
    use oxabl_schema::test_support::customer_schema;
    use oxabl_workspace::InMemoryFileSystem;
    use std::collections::HashMap;
    use std::sync::{Arc, Mutex};

    use oxabl_lint::{LINT0001, LINT0004};

    /// Silence the default panic hook for the duration of a deliberately
    /// panicking test, so a green run does not print a backtrace.
    fn quietly<T>(f: impl FnOnce() -> T) -> T {
        let previous = std::panic::take_hook();
        std::panic::set_hook(Box::new(|_| {}));
        let out = f();
        std::panic::set_hook(previous);
        out
    }

    fn codes(result: &LintResult) -> Vec<&str> {
        result.all().map(|d| d.diagnostic.code.0).collect()
    }

    /// Whether the inherited `calc-total` call resolved to a symbol. With the
    /// parent unread the call is silent too, so no finding can tell the two apart.
    fn calc_total_resolved(result: &LintResult) -> bool {
        let sem = result.semantic().expect("the run produced a model");
        sem.references.iter().any(|(_, resolution)| {
            matches!(resolution, oxabl_semantic::Resolution::Resolved(sym)
                if &*sem.symbols.get(*sym).name == "calc-total")
        })
    }

    #[test]
    fn unused_variable_fires_with_the_collectors_code_and_span() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let result = LintPipeline::new(&config, &fs).run("DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");

        let d = result
            .all()
            .find(|d| d.diagnostic.code.0 == "LINT0002")
            .unwrap_or_else(|| panic!("expected LINT0002, got {:?}", codes(&result)));
        assert_eq!(d.source, DiagnosticSource::Lint);
        assert_eq!(d.diagnostic.severity, Severity::Warning);
        // Byte span over `x` in `DEFINE VARIABLE x ...` (KTD5: no line/column).
        assert_eq!(d.diagnostic.span.file, ROOT_FILE_ID);
        assert_eq!(d.diagnostic.span.span.start, 16);
        assert_eq!(d.diagnostic.span.span.end, 17);
    }

    // Error recovery survives the wrapping: a parse error must not abort the run.
    #[test]
    fn parse_error_still_yields_semantic_and_lint_diagnostics() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let src =
            "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n@ @ @\nDEFINE VARIABLE y AS INTEGER NO-UNDO.\n";
        let result = LintPipeline::new(&config, &fs).run(src);

        let cs = codes(&result);
        assert!(
            cs.contains(&"PARSE001"),
            "expected a parse error, got {cs:?}"
        );
        assert!(cs.contains(&"LINT0002"), "expected lint anyway, got {cs:?}");
        assert!(!result.failed_run(), "recovery is not a failed run");
        assert!(result.semantic().is_some(), "model must still be built");
    }

    #[test]
    fn fragment_mode_softens_only_includer_dependent_names() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig {
            include_paths: vec![PathBuf::from("/workspace")],
            ..PipelineConfig::default()
        };
        let source = "DEFINE VARIABLE value AS Object NO-UNDO.\n\
                      value = NEW Missing().\n\
                      value = NEW pkg.Missing().\n\
                      RUN missing-program.p.\n\
                      outside = value.\n";
        // A client with a whole class listing: the class misses are reported.
        let run = LintPipeline::new(&config, &fs).with_deferred_class_listing();
        let fragment = run.with_file("/workspace/fragment.I").run(source);
        let undefined: Vec<_> = fragment
            .all()
            .filter(|d| d.diagnostic.code.0 == "LINT0001")
            .map(|d| d.diagnostic.message.as_str())
            .collect();

        assert_eq!(undefined.len(), 2, "got {undefined:?}");
        assert!(undefined.iter().any(|m| m.contains("pkg.Missing")));
        assert!(undefined.iter().any(|m| m.contains("missing-program.p")));
        assert!(!undefined.iter().any(|m| m.contains("`Missing`")));
        assert!(!undefined.iter().any(|m| m.contains("outside")));

        let unit = run.with_file("/workspace/program.p").run(source);
        assert!(
            unit.all()
                .filter(|d| d.diagnostic.code.0 == "LINT0001")
                .count()
                > undefined.len(),
            "the compilation-unit control must retain local and unqualified misses"
        );

        // With no class catalog the class misses need a listing that nothing
        // gave, so only the program miss stays.
        let closed = LintPipeline::new(&config, &fs)
            .with_file("/workspace/fragment.I")
            .run(source);
        let closed: Vec<_> = closed
            .all()
            .filter(|d| d.diagnostic.code.0 == "LINT0001")
            .map(|d| d.diagnostic.message.as_str())
            .collect();
        assert_eq!(closed.len(), 1, "got {closed:?}");
        assert!(closed[0].contains("missing-program.p"));
    }

    // The loud unresolvable-include warning must be reachable by source, not
    // silently folded into the general set.
    #[test]
    fn unresolvable_include_surfaces_preproc007_through_source_filtering() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let result = LintPipeline::new(&config, &fs).run("{missing.i}\nMESSAGE \"hi\".\n");

        assert!(
            result
                .by_source(DiagnosticSource::Preproc)
                .any(|d| d.diagnostic.code.0 == "PREPROC007"),
            "expected PREPROC007 under the preproc source, got {:?}",
            codes(&result)
        );
        // And the same filter can take it back out again — the shared form of
        // the CLI's hand-rolled `--no-lint` rebuild.
        let without = result.excluding_source(DiagnosticSource::Preproc);
        assert!(
            !without.all().any(|d| d.diagnostic.code.0 == "PREPROC007"),
            "excluding_source must drop the preproc arm"
        );
    }

    // An unresolvable include one level down elides symbols from this analysis
    // exactly as a root-origin one does, so it has to explain itself here too.
    // Before, the warning was dropped for belonging to the includer's buffer
    // while the `undefined-symbol` cascade it explains still fired.
    #[test]
    fn a_nested_unresolvable_include_reports_against_the_root_include_site() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert("/proj/outer.i".into(), "{nowhere.i}\n");
        let config = PipelineConfig {
            include_paths: vec!["/proj".into()],
            ..PipelineConfig::default()
        };
        let src = "{outer.i}\nv-gone = 1.\n";
        let result = LintPipeline::new(&config, &fs).run(src);

        let warnings: Vec<_> = result
            .by_source(DiagnosticSource::Preproc)
            .filter(|d| d.diagnostic.code.0 == "PREPROC007")
            .collect();
        assert_eq!(
            warnings.len(),
            1,
            "expected one nested PREPROC007, got {:?}",
            codes(&result)
        );
        assert!(
            warnings[0].diagnostic.message.contains("nowhere.i"),
            "the warning must name the include that is missing, not the one \
             it is anchored on: {}",
            warnings[0].diagnostic.message
        );
        // Anchored on the root's own `{outer.i}`, which is the only span a
        // reader of this file can be shown. A span inside `outer.i` would point
        // at bytes that are not in this buffer at all.
        let span = warnings[0].diagnostic.span.span;
        assert_eq!((span.start, span.end), (0, 9));
        assert_eq!(&src[span.start as usize..span.end as usize], "{outer.i}");
        // The cascade it explains is correct ABL and still fires.
        assert!(
            result.all().any(|d| d.diagnostic.code.0 == "LINT0001"),
            "the undefined-symbol findings are intended and must remain"
        );
    }

    // Reaching one missing include through several paths must not multiply the
    // warning at a site the reader would then see repeated.
    #[test]
    fn one_missing_include_reached_twice_reports_once_per_root_site() {
        let mut fs = InMemoryFileSystem::new();
        // Two references to the same missing include, inside one includer.
        fs.insert("/proj/outer.i".into(), "{nowhere.i}\n{nowhere.i}\n");
        fs.insert("/proj/other.i".into(), "{nowhere.i}\n");
        let config = PipelineConfig {
            include_paths: vec!["/proj".into()],
            ..PipelineConfig::default()
        };
        let run = LintPipeline::new(&config, &fs);

        let shared = run.run("{outer.i}\n");
        assert_eq!(
            shared
                .by_source(DiagnosticSource::Preproc)
                .filter(|d| d.diagnostic.code.0 == "PREPROC007")
                .count(),
            1,
            "one root include site is one place to fix, so it warns once"
        );

        // Two *distinct* root sites are two distinct places to fix, so both are
        // reported — deduping those away would hide one of them.
        let separate = run.run("{outer.i}\n{other.i}\n");
        let sites: Vec<_> = separate
            .by_source(DiagnosticSource::Preproc)
            .filter(|d| d.diagnostic.code.0 == "PREPROC007")
            .map(|d| d.diagnostic.span.span.start)
            .collect();
        assert_eq!(sites, vec![0, 10], "got {sites:?}");
    }

    // A root-origin unresolvable include keeps reporting itself once, in its own
    // words — the nested path must not add a second warning over the same bytes.
    #[test]
    fn a_root_level_unresolvable_include_is_unaffected() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig {
            include_paths: vec!["/proj".into()],
            ..PipelineConfig::default()
        };
        let result = LintPipeline::new(&config, &fs).run("{nowhere.i}\nv-gone = 1.\n");

        let warnings: Vec<_> = result
            .by_source(DiagnosticSource::Preproc)
            .filter(|d| d.diagnostic.code.0 == "PREPROC007")
            .collect();
        assert_eq!(warnings.len(), 1, "got {:?}", codes(&result));
        assert!(
            !warnings[0].diagnostic.message.contains("reached through"),
            "a root-origin failure is not reached through anything: {}",
            warnings[0].diagnostic.message
        );
    }

    // A diagnostic whose origin is inside an expanded include is dropped;
    // root-origin spans are untouched.
    #[test]
    fn include_origin_diagnostics_dropped_root_spans_unchanged() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            "/proj/defs.i".into(),
            "DEFINE VARIABLE onlyInInclude AS INTEGER NO-UNDO.\n",
        );
        let config = PipelineConfig {
            include_paths: vec!["/proj".into()],
            ..PipelineConfig::default()
        };
        let src = "{defs.i}\nDEFINE VARIABLE rootOnly AS INTEGER NO-UNDO.\n";
        let result = LintPipeline::new(&config, &fs).run(src);

        let unused: Vec<_> = result
            .all()
            .filter(|d| d.diagnostic.code.0 == "LINT0002")
            .collect();
        assert_eq!(
            unused.len(),
            1,
            "only the root-origin unused variable survives, got {:?}",
            codes(&result)
        );
        // `rootOnly` starts at byte 25 of the *root* text, proving the span came
        // back through the virtual→real mapping rather than staying virtual.
        assert_eq!(unused[0].diagnostic.span.span.start, 25);
        assert_eq!(&src[25..33], "rootOnly");
    }

    #[test]
    fn expand_then_collect_matches_run() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(
            "/proj/defs.i".into(),
            "DEFINE VARIABLE fromInclude AS INTEGER NO-UNDO.\n",
        );
        let config = PipelineConfig {
            include_paths: vec!["/proj".into()],
            ..PipelineConfig::default()
        };
        let pipeline = LintPipeline::new(&config, &fs);
        let src = "{defs.i}\nfromInclude = 5.\nDEFINE VARIABLE unusedOne AS INTEGER NO-UNDO.\n";

        let two_phase = pipeline.collect(&pipeline.expand(src));
        let one_shot = pipeline.run(src);

        assert_eq!(two_phase.diagnostics(), one_shot.diagnostics());
        assert_eq!(two_phase.dependency_paths(), one_shot.dependency_paths());
        assert_eq!(two_phase.failed_run(), one_shot.failed_run());
        assert_eq!(
            two_phase.semantic().is_some(),
            one_shot.semantic().is_some()
        );
    }

    #[test]
    fn dependency_paths_list_an_include_the_source_pulls_in() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert("/proj/defs.i".into(), "MESSAGE \"from include\".\n");
        let config = PipelineConfig {
            include_paths: vec!["/proj".into()],
            ..PipelineConfig::default()
        };
        let pipeline = LintPipeline::new(&config, &fs);
        let src = "{defs.i}\nMESSAGE \"root\".\n";

        let expansion = pipeline.expand(src);
        assert!(
            expansion
                .dependency_paths()
                .iter()
                .any(|p| p.ends_with("defs.i")),
            "expected the include among {:?}",
            expansion.dependency_paths()
        );
        assert!(!expansion.dependencies().is_empty());
        // And the result carries them forward, so a client need not keep the
        // expansion alive just to answer the watcher.
        assert_eq!(
            pipeline.collect(&expansion).dependency_paths(),
            expansion.dependency_paths()
        );
    }

    // The direct set names only what the root file includes itself, while the
    // transitive set names everything the expansion read.
    #[test]
    fn direct_dependency_paths_stop_at_depth_one() {
        let mut fs = InMemoryFileSystem::new();
        fs.insert("/proj/outer.i".into(), "{inner.i}\nMESSAGE \"outer\".\n");
        fs.insert("/proj/inner.i".into(), "MESSAGE \"inner\".\n");
        let config = PipelineConfig {
            include_paths: vec!["/proj".into()],
            ..PipelineConfig::default()
        };
        let pipeline = LintPipeline::new(&config, &fs);

        let expansion = pipeline.expand("{outer.i}\nMESSAGE \"root\".\n");
        assert_eq!(expansion.direct_includes().len(), 1);
        assert!(
            expansion.direct_includes()[0].path.ends_with("outer.i"),
            "got {:?}",
            expansion.direct_includes()
        );
        assert!(
            expansion
                .dependency_paths()
                .iter()
                .any(|p| p.ends_with("inner.i")),
            "the nested include must still be transitive, got {:?}",
            expansion.dependency_paths()
        );
    }

    #[test]
    fn per_rule_severity_override_changes_the_emitted_severity() {
        let fs = InMemoryFileSystem::new();
        let src = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n";

        let mut off = LintSeverityMap::new();
        off.set("LINT0002", None);
        let silenced = PipelineConfig {
            lint_severities: off,
            ..PipelineConfig::default()
        };
        let result = LintPipeline::new(&silenced, &fs).run(src);
        assert!(
            !codes(&result).contains(&"LINT0002"),
            "an off rule must not fire, got {:?}",
            codes(&result)
        );

        let mut info = LintSeverityMap::new();
        info.set("LINT0002", Some(Severity::Info));
        let remapped = PipelineConfig {
            lint_severities: info,
            ..PipelineConfig::default()
        };
        let result = LintPipeline::new(&remapped, &fs).run(src);
        let d = result
            .all()
            .find(|d| d.diagnostic.code.0 == "LINT0002")
            .expect("LINT0002 present");
        assert_eq!(d.diagnostic.severity, Severity::Info);
    }

    #[test]
    fn lint_overrides_apply_to_the_file_the_run_names() {
        let parsed = oxabl_workspace::WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n\
             [[workspace.lint.overrides]]\nfiles = [\"legacy\"]\nunused-variable = \"off\"\n\
             [[workspace.lint.overrides]]\nfiles = [\"src/**/*.p\"]\nLINT0002 = \"error\"\n",
        )
        .unwrap();
        let (config, warnings) = crate::resolve_from_config(
            &parsed,
            Path::new("/ws"),
            &crate::ConfigOverrides::default(),
        );
        assert!(warnings.is_empty(), "{warnings:?}");
        let fs = InMemoryFileSystem::new();
        let run = LintPipeline::new(&config, &fs);
        let src = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\n";
        let severity = |result: &LintResult| {
            result
                .all()
                .find(|d| d.diagnostic.code.0 == "LINT0002")
                .map(|d| d.diagnostic.severity)
        };

        assert_eq!(severity(&run.run(src)), Some(Severity::Warning), "no file");
        assert_eq!(
            severity(&run.with_file("/ws/other/a.p").run(src)),
            Some(Severity::Warning)
        );
        assert_eq!(
            severity(&run.with_file("/ws/legacy/deep/a.p").run(src)),
            None
        );
        assert_eq!(
            severity(&run.with_file("/ws/src/a/b.p").run(src)),
            Some(Severity::Error)
        );
    }

    fn strict_under_strict_dir() -> PipelineConfig {
        let parsed = oxabl_workspace::WorkspaceConfig::from_toml(
            "[workspace]\nname = \"p\"\n\
             [[workspace.lint.overrides]]\nfiles = [\"strict\"]\nenable = [\"strict.calls\"]\n",
        )
        .unwrap();
        crate::resolve_from_config(
            &parsed,
            Path::new("/ws"),
            &crate::ConfigOverrides::default(),
        )
        .0
    }

    // An include fragment opened by itself, as the editor does, shows the
    // context-free findings its configuration enables.
    #[test]
    fn an_include_opened_as_a_root_shows_context_free_findings() {
        let config = strict_under_strict_dir();
        let fs = InMemoryFileSystem::new();
        let run = LintPipeline::new(&config, &fs);
        let src = "RUN VALUE(c).\n";
        assert!(codes(&run.with_file("/ws/strict/x.i").run(src)).contains(&"CL001"));
        assert!(!codes(&run.with_file("/ws/other/x.i").run(src)).contains(&"CL001"));
    }

    #[test]
    fn a_context_free_run_reports_only_context_free_findings() {
        let config = strict_under_strict_dir();
        let fs = InMemoryFileSystem::new();
        let run = LintPipeline::new(&config, &fs);
        let src = "RUN missing-program.p.\n@ @ @\nRUN VALUE(c).\n";
        let handle = run.with_file("/ws/strict/x.i");

        let full = handle.run(src);
        let all = codes(&full);
        assert!(
            all.contains(&"PARSE001") && all.contains(&"CL001"),
            "{all:?}"
        );

        let result = handle.run_context_free(src);
        assert_eq!(codes(&result), ["CL001"]);
        assert!(
            result.diagnostics().parse_recovered,
            "recovery is still noted"
        );
        assert!(!result.failed_run());
    }

    // A fragment is expanded with no includer: a statement that holds a
    // reference, or sits under an `&IF`, can be judged differently by each
    // includer, so its findings carry the generic help and block an autofix.
    #[test]
    fn a_finding_that_depends_on_the_includer_is_lower_confidence() {
        let config = PipelineConfig {
            lint_severities: {
                let mut map = LintSeverityMap::new();
                map.base_mut().enable_group("strict.transactions");
                map.base_mut().enable_group("strict.calls");
                map
            },
            ..PipelineConfig::default()
        };
        let fs = InMemoryFileSystem::new();
        let run = LintPipeline::new(&config, &fs);
        let src = "\
DEFINE {&mod} VARIABLE x AS INTEGER NO-UNDO.
DEFINE VARIABLE y AS INTEGER {&nu}.
DEFINE SHARED VARIABLE s AS INTEGER {&nu}.
DEFINE VARIABLE plain AS INTEGER.
&IF NOT DEFINED(want-run) &THEN
RUN VALUE(y).
&ENDIF
RUN VALUE(z).
";
        let fragment = run.with_file("/ws/inc.i");
        for result in [fragment.run_context_free(src), fragment.run(src)] {
            let found: Vec<(&str, &str, bool)> = result
                .all()
                .filter(|d| ["TX006", "CL001"].contains(&d.diagnostic.code.0))
                .map(|d| {
                    let at = d.diagnostic.span.span.start as usize;
                    let note = d
                        .diagnostic
                        .help
                        .as_deref()
                        .is_some_and(|h| h.ends_with(oxabl_lint::fragment::INCLUDER_NOTE));
                    assert!(!oxabl_lint::fragment::autofixable(&d.diagnostic));
                    (d.diagnostic.code.0, &src[at..at + 1], note)
                })
                .collect();
            // Line 3's `SHARED` is literal, but its statement holds a reference
            // too: the shared-specific help is never used for it.
            assert_eq!(
                found,
                [
                    ("CL001", "y", true),
                    ("CL001", "z", false),
                    ("TX006", "y", true),
                    ("TX006", "s", true),
                    ("TX006", "p", false),
                ]
            );
            // Line 3's `SHARED` is literal text, so the definition is a producer
            // or a consumer in every includer: the shared help stays.
            let shared = result
                .all()
                .find(|d| {
                    d.diagnostic.code.0 == "TX006"
                        && src[d.diagnostic.span.span.start as usize..].starts_with('s')
                })
                .unwrap();
            assert!(
                shared
                    .diagnostic
                    .help
                    .as_deref()
                    .unwrap()
                    .starts_with(oxabl_lint::missing_no_undo::SHARED_HELP),
                "{:?}",
                shared.diagnostic.help
            );
        }
    }

    /// The findings of `src` run as the fragment `/ws/frag.i`, as `(code,
    /// first word of the statement, has the includer note)`. Includes resolve
    /// in `/ws/inc`.
    fn fragment_findings(files: &[(&str, &str)], src: &str) -> Vec<(String, String, bool)> {
        let config = PipelineConfig {
            lint_severities: {
                let mut map = LintSeverityMap::new();
                map.base_mut().enable_group("strict.transactions");
                map.base_mut().enable_group("strict.calls");
                map
            },
            include_paths: vec![PathBuf::from("/ws/inc")],
            ..PipelineConfig::default()
        };
        let mut fs = InMemoryFileSystem::new();
        for (name, text) in files {
            fs.insert(PathBuf::from(format!("/ws/inc/{name}")), text.to_string());
        }
        let run = LintPipeline::new(&config, &fs);
        let result = run.with_file("/ws/frag.i").run_context_free(src);
        let statement_word = |d: &CollectedDiagnostic| {
            let line_start = src[..d.diagnostic.span.span.start as usize]
                .rfind('\n')
                .map_or(0, |i| i + 1);
            src[line_start..]
                .split_whitespace()
                .next()
                .unwrap_or_default()
                .to_string()
        };
        result
            .all()
            .map(|d| {
                let note = d
                    .diagnostic
                    .help
                    .as_deref()
                    .is_some_and(|h| h.ends_with(oxabl_lint::fragment::INCLUDER_NOTE));
                (d.diagnostic.code.0.to_string(), statement_word(d), note)
            })
            .collect()
    }

    // An argument-less nested include expands to the same text in every
    // includer that finds it, unless its own text has a reference or an `&IF`
    // or it does not resolve.
    #[test]
    fn a_nested_include_without_arguments_lowers_a_finding_only_when_it_may_change() {
        let files = [
            ("plain.i", "\"x\""),
            ("param.i", "\"x\"{&suffix}"),
            ("cond.i", "&IF DEFINED(a) &THEN \"x\" &ELSE \"y\" &ENDIF"),
            (
                "guarded.i",
                "&IF DEFINED(g) = 0 &THEN\n&GLOBAL-DEFINE g 1\n\"x\"\n&ENDIF\n",
            ),
            ("label.i", "LABEL \"a\""),
            ("label-param.i", "LABEL {&l}"),
        ];
        let src = "\
RUN VALUE(c + {plain.i}).
RUN VALUE(c + {param.i}).
RUN VALUE(c + {cond.i}).
RUN VALUE(c + {guarded.i}).
RUN VALUE(c) (INPUT {param.i}).
DEFINE VARIABLE a AS INTEGER {label.i}.
DEFINE VARIABLE b AS INTEGER {label-param.i}.
DEFINE VARIABLE d AS INTEGER {missing.i}.
";
        let found = fragment_findings(&files, src);
        let notes: Vec<(&str, bool)> = found
            .iter()
            .map(|(code, _, note)| (code.as_str(), *note))
            .collect();
        assert_eq!(
            notes,
            [
                ("CL001", false),
                ("CL001", true),
                ("CL001", true),
                ("CL001", false),
                // The `{param.i}` after the target changes nothing the rule reads.
                ("CL001", false),
                ("TX006", false),
                ("TX006", true),
                ("TX006", true),
            ],
            "{found:?}"
        );
    }

    #[test]
    fn a_define_line_does_not_lower_the_definition_after_it() {
        let src = "\
&SCOPED-DEFINE pfx {1}
DEFINE VARIABLE a AS INTEGER.
&GLOBAL-DEFINE nu NO-UNDO ~
    {&more}
DEFINE VARIABLE b AS INTEGER.
";
        let found = fragment_findings(&[], src);
        assert_eq!(found.len(), 2, "{found:?}");
        assert!(found.iter().all(|(_, _, note)| !note), "{found:?}");
    }

    #[test]
    fn an_include_guard_does_not_lower_the_findings_inside_it() {
        let guarded = "\
&IF DEFINED(frag-once) = 0 &THEN
&GLOBAL-DEFINE frag-once 1
DEFINE VARIABLE a AS INTEGER.
RUN VALUE(c).
&ENDIF
";
        let found = fragment_findings(&[], guarded);
        assert_eq!(found.len(), 2, "{found:?}");
        assert!(found.iter().all(|(_, _, note)| !note), "{found:?}");
        // The same `&IF` without the guard's `&GLOBAL-DEFINE` is a condition.
        let found = fragment_findings(&[], &guarded.replace("&GLOBAL-DEFINE frag-once 1\n", ""));
        assert!(found.iter().all(|(_, _, note)| *note), "{found:?}");
    }

    // The help of a TX006 finding depends on what the modifier slot holds.
    #[test]
    fn a_lowered_tx006_help_follows_the_modifier_slot() {
        let src = "\
DEFINE {1} SHARED VARIABLE a AS INTEGER.
DEFINE {&mod} VARIABLE b AS INTEGER.
DEFINE VARIABLE c AS INTEGER {&nu}.
";
        let config = PipelineConfig {
            lint_severities: {
                let mut map = LintSeverityMap::new();
                map.base_mut().enable_group("strict.transactions");
                map
            },
            ..PipelineConfig::default()
        };
        let fs = InMemoryFileSystem::new();
        let result = LintPipeline::new(&config, &fs)
            .with_file("/ws/frag.i")
            .run_context_free(src);
        let helps: Vec<&str> = result
            .all()
            .map(|d| d.diagnostic.help.as_deref().unwrap())
            .collect();
        use oxabl_lint::fragment::{INCLUDER_NOTE, MAYBE_SHARED_HELP};
        use oxabl_lint::missing_no_undo::{HELP, SHARED_HELP};
        assert_eq!(
            helps,
            [
                format!("{SHARED_HELP} {INCLUDER_NOTE}"),
                format!("{MAYBE_SHARED_HELP} {INCLUDER_NOTE}"),
                format!("{HELP} {INCLUDER_NOTE}"),
            ]
        );
    }

    #[test]
    fn context_free_rules_are_enabled_per_file() {
        let config = strict_under_strict_dir();
        let fs = InMemoryFileSystem::new();
        let run = LintPipeline::new(&config, &fs);
        assert!(
            run.with_file("/ws/strict/deep/x.i")
                .context_free_rules_enabled()
        );
        assert!(!run.with_file("/ws/legacy/x.i").context_free_rules_enabled());
        assert!(
            !run.context_free_rules_enabled(),
            "global settings: all off"
        );

        let everywhere = PipelineConfig {
            lint_severities: {
                let mut map = LintSeverityMap::new();
                map.base_mut().enable_group("strict.transactions");
                map
            },
            ..PipelineConfig::default()
        };
        assert!(
            LintPipeline::new(&everywhere, &fs)
                .with_file("/ws/a.i")
                .context_free_rules_enabled()
        );
    }

    #[test]
    fn schema_dependent_diagnostics_are_dark_without_a_schema_and_live_with_one() {
        let fs = InMemoryFileSystem::new();
        let src = "FIND FIRST Customer.\nMESSAGE Customer.NoSuchField.\n";

        let unloaded = PipelineConfig::default();
        assert!(!unloaded.schema_loaded);
        let dark = LintPipeline::new(&unloaded, &fs).run(src);
        assert!(
            !codes(&dark).contains(&"LINT0003"),
            "LINT0003 must stay silent with no schema, got {:?}",
            codes(&dark)
        );

        let loaded = PipelineConfig {
            schema: customer_schema(),
            schema_loaded: true,
            ..PipelineConfig::default()
        };
        let live = LintPipeline::new(&loaded, &fs).run(src);
        assert!(
            codes(&live).contains(&"LINT0003"),
            "LINT0003 must fire under a loaded schema, got {:?}",
            codes(&live)
        );
    }

    #[test]
    fn preprocess_off_analyzes_the_source_verbatim() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        // With preprocessing off the unresolvable include is not even attempted,
        // so no PREPROC007 — the identity-mapping path.
        let result = LintPipeline::new(&config, &fs)
            .with_preprocess(false)
            .run("{missing.i}\nDEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
        assert!(
            !codes(&result).contains(&"PREPROC007"),
            "preprocessing was off, got {:?}",
            codes(&result)
        );
        assert!(result.dependency_paths().is_empty());
    }

    #[test]
    fn a_clean_source_is_computed_empty_not_failed() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let result = LintPipeline::new(&config, &fs).run("MESSAGE \"hello\".\n");

        assert!(!result.has_diagnostics(), "got {:?}", codes(&result));
        assert!(!result.failed_run(), "a clean file is not a failed run");
        assert!(result.failure().is_none());
        assert!(
            result.semantic().is_some(),
            "a clean run still carries a model"
        );
        assert!(!result.preprocessing_failed());
    }

    // The `None`-model arm stays distinguishable from both a clean run and a
    // failed one: the CLI reports each with a different exit code. Driven from a
    // fabricated expansion because no real input reaches the preprocessor's fatal
    // combination — see `Expansion::fatally_failed`.
    #[test]
    fn fatal_preprocessing_failure_is_computed_without_a_model() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let pipeline = LintPipeline::new(&config, &fs);

        let expansion = Expansion::fatally_failed(vec![Diagnostic::error(
            "PREPROC001",
            "expansion gave up".to_string(),
            FileSpan {
                file: ROOT_FILE_ID,
                span: oxabl_ast::Span { start: 0, end: 1 },
            },
        )]);
        assert!(expansion.preprocessing_failed());
        assert!(expansion.text().is_none());
        assert!(expansion.dependency_paths().is_empty());
        assert!(expansion.dependencies().is_empty());

        let result = pipeline.collect(&expansion);
        assert!(!result.failed_run(), "a preproc failure is not a panic");
        assert!(result.preprocessing_failed());
        assert!(result.semantic().is_none());
        assert!(result.has_diagnostics(), "the preproc errors are carried");
        assert!(
            result.all().all(|d| d.source == DiagnosticSource::Preproc),
            "only preprocessor diagnostics survive a fatal expansion"
        );
    }

    // R20/KTD6: the guard is on `run`, and it reports rather than unwinds.
    #[test]
    fn a_panic_inside_run_is_reported_as_a_failed_run() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let src = "/* OXABL-TEST-PANIC:analyze */\nMESSAGE \"hi\".\n";

        let result = quietly(|| LintPipeline::new(&config, &fs).run(src));

        assert!(result.failed_run(), "the guard must contain the panic");
        assert!(
            !result.has_diagnostics(),
            "a failed run reports no findings"
        );
        assert!(result.semantic().is_none());
        // The message survives, so the CLI's `analysis failed on <path>:
        // <message>` line has something to print.
        let panic = result.failure().expect("failure carried");
        assert!(
            panic.message().contains("injected test panic at analyze"),
            "got {panic}"
        );
        assert!(panic.to_string().contains("internal error"));
    }

    // KTD6's load-bearing half: the two phases stay raw, so the language server
    // can put its own guard *outside* its salsa cancellation catch.
    #[test]
    fn a_panic_inside_expand_propagates_to_the_caller() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let src = "/* OXABL-TEST-PANIC:analyze */\nMESSAGE \"hi\".\n";

        let escaped = quietly(|| {
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                LintPipeline::new(&config, &fs).expand(src)
            }))
        });
        assert!(
            escaped.is_err(),
            "expand must not swallow an unwind — cancellation travels this way"
        );
    }

    #[test]
    fn a_failed_run_is_not_the_same_value_as_a_clean_one() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let pipeline = LintPipeline::new(&config, &fs);

        let clean = pipeline.run("MESSAGE \"hi\".\n");
        let failed = quietly(|| pipeline.run("/* OXABL-TEST-PANIC:analyze */\nMESSAGE \"hi\".\n"));

        assert_eq!(clean.has_diagnostics(), failed.has_diagnostics());
        assert_ne!(
            clean.failed_run(),
            failed.failed_run(),
            "the two must be distinguishable despite both being diagnostic-free"
        );
    }

    // The owned accessor must agree with the borrowing one on both a completed
    // and a failed run — it is the language server's per-keystroke path, so a
    // divergence there would be invisible in the CLI and wrong in the editor.
    #[test]
    fn into_diagnostics_matches_the_borrowed_set_and_is_empty_on_failure() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig::default();
        let pipeline = LintPipeline::new(&config, &fs);

        let result = pipeline.run("DEFINE VARIABLE x AS INTEGER NO-UNDO.\n");
        let borrowed = result.diagnostics().clone();
        assert!(!borrowed.diagnostics.is_empty());
        assert_eq!(result.into_diagnostics(), borrowed);

        let failed = quietly(|| pipeline.run("/* OXABL-TEST-PANIC:analyze */\nMESSAGE \"hi\".\n"));
        assert!(failed.failed_run());
        assert!(failed.into_diagnostics().diagnostics.is_empty());
    }

    // -----------------------------------------------------------------------
    // Cross-file resolution through the shared run (KTD7)
    // -----------------------------------------------------------------------

    /// A parent class declaring one public method with a return type. Synthetic.
    const CALC_BASE: &str = r#"CLASS orders.calc-base:
    METHOD PUBLIC INTEGER calc-total():
        RETURN 0.
    END METHOD.
END CLASS."#;

    /// Where a `/src` include-path entry makes the batch index look for it: a
    /// qualified name maps onto a relative path by replacing dots with separators.
    const CALC_BASE_PATH: &str = "/src/orders/calc-base.cls";

    /// A subclass calling the inherited method. Without the parent the call is
    /// unknowable and silent; [`calc_total_resolved`] tells whether it resolved.
    const CHILD: &str = r#"CLASS orders.child INHERITS orders.calc-base:
    METHOD PUBLIC VOID run-it():
        DEFINE VARIABLE v-total AS INTEGER NO-UNDO.
        v-total = calc-total().
        MESSAGE v-total.
    END METHOD.
END CLASS."#;

    /// A second subclass of the same parent, so "read the parent once per run" has
    /// two askers.
    const OTHER_CHILD: &str = r#"CLASS orders.other-child INHERITS orders.calc-base:
    METHOD PUBLIC VOID run-it():
        DEFINE VARIABLE v-sum AS INTEGER NO-UNDO.
        v-sum = calc-total().
        MESSAGE v-sum.
    END METHOD.
END CLASS."#;

    /// A signature question makes the closure cache's entry hold for no file,
    /// and a lookup notes the file it answered with.
    #[test]
    fn a_recording_view_notes_answers_and_gives_up_on_a_signature() {
        let fs = workspace(&[(
            "/src/lib/util.p",
            "DEFINE INPUT PARAMETER p AS CHARACTER.\n",
        )]);
        let paths = vec![PathBuf::from("/src")];
        let index = BatchIndex::new(&fs, &paths);
        let view = index.searching_from(Some(Path::new("/src/main.p")));
        let name = IndexName::new("lib/util.p");

        let lookups = Recording::new(&view);
        let IndexAnswer::Found(file) = lookups.program(&name) else {
            panic!("the program is on the paths");
        };
        assert_eq!(lookups.into_files(), Some(vec![file]));

        let signatures = Recording::new(&view);
        assert!(signatures.signature(&name, None).is_some());
        assert_eq!(signatures.program(&name), IndexAnswer::Found(file));
        assert_eq!(signatures.into_files(), None);
    }

    fn workspace(files: &[(&str, &str)]) -> InMemoryFileSystem {
        let mut fs = InMemoryFileSystem::new();
        for (path, contents) in files {
            fs.insert(PathBuf::from(path), *contents);
        }
        fs
    }

    fn searching(paths: &[&str]) -> PipelineConfig {
        PipelineConfig {
            include_paths: paths.iter().map(PathBuf::from).collect(),
            ..PipelineConfig::default()
        }
    }

    /// A filesystem that counts reads per path, so "the parent is read once per
    /// run" is asserted against real I/O rather than against index internals.
    struct CountingFs {
        inner: InMemoryFileSystem,
        reads: Mutex<HashMap<PathBuf, usize>>,
    }

    impl CountingFs {
        fn new(files: &[(&str, &str)]) -> Self {
            CountingFs {
                inner: workspace(files),
                reads: Mutex::new(HashMap::new()),
            }
        }

        fn reads_of(&self, path: &str) -> usize {
            self.reads
                .lock()
                .unwrap()
                .get(&PathBuf::from(path))
                .copied()
                .unwrap_or(0)
        }
    }

    impl FileSystem for CountingFs {
        fn read(&self, path: &Path) -> Result<Arc<str>, std::io::Error> {
            *self
                .reads
                .lock()
                .unwrap()
                .entry(path.to_path_buf())
                .or_insert(0) += 1;
            self.inner.read(path)
        }

        fn exists(&self, path: &Path) -> bool {
            self.inner.exists(path)
        }
    }

    #[test]
    fn a_parents_member_resolves_through_the_composed_run() {
        let fs = workspace(&[(CALC_BASE_PATH, CALC_BASE)]);
        let config = searching(&["/src"]);
        let run = LintPipeline::new(&config, &fs);

        let result = run.with_file("/src/orders/child.cls").run(CHILD);
        assert!(
            !codes(&result).contains(&"LINT0001"),
            "the inherited call must resolve through the run's index, got {:?}",
            codes(&result)
        );
        assert!(calc_total_resolved(&result));
    }

    #[test]
    fn the_two_phase_run_gives_the_identical_cross_file_answer() {
        // The property the parity suite depends on: attaching an index must not
        // make the composed convenience and the incremental pair disagree.
        let fs = workspace(&[(CALC_BASE_PATH, CALC_BASE)]);
        let config = searching(&["/src"]);
        let run = LintPipeline::new(&config, &fs);
        let pipeline = run.with_file("/src/orders/child.cls");

        let two_phase = pipeline.collect(&pipeline.expand(CHILD));
        let one_shot = pipeline.run(CHILD);

        assert_eq!(two_phase.diagnostics(), one_shot.diagnostics());
        assert_eq!(two_phase.dependency_paths(), one_shot.dependency_paths());
        assert_eq!(two_phase.failed_run(), one_shot.failed_run());
        assert!(!codes(&two_phase).contains(&"LINT0001"));
        assert!(calc_total_resolved(&two_phase));
    }

    #[test]
    fn with_no_file_identity_resolution_still_happens_and_the_file_can_be_itself() {
        // The browser's position: no path for the buffer, so nothing is excluded.
        // Resolution must still work (first half), and the run must not need an
        // identity to produce an answer (second half).
        let fs = workspace(&[(CALC_BASE_PATH, CALC_BASE)]);
        let config = searching(&["/src"]);
        let anonymous = LintPipeline::new(&config, &fs);
        assert_eq!(anonymous.file(), None);

        let result = anonymous.run(CHILD);
        assert!(
            calc_total_resolved(&result),
            "an identity-less run resolves cross-file too"
        );

        // And with no identity the file on disk that *is* the buffer is just
        // another workspace file: analysing the parent's own text against a
        // workspace containing it resolves the same way, because nothing has been
        // told to exclude it. This is the control for the exclusion test below.
        let sub_of_itself = r#"CLASS orders.child INHERITS orders.calc-base:
    METHOD PUBLIC VOID run-it():
        DEFINE VARIABLE v-total AS INTEGER NO-UNDO.
        v-total = calc-total().
        MESSAGE v-total.
    END METHOD.
END CLASS."#;
        let unexcluded = anonymous.run(sub_of_itself);
        assert!(calc_total_resolved(&unexcluded));
    }

    #[test]
    fn a_file_is_excluded_from_its_own_class_lookup() {
        // The buffer being analysed *is* `/src/orders/calc-base.cls` — an editor
        // showing unsaved edits, or the CLI having just read those bytes — and the
        // buffer now declares a subclass of the class that file used to hold.
        // Resolving `orders.calc-base` to that same file would inherit from the
        // file's own stale copy, so the identity has to shut the lookup out.
        let fs = workspace(&[(CALC_BASE_PATH, CALC_BASE)]);
        let config = searching(&["/src"]);
        let run = LintPipeline::new(&config, &fs);

        let itself = run.with_file(CALC_BASE_PATH);
        assert_eq!(itself.file(), Some(Path::new(CALC_BASE_PATH)));
        let excluded = itself.run(CHILD);
        assert!(
            !calc_total_resolved(&excluded),
            "the analysed file must not resolve a class to itself"
        );

        // Any *other* file's handle, off the same run and the same index, still
        // resolves it — the exclusion is per asking file, not a state change.
        let neighbour = run.with_file("/src/orders/child.cls");
        assert!(calc_total_resolved(&neighbour.run(CHILD)));
    }

    #[test]
    fn two_files_sharing_a_parent_read_it_once_per_run() {
        // What makes one index per run worth the plumbing. Both children are
        // analysed through per-file handles off one run handle; the parent is read
        // on the first lookup and answered from the memo thereafter.
        let fs = CountingFs::new(&[(CALC_BASE_PATH, CALC_BASE)]);
        let config = searching(&["/src"]);
        let run = LintPipeline::new(&config, &fs);

        let first = run.with_file("/src/orders/child.cls").run(CHILD);
        let second = run
            .with_file("/src/orders/other-child.cls")
            .run(OTHER_CHILD);

        assert!(!codes(&first).contains(&"LINT0001"));
        assert!(!codes(&second).contains(&"LINT0001"));
        assert_eq!(
            fs.reads_of(CALC_BASE_PATH),
            1,
            "the shared parent is indexed once for the run, not once per file"
        );
    }

    #[test]
    fn an_empty_include_path_list_resolves_nothing_cross_file() {
        // Nowhere to search, so the answer must be exactly the single-file one:
        // the parent is unread and the inherited call is unknowable.
        let fs = workspace(&[(CALC_BASE_PATH, CALC_BASE)]);
        let config = PipelineConfig::default();
        assert!(config.include_paths.is_empty());
        let run = LintPipeline::new(&config, &fs);

        let result = run.with_file("/src/orders/child.cls").run(CHILD);
        assert!(
            !calc_total_resolved(&result),
            "with no search path the parent is unreachable"
        );
        assert!(
            !codes(&result).contains(&"LINT0001"),
            "{:?}",
            codes(&result)
        );
        // And the whole set matches the no-index collect, not just that one code.
        let (_model, baseline) = oxabl_analyze::collect_with_model(
            ROOT_FILE_ID,
            CHILD,
            &fs,
            &[],
            &config.schema,
            config.schema_loaded,
            &config.lint_severities,
            true,
        );
        assert_eq!(
            result.diagnostics(),
            &baseline,
            "an index with nowhere to look must answer identically to no index"
        );
    }

    // What an index adds, checked where it matters: the index is live in a real
    // client here, driving the same pipeline every client drives. It used to
    // assert that attaching one added nothing; now that a cross-file type reaches
    // the lattice, the contract is the *enumeration* — a mismatched assignment
    // through an inherited member gains a LINT0004, a misspelt member of a parent
    // the index reads gains a LINT0001 (unread, any name may be the parent's),
    // and every other shape still gains nothing.
    #[test]
    fn attaching_an_index_adds_exactly_the_enumerated_diagnostics() {
        let fs = workspace(&[
            (CALC_BASE_PATH, CALC_BASE),
            (
                "/src/init-globals.p",
                "DEFINE NEW SHARED VARIABLE v-site-code AS CHARACTER NO-UNDO.\n",
            ),
            (
                "/src/orders/i-calc.cls",
                "INTERFACE orders.i-calc: END INTERFACE.",
            ),
        ]);
        let config = searching(&["/src"]);
        let run = LintPipeline::new(&config, &fs);

        // Every shape the index can influence: an inherited member, a typed
        // assignment from one, a private member, a `USING`, a `NEW`, an
        // implemented interface, a literal `RUN`, a `SHARED` consumer, and a
        // plain misspelling.
        let sources: [(&str, &[&str]); 9] = [
            (CHILD, &[]),
            // The one judged shape: an inherited `INTEGER` method assigned into a
            // `LOGICAL`. Silent without an index because the call resolves to
            // nothing at all; a type mismatch with one.
            (
                "CLASS orders.child INHERITS orders.calc-base:\n\
             METHOD PUBLIC VOID run-it():\n\
             DEFINE VARIABLE v-flag AS LOGICAL NO-UNDO.\n\
             v-flag = calc-total().\n\
             MESSAGE v-flag.\n\
             END METHOD.\n\
             END CLASS.",
                &[LINT0004],
            ),
            (
                "CLASS orders.child INHERITS orders.calc-base:\n\
             METHOD PUBLIC VOID run-it():\n\
             DEFINE VARIABLE v-n AS INTEGER NO-UNDO.\n\
             v-n = calc-totl().\n\
             MESSAGE v-n.\n\
             END METHOD.\n\
             END CLASS.",
                &[LINT0001],
            ),
            ("USING orders.calc-base.\nMESSAGE \"hi\".\n", &[]),
            (
                "DEFINE VARIABLE v-obj AS CLASS orders.calc-base NO-UNDO.\n\
             v-obj = NEW orders.calc-base().\n\
             MESSAGE v-obj:calc-total().\n",
                &[],
            ),
            (
                "CLASS orders.child IMPLEMENTS orders.i-calc: END CLASS.",
                &[],
            ),
            ("RUN init-globals.p.\n", &[]),
            (
                "DEFINE SHARED VARIABLE v-site-code AS CHARACTER NO-UNDO.\n\
             RUN init-globals.p.\n\
             MESSAGE v-site-code.\n",
                &[],
            ),
            ("DEFINE VARIABLE x AS INTEGER NO-UNDO.\n", &[]),
        ];

        for (source, expected_added) in sources {
            let with = run.with_file("/src/orders/child.cls").run(source);
            let (_model, without) = oxabl_analyze::collect_with_model(
                ROOT_FILE_ID,
                source,
                &fs,
                &config.include_paths,
                &config.schema,
                config.schema_loaded,
                &config.lint_severities,
                true,
            );
            let mut available: Vec<_> = without.all().collect();
            let mut added = Vec::new();
            for found in with.all() {
                match available.iter().position(|baseline| *baseline == found) {
                    Some(i) => {
                        available.swap_remove(i);
                    }
                    None => added.push(found.diagnostic.code.0),
                }
            }
            added.sort_unstable();
            assert_eq!(
                added,
                expected_added.to_vec(),
                "the findings an index adds for:\n{source}"
            );
        }
    }

    // The seeded file set (R6, without a scan): the walk's own list is what lets a
    // `SHARED` consumer find its producer when nothing `RUN`s the producing file.
    #[test]
    fn a_seeded_walk_links_a_shared_consumer_to_a_producer_no_run_pulled_in() {
        let fs = workspace(&[
            (
                "/src/init-globals.p",
                "DEFINE NEW SHARED VARIABLE v-site-code AS CHARACTER NO-UNDO.\n",
            ),
            (
                "/src/report.p",
                "DEFINE SHARED VARIABLE v-site-code AS CHARACTER NO-UNDO.\n",
            ),
        ]);
        let config = searching(&["/src"]);
        let known = vec![
            PathBuf::from("/src/init-globals.p"),
            PathBuf::from("/src/report.p"),
        ];
        // No `RUN` anywhere in the consumer — the seed is the only thing that can
        // make the producer visible.
        let consumer = "DEFINE SHARED VARIABLE v-site-code AS CHARACTER NO-UNDO.\n\
                        MESSAGE v-site-code.\n";

        let seeded = LintPipeline::new(&config, &fs).with_known_files(&known);
        let result = seeded.with_file("/src/report.p").run(consumer);
        assert!(
            shared_producer_named(&result, "v-site-code").is_some(),
            "the walk supplied both files, so the producer link resolves"
        );

        // Without the seed the same run cannot know the producer exists, which is
        // the behavior every client that supplies no file list keeps.
        let unseeded = LintPipeline::new(&config, &fs);
        let result = unseeded.with_file("/src/report.p").run(consumer);
        assert!(
            shared_producer_named(&result, "v-site-code").is_none(),
            "nothing pulled the producing file in"
        );
    }

    /// The indexed file a `SHARED` symbol named `name` was linked to, if any.
    fn shared_producer_named(
        result: &LintResult,
        name: &str,
    ) -> Option<oxabl_semantic::IndexedFileId> {
        let sem = result.semantic().expect("the run produced a model");
        sem.symbols
            .iter()
            .find(|(_, symbol)| &*symbol.name == name)
            .and_then(|(id, _)| sem.symbols.shared_producer(id))
    }

    /// The incremental client's arm: a supplied index is the one consulted, and
    /// the batch the handle would otherwise have built is not.
    ///
    /// Proven by making the two *disagree*. The pipeline's own configuration has an
    /// empty include-path list, so a batch index built from it can find nothing;
    /// the supplied index searches `/src` and does. A run that resolves the
    /// inherited call therefore cannot have used the handle's own index.
    #[test]
    fn a_supplied_index_answers_instead_of_the_handles_own() {
        let fs = workspace(&[(CALC_BASE_PATH, CALC_BASE)]);
        let searchable = vec![PathBuf::from("/src")];
        let supplied = oxabl_index::BatchIndex::new(&fs, &searchable);

        let nowhere = PipelineConfig::default();
        assert!(nowhere.include_paths.is_empty());

        // The control: without the supplied index this exact configuration cannot
        // resolve the parent — that is `an_empty_include_path_list_resolves_nothing`.
        let unaided = LintPipeline::new(&nowhere, &fs);
        assert!(!calc_total_resolved(&unaided.run(CHILD)));

        let aided = LintPipeline::new(&nowhere, &fs).with_index(&supplied);
        let result = aided.run(CHILD);
        assert!(
            calc_total_resolved(&result),
            "the supplied index must be the one consulted"
        );

        // And a per-file sibling keeps answering from it rather than falling back
        // to a fresh batch — which is what the language server relies on, since its
        // index is the only one that knows anything.
        let per_file = aided.with_file("/src/orders/child.cls");
        assert!(calc_total_resolved(&per_file.run(CHILD)));
        // The supplied index owns its own exclusion, so recording the identity does
        // not make the handle apply one on its behalf.
        assert_eq!(per_file.file(), Some(Path::new("/src/orders/child.cls")));
    }

    #[test]
    fn a_per_file_handle_inherits_the_runs_configuration() {
        let fs = InMemoryFileSystem::new();
        let config = searching(&["/src"]);
        let run = LintPipeline::new(&config, &fs).with_preprocess(false);

        let per_file = run.with_file("/src/thing.p");
        assert!(
            !per_file.preprocess(),
            "a sibling must not silently re-enable preprocessing"
        );
        assert_eq!(per_file.config().include_paths, config.include_paths);
        // And the toggle still composes the other way round.
        assert!(
            run.with_file("/src/thing.p")
                .with_preprocess(true)
                .preprocess()
        );
    }

    #[test]
    fn the_pipeline_is_reusable_across_runs() {
        let fs = InMemoryFileSystem::new();
        let config = PipelineConfig {
            schema: Schema::empty(),
            ..PipelineConfig::default()
        };
        let pipeline = LintPipeline::new(&config, &fs);
        assert!(pipeline.preprocess());

        let first = pipeline.run("DEFINE VARIABLE a AS INTEGER NO-UNDO.\n");
        let second = pipeline.run("DEFINE VARIABLE b AS INTEGER NO-UNDO.\n");
        assert!(codes(&first).contains(&"LINT0002"));
        assert!(codes(&second).contains(&"LINT0002"));
        assert!(!pipeline.config().schema_loaded);
    }
}
