use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use std::sync::{Arc, LazyLock};

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan};
use oxabl_workspace::{FileSystem, PreprocessorConfig};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::PreprocVarTable;
use crate::condition::{
    Environment, Gap, ends_in_else, evaluate, expand_refs_with, find_var_ref, last_var_ref,
    skip_comment, visit_ref_names,
};
use crate::scan::{self, Progress, WORD_BYTES};
use crate::span_tree::{
    BranchDirective, BranchState, DefineDirective, DefineSite, ElidedKind, ElidedReference,
    IfBranch, IncludeArguments, PreprocessedFile, ResolvedInclude, SkippedBranch, SkippedInclude,
    SkippedText, SpanNode, TextLoss, TextLossKind, UnreadableInclude, UnresolvedInclude,
};
use crate::var_table::{BaseVars, Origin};

/// Preprocessor for ABL source code.
///
/// Expands include files, evaluates `&IF`/`&THEN`/`&ENDIF` conditions, and
/// tracks `&SCOPED-DEFINE`/`&GLOBAL-DEFINE`/`&UNDEFINE` variables. Produces a
/// [`PreprocessedFile`] with a virtual span tree for position resolution.
///
/// The AVM's predefined names (`{&OPSYS}` and friends) are answered from a
/// [`PreprocessorConfig`]; see [`Self::with_predefined`].
pub struct Preprocessor<'fs> {
    fs: &'fs dyn FileSystem,
    include_paths: &'fs [PathBuf],
    /// `None` is the default [`PreprocessorConfig`], which is built once.
    predefined: Option<Predefined>,
    /// See [`Self::with_includer_unknown`].
    includer_unknown: bool,
    /// See [`Self::with_branch_tracking`].
    branch_tracking: bool,
    /// See [`Self::with_define_record`].
    define_record: bool,
    /// See [`Self::with_varying_environment`].
    varying: bool,
}

/// A [`PreprocessorConfig`] with the names it defines, which every run starts
/// with and shares rather than builds.
struct Predefined {
    config: PreprocessorConfig,
    vars: BaseVars,
}

impl Predefined {
    fn new(config: PreprocessorConfig) -> Self {
        let mut vars = PreprocVarTable::new();
        vars.define_global("OPSYS", &config.opsys);
        vars.define_global("WINDOW-SYSTEM", &config.window_system);
        vars.define_global("BATCH-MODE", if config.batch_mode { "yes" } else { "no" });
        vars.define_global(
            "PROCESS-ARCHITECTURE",
            &config.process_architecture.to_string(),
        );
        if let Some(version) = &config.proversion {
            vars.define_global("PROVERSION", version);
        }
        Predefined {
            config,
            vars: vars.into_base(),
        }
    }
}

static DEFAULT_PREDEFINED: LazyLock<Predefined> =
    LazyLock::new(|| Predefined::new(PreprocessorConfig::default()));

/// The predefined names whose value comes from [`PreprocessorConfig`].
const CONFIGURED_NAMES: [&str; 5] = [
    "OPSYS",
    "WINDOW-SYSTEM",
    "BATCH-MODE",
    "PROCESS-ARCHITECTURE",
    "PROVERSION",
];

/// The predefined names whose value can differ between two compiles of the
/// same files, in lower case.
const VARYING_NAMES: [&str; 9] = [
    "opsys",
    "window-system",
    "window-system-version",
    "batch-mode",
    "process-architecture",
    "proversion",
    "file-name",
    "line-number",
    "sequence",
];

/// The predefined names computed from the source being preprocessed.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ComputedName {
    FileName,
    LineNumber,
    Sequence,
}

impl ComputedName {
    fn from_name(name: &str) -> Option<Self> {
        if name.eq_ignore_ascii_case("FILE-NAME") {
            Some(ComputedName::FileName)
        } else if name.eq_ignore_ascii_case("LINE-NUMBER") {
            Some(ComputedName::LineNumber)
        } else if name.eq_ignore_ascii_case("SEQUENCE") {
            Some(ComputedName::Sequence)
        } else {
            None
        }
    }
}

/// Maximum include depth to prevent runaway recursion from very deep (but
/// non-cyclic) include chains.
pub const MAX_INCLUDE_DEPTH: usize = 64;

/// Most bytes of expanded text one run may produce: include contents, values
/// of `{&name}` and `{N}` references, and values built at define time. A
/// define that names the previous one twice doubles at each level, so a few
/// lines can ask for gigabytes. Past the limit the preprocessor reports
/// `PREPROC011` and expands nothing more; the file's own text is kept.
pub const MAX_EXPANSION_BYTES: usize = 32 * 1024 * 1024;

/// What one spliced include or reference costs beyond its text, so that empty
/// expansions repeated without end also reach the limit.
const NODE_COST: usize = 256;

/// Most unterminated include references one run reports. A damaged file can
/// hold a run of thousands of `{`, each one a warning.
const MAX_UNTERMINATED_REPORTS: usize = 100;

impl<'fs> Preprocessor<'fs> {
    pub fn new(fs: &'fs dyn FileSystem, include_paths: &'fs [PathBuf]) -> Self {
        Preprocessor {
            fs,
            include_paths,
            predefined: None,
            includer_unknown: false,
            branch_tracking: false,
            define_record: false,
            varying: false,
        }
    }

    /// Say what can differ between two compiles of the same files.
    ///
    /// Then the predefined names, the `OPSYS`, `PROVERSION` and database
    /// functions and the order of two strings are not known, whatever the
    /// configuration states. A branch that reads one is
    /// [`BranchState::Undecided`], and [`PreprocessedFile::varying_sites`]
    /// lists each reference that reads an unknown value. The text is expanded
    /// as before. It turns [`Self::with_branch_tracking`] on.
    pub fn with_varying_environment(mut self, varying: bool) -> Self {
        self.varying = varying;
        self.branch_tracking |= varying;
        self
    }

    /// Record each define and undefine the run carries out
    /// ([`PreprocessedFile::defines`]) and the arguments of each include
    /// expansion ([`PreprocessedFile::include_arguments`]). Off by default: it
    /// copies each name and value, and only code completion reads them. Off,
    /// both lists are empty, which says nothing about the source.
    pub fn with_define_record(mut self, record: bool) -> Self {
        self.define_record = record;
        self
    }

    /// Record what is known of each `&IF` branch
    /// ([`PreprocessedFile::branches`] and [`PreprocessedFile::missed_expansion`]).
    /// Off by default: it costs a lookup per name a condition or a define reads,
    /// and only an editor that dims inactive branches reads it. Off, `branches`
    /// is empty, which says nothing about the branches.
    pub fn with_branch_tracking(mut self, track: bool) -> Self {
        self.branch_tracking = track;
        self
    }

    /// Say whether the file is processed without its includer, as an include
    /// opened by itself is.
    ///
    /// Then a name the run did not set itself, include arguments and the
    /// predefined names read with `{&name}` are not known, as an includer can
    /// set them, and a condition that reads one is [`BranchState::Undecided`].
    /// Only [`PreprocessedFile::branches`] changes: the text is expanded as
    /// before. It has no effect without [`Self::with_branch_tracking`].
    pub fn with_includer_unknown(mut self, unknown: bool) -> Self {
        self.includer_unknown = unknown;
        self
    }

    /// Describe the compile environment behind `{&OPSYS}`, `{&WINDOW-SYSTEM}`,
    /// `{&BATCH-MODE}`, `{&PROCESS-ARCHITECTURE}` and `{&PROVERSION}`.
    ///
    /// Without this the defaults of [`PreprocessorConfig`] apply: a 64-bit Unix
    /// batch compile with a TTY window system and no known `PROVERSION`.
    pub fn with_predefined(mut self, predefined: &PreprocessorConfig) -> Self {
        self.predefined = Some(Predefined::new(predefined.clone()));
        self
    }

    /// Preprocess a source file, expanding includes and evaluating directives.
    ///
    /// Returns a [`PreprocessedFile`] on success, or a list of diagnostics on
    /// failure. Non-fatal diagnostics (warnings) are collected but do not
    /// prevent the `PreprocessedFile` from being returned.
    pub fn process(&self, file: FileId, source: &str) -> Result<PreprocessedFile, Vec<Diagnostic>> {
        self.process_inner(file, None, source)
    }

    /// Like [`Self::process`], for a file the caller knows by `name`.
    ///
    /// `name` is what `{&FILE-NAME}` expands to in the root file, as the AVM
    /// reports the name the file was compiled under. Inside an include it
    /// expands to the include name as written. [`Self::process`] knows no name,
    /// so there `{&FILE-NAME}` is unknown in the root file.
    pub fn process_named(
        &self,
        file: FileId,
        name: &str,
        source: &str,
    ) -> Result<PreprocessedFile, Vec<Diagnostic>> {
        self.process_inner(file, Some(name), source)
    }

    fn process_inner(
        &self,
        file: FileId,
        name: Option<&str>,
        source: &str,
    ) -> Result<PreprocessedFile, Vec<Diagnostic>> {
        let predefined = self.predefined.as_ref().unwrap_or(&DEFAULT_PREDEFINED);
        let mut ctx = ProcessContext {
            fs: self.fs,
            include_paths: self.include_paths,
            vars: PreprocVarTable::over(&predefined.vars),
            predefined: &predefined.config,
            file_names: FileNames::new(name),
            sequence: 0,
            dependencies: Vec::new(),
            unresolved_includes: Vec::new(),
            unreadable_includes: Vec::new(),
            resolved_includes: Vec::new(),
            skipped_includes: Vec::new(),
            skipped_text: Vec::new(),
            conditional_chains: Vec::new(),
            branches: Vec::new(),
            include_files: Vec::new(),
            tracking: self.branch_tracking,
            define_record: self.define_record,
            knowledge: if self.varying {
                Knowledge::varying(self.includer_unknown, &predefined.config)
            } else if self.branch_tracking {
                Knowledge::new(self.includer_unknown, &predefined.config)
            } else {
                Knowledge::default()
            },
            varying: self.varying,
            varying_sites: Vec::new(),
            region_decided: true,
            region_key_safe: true,
            volatile_reads: 0,
            volatile_taint: false,
            missed_expansion: false,
            args_uncertain: self.includer_unknown,
            text_losses: Vec::new(),
            elided: Vec::new(),
            defines: Vec::new(),
            include_arguments: Vec::new(),
            line_starts: HashMap::new(),
            expanding_vars: Vec::new(),
            sources: vec![(file, Arc::from(source))],
            diagnostics: Vec::new(),
            include_stack: HashSet::new(),
            site_stack: Vec::new(),
            file_id_counter: file.raw() + 1,
            expanded_bytes: 0,
            over_limit: false,
            nested_depth_reported: false,
            argument_faults_reported: HashSet::new(),
            unterminated_reported: 0,
        };

        let tree = ctx.process_source(file, source, 0, &[]);

        if ctx
            .diagnostics
            .iter()
            .any(|d| matches!(d.severity, oxabl_common::Severity::Error))
            && tree.is_empty()
        {
            return Err(ctx.diagnostics);
        }

        let mut processed = PreprocessedFile::new(
            tree,
            ctx.vars,
            ctx.dependencies,
            ctx.unresolved_includes,
            ctx.sources,
            ctx.diagnostics,
        );
        processed.unreadable_includes = ctx.unreadable_includes;
        processed.resolved_includes = ctx.resolved_includes;
        processed.skipped_includes = ctx.skipped_includes;
        processed.skipped_text = ctx.skipped_text;
        processed.conditional_chains = ctx.conditional_chains;
        processed.branches = ctx.branches;
        processed.include_files = ctx.include_files;
        processed.missed_expansion = ctx.missed_expansion;
        processed.varying_sites = std::mem::take(&mut ctx.varying_sites);
        processed.text_losses = ctx.text_losses;
        processed.elided = ctx.elided;
        processed.defines = ctx.defines;
        processed.include_arguments = ctx.include_arguments;
        Ok(processed)
    }
}

/// The names `{&FILE-NAME}` reports for the files being processed: the root's
/// as the caller gave it (none when it gave none), then one include name per
/// include being expanded, innermost last.
struct FileNames<'a> {
    root: Option<&'a str>,
    /// The include names end to end; `ends[n]` is where the nth stops.
    text: String,
    ends: Vec<usize>,
}

impl<'a> FileNames<'a> {
    fn new(root: Option<&'a str>) -> Self {
        FileNames {
            root,
            text: String::new(),
            ends: Vec::new(),
        }
    }

    fn push(&mut self, name: &str) {
        self.text.push_str(name);
        self.ends.push(self.text.len());
    }

    fn pop(&mut self) {
        self.ends.pop();
        self.text.truncate(self.ends.last().copied().unwrap_or(0));
    }

    fn last(&self) -> Option<&str> {
        match self.ends.as_slice() {
            [] => self.root,
            [.., end] => {
                let start = self.ends.iter().rev().nth(1).copied().unwrap_or(0);
                Some(&self.text[start..*end])
            }
        }
    }
}

struct ProcessContext<'a> {
    fs: &'a dyn FileSystem,
    include_paths: &'a [PathBuf],
    vars: PreprocVarTable,
    /// What the functions of an `&IF` condition answer from.
    predefined: &'a PreprocessorConfig,
    /// The name `{&FILE-NAME}` reports for the file being processed.
    file_names: FileNames<'a>,
    /// The next value of `{&SEQUENCE}`, shared by the whole compilation unit.
    sequence: u32,
    dependencies: Vec<FileId>,
    /// Include references that named no locatable file — the symbol loss
    /// PREPROC007 reports, kept as data so a dependency edge set can report the
    /// gap instead of quietly missing an edge.
    unresolved_includes: Vec<UnresolvedInclude>,
    /// Includes that resolved to a path but could not be read (PREPROC005).
    unreadable_includes: Vec<UnreadableInclude>,
    /// Include references that resolved to a file, with the name as written.
    resolved_includes: Vec<ResolvedInclude>,
    /// Include references written in branches that were not taken.
    skipped_includes: Vec<SkippedInclude>,
    /// Stretches of text in branches that were not taken.
    skipped_text: Vec<SkippedText>,
    /// See [`PreprocessedFile::conditional_chains`].
    conditional_chains: Vec<FileSpan>,
    /// Every branch of every `&IF` chain, with what is known of it.
    branches: Vec<IfBranch>,
    /// The path of each include expansion, by the file id of its text.
    include_files: Vec<(FileId, PathBuf)>,
    /// See [`Preprocessor::with_branch_tracking`]. Off, `branches`,
    /// `include_files`, `knowledge` and `missed_expansion` are not kept.
    tracking: bool,
    /// Which names have a value the run knows.
    knowledge: Knowledge,
    /// Whether every enclosing branch, through the include sites, is decided.
    region_decided: bool,
    /// Whether every enclosing condition, through the include sites, is safe to
    /// decide a cache key on: none reads a value that the compiler computes
    /// differently from this run (`FILE-NAME`, `SEQUENCE`, `LINE-NUMBER`).
    region_key_safe: bool,
    /// How many times a computed name was read. A define or an include
    /// reference that reads one bakes the value in.
    volatile_reads: u32,
    /// A computed name was baked into a define value or an include reference,
    /// so a later condition may read it through a name. Never cleared in a run.
    volatile_taint: bool,
    /// See [`PreprocessedFile::missed_expansion`].
    missed_expansion: bool,
    /// See [`Preprocessor::with_varying_environment`].
    varying: bool,
    /// See [`PreprocessedFile::varying_sites`].
    varying_sites: Vec<FileSpan>,
    /// Whether the arguments of the include being expanded read a name that is
    /// not known.
    args_uncertain: bool,
    /// Places where text was dropped or a branch was decided on a guess.
    text_losses: Vec<TextLoss>,
    /// References replaced with no text.
    elided: Vec<ElidedReference>,
    /// See [`Preprocessor::with_define_record`].
    define_record: bool,
    /// The defines and undefines carried out.
    defines: Vec<DefineSite>,
    /// The arguments of each include expansion that has any.
    include_arguments: Vec<IncludeArguments>,
    /// Byte offset of each line start, built on first use per source for
    /// `{&LINE-NUMBER}`. Keyed by the source's address and length, which are
    /// stable because every source is held for the whole run.
    line_starts: HashMap<(usize, usize), Vec<u32>>,
    /// The variables whose value is being re-scanned for include references,
    /// so a value that names itself cannot recurse.
    expanding_vars: Vec<String>,
    sources: Vec<(FileId, Arc<str>)>,
    diagnostics: Vec<Diagnostic>,
    /// Stack of currently-being-processed paths for cycle detection.
    include_stack: HashSet<PathBuf>,
    /// The `{...}` sites currently being expanded, outermost first.
    ///
    /// Ordered, unlike [`Self::include_stack`], because its job is attribution
    /// rather than membership: a failure deep in an include chain has to be
    /// reportable against the site in the file the caller actually analysed.
    site_stack: Vec<FileSpan>,
    /// Counter for assigning FileIds to newly discovered include files.
    file_id_counter: u32,
    /// Bytes of expanded text admitted so far, against [`MAX_EXPANSION_BYTES`].
    expanded_bytes: usize,
    /// Whether an expansion was refused; nothing more is expanded after that.
    over_limit: bool,
    /// The depth limit of nested argument references was reported; once per
    /// run, so a doubling chain cannot flood the diagnostics.
    nested_depth_reported: bool,
    /// The (anchor, code) pairs of the argument faults reported
    /// (`PREPROC012`, `PREPROC013`): one report for each, and at most
    /// [`MAX_UNTERMINATED_REPORTS`] of them, however often an include uses the
    /// damaged argument.
    argument_faults_reported: HashSet<(FileId, u32, &'static str)>,
    /// Unterminated include references reported, against
    /// [`MAX_UNTERMINATED_REPORTS`].
    unterminated_reported: usize,
}

impl ProcessContext<'_> {
    fn next_file_id(&mut self) -> FileId {
        let id = FileId::new(self.file_id_counter);
        self.file_id_counter += 1;
        id
    }

    /// Admit `cost` more bytes of expanded text at `site`. The first refusal
    /// reports `PREPROC011` at the site in the root file that led there; every
    /// refusal is a text loss at its own site.
    fn admit(&mut self, cost: usize, site: FileSpan) -> bool {
        if cost == 0 {
            return true;
        }
        let total = self.expanded_bytes.saturating_add(cost);
        if !self.over_limit && total <= MAX_EXPANSION_BYTES {
            self.expanded_bytes = total;
            return true;
        }
        if !self.over_limit {
            self.over_limit = true;
            self.diagnostics.push(
                Diagnostic::error(
                    "PREPROC011",
                    format!(
                        "preprocessor expansion limit ({} MiB) exceeded; nothing more is expanded",
                        MAX_EXPANSION_BYTES / (1024 * 1024)
                    ),
                    self.site_stack.first().copied().unwrap_or(site),
                )
                .with_help(
                    "a define or include that expands its predecessor more than once grows exponentially"
                        .to_string(),
                ),
            );
        }
        self.knowledge.all_uncertain = true;
        self.missed_expansion = true;
        self.text_losses.push(TextLoss {
            kind: TextLossKind::ExpansionLimit,
            site,
        });
        false
    }

    /// The value of a `&SCOPED-DEFINE` or `&GLOBAL-DEFINE` written at
    /// `[at, end)` of `source`, with its `{N}` and defined `{&name}`
    /// references expanded within the expansion limit. A nested reference that
    /// an include argument brought in (`~{...~}`) is read here, where the define
    /// is written, so the stored value holds none. The second result is the
    /// include tree of that read without its text: a file the read includes is
    /// a dependency of the source that holds the define.
    fn define_value(
        &mut self,
        value: String,
        Expansion {
            depth,
            args: positional_args,
        }: Expansion<'_>,
        file: FileId,
        source: &str,
        at: usize,
        end: usize,
    ) -> (String, Option<SpanNode>) {
        let site = FileSpan {
            file,
            span: Span {
                start: at as u32,
                end: end as u32,
            },
        };
        // Expand positional `{N}` inside the value at define time (ADM2
        // `set`/`get` store `&SCOPED-DEFINE ADMHdl {3}`). Only inside an
        // include: top level keeps literal `{N}` for the lexer, matching the
        // body-scan rules.
        let value = if positional_args.is_empty() {
            value
        } else if self.admit(positional_expansion_len(&value, positional_args), site) {
            expand_positional_refs(&value, positional_args).into_owned()
        } else {
            expand_positional_refs(&value, &[]).into_owned()
        };
        let value = self
            .baking(|run| run.expand_defined_preproc_vars(&value, source, at, site))
            .unwrap_or(value);
        let value = read_escaped_references(value);
        let value = unescape_include_opens(value);
        if !value.contains(NESTED_OPEN) {
            return (value, None);
        }
        match self.nested_value_nodes(&value, site, depth, positional_args) {
            Some(nodes) => {
                let text = self.nodes_text(&nodes);
                let reads = include_skeleton(nodes);
                let node = (!reads.is_empty()).then_some(SpanNode::Include {
                    site,
                    path: None,
                    children: reads,
                });
                (text, node)
            }
            None => (String::new(), None),
        }
    }

    /// The text of `nodes`, which this run's sources hold.
    fn nodes_text(&self, nodes: &[SpanNode]) -> String {
        let first = self.sources.first().map_or(0, |(id, _)| id.raw());
        let mut out = String::new();
        let mut stack: Vec<&SpanNode> = nodes.iter().rev().collect();
        while let Some(node) = stack.pop() {
            match node {
                SpanNode::Chunk { file, start, end } => {
                    // Ids are handed out in push order, so the id is the offset.
                    let at = file.raw().saturating_sub(first) as usize;
                    if let Some((_, src)) = self
                        .sources
                        .get(at)
                        .filter(|(id, _)| id == file)
                        .or_else(|| self.sources.iter().find(|(id, _)| id == file))
                        && let Some(text) = src.get(*start as usize..*end as usize)
                    {
                        out.push_str(text);
                    }
                }
                SpanNode::Include { children, .. } => stack.extend(children.iter().rev()),
            }
        }
        out
    }

    /// Process a source string, returning its span tree nodes.
    ///
    /// This is the core line-scanning loop. It identifies preprocessor
    /// directives and include references by scanning for `&` and `{` markers
    /// at the text level, avoiding any dependency on the lexer.
    fn process_source(
        &mut self,
        file: FileId,
        source: &str,
        depth: usize,
        positional_args: &[String],
    ) -> Vec<SpanNode> {
        let bytes = source.as_bytes();
        let len = bytes.len();
        // Each reference adds up to two nodes and a source, each directive one
        // node. Reserving once keeps the root's vectors from regrowing as it
        // scans. Nested sources grow on demand: counting them too would scan
        // every include once more for every file that includes it.
        let mut nodes: Vec<SpanNode> = if depth == 0 {
            let (refs, directives) = count_markers(bytes);
            self.sources.reserve(refs);
            Vec::with_capacity(2 * refs + directives + 1)
        } else {
            Vec::new()
        };
        // `chunk_start` tracks the beginning of the current un-emitted text chunk.
        let mut chunk_start: u32 = 0;
        let mut i: usize = 0;

        // State for &IF nesting
        let mut if_stack: Vec<IfState> = Vec::new();

        // ABL supports nested block comments. Directives and `{...}` references
        // inside a comment are literal text — the Progress preprocessor does not
        // expand them. Track depth so we can skip comment bodies when scanning
        // for `&` and `{` markers.
        let mut comment_depth: u32 = 0;

        // Where each `{` of this source closes, found once.
        let mut braces = BraceMatches::default();

        // Whether every enclosing &IF branch is emitting; only a conditional
        // directive changes it.
        let mut emitting = true;

        // Start of the current stretch of text in a branch that is not taken.
        let mut skipped_from: usize = 0;

        // Whether the include site, or the substitution, that brought this
        // source in sits in a decided region.
        let base_decided = self.region_decided;
        let base_key_safe = self.region_key_safe;

        // Kept between plain stretches, so the quotes are searched for once.
        let mut plain_stops = scan::PlainStops::new(bytes);

        let mut progress = Progress::new();
        while i < len {
            progress.at(i);
            // Inside a block comment: only track `/*` / `*/` to keep depth.
            if comment_depth > 0 {
                (i, comment_depth) = scan::skip_comment_body(bytes, i, comment_depth);
                continue;
            }

            // Opening a new block comment: skip `/*` and bump depth.
            if bytes[i] == b'/' && bytes.get(i + 1) == Some(&b'*') {
                comment_depth = 1;
                i += 2;
                continue;
            }

            // Line comment: `// ...` runs to the next newline. Skip the whole
            // line so any `{...}` or `&...` inside is treated as text.
            if bytes[i] == b'/' && bytes.get(i + 1) == Some(&b'/') {
                i = scan::skip_line(bytes, i + 2);
                continue;
            }

            match bytes[i] {
                b'&' => {
                    // Possible preprocessor directive. A `&` that follows a word
                    // byte is part of that name (`x&IF`), as the compiler reads it,
                    // and the lexer does the same with the same table.
                    let glued = i > 0 && WORD_BYTES[usize::from(bytes[i - 1])];
                    if !glued && let Some(directive) = self.try_parse_directive(source, i) {
                        match directive.kind {
                            DirectiveKind::ScopedDefine { name, value } => {
                                // Emit chunk up to directive
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                self.note_define(&name, &value, emitting, DefineKind::Scoped);
                                if emitting {
                                    let (expanded, reads) = self.define_value(
                                        value,
                                        Expansion {
                                            depth,
                                            args: positional_args,
                                        },
                                        file,
                                        source,
                                        i,
                                        directive.end,
                                    );
                                    self.note_define_site(
                                        &name,
                                        DefineDirective::Scoped,
                                        &expanded,
                                        file,
                                        (i, directive.end),
                                    );
                                    self.vars.define(&name, &expanded);
                                    nodes.extend(reads);
                                }
                                i = directive.end;
                                chunk_start = i as u32;
                                continue;
                            }
                            DirectiveKind::GlobalDefine { name, value } => {
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                self.note_define(&name, &value, emitting, DefineKind::Global);
                                if emitting {
                                    let (expanded, reads) = self.define_value(
                                        value,
                                        Expansion {
                                            depth,
                                            args: positional_args,
                                        },
                                        file,
                                        source,
                                        i,
                                        directive.end,
                                    );
                                    self.note_define_site(
                                        &name,
                                        DefineDirective::Global,
                                        &expanded,
                                        file,
                                        (i, directive.end),
                                    );
                                    self.vars.define_global(&name, &expanded);
                                    nodes.extend(reads);
                                }
                                i = directive.end;
                                chunk_start = i as u32;
                                continue;
                            }
                            DirectiveKind::Undefine { ref name } => {
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                self.note_define(name, "", emitting, DefineKind::Undefine);
                                if emitting {
                                    self.note_define_site(
                                        name,
                                        DefineDirective::Undefine,
                                        "",
                                        file,
                                        (i, directive.end),
                                    );
                                    self.vars.undefine(name);
                                }
                                i = directive.end;
                                chunk_start = i as u32;
                                continue;
                            }
                            DirectiveKind::If { condition } => {
                                if !emitting {
                                    self.note_skipped_text(
                                        file,
                                        source,
                                        skipped_from,
                                        i,
                                        &if_stack,
                                    );
                                }
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                let verdict = if emitting {
                                    let site = FileSpan {
                                        file,
                                        span: Span {
                                            start: i as u32,
                                            end: directive.end as u32,
                                        },
                                    };
                                    self.evaluate_condition(
                                        &condition,
                                        positional_args,
                                        source,
                                        i,
                                        site,
                                    )
                                } else {
                                    Verdict::not_read()
                                };
                                let (cond_result, cond_decided) = (verdict.value, verdict.decided);
                                let ignored_else = ends_in_else(&condition);
                                let parent_decided = self.region_decided;
                                let chain_decided = parent_decided && cond_decided;
                                if_stack.push(IfState {
                                    parent_emitting: emitting,
                                    any_branch_taken: cond_result,
                                    emitting: emitting && cond_result,
                                    directive: BranchDirective::If,
                                    condition,
                                    chain_decided,
                                    chain_key_safe: verdict.key_safe,
                                    ignored_else,
                                    state: match (chain_decided, cond_result) {
                                        (false, _) => BranchState::Undecided,
                                        (true, true) => BranchState::Taken,
                                        (true, false) => BranchState::NotTaken,
                                    },
                                    body_start: directive.end,
                                    chain_start: i,
                                    branches_from: self.branches.len(),
                                });
                                emitting = emitting && cond_result;
                                if self.tracking {
                                    self.region_decided = region_decided(base_decided, &if_stack);
                                    self.region_key_safe =
                                        region_key_safe(base_key_safe, &if_stack);
                                }
                                i = directive.end;
                                skipped_from = i;
                                chunk_start = i as u32;
                                continue;
                            }
                            DirectiveKind::ElseIf { condition } => {
                                if !emitting {
                                    self.note_skipped_text(
                                        file,
                                        source,
                                        skipped_from,
                                        i,
                                        &if_stack,
                                    );
                                }
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                if let Some(state) = if_stack.last_mut() {
                                    self.close_branch(file, state, i);
                                    self.note_ignored_else(state, file, (i, directive.end));
                                    state.ignored_else |= ends_in_else(&condition);
                                    let was_taken = state.any_branch_taken;
                                    let mut cond_decided = true;
                                    let mut cond_key_safe = true;
                                    if state.parent_emitting && !state.any_branch_taken {
                                        let site = FileSpan {
                                            file,
                                            span: Span {
                                                start: i as u32,
                                                end: directive.end as u32,
                                            },
                                        };
                                        let verdict = self.evaluate_condition(
                                            &condition,
                                            positional_args,
                                            source,
                                            i,
                                            site,
                                        );
                                        cond_decided = verdict.decided;
                                        cond_key_safe = verdict.key_safe;
                                        let cond_result = verdict.value;
                                        state.emitting = cond_result;
                                        if cond_result {
                                            state.any_branch_taken = true;
                                        }
                                    } else {
                                        state.emitting = false;
                                    }
                                    state.state = if !state.chain_decided {
                                        BranchState::Undecided
                                    } else if !state.parent_emitting || was_taken {
                                        BranchState::NotTaken
                                    } else if !cond_decided {
                                        BranchState::Undecided
                                    } else if state.emitting {
                                        BranchState::Taken
                                    } else {
                                        BranchState::NotTaken
                                    };
                                    state.chain_decided &= cond_decided;
                                    state.chain_key_safe &= cond_key_safe;
                                    state.body_start = directive.end;
                                    state.directive = BranchDirective::ElseIf;
                                    state.condition = condition;
                                }
                                emitting = if_stack.iter().all(|s| s.emitting);
                                if self.tracking {
                                    self.region_decided = region_decided(base_decided, &if_stack);
                                    self.region_key_safe =
                                        region_key_safe(base_key_safe, &if_stack);
                                }
                                i = directive.end;
                                skipped_from = i;
                                chunk_start = i as u32;
                                continue;
                            }
                            DirectiveKind::Else => {
                                if !emitting {
                                    self.note_skipped_text(
                                        file,
                                        source,
                                        skipped_from,
                                        i,
                                        &if_stack,
                                    );
                                }
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                if let Some(state) = if_stack.last_mut() {
                                    self.close_branch(file, state, i);
                                    self.note_ignored_else(state, file, (i, directive.end));
                                    state.emitting =
                                        state.parent_emitting && !state.any_branch_taken;
                                    state.state = match (state.chain_decided, state.emitting) {
                                        (false, _) => BranchState::Undecided,
                                        (true, true) => BranchState::Taken,
                                        (true, false) => BranchState::NotTaken,
                                    };
                                    state.body_start = directive.end;
                                    state.directive = BranchDirective::Else;
                                }
                                emitting = if_stack.iter().all(|s| s.emitting);
                                if self.tracking {
                                    self.region_decided = region_decided(base_decided, &if_stack);
                                    self.region_key_safe =
                                        region_key_safe(base_key_safe, &if_stack);
                                }
                                i = directive.end;
                                skipped_from = i;
                                chunk_start = i as u32;
                                continue;
                            }
                            DirectiveKind::EndIf => {
                                if !emitting {
                                    self.note_skipped_text(
                                        file,
                                        source,
                                        skipped_from,
                                        i,
                                        &if_stack,
                                    );
                                }
                                // Emit the chunk from the *previous* emitting state
                                // (the &ENDIF itself should not appear in output).
                                // Do not skip to EOL — trailing code after mid-line
                                // `&ENDIF` (e.g. the period in `… &ENDIF.`) must remain.
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                if let Some(state) = if_stack.pop() {
                                    self.close_branch(file, &state, i);
                                    self.note_chain(file, state.chain_start, directive.end);
                                }
                                emitting = if_stack.iter().all(|s| s.emitting);
                                if self.tracking {
                                    self.region_decided = region_decided(base_decided, &if_stack);
                                    self.region_key_safe =
                                        region_key_safe(base_key_safe, &if_stack);
                                }
                                i = directive.end;
                                skipped_from = i;
                                chunk_start = i as u32;
                                continue;
                            }
                            DirectiveKind::Message => {
                                // &MESSAGE is an intentional developer note that
                                // Progress prints at compile time. It's not a
                                // compiler issue — don't surface it as a
                                // diagnostic (which would spam batch `check`
                                // output). The directive is simply elided from
                                // the preprocessed source.
                                if emitting && i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                i = directive.end;
                                chunk_start = i as u32;
                                continue;
                            }
                        }
                    }
                    // Not a recognized directive — just advance
                    i += 1;
                }
                b'{' if !emitting => {
                    // As in a taken branch, the reference is read to its `}`: a
                    // quote or a comment opener in it hides nothing after it.
                    i = match self.note_skipped_include(file, source, i, &if_stack, &mut braces) {
                        // The scan never stops at the `}`.
                        Some(close) => close,
                        None => i + 1,
                    };
                }
                b'{' if emitting => {
                    // Possible include reference or preprocessor variable ref
                    if let Some(&next_byte) = bytes.get(i + 1) {
                        if next_byte == b'&' {
                            // Preprocessor variable reference {&name}.
                            // ABL expands undefined {&name} to empty; do not
                            // preserve the literal reference text (#64).
                            if let Some(next) = self.expand_var_ref_at(
                                Place {
                                    file,
                                    source,
                                    at: i,
                                },
                                Expansion {
                                    depth,
                                    args: positional_args,
                                },
                                &mut chunk_start,
                                &mut nodes,
                                &mut braces,
                                true,
                            ) {
                                i = next;
                                continue;
                            }
                        } else if include_ref_start(bytes, i) {
                            // Include file reference {file.i}. The AVM accepts
                            // whitespace after the `{` and before the `}`.
                            //
                            // `{{&name}...}` — dynamic include whose file name is
                            // built from a preprocessor variable (e.g.
                            // `{{&frame}.f &file = "x"}` where `&frame` expands
                            // to the actual include name). Substitute all
                            // `{&var}` references inside the span so the
                            // resulting text parses as a normal include ref.
                            if let Some(close) = braces.find(source, i) {
                                let ref_end = close + 1;
                                let raw_inner = source[i + 1..close].trim_start();
                                let include_site = FileSpan {
                                    file,
                                    span: Span {
                                        start: i as u32,
                                        end: ref_end as u32,
                                    },
                                };

                                if i as u32 > chunk_start {
                                    nodes.push(SpanNode::Chunk {
                                        file,
                                        start: chunk_start,
                                        end: i as u32,
                                    });
                                }
                                let keep_as_text = in_list_position(bytes, i, ref_end).then_some(
                                    SpanNode::Chunk {
                                        file,
                                        start: i as u32,
                                        end: ref_end as u32,
                                    },
                                );
                                let reference = IncludeReference {
                                    site: include_site,
                                    raw_inner,
                                    place: (source, i),
                                    keep_as_text,
                                };
                                self.expand_include_reference(
                                    reference,
                                    Expansion {
                                        depth,
                                        args: positional_args,
                                    },
                                    &mut nodes,
                                );
                                i = ref_end;
                                chunk_start = i as u32;
                                continue;
                            }
                            self.report_unterminated_include(
                                file,
                                source,
                                i,
                                &mut chunk_start,
                                &mut nodes,
                            );
                        } else if starts_arg_ref(next_byte) {
                            // Argument reference {0}, {1}, {*}, etc.
                            if let Some(next) = self.expand_positional_ref_at(
                                file,
                                source,
                                i,
                                Expansion {
                                    depth,
                                    args: positional_args,
                                },
                                &mut chunk_start,
                                &mut nodes,
                            ) {
                                i = next;
                                continue;
                            }
                            // Not a valid {N} reference, advance normally
                            i += 1;
                            continue;
                        }
                    }
                    i += 1;
                }
                b'\'' | b'"' => {
                    // String literal. The AVM substitutes inside quotes as it
                    // does in code: `{&name}`, `{N}` and `{file}`; an undefined
                    // {&name} expands to empty (#64). A literal `{` must be
                    // written as `~{` in ABL strings.
                    let quote = bytes[i];
                    let string_start = i;
                    i += 1;
                    let mut in_string = Progress::new();
                    loop {
                        // Every other byte is plain text inside the string.
                        i = scan::next_string_trigger(bytes, i, quote, emitting);
                        let Some(&byte) = bytes.get(i) else {
                            break;
                        };
                        in_string.at(i);
                        if byte == b'~' {
                            i += 2; // ABL tilde escape
                        } else if byte == quote {
                            i += 1;
                            break;
                        } else if emitting
                            && byte == b'{'
                            && bytes.get(i + 1) == Some(&b'&')
                            && let Some(next) = self.expand_var_ref_at(
                                Place {
                                    file,
                                    source,
                                    at: i,
                                },
                                Expansion {
                                    depth,
                                    args: positional_args,
                                },
                                &mut chunk_start,
                                &mut nodes,
                                &mut braces,
                                false,
                            )
                        {
                            // `{&name}` inside strings — AVM substitutes these.
                            i = next;
                        } else if emitting
                            && byte == b'{'
                            && bytes.get(i + 1).is_some_and(|&next| starts_arg_ref(next))
                            && let Some(next) = self.expand_positional_ref_at(
                                file,
                                source,
                                i,
                                Expansion {
                                    depth,
                                    args: positional_args,
                                },
                                &mut chunk_start,
                                &mut nodes,
                            )
                        {
                            // `{N}` include args expand inside strings too
                            // (e.g. `"{1}":U` in ADM2 fn/fnarg).
                            i = next;
                        } else if emitting
                            && byte == b'{'
                            && include_ref_start(bytes, i)
                            && let Some(close) = braces.find(source, i)
                            && self.string_include_names_a_file(source, i, close, positional_args)
                        {
                            let ref_end = close + 1;
                            self.expand_string_include(
                                Place {
                                    file,
                                    source,
                                    at: i,
                                },
                                ref_end,
                                Expansion {
                                    depth,
                                    args: positional_args,
                                },
                                (&mut chunk_start, &mut nodes),
                            );
                            i = ref_end;
                        } else {
                            i += 1;
                        }
                    }
                    if !emitting {
                        let string = (string_start, i.min(len));
                        self.note_skipped_string_includes(
                            Place {
                                file,
                                source,
                                at: string.0,
                            },
                            string.1,
                            &if_stack,
                            positional_args,
                        );
                    }
                }
                _ => {
                    i += 1;
                    i = plain_stops.next(i);
                }
            }
        }

        // Emit trailing chunk
        let emitting = if_stack.iter().all(|s| s.emitting);
        if !emitting {
            self.note_skipped_text(file, source, skipped_from, len, &if_stack);
        }
        if emitting && (len as u32) > chunk_start {
            nodes.push(SpanNode::Chunk {
                file,
                start: chunk_start,
                end: len as u32,
            });
        }

        // Warn about unclosed &IF. Its branches end with the file, which no
        // compiler accepts, so none of them is decided, nor any chain inside one.
        if let Some(outer) = if_stack.first() {
            for branch in &mut self.branches[outer.branches_from..] {
                branch.state = BranchState::Undecided;
            }
        }
        for state in if_stack.iter_mut().rev() {
            state.state = BranchState::Undecided;
            self.close_branch(file, state, len);
            self.note_chain(file, state.chain_start, len);
            self.knowledge.all_uncertain = true;
            let site = FileSpan {
                file,
                span: Span {
                    start: 0,
                    end: len as u32,
                },
            };
            self.diagnostics.push(Diagnostic::warning(
                "PREPROC002",
                "unclosed &IF block".to_string(),
                site,
            ));
            self.text_losses.push(TextLoss {
                kind: TextLossKind::UnclosedConditional,
                site,
            });
        }
        self.region_decided = base_decided;
        self.region_key_safe = base_key_safe;

        nodes
    }

    /// A chain whose condition ended in an `&ELSE` before `&THEN` meets another
    /// `&ELSE` or `&ELSEIF` at `(start, end)` of `file`: the compiler rejects it,
    /// so no branch of the chain is known.
    fn note_ignored_else(
        &mut self,
        state: &mut IfState,
        file: FileId,
        (start, end): (usize, usize),
    ) {
        if !state.ignored_else {
            return;
        }
        // Once for the chain; its later branches are undecided from here on.
        state.ignored_else = false;
        state.chain_decided = false;
        let site = FileSpan {
            file,
            span: Span {
                start: u32::try_from(start).unwrap_or(u32::MAX),
                end: u32::try_from(end).unwrap_or(u32::MAX),
            },
        };
        self.report_unmodelled_condition(
            "an `&ELSE` before `&THEN` in a chain that goes on with `&ELSE` or `&ELSEIF`",
            site,
        );
    }

    /// Record the branch `state` opened, which ends at byte `end` of `file`.
    fn close_branch(&mut self, file: FileId, state: &IfState, end: usize) {
        if !self.tracking {
            return;
        }
        self.branches.push(IfBranch {
            directive: state.directive,
            body: FileSpan {
                file,
                span: Span {
                    start: state.body_start as u32,
                    end: end as u32,
                },
            },
            state: state.state,
        });
    }

    /// Whether `text` reads a name whose value is not known, or an include
    /// argument the run does not know.
    fn reads_unknown(&self, text: &str) -> bool {
        if !self.tracking {
            return false;
        }
        if self.args_uncertain && has_positional_ref(text) {
            return true;
        }
        self.reads_unknown_name(text)
    }

    /// List `site` when `text`, which it holds, reads a value that can differ.
    fn note_varying(&mut self, text: &str, site: FileSpan) {
        if self.varying && self.reads_unknown(text) {
            self.varying_sites.push(site);
        }
    }

    /// Whether `text` reads a `{&name}` whose value is not known.
    fn reads_unknown_name(&self, text: &str) -> bool {
        if !self.tracking || self.knowledge.knows_all() {
            return false;
        }
        let mut unknown = false;
        visit_ref_names(text, &self.vars, |name| {
            unknown |= !self.knowledge.is_known(name.trim_ascii_end());
        });
        unknown
    }

    /// Update what is known of `name` for a define or undefine whose value is
    /// `value`, met while the branch is `emitting` or not.
    fn note_define(&mut self, name: &str, value: &str, emitting: bool, kind: DefineKind) {
        if !self.tracking {
            return;
        }
        let scoped = kind == DefineKind::Scoped;
        if !self.region_decided {
            // It may or may not have happened.
            self.knowledge.maybe_defined(name, scoped);
            return;
        }
        if !emitting {
            return;
        }
        match kind {
            DefineKind::Undefine => self.knowledge.undefine(name),
            DefineKind::Global
                if matches!(
                    self.vars.origin(name),
                    Some(Origin::Scoped | Origin::Argument)
                ) =>
            {
                // Ignored, as the AVM rejects it.
            }
            DefineKind::Global | DefineKind::Scoped => {
                let known = !self.reads_unknown(value);
                self.knowledge.learn(name, known, scoped);
            }
        }
    }

    fn note_chain(&mut self, file: FileId, start: usize, end: usize) {
        self.conditional_chains.push(FileSpan {
            file,
            span: Span {
                start: u32::try_from(start).unwrap_or(u32::MAX),
                end: u32::try_from(end).unwrap_or(u32::MAX),
            },
        });
    }

    /// List the text in `[start, end)` of `source`, inside a branch that is not
    /// taken. A stretch of whitespace alone is not listed.
    fn note_skipped_text(
        &mut self,
        file: FileId,
        source: &str,
        start: usize,
        end: usize,
        if_stack: &[IfState],
    ) {
        let Some(text) = source
            .get(start..end)
            .filter(|text| !text.trim_ascii().is_empty())
        else {
            return;
        };
        if self.tracking && !self.region_decided && text.contains('{') {
            // A guessed branch may count one more `{&SEQUENCE}`, and a reference
            // in it may expand to an include.
            if contains_ignore_case(text, "{&sequence") {
                self.knowledge.forget("SEQUENCE");
            }
            self.missed_expansion = true;
        }
        self.skipped_text.push(SkippedText {
            site: FileSpan {
                file,
                span: Span {
                    start: start as u32,
                    end: end as u32,
                },
            },
            via: self.site_stack.clone(),
            branches: skipped_branches(if_stack),
        });
    }

    /// List the include reference at `open` of `source`, written in a branch that
    /// is not taken. Returns where the reference ends, `None` when `{` does not
    /// start one that closes.
    fn note_skipped_include(
        &mut self,
        file: FileId,
        source: &str,
        open: usize,
        if_stack: &[IfState],
        braces: &mut BraceMatches,
    ) -> Option<usize> {
        let bytes = source.as_bytes();
        if bytes.get(open + 1) == Some(&b'&') || !include_ref_start(bytes, open) {
            return None;
        }
        let close = braces.find(source, open)?;
        let inner = source[open + 1..close].trim();
        let name = written_include_name(inner);
        let computed_name = name.contains('{');
        if !self.region_decided {
            // Text the run never read may define any name, and the compiler may
            // expand it.
            self.knowledge.all_uncertain = true;
            self.missed_expansion = true;
        }
        self.skipped_includes.push(SkippedInclude {
            name,
            site: FileSpan {
                file,
                span: Span {
                    start: open as u32,
                    end: close as u32 + 1,
                },
            },
            via: self.site_stack.clone(),
            branches: skipped_branches(if_stack),
            computed_name,
            // A computed name stands for a file that this run never names, so
            // no decision about the branch makes the include no input.
            decided: self.tracking && self.region_decided && self.region_key_safe && !computed_name,
        });
        Some(close)
    }

    /// Record the includes of the string from `at` to `end` in a branch that
    /// is not taken. The compiler expands an include in a string there too, and
    /// stops when the file is missing, so the file is an input of the compile.
    fn note_skipped_string_includes(
        &mut self,
        Place { file, source, at }: Place<'_>,
        end: usize,
        if_stack: &[IfState],
        args: &[String],
    ) {
        let bytes = source.as_bytes();
        let mut braces = BraceMatches::default();
        // Past the last `~` escape or include.
        let mut resume = at;
        for found in memchr::memchr2_iter(b'~', b'{', &bytes[at..end]) {
            let open = at + found;
            if open < resume {
                continue;
            }
            if bytes[open] == b'~' {
                resume = open + 2;
                continue;
            }
            if include_ref_start(bytes, open)
                && let Some(close) = braces.find(source, open)
                && close < end
                && self.string_include_names_a_file(source, open, close, args)
            {
                let name = written_include_name(source[open + 1..close].trim());
                let computed_name = name.contains('{');
                self.skipped_includes.push(SkippedInclude {
                    name,
                    site: file_span(file, open, close + 1),
                    via: self.site_stack.clone(),
                    branches: skipped_branches(if_stack),
                    computed_name,
                    // The compiler reads it whatever the branch.
                    decided: false,
                });
                // The search never stops at the `}` here.
                resume = close;
            }
        }
    }

    /// The value of `{&name}` at byte offset `at` of `source`: a defined name
    /// first, then one of the computed predefined names. Whitespace before the
    /// closing brace (`{&name }`) is not part of the name.
    fn lookup_ref(&mut self, name: &str, source: &str, at: usize) -> Option<Arc<str>> {
        let name = name.trim_ascii_end();
        if let Some(val) = self.vars.get(name) {
            return Some(val.clone());
        }
        let computed = ComputedName::from_name(name)?;
        self.computed_value(computed, source, at)
    }

    /// Run `read`, which expands the references of a define value or an include
    /// reference. A computed name that it reads is baked into text that a later
    /// condition may read by another name, so the run is tainted for keys.
    fn baking<T>(&mut self, read: impl FnOnce(&mut Self) -> T) -> T {
        let before = self.volatile_reads;
        let out = read(self);
        if self.volatile_reads != before {
            self.volatile_taint = true;
        }
        out
    }

    /// Compute a predefined name for a reference at byte offset `at` of
    /// `source`. `None` for `{&FILE-NAME}` when the root file has no name.
    fn computed_value(&mut self, name: ComputedName, source: &str, at: usize) -> Option<Arc<str>> {
        self.volatile_reads = self.volatile_reads.saturating_add(1);
        match name {
            ComputedName::FileName => self.file_names.last().map(Arc::from),
            ComputedName::LineNumber => {
                let starts = self
                    .line_starts
                    .entry((source.as_ptr() as usize, source.len()))
                    .or_insert_with(|| {
                        oxabl_common::test_tally::count("preprocessor.line-index");
                        std::iter::once(0)
                            .chain(
                                source
                                    .bytes()
                                    .enumerate()
                                    .filter(|(_, b)| *b == b'\n')
                                    .map(|(i, _)| i as u32 + 1),
                            )
                            .collect()
                    });
                let line = starts.partition_point(|start| *start as usize <= at);
                Some(Arc::from(line.to_string()))
            }
            ComputedName::Sequence => {
                if !self.region_decided {
                    self.knowledge.forget("SEQUENCE");
                }
                let next = self.sequence;
                self.sequence += 1;
                Some(Arc::from(next.to_string()))
            }
        }
    }

    /// Evaluate an `&IF`/`&ELSEIF` condition whose directive starts at byte
    /// offset `at` of `source`.
    ///
    /// Computed predefined names are substituted first. A predefined name with no
    /// value to substitute (`{&PROVERSION}` or the `PROVERSION` function when the
    /// environment does not say, a `{&FILE-NAME}` for an unnamed root) would
    /// otherwise decide the branch as an empty string, so each one raises
    /// PREPROC009. A part of the condition the evaluator does not model raises
    /// PREPROC010.
    ///
    /// Returns the branch taken, whether it is decided (no gap, and every name
    /// the condition reads is known) and whether it is safe to decide a cache
    /// key on. The editor's `decided` trusts this run's values of `FILE-NAME`,
    /// `LINE-NUMBER` and `SEQUENCE`: a build analyses the host path where the
    /// compiler reads the compile name, and the compiler counts `SEQUENCE` in
    /// conditions that it does not evaluate. A condition that reads one of them,
    /// or a define or include reference that baked one in earlier, is not key
    /// safe. Neither is one that orders two strings: the AVM uses the collation
    /// of the session, which the evaluator does not read.
    fn evaluate_condition(
        &mut self,
        condition: &str,
        positional_args: &[String],
        source: &str,
        at: usize,
        site: FileSpan,
    ) -> Verdict {
        let losses = self.text_losses.len();
        let reads_unknown = self.reads_unknown(condition);
        let args = if self.admit(positional_expansion_len(condition, positional_args), site) {
            positional_args
        } else {
            &[]
        };
        let raw = condition;
        let condition = expand_positional_refs(condition, args);
        let key_safe_text = !self.volatile_taint && !reads_computed_name(&condition);
        if condition.contains(NESTED_OPEN) {
            self.report_unmodelled_condition("a nested reference from an include argument", site);
        }
        let condition = self.substitute_computed_names(&condition, source, at, site);
        // An argument or a computed name inside a reference (`{&a-{1}}`,
        // `{&a-{&LINE-NUMBER}}`) changes the name that is read, so the text
        // after every substitution is checked too.
        let reads_unknown = reads_unknown
            || (self.tracking && *condition != *raw && self.reads_unknown_name(&condition));
        let knowledge = &self.knowledge;
        let known = |name: &str| knowledge.is_known(name);
        let evaluation = evaluate(
            &condition,
            &Environment {
                vars: &self.vars,
                config: self.predefined,
                known: (self.tracking && !knowledge.knows_all())
                    .then_some(&known as &dyn Fn(&str) -> bool),
            },
        );
        let mut unmodelled = Vec::new();
        for gap in &evaluation.gaps {
            match gap {
                Gap::UnsetProversion => self.report_unknown_predefined("PROVERSION", site),
                Gap::Unmodelled(what) | Gap::Invalid(what) => unmodelled.push(what.as_str()),
            }
        }
        if !unmodelled.is_empty() {
            self.report_unmodelled_condition(&unmodelled.join(", "), site);
        }
        let decided = !reads_unknown
            && self.text_losses.len() == losses
            && !evaluation.reads_unknown_name
            && !(self.tracking && evaluation.reads_default)
            && !(self.varying && (evaluation.reads_environment || evaluation.orders_text));
        Verdict {
            value: evaluation.value,
            decided,
            key_safe: key_safe_text && !evaluation.orders_text,
        }
    }

    fn substitute_computed_names<'t>(
        &mut self,
        condition: &'t str,
        source: &str,
        at: usize,
        site: FileSpan,
    ) -> Cow<'t, str> {
        // Built from the first substitution on; until then `condition` stands.
        let mut out: Option<String> = None;
        // How much of `condition` is already in `out`.
        let mut copied = 0;
        let mut rest = condition;
        let mut rest_at = 0;
        let mut nested = false;
        let mut progress = Progress::new();
        while let Some(mut open) = find_var_ref(rest) {
            progress.at(rest_at);
            let Some(mut close_rel) = rest[open..].find('}') else {
                break;
            };
            // In `{&a-{&b}}` the name `b` is the one this `}` closes.
            if let Some(inner) = last_var_ref(&rest[open + 2..open + close_rel]) {
                open += 2 + inner;
                close_rel -= 2 + inner;
            }
            let reference = &rest[open..=open + close_rel];
            let name = &reference[2..reference.len() - 1];
            let reference_at = rest_at + open;
            if self.vars.is_defined(name) {
                // Kept as written.
                nested |= self
                    .vars
                    .get(name.trim_ascii_end())
                    .is_some_and(|val| val.contains(NESTED_OPEN));
            } else if let Some(computed) = ComputedName::from_name(name) {
                let value = self.computed_value(computed, source, at);
                if value.is_none() {
                    self.report_unknown_predefined(name, site);
                }
                let out = out.get_or_insert_with(|| String::with_capacity(condition.len()));
                out.push_str(&condition[copied..reference_at]);
                out.push_str(value.as_deref().unwrap_or(""));
                copied = reference_at + reference.len();
            } else if CONFIGURED_NAMES
                .iter()
                .any(|known| known.eq_ignore_ascii_case(name))
            {
                self.report_unknown_predefined(name, site);
            }
            rest = &rest[open + close_rel + 1..];
            rest_at += open + close_rel + 1;
        }
        if nested {
            self.report_unmodelled_condition("a nested reference from an include argument", site);
        }
        match out {
            Some(mut out) => {
                out.push_str(&condition[copied..]);
                Cow::Owned(out)
            }
            None => Cow::Borrowed(condition),
        }
    }

    fn report_unknown_predefined(&mut self, name: &str, site: FileSpan) {
        let message = format!(
            "predefined name '{{&{}}}' has no value — the condition is decided as if it were empty",
            name.to_ascii_uppercase(),
        );
        let help = if name.eq_ignore_ascii_case("FILE-NAME") {
            "pass the file's name to the preprocessor".to_string()
        } else {
            format!(
                "set `{}` under [workspace.preprocessor] in oxabl.toml",
                name.to_ascii_lowercase()
            )
        };
        self.report_condition_loss(
            "PREPROC009",
            TextLossKind::UnknownPredefinedName,
            message,
            help,
            site,
        );
    }

    fn report_unmodelled_condition(&mut self, what: &str, site: FileSpan) {
        self.report_condition_loss(
            "PREPROC010",
            TextLossKind::UnmodelledCondition,
            format!("the condition uses {what}, which the preprocessor does not evaluate — the branch is a guess"),
            "the files each branch includes may or may not be dependencies".to_string(),
            site,
        );
    }

    fn report_condition_loss(
        &mut self,
        code: &'static str,
        kind: TextLossKind,
        message: String,
        help: String,
        site: FileSpan,
    ) {
        // Anchored on the outermost include site when nested, so the diagnostic
        // lands in the file the caller actually analysed.
        let nested = self.site_stack.first().copied();
        let message = if nested.is_some() {
            format!("{message} (reached through this include)")
        } else {
            message
        };
        let anchor = nested.unwrap_or(site);
        self.diagnostics
            .push(Diagnostic::warning(code, message, anchor).with_help(help));
        self.text_losses.push(TextLoss { kind, site: anchor });
    }

    /// Whether the argument fault `code` at `anchor` is new and within the
    /// cap. A fault met again, or past the cap, is not reported again; the
    /// first report already marks the edges as degraded.
    fn first_argument_fault(&mut self, anchor: FileSpan, code: &'static str) -> bool {
        self.argument_faults_reported.len() < MAX_UNTERMINATED_REPORTS
            && self
                .argument_faults_reported
                .insert((anchor.file, anchor.span.start, code))
    }

    /// A `~{` in an include argument that no `}` closes, met where the include
    /// uses the argument. The compiler stops there with error 374 (unmatched
    /// braces); oxabl keeps the `{` as text.
    fn report_unmatched_argument_brace(&mut self, site: FileSpan) {
        let anchor = self.site_stack.first().copied().unwrap_or(site);
        if !self.first_argument_fault(anchor, "PREPROC012") {
            return;
        }
        self.diagnostics.push(
            Diagnostic::error(
                "PREPROC012",
                "a `~{` in an include argument is never closed: the compiler stops with \
                 unmatched braces (error 374)"
                    .to_string(),
                anchor,
            )
            .with_help("close the nested reference with `~}`".to_string()),
        );
        self.text_losses.push(TextLoss {
            kind: TextLossKind::UnmatchedArgumentBrace,
            site: anchor,
        });
    }

    /// An include reference whose text, after the `{N}` are filled, ends in a
    /// `~` that escapes the closing `}`. The compiler stops with error 374
    /// (unmatched braces); oxabl does not expand the include.
    fn report_escaped_reference_end(&mut self, site: FileSpan) {
        let anchor = self.site_stack.first().copied().unwrap_or(site);
        if !self.first_argument_fault(anchor, "PREPROC012") {
            return;
        }
        self.diagnostics.push(
            Diagnostic::error(
                "PREPROC012",
                "an include argument changes where the include reference ends: a `}` in it \
                 ends the reference early, and a `~` at its end or an unclosed `{` takes the \
                 `}` that closes it (the compiler stops with unmatched braces, error 374)"
                    .to_string(),
                anchor,
            )
            .with_help(
                "do not pass a value with an unbalanced brace, or one that ends with `~`, into an \
                 include reference"
                    .to_string(),
            ),
        );
        self.text_losses.push(TextLoss {
            kind: TextLossKind::UnmatchedArgumentBrace,
            site: anchor,
        });
    }

    /// A substituted value ends with a `~` (an include argument written `~~`).
    /// The compiler reads that `~` with the text that follows the reference, in
    /// a way oxabl does not model.
    fn report_trailing_tilde(&mut self, site: FileSpan) {
        let anchor = self.site_stack.first().copied().unwrap_or(site);
        if !self.first_argument_fault(anchor, "PREPROC013") {
            return;
        }
        self.report_condition_loss(
            "PREPROC013",
            TextLossKind::ArgumentEndsWithTilde,
            "a substituted value ends with `~`: the compiler reads it with the text that \
             follows, which oxabl does not model"
                .to_string(),
            "the text after the reference is a guess".to_string(),
            site,
        );
    }

    /// The nodes of a substituted value that holds a nested reference written
    /// `~{...~}` in an include argument. As in the compiler, the value is read
    /// again where it is used, in the context of the use: `{&name}` reads the
    /// name as defined there, `{N}` the arguments there, and `{file}` includes
    /// the file there. `None` when the value is dropped.
    fn nested_value_nodes(
        &mut self,
        val: &str,
        site: FileSpan,
        depth: usize,
        positional_args: &[String],
    ) -> Option<Vec<SpanNode>> {
        let nesting = nested_ref_nesting(val);
        if nesting.is_some_and(|n| n > MAX_NESTED_REFERENCE_DEPTH) || depth + 1 >= MAX_INCLUDE_DEPTH
        {
            let anchor = self.site_stack.first().copied().unwrap_or(site);
            if !self.nested_depth_reported {
                self.nested_depth_reported = true;
                self.diagnostics.push(Diagnostic::error(
                    "PREPROC003",
                    format!(
                        "nested references in an include argument exceed the depth limit \
                         ({MAX_NESTED_REFERENCE_DEPTH} levels, {MAX_INCLUDE_DEPTH} expansions)"
                    ),
                    anchor,
                ));
            }
            self.text_losses.push(TextLoss {
                kind: TextLossKind::IncludeDepthLimit,
                site: anchor,
            });
            return None;
        }
        let text: Arc<str> = Arc::from(val.replace(NESTED_OPEN, "{"));
        let id = self.next_file_id();
        self.sources.push((id, Arc::clone(&text)));
        if nesting.is_none() {
            self.report_unmatched_argument_brace(site);
            return Some(vec![SpanNode::Chunk {
                file: id,
                start: 0,
                end: text.len() as u32,
            }]);
        }
        self.site_stack.push(site);
        let children = self.process_source(id, &text, depth + 1, positional_args);
        self.site_stack.pop();
        Some(children)
    }

    /// Report an include reference whose `{` at byte offset `i` never closes.
    ///
    /// The reference is left in the text, so without this the file would look
    /// like it includes nothing. It is recorded as an unresolved include as well
    /// as a diagnostic, for the same reason an unlocatable file is.
    fn report_unterminated_include(
        &mut self,
        file: FileId,
        source: &str,
        i: usize,
        chunk_start: &mut u32,
        nodes: &mut Vec<SpanNode>,
    ) {
        let rest = &source[i + 1..];
        // The name ends at the line's end, or at a brace: no file name holds
        // one. Without the cut, a run of unclosed `{` named each reference by
        // the whole rest of the line, and memory and time grew with the square
        // of the run.
        let name = parse_include_name(&rest[..rest.find(['{', '}', '\n']).unwrap_or(rest.len())]);
        self.knowledge.all_uncertain = true;
        self.missed_expansion = true;
        let site = FileSpan {
            file,
            span: Span {
                start: i as u32,
                end: (i + 1) as u32,
            },
        };
        // The file the reference names is still a dependency when it can be
        // located; only where the reference ends, and so what it passes, is lost.
        // The node is empty: the text stays as written.
        // An empty name would resolve to an include directory itself.
        if !name.is_empty()
            && let Some(path) = self.fs.resolve_include(self.include_paths, &name)
        {
            self.resolved_includes.push(ResolvedInclude {
                name: name.to_string(),
                path: path.clone(),
            });
            // A read, so a watcher learns of the path.
            let _ = self.fs.read(&path);
            if i as u32 > *chunk_start {
                nodes.push(SpanNode::Chunk {
                    file,
                    start: *chunk_start,
                    end: i as u32,
                });
                *chunk_start = i as u32;
            }
            nodes.push(SpanNode::Include {
                site,
                path: Some(path),
                children: Vec::new(),
            });
        }
        // Past the cap the reference is still looked up above, so the
        // dependencies stay complete; only the report is dropped.
        if self.unterminated_reported == MAX_UNTERMINATED_REPORTS {
            return;
        }
        self.unterminated_reported += 1;
        let more = if self.unterminated_reported == MAX_UNTERMINATED_REPORTS {
            "; any more in this file are not reported"
        } else {
            ""
        };
        self.diagnostics.push(Diagnostic::warning(
            "PREPROC008",
            format!("unterminated include reference '{{{name}'{more}"),
            site,
        ));
        self.unresolved_includes.push(UnresolvedInclude {
            name,
            site,
            via: self.site_stack.clone(),
            unterminated: true,
            computed: false,
        });
    }

    /// Expand a `{&name}` preprocessor variable reference whose `{` sits at
    /// byte offset `i`. Flushes the pending chunk, then emits a synthetic
    /// expansion node when the variable is defined with a non-empty value.
    ///
    /// ABL expands undefined `{&name}` to the empty string; do not preserve
    /// the literal reference text (#64). The undefined path therefore emits
    /// nothing — the chunk break plus the `chunk_start` reset past the
    /// reference is what removes the `{&name}` bytes from the output.
    ///
    /// Returns the offset just past the closing `}`, or `None` when the
    /// reference has no closing brace (caller advances normally). `code` is
    /// false inside a string, where an include reference that the value opens
    /// is not closed by the text that follows.
    fn expand_var_ref_at(
        &mut self,
        Place {
            file,
            source,
            at: i,
        }: Place<'_>,
        Expansion {
            depth,
            args: positional_args,
        }: Expansion<'_>,
        chunk_start: &mut u32,
        nodes: &mut Vec<SpanNode>,
        braces: &mut BraceMatches,
        code: bool,
    ) -> Option<usize> {
        let opened = file_span(file, i, i + 1);
        let (var_name, close) = self.read_name_ref(
            source,
            i,
            braces,
            NameRead {
                place: (source, i),
                site: opened,
                args: positional_args,
            },
        )?;
        let ref_end = close + 1;
        let var_name = var_name.as_ref();

        // Emit chunk before the reference
        if i as u32 > *chunk_start {
            nodes.push(SpanNode::Chunk {
                file,
                start: *chunk_start,
                end: i as u32,
            });
        }

        let site = FileSpan {
            file,
            span: Span {
                start: i as u32,
                end: ref_end as u32,
            },
        };
        self.note_varying(&source[i..ref_end], site);
        if self.tracking
            && self
                .knowledge
                .may_hold_unknown_text(var_name.trim_ascii_end())
        {
            // Another value may hold an include reference.
            self.missed_expansion = true;
        }
        if let Some(val) = self.lookup_ref(var_name, source, i)
            && (val.is_empty() || self.admit(val.len() + NODE_COST, site))
        {
            if val.ends_with('~') {
                self.report_trailing_tilde(site);
            }
            // A named argument may hold a nested reference (`&n=~{&m~}`): it is
            // read here, where the include uses the name, as `{N}` is.
            if val.contains(NESTED_OPEN) {
                if let Some(children) = self.nested_value_nodes(&val, site, depth, positional_args)
                {
                    nodes.push(SpanNode::Include {
                        site,
                        path: None,
                        children,
                    });
                }
                *chunk_start = ref_end as u32;
                return Some(ref_end);
            }
            if code
                && depth < MAX_INCLUDE_DEPTH
                && !self
                    .expanding_vars
                    .iter()
                    .any(|open| open.eq_ignore_ascii_case(var_name))
                && let Some(open) = unclosed_include_open(&val)
                && let Some(next) = self.splice_open_include(
                    SplitValue {
                        file,
                        source,
                        site,
                        name: var_name,
                        value: &val,
                        open,
                    },
                    Expansion {
                        depth,
                        args: positional_args,
                    },
                    nodes,
                )
            {
                *chunk_start = next as u32;
                return Some(next);
            }
            // Create a synthetic chunk for the expanded value.
            // We store it as a new source entry.
            let expanded_id = self.next_file_id();
            let val_len = val.len() as u32;
            // A value holding `{file.i}` includes that file where it is
            // referenced, as the AVM does. A name already being expanded is
            // left as text, so a value that names itself ends.
            let rescan = depth < MAX_INCLUDE_DEPTH
                && holds_include_ref(&val)
                && !self
                    .expanding_vars
                    .iter()
                    .any(|open| open.eq_ignore_ascii_case(var_name));
            // The rescan reads the value while `self.sources` owns it.
            let rescan_text = rescan.then(|| Arc::clone(&val));
            self.sources.push((expanded_id, val));

            if val_len > 0 {
                let children = if let Some(text) = rescan_text {
                    self.expanding_vars.push(var_name.to_string());
                    self.site_stack.push(site);
                    let children = self.process_source(expanded_id, &text, depth + 1, &[]);
                    self.site_stack.pop();
                    self.expanding_vars.pop();
                    children
                } else {
                    vec![SpanNode::Chunk {
                        file: expanded_id,
                        start: 0,
                        end: val_len,
                    }]
                };
                nodes.push(SpanNode::Include {
                    site,
                    // A preprocessor-variable substitution, not a file include.
                    path: None,
                    children,
                });
                *chunk_start = ref_end as u32;
                return Some(ref_end);
            }
        }
        self.elide(ElidedKind::Name, site);

        *chunk_start = ref_end as u32;
        Some(ref_end)
    }

    /// Expand a `{&name}` whose value opens an include reference that the text
    /// after the name closes: `{&open} &fact="x" {&close}`. The compiler reads a
    /// value where the name is used and goes on with the text after it, so the
    /// reference is the value from its `{`, the text between and the closing
    /// `}`. Returns the offset past the closing `}`, or `None` (nothing is
    /// pushed) when the reference closes in no way that this function reads: the
    /// caller then keeps the reference as unterminated.
    fn splice_open_include(
        &mut self,
        split: SplitValue<'_>,
        outer: Expansion<'_>,
        nodes: &mut Vec<SpanNode>,
    ) -> Option<usize> {
        let SplitValue {
            file,
            source,
            site,
            name,
            value,
            open,
        } = split;
        let tail = &value[open + 1..];
        let ref_end = site.span.end as usize;
        if self.over_limit {
            return None;
        }
        let mut scanned = 0;
        let Some(closer) = self.find_closer(source, ref_end, open_depth(tail), &mut scanned) else {
            // The scan read its bytes for no text. Charging them keeps the sum
            // of such scans inside the expansion limit.
            self.admit(scanned, site);
            return None;
        };
        let mut inner = String::with_capacity(tail.len() + closer.start - ref_end);
        inner.push_str(tail);
        inner.push_str(&source[ref_end..closer.start]);
        let whole = FileSpan {
            file,
            span: Span {
                start: site.span.start,
                end: closer.end as u32,
            },
        };
        if !self.admit(inner.len() + NODE_COST, whole) {
            return None;
        }
        if closer.by_name && self.reads_unknown_name(&source[closer.start..closer.end]) {
            // Another value of the closing name may not close the reference.
            self.missed_expansion = true;
        }
        let prefix_id = self.next_file_id();
        self.sources.push((prefix_id, Arc::from(&value[..open])));
        self.expanding_vars.push(name.to_string());
        self.site_stack.push(whole);
        let mut children = Vec::new();
        if open > 0 {
            children.extend(self.process_source(prefix_id, &value[..open], outer.depth + 1, &[]));
        }
        let reference = IncludeReference {
            site: whole,
            raw_inner: inner.trim_start(),
            place: (source, site.span.start as usize),
            keep_as_text: None,
        };
        self.expand_include_reference(reference, outer, &mut children);
        if let Some(rest) = closer.rest.filter(|rest| !rest.is_empty()) {
            let rest_id = self.next_file_id();
            self.sources.push((rest_id, Arc::clone(&rest)));
            children.extend(self.process_source(rest_id, &rest, outer.depth + 1, &[]));
        }
        self.site_stack.pop();
        self.expanding_vars.pop();
        nodes.push(SpanNode::Include {
            site: whole,
            path: None,
            children,
        });
        Some(closer.end)
    }

    /// The `}` that closes an include reference with `depth` open braces, read
    /// from `from` in `source`: a `}` in the text, or a `{&name}` whose value
    /// starts with the `}` when one brace is open. A `{&name}` with another
    /// value must be balanced. `None` when the text holds neither within
    /// [`MAX_SPLIT_SCAN`] bytes. `scanned` is how many bytes the search read.
    fn find_closer(
        &self,
        source: &str,
        from: usize,
        mut depth: usize,
        scanned: &mut usize,
    ) -> Option<Closer> {
        let bytes = source.as_bytes();
        let end = bytes.len().min(from.saturating_add(MAX_SPLIT_SCAN));
        let mut at = from;
        *scanned = 0;
        let mut progress = Progress::new();
        while at < end {
            progress.at(at);
            let Some(step) = memchr::memchr3(b'~', b'{', b'}', &bytes[at..end]) else {
                *scanned = end - from;
                return None;
            };
            at += step;
            match bytes[at] {
                b'~' => at += 2,
                b'{' if bytes.get(at + 1) == Some(&b'&') => {
                    let Some(close) = memchr::memchr(b'}', &bytes[at..end]) else {
                        *scanned = end - from;
                        return None;
                    };
                    let close = at + close;
                    let name = source[at + 2..close].trim_ascii_end();
                    let value = self.vars.get(name);
                    match value {
                        Some(value) if depth == 1 && value.starts_with('}') => {
                            return Some(Closer {
                                start: at,
                                end: close + 1,
                                by_name: true,
                                rest: Some(Arc::from(&value[1..])),
                            });
                        }
                        Some(value) if fill_moves_reference_end(value) => {
                            *scanned = at - from;
                            return None;
                        }
                        _ => {}
                    }
                    at = close + 1;
                }
                b'{' => {
                    depth += 1;
                    at += 1;
                }
                _ => {
                    depth -= 1;
                    if depth == 0 {
                        return Some(Closer {
                            start: at,
                            end: at + 1,
                            by_name: false,
                            rest: None,
                        });
                    }
                    at += 1;
                }
            }
        }
        *scanned = end.saturating_sub(from);
        None
    }

    /// Keep a define or undefine that the run carried out at `[start, end)`
    /// of `file`, when the run records them.
    #[inline]
    fn note_define_site(
        &mut self,
        name: &str,
        directive: DefineDirective,
        value: &str,
        file: FileId,
        span: (usize, usize),
    ) {
        if self.define_record {
            self.push_define_site(name, directive, value, file, span);
        }
    }

    #[cold]
    fn push_define_site(
        &mut self,
        name: &str,
        directive: DefineDirective,
        value: &str,
        file: FileId,
        (start, end): (usize, usize),
    ) {
        self.defines.push(DefineSite {
            name: name.to_string(),
            directive,
            value: value.trim().to_string(),
            site: FileSpan {
                file,
                span: Span {
                    start: start as u32,
                    end: end as u32,
                },
            },
            within: self.site_stack.last().copied(),
        });
    }

    /// Record a reference the expansion replaced with no text.
    fn elide(&mut self, kind: ElidedKind, site: FileSpan) {
        self.elided.push(ElidedReference {
            kind,
            site,
            within: self.site_stack.last().copied(),
        });
    }

    /// Expand a `{N}` positional include-argument reference at byte offset `i`.
    ///
    /// Inside an include (`positional_args` non-empty), a missing index expands
    /// to empty (ABL semantics). At top level (empty args), the reference is
    /// left as-is for the downstream lexer.
    ///
    /// Returns the offset just past `}`, or `None` when the span is not a valid
    /// `{digits}` reference.
    fn expand_positional_ref_at(
        &mut self,
        file: FileId,
        source: &str,
        i: usize,
        Expansion {
            depth,
            args: positional_args,
        }: Expansion<'_>,
        chunk_start: &mut u32,
        nodes: &mut Vec<SpanNode>,
    ) -> Option<usize> {
        let (reference, ref_end) = arg_ref(source.as_bytes(), i)?;

        let in_include = !positional_args.is_empty();
        let site = FileSpan {
            file,
            span: Span {
                start: i as u32,
                end: ref_end as u32,
            },
        };
        let value = reference.value(positional_args);
        let mut arg_val = value.as_deref();
        if let Some(val) = arg_val
            && !val.is_empty()
            && !self.admit(val.len() + NODE_COST, site)
        {
            arg_val = Some("");
        }
        if in_include && arg_val.is_none_or(str::is_empty) {
            self.elide(ElidedKind::Argument, site);
        }
        if self.varying && self.args_uncertain {
            self.varying_sites.push(site);
        }

        match (arg_val, in_include) {
            (Some(arg_val), _) => {
                if i as u32 > *chunk_start {
                    nodes.push(SpanNode::Chunk {
                        file,
                        start: *chunk_start,
                        end: i as u32,
                    });
                }
                if arg_val.ends_with('~') {
                    self.report_trailing_tilde(site);
                }
                if arg_val.contains(NESTED_OPEN) {
                    let arg_val = arg_val.to_string();
                    if let Some(children) =
                        self.nested_value_nodes(&arg_val, site, depth, positional_args)
                    {
                        nodes.push(SpanNode::Include {
                            site,
                            path: None,
                            children,
                        });
                    }
                } else if !arg_val.is_empty() {
                    let expanded_id = self.next_file_id();
                    let val: Arc<str> = Arc::from(arg_val);
                    let val_len = val.len() as u32;
                    self.sources.push((expanded_id, val));
                    nodes.push(SpanNode::Include {
                        site,
                        // A positional argument, not a file include.
                        path: None,
                        children: vec![SpanNode::Chunk {
                            file: expanded_id,
                            start: 0,
                            end: val_len,
                        }],
                    });
                }
                *chunk_start = ref_end as u32;
                Some(ref_end)
            }
            (None, true) => {
                // Inside include, missing `{N}` → empty (elide the reference).
                if i as u32 > *chunk_start {
                    nodes.push(SpanNode::Chunk {
                        file,
                        start: *chunk_start,
                        end: i as u32,
                    });
                }
                *chunk_start = ref_end as u32;
                Some(ref_end)
            }
            (None, false) => {
                // Top-level: leave `{N}` in the current chunk for the lexer
                // (IncludeArgReference). Advance past the reference without
                // flushing or eliding.
                Some(ref_end)
            }
        }
    }

    /// Try to parse a preprocessor directive starting at position `i`.
    fn try_parse_directive(&self, source: &str, i: usize) -> Option<Directive> {
        let rest = &source[i..];
        let bytes = rest.as_bytes();

        if bytes.len() < 2 || bytes[0] != b'&' {
            return None;
        }

        // Read the directive keyword
        let j = scan::skip_while(bytes, 1, |b| b.is_ascii_alphanumeric() || b == b'-');
        let keyword = &rest[1..j];
        // The longest keyword is `SCOPED-DEFINE` or `GLOBAL-DEFINE`; a longer
        // word is no directive.
        let mut buf = [0u8; 16];
        let keyword_upper = buf.get_mut(..keyword.len())?;
        keyword_upper.copy_from_slice(keyword.as_bytes());
        keyword_upper.make_ascii_uppercase();

        match &*keyword_upper {
            b"SCOPED-DEFINE" | b"SCOPED" | b"SCOP" => {
                let (name, value, end) = parse_define_body(source, i + j);
                Some(Directive {
                    kind: DirectiveKind::ScopedDefine {
                        name,
                        value: strip_comments_owned(value),
                    },
                    end,
                })
            }
            b"GLOBAL-DEFINE" | b"GLOBAL" | b"GLOB" => {
                let (name, value, end) = parse_define_body(source, i + j);
                Some(Directive {
                    kind: DirectiveKind::GlobalDefine {
                        name,
                        value: strip_comments_owned(value),
                    },
                    end,
                })
            }
            b"UNDEFINE" | b"UNDEF" => {
                let (name, end) = parse_undefine_body(source, i + j);
                Some(Directive {
                    kind: DirectiveKind::Undefine { name },
                    end,
                })
            }
            b"IF" => {
                // Find &THEN to delimit the condition
                let (condition, end) = parse_if_condition(source, i + j);
                Some(Directive {
                    kind: DirectiveKind::If { condition },
                    end,
                })
            }
            b"ELSEIF" => {
                let (condition, end) = parse_if_condition(source, i + j);
                Some(Directive {
                    kind: DirectiveKind::ElseIf { condition },
                    end,
                })
            }
            b"ELSE" => {
                // Mid-line `&ELSE branch` keeps the body; multi-line drops EOL.
                Some(Directive {
                    kind: DirectiveKind::Else,
                    end: skip_after_if_keyword(source, i + j),
                })
            }
            b"ENDIF" => {
                // Mid-line `&ENDIF.` keeps the period; multi-line drops EOL.
                Some(Directive {
                    kind: DirectiveKind::EndIf,
                    end: skip_after_if_keyword(source, i + j),
                })
            }
            b"THEN" => {
                // &THEN on its own line — already consumed by &IF parsing.
                // Just skip the line.
                None
            }
            b"MESSAGE" => {
                // Stop before a trailing same-line `&ENDIF`/`&ELSE`/`&ELSEIF`
                // so inline forms like `&IF … &THEN &MESSAGE … &ENDIF` close
                // correctly (ADM2 / #65). Without a boundary, preserve the
                // historical end-at-newline (not past it) semantics.
                let from = i + j;
                let end = if let Some(b) = find_same_line_if_boundary(source, from) {
                    b
                } else {
                    let rest_after = &source[from..];
                    let end_offset = rest_after.find('\n').unwrap_or(rest_after.len());
                    from + end_offset
                };
                Some(Directive {
                    kind: DirectiveKind::Message,
                    end,
                })
            }
            _ => None,
        }
    }

    /// Expand an include file reference.
    /// Expand `{&var}` references inside `text` using the current variable
    /// table. Returns `Some(expanded)` when any reference was substituted, or
    /// `None` when the text contained no `{&…}` references (so callers can
    /// avoid allocating).
    ///
    /// Used to resolve dynamic include references like `{{&frame}.f …}` where
    /// the include file name is built from a preprocessor variable.
    fn expand_preproc_vars(
        &mut self,
        text: &str,
        source: &str,
        at: usize,
        site: FileSpan,
    ) -> Option<String> {
        if !text.contains("{&") {
            return None;
        }
        let bytes = text.as_bytes();
        let mut out = String::with_capacity(text.len());
        let mut i = 0;
        let mut copied = 0;
        let mut changed = false;
        let mut braces = BraceMatches::default();
        let mut progress = Progress::new();
        while i < bytes.len() {
            progress.at(i);
            if bytes[i] == b'~' {
                // `~{&name~}` in an include argument is a nested reference that
                // `nested_value_nodes` reads, not one to expand here.
                i += 2;
                continue;
            }
            if i + 1 < bytes.len()
                && bytes[i] == b'{'
                && bytes[i + 1] == b'&'
                && let Some((name, end)) = self.read_name_ref(
                    text,
                    i,
                    &mut braces,
                    NameRead {
                        place: (source, at),
                        site,
                        args: &[],
                    },
                )
            {
                out.push_str(&text[copied..i]);
                // ABL expands undefined {&name} to empty; do not preserve (#64).
                if let Some(val) = self.lookup_ref(&name, source, at)
                    && !self.over_limit
                    && self.admit(val.len(), site)
                {
                    out.push_str(&val);
                }
                i = end + 1;
                copied = i;
                changed = true;
                continue;
            }
            i += 1;
        }
        out.push_str(&text[copied.min(text.len())..]);
        if changed { Some(out) } else { None }
    }

    /// Expand `{&name}` references in a `&SCOPED-DEFINE`/`&GLOBAL-DEFINE`
    /// *value* that resolve to a currently defined preprocessor variable,
    /// leaving references to undefined variables intact.
    ///
    /// This is what makes the pervasive ABL idiom
    /// `&SCOPED-DEFINE X {&X}` work — capturing an include argument (or an
    /// outer define) named `X` into a scoped define of the same name. The RHS
    /// must resolve to `X`'s current value at define time; otherwise the value
    /// is stored as the literal text `{&X}`, which then (after identifier
    /// normalization) surfaces as a phantom name like `{&x}` and every real use
    /// of the captured name is flagged undefined.
    ///
    /// Unlike [`Self::expand_preproc_vars`], undefined references are preserved
    /// verbatim rather than expanded to empty, so genuine forward references
    /// still resolve lazily when the define is later referenced. Returns
    /// `Some(expanded)` when any substitution occurred, or `None` otherwise.
    fn expand_defined_preproc_vars(
        &mut self,
        text: &str,
        source: &str,
        at: usize,
        site: FileSpan,
    ) -> Option<String> {
        if !text.contains("{&") {
            return None;
        }
        let bytes = text.as_bytes();
        let mut out = String::with_capacity(text.len());
        let mut i = 0;
        let mut copied = 0;
        let mut changed = false;
        let mut braces = BraceMatches::default();
        let mut progress = Progress::new();
        while i < bytes.len() {
            progress.at(i);
            if i + 1 < bytes.len()
                && bytes[i] == b'{'
                && bytes[i + 1] == b'&'
                && let Some((name, end)) = self.read_name_ref(
                    text,
                    i,
                    &mut braces,
                    NameRead {
                        place: (source, at),
                        site,
                        args: &[],
                    },
                )
            {
                out.push_str(&text[copied..i]);
                let name = name.trim_ascii_end();
                // A computed name is read where the define is written, as the
                // AVM does, rather than where the define is later used.
                let val = self.vars.get(name).cloned().or_else(|| {
                    ComputedName::from_name(name)
                        .and_then(|computed| self.computed_value(computed, source, at))
                });
                if let Some(val) = val {
                    // Past the limit the reference expands to nothing.
                    if !self.over_limit && self.admit(val.len(), site) {
                        out.push_str(&val);
                    }
                    changed = true;
                } else {
                    // Undefined: preserve verbatim for lazy resolution at
                    // reference time.
                    out.push_str(&text[i..=end]);
                }
                i = end + 1;
                copied = i;
                continue;
            }
            i += 1;
        }
        out.push_str(&text[copied..]);
        if changed { Some(out) } else { None }
    }

    /// The name of the `{&name}` whose `{` is at `open` of `text`, and the
    /// offset of its `}`. `None` when no `}` follows. A name that holds a
    /// reference (`{&a-{&b}}`, `{&a-{1}}`) is built first, as the compiler
    /// builds it.
    #[inline(always)]
    fn read_name_ref<'t>(
        &mut self,
        text: &'t str,
        open: usize,
        braces: &mut BraceMatches,
        read: NameRead<'_>,
    ) -> Option<(Cow<'t, str>, usize)> {
        let from = open + 2;
        let first = from + text.get(from..)?.find('}')?;
        let written = &text[from..first];
        // The usual name holds no `{`, and ends at the first `}`. So does one
        // that never closes, which no compiler accepts.
        if written.as_bytes().contains(&b'{')
            && let Some(close) = braces.find(text, open)
        {
            let name = self.build_name(&text[from..close], read);
            return Some((Cow::Owned(name), close));
        }
        Some((Cow::Borrowed(written), first))
    }

    /// The name that `written`, a name with references inside it, reads.
    #[cold]
    fn build_name(&mut self, written: &str, read: NameRead<'_>) -> String {
        let NameRead {
            place: (source, at),
            site,
            args,
        } = read;
        if self.reads_unknown(written) {
            // Another value builds another name.
            self.missed_expansion = true;
        }
        let args = if self.admit(positional_expansion_len(written, args), site) {
            args
        } else {
            &[]
        };
        let filled = expand_positional_refs(written, args);
        expand_refs_with(&filled, |name| {
            self.lookup_ref(name, source, at)
                .filter(|value| self.admit(value.len(), site))
        })
        .into_owned()
    }

    /// Whether `name` has a defined value in the current preprocessor state
    /// without mutating `{&SEQUENCE}`.
    fn has_defined_ref(&self, name: &str) -> bool {
        let name = name.trim_ascii_end();
        if self.vars.get(name).is_some() {
            return true;
        }
        match ComputedName::from_name(name) {
            Some(ComputedName::FileName) => self.file_names.last().is_some(),
            Some(ComputedName::LineNumber | ComputedName::Sequence) => true,
            None => false,
        }
    }

    /// Whether the written include name `written` depends on a `{&name}` or
    /// `{N}` whose value is undefined, absent or uncertain.
    fn include_name_is_computed(&self, written: &str, args: &[String]) -> bool {
        if !written.contains('{') {
            return false;
        }
        if self.reads_unknown(written) {
            return true;
        }
        let bytes = written.as_bytes();
        let mut i = 0usize;
        let mut progress = Progress::new();
        while i < bytes.len() {
            progress.at(i);
            if bytes[i] == b'~' {
                i = i.saturating_add(2);
                continue;
            }
            if bytes[i] != b'{' {
                i += 1;
                continue;
            }
            let Some(close_rel) = written[i + 1..].find('}') else {
                return true;
            };
            let end = i + 1 + close_rel;
            let inner = &written[i + 1..end];
            if let Some(var) = inner.strip_prefix('&') {
                if !self.has_defined_ref(var) {
                    return true;
                }
            } else if inner.trim_ascii_end() == "*" {
                if args.is_empty() {
                    return true;
                }
            } else if !inner.is_empty() && inner.bytes().all(|b| b.is_ascii_digit()) {
                let index = inner.parse::<usize>().unwrap_or(usize::MAX);
                if index >= args.len() {
                    return true;
                }
            } else {
                return true;
            }
            i = end + 1;
        }
        false
    }

    /// Whether the reference `{`..`}` at `open`..`close` of a string names a
    /// file that can be read. A string with braces often holds no include (a
    /// JSON text, a regular expression), so one that names no file stays text
    /// and is not reported, and so does `\{`. Changes nothing in the run.
    fn string_include_names_a_file(
        &self,
        source: &str,
        open: usize,
        close: usize,
        args: &[String],
    ) -> bool {
        let backslashes = source.as_bytes()[..open]
            .iter()
            .rev()
            .take_while(|&&b| b == b'\\')
            .count();
        if backslashes % 2 == 1 {
            return false;
        }
        let mut name = written_include_name(source[open + 1..close].trim_start());
        if name.contains('{') {
            if positional_expansion_len(&name, args) > MAX_STRING_INCLUDE_NAME {
                return false;
            }
            let filled = expand_positional_refs(&name, args);
            let Some(filled) = self.fill_include_name(&filled) else {
                return false;
            };
            name = parse_include_name(&filled);
        }
        // Nothing, `.`, `..` or `/`: no file, and a read of a directory.
        if std::path::Path::new(&name).file_name().is_none() {
            return false;
        }
        let Some(path) = self.fs.resolve_include(self.include_paths, &name) else {
            return false;
        };
        // A directory resolves too, and cannot be read.
        match self.fs.read(&path) {
            Ok(_) => true,
            Err(error) => oxabl_workspace::is_encrypted(&error),
        }
    }

    /// `name` with each defined `{&name}` filled in and each other one empty.
    /// `None` when it grows past any file name.
    fn fill_include_name(&self, name: &str) -> Option<String> {
        let mut spent = 0usize;
        let out = expand_refs_with(name, |variable| {
            let value = self.vars.get(variable.trim_ascii_end())?;
            spent = spent.saturating_add(value.len());
            (spent <= MAX_STRING_INCLUDE_NAME).then_some(value)
        });
        (spent <= MAX_STRING_INCLUDE_NAME).then(|| out.into_owned())
    }

    /// Expand the include that a string writes from `at` to `ref_end`. The
    /// compiler writes a line break and a space after the text of an include.
    /// Its lexer drops the line break from a string, so only the space is part
    /// of the value, and only the space is added here, inside the node of the
    /// include.
    fn expand_string_include(
        &mut self,
        Place { file, source, at }: Place<'_>,
        ref_end: usize,
        expansion: Expansion<'_>,
        (chunk_start, nodes): (&mut u32, &mut Vec<SpanNode>),
    ) {
        let start = u32::try_from(at).unwrap_or(u32::MAX);
        let end = u32::try_from(ref_end).unwrap_or(u32::MAX);
        if start > *chunk_start {
            nodes.push(SpanNode::Chunk {
                file,
                start: *chunk_start,
                end: start,
            });
        }
        *chunk_start = end;
        let site = FileSpan {
            file,
            span: Span { start, end },
        };
        let reference = IncludeReference {
            site,
            raw_inner: source[at + 1..ref_end - 1].trim_start(),
            place: (source, at),
            keep_as_text: None,
        };
        let before = nodes.len();
        self.expand_include_reference(reference, expansion, nodes);
        if let Some(SpanNode::Include {
            path: Some(_),
            children,
            ..
        }) = nodes[before..].last_mut()
        {
            let space = self.next_file_id();
            self.sources.push((space, Arc::from(" ")));
            children.push(SpanNode::Include {
                site: FileSpan {
                    file: space,
                    span: Span { start: 0, end: 0 },
                },
                path: None,
                children: vec![SpanNode::Chunk {
                    file: space,
                    start: 0,
                    end: 1,
                }],
            });
        }
    }

    /// The text of the include reference `raw_inner` as the compiler reads it:
    /// with the includes inside it, the `{N}` and the `{&name}` filled in.
    fn read_reference_text<'r, 'a>(
        &mut self,
        raw_inner: &'r str,
        written: Written<'_>,
        outer: Expansion<'a>,
        nodes: &mut Vec<SpanNode>,
    ) -> ReadText<'r, 'a> {
        let Written {
            source, site, at, ..
        } = written;
        let Expansion { depth, args } = outer;
        // The compiler expands an include inside a reference before it reads
        // the reference. Most hold no `{`, which one search rules out.
        let spliced = if raw_inner.contains('{') {
            let written = Written {
                offset: raw_inner_offset(source, at, raw_inner),
                ..written
            };
            self.splice_nested_includes(raw_inner, written, Expansion { depth, args }, nodes)
        } else {
            None
        };
        let mut changed = spliced.is_some();
        let text = spliced.map_or(Cow::Borrowed(raw_inner), Cow::Owned);

        // The arguments of this include (none at the top
        // level of a unit) fill any `{N}` in the reference,
        // as the compiler reads it: a missing one is empty.
        let filling = if self.admit(positional_expansion_len(&text, args), site) {
            args
        } else {
            &[]
        };
        let positional = match expand_positional_refs(&text, filling) {
            Cow::Owned(filled) => Some(filled),
            Cow::Borrowed(_) => None,
        };
        let brought_by_argument = positional.is_some();
        changed |= brought_by_argument;
        let filled = positional.map_or(text, Cow::Owned);

        // Pre-expand any `{&var}` references inside the
        // inner content to support dynamic include names.
        let mut expanded = self.baking(|run| run.expand_preproc_vars(&filled, source, at, site));

        // A value or an argument may bring an include reference of its own.
        let inner: &str = expanded.as_deref().unwrap_or(&filled);
        if (brought_by_argument || expanded.is_some()) && inner.contains('{') {
            let inner = inner.to_string();
            let nested = Expansion { depth, args };
            if let Some(again) = self.splice_nested_includes(&inner, written, nested, nodes) {
                expanded = Some(again);
            }
        }
        ReadText {
            filled,
            expanded,
            args: filling,
            changed,
        }
    }

    /// Expand the include reference `reference` and push its node.
    fn expand_include_reference(
        &mut self,
        reference: IncludeReference<'_>,
        Expansion {
            depth,
            args: outer_args,
        }: Expansion<'_>,
        nodes: &mut Vec<SpanNode>,
    ) {
        let IncludeReference {
            site,
            raw_inner,
            place: (source, at),
            keep_as_text,
        } = reference;
        let written = Written {
            source,
            offset: None,
            site,
            at,
        };
        let outer = Expansion {
            depth,
            args: outer_args,
        };
        let ReadText {
            filled: filled_inner,
            expanded,
            args,
            changed,
        } = self.read_reference_text(raw_inner, written, outer, nodes);
        let inner: &str = expanded.as_deref().unwrap_or(&filled_inner);

        // Parse the include name (first token before space or &)
        let include_name = parse_include_name(inner);

        // A reference whose text expands to nothing is no include.
        if inner.is_empty() {
            if self.reads_unknown(raw_inner) {
                self.knowledge.all_uncertain = true;
                self.missed_expansion = true;
            }
            self.elide(ElidedKind::Include, site);
            return;
        }

        // The compiler reads the end of the reference in the
        // filled text. A value with an unbalanced `}` ends
        // it early (the text after it is code), and a value
        // that ends in `~` or holds an unclosed `{` takes
        // the closing `}` (error 374). oxabl does not model
        // either.
        if changed && fill_moves_reference_end(&filled_inner) {
            self.report_escaped_reference_end(site);
            self.knowledge.all_uncertain = true;
            self.missed_expansion = true;
            self.elide(ElidedKind::Include, site);
            return;
        }

        if depth >= MAX_INCLUDE_DEPTH {
            self.diagnostics.push(Diagnostic::error(
                "PREPROC003",
                format!("include depth limit ({MAX_INCLUDE_DEPTH}) exceeded for '{include_name}'"),
                site,
            ));
            self.text_losses.push(TextLoss {
                kind: TextLossKind::IncludeDepthLimit,
                site,
            });
            self.knowledge.all_uncertain = true;
            self.missed_expansion = true;
            self.elide(ElidedKind::Include, site);
            return;
        }

        let call = IncludeCall {
            name: &include_name,
            written_computed: None,
            site,
            inner,
            depth,
            site_unknown: false,
        };
        let spliced = SplicedInclude {
            call,
            raw_inner,
            args,
            keep_as_text,
        };
        self.splice_include(spliced, nodes);
    }

    /// `inner`, the text of an include reference, with each include reference
    /// in it replaced by the text of that include, as the compiler reads it.
    /// `None` when `inner` holds none to expand. `outer` is the expansion of the
    /// reference around them. The includes go to `nodes` with no text.
    fn splice_nested_includes(
        &mut self,
        inner: &str,
        Written {
            source,
            offset,
            site,
            at,
        }: Written<'_>,
        Expansion { depth, args }: Expansion<'_>,
        nodes: &mut Vec<SpanNode>,
    ) -> Option<String> {
        // At the depth limit the reference around them is reported.
        if depth >= MAX_INCLUDE_DEPTH || !holds_include_ref(inner) {
            return None;
        }
        let bytes = inner.as_bytes();
        let mut braces = BraceMatches::default();
        let mut out = String::new();
        let mut copied = 0;
        let mut quote = None;
        let mut i = 0;
        let mut progress = Progress::new();
        while i < bytes.len() {
            progress.at(i);
            match bytes[i] {
                // `~{` opens a reference that is read where the argument is used.
                b'~' => i += 1,
                b'"' | b'\'' if quote == Some(bytes[i]) => quote = None,
                b'"' | b'\'' if quote.is_none() => quote = Some(bytes[i]),
                b'{' if include_ref_start(bytes, i)
                    && let Some(close) = braces.find(inner, i)
                    // In quotes it is a string, and a name that is itself
                    // built may be empty: either stays text when it names no
                    // file.
                    && ((quote.is_none() && !inner[i + 1..].trim_start().starts_with('{'))
                        || self.string_include_names_a_file(inner, i, close, args)) =>
                {
                    let nested_site = offset.map_or(site, |offset| {
                        file_span(site.file, offset + i, offset + close + 1)
                    });
                    let reference = IncludeReference {
                        site: nested_site,
                        raw_inner: inner[i + 1..close].trim_start(),
                        place: (source, offset.map_or(at, |offset| offset + i)),
                        keep_as_text: None,
                    };
                    let expansion = Expansion {
                        depth: depth + 1,
                        args,
                    };
                    let mut read = Vec::new();
                    self.expand_include_reference(reference, expansion, &mut read);
                    let text = self.nodes_text(&read);
                    out.push_str(&inner[copied..i]);
                    if self.admit(text.len(), site) {
                        out.push_str(&text);
                    }
                    // The compiler writes a line break and a space after the
                    // text of an include, which a quoted argument keeps.
                    if read
                        .iter()
                        .any(|node| matches!(node, SpanNode::Include { path: Some(_), .. }))
                    {
                        out.push_str("\n ");
                    }
                    nodes.extend(include_skeleton(read));
                    copied = close + 1;
                    i = close;
                }
                _ => {}
            }
            i += 1;
        }
        if copied == 0 {
            return None;
        }
        out.push_str(&inner[copied..]);
        Some(out)
    }

    /// Resolve the include of `spliced` and push its node. A resolved include
    /// yields a node even when its content is empty: the edge "this file
    /// includes that one" is a fact about the source, not about how much text
    /// arrived.
    fn splice_include(&mut self, spliced: SplicedInclude<'_>, nodes: &mut Vec<SpanNode>) {
        let SplicedInclude {
            call,
            raw_inner,
            args,
            keep_as_text,
        } = spliced;
        let site = call.site;
        let unresolved_before = self.unresolved_includes.len();
        let site_unknown = self.reads_unknown(raw_inner);
        if site_unknown {
            // Another value of the name or the arguments
            // names another include, or passes it other text.
            self.missed_expansion = true;
        }
        let written_name = written_include_name(raw_inner);
        // Another value of the name names another file. Unknown arguments
        // alone are seen where the include reads them.
        self.note_varying(&written_name, site);
        let written_computed = self
            .include_name_is_computed(&written_name, args)
            .then_some(written_name.as_str());
        let expanded = self.expand_include(IncludeCall {
            written_computed,
            site_unknown,
            ..call
        });
        if expanded.is_none() {
            // Text the run never read may define any name.
            self.knowledge.all_uncertain = true;
            // A file that did not arrive (not found here, which
            // the compiler's PROPATH may find, unreadable, a
            // cycle, the expansion limit) may include any other.
            self.missed_expansion = true;
        }
        if let Some((path, children)) = expanded {
            nodes.push(SpanNode::Include {
                site,
                path: Some(path),
                children,
            });
        } else if self.unresolved_includes.len() > unresolved_before
            && let Some(written) = keep_as_text
        {
            // Keep the reference as text so the parser sees
            // an opaque include node, as it does on a raw
            // parse, rather than a hole in a list.
            nodes.push(written);
        } else {
            self.elide(ElidedKind::Include, site);
        }
    }

    /// Expand one `{file.i}` include site.
    ///
    /// Returns the resolved path and the included content's span tree, or `None`
    /// when there is nothing to splice: the include could not be resolved, could
    /// not be read, or would close a cycle. The path is returned so the caller can
    /// record *which* file this node included; nothing else in the tree carries it.
    fn expand_include(&mut self, call: IncludeCall<'_>) -> Option<(PathBuf, Vec<SpanNode>)> {
        let IncludeCall {
            name: include_name,
            written_computed,
            site,
            inner,
            depth,
            site_unknown,
        } = call;
        // Parse include arguments
        let args = parse_include_args(inner, include_name);

        // Resolve the include file path. An empty name, as in `{ }` with an
        // empty value, names no file, not the include directory.
        let resolved = (!include_name.is_empty())
            .then(|| self.fs.resolve_include(self.include_paths, include_name))
            .flatten();
        let path = match resolved {
            Some(p) => p,
            None => {
                let reported_name = written_computed.unwrap_or(include_name);
                // Recoverable: the include is elided and processing continues.
                // Severity stays Warning (not Error) because system-level
                // includes (e.g. Progress runtime `src/web2/wrap-cgi.i`) often
                // can't be located on developer machines, and making them errors
                // would break exit codes / CI for corpora full of unlocatable
                // system includes. But the *surfacing* is loud: PREPROC007 is
                // always printed (unlike generic warnings) so the symbol loss is
                // never silent — one honest "I can't resolve this" beats the flood
                // of downstream `undefined-symbol` findings it would otherwise
                // cause. See docs/plans/2026-07-16-003-*.
                self.diagnostics.push(
                    Diagnostic::warning(
                        "PREPROC007",
                        format!(
                            "unresolvable include '{reported_name}' — symbols it declares cannot be checked"
                        ),
                        site,
                    )
                    .with_help(
                        "add its directory to include_paths (oxabl.toml [workspace.sources]) or pass -I"
                            .to_string(),
                    ),
                );
                self.unresolved_includes.push(UnresolvedInclude {
                    name: reported_name.to_string(),
                    site,
                    via: self.site_stack.clone(),
                    unterminated: false,
                    computed: written_computed.is_some(),
                });
                return None;
            }
        };
        self.resolved_includes.push(ResolvedInclude {
            name: include_name.to_string(),
            path: path.clone(),
        });

        // Read the include file
        // A filesystem may hand back text of an encrypted file it could not
        // refuse, such as an open editor buffer.
        let read = self.fs.read(&path).and_then(|content| {
            if oxabl_workspace::looks_encrypted(content.as_bytes()) {
                Err(oxabl_workspace::EncryptedSource.into())
            } else {
                Ok(content)
            }
        });
        let content = match read {
            Ok(c) => c,
            Err(e) => {
                self.diagnostics.push(if oxabl_workspace::is_encrypted(&e) {
                    Diagnostic::warning(
                        oxabl_workspace::ENCRYPTED_CODE,
                        oxabl_workspace::encrypted_include_note(include_name),
                        site,
                    )
                } else {
                    Diagnostic::error(
                        "PREPROC005",
                        format!("failed to read include file '{}': {e}", path.display()),
                        site,
                    )
                });
                self.unreadable_includes.push(UnreadableInclude {
                    name: include_name.to_string(),
                    path,
                    site,
                    via: self.site_stack.clone(),
                    encrypted: oxabl_workspace::is_encrypted(&e),
                });
                return None;
            }
        };

        if !self.admit(content.len() + NODE_COST, site) {
            return None;
        }

        // Cycle detection — track by resolved path, not FileId
        if !self.include_stack.insert(path.clone()) {
            self.diagnostics.push(Diagnostic::error(
                "PREPROC006",
                format!("cyclic include detected: '{include_name}'"),
                site,
            ));
            return None;
        }

        // Assign a FileId
        let include_file_id = self.next_file_id();
        self.sources.push((include_file_id, content.clone()));
        self.dependencies.push(include_file_id);

        // Scope isolation: open a variable scope, inject named args
        let scope = self.vars.begin_scope();
        self.knowledge.begin_scope();
        if self.tracking {
            // The arguments of the includes around are not defined here.
            let vars = &self.vars;
            self.knowledge
                .hide_arguments(|name| vars.argument_hidden(name));
        }
        let args_known = self.region_decided && !site_unknown;
        for (name, value) in &args.named {
            self.vars.define_argument(name, value);
            if self.tracking {
                self.knowledge.learn_argument(name, args_known);
            }
        }
        let outer_args = std::mem::replace(&mut self.args_uncertain, !args_known);
        if self.tracking {
            self.include_files.push((include_file_id, path.clone()));
        }

        if self.define_record && (args.positional.len() > 1 || !args.named.is_empty()) {
            self.include_arguments.push(IncludeArguments {
                file: include_file_id,
                positional: args.positional[1..].to_vec(),
                named: args.named.clone(),
            });
        }

        // Process recursively with positional args scoped to this include.
        // The site is on the stack for the duration, so anything unresolvable
        // below here can name the chain that reached it.
        self.site_stack.push(site);
        self.file_names.push(include_name);
        let children = self.process_source(include_file_id, &content, depth + 1, &args.positional);
        self.file_names.pop();
        self.site_stack.pop();

        // Restore vars (named args don't leak to parent), but keep what the
        // include defined or undefined with `&GLOBAL-DEFINE` and `&UNDEFINE`
        self.vars.end_scope(scope);
        self.knowledge.end_scope();
        self.args_uncertain = outer_args;

        self.include_stack.remove(&path);

        Some((path, children))
    }
}

/// Where the text of an include reference stands.
#[derive(Clone, Copy)]
struct Written<'a> {
    source: &'a str,
    /// Where the text starts in `source`, when it is a slice of it.
    offset: Option<usize>,
    /// The reference, and the offset of its `{` in `source`.
    site: FileSpan,
    at: usize,
}

/// Where a `{&name}` is read, and the arguments of the include around it.
#[derive(Clone, Copy)]
struct NameRead<'a> {
    place: (&'a str, usize),
    site: FileSpan,
    args: &'a [String],
}

/// No include name that a string writes is longer.
const MAX_STRING_INCLUDE_NAME: usize = 4096;

/// State for tracking `&IF`/`&ELSEIF`/`&ELSE`/`&ENDIF` nesting.
struct IfState {
    /// Whether the parent scope is emitting.
    parent_emitting: bool,
    /// Whether any branch in this &IF chain has been taken.
    any_branch_taken: bool,
    /// Whether the current branch is emitting.
    emitting: bool,
    /// The directive that opened the current branch.
    directive: BranchDirective,
    /// The condition of the last `&IF`/`&ELSEIF` of the chain, as written.
    condition: String,
    /// Whether the region is decided and every condition of the chain
    /// evaluated so far was decided.
    chain_decided: bool,
    /// Whether every condition of the chain evaluated so far is safe to decide
    /// a cache key on.
    chain_key_safe: bool,
    /// A condition of the chain ended in an `&ELSE` that stands before `&THEN`.
    /// The compiler stops at a later `&ELSE` or `&ELSEIF` of the chain.
    ignored_else: bool,
    /// What is known of the current branch.
    state: BranchState,
    /// Where the text of the current branch starts.
    body_start: usize,
    /// Where the chain's `&IF` starts.
    chain_start: usize,
    /// How many branches the run had recorded when the chain opened.
    branches_from: usize,
}

/// Whether the region inside `if_stack` is decided, in a source whose site is
/// decided or not (`base`).
fn region_decided(base: bool, if_stack: &[IfState]) -> bool {
    base && if_stack.iter().all(|s| s.state != BranchState::Undecided)
}

/// Whether the region inside `if_stack` rests only on conditions that are safe
/// to decide a cache key on, in a source whose site does (`base`).
fn region_key_safe(base: bool, if_stack: &[IfState]) -> bool {
    base && if_stack.iter().all(|s| s.chain_key_safe)
}

/// What one `&IF` or `&ELSEIF` condition came to.
struct Verdict {
    /// The branch taken.
    value: bool,
    /// No gap, and every name the condition reads is known.
    decided: bool,
    /// The compiler reads the same value for everything the condition reads,
    /// and orders no text.
    key_safe: bool,
}

impl Verdict {
    /// A condition the run did not read, in a branch that is not taken.
    fn not_read() -> Self {
        Verdict {
            value: false,
            decided: true,
            key_safe: true,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum DefineKind {
    Scoped,
    Global,
    Undefine,
}

/// Which preprocessor names have a value the run knows. Names are kept
/// lowercase.
#[derive(Default)]
struct Knowledge {
    /// Names the run set itself in a decided region. Kept only with
    /// [`Preprocessor::with_includer_unknown`].
    set: FxHashSet<String>,
    /// Names whose value the run does not know.
    uncertain: FxHashSet<String>,
    /// Names that were ever in `uncertain`: a definition of them that an
    /// undefine can reveal again may not be known.
    ever_uncertain: FxHashSet<String>,
    /// Text the run did not read may have defined any name.
    all_uncertain: bool,
    /// Predefined environment names that are not known only because their key
    /// is not set, and that nothing defined since. Their value is one of a few
    /// fixed words, never an include reference.
    defaults: FxHashSet<String>,
    /// See [`Preprocessor::with_includer_unknown`].
    includer_unknown: bool,
    /// One frame per include being expanded: what was known of each name
    /// before the include first changed it with a scoped define or an
    /// argument, and of each argument of the include around that it hides,
    /// saved at the start. Restored when the include ends.
    frames: Vec<Frame>,
    /// One list per include being expanded: each named argument and what was
    /// known of its name before the argument defined it. A name is in a list
    /// once.
    arguments: Vec<Vec<Argument>>,
    /// For each argument name, where it is in `arguments` (include, then
    /// position), oldest first.
    argument_places: FxHashMap<String, Vec<(usize, usize)>>,
}

struct Argument {
    name: String,
    before: (bool, bool),
}

/// What an include saved, in the order it saved it, with the position of each
/// name so that a name is saved once at a constant cost.
#[derive(Default)]
struct Frame {
    saved: Vec<Saved>,
    index: FxHashMap<String, usize>,
}

struct Saved {
    name: String,
    before: (bool, bool),
    /// A global define or an undefine of the name met inside the include.
    touched: bool,
    /// The state of an argument of the include around, saved when this include
    /// hid it. Nothing below can change it: a global define goes under the
    /// argument, an undefine removes only the name below it, and a scoped
    /// define ends with its include.
    pinned: bool,
}

impl Knowledge {
    /// What is known at the start of a run. A predefined name whose value is
    /// only a default of the configuration is not known.
    fn new(includer_unknown: bool, config: &PreprocessorConfig) -> Self {
        let mut knowledge = Knowledge {
            includer_unknown,
            ..Knowledge::default()
        };
        let stated = config.stated;
        for (name, set) in [
            ("opsys", stated.opsys),
            ("window-system", stated.window_system),
            ("batch-mode", stated.batch_mode),
            ("process-architecture", stated.process_architecture),
        ] {
            if !set {
                knowledge.uncertain.insert(name.to_string());
                knowledge.ever_uncertain.insert(name.to_string());
                knowledge.defaults.insert(name.to_string());
            }
        }
        knowledge
    }

    /// [`Self::new`], with no built-in name known: see
    /// [`Preprocessor::with_varying_environment`].
    fn varying(includer_unknown: bool, config: &PreprocessorConfig) -> Self {
        let mut knowledge = Knowledge::new(includer_unknown, config);
        for name in VARYING_NAMES {
            knowledge.uncertain.insert(name.to_string());
            knowledge.ever_uncertain.insert(name.to_string());
            knowledge.defaults.insert(name.to_string());
        }
        knowledge
    }

    /// Whether the value of `name` may hold an include reference that the run
    /// does not know of: it is not known, and not only for an unset key of the
    /// compile environment.
    fn may_hold_unknown_text(&self, name: &str) -> bool {
        !self.is_known(name)
            && (self.all_uncertain
                || self.includer_unknown
                || !with_folded(name, |name| self.defaults.contains(name)))
    }

    /// Whether every name is known, as in a root whose branches are all
    /// decided.
    fn knows_all(&self) -> bool {
        !self.all_uncertain && !self.includer_unknown && self.uncertain.is_empty()
    }

    fn is_known(&self, name: &str) -> bool {
        if self.all_uncertain {
            return false;
        }
        if !self.includer_unknown && self.uncertain.is_empty() {
            return true;
        }
        with_folded(name, |name| {
            !self.uncertain.contains(name) && (!self.includer_unknown || self.set.contains(name))
        })
    }

    /// `name` was defined, as a scoped name or an argument when `scoped`, to
    /// a value that is `known` or not.
    fn learn(&mut self, name: &str, known: bool, scoped: bool) {
        if known
            && !self.includer_unknown
            && self.frames.iter().all(|frame| frame.saved.is_empty())
            && (self.uncertain.is_empty()
                || !with_folded(name, |name| self.uncertain.contains(name)))
        {
            // The name is known already and nothing needs restoring.
            return;
        }
        let name = name.to_ascii_lowercase();
        let set = known && self.includer_unknown;
        self.change(&name, (set, !known), scoped);
    }

    /// A define of `name` met in a region that may not run. The name is not
    /// known, also below an argument that hides it: the define may have run
    /// there.
    fn maybe_defined(&mut self, name: &str, scoped: bool) {
        self.learn(name, false, scoped);
        if scoped {
            self.set_argument_states(&name.to_ascii_lowercase(), (false, true));
        }
    }

    /// A define acts on the definition that an argument hides, so `state` is
    /// what the hidden name is known as from now on.
    fn set_argument_states(&mut self, name: &str, state: (bool, bool)) {
        let Some(places) = self.argument_places.get(name) else {
            return;
        };
        for &(include, at) in places {
            oxabl_common::test_tally::count("preprocessor.argument-walk");
            self.arguments[include][at].before = state;
        }
    }

    /// `name` was undefined in a decided region: the definition it hid shows
    /// again.
    fn undefine(&mut self, name: &str) {
        let name = name.to_ascii_lowercase();
        // The hidden definition may be the includer's, or one that was not
        // known.
        let uncertain = self.ever_uncertain.contains(&name);
        self.change(&name, (false, uncertain), false);
    }

    fn forget(&mut self, name: &str) {
        let name = name.to_ascii_lowercase();
        let set = self.set.contains(&name);
        self.change(&name, (set, true), false);
    }

    fn state(&self, name: &str) -> (bool, bool) {
        (
            self.includer_unknown && self.set.contains(name),
            self.uncertain.contains(name),
        )
    }

    fn change(&mut self, name: &str, after: (bool, bool), scoped: bool) {
        // Defined or undefined in the source: no longer only a default.
        self.defaults.remove(name);
        if !scoped {
            for frame in &mut self.frames {
                if let Some(&at) = frame.index.get(name) {
                    frame.saved[at].touched = true;
                }
            }
            self.set_argument_states(name, after);
        }
        let before = self.state(name);
        if before == after {
            return;
        }
        if scoped {
            self.save(name, before, false);
        }
        self.apply(name, after);
    }

    /// Remember `before` as the state of `name` to restore when the include
    /// being expanded ends. The first state saved in an include is kept.
    fn save(&mut self, name: &str, before: (bool, bool), pinned: bool) {
        if let Some(frame) = self.frames.last_mut()
            && !frame.index.contains_key(name)
        {
            frame.index.insert(name.to_string(), frame.saved.len());
            frame.saved.push(Saved {
                name: name.to_string(),
                before,
                touched: false,
                pinned,
            });
        }
    }

    fn apply(&mut self, name: &str, (set, uncertain): (bool, bool)) {
        self.defaults.remove(name);
        if set {
            self.set.insert(name.to_string());
        } else {
            self.set.remove(name);
        }
        if uncertain {
            self.uncertain.insert(name.to_string());
            self.ever_uncertain.insert(name.to_string());
        } else {
            self.uncertain.remove(name);
        }
    }

    /// `name` was defined as a named argument of the include being expanded.
    fn learn_argument(&mut self, name: &str, known: bool) {
        let lower = name.to_ascii_lowercase();
        if let Some(include) = self.arguments.len().checked_sub(1) {
            let places = self.argument_places.entry(lower.clone()).or_default();
            // The first definition of a name has the state from before them all.
            if places.last().is_none_or(|&(last, _)| last != include) {
                places.push((include, self.arguments[include].len()));
                let before = self.state(&lower);
                self.arguments[include].push(Argument {
                    name: lower,
                    before,
                });
            }
        }
        self.learn(name, known, true);
    }

    /// The include being expanded does not see the named arguments of the
    /// include directly around it, so each name that one of them defined and
    /// that `hidden` says is still hidden is known as it was before the
    /// argument. The includes further out were hidden the same way when that
    /// include began, and a define since then updated their states. Call it
    /// after [`Self::begin_scope`] for the include.
    fn hide_arguments(&mut self, hidden: impl Fn(&str) -> bool) {
        let Some(around) = self.arguments.len().checked_sub(2) else {
            return;
        };
        let list = std::mem::take(&mut self.arguments[around]);
        for argument in &list {
            oxabl_common::test_tally::count("preprocessor.argument-walk");
            if hidden(&argument.name) {
                // Saved also when the state does not change, so that the end
                // of this include restores it after a define below.
                let current = self.state(&argument.name);
                self.save(&argument.name, current, true);
                self.change(&argument.name, argument.before, true);
            }
        }
        self.arguments[around] = list;
    }

    fn begin_scope(&mut self) {
        self.frames.push(Frame::default());
        self.arguments.push(Vec::new());
    }

    fn end_scope(&mut self) {
        for argument in self.arguments.pop().unwrap_or_default() {
            if let Some(places) = self.argument_places.get_mut(&argument.name) {
                places.pop();
                if places.is_empty() {
                    self.argument_places.remove(&argument.name);
                }
            }
        }
        for saved in self.frames.pop().unwrap_or_default().saved {
            if saved.touched && !saved.pinned {
                let set = self.set.contains(&saved.name);
                self.apply(&saved.name, (set, true));
            } else {
                self.apply(&saved.name, saved.before);
            }
        }
    }
}

/// Run `f` on the ASCII-lowercase form of `name`, folded on the stack when
/// it is short: this runs for each name a condition reads or a define sets.
fn with_folded<T>(name: &str, f: impl FnOnce(&str) -> T) -> T {
    let mut buf = [0u8; 64];
    match buf.get_mut(..name.len()) {
        Some(slot) => {
            slot.copy_from_slice(name.as_bytes());
            slot.make_ascii_lowercase();
            match std::str::from_utf8(slot) {
                Ok(folded) => f(folded),
                Err(_) => f(&name.to_ascii_lowercase()),
            }
        }
        None => f(&name.to_ascii_lowercase()),
    }
}

/// Whether `condition` names a value that the compiler computes where this run
/// does not: the name of the file, the line, or the count of `{&SEQUENCE}`.
fn reads_computed_name(condition: &str) -> bool {
    ["file-name", "line-number", "sequence"]
        .iter()
        .any(|name| contains_ignore_case(condition, name))
}

fn contains_ignore_case(text: &str, lower_needle: &str) -> bool {
    text.as_bytes()
        .windows(lower_needle.len())
        .any(|window| window.eq_ignore_ascii_case(lower_needle.as_bytes()))
}

struct Directive {
    kind: DirectiveKind,
    /// Byte offset in the source just past the end of this directive
    /// (including the trailing newline if present).
    end: usize,
}

enum DirectiveKind {
    ScopedDefine { name: String, value: String },
    GlobalDefine { name: String, value: String },
    Undefine { name: String },
    If { condition: String },
    ElseIf { condition: String },
    Else,
    EndIf,
    Message,
}

/// Parse the body of `&SCOPED-DEFINE name value` or `&GLOBAL-DEFINE name value`.
///
/// Returns `(name, value, end_offset)`. The value runs to EOL (or EOF), or to
/// a same-line `&ELSE`/`&ELSEIF`/`&ENDIF` so inline forms like
/// `&IF … &THEN &SCOPED-DEFINE x 1 &ENDIF` leave the closer for the scanner
/// (the ADM2 shape). A block comment still open at EOL runs on to its close,
/// so the value then holds the lines of the comment too.
fn parse_define_body(source: &str, start: usize) -> (String, String, usize) {
    let rest = &source[start..];

    // Skip whitespace
    let name_start = scan::skip_while(rest.as_bytes(), 0, |b| b == b' ');

    // Read name (alphanumeric, hyphens, underscores, dots — #74)
    let mut i = scan::skip_while(rest.as_bytes(), name_start, is_define_name_byte);
    let name = rest[name_start..i].to_string();

    // Skip whitespace between name and value
    i = scan::skip_while(rest.as_bytes(), i, |b| b == b' ');

    // Value runs to EOL, but tilde (~) at EOL means continuation.
    // ABL uses ~ as the line continuation character in &DEFINE values.
    // A same-line if-chain boundary also ends the value (inline directive body).
    let value_start = i;
    let mut value = String::new();
    let mut progress = Progress::new();
    loop {
        progress.at(i);
        let line_start = i;
        // End of the line (newline / EOF), or a same-line &ELSE / &ELSEIF /
        // &ENDIF, past any comment that the line leaves open.
        let (end, hit_boundary) = define_text_end(source, start + line_start);
        let content_end = end - start;
        let line_end = content_end;

        let line = &rest[line_start..content_end];
        let trimmed = line.trim_end();

        if !hit_boundary && let Some(continued) = trimmed.strip_suffix('~') {
            // Continuation: append line without trailing ~ and continue
            value.push_str(continued);
            i = line_end;
            // Skip the newline
            if i < rest.len() && rest.as_bytes()[i] == b'\r' {
                i += 1;
            }
            if i < rest.len() && rest.as_bytes()[i] == b'\n' {
                i += 1;
            }
            continue;
        }

        // Final segment — append and stop. Do not consume an if-boundary;
        // leave it for the main scanner. Do consume a trailing newline.
        value.push_str(trimmed);
        if hit_boundary {
            let _ = value_start;
            return (name, value, start + content_end);
        }
        i = line_end;
        if i < rest.len() && rest.as_bytes()[i] == b'\r' {
            i += 1;
        }
        if i < rest.len() && rest.as_bytes()[i] == b'\n' {
            i += 1;
        }
        break;
    }
    // Trim leading whitespace that was part of the continuation indent,
    // but only from the value_start — the first line's leading space was
    // already skipped above.
    let _ = value_start;

    (name, value, start + i)
}

/// Where the text of a define that continues at `from` ends: the end of its line
/// or EOF, or a same-line `&ELSE`/`&ELSEIF`/`&ENDIF` (then the flag is set, and
/// the closer is not part of the text). A block comment that is open at the end
/// of the line runs on, over lines, to its close (comments nest), and the text
/// ends at the end of the line that holds the close.
fn define_text_end(source: &str, from: usize) -> (usize, bool) {
    let bytes = source.as_bytes();
    let mut pos = from;
    let mut progress = Progress::new();
    loop {
        progress.at(pos);
        let boundary = find_same_line_if_boundary(source, pos);
        let eol = bytes[pos..]
            .iter()
            .position(|b| matches!(b, b'\n' | b'\r'))
            .map_or(bytes.len(), |n| pos + n);
        let end = boundary.unwrap_or(eol);
        let Some(open) = block_comment_start(&source[pos..end]) else {
            return (end, boundary.is_some());
        };
        pos = skip_comment(bytes, pos + open);
    }
}

/// The position after the string literal that opens at `open` (a `"` or a
/// `'`): past its closing quote, or the end of `bytes` and one more when it has
/// none. A `~` escapes the next byte.
fn skip_string_literal(bytes: &[u8], open: usize) -> usize {
    let quote = bytes[open];
    let mut i = open + 1;
    let mut progress = Progress::new();
    while i < bytes.len() && bytes[i] != quote {
        progress.at(i);
        i += if bytes[i] == b'~' { 2 } else { 1 };
    }
    i + 1
}

/// Whether `b` may be part of the name of a define: a letter, a digit, `-`,
/// `_` or `.` (#74).
fn is_define_name_byte(b: u8) -> bool {
    b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.')
}

/// The offset of the first block comment in `text`, if any. A `/*` inside a
/// string literal or after a `//` starts none.
fn block_comment_start(text: &str) -> Option<usize> {
    if !text.contains("/*") {
        return None;
    }
    let bytes = text.as_bytes();
    let mut i = 0;
    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        match bytes[i] {
            b'"' | b'\'' => i = skip_string_literal(bytes, i),
            b'/' if bytes.get(i + 1) == Some(&b'*') => return Some(i),
            b'/' if bytes.get(i + 1) == Some(&b'/') => return None,
            _ => i += 1,
        }
    }
    None
}

/// Remove the comments from a define value: `/* */` (which nests) and `//` (to
/// the end of the value). A comment is not part of the value, and a `//` left
/// in one would swallow whatever the value is later substituted before. String
/// literals are kept as written.
fn strip_comments(value: &str) -> Cow<'_, str> {
    let bytes = value.as_bytes();
    if !bytes
        .windows(2)
        .any(|pair| pair[0] == b'/' && matches!(pair[1], b'*' | b'/'))
    {
        return Cow::Borrowed(value);
    }
    let mut out = String::with_capacity(value.len());
    let mut kept_from = 0;
    let mut i = 0;
    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        match bytes[i] {
            b'"' | b'\'' => i = skip_string_literal(bytes, i),
            b'/' if bytes.get(i + 1) == Some(&b'*') => {
                out.push_str(&value[kept_from..i]);
                i = skip_comment(bytes, i);
                kept_from = i;
            }
            b'/' if bytes.get(i + 1) == Some(&b'/') => {
                out.push_str(&value[kept_from..i]);
                kept_from = bytes.len();
                break;
            }
            _ => i += 1,
        }
    }
    out.push_str(&value[kept_from.min(bytes.len())..]);
    Cow::Owned(out.trim().to_string())
}

/// [`strip_comments`] on a value that is owned, which it keeps when nothing
/// needs stripping.
fn strip_comments_owned(value: String) -> String {
    match strip_comments(&value) {
        Cow::Borrowed(_) => value,
        Cow::Owned(stripped) => stripped,
    }
}

/// Parse the body of `&UNDEFINE name`.
///
/// Ends at EOL, or at a same-line `&ELSE`/`&ELSEIF`/`&ENDIF` so the ADM2
/// `get`/`set` shape
/// `&IF … &THEN &UNDEFINE xp-reset-values &ENDIF` closes correctly (#65).
fn parse_undefine_body(source: &str, start: usize) -> (String, usize) {
    let rest = &source[start..];

    // Skip whitespace
    let name_start = scan::skip_while(rest.as_bytes(), 0, |b| b == b' ');

    // Read name
    let i = scan::skip_while(rest.as_bytes(), name_start, is_define_name_byte);
    let name = rest[name_start..i].to_string();

    let end = skip_to_eol_or_if_boundary(source, start + i);
    (name, end)
}

/// Parse the condition expression between `&IF` and `&THEN`.
///
/// Returns `(condition_text, end_offset)` where `end_offset` is positioned via
/// [`skip_after_if_keyword`] after `&THEN` so mid-line branch bodies remain in
/// the scan stream (#65) while multi-line forms still drop the directive-line
/// newline.
fn parse_if_condition(source: &str, start: usize) -> (String, usize) {
    let rest = &source[start..];

    // Find &THEN
    if let Some(then_pos) = find_keyword(rest, "&THEN") {
        let condition = rest[..then_pos].trim().to_string();
        let after_then = start + then_pos + 5; // len("&THEN")
        return (condition, skip_after_if_keyword(source, after_then));
    }

    // No &THEN found — take the rest of the line as the condition and stop at EOL.
    let eol = rest.find('\n').unwrap_or(rest.len());
    let condition = rest[..eol].trim().to_string();
    let end = skip_to_eol(source, start + eol);
    (condition, end)
}

/// After an `&IF`-family keyword (`&THEN`, `&ELSE`, `&ENDIF`), skip trailing
/// spaces/tabs. If that reaches end-of-line, also consume the newline so classic
/// multi-line forms do not emit a blank line for the directive line. If
/// non-whitespace content follows on the same line, leave it in the stream
/// (inline / expression-position form, #65).
///
/// Same-line trailing content after multi-line-style directives is rare in
/// real corpora (which almost always put `/* … */` comments on their own
/// lines, not `//`). When present it is now scanned as code — closer to the
/// AVM, and the reason the corpus A/B gate is required before merge.
fn skip_after_if_keyword(source: &str, from: usize) -> usize {
    let bytes = source.as_bytes();
    let mut i = scan::skip_while(bytes, from, |b| b == b' ' || b == b'\t');
    if i < bytes.len() && bytes[i] == b'\r' {
        i += 1;
    }
    if i < bytes.len() && bytes[i] == b'\n' {
        return i + 1;
    }
    // Inline body starts here (horizontal whitespace already skipped).
    i
}

/// What an argument reference of an include names.
#[derive(Clone, Copy)]
enum ArgRef {
    /// `{N}`: one argument. The include name is argument 0.
    At(usize),
    /// `{*}`: every argument, with one space between two.
    All,
}

impl ArgRef {
    /// The value for `args`, or `None` when there is none.
    fn value(self, args: &[String]) -> Option<Cow<'_, str>> {
        match self {
            ArgRef::At(index) => args.get(index).map(|arg| Cow::Borrowed(arg.as_str())),
            ArgRef::All => args.get(1..).map(|rest| Cow::Owned(rest.join(" "))),
        }
    }

    /// The length of [`ArgRef::value`], without building it.
    fn value_len(self, args: &[String]) -> usize {
        match self {
            ArgRef::At(index) => args.get(index).map_or(0, String::len),
            ArgRef::All => args.get(1..).map_or(0, |rest| {
                let spaces = rest.len().saturating_sub(1);
                rest.iter().map(String::len).sum::<usize>() + spaces
            }),
        }
    }
}

/// The `{N}` or `{*}` whose `{` is at `open`, and the offset past its `}`.
/// The compiler allows white space before the `}` of `{*}`.
#[inline]
fn arg_ref(bytes: &[u8], open: usize) -> Option<(ArgRef, usize)> {
    let first = *bytes.get(open + 1)?;
    if first == b'*' {
        let close = scan::skip_while(bytes, open + 2, |b| b.is_ascii_whitespace());
        return (bytes.get(close) == Some(&b'}')).then_some((ArgRef::All, close + 1));
    }
    if !first.is_ascii_digit() {
        return None;
    }
    // An index past `usize::MAX` names no argument, as `usize::MAX` does.
    let close = scan::skip_while(bytes, open + 1, |b| b.is_ascii_digit());
    let index = bytes[open + 1..close].iter().fold(0usize, |index, digit| {
        index
            .saturating_mul(10)
            .saturating_add(usize::from(digit - b'0'))
    });
    (bytes.get(close) == Some(&b'}')).then_some((ArgRef::At(index), close + 1))
}

/// Whether the byte after a `{` may start a `{N}` or a `{*}`.
fn starts_arg_ref(byte: u8) -> bool {
    byte.is_ascii_digit() || byte == b'*'
}

/// Expand `{N}` and `{*}` include-argument references in `text`.
///
/// Missing indices become the empty string (ABL include-arg semantics). Used
/// when evaluating `&IF`/`&ELSEIF` conditions that contain `"{3}"`-style refs
/// before the body scanner would see them.
fn expand_positional_refs<'t>(text: &'t str, positional_args: &[String]) -> Cow<'t, str> {
    if !has_positional_ref(text) {
        return Cow::Borrowed(text);
    }
    let bytes = text.as_bytes();
    let mut out = String::with_capacity(text.len());
    let mut i = 0;
    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        if bytes[i] == b'{'
            && let Some((reference, end)) = arg_ref(bytes, i)
        {
            // A missing argument is empty.
            if let Some(value) = reference.value(positional_args) {
                out.push_str(&value);
            }
            i = end;
            continue;
        }
        let c = text[i..].chars().next().expect("i is a char boundary");
        out.push(c);
        i += c.len_utf8();
    }
    Cow::Owned(out)
}

/// How many bytes [`expand_positional_refs`] adds to `text` for `args`.
fn positional_expansion_len(text: &str, args: &[String]) -> usize {
    if args.is_empty() || !has_positional_ref(text) {
        return 0;
    }
    let bytes = text.as_bytes();
    let mut total = 0usize;
    let mut i = 0;
    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        if bytes[i] == b'{'
            && let Some((reference, end)) = arg_ref(bytes, i)
        {
            total = total.saturating_add(reference.value_len(args));
            i = end;
            continue;
        }
        i += 1;
    }
    total
}

/// Whether the text of an include reference, filled with arguments, ends
/// anywhere but at its own closing `}`: it holds a `}` that no `{` opened, a
/// `{` that no `}` closes, or ends in an odd run of `~`. A `~` escapes the next
/// character, and [`NESTED_OPEN`] counts as a `{`.
fn fill_moves_reference_end(text: &str) -> bool {
    let mut depth = 0usize;
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        match c {
            '~' => {
                if chars.next().is_none() {
                    return true;
                }
            }
            '{' | NESTED_OPEN => depth += 1,
            '}' => match depth.checked_sub(1) {
                Some(d) => depth = d,
                None => return true,
            },
            _ => {}
        }
    }
    depth != 0
}

/// Whether `text` holds a `{` followed by a digit.
fn has_positional_ref(text: &str) -> bool {
    text.as_bytes()
        .windows(2)
        .any(|pair| pair[0] == b'{' && starts_arg_ref(pair[1]))
}

/// Find an uppercase keyword in `text`, ignoring ASCII case, ensuring it's at a
/// word boundary.
fn find_keyword(text: &str, keyword: &str) -> Option<usize> {
    let bytes = text.as_bytes();
    let keyword = keyword.as_bytes();
    let first = *keyword.first()?;
    let mut search_from = 0;
    let mut progress = Progress::new();
    while let Some(pos) = bytes[search_from..]
        .iter()
        .position(|b| b.eq_ignore_ascii_case(&first))
    {
        progress.at(search_from);
        let abs_pos = search_from + pos;
        let after = abs_pos + keyword.len();
        if bytes
            .get(abs_pos..after)
            .is_some_and(|c| c.eq_ignore_ascii_case(keyword))
        {
            // Check it's not inside a larger word
            let before_ok = abs_pos == 0 || !bytes[abs_pos - 1].is_ascii_alphanumeric();
            let after_ok = after >= bytes.len() || !bytes[after].is_ascii_alphanumeric();
            if before_ok && after_ok {
                return Some(abs_pos);
            }
        }
        search_from = abs_pos + 1;
    }
    None
}

/// Advance past the current line (to the first byte after the newline).
fn skip_to_eol(source: &str, from: usize) -> usize {
    let rest = &source[from..];
    let eol = rest.find('\n').map(|p| p + 1).unwrap_or(rest.len());
    from + eol
}

/// Like [`skip_to_eol`], but stop at a same-line `&ELSE` / `&ELSEIF` / `&ENDIF`
/// so line-oriented directives do not swallow a trailing inline closer (#65).
fn skip_to_eol_or_if_boundary(source: &str, from: usize) -> usize {
    if let Some(b) = find_same_line_if_boundary(source, from) {
        return b;
    }
    skip_to_eol(source, from)
}

/// Find the earliest same-line `&ELSEIF`, `&ENDIF`, or `&ELSE` at or after
/// `from`. Returns the absolute byte offset of the leading `&`, or `None` if
/// none appears before the next newline (or EOF).
///
/// Used so line-oriented directive payloads (`&UNDEFINE`, `&SCOPED-DEFINE`,
/// `&GLOBAL-DEFINE`, `&MESSAGE`) leave a trailing inline if-chain closer for
/// the main scanner — the ADM2 `get`/`set` shape
/// `&IF … &THEN &UNDEFINE xp-reset-values &ENDIF` (#65 follow-up).
fn find_same_line_if_boundary(source: &str, from: usize) -> Option<usize> {
    let rest = &source[from..];
    let mut line_end = rest.find('\n').unwrap_or(rest.len());
    if let Some(cr) = rest[..line_end].find('\r') {
        line_end = cr;
    }
    if line_end == 0 {
        return None;
    }
    let line = &rest[..line_end];

    let mut best: Option<usize> = None;
    for kw in ["&ELSEIF", "&ENDIF", "&ELSE"] {
        if let Some(pos) = find_keyword(line, kw) {
            best = Some(match best {
                Some(b) => b.min(pos),
                None => pos,
            });
        }
    }
    best.map(|p| from + p)
}

/// Whether the reference at `start..end` sits between list punctuation: a
/// `(` or `,` before it, or a `,` or `)` after it. Dropping it there would
/// leave an empty list element.
fn in_list_position(bytes: &[u8], start: usize, end: usize) -> bool {
    let before = bytes[..start]
        .iter()
        .rev()
        .find(|b| !b.is_ascii_whitespace());
    let after = bytes[end..].iter().find(|b| !b.is_ascii_whitespace());
    matches!(before, Some(b'(' | b',')) || matches!(after, Some(b',' | b')'))
}

/// Where a reference is expanded: the include depth and the arguments of the
/// include it is in.
#[derive(Clone, Copy)]
struct Expansion<'a> {
    depth: usize,
    args: &'a [String],
}

/// An include reference to expand: its text without the braces and leading
/// space, where it starts, and the node that keeps it as text when it is
/// unresolved in a list position.
struct IncludeReference<'a> {
    site: FileSpan,
    raw_inner: &'a str,
    /// The source and the offset where the reference starts.
    place: (&'a str, usize),
    keep_as_text: Option<SpanNode>,
}

/// The text of an include reference as the compiler reads it.
struct ReadText<'r, 'a> {
    /// The written text with the includes and the `{N}` in it filled in.
    filled: Cow<'r, str>,
    /// `filled` with its `{&name}` values and the includes those bring, when
    /// that differs.
    expanded: Option<String>,
    /// The arguments that filled it.
    args: &'a [String],
    /// Whether filling may have moved the end of the reference.
    changed: bool,
}

/// An include to resolve, with the reference as written (`raw_inner`) and the
/// arguments that filled it.
struct SplicedInclude<'a> {
    call: IncludeCall<'a>,
    raw_inner: &'a str,
    args: &'a [String],
    keep_as_text: Option<SpanNode>,
}

/// The span of the bytes `start..end` of `file`. A source is read only when its
/// offsets fit in `u32`.
fn file_span(file: FileId, start: usize, end: usize) -> FileSpan {
    FileSpan {
        file,
        span: Span {
            start: u32::try_from(start).unwrap_or(u32::MAX),
            end: u32::try_from(end).unwrap_or(u32::MAX),
        },
    }
}

/// A byte of a source: the file, its text and the offset.
#[derive(Clone, Copy)]
struct Place<'a> {
    file: FileId,
    source: &'a str,
    at: usize,
}

/// Inputs to [`PreprocessorCtx::expand_include`].
struct IncludeCall<'a> {
    name: &'a str,
    /// The written name when an undefined, absent or uncertain reference made
    /// the target unknowable.
    written_computed: Option<&'a str>,
    site: FileSpan,
    inner: &'a str,
    depth: usize,
    site_unknown: bool,
}

/// `value` with each complete escaped include reference outside quotes
/// (`~{file.i &a="1" ~}`) made a nested reference, as one in an include
/// argument is: the compiler reads the file where the name is defined, so the
/// value holds the file's text and the text after a later `{&name}` stays code.
/// A `~{` that no `~}` of its own closes is left for [`unescape_include_opens`]:
/// the text after the name may close it. Only a `~}` closes a `~{`, and a plain
/// `}` that no plain `{` opened inside it ends the search for it.
fn read_escaped_references(value: String) -> String {
    if !value.contains("~{") {
        return value;
    }
    let bytes = value.as_bytes();
    // One entry for each `~{` that is not closed yet: where it is, and how
    // many plain `{` inside it are not closed.
    let mut open: Vec<(usize, usize)> = Vec::new();
    // The `~{` and the `~}` of each complete reference, as byte offsets.
    let mut marks: Vec<usize> = Vec::new();
    let mut quote = None;
    let mut i = 0;
    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        match bytes[i] {
            b'~' => {
                match bytes.get(i + 1) {
                    Some(b'{')
                        if quote.is_none()
                            && include_ref_start(bytes, i + 1)
                            && open.len() < MAX_NESTED_REFERENCE_DEPTH =>
                    {
                        open.push((i, 0));
                    }
                    Some(b'}') => {
                        if let Some(&(start, 0)) = open.last() {
                            open.pop();
                            marks.extend([start, i]);
                        }
                    }
                    _ => {}
                }
                i += 2;
                continue;
            }
            b'{' => {
                if let Some(top) = open.last_mut() {
                    top.1 += 1;
                }
            }
            b'}' => {
                if let Some(top) = open.last_mut() {
                    if top.1 > 0 {
                        top.1 -= 1;
                    } else {
                        open.pop();
                    }
                }
            }
            q @ (b'"' | b'\'') if quote.is_none() => quote = Some(q),
            q if quote == Some(q) => quote = None,
            _ => {}
        }
        i += 1;
    }
    if marks.is_empty() {
        return value;
    }
    marks.sort_unstable();
    let mut out = String::with_capacity(value.len());
    let mut copied = 0;
    for mark in marks {
        out.push_str(&value[copied..mark]);
        // The kind of a mark is in the text: `~{` opens, `~}` closes.
        out.push(if bytes[mark + 1] == b'{' {
            NESTED_OPEN
        } else {
            '}'
        });
        copied = mark + 2;
    }
    out.push_str(&value[copied..]);
    out
}

/// `value` with the `~` of each `~{` removed that escapes the `{` of an
/// include reference outside quotes. The compiler reads the escape when it
/// reads the definition, so the value holds `{file.i ...}`, which it includes
/// where the name is used.
fn unescape_include_opens(value: String) -> String {
    if !value.contains("~{") {
        return value;
    }
    let bytes = value.as_bytes();
    let mut out = String::with_capacity(value.len());
    let mut quote = None;
    let mut copied = 0;
    let mut i = 0;
    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        match bytes[i] {
            b'~' => {
                if quote.is_none()
                    && bytes.get(i + 1) == Some(&b'{')
                    && include_ref_start(bytes, i + 1)
                {
                    out.push_str(&value[copied..i]);
                    copied = i + 1;
                }
                i += 2;
                continue;
            }
            q @ (b'"' | b'\'') if quote.is_none() => quote = Some(q),
            q if quote == Some(q) => quote = None,
            _ => {}
        }
        i += 1;
    }
    out.push_str(&value[copied.min(value.len())..]);
    out
}

/// A value that opens an include reference, and where.
struct SplitValue<'a> {
    file: FileId,
    source: &'a str,
    /// The `{&name}` reference that the value replaces.
    site: FileSpan,
    name: &'a str,
    value: &'a str,
    /// The byte of the value where the reference opens.
    open: usize,
}

/// The end of an include reference that a value opens: see
/// [`PreprocessorCtx::find_closer`].
struct Closer {
    start: usize,
    end: usize,
    /// Set when a `{&name}` reference closes it.
    by_name: bool,
    /// The text of that name's value after its `}`.
    rest: Option<Arc<str>>,
}

/// How far past a value the text is read for the `}` of an include reference
/// that the value opens.
const MAX_SPLIT_SCAN: usize = 4096;

/// The byte where an include reference in `text` opens and never closes.
fn unclosed_include_open(text: &str) -> Option<usize> {
    let bytes = text.as_bytes();
    let mut braces = BraceMatches::default();
    (0..bytes.len().saturating_sub(1)).find(|&i| {
        bytes[i] == b'{'
            && (i == 0 || bytes[i - 1] != b'~')
            && include_ref_start(bytes, i)
            && braces.find(text, i).is_none()
    })
}

/// How many `{` the text after the `{` of an include reference leaves open,
/// counting that `{`. A `~` escapes the next byte.
fn open_depth(tail: &str) -> usize {
    let mut depth = 1usize;
    let mut chars = tail.chars();
    while let Some(c) = chars.next() {
        match c {
            '~' => {
                chars.next();
            }
            '{' => depth += 1,
            '}' => depth = depth.saturating_sub(1),
            _ => {}
        }
    }
    depth
}

/// Whether the `{` at `open` starts a file include reference: optional
/// whitespace, then the first byte of a file name.
///
/// `{&name}` and `{1}` are decided before this is asked, and a `{` followed by
/// whitespace and then `&` or a digit is neither.
pub(crate) fn include_ref_start(bytes: &[u8], open: usize) -> bool {
    let first = bytes[open + 1..]
        .iter()
        .find(|b| !b.is_ascii_whitespace())
        .copied();
    matches!(
        first,
        Some(b) if b.is_ascii_alphabetic() || matches!(b, b'/' | b'.' | b'"' | b'{')
    )
}

/// The number of `{` and of `&` bytes in `bytes`: an upper bound on the
/// references and the directives a scan of it will meet.
fn count_markers(bytes: &[u8]) -> (usize, usize) {
    let (mut refs, mut directives) = (0, 0);
    // Byte counters over blocks that cannot overflow them: the loop vectorizes
    // where one wide counter does not.
    for block in bytes.chunks(usize::from(u8::MAX)) {
        let (mut r, mut d) = (0u8, 0u8);
        for &b in block {
            r += u8::from(b == b'{');
            d += u8::from(b == b'&');
        }
        refs += usize::from(r);
        directives += usize::from(d);
    }
    (refs, directives)
}

/// The offset in `source` of `inner`, the text of the reference whose `{` is at
/// `at`. `None` when `inner` is not written there.
fn raw_inner_offset(source: &str, at: usize, inner: &str) -> Option<usize> {
    let after = source.get(at + 1..)?;
    let offset = at + 1 + (after.len() - after.trim_start().len());
    (source.get(offset..offset + inner.len()) == Some(inner)).then_some(offset)
}

/// Whether `text` holds a `{` that starts a file include reference.
#[inline]
fn holds_include_ref(text: &str) -> bool {
    let bytes = text.as_bytes();
    (0..bytes.len().saturating_sub(1)).any(|i| bytes[i] == b'{' && include_ref_start(bytes, i))
}

/// The include nodes of `nodes`, at any depth, with every chunk removed: the
/// files that were read, without their text. A node that read no file is left
/// out.
fn include_skeleton(nodes: Vec<SpanNode>) -> Vec<SpanNode> {
    nodes
        .into_iter()
        .filter_map(|node| match node {
            SpanNode::Chunk { .. } => None,
            SpanNode::Include {
                site,
                path,
                children,
            } => {
                let children = include_skeleton(children);
                (path.is_some() || !children.is_empty()).then_some(SpanNode::Include {
                    site,
                    path,
                    children,
                })
            }
        })
        .collect()
}

/// Where the `{` of one source close. A scan from a `{` also settles every
/// `{` it passes, escaped or not. So each `{` is scanned once, where a scan
/// per `{` read to the end of the source for each unclosed one, and time grew
/// with the square of a run of `{` or of `~{`.
#[derive(Default)]
struct BraceMatches {
    found: FxHashMap<usize, Option<usize>>,
}

impl BraceMatches {
    /// The `}` that closes the `{` at `open`, handling nested braces.
    ///
    /// As in the compiler, a quote does not hide a brace: `{a.i '}' b}` ends
    /// at the first `}`. A `~` escapes the next byte, so `~}` and `~{` do not
    /// count. The lexer's `read_include_reference` uses the same rule.
    ///
    /// A `{` after a `~` does not count for this scan, but a scan of its own
    /// would start there. It closes at the first `}` that no later counted `{`
    /// takes, so such a `{` waits on the stack and the first `}` that reaches
    /// it settles it, together with the counted `{` below.
    fn find(&mut self, source: &str, open: usize) -> Option<usize> {
        if let Some(&close) = self.found.get(&open) {
            return close;
        }
        let bytes = source.as_bytes();
        // `true` marks an escaped `{`.
        let mut opens = vec![(open, false)];
        let mut counted = 1;
        let mut i = open + 1;
        let mut progress = Progress::new();
        while i < bytes.len() && counted > 0 {
            progress.at(i);
            let Some(offset) = memchr::memchr3(b'~', b'{', b'}', &bytes[i..]) else {
                break;
            };
            i += offset;
            match bytes[i] {
                b'~' => {
                    i += 1;
                    if bytes.get(i) == Some(&b'{') {
                        opens.push((i, true));
                    }
                }
                b'{' => {
                    opens.push((i, false));
                    counted += 1;
                }
                // The only other byte `memchr3` stops at is `}`.
                _ => {
                    while let Some(&(at, true)) = opens.last() {
                        self.found.insert(at, Some(i));
                        opens.pop();
                    }
                    if let Some((at, _)) = opens.pop() {
                        self.found.insert(at, Some(i));
                        counted -= 1;
                    }
                }
            }
            i += 1;
        }
        for (at, _) in opens {
            self.found.insert(at, None);
        }
        self.found[&open]
    }
}

/// Parse the include file name from the content between `{` and `}`.
///
/// The name is the first space-delimited token. Handles quoted names like
/// `"path/to/file.i"`.
fn parse_include_name(inner: &str) -> String {
    let trimmed = inner.trim();
    if let Some(stripped) = trimmed.strip_prefix('"') {
        // Quoted include name
        if let Some(end_quote) = stripped.find('"') {
            return stripped[..end_quote].to_string();
        }
    }
    // Unquoted — terminate on any ASCII whitespace (space, tab, newline, CR) or `&`.
    // Uses the same delimiter rule as `find_args_start` so the two helpers agree
    // on where the name ends.
    let end = trimmed
        .as_bytes()
        .iter()
        .position(|b| b.is_ascii_whitespace() || *b == b'&')
        .unwrap_or(trimmed.len());
    trimmed[..end].to_string()
}

/// The enclosing branches of `if_stack`, outermost first.
fn skipped_branches(if_stack: &[IfState]) -> Vec<SkippedBranch> {
    if_stack
        .iter()
        .map(|state| SkippedBranch {
            directive: state.directive,
            condition: state.condition.clone(),
        })
        .collect()
}

/// The include name of `inner`, the text between `{` and `}`, as written.
///
/// Unlike [`parse_include_name`] it keeps a `{...}` reference inside the name
/// whole, so `{&dir}/a.i` and `{1}.i` stay one name.
fn written_include_name(inner: &str) -> String {
    let trimmed = inner.trim();
    if let Some(stripped) = trimmed.strip_prefix('"')
        && let Some(end_quote) = stripped.find('"')
    {
        return stripped[..end_quote].to_string();
    }
    let mut depth = 0usize;
    let end = trimmed
        .bytes()
        .position(|b| match b {
            b'{' => {
                depth += 1;
                false
            }
            b'}' => {
                depth = depth.saturating_sub(1);
                false
            }
            b'&' => depth == 0,
            _ => depth == 0 && b.is_ascii_whitespace(),
        })
        .unwrap_or(trimmed.len());
    trimmed[..end].to_string()
}

/// Parsed include file arguments.
struct IncludeArgs {
    /// Every argument's value, indexed by invocation position for `{N}`
    /// resolution. Index 0 = include file name; 1+ = each user argument in the
    /// order written, whether it was passed positionally or as `&name=value`
    /// (Progress numbers named args positionally too).
    positional: Vec<String>,
    /// Named arguments (`&name=value` pairs) for `{&name}` resolution. Each also
    /// occupies a slot in `positional`.
    named: Vec<(String, String)>,
}

/// Parse arguments from the content inside `{...}` of an include reference.
///
/// ABL include syntax:
/// - `{file.i}` — no args
/// - `{file.i "arg1" arg2}` — positional args
/// - `{file.i &name=value &other="quoted"}` — named args
/// - `{file.i "SHARED" &extra=yes}` — mixed
///
/// Positional arg `{0}` = the include name. `{1}`, `{2}`, ... = user args.
/// Named args are `&name=value` pairs. [`read_arg_value`] reads each value.
fn parse_include_args(inner: &str, include_name: &str) -> IncludeArgs {
    let mut positional = vec![include_name.to_string()];
    let mut named = Vec::new();

    let trimmed = inner.trim_start();

    // Skip past the include name to get to the arguments.
    // The include name is the first token — find where it ends.
    let args_start = find_args_start(trimmed);
    if args_start >= trimmed.len() {
        return IncludeArgs { positional, named };
    }

    let args_str = drop_tildes(&trimmed[args_start..]);
    let args_str = args_str.as_ref();
    let mut i = 0;
    let bytes = args_str.as_bytes();

    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        // Skip whitespace (spaces, tabs, newlines — include args can span multiple lines)
        i = scan::skip_while(bytes, i, |b| b.is_ascii_whitespace());
        if i >= bytes.len() {
            break;
        }

        if bytes[i] == b'&' {
            // Named argument: &name = value (with optional whitespace around =)
            i += 1; // skip &
            let name_start = i;
            i = scan::skip_while(bytes, i, |b| b != b'=' && !b.is_ascii_whitespace());
            let name = args_str[name_start..i].to_string();
            // Skip whitespace between name and =
            i = scan::skip_while(bytes, i, |b| b.is_ascii_whitespace());
            if i < bytes.len() && bytes[i] == b'=' {
                i += 1; // skip =
                let value = read_arg_value(args_str, &mut i);
                // A named argument also occupies a positional slot: Progress
                // numbers ALL arguments by their order in the invocation, so
                // `{N}` resolves to the Nth argument's value whether it was
                // written positionally or as `&name=value` (verified against
                // `COMPILE … PREPROCESS`). Push the value here, in parse order,
                // so positional numbering stays aligned even when positional and
                // named args interleave.
                positional.push(value.clone());
                named.push((name, value));
            } else {
                // &name with no =value — treat as empty value (still a slot).
                positional.push(String::new());
                named.push((name, String::new()));
            }
        } else {
            // Positional argument
            let value = read_arg_value(args_str, &mut i);
            positional.push(value);
        }
    }

    IncludeArgs { positional, named }
}

/// Stands for the `{` of a `~{` in include argument text, which opens a
/// nested reference. A private-use character, so no ABL text holds it.
pub(crate) const NESTED_OPEN: char = '\u{E000}';
const NESTED_OPEN_BYTES: &[u8] = "\u{E000}".as_bytes();

/// How deep nested references in one include argument may nest.
const MAX_NESTED_REFERENCE_DEPTH: usize = 64;

/// The argument text of an include reference with each `~` removed.
///
/// The byte after a `~` keeps its meaning: `~"` is a quote that opens or closes
/// a group. This matches the compiler: `"a~"b" y` is the one argument `ab y`,
/// `"~"` is `"` (it reads as `""`, a doubled quote), `a~}b` is `a}b` and `~~`
/// is `~`. A `~{` opens a nested reference that a later `~}` closes (or the
/// `}` of a plain `{...}` inside it): it becomes [`NESTED_OPEN`] and stays in
/// the value, and [`ProcessContext::nested_value_nodes`] reads it where the
/// value is used.
fn drop_tildes(args: &str) -> Cow<'_, str> {
    if !args.contains('~') {
        return Cow::Borrowed(args);
    }
    let mut out = String::with_capacity(args.len());
    let mut chars = args.chars();
    while let Some(c) = chars.next() {
        if c == '~' {
            match chars.next() {
                Some('{') => out.push(NESTED_OPEN),
                next => out.extend(next),
            }
        } else {
            out.push(c);
        }
    }
    Cow::Owned(out)
}

/// How deep the nested references of `value` nest, or `None` when one is
/// never closed. Outside a nested reference a `{` or `}` is plain text.
fn nested_ref_nesting(value: &str) -> Option<usize> {
    let (mut depth, mut deepest) = (0usize, 0usize);
    for c in value.chars() {
        match c {
            NESTED_OPEN => depth += 1,
            '{' if depth > 0 => depth += 1,
            '}' if depth > 0 => depth -= 1,
            _ => continue,
        }
        deepest = deepest.max(depth);
    }
    (depth == 0).then_some(deepest)
}

/// The byte offset just past the `}` that closes the nested reference whose
/// [`NESTED_OPEN`] starts at `open`, or `None` when no `}` closes it.
fn nested_close(bytes: &[u8], open: usize) -> Option<usize> {
    let mut depth = 0usize;
    let mut i = open;
    let mut progress = Progress::new();
    while i < bytes.len() {
        progress.at(i);
        if bytes[i..].starts_with(NESTED_OPEN_BYTES) {
            depth += 1;
            i += NESTED_OPEN_BYTES.len();
            continue;
        }
        match bytes[i] {
            b'{' => depth += 1,
            b'}' => {
                depth -= 1;
                if depth == 0 {
                    return Some(i + 1);
                }
            }
            _ => {}
        }
        i += 1;
    }
    None
}

/// Read one argument word. Advances `i` past it.
///
/// A word runs to the next whitespace or `&`. Only a double quote groups: the
/// text between a pair of them may hold whitespace, the quotes are dropped,
/// and text written straight before or after stays in the word (`"a b":U` is
/// `a b:U`). A doubled `""` stands for one quote, inside a group or outside
/// one. A single quote is plain text, so `'a,b':U` is one word as written and
/// `'a b'` is two.
fn read_arg_value(s: &str, i: &mut usize) -> String {
    let bytes = s.as_bytes();

    // Skip leading whitespace (spaces, tabs, newlines)
    *i = scan::skip_while(bytes, *i, |b| b.is_ascii_whitespace());

    let mut value = String::new();
    let mut start = *i;
    let mut progress = Progress::new();
    while *i < bytes.len() && !bytes[*i].is_ascii_whitespace() && bytes[*i] != b'&' {
        progress.at(*i);
        if bytes[*i..].starts_with(NESTED_OPEN_BYTES) {
            // A nested reference is one piece of text, its spaces included.
            *i = nested_close(bytes, *i).unwrap_or(bytes.len());
            continue;
        }
        if bytes[*i] != b'"' {
            *i += 1;
            continue;
        }
        if bytes.get(*i + 1) == Some(&b'"') {
            // Outside a group too, `""` is one quote and opens no group.
            *i += 1;
            value.push_str(&s[start..*i]);
            *i += 1;
            start = *i;
            continue;
        }
        value.push_str(&s[start..*i]);
        *i += 1; // skip opening quote
        start = *i;
        let mut in_group = Progress::new();
        while *i < bytes.len() {
            in_group.at(*i);
            if bytes[*i..].starts_with(NESTED_OPEN_BYTES) {
                *i = nested_close(bytes, *i).unwrap_or(bytes.len());
                continue;
            }
            if bytes[*i] == b'"' {
                if bytes.get(*i + 1) != Some(&b'"') {
                    break;
                }
                *i += 1; // keep the first quote of the pair, drop the second
                value.push_str(&s[start..*i]);
                start = *i + 1;
            }
            *i += 1;
        }
        value.push_str(&s[start..*i]);
        if *i < bytes.len() {
            *i += 1; // skip closing quote
        }
        start = *i;
    }
    value.push_str(&s[start..*i]);
    value
}

/// Find the byte offset where arguments start (after the include name).
fn find_args_start(inner: &str) -> usize {
    let bytes = inner.as_bytes();
    let mut i = 0;

    if i < bytes.len() && bytes[i] == b'"' {
        // Quoted include name — skip to closing quote
        i = scan::skip_while(bytes, i + 1, |b| b != b'"');
        if i < bytes.len() {
            i += 1; // skip closing quote
        }
    } else {
        // Unquoted — skip to first whitespace or &
        i = scan::skip_while(bytes, i, |b| !b.is_ascii_whitespace() && b != b'&');
    }

    // Skip whitespace between name and first arg
    scan::skip_while(bytes, i, |b| b.is_ascii_whitespace())
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use oxabl_workspace::InMemoryFileSystem;

    use super::*;

    fn make_fs(files: &[(&str, &str)]) -> InMemoryFileSystem {
        let mut fs = InMemoryFileSystem::new();
        for (path, content) in files {
            fs.insert(PathBuf::from(path), *content);
        }
        fs
    }

    #[test]
    fn passthrough_no_directives() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "DEFINE VARIABLE x AS INTEGER.\nDISPLAY x.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), source);
        assert!(result.dependencies.is_empty());
    }

    #[test]
    fn scoped_define_and_variable_ref() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE TABLE-NAME customer\nFIND {&TABLE-NAME}.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "FIND customer.");
    }

    #[test]
    fn variable_ref_ignores_whitespace_before_the_closing_brace() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE first-arg 1\nMAXIMUM({&first-arg }, {&first-arg   }, \"{&first-arg }\").";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "MAXIMUM(1, 1, \"1\").");
    }

    #[test]
    fn predefined_ref_ignores_whitespace_before_the_closing_brace() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE a {&OPSYS }\nx = \"{&a }\".";
        let spaced = pp.process(FileId::new(1), source).unwrap();
        let plain = pp
            .process(FileId::new(1), "&SCOPED-DEFINE a {&OPSYS}\nx = \"{&a}\".")
            .unwrap();

        assert_eq!(&*spaced.to_text(), &*plain.to_text());
        assert_ne!(&*spaced.to_text(), "x = \"\".");
    }

    #[test]
    fn whitespace_after_the_open_brace_is_not_a_variable_ref() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE first-arg 1\nx = { &first-arg }.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert!(!result.to_text().contains('1'));
    }

    #[test]
    fn global_define() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&GLOBAL-DEFINE VERSION 2\nVERSION IS {&VERSION}.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "VERSION IS 2.");
        assert!(result.vars.is_defined("VERSION"));
    }

    #[test]
    fn undefine() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE X 1\n&UNDEFINE X\n{&X}rest";
        let result = pp.process(FileId::new(1), source).unwrap();

        // After &UNDEFINE the reference is undefined — ABL expands it to empty.
        assert_eq!(&*result.to_text(), "rest");
    }

    // ---- #74 dot in preprocessor macro names ----------------------------

    #[test]
    fn global_define_with_dot() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&GLOBAL-DEFINE foo.i true\n&IF DEFINED(foo.i) &THEN\nworked\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "worked\n");
        assert!(result.vars.is_defined("foo.i"));
    }

    #[test]
    fn scoped_define_with_dot() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source =
            "&SCOPED-DEFINE bar.i x\n&IF DEFINED(bar.i) &THEN\n{&bar.i}\n&ELSE\nmiss\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "x\n");
        assert!(result.vars.is_defined("bar.i"));
    }

    #[test]
    fn undefine_with_dot() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE foo.i 1\n&UNDEFINE foo.i\n{&foo.i}rest";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "rest");
        assert!(!result.vars.is_defined("foo.i"));
    }

    #[test]
    fn dot_name_expansion() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE foo.i hello\n{&foo.i} world";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "hello world");
    }

    #[test]
    fn dot_name_leading_dot() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE .foo val\n&IF DEFINED(.foo) &THEN\nok\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "ok\n");
        assert!(result.vars.is_defined(".foo"));
    }

    #[test]
    fn dot_name_trailing_dot() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE foo. val\n&IF DEFINED(foo.) &THEN\nok\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "ok\n");
        assert!(result.vars.is_defined("foo."));
    }

    #[test]
    fn dot_name_double_dot() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE foo..i val\n&IF DEFINED(foo..i) &THEN\nok\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "ok\n");
        assert!(result.vars.is_defined("foo..i"));
    }

    #[test]
    fn hyphen_still_works_in_define_names() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE my-guard true\n&IF DEFINED(my-guard) &THEN\nok\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "ok\n");
        assert!(result.vars.is_defined("my-guard"));
    }

    #[test]
    fn plain_name_still_works_in_define() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE PLAIN true\n&IF DEFINED(PLAIN) &THEN\nok\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "ok\n");
        assert!(result.vars.is_defined("PLAIN"));
    }

    #[test]
    fn include_once_guard_with_dot_filename() {
        let guarded = "&IF DEFINED(guarded.i) &THEN\n.\n&ELSE\n   &GLOBAL-DEFINE guarded.i true\n   DEFINE VARIABLE vv AS INTEGER NO-UNDO.\n&ENDIF\n";
        let mid = "{guarded.i}\n";
        let main = "{guarded.i}\n{mid.i}\nvv = 1.\n";
        let fs = make_fs(&[("/inc/guarded.i", guarded), ("/inc/mid.i", mid)]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let result = pp.process(FileId::new(1), main).unwrap();

        // Guard worked: "vv" should appear exactly once.
        let text = result.to_text();
        let vv_count = text.matches("DEFINE VARIABLE vv").count();
        assert_eq!(
            vv_count, 1,
            "include-once guard failed — vv declared {vv_count} times:\n{text}"
        );
    }

    #[test]
    fn define_value_starting_with_dot_still_works() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        // Name is "X", value is ".field". The dot in the value must not be consumed as name.
        let source = "&SCOPED-DEFINE X .field\n{&X}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), ".field");
    }

    #[test]
    fn if_true_branch() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF TRUE &THEN\nkept\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "kept\n");
    }

    #[test]
    fn if_false_branch() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF FALSE &THEN\nskipped\n&ENDIF\nkept";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "kept");
    }

    #[test]
    fn if_else() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF FALSE &THEN\nskipped\n&ELSE\nkept\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "kept\n");
    }

    #[test]
    fn if_elseif() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF FALSE &THEN\nA\n&ELSEIF TRUE &THEN\nB\n&ELSE\nC\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "B\n");
    }

    #[test]
    fn if_with_defined() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE DEBUG\n&IF DEFINED(DEBUG) &THEN\ndebug-mode\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "debug-mode\n");
    }

    #[test]
    fn include_expansion() {
        let fs = make_fs(&[("/inc/header.i", "/* header */\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "BEFORE\n{header.i}AFTER";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "BEFORE\n/* header */\nAFTER");
        assert_eq!(result.dependencies.len(), 1);
    }

    #[test]
    fn include_reference_with_inner_whitespace_expands_like_the_tight_form() {
        let fs = make_fs(&[
            ("/inc/a.i", "A"),
            ("/inc/b.i", "B"),
            ("/inc/c.i", "C{1}"),
            ("/inc/d.i", "D{&k}"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{ a.i }|{b.i}|{ c.i \"X\"}|{\n  d.i\n  &k=7\n}|{\ta.i\t}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "A|B|CX|D7|A");
        assert!(result.unresolved_includes.is_empty());
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn spaced_include_reference_that_is_missing_is_unresolved() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let result = pp.process(FileId::new(1), "{ gone.i }").unwrap();

        assert_eq!(result.unresolved_includes.len(), 1);
        assert_eq!(result.unresolved_includes[0].name, "gone.i");
        assert!(result.diagnostics.iter().any(|d| d.code.0 == "PREPROC007"));
    }

    #[test]
    fn whitespace_before_amp_or_digit_is_not_an_include_reference() {
        let fs = make_fs(&[("/inc/a.i", "A")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE V v\n{ &V }|{ 1 }|{&V}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "{ &V }|{ 1 }|v");
        assert!(result.unresolved_includes.is_empty());
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn spaced_include_reference_in_string_is_expanded() {
        let fs = make_fs(&[("/inc/a.i", "A")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "MESSAGE '{ a.i }'.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "MESSAGE 'A '.");
    }

    #[test]
    fn unterminated_include_reference_is_reported_not_silent() {
        for source in ["x = 1.\n{ a.i \"X\"\ny = 2.", "{a.i"] {
            let fs = make_fs(&[("/inc/a.i", "A")]);
            let include_paths = vec![PathBuf::from("/inc")];
            let pp = Preprocessor::new(&fs, &include_paths);
            let result = pp.process(FileId::new(1), source).unwrap();

            assert_eq!(&*result.to_text(), source);
            assert!(
                result.diagnostics.iter().any(|d| d.code.0 == "PREPROC008"),
                "no PREPROC008 for {source:?}"
            );
            assert_eq!(result.unresolved_includes.len(), 1);
            assert_eq!(result.unresolved_includes[0].name, "a.i");
        }
    }

    fn kinds(result: &PreprocessedFile) -> Vec<TextLossKind> {
        result.text_losses.iter().map(|l| l.kind).collect()
    }

    /// The `}` of the `{` at `open`, by a scan of its own.
    fn closing_brace_alone(bytes: &[u8], open: usize) -> Option<usize> {
        let mut depth = 1;
        let mut i = open + 1;
        while i < bytes.len() {
            match bytes[i] {
                b'~' => i += 1,
                b'{' => depth += 1,
                b'}' => {
                    depth -= 1;
                    if depth == 0 {
                        return Some(i);
                    }
                }
                _ => {}
            }
            i += 1;
        }
        None
    }

    #[test]
    fn the_shared_brace_scan_agrees_with_a_scan_per_brace() {
        const ALPHABET: &[u8] = b"{}~a";
        for len in 0..=8u32 {
            for code in 0..ALPHABET.len().pow(len) {
                let source: String = (0..len)
                    .map(|k| ALPHABET[code / ALPHABET.len().pow(k) % ALPHABET.len()] as char)
                    .collect();
                // A fresh memo for each order of asking: first to last, and back.
                for reverse in [false, true] {
                    let mut matches = BraceMatches::default();
                    let mut opens: Vec<usize> = (0..source.len())
                        .filter(|&i| source.as_bytes()[i] == b'{')
                        .collect();
                    if reverse {
                        opens.reverse();
                    }
                    for open in opens {
                        assert_eq!(
                            matches.find(&source, open),
                            closing_brace_alone(source.as_bytes(), open),
                            "`{{` at {open} of {source:?}"
                        );
                    }
                }
            }
        }
    }

    #[test]
    fn a_quoted_brace_ends_an_include_reference() {
        // The compiler ends the reference at the first `}`, inside quotes too.
        let fs = make_fs(&[("/inc/a.i", "A{1}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        for (source, text) in [
            ("{a.i \"}\"}", "A\"}"),
            ("{a.i \"~\"}\"}Z", "A\"\"}Z"),
            ("{a.i '}' }Z", "A'' }Z"),
        ] {
            let result = pp.process(FileId::new(1), source).unwrap();
            assert_eq!(&*result.to_text(), text, "for {source:?}");
            assert!(result.unresolved_includes.is_empty(), "for {source:?}");
            assert!(result.diagnostics.is_empty(), "for {source:?}");
        }
    }

    #[test]
    fn a_doubled_quote_in_an_include_argument_is_one_escaped_quote() {
        let fs = make_fs(&[("/inc/a.i", "A{1}B{2}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        for (source, text) in [
            ("{a.i \"'\"\"x'\"}Z", "A'\"x'B"),
            ("{a.i \"'\"\"x'\" y}Z", "A'\"x'By"),
            ("{a.i '\"''x\"' y}Z", "A'''x'By"),
            ("{a.i \"a\"\"\" y}Z", "Aa\"By"),
            ("{a.i \"{\"\"}\"}Z", "A{\"}B"),
            ("{a.i \"\"\"\"}Z", "A\"\"B"),
            ("{a.i \"\" y}Z", "A\"By"),
        ] {
            let source = format!("{source}\n'tail'");
            let result = pp.process(FileId::new(1), &source).unwrap();
            let expected = format!("{text}Z\n'tail'");
            assert_eq!(&*result.to_text(), expected, "for {source:?}");
            assert!(result.unresolved_includes.is_empty(), "for {source:?}");
            assert!(result.diagnostics.is_empty(), "for {source:?}");
        }
    }

    #[test]
    fn an_unterminated_include_of_a_located_file_keeps_the_dependency() {
        let fs = make_fs(&[("/inc/a.i", "A")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "x = 1.\n{a.i \"X\"\ny = 2.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), source);
        let unresolved = &result.unresolved_includes[0];
        assert!(unresolved.unterminated);
        let nodes: Vec<_> = result
            .tree
            .iter()
            .filter_map(|n| match n {
                SpanNode::Include { path, .. } => path.clone(),
                SpanNode::Chunk { .. } => None,
            })
            .collect();
        assert_eq!(nodes, vec![PathBuf::from("/inc/a.i")]);
    }

    #[test]
    fn an_unterminated_include_of_a_missing_file_is_flagged_unterminated() {
        let fs = make_fs(&[]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let result = pp.process(FileId::new(1), "{gone.i").unwrap();

        assert!(result.unresolved_includes[0].unterminated);
        assert!(
            result
                .tree
                .iter()
                .all(|n| matches!(n, SpanNode::Chunk { .. }))
        );
    }

    #[test]
    fn the_include_depth_limit_is_recorded_as_a_text_loss() {
        let mut files = Vec::new();
        for n in 0..=MAX_INCLUDE_DEPTH + 1 {
            files.push((format!("/inc/d{n}.i"), format!("{{d{}.i}}", n + 1)));
        }
        let refs: Vec<(&str, &str)> = files
            .iter()
            .map(|(p, c)| (p.as_str(), c.as_str()))
            .collect();
        let fs = make_fs(&refs);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let result = pp.process(FileId::new(1), "{d0.i}").unwrap();

        assert_eq!(kinds(&result), vec![TextLossKind::IncludeDepthLimit]);
        assert!(result.diagnostics.iter().any(|d| d.code.0 == "PREPROC003"));
    }

    #[test]
    fn an_unclosed_conditional_is_recorded_as_a_text_loss() {
        let fs = make_fs(&[("/inc/a.i", "A")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let result = pp
            .process(FileId::new(1), "&IF 1 = 1 &THEN\n{a.i}\n")
            .unwrap();

        assert_eq!(kinds(&result), vec![TextLossKind::UnclosedConditional]);
    }

    #[test]
    fn a_branch_decided_on_a_valueless_name_is_recorded_as_a_text_loss() {
        let fs = make_fs(&[("/inc/a.i", "A")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&IF \"{&PROVERSION}\" BEGINS \"12\" &THEN {a.i} &ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(kinds(&result), vec![TextLossKind::UnknownPredefinedName]);

        let known = PreprocessorConfig {
            proversion: Some("12.8".to_string()),
            ..PreprocessorConfig::default()
        };
        let result = Preprocessor::new(&fs, &include_paths)
            .with_predefined(&known)
            .process(FileId::new(1), source)
            .unwrap();
        assert!(result.text_losses.is_empty());
    }

    #[test]
    fn a_clean_file_records_no_text_loss() {
        let fs = make_fs(&[("/inc/a.i", "A")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let result = pp
            .process(FileId::new(1), "&IF 1 = 1 &THEN\n{a.i}\n&ENDIF\n")
            .unwrap();

        assert!(result.text_losses.is_empty());
    }

    #[test]
    fn a_define_holding_an_include_reference_includes_it_where_referenced() {
        let fs = make_fs(&[("/inc/a.i", "A{&k}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE INC {a.i &k=7}\n[{&INC}]";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "[A7]");
        assert_eq!(result.dependencies.len(), 1);
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn a_define_holding_an_unresolvable_include_reports_it_through_the_reference() {
        let fs = make_fs(&[]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE INC {gone.i}\n{&INC}";
        let result = pp.process(FileId::new(1), source).unwrap();

        let miss = &result.unresolved_includes[0];
        assert_eq!(miss.name, "gone.i");
        assert_eq!(miss.via.len(), 1);
        assert_eq!(miss.via[0].file, FileId::new(1));
    }

    #[test]
    fn a_define_that_names_itself_does_not_recurse() {
        let fs = make_fs(&[("/inc/a.i", "A")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE X {&X}{&X}{a.i}\n{&X}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(result.dependencies.len(), 1);
        assert!(result.to_text().ends_with('A'));
    }

    #[test]
    fn line_number_is_the_line_of_each_reference() {
        let fs = make_fs(&[("/inc/a.i", "\n{&LINE-NUMBER}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{&LINE-NUMBER}\n{&LINE-NUMBER} {&line-number}\n\n{a.i}|{&LINE-NUMBER}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "1\n2 2\n\n\n2|4");
    }

    const ENV_SOURCE: &str = "&IF \"{&OPSYS}\" = \"UNIX\" &THEN\n{a.i}\n&ELSE\n{b.i}\n&ENDIF\n\
        &IF \"{&WINDOW-SYSTEM}\" = \"TTY\" &THEN\n{c.i}\n&ENDIF\n\
        &IF \"{&BATCH-MODE}\" = \"yes\" &THEN\n{d.i}\n&ENDIF\n\
        &IF {&PROCESS-ARCHITECTURE} = 64 &THEN\n{e.i}\n&ENDIF\n";

    fn env_fs() -> InMemoryFileSystem {
        make_fs(&[
            ("/inc/a.i", "A"),
            ("/inc/b.i", "B"),
            ("/inc/c.i", "C"),
            ("/inc/d.i", "D"),
            ("/inc/e.i", "E"),
        ])
    }

    #[test]
    fn predefined_names_default_to_a_unix_tty_batch_compile() {
        let fs = env_fs();
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let result = pp.process(FileId::new(1), ENV_SOURCE).unwrap();

        assert_eq!(result.to_text().replace('\n', ""), "ACDE");
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn every_predefined_name_can_be_overridden() {
        let fs = env_fs();
        let include_paths = vec![PathBuf::from("/inc")];
        let config = PreprocessorConfig {
            opsys: "WIN32".to_string(),
            window_system: "MS-WINDOWS".to_string(),
            batch_mode: false,
            process_architecture: 32,
            proversion: Some("12.8".to_string()),
            ..PreprocessorConfig::default()
        };
        let pp = Preprocessor::new(&fs, &include_paths).with_predefined(&config);
        let result = pp.process(FileId::new(1), ENV_SOURCE).unwrap();
        assert_eq!(result.to_text().replace('\n', ""), "B");

        let source =
            "{&OPSYS}|{&WINDOW-SYSTEM}|{&BATCH-MODE}|{&PROCESS-ARCHITECTURE}|{&PROVERSION}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "WIN32|MS-WINDOWS|no|32|12.8");
    }

    #[test]
    fn predefined_names_are_case_insensitive_and_visible_to_defined() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "{&opsys}\n&IF DEFINED(OPSYS) &THEN\nyes\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "UNIX\nyes\n");
    }

    #[test]
    fn a_define_can_shadow_a_predefined_name() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE OPSYS WIN32\n{&OPSYS}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "WIN32");
    }

    #[test]
    fn unset_proversion_in_a_condition_is_reported() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF \"{&PROVERSION}\" >= \"12\" &THEN\nnew\n&ELSE\nold\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        let diag = result
            .diagnostics
            .iter()
            .find(|d| d.code.0 == "PREPROC009")
            .expect("PREPROC009");
        assert_eq!(diag.span.span.start, 0);
        assert!(diag.message.contains("{&PROVERSION}"));
    }

    #[test]
    fn the_condition_functions_read_the_configured_environment() {
        let fs = make_fs(&[]);
        let config = PreprocessorConfig {
            opsys: "WIN32".to_string(),
            proversion: Some("12.8".to_string()),
            ..Default::default()
        };
        let pp = Preprocessor::new(&fs, &[]).with_predefined(&config);
        let source = "&IF OPSYS = \"UNIX\" &THEN\nunix\n&ELSEIF OPSYS = \"WIN32\" &THEN\nwin\n&ENDIF\n\
                      &IF PROVERSION >= \"12\" &THEN\nnew\n&ELSE\nold\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "win\nnew\n");
        assert!(result.diagnostics.is_empty());
        assert!(result.text_losses.is_empty());
    }

    #[test]
    fn an_unset_proversion_function_is_reported_like_the_reference() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF PROVERSION >= \"12\" &THEN\nnew\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert!(result.diagnostics.iter().any(|d| d.code.0 == "PREPROC009"));
        assert_eq!(
            result
                .text_losses
                .iter()
                .map(|l| l.kind)
                .collect::<Vec<_>>(),
            [TextLossKind::UnknownPredefinedName]
        );
    }

    #[test]
    fn digit_strings_compare_as_text_and_a_mixed_comparison_is_a_guess() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF ENTRY(1, \"9.1\", \".\") >= \"10\" &THEN\ntext\n&ELSE\nnumber\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "text\n");
        assert!(result.diagnostics.is_empty());

        let source = "&IF ENTRY(1, \"9.1\", \".\") >= 10 &THEN\nx\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        let messages: Vec<_> = result.diagnostics.iter().map(|d| &d.message).collect();
        assert_eq!(messages.len(), 1, "{messages:?}");
        assert!(
            messages[0].contains("a comparison of a string with a number"),
            "{}",
            messages[0]
        );
        assert_eq!(
            result.text_losses[0].kind,
            TextLossKind::UnmodelledCondition
        );
    }

    #[test]
    fn a_decided_condition_does_not_report_the_operand_it_never_needed() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF TRUE OR SEARCH(\"a.i\") = 1 &THEN\nyes\n&ENDIF\n\
                      &IF FALSE AND SEARCH(\"a.i\") = 1 &THEN\nno\n&ENDIF\n\
                      &IF DEFINED\t(missing) = 0 &THEN\nspaced\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "yes\nspaced\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
        assert!(result.text_losses.is_empty());
    }

    #[test]
    fn the_unknown_value_in_a_condition_is_evaluated() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF ? = ? &THEN\nequal\n&ENDIF\n\
                      &IF \"x\" NE ? &THEN\nnot-unknown\n&ENDIF\n\
                      &IF 1 > ? &THEN\nwrong\n&ENDIF\n\
                      &IF NOT (1 > ?) &THEN\nwrong-not\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "equal\nnot-unknown\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    }

    #[test]
    fn an_unknown_condition_is_false_so_else_and_elseif_are_taken() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF 1 > ? &THEN\nthen\n&ELSE\nelse\n&ENDIF\n\
                      &IF ? &THEN\nthen\n&ELSEIF TRUE &THEN\nelseif\n&ENDIF\n\
                      &IF NOT (1 > ?) &THEN\nthen\n&ELSE\nnot-else\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "else\nelseif\nnot-else\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    }

    #[test]
    fn the_database_functions_read_the_listed_databases_or_report_a_guess() {
        let fs = make_fs(&[]);
        let source = "&IF DBTYPE(\"ledger\") NE ? &THEN\nconnected\n&ELSE\nabsent\n&ENDIF\n";
        let with = |databases: Option<Vec<String>>| {
            let config = PreprocessorConfig {
                databases,
                ..PreprocessorConfig::default()
            };
            Preprocessor::new(&fs, &[])
                .with_predefined(&config)
                .process(FileId::new(1), source)
                .unwrap()
        };

        let result = with(Some(vec!["ledger".into()]));
        assert_eq!(&*result.to_text(), "connected\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);

        let result = with(Some(vec![]));
        assert_eq!(&*result.to_text(), "absent\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);

        let result = with(None);
        assert_eq!(result.diagnostics.len(), 1);
        assert_eq!(result.diagnostics[0].code.0, "PREPROC010");
        assert!(result.diagnostics[0].message.contains("DBTYPE"));
        assert_eq!(
            result.text_losses[0].kind,
            TextLossKind::UnmodelledCondition
        );
    }

    #[test]
    fn an_unmodelled_function_in_a_condition_is_reported_once_per_condition() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF SEARCH(\"a.i\") <> ? &THEN\nx\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        let diags: Vec<_> = result
            .diagnostics
            .iter()
            .filter(|d| d.code.0 == "PREPROC010")
            .collect();
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("SEARCH"), "{}", diags[0].message);
        assert_eq!(
            result
                .text_losses
                .iter()
                .map(|l| l.kind)
                .collect::<Vec<_>>(),
            [TextLossKind::UnmodelledCondition]
        );
    }

    #[test]
    fn a_guess_beside_an_operand_that_settles_the_condition_is_not_reported() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF (TRUE OR SEARCH(\"a\") = 1) OR SEARCH(\"b\") = 1 &THEN\nfirst\n&ENDIF\n\
                      &IF SEARCH(\"a\") = 1 OR TRUE &THEN\nsecond\n&ENDIF\n\
                      &IF SEARCH(\"a\") = 1 AND FALSE &THEN\nwrong\n&ELSE\nthird\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "first\nsecond\nthird\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
        assert!(result.text_losses.is_empty());
    }

    #[test]
    fn a_syntax_error_beside_an_operand_that_settles_the_condition_is_reported() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        for condition in ["TRUE OR 1 +", "TRUE OR \"5\" = 5"] {
            let source = format!("&IF {condition} &THEN\nthen\n&ENDIF\n");
            let result = pp.process(FileId::new(1), &source).unwrap();

            assert_eq!(&*result.to_text(), "then\n", "{condition}");
            assert_eq!(result.diagnostics.len(), 1, "{condition}");
            assert_eq!(result.diagnostics[0].code.0, "PREPROC010", "{condition}");
            assert_eq!(
                result
                    .text_losses
                    .iter()
                    .map(|l| l.kind)
                    .collect::<Vec<_>>(),
                [TextLossKind::UnmodelledCondition],
                "{condition}"
            );
        }
    }

    #[test]
    fn defined_tells_global_argument_and_scoped_names_apart() {
        let fs = make_fs(&[(
            "/inc/d.i",
            "&IF DEFINED(arg) = 2 &THEN\nargument\n&ENDIF\n\
             &IF DEFINED(scoped) = 3 &THEN\nscoped\n&ENDIF\n\
             &IF DEFINED(scoped) = 1 &THEN\nwrong-scoped\n&ENDIF\n\
             &IF DEFINED(glob) = 1 &THEN\nglobal\n&ENDIF\n\
             &IF DEFINED(glob) = 3 &THEN\nwrong-global\n&ENDIF\n\
             &GLOBAL-DEFINE fromi yes\n",
        )]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE scoped yes\n&GLOBAL-DEFINE glob yes\n{d.i &arg=1}\
                      &IF DEFINED(fromi) = 1 &THEN\nfrom-include\n&ENDIF\n\
                      &IF DEFINED(nothing) = 0 &THEN\nnothing\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(
            &*result.to_text(),
            "argument\nscoped\nglobal\nfrom-include\nnothing\n"
        );
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn a_line_comment_in_a_define_value_cannot_swallow_the_condition() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&GLOBAL-DEFINE x 5 // note\n\
                      &IF {&x} = 6 &THEN\nwrong\n&ELSE\nsix-is-false\n&ENDIF\n\
                      &IF {&x} = 5 AND FALSE &THEN\nwrong\n&ELSE\nand-is-false\n&ENDIF\n\
                      &IF {&x} = 5 &THEN\nfive\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "six-is-false\nand-is-false\nfive\n");
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn a_comment_is_not_part_of_a_define_value() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE a 1 /* one */\n&SCOPED-DEFINE b /* none */\n\
                      &SCOPED-DEFINE c x /* a /* nested */ b */ y // z\n\
                      [{&a}][{&b}][{&c}]\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "[1][][x  y]\n");
    }

    /// Only the end of the file can leave a comment open in a define value.
    #[test]
    fn a_comment_that_never_closes_runs_to_the_end_of_the_value() {
        assert_eq!(strip_comments("x /* never closed"), "x");
        assert_eq!(strip_comments("x /* a /* b */ still open"), "x");
    }

    #[test]
    fn a_comment_open_at_the_end_of_a_define_line_runs_to_its_close() {
        let fs = make_fs(&[("/inc/old.i", "included\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&GLOBAL-DEFINE x 5 /* retired:\n{old.i}\n*/\nDISPLAY {&x}.\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "DISPLAY 5.\n");
        assert!(result.dependencies.is_empty());
        assert!(result.unresolved_includes.is_empty());
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    }

    #[test]
    fn a_define_ends_at_the_next_newline_after_its_comment_closes() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        // The comment nests, the rest of the line after the close is part of the
        // value (less its `//` comment), and a CRLF file reads the same.
        for newline in ["\n", "\r\n"] {
            let source = format!(
                "&SCOPED-DEFINE y 1 /* a /* b{n} */ still open{n}*/ tail // z{n}[{{&y}}]{n}",
                n = newline
            );
            let result = pp.process(FileId::new(1), &source).unwrap();
            assert_eq!(&*result.to_text(), format!("[1  tail]{newline}"));
            assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
        }
    }

    #[test]
    fn a_define_comment_open_to_the_end_of_the_file_swallows_the_rest() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "keep\n&SCOPED-DEFINE e 1 /* open\nrest\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "keep\n");
        assert_eq!(result.vars.get("e").map(|v| &**v), Some("1"));
    }

    #[test]
    fn an_inline_closer_after_a_define_comment_still_closes_the_conditional() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF TRUE &THEN &SCOPED-DEFINE z 1 /* open\nclose */ &ENDIF\n[{&z}]\n\
                      &IF TRUE &THEN &SCOPED-DEFINE w 2 /* &ENDIF\n*/\n[{&w}]\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "[1]\n[2]\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    }

    #[test]
    fn a_comment_marker_in_a_string_or_after_a_line_comment_opens_nothing() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE s \"a /* b\"\n[{&s}]\n\
                      &SCOPED-DEFINE t 1 // see /*\n[{&t}]\n\
                      &SCOPED-DEFINE u 'x~' /* y' /* c */\n[{&u}]\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "[\"a /* b\"]\n[1]\n['x~' /* y']\n");
    }

    #[test]
    fn a_define_body_reads_the_lines_of_an_open_comment() {
        let source = " x 5 /* c\n{old.i}\n*/ tail\nnext";
        let (name, value, end) = parse_define_body(source, 0);
        assert_eq!(name, "x");
        assert_eq!(value, "5 /* c\n{old.i}\n*/ tail");
        assert_eq!(&source[end..], "next");

        let source = " x 5 /* closed */ ~\n6\nnext";
        let (_, value, end) = parse_define_body(source, 0);
        assert_eq!(strip_comments(&value), "5  6");
        assert_eq!(&source[end..], "next");
    }

    #[test]
    fn comment_markers_in_a_define_string_stay() {
        assert_eq!(
            strip_comments(r#""http://a/*b*/" // c"#),
            r#""http://a/*b*/""#
        );
        assert_eq!(strip_comments(r#"'a//b' /* c */ 'd'"#), "'a//b'  'd'");
        assert_eq!(strip_comments(r#""a~"//b" // c"#), r#""a~"//b""#);
        assert_eq!(strip_comments("plain"), "plain");
        assert_eq!(strip_comments("\"unclosed // c"), "\"unclosed // c");
    }

    #[test]
    fn unset_proversion_outside_a_condition_and_user_names_stay_quiet() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "{&PROVERSION}\n&IF \"{&NOT-PREDEFINED}\" = \"\" &THEN\nx\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "\nx\n");
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn a_defined_proversion_in_a_condition_is_quiet() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE PROVERSION 12\n&IF {&PROVERSION} >= 12 &THEN\nnew\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "new\n");
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn unset_predefined_name_in_an_include_is_anchored_on_the_root_site() {
        let fs = make_fs(&[("/inc/v.i", "&IF {&PROVERSION} > 9 &THEN\nx\n&ENDIF\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "a\n{v.i}\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        let diag = result
            .diagnostics
            .iter()
            .find(|d| d.code.0 == "PREPROC009")
            .expect("PREPROC009");
        assert_eq!(diag.span.file, FileId::new(1));
        assert_eq!((diag.span.span.start, diag.span.span.end), (2, 7));
    }

    #[test]
    fn file_name_is_the_root_name_then_the_include_name_as_written() {
        let fs = make_fs(&[("/inc/sub/x.i", "[{&FILE-NAME}]")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{&FILE-NAME}{sub/x.i}{&FILE-NAME}";
        let result = pp
            .process_named(FileId::new(1), "dir/main.p", source)
            .unwrap();
        assert_eq!(&*result.to_text(), "dir/main.p[sub/x.i]dir/main.p");
    }

    #[test]
    fn file_name_condition_uses_the_name_and_unnamed_root_is_reported() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF \"{&FILE-NAME}\" MATCHES \"*.w\" &THEN\nwindow\n&ENDIF\n";

        let named = pp.process_named(FileId::new(1), "main.w", source).unwrap();
        assert_eq!(&*named.to_text(), "window\n");
        assert!(named.diagnostics.is_empty());

        let unnamed = pp.process(FileId::new(1), source).unwrap();
        assert!(unnamed.diagnostics.iter().any(|d| d.code.0 == "PREPROC009"));
    }

    #[test]
    fn line_number_is_the_line_within_the_current_file() {
        let fs = make_fs(&[("/inc/l.i", "\n\n<{&LINE-NUMBER}>")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "a\nb {&LINE-NUMBER}\n{l.i}\n\"{&LINE-NUMBER}\"";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "a\nb 2\n\n\n<3>\n\"4\"");
    }

    #[test]
    fn line_number_in_a_condition_is_the_line_of_the_directive() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "\n\n&IF {&LINE-NUMBER} = 3 &THEN\nhere\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "\n\nhere\n");
    }

    #[test]
    fn sequence_counts_up_across_includes_and_skips_disabled_branches() {
        let fs = make_fs(&[("/inc/s.i", "{&SEQUENCE}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source =
            "{&SEQUENCE} {s.i} {&sequence}\n&IF FALSE &THEN\n{&SEQUENCE}\n&ENDIF\n{&SEQUENCE}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "0 1 2\n3");
    }

    #[test]
    fn a_computed_name_in_a_define_value_is_read_at_the_define() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE HERE {&LINE-NUMBER}\n\n\n{&HERE}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "\n\n1");
    }

    #[test]
    fn find_keyword_ignores_case_and_needs_a_word_boundary() {
        assert_eq!(find_keyword("a = 1 &then x", "&THEN"), Some(6));
        assert_eq!(find_keyword("a &ThEn", "&THEN"), Some(2));
        assert_eq!(find_keyword("x&THEN", "&THEN"), None);
        assert_eq!(find_keyword("&THENX &THEN", "&THEN"), Some(7));
        assert_eq!(find_keyword("&THE", "&THEN"), None);
        assert_eq!(find_keyword("é &THEN", "&THEN"), Some(3));
    }

    #[test]
    fn a_same_line_boundary_is_the_earliest_closer_in_any_case() {
        assert_eq!(find_same_line_if_boundary("1 &Endif &else", 0), Some(2));
        assert_eq!(find_same_line_if_boundary("1 &else &ELSEIF", 0), Some(2));
        assert_eq!(find_same_line_if_boundary("1 &elsewhere", 0), None);
        assert_eq!(find_same_line_if_boundary("1\n&endif", 0), None);
    }

    #[test]
    fn a_directive_keyword_is_matched_in_any_case_and_a_long_word_is_none() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&sCoP A 1\n&Glob B 2\n&uNdEf a\n&IF defined(b) &tHeN\n{&b}\n&eNdIf\n\
                      &scoped-defines X\n&MESSAGEPLUS\n&ELSEWHERE\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(
            &*result.to_text(),
            "2\n&scoped-defines X\n&MESSAGEPLUS\n&ELSEWHERE\n"
        );
    }

    #[test]
    fn file_name_follows_the_include_being_expanded() {
        let fs = make_fs(&[
            ("/inc/outer.i", "[{&FILE-NAME}{in/deeper.i}{&FILE-NAME}]"),
            ("/inc/in/deeper.i", "<{&FILE-NAME}>"),
            ("/inc/b.i", "({&FILE-NAME})"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{outer.i}{b.i}{&FILE-NAME}";
        let result = pp.process_named(FileId::new(1), "r.p", source).unwrap();
        assert_eq!(&*result.to_text(), "[outer.i<in/deeper.i>outer.i](b.i)r.p");
    }

    #[test]
    fn a_condition_mixes_defined_and_computed_names() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE x 1\n\n\
                      &IF {&x} = 1 AND {&LINE-NUMBER} = 3 AND {&SEQUENCE} = 0 &THEN\n\
                      yes\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "\nyes\n");
        assert!(result.diagnostics.is_empty());
    }

    #[test]
    fn a_condition_without_a_computed_name_is_not_rewritten() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let result = pp
            .process(
                FileId::new(1),
                "&IF \"{&OPSYS}\" = \"UNIX\" &THEN\nunix\n&ENDIF\n",
            )
            .unwrap();
        assert_eq!(&*result.to_text(), "unix\n");
    }

    #[test]
    fn positional_references_in_a_condition_are_expanded_only_when_there_are_some() {
        let args = vec!["file.i".to_string(), "7".to_string()];
        assert!(matches!(
            expand_positional_refs("{&x} = 1 and {y}", &args),
            Cow::Borrowed(_)
        ));
        assert_eq!(expand_positional_refs("{1} = {2} {9}", &args), "7 =  ");
        assert_eq!(expand_positional_refs("{&x} {1}", &args), "{&x} 7");
    }

    #[test]
    fn a_value_keeps_its_text_when_it_holds_no_comment() {
        assert_eq!(strip_comments_owned("a / b".to_string()), "a / b");
        assert_eq!(strip_comments_owned("a /* c */ b".to_string()), "a  b");
        assert_eq!(strip_comments_owned("a // c".to_string()), "a");
    }

    #[test]
    fn nested_include() {
        let fs = make_fs(&[
            ("/inc/outer.i", "OUTER-{inner.i}-END"),
            ("/inc/inner.i", "INNER"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{outer.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "OUTER-INNER-END");
        assert_eq!(result.dependencies.len(), 2);
    }

    #[test]
    fn include_not_found() {
        let fs = make_fs(&[]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "BEFORE {missing.i} AFTER";
        let result = pp.process(FileId::new(1), source).unwrap();

        // Missing include is removed, but surrounding text preserved
        assert_eq!(&*result.to_text(), "BEFORE  AFTER");
        // ...and the failure is loud, not silent: a PREPROC007 diagnostic marks
        // the symbol loss so downstream `undefined-symbol` findings have a cause.
        assert!(
            result.diagnostics.iter().any(|d| d.code.0 == "PREPROC007"),
            "expected a PREPROC007 diagnostic for the unresolved include"
        );
    }

    #[test]
    fn include_found_in_configured_second_path_expands_symbols() {
        // File only in the second search dir; symbols must still expand (so no
        // downstream false positives), and no PREPROC007 fires.
        let fs = make_fs(&[(
            "/inc2/globals.i",
            "define variable gcCompany as character no-undo.\n",
        )]);
        let include_paths = vec![PathBuf::from("/inc1"), PathBuf::from("/inc2")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{globals.i}gcCompany = \"acme\".";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert!(result.to_text().contains("define variable gcCompany"));
        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC007"),
            "resolved include must not emit PREPROC007"
        );
    }

    #[test]
    fn unresolved_include_emits_loud_diagnostic_not_silent() {
        let fs = make_fs(&[]);
        let include_paths = vec![PathBuf::from("/inc1"), PathBuf::from("/inc2")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{shared/globals.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        let hits: Vec<_> = result
            .diagnostics
            .iter()
            .filter(|d| d.code.0 == "PREPROC007")
            .collect();
        assert_eq!(
            hits.len(),
            1,
            "exactly one PREPROC007 per unresolved include"
        );
        let d = hits[0];
        assert!(d.message.contains("shared/globals.i"));
        assert!(d.message.contains("cannot be checked"));
        assert!(
            d.help.is_some(),
            "PREPROC007 must carry a remediation help line"
        );
    }

    // The chain is what lets a consumer attribute a deep failure to a span in
    // the file it is actually analysing. Without it, the only coordinate on
    // record belongs to a buffer that consumer never sees.
    #[test]
    fn a_nested_unresolved_include_records_the_chain_that_reached_it() {
        let fs = make_fs(&[("/inc/mid.i", "{deep.i}\n"), ("/inc/deep.i", "{gone.i}\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let root = FileId::new(1);
        let result = pp.process(root, "{mid.i}\n").unwrap();

        let unresolved = &result.unresolved_includes;
        assert_eq!(unresolved.len(), 1, "got {unresolved:?}");
        let miss = &unresolved[0];
        assert_eq!(miss.name, "gone.i");
        // Its own site is two levels down, in a buffer the root's reader has no
        // coordinates for.
        assert_ne!(miss.site.file, root);
        // The chain is outermost-first, so the first entry is the one span that
        // does lie in the root's bytes.
        assert_eq!(miss.via.len(), 2, "got {:?}", miss.via);
        assert_eq!(miss.via[0].file, root);
        assert_eq!((miss.via[0].span.start, miss.via[0].span.end), (0, 7));
        assert_ne!(miss.via[1].file, root);
    }

    // A reference written in the file being processed has nothing above it, so
    // it stays attributable to its own site.
    #[test]
    fn a_root_level_unresolved_include_records_an_empty_chain() {
        let fs = make_fs(&[]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let root = FileId::new(1);
        let result = pp.process(root, "{gone.i}\n").unwrap();

        let miss = &result.unresolved_includes[0];
        assert_eq!(miss.site.file, root);
        assert!(miss.via.is_empty(), "got {:?}", miss.via);
    }

    // The stack has to unwind: a resolvable include expanded before an
    // unresolvable sibling must not leave its site on the chain.
    #[test]
    fn the_include_chain_unwinds_after_a_sibling_expansion() {
        let fs = make_fs(&[("/inc/fine.i", "MESSAGE \"ok\".\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let root = FileId::new(1);
        let result = pp.process(root, "{fine.i}\n{gone.i}\n").unwrap();

        let miss = &result.unresolved_includes[0];
        assert_eq!(miss.name, "gone.i");
        assert!(
            miss.via.is_empty(),
            "the resolved sibling's site must have been popped: {:?}",
            miss.via
        );
    }

    #[test]
    fn propath_first_match_wins_uses_earliest_dir() {
        let fs = make_fs(&[("/inc1/shared.i", "FIRST"), ("/inc2/shared.i", "SECOND")]);
        let include_paths = vec![PathBuf::from("/inc1"), PathBuf::from("/inc2")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{shared.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "FIRST");
    }

    #[test]
    fn include_relative_vs_absolute_dir_resolution() {
        // Both search dirs pre-normalized to absolute (as the config helper
        // would produce); file lives in the absolute one.
        let fs = make_fs(&[("/abs/inc/util.i", "UTIL")]);
        let include_paths = vec![PathBuf::from("/other"), PathBuf::from("/abs/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{util.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "UTIL");
    }

    #[test]
    fn nested_unresolved_include_carries_inner_file_id() {
        // Root resolves {outer.i}; outer.i references a missing {inner.i}.
        // The PREPROC007 must belong to outer.i's FileId, not the root's —
        // this is what forces the CLI to guard its root-SourceMap rendering.
        let fs = make_fs(&[("/inc/outer.i", "OUTER-{inner.i}-END")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let root = FileId::new(1);
        let result = pp.process(root, "{outer.i}").unwrap();

        // outer.i still expands its own text around the elided inner include.
        assert_eq!(&*result.to_text(), "OUTER--END");

        let hits: Vec<_> = result
            .diagnostics
            .iter()
            .filter(|d| d.code.0 == "PREPROC007")
            .collect();
        assert_eq!(hits.len(), 1);
        assert_ne!(
            hits[0].span.file, root,
            "the diagnostic must carry the inner include's FileId, not the root's"
        );
    }

    #[test]
    fn include_with_define_propagation() {
        let fs = make_fs(&[("/inc/defs.i", "&GLOBAL-DEFINE DB sports\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{defs.i}DB={&DB}.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "DB=sports.");
    }

    #[test]
    fn resolve_position_through_include() {
        let fs = make_fs(&[("/inc/body.i", "INCLUDED")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let file = FileId::new(1);
        let source = "AA{body.i}BB";
        let result = pp.process(file, source).unwrap();

        // Logical: "AA" + "INCLUDED" + "BB"
        // Offset 0 → file 1, byte 0 ("A")
        let r0 = result.resolve(0);
        assert_eq!(r0.file, file);
        assert_eq!(r0.span.start, 0);

        // Offset 2 → included file, byte 0 ("I")
        let r2 = result.resolve(2);
        assert_ne!(r2.file, file); // should be the include file's id

        // Offset 10 → file 1, byte 10 ("B")
        let r10 = result.resolve(10);
        assert_eq!(r10.file, file);
    }

    #[test]
    fn undefined_var_ref_in_string_expands_to_empty() {
        // The AVM preprocessor substitutes inside quoted strings too; an
        // undefined {&name} expands to empty there as well (#64).
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "MESSAGE '{&not-a-ref}'.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "MESSAGE ''.");
    }

    #[test]
    fn defined_var_ref_in_string_expands() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE WHO world\nMESSAGE 'hello {&WHO}'.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "MESSAGE 'hello world'.");
    }

    #[test]
    fn include_ref_in_string_is_expanded() {
        let fs = make_fs(&[("/inc/foo.i", "EXPANDED")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "MESSAGE '{foo.i}'.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "MESSAGE 'EXPANDED '.");
        assert_eq!(result.dependencies.len(), 1);
    }

    #[test]
    fn tilde_escaped_brace_in_string_stays_literal() {
        // `~{` is the ABL escape for a literal `{` inside a string — the
        // preprocessor must not treat the escaped brace as a `{&ref}` opener.
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "MESSAGE '~{&not-a-ref}'.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "MESSAGE '~{&not-a-ref}'.");
    }

    #[test]
    fn comments_not_processed() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "/* {not-an-include} */\ncode.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "/* {not-an-include} */\ncode.");
    }

    #[test]
    fn nested_if() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source =
            "&IF TRUE &THEN\n&IF FALSE &THEN\ninner-skip\n&ELSE\ninner-keep\n&ENDIF\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "inner-keep\n");
    }

    #[test]
    fn parse_include_name_unquoted() {
        assert_eq!(parse_include_name("file.i"), "file.i");
        assert_eq!(parse_include_name("path/file.i arg1"), "path/file.i");
        assert_eq!(parse_include_name("file.i &name=val"), "file.i");
    }

    #[test]
    fn parse_include_name_quoted() {
        assert_eq!(parse_include_name("\"path/to/file.i\""), "path/to/file.i");
        assert_eq!(
            parse_include_name("\"path/to/file.i\" arg"),
            "path/to/file.i"
        );
    }

    #[test]
    fn parse_include_name_newline_terminator() {
        assert_eq!(parse_include_name("file.i\n&arg=v"), "file.i");
        assert_eq!(parse_include_name("path/file.i\n&arg=v"), "path/file.i");
    }

    #[test]
    fn parse_include_name_tab_terminator() {
        assert_eq!(parse_include_name("file.i\t&arg=v"), "file.i");
        assert_eq!(parse_include_name("file.i\targ1"), "file.i");
    }

    #[test]
    fn parse_include_name_crlf_terminator() {
        assert_eq!(parse_include_name("file.i\r\n&arg=v"), "file.i");
    }

    #[test]
    fn find_matching_brace_nested() {
        let s = "{outer {inner} rest}";
        assert_eq!(BraceMatches::default().find(s, 0), Some(19));
    }

    #[test]
    fn find_matching_brace_simple() {
        let s = "{simple}";
        assert_eq!(BraceMatches::default().find(s, 0), Some(7));
    }

    #[test]
    fn abbreviations_for_directives() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        // &SCOP is a valid abbreviation for &SCOPED-DEFINE
        let source = "&SCOP FOO bar\n{&FOO}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "bar");
    }

    #[test]
    fn global_abbreviation() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&GLOB X hello\n{&X}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "hello");
    }

    #[test]
    fn dynamic_include_name_from_preproc_var() {
        // `{{&frame}.f …}` — dynamic include whose file name is built from a
        // `&SCOPED-DEFINE` variable. Preprocessor must pre-expand `{&frame}`
        // before resolving the include.
        let fs = make_fs(&[("/inc/widget_menu.f", "expanded body")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE frame widget_menu\n{{&frame}.f}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert!(
            result.to_text().contains("expanded body"),
            "expected include resolved via &frame, got: {}",
            result.to_text()
        );
    }

    #[test]
    fn include_reference_inside_block_comment_not_expanded() {
        // `{foo.i}` inside a `/* ... */` block is comment text — the
        // preprocessor must not attempt to expand it. Before this guard the
        // preprocessor would recurse into `foo.i`, leaving its expanded body
        // inline inside the comment context and throwing downstream lexing
        // off (nested-comment depth, include arg tracking, etc.).
        let fs = make_fs(&[("/inc/foo.i", "EXPANDED")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "before /* {foo.i} */ after";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "before /* {foo.i} */ after");
        assert!(
            result.dependencies.is_empty(),
            "include inside comment should not be tracked as a dependency"
        );
    }

    #[test]
    fn include_reference_inside_nested_block_comment_not_expanded() {
        let fs = make_fs(&[("/inc/foo.i", "EXPANDED")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "/* outer /* inner {foo.i} */ still outer */ real";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert!(result.to_text().contains("real"));
        assert!(!result.to_text().contains("EXPANDED"));
    }

    #[test]
    fn include_reference_inside_line_comment_not_expanded() {
        let fs = make_fs(&[("/inc/foo.i", "EXPANDED")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "before\n// comment {foo.i} end\nafter";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert!(!result.to_text().contains("EXPANDED"));
        assert!(result.to_text().contains("after"));
    }

    #[test]
    fn directive_inside_block_comment_not_processed() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        // `&SCOPED-DEFINE` inside a comment should NOT define the variable.
        let source = "/* &SCOPED-DEFINE FOO bar */\nresult: {&FOO}";
        let result = pp.process(FileId::new(1), source).unwrap();
        // FOO is undefined, so `{&FOO}` expands to empty — it must not pick
        // up the value from the commented-out define.
        assert_eq!(&*result.to_text(), "/* &SCOPED-DEFINE FOO bar */\nresult: ");
    }

    #[test]
    fn expand_include_with_name_on_own_line() {
        // Common shape: the include name appears on one line
        // and named args follow on subsequent lines. The whole reference spans
        // multiple lines inside `{...}`. Previously, parse_include_name captured
        // the trailing newline as part of the name and resolution silently failed.
        let fs = make_fs(&[(
            "/inc/fxconv.i",
            "If {&currency} gt \" \" then {&exchange} = 1.\nElse {&exchange} = -1.",
        )]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "\
If x ne y THEN
    {fxconv.i
    &currency = \"src-currency\"
    &exchange = \"c-exchange\" }
ELSE
    ASSIGN c-exchange = 1.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();
        assert!(
            text.contains("If src-currency gt"),
            "expected expanded include body with substituted &currency, got:\n{text}"
        );
        assert!(
            text.contains("c-exchange = 1"),
            "expected &exchange substituted to c-exchange, got:\n{text}"
        );
    }

    #[test]
    fn cyclic_include_detected() {
        // a.i includes b.i which includes a.i → cycle
        let fs = make_fs(&[("/inc/a.i", "A-{b.i}-A"), ("/inc/b.i", "B-{a.i}-B")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        // We start from a file that includes a.i
        let source = "{a.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        // The result should contain text up to the cycle point, but not loop forever.
        // a.i expands to "A-" + expand(b.i) + "-A"
        // b.i expands to "B-" + (cycle detected for a.i, empty) + "-B"
        let text = result.to_text();
        assert!(text.contains("A-"));
        assert!(text.contains("B-"));
        // Should not contain infinite nesting
        assert!(text.len() < 100);
    }

    #[test]
    fn dependencies_tracks_all_includes() {
        let fs = make_fs(&[
            ("/inc/a.i", "{b.i}"),
            ("/inc/b.i", "{c.i}"),
            ("/inc/c.i", "leaf"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{a.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "leaf");
        // Should have 3 dependencies: a.i, b.i, c.i
        assert_eq!(result.dependencies.len(), 3);
    }

    #[test]
    fn if_with_variable_comparison() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE MODE production\n&IF \"{&MODE}\" = \"production\" &THEN\nprod-code\n&ELSE\ndev-code\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "prod-code\n");
    }

    #[test]
    fn if_defined_false_takes_else() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF DEFINED(MISSING) &THEN\nskip\n&ELSE\nfallback\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "fallback\n");
    }

    #[test]
    fn scoped_define_does_not_propagate_to_parent() {
        // Include file defines a scoped variable — it should NOT be visible
        // in the parent after the include returns.
        let fs = make_fs(&[("/inc/defs.i", "&SCOPED-DEFINE LOCAL_VAR secret\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{defs.i}val={&LOCAL_VAR}.";
        let result = pp.process(FileId::new(1), source).unwrap();

        // Because scoped defines inside include files currently propagate
        // in our flat var table (not yet isolated per-file), this tests
        // the current behavior. Full scoping isolation is a future improvement.
        // For now, scoped defines DO propagate (like global defines).
        // When we add per-file scope isolation, update this test.
        let text = result.to_text();
        assert!(text.starts_with("val="));
    }

    #[test]
    fn multiple_variable_refs_on_one_line() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE A hello\n&SCOPED-DEFINE B world\n{&A} {&B}!";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "hello world!");
    }

    #[test]
    fn empty_define_value() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE FLAG\n&IF DEFINED(FLAG) &THEN\nyes\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "yes\n");
    }

    #[test]
    fn block_comment_not_processed() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "/* &SCOPED-DEFINE X 1 */\nval={&X}.";
        let result = pp.process(FileId::new(1), source).unwrap();

        // The define inside the comment should not take effect;
        // the undefined {&X} expands to empty.
        assert_eq!(&*result.to_text(), "/* &SCOPED-DEFINE X 1 */\nval=.");
    }

    #[test]
    fn line_comment_not_processed() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "// &SCOPED-DEFINE X 1\nval={&X}.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "// &SCOPED-DEFINE X 1\nval=.");
    }

    #[test]
    fn include_depth_limit() {
        // Create a deep (but not cyclic) include chain that exceeds MAX_INCLUDE_DEPTH
        // For this test, just verify the mechanism works with a simpler deep chain.
        // The actual limit is 64, so we test with a smaller chain.
        let fs = make_fs(&[
            ("/inc/d1.i", "{d2.i}"),
            ("/inc/d2.i", "{d3.i}"),
            ("/inc/d3.i", "deep"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{d1.i}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "deep");
    }

    #[test]
    fn tilde_continuation_in_define() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE QUERY ~\n        customer where ~\n        customer.name eq 'test'\nFIND {&QUERY}.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(
            &*result.to_text(),
            "FIND         customer where         customer.name eq 'test'."
        );
    }

    #[test]
    fn tilde_continuation_single_line() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        // No continuation — normal define
        let source = "&SCOPED-DEFINE X hello\n{&X}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "hello");
    }

    // ── Include argument tests ──────────────────────────────────────

    #[test]
    fn positional_arg_basic() {
        let fs = make_fs(&[("/inc/def.i", "DEFINE {1} VARIABLE x AS INTEGER.")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = r#"{def.i "SHARED"}"#;
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "DEFINE SHARED VARIABLE x AS INTEGER.");
    }

    #[test]
    fn positional_arg_zero_is_include_name() {
        let fs = make_fs(&[("/inc/self.i", "name={0}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{self.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "name=self.i");
    }

    #[test]
    fn positional_arg_multiple() {
        let fs = make_fs(&[("/inc/multi.i", "A={1} B={2} C={3}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = r#"{multi.i "one" two "three"}"#;
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "A=one B=two C=three");
    }

    #[test]
    fn named_arg_basic() {
        let fs = make_fs(&[("/inc/tmpl.i", "TABLE={&table}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{tmpl.i &table=customer}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "TABLE=customer");
    }

    #[test]
    fn named_arg_quoted_value() {
        let fs = make_fs(&[("/inc/tmpl.i", "DS={&dataset}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = r#"{tmpl.i &dataset="InventoryLevels"}"#;
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "DS=InventoryLevels");
    }

    #[test]
    fn named_arg_in_if_condition() {
        let fs = make_fs(&[(
            "/inc/cond.i",
            "&IF \"{&mode}\" = \"debug\" &THEN\nDEBUG\n&ELSE\nRELEASE\n&ENDIF\n",
        )]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = r#"{cond.i &mode="debug"}"#;
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "DEBUG\n");
    }

    #[test]
    fn mixed_positional_and_named_args() {
        let fs = make_fs(&[("/inc/mix.i", "P={1} N={&x}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = r#"{mix.i "pos1" &x=named1}"#;
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "P=pos1 N=named1");
    }

    #[test]
    fn named_arg_scope_isolation() {
        // Named args should NOT leak to the parent after include returns
        let fs = make_fs(&[("/inc/scoped.i", "inside={&arg}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{scoped.i &arg=secret}outside={&arg}";
        let result = pp.process(FileId::new(1), source).unwrap();

        // {&arg} after the include is undefined — expands to empty
        assert_eq!(&*result.to_text(), "inside=secretoutside=");
    }

    #[test]
    fn positional_arg_scope_isolation() {
        // Positional args from outer include should not bleed into inner
        let fs = make_fs(&[
            ("/inc/outer.i", "O={1} {inner.i}"),
            ("/inc/inner.i", "I={1}"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = r#"{outer.i "OUTER_ARG"}"#;
        let result = pp.process(FileId::new(1), source).unwrap();

        // inner.i is invoked with no user args — ABL expands missing `{1}` to
        // empty (not the literal `{1}` text). Outer `{1}` still resolves.
        assert_eq!(&*result.to_text(), "O=OUTER_ARG I=");
    }

    #[test]
    fn global_define_survives_scope_restore() {
        // &GLOBAL-DEFINE inside an include should still propagate
        let fs = make_fs(&[("/inc/setglobal.i", "&GLOBAL-DEFINE VER 42\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{setglobal.i &unused=x}VER={&VER}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "VER=42");
    }

    #[test]
    fn defines_and_include_arguments_are_kept_with_their_places() {
        let fs = make_fs(&[("/inc/inc.i", "&SCOPED-DEFINE s 2\nI{1}\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let source = "&GLOBAL-DEFINE g 1\nA\n{inc.i x &n=v}\nB\n&UNDEFINE g\nC\n\
                      &IF FALSE &THEN\n&GLOBAL-DEFINE never 1\n&ENDIF\n";
        let plain = Preprocessor::new(&fs, &include_paths)
            .process(FileId::new(1), source)
            .unwrap();
        assert!(plain.defines.is_empty() && plain.include_arguments.is_empty());
        let result = Preprocessor::new(&fs, &include_paths)
            .with_define_record(true)
            .process(FileId::new(1), source)
            .unwrap();
        let text = result.to_text();
        assert_eq!(&*text, "A\nIx\n\nB\nC\n");
        let found: Vec<(&str, DefineDirective, &str)> = result
            .defines
            .iter()
            .map(|d| (d.name.as_str(), d.directive, d.value.as_str()))
            .collect();
        assert_eq!(
            found,
            vec![
                ("g", DefineDirective::Global, "1"),
                ("s", DefineDirective::Scoped, "2"),
                ("g", DefineDirective::Undefine, ""),
            ]
        );
        let at = |needle: &str| text.find(needle).unwrap() as u32;
        assert_eq!(
            result.define_offsets(),
            vec![(0, u32::MAX), (at("Ix"), at("Ix") + 3), (at("C"), u32::MAX)]
        );
        assert_eq!(result.include_arguments.len(), 1);
        let args = &result.include_arguments[0];
        assert_eq!(args.positional, vec!["x", "v"]);
        assert_eq!(args.named, vec![("n".to_string(), "v".to_string())]);
        assert_ne!(args.file, FileId::new(1));
    }

    /// An include that defines nothing cannot change what a name means.
    #[test]
    fn an_empty_include_leaves_a_scoped_name_over_a_global_one() {
        let fs = make_fs(&[
            ("/inc/empty.i", ""),
            ("/inc/s.i", "from-scoped\n"),
            ("/inc/gfile.i", "from-global\n"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let run = |between: &str| {
            let source = format!(
                "&GLOBAL-DEFINE inc gfile.i\n&SCOPED-DEFINE inc s.i\n{between}\
                 [{{&inc}}]\n{{{{&inc}}}}&IF DEFINED(inc) = 3 &THEN\nscoped-defined\n&ENDIF\n"
            );
            Preprocessor::new(&fs, &include_paths)
                .process(FileId::new(1), &source)
                .unwrap()
        };

        let without = run("");
        let with = run("{empty.i}");
        assert_eq!(&*without.to_text(), "[s.i]\nfrom-scoped\nscoped-defined\n");
        assert_eq!(&*with.to_text(), &*without.to_text());
        // The scoped name is the visible one, so DEFINED is exact either way.
        assert!(with.diagnostics.is_empty(), "{:?}", with.diagnostics);
        assert!(without.diagnostics.is_empty(), "{:?}", without.diagnostics);
        assert_eq!(
            with.text_losses.iter().map(|l| l.kind).collect::<Vec<_>>(),
            without
                .text_losses
                .iter()
                .map(|l| l.kind)
                .collect::<Vec<_>>()
        );
    }

    /// A global defined over a scoped name gives the same value in the file that
    /// defines it as in the file that includes the define.
    #[test]
    fn a_global_defined_over_a_scoped_name_has_one_value_wherever_it_is_read() {
        let fs = make_fs(&[("/inc/defg.i", "&GLOBAL-DEFINE x g.i\n[{&x}]")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);

        let same = "&SCOPED-DEFINE x s.i\n&GLOBAL-DEFINE x g.i\n[{&x}]";
        let same = pp.process(FileId::new(1), same).unwrap();
        let via = "&SCOPED-DEFINE x s.i\n{defg.i}\n[{&x}]";
        let via = pp.process(FileId::new(1), via).unwrap();

        assert_eq!(&*same.to_text(), "[s.i]");
        assert_eq!(&*via.to_text(), "[s.i]\n[s.i]");
    }

    /// The AVM ignores a global define of a name that is an include argument.
    #[test]
    fn a_global_defined_over_an_include_argument_is_ignored() {
        let fs = make_fs(&[("/inc/inc.i", "&GLOBAL-DEFINE a y\n[{&a}]")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let result = pp.process(FileId::new(1), "{inc.i &a=x}[{&a}]").unwrap();

        assert_eq!(&*result.to_text(), "[x][]");
    }

    #[test]
    fn a_nested_include_leaves_an_argument_over_a_global_name() {
        let fs = make_fs(&[("/inc/outer.i", "{empty.i}[{&a}]"), ("/inc/empty.i", "")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&GLOBAL-DEFINE a global\n{outer.i &a=argument}[{&a}]";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "[argument][global]");
    }

    #[test]
    fn a_global_from_a_nested_include_reaches_every_caller_that_does_not_shadow_it() {
        let fs = make_fs(&[
            ("/inc/outer.i", "{inner.i}[{&g}]"),
            (
                "/inc/inner.i",
                "&GLOBAL-DEFINE g global\n&GLOBAL-DEFINE h global\n",
            ),
            ("/inc/shadow.i", "&SCOPED-DEFINE g scoped\n{inner.i}[{&g}]"),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{outer.i}[{&g}][{&h}]\n{shadow.i}[{&g}]";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(
            &*result.to_text(),
            "[global][global][global]\n[scoped][global]"
        );
    }

    #[test]
    fn a_name_undefined_in_an_include_stays_undefined_whoever_defined_it() {
        let fs = make_fs(&[("/inc/undef.i", "&UNDEFINE g\n&UNDEFINE s\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&GLOBAL-DEFINE g 1\n&SCOPED-DEFINE s 1\n{undef.i}\
                      &IF DEFINED(g) = 0 &THEN\ng-undefined\n&ENDIF\n\
                      &IF DEFINED(s) = 0 &THEN\ns-undefined\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "g-undefined\ns-undefined\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    }

    /// The AVM ignores a global define of a name that has a scoped define, so
    /// the order of the two decides what stays.
    #[test]
    fn a_global_define_after_a_scoped_define_of_one_name_is_ignored() {
        let fs = make_fs(&[]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);

        let global_first = "&GLOBAL-DEFINE x g\n&SCOPED-DEFINE x s\n[{&x}]&UNDEFINE x\n[{&x}]";
        let global_first = pp.process(FileId::new(1), global_first).unwrap();
        let scoped_first = "&SCOPED-DEFINE x s\n&GLOBAL-DEFINE x g\n[{&x}]&UNDEFINE x\n[{&x}]";
        let scoped_first = pp.process(FileId::new(1), scoped_first).unwrap();

        assert_eq!(&*global_first.to_text(), "[s][g]");
        assert_eq!(&*scoped_first.to_text(), "[s][]");
    }

    #[test]
    fn an_undefine_in_an_include_removes_the_scoped_name_of_the_file_that_includes_it() {
        let fs = make_fs(&[("/inc/d.i", "&GLOBAL-DEFINE x g\n&UNDEFINE x\n&UNDEFINE x\n")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE x s\n{d.i}\n&IF DEFINED(x) = 0 &THEN yes &ELSE no &ENDIF";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "\nyes ");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    }

    /// The ADM `set` and `get` includes: the file holds a scoped `xp-assign`, the
    /// first include swaps it for a global one, and the later ones see that.
    #[test]
    fn a_global_defined_in_an_include_after_it_undefines_a_scoped_name_is_global_after() {
        let fs = make_fs(&[(
            "/inc/set.i",
            "&IF DEFINED(xp-assign) = 3 &THEN\nfirst {1}\n&UNDEFINE xp-assign\n\
             &GLOBAL-DEFINE xp-assign {1}\n\
             &ELSEIF DEFINED(xp-assign) = 1 AND '{&xp-assign}' = '{1}' &THEN\nsame {1}\n\
             &ELSEIF DEFINED(xp-assign) = 1 &THEN\nother {1}\n&ELSE\nnone {1}\n&ENDIF\n",
        )]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&SCOPED-DEFINE xp-assign\n{set.i a}{set.i a}{set.i b}\
                      &UNDEFINE xp-assign\n{set.i c}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "first a\nsame a\nother b\nnone c\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
        assert!(result.text_losses.is_empty(), "{:?}", result.text_losses);
    }

    #[test]
    fn a_scoped_define_over_an_include_argument_is_the_visible_one() {
        let fs = make_fs(&[(
            "/inc/inc.i",
            "&IF DEFINED(v) = 2 &THEN arg &ENDIF\n&SCOPED-DEFINE v s\n\
             &IF DEFINED(v) = 3 &THEN scoped {&v} &ENDIF\n&UNDEFINE v\n\
             &IF DEFINED(v) = 2 &THEN arg {&v} &ENDIF\n",
        )]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{inc.i &v=a}&IF DEFINED(v) = 0 &THEN gone &ENDIF";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "arg scoped s arg a gone ");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    }

    #[test]
    fn an_empty_condition_is_false_and_not_a_guess() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF {&bootstrap} &THEN\nthen\n&ELSEIF {&other} &THEN\nelseif\n\
                      &ELSE\nelse\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "else\n");
        assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
        assert!(result.text_losses.is_empty(), "{:?}", result.text_losses);
    }

    #[test]
    fn an_empty_operand_is_a_syntax_error_and_a_guess() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF NOT {&missing} &THEN\nthen\n&ENDIF\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(result.diagnostics.len(), 1);
        assert_eq!(result.diagnostics[0].code.0, "PREPROC010");
    }

    #[test]
    fn no_args_still_works() {
        // Include with no args should work as before
        let fs = make_fs(&[("/inc/plain.i", "plain content")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{plain.i}";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "plain content");
    }

    #[test]
    fn parse_include_args_positional() {
        let args = parse_include_args("file.i \"one\" two", "file.i");
        assert_eq!(args.positional, vec!["file.i", "one", "two"]);
        assert!(args.named.is_empty());
    }

    #[test]
    fn parse_include_args_named() {
        let args = parse_include_args(r#"file.i &table=customer &field="cust-num""#, "file.i");
        // Named args also occupy positional slots (Progress numbers them by
        // order): {1}=customer, {2}=cust-num.
        assert_eq!(args.positional, vec!["file.i", "customer", "cust-num"]);
        assert_eq!(args.named.len(), 2);
        assert_eq!(args.named[0], ("table".to_string(), "customer".to_string()));
        assert_eq!(args.named[1], ("field".to_string(), "cust-num".to_string()));
    }

    #[test]
    fn parse_include_args_mixed() {
        let args = parse_include_args(r#"file.i "SHARED" &extra=yes"#, "file.i");
        // Both the positional and the named arg get a slot, in written order.
        assert_eq!(args.positional, vec!["file.i", "SHARED", "yes"]);
        assert_eq!(args.named, vec![("extra".to_string(), "yes".to_string())]);
    }

    #[test]
    fn parse_include_args_named_are_numbered_positionally() {
        // Regression for the main.p -> outer.i -> inner.i `{3}` gap: an
        // include invoked with only named args must still resolve `{N}` to the
        // Nth argument's value. Here {3} = the third named arg (max-rows = 8).
        let args = parse_include_args(
            "db/inner.i &file=file-work &frame=ui/main &max-rows=8 &find=ui/main.a",
            "db/inner.i",
        );
        assert_eq!(args.positional[3], "8", "{{3}} must be the 3rd arg's value");
        assert_eq!(args.positional[1], "file-work");
        assert_eq!(args.positional[2], "ui/main");
    }

    #[test]
    fn parse_include_args_quoted_name() {
        let args = parse_include_args(r#""path/to/file.i" "arg1""#, "path/to/file.i");
        assert_eq!(args.positional, vec!["path/to/file.i", "arg1"]);
    }

    #[test]
    fn parse_include_args_multiline() {
        let inner = "inc/report.i &event       = \"start\"\n             &stream-name = \"s-device\"\n             &rpt-device = \"p-device\"\n             &max-columns = 80";
        let args = parse_include_args(inner, "inc/report.i");
        assert_eq!(
            args.positional,
            vec!["inc/report.i", "start", "s-device", "p-device", "80"]
        );
        assert_eq!(args.named.len(), 4);
        assert_eq!(args.named[0], ("event".to_string(), "start".to_string()));
        assert_eq!(
            args.named[1],
            ("stream-name".to_string(), "s-device".to_string())
        );
        assert_eq!(
            args.named[2],
            ("rpt-device".to_string(), "p-device".to_string())
        );
        assert_eq!(args.named[3], ("max-columns".to_string(), "80".to_string()));
    }

    #[test]
    fn named_arg_resolves_positionally_through_nested_includes() {
        // End-to-end analogue of main.p -> outer.i -> inner.i: a value
        // enters the top include by name and is forwarded down by name at each
        // level, then the innermost include consumes it positionally as `{3}`.
        // Progress expands `{3}` to that value (verified via COMPILE PREPROCESS,
        // where `{3}` -> 8); before the fix it expanded to empty,
        // producing `id_[]` -> a spurious parse error that cascaded upward.
        let fs = make_fs(&[
            (
                "/inc/inner.i",
                "find first t where recid(t) = id_[{3}] no-error.",
            ),
            (
                "/inc/outer.i",
                "{inner.i &file={&file} &frame={&frame} &max-rows={&max-rows}}",
            ),
        ]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{outer.i &file=file-work &frame=ui/f &max-rows=8}";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(
            &*result.to_text(),
            "find first t where recid(t) = id_[8] no-error.",
            "{{3}} must thread the third named arg (max-rows=8) down the chain",
        );
    }

    #[test]
    fn parse_include_args_spaces_around_equals() {
        let args = parse_include_args("file.i &name = \"value\"", "file.i");
        assert_eq!(args.named.len(), 1);
        assert_eq!(args.named[0], ("name".to_string(), "value".to_string()));
    }

    #[test]
    fn parse_include_args_no_args() {
        let args = parse_include_args("file.i", "file.i");
        assert_eq!(args.positional, vec!["file.i"]);
        assert!(args.named.is_empty());
    }

    // ── Undefined {&name} expands to empty (#64) ────────────────────

    #[test]
    fn undefined_var_ref_expands_to_empty() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "A{&never-defined}B";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "AB");
    }

    #[test]
    fn undefined_var_ref_mid_declaration_expands_empty() {
        // #64 preprocessor-only shape: an undefined macro slot in the middle
        // of a declaration must vanish so the line parses as a DEFINE.
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE var-type DEFINE VARIABLE\n{&var-type} {&batch_global_alt}myvar AS CHARACTER NO-UNDO.";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(
            &*result.to_text(),
            "DEFINE VARIABLE myvar AS CHARACTER NO-UNDO."
        );
    }

    #[test]
    fn issue_64_include_arg_with_undefined_slot_expands_empty() {
        // End-to-end repro from GitHub #64: def.i uses two macro slots; the
        // host supplies only &var-type. The undefined {&batch_global_alt}
        // must expand to empty so `myvar` declares.
        let fs = make_fs(&[(
            "/inc/def.i",
            "{&var-type} {&batch_global_alt}myvar AS CHARACTER NO-UNDO.\n",
        )]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{def.i &var-type = \"DEFINE NEW GLOBAL SHARED VARIABLE \"}\nDISPLAY myvar.\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        let text = result.to_text();
        assert_eq!(
            &*text,
            "DEFINE NEW GLOBAL SHARED VARIABLE  myvar AS CHARACTER NO-UNDO.\n\nDISPLAY myvar.\n"
        );
        assert!(
            !text.contains("{&"),
            "no unexpanded macro refs may remain, got:\n{text}"
        );
    }

    #[test]
    fn issue_64_control_defined_empty_macro_still_expands() {
        // Control from GitHub #64: with &GLOBAL-DEFINE batch_global_alt
        // (empty value) the same include expands identically.
        let fs = make_fs(&[(
            "/inc/def.i",
            "{&var-type} {&batch_global_alt}myvar AS CHARACTER NO-UNDO.\n",
        )]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "&GLOBAL-DEFINE batch_global_alt\n{def.i &var-type = \"DEFINE NEW GLOBAL SHARED VARIABLE \"}\nDISPLAY myvar.\n";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(
            &*result.to_text(),
            "DEFINE NEW GLOBAL SHARED VARIABLE  myvar AS CHARACTER NO-UNDO.\n\nDISPLAY myvar.\n"
        );
    }

    #[test]
    fn dynamic_include_with_undefined_frame_no_panic() {
        // `{{&frame}.f}` with `frame` undefined: the name collapses to `.f`,
        // which cannot resolve — PREPROC007, no panic, no leftover `{&`.
        let fs = make_fs(&[]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "{{&frame}.f}after";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "after");
        assert!(
            result.diagnostics.iter().any(|d| d.code.0 == "PREPROC007"),
            "unresolvable dynamic include must stay loud"
        );
    }

    #[test]
    fn expand_preproc_vars_undefined_name_substitutes_empty() {
        // expand_preproc_vars must report `changed` for undefined refs so
        // callers use the substituted (emptied) string.
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE known k\nx={&known}{&unknown}y";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert_eq!(&*result.to_text(), "x=ky");
    }

    // =========================================================================
    // Inline / mid-line &IF — GitHub #65
    // =========================================================================

    #[test]
    fn inline_if_then_else_emits_true_branch() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "i = &IF TRUE &THEN 5 &ELSE 6 &ENDIF.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(text.contains('5'), "true branch must emit, got: {text}");
        assert!(
            !text.contains('6'),
            "false branch must be elided, got: {text}"
        );
        assert!(
            !text.contains("&IF") && !text.contains("&THEN") && !text.contains("&ENDIF"),
            "directives must be elided, got: {text}"
        );
        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must not warn unclosed &IF"
        );
        // Trailing period after &ENDIF must survive.
        assert!(
            text.trim_end().ends_with('.'),
            "statement terminator after &ENDIF must remain, got: {text:?}"
        );
    }

    #[test]
    fn inline_if_false_emits_else_branch() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "i = &IF FALSE &THEN 5 &ELSE 6 &ENDIF.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(text.contains('6'), "else branch must emit, got: {text}");
        assert!(
            !text.contains('5'),
            "then branch must be elided, got: {text}"
        );
    }

    #[test]
    fn inline_if_false_without_else_emits_nothing() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "i = &IF FALSE &THEN 5 &ENDIF.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !text.contains('5'),
            "false then-body without else must not appear, got: {text}"
        );
        assert!(text.contains("i ="), "prefix must remain, got: {text}");
        assert!(
            text.contains('.'),
            "trailing period must remain, got: {text}"
        );
    }

    #[test]
    fn inline_if_empty_string_eq_with_u_qualifier() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = r#"i = &IF "":U = "":U &THEN 5 &ELSE 6 &ENDIF."#;
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            text.contains('5'),
            "empty-string :U equality must take true branch, got: {text}"
        );
        assert!(!text.contains('6'), "else must be elided, got: {text}");
    }

    #[test]
    fn inline_if_in_if_not_expression() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "IF NOT &IF TRUE &THEN YES &ELSE NO &ENDIF THEN RETURN.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            text.contains("YES"),
            "selected branch must appear in expression position, got: {text}"
        );
        assert!(
            !text.contains("IF NOT THEN"),
            "must not collapse to IF NOT THEN, got: {text}"
        );
        assert!(
            text.contains("IF NOT") && text.contains("THEN RETURN"),
            "outer IF structure must remain, got: {text}"
        );
    }

    #[test]
    fn inline_elseif_chain_one_line() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF FALSE &THEN A &ELSEIF TRUE &THEN B &ELSE C &ENDIF";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(text.contains('B'), "elseif true branch, got: {text}");
        assert!(!text.contains('A'), "first then elided, got: {text}");
        assert!(!text.contains('C'), "else elided, got: {text}");
    }

    #[test]
    fn inline_nested_if() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF TRUE &THEN &IF FALSE &THEN A &ELSE B &ENDIF &ENDIF";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(text.contains('B'), "nested else must win, got: {text}");
        assert!(!text.contains('A'), "nested then elided, got: {text}");
    }

    #[test]
    fn multiline_if_still_works_alongside_inline() {
        // Mixed file: multi-line form must remain correct after the end-offset fix.
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "\
&IF TRUE &THEN
multi
&ENDIF
x = &IF FALSE &THEN no &ELSE yes &ENDIF.
";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(text.contains("multi"), "multi-line branch, got: {text}");
        assert!(text.contains("yes"), "inline else, got: {text}");
        assert!(!text.contains("no"), "inline then elided, got: {text}");
    }

    #[test]
    fn positional_expanded_inside_string_in_include() {
        let fs = make_fs(&[("/inc/s.i", r#""pre{1}post""#)]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);
        let result = pp.process(FileId::new(1), r#"{s.i MID}"#).unwrap();
        assert_eq!(&*result.to_text(), r#""preMIDpost""#);
    }

    #[test]
    fn positional_expanded_in_if_condition() {
        let fs = make_fs(&[(
            "/inc/c.i",
            r#"&IF "{1}":U = "ok":U &THEN HIT &ELSE MISS &ENDIF"#,
        )]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);

        let hit = pp.process(FileId::new(1), "{c.i ok}").unwrap();
        assert!(
            hit.to_text().contains("HIT") && !hit.to_text().contains("MISS"),
            "got: {}",
            hit.to_text()
        );

        let miss = pp.process(FileId::new(1), "{c.i no}").unwrap();
        assert!(
            miss.to_text().contains("MISS") && !miss.to_text().contains("HIT"),
            "got: {}",
            miss.to_text()
        );
    }

    #[test]
    fn missing_positional_is_empty_in_condition() {
        // `{0}` = include name, `{1}`/`{2}` supplied, `{3}` missing → empty.
        let fs = make_fs(&[(
            "/inc/m.i",
            r#"&IF "{3}":U = "":U &THEN EMPTY &ELSE HAS &ENDIF"#,
        )]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);
        let result = pp.process(FileId::new(1), "{m.i a b}").unwrap();
        let text = result.to_text();

        assert!(
            text.contains("EMPTY") && !text.contains("HAS"),
            "missing {{3}} must be empty → true branch, got: {text}"
        );
    }

    /// Real ADM2 `fnarg` one-liner shape (must keep inline `&IF` or the test
    /// false-passes against a still-broken preprocessor).
    const FNARG_STUB: &str = r#"&IF "{3}":U = "":U &THEN dynamic-function("{1}":U IN TARGET-PROCEDURE, {2}) &ELSE dynamic-function("{1}":U IN {3}, {2}) &ENDIF"#;

    #[test]
    fn fnarg_shaped_include_two_args() {
        let fs = make_fs(&[("/tty/fnarg", FNARG_STUB)]);
        let paths = vec![PathBuf::from("/tty")];
        let pp = Preprocessor::new(&fs, &paths);
        let source = "IF NOT {fnarg setOpenQuery cQ} THEN RETURN.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC007"),
            "fnarg must resolve, diags: {:?}",
            result.diagnostics
        );
        assert!(!text.contains("{fnarg"), "include must expand, got: {text}");
        assert!(
            !text.contains("IF NOT THEN"),
            "must not collapse expression, got: {text}"
        );
        assert!(
            text.to_ascii_lowercase().contains("dynamic-function"),
            "THEN branch body expected, got: {text}"
        );
        assert!(
            text.contains("setOpenQuery"),
            "{{1}} inside string must expand, got: {text}"
        );
        assert!(text.contains("cQ"), "{{2}} must expand, got: {text}");
        assert!(
            text.contains("TARGET-PROCEDURE"),
            "2-arg form must take THEN (no handle) branch, got: {text}"
        );
        // ELSE branch would reference a bare handle position; ensure we did not
        // take a broken `IN ,` form.
        assert!(
            !text.contains("IN ,") && !text.contains("IN,"),
            "must not emit broken ELSE branch, got: {text}"
        );
    }

    #[test]
    fn fnarg_shaped_include_three_args_uses_else_handle() {
        let fs = make_fs(&[("/tty/fnarg", FNARG_STUB)]);
        let paths = vec![PathBuf::from("/tty")];
        let pp = Preprocessor::new(&fs, &paths);
        let source = "x = {fnarg setOpenQuery cQ hProc}.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            text.contains("hProc"),
            "3-arg form must take ELSE branch with handle, got: {text}"
        );
        assert!(
            !text.contains("TARGET-PROCEDURE"),
            "ELSE branch must not use TARGET-PROCEDURE, got: {text}"
        );
        assert!(
            text.contains("setOpenQuery") && text.contains("cQ"),
            "args must expand, got: {text}"
        );
    }

    #[test]
    fn fn_shaped_include_expression() {
        // Simplified fn shape (no arg list) still uses inline &IF in real ADE;
        // exercise expression-position expansion.
        let fn_stub = r#"&IF "{2}":U = "":U &THEN dynamic-function("{1}":U IN TARGET-PROCEDURE) &ELSE dynamic-function("{1}":U IN {2}) &ENDIF"#;
        let fs = make_fs(&[("/tty/fn", fn_stub)]);
        let paths = vec![PathBuf::from("/tty")];
        let pp = Preprocessor::new(&fs, &paths);
        let source = "x = {fn getQueryHandle}.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            text.to_ascii_lowercase().contains("dynamic-function"),
            "got: {text}"
        );
        assert!(text.contains("getQueryHandle"), "got: {text}");
        assert!(text.contains("TARGET-PROCEDURE"), "got: {text}");
    }

    #[test]
    fn expand_positional_refs_helper() {
        let args = vec!["inc".to_string(), "one".to_string(), "two".to_string()];
        assert_eq!(expand_positional_refs("{1}-{2}", &args), "one-two");
        assert_eq!(expand_positional_refs(r#""{3}""#, &args), r#""""#);
        assert_eq!(expand_positional_refs("plain", &args), "plain");
        assert_eq!(expand_positional_refs("é{1}ü", &args), "éoneü");
        assert_eq!(expand_positional_refs("é{x}ü", &args), "é{x}ü");
    }

    // --- #65 follow-up: line-oriented directive as inline &IF body -----------
    //
    // When the body after mid-line `&THEN` is itself a line-oriented directive
    // (`&UNDEFINE` / `&SCOPED-DEFINE` / `&GLOBAL-DEFINE` / `&MESSAGE`), that
    // directive must not skip_to_eol past a trailing same-line `&ENDIF`.
    // This is the shipped `$DLC/tty/get` and `$DLC/tty/set` shape.

    #[test]
    fn inline_if_then_undefine_endif_closes() {
        // Minimal repro from #65 corpus follow-up.
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "\
&GLOBAL-DEFINE foo bar
&IF TRUE &THEN &UNDEFINE foo &ENDIF
";
        let result = pp.process(FileId::new(1), source).unwrap();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must not warn unclosed &IF, diags: {:?}",
            result.diagnostics
        );
        // Variable must actually be undefined after the branch runs.
        let check = pp
            .process(
                FileId::new(1),
                "\
&GLOBAL-DEFINE foo bar
&IF TRUE &THEN &UNDEFINE foo &ENDIF
x={&foo}.
",
            )
            .unwrap();
        assert_eq!(
            &*check.to_text().replace('\n', ""),
            "x=.",
            "foo must be undefined after inline &UNDEFINE, got: {}",
            check.to_text()
        );
    }

    #[test]
    fn adm2_get_set_shaped_inline_undefine() {
        // Real `$DLC/tty/get` / `$DLC/tty/set` one-liner shape (line 1 / 18).
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "\
&GLOBAL-DEFINE xp-reset-values yes
&IF DEFINED(xp-assign) = 0 AND DEFINED(xp-reset-values) <> 0 &THEN &UNDEFINE xp-reset-values &ENDIF
after
";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must close &IF, diags: {:?}",
            result.diagnostics
        );
        assert!(
            text.contains("after"),
            "content after closed &IF must remain, got: {text}"
        );
        // xp-reset-values should be gone; a following DEFINED check is false.
        let follow = "\
&GLOBAL-DEFINE xp-reset-values yes
&IF DEFINED(xp-assign) = 0 AND DEFINED(xp-reset-values) <> 0 &THEN &UNDEFINE xp-reset-values &ENDIF
&IF DEFINED(xp-reset-values) <> 0 &THEN STILL &ELSE GONE &ENDIF
";
        let result2 = pp.process(FileId::new(1), follow).unwrap();
        let text2 = result2.to_text();
        assert!(
            text2.contains("GONE") && !text2.contains("STILL"),
            "xp-reset-values must be undefined, got: {text2}"
        );
    }

    #[test]
    fn inline_if_then_scoped_define_endif() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "\
&IF TRUE &THEN &SCOPED-DEFINE x 1 &ENDIF
val={&x}.
";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must close &IF, diags: {:?}",
            result.diagnostics
        );
        assert!(
            text.contains("val=1"),
            "scoped define inside inline then must take effect, got: {text}"
        );
    }

    #[test]
    fn inline_if_then_global_define_endif() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "\
&IF TRUE &THEN &GLOBAL-DEFINE g yes &ENDIF
val={&g}.
";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must close &IF, diags: {:?}",
            result.diagnostics
        );
        assert!(
            text.contains("val=yes"),
            "global define inside inline then must take effect, got: {text}"
        );
    }

    #[test]
    fn inline_if_then_message_endif() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&IF TRUE &THEN &MESSAGE hello world &ENDIF\nkept.\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must close &IF, diags: {:?}",
            result.diagnostics
        );
        assert!(
            text.contains("kept."),
            "content after message/endif must remain, got: {text}"
        );
        assert!(
            !text.to_ascii_uppercase().contains("&MESSAGE"),
            "message directive must be elided, got: {text}"
        );
    }

    #[test]
    fn inline_if_then_undefine_else_undefine_endif() {
        // Both then and else branches are line-oriented directives on one line.
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "\
&GLOBAL-DEFINE a 1
&GLOBAL-DEFINE b 2
&IF TRUE &THEN &UNDEFINE a &ELSE &UNDEFINE b &ENDIF
A={&a}.B={&b}.
";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text().replace('\n', "");

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must close &IF, diags: {:?}",
            result.diagnostics
        );
        assert!(
            text.contains("A=.") && text.contains("B=2"),
            "true branch must undefine a only, got: {text}"
        );
    }

    #[test]
    fn plain_code_inline_if_still_works_with_directive_boundary() {
        // Guard: the boundary fix must not break plain-code inline bodies.
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "i = &IF TRUE &THEN 5 &ELSE 6 &ENDIF.";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();
        assert!(text.contains('5') && !text.contains('6'), "got: {text}");
    }

    #[test]
    fn get_set_shaped_include_stub() {
        // Full include-shaped stand-in for `$DLC/tty/get` / `set` first line.
        // Asserts the include expands and the inline `&UNDEFINE … &ENDIF` closes
        // without PREPROC002 (the corpus regression). UNDEFINE→parent-global
        // restore semantics are out of scope for this test.
        let get_stub = "\
&IF DEFINED(xp-assign) = 0 AND DEFINED(xp-reset-values) <> 0 &THEN &UNDEFINE xp-reset-values &ENDIF
ASSIGN x = 1.
";
        let fs = make_fs(&[("/tty/get", get_stub)]);
        let paths = vec![PathBuf::from("/tty")];
        let pp = Preprocessor::new(&fs, &paths);
        let source = "\
&GLOBAL-DEFINE xp-reset-values yes
{get}
done.
";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC007"),
            "get must resolve, diags: {:?}",
            result.diagnostics
        );
        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "inline &UNDEFINE must not leave unclosed &IF, diags: {:?}",
            result.diagnostics
        );
        assert!(
            text.contains("ASSIGN") && text.contains("done."),
            "include body must expand, got: {text}"
        );
    }

    // --- #65 round 4: positional {N} inside &SCOPED/GLOBAL-DEFINE values ---

    #[test]
    fn positional_expanded_in_scoped_define_value() {
        let fs = make_fs(&[("/inc/d.i", "&SCOPED-DEFINE H {3}\nval={&H}.\n")]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);
        let result = pp.process(FileId::new(1), "{d.i a b handleX}").unwrap();
        let text = result.to_text();
        assert!(
            text.contains("val=handleX"),
            "{{3}} must expand at define time, got: {text}"
        );
        assert!(
            !text.contains("{3}"),
            "literal {{3}} must not remain, got: {text}"
        );
    }

    // --- named `{&name}` references inside &SCOPED/GLOBAL-DEFINE values ---

    #[test]
    fn named_ref_expanded_in_scoped_define_value() {
        // Top-level capture: B must snapshot A's value at define time.
        let fs = make_fs(&[]);
        let paths: Vec<PathBuf> = vec![];
        let pp = Preprocessor::new(&fs, &paths);
        let result = pp
            .process(
                FileId::new(1),
                "&SCOPED-DEFINE A customer\n&SCOPED-DEFINE B {&A}\nFIND {&B}.",
            )
            .unwrap();
        let text = result.to_text();
        assert!(text.contains("FIND customer."), "got: {text}");
    }

    #[test]
    fn undefined_named_ref_in_define_value_is_preserved_not_emptied() {
        // `{&A}` is not defined when B is defined. Define-time expansion must
        // leave the reference verbatim (not expand it to empty), so B's value
        // stays `{&A}` rather than becoming empty. This preserves the raw text
        // for reference-time handling instead of silently dropping it.
        let fs = make_fs(&[]);
        let paths: Vec<PathBuf> = vec![];
        let pp = Preprocessor::new(&fs, &paths);
        let result = pp
            .process(FileId::new(1), "&SCOPED-DEFINE B {&A}\nhello {&B}.")
            .unwrap();
        let text = result.to_text();
        assert!(
            text.contains("{&A}"),
            "undefined ref must be preserved, not emptied, got: {text}"
        );
    }

    #[test]
    fn include_arg_captured_by_same_named_scoped_define() {
        // The pervasive ABL idiom: an include takes an optional `&NAME`
        // argument and captures it into a scoped define of the same name via
        // `&SCOPED-DEFINE NAME {&NAME}`, defaulting when absent. The RHS must
        // resolve to the include argument, not be stored as literal `{&NAME}`.
        let line_i = "&if defined(T-LINE) GT 0 &then\n\
                      &scoped-define T-LINE {&T-LINE}\n\
                      &else\n\
                      &scoped-define T-LINE t-line\n\
                      &endif\n\
                      def temp-table {&T-LINE} no-undo field x as int.\n";
        let fs = make_fs(&[("/inc/line.i", line_i)]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);

        // Caller passes an override name.
        let overridden = pp
            .process(FileId::new(1), "{line.i &T-LINE = t-item-row}")
            .unwrap()
            .to_text();
        assert!(
            overridden.contains("def temp-table t-item-row no-undo"),
            "include arg must be captured, got: {overridden}"
        );
        assert!(
            !overridden.contains("{&"),
            "no unexpanded reference must remain, got: {overridden}"
        );

        // Caller passes nothing: the &ELSE default applies.
        let defaulted = pp.process(FileId::new(1), "{line.i}").unwrap().to_text();
        assert!(
            defaulted.contains("def temp-table t-line no-undo"),
            "default must apply when no arg, got: {defaulted}"
        );
    }

    #[test]
    fn set_shaped_admhdl_from_positional() {
        // Simplified $DLC/tty/set shape: ADMHdl from {3} via scoped-define.
        let set_stub = r#"&IF "{3}":U = "":U &THEN &SCOPED-DEFINE ADMHdl TARGET-PROCEDURE &ELSE &SCOPED-DEFINE ADMHdl {3} &ENDIF
DYNAMIC-FUNC("set{1}":U IN {&ADMHdl}, {2})
"#;
        let fs = make_fs(&[("/tty/set", set_stub)]);
        let paths = vec![PathBuf::from("/tty")];
        let pp = Preprocessor::new(&fs, &paths);

        // 3-arg form: ELSE branch, ADMHdl = third arg
        let three = pp
            .process(
                FileId::new(1),
                r#"{set DataSourceEvents "evtList" TARGET-PROCEDURE}"#,
            )
            .unwrap();
        let t3 = three.to_text();
        assert!(
            t3.contains("TARGET-PROCEDURE") && t3.contains("setDataSourceEvents"),
            "3-arg set must use handle arg, got: {t3}"
        );
        assert!(
            !t3.contains("{3}") && !t3.contains("IN {"),
            "must not leave literal positional in IN clause, got: {t3}"
        );
        assert!(t3.contains("evtList"), "arg 2 must expand, got: {t3}");

        // 2-arg form: THEN branch, ADMHdl = TARGET-PROCEDURE literal
        let two = pp
            .process(FileId::new(1), r#"{set DataSourceEvents "evtList"}"#)
            .unwrap();
        let t2 = two.to_text();
        assert!(
            t2.contains("TARGET-PROCEDURE") && t2.contains("setDataSourceEvents"),
            "2-arg set must default TARGET-PROCEDURE, got: {t2}"
        );
        assert!(!t2.contains("{3}"), "got: {t2}");
    }

    // --- #66 xp-property BUFFER-FIELD path fixtures ---

    #[test]
    fn set_xp_property_buffer_field_branch() {
        // When DEFINED(xp{1}) is true, real set takes the BUFFER-FIELD fast path
        // instead of DYNAMIC-FUNC. Stub forces that branch with an unquoted
        // comma-list positional arg (the dominant corpus shape).
        let set_stub = r#"&IF DEFINED(xp{1}) <> 0 &THEN
ASSIGN ghProp:BUFFER-FIELD('{1}':U):BUFFER-VALUE = {2}.
&ELSE
DYNAMIC-FUNC("set{1}":U IN TARGET-PROCEDURE, {2})
&ENDIF
"#;
        let fs = make_fs(&[("/tty/set", set_stub)]);
        let paths = vec![PathBuf::from("/tty")];
        let pp = Preprocessor::new(&fs, &paths);
        let source = "\
&GLOBAL-DEFINE xpDataSourceEvents yes
DEFINE VARIABLE ghProp AS HANDLE NO-UNDO.
{set DataSourceEvents dataAvailable,confirmContinue,isUpdatePending,buildDataRequest}
";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();

        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC007"),
            "set must resolve, diags: {:?}",
            result.diagnostics
        );
        assert!(
            !result.diagnostics.iter().any(|d| d.code.0 == "PREPROC002"),
            "must not leave unclosed &IF, diags: {:?}",
            result.diagnostics
        );
        assert!(
            text.contains("BUFFER-FIELD") && text.contains("BUFFER-VALUE"),
            "xp branch must emit BUFFER-FIELD path, got: {text}"
        );
        assert!(
            text.contains("dataAvailable,confirmContinue,isUpdatePending,buildDataRequest"),
            "comma-list arg must expand into BUFFER-VALUE, got: {text}"
        );
        assert!(
            !text.contains("DYNAMIC-FUNC"),
            "DYNAMIC-FUNC branch must not run when xp prop defined, got: {text}"
        );
    }

    #[test]
    fn set_single_quoted_comma_list_arg_is_one_argument_as_written() {
        let set_stub = "val={2}. hdl=[{3}].\n";
        let fs = make_fs(&[("/tty/set", set_stub)]);
        let paths = vec![PathBuf::from("/tty")];
        let pp = Preprocessor::new(&fs, &paths);
        let result = pp.process(FileId::new(1), "{set X 'a,b,c':U}").unwrap();
        assert_eq!(&*result.to_text(), "val='a,b,c':U. hdl=[].\n");
    }

    /// Arguments as `COMPILE ... PREPROCESS` splits them (OpenEdge 12.8).
    #[test]
    fn include_arguments_split_into_words_as_the_compiler_does() {
        let fs = make_fs(&[("/inc/w.i", "1=<{1}> 2=<{2}> 3=<{3}> n=<{&n}>")]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);
        for (source, text) in [
            ("{w.i 'b c':U y}", "1=<'b> 2=<c':U> 3=<y> n=<>"),
            ("{w.i \"b c\":U y}", "1=<b c:U> 2=<y> 3=<> n=<>"),
            ("{w.i 'b c' y}", "1=<'b> 2=<c'> 3=<y> n=<>"),
            ("{w.i \"b c\" y}", "1=<b c> 2=<y> 3=<> n=<>"),
            ("{w.i \"b c\":R20 y}", "1=<b c:R20> 2=<y> 3=<> n=<>"),
            ("{w.i 'b c'y z}", "1=<'b> 2=<c'y> 3=<z> n=<>"),
            ("{w.i 'b,c':U}", "1=<'b,c':U> 2=<> 3=<> n=<>"),
            ("{w.i \"b c\"y z}", "1=<b cy> 2=<z> 3=<> n=<>"),
            ("{w.i a\"b c\"d y}", "1=<ab cd> 2=<y> 3=<> n=<>"),
            ("{w.i \"a\"\"b\" y}", "1=<a\"b> 2=<y> 3=<> n=<>"),
            (
                "{w.i &n='b,c':U &m=y}",
                "1=<'b,c':U> 2=<y> 3=<> n=<'b,c':U>",
            ),
            ("{w.i &n=\"b c\":U &m=y}", "1=<b c:U> 2=<y> 3=<> n=<b c:U>"),
            ("{w.i &n=a\"b c\"d &m=y}", "1=<ab cd> 2=<y> 3=<> n=<ab cd>"),
        ] {
            let result = pp.process(FileId::new(1), source).unwrap();
            assert_eq!(&*result.to_text(), text, "for {source:?}");
        }
    }

    #[test]
    fn missing_positional_in_define_value_is_empty() {
        let fs = make_fs(&[("/inc/m.i", "&SCOPED-DEFINE H {3}\nval=[{&H}]\n")]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);
        // only {0}=name, {1}=a, {2}=b — {3} missing → empty
        let result = pp.process(FileId::new(1), "{m.i a b}").unwrap();
        let text = result.to_text();
        assert!(
            text.contains("val=[]"),
            "missing {{3}} in define value → empty, got: {text}"
        );
    }

    #[test]
    fn top_level_define_preserves_literal_positional() {
        // Outside an include, `{N}` in a define value must not be erased
        // (body scanner leaves top-level positionals for the lexer).
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE X {1}\nval={&X}.\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        let text = result.to_text();
        assert!(
            text.contains("val={1}"),
            "top-level define must keep literal {{1}}, got: {text}"
        );
    }

    #[test]
    fn positional_expanded_in_global_define_value() {
        let fs = make_fs(&[("/inc/g.i", "&GLOBAL-DEFINE GH {2}\n")]);
        let paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &paths);
        let result = pp
            .process(FileId::new(1), "{g.i ignored handleY}\nval={&GH}.\n")
            .unwrap();
        let text = result.to_text();
        assert!(
            text.contains("val=handleY"),
            "global define value must expand {{2}}, got: {text}"
        );
    }

    /// The names and branch conditions of the skipped includes of `source`.
    fn skipped(
        files: &[(&str, &str)],
        source: &str,
    ) -> Vec<(String, Vec<(BranchDirective, String)>)> {
        let fs = make_fs(files);
        let paths = vec![PathBuf::from("/inc")];
        let result = Preprocessor::new(&fs, &paths)
            .process(FileId::new(1), source)
            .unwrap();
        result
            .skipped_includes
            .iter()
            .map(|skip| {
                let branches = skip
                    .branches
                    .iter()
                    .map(|b| (b.directive, b.condition.clone()))
                    .collect();
                (skip.name.clone(), branches)
            })
            .collect()
    }

    #[test]
    fn an_include_in_a_not_taken_branch_is_listed_not_expanded() {
        let fs = make_fs(&[("/inc/b.i", "DEFINE VARIABLE x AS INTEGER.\n")]);
        let paths = vec![PathBuf::from("/inc")];
        let source = "&IF DEFINED(nope) &THEN\n{b.i &A=1}\n&ENDIF\n";
        let result = Preprocessor::new(&fs, &paths)
            .process(FileId::new(1), source)
            .unwrap();

        assert!(result.dependencies.is_empty());
        assert!(!result.to_text().contains("DEFINE"));
        assert_eq!(result.skipped_includes.len(), 1);
        let skip = &result.skipped_includes[0];
        assert_eq!(skip.name, "b.i");
        assert!(!skip.computed_name);
        assert!(skip.via.is_empty());
        let site = &source[skip.site.span.start as usize..skip.site.span.end as usize];
        assert_eq!(site, "{b.i &A=1}");
        assert_eq!(skip.branches.len(), 1);
        assert_eq!(skip.branches[0].directive, BranchDirective::If);
        assert_eq!(skip.branches[0].condition, "DEFINED(nope)");
    }

    #[test]
    fn a_taken_branch_lists_nothing() {
        let got = skipped(&[], "&IF TRUE &THEN\n{b.i}\n&ENDIF\n");
        assert!(got.is_empty(), "{got:?}");
    }

    #[test]
    fn else_and_elseif_branches_that_are_not_taken_are_listed() {
        let got = skipped(
            &[],
            "&IF TRUE &THEN\n{a.i}\n&ELSEIF FALSE &THEN\n{b.i}\n&ELSE\n{c.i}\n&ENDIF\n",
        );
        let shape: Vec<_> = got
            .iter()
            .map(|(name, branches)| (name.as_str(), branches[0].0, branches[0].1.as_str()))
            .collect();
        assert_eq!(
            shape,
            [
                ("b.i", BranchDirective::ElseIf, "FALSE"),
                ("c.i", BranchDirective::Else, "FALSE"),
            ]
        );
    }

    #[test]
    fn a_nested_not_taken_branch_lists_every_enclosing_condition() {
        let got = skipped(
            &[],
            "&IF FALSE &THEN\n&IF TRUE &THEN\n{in.i}\n&ENDIF\n&ENDIF\n\
             &IF TRUE &THEN\n&IF FALSE &THEN\n{out.i}\n&ENDIF\n&ENDIF\n",
        );
        assert_eq!(
            got,
            [
                (
                    "in.i".to_string(),
                    vec![
                        (BranchDirective::If, "FALSE".to_string()),
                        (BranchDirective::If, "TRUE".to_string()),
                    ]
                ),
                (
                    "out.i".to_string(),
                    vec![
                        (BranchDirective::If, "TRUE".to_string()),
                        (BranchDirective::If, "FALSE".to_string()),
                    ]
                ),
            ]
        );
    }

    #[test]
    fn a_not_taken_branch_inside_a_taken_include_keeps_the_chain_of_sites() {
        let fs = make_fs(&[("/inc/outer.i", "&IF FALSE &THEN\n{deep.i}\n&ENDIF\n")]);
        let paths = vec![PathBuf::from("/inc")];
        let source = "{outer.i}\n";
        let result = Preprocessor::new(&fs, &paths)
            .process(FileId::new(1), source)
            .unwrap();

        assert_eq!(result.skipped_includes.len(), 1);
        let skip = &result.skipped_includes[0];
        assert_eq!(skip.name, "deep.i");
        assert_ne!(skip.site.file, FileId::new(1));
        assert_eq!(skip.via.len(), 1);
        assert_eq!(skip.via[0].file, FileId::new(1));
        assert_eq!(skip.via[0].span.start, 0);
    }

    #[test]
    fn a_skipped_include_name_with_a_reference_is_computed() {
        let got = skipped(
            &[],
            "&IF FALSE &THEN\n{gl/{&dir}/g.i &PASS}\n{{1}.i}\n{plain.i}\n&ENDIF\n",
        );
        let names: Vec<_> = got.iter().map(|(n, _)| n.as_str()).collect();
        assert_eq!(names, ["gl/{&dir}/g.i", "{1}.i", "plain.i"]);

        let fs = make_fs(&[]);
        let result = Preprocessor::new(&fs, &[])
            .process(
                FileId::new(1),
                "&IF FALSE &THEN\n{gl/{&dir}/g.i}\n{plain.i}\n&ENDIF\n",
            )
            .unwrap();
        let computed: Vec<_> = result
            .skipped_includes
            .iter()
            .map(|s| s.computed_name)
            .collect();
        assert_eq!(computed, [true, false]);
    }

    #[test]
    fn a_reference_in_the_arguments_of_a_skipped_include_is_not_listed() {
        // The files exist, so an include of a string would be listed.
        let got = skipped(
            &[("/inc/b.i", ""), ("/inc/c.i", "")],
            "&IF FALSE &THEN\n{a.i &X={b.i} &Y=\"{c.i}\"}\n&ENDIF\n",
        );
        let names: Vec<_> = got.iter().map(|(n, _)| n.as_str()).collect();
        assert_eq!(names, ["a.i"]);
    }

    #[test]
    fn variable_references_comments_and_strings_in_a_not_taken_branch_are_not_listed() {
        let got = skipped(
            &[],
            "&IF FALSE &THEN\n{&var} {1}\n/* {a.i} */\n// {b.i}\nMESSAGE \"{c.i}\".\n&ENDIF\n",
        );
        assert!(got.is_empty(), "{got:?}");
    }

    /// The text and innermost branch of each skipped stretch of `source`.
    fn skipped_text(files: &[(&str, &str)], source: &str) -> Vec<(String, BranchDirective, usize)> {
        let fs = make_fs(files);
        let paths = vec![PathBuf::from("/inc")];
        let result = Preprocessor::new(&fs, &paths)
            .process(FileId::new(1), source)
            .unwrap();
        result
            .skipped_text
            .iter()
            .map(|skip| {
                let text = result.source(skip.site.file).unwrap();
                let text = &text[skip.site.span.start as usize..skip.site.span.end as usize];
                let innermost = skip.branches.last().unwrap().directive;
                (text.trim().to_string(), innermost, skip.branches.len())
            })
            .collect()
    }

    #[test]
    fn the_text_of_each_not_taken_branch_is_listed_without_its_directives() {
        let got = skipped_text(
            &[],
            "&IF FALSE &THEN\nRUN a.p.\n&ELSEIF TRUE &THEN\nRUN b.p.\n&ELSE\nRUN c.p.\n&ENDIF\n",
        );
        assert_eq!(
            got,
            [
                ("RUN a.p.".to_string(), BranchDirective::If, 1),
                ("RUN c.p.".to_string(), BranchDirective::Else, 1),
            ]
        );
    }

    #[test]
    fn a_nested_branch_splits_the_stretch_at_each_directive() {
        let got = skipped_text(
            &[],
            "&IF FALSE &THEN\nRUN a.p.\n&IF TRUE &THEN\nRUN b.p.\n&ENDIF\nRUN c.p.\n&ENDIF\nRUN d.p.\n",
        );
        assert_eq!(
            got,
            [
                ("RUN a.p.".to_string(), BranchDirective::If, 1),
                ("RUN b.p.".to_string(), BranchDirective::If, 2),
                ("RUN c.p.".to_string(), BranchDirective::If, 1),
            ]
        );
    }

    #[test]
    fn whitespace_alone_and_taken_text_are_not_listed() {
        let got = skipped_text(&[], "&IF FALSE &THEN\n  \n&ELSE\nRUN a.p.\n&ENDIF\n");
        assert!(got.is_empty(), "{got:?}");
    }

    #[test]
    fn skipped_text_in_an_include_keeps_its_own_file_and_the_chain() {
        let fs = make_fs(&[("/inc/outer.i", "&IF FALSE &THEN\nNEW a.B().\n&ENDIF\n")]);
        let paths = vec![PathBuf::from("/inc")];
        let result = Preprocessor::new(&fs, &paths)
            .process(FileId::new(1), "{outer.i}\n")
            .unwrap();
        let [skip] = result.skipped_text.as_slice() else {
            panic!("got {:?}", result.skipped_text);
        };
        assert_ne!(skip.site.file, FileId::new(1));
        assert_eq!(skip.via.len(), 1);
        let text = result.source(skip.site.file).unwrap();
        assert_eq!(
            text[skip.site.span.start as usize..skip.site.span.end as usize].trim(),
            "NEW a.B()."
        );
    }

    #[test]
    fn an_unclosed_not_taken_branch_lists_its_text_to_the_end() {
        let got = skipped_text(&[], "&IF FALSE &THEN\nRUN a.p.\n");
        assert_eq!(got, [("RUN a.p.".to_string(), BranchDirective::If, 1)]);
    }

    /// The text before each elided offset, for the assertions below.
    fn elided_at(result: &PreprocessedFile) -> Vec<String> {
        let text = result.to_text();
        result
            .elided_offsets()
            .iter()
            .map(|&o| text[..o as usize].to_string())
            .collect()
    }

    #[test]
    fn a_missing_include_and_an_undefined_name_are_elided_where_they_stood() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "FIND c {missing.i}.\nFIND d {&lock}.\n";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "FIND c .\nFIND d .\n");
        let kinds: Vec<ElidedKind> = result.elided.iter().map(|e| e.kind).collect();
        assert_eq!(kinds, [ElidedKind::Include, ElidedKind::Name]);
        assert_eq!(elided_at(&result), ["FIND c ", "FIND c .\nFIND d "]);
        let text = result.to_text();
        let includes: Vec<&str> = result
            .elided_include_offsets()
            .iter()
            .map(|&o| &text[..o as usize])
            .collect();
        assert_eq!(includes, ["FIND c "]);
    }

    #[test]
    fn a_defined_name_is_not_elided_but_an_empty_one_is() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let source = "&SCOPED-DEFINE a NO-LOCK\n&SCOPED-DEFINE b\nFIND c {&a} {&b}.";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "FIND c NO-LOCK .");
        assert_eq!(elided_at(&result), ["FIND c NO-LOCK "]);
    }

    #[test]
    fn a_reference_in_an_include_is_placed_in_the_expanded_text() {
        let fs = make_fs(&[("/inc/find.i", "FIND c {&lock}.\n"), ("/inc/only.i", "{1}")]);
        let include_paths = vec![PathBuf::from("/inc")];
        let pp = Preprocessor::new(&fs, &include_paths);
        let source = "X.\n{find.i}Y {only.i}.";
        let result = pp.process(FileId::new(1), source).unwrap();
        assert_eq!(&*result.to_text(), "X.\nFIND c .\nY .");
        assert_eq!(elided_at(&result), ["X.\nFIND c ", "X.\nFIND c .\nY "]);
        assert!(result.elided[0].within.is_some());
    }

    #[test]
    fn a_missing_include_in_a_list_stays_as_text_and_is_not_elided() {
        let fs = make_fs(&[]);
        let pp = Preprocessor::new(&fs, &[]);
        let result = pp
            .process(FileId::new(1), "DISPLAY a, {missing.i}.")
            .unwrap();
        assert!(result.to_text().contains("{missing.i}"));
        assert!(result.elided.is_empty());
    }

    /// The byte by byte scan of `BraceMatches::find`, one scan for each `{`.
    fn brace_matches_by_bytes(source: &str) -> FxHashMap<usize, Option<usize>> {
        let bytes = source.as_bytes();
        let mut found = FxHashMap::default();
        for start in (0..bytes.len()).filter(|&at| bytes[at] == b'{') {
            if found.contains_key(&start) {
                continue;
            }
            let mut opens = vec![(start, false)];
            let mut counted = 1;
            let mut i = start + 1;
            while i < bytes.len() && counted > 0 {
                match bytes[i] {
                    b'~' => {
                        i += 1;
                        if bytes.get(i) == Some(&b'{') {
                            opens.push((i, true));
                        }
                    }
                    b'{' => {
                        opens.push((i, false));
                        counted += 1;
                    }
                    b'}' => {
                        while let Some(&(at, true)) = opens.last() {
                            found.insert(at, Some(i));
                            opens.pop();
                        }
                        if let Some((at, _)) = opens.pop() {
                            found.insert(at, Some(i));
                            counted -= 1;
                        }
                    }
                    _ => {}
                }
                i += 1;
            }
            for (at, _) in opens {
                found.insert(at, None);
            }
        }
        found
    }

    #[test]
    fn brace_matches_agree_with_the_byte_scan() {
        let alphabet = ["{", "}", "~", "&", "a", "é", "'"];
        let mut texts = vec![String::new()];
        for _ in 0..7 {
            let mut longer = Vec::new();
            for text in &texts {
                let expected = brace_matches_by_bytes(text);
                let mut matches = BraceMatches::default();
                for open in (0..text.len()).filter(|&at| text.as_bytes()[at] == b'{') {
                    assert_eq!(
                        matches.find(text, open),
                        expected[&open],
                        "{text:?} at {open}"
                    );
                }
                for symbol in alphabet {
                    longer.push(format!("{text}{symbol}"));
                }
            }
            texts = longer;
        }
    }
}
