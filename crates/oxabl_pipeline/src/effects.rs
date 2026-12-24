//! Lazy, run-wide database summaries. Resolution uses the run's batch index.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, OnceLock};

use oxabl_effects::{
    FileEffects,
    summary::{self, Node, Summary},
};
use oxabl_flow::UnitKind;
use oxabl_index::{
    BatchIndex,
    calls::{CallTarget, Callee, FileCalls, UnknownCall},
};
use oxabl_lint::CalleeSummaries;
use oxabl_semantic::{AnalysisContext, SourceContext};
use oxabl_workspace::{FileSystem, is_include_fragment};

use crate::{ExpandedUnit, Expansion, LintPipeline, PipelineConfig, ROOT_FILE_ID};

fn key(path: &Path) -> PathBuf {
    if path.as_os_str().is_empty() {
        return PathBuf::new();
    }
    oxabl_index::search::normalize_lexically(
        &std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf()),
    )
}

/// Direct effects and call-site answers for one expanded file.
#[derive(Debug)]
pub struct EffectFile {
    pub effects: FileEffects,
    summary_range: std::ops::Range<usize>,
    /// Expanded line starts, for the lines that `explain` reports. Empty in the
    /// summaries of a lint run, which reports no line.
    pub(crate) lines: Vec<u32>,
    /// Each unit's span mapped to root coordinates, if possible.
    pub root_units: Vec<Option<oxabl_ast::Span>>,
    root_headers: Vec<Option<u32>>,
    /// Per unit: the include file that declares it and the offset of its start in
    /// that file's own bytes. `None` for a unit that the root file declares.
    unit_includes: Vec<Option<(PathBuf, u32)>>,
    unknown_calls: Vec<usize>,
    callees: HashMap<u32, u32>,
    solved: Arc<Vec<Summary>>,
    names: Arc<Vec<String>>,
    /// Per summary node: whether it runs a program on an AppServer, itself or
    /// through what it calls. The summaries leave such a call out.
    remote: Arc<Vec<bool>>,
    /// The includes the file's expansion read.
    includes: Vec<PathBuf>,
    fingerprint: u64,
}

pub(crate) fn fingerprint(expanded: &oxabl_analyze::ExpandedFile) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut hash = std::collections::hash_map::DefaultHasher::new();
    expanded.text.hash(&mut hash);
    expanded.elided_offsets().hash(&mut hash);
    expanded.elided_include_offsets().hash(&mut hash);
    (!expanded.text_losses().is_empty()).hash(&mut hash);
    hash.finish()
}

impl EffectFile {
    /// Short database summaries at root header offsets. Include-only units are omitted.
    pub fn effect_lenses(&self) -> Vec<(u32, String)> {
        self.effects
            .units()
            .iter()
            .enumerate()
            .filter_map(|(i, u)| {
                let at = self.root_headers[i]?;
                let summary = &self.summaries()[i];
                let mut reads = std::collections::BTreeSet::new();
                let mut writes = std::collections::BTreeSet::new();
                for e in &summary.effects {
                    if e.op.writes() {
                        writes.insert(e.table.clone());
                    } else {
                        reads.insert(e.table.clone());
                    }
                }
                // Keep direct facts even when a bounded summary drops an effect.
                for e in self.effects.unit_effects(u.unit) {
                    let name = match &e.table {
                        oxabl_scope::Table::Database { .. } => match e.table.qualified_name() {
                            Some(name) => name.into_owned(),
                            None => continue,
                        },
                        oxabl_scope::Table::Unknown(n)
                        | oxabl_scope::Table::Ambiguous { name: n, .. }
                        | oxabl_scope::Table::NotKnown { name: n, .. } => format!("?{n}"),
                        oxabl_scope::Table::TempTable { .. } => continue,
                    };
                    if e.op.writes() {
                        writes.insert(name);
                    } else {
                        reads.insert(name);
                    }
                }
                if reads.is_empty() && writes.is_empty() && u.calls.is_empty() {
                    return None;
                }
                let mut parts = Vec::new();
                for (verb, names) in [("reads", reads), ("writes", writes)] {
                    if !names.is_empty() {
                        parts.push(format!("{verb} {}", {
                            let remaining = names.len().saturating_sub(3);
                            let mut names =
                                names.into_iter().take(3).collect::<Vec<_>>().join(", ");
                            if remaining > 0 {
                                names.push_str(&format!(", +{remaining} tables"));
                            }
                            names
                        }));
                    }
                }
                if !u.calls.is_empty() {
                    let unknown = self.unknown_calls[i];
                    parts.push(format!(
                        "{} call{}{}",
                        u.calls.len(),
                        if u.calls.len() == 1 { "" } else { "s" },
                        if unknown > 0 {
                            format!(" ({unknown} unknown)")
                        } else {
                            String::new()
                        }
                    ));
                }
                if !summary.partial.is_empty() {
                    parts.push("partial".into());
                }
                Some((at, parts.join(" · ")))
            })
            .collect()
    }

    pub(crate) fn matches(&self, expansion: &Expansion) -> bool {
        expansion
            .expanded()
            .is_some_and(|e| self.fingerprint == fingerprint(e))
    }

    /// Unit summaries, in the same order as `effects.units()`.
    pub fn summaries(&self) -> &[Summary] {
        &self.solved[self.summary_range.clone()]
    }

    /// The stable file and unit name of a summary node.
    pub fn callee_name(&self, node: u32) -> Option<&str> {
        self.names.get(node as usize).map(String::as_str)
    }
}

/// What one routine does to one table by its own statements, not through a call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TableUse {
    /// The unit kind and its name: `main`, `procedure Recalc`, `method Run`.
    pub routine: String,
    /// Where the routine starts, in the bytes of the root file. `None` for a
    /// routine that an include declares.
    pub at: Option<u32>,
    /// The include file that declares the routine and where it starts in that
    /// file's own bytes. Every root that includes the file has the same routine.
    pub include: Option<(PathBuf, u32)>,
    /// Each operation once, in summary order: `read NO-LOCK`, `update`.
    pub operations: Vec<String>,
}

impl EffectFile {
    /// The routines of the file that touch `table` themselves. A name that
    /// starts with `?` in the summary (a table the schema does not have) is
    /// matched as written without the `?`, cut at its last `.` as `table` is by
    /// the caller. Case is ignored.
    pub fn table_uses(&self, table: &str) -> Vec<TableUse> {
        let units = self.effects.units();
        assert_eq!(
            self.summaries().len(),
            units.len(),
            "one summary for each unit"
        );
        assert_eq!(self.unit_includes.len(), units.len());
        assert_eq!(self.root_units.len(), units.len());
        let mut uses = Vec::new();
        for (index, unit) in units.iter().enumerate() {
            let mut operations: Vec<String> = Vec::new();
            for effect in self.summaries()[index].effects.iter() {
                if effect.via.is_some() || !names_table(&effect.table, table) {
                    continue;
                }
                let text = op_text(effect);
                if !operations.contains(&text) {
                    operations.push(text);
                }
            }
            if operations.is_empty() {
                continue;
            }
            let routine = match &unit.name {
                Some(name) => format!("{} {name}", unit.kind.as_str()),
                None => unit.kind.as_str().to_string(),
            };
            let include = self.unit_includes[index].clone();
            let at = match include {
                Some(_) => None,
                None => self.root_units[index].map(|span| span.start),
            };
            uses.push(TableUse {
                routine,
                at,
                include,
                operations,
            });
        }
        uses
    }
}

/// Whether the summary's table name `summary` is `table`: a `?` in front of it
/// (a table the schema does not have) and a `db.` qualifier are not part of the
/// name, and case is ignored. `table` is already cut at its last `.`.
fn names_table(summary: &str, table: &str) -> bool {
    let name = summary.strip_prefix('?').unwrap_or(summary);
    let name = name.rsplit('.').next().unwrap_or(name);
    name.eq_ignore_ascii_case(table)
}

impl CalleeSummaries for EffectFile {
    fn callee_writes_nothing(&self, at: u32, _: &FileCalls) -> bool {
        self.callees
            .get(&at)
            .and_then(|&node| self.solved.get(node as usize))
            .is_some_and(Summary::known_no_writes)
    }
}

/// Summaries of a set of files, with the programs that they reach.
#[derive(Debug, Default)]
pub struct WorkspaceEffects {
    files: BTreeMap<PathBuf, EffectFile>,
    /// [`Self::sources`] in the caller's spelling, built on the first
    /// [`Self::reads`].
    read_index: OnceLock<HashSet<PathBuf>>,
}

impl WorkspaceEffects {
    pub fn file(&self, path: &Path) -> Option<&EffectFile> {
        self.files.get(&key(path))
    }
}

struct Direct {
    path: PathBuf,
    effects: FileEffects,
    lines: Vec<u32>,
    root_units: Vec<Option<oxabl_ast::Span>>,
    root_headers: Vec<Option<u32>>,
    unit_includes: Vec<Option<(PathBuf, u32)>>,
    incomplete: Vec<oxabl_effects::EffectUnknown>,
    includes: Vec<PathBuf>,
    fingerprint: u64,
}

impl Direct {
    /// The names of the programs that the file calls.
    fn program_names(&self) -> impl Iterator<Item = &String> {
        self.effects
            .units()
            .iter()
            .flat_map(|u| &u.calls)
            .filter_map(|c| program_of(&c.target))
    }
}

/// The files of a summary pass and where their calls lead.
struct Reached {
    files: Vec<Direct>,
    /// The index in `files` of each path, or `None` for a file that could not
    /// be read or analysed.
    by_path: HashMap<PathBuf, Option<usize>>,
    programs: HashMap<String, Option<Result<PathBuf, UnknownCall>>>,
}

/// What a walk over the programs of a run reads them with.
#[derive(Clone, Copy)]
struct Walk<'a, 'i> {
    config: &'a PipelineConfig,
    fs: &'a dyn FileSystem,
    preprocess: bool,
    /// The file that is already read, with its text.
    root: Option<(&'a Path, &'a Expansion, Option<&'a ExpandedUnit>)>,
    detail: oxabl_effects::Detail,
    index: &'a BatchIndex<'i>,
}

/// Read and analyse `path`, or `None` for a file that cannot be read or
/// analysed.
fn load(walk: &Walk<'_, '_>, path: &Path) -> Option<Direct> {
    let Walk {
        config,
        fs,
        preprocess,
        root,
        detail,
        index,
    } = *walk;
    oxabl_common::catch_panic(|| {
        if let Some((_, expansion, unit)) = root.filter(|(r, _, _)| path == key(r)) {
            return direct(config, path, Text { expansion, unit }, index, detail);
        }
        let text = fs.read(path).ok()?;
        let run = LintPipeline::new(config, fs).with_preprocess(preprocess);
        let expansion = run.with_file(path).expand(&text);
        let text = Text {
            expansion: &expansion,
            unit: None,
        };
        direct(config, path, text, index, detail)
    })
    .ok()
    .flatten()
}

/// The expansion of a file, with its tokens and tree when the caller has them.
struct Text<'a> {
    expansion: &'a Expansion,
    unit: Option<&'a ExpandedUnit>,
}

/// One expanded file with its tokens and its parse.
pub(crate) struct ParsedFile<'a> {
    pub(crate) path: &'a Path,
    pub(crate) expanded: &'a oxabl_analyze::ExpandedFile,
    pub(crate) tokens: &'a [oxabl_lexer::Token],
    pub(crate) program: &'a oxabl_parser::Program,
}

/// Run `run` with the analysis context of one file.
pub(crate) fn with_file_context<R>(
    config: &PipelineConfig,
    file: &ParsedFile<'_>,
    index: &BatchIndex<'_>,
    run: impl FnOnce(&AnalysisContext<'_>) -> R,
) -> R {
    let ParsedFile {
        path,
        expanded,
        tokens,
        program,
    } = *file;
    let text = expanded.text.as_str();
    let source_context = if is_include_fragment(path) {
        SourceContext::IncludeFragment
    } else {
        SourceContext::CompilationUnit
    };
    let mut ctx = AnalysisContext::new(ROOT_FILE_ID, text, &config.schema, &program.pools)
        .with_source_context(source_context)
        .with_tokens(tokens)
        .with_parse_recovered(!program.errors.is_empty())
        .with_dropped_ranges(&program.dropped_ranges)
        .with_elided(expanded.elided_offsets())
        .with_elided_includes(expanded.elided_include_offsets())
        .with_index(index);
    ctx.schema_loaded = config.schema_loaded;
    run(&ctx)
}

fn direct(
    config: &PipelineConfig,
    path: &Path,
    text: Text<'_>,
    index: &BatchIndex<'_>,
    detail: oxabl_effects::Detail,
) -> Option<Direct> {
    let Text { expansion, unit } = text;
    let expanded = expansion.expanded()?;
    let text = expanded.text.as_str();
    let parsed;
    let (tokens, program) = match unit {
        Some(unit) => {
            assert!(
                unit.expanded().text == expanded.text,
                "the unit is not the unit of the expansion"
            );
            (unit.tokens(), unit.program())
        }
        None => {
            let tokens = expanded.tokenize();
            let program = oxabl_parser::Parser::new(&tokens, text)
                .without_comments()
                .parse_program();
            parsed = (tokens, program);
            (parsed.0.as_slice(), &parsed.1)
        }
    };
    oxabl_common::test_tally::count(oxabl_common::test_tally::SUMMARY_EFFECTS);
    // Only a lint run reads at table level: its files here are `RUN` targets,
    // whose lists `strict.calls` asks the index for.
    if detail == oxabl_effects::Detail::Tables {
        index.offer_expanded_signatures(text, program);
    }
    let file = ParsedFile {
        path,
        expanded,
        tokens,
        program,
    };
    let effects = with_file_context(config, &file, index, |ctx| {
        let shared = oxabl_lint::RunShared::default();
        shared.fields_read(detail == oxabl_effects::Detail::Fields);
        shared.effects(program.statements, ctx).clone()
    });
    let root_units: Vec<Option<oxabl_ast::Span>> = effects
        .units()
        .iter()
        .map(|u| {
            let first = oxabl_ast::Span {
                start: u.span.start,
                end: u.span.start.saturating_add(1),
            };
            let last = oxabl_ast::Span {
                start: u.span.end.saturating_sub(1),
                end: u.span.end,
            };
            let start = expanded
                .resolve_root_span(first)
                .or_else(|| expanded.resolve_include_site(first))?;
            let end = expanded
                .resolve_root_span(last)
                .or_else(|| expanded.resolve_include_site(last))?;
            Some(oxabl_ast::Span {
                start: start.start,
                end: end.end,
            })
        })
        .collect();
    let root_headers = effects
        .units()
        .iter()
        .enumerate()
        .map(|(i, u)| {
            if u.kind == UnitKind::Main {
                return root_units[i].map(|s| s.start);
            }
            expanded
                .resolve_root_span(oxabl_ast::Span {
                    start: u.span.start,
                    end: u.span.start.saturating_add(1),
                })
                .map(|s| s.start)
        })
        .collect();
    let unit_includes = effects
        .units()
        .iter()
        .map(|u| {
            let first = oxabl_ast::Span {
                start: u.span.start,
                end: u.span.start.saturating_add(1),
            };
            expanded
                .resolve_include_span(first)
                .map(|(path, span, _)| (path.to_path_buf(), span.start))
        })
        .collect();
    let mut incomplete = Vec::new();
    if !program.errors.is_empty() {
        incomplete.push(oxabl_effects::EffectUnknown::RecoveredParse);
    }
    if expanded.lost_include_text() {
        incomplete.push(oxabl_effects::EffectUnknown::UnexpandedInclude);
    }
    Some(Direct {
        incomplete,
        includes: expansion.dependency_paths().to_vec(),
        fingerprint: fingerprint(expanded),
        path: key(path),
        effects,
        root_units,
        root_headers,
        unit_includes,
        lines: match detail {
            oxabl_effects::Detail::Fields => std::iter::once(0)
                .chain(text.match_indices('\n').map(|(i, _)| (i + 1) as u32))
                .collect(),
            oxabl_effects::Detail::Tables => Vec::new(),
        },
    })
}

impl LintPipeline<'_> {
    /// Build direct and transitive summaries without running lint rules.
    /// The supplied expansion takes precedence over the root's disk text.
    /// Missing, unreadable, and fatally unexpanded programs remain Unknown.
    pub fn build_effect_summaries(
        &self,
        expansion: &Expansion,
        known: &[PathBuf],
    ) -> WorkspaceEffects {
        self.summaries_from(
            self.file().map(|root| (root, expansion, None)),
            known,
            1,
            oxabl_effects::Detail::Fields,
        )
    }

    /// [`build_effect_summaries`](Self::build_effect_summaries) for a lint run:
    /// the table level only, as
    /// [`build_workspace_effect_summaries`](Self::build_workspace_effect_summaries).
    pub(crate) fn build_lint_effect_summaries(
        &self,
        expansion: &Expansion,
        known: &[PathBuf],
    ) -> WorkspaceEffects {
        self.summaries_from(
            self.file().map(|root| (root, expansion, None)),
            known,
            1,
            oxabl_effects::Detail::Tables,
        )
    }

    /// [`build_effect_summaries`](Self::build_effect_summaries) that reads the
    /// tokens and the tree of `unit`, the unit of `expansion`, for the root:
    /// the root is not lexed or parsed again.
    pub fn build_effect_summaries_of(
        &self,
        expansion: &Expansion,
        unit: &ExpandedUnit,
        known: &[PathBuf],
    ) -> WorkspaceEffects {
        let root = self.file().map(|root| (root, expansion, Some(unit)));
        self.summaries_from(root, known, 1, oxabl_effects::Detail::Fields)
    }

    /// Build the summaries of `known` and the programs they reach, every file
    /// read from disk. A batch run builds this once and hands it to each of its
    /// handles with [`with_effect_summaries`](Self::with_effect_summaries).
    pub fn build_workspace_effect_summaries(&self, known: &[PathBuf]) -> WorkspaceEffects {
        self.summaries_from(None, known, 1, oxabl_effects::Detail::Fields)
    }

    /// [`build_workspace_effect_summaries`](Self::build_workspace_effect_summaries)
    /// on up to `threads` threads. The result is the same for any thread count.
    pub fn build_workspace_effect_summaries_parallel(
        &self,
        known: &[PathBuf],
        threads: usize,
    ) -> WorkspaceEffects {
        self.summaries_from(None, known, threads, oxabl_effects::Detail::Fields)
    }

    /// A run index over the search path of this pipeline.
    pub(crate) fn batch_index(&self) -> BatchIndex<'_> {
        let config = self.config();
        BatchIndex::new(self.file_system(), &config.include_paths)
            .with_run_extensions(&config.run_extensions)
            .with_preprocessor(&config.preprocessor)
            .with_dotnet(config.dotnet.as_ref().map(|types| types.catalog()))
    }

    /// Read the root, `known` and every program they call, breadth-first on
    /// up to `threads` threads.
    fn reach(&self, walk: Walk<'_, '_>, known: &[PathBuf], threads: usize) -> Reached {
        let Walk { root, index, .. } = walk;
        let mut out = Reached {
            files: Vec::new(),
            by_path: HashMap::new(),
            programs: HashMap::new(),
        };
        let mut pending: Vec<PathBuf> = root.map(|(p, _, _)| p.to_path_buf()).into_iter().collect();
        pending.extend(
            known
                .iter()
                .filter(|p| !p.extension().is_some_and(|e| e.eq_ignore_ascii_case("i")))
                .cloned(),
        );
        // One frontier at a time: the files of a frontier are analysed in
        // parallel, then taken in discovery order, so node ids do not depend
        // on the thread count.
        while !pending.is_empty() {
            let mut frontier = Vec::new();
            for path in pending.drain(..) {
                let path = key(&path);
                if !out.by_path.contains_key(&path) {
                    out.by_path.insert(path.clone(), None);
                    frontier.push(path);
                }
            }
            let loaded = map_in_order(threads, &frontier, &|path: &PathBuf| load(&walk, path));
            let mut names = Vec::new();
            for name in loaded.iter().flatten().flat_map(Direct::program_names) {
                if !out.programs.contains_key(name) {
                    out.programs.insert(name.clone(), None);
                    names.push(name.clone());
                }
            }
            let found = map_in_order(threads, &names, &|name: &String| {
                LintPipeline::effect_program_path(index, name).map(|p| key(&p))
            });
            for (name, path) in names.into_iter().zip(found) {
                out.programs.insert(name, Some(path));
            }
            for (path, item) in frontier.into_iter().zip(loaded) {
                let Some(item) = item else {
                    continue;
                };
                for name in item.program_names() {
                    if let Some(Ok(p)) = &out.programs[name] {
                        pending.push(p.clone());
                    }
                }
                out.by_path.insert(path, Some(out.files.len()));
                out.files.push(item);
            }
        }
        out
    }

    fn summaries_from(
        &self,
        root: Option<(&Path, &Expansion, Option<&ExpandedUnit>)>,
        known: &[PathBuf],
        threads: usize,
        detail: oxabl_effects::Detail,
    ) -> WorkspaceEffects {
        let index = self.batch_index();
        let index = self.effect_index(&index);
        let Reached {
            mut files,
            by_path,
            programs,
        } = self.reach(
            Walk {
                config: self.config(),
                fs: self.file_system(),
                preprocess: self.preprocess(),
                root,
                detail,
                index,
            },
            known,
            threads,
        );
        let mut bases = Vec::new();
        let mut size = 0u32;
        for f in &files {
            bases.push(size);
            size += f.effects.units().len() as u32;
        }
        let find = |fi: usize, kind: UnitKind, name: &str| {
            files[fi]
                .effects
                .units()
                .iter()
                .find(|u| {
                    u.kind == kind
                        && u.name
                            .as_deref()
                            .is_some_and(|n| n.eq_ignore_ascii_case(name))
                })
                .map(|u| Callee::Node(bases[fi] + u.unit.index() as u32))
                .unwrap_or(Callee::Unknown(UnknownCall::NoRoutine))
        };
        let program = |name: &str| -> Result<usize, UnknownCall> {
            let p = programs
                .get(name)
                .ok_or(UnknownCall::NotFound)?
                .as_ref()
                .ok_or(UnknownCall::NotFound)?
                .as_ref()
                .map_err(|u| *u)?;
            by_path
                .get(p)
                .copied()
                .flatten()
                .ok_or(UnknownCall::Unusable)
        };
        let resolve = |fi, target: &CallTarget| -> Option<Callee> {
            Some(match target {
                CallTarget::Procedure(n) => find(fi, UnitKind::Procedure, n),
                CallTarget::Function(n) => find(fi, UnitKind::Function, n),
                CallTarget::Method(n) => find(fi, UnitKind::Method, n),
                CallTarget::Program(n) => program(n)
                    .map(|i| Callee::Node(bases[i]))
                    .unwrap_or_else(Callee::Unknown),
                CallTarget::InProgram {
                    program: p,
                    procedure,
                } => program(p)
                    .map(|i| find(i, UnitKind::Procedure, procedure))
                    .unwrap_or_else(Callee::Unknown),
                CallTarget::Unknown { reason, .. } => Callee::Unknown(*reason),
                CallTarget::Library(_) => return None,
            })
        };
        let indices: Vec<usize> = (0..files.len()).collect();
        let per_file = map_in_order(threads, &indices, &|&fi: &usize| {
            let f = &files[fi];
            let mut nodes = Vec::with_capacity(f.effects.units().len());
            let mut names = Vec::with_capacity(f.effects.units().len());
            let mut callees = HashMap::new();
            let mut remote = Vec::with_capacity(f.effects.units().len());
            for u in f.effects.units() {
                remote.push(
                    u.calls
                        .iter()
                        .any(|c| c.kind == oxabl_index::calls::CallKind::Remote),
                );
                let mut node = Node::of_unit(&f.effects, u, |c| {
                    if c.kind == oxabl_index::calls::CallKind::Remote {
                        None
                    } else {
                        resolve(fi, &c.target)
                    }
                });
                node.unknown.extend_from_slice(&f.incomplete);
                nodes.push(node);
                names.push(format!(
                    "{}::{}",
                    f.path.display(),
                    u.name.as_deref().unwrap_or(u.kind.as_str())
                ));
                for c in &u.calls {
                    if let Some(Callee::Node(n)) = resolve(fi, &c.target) {
                        callees.insert(c.at.start, n);
                    }
                }
            }
            (nodes, names, callees, remote)
        });
        if detail == oxabl_effects::Detail::Tables {
            // The summaries are built: a lint run asks nothing more of the
            // effects, and holds the file to its end.
            for f in &mut files {
                f.effects.drop_effects();
            }
        }
        let mut nodes = Vec::with_capacity(size as usize);
        let mut names = Vec::with_capacity(size as usize);
        let mut callees_by_file = Vec::with_capacity(files.len());
        let mut remote = Vec::with_capacity(size as usize);
        for (n, s, c, r) in per_file {
            nodes.extend(n);
            names.extend(s);
            callees_by_file.push(c);
            remote.extend(r);
        }
        let solved = Arc::new(summary::summarize(&nodes, &summary::graph_of(&nodes)));
        let names = Arc::new(names);
        let remote = Arc::new(reaches(&nodes, remote));
        let mut out = WorkspaceEffects::default();
        for (fi, (f, callees)) in files.into_iter().zip(callees_by_file).enumerate() {
            let base = bases[fi] as usize;
            let end = base + f.effects.units().len();
            out.files.insert(
                f.path,
                EffectFile {
                    effects: f.effects,
                    lines: f.lines,
                    root_units: f.root_units,
                    root_headers: f.root_headers,
                    unit_includes: f.unit_includes,
                    unknown_calls: nodes[base..end]
                        .iter()
                        .map(|n| {
                            n.calls
                                .iter()
                                .filter(|(c, _)| matches!(c, Callee::Unknown(_)))
                                .count()
                        })
                        .collect(),
                    summary_range: base..end,
                    callees,
                    solved: Arc::clone(&solved),
                    names: Arc::clone(&names),
                    remote: Arc::clone(&remote),
                    includes: f.includes,
                    fingerprint: f.fingerprint,
                },
            );
        }
        out
    }
}

/// What a lint run (`oxabl check`, one cycle of `oxabl check --watch`) knows
/// of the programs that its files run. Nothing is read until a finding asks
/// whether a callee writes a record, so a run with no such finding reads no
/// callee. The handles of a run share one of these
/// ([`LintPipeline::with_run_summaries`]).
///
/// An answer depends on the callee and each program that it reaches, as they
/// are on disk, and on the configuration of the run. It does not depend on who
/// asks or in which order, so the thread count changes no finding.
#[derive(Debug, Default)]
pub struct RunSummaries {
    files: Mutex<HashMap<PathBuf, FileSlot>>,
    /// Per asked routine: whether it is known to write no database record.
    answers: Mutex<HashMap<RoutineKey, bool>>,
}

/// A file that a thread reads once; `None` when it cannot be read.
type FileSlot = Arc<OnceLock<Option<Arc<CalleeFile>>>>;

/// A file and the place of one of its units.
type RoutineKey = (PathBuf, usize);

/// What the summaries read of one file that a run reaches.
#[derive(Debug)]
struct CalleeFile {
    units: Vec<CalleeUnit>,
}

#[derive(Debug)]
struct CalleeUnit {
    kind: UnitKind,
    name: Option<String>,
    /// The direct facts. A call of it names its target by place in `targets`.
    node: Node,
    targets: Vec<CallTarget>,
}

impl CalleeFile {
    fn of(file: Direct) -> CalleeFile {
        let units = file
            .effects
            .units()
            .iter()
            .map(|unit| {
                let mut targets = Vec::new();
                let mut named = 0u32;
                let mut node = Node::of_unit(&file.effects, unit, |call| {
                    // A call that runs in another session is left out.
                    (call.kind != oxabl_index::calls::CallKind::Remote).then(|| {
                        targets.push(call.target.clone());
                        named += 1;
                        Callee::Node(named - 1)
                    })
                });
                node.unknown.extend_from_slice(&file.incomplete);
                // Kept to the end of the run, and collected before the
                // duplicates were removed.
                node.effects.shrink_to_fit();
                node.calls.shrink_to_fit();
                targets.shrink_to_fit();
                CalleeUnit {
                    kind: unit.kind,
                    name: unit.name.clone(),
                    node,
                    targets,
                }
            })
            .collect();
        CalleeFile { units }
    }

    fn procedure(&self, kind: UnitKind, name: &str) -> Option<usize> {
        self.units.iter().position(|u| {
            u.kind == kind
                && u.name
                    .as_deref()
                    .is_some_and(|n| n.eq_ignore_ascii_case(name))
        })
    }
}

/// The answers of a [`RunSummaries`] for the calls of one file.
pub(crate) struct RunCallees<'a, 'f> {
    pub(crate) summaries: &'a RunSummaries,
    pub(crate) pipeline: &'a LintPipeline<'f>,
}

impl CalleeSummaries for RunCallees<'_, '_> {
    fn callee_writes_nothing(&self, at: u32, calls: &FileCalls) -> bool {
        // A `RUN` that a finding reports names no routine of its own file, so
        // only a call of another program can have a summary.
        calls
            .sites
            .iter()
            .filter(|site| site.at.start == at)
            .any(|site| {
                program_of(&site.target).is_some()
                    && self.summaries.writes_nothing(self.pipeline, &site.target)
            })
    }
}

impl RunSummaries {
    fn file(&self, walk: &Walk<'_, '_>, path: &Path) -> Option<Arc<CalleeFile>> {
        let cell = {
            let mut files = self.files.lock().unwrap_or_else(|e| e.into_inner());
            Arc::clone(files.entry(path.to_path_buf()).or_default())
        };
        // Outside the lock of the map: threads read different files at once.
        cell.get_or_init(|| load(walk, path).map(|file| Arc::new(CalleeFile::of(file))))
            .clone()
    }

    /// The routine that `target`, a call of `from`, names: `Ok(None)` for a
    /// call that the summaries leave out, `Err` for one that is not known.
    fn routine(
        &self,
        walk: &Walk<'_, '_>,
        from: Option<(&Path, &CalleeFile)>,
        target: &CallTarget,
    ) -> Result<Option<(PathBuf, Arc<CalleeFile>, usize)>, UnknownCall> {
        let program = |name: &str| {
            let path = key(&LintPipeline::effect_program_path(walk.index, name)?);
            let file = self.file(walk, &path).ok_or(UnknownCall::Unusable)?;
            Ok((path, file))
        };
        let own = |kind, name: &str| {
            let (path, file) = from.ok_or(UnknownCall::NoRoutine)?;
            let unit = file.procedure(kind, name).ok_or(UnknownCall::NoRoutine)?;
            let file = self.file(walk, path).ok_or(UnknownCall::Unusable)?;
            Ok(Some((path.to_path_buf(), file, unit)))
        };
        match target {
            CallTarget::Procedure(n) => own(UnitKind::Procedure, n),
            CallTarget::Function(n) => own(UnitKind::Function, n),
            CallTarget::Method(n) => own(UnitKind::Method, n),
            // The main block is the first unit of a file.
            CallTarget::Program(n) => program(n).map(|(path, file)| Some((path, file, 0))),
            CallTarget::InProgram {
                program: p,
                procedure,
            } => {
                let (path, file) = program(p)?;
                let unit = file
                    .procedure(UnitKind::Procedure, procedure)
                    .ok_or(UnknownCall::NoRoutine)?;
                Ok(Some((path, file, unit)))
            }
            CallTarget::Unknown { reason, .. } => Err(*reason),
            CallTarget::Library(_) => Ok(None),
        }
    }

    /// Whether the routine that `target` names is known to write no record.
    fn writes_nothing(&self, pipeline: &LintPipeline<'_>, target: &CallTarget) -> bool {
        let fallback = pipeline.batch_index();
        let walk = Walk {
            config: pipeline.config(),
            fs: pipeline.file_system(),
            preprocess: pipeline.preprocess(),
            root: None,
            detail: oxabl_effects::Detail::Tables,
            index: pipeline.effect_index(&fallback),
        };
        let Ok(Some(asked)) = self.routine(&walk, None, target) else {
            return false;
        };
        let asked_key = (asked.0.clone(), asked.2);
        let answers = || self.answers.lock().unwrap_or_else(|e| e.into_inner());
        if let Some(&answer) = answers().get(&asked_key) {
            return answer;
        }
        let answer = self.solve(&walk, asked);
        answers().insert(asked_key, answer);
        answer
    }

    /// Solve the summary of `asked` over the routines that it reaches. It
    /// stops at the first that writes or is not all known: that fact reaches
    /// each caller.
    fn solve(&self, walk: &Walk<'_, '_>, asked: (PathBuf, Arc<CalleeFile>, usize)) -> bool {
        let mut ids: HashMap<RoutineKey, u32> = HashMap::new();
        ids.insert((asked.0.clone(), asked.2), 0);
        let mut pending = vec![asked];
        let mut nodes: Vec<Node> = Vec::new();
        // A routine gets its id when it is first seen and its node in that order.
        let mut found = 1u32;
        while nodes.len() < pending.len() {
            let (path, file, unit) = pending[nodes.len()].clone();
            let unit = &file.units[unit];
            if !unit.node.unknown.is_empty() || unit.node.effects.iter().any(|e| e.op.writes()) {
                return false;
            }
            let mut calls = Vec::with_capacity(unit.node.calls.len());
            for &(callee, depth) in &unit.node.calls {
                let Callee::Node(target) = callee else {
                    return false;
                };
                let target = &unit.targets[target as usize];
                match self.routine(walk, Some((&path, &file)), target) {
                    Err(_) => return false,
                    Ok(None) => {}
                    Ok(Some(next)) => {
                        let id = *ids.entry((next.0.clone(), next.2)).or_insert_with(|| {
                            pending.push(next);
                            found += 1;
                            found - 1
                        });
                        calls.push((Callee::Node(id), depth));
                    }
                }
            }
            nodes.push(Node {
                effects: unit.node.effects.clone(),
                calls,
                unknown: Vec::new(),
            });
        }
        summary::summarize(&nodes, &summary::graph_of(&nodes))[0].known_no_writes()
    }
}

/// Per node: whether it, or a node it calls, is marked in `marked`.
fn reaches(nodes: &[Node], mut marked: Vec<bool>) -> Vec<bool> {
    let mut callers: Vec<Vec<u32>> = vec![Vec::new(); nodes.len()];
    for (caller, node) in nodes.iter().enumerate() {
        for (callee, _) in &node.calls {
            if let Callee::Node(callee) = callee
                && let Some(list) = callers.get_mut(*callee as usize)
            {
                list.push(caller as u32);
            }
        }
    }
    let mut pending: Vec<u32> = (0..nodes.len() as u32)
        .filter(|n| marked[*n as usize])
        .collect();
    while let Some(node) = pending.pop() {
        for &caller in &callers[node as usize] {
            if !marked[caller as usize] {
                marked[caller as usize] = true;
                pending.push(caller);
            }
        }
    }
    marked
}

fn program_of(target: &CallTarget) -> Option<&String> {
    match target {
        CallTarget::Program(p) => Some(p),
        CallTarget::InProgram { program, .. } => Some(program),
        _ => None,
    }
}

/// `f` over `items` on up to `threads` threads, the results in item order.
/// One thread or one item runs on the calling thread.
fn map_in_order<T: Sync, R: Send>(
    threads: usize,
    items: &[T],
    f: &(impl Fn(&T) -> R + Sync),
) -> Vec<R> {
    let threads = threads.min(items.len());
    if threads <= 1 {
        return items.iter().map(f).collect();
    }
    let next = std::sync::atomic::AtomicUsize::new(0);
    let mut done: Vec<(usize, R)> = std::thread::scope(|scope| {
        let workers: Vec<_> = (0..threads)
            .map(|_| {
                let next = &next;
                oxabl_common::stack::builder()
                    .spawn_scoped(scope, move || {
                        let mut out = Vec::new();
                        loop {
                            let i = next.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                            let Some(item) = items.get(i) else { break };
                            out.push((i, f(item)));
                        }
                        out
                    })
                    .expect("failed to spawn an analysis thread")
            })
            .collect();
        workers
            .into_iter()
            .flat_map(|w| w.join().unwrap_or_else(|e| std::panic::resume_unwind(e)))
            .collect()
    });
    done.sort_unstable_by_key(|(i, _)| *i);
    done.into_iter().map(|(_, r)| r).collect()
}

/// A routine whose database effects a hover shows.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Routine {
    /// An internal procedure, function or method of `file`.
    Unit {
        file: PathBuf,
        kind: UnitKind,
        name: String,
        /// Another body than the one the unit declares may run.
        elsewhere: Option<Elsewhere>,
    },
    /// The main block of the program `file`.
    Program(PathBuf),
}

/// Why a call of a routine may run another body than the one oxabl sees.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Elsewhere {
    /// A method that a subclass can override.
    Override,
    /// A method of an interface: the implementing class supplies the body.
    Implementation,
    /// `PROCEDURE p IN SUPER`: a super procedure supplies the body.
    SuperProcedure,
    /// `PROCEDURE p IN h`: the procedure that the handle names supplies it.
    Handle,
}

impl Elsewhere {
    fn reason(self) -> &'static str {
        match self {
            Elsewhere::Override => "an override in a subclass may run instead of this method",
            Elsewhere::Implementation => {
                "the class that implements the interface supplies the body"
            }
            Elsewhere::SuperProcedure => "the body runs in a super procedure",
            Elsewhere::Handle => "the body runs in the procedure that the handle names",
        }
    }
}

impl Routine {
    /// The file that declares the routine.
    pub fn file(&self) -> &Path {
        match self {
            Routine::Unit { file, .. } | Routine::Program(file) => file,
        }
    }
}

/// The most table lines a hover lists; the rest are counted.
const MAX_EFFECT_LINES: usize = 12;
/// Field names that a routine's hover lists in each of its two field lines.
const MAX_FIELD_NAMES: usize = 10;

impl WorkspaceEffects {
    /// The database effects of `routine` as Markdown: each table with its
    /// operations and locks, direct effects apart from those through a call,
    /// and why the summary may miss effects. `None` when the summaries do not
    /// hold the routine, or hold more than one routine of its name. A routine
    /// without a body whose body runs [`Elsewhere`] has no known effects.
    pub fn routine_markdown(&self, routine: &Routine) -> Option<String> {
        let (file, kind, name, elsewhere) = match routine {
            Routine::Unit {
                file,
                kind,
                name,
                elsewhere,
            } => (file, *kind, Some(name.as_str()), *elsewhere),
            Routine::Program(file) => (file, UnitKind::Main, None, None),
        };
        let effects = self.file(file)?;
        // A declaration without a body (an interface method) has no unit.
        let bodiless = elsewhere.map(|elsewhere| {
            format!(
                "**Database effects**\n\nNo known database effects.\n\n\
                 **Incomplete:** effects may be missing: {}.",
                elsewhere.reason()
            )
        });
        let mut matching = effects.effects.units().iter().enumerate().filter(|(_, u)| {
            u.kind == kind
                && match name {
                    Some(name) => u
                        .name
                        .as_deref()
                        .is_some_and(|n| n.eq_ignore_ascii_case(name)),
                    None => true,
                }
        });
        let Some((at, _)) = matching.next() else {
            return bodiless;
        };
        if matching.next().is_some() {
            return None;
        }
        Some(effects.unit_markdown(at, file, elsewhere))
    }

    /// Every file the summaries read: each analysed file and its includes.
    pub fn sources(&self) -> impl Iterator<Item = &Path> {
        self.files.iter().flat_map(|(path, file)| {
            std::iter::once(path.as_path()).chain(file.includes.iter().map(PathBuf::as_path))
        })
    }

    /// Whether the summaries read `path`, as `spell` writes paths (for one
    /// client, its canonical form). The index of [`Self::sources`] is built on
    /// the first call and kept, so `spell` must be the same on every call.
    pub fn reads(&self, path: &Path, spell: &dyn Fn(&Path) -> PathBuf) -> bool {
        self.read_index
            .get_or_init(|| self.sources().map(spell).collect())
            .contains(path)
    }
}

impl EffectFile {
    /// The effects of unit `at`. Its direct effects come from its summary; each
    /// routine it calls has its lines from the callee's own summary, so a route
    /// lists all that the callee does, also what the unit does itself.
    fn unit_markdown(&self, at: usize, file: &Path, elsewhere: Option<Elsewhere>) -> String {
        let summary = &self.summaries()[at];
        let own = (self.summary_range.start + at) as u32;
        let mut lines: BTreeMap<(String, Option<String>), Vec<String>> = BTreeMap::new();
        let mut add = |table: &str, via: Option<String>, op: String| {
            let ops = lines.entry((table.to_string(), via)).or_default();
            if !ops.contains(&op) {
                ops.push(op);
            }
        };
        for effect in summary.effects.iter().filter(|e| e.via.is_none()) {
            add(&effect.table, None, op_text(effect));
        }
        let mut callees: Vec<u32> = self.effects.units()[at]
            .calls
            .iter()
            .filter(|call| call.kind != oxabl_index::calls::CallKind::Remote)
            .filter_map(|call| self.callees.get(&call.at.start).copied())
            .filter(|node| *node != own)
            .collect();
        callees.sort_unstable();
        callees.dedup();
        for node in callees {
            let Some(callee) = self.solved.get(node as usize) else {
                continue;
            };
            let via = self.via_label(node, file);
            for effect in &callee.effects {
                add(&effect.table, Some(via.clone()), op_text(effect));
            }
        }
        let mut reasons: Vec<&str> = summary.partial.iter().map(|p| partial_text(*p)).collect();
        if self.remote.get(own as usize).copied().unwrap_or(true) {
            reasons.push("a program run on an AppServer (`RUN ... ON SERVER`)");
        }
        if let Some(elsewhere) = elsewhere {
            reasons.push(elsewhere.reason());
        }
        let mut out = String::from("**Database effects**");
        if lines.is_empty() {
            out.push_str(if reasons.is_empty() {
                "\n\nNo database effects."
            } else {
                "\n\nNo known database effects."
            });
        }
        let total = lines.len();
        // Direct lines sort before routed ones of the same table (`None` first).
        for ((table, via), ops) in lines.into_iter().take(MAX_EFFECT_LINES) {
            let table = match table.strip_prefix('?') {
                Some(name) => format!("`{name}` (not in the schema)"),
                None => format!("`{table}`"),
            };
            out.push_str(&format!("\n- {table}"));
            if let Some(via) = via {
                out.push_str(&format!(" through `{via}`"));
            }
            out.push_str(&format!(": {}", ops.join(", ")));
        }
        if total > MAX_EFFECT_LINES {
            out.push_str(&format!("\n- and {} more", total - MAX_EFFECT_LINES));
        }
        out.push_str(&self.field_lines(at));
        if !reasons.is_empty() {
            out.push_str(&format!(
                "\n\n**Incomplete:** effects may be missing: {}.",
                reasons.join("; ")
            ));
        }
        out
    }

    /// The fields the unit's own statements write and read: `Writes fields:`
    /// and `Reads fields:` lines, at most [`MAX_FIELD_NAMES`] names each.
    fn field_lines(&self, at: usize) -> String {
        let unit = self.effects.units()[at].unit;
        let mut written = Names::default();
        let mut read = Names::default();
        for e in self.effects.unit_effects(unit) {
            let table = match &e.table {
                oxabl_scope::Table::Unknown(_)
                | oxabl_scope::Table::Ambiguous { .. }
                | oxabl_scope::Table::NotKnown { .. } => continue,
                t => t.name(),
            };
            written.add(
                table,
                &e.fields.written,
                e.fields.all_written,
                &e.fields.except,
            );
            read.add(table, &e.fields.read, e.fields.all_read, &[]);
        }
        let mut out = String::new();
        for (label, names) in [("Writes", written), ("Reads", read)] {
            out.push_str(&names.line(label));
        }
        out
    }

    /// The routine a summary node names: its name in `file`, the program's
    /// file name for a main block, else `name in file`.
    fn via_label(&self, node: u32, file: &Path) -> String {
        let Some((path, unit)) = self.callee_name(node).and_then(|n| n.rsplit_once("::")) else {
            return "a call".to_string();
        };
        let path = Path::new(path);
        let file_name = path
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_default();
        if unit == UnitKind::Main.as_str() {
            return file_name;
        }
        if path == key(file) {
            unit.to_string()
        } else {
            format!("{unit} in {file_name}")
        }
    }
}

/// The distinct `table.field` names of one hover line, in the order of the
/// statements. Only the first [`MAX_FIELD_NAMES`] are kept, with the count of
/// all.
#[derive(Default)]
struct Names {
    shown: Vec<String>,
    seen: std::collections::HashSet<String>,
}

impl Names {
    /// `all` adds `table.*`, or `table.* except a, b` when an `EXCEPT` list
    /// leaves fields out.
    fn add(&mut self, table: &str, fields: &[String], all: bool, except: &[String]) {
        let named = fields.iter().map(|f| format!("{table}.{f}"));
        let every = match except {
            [] => format!("{table}.*"),
            list => format!("{table}.* except {}", list.join(", ")),
        };
        for name in named.chain(all.then_some(every)) {
            if self.seen.insert(name.clone()) && self.shown.len() < MAX_FIELD_NAMES {
                self.shown.push(name);
            }
        }
    }

    fn line(&self, label: &str) -> String {
        if self.shown.is_empty() {
            return String::new();
        }
        let more = self.seen.len() - self.shown.len();
        let more = if more > 0 {
            format!(", +{more} more")
        } else {
            String::new()
        };
        format!("\n\n{label} fields: {}{more}", self.shown.join(", "))
    }
}

fn op_text(effect: &summary::SummaryEffect) -> String {
    match effect.op {
        oxabl_effects::Op::Read => format!("read {}", lock_name(effect.lock)),
        op => op.as_str().to_string(),
    }
}

fn lock_name(lock: summary::SummaryLock) -> &'static str {
    use oxabl_scope::LockMode;
    match lock {
        summary::SummaryLock::Mode(LockMode::NoLock) => "NO-LOCK",
        summary::SummaryLock::Mode(LockMode::ShareLock) => "SHARE-LOCK",
        summary::SummaryLock::Mode(LockMode::ExclusiveLock) => "EXCLUSIVE-LOCK",
        summary::SummaryLock::Default => "SHARE-LOCK (default)",
        summary::SummaryLock::None | summary::SummaryLock::Unknown => "(lock unknown)",
    }
}

fn partial_text(partial: summary::Partial) -> &'static str {
    use oxabl_effects::EffectUnknown;
    match partial {
        summary::Partial::Unit(reason) => match reason {
            EffectUnknown::Dynamic => "a dynamic query or buffer",
            EffectUnknown::SkippedStatement => "a statement oxabl does not read names a table",
            EffectUnknown::UnknownTable => "a read or write of a table the schema does not have",
            EffectUnknown::UnplacedTable => {
                "a read or write of a name that may be a table of the schema"
            }
            EffectUnknown::NoSchema => "no schema is loaded",
            EffectUnknown::UnexpandedInclude => "an include was not expanded",
            EffectUnknown::RecoveredParse => "the parse recovered from an error",
            EffectUnknown::TooComplex => "the analysis reached its work limit",
            EffectUnknown::DynamicField => "a field named at run time",
        },
        summary::Partial::Call(reason) => match reason {
            UnknownCall::Dynamic => "a dynamic call (`RUN VALUE`, `DYNAMIC-FUNCTION`, ...)",
            UnknownCall::Handle => "a call through a handle oxabl cannot follow",
            UnknownCall::Super => "a call to a super procedure",
            UnknownCall::Event => "a `PUBLISH`",
            UnknownCall::Method => "a method call on an object or handle",
            UnknownCall::Unexpanded => "a call target the preprocessor did not expand",
            UnknownCall::NotFound => "a program no file on the include path supplies",
            UnknownCall::Unusable => "a program oxabl cannot read",
            UnknownCall::Ambiguous => "a program that several files supply",
            UnknownCall::NoRoutine => "a procedure its program does not declare",
        },
        summary::Partial::Bound => "the call graph or the summary reached a size limit",
    }
}

#[cfg(test)]
mod table_name_tests {
    use super::names_table;

    #[test]
    fn a_summary_name_matches_with_or_without_its_marks() {
        assert!(names_table("Customer", "customer"));
        assert!(names_table("?Customer", "customer"));
        assert!(names_table("?shop.Customer", "customer"));
        assert!(names_table("shop.Customer", "CUSTOMER"));
        assert!(!names_table("?shop.Customers", "customer"));
        assert!(!names_table("?shop.Customer", "shop"));
    }
}
