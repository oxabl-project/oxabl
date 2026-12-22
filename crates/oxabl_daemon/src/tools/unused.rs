//! The routines and members that nothing calls, for `oxabl unused`
//! (`docs/design/references.md`, "Members that nothing calls").
//!
//! The search is the one of find references. Each file that declares something
//! is analysed once; what its own unit does not use is then searched in the
//! other files that can name it, each file once for all of them.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use oxabl_pipeline::{
    Declared, DeclaredKind, EdgeKind, Gap, ReferenceMemo, Referent, SearchMemo, Subject, Target,
    UNKNOWN_FILE_SHORT, UnitReferences, fold_gaps,
};
use oxabl_workspace::Excludes;

use super::CANCELLED;
use super::text::Lines;
use super::unit::Unit;
use crate::db::NavigationUnit;
use crate::hierarchy::may_override_each;
use crate::methods::{ReferenceGraph, reference_graph};
use crate::references::{MAX_UNITS, search_units};
use crate::session::{SessionHost, canonical_path};

/// What to report.
#[derive(Debug, Default)]
pub struct UnusedQuery {
    /// The files whose declarations are reported. Empty: every file of the
    /// workspace.
    pub files: Vec<PathBuf>,
}

/// One routine or member that nothing calls.
#[derive(Debug, Clone)]
pub struct UnusedMember {
    /// The file that writes the name.
    pub path: PathBuf,
    /// 1-based.
    pub line: u32,
    pub column: u32,
    pub name: String,
    pub kind: DeclaredKind,
    /// The class of a member.
    pub class: Option<String>,
    /// Why something can call it all the same. Empty: nothing calls it.
    pub reasons: Vec<String>,
}

/// The files that can call anything of the report, because oxabl cannot read
/// them in full.
#[derive(Debug, Clone)]
pub struct UnreadFiles {
    pub count: usize,
    /// The first of them in path order.
    pub first: PathBuf,
}

#[derive(Debug, Default)]
pub struct UnusedReport {
    /// In the order of path and line.
    pub members: Vec<UnusedMember>,
    /// The routines and members that the files declare.
    pub declared: usize,
    /// Those of them that a configured entry point leaves out.
    pub entry_points: usize,
    /// The files that declare them or were searched for their uses.
    pub searched_files: usize,
    /// The analyses the search ran.
    pub analyses: usize,
    /// What holds for every row.
    pub notes: Vec<String>,
    /// Said here and in `notes`, never in a row.
    pub unread_files: Option<UnreadFiles>,
    /// The files that gave no declarations, and why.
    pub not_analysed: Vec<(PathBuf, String)>,
    pub warnings: Vec<String>,
}

/// What holds for every report: no search sees past the workspace.
const OUTSIDE: &str = "callers outside the workspace are not known: another application, an \
                       AppServer or web client, or a scheduled job can call any of these";

/// One declaration, as the units that expand it found it.
struct Member {
    declared: Declared,
    /// The unit that asked for each referent, and the referent.
    referents: Vec<(PathBuf, Referent)>,
    used: bool,
    gaps: Vec<Gap>,
    unresolved: usize,
    reasons: BTreeSet<String>,
}

/// What each pass over files needs.
struct Run<'a> {
    host: &'a SessionHost,
    root: &'a Path,
    stop: &'a dyn Fn() -> bool,
}

/// What the passes analysed, and what they could not.
#[derive(Default)]
struct Passes {
    analysed: Vec<PathBuf>,
    not_analysed: BTreeMap<PathBuf, String>,
}

/// What one unit holds of its own declarations.
#[derive(Default)]
struct Declaring {
    members: Vec<(Declared, Option<Referent>, Use)>,
    appbuilder: bool,
}

/// What one unit holds of one referent.
#[derive(Default)]
struct Use {
    used: bool,
    gaps: Vec<Gap>,
    unresolved: usize,
}

impl Use {
    /// A use is any place but the declaration and the places inside it: a
    /// routine that only calls itself has no caller.
    fn of(found: UnitReferences, declared: &Declared) -> Self {
        let inside = |place: &Target| match (&declared.whole, place.span) {
            (
                Some(Target {
                    path,
                    span: Some(whole),
                }),
                Some(span),
            ) => place.path == *path && whole.start <= span.start && span.end <= whole.end,
            _ => false,
        };
        Use {
            used: found
                .occurrences
                .iter()
                .any(|occurrence| !occurrence.declaration && !inside(&occurrence.place)),
            gaps: found.gaps,
            unresolved: found.unresolved_calls,
        }
    }
}

/// The routines and members of `query` that nothing in the workspace of `root`
/// calls.
pub(super) fn unused(
    host: &SessionHost,
    root: &Path,
    query: &UnusedQuery,
    cancel: &AtomicBool,
) -> Result<UnusedReport, String> {
    let unit = Unit::open(host, root, cancel)?;
    let root = unit.root.clone();
    let discovered = discovered_files(&unit)?;
    let mut report = UnusedReport {
        notes: vec![OUTSIDE.to_string()],
        warnings: unit.warnings.to_vec(),
        ..UnusedReport::default()
    };
    let (graph, unsearched) = searched_graph(host, &root)?;
    let wanted: Option<Arc<BTreeSet<PathBuf>>> = (!query.files.is_empty()).then(|| {
        let files = query.files.iter().map(|file| canonical_path(file));
        Arc::new(files.collect())
    });
    let declaring = Arc::new(declaring_units(
        &discovered,
        wanted.as_deref(),
        graph.as_ref(),
    ));
    let entry = EntryPoints::new(&unit, &mut report.warnings);
    let stop = || cancel.load(Ordering::Relaxed);
    let mut passes = Passes::default();
    let run = Run {
        host,
        root: &root,
        stop: &stop,
    };
    let members = declare(&run, &declaring, wanted, &mut passes);
    report.declared = members.len();
    let mut members: Vec<Member> = members
        .into_values()
        .filter(|member| !entry.holds(&root, &member.declared))
        .collect();
    report.entry_points = report.declared - members.len();

    if let Some(graph) = &graph {
        search(&run, graph, &mut members, &mut passes);
    }
    if stop() {
        return Err(CANCELLED.to_string());
    }
    members.retain(|member| !member.used);
    for member in &mut members {
        if member.referents.iter().any(|(_, r)| !r.is_local()) {
            member.reasons.extend(unsearched.iter().cloned());
        }
    }
    overrides(host, &root, &mut members);
    add_rows(&unit, members, &mut report);
    if let Some(graph) = &graph {
        say_unread_files(&root, graph, &mut report);
    }
    report.searched_files = passes.analysed.iter().collect::<BTreeSet<_>>().len();
    report.analyses = passes.analysed.len();
    report.not_analysed = passes.not_analysed.into_iter().collect();
    Ok(report)
}

/// The source files of the workspace.
fn discovered_files(unit: &Unit<'_>) -> Result<Vec<PathBuf>, String> {
    let pipeline = &unit.config.pipeline;
    let files = oxabl_workspace::discover_path_in_excluding(
        &unit.root,
        &pipeline.root_extensions,
        pipeline.exclude_root(&unit.root),
        &pipeline.source_excludes,
    )
    .map_err(|error| error.to_string())?;
    Ok(files.iter().map(|file| canonical_path(file)).collect())
}

/// The index that the search over other files reads, and why a use in another
/// file can be missed, for every member that other files can name.
fn searched_graph(
    host: &SessionHost,
    root: &Path,
) -> Result<(Option<ReferenceGraph>, Vec<String>), String> {
    let graph = reference_graph(host, root).map_err(|error| error.to_string())?;
    Ok(match graph {
        Ok(graph) => {
            let gaps = graph.gaps.clone();
            (Some(graph), gaps)
        }
        Err(reason) => (
            None,
            vec![format!("other files are not searched: {reason}")],
        ),
    })
}

/// One row for each member, in the order of path and line.
fn add_rows(unit: &Unit<'_>, members: Vec<Member>, report: &mut UnusedReport) {
    let mut texts: HashMap<PathBuf, Option<Lines>> = HashMap::new();
    let mut standing = BTreeSet::new();
    for member in members {
        let Member {
            declared,
            gaps,
            unresolved,
            mut reasons,
            ..
        } = member;
        for gap in fold_gaps(gaps) {
            if gap.standing {
                standing.insert(gap.reason);
            } else {
                reasons.insert(gap.reason);
            }
        }
        if unresolved > 0 {
            reasons.insert(format!(
                "{unresolved} call(s) of a routine of this name go through a handle, a super \
                 procedure or an object whose class oxabl does not know"
            ));
        }
        let path = declared.selection.path.clone();
        let lines = texts
            .entry(path.clone())
            .or_insert_with(|| unit.read(&path).ok().map(Lines::new));
        let offset = declared.selection.span.map_or(0, |span| span.start);
        let (line, column) = lines
            .as_ref()
            .map_or((1, 1), |lines| lines.position(offset));
        report.members.push(UnusedMember {
            path,
            line,
            column,
            name: declared.name,
            kind: declared.kind,
            class: declared.class,
            reasons: reasons.into_iter().collect(),
        });
    }
    report.notes.extend(standing);
    report.members.sort_by(|a, b| {
        oxabl_common::cmp_paths(&a.path, &b.path).then((a.line, a.column).cmp(&(b.line, b.column)))
    });
}

fn say_unread_files(root: &Path, graph: &ReferenceGraph, report: &mut UnusedReport) {
    let files = graph.graph.files_that_can_hide_calls();
    let Some(&first) = files.first() else {
        return;
    };
    report.notes.push(format!(
        "{} file(s) of the workspace that oxabl cannot read in full can call any of these, \
         such as {}",
        files.len(),
        oxabl_workspace::relative_glob_path(root, first)
    ));
    report.unread_files = Some(UnreadFiles {
        count: files.len(),
        first: first.to_path_buf(),
    });
}

/// The units whose declarations are asked for: the files of the workspace, or
/// the wanted ones, with each unit that expands a wanted include file.
fn declaring_units(
    discovered: &[PathBuf],
    wanted: Option<&BTreeSet<PathBuf>>,
    graph: Option<&ReferenceGraph>,
) -> Vec<PathBuf> {
    let Some(wanted) = wanted else {
        return discovered.to_vec();
    };
    let discovered: BTreeSet<&PathBuf> = discovered.iter().collect();
    let mut units = BTreeSet::new();
    for file in wanted {
        let includers = graph.into_iter().flat_map(|graph| {
            graph
                .graph
                .file_edges(&Subject::file(file))
                .iter()
                .filter(|edge| {
                    matches!(
                        edge.kind,
                        EdgeKind::DirectInclude | EdgeKind::TransitiveInclude
                    )
                })
                .map(|edge| graph.graph.file_path(edge.file).to_path_buf())
        });
        let mut included = false;
        for includer in includers {
            included = true;
            units.insert(includer);
        }
        if !included || discovered.contains(file) {
            units.insert(file.clone());
        }
    }
    units.into_iter().collect()
}

/// What each of `units` declares, and whether it uses it.
fn declare(
    run: &Run<'_>,
    units: &Arc<Vec<PathBuf>>,
    wanted: Option<Arc<BTreeSet<PathBuf>>>,
    passes: &mut Passes,
) -> BTreeMap<(PathBuf, u32), Member> {
    let session_root = run.root.to_path_buf();
    let found = search_units(run.host, run.root, units, run.stop, move |unit, _| {
        declarations_of(unit, &session_root, wanted.as_deref())
    });
    let mut members: BTreeMap<(PathBuf, u32), Member> = BTreeMap::new();
    for (at, outcome) in found.outcomes {
        let declaring = match outcome {
            Ok(declaring) => declaring,
            Err(reason) => {
                passes.not_analysed.insert(units[at].clone(), reason);
                continue;
            }
        };
        for (declared, referent, used) in declaring.members {
            let start = declared.selection.span.map_or(0, |span| span.start);
            let key = (declared.selection.path.clone(), start);
            let member = members.entry(key).or_insert_with(|| Member {
                reasons: declared_reasons(&declared, declaring.appbuilder),
                declared,
                referents: Vec::new(),
                used: false,
                gaps: Vec::new(),
                unresolved: 0,
            });
            match referent {
                Some(referent) => member.referents.push((units[at].clone(), referent)),
                None => {
                    member
                        .reasons
                        .insert("oxabl cannot resolve this name".to_string());
                }
            }
            member.used |= used.used;
            member.gaps.extend(used.gaps);
            member.unresolved += used.unresolved;
        }
    }
    passes.analysed.extend(found.analysed);
    members
}

fn declarations_of(
    unit: &NavigationUnit<'_, '_, '_>,
    root: &Path,
    wanted: Option<&BTreeSet<PathBuf>>,
) -> Declaring {
    let mut memo = ReferenceMemo::default();
    let mut declaring = Declaring {
        members: Vec::new(),
        // The markers that the AppBuilder writes around each of its sections.
        appbuilder: unit
            .source
            .as_bytes()
            .windows(b"&ANALYZE-SUSPEND".len())
            .any(|window| window.eq_ignore_ascii_case(b"&ANALYZE-SUSPEND")),
    };
    for declared in unit.navigation.declarations() {
        let path = &declared.selection.path;
        let asked = match wanted {
            Some(wanted) => wanted.contains(&canonical_path(path)),
            None => path.starts_with(root),
        };
        let Some(span) = declared.selection.span.filter(|_| asked) else {
            continue;
        };
        let referent = unit.navigation.referent_at(&unit.spelled(path), span.start);
        let used = referent.as_ref().map_or_else(Use::default, |referent| {
            let mut used = Use::of(
                unit.navigation.references_with(referent, &mut memo),
                &declared,
            );
            used.gaps.extend(referent.gaps.iter().cloned());
            used
        });
        declaring.members.push((declared, referent, used));
    }
    declaring
}

/// What the declaration alone says about a caller that no search follows.
fn declared_reasons(declared: &Declared, appbuilder: bool) -> BTreeSet<String> {
    let mut reasons = BTreeSet::new();
    let routine = matches!(
        declared.kind,
        DeclaredKind::Procedure | DeclaredKind::Function
    );
    if declared.annotated {
        reasons.insert("an annotation stands before it: a framework can call it".to_string());
    }
    if declared.is_abstract {
        reasons.insert("it is abstract: each subclass must implement it".to_string());
    }
    if declared.kind == DeclaredKind::Procedure && declared.name.contains('.') {
        reasons.insert("it is an OCX event procedure: the control runs it".to_string());
    }
    if appbuilder && routine {
        reasons.insert(
            "the file is an AppBuilder file: its framework can run a routine by its name"
                .to_string(),
        );
    }
    reasons
}

/// What the pass over other files looks for.
struct Plan {
    /// Each file once.
    paths: Vec<PathBuf>,
    /// For each file, the members that can be named in it, as indexes into
    /// `referents`.
    wanted: Vec<Vec<usize>>,
    referents: Vec<(Referent, Declared)>,
    /// The member of each referent.
    members: Vec<usize>,
}

impl Plan {
    /// The files that can name a member which its own units do not use.
    fn new(root: &Path, graph: &ReferenceGraph, members: &mut [Member]) -> Self {
        let mut units: BTreeMap<PathBuf, Vec<usize>> = BTreeMap::new();
        let mut memo = SearchMemo::without_file_lists(Some(root));
        for (at, member) in members.iter_mut().enumerate() {
            if member.used {
                continue;
            }
            // Each unit that expands the include file of a declaration gave a
            // referent with the same reach, and one search serves them all.
            let mut searched = Vec::new();
            for (origin, referent) in &member.referents {
                if referent.is_local() || searched.contains(&&referent.reach) {
                    continue;
                }
                searched.push(&referent.reach);
                let found = referent.search_with(&graph.graph, origin, MAX_UNITS, &mut memo);
                member.gaps.extend(found.gaps);
                let counts = found.counts.into_iter();
                member
                    .reasons
                    .extend(counts.filter(|count| count != UNKNOWN_FILE_SHORT));
                for unit in found.units {
                    let held = units.entry(unit).or_default();
                    if held.last() != Some(&at) {
                        held.push(at);
                    }
                }
            }
        }
        let mut plan = Plan {
            paths: Vec::new(),
            wanted: Vec::new(),
            referents: Vec::new(),
            members: Vec::new(),
        };
        let mut slots = HashMap::new();
        for (path, held) in units {
            let wanted = held.iter().map(|&at| {
                *slots.entry(at).or_insert_with(|| {
                    let member = &members[at];
                    let referent = member.referents[0].1.clone();
                    plan.referents.push((referent, member.declared.clone()));
                    plan.members.push(at);
                    plan.referents.len() - 1
                })
            });
            plan.wanted.push(wanted.collect());
            plan.paths.push(path);
        }
        plan
    }
}

/// Whether each referent of `wanted` has a use in `unit`, and whether the unit
/// overrides it.
fn uses_in(
    unit: &NavigationUnit<'_, '_, '_>,
    wanted: &[usize],
    referents: &[(Referent, Declared)],
) -> Vec<(usize, Use, bool)> {
    let mut memo = ReferenceMemo::default();
    let mut declarations: Option<Vec<Declared>> = None;
    wanted
        .iter()
        .map(|&slot| {
            let (referent, declared) = &referents[slot];
            let used = Use::of(
                unit.navigation.references_with(referent, &mut memo),
                declared,
            );
            // A class that overrides the method needs it, whoever calls it.
            let overridden = declared.kind == DeclaredKind::Method
                && declarations
                    .get_or_insert_with(|| unit.navigation.declarations())
                    .iter()
                    .any(|other| {
                        other.is_override
                            && other.name.eq_ignore_ascii_case(&declared.name)
                            && other.class != declared.class
                    });
            (slot, used, overridden)
        })
        .collect()
}

/// Search the other files for the members that their own units do not use.
fn search(run: &Run<'_>, graph: &ReferenceGraph, members: &mut [Member], passes: &mut Passes) {
    let Plan {
        paths,
        wanted,
        referents,
        members: owners,
    } = Plan::new(run.root, graph, members);
    let paths = Arc::new(paths);
    let wanted = Arc::new(wanted);
    let held = Arc::clone(&wanted);
    let found = search_units(run.host, run.root, &paths, run.stop, move |unit, at| {
        uses_in(unit, &held[at], &referents)
    });
    passes.analysed.extend(found.analysed);
    for (at, outcome) in found.outcomes {
        let file = || oxabl_workspace::relative_glob_path(run.root, &paths[at]);
        match outcome {
            Ok(uses) => {
                for (slot, used, overridden) in uses {
                    let member = &mut members[owners[slot]];
                    member.used |= used.used;
                    member.gaps.extend(used.gaps);
                    member.unresolved += used.unresolved;
                    if overridden {
                        member.reasons.insert(format!(
                            "a method of this name in {} overrides a method: removing this one \
                             can break it",
                            file()
                        ));
                    }
                }
            }
            Err(reason) => {
                for &slot in &wanted[at] {
                    members[owners[slot]].reasons.insert(format!(
                        "a file that can name it could not be analysed: {}",
                        file()
                    ));
                }
                passes.not_analysed.insert(paths[at].clone(), reason);
            }
        }
    }
}

/// Add the reason of each method and property that overrides or implements
/// another: a call of that other member can run it.
fn overrides(host: &SessionHost, root: &Path, members: &mut [Member]) {
    let mut files: BTreeMap<(PathBuf, PathBuf), Vec<usize>> = BTreeMap::new();
    for (at, member) in members.iter().enumerate() {
        if matches!(
            member.declared.kind,
            DeclaredKind::Method | DeclaredKind::Property
        ) && let Some((unit, _)) = member.referents.first()
        {
            files
                .entry((unit.clone(), member.declared.selection.path.clone()))
                .or_default()
                .push(at);
        }
    }
    for ((unit, file), held) in files {
        let offsets: Vec<u32> = held
            .iter()
            .map(|&at| {
                let span = members[at].declared.selection.span;
                span.map_or(0, |span| span.start)
            })
            .collect();
        let each = may_override_each(host, root, &unit, &file, &offsets);
        for (n, &at) in held.iter().enumerate() {
            let overrides = match &each {
                Ok(each) => !matches!(each.get(n), Some(Ok(false))),
                Err(_) => true,
            };
            if overrides || members[at].declared.is_override {
                let reason = if members[at].declared.kind == DeclaredKind::Property {
                    "its class has a parent or an interface, and oxabl does not look up the \
                     property there: a use through that type can reach it"
                } else {
                    "it overrides or implements a member of a supertype, or oxabl cannot tell: \
                     a call of that member can run it"
                };
                members[at].reasons.insert(reason.to_string());
            }
        }
    }
}

/// The configured entry points: what something outside the workspace calls.
struct EntryPoints {
    files: Excludes,
    /// Lower-case, as the names they are held against.
    names: Excludes,
    classes: BTreeSet<PathBuf>,
    exclude_root: PathBuf,
}

impl EntryPoints {
    fn new(unit: &Unit<'_>, warnings: &mut Vec<String>) -> Self {
        let pipeline = &unit.config.pipeline;
        let mut warn = |warning| warnings.push(warning);
        let names: Vec<String> = pipeline
            .unused
            .entry_names
            .iter()
            .map(|name| name.to_ascii_lowercase())
            .collect();
        EntryPoints {
            files: Excludes::new_lenient(
                "[workspace.unused].entry_files",
                &pipeline.unused.entry_files,
                &mut warn,
            ),
            names: Excludes::new_lenient("[workspace.unused].entry_names", &names, &mut warn),
            classes: pipeline
                .entry_classes
                .iter()
                .map(|class| canonical_path(class))
                .collect(),
            exclude_root: canonical_path(pipeline.exclude_root(&unit.root)),
        }
    }

    fn holds(&self, root: &Path, declared: &Declared) -> bool {
        let path = &declared.selection.path;
        let base = if path.starts_with(&self.exclude_root) {
            self.exclude_root.as_path()
        } else {
            root
        };
        self.files.excludes_path(base, path)
            || self.classes.contains(&canonical_path(path))
            || self.names.excludes(&declared.name.to_ascii_lowercase())
    }
}
