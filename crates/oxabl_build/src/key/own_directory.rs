//! The classes of `[build].entry_classes`.
//!
//! A class that the runtime loads by configuration is named by no code. When
//! its `CLASS` statement has no package and its directory is not on the PROPATH,
//! the compiler refuses its relative name (error 12629), so the build compiles
//! it by its file name with its own directory as the first workspace entry of
//! its PROPATH ([`CompileMode::OwnDirectory`]). Only a listed class does this:
//! the list is the person's word that nothing names it. [`apply`] checks each
//! entry against the layout and places it. [`check_references`] keeps the
//! checks that the analyses can show the word to be wrong, and fails on them.
//!
//! The cost scales with the number of entries, not with the workspace: an empty
//! list returns at the first line, and a list pays for one pass over the edges
//! and the unresolved names of the analyses.

use std::hash::Hasher;

use rustc_hash::{FxHashMap, FxHashSet, FxHasher};

use super::layout::{Layout, Placed};
use crate::config::Excludes;
use crate::kinds::EdgeKind;
use crate::paths::propath::{CompileMode, OUT, Placement, Search, below, directory_of};
use crate::paths::{Declared, PathMap};
use crate::refresh::Outcome;

/// What the placement of the entries needs from the build.
pub struct Context<'a> {
    pub outcome: &'a Outcome,
    pub paths: &'a PathMap,
    pub search: &'a Search,
    /// `[build].entry_classes`, in the canonical form of the unit paths.
    pub listed: &'a [String],
    /// The files that are no unit of the build.
    pub excludes: &'a Excludes,
}

/// The message of an entry that the build refuses.
fn refuse(entry: &str, reason: impl std::fmt::Display) -> String {
    format!("[build].entry_classes: `{entry}` {reason}")
}

/// The message of an entry whose r-code path is also that of `other`.
pub(crate) fn shares_output(entry: &str, other: &str) -> String {
    refuse(
        entry,
        format!(
            "has the r-code path of {other}, and only one of the two could keep its r-code; change the path of one of them, or remove the entry"
        ),
    )
}

/// The file name of a unit path.
fn file_name(unit: &str) -> &str {
    unit.rsplit_once('/').map_or(unit, |(_, name)| name)
}

/// Why `entry` is no unit of the build.
fn not_a_unit(context: &Context<'_>, entry: &str) -> String {
    if context.excludes.excludes(entry) {
        return refuse(
            entry,
            "is excluded by [build].exclude or [workspace.sources].exclude, so it is no unit of the build",
        );
    }
    let outcome = context.outcome;
    let other_case = outcome
        .units
        .iter()
        .map(|id| outcome.name(*id))
        .find(|unit| unit.eq_ignore_ascii_case(entry));
    if let Some(unit) = other_case {
        return refuse(
            entry,
            format!(
                "is no unit of the build: the unit is `{unit}`; write the path in the letter case on disk"
            ),
        );
    }
    let exists = std::fs::metadata(context.paths.absolute(entry)).is_ok_and(|meta| meta.is_file());
    match exists {
        true => refuse(
            entry,
            "is no unit of the build: it is not below a directory of [workspace.sources].directories",
        ),
        false => refuse(
            entry,
            "is no unit of the build: there is no such file below the workspace root",
        ),
    }
}

/// Whether a listed class can compile from its own directory: its `CLASS`
/// statement writes its file name with no package, and it is skipped only
/// because its package root is not on the PROPATH. A name that the text does
/// not give is judged first: the placement of such a class rests on a name
/// that the path derives.
fn judge(entry: &str, placed: &Placed) -> Result<(), String> {
    let Declared::Name(name) = &placed.declared else {
        return Err(refuse(
            entry,
            "writes a CLASS name that is computed or conditional (an include or a preprocessor branch supplies it), so its compile name is not known",
        ));
    };
    match &placed.placement {
        Placement::Compiles { .. } => {
            return Err(refuse(
                entry,
                "compiles by its path below a PROPATH entry, so it needs no entry; remove it from the list",
            ));
        }
        Placement::Skipped(reason) if !placed.placement.is_root_off_propath() => {
            return Err(refuse(
                entry,
                format!("is skipped with `{reason}`, which an entry cannot change"),
            ));
        }
        Placement::Skipped(_) => {}
    }

    if name.contains('.') {
        return Err(refuse(
            entry,
            format!(
                "writes CLASS {name}, which has a package; add its package root to the PROPATH so that its path gives its name"
            ),
        ));
    }
    let stem = file_name(entry).strip_suffix(".cls").unwrap_or_default();
    match stem == name {
        true => Ok(()),
        false => Err(refuse(
            entry,
            format!(
                "writes CLASS {name}, which is not its file name {stem}; the compiler finds the class by its file name"
            ),
        )),
    }
}

/// The positions in `Outcome::units` of the listed classes, in the order of
/// the list, when each one can compile from its own directory.
fn select(context: &Context<'_>, units: &[Placed]) -> Result<Vec<usize>, String> {
    let outcome = context.outcome;
    let wanted: FxHashMap<&str, usize> = context
        .listed
        .iter()
        .enumerate()
        .map(|(at, entry)| (entry.as_str(), at))
        .collect();
    let mut found: Vec<Option<usize>> = vec![None; context.listed.len()];
    for (position, id) in outcome.units.iter().enumerate() {
        if let Some(at) = wanted.get(outcome.name(*id)) {
            found[*at] = Some(position);
        }
    }
    let mut chosen = Vec::with_capacity(found.len());
    for (entry, position) in context.listed.iter().zip(found) {
        let Some(position) = position else {
            return Err(not_a_unit(context, entry));
        };
        judge(entry, &units[position])?;
        chosen.push(position);
    }
    Ok(chosen)
}

/// Moves each listed class to its own directory and appends the own PROPATHs
/// to `propaths`. Returns the positions of the classes. Fails on the first
/// entry that cannot compile from its own directory.
pub fn apply(
    context: &Context<'_>,
    propaths: &mut Vec<Vec<String>>,
    units: &mut [Placed],
) -> Result<Vec<usize>, String> {
    if context.listed.is_empty() {
        return Ok(Vec::new());
    }
    let chosen = select(context, units)?;
    let mut by_directory: FxHashMap<&str, usize> = FxHashMap::default();
    for position in &chosen {
        let placed = &mut units[*position];
        let unit = context.outcome.name(context.outcome.units[*position]);
        let directory = directory_of(unit);
        let own = *by_directory.entry(directory).or_insert_with(|| {
            propaths.push(
                context
                    .search
                    .own_directory_propath(context.paths, directory),
            );
            propaths.len() - 1
        });
        placed.propath = Some(own);
        placed.placement = Placement::Compiles {
            name: file_name(unit).to_string(),
            output: unit.to_string(),
            mode: CompileMode::OwnDirectory,
        };
    }
    Ok(chosen)
}

/// What to do about a reference that contradicts an entry.
const ADVICE: &str = "; remove the reference or remove the entry";

/// The first reason found against an entry. The file that gives the reason
/// is part of it, so that the smallest path wins whatever the order of the
/// walk.
struct Cause {
    file: String,
    text: String,
}

/// The listed classes, as dense columns.
struct Entries {
    /// The path id of each.
    id: Vec<u32>,
    /// The class name each writes, lower-cased.
    bare: Vec<String>,
    /// Every class name each goes by, lower-cased.
    names: Vec<Vec<String>>,
    /// What the analyses show against each.
    cause: Vec<Option<Cause>>,
}

impl Entries {
    fn len(&self) -> usize {
        self.id.len()
    }

    fn block(&mut self, entry: usize, file: &str, text: impl FnOnce() -> String) {
        let earlier = self.cause[entry]
            .as_ref()
            .is_some_and(|cause| cause.file.as_str() <= file);
        if !earlier {
            self.cause[entry] = Some(Cause {
                file: file.to_string(),
                text: text(),
            });
        }
    }
}

/// The class name that the path below the entry `entry` gives, lower-cased.
fn name_below(entry: &str, unit: &str) -> Option<String> {
    let rest = below(entry, unit)?;
    let stem = rest.strip_suffix(".cls")?;
    (!stem.is_empty() && !stem.contains('.') && !stem.split('/').any(str::is_empty))
        .then(|| stem.replace('/', ".").to_ascii_lowercase())
}

/// The entry classes of `layout`, with every class name each goes by: the bare
/// name (the name that its own directory gives), the name that each workspace
/// entry of a PROPATH of the build gives, and the name that the own directory
/// of another entry gives.
fn entries(outcome: &Outcome, layout: &Layout, beside_source: bool) -> Entries {
    let mut found = Entries {
        id: Vec::with_capacity(layout.own.len()),
        bare: Vec::with_capacity(layout.own.len()),
        names: Vec::with_capacity(layout.own.len()),
        cause: Vec::new(),
    };
    for position in &layout.own {
        found.id.push(outcome.units[*position]);
        let written = layout.units[*position].declared.name().unwrap_or_default();
        found.bare.push(written.to_ascii_lowercase());
    }
    let mut shared: FxHashSet<&str> = FxHashSet::default();
    for entry in layout.propaths[..layout.shared].iter().flatten() {
        if !entry.starts_with(['$', '/']) {
            shared.insert(entry.as_str());
        }
    }
    for entry in 0..found.len() {
        let unit = outcome.name(found.id[entry]);
        let mut names = vec![found.bare[entry].clone()];
        for base in shared.iter().copied() {
            names.extend(name_below(base, unit));
        }
        // The class name that `$OUT/<output>.r` gives; the output of this
        // unit is its path.
        if !beside_source {
            names.extend(name_below(".", unit));
        }
        // The own directory of another entry can give the name too.
        for other in &found.id {
            names.extend(name_below(directory_of(outcome.name(*other)), unit));
        }
        names.sort_unstable();
        names.dedup();
        found.names.push(names);
    }
    found.cause = (0..found.len()).map(|_| None).collect();
    found
}

/// The hash of `text` ignoring ASCII case, with no allocation.
fn folded_hash(text: &str) -> u64 {
    let mut hasher = FxHasher::default();
    for byte in text.bytes() {
        hasher.write_u8(byte.to_ascii_lowercase());
    }
    hasher.finish()
}

/// The names of all entries, by hash of the lower-case name.
struct NameTable<'a> {
    names: &'a [Vec<String>],
    /// The entry and the position of the name in its list.
    by_hash: FxHashMap<u64, Vec<(usize, usize)>>,
}

impl<'a> NameTable<'a> {
    fn new(names: &'a [Vec<String>]) -> Self {
        let mut by_hash: FxHashMap<u64, Vec<(usize, usize)>> = FxHashMap::default();
        for (entry, list) in names.iter().enumerate() {
            for (at, name) in list.iter().enumerate() {
                by_hash
                    .entry(folded_hash(name))
                    .or_default()
                    .push((entry, at));
            }
        }
        NameTable { names, by_hash }
    }

    /// The entries that go by `text`, ignoring case.
    fn find<'t>(&'t self, text: &'t str) -> impl Iterator<Item = usize> + 't {
        self.by_hash
            .get(&folded_hash(text))
            .into_iter()
            .flatten()
            .filter(move |(entry, at)| self.names[*entry][*at].eq_ignore_ascii_case(text))
            .map(|(entry, _)| *entry)
    }
}

/// One pass over the class edges and the unresolved class names of every
/// analysis.
fn scan_analyses(outcome: &Outcome, found: &mut Entries) {
    let mut targets: Vec<(u32, usize)> = found
        .id
        .iter()
        .enumerate()
        .map(|(entry, id)| (*id, entry))
        .collect();
    targets.sort_unstable();
    let names = std::mem::take(&mut found.names);
    let table = NameTable::new(&names);
    for (id, analysis) in outcome.analyses.iter() {
        for edge in analysis.edges.iter().filter(|edge| edge.kind.is_class()) {
            let Ok(at) = targets.binary_search_by_key(&edge.target, |(target, _)| *target) else {
                continue;
            };
            if id != edge.target {
                let file = outcome.name(id);
                found.block(targets[at].1, file, || {
                    let name = edge.name.as_deref().unwrap_or("a class name");
                    format!("is referenced by {file} as {name}, so a compile could bind it by that name{ADVICE}")
                });
            }
        }
        for row in &analysis.unresolved {
            if !matches!(row.kind, EdgeKind::Class | EdgeKind::ConditionalClass) {
                continue;
            }
            for entry in table.find(&row.name) {
                if found.id[entry] != id {
                    let file = outcome.name(id);
                    found.block(entry, file, || {
                        format!(
                            "is the class that the unresolved name {} in {file} gives, so a compile could bind it by that name{ADVICE}",
                            row.name
                        )
                    });
                }
            }
        }
    }
    found.names = names;
}

/// The stem of a unit's output below `$OUT`, when it has no directory.
fn root_stem(output: &str) -> Option<&str> {
    let stem = output.rsplit_once('.').map_or(output, |(stem, _)| stem);
    (!stem.contains('/')).then_some(stem)
}

/// In output mode `$OUT` is the first PROPATH entry, so another unit whose
/// r-code lands at `$OUT/<bare name>.r` is bound by the compile of an entry
/// for a reference to its own name.
fn scan_shadows(outcome: &Outcome, layout: &Layout, found: &mut Entries) {
    for (id, placed) in outcome.units.iter().zip(&layout.units) {
        let Placement::Compiles { output, .. } = &placed.placement else {
            continue;
        };
        let Some(stem) = root_stem(output) else {
            continue;
        };
        for entry in 0..found.len() {
            if stem.eq_ignore_ascii_case(&found.bare[entry]) && found.id[entry] != *id {
                let file = outcome.name(*id);
                found.block(entry, file, || {
                    format!(
                        "has the name of {OUT}/{stem}.r, which the compile of {file} writes and a compile of the class would bind in its place; change the path of {file}, or remove the entry"
                    )
                });
            }
        }
    }
}

/// Fails when the analyses contradict the word of `[build].entry_classes`: a
/// readable unit with a class edge to a listed class, an unresolved class
/// name equal to one of its names, or, in output mode, another unit whose
/// r-code lands where the compile of a listed class would find a class of its
/// name. An error and never a skip: a skipped class loses its r-code.
pub fn check_references(outcome: &Outcome, layout: &Layout, search: &Search) -> Result<(), String> {
    if layout.own.is_empty() {
        return Ok(());
    }
    let beside_source = search.beside_source();
    let mut found = entries(outcome, layout, beside_source);
    scan_analyses(outcome, &mut found);
    if !beside_source {
        scan_shadows(outcome, layout, &mut found);
    }
    for entry in 0..found.len() {
        if let Some(cause) = &found.cause[entry] {
            let unit = outcome.name(found.id[entry]);
            return Err(refuse(unit, &cause.text));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_name_is_found_ignoring_ascii_case_and_only_when_it_is_equal() {
        let names = vec![
            vec!["Api.Handler".to_string(), "handler".to_string()],
            vec!["other".to_string()],
        ];
        let table = NameTable::new(&names);

        assert_eq!(table.find("API.HANDLER").collect::<Vec<_>>(), [0]);
        assert_eq!(table.find("Handler").collect::<Vec<_>>(), [0]);
        assert_eq!(table.find("other").collect::<Vec<_>>(), [1]);
        assert_eq!(table.find("handlers").count(), 0);
        assert_eq!(table.find("").count(), 0);
    }

    #[test]
    fn the_hash_of_a_name_ignores_ascii_case() {
        assert_eq!(folded_hash("Api.Handler"), folded_hash("api.handler"));
        assert_ne!(folded_hash("api.handler"), folded_hash("api.handlers"));
    }
}
