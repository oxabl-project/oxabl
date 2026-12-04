//! The fail-closed rules: why a unit has no compile key.

use std::collections::BTreeMap;

use rustc_hash::{FxHashMap, FxHashSet};

use super::compile_key::EntryDigest;
use crate::kinds::{EdgeKind, degraded_reason, unresolved_reason};
use crate::paths::propath::is_dlc;
use crate::refresh::{Content, Outcome};
use crate::store::{UnmodelledPlace, Unresolved};

/// What the worker reported about one PROPATH entry.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Resolved {
    Known(EntryDigest),
    /// A library entry that is a directory: its bytes have no digest.
    Unhashable,
}

/// One `[build.external_packages]` row: a class name prefix, lower-cased, and
/// the library entries that supply it.
#[derive(Debug, Clone)]
pub struct ExternalPackage {
    pub prefix: String,
    pub libraries: Vec<String>,
}

impl ExternalPackage {
    pub fn lower(packages: &BTreeMap<String, Vec<String>>) -> Vec<ExternalPackage> {
        packages
            .iter()
            .map(|(prefix, libraries)| ExternalPackage {
                prefix: prefix.to_ascii_lowercase(),
                libraries: libraries.clone(),
            })
            .collect()
    }
}

/// A class name that K3 accepted because a hashed library supplies it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Accepted {
    pub name: String,
    pub entry: String,
}

/// The rules apply to one unit at a time with this around them.
pub struct Rules<'a> {
    pub outcome: &'a Outcome,
    pub external: &'a [ExternalPackage],
    /// Why every unit is unkeyable, from the environment.
    pub environment_unknown: &'a [String],
    pub digests: &'a FxHashMap<String, Resolved>,
    /// The `$DLC/...` closure files whose worker copy differs from the host
    /// mirror.
    pub mirror_mismatch: &'a FxHashSet<String>,
    pub class_sources: &'a FxHashSet<u32>,
}

/// The verdict on one unit.
#[derive(Debug, Default)]
pub struct Verdict {
    /// One list per rule K1 to K11, each sorted.
    reasons: [Vec<String>; 11],
    /// The class names K3 accepted in the unit's closure.
    pub accepted: Vec<Accepted>,
    /// A reason other than one that says oxabl cannot read the unit applies.
    blocking: bool,
}

impl Verdict {
    /// Adds a reason under rule `rule` (1 to 11).
    pub fn add_reason(&mut self, rule: usize, reason: String) {
        self.reasons[rule - 1].push(reason);
        self.blocking = true;
    }

    /// Adds a reason that only says oxabl cannot read the closure of the unit
    /// from its source: a closure the compiler observed can stand in.
    fn add_unreadable(&mut self, rule: usize, reason: String) {
        self.reasons[rule - 1].push(reason);
    }

    /// Adds a K8 reason, when the closure holds an accepted name that a
    /// workspace class also has.
    pub fn add_conflict(&mut self, name: &str) {
        self.add_reason(8, format!("class-conflict: {name}"));
    }

    /// Every reason, by rule, each rule's reasons sorted without repeats.
    pub fn into_reasons(self) -> Vec<String> {
        self.reasons
            .into_iter()
            .flat_map(|mut list| {
                list.sort();
                list.dedup();
                list
            })
            .collect()
    }

    /// The reasons under rule `rule` (1 to 11).
    pub fn reasons(&self, rule: usize) -> &[String] {
        &self.reasons[rule - 1]
    }

    pub fn is_keyable(&self) -> bool {
        self.reasons.iter().all(Vec::is_empty)
    }

    /// Whether the unit has no key only because oxabl cannot read its own
    /// closure: K1, K2 and K4 for an include, each in the unit itself.
    pub fn is_observable(&self) -> bool {
        !self.is_keyable() && !self.blocking
    }

    /// Whether the only reasons are that an analysis failed or an include
    /// could not be read or found, in the unit or in a class it reaches: what
    /// encrypted source causes. A file below the workspace that oxabl did not
    /// find is in the tree of the key; a name that can leave the workspace is
    /// not ([`include_stays_in_tree`]). The caller checks that an encrypted
    /// file is there.
    pub fn is_unreadable_only(&self) -> bool {
        let unreadable = |reason: &String| {
            reason.ends_with(": analysis-failed") || reason.ends_with(": unreadable-include")
        };
        !self.is_keyable()
            && self.reasons(1).iter().all(unreadable)
            && self.reasons(2).iter().all(|reason| {
                reason
                    .strip_prefix("unresolved-include: ")
                    .is_some_and(include_stays_in_tree)
            })
            && (3..=11).all(|rule| self.reasons(rule).is_empty())
    }
}

/// Whether the file that an unresolved include names can only be below the
/// workspace root, where the tree of an encrypted unit's key sees it. `text`
/// is the reason after `unresolved-include: `, the name and the file that
/// holds it. An absolute name, a name with `..` (it can leave the root, and
/// the root is not known here) and a name that starts at `$` or `~` are not.
pub(super) fn include_stays_in_tree(text: &str) -> bool {
    let name = text.rsplit_once(" in ").map_or(text, |(name, _)| name);
    !(text.contains("..") || name.starts_with(['/', '\\', '~', '$']) || name.contains([':', '\\']))
}

fn degraded_name(code: u8) -> &'static str {
    match code {
        degraded_reason::PARSE_RECOVERED => "parse-recovered",
        degraded_reason::UNRESOLVED_INCLUDE => "unresolved-include",
        degraded_reason::UNREADABLE_INCLUDE => "unreadable-include",
        degraded_reason::PREPROCESSOR_LOSS => "preprocessor-loss",
        degraded_reason::UNMODELLED_STATEMENT => "unmodelled-statement",
        _ => "analysis-failed",
    }
}

/// The K1 reason for one degraded code. An unmodelled statement also names the
/// places the analysis could not attribute, so a person can find the statement
/// without reading the whole file. The places are in the analysis of `path`,
/// which is an include's own path when the statement is in an include.
fn degraded_reason_text(path: &str, code: u8, sites: &[UnmodelledPlace]) -> String {
    let name = degraded_name(code);
    if code != degraded_reason::UNMODELLED_STATEMENT || sites.is_empty() {
        return format!("degraded: {path}: {name}");
    }
    let places: Vec<String> = sites
        .iter()
        .map(|site| format!("{}:{}:{}", site.path, site.line, site.column))
        .collect();
    format!("degraded: {path}: {name} ({})", places.join(", "))
}

fn is_computed(row: &Unresolved) -> bool {
    row.reason == unresolved_reason::COMPUTED_NAME || row.name.contains(['{', '&'])
}

impl Rules<'_> {
    /// The library entry on `propath` that supplies the class `name`, when a
    /// hashed library does. No prefix is trusted by name alone.
    fn supplier(&self, name: &str, propath: &[String]) -> Option<String> {
        let lower = name.to_ascii_lowercase();
        let hashed = |entry: &String| {
            matches!(
                self.digests.get(entry),
                Some(Resolved::Known(EntryDigest::Library(_)))
            )
        };
        self.external
            .iter()
            .filter(|package| lower.starts_with(&package.prefix))
            .flat_map(|package| &package.libraries)
            .find_map(|library| {
                propath
                    .iter()
                    .filter(|entry| match library.as_str() {
                        "$DLC" => is_dlc(entry),
                        _ => *entry == library,
                    })
                    .find(|entry| hashed(entry))
                    .cloned()
            })
    }

    fn check_references(
        &self,
        verdict: &mut Verdict,
        path: &str,
        unresolved: &[Unresolved],
        propath: &[String],
        is_unit: bool,
    ) {
        for row in unresolved {
            let name = &row.name;
            match row.kind {
                EdgeKind::DirectInclude
                | EdgeKind::TransitiveInclude
                | EdgeKind::ConditionalInclude => {
                    let (rule, label) = match is_computed(row) {
                        true => (4, "computed-name"),
                        false => (2, "unresolved-include"),
                    };
                    let reason = format!("{label}: {name} in {path}");
                    match is_unit {
                        true => verdict.add_unreadable(rule, reason),
                        false => verdict.add_reason(rule, reason),
                    }
                }
                EdgeKind::Class | EdgeKind::ConditionalClass => {
                    if is_computed(row) {
                        verdict.add_reason(4, format!("computed-name: {name} in {path}"));
                        continue;
                    }
                    let external = matches!(
                        row.reason,
                        unresolved_reason::ABSENT_FROM_WORKSPACE | unresolved_reason::EXTERNAL
                    );
                    match external.then(|| self.supplier(name, propath)).flatten() {
                        Some(entry) => verdict.accepted.push(Accepted {
                            name: name.clone(),
                            entry,
                        }),
                        None => {
                            verdict.add_reason(3, format!("unresolved-class: {name} in {path}"))
                        }
                    }
                }
                EdgeKind::Program | EdgeKind::SharedProducer | EdgeKind::ConditionalProgram => {}
            }
        }
    }

    fn check_file(&self, verdict: &mut Verdict, id: u32) {
        let path = self.outcome.name(id);
        if crate::paths::windows::is_absolute(path) {
            verdict.add_reason(5, format!("outside-workspace: {path}"));
        } else if !matches!(self.outcome.content_of(id), Content::Hash(_)) {
            verdict.add_reason(5, format!("unreadable: {path}"));
        }
        if path.starts_with("$DLC/") && self.mirror_mismatch.contains(path) {
            verdict.add_reason(6, format!("dlc-mirror-mismatch: {path}"));
        }
    }

    /// Applies K1 to K6 to `unit`, whose closure is `closure`, with
    /// `propath` as its search path.
    pub fn check(&self, unit: u32, closure: &[u32], propath: &[String]) -> Verdict {
        let mut verdict = Verdict::default();
        for node in std::iter::once(unit).chain(closure.iter().copied()) {
            self.check_file(&mut verdict, node);
            let class_source = self.class_sources.contains(&node);
            // An include is analysed in its includer's context; its own
            // analysis as a root says nothing about the includer.
            if node != unit && !class_source {
                continue;
            }
            let Some(analysis) = self.outcome.analyses.get(node) else {
                continue;
            };
            let path = self.outcome.name(node);
            for code in &analysis.completeness {
                let reason = degraded_reason_text(path, *code, &analysis.unmodelled_sites);
                match node == unit {
                    true => verdict.add_unreadable(1, reason),
                    false => verdict.add_reason(1, reason),
                }
            }
            let is_unit = node == unit;
            self.check_references(&mut verdict, path, &analysis.unresolved, propath, is_unit);
        }
        for entry in propath
            .iter()
            .filter(|entry| crate::paths::windows::is_absolute(entry))
        {
            verdict.add_reason(5, format!("outside-workspace: {entry}"));
        }
        for reason in self.environment_unknown {
            verdict.add_reason(6, reason.clone());
        }
        for entry in propath {
            if self.digests.get(entry) == Some(&Resolved::Unhashable) {
                verdict.add_reason(6, format!("unhashable-library: {entry}"));
            }
        }
        verdict
    }
}
