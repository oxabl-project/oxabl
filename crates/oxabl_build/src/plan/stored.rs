//! The reasons that come from the results of earlier builds.

use std::path::Path;

use super::Kept;
use super::reasons::Reason;
use crate::graph::{Graph, Scratch};
use crate::key::compile_key::ENVIRONMENT_SECTION;
use crate::key::compute::UnitKey;
use crate::key::tree::ReadsKind;
use crate::output::{OutputLayout, OutputState, check};
use crate::refresh::Outcome;
use crate::store::{OutputRow, ResultRow, Results, SECTIONS, SUCCESS};

/// What the planner knows from the store.
pub struct Stored<'a> {
    pub outcome: &'a Outcome,
    pub results: &'a Results,
    pub layout: Option<&'a OutputLayout>,
    pub root: &'a Path,
    /// The record of the environment this build probed; `None` without a
    /// probe.
    pub environment: Option<&'a str>,
    pub after: &'a Graph,
}

/// The reasons for one unit, and the output stats to record again.
#[derive(Default)]
pub struct Verdict {
    pub reasons: Vec<Reason>,
    pub restat: Vec<(u32, OutputRow)>,
}

/// Why the closure part of a key differs when no file can be named: a key of
/// encrypted source holds files that are in no closure.
fn unnamed_change(reads: Option<ReadsKind>) -> &'static str {
    match reads {
        Some(ReadsKind::Tree) => {
            "a file below the root or a $DLC directory of the PROPATH changed (propath-tree key)"
        }
        Some(ReadsKind::Declared) => {
            "a file of [build].encrypted_reads or the list itself changed (declared-reads key)"
        }
        None => "the closure part of the key changed; no file of the closure changed",
    }
}

fn names(outcome: &Outcome, ids: impl IntoIterator<Item = u32>) -> Vec<String> {
    let mut names: Vec<String> = ids
        .into_iter()
        .map(|id| outcome.name(id).to_string())
        .collect();
    names.sort();
    names
}

impl Stored<'_> {
    /// Every unit that has a result is judged by it; one with none is `new`.
    /// `since_refresh` holds the closure change the refresh saw.
    pub fn reasons(
        &self,
        unit: u32,
        key: Option<&UnitKey>,
        since_refresh: Option<Reason>,
        scratch: &mut Scratch,
    ) -> Verdict {
        let mut verdict = Verdict::default();
        let Some(result) = self.results.by_unit.get(&unit) else {
            verdict.reasons.push(Reason::New);
            return verdict;
        };
        if result.status != SUCCESS {
            verdict.reasons.push(Reason::Failed);
            // A failed unit rebuilds anyway; the closure change says what
            // may let it compile now, such as an include that appeared.
            verdict.reasons.extend(since_refresh);
            return verdict;
        }
        match key {
            Some(key) => self.compare_keys(unit, result, key, since_refresh, scratch, &mut verdict),
            None => self.compare_generations(unit, result, since_refresh, scratch, &mut verdict),
        }
        if verdict.reasons.is_empty() {
            self.check_outputs(unit, key, &mut verdict);
        }
        verdict
    }

    /// What changed behind `key` since the last compile of `unit`, whose key
    /// did not change.
    pub fn kept(&self, unit: u32, key: &UnitKey) -> Kept {
        let Some(result) = self.results.by_unit.get(&unit) else {
            return Kept::default();
        };
        let changed = key
            .by_signature
            .iter()
            .copied()
            .filter(|class| self.outcome.changed_gen_of(*class) > result.compiled_gen);
        // The environment record holds the whole schema and the key does not.
        let schema = result
            .components
            .zip(key.components)
            .is_some_and(|(old, now)| old[ENVIRONMENT_SECTION] != now[ENVIRONMENT_SECTION]);
        Kept {
            classes: names(self.outcome, changed),
            schema,
        }
    }

    /// Whether the unit changed since `result`, and the files of its closure
    /// that did, the closure its compiler last reported included.
    fn changed_since(
        &self,
        unit: u32,
        result: &ResultRow,
        scratch: &mut Scratch,
    ) -> (bool, Vec<String>) {
        let outcome = self.outcome;
        let gen_of = |id: u32| outcome.changed_gen_of(id) > result.compiled_gen;
        let mut closure = self.after.closure(unit, scratch);
        if let Some(observed) = outcome.observed.get(&unit) {
            closure.extend(observed.files.iter().chain(&observed.classes));
            for class in &observed.classes {
                closure.extend(self.after.closure(*class, scratch));
            }
            closure.sort_unstable();
            closure.dedup();
        }
        let files = closure.into_iter().filter(|id| gen_of(*id));
        (gen_of(unit), names(outcome, files))
    }

    fn compare_generations(
        &self,
        unit: u32,
        result: &ResultRow,
        since_refresh: Option<Reason>,
        scratch: &mut Scratch,
        verdict: &mut Verdict,
    ) {
        let (own, files) = self.changed_since(unit, result, scratch);
        if own {
            verdict.reasons.push(Reason::SourceChanged);
        }
        if !files.is_empty() {
            verdict.reasons.push(Reason::DependencyChanged(files));
        }
        verdict.reasons.extend(since_refresh);
        if result.key.is_none() {
            verdict.reasons.push(match &result.note {
                Some(note) => Reason::Unverified(note.clone()),
                None => Reason::Unkeyable(vec!["no key at the last build".to_string()]),
            });
        }
    }

    fn environment_reasons(
        &self,
        old: [[u8; 32]; SECTIONS],
        parts: [[u8; 32]; SECTIONS],
        verdict: &mut Verdict,
    ) {
        let schema = old[6] != parts[6];
        if old[3] != parts[3] {
            let before = self.results.environments.get(&old[3]);
            let mut fields = match (before, self.environment) {
                (Some(before), Some(now)) => crate::key::record::differences(before, now),
                _ => vec!["environment".to_string()],
            };
            // A schema change that leaves the part of this unit alone did not
            // cause the compile.
            if !schema {
                fields.retain(|field| !field.starts_with("schema: "));
            }
            if !fields.is_empty() {
                verdict.reasons.push(Reason::EnvironmentChanged(fields));
            }
        }
        // No schema and no file changed: the key holds another part.
        if schema && old[3] == parts[3] && old[0] == parts[0] && old[1] == parts[1] {
            verdict.reasons.push(Reason::KeyChanged(
                "the part of the schema that the key holds is another one",
            ));
        }
    }

    fn compare_keys(
        &self,
        unit: u32,
        result: &ResultRow,
        key: &UnitKey,
        since_refresh: Option<Reason>,
        scratch: &mut Scratch,
        verdict: &mut Verdict,
    ) {
        let (Some(now), Some(parts)) = (key.key, key.components) else {
            return;
        };
        let Some(before) = result.key else {
            verdict.reasons.push(Reason::Unverified(
                result
                    .note
                    .clone()
                    .unwrap_or_else(|| "the last compile had no key".to_string()),
            ));
            return;
        };
        if before == now {
            return;
        }
        let Some(old) = result.components else {
            verdict.reasons.push(Reason::SourceChanged);
            return;
        };
        if old[0] != parts[0] {
            verdict.reasons.push(Reason::SourceChanged);
        }
        if old[1] != parts[1] {
            let (_, files) = self.changed_since(unit, result, scratch);
            let named = !files.is_empty();
            if named {
                verdict.reasons.push(Reason::DependencyChanged(files));
            }
            // An edit of the unit or of its PROPATH changes this part too,
            // and has a reason of its own.
            let explained = old[0] != parts[0] || old[2] != parts[2];
            match since_refresh {
                Some(change) => verdict.reasons.push(change),
                None if !named && !explained => {
                    verdict
                        .reasons
                        .push(Reason::KeyChanged(unnamed_change(key.reads)));
                }
                None => {}
            }
        }
        if old[2] != parts[2] {
            verdict.reasons.push(Reason::PropathChanged);
        }
        self.environment_reasons(old, parts, verdict);
        let mut options = Vec::new();
        if old[4] != parts[4] {
            options.push("options".to_string());
        }
        if old[5] != parts[5] {
            options.push("outputs".to_string());
        }
        if !options.is_empty() {
            verdict.reasons.push(Reason::OptionsChanged(options));
        }
        if old[7] != parts[7] {
            verdict.reasons.push(Reason::WorkerChanged);
        }
    }

    fn check_outputs(&self, unit: u32, key: Option<&UnitKey>, verdict: &mut Verdict) {
        let rows = self
            .results
            .outputs
            .get(&unit)
            .map_or(&[][..], Vec::as_slice);
        let names = key.and_then(|k| k.compile_name.as_deref().zip(k.output_name.as_deref()));
        if let (Some(layout), Some((name, output))) = (self.layout, names)
            && let Some(missing) = layout
                .expected(name, output)
                .into_iter()
                .find(|file| !rows.iter().any(|row| row.path == file.dest))
        {
            verdict.reasons.push(Reason::OutputMissing(missing.dest));
            return;
        }
        for row in rows {
            match check(self.root, row) {
                OutputState::Current => {}
                OutputState::Restat(now) => verdict.restat.push((unit, now)),
                OutputState::Missing => {
                    verdict
                        .reasons
                        .push(Reason::OutputMissing(row.path.clone()));
                    return;
                }
                OutputState::Changed => {
                    verdict
                        .reasons
                        .push(Reason::OutputChanged(row.path.clone()));
                    return;
                }
            }
        }
    }
}
