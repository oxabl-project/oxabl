//! What a compile key holds of a class that a unit uses
//! (`docs/design/build-tool/compile-key.md`, "The class entry").

use oxabl_workspace::ClassKey;
use rustc_hash::{FxHashMap, FxHashSet};

use super::environment::Facts;
use crate::refresh::Outcome;

/// An environment where the mutation campaign showed that the class signature
/// is enough.
struct Proven {
    /// The start of `PROVERSION`, up to a period.
    proversion: &'static str,
    opsys: &'static str,
    binary_format: &'static str,
    name: &'static str,
}

/// Add a row only after the campaign ran there (`docs/design/build-tool/compile-key.md`,
/// "A proven environment").
const PROVEN: &[Proven] = &[Proven {
    proversion: "12.8",
    opsys: "UNIX",
    binary_format: "elf64-x86-64",
    name: "OpenEdge 12.8 on Linux x86-64",
}];

/// The names of the environments where a key holds classes by signature.
pub fn proven_environments() -> impl Iterator<Item = &'static str> {
    PROVEN.iter().map(|proven| proven.name)
}

/// Why the keys of the environment of `facts` hold the source of each class
/// although the project asks for signatures; `None` when they do not.
pub fn source_reason(setting: ClassKey, facts: &Facts) -> Option<String> {
    if setting == ClassKey::Source {
        return None;
    }
    let version = facts.get("proversion");
    let (opsys, binary_format) = (facts.get("opsys"), facts.get("binary_format"));
    let proven = PROVEN.iter().any(|proven| {
        let rest = version.strip_prefix(proven.proversion);
        rest.is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
            && opsys == proven.opsys
            && binary_format == proven.binary_format
    });
    if proven {
        return None;
    }
    let format = match binary_format {
        "" => "another binary format",
        format => format,
    };
    Some(format!(
        "class keys hold the source: class signatures are proven only on {}, and this is \
         OpenEdge {version} on {opsys} ({format})",
        proven_environments().collect::<Vec<_>>().join(", "),
    ))
}

/// The classes that a key can hold by their signature.
#[derive(Default)]
pub struct Signatures {
    digests: FxHashMap<u32, [u8; 32]>,
    /// By the file whose analysis holds the edge: the classes with a signature
    /// that it reaches by an edge that is not a class edge.
    as_text: FxHashMap<u32, Vec<u32>>,
}

impl Signatures {
    pub fn new(outcome: &Outcome) -> Self {
        let digests: FxHashMap<u32, [u8; 32]> = outcome
            .analyses
            .iter()
            .filter_map(|(id, analysis)| Some((id, analysis.signature?.ok()?)))
            .collect();
        let mut as_text: FxHashMap<u32, Vec<u32>> = FxHashMap::default();
        for (id, analysis) in outcome.analyses.iter() {
            let text = analysis
                .edges
                .iter()
                .filter(|edge| !edge.kind.is_class() && digests.contains_key(&edge.target));
            for edge in text {
                as_text.entry(id).or_default().push(edge.target);
            }
        }
        Signatures { digests, as_text }
    }

    /// For the unit with `closure`: the signature that its key holds for each
    /// file of the closure that it can hold by one.
    pub fn of(&self, unit: u32, closure: &[u32]) -> FxHashMap<u32, [u8; 32]> {
        let as_text: FxHashSet<u32> = std::iter::once(&unit)
            .chain(closure)
            .filter_map(|id| self.as_text.get(id))
            .flatten()
            .copied()
            .collect();
        closure
            .iter()
            .filter(|id| !as_text.contains(id))
            .filter_map(|id| Some((*id, *self.digests.get(id)?)))
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::super::environment::{FIELD_NAMES, Facts};
    use super::*;

    fn facts(version: &str) -> Facts {
        let lines = FIELD_NAMES.iter().map(|name| {
            let value = match *name {
                "proversion" => version,
                "opsys" => "UNIX",
                "binary_format" => "elf64-x86-64",
                _ => "",
            };
            (name.to_string(), value.to_string())
        });
        Facts::new(lines.collect(), Vec::new()).unwrap()
    }

    #[test]
    fn a_proven_version_ends_at_a_period() {
        for version in ["12.8", "12.8.9"] {
            assert_eq!(source_reason(ClassKey::Signature, &facts(version)), None);
        }
        for version in ["12.80", "12.2", "1", ""] {
            let reason = source_reason(ClassKey::Signature, &facts(version));
            assert!(reason.is_some(), "{version}");
        }
    }
}
