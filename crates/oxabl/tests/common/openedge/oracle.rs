//! The r-code oracle of the product (`oxabl_build::verify::oracle`), and the
//! oracle of every unit of a workspace.

use std::collections::BTreeMap;

pub use oxabl_build::verify::oracle::{Oracle, Verdict};

use super::compile::Compile;

/// Clean builds behind the oracle of each unit.
const CLEAN: usize = 3;
/// Compiles of a unit alone before its difference counts.
const ALONE: usize = 8;

/// What [`assert_clean`] compared.
#[derive(Default)]
pub struct Compared {
    pub rcode: usize,
    /// Units that differ from a clean build of the whole workspace and are
    /// equal to a compile of them alone.
    pub history: usize,
}

/// Every r-code file of `incremental` is what a clean build gives. `clean` makes
/// a workspace with the same sources and `units` units, not built yet. A clean
/// build compiles each unit: one that a cache supplied would compare r-code
/// with itself.
pub fn assert_clean(
    clean: impl Fn() -> Compile,
    incremental: &Compile,
    units: usize,
    what: &str,
    compared: &mut Compared,
) {
    let clean: Vec<Compile> = (0..CLEAN)
        .map(|_| {
            let workspace = clean();
            let report = workspace.build_report();
            assert_eq!(report["summary"]["compiled"], units, "{what}: {report}");
            workspace
        })
        .collect();
    let builds: Vec<BTreeMap<String, Vec<u8>>> = clean.iter().map(Compile::rcode).collect();
    let kept = incremental.rcode();
    assert_eq!(
        kept.keys().collect::<Vec<_>>(),
        builds[0].keys().collect::<Vec<_>>(),
        "{what}: the r-code files differ"
    );
    assert_eq!(kept.len(), units, "{what}");
    for (name, bytes) in &kept {
        compared.rcode += 1;
        let samples: Vec<&[u8]> = builds.iter().map(|build| build[name].as_slice()).collect();
        if Oracle::new(&samples).is_ok_and(|oracle| oracle.verdict(bytes) == Verdict::Equal) {
            continue;
        }
        // R-code can depend on what its process compiled before; a compile of
        // the unit alone is one such form.
        let mut alone: Vec<Vec<u8>> = Vec::new();
        let mut last = String::new();
        let equal = (0..ALONE).any(|_| {
            clean[0].remove(&format!("build/r/{name}"));
            clean[0].build(&["--json"], 0);
            alone.push(clean[0].bytes(&format!("build/r/{name}")));
            if alone.len() < 2 {
                return false;
            }
            let samples: Vec<&[u8]> = alone.iter().map(Vec::as_slice).collect();
            let verdict = Oracle::new(&samples).map(|oracle| oracle.verdict(bytes));
            last = format!("{verdict:?}");
            verdict == Ok(Verdict::Equal)
        });
        assert!(
            equal,
            "{what}: {name} is not the r-code of a clean build: {last}"
        );
        compared.history += 1;
    }
}

/// An offset whose change the oracle must report.
pub fn checked_offset(oracle: &Oracle) -> usize {
    (0..oracle.reference().len())
        .rev()
        .find(|&offset| !oracle.ignores(offset))
        .expect("the oracle checks some byte of the file")
}

/// Units above this size are measured against the 1 % rule.
const LARGE: usize = 20_000;

/// The oracle of every unit of a workspace.
pub struct Oracles {
    pub units: BTreeMap<String, Oracle>,
}

impl Oracles {
    /// Builds `compile` `samples` times in its root; every unit compiles each
    /// time, in workers of their own.
    pub fn record(compile: &Compile, samples: usize) -> Oracles {
        compile.build(&["--json"], 0);
        let mut builds = vec![compile.rcode()];
        for _ in 1..samples {
            compile.drop_rcode();
            compile.build(&["--json"], 0);
            builds.push(compile.rcode());
        }
        let units = builds[0]
            .keys()
            .map(|name| {
                let samples: Vec<&[u8]> = builds
                    .iter()
                    .map(|build| {
                        build
                            .get(name)
                            .unwrap_or_else(|| panic!("{name} was not compiled again"))
                            .as_slice()
                    })
                    .collect();
                let oracle = Oracle::new(&samples)
                    .unwrap_or_else(|why| panic!("{name} is not comparable: {why}"));
                (name.clone(), oracle)
            })
            .collect();
        Oracles { units }
    }

    /// The oracle of every unit above 20,000 bytes ignores under 1 % of its
    /// file, and at least one unit is above that.
    pub fn assert_small(&self) {
        for (name, oracle) in &self.units {
            eprintln!(
                "IGNORED {name}: {} of {} bytes",
                oracle.ignored(),
                oracle.reference().len()
            );
        }
        assert!(
            self.units
                .values()
                .any(|oracle| oracle.reference().len() > LARGE),
            "no unit is larger than {LARGE} bytes"
        );
        let large: Vec<String> = self
            .units
            .iter()
            .filter(|(_, oracle)| {
                let size = oracle.reference().len();
                size > LARGE && oracle.ignored() * 100 >= size
            })
            .map(|(name, oracle)| {
                format!(
                    "{name}: {} of {}",
                    oracle.ignored(),
                    oracle.reference().len()
                )
            })
            .collect();
        assert!(large.is_empty(), "over 1 % ignored: {large:?}");
    }

    /// Every unit of `other` is equal to the baseline; every unit of the
    /// baseline is present.
    pub fn assert_equal(&self, other: &BTreeMap<String, Vec<u8>>, what: &str) {
        assert_eq!(
            self.units.keys().collect::<Vec<_>>(),
            other.keys().collect::<Vec<_>>(),
            "{what}: the compiled units differ"
        );
        let broken: Vec<String> = self
            .units
            .iter()
            .filter_map(|(name, oracle)| match oracle.verdict(&other[name]) {
                Verdict::Equal => None,
                verdict => Some(format!("{name}: {verdict:?}")),
            })
            .collect();
        assert!(
            broken.is_empty(),
            "{what}: r-code is not equal:\n{}",
            broken.join("\n")
        );
    }
}
