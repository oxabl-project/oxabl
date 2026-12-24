//! The r-code oracle of the product (`oxabl_build::verify::oracle`), and the
//! oracle of every unit of a workspace.

use std::collections::BTreeMap;

pub use oxabl_build::verify::oracle::{Oracle, Verdict};

use super::compile::Compile;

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
