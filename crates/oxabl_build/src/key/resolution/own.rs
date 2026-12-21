//! What the compile of a class that runs from its own directory reads.
//!
//! The analysis of such a class searched its names from its package root
//! joined to the root-relative entries, and did not search the directory
//! itself. Its compile puts that directory first on the PROPATH, so a name can
//! find another file than the analysis found. This is the check of one
//! class: its own text and the class sources of its closure, on its own
//! PROPATH, so the cost follows the closure of the class and not the
//! workspace.

use super::{Misread, Outcome, Rel, Resolver, class_stem, include_rel};

impl Resolver<'_> {
    /// The class and include names of the unit `unit`, and of each class
    /// source of its closure that the compile reads from source, that PROPATH
    /// id `own` does not resolve to the file the analysis found. `$OUT` binds
    /// the r-code of a class that compiles, so a name there is judged by that
    /// class; a name that finds class r-code is judged too, since the key
    /// does not hold r-code.
    pub fn own_reads(&mut self, outcome: &Outcome, unit: u32, own: usize) -> Vec<Misread> {
        let closure = self.units.closure.get(&unit).copied().unwrap_or(&[]);
        let sources: Vec<u32> = std::iter::once(unit)
            .chain(closure.iter().copied().filter(|node| {
                self.units.class_sources.contains(node) && !self.units.binds_out(*node)
            }))
            .collect();
        let mut found = Vec::new();
        for source in sources {
            self.own_source(outcome, (source, own), &mut found);
        }
        found
    }

    fn own_source(
        &mut self,
        outcome: &Outcome,
        (source, own): (u32, usize),
        out: &mut Vec<Misread>,
    ) {
        let Some(analysis) = outcome.analyses.get(source) else {
            return;
        };
        for edge in &analysis.edges {
            let analysed = outcome.name(edge.target);
            let name = edge.name.as_deref();
            let found = if edge.kind.is_class() {
                self.own_class(own, name, edge.target, analysed)
            } else if edge.kind.is_include() {
                self.own_include(own, name, analysed)
            } else {
                continue;
            };
            if let Err(found) = found {
                out.push(Misread {
                    name: name.unwrap_or_default().to_string(),
                    via: outcome.name(source).to_string(),
                    analysed: analysed.to_string(),
                    found,
                });
            }
        }
    }

    /// `Err(found)` when the class `name` on PROPATH id `own` is not the
    /// analysed file `analysed`; `found` is what it is instead, when it is
    /// something.
    fn own_class(
        &mut self,
        own: usize,
        name: Option<&str>,
        target: u32,
        analysed: &str,
    ) -> Result<(), Option<String>> {
        let Some((stem, _)) = name.and_then(|name| class_stem(name, analysed)) else {
            return Err(None);
        };
        if let Some(class) = self.units.out.get(&stem).copied() {
            return match class == target {
                true => Ok(()),
                false => Err(None),
            };
        }
        let hit = self.class_hit(own, &stem);
        match hit.file.as_deref() {
            Some(file) if file == analysed => Ok(()),
            found => Err(found.map(str::to_string)),
        }
    }

    fn own_include(
        &mut self,
        own: usize,
        name: Option<&str>,
        analysed: &str,
    ) -> Result<(), Option<String>> {
        match name.map_or(Rel::Unknown, include_rel) {
            Rel::Fixed => Ok(()),
            Rel::Unknown => Err(None),
            Rel::Path { rel, exact_only } => {
                let hit = self.hit(own, &[rel], exact_only);
                match hit.file.as_deref() {
                    Some(file) if file == analysed => Ok(()),
                    found => Err(found.map(str::to_string)),
                }
            }
        }
    }
}
