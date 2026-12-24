use std::path::PathBuf;
use std::sync::Arc;

use oxabl_pipeline::{ExpandedUnit, Expansion, ObservedEdges, PipelineConfig, SharedRun};
use oxabl_workspace::{CachedFileSystem, Observations, ObservingFileSystem};

use super::convert::Converter;
use super::intern::Interner;
use super::parallel;
use super::snapshot::SnapshotFs;
use crate::paths::PathMap;
use crate::paths::propath::is_class_unit;
use crate::signature::{ClassSignature, signature};
use crate::store::Analysis;

/// What the analysis of a batch of nodes reads through.
pub struct Analyser<'a> {
    pub config: &'a PipelineConfig,
    pub fs: &'a ObservingFileSystem<CachedFileSystem<SnapshotFs>>,
    pub paths: &'a PathMap,
    pub interner: &'a Interner,
    pub generation: u64,
}

/// A node to analyse: its path id and its host path.
pub struct Node {
    pub id: u32,
    pub path: PathBuf,
}

fn class_signature(expansion: &Expansion) -> Option<ClassSignature> {
    let unit = ExpandedUnit::parse(Arc::new(expansion.expanded()?.clone()));
    Some(signature(&unit).map(|signature| signature.digest()))
}

impl Analyser<'_> {
    /// Analyse `nodes` on all cores through one shared run, so what the nodes
    /// share is read and analysed once. The results are in the order of
    /// `nodes`.
    pub fn analyse(&self, nodes: &[Node]) -> Vec<(u32, Analysis)> {
        let run = SharedRun::new(self.config, self.fs);
        let converter = Converter {
            paths: self.paths,
            interner: self.interner,
            run: &run,
        };
        parallel::map(nodes, |node| {
            let label = || self.interner.name_of(node.id).unwrap_or_default();
            oxabl_common::test_tally::within(label, || {
                oxabl_common::test_tally::count(oxabl_common::test_tally::BUILD_ANALYSIS);
            });
            let (text, hash) = self.fs.inner().inner().read_hashed(&node.path);
            let analysis = match text {
                Ok(text) => {
                    let handle = run
                        .handle()
                        .with_conditional_include_closure(true)
                        .with_branch_tracking(true);
                    let pipeline = handle.with_file(node.path.clone());
                    let mut signature = None;
                    let inspect = |expansion: &Expansion| {
                        if is_class_unit(&label()) {
                            signature = class_signature(expansion);
                        }
                    };
                    let observed = pipeline.edges_of_observed_with(&text, inspect);
                    oxabl_common::hold_if_injected_with(
                        oxabl_common::panic_sites::BUILD_ANALYSED,
                        &text,
                        || {
                            oxabl_common::stderr_line(format_args!("oxabl-test: analysis held"));
                        },
                    );
                    match observed {
                        Ok(ObservedEdges {
                            edges,
                            observations,
                        }) => Analysis {
                            signature,
                            ..converter.analysis(self.generation, hash, edges, &observations)
                        },
                        Err(not_observing) => converter.analysis(
                            self.generation,
                            hash,
                            Err(not_observing.to_string()),
                            &Observations::default(),
                        ),
                    }
                }
                Err(error) => converter.analysis(
                    self.generation,
                    hash,
                    Err(error.to_string()),
                    &Observations::default(),
                ),
            };
            (node.id, analysis)
        })
    }
}
