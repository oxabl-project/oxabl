//! What the worker threads and the coordinating thread exchange.

use std::time::Instant;

use crate::cache::Origin;
use crate::observe::xref::Xref;
use crate::output::Expected;
use crate::store::{Components, OutputRow};
use crate::verify::release::Share;
use crate::worker::compile::CompilerMessage;

/// One unit of the build with what a compile and its record need.
#[derive(Debug)]
pub struct UnitInfo {
    pub path: String,
    pub name: String,
    pub propath: usize,
    pub key: Option<[u8; 32]>,
    pub components: Option<Components>,
    pub expected: Vec<Expected>,
    /// The artifact path of the compiler messages in the unit's cache set,
    /// `msg/<output name>.msg`. It has no final path: a build keeps the
    /// messages in the store.
    pub messages_artifact: String,
    /// Only oxabl's reading of the unit stands in the way of a key: what its
    /// compile reads is observed.
    pub observable: bool,
    /// The key holds the closure observed at the last compile.
    pub observed: bool,
    /// With `observed` or `read_set`: the files of the closure that the key
    /// holds, classes included.
    pub observed_closure: Vec<u32>,
    /// The key holds a set of files that the unit could read, in place of a
    /// closure: the index in `Keyed::read_sets`.
    pub read_set: Option<usize>,
    /// The unit starts after every class unit of the build.
    pub after_classes: bool,
}

impl UnitInfo {
    /// The artifact paths of the unit's cache set: its outputs and its
    /// messages.
    pub fn artifacts(&self) -> impl Iterator<Item = &str> {
        self.expected
            .iter()
            .map(|expected| expected.artifact.as_str())
            .chain(std::iter::once(self.messages_artifact.as_str()))
    }
}

/// The end of one unit's compile.
#[derive(Debug)]
pub struct UnitDone {
    pub job: usize,
    pub unit: u32,
    pub ok: bool,
    pub ms: u64,
    pub messages: Vec<CompilerMessage>,
    pub note: Option<String>,
    /// The outputs now in place, when the unit compiled.
    pub outputs: Vec<OutputRow>,
    /// The unit failed because its worker was lost twice.
    pub lost: bool,
    /// When the worker reported the end of the unit.
    pub finished: Instant,
    /// What the compiler read, from its cross-reference, when verification or
    /// the observed closure asks for it.
    pub reads: Option<Result<Xref, String>>,
    /// The unit is in a cycle of classes, and one of them did not compile in
    /// the pass before: the unit may have read r-code of another build.
    pub unsettled: bool,
}

/// A set the cache gave for one unit, installed at its final paths.
#[derive(Debug)]
pub struct Hit {
    pub outputs: Vec<OutputRow>,
    pub origin: Origin,
    /// The messages of the compile that made the set.
    pub messages: Vec<CompilerMessage>,
}

/// A message from a worker thread to the coordinating thread.
#[derive(Debug)]
pub enum Msg {
    UnitStarted {
        unit: u32,
        worker: usize,
    },
    UnitDone(UnitDone),
    /// V1 for a unit that compiled: `Err` names the file that changed.
    Rehashed {
        unit: u32,
        result: Result<(), String>,
    },
    /// One part of a schema check, from the worker that took it.
    Image {
        round: u64,
        part: usize,
        result: Result<Share, String>,
    },
    WorkerLost {
        worker: usize,
        reason: &'static str,
        detail: String,
        unit: Option<u32>,
    },
    SlotEnded {
        worker: usize,
        error: Option<String>,
    },
    /// The answer of the fetch for one unit: a hit, or a miss.
    Fetched {
        unit: u32,
        hit: Option<Hit>,
    },
    /// A set was installed in the stage and refused: the unit is a miss. `why`
    /// goes to the notes of the build.
    FetchRefused {
        unit: u32,
        why: String,
    },
    /// The fetch call returned: keys it did not report are misses.
    FetchEnded,
}
