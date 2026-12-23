//! What a build fixes before it compiles, and what it collects while it does.

use std::path::Path;
use std::sync::Mutex;
use std::sync::atomic::AtomicU64;

use rustc_hash::{FxHashMap, FxHashSet};

use std::path::PathBuf;
use std::time::Duration;

use super::record::Recorder;
use super::types::UnitInfo;
use super::upload::Upload;
use crate::cache::{ArtifactCache, CompileKey, FetchRequest, Origin};
use crate::events::{Event, Sink};
use crate::graph::Scratch;
use crate::key::tree::ReadSet;
use crate::observe::Observer;
use crate::observe::xref::Format;
use crate::refresh::Outcome;
use crate::verify::reads::Reads;
use crate::verify::rehash::Rehasher;
use crate::verify::release::Releaser;
use crate::worker::Cancel;
use crate::worker::compile::{CompilerMessage, Limits};

/// What a build needs to verify the units that it offers a cache.
pub struct Verify<'a> {
    pub rehasher: Rehasher<'a>,
    pub reads: Reads<'a>,
    /// The files that the keys of the units that reach encrypted source hold.
    pub sets: &'a [ReadSet],
}

/// The databases a schema check images, and the time one share may take.
pub struct Imaging {
    pub databases: Vec<String>,
    pub timeout: Duration,
    /// A check is a raw pass, not an imaging.
    pub raw: bool,
}

/// The keys to look up before anything compiles.
pub struct FetchPlan {
    pub requests: Vec<FetchRequest>,
    pub unit_of: rustc_hash::FxHashMap<CompileKey, u32>,
    /// Where the cache installs what it finds.
    pub stage: PathBuf,
}

/// Fixed for the whole build.
pub struct Ctx<'a> {
    pub root: &'a Path,
    /// The workers run on Windows: the file names they send have `\`.
    pub windows_worker: bool,
    pub outcome: &'a Outcome,
    pub infos: FxHashMap<u32, UnitInfo>,
    /// The worker-side PROPATH entries, by PROPATH id.
    pub propaths: Vec<Vec<String>>,
    pub options: Vec<(String, String)>,
    /// The XREF mode of a request: the private text `XREF` when verification
    /// reads it.
    pub xref: &'static str,
    /// The XREF mode of a request that holds a unit whose closure is observed.
    pub observed_xref: &'static str,
    pub debug_list: bool,
    pub listing: bool,
    pub limits: Limits,
    pub cancel: &'a Cancel,
    pub cache: &'a dyn ArtifactCache,
    pub fetch: Option<FetchPlan>,
    /// Where a build writes the messages file of each set it offers a cache,
    /// `<state>/stage/<build id>/messages`.
    pub messages_stage: PathBuf,
    /// The worker's `$DLC` and libraries, for the file names of the messages
    /// that a cache set holds.
    pub message_names: super::message_names::MessageNames,
    pub verify: Option<Verify<'a>>,
    /// Observes what the compiler reads for units oxabl cannot read.
    pub observer: Option<Observer<'a>>,
    /// The form of the cross-reference the user asked for: it serves as the
    /// private one.
    pub user_xref: Option<Format>,
    pub imaging: Option<Imaging>,
    pub fail_fast: bool,
    pub generation: u64,
    /// The last compile time of each unit, for the priority of its job.
    pub weights: FxHashMap<u32, u64>,
    /// How often each unit lost its worker.
    pub lost: Mutex<FxHashMap<u32, u8>>,
    pub next_request: AtomicU64,
}

/// What became of one unit in this build.
#[derive(Debug, Clone)]
pub struct UnitState {
    pub ok: bool,
    pub ms: u64,
    pub messages: Vec<CompilerMessage>,
    pub note: Option<String>,
    /// A unit in its closure failed in this build.
    pub tainted: bool,
    /// The failure was a lost worker; a retry would only repeat it.
    pub lost: bool,
    /// Where the outputs came from when no compile made them.
    pub fetched: Option<Origin>,
}

/// Changes while the build runs.
pub struct State<'a> {
    pub recorder: Recorder,
    pub sink: Option<Sink<'a>>,
    pub upload: Option<Upload>,
    pub release: Option<Releaser>,
    pub units: FxHashMap<u32, UnitState>,
    pub failed: FxHashSet<u32>,
    /// Units whose set no cache gets in this build.
    pub withheld: FxHashSet<u32>,
    pub notes: Vec<String>,
    /// An error that stops the build: the store could not be written.
    pub fatal: Option<crate::error::BuildError>,
    pub scratch: Scratch,
}

impl State<'_> {
    pub fn emit(&mut self, event: &Event<'_>) {
        if let Some(sink) = &mut self.sink {
            sink(event);
        }
    }
}
