//! The class listing gate of the diagnostics. A finding that needs a whole
//! class listing (`Diagnostic::needs_complete_class_listing`) stays only when the
//! session's listing of the include paths of its file is whole. See
//! `docs/design/quick-fixes.md`, "Add a `USING`".
//!
//! The gate runs on the analysis thread after the analysis. It takes what it
//! needs from the snapshot and drops the snapshot before it waits: a write to
//! the database waits for every snapshot, so an edit must never wait for a
//! listing walk. A panic or a listing that is not whole drops the findings:
//! the answer is not established. A listing that is still being made (no list
//! yet, or a stale one) drops them for now, and the server analyses the buffer
//! again when it is ready ([`Waits`]).

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

use lsp_types::Uri;
use oxabl_daemon::completion::{Bases, WaitingCatalog};
use oxabl_daemon::db::{AnalysisDatabase, Buffer, ContextDiagnostics};
use oxabl_workspace::FileSystem;

use crate::code_action::{USING_WAIT, using_wait};

/// What the session's listing says about the entries of one file.
#[derive(Clone, PartialEq, Eq)]
pub(crate) enum Listing {
    /// Every entry is listed and whole: the findings stay.
    Whole,
    /// A listing met its bounds (also a question of more entries than the
    /// session keeps) or the gate failed: the findings are dropped and nothing
    /// waits.
    Short,
    /// A write cancelled the read of the entries. The analysis is not final: the
    /// caller drops its result, and the server analyses the buffer again.
    Cancelled,
    /// A listing of these entries was being made when the wait ended: the
    /// findings are dropped and the buffer is analysed again when it is ready.
    Pending(Wait),
}

/// The listings that an analysis waited for.
#[derive(Clone, PartialEq, Eq)]
pub(crate) struct Wait {
    entries: Vec<PathBuf>,
    /// The number of ended walks that the gate read before it asked.
    walks_ended: u64,
}

/// A [`Wait`] with the bases of the session that holds the listings.
pub(crate) struct Pending {
    bases: Arc<Bases>,
    wait: Wait,
}

impl Listing {
    /// What the server keeps for a result with this gate, if it waits.
    pub(crate) fn pending(self, bases: &Arc<Bases>) -> Option<Pending> {
        match self {
            Listing::Pending(wait) => Some(Pending {
                bases: Arc::clone(bases),
                wait,
            }),
            Listing::Whole | Listing::Short | Listing::Cancelled => None,
        }
    }
}

/// The session state a gate reads: the listings and the folder whose file events
/// the client reports.
pub(crate) struct Session<'a> {
    pub bases: &'a Bases,
    pub watched: Option<&'a Path>,
}

/// Wait, up to [`USING_WAIT`], for the listing of `entries`.
fn wait(fs: &Arc<dyn FileSystem>, entries: &[PathBuf], session: &Session<'_>) -> Listing {
    let walks_ended = session.bases.class_walks_ended();
    let asked = oxabl_common::catch_panic(|| {
        let catalog = WaitingCatalog {
            bases: session.bases,
            fs,
            watched: session.watched,
            deadline: Instant::now()
                + entries
                    .first()
                    .map_or(USING_WAIT, |first| using_wait(first)),
            wait_for_stale: true,
        };
        let (listed, awaiting) = catalog.listed(entries);
        (listed.complete, awaiting)
    });
    match asked {
        Ok((true, _)) => Listing::Whole,
        Ok((false, true)) => Listing::Pending(Wait {
            entries: entries.to_vec(),
            walks_ended,
        }),
        Ok((false, false)) | Err(_) => Listing::Short,
    }
}

/// How often the notifier looks for a server that has gone.
const NOTIFIER_POLL: Duration = Duration::from_secs(1);

/// The analyses that wait for a class listing, one entry for each open
/// document, and the thread that says when a walk ended (one for each client
/// connection, because `Waits` belongs to the connection's server). An analysis that
/// ends with [`Listing::Pending`] parks no thread: the server keeps its wait
/// here, and the main loop analyses the document again when the walks that it
/// waits for have ended.
pub(crate) struct Waits {
    pending: HashMap<Uri, Pending>,
    notifier: Option<Notifier>,
    /// A start of the notifier failed: the failure is logged once and the start
    /// is not tried again.
    notifier_failed: bool,
    ticks: crossbeam_channel::Sender<()>,
    ticked: crossbeam_channel::Receiver<()>,
}

/// The thread that sends a tick when a walk of one session ends.
struct Notifier {
    bases: Arc<Bases>,
    gone: Arc<AtomicBool>,
}

impl Drop for Notifier {
    fn drop(&mut self) {
        self.gone.store(true, Ordering::Release);
    }
}

impl Waits {
    pub(crate) fn new() -> Waits {
        // One tick stands for any number of ended walks.
        let (ticks, ticked) = crossbeam_channel::bounded(1);
        Waits {
            pending: HashMap::new(),
            notifier: None,
            notifier_failed: false,
            ticks,
            ticked,
        }
    }

    /// Where the notifier says that a walk ended.
    pub(crate) fn ticked(&self) -> crossbeam_channel::Receiver<()> {
        self.ticked.clone()
    }

    /// Keep the wait of `uri` for its newest result, or forget it when that
    /// result waits for nothing.
    pub(crate) fn set(&mut self, uri: &Uri, pending: Option<Pending>) {
        let Some(pending) = pending else {
            self.pending.remove(uri);
            return;
        };
        self.ensure_notifier(&pending.bases);
        self.pending.insert(uri.clone(), pending);
    }

    /// A document closed.
    pub(crate) fn forget(&mut self, uri: &Uri) {
        self.pending.remove(uri);
    }

    /// The documents whose waits are over: a walk ended since the analysis
    /// asked, and no walk runs now for its entries. An entry that is not kept
    /// has no walk: the new analysis asks again. They leave the table.
    pub(crate) fn take_ready(&mut self) -> Vec<Uri> {
        let ready: Vec<Uri> = self
            .pending
            .iter()
            .filter(|(_, p)| {
                p.bases.class_walks_ended() != p.wait.walks_ended
                    && !p.bases.class_walking(&p.wait.entries)
            })
            .map(|(uri, _)| uri.clone())
            .collect();
        for uri in &ready {
            self.pending.remove(uri);
        }
        ready
    }

    /// Start the notifier for `bases` when none runs for them. A failed start
    /// is logged once. The findings stay hidden until the next edit, and nothing
    /// else ends.
    fn ensure_notifier(&mut self, bases: &Arc<Bases>) {
        if self.notifier_failed {
            return;
        }
        if self
            .notifier
            .as_ref()
            .is_some_and(|n| Arc::ptr_eq(&n.bases, bases))
        {
            return;
        }
        let gone = Arc::new(AtomicBool::new(false));
        let (thread_bases, thread_gone, ticks) =
            (Arc::clone(bases), Arc::clone(&gone), self.ticks.clone());
        // Read here, not in the thread: a walk that ends before the thread runs
        // must still send its tick.
        let seen = bases.class_walks_ended();
        // No analysis runs here: the default stack is enough.
        let started = std::thread::Builder::new()
            .name("oxabl-listing-notifier".to_string())
            .spawn(move || notify(&thread_bases, &thread_gone, &ticks, seen));
        self.notifier = match started {
            Ok(_) => Some(Notifier {
                bases: Arc::clone(bases),
                gone,
            }),
            Err(error) => {
                self.notifier_failed = true;
                oxabl_daemon::stderr::log(&format!(
                    "oxabl lsp: cannot start the class listing notifier: {error}"
                ));
                None
            }
        };
    }
}

/// Send a tick each time a walk of `bases` ends, until `gone` is set.
fn notify(bases: &Bases, gone: &AtomicBool, ticks: &crossbeam_channel::Sender<()>, mut seen: u64) {
    while !gone.load(Ordering::Acquire) {
        let now = bases.wait_class_walks(seen, NOTIFIER_POLL);
        if now == seen {
            continue;
        }
        seen = now;
        match ticks.try_send(()) {
            Ok(()) | Err(crossbeam_channel::TrySendError::Full(())) => {}
            Err(crossbeam_channel::TrySendError::Disconnected(())) => return,
        }
    }
}

/// Drop the findings of `collected` that need a whole class listing when the
/// listing of the file `path` is not whole. Takes the snapshot and drops it
/// before the wait.
pub(crate) fn gate_diagnostics(
    collected: &mut oxabl_analyze::CollectedDiagnostics,
    snapshot: AnalysisDatabase,
    buffer: Buffer,
    (path, session): (Option<&Path>, &Session<'_>),
) -> Listing {
    if !collected.needs_class_listing() {
        return Listing::Whole;
    }
    let inputs = oxabl_common::catch_panic(|| {
        oxabl_daemon::db::class_listing_entries(&snapshot, buffer, path)
    });
    drop(snapshot);
    let gate = match inputs {
        Ok(Some((fs, entries))) => wait(&fs, &entries, session),
        // No other write schedules this buffer again.
        Ok(None) => Listing::Cancelled,
        Err(_) => Listing::Short,
    };
    if gate != Listing::Whole {
        collected.drop_class_listing_findings();
    }
    gate
}

/// The same for the findings of an include in the context of its `root`.
pub(crate) fn gate_context(
    outcome: &mut ContextDiagnostics,
    snapshot: AnalysisDatabase,
    root: &Path,
    session: &Session<'_>,
) -> Listing {
    if !outcome.needs_class_listing() {
        return Listing::Whole;
    }
    let config = snapshot.config();
    let (fs, pipeline) = (Arc::clone(&config.fs), Arc::clone(&config.pipeline));
    drop(snapshot);
    // The entries come from the text of the root, as the resolver searched
    // them. With no text the entries are unknown, and the answer is too.
    let gate = match outcome.text_of(root) {
        Some(text) => wait(
            &fs,
            &pipeline.class_listing_paths_for(Some(root), &text),
            session,
        ),
        None => Listing::Short,
    };
    if gate != Listing::Whole {
        outcome.drop_class_listing_findings();
    }
    gate
}

#[cfg(test)]
mod tests {
    use std::str::FromStr;

    use oxabl_workspace::InMemoryFileSystem;

    use super::*;

    fn uri() -> Uri {
        Uri::from_str("file:///w/main.p").unwrap()
    }

    /// Ask for the listing of `/w` and wait for its walk. `true` when it still
    /// awaits.
    fn list_w(bases: &Bases) -> bool {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/w/A.cls"), "CLASS A:\nEND CLASS.\n");
        let fs: Arc<dyn FileSystem> = Arc::new(fs);
        let catalog = WaitingCatalog {
            bases,
            fs: &fs,
            watched: None,
            deadline: Instant::now() + Duration::from_secs(20),
            wait_for_stale: true,
        };
        catalog.listed(&[PathBuf::from("/w")]).1
    }

    /// Bases with one walk that has ended, so that its count is not 0.
    fn bases_after_a_walk() -> Arc<Bases> {
        let bases = Arc::new(Bases::default());
        assert!(!list_w(&bases));
        assert_eq!(bases.class_walks_ended(), 1);
        bases
    }

    fn pending(bases: &Arc<Bases>, entry: &str, walks_ended: u64) -> Option<Pending> {
        Listing::Pending(Wait {
            entries: vec![PathBuf::from(entry)],
            walks_ended,
        })
        .pending(bases)
    }

    // The wait ends when the entry is not kept: the new analysis asks again and
    // starts the walk. A wait with no walk since its analysis stays, so an entry
    // that no walk can be made for does not analyse the buffer in a loop.
    #[test]
    fn a_wait_ends_when_a_walk_ended_and_its_entry_has_none() {
        let bases = bases_after_a_walk();
        let mut waits = Waits::new();
        waits.set(&uri(), pending(&bases, "/not-kept", 0));
        assert_eq!(waits.take_ready(), vec![uri()]);
        assert!(waits.take_ready().is_empty(), "a wait is taken once");
        waits.set(&uri(), pending(&bases, "/not-kept", 1));
        assert!(waits.take_ready().is_empty());
        // A later result that waits for nothing, and a closed document, end it.
        waits.set(&uri(), pending(&bases, "/not-kept", 0));
        waits.set(&uri(), None);
        assert!(waits.take_ready().is_empty());
        waits.set(&uri(), pending(&bases, "/not-kept", 0));
        waits.forget(&uri());
        assert!(waits.take_ready().is_empty());
    }

    // One notifier serves every document of a session.
    #[test]
    fn the_notifier_sends_one_tick_for_the_walks_that_ended() {
        let bases = Arc::new(Bases::default());
        let mut waits = Waits::new();
        waits.set(&uri(), pending(&bases, "/w", 0));
        let ticked = waits.ticked();
        let notifier = waits.notifier.as_ref().map(|n| Arc::as_ptr(&n.bases));
        waits.set(&uri(), pending(&bases, "/w", 0));
        assert_eq!(
            notifier,
            waits.notifier.as_ref().map(|n| Arc::as_ptr(&n.bases))
        );
        assert!(ticked.try_recv().is_err());
        assert!(!list_w(&bases));
        ticked
            .recv_timeout(Duration::from_secs(5))
            .expect("a tick after the walk ended");
    }

    // A question of more entries than the session keeps removed its own entries
    // and walked them again, and each analysis was scheduled again for ever. It
    // gives `Short`, starts no new walk when it is asked again, and no wait is
    // stored.
    #[test]
    fn a_file_with_more_include_path_entries_than_the_session_keeps_waits_for_nothing() {
        let bases = Bases::default();
        let fs: Arc<dyn FileSystem> = Arc::new(InMemoryFileSystem::new());
        let session = Session {
            bases: &bases,
            watched: None,
        };
        let entries: Vec<PathBuf> = (0..oxabl_daemon::completion::MAX_CLASS_LISTING_ENTRIES + 6)
            .map(|k| PathBuf::from(format!("/d{k}")))
            .collect();
        // A wait for a walk that cannot be kept runs to its limit, and then
        // the answer is `Pending`.
        let first = wait(&fs, &entries, &session);
        assert!(first == Listing::Short);
        let ended = bases.class_walks_ended();
        let again = wait(&fs, &entries, &session);
        assert_eq!(bases.class_walks_ended(), ended, "no walk started again");
        assert!(again.pending(&Arc::new(Bases::default())).is_none());
    }
}
