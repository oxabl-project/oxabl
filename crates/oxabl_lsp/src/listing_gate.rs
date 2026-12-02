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
//! again when it is ready ([`notify_when_ready`]).

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_daemon::completion::{Bases, WaitingCatalog};
use oxabl_daemon::db::{AnalysisDatabase, Buffer, ContextDiagnostics};
use oxabl_workspace::FileSystem;

use crate::code_action::USING_WAIT;

/// What the session's listing says about the entries of one file.
#[derive(Clone, PartialEq, Eq)]
pub(crate) enum Listing {
    /// Every entry is listed and whole: the findings stay.
    Whole,
    /// A listing met its bounds, or the gate failed: the findings are dropped
    /// for good.
    Short,
    /// A listing of these entries was being made when the wait ended: the
    /// findings are dropped and the buffer is analysed again when it is ready.
    Pending(Vec<PathBuf>),
}

/// The session state a gate reads: the listings and the folder whose file events
/// the client reports.
pub(crate) struct Session<'a> {
    pub bases: &'a Bases,
    pub watched: Option<&'a Path>,
}

/// How long a parked analysis waits for a listing that is still being made.
/// One that is not ready by then leaves the findings dropped until the next
/// edit.
const PARK: std::time::Duration = std::time::Duration::from_secs(300);

/// Wait, up to [`USING_WAIT`], for the listing of `entries`.
fn wait(fs: &Arc<dyn FileSystem>, entries: &[PathBuf], session: &Session<'_>) -> Listing {
    let asked = oxabl_common::catch_panic(|| {
        let catalog = WaitingCatalog {
            bases: session.bases,
            fs,
            watched: session.watched,
            limit: USING_WAIT,
        };
        let (listed, awaiting) = catalog.listed(entries);
        (listed.complete, awaiting)
    });
    match asked {
        Ok((true, _)) => Listing::Whole,
        Ok((false, true)) => Listing::Pending(entries.to_vec()),
        Ok((false, false)) | Err(_) => Listing::Short,
    }
}

/// After a result that waited for the listing of `entries`: block until the
/// listing is ready (up to [`PARK`]) and then send `uri` on `ready`, so that the
/// server analyses the buffer again. The caller is a thread that has sent its
/// result and holds no database snapshot.
pub(crate) fn notify_when_ready(
    bases: &Bases,
    entries: &[PathBuf],
    ready: &crossbeam_channel::Sender<lsp_types::Uri>,
    uri: lsp_types::Uri,
) {
    if bases.wait_for_class_listing(entries, PARK) {
        // The server is gone when the send fails: nothing to notify.
        ready.send(uri).ok();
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
        // A write cancelled the read: the buffer is analysed again anyway.
        Ok(None) => Listing::Pending(Vec::new()),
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
        Some(text) => wait(&fs, &pipeline.include_paths_for(Some(root), &text), session),
        None => Listing::Short,
    };
    if gate != Listing::Whole {
        outcome.drop_class_listing_findings();
    }
    gate
}
