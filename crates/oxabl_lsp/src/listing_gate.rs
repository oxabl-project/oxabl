//! The class listing gate of the diagnostics. A finding that needs a whole
//! class listing (`Diagnostic::needs_complete_class_listing`) stays only when the
//! session's listing of the include paths of its file is whole. See
//! `docs/design/quick-fixes.md`, "Add a `USING`".
//!
//! The gate runs on the analysis thread after the analysis. It takes what it
//! needs from the snapshot and drops the snapshot before it waits: a write to
//! the database waits for every snapshot, so an edit must never wait for a
//! listing walk. A panic or a listing that is not whole drops the findings:
//! the answer is not established.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use oxabl_daemon::completion::{Bases, WaitingCatalog};
use oxabl_daemon::db::{AnalysisDatabase, Buffer, ContextDiagnostics};
use oxabl_pipeline::completion::ClassCatalog;
use oxabl_workspace::FileSystem;

use crate::code_action::USING_WAIT;

/// What the session's listing says about the entries of one file.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Listing {
    /// Every entry is listed and whole: the findings stay.
    Whole,
    /// A listing met its bounds, or the gate failed: the findings are dropped
    /// for good.
    Short,
    /// A listing was not made in time: the findings are dropped and the
    /// buffer is analysed again later.
    Pending,
}

/// The session state a gate reads: the listings and the folder whose file events
/// the client reports.
pub(crate) struct Session<'a> {
    pub bases: &'a Bases,
    pub watched: Option<&'a Path>,
}

/// Wait, up to [`USING_WAIT`], for the listing of `entries`.
fn wait(fs: &Arc<dyn FileSystem>, entries: &[PathBuf], session: &Session<'_>) -> Listing {
    let asked = oxabl_common::catch_panic(|| {
        let catalog = WaitingCatalog {
            bases: session.bases,
            fs,
            watched: session.watched,
            limit: USING_WAIT,
        };
        let listed = ClassCatalog::classes(&catalog, entries);
        (listed.complete, listed.lists.len() >= entries.len())
    });
    match asked {
        Ok((true, _)) => Listing::Whole,
        Ok((false, false)) => Listing::Pending,
        Ok((false, true)) | Err(_) => Listing::Short,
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
        Ok(None) => Listing::Pending,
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
    let text = outcome.text_of(root);
    let entries = pipeline.include_paths_for(Some(root), text.as_deref().unwrap_or(""));
    let gate = wait(&fs, &entries, session);
    if gate != Listing::Whole {
        outcome.drop_class_listing_findings();
    }
    gate
}
