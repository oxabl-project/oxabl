//! Counts of named events for each labelled piece of work, in test builds
//! only (the `test-panics` feature). A test reads them to see that a pass does
//! a piece of work once and not again, such as one expansion of each file.
//!
//! Without the feature, [`within`] only runs its closure and [`count`] does
//! nothing.

use std::path::Path;
#[cfg(feature = "test-panics")]
use std::sync::OnceLock;

/// The event of one navigation model that `oxabl_pipeline` builds: the resolve
/// pass of a unit with its sites recorded.
pub const NAVIGATION_MODEL: &str = "navigation.model";

/// The event of one lex and parse of a text that `oxabl_pipeline` runs for a
/// navigation analysis or an outline.
pub const NAVIGATION_PARSE: &str = "navigation.parse";

/// The event of one time `oxabl_pipeline` works out what another file can
/// name a symbol by.
pub const SYMBOL_KEYS: &str = "navigation.symbol_keys";

/// The event of one span that a lookup in a span index of `oxabl_pipeline`
/// examines.
pub const SPAN_SCAN: &str = "navigation.span_scan";

/// The event of one step of the outgoing calls of a routine in
/// `oxabl_pipeline`: a call site, a callee of it, a routine that holds it,
/// a `RUN` name that the search reads.
pub const OUTGOING_STEP: &str = "references.outgoing_step";

/// The event of one callee body that `oxabl_handles` reads to follow a handle that a
/// call passes on.
pub const CALLEE_READ: &str = "handles.callee_read";

/// The event of one walk of a file's statements by `oxabl_handles`, for the
/// objects the file creates.
pub const HANDLE_INDEX: &str = "handles.index";

/// The event of one analysis of a node in the refresh of `oxabl build`,
/// counted for the canonical path of the node.
pub const BUILD_ANALYSIS: &str = "build.analysis";

/// The event of one table name that a search of a name index of `oxabl_schema`
/// reads.
pub const SCHEMA_NAME_READ: &str = "schema.name-read";

/// The event of one copy of the parsed records of a schema file, for a database
/// of `oxabl_schema` that is not the last to hold the file.
pub const SCHEMA_RECORDS_COPIED: &str = "schema.records-copied";

/// The event of one copy of a schema with new names, under which
/// `oxabl_pipeline` judges the uses that the names move.
pub const SCHEMA_WITH_NAMES: &str = "usage.schema-with-names";

/// The event of one walk of a unit's record names for those that several
/// databases leave open, in a references search of `oxabl_pipeline`.
pub const UNSETTLED_WALK: &str = "references.unsettled";

/// The event of one look for the databases of a `.df` document, which reads
/// the path of each schema file.
pub const DOCUMENT_DATABASES: &str = "schema.document-databases";

/// The event of one indexed file that `oxabl_index` examines to find the
/// producer of a `SHARED` name.
pub const SHARED_PRODUCER_READ: &str = "index.shared-producer-read";

/// The event of one byte of skipped `&IF` text that `oxabl_analyze` reads to ask
/// whether it holds a word.
pub const SKIPPED_TEXT_BYTE: &str = "analyze.skipped_text_byte";

/// The event of one file that the walk of a workspace pass of the daemon
/// lists. A pass counts its events on the thread that asks for it.
pub const PASS_WALKED: &str = "pass.walked";

/// The event of one path whose state on disk a workspace pass of the daemon
/// reads on its own thread: a stamp, a compare with a stamp or a check that a
/// file is there. The reads of the analyses are not counted.
pub const PASS_STAMPED: &str = "pass.stamped";

/// The event of one directory that a workspace pass of the daemon stamps to see
/// whether a file came or went with no event. Each is also a [`PASS_STAMPED`].
pub const PASS_DIR_STAMPED: &str = "pass.dir_stamped";

/// The event of one kept file whose inputs a workspace pass of the daemon
/// checks for a change.
pub const PASS_CHECKED: &str = "pass.checked";

/// The event of one byte that `oxabl build` reads to find the output line of a
/// link of an XML XREF.
pub const XREF_LINK_BYTE: &str = "build.xref_link_byte";

/// The event of one analysis of the effects of a file in the summary pass of
/// `oxabl_pipeline`.
pub const SUMMARY_EFFECTS: &str = "effects.summary_analysis";

/// The event of one walk of a parsed file for its calls
/// (`oxabl_index::calls::FileCalls::extract`).
pub const FILE_CALLS: &str = "index.file_calls";

/// The event of one path that `oxabl check` resolves on disk to find the files
/// with fixes that another root includes.
pub const INCLUDED_ROOT_RESOLVED: &str = "check.included_root_resolved";

/// The event of one scan of a text of a unit for one name, in a references
/// search of `oxabl_pipeline`.
pub const NAME_SCAN: &str = "references.name_scan";

/// The event of one open buffer that the hierarchy requests of the daemon
/// index.
pub const OPEN_FACTS: &str = "hierarchy.open_facts";

/// The event of one site of a unit that a references search of
/// `oxabl_pipeline` looks at for a name.
pub const SITE_VISIT: &str = "references.site_visit";

/// The event of one walk of a unit's symbols for those that an unmodelled
/// statement touches, in a references search of `oxabl_pipeline`.
pub const TOUCHED_WALK: &str = "references.touched_walk";

/// The event of one text whose line starts `oxabl_lsp` finds, to place
/// reference locations in it.
pub const LINE_STARTS: &str = "lsp.line_starts";

/// The event of one read of a file from disk, counted for its path as the
/// reader spelled it.
pub const FILE_READ: &str = "fs.read";

/// The event of one look on disk for whether a path exists, counted for the
/// path as the caller spelled it.
pub const FILE_LOOKUP: &str = "fs.exists";

/// The event of one entry of a list that `oxabl_apimodel` reads to answer a
/// question about one item of a file, counted for the path of the file.
pub const MODEL_STEP: &str = "apimodel.step";

#[cfg(feature = "test-panics")]
mod armed {
    use std::cell::RefCell;
    use std::collections::BTreeMap;
    use std::sync::Mutex;

    thread_local! {
        pub(super) static LABEL: RefCell<Option<String>> = const { RefCell::new(None) };
    }

    pub(super) static COUNTS: Mutex<BTreeMap<(String, &'static str), usize>> =
        Mutex::new(BTreeMap::new());
}

/// Run `work` with the events it [`count`]s on this thread charged to the
/// label `label` makes. The label is made only in a test build.
#[inline]
pub fn within<T>(label: impl FnOnce() -> String, work: impl FnOnce() -> T) -> T {
    #[cfg(feature = "test-panics")]
    {
        let outer = armed::LABEL.with(|current| current.replace(Some(label())));
        let result = work();
        armed::LABEL.with(|current| *current.borrow_mut() = outer);
        result
    }
    #[cfg(not(feature = "test-panics"))]
    {
        let _ = label;
        work()
    }
}

/// Count one `event` for the label of the enclosing [`within`] on this thread.
/// Outside one, nothing is counted.
#[inline]
pub fn count(event: &'static str) {
    count_by(event, 1);
}

/// As [`count`], for `n` events at once.
#[inline]
pub fn count_by(event: &'static str, n: usize) {
    #[cfg(feature = "test-panics")]
    armed::LABEL.with(|current| {
        if let Some(label) = current.borrow().as_ref() {
            *armed::COUNTS
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner())
                .entry((label.clone(), event))
                .or_default() += n;
        }
    });
    #[cfg(not(feature = "test-panics"))]
    let _ = (event, n);
}

/// Count one file system `event` for `path`, in a test build that runs with
/// `OXABL_TEST_FS_TALLY` set. The switch is apart from the other counts, so a
/// test of those does not see an entry for each file of its run.
#[inline]
pub fn count_path(path: &Path, event: &'static str) {
    #[cfg(feature = "test-panics")]
    {
        static ON: OnceLock<bool> = OnceLock::new();
        if *ON.get_or_init(|| std::env::var_os("OXABL_TEST_FS_TALLY").is_some()) {
            within(|| path.display().to_string(), || count(event));
        }
    }
    #[cfg(not(feature = "test-panics"))]
    let _ = (path, event);
}

/// Every count, as (label, event, count) in label order, or `None` without
/// the test-only feature.
pub fn counts() -> Option<Vec<(String, &'static str, usize)>> {
    #[cfg(feature = "test-panics")]
    return Some(
        armed::COUNTS
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .iter()
            .map(|((label, event), n)| (label.clone(), *event, *n))
            .collect(),
    );
    #[cfg(not(feature = "test-panics"))]
    None
}
