//! Panic containment for the malformed-input surface.
//!
//! The lexer and parser document that they may panic on some malformed inputs.
//! Every client used to hand-roll its own `std::panic::catch_unwind` around
//! them, inconsistently and — in the language server's case — not at all.
//! [`catch_panic`] is the one guard those clients share, and the `try_*` entry
//! points in `oxabl_parser`, `oxabl_formatter`, and `oxabl` are built on it.
//!
//! The guard lives here rather than in the `oxabl` umbrella crate because
//! `oxabl` optionally depends on `oxabl_lsp`, so the language server cannot
//! depend back on the umbrella — and the language server is where the guard
//! matters most.

use std::fmt;

/// A panic caught by [`catch_panic`], carrying the panic message.
///
/// This is the "the operation gave up in a way it was not designed to" arm.
/// It is never a diagnostic about the input: recovered parse errors arrive in
/// `Program::errors` and a formatter refusal arrives as a `FormatBail`. An
/// `InternalPanic` means an oxabl bug, and the message is worth reporting
/// verbatim.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InternalPanic {
    message: String,
}

impl InternalPanic {
    /// Build an `InternalPanic` from an already-extracted panic message.
    pub fn new(message: impl Into<String>) -> Self {
        InternalPanic {
            message: message.into(),
        }
    }

    /// The panic message, without the `internal error:` prefix that
    /// [`Display`](fmt::Display) adds.
    pub fn message(&self) -> &str {
        &self.message
    }
}

impl fmt::Display for InternalPanic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "internal error: {}", self.message)
    }
}

impl std::error::Error for InternalPanic {}

/// Run `f`, converting a panic into `Err(`[`InternalPanic`]`)`.
///
/// # Contract caveat: a payload this guard cannot describe travels through
///
/// The guard contains a panic whose payload is a `&str` or a `String` — which
/// is every panic oxabl raises itself. A payload of any other type is
/// **re-raised** with [`std::panic::resume_unwind`] instead of being reported
/// as `Err`.
///
/// A guard that cannot say what happened must not claim to have handled it. In
/// this workspace the rule is load-bearing rather than tidy: a cancelled
/// incremental recompute unwinds with a payload of its own type, and a guard
/// that swallowed one would turn an abandoned race into a confident wrong
/// answer — an empty result published as fact. Cancellation therefore travels
/// out of every guard built on this function and is caught at the layer that
/// understands it, which is the only layer that can tell it apart from a bug.
///
/// So a caller must not assume this contains everything. A caller that runs on
/// a cancellable substrate owns a catch of its own, placed *inside* this guard.
///
/// # Platform caveat: inert on `wasm32-unknown-unknown`
///
/// `wasm32-unknown-unknown` builds with `-Cpanic=abort` on stable Rust, where
/// `std::panic::catch_unwind` compiles but can never catch: a panic lowers to
/// an `unreachable` trap. Rather than pretend otherwise, this function is a
/// documented **pass-through** on `target_arch = "wasm32"` — it calls `f`
/// directly and always returns `Ok`. A silent no-op guard is worse than a
/// declared one, so browser consumers must not treat a `try_*` entry point as
/// protection; they need a panic hook plus instance reinitialization.
///
/// # Platform caveat: requires unwinding
///
/// Natively the guarantee is conditional on the unwinding panic strategy. A
/// `panic = "abort"` profile — in this workspace or in a downstream consumer's
/// — reduces every guard built on this function to a pass-through, silently.
/// The workspace declares no `[profile]` section, so the unwinding default
/// applies.
pub fn catch_panic<T, F>(f: F) -> Result<T, InternalPanic>
where
    F: FnOnce() -> T,
{
    #[cfg(target_arch = "wasm32")]
    {
        // Documented pass-through: see the platform caveat above.
        Ok(f())
    }

    #[cfg(not(target_arch = "wasm32"))]
    {
        std::panic::catch_unwind(std::panic::AssertUnwindSafe(f)).map_err(|payload| {
            match payload_message(payload.as_ref()) {
                Some(message) => InternalPanic::new(message),
                // Not ours to describe, so not ours to contain. See the contract
                // caveat above.
                None => std::panic::resume_unwind(payload),
            }
        })
    }
}

/// The message a panic payload carries, or `None` when it is neither `&str` nor
/// `String` and the guard therefore must not report it as contained.
#[cfg(not(target_arch = "wasm32"))]
fn payload_message(payload: &(dyn std::any::Any + Send)) -> Option<String> {
    if let Some(s) = payload.downcast_ref::<&'static str>() {
        Some((*s).to_string())
    } else {
        payload.downcast_ref::<String>().cloned()
    }
}

/// The comment marker that injects a panic at a guarded call site, for tests.
///
/// No ABL input in this repo panics, so every "the guard contains it" test
/// needs an injected panic. Rather than each client inventing its own hook,
/// guarded entry points call [`panic_if_injected`] with a site name, and a test
/// asks for a panic at that site by putting `OXABL-TEST-PANIC:<site>` in an ABL
/// comment in the source it feeds them:
///
/// ```text
/// /* OXABL-TEST-PANIC:analyze */
/// DEFINE VARIABLE i AS INTEGER NO-UNDO.
/// ```
///
/// Content-triggered rather than a global flag, so the marker targets exactly
/// one file or buffer, needs no cross-process channel, and cannot leak between
/// tests running in parallel.
pub const TEST_PANIC_MARKER: &str = "OXABL-TEST-PANIC";

/// The named panic-injection sites, so a test and a call site cannot disagree
/// about spelling.
pub mod panic_sites {
    /// The shared analyze pipeline (`oxabl::analyze` and its fallible sibling).
    pub const ANALYZE: &str = "analyze";
    /// The shared `format_source` pipeline.
    pub const FORMAT: &str = "format";
    /// The lex and the parse of a unit (`oxabl_pipeline::RawUnit`).
    pub const UNIT: &str = "unit";
    /// The language server's diagnostics query.
    pub const LSP_DIAGNOSTICS: &str = "lsp.diagnostics";
    /// The language server's include-dependency query — a separate site so a
    /// test can prove each guard spans *both* calls, not just the first.
    pub const LSP_DEPENDENCIES: &str = "lsp.dependencies";
    /// The language server's cross-file index extraction. Triggered by a marker
    /// in a *referenced* file rather than in the open buffer, which is what lets
    /// a test prove that a panic while indexing somebody else's file is
    /// contained and reports no answer — instead of committing an empty
    /// diagnostic set for the buffer that named it.
    pub const LSP_INDEX: &str = "lsp.index";
    /// The shared document outline.
    pub const OUTLINE: &str = "outline";
    /// The shared folding and selection ranges.
    pub const SYNTAX: &str = "syntax";
    /// Hover, for [`hold_if_injected`](super::hold_if_injected).
    pub const HOVER: &str = "hover";
    /// The language server's inlay hint analysis, for [`hold_if_injected`](super::hold_if_injected).
    pub const LSP_INLAY_HINTS: &str = "lsp.inlay-hints";
    /// The language server's parameter-name hint analysis while it holds its
    /// snapshot, for [`hold_if_injected`](super::hold_if_injected).
    pub const LSP_PARAMETER_HINTS: &str = "lsp.parameter-hints";
    /// The language server's reference-count lens search, for
    /// [`hold_if_injected`](super::hold_if_injected) and
    /// [`count_requested`](super::count_requested).
    pub const LSP_REFERENCE_LENS: &str = "lsp.reference-lens";
    /// The analysis of one other file of a references search, for
    /// [`hold_if_injected`](super::hold_if_injected). The marker is in that
    /// file.
    pub const REFERENCE_UNIT: &str = "daemon.reference-unit";
    /// What one other file of a references search holds of one referent,
    /// for [`panic_if_injected`](super::panic_if_injected) with the
    /// referent's name after a colon (`daemon.reference-part:Run`). The
    /// marker is in that file.
    pub const REFERENCE_PART: &str = "daemon.reference-part";
    /// The reference-count lens search after its answer, before the title is
    /// kept, for [`hold_if_injected`](super::hold_if_injected).
    pub const LSP_REFERENCE_LENS_ANSWER: &str = "lsp.answered-reference-lens";
    /// A reference-count lens batch after its last answer, before it closes,
    /// for [`hold_if_injected`](super::hold_if_injected). A resolve that
    /// comes in this time finds the batch still open.
    pub const LSP_REFERENCE_LENS_CLOSING: &str = "lsp.closing-reference-lens";
    /// The most runner threads of the reference-count lenses of a client,
    /// for [`injected_bound`](super::injected_bound). The marker is in the
    /// workspace root path.
    pub const LSP_REFERENCE_LENS_RUNNERS: &str = "lsp.reference-lens-runners";
    /// A runner thread of the reference-count lenses outside the guard of
    /// its search, for [`panic_if_injected`](super::panic_if_injected).
    pub const LSP_REFERENCE_LENS_THREAD: &str = "lsp.reference-lens-thread";
    /// The thread that checks the kept titles of the reference-count lenses,
    /// before it answers a round, for both
    /// [`hold_if_injected`](super::hold_if_injected) and
    /// [`panic_if_injected`](super::panic_if_injected).
    pub const LSP_REFERENCE_LENS_CHECK: &str = "lsp.reference-lens-check";
    /// The language server's semantic tokens, for both
    /// [`hold_if_injected`](super::hold_if_injected) and
    /// [`panic_if_injected`](super::panic_if_injected).
    pub const SEMANTIC_TOKENS: &str = "lsp.semantic-tokens";
    /// The language server's semantic tokens after the analysis, before the
    /// answer, for [`hold_if_injected`](super::hold_if_injected).
    pub const SEMANTIC_ANSWER: &str = "lsp.semantic-answer";
    /// The language server's outline with include files, before its
    /// expansion, for [`hold_if_injected`](super::hold_if_injected).
    pub const OUTLINE_INCLUDES: &str = "lsp.outline-includes";
    /// The language server's semantic tokens while the analysis holds its
    /// snapshot, for [`hold_if_injected`](super::hold_if_injected).
    pub const SEMANTIC_SNAPSHOT: &str = "lsp.semantic-snapshot";
    /// The class listing gate of an analysis, while it holds its snapshot and
    /// before it reads the include path entries, for
    /// [`hold_if_injected_with`](super::hold_if_injected_with). A write that waits
    /// meanwhile cancels the read.
    pub const LISTING_GATE: &str = "lsp.listing-gate";
    /// The language server's handling of `didOpen`, for
    /// [`hold_if_injected`](super::hold_if_injected). The marker is in the opened
    /// text. The server reads nothing from its client meanwhile.
    pub const LSP_DID_OPEN: &str = "lsp.did-open";
    /// The highlights of an open buffer, before their analysis, for
    /// [`hold_if_injected_with`](super::hold_if_injected_with). The worker holds its
    /// snapshot meanwhile, and the daemon writes a line to stderr when the hold starts.
    pub const LSP_HIGHLIGHTS: &str = "lsp.highlights";
    /// The document links of an open buffer, for
    /// [`count_requested`](super::count_requested): the server logs how many
    /// navigation models the request built.
    pub const LSP_DOCUMENT_LINKS: &str = "lsp.document-links";
    /// The reverse inheritance index, once for each class file it reads, for
    /// [`hold_if_injected`](super::hold_if_injected) and
    /// [`panic_if_injected`](super::panic_if_injected). The marker is in the
    /// class file, as for [`LSP_INDEX`].
    pub const HIERARCHY_INDEX: &str = "daemon.hierarchy-index";
    /// The end of a reverse inheritance index build, after its outcome is set
    /// and the slot lock is free, before the waiting requests are woken, for
    /// [`hold_if_injected`](super::hold_if_injected). The marker is in a class
    /// file the build reads. A request that polls answers while the hold is
    /// on, so a test line written after this point is missed.
    pub const HIERARCHY_INDEX_FINISHED: &str = "daemon.finished-hierarchy-index";
    /// The workspace pass, once for each file it analyses, for
    /// [`hold_if_injected`](super::hold_if_injected). The marker is in the file.
    /// The pass has not counted the file as indexed yet.
    pub const PASS_FILE: &str = "daemon.pass-file";
    /// The daemon's handling of `initialize`, before it reads the request, for
    /// [`hold_if_injected`](super::hold_if_injected). The marker is in the
    /// workspace root path, so the connection stays open and unanswered.
    pub const DAEMON_INITIALIZE: &str = "daemon.initialize";
    /// The longest wait of `oxabl lsp` for the daemon's answer to `initialize`, for
    /// [`injected_limit_at`](super::injected_limit_at). The marker is in the
    /// workspace root path.
    pub const LSP_INITIALIZE_LIMIT: &str = "lsp.initialize";
    /// In a client that claimed a root, before it stops the daemon of an older build.
    /// The marker is read from the root's path.
    pub const LSP_STOP: &str = "lsp.stop";
    /// In a client that stopped a daemon of an older build, before each start of its own.
    /// The marker is read from the root's path.
    pub const LSP_TAKEOVER: &str = "lsp.takeover";
    /// A tool call in the daemon, before it runs, for
    /// [`hold_if_injected`](super::hold_if_injected),
    /// [`abort_if_injected`](super::abort_if_injected) and
    /// [`count_requested`](super::count_requested). The marker is in one of the
    /// call's arguments, as the JSON text of the call carries it.
    pub const DAEMON_TOOL: &str = "daemon.tool";
    /// The daemon's handshake, for [`fault_injected`](super::fault_injected): it
    /// refuses the client. The marker is in the workspace root path.
    pub const DAEMON_HANDSHAKE: &str = "daemon.handshake";
    /// One read of a file by a tool of the daemon, for
    /// [`fault_injected`](super::fault_injected): the read gives nothing, as one
    /// that an edit cancelled. The marker is in the file's path.
    pub const DAEMON_TOOL_READ: &str = "daemon.tool-read";
    /// A usage request in the daemon (`oxabl/tableUsage`, `oxabl/fieldUsage`,
    /// `oxabl/indexUsage`), before it asks for the workspace pass, for
    /// [`hold_if_injected`](super::hold_if_injected). The marker is in the
    /// request's JSON text or in the workspace root path.
    pub const DAEMON_USAGE: &str = "daemon.usage";
    /// A what-if request in the daemon (`oxabl/whatIf`), before it asks for the
    /// workspace pass, for [`hold_if_injected`](super::hold_if_injected). The
    /// marker is in the request's JSON text (the delta text carries it) or in
    /// the workspace root path.
    pub const DAEMON_WHAT_IF: &str = "daemon.what-if";
    /// The longest wait of `oxabl mcp` for the daemon's answer to one call, for
    /// [`injected_limit_at`](super::injected_limit_at). The marker is in the
    /// workspace root path.
    pub const MCP_ANSWER_LIMIT: &str = "mcp.answer";
    /// The time between the progress notifications of `oxabl mcp` while a call
    /// waits, for [`injected_limit_at`](super::injected_limit_at). The marker is in
    /// the workspace root path.
    pub const MCP_PROGRESS_INTERVAL: &str = "mcp.progress";
    /// How long a `build` call of `oxabl mcp` waits for a workspace lock that
    /// another build holds, for [`injected_limit_at`](super::injected_limit_at).
    /// The marker is in the workspace root path.
    pub const MCP_LOCK_WAIT: &str = "mcp.lock-wait";
    /// How long a cancelled `build` call of `oxabl mcp` lets its build stop on its
    /// own before the second `SIGINT`, for
    /// [`injected_limit_at`](super::injected_limit_at). The marker is in the
    /// workspace root path.
    pub const MCP_STOP_GRACE: &str = "mcp.stop-grace";
    /// One program of an `oxabl build` refresh after its analysis and before the
    /// check for files that changed under the run, for
    /// [`hold_if_injected_with`](super::hold_if_injected_with). The marker is
    /// in the program's source.
    pub const BUILD_ANALYSED: &str = "build.analysed";
    /// The `--fix` engine while it applies the fixes of one file: a panic
    /// marker, and the fault marker `fix.conflict` and `fix.guard`.
    pub const FIX_APPLY: &str = "fix.apply";
    /// The wait of `--fix` before it reads a file again to write it.
    pub const FIX_WRITE: &str = "fix.write";
    /// The fault of `--fix` that makes two fixes change the same text.
    pub const FIX_CONFLICT: &str = "fix.conflict";
    /// The fault of `--fix` that adds a token to the fixed text.
    pub const FIX_GUARD: &str = "fix.guard";
    /// The file limit of the class listing walk, for
    /// [`injected_bound`](super::injected_bound). The marker is in the entry
    /// path.
    pub const DAEMON_CLASS_LISTING_FILES: &str = "daemon.class-listing-files";
    /// The hold of a class listing walk before it reads the entry, for
    /// [`hold_if_injected`](super::hold_if_injected). The marker is in the
    /// entry path.
    pub const DAEMON_CLASS_LISTING_WALK: &str = "daemon.class-listing-walk";
    /// As [`DAEMON_CLASS_LISTING_WALK`], only for a walk that replaces a list,
    /// so that the first list of an entry comes and the next one is held.
    pub const DAEMON_CLASS_LISTING_REWALK: &str = "daemon.class-listing-rewalk";
}

/// The marker that holds a site for [`HOLD_TIME`], for a test that needs a
/// request to be still running when the next one arrives:
/// `OXABL-TEST-HOLD:<site>` in the source, as with [`TEST_PANIC_MARKER`].
pub const TEST_HOLD_MARKER: &str = "OXABL-TEST-HOLD";

/// The marker that shortens a time limit, for a test that must reach it:
/// `OXABL-TEST-LIMIT@<ms>` in the text the caller passes to [`injected_limit`].
pub const TEST_LIMIT_MARKER: &str = "OXABL-TEST-LIMIT";

/// The marker that lowers a count bound of a site, for a test that must reach
/// it with few items: `OXABL-TEST-BOUND:<site>@<n>` in the text the caller
/// passes to [`injected_bound`].
pub const TEST_BOUND_MARKER: &str = "OXABL-TEST-BOUND";

/// The marker that ends the process with `abort` at a site, as a stack overflow does
/// and no panic guard can stop: `OXABL-TEST-ABORT:<site>` in the source.
pub const TEST_ABORT_MARKER: &str = "OXABL-TEST-ABORT";

/// Where the marker `kind` for `site` ends in `source`, followed by `suffix`: the
/// byte after it. The marker is `<kind>:<site>`, or `<kind>=<site>`, which a path
/// can hold on Windows, where a file name has no `:`. A test that puts a marker in
/// the name of a directory writes the second form.
#[cfg(feature = "test-panics")]
fn marker_end(source: &str, kind: &str, site: &str, suffix: &str) -> Option<usize> {
    [':', '=']
        .into_iter()
        .filter_map(|separator| {
            let marker = format!("{kind}{separator}{site}{suffix}");
            source.find(&marker).map(|at| at + marker.len())
        })
        .min()
}

/// Write 512 KiB of filler and then a line to stderr, and abort the process, when
/// `source` carries this `site`'s [`TEST_ABORT_MARKER`]. The filler fills the pipes
/// on the way to a slow reader, so a copy that is behind loses the last line. A
/// no-op without the test-only `test-panics` feature.
#[inline]
pub fn abort_if_injected(site: &str, source: &str) {
    #[cfg(feature = "test-panics")]
    if marker_end(source, TEST_ABORT_MARKER, site, "").is_some() {
        let filler = format!("{}\n", "-".repeat(1023));
        for _ in 0..512 {
            eprint!("{filler}");
        }
        eprintln!("injected test abort at {site}");
        std::process::abort();
    }

    #[cfg(not(feature = "test-panics"))]
    let _ = (site, source);
}

/// Whether the environment variable `name` is set, in test builds only. A test that
/// starts the real binary sets it to change what the server does at its start,
/// where no source text exists to carry a marker. Always `false` unless the
/// test-only `test-panics` feature is enabled.
#[inline]
pub fn injected_env_flag(name: &str) -> bool {
    #[cfg(feature = "test-panics")]
    return std::env::var_os(name).is_some();

    #[cfg(not(feature = "test-panics"))]
    {
        let _ = name;
        false
    }
}

/// The limit that `source` asks for with [`TEST_LIMIT_MARKER`], in test builds only.
/// Always `None` unless the test-only `test-panics` feature is enabled.
#[inline]
pub fn injected_limit(source: &str) -> Option<std::time::Duration> {
    #[cfg(feature = "test-panics")]
    {
        let at = source.find(&format!("{TEST_LIMIT_MARKER}@"))?;
        let rest = &source[at + TEST_LIMIT_MARKER.len() + 1..];
        let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
        rest[..digits]
            .parse::<u64>()
            .ok()
            .map(std::time::Duration::from_millis)
    }

    #[cfg(not(feature = "test-panics"))]
    {
        let _ = source;
        None
    }
}

/// The limit that `source` asks this `site` for with
/// `OXABL-TEST-LIMIT:<site>@<ms>`, in test builds only: a limit that a test moves
/// without moving [`injected_limit`]'s. Always `None` unless the test-only
/// `test-panics` feature is enabled.
#[inline]
pub fn injected_limit_at(site: &str, source: &str) -> Option<std::time::Duration> {
    #[cfg(feature = "test-panics")]
    {
        let end = marker_end(source, TEST_LIMIT_MARKER, site, "@")?;
        let rest = &source[end..];
        let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
        rest[..digits]
            .parse::<u64>()
            .ok()
            .map(std::time::Duration::from_millis)
    }

    #[cfg(not(feature = "test-panics"))]
    {
        let _ = (site, source);
        None
    }
}

/// The bound that `source` asks this `site` for with [`TEST_BOUND_MARKER`],
/// in test builds only. Always `None` unless the test-only `test-panics`
/// feature is enabled.
#[inline]
pub fn injected_bound(site: &str, source: &str) -> Option<usize> {
    #[cfg(feature = "test-panics")]
    {
        let end = marker_end(source, TEST_BOUND_MARKER, site, "@")?;
        let rest = &source[end..];
        let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
        rest[..digits].parse::<usize>().ok()
    }

    #[cfg(not(feature = "test-panics"))]
    {
        let _ = (site, source);
        None
    }
}

/// Whether the markers act: only with the test-only `test-panics` feature. A
/// caller that must build a string to look for a marker checks this first.
pub const INJECTION_ENABLED: bool = cfg!(feature = "test-panics");

/// How long [`hold_if_injected`] waits.
pub const HOLD_TIME: std::time::Duration = std::time::Duration::from_secs(3);

/// Sleep [`HOLD_TIME`] when `source` carries this `site`'s hold marker, or the
/// milliseconds that follow an `@` after it (`OXABL-TEST-HOLD:<site>@600`). A
/// path between two `|` after the milliseconds ends the hold as soon as a file
/// is there (`OXABL-TEST-HOLD:<site>@60000|/tmp/x|`): a test then makes the
/// order of two threads certain, and the milliseconds are only the bound. A
/// no-op unless the test-only `test-panics` feature is enabled.
#[inline]
pub fn hold_if_injected(site: &str, source: &str) {
    hold_if_injected_with(site, source, || {});
}

/// As [`hold_if_injected`], and runs `started` just before the wait begins, so
/// that a test can act when the hold is sure to be on.
#[inline]
pub fn hold_if_injected_with(site: &str, source: &str, started: impl FnOnce()) {
    #[cfg(feature = "test-panics")]
    if let Some(end) = marker_end(source, TEST_HOLD_MARKER, site, "") {
        let rest = &source[end..];
        let millis = rest.strip_prefix('@').and_then(|rest| {
            let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
            rest[..digits].parse::<u64>().ok()
        });
        started();
        let time = millis.map_or(HOLD_TIME, std::time::Duration::from_millis);
        match release_file(rest) {
            None => std::thread::sleep(time),
            Some(release) => {
                let end = std::time::Instant::now() + time;
                while std::time::Instant::now() < end && !release.exists() {
                    std::thread::sleep(std::time::Duration::from_millis(10));
                }
            }
        }
    }

    #[cfg(not(feature = "test-panics"))]
    let _ = (site, source, started);
}

/// The path between two `|` that follows the milliseconds of a hold marker.
#[cfg(feature = "test-panics")]
fn release_file(rest: &str) -> Option<&std::path::Path> {
    let digits = rest.strip_prefix('@')?;
    let path = digits
        .trim_start_matches(|c: char| c.is_ascii_digit())
        .strip_prefix('|')?;
    let (path, _) = path.split_once('|')?;
    Some(std::path::Path::new(path))
}

/// As [`hold_if_injected_with`], but the wait ends as soon as `interrupted`
/// says so. It polls every 10 ms, so a caller that holds a database snapshot can
/// make `interrupted` unwind when a write waits, as a real analysis does at its
/// checkpoints.
#[inline]
pub fn hold_if_injected_unless(
    site: &str,
    source: &str,
    started: impl FnOnce(),
    interrupted: impl Fn() -> bool,
) {
    #[cfg(feature = "test-panics")]
    if let Some(end) = marker_end(source, TEST_HOLD_MARKER, site, "") {
        let rest = &source[end..];
        let millis = rest.strip_prefix('@').and_then(|rest| {
            let digits = rest.bytes().take_while(u8::is_ascii_digit).count();
            rest[..digits].parse::<u64>().ok()
        });
        started();
        let end =
            std::time::Instant::now() + millis.map_or(HOLD_TIME, std::time::Duration::from_millis);
        while std::time::Instant::now() < end && !interrupted() {
            std::thread::sleep(std::time::Duration::from_millis(10));
        }
    }

    #[cfg(not(feature = "test-panics"))]
    let _ = (site, source, started, interrupted);
}

/// The marker that asks a site to report the work it did, for a test that
/// counts it: `OXABL-TEST-COUNT:<site>` in the source, as with
/// [`TEST_PANIC_MARKER`].
pub const TEST_COUNT_MARKER: &str = "OXABL-TEST-COUNT";

/// Whether `source` asks this `site` to report its work with
/// [`TEST_COUNT_MARKER`]. Always `false` unless the test-only `test-panics`
/// feature is enabled.
#[inline]
pub fn count_requested(site: &str, source: &str) -> bool {
    #[cfg(feature = "test-panics")]
    return marker_end(source, TEST_COUNT_MARKER, site, "").is_some();

    #[cfg(not(feature = "test-panics"))]
    {
        let _ = (site, source);
        false
    }
}

/// The marker that makes a site do a wrong thing on purpose, for a test that
/// shows a safeguard catches it: `OXABL-TEST-FAULT:<site>` in the source, as
/// with [`TEST_PANIC_MARKER`].
pub const TEST_FAULT_MARKER: &str = "OXABL-TEST-FAULT";

/// Whether `source` asks this `site` to fault with [`TEST_FAULT_MARKER`].
/// Always `false` unless the test-only `test-panics` feature is enabled.
#[inline]
pub fn fault_injected(site: &str, source: &str) -> bool {
    #[cfg(feature = "test-panics")]
    return marker_end(source, TEST_FAULT_MARKER, site, "").is_some();

    #[cfg(not(feature = "test-panics"))]
    {
        let _ = (site, source);
        false
    }
}

/// Panic when `source` carries this `site`'s injection marker.
///
/// A no-op unless `oxabl_common`'s test-only `test-panics` feature is enabled,
/// which only a dev-dependency does — so the marker is inert in any real build.
/// See [`TEST_PANIC_MARKER`].
#[inline]
pub fn panic_if_injected(site: &str, source: &str) {
    #[cfg(feature = "test-panics")]
    if marker_end(source, TEST_PANIC_MARKER, site, "").is_some() {
        panic!("injected test panic at {site}");
    }

    #[cfg(not(feature = "test-panics"))]
    let _ = (site, source);
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Silence the default panic hook's stderr backtrace for the duration of a
    /// deliberately-panicking test, so a green run does not look like a crash.
    fn quietly<T>(f: impl FnOnce() -> T) -> T {
        let previous = std::panic::take_hook();
        std::panic::set_hook(Box::new(|_| {}));
        let out = f();
        std::panic::set_hook(previous);
        out
    }

    #[test]
    fn passes_through_the_closures_value_when_nothing_panics() {
        assert_eq!(catch_panic(|| 7 + 1), Ok(8));
        assert_eq!(catch_panic(|| String::from("ok")).unwrap(), "ok");
    }

    #[test]
    fn catches_a_panic_and_keeps_its_message() {
        let err = quietly(|| catch_panic(|| panic!("boom")).unwrap_err());
        assert_eq!(err.message(), "boom");
        assert!(
            err.to_string().contains("boom"),
            "Display must carry the message, got {err}"
        );
    }

    #[test]
    fn catches_a_formatted_panic_message() {
        let err = quietly(|| catch_panic(|| panic!("boom {}", 42)).unwrap_err());
        assert_eq!(err.message(), "boom 42");
    }

    // A payload the guard cannot describe travels through it intact, rather than
    // being reported as a contained `Err`. This is the mechanism a cancelled
    // recompute relies on to reach the layer that can tell it apart from a bug —
    // proven here with a plain type, so this crate needs no such substrate.
    #[test]
    fn a_non_string_payload_is_re_raised_rather_than_contained() {
        struct NotAString(u32);

        let escaped = quietly(|| {
            std::panic::catch_unwind(|| catch_panic(|| std::panic::panic_any(NotAString(7))))
        });

        let payload = escaped.expect_err("the guard must not contain a payload it cannot describe");
        assert_eq!(
            payload
                .downcast_ref::<NotAString>()
                .expect("the original payload arrives intact")
                .0,
            7,
        );
    }

    #[test]
    fn is_std_error() {
        fn assert_error<E: std::error::Error>(_: &E) {}
        assert_error(&InternalPanic::new("x"));
    }

    /// A marker in the name of a directory uses `=` in place of `:`, because a
    /// Windows file name has no colon. Both spellings act, for every kind.
    #[cfg(feature = "test-panics")]
    #[test]
    fn a_marker_may_use_an_equals_sign_where_a_path_cannot_hold_a_colon() {
        for separator in [':', '='] {
            let path = |kind: &str, tail: &str| format!("ws-{kind}{separator}the.site{tail}");

            assert!(count_requested("the.site", &path("OXABL-TEST-COUNT", "")));
            assert!(fault_injected("the.site", &path("OXABL-TEST-FAULT", "")));
            assert_eq!(
                injected_limit_at("the.site", &path("OXABL-TEST-LIMIT", "@250")),
                Some(std::time::Duration::from_millis(250)),
                "{separator}"
            );
            assert_eq!(
                injected_bound("the.site", &path("OXABL-TEST-BOUND", "@3")),
                Some(3),
                "{separator}"
            );
            let mut held = false;
            hold_if_injected_with("the.site", &path("OXABL-TEST-HOLD", "@40"), || held = true);
            assert!(held, "{separator}");
            let panicked = quietly(|| {
                catch_panic(|| panic_if_injected("the.site", &path("OXABL-TEST-PANIC", "")))
            });
            assert!(panicked.is_err(), "{separator}");
        }
        // Another site, or another spelling of the separator, acts on nothing.
        assert!(!count_requested("the.site", "OXABL-TEST-COUNT-the.site"));
        assert!(!count_requested("other.site", "OXABL-TEST-COUNT=the.site"));
        assert_eq!(
            injected_limit_at("the.site", "OXABL-TEST-LIMIT=the.site-250"),
            None
        );
    }
}
