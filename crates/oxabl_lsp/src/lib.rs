//! `oxabl lsp` — a stdio LSP server that surfaces oxabl's parse + lint +
//! loud-preprocessor diagnostics live in an editor (Track A).
//!
//! v1 is a diagnostics, formatting and outline server: it completes the LSP handshake,
//! syncs open buffers incrementally, pushes `publishDiagnostics`, and answers
//! `textDocument/formatting`, `textDocument/rangeFormatting`, `textDocument/codeAction` (the source actions that fix keyword case and expand abbreviations; see `docs/design/code-actions.md`), `textDocument/documentSymbol` (with the declarations of include files;
//! see `docs/design/document-outline.md`), `textDocument/foldingRange`,
//! `textDocument/selectionRange`, `workspace/symbol`,
//! `textDocument/definition`, `textDocument/hover`, `textDocument/documentHighlight` and
//! `textDocument/documentLink` (see `docs/design/navigation.md`), `textDocument/semanticTokens`
//! (see `docs/design/semantic-tokens.md`), and `textDocument/references` and the call
//! hierarchy (see `docs/design/references.md`), and the reference-count code lenses
//! (`docs/design/reference-lenses.md`). Strict database rules can also enable effect code lenses and
//! database inlay hints (`docs/design/inlay-hints.md`). An open include can be analysed in a
//! root that expands it (`oxabl/includerContexts`, `oxabl/selectIncluderContext`), and
//! `oxabl/expandedUnit` shows the source parsed for a file after preprocessing; see
//! `docs/design/include-context.md`. `oxabl/tools` and `oxabl/tool` serve an editor's language model tools
//! from the daemon's tools (`docs/design/vscode-extension.md`). `oxabl/schema` and `oxabl/schemaTable`
//! answer the configured `.df` files as a tree for a schema browser; see
//! `docs/design/schema-browser.md`. With each diagnostics publish the server sends
//! `textDocument/inactiveRegions`, the `&IF` branches that are not compiled, to a
//! client that asks for them (`docs/design/inactive-regions.md`).
//!
//! **This crate orchestrates nothing.** Both the analysis and the formatting are
//! [`oxabl_pipeline`]'s, and the salsa substrate that memoizes them is
//! [`oxabl_daemon`]'s — the session core, where the four supersession disciplines
//! live so no client owns a second copy of them. What is left here is genuinely
//! server plumbing: *when* to run, *which* buffers to invalidate, and how to render
//! a byte span as a `Range` under the negotiated encoding.
//!
//! Threading discipline: input mutations run on the main loop; each diagnostics
//! computation (debounced after an edit, at once after an open) runs on a cloned
//! salsa snapshot on a worker thread, and stops at its next checkpoint when a
//! write is waiting (`WorkspaceIndex::checkpoint`). See
//! `oxabl_daemon::db` and [`debounce`].

// The daemon's stderr can be a file on a full disk, where `eprintln!` panics.
#![cfg_attr(not(test), deny(clippy::print_stderr))]

mod call_fill;
pub mod capabilities;
mod code_action;
mod code_lens;
mod compile_view;
mod completion;
pub mod debounce;
mod df_document;
mod df_jobs;
mod df_lens;
mod df_references;
pub mod diagnostics;
mod doc_entry;
pub mod document;
mod document_symbol;
mod editor_syntax;
mod expanded_unit;
pub mod formatting;
mod hierarchy;
mod inactive_regions;
mod includer_context;
mod inlay_hint;
mod listing_gate;
mod navigation;
mod outline_includes;
pub mod position;
mod quick_fix;
mod range_formatting;
mod read_only;
mod refactor;
mod reference_lens;
mod references;
mod rename;
mod schema;
mod semantic_tokens;
mod signature_help;
mod tools;
mod transaction_blocks;
pub mod uri;
mod usage;
mod watch_scope;
mod what_if;
mod work_progress;
mod workspace_symbol;

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

use anyhow::{Context, Result};
use lsp_server::{
    Connection, ErrorCode, Message, Notification, Request, RequestId, Response, ResponseError,
};
use lsp_types::notification::{
    DidChangeTextDocument, DidChangeWatchedFiles, DidCloseTextDocument, DidOpenTextDocument,
    DidSaveTextDocument, Notification as _, PublishDiagnostics,
};
use lsp_types::request::{
    CallHierarchyIncomingCalls, CallHierarchyOutgoingCalls, CallHierarchyPrepare,
    CodeActionRequest, Completion, DocumentHighlightRequest, DocumentLinkRequest,
    DocumentSymbolRequest, FoldingRangeRequest, Formatting, GotoDefinition, GotoImplementation,
    HoverRequest, InlayHintRequest, PrepareRenameRequest, RangeFormatting, References, Rename,
    Request as _, ResolveCompletionItem, SelectionRangeRequest, SemanticTokensFullDeltaRequest,
    SemanticTokensFullRequest, SemanticTokensRangeRequest, SignatureHelpRequest,
    TypeHierarchyPrepare, TypeHierarchySubtypes, TypeHierarchySupertypes, WorkspaceSymbolRequest,
};
use lsp_types::{
    DidChangeTextDocumentParams, DidChangeWatchedFilesParams, DidCloseTextDocumentParams,
    DidOpenTextDocumentParams, DidSaveTextDocumentParams, DocumentFormattingParams,
    DocumentSymbolParams, FoldingRangeParams, InitializeParams, InitializeResult,
    PositionEncodingKind, PublishDiagnosticsParams, SelectionRangeParams, ServerInfo, TextEdit,
    Uri,
};
use oxabl_pipeline::{ConfigOverrides, ConfigWarning, FormatPipeline, PipelineConfig};
use oxabl_workspace::FeaturesConfig;

use crate::capabilities::{negotiate_position_encoding, server_capabilities};
// The salsa substrate and the supersession disciplines live in `oxabl_daemon`
// now. This crate supplies the LSP framing and rendering around them; it does not
// own a second copy of either.
use crate::diagnostics::to_lsp_diagnostics;
use crate::document::DocumentStore;
pub(crate) use crate::uri::{path_to_uri, uri_to_path};
use oxabl_daemon::{CompletedWork, Disposition, SessionHost, analyze_guarded, dispose};

/// Entry point invoked by the `oxabl lsp` subcommand. Owns the stdio
/// connection, runs the handshake and main loop, and joins the I/O threads.
///
/// Returns `Err` when the client sent `exit` without a prior `shutdown` (the
/// LSP-mandated non-zero exit), so the binary can map it to a failing
/// [`ExitCode`](std::process::ExitCode).
pub fn run() -> Result<()> {
    let (connection, io_threads) =
        oxabl_daemon::transport::stdio().context("starting the LSP I/O threads")?;
    let result = proxy_to_daemon(&connection);
    drop(connection);
    // The stdio reader can be blocked in the editor's still-open input pipe. On
    // a daemon failure there will never be another useful frame, so return and
    // let process exit close it instead of waiting forever to join it.
    result?;
    io_threads.join();
    Ok(())
}

fn proxy_to_daemon(connection: &Connection) -> Result<()> {
    let first = connection
        .receiver
        .recv()
        .context("waiting for LSP initialize")?;
    let Message::Request(initialize) = &first else {
        anyhow::bail!("the first LSP frame was not an initialize request");
    };
    if initialize.method != "initialize" {
        anyhow::bail!(
            "the first LSP request was `{}`, not `initialize`",
            initialize.method
        );
    }
    let init: InitializeParams = serde_json::from_value(initialize.params.clone())
        .context("deserializing InitializeParams")?;
    let workspace_root = declared_workspace_root(&init)
        .or_else(|| std::env::current_dir().ok())
        .context("finding a workspace root for the daemon")?;
    // A daemon that exits idle refuses a client that reaches it after it decided: the
    // connect fails, or the connection closes before the daemon answers. Either means
    // "no daemon here", so the client looks again and starts one.
    const ATTEMPTS: u32 = 3;
    let mut attempt = 1;
    let mut notices = Vec::new();
    // One limit for every attempt below, so the wait for a daemon never exceeds it.
    let mut progress = StartProgress::new(connection, &init, start_limit(&workspace_root));
    let initialize_limit = initialize_limit(&workspace_root);
    let ((daemon, daemon_threads, answer), served) = loop {
        let registration = match find_or_start_daemon(&workspace_root, &mut notices, &mut progress)
        {
            Ok(registration) => registration,
            Err(error) => {
                if error.downcast_ref::<NewerBuild>().is_some() {
                    let id = initialize.id.clone();
                    return answer_newer_build(connection, id, &init, &error).and(Err(error));
                }
                // The editor shows a server that fails to start only as a crash, so a
                // daemon of another version this client cannot replace is named in the
                // editor itself. The binary prints the error on stderr.
                if error.downcast_ref::<VersionMismatch>().is_some() {
                    notify_editor(
                        connection,
                        lsp_types::MessageType::WARNING,
                        &error.to_string(),
                    );
                }
                return Err(error);
            }
        };
        for notice in notices.drain(..) {
            oxabl_daemon::stderr::log(&format!("oxabl lsp: {notice}"));
            let _ = connection
                .sender
                .send(Message::Notification(Notification::new(
                    "window/logMessage".to_string(),
                    lsp_types::LogMessageParams {
                        typ: lsp_types::MessageType::INFO,
                        message: notice,
                    },
                )));
        }
        match initialize_daemon(&registration, &first, initialize_limit) {
            Ok(joined) => break (joined, registration),
            // A daemon that did not answer in time is hung, not exiting: asking
            // again would wait the limit again.
            Err(InitializeFailure::Silent(message)) => anyhow::bail!(message),
            Err(InitializeFailure::Refused(refusal)) if attempt < ATTEMPTS => {
                // A daemon that refused this client and stays is not exiting: asking it
                // again gets the same answer.
                if !wait_for_departure(&workspace_root, registration.pid) {
                    anyhow::bail!(
                        "{refusal}, and it still serves the root, so it is not exiting. \
                         Its stderr may say why; stop it with `{}`",
                        stop_command(registration.pid, false)
                    );
                }
                oxabl_daemon::stderr::log(&format!(
                    "oxabl lsp: {refusal} (attempt {attempt} of {ATTEMPTS}); looking for the \
                     daemon again"
                ));
                attempt += 1;
            }
            Err(InitializeFailure::Refused(refusal)) => {
                anyhow::bail!("{refusal} (attempt {attempt} of {ATTEMPTS})")
            }
        }
    };
    drop(progress);
    let served = Served {
        // Named now, while the root is there to name it.
        log: oxabl_daemon::registry::log_path_for(Path::new(&served.workspace_root)).ok(),
        root: PathBuf::from(served.workspace_root),
        pid: served.pid,
    };
    let over_limit = daemon_threads.over_limit();
    let outcome = editor_send(connection, answer)
        .and_then(|()| proxy_messages(connection, daemon, served, over_limit));
    daemon_threads.shutdown();
    outcome
}

/// Answer `initialize` with the error of a newer build, marked so that an editor can
/// tell it from a crash. An editor that does not say it shows the error gets a message
/// too.
fn answer_newer_build(
    connection: &Connection,
    id: RequestId,
    init: &InitializeParams,
    error: &anyhow::Error,
) -> Result<()> {
    let shows = init
        .initialization_options
        .as_ref()
        .is_some_and(|options| options["showsNewerBuild"] == true);
    if !shows {
        notify_editor(
            connection,
            lsp_types::MessageType::WARNING,
            &error.to_string(),
        );
    }
    let answer = Response {
        id,
        result: None,
        error: Some(ResponseError {
            code: ErrorCode::RequestFailed as i32,
            message: format!("oxabl: {error}"),
            data: Some(serde_json::json!({"oxablReason": "newerBuild"})),
        }),
    };
    editor_send(connection, Message::Response(answer))?;
    // The writer takes this only once the answer is out, and the process may exit next.
    let logged = Notification::new(
        "window/logMessage".to_string(),
        lsp_types::LogMessageParams {
            typ: lsp_types::MessageType::WARNING,
            message: format!("oxabl lsp: {error}"),
        },
    );
    editor_send(connection, Message::Notification(logged))
}

/// Why a daemon did not take this client at `initialize`.
enum InitializeFailure {
    /// It refused: the connect failed or the connection closed before an answer. A
    /// daemon that is exiting does this, so the client may look again.
    Refused(String),
    /// It kept the connection and did not answer in time. It is not retried.
    Silent(String),
}

/// Connect to the daemon a registration names, forward the editor's `initialize` and
/// wait for the daemon's first frame, for `limit` at most. An error means the daemon
/// did not take this client.
fn initialize_daemon(
    registration: &oxabl_daemon_protocol::Registration,
    initialize: &Message,
    limit: std::time::Duration,
) -> std::result::Result<
    (Connection, oxabl_daemon::listener::ClientThreads, Message),
    InitializeFailure,
> {
    use crossbeam_channel::RecvTimeoutError;

    let endpoint = oxabl_daemon::ipc::Endpoint::from_path(Path::new(&registration.socket_path));
    let stream = oxabl_daemon::ipc::Stream::connect(&endpoint).map_err(|error| {
        InitializeFailure::Refused(format!(
            "could not connect to the oxabl daemon (pid {}) at {}: {error}",
            registration.pid, registration.socket_path
        ))
    })?;
    let (daemon, daemon_threads) = oxabl_daemon::forwarding_connection_over(stream);
    let answer = match daemon.sender.send(initialize.clone()) {
        Ok(()) => daemon.receiver.recv_timeout(limit),
        Err(_) => Err(RecvTimeoutError::Disconnected),
    };
    match answer {
        Ok(answer) => Ok((daemon, daemon_threads, answer)),
        Err(error) => {
            // Closing both socket directions ends the framing threads, so nothing of
            // this attempt stays behind.
            drop(daemon);
            daemon_threads.shutdown();
            Err(match error {
                RecvTimeoutError::Disconnected => InitializeFailure::Refused(format!(
                    "the oxabl daemon (pid {}) closed the connection before it answered \
                     `initialize`",
                    registration.pid
                )),
                RecvTimeoutError::Timeout => InitializeFailure::Silent(format!(
                    "the oxabl daemon (pid {}) did not answer `initialize` within {} s. \
                     It accepted the connection and is left running; stop it with `{}`",
                    registration.pid,
                    limit.as_secs(),
                    stop_command(registration.pid, false)
                )),
            })
        }
    }
}

/// Wait, for two seconds at most, until the daemon `pid` no longer serves `root`: a
/// daemon that refused a client because it is exiting is still found until its
/// registration is gone. Returns whether it went.
fn wait_for_departure(root: &Path, pid: u32) -> bool {
    use std::time::{Duration, Instant};
    let deadline = Instant::now() + Duration::from_secs(2);
    while Instant::now() < deadline {
        match oxabl_daemon::discover(root) {
            oxabl_daemon::Discovery::Live(registration)
            | oxabl_daemon::Discovery::VersionMismatch(registration)
                if registration.pid == pid => {}
            _ => return true,
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    false
}

/// Forward one frame from the daemon to the editor.
fn editor_send(editor: &Connection, message: Message) -> Result<()> {
    editor
        .sender
        .send(with_null_result(message))
        .context("the editor connection closed")
}

/// Show `message` in the editor and wait until it is written.
///
/// The stdio writer takes the next frame only after it has written the one before, so
/// the second frame, a copy in the editor's log, returns once the warning is out. The
/// process may exit right after this.
fn notify_editor(connection: &Connection, typ: lsp_types::MessageType, message: &str) {
    let show = Notification::new(
        "window/showMessage".to_string(),
        lsp_types::ShowMessageParams {
            typ,
            message: format!("oxabl: {message}"),
        },
    );
    let log = Notification::new(
        "window/logMessage".to_string(),
        lsp_types::LogMessageParams {
            typ,
            message: format!("oxabl lsp: {message}"),
        },
    );
    let _ = connection.sender.send(Message::Notification(show));
    let _ = connection.sender.send(Message::Notification(log));
}

/// A daemon of another version serves the root and this client could not replace it.
#[derive(Debug)]
struct VersionMismatch(String);

/// A newer build keeps the root: this client is the one to go.
#[derive(Debug)]
struct NewerBuild(String);

impl std::fmt::Display for NewerBuild {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for NewerBuild {}

/// The daemon of `root` that this client will not replace because it is newer.
fn newer_daemon(registration: &oxabl_daemon_protocol::Registration, root: &Path) -> anyhow::Error {
    anyhow::Error::new(NewerBuild(format!(
        "{}. That daemon is not older than this client: reload the window (or update this \
         oxabl). To use this version on purpose, stop it with `{}`; the next oxabl command \
         then starts a daemon of this version",
        mismatch_message(registration, root),
        stop_command(registration.pid, false)
    )))
}

/// Whether the daemon a registration names is of a build strictly newer than this one.
fn newer_than_this_build(registration: &oxabl_daemon_protocol::Registration) -> bool {
    !older_than_this_build(registration)
        && oxabl_daemon::marker::order(
            &registration.daemon_version,
            registration.contract_version,
            registration.build_modified_ms,
        ) == std::cmp::Ordering::Greater
}

/// The error that says to reload, when a newer build claims `root` or serves it.
fn newer_build(root: &Path) -> Option<anyhow::Error> {
    if let Err(claimed) = refuse_if_claimed(root) {
        return Some(claimed);
    }
    match oxabl_daemon::discover(root) {
        oxabl_daemon::Discovery::VersionMismatch(registration)
            if newer_than_this_build(&registration) =>
        {
            Some(newer_daemon(&registration, root))
        }
        _ => None,
    }
}

/// Fail when a newer build has claimed `root`.
fn refuse_if_claimed(root: &Path) -> Result<()> {
    let Some(marker) = oxabl_daemon::marker::newer_claim(root) else {
        return Ok(());
    };
    let ours = oxabl_daemon::build_identity();
    Err(anyhow::Error::new(NewerBuild(format!(
        "a newer oxabl, {}{}, takes over the daemon for {}, and this client is {}{}: reload \
         the window (or update this oxabl)",
        marker.daemon_version,
        build_suffix(&marker.build),
        root.display(),
        oxabl_daemon::build_version(),
        build_suffix(&ours.id),
    ))))
}

impl std::fmt::Display for VersionMismatch {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for VersionMismatch {}

fn mismatch(message: String) -> anyhow::Error {
    anyhow::Error::new(VersionMismatch(message))
}

/// Find the daemon serving `root`, starting one if discovery says there is none.
///
/// One loop, not a check followed by a loop, because discovery has four answers and
/// only one of them may start a daemon:
///
/// * `Absent` — nothing is registered. Start a daemon and keep polling. Start another
///   only when the one started lost the start lock
///   ([`oxabl_daemon::listener::EXIT_START_LOCK_HELD`]): another process, such as a
///   daemon that another client started or one that is still exiting, holds it. Any
///   other exit repeats on every start, so it is reported at once.
/// * `Undecided` — the registration could not be read, or the socket could not be
///   probed. Neither starting a daemon nor connecting is defensible on that answer, so
///   the loop waits. The reason is kept, because a client that runs out of attempts
///   over a refused directory must say *that* and not "timed out".
/// * `VersionMismatch` — a daemon of another build serves the root. An older one,
///   typically one that outlived an upgrade, is stopped (`SIGTERM`, then `SIGKILL`
///   after [`STOP_GRACE`]) and the loop starts a daemon of this build once it is
///   gone. A newer one is an error: replacing it would let two builds that both stay
///   in use stop each other's daemon on every restart of their editors. A second older
///   daemon is stopped too, up to [`MAX_TAKEOVERS`] of them: a client of a released
///   build can start one before this client starts its own. Before it stops a daemon,
///   the loop claims the root ([`oxabl_daemon::marker`]), and it starts and stops
///   nothing when a newer build holds that claim.
/// * `Live` — decided; return it.
///
/// How long it waits: a start on a loaded machine can take many seconds, so no fixed
/// time is right for it. While the daemon this client started runs, the loop waits.
/// A daemon that lost the start lock exits and is started again, so the loop also
/// waits for the process that holds the lock. Without such a daemon it stops
/// [`START_QUIET`] after the last poll that showed one. At `progress.deadline` it stops
/// in every case: the deadline is the same for every call of one start.
fn find_or_start_daemon(
    root: &Path,
    notices: &mut Vec<String>,
    progress: &mut StartProgress<'_>,
) -> Result<oxabl_daemon_protocol::Registration> {
    use std::time::{Duration, Instant};

    const INTERVAL: Duration = Duration::from_millis(20);
    // A daemon that lost the start lock is started again after this interval, which
    // doubles after each such start up to `RESTART_MAX`.
    const RESTART_FIRST: Duration = Duration::from_millis(250);
    const RESTART_MAX: Duration = Duration::from_secs(1);

    #[cfg(unix)]
    oxabl_daemon::registry::check_socket_location(root)?;
    let limit = progress.deadline;
    let mut quiet_until = Instant::now() + START_QUIET;
    let mut restart_interval = RESTART_FIRST;

    let mut started = false;
    let mut starts = 0;
    let mut child: Option<std::process::Child> = None;
    let mut last_start: Option<Instant> = None;
    let mut child_exit: Option<std::process::ExitStatus> = None;
    let mut stopping: Option<StaleDaemon> = None;
    let mut takeovers = 0;
    // A daemon of another build too busy to be named on its socket: that can clear,
    // so the loop keeps polling and reports it only at the deadline.
    let mut busy: Option<String> = None;
    let mut refusal: Option<String> = None;
    // A shared limit that an earlier attempt has used up leaves no time to start a daemon.
    if Instant::now() >= limit {
        anyhow::bail!(
            "the oxabl daemon did not become ready in time: the limit of {} s ended before \
             this client could look for it again",
            progress.limit.as_secs()
        );
    }
    loop {
        let mut absent = false;
        match oxabl_daemon::discover(root) {
            oxabl_daemon::Discovery::Live(registration) => return Ok(registration),
            oxabl_daemon::Discovery::VersionMismatch(registration) => match &mut stopping {
                // The daemon this client stopped, not gone yet.
                Some(stale) if stale.registration.pid == registration.pid => {
                    if !stale.killed && stale.since.elapsed() >= STOP_GRACE {
                        stop(&registration, root, true)?;
                        stale.killed = true;
                    }
                }
                // A daemon that this client does not stop: a newer one, one that the
                // order cannot tell from this build, or one too many.
                stale if !older_than_this_build(&registration) => {
                    return Err(if newer_than_this_build(&registration) {
                        newer_daemon(&registration, root)
                    } else if stale.is_some() || started {
                        mismatch(keeps_starting(&registration, root))
                    } else {
                        mismatch(format!(
                            "{}. That daemon is not older than this client: update this \
                             oxabl, or stop it with `{}`. The next oxabl command then starts \
                             a daemon of this version",
                            mismatch_message(&registration, root),
                            stop_command(registration.pid, false)
                        ))
                    });
                }
                _ if takeovers == MAX_TAKEOVERS => {
                    return Err(mismatch(keeps_starting(&registration, root)));
                }
                _ => {
                    refuse_if_claimed(root)?;
                    // Before the signal, so that no client of the old daemon sees it
                    // end without the marker. A marker that cannot be written leaves
                    // the take-over to the order in which the locks are taken.
                    if let Err(error) = oxabl_daemon::marker::claim(root) {
                        notices.push(format!("cannot claim the root for this build: {error}"));
                    }
                    // Described before the signal: a daemon that has exited no longer
                    // shows that its executable was replaced.
                    let described = mismatch_message(&registration, root);
                    oxabl_common::hold_if_injected(
                        oxabl_common::panic_sites::LSP_STOP,
                        &root.to_string_lossy(),
                    );
                    match oxabl_daemon::stop_daemon(&registration, false) {
                        Ok(()) => {
                            notices.push(format!(
                                "{described}. Stopped it; a daemon of this version serves the \
                             root, and its other clients reconnect"
                            ));
                            takeovers += 1;
                            busy = None;
                            stopping = Some(StaleDaemon {
                                registration,
                                since: Instant::now(),
                                killed: false,
                            });
                            // Start this build's daemon as soon as the old one is gone.
                            last_start = None;
                            restart_interval = RESTART_FIRST;
                            // The old daemon's exit is not this client's start: both get
                            // time.
                            quiet_until = Instant::now() + STOP_GRACE + START_QUIET;
                        }
                        Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {
                            busy = Some(not_stopped(&registration, root, &error));
                        }
                        // Another client stopped it since it was discovered, and its
                        // replacement listens: look again.
                        Err(_) if oxabl_daemon::process_has_ended(registration.pid) => {
                            quiet_until = Instant::now() + START_QUIET;
                        }
                        Err(error) => {
                            return Err(mismatch(not_stopped(&registration, root, &error)));
                        }
                    }
                }
            },
            // Keep the latest reason rather than the first: a cause that has cleared
            // should not be the one reported, and one that has not will be read again
            // on the next pass.
            oxabl_daemon::Discovery::Undecided(reason) => refusal = Some(reason),
            oxabl_daemon::Discovery::Absent => absent = true,
        }
        // Whatever discovery said: a daemon that exited for a reason other than the
        // start lock fails the same way on every start, so it is reported at once.
        if let Some(status) = child.as_mut().and_then(|child| child.try_wait().ok()?) {
            if !lost_start_lock(status) {
                return Err(exited_before_serving(root, status, refusal.as_deref()));
            }
            // A live process holds the start lock: the kernel releases it when the
            // holder exits.
            child_exit = Some(status);
            child = None;
        }
        if absent && child.is_none() && last_start.is_none_or(|at| at.elapsed() >= restart_interval)
        {
            // A restart does not repeat the first start's refusal of the start lock.
            if started {
                restart_interval = (restart_interval * 2).min(RESTART_MAX);
            }
            refuse_if_claimed(root)?;
            if stopping.is_some() {
                oxabl_common::hold_if_injected_unless(
                    oxabl_common::panic_sites::LSP_TAKEOVER,
                    &root.to_string_lossy(),
                    || {},
                    || takeover_hold_ended(root),
                );
            }
            // After a take-over a client of the older build can start its daemon again. A
            // daemon that has the root is stopped first: one started beside it would only
            // race it for the start lock.
            if stopping.is_some()
                && !matches!(
                    oxabl_daemon::discover(root),
                    oxabl_daemon::Discovery::Absent
                )
            {
                quiet_until = Instant::now() + START_QUIET;
            } else {
                child = Some(spawn_daemon(root, started, progress.client)?);
                started = true;
                starts += 1;
                last_start = Some(Instant::now());
            }
        }
        let running = child
            .as_mut()
            .is_some_and(|child| matches!(child.try_wait(), Ok(None)));
        if running {
            quiet_until = Instant::now() + START_QUIET;
        }
        progress.waiting(root);
        // Nothing changes between the last poll and the give-up, so it is not waited
        // for.
        let now = Instant::now();
        if now >= quiet_until || now >= limit {
            if oxabl_common::INJECTION_ENABLED {
                oxabl_daemon::stderr::log(WAIT_RAN_OUT_LOG);
            }
            break;
        }
        std::thread::sleep(INTERVAL);
    }

    // The timeout is the symptom; the refusal, or a daemon that would not stop, is the
    // cause, and a message that reports only the symptom sends its reader looking for
    // a slow machine when the answer is a directory mode.
    if let Some(stale) = stopping.filter(|_| !started) {
        return Err(mismatch(format!(
            "{}, and it did not stop. Stop it with `{}`",
            mismatch_message(&stale.registration, root),
            stop_command(stale.registration.pid, true)
        )));
    }
    if let Some(busy) = busy {
        return Err(mismatch(busy));
    }
    if let Some(child) = child.as_mut() {
        match child.try_wait() {
            Ok(Some(status)) if !lost_start_lock(status) => {
                return Err(exited_before_serving(root, status, refusal.as_deref()));
            }
            Ok(Some(status)) => child_exit = Some(status),
            Ok(None) => {
                let probe = refusal
                    .as_ref()
                    .map(|reason| format!(" The last look for it said: {reason}."))
                    .unwrap_or_default();
                anyhow::bail!(
                    "the oxabl daemon did not become ready in time: the daemon this client \
                     started for {} (pid {}) still runs after {} s and does not serve the \
                     root.{probe} It is left running, and the next start finds it when it is \
                     ready; stop it with `{}`. What it wrote is above",
                    root.display(),
                    child.id(),
                    progress.limit.as_secs(),
                    stop_command(child.id(), false)
                )
            }
            Err(_) => {}
        }
    }
    match (refusal, child_exit) {
        (Some(reason), _) => {
            anyhow::bail!("the oxabl daemon did not become ready in time: {reason}")
        }
        (None, Some(status)) => anyhow::bail!(
            "the oxabl daemon did not become ready in time: every daemon this \
             client started found the start lock held (starts: {starts}, last: {status})"
        ),
        (None, None) => anyhow::bail!("the oxabl daemon did not become ready in time"),
    }
}

/// Start `oxabl daemon` for `root`.
///
/// Every daemon writes to the editor's log, never to a pipe of this process, because it
/// may outlive this process.
///
/// On Windows the daemon also leaves this process: it has no console window, a Ctrl+C in
/// this console does not reach it, and it leaves the job of this process (an editor ends
/// the job of an extension host when it closes), so it can serve the next client. A job
/// that forbids this makes the spawn fail with `ERROR_ACCESS_DENIED`, and the daemon is
/// then started again in the job, where it may end with it: a daemon that ends with its
/// editor is a smaller defect than no daemon. Its working directory is the registration
/// directory, so that it never holds the root of the user's project, which Windows would
/// refuse to rename or delete.
fn spawn_daemon(root: &Path, quiet_if_locked: bool, client: &str) -> Result<std::process::Child> {
    let executable = std::env::current_exe().context("locating the oxabl executable")?;
    let mut command = Command::new(executable);
    command
        .arg("daemon")
        .arg(root)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::inherit());
    if quiet_if_locked {
        command.arg("--quiet-if-locked");
    }
    detach(&mut command, client).context("starting the oxabl daemon")
}

#[cfg(unix)]
fn detach(command: &mut Command, _client: &str) -> std::io::Result<std::process::Child> {
    command.spawn()
}

#[cfg(windows)]
fn detach(command: &mut Command, client: &str) -> std::io::Result<std::process::Child> {
    use std::os::windows::process::CommandExt;

    const CREATE_NEW_PROCESS_GROUP: u32 = 0x0000_0200;
    const CREATE_NO_WINDOW: u32 = 0x0800_0000;
    const CREATE_BREAKAWAY_FROM_JOB: u32 = 0x0100_0000;

    command.current_dir(oxabl_daemon::registry::ensure_registration_dir()?);
    let (child, broke_away) = spawn_with_breakaway(|breakaway| {
        let breakaway = if breakaway {
            CREATE_BREAKAWAY_FROM_JOB
        } else {
            0
        };
        command
            .creation_flags(CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP | breakaway)
            .spawn()
    })?;
    if !broke_away {
        oxabl_daemon::stderr::log(&format!(
            "{client}: the job that this process runs in does not let a process leave it, so \
             the oxabl daemon may end when that job ends"
        ));
    }
    Ok(child)
}

/// `ERROR_ACCESS_DENIED`: what `CreateProcess` gives for `CREATE_BREAKAWAY_FROM_JOB` when
/// the job does not allow it.
#[cfg(any(windows, test))]
const ERROR_ACCESS_DENIED: i32 = 5;

/// Call `spawn(true)`, which asks to leave the job, and when the system refuses with
/// `ERROR_ACCESS_DENIED` call `spawn(false)` once. The flag says which one made the
/// process. Any other error is the answer as it is: a missing executable does not
/// change with a flag.
#[cfg(any(windows, test))]
fn spawn_with_breakaway<T>(
    mut spawn: impl FnMut(bool) -> std::io::Result<T>,
) -> std::io::Result<(T, bool)> {
    match spawn(true) {
        Ok(process) => Ok((process, true)),
        Err(error) if error.raw_os_error() == Some(ERROR_ACCESS_DENIED) => {
            spawn(false).map(|process| (process, false))
        }
        Err(error) => Err(error),
    }
}

/// Find the daemon serving `root` for a client that is not an editor, such as
/// `oxabl mcp`, and start one if there is none. The rules are those of `oxabl lsp`:
/// a daemon of an older build is replaced, a newer one is an error, and all
/// attempts share one limit of 60 s. What the editor would see goes to stderr,
/// under the name `client`.
pub fn locate_daemon(
    root: &Path,
    client: &'static str,
) -> Result<oxabl_daemon_protocol::Registration> {
    let mut notices = Vec::new();
    let mut progress = StartProgress::standalone(client, start_limit(root));
    let registration = find_or_start_daemon(root, &mut notices, &mut progress);
    for notice in notices {
        oxabl_daemon::stderr::log(&format!("{client}: {notice}"));
    }
    registration
}

/// Whether a test ends the hold of a take-over: the file `takeover-hold` in the root names
/// the process id of the daemon that is registered now, or is empty.
fn takeover_hold_ended(root: &Path) -> bool {
    let Ok(text) = std::fs::read_to_string(root.join("takeover-hold")) else {
        return false;
    };
    match oxabl_daemon::discover(root) {
        oxabl_daemon::Discovery::Live(registration)
        | oxabl_daemon::Discovery::VersionMismatch(registration) => {
            text == registration.pid.to_string()
        }
        oxabl_daemon::Discovery::Absent | oxabl_daemon::Discovery::Undecided(_) => text.is_empty(),
    }
}

/// Whether a daemon exited because another process holds the start lock of its root.
fn lost_start_lock(status: std::process::ExitStatus) -> bool {
    status.code() == Some(i32::from(oxabl_daemon::listener::EXIT_START_LOCK_HELD))
}

/// The error for a started daemon that exited for another reason than the start lock.
fn exited_before_serving(
    root: &Path,
    status: std::process::ExitStatus,
    refusal: Option<&str>,
) -> anyhow::Error {
    let probe = refusal
        .map(|reason| format!(" The last look for it said: {reason}."))
        .unwrap_or_default();
    anyhow::anyhow!(
        "the oxabl daemon this client started for {} exited ({status}) before it served \
         the root; its error is above.{probe}",
        root.display()
    )
}

/// The longest wait for a daemon to serve the root, from the first look for it,
/// over every attempt.
const START_LIMIT: std::time::Duration = std::time::Duration::from_secs(60);

/// [`START_LIMIT`], or the shorter limit that a test build reads from the root's path
/// (`OXABL-TEST-LIMIT@<ms>`).
fn start_limit(root: &Path) -> std::time::Duration {
    oxabl_common::injected_limit(&root.to_string_lossy()).unwrap_or(START_LIMIT)
}

/// The longest wait for a daemon's answer to `initialize`, from the moment the
/// request is sent. It is not the rest of [`START_LIMIT`]: a start that used most of
/// that limit must not leave the answer no time.
const INITIALIZE_LIMIT: std::time::Duration = std::time::Duration::from_secs(60);

/// [`INITIALIZE_LIMIT`], or the shorter limit that a test build reads from the root's
/// path (`OXABL-TEST-LIMIT:lsp.initialize@<ms>`).
fn initialize_limit(root: &Path) -> std::time::Duration {
    oxabl_common::injected_limit_at(
        oxabl_common::panic_sites::LSP_INITIALIZE_LIMIT,
        &root.to_string_lossy(),
    )
    .unwrap_or(INITIALIZE_LIMIT)
}

/// What a test build logs when the wait for a daemon ends by its time, not by the
/// exit of the daemon.
const WAIT_RAN_OUT_LOG: &str = "oxabl-test: the wait for the daemon ran out";

/// How long the wait goes on after the last sign that a daemon is starting.
const START_QUIET: std::time::Duration = std::time::Duration::from_secs(2);

/// A start that takes longer than this is shown to the editor.
const SLOW_START: std::time::Duration = std::time::Duration::from_secs(1);

/// [`SLOW_START`], or the one that a test build reads from the root's path
/// (`OXABL-TEST-LIMIT:lsp.slow-start@<ms>`).
fn slow_start(root: &Path) -> std::time::Duration {
    oxabl_common::injected_limit_at("lsp.slow-start", &root.to_string_lossy()).unwrap_or(SLOW_START)
}

/// What the editor sees of a slow daemon start: a log message and, when the editor
/// sent a `workDoneToken` with `initialize`, a progress report on it. Both are among
/// the few messages a server may send before it answers `initialize`.
struct StartProgress<'a> {
    /// The editor's connection, or none for a client that is not an editor.
    connection: Option<&'a Connection>,
    /// Names the client in what goes to stderr.
    client: &'static str,
    token: Option<lsp_types::ProgressToken>,
    since: std::time::Instant,
    /// The longest wait, and the time it ends: the same for every attempt.
    limit: std::time::Duration,
    deadline: std::time::Instant,
    shown: bool,
}

impl<'a> StartProgress<'a> {
    fn new(
        connection: &'a Connection,
        init: &InitializeParams,
        limit: std::time::Duration,
    ) -> Self {
        let since = std::time::Instant::now();
        StartProgress {
            connection: Some(connection),
            client: "oxabl lsp",
            token: init.work_done_progress_params.work_done_token.clone(),
            since,
            limit,
            deadline: since + limit,
            shown: false,
        }
    }

    /// A start for a client with no editor: a slow start is written to stderr only.
    fn standalone(client: &'static str, limit: std::time::Duration) -> Self {
        let since = std::time::Instant::now();
        StartProgress {
            connection: None,
            client,
            token: None,
            since,
            limit,
            deadline: since + limit,
            shown: false,
        }
    }

    /// Called on each poll: shows the start once it has taken [`SLOW_START`].
    fn waiting(&mut self, root: &Path) {
        if self.shown || self.since.elapsed() < slow_start(root) {
            return;
        }
        self.shown = true;
        let message = format!(
            "the oxabl daemon for {} is still starting; waiting for it while it runs, for {} s \
             at most",
            root.display(),
            self.limit.as_secs()
        );
        oxabl_daemon::stderr::log(&format!("{}: {message}", self.client));
        let Some(connection) = self.connection else {
            return;
        };
        let _ = connection
            .sender
            .send(Message::Notification(Notification::new(
                "window/logMessage".to_string(),
                lsp_types::LogMessageParams {
                    typ: lsp_types::MessageType::INFO,
                    message: format!("{}: {message}", self.client),
                },
            )));
        self.report(lsp_types::WorkDoneProgress::Begin(
            lsp_types::WorkDoneProgressBegin {
                title: "oxabl".to_string(),
                cancellable: Some(false),
                message: Some("Starting the oxabl daemon".to_string()),
                percentage: None,
            },
        ));
    }

    fn report(&self, value: lsp_types::WorkDoneProgress) {
        let (Some(token), Some(connection)) = (self.token.clone(), self.connection) else {
            return;
        };
        let _ = connection
            .sender
            .send(Message::Notification(Notification::new(
                "$/progress".to_string(),
                lsp_types::ProgressParams {
                    token,
                    value: lsp_types::ProgressParamsValue::WorkDone(value),
                },
            )));
    }
}

impl Drop for StartProgress<'_> {
    fn drop(&mut self) {
        if self.shown {
            self.report(lsp_types::WorkDoneProgress::End(
                lsp_types::WorkDoneProgressEnd { message: None },
            ));
        }
    }
}

/// The most daemons of older builds one start stops. A released client tries three
/// times in one process and its editor starts it at most four more times, so one old
/// window starts at most thirteen. This outlasts two of them.
const MAX_TAKEOVERS: u32 = 32;

/// How long a daemon of another build has to exit on `SIGTERM` before `SIGKILL`.
const STOP_GRACE: std::time::Duration = std::time::Duration::from_secs(1);

/// A daemon of another build this client has signalled to exit.
struct StaleDaemon {
    registration: oxabl_daemon_protocol::Registration,
    since: std::time::Instant,
    killed: bool,
}

/// Signal a daemon of another build to exit, or fail naming both builds.
fn stop(
    registration: &oxabl_daemon_protocol::Registration,
    root: &Path,
    force: bool,
) -> Result<()> {
    oxabl_daemon::stop_daemon(registration, force)
        .map_err(|error| mismatch(not_stopped(registration, root, &error)))
}

/// A daemon of another build that could not be signalled, with the way to stop it.
fn not_stopped(
    registration: &oxabl_daemon_protocol::Registration,
    root: &Path,
    error: &std::io::Error,
) -> String {
    format!(
        "{}, and it could not be stopped: {error}. Stop it with `{}`",
        mismatch_message(registration, root),
        stop_command(registration.pid, false)
    )
}

/// The command that ends the process `pid`, for a message that tells a person how to
/// stop a daemon this client could not stop. `force` is the one that cannot be caught.
fn stop_command(pid: u32, force: bool) -> String {
    if cfg!(windows) {
        format!("taskkill /PID {pid} /F")
    } else if force {
        format!("kill -9 {pid}")
    } else {
        format!("kill {pid}")
    }
}

/// Whether the daemon a registration names is of an older build than this client.
///
/// Versions compare by their numbers; a registration without one predates the field
/// and is older. At an equal version the contract decides. At an equal contract two
/// builds of one version are ordered by when their executables were written: a daemon
/// whose executable was replaced on disk, or that does not say when while this client
/// does, is older, and so is one written before this client's executable. A time that
/// does not order (equal, or unknown on this side) proves nothing, so the daemon stays.
/// Two editors on two builds of one version then leave each other's daemon alone, or
/// the newer build's daemon alone, and do not replace each other's daemon in turn.
fn older_than_this_build(registration: &oxabl_daemon_protocol::Registration) -> bool {
    use std::cmp::Ordering;
    if registration.daemon_version.is_empty() {
        return true;
    }
    let version = &registration.daemon_version;
    match oxabl_daemon::marker::release_order(version, registration.contract_version) {
        Ordering::Less => true,
        Ordering::Greater => false,
        Ordering::Equal => {
            oxabl_daemon::executable_replaced(registration.pid)
                || oxabl_daemon::marker::order(
                    version,
                    registration.contract_version,
                    registration.build_modified_ms,
                ) == Ordering::Less
        }
    }
}

/// A daemon of another build that appeared after this client stopped one or
/// started its own.
fn keeps_starting(registration: &oxabl_daemon_protocol::Registration, root: &Path) -> String {
    format!(
        "{}; another oxabl of that build keeps starting a daemon for this root",
        mismatch_message(registration, root)
    )
}

/// A daemon of another build, with both builds named.
fn mismatch_message(registration: &oxabl_daemon_protocol::Registration, root: &Path) -> String {
    let version = if registration.daemon_version.is_empty() {
        // A registration without the field predates it, so the daemon is older, but
        // its version is not known.
        "an unknown, older version"
    } else {
        registration.daemon_version.as_str()
    };
    let ours = oxabl_daemon::build_identity();
    format!(
        "the oxabl daemon for {} (pid {}) is {version}{} with contract {}{}, but this client \
         is {}{} with contract {}",
        root.display(),
        registration.pid,
        build_suffix(&registration.build),
        registration.contract_version,
        if oxabl_daemon::executable_replaced(registration.pid) {
            " and its executable was replaced on disk"
        } else {
            ""
        },
        oxabl_daemon::build_version(),
        build_suffix(&ours.id),
        oxabl_daemon_protocol::CONTRACT_VERSION,
    )
}

/// ` (build <id>)`, or nothing when the build is not known.
fn build_suffix(build: &str) -> String {
    if build.is_empty() {
        String::new()
    } else {
        format!(" (build {build})")
    }
}

/// The daemon that serves this editor session.
#[derive(Clone)]
struct Served {
    root: PathBuf,
    pid: u32,
    log: Option<PathBuf>,
}

/// Forward frames between the editor and the daemon until the editor sends `exit` or
/// either side closes.
///
/// Each direction has its own thread, so a frame that waits to reach one side never
/// stops the frames for the other. With one thread, a send to a daemon that is
/// itself waiting to write to this proxy deadlocks both processes once both socket
/// buffers are full.
///
/// The daemon is dropped before the function returns, so its writer ends; the caller
/// then shuts the socket down, which ends the daemon-to-editor thread.
fn proxy_messages(
    editor: &Connection,
    daemon: Connection,
    served: Served,
    over_limit: std::sync::Arc<std::sync::atomic::AtomicBool>,
) -> Result<()> {
    let Connection {
        sender: to_daemon,
        receiver: from_daemon,
    } = daemon;
    let (ended_tx, ended_rx) = crossbeam_channel::bounded::<Result<()>>(1);
    let to_editor = editor.sender.clone();
    let gone = over_limit.clone();
    let theirs = served.clone();
    std::thread::Builder::new()
        .name("oxabl-lsp-to-editor".to_string())
        .spawn(move || {
            let outcome = (|| loop {
                let Ok(message) = from_daemon.recv() else {
                    return Err(daemon_gone(&theirs, &gone));
                };
                to_editor
                    .send(with_null_result(message))
                    .context("the editor connection closed")?;
            })();
            let _ = ended_tx.send(outcome);
        })
        .context("starting the proxy thread")?;
    loop {
        crossbeam_channel::select! {
            recv(editor.receiver) -> message => {
                let message = message.context("the editor connection closed")?;
                let exiting = matches!(&message, Message::Notification(notification) if notification.method == "exit");
                if to_daemon.send(message).is_err() {
                    return Err(daemon_gone(&served, &over_limit));
                }
                if exiting {
                    return Ok(());
                }
            }
            recv(ended_rx) -> outcome => {
                return outcome.unwrap_or_else(|_| Err(anyhow::anyhow!("the proxy thread ended")));
            }
        }
    }
}

/// The error for a daemon connection that ended during the editor session: this
/// process closed it, the daemon exited, or it is still running and closed it.
///
/// A daemon that exits closes its sockets before the process is gone, so the process
/// gets a short time to go. A zombie (an exited child not yet reaped) has exited.
fn daemon_gone(served: &Served, over_limit: &std::sync::atomic::AtomicBool) -> anyhow::Error {
    let pid = served.pid;
    if over_limit.load(std::sync::atomic::Ordering::SeqCst) {
        return anyhow::anyhow!(
            "oxabl lsp closed its connection to the oxabl daemon (pid {pid}) because frames \
             waited too long in a queue; the line above on stderr says which"
        );
    }
    let running = || !oxabl_daemon::process_has_ended(pid);
    let deadline = std::time::Instant::now() + std::time::Duration::from_millis(200);
    let mut alive = running();
    while alive && std::time::Instant::now() < deadline {
        std::thread::sleep(std::time::Duration::from_millis(20));
        alive = running();
    }
    if !alive && let Some(newer) = newer_build(&served.root) {
        return anyhow::anyhow!("the daemon exited during the editor session (pid {pid}): {newer}");
    }
    let why = served
        .log
        .as_deref()
        .map_or_else(String::new, |log| exit_reason(log, pid));
    if alive {
        anyhow::anyhow!(
            "the oxabl daemon (pid {pid}) closed the connection to this editor during the \
             session; the daemon's stderr may say why{why}"
        )
    } else {
        anyhow::anyhow!("the daemon exited during the editor session (pid {pid}){why}")
    }
}

/// What the daemon `pid` left in its log, as the rest of the message about its end.
fn exit_reason(log: &Path, pid: u32) -> String {
    let lines = oxabl_daemon::exit_log::tail(log, pid);
    if lines.is_empty() {
        return format!(
            ". It wrote no reason to {}: a signal or a crash ended it",
            log.display()
        );
    }
    format!(
        ". The end of its log {}:\n  {}",
        log.display(),
        lines.join("\n  ")
    )
}

/// A response read back from the daemon with its `null` result restored.
///
/// `lsp_server` reads `"result": null` as no result and then writes the response
/// with neither `result` nor `error`, which a client rejects. A response without
/// an error always had a result, so the missing one was `null`.
fn with_null_result(message: Message) -> Message {
    match message {
        Message::Response(mut response)
            if response.result.is_none() && response.error.is_none() =>
        {
            response.result = Some(serde_json::Value::Null);
            Message::Response(response)
        }
        message => message,
    }
}

/// Run the LSP handshake and main loop over an arbitrary connection (stdio in
/// production, an in-memory pair in tests). Returns `true` for a clean
/// shutdown (a `shutdown` request preceded `exit`), `false` otherwise.
pub fn serve(connection: &Connection) -> Result<bool> {
    serve_with(connection, crate::debounce::DEFAULT_WINDOW)
}

/// [`serve`] with an explicit debounce window (used by tests to run fast).
pub fn serve_with(connection: &Connection, debounce_window: std::time::Duration) -> Result<bool> {
    let (encoding, workspace_root) = handshake(connection)?;
    let host = SessionHost::new();
    let session_root = anchor_or_current_dir(workspace_root.clone());
    serve_initialized(
        connection,
        debounce_window,
        encoding,
        workspace_root,
        session_root,
        host,
        false,
    )
}

/// Serve an LSP socket after the daemon's protocol router consumed its initialize
/// request. The supplied host is the daemon's shared per-workspace session map.
///
/// ## Why the bound root is checked here rather than only at `oxabl/handshake`
///
/// `initialize` is a second entrance onto the same socket, and it carries a
/// client-chosen workspace root just as the handshake does. Checking only the
/// handshake would leave the rule unenforced on the route editors actually take:
/// a client could connect to a daemon bound to one project, name a home directory
/// or the filesystem root, and drive a full recursive pass over that tree — which
/// every other client of the shared daemon pays for in memory and latency, and
/// which reads that tree's contents into the daemon's index (R26).
///
/// The declared root is resolved before it keys anything, so one tree is one
/// session however the client spelled it (R2) — `Sessions` keys lexically and
/// trusts its callers to have resolved first — and a root that is not on disk is
/// refused rather than keyed on and answered about later.
///
/// ## Why an unbound host still serves whatever root arrives
///
/// An unbound host is the in-process server: `oxabl lsp` and the tests, where the
/// client and the server are the same program and there is no untrusted spelling
/// to constrain. Refusing there would break ordinary editor integration, which
/// declares its own root by design.
pub fn serve_with_first(
    connection: &Connection,
    debounce_window: std::time::Duration,
    first: Request,
    host: SessionHost,
) -> Result<bool> {
    let init: InitializeParams =
        serde_json::from_value(first.params.clone()).context("deserializing InitializeParams")?;
    let declared = declared_workspace_root(&init);
    let requested = anchor_or_current_dir(declared.clone());
    // Test builds only: a root whose path names the site holds the answer.
    oxabl_common::hold_if_injected(
        oxabl_common::panic_sites::DAEMON_INITIALIZE,
        &requested.to_string_lossy(),
    );

    let mut workspace_root = declared;
    let session_root = match host.bound_root() {
        Some(bound) => {
            let resolved = match oxabl_daemon::canonical_root(&requested) {
                Ok(resolved) => resolved,
                Err(error) => {
                    return Err(refuse_initialize(
                        connection,
                        first.id,
                        format!(
                            "workspace root {} cannot be resolved: {error}",
                            requested.display()
                        ),
                    ));
                }
            };
            if resolved != bound {
                return Err(refuse_initialize(
                    connection,
                    first.id,
                    format!(
                        "this daemon serves {}, not {}",
                        bound.display(),
                        resolved.display()
                    ),
                ));
            }
            // The anchor follows the key, so the configuration and the file watch
            // describe the tree the session is actually keyed on.
            if workspace_root.is_some() {
                workspace_root = Some(resolved.clone());
            }
            resolved
        }
        None => requested,
    };

    host.with(|sessions| sessions.for_root(&session_root).attach(true));
    let (encoding, negotiated_root) = match finish_handshake(connection, first.id, first.params) {
        Ok(handshake) => handshake,
        Err(error) => {
            host.with(|sessions| sessions.for_root(&session_root).detach(true));
            return Err(error);
        }
    };
    // A bound host has already resolved the anchor above; an unbound one keeps the
    // spelling the client sent.
    if host.bound_root().is_none() {
        workspace_root = negotiated_root;
    }
    serve_initialized(
        connection,
        debounce_window,
        encoding,
        workspace_root,
        session_root,
        host,
        true,
    )
}

/// Answer an `initialize` this server will not serve, in the one way the LSP
/// transport has: an error response to the request itself (R26).
///
/// The code is JSON-RPC `InvalidRequest`, the same code the daemon's handshake
/// returns for the same refusal, and the message repeats its wording — a client
/// that reaches the daemon by either door reads the same sentence. The `Err` this
/// returns ends the connection: there is no session to serve on it.
fn refuse_initialize(connection: &Connection, id: RequestId, detail: String) -> anyhow::Error {
    let message = format!("oxabl: invalid request: {detail}");
    if let Err(error) = connection.sender.send(Message::Response(Response::new_err(
        id,
        ErrorCode::InvalidRequest as i32,
        message.clone(),
    ))) {
        return anyhow::Error::new(error).context(message);
    }
    anyhow::anyhow!(message)
}

/// The root a session keys on when the client declared one, else the working
/// directory — the anchor the server has always fallen back to.
fn anchor_or_current_dir(declared: Option<PathBuf>) -> PathBuf {
    declared.unwrap_or_else(|| std::env::current_dir().unwrap_or_else(|_| PathBuf::from(".")))
}

/// What the client takes in a workspace edit.
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct EditSupport {
    /// `documentChanges`, with the version of each document.
    pub(crate) document_changes: bool,
    /// Change annotations (`changeAnnotationSupport`).
    pub(crate) change_annotations: bool,
    /// The `rename` resource operation, which moves a file.
    pub(crate) rename_files: bool,
}

/// What the client takes in a workspace edit, from its capabilities.
fn workspace_edit_support(capabilities: &lsp_types::ClientCapabilities) -> EditSupport {
    let edit = capabilities
        .workspace
        .as_ref()
        .and_then(|c| c.workspace_edit.as_ref());
    EditSupport {
        document_changes: edit.and_then(|c| c.document_changes).unwrap_or(false),
        change_annotations: edit.is_some_and(|c| c.change_annotation_support.is_some()),
        rename_files: edit
            .and_then(|c| c.resource_operations.as_ref())
            .is_some_and(|ops| ops.contains(&lsp_types::ResourceOperationKind::Rename)),
    }
}

/// What the handshake learned from the client's capabilities.
struct Negotiated {
    options: code_lens::Options,
    /// What the client takes in a completion item.
    completion: completion::Options,
    inlay: inlay_hint::Options,
    semantic: semantic_tokens::Options,
    /// The `outline` setting.
    outline: outline_includes::Settings,
    /// Whether the client takes `DocumentSymbol[]` rather than a flat list.
    hierarchical_symbols: bool,
    /// What the client shows only as plain text.
    plain: navigation::PlainText,
    /// Whether the client takes `textDocument/inactiveRegions`.
    inactive_regions: bool,
    /// Whether the client takes `relatedInformation` on a diagnostic.
    related_information: bool,
    /// Whether the client takes a `CodeAction` literal (`codeActionLiteralSupport`)
    /// and not only a `Command`.
    code_action_literals: bool,
    /// What the client takes in a workspace edit.
    edit_support: EditSupport,
    /// The most folding ranges the client takes (`rangeLimit`), if it says.
    folding_range_limit: Option<usize>,
    /// Whether the client takes `window/workDoneProgress/create`.
    work_done_progress: bool,
    /// Whether the client takes a dynamic registration of
    /// `workspace/didChangeWatchedFiles`.
    watches_files: bool,
    /// The workspace root as the client wrote its URI, which the way back from a
    /// canonical path to a client URI needs (see [`uri::ClientUriMap`]).
    client_root: Option<Uri>,
}

fn serve_initialized(
    connection: &Connection,
    debounce_window: std::time::Duration,
    options: Negotiated,
    workspace_root: Option<PathBuf>,
    session_root: PathBuf,
    host: SessionHost,
    already_attached: bool,
) -> Result<bool> {
    if !already_attached {
        host.with(|sessions| {
            sessions.for_root(&session_root).attach(true);
        });
    }
    let mut server = Server::new(
        connection,
        options,
        debounce_window,
        workspace_root,
        session_root,
        host,
    );
    let result = server.main_loop();
    server.detach();
    result
}

/// Perform the initialize handshake, negotiating the position encoding from the
/// client's advertised `general.positionEncodings` before replying with the v1
/// server capabilities (R2, R3).
///
/// Also returns the client's declared **workspace root**, when it declared one.
/// That is what lets the server's watch and its configuration cover a *project*
/// rather than whichever directory happened to hold the first opened document.
fn handshake(connection: &Connection) -> Result<(Negotiated, Option<PathBuf>)> {
    let (id, params) = connection
        .initialize_start()
        .context("LSP initialize_start")?;
    finish_handshake(connection, id, params)
}

fn finish_handshake(
    connection: &Connection,
    id: RequestId,
    params: serde_json::Value,
) -> Result<(Negotiated, Option<PathBuf>)> {
    let inactive_regions = inactive_regions::client_supports(&params);
    let init: InitializeParams =
        serde_json::from_value(params).context("deserializing InitializeParams")?;

    let encoding = negotiate_position_encoding(&init.capabilities);
    let workspace_root = declared_workspace_root(&init);
    let client_root = declared_workspace_uri(&init);
    let options = code_lens::Options::from_client(
        &init.capabilities,
        encoding.clone(),
        init.initialization_options.as_ref(),
    );
    let inlay =
        inlay_hint::Options::from_client(&init.capabilities, init.initialization_options.as_ref());
    let semantic = semantic_tokens::Options::from_client(
        &init.capabilities,
        init.initialization_options.as_ref(),
    );
    let hierarchical_symbols = init
        .capabilities
        .text_document
        .as_ref()
        .and_then(|c| c.document_symbol.as_ref())
        .and_then(|c| c.hierarchical_document_symbol_support)
        .unwrap_or(false);
    // A client that names no format takes Markdown.
    let hover_plain = init
        .capabilities
        .text_document
        .as_ref()
        .and_then(|c| c.hover.as_ref())
        .and_then(|c| c.content_format.as_ref())
        .is_some_and(|formats| !formats.contains(&lsp_types::MarkupKind::Markdown));
    let signature_docs_plain = init
        .capabilities
        .text_document
        .as_ref()
        .and_then(|c| c.signature_help.as_ref())
        .and_then(|c| c.signature_information.as_ref())
        .and_then(|c| c.documentation_format.as_ref())
        .is_some_and(|formats| !formats.contains(&lsp_types::MarkupKind::Markdown));
    let related_information = init
        .capabilities
        .text_document
        .as_ref()
        .and_then(|c| c.publish_diagnostics.as_ref())
        .and_then(|c| c.related_information)
        .unwrap_or(false);
    let code_action_literals = init
        .capabilities
        .text_document
        .as_ref()
        .and_then(|c| c.code_action.as_ref())
        .is_some_and(|c| c.code_action_literal_support.is_some());
    let edit_support = workspace_edit_support(&init.capabilities);
    let folding_range_limit = init
        .capabilities
        .text_document
        .as_ref()
        .and_then(|c| c.folding_range.as_ref())
        .and_then(|c| c.range_limit)
        .map(|limit| limit as usize);
    let work_done_progress = init
        .capabilities
        .window
        .as_ref()
        .and_then(|c| c.work_done_progress)
        .unwrap_or(false);
    let watches_files = init
        .capabilities
        .workspace
        .as_ref()
        .and_then(|c| c.did_change_watched_files.as_ref())
        .and_then(|c| c.dynamic_registration)
        .unwrap_or(false);
    let mut capabilities = server_capabilities(encoding);
    if options.supported
        && !options.dynamic
        && (options.reference_lenses
            || workspace_root.as_ref().is_some_and(|root| {
                let (config, _) =
                    PipelineConfig::resolve_for_editor(root, &ConfigOverrides::from_environment());
                let fs = oxabl_workspace::RealFileSystem;
                oxabl_pipeline::LintPipeline::new(&config, &fs)
                    .with_file(root)
                    .effect_lenses_enabled()
            }))
    {
        capabilities.code_lens_provider = Some(lsp_types::CodeLensOptions {
            resolve_provider: Some(options.reference_lenses),
        });
    }
    if inlay.supported {
        capabilities.inlay_hint_provider = Some(lsp_types::OneOf::Left(true));
    }
    if semantic.supported {
        capabilities.semantic_tokens_provider = Some(semantic_tokens::capability());
    }
    let result = InitializeResult {
        capabilities,
        server_info: Some(ServerInfo {
            name: "oxabl-lsp".to_string(),
            version: Some(env!("CARGO_PKG_VERSION").to_string()),
        }),
    };
    let mut result = serde_json::to_value(result)?;
    // Not a field of the LSP types: the name clangd gives the capability.
    result["capabilities"]["inactiveRegionsProvider"] = serde_json::Value::Bool(true);
    // `lsp_types` has no field for it.
    result["capabilities"]["typeHierarchyProvider"] = serde_json::Value::Bool(true);
    // The client sends the old side of a diff only to a server that says it takes it. This sets
    // the whole object: a later experimental capability must merge into it, never replace it.
    result["capabilities"]["experimental"] = df_document::capability(read_only::capability());
    // The options type has no `rangesSupport` field either.
    result["capabilities"]["documentRangeFormattingProvider"] = range_formatting::capability();
    connection
        .initialize_finish(id, result)
        .context("LSP initialize_finish")?;
    Ok((
        Negotiated {
            options,
            completion: completion::Options::from_client(
                &init.capabilities,
                init.initialization_options.as_ref(),
            ),
            inlay,
            semantic,
            outline: outline_includes::Settings::from_init(init.initialization_options.as_ref()),
            hierarchical_symbols,
            plain: navigation::PlainText {
                hover: hover_plain,
                signature: signature_docs_plain,
            },
            inactive_regions,
            related_information,
            code_action_literals,
            edit_support,
            folding_range_limit,
            work_done_progress,
            watches_files,
            client_root,
        },
        workspace_root,
    ))
}

/// The workspace root the client declared, if any.
///
/// `workspaceFolders` first, because it is the live field and the only one that
/// can carry more than one root; `rootUri` second, because plenty of clients still
/// send only that. Both are best-effort: a client that declares neither, or
/// declares a non-`file:` URI, leaves the server on its previous behavior of
/// anchoring to the first opened document.
///
/// Only the **first** folder is taken: a session has one root and one
/// configuration. The VS Code extension starts one server for each workspace
/// folder and sends only that folder, so each server gets its own root. Another
/// editor that sends several folders still gets only the first.
fn declared_workspace_root(init: &InitializeParams) -> Option<PathBuf> {
    declared_workspace_uri(init).as_ref().and_then(uri_to_path)
}

/// The URI of [`declared_workspace_root`], as the client wrote it.
fn declared_workspace_uri(init: &InitializeParams) -> Option<Uri> {
    #[allow(deprecated)] // `root_uri` is how a large share of clients still speak.
    init.workspace_folders
        .as_ref()
        .and_then(|folders| folders.first().map(|folder| folder.uri.clone()))
        .or_else(|| init.root_uri.clone())
}

/// A request that only a test build answers: what this process lexed and
/// parsed so far, so a test can see that the features of one revision of a
/// buffer lex and parse it once.
const TEST_LEX_PARSE_METHOD: &str = "oxabl/testLexParseCounts";

/// The answer to [`TEST_LEX_PARSE_METHOD`]: the counts of the lexer and the
/// parser, or an error when the build does not count.
fn test_lex_parse_counts(id: RequestId) -> Response {
    match oxabl_pipeline::lex_parse_counts() {
        Some((lexed, parses, parsed)) => Response::new_ok(
            id,
            serde_json::json!({"lexedBytes": lexed, "parses": parses, "parsedBytes": parsed}),
        ),
        None => Response::new_err(
            id,
            ErrorCode::MethodNotFound as i32,
            "oxabl-lsp: this build does not count what it lexes and parses".to_string(),
        ),
    }
}

/// Reads the raw unit of an open buffer (`oxabl_daemon::db::buffer_raw_unit`),
/// so the outline (both on the main loop and in `outline_includes`), the
/// folding and selection ranges, reference lenses and Format Document of one
/// revision share one lex and parse. It takes a short snapshot of its own and
/// drops it before returning, relying on `buffer_raw_unit`'s cancellation catch
/// and exact text check when concurrent writes occur. A buffer with other text,
/// or a unit that could not be made, falls back to the text alone.
#[derive(Clone)]
pub(crate) struct RawUnits {
    host: SessionHost,
    session_root: PathBuf,
}

impl RawUnits {
    /// The raw unit of the open buffer `uri` when its text is `text`.
    pub(crate) fn of(
        &self,
        uri: &Uri,
        text: &str,
    ) -> Option<std::sync::Arc<oxabl_pipeline::RawUnit>> {
        let (snapshot, buffer) = self.host.with(|sessions| {
            let session = sessions.get(&self.session_root)?;
            Some((session.database().clone(), session.buffer(uri.as_str())?))
        })?;
        oxabl_daemon::db::buffer_raw_unit(&snapshot, buffer, text)
    }

    /// The outline of `text`, the text of the open buffer `uri`.
    pub(crate) fn outline(
        &self,
        uri: &Uri,
        text: &str,
    ) -> Result<Vec<oxabl_pipeline::OutlineSymbol>, oxabl_common::InternalPanic> {
        match self.of(uri, text) {
            Some(unit) => oxabl_pipeline::outline_of(&unit),
            None => oxabl_pipeline::outline(text),
        }
    }

    /// The folding and selection syntax of `text`, the text of the open
    /// buffer `uri`.
    pub(crate) fn syntax(
        &self,
        uri: &Uri,
        text: &str,
    ) -> Result<oxabl_pipeline::DocumentSyntax, oxabl_common::InternalPanic> {
        match self.of(uri, text) {
            Some(unit) => oxabl_pipeline::document_syntax_of(&unit),
            None => oxabl_pipeline::document_syntax(text),
        }
    }
}

/// The running LSP server: negotiated session state, the open-buffer store, the
/// coarse salsa substrate, per-URI debounce timers, and the watcher's schema /
/// include dependency bookkeeping.
struct Server<'c> {
    connection: &'c Connection,
    /// Negotiated position encoding, applied at every span→Range mapping (KTD4).
    encoding: PositionEncodingKind,
    /// Whether the client takes `DocumentSymbol[]` rather than a flat list.
    hierarchical_symbols: bool,
    /// Whether the client takes `textDocument/inactiveRegions`.
    inactive_regions: bool,
    /// Whether the client takes `relatedInformation` on a diagnostic.
    related_information: bool,
    /// Whether the client takes a `CodeAction` literal, as at `initialize`.
    code_action_literals: bool,
    /// What the client takes in a workspace edit.
    edit_support: EditSupport,
    /// Whether this client was shown that a rename skips the files that
    /// oxabl cannot read. It is shown once for each connection.
    rename_skips_shown: rename::SkipsShown,
    /// The fixes of the findings that the server published, by document.
    quick_fixes: quick_fix::Store,
    /// The most folding ranges the client takes, if it says.
    folding_range_limit: Option<usize>,
    /// Open buffers, keyed by URI (R4).
    documents: DocumentStore,
    /// How the client spells the paths of this session, for every URI the server
    /// builds from a path of the daemon.
    client_uris: uri::ClientUriMap,
    /// The read-only documents of a diff view. Never open buffers.
    read_only: read_only::ReadOnly,
    /// The `.df` documents, with their debounce timers. Never open buffers.
    df: df_document::DfDocuments,
    /// The daemon's one session map. No analysis state lives in this client.
    host: SessionHost,
    /// The session this LSP connection shares with every other client.
    ///
    /// Resolved by the caller, not here: on a bound daemon socket
    /// [`serve_with_first`] canonicalises the declared root before it keys
    /// anything, because [`oxabl_daemon`]'s session map keys lexically and one
    /// tree reached by two spellings must still be one session (R2).
    session_root: PathBuf,
    /// Whether the db configuration (include paths, schema) has been resolved
    /// from a workspace yet. Resolved lazily from the first opened document.
    config_resolved: bool,
    /// The path the workspace configuration was resolved from — the declared
    /// workspace root when the client sent one, else the first opened document —
    /// used to re-resolve on `oxabl.toml` / `.df` changes (R16/R17).
    workspace_anchor: Option<PathBuf>,
    /// The root the client declared at `initialize`, if any. Preferred over the
    /// first-opened-document anchor, so configuration and the file watch describe
    /// the project rather than one directory inside it.
    workspace_root: Option<PathBuf>,
    /// The places whose watched-file events the session needs, rebuilt with each
    /// resolution of the configuration.
    watch_scope: watch_scope::Watched,
    /// The format pipeline, rebuilt whenever configuration is resolved so a
    /// formatting request costs no style resolution and no `StyleGuide` clone.
    formatter: FormatPipeline,
    /// The `[workspace.features]` of the installed configuration, which counts
    /// as both off while `oxabl.toml` cannot be read and when there is none.
    /// Both off until a configuration is resolved.
    features: FeaturesConfig,
    /// Per-URI include dependency paths (for watcher `*.i` matching, R17).
    dependencies: HashMap<Uri, Vec<PathBuf>>,
    lenses: code_lens::LensCache,
    /// The resolved titles of the reference-count lenses.
    reference_cache: reference_lens::ResolveCache,
    /// The reference lens resolves that wait for a search, by file.
    lens_batches: reference_lens::Batches,
    /// When to ask the client for the reference lenses again.
    lens_refresh: reference_lens::Refresh,
    /// The client's inlay hint support and the kinds it wants.
    inlay: inlay_hint::Options,
    /// The client's semantic token support and the user's choice.
    semantic: semantic_tokens::Options,
    /// The `outline` setting.
    outline_settings: outline_includes::Settings,
    /// The last outline of each open buffer, for its version.
    outlines: document_symbol::OutlineCache,
    /// The compile views that run for this client.
    compile_views: compile_view::Views,
    /// The tool calls that run for this client.
    tool_calls: tools::Calls,
    /// The folding and selection facts of each open buffer, for its version.
    syntax: editor_syntax::SyntaxCache,
    /// Per-URI debounce timers (R13).
    debouncer: crate::debounce::Debouncer,
    /// The analyses that wait for a class listing (see [`listing_gate`]).
    listing_waits: listing_gate::Waits,
    /// The selected compilation context of each open include.
    contexts: includer_context::Contexts,
    /// The highlight requests of each open document, so one runs at a time.
    highlight_turns: navigation::HighlightTurns,
    /// Where context workers report, and where the main loop reads them.
    context_events: crossbeam_channel::Sender<includer_context::ContextEvent>,
    context_results: crossbeam_channel::Receiver<includer_context::ContextEvent>,
    /// Hover requests, one at a time, the stale ones dropped.
    hovers: navigation::HoverGate,
    /// What the client takes in a completion item.
    completion: completion::Options,
    /// The completion requests of each open document, one at a time.
    completions: completion::Gates,
    /// The references and call hierarchy requests in flight, and the gaps
    /// already logged.
    references: references::InFlight,
    /// The generation of the newest `oxabl/schema` request; an older one stops.
    schema_requests: std::sync::Arc<std::sync::atomic::AtomicU64>,
    /// Whether the client takes `window/workDoneProgress/create`.
    work_done_progress: bool,
    /// Whether the client takes a dynamic registration of
    /// `workspace/didChangeWatchedFiles`.
    watches_files: bool,
    /// Whether this server told its session that the client watches the files
    /// (`Session::watch_files`), so that it takes the count back at the end.
    file_watch_counted: bool,
    /// Whether [`Self::detach`] has already run, so [`Drop`] does not run it
    /// a second time after a normal exit.
    detached: bool,
    /// The `window/workDoneProgress/create` requests that wait for the client.
    progress_creations: std::sync::Arc<work_progress::Creations>,
}

/// A completed background diagnostics computation, tagged with the buffer
/// version it read so a superseded result can be discarded (KTD7).
struct ComputeResult {
    uri: Uri,
    version: i32,
    diagnostics: Option<oxabl_analyze::CollectedDiagnostics>,
    /// Include dependency paths observed during this computation (R17), or
    /// `None` when the computation produced no trustworthy set (cancelled, or a
    /// contained panic) — see [`analyze_guarded`].
    dependencies: Option<Vec<PathBuf>>,
    /// The `&IF` branches the buffer does not compile, from the same analysis.
    /// `(start, end)` byte offsets.
    inactive_regions: Option<Vec<(u32, u32)>>,
    /// Whether the absent halves above come from a **contained panic** rather
    /// than a cancellation. The two are otherwise indistinguishable at the
    /// receiving end, and they want opposite handling: a cancellation is a race
    /// worth retrying, a panic is deterministic in the buffer's text and
    /// retrying it would spin forever (see [`Server::handle_result`]).
    panicked: bool,
    /// The [`Server::config_generation`] the worker read. A result whose
    /// generation has since moved was computed under a configuration the user has
    /// replaced, and publishing it would show one round of diagnostics under the
    /// old severities.
    config_generation: u64,
    /// The class listing that the analysis waited for and did not get.
    listing: Option<listing_gate::Pending>,
}

/// The id of the registration of the file watchers.
const FILE_WATCH_ID: &str = "oxabl-file-watchers";

impl<'c> Server<'c> {
    fn new(
        connection: &'c Connection,
        negotiated: Negotiated,
        debounce_window: std::time::Duration,
        workspace_root: Option<PathBuf>,
        session_root: PathBuf,
        host: SessionHost,
    ) -> Self {
        let Negotiated {
            options,
            completion,
            inlay,
            semantic,
            outline,
            hierarchical_symbols,
            plain,
            inactive_regions,
            related_information,
            code_action_literals,
            edit_support,
            folding_range_limit,
            work_done_progress,
            watches_files,
            client_root,
        } = negotiated;
        let (context_events, context_results) = crossbeam_channel::unbounded();
        Server {
            connection,
            encoding: options.encoding.clone(),
            hierarchical_symbols,
            inactive_regions,
            related_information,
            code_action_literals,
            edit_support,
            rename_skips_shown: rename::SkipsShown::default(),
            quick_fixes: quick_fix::Store::default(),
            folding_range_limit,
            documents: DocumentStore::new(),
            client_uris: uri::ClientUriMap::for_root(&session_root, client_root.as_ref()),
            read_only: read_only::ReadOnly::default(),
            df: df_document::DfDocuments::new(debounce_window),
            host,
            session_root,
            config_resolved: false,
            workspace_anchor: None,
            workspace_root,
            watch_scope: watch_scope::Watched::default(),
            formatter: FormatPipeline::new(oxabl_style::StyleGuide::default_base()),
            // Off until a resolved configuration says otherwise.
            features: FeaturesConfig::OFF,
            dependencies: HashMap::new(),
            lenses: code_lens::LensCache::new(options),
            reference_cache: reference_lens::ResolveCache::default(),
            lens_batches: reference_lens::Batches::default(),
            lens_refresh: reference_lens::Refresh::new(debounce_window),
            inlay,
            semantic,
            outline_settings: outline,
            outlines: document_symbol::OutlineCache::default(),
            compile_views: compile_view::Views::new(),
            tool_calls: tools::Calls::new(),
            syntax: editor_syntax::SyntaxCache::default(),
            debouncer: crate::debounce::Debouncer::new(debounce_window),
            listing_waits: listing_gate::Waits::new(),
            contexts: includer_context::Contexts::default(),
            highlight_turns: navigation::HighlightTurns::default(),
            context_events,
            context_results,
            hovers: navigation::HoverGate::new(plain),
            completion,
            completions: completion::Gates::default(),
            references: references::InFlight::default(),
            schema_requests: Default::default(),
            work_done_progress,
            watches_files,
            file_watch_counted: false,
            detached: false,
            progress_creations: Default::default(),
        }
    }

    /// Dispatch loop. Multiplexes the client connection, completed background
    /// computations, and debounce-timer expirations via `select!`. Returns
    /// whether shutdown was clean.
    fn main_loop(&mut self) -> Result<bool> {
        use crossbeam_channel::{after, never, select};

        // A declared root is enough to resolve configuration and start watching
        // *before* any document is opened — which is what makes the watch cover a
        // project. Without one, both still happen, on the first `didOpen`.
        self.ensure_config_from_root();

        // Clone the connection receiver so the `select!` doesn't borrow `self`
        // (the arms need `&mut self`).
        let conn_rx = self.connection.receiver.clone();
        let (result_tx, result_rx) = crossbeam_channel::unbounded::<ComputeResult>();

        let (lens_tx, lens_rx) = crossbeam_channel::unbounded();
        let df_rx = self.df.events();
        let context_rx = self.context_results.clone();
        let listing_rx = self.listing_waits.ticked();
        let mut shutdown_received = false;
        loop {
            // Size the timeout to the nearest pending debounce deadline.
            let timer = match [
                self.debouncer.next_deadline(),
                self.df.debouncer.next_deadline(),
                self.lens_refresh.due(),
            ]
            .into_iter()
            .flatten()
            .min()
            {
                Some(deadline) => {
                    after(deadline.saturating_duration_since(std::time::Instant::now()))
                }
                None => never::<std::time::Instant>(),
            };

            select! {
                recv(conn_rx) -> msg => {
                    let Ok(msg) = msg else { break; };
                    match msg {
                        Message::Request(req) => {
                            if let Some(refusal) = self.read_only_refusal(&req) {
                                self.respond(refusal)?;
                                continue;
                            }
                            match self.df_document_request(&req) {
                                df_document::DfReply::Answer(answer) => {
                                    self.respond(answer)?;
                                    continue;
                                }
                                df_document::DfReply::Parked | df_document::DfReply::Deferred => {
                                    continue;
                                }
                                df_document::DfReply::Other => {}
                            }
                            if req.method == "shutdown" {
                                shutdown_received = true;
                                self.respond(Response::new_ok(req.id, serde_json::Value::Null))?;
                            } else if req.method == "textDocument/codeLens" {
                                self.handle_code_lens(req, &lens_tx)?;
                            } else if req.method == "codeLens/resolve" {
                                if df_lens::is_df_lens(&req) {
                                    self.handle_df_lens_resolve(req)?;
                                } else {
                                    self.handle_code_lens_resolve(req)?;
                                }
                            } else if req.method == InlayHintRequest::METHOD {
                                self.handle_inlay_hint(req)?;
                            } else if req.method == transaction_blocks::METHOD {
                                self.handle_transaction_blocks(req)?;
                            } else if req.method == SemanticTokensFullRequest::METHOD {
                                self.handle_semantic_tokens_full(req)?;
                            } else if req.method == SemanticTokensFullDeltaRequest::METHOD {
                                self.handle_semantic_tokens_delta(req)?;
                            } else if req.method == SemanticTokensRangeRequest::METHOD {
                                self.handle_semantic_tokens_range(req)?;
                            } else if req.method == CodeActionRequest::METHOD {
                                self.handle_code_action(req)?;
                            } else if req.method == Formatting::METHOD {
                                self.handle_formatting(req)?;
                            } else if req.method == RangeFormatting::METHOD {
                                self.handle_range_formatting(req, false)?;
                            } else if req.method == range_formatting::RANGES_METHOD {
                                self.handle_range_formatting(req, true)?;
                            } else if req.method == DocumentSymbolRequest::METHOD {
                                self.handle_document_symbol(req)?;
                            } else if req.method == FoldingRangeRequest::METHOD {
                                self.handle_folding_range(req)?;
                            } else if req.method == SelectionRangeRequest::METHOD {
                                self.handle_selection_range(req)?;
                            } else if req.method == GotoDefinition::METHOD {
                                self.handle_definition(req)?;
                            } else if req.method == HoverRequest::METHOD {
                                self.handle_hover(req)?;
                            } else if req.method == Completion::METHOD {
                                self.handle_completion(req)?;
                            } else if req.method == ResolveCompletionItem::METHOD {
                                self.handle_completion_resolve(req)?;
                            } else if req.method == doc_entry::METHOD {
                                self.handle_doc_entry(req)?;
                            } else if req.method == call_fill::METHOD {
                                self.handle_call_arguments(req)?;
                            } else if req.method == SignatureHelpRequest::METHOD {
                                self.handle_signature_help(req)?;
                            } else if req.method == DocumentHighlightRequest::METHOD {
                                self.handle_document_highlight(req)?;
                            } else if req.method == DocumentLinkRequest::METHOD {
                                self.handle_document_link(req)?;
                            } else if req.method == References::METHOD {
                                self.handle_references(req)?;
                            } else if req.method == PrepareRenameRequest::METHOD {
                                self.handle_prepare_rename(req)?;
                            } else if req.method == Rename::METHOD {
                                self.handle_rename(req)?;
                            } else if req.method == CallHierarchyPrepare::METHOD {
                                self.handle_prepare_call_hierarchy(req)?;
                            } else if req.method == CallHierarchyIncomingCalls::METHOD {
                                self.handle_incoming_calls(req)?;
                            } else if req.method == CallHierarchyOutgoingCalls::METHOD {
                                self.handle_outgoing_calls(req)?;
                            } else if req.method == GotoImplementation::METHOD {
                                self.handle_implementation(req)?;
                            } else if req.method == TypeHierarchyPrepare::METHOD {
                                self.handle_prepare_type_hierarchy(req)?;
                            } else if req.method == TypeHierarchySupertypes::METHOD {
                                self.handle_type_supertypes(req)?;
                            } else if req.method == TypeHierarchySubtypes::METHOD {
                                self.handle_type_subtypes(req)?;
                            } else if req.method == hierarchy::SUPER_METHOD {
                                self.handle_super_method(req)?;
                            } else if req.method == compile_view::VIEW_METHOD
                                || req.method == compile_view::SYNTAX_METHOD
                            {
                                self.handle_compile_view(req)?;
                            } else if req.method == compile_view::COMMAND_METHOD {
                                self.handle_compile_command(req)?;
                            } else if req.method == expanded_unit::METHOD {
                                self.handle_expanded_unit(req)?;
                            } else if req.method == includer_context::LIST_METHOD {
                                self.handle_includer_contexts(req)?;
                            } else if req.method == includer_context::SELECT_METHOD {
                                self.handle_select_includer_context(req)?;
                            } else if req.method == schema::METHOD {
                                self.handle_schema(req)?;
                            } else if req.method == schema::TABLE_METHOD {
                                self.handle_schema_table(req)?;
                            } else if usage::is_usage_method(&req.method) {
                                self.handle_usage(req);
                            } else if req.method == what_if::METHOD {
                                self.handle_what_if(req);
                            } else if req.method == tools::LIST_METHOD {
                                self.respond(tools::list(req.id))?;
                            } else if req.method == tools::CALL_METHOD {
                                tools::spawn(
                                    req,
                                    self.host.clone(),
                                    self.session_root.clone(),
                                    (&self.tool_calls, self.connection.sender.clone()),
                                );
                            } else if oxabl_common::INJECTION_ENABLED
                                && req.method == TEST_LEX_PARSE_METHOD
                            {
                                self.respond(test_lex_parse_counts(req.id))?;
                            } else if req.method == WorkspaceSymbolRequest::METHOD {
                                workspace_symbol::spawn(
                                    req,
                                    self.host.clone(),
                                    self.session_root.clone(),
                                    (self.encoding.clone(), self.client_uris.clone()),
                                    self.connection.sender.clone(),
                                );
                            } else {
                                self.respond(Response::new_err(
                                    req.id,
                                    ErrorCode::MethodNotFound as i32,
                                    format!("oxabl-lsp: unsupported request `{}`", req.method),
                                ))?;
                            }
                        }
                        Message::Notification(not) => {
                            if not.method == "exit" {
                                return Ok(shutdown_received);
                            }
                            self.handle_notification(not);
                        }
                        Message::Response(response) => {
                            self.file_watch_answered(&response);
                            self.progress_creations.answered(&response);
                        }
                    }
                }
                recv(lens_rx) -> res => {
                    if let Ok(res) = res && self.lenses.complete(res) {
                        self.connection.sender.send(Message::Request(Request::new(
                            self.lenses.request_id(),
                            "workspace/codeLens/refresh".into(), serde_json::Value::Null,
                        )))?;
                    }
                }
                recv(context_rx) -> event => {
                    if let Ok(event) = event {
                        self.handle_context_event(event)?;
                    }
                }
                recv(result_rx) -> res => {
                    if let Ok(res) = res {
                        self.handle_result(res);
                    }
                }
                recv(df_rx) -> res => {
                    if let Ok(res) = res {
                        self.handle_df_event(res);
                    }
                }
                recv(listing_rx) -> tick => {
                    if tick.is_ok() {
                        self.analyse_again_for_listings();
                    }
                }
                recv(timer) -> _ => {
                    self.fire_due_debounces(&result_tx);
                    self.fire_due_df();
                    self.fire_lens_refresh();
                }
            }
        }
        Ok(shutdown_received)
    }

    /// Spawn a worker per due buffer: clone a snapshot on the main thread, then
    /// compute diagnostics off-thread. The result is tagged with the buffer
    /// version it read so a superseded computation is dropped on completion.
    fn fire_due_debounces(&mut self, result_tx: &crossbeam_channel::Sender<ComputeResult>) {
        let now = std::time::Instant::now();
        let mut context_due = false;
        let mut include_due = false;
        let due = self.debouncer.take_due(now);
        if !due.is_empty() {
            self.note_declarations_changed(&due);
        }
        for uri in due {
            let Some(doc) = self.documents.get(&uri) else {
                continue;
            };
            let version = doc.version;
            // Another open file reads this one: its tokens change with it.
            include_due = include_due
                || uri_to_path(&uri).is_some_and(|path| self.include_read_by_another(&path, &uri));
            if !self.features.diagnostics {
                self.publish_inactive_regions(&uri, version, []);
                self.publish(uri, Vec::new(), Some(version));
                continue;
            }
            if let Some(root) = self.contexts.selected(&uri).cloned() {
                context_due = true;
                self.spawn_context_analysis(uri, version, root);
                continue;
            }
            let Some(inputs) = self.analysis_inputs(&uri) else {
                continue;
            };
            spawn_analysis(result_tx.clone(), uri, version, inputs);
        }
        // The hints of an include read in a root change with the root: ask
        // the client again once the edits settle, not on every keystroke.
        if context_due {
            self.refresh_inlay_hints();
        }
        // The same for the tokens of a file that reads an include with edits
        // that are not saved.
        if include_due && !context_due {
            self.refresh_semantic_tokens();
        }
    }

    /// What the analysis of the buffer `uri` reads, taken from the session in one
    /// lock. `None` when the session or the buffer is gone.
    fn analysis_inputs(&self, uri: &Uri) -> Option<AnalysisInputs> {
        let (buffer, snapshot, schema, config_generation, bases, watched) =
            self.host.with(|sessions| {
                let session = sessions.get(&self.session_root)?;
                Some((
                    session.buffer(uri.as_str())?,
                    session.database().clone(),
                    session.schema_handle(),
                    session.config_generation(),
                    session.completion_bases(),
                    session
                        .files_watched()
                        .then(|| session.root().to_path_buf()),
                ))
            })?;
        let path = uri_to_path(uri)
            .as_deref()
            .map(oxabl_daemon::canonical_path);
        Some(AnalysisInputs {
            buffer,
            snapshot,
            schema,
            config_generation,
            bases,
            watched,
            path,
        })
    }

    /// Publish a completed computation, or drop it, or re-arm it — whichever
    /// [`oxabl_daemon::dispose`] says.
    ///
    /// The decision itself lives in the session core, because it is the same
    /// decision for every client and two copies of it would drift into publishing a
    /// stale answer. What stays here is the LSP-specific part: reading the buffer
    /// version out of the document store, recording the dependency set, and
    /// rendering diagnostics through the negotiated position encoding.
    ///
    /// The dependency set is recorded **before** the disposition is honoured, and
    /// only for a current-generation result: a cancelled or panicked computation
    /// carries `None` there, which `record_dependencies` keeps rather than committing
    /// as an empty set. An empty set for a buffer that does have includes would stop
    /// the watcher from ever re-triggering it.
    fn handle_result(&mut self, res: ComputeResult) {
        // An include analysed in a selected root publishes that root's answer
        // only; its fragment analysis must not replace it.
        if self.contexts.has_selection(&res.uri) {
            return;
        }
        let work = CompletedWork {
            read_version: res.version,
            current_version: self.documents.get(&res.uri).map(|doc| doc.version),
            read_generation: res.config_generation,
            current_generation: self.config_generation(),
            has_diagnostics: res.diagnostics.is_some(),
            panicked: res.panicked,
        };
        let current = work.current_version == Some(work.read_version);
        match dispose(work) {
            Disposition::Drop => {
                // A panic gives this version no answer and none follows, so the
                // regions of older text must not stand for it.
                if res.panicked && current {
                    self.publish_inactive_regions(&res.uri, res.version, []);
                }
            }
            Disposition::Retry => {
                self.debouncer.schedule(res.uri, std::time::Instant::now());
            }
            Disposition::Publish => {
                self.listing_waits.set(&res.uri, res.listing);
                self.analyse_again_for_listings();
                self.record_dependencies(&res.uri, res.dependencies);
                let Some(collected) = res.diagnostics else {
                    // Unreachable: `Publish` is only returned for a result that has
                    // diagnostics. Handled rather than unwrapped so a change to the
                    // disposition rules degrades to publishing nothing instead of
                    // taking down the loop.
                    return;
                };
                let Some(doc) = self.documents.get(&res.uri) else {
                    return;
                };
                let related = self
                    .related_information
                    .then_some((&res.uri, &self.client_uris));
                let lsp_diags = to_lsp_diagnostics(&collected, &doc.rope, &self.encoding, related);
                let kept = quick_fix::keep(
                    &collected,
                    &lsp_diags,
                    &doc.rope,
                    &self.encoding,
                    res.version,
                );
                self.quick_fixes.set(&res.uri, kept);
                // No regions from this analysis clear the old ones, which belong
                // to other text.
                let regions = res.inactive_regions.unwrap_or_default();
                self.publish_inactive_regions(&res.uri, res.version, regions);
                self.publish(res.uri.clone(), lsp_diags, Some(res.version));
            }
        }
    }

    /// Analyse again the open documents whose analysis waited for a class
    /// listing that is ready now.
    pub(crate) fn analyse_again_for_listings(&mut self) {
        for uri in self.listing_waits.take_ready() {
            if self.documents.get(&uri).is_some() {
                self.debouncer.schedule(uri, std::time::Instant::now());
            }
        }
    }

    /// Dispatch a `textDocument/*` notification. Opens schedule their
    /// diagnostics with no debounce window (for instant feedback); edits mirror
    /// into the salsa input on the main thread and schedule a debounced
    /// recompute (R13). Unknown notifications are ignored (per LSP, servers
    /// must not error on them).
    fn handle_notification(&mut self, not: Notification) {
        if self.is_read_only_notification(&not) {
            self.handle_read_only_notification(not);
            return;
        }
        if self.is_df_notification(&not) {
            self.handle_df_notification(not);
            return;
        }
        if matches!(
            not.method.as_str(),
            "textDocument/didOpen"
                | "textDocument/didChange"
                | "textDocument/didSave"
                | "textDocument/didClose"
        ) {
            self.lenses.invalidate();
        }
        match not.method.as_str() {
            read_only::METHOD => self.handle_read_only_announcement(not.params),
            lsp_types::notification::Cancel::METHOD => {
                if let Ok(params) = serde_json::from_value::<lsp_types::CancelParams>(not.params) {
                    let id = match params.id {
                        lsp_types::NumberOrString::Number(n) => RequestId::from(n),
                        lsp_types::NumberOrString::String(s) => RequestId::from(s),
                    };
                    self.hovers.cancel(&id);
                    self.cancel_completion(&id);
                    self.cancel_inlay(&id);
                    self.references.cancel(&id);
                    self.cancel_reference_lens(&id);
                    self.outlines.requests.cancel(&id);
                    self.compile_views.cancel(&id);
                    self.tool_calls.cancel(&id);
                }
            }
            DidOpenTextDocument::METHOD => {
                if let Ok(params) = serde_json::from_value::<DidOpenTextDocumentParams>(not.params)
                {
                    let doc = params.text_document;
                    let site = oxabl_common::panic_sites::LSP_DID_OPEN;
                    oxabl_common::hold_if_injected_with(site, &doc.text, || {
                        oxabl_daemon::stderr::log(&format!("OXABL-TEST-HOLD started: {site}"));
                    });
                    self.ensure_config(&doc.uri);
                    self.outlines.invalidate(&doc.uri);
                    self.note_inlay_version(&doc.uri, Some(doc.version));
                    self.note_semantic_version(&doc.uri, Some(doc.version));
                    self.syntax.invalidate(&doc.uri);
                    self.documents.open(doc.uri.clone(), doc.version, &doc.text);
                    if let Some(path) = uri_to_path(&doc.uri) {
                        let canonical = oxabl_daemon::canonical_path(&path);
                        self.client_uris.open(&doc.uri, &canonical);
                    }
                    // The path travels with the buffer because the *query* needs
                    // it: cross-file resolution must exclude this file from its
                    // own lookups, since the buffer is the unsaved text while
                    // the index answers from disk.
                    let path = uri_to_path(&doc.uri);
                    self.host.with(|sessions| {
                        sessions.for_root(&self.session_root).set_buffer(
                            doc.uri.as_str(),
                            doc.text,
                            path,
                        );
                    });
                    // An include analysed in this root now reads the buffer.
                    if let Some(path) = uri_to_path(&doc.uri) {
                        self.schedule_context_users(&path);
                    }
                    self.prewarm_completion(&doc.uri);
                    // Open shows diagnostics at once (no debounce window), but
                    // on a worker: the analysis of a large file takes seconds,
                    // and the main loop answers every other message meanwhile.
                    self.debouncer
                        .schedule_now(doc.uri, std::time::Instant::now());
                }
            }
            DidChangeTextDocument::METHOD => {
                if let Ok(params) =
                    serde_json::from_value::<DidChangeTextDocumentParams>(not.params)
                {
                    let uri = params.text_document.uri;
                    let encoding = self.encoding.clone();
                    self.outlines.invalidate(&uri);
                    self.syntax.invalidate(&uri);
                    self.documents.change(
                        &uri,
                        params.text_document.version,
                        &params.content_changes,
                        &encoding,
                    );
                    self.note_inlay_version(&uri, Some(params.text_document.version));
                    self.note_semantic_version(&uri, Some(params.text_document.version));
                    // Mirror the new text into the salsa input (write on main).
                    // This cancels any in-flight snapshot read for a superseded
                    // version via salsa's `Cancelled` unwind (KTD7).
                    if let Some(doc) = self.documents.get(&uri) {
                        let text = doc.text();
                        self.host.with(|sessions| {
                            sessions.for_root(&self.session_root).set_buffer(
                                uri.as_str(),
                                text,
                                uri_to_path(&uri),
                            );
                        });
                    }
                    // Collapse the edit burst to a single debounced recompute.
                    if let Some(path) = uri_to_path(&uri) {
                        self.schedule_context_users(&path);
                    }
                    self.schedule_lens_refresh_for_edit(&uri);
                    self.cancel_completion_prewarm(&uri);
                    self.debouncer.schedule(uri, std::time::Instant::now());
                }
            }
            DidSaveTextDocument::METHOD => {
                if let Ok(params) = serde_json::from_value::<DidSaveTextDocumentParams>(not.params)
                {
                    // Recompute on save so on-disk include changes are picked up.
                    self.schedule_lens_refresh();
                    self.outlines.invalidate_includes();
                    self.debouncer
                        .schedule(params.text_document.uri, std::time::Instant::now());
                }
            }
            DidChangeWatchedFiles::METHOD => {
                if let Ok(params) =
                    serde_json::from_value::<DidChangeWatchedFilesParams>(not.params)
                {
                    // An event that the filter empties costs nothing: no cache
                    // invalidated, no refresh asked of the client.
                    let mut params = params;
                    self.drop_unread_events(&mut params);
                    if !params.changes.is_empty() {
                        self.lenses.invalidate();
                        self.handle_watched_files(params);
                        self.schedule_lens_refresh();
                        self.inlay_disk_changed();
                    }
                }
            }
            "workspace/didChangeConfiguration" => {
                self.handle_semantic_tokens_settings(&not.params);
                self.handle_reference_lens_settings(&not.params);
                self.handle_outline_settings(&not.params);
                self.handle_completion_settings(&not.params);
                self.handle_configuration_change(not.params);
            }
            DidCloseTextDocument::METHOD => {
                if let Ok(params) = serde_json::from_value::<DidCloseTextDocumentParams>(not.params)
                {
                    let uri = params.text_document.uri;
                    // Resolved before the version note forgets the path.
                    let closed = self.inlay_path(&uri);
                    self.documents.close(&uri);
                    self.client_uris.close(&uri);
                    self.quick_fixes.forget(&uri);
                    self.contexts.forget(&uri);
                    self.listing_waits.forget(&uri);
                    self.highlight_turns.remove(&uri);
                    self.completions.remove(&uri);
                    self.outlines.invalidate(&uri);
                    self.syntax.invalidate(&uri);
                    self.host.with(|sessions| {
                        sessions
                            .for_root(&self.session_root)
                            .close_buffer(uri.as_str());
                    });
                    self.dependencies.remove(&uri);
                    if closed.is_some() {
                        self.note_declarations_changed(std::slice::from_ref(&uri));
                    }
                    self.note_inlay_version(&uri, None);
                    self.note_semantic_version(&uri, None);
                    self.debouncer.cancel(&uri);
                    self.lens_refresh.forget(&uri);
                    // An include analysed in this root now reads its saved copy.
                    if let Some(path) = uri_to_path(&uri) {
                        self.schedule_context_users(&path);
                    }
                    // Clear the client's diagnostics for the closed buffer.
                    self.publish(uri, Vec::new(), None);
                }
            }
            _ => {}
        }
        self.update_lens_registration();
    }

    /// Resolve configuration from the first opened document **that has a
    /// filesystem path** (once), establishing include paths, the `[lint]`
    /// severity surface, the style, and the schema so include-resident symbols
    /// resolve (R9) and schema-gated rules go live (R10).
    ///
    /// One resolution feeds every surface: diagnostics *and* formatting read the
    /// same [`PipelineConfig`], so the server no longer has a second config path
    /// that could disagree with the first (KTD3).
    ///
    /// **The one-shot is spent only when an anchor is actually derived.** A
    /// document with no path — a scratch `untitled:` buffer, a VS Code `git:`
    /// diff view — is not a workspace, and marking the resolution done for one
    /// used to leave the whole session on defaults: no severities, no include
    /// paths, and no configured formatter style, with nothing able to recover it
    /// (`handle_watched_files` needs the anchor this would never set). Leaving the
    /// flag unset costs one `uri_to_path` per subsequent open until a real file
    /// arrives, and that file then anchors the session normally.
    fn ensure_config(&mut self, uri: &Uri) {
        if self.config_resolved {
            return;
        }
        let Some(path) = uri_to_path(uri) else {
            return;
        };
        self.config_resolved = true;
        // The declared root wins over the document's own directory: an
        // `oxabl.toml` at the project root governs a file opened three levels down,
        // and anchoring at the file would still find it by walking up — but the
        // *root* is also what a client's watch registration is relative to, so the
        // two must agree on what the workspace is.
        let anchor = self.workspace_root.clone().unwrap_or(path);
        self.workspace_anchor = Some(anchor.clone());
        // Installs both halves of the resolution: the db config the queries read
        // and the rebuilt format pipeline (`install_config`).
        self.resolve_config_from(&anchor);
        self.register_file_watchers();
    }

    /// Resolve from the client's declared workspace root, if it declared one.
    ///
    /// Runs before the first document arrives, which matters for more than
    /// tidiness: the cross-file index searches the *resolved* include paths, so a
    /// buffer opened before configuration existed would resolve nothing until
    /// something re-triggered it.
    fn ensure_config_from_root(&mut self) {
        if self.config_resolved {
            return;
        }
        let Some(root) = self.workspace_root.clone() else {
            return;
        };
        self.config_resolved = true;
        self.workspace_anchor = Some(root.clone());
        self.resolve_config_from(&root);
        self.register_file_watchers();
    }

    /// Best-effort dynamic registration of file watchers for `*.i`, `*.df`,
    /// `*.toml`, `assemblies.xml`, `*.pf`, and **every root source
    /// extension**, so a real editor forwards their changes as
    /// `workspace/didChangeWatchedFiles` (R16/R17, and R10 for the last group).
    /// Clients without dynamic registration simply ignore it; the server needs
    /// no response.
    ///
    /// The root extensions are the reason a dependency edit on disk reaches the
    /// buffers that resolved against it: a `.cls` saved in another editor, or
    /// changed by a branch switch, is not a `didChange` on any open document, so
    /// without this glob the server would never hear about it.
    ///
    /// The list comes from [`oxabl_workspace::ROOT_EXTENSIONS`] rather than being
    /// spelled out here, so the watch cannot drift from the one root-file policy
    /// the discovery walk and the index's own search both use.
    ///
    /// A client that takes the registration is a watcher of the session: the
    /// daemon keeps the file list of a workspace pass only while one is
    /// attached (`Session::watch_files`). Only the extensions of
    /// [`oxabl_workspace::ROOT_EXTENSIONS`] are watched, so the daemon walks
    /// again when the configuration names another one.
    fn register_file_watchers(&mut self) {
        let mut watchers = vec![
            serde_json::json!({ "globPattern": "**/*.i" }),
            serde_json::json!({ "globPattern": "**/*.df" }),
            // `oxabl.toml` and a file of `[workspace.schema].classes`.
            serde_json::json!({ "globPattern": "**/*.toml" }),
            serde_json::json!({ "globPattern": "**/assemblies.xml" }),
            serde_json::json!({ "globPattern": "**/*.pf" }),
        ];
        watchers.extend(
            oxabl_workspace::ROOT_EXTENSIONS
                .iter()
                .map(|ext| serde_json::json!({ "globPattern": format!("**/*.{ext}") })),
        );
        let params = serde_json::json!({
            "registrations": [{
                "id": FILE_WATCH_ID,
                "method": "workspace/didChangeWatchedFiles",
                "registerOptions": {
                    "watchers": watchers
                }
            }]
        });
        let request = Request {
            id: RequestId::from(FILE_WATCH_ID.to_string()),
            method: "client/registerCapability".to_string(),
            params,
        };
        let _ = self.connection.sender.send(Message::Request(request));
    }

    /// The client's answer to the watch registration. Count the watcher only
    /// once the client confirms it; a client that refuses or never answers
    /// sends no events.
    fn file_watch_answered(&mut self, response: &Response) {
        if response.id != RequestId::from(FILE_WATCH_ID.to_string()) {
            return;
        }
        if response.error.is_some() {
            self.file_watch_ended();
        } else if self.watches_files && !self.file_watch_counted {
            self.file_watch_counted = true;
            self.host.with(|sessions| {
                sessions.for_root(&self.session_root).watch_files();
            });
        }
    }

    /// The client does not watch the files (any more).
    fn file_watch_ended(&mut self) {
        if std::mem::take(&mut self.file_watch_counted) {
            self.host.with(|sessions| {
                sessions.for_root(&self.session_root).unwatch_files();
            });
        }
    }

    /// Resolve the one [`PipelineConfig`] for a document `path` and install it in
    /// both places it is read: the db (for the two query phases) and the format
    /// pipeline (for `textDocument/formatting`).
    ///
    /// The server has no CLI flags, so there are no overrides — but the whole
    /// resolution still goes through the shared entry point, which is what makes
    /// "the editor and `oxabl check` agree" a property of one code path rather
    /// than of two implementations kept in step by hand (KTD3).
    ///
    /// Non-fatal problems come back as data and are logged to the client (R7).
    /// Before this, the server called three `resolved_*` helpers and dropped
    /// every error slot on the floor, so a malformed `oxabl.toml` degraded the
    /// editor's diagnostics *silently* while the CLI printed a `warning:` line
    /// for the same file.
    fn resolve_config_from(&mut self, path: &Path) {
        let (resolved, warnings, inputs) = PipelineConfig::resolve_for_editor_with_inputs(
            path,
            &ConfigOverrides::from_environment(),
        );
        self.report_config_warnings(&warnings);
        self.watch_scope = watch_scope::Watched::new(
            self.workspace_root.as_deref(),
            &resolved.include_paths,
            &inputs,
        );
        self.install_config(resolved);
    }

    /// Install a freshly resolved configuration in the db and rebuild the format
    /// pipeline from its style. Callers must re-trigger affected buffers
    /// afterwards (the db configuration is not a salsa input, R17).
    ///
    /// **The cross-file index handle is carried forward, not rebuilt.** It is the
    /// only route back to the per-file salsa inputs, which live in the database
    /// and outlive any one configuration; minting a fresh registry here would
    /// orphan every one of them, so a later disk change would find nothing to bump
    /// and every dependent buffer would keep a stale answer indefinitely. What a
    /// re-resolution legitimately changes is the *search paths*, and those are read
    /// per lookup rather than memoized — see `db::SnapshotIndex`.
    fn install_config(&mut self, resolved: PipelineConfig) {
        // Every install moves the generation, so any worker still running against
        // the previous configuration is identifiable when its result lands.
        self.outlines.invalidate_includes();
        // A `.df` document reads the configuration and the files before it.
        self.schedule_df_documents(std::time::Instant::now());
        self.formatter = FormatPipeline::new(resolved.style.clone());
        self.features = resolved.features;
        self.host.with(|sessions| {
            sessions
                .for_root(&self.session_root)
                .install_config(resolved);
        });
    }

    /// Surface configuration warnings on the client's log (R7).
    ///
    /// `window/logMessage` rather than a published diagnostic: these problems
    /// belong to `oxabl.toml` or a `.df`, not to the open buffer, so attaching
    /// them to a span in the ABL file the user happens to have focused would put
    /// a squiggle on innocent code.
    ///
    /// A rejected `oxabl.toml` also gets one `window/showMessage`: the features
    /// count as off until it is fixed, and a log line alone would leave the user
    /// to wonder why the editor went quiet.
    fn report_config_warnings(&self, warnings: &[ConfigWarning]) {
        for warning in warnings {
            self.log_warning(&format!("oxabl-lsp: {warning}"));
            match warning {
                ConfigWarning::Config(_) => self.show_warning(&format!(
                    "oxabl-lsp: {warning}. Diagnostics and formatting are off until \
                     oxabl.toml is fixed."
                )),
                ConfigWarning::Classes(_) => self.show_warning(&format!(
                    "oxabl-lsp: {warning}. The security rules judge no field until it is fixed."
                )),
                _ => {}
            }
        }
    }

    /// Send a `window/showMessage` at warning level.
    fn show_warning(&self, message: &str) {
        let notification = lsp_server::Notification {
            method: lsp_types::notification::ShowMessage::METHOD.to_string(),
            params: serde_json::json!({
                "type": lsp_types::MessageType::WARNING,
                "message": message,
            }),
        };
        let _ = self
            .connection
            .sender
            .send(Message::Notification(notification));
    }

    /// Send a `window/logMessage` at warning level.
    fn log_warning(&self, message: &str) {
        let notification = lsp_server::Notification {
            method: lsp_types::notification::LogMessage::METHOD.to_string(),
            params: serde_json::json!({
                "type": lsp_types::MessageType::WARNING,
                "message": message,
            }),
        };
        let _ = self
            .connection
            .sender
            .send(Message::Notification(notification));
    }

    /// The next workspace pass looks at the changed files again. When a file came
    /// or went, it walks for its files and does not keep the list of the pass
    /// before.
    fn note_watched_changes(&mut self, params: &DidChangeWatchedFilesParams, changed: &[PathBuf]) {
        self.recheck_for_rcode(params, std::time::Instant::now());
        let came_or_went = params.changes.iter().any(|event| {
            matches!(
                event.typ,
                lsp_types::FileChangeType::CREATED | lsp_types::FileChangeType::DELETED
            )
        });
        self.host.with(|sessions| {
            if let Some(session) = sessions.get_mut(&self.session_root) {
                for path in changed {
                    session.note_path_changed(path);
                }
                if came_or_went {
                    session.note_files_changed();
                }
            }
        });
    }

    /// React to `workspace/didChangeWatchedFiles`: `.df` changes hot-reload the
    /// schema (R16); `oxabl.toml` changes re-resolve include paths + `[lint]`
    /// config (R17); `*.i` changes re-trigger the buffers that depend on them
    /// (R17); a **root source file** or include change invalidates that one
    /// file's index inputs (R10). Re-triggering bumps the buffer's salsa input so the coarse
    /// expansion memo recomputes and re-reads the changed file.
    ///
    /// The caller has dropped the events for files the session does not read
    /// (`drop_unread_events`, see [`watch_scope`]): another workspace
    /// folder's files, which the client's globs also match, cost nothing.
    fn handle_watched_files(&mut self, params: DidChangeWatchedFilesParams) {
        self.outlines.invalidate_includes();
        let now = std::time::Instant::now();
        let changed: Vec<PathBuf> = params
            .changes
            .iter()
            .filter_map(|event| uri_to_path(&event.uri))
            .collect();
        if let Some(bases) = self
            .host
            .with(|sessions| Some(sessions.get(&self.session_root)?.completion_bases()))
        {
            bases.forget_listings(&changed);
            let (gone, changed) = class_file_events(&params);
            if !gone.is_empty() {
                bases.forget_classes(&gone);
            }
            if !changed.is_empty() {
                bases.refresh_classes(&changed);
            }
        }
        // A file on disk changed: no session generation says so.
        self.reference_cache.clear();
        self.forget_df_folds(&changed);
        self.note_watched_changes(&params, &changed);
        oxabl_daemon::hierarchy::forget_subtype_index(&self.host, &self.session_root);
        let mut schema_changed = false;
        let mut config_changed = false;
        let mut changed_includes: Vec<PathBuf> = Vec::new();
        let mut changed_sources: Vec<PathBuf> = Vec::new();

        for event in &params.changes {
            let Some(path) = uri_to_path(&event.uri) else {
                continue;
            };
            let ext = path.extension().and_then(|e| e.to_str());
            if ext.is_some_and(|e| e.eq_ignore_ascii_case("df")) {
                schema_changed = true;
            } else if self.watch_scope.is_config(&path) {
                config_changed = true;
            } else if ext == Some("i") {
                changed_includes.push(path);
            } else if oxabl_workspace::is_root_file(&path) {
                // The four pre-existing branches are unchanged and still match
                // first: `.i` is never a root file, and neither is a `.df` or a
                // `.toml`, so nothing that used to dispatch one way now dispatches
                // the other.
                changed_sources.push(path);
            }
        }

        // Both events re-resolve the one configuration from the anchor, because
        // there is only one resolution to re-run: a `.df` change reloads the
        // schema by re-reading the config that names it (R16), and an
        // `oxabl.toml` change re-reads include paths, lint severities, style, and
        // the schema together (R17). Re-resolving on a `.df` change costs one
        // extra `oxabl.toml` read on a save-rate event, and buys the server a
        // single config path instead of a second schema-only loader.
        if config_changed || schema_changed {
            if let Some(anchor) = self.workspace_anchor.clone() {
                self.resolve_config_from(&anchor);
            }
            // Bump the config revision so the diagnostics query recomputes with
            // the new configuration (it is db state, not a salsa input, so it
            // would not otherwise invalidate — and re-triggering the buffer alone
            // backdates through the unchanged expansion).
            self.bump_config_revision();
        }

        if config_changed {
            // The re-trigger (set_text) additionally re-reads includes for a
            // changed PROPATH.
            self.retrigger_all(now);
        } else if schema_changed {
            // A changed schema cannot change any expansion, so re-reading
            // includes would be waste: the revision bump already invalidated the
            // collect phase for every buffer (R16). Just schedule the republish.
            for uri in self.open_uris() {
                self.debouncer.schedule(uri, now);
            }
        }

        // Idle include changes: re-trigger only buffers that depend on them.
        if !config_changed {
            for inc in &changed_includes {
                for uri in self.buffers_depending_on(inc) {
                    self.retrigger(&uri, now);
                }
            }
        }

        // A root changed on disk changes the includes analysed in it.
        for source in &changed_sources {
            for uri in self.buffers_depending_on(source) {
                self.debouncer.schedule(uri, now);
            }
        }

        // An include can also be what an indexed file's facts were read through.
        changed_sources.extend(changed_includes);
        self.invalidate_indexed_sources(&changed_sources, now);
    }

    /// R-code that came or went can make a class listing whole or short, and no
    /// buffer depends on it: analyse every open buffer again.
    fn recheck_for_rcode(&mut self, params: &DidChangeWatchedFilesParams, now: std::time::Instant) {
        if rcode_came_or_went(params) {
            for uri in self.open_uris() {
                self.debouncer.schedule(uri, now);
            }
        }
    }

    /// Keep the events for files the session reads (see [`watch_scope`]). The
    /// client's globs match every workspace folder, so the others' events reach
    /// this server too.
    fn drop_unread_events(&self, params: &mut DidChangeWatchedFilesParams) {
        params.changes.retain(|event| {
            uri_to_path(&event.uri).is_none_or(|path| !self.watch_scope.is_unread_toml(&path))
        });
        if self.watch_scope.keeps_all() {
            return;
        }
        // No session means nothing was read: keep every event, and make no
        // session here.
        let Some(index) = self.host.with(|sessions| {
            sessions
                .get(&self.session_root)
                .map(|session| std::sync::Arc::clone(&session.database().config().index))
        }) else {
            return;
        };
        // What the session has read, collected on the first event that no place
        // holds: open buffers and the directories they sit in, and their includes.
        let mut known: Option<std::collections::HashSet<PathBuf>> = None;
        let mut directories = HashMap::new();
        params.changes.retain(|event| {
            let Some(path) = uri_to_path(&event.uri) else {
                return false;
            };
            self.watch_scope
                .keeps(&path, &mut directories, &mut |candidate| {
                    let known = known.get_or_insert_with(|| self.read_paths());
                    index.has_read(candidate)
                        || known.contains(candidate)
                        || candidate.parent().is_some_and(|dir| known.contains(dir))
                })
        });
    }

    /// The open buffers, the directories they sit in, and the includes they read,
    /// each as written and with the links resolved.
    fn read_paths(&self) -> std::collections::HashSet<PathBuf> {
        let mut paths = std::collections::HashSet::new();
        let mut add = |path: PathBuf| {
            if let Ok(real) = oxabl_common::canonical_path(&path) {
                paths.insert(real);
            }
            paths.insert(path);
        };
        for uri in self.documents.uris() {
            if let Some(path) = uri_to_path(uri) {
                if let Some(dir) = path.parent() {
                    add(dir.to_path_buf());
                }
                add(path);
            }
        }
        for dependencies in self.dependencies.values() {
            for path in dependencies {
                add(path.clone());
            }
        }
        paths
    }

    /// Invalidate the index inputs for changed workspace source files, and
    /// schedule the open buffers to republish (R10).
    ///
    /// # Why this is a bump and not a re-trigger
    ///
    /// An `.i` change has to force the *expansion* to re-read the file, which
    /// salsa cannot know about — hence `retrigger`'s `set_text` and the server's
    /// hand-rolled include→buffer map. A workspace source file is different: it is
    /// reached through a per-file salsa input, so bumping that one input
    /// invalidates precisely the queries that read it and, transitively, exactly
    /// the buffers that consulted it. Re-triggering here would be strictly worse —
    /// `set_text` invalidates a buffer's whole expansion, including for buffers
    /// that never looked at the changed file.
    ///
    /// # Why every open buffer is scheduled, not just the dependents
    ///
    /// Salsa's dependency graph is already the reverse index, and it is an *exact*
    /// one; a second, server-side map of cross-file edges could only ever be an
    /// approximation of it, and the failure mode of an approximation here is the
    /// silent one — a missed edge means a buffer quietly serving stale
    /// diagnostics. So the scheduling is deliberately coarse and the *answer* is
    /// precise: a buffer that consulted the changed file re-executes, and a buffer
    /// that did not has its memo validated and republishes an identical set. The
    /// early-out below keeps even that off the table for the overwhelmingly common
    /// case — a file no lookup has ever reached cannot be anyone's dependency, so
    /// nothing is scheduled at all.
    fn invalidate_indexed_sources(&mut self, changed: &[PathBuf], now: std::time::Instant) {
        let any = self.host.with(|sessions| {
            let session = sessions.for_root(&self.session_root);
            let index = std::sync::Arc::clone(&session.database().config().index);
            let mut any = false;
            for path in changed {
                // Both spellings, because a watcher's URI and the path the index
                // search resolved need not agree on symlinks or `.` components — the
                // same reason `buffers_depending_on` canonicalizes.
                any |= index.bump(session.database_mut(), path);
                if let Ok(canonical) = oxabl_common::canonical_path(path)
                    && canonical != *path
                {
                    any |= index.bump(session.database_mut(), &canonical);
                }
            }
            any
        });
        if !any {
            return;
        }
        for uri in self.open_uris() {
            self.debouncer.schedule(uri, now);
        }
    }

    /// Bump the shared config/schema revision input so the diagnostics query is
    /// invalidated and recomputes with the current (untracked) db config.
    fn bump_config_revision(&mut self) {
        self.host.with(|sessions| {
            sessions.for_root(&self.session_root).bump_schema();
        });
        // The last drop of the bases of the event, and the only requeue: a job
        // that an earlier requeue started would analyse for nothing.
        self.prewarm_open_completion();
    }

    /// Record a buffer's include dependency set, **keeping the previous one when
    /// the computation had no trustworthy answer** (R17).
    ///
    /// `None` arrives from a cancelled snapshot read or a contained panic, and
    /// neither says anything about what the buffer includes. Overwriting with an
    /// empty set would be worse than doing nothing: `buffers_depending_on` would
    /// stop matching this buffer, so editing an `.i` it includes would never
    /// re-trigger it and the file would quietly go stale until edited directly.
    /// The last successful computation's set is still the best information
    /// available, and the next successful one replaces it.
    fn record_dependencies(&mut self, uri: &Uri, dependencies: Option<Vec<PathBuf>>) {
        if let Some(dependencies) = dependencies {
            self.dependencies.insert(uri.clone(), dependencies);
        }
    }

    /// URIs of every buffer whose recorded include dependency set contains
    /// `include` (R17). Compared by canonical path so `.`/symlink components in
    /// a resolved include path don't defeat the match.
    fn buffers_depending_on(&self, include: &Path) -> Vec<Uri> {
        let target =
            oxabl_common::canonical_path(include).unwrap_or_else(|_| include.to_path_buf());
        self.dependencies
            .iter()
            .filter(|(_, deps)| {
                deps.iter().any(|p| {
                    oxabl_common::canonical_path(p)
                        .map(|c| c == target)
                        .unwrap_or_else(|_| p == include)
                })
            })
            .map(|(uri, _)| uri.clone())
            .collect()
    }

    fn open_uris(&self) -> Vec<Uri> {
        self.documents.uris().cloned().collect()
    }

    fn retrigger_all(&mut self, now: std::time::Instant) {
        for uri in self.open_uris() {
            self.retrigger(&uri, now);
        }
    }

    /// Bump a buffer's salsa input to its current text (invalidating the coarse
    /// expansion memo so it re-reads includes) and schedule a recompute.
    fn retrigger(&mut self, uri: &Uri, now: std::time::Instant) {
        if self.documents.get(uri).is_some() {
            self.host.with(|sessions| {
                sessions
                    .for_root(&self.session_root)
                    .retrigger_buffer(uri.as_str());
            });
        }
        self.debouncer.schedule(uri.clone(), now);
    }

    fn config_generation(&self) -> u64 {
        self.host.with(|sessions| {
            sessions
                .get(&self.session_root)
                .map_or(0, |session| session.config_generation())
        })
    }

    fn detach(&mut self) {
        if std::mem::replace(&mut self.detached, true) {
            return;
        }
        self.compile_views.cancel_all();
        self.tool_calls.cancel_all();
        let keys: Vec<String> = self
            .documents
            .uris()
            .map(|uri| uri.as_str().to_string())
            .collect();
        self.host.with(|sessions| {
            let session = sessions.for_root(&self.session_root);
            for key in keys {
                session.close_buffer(&key);
            }
            session.detach(true);
        });
        self.file_watch_ended();
    }

    /// Send a `textDocument/publishDiagnostics` notification.
    fn publish(&self, uri: Uri, diagnostics: Vec<lsp_types::Diagnostic>, version: Option<i32>) {
        let params = PublishDiagnosticsParams {
            uri,
            diagnostics,
            version,
        };
        let notification = lsp_server::Notification {
            method: PublishDiagnostics::METHOD.to_string(),
            params: serde_json::to_value(params).unwrap_or(serde_json::Value::Null),
        };
        let _ = self
            .connection
            .sender
            .send(Message::Notification(notification));
    }

    /// Handle a `textDocument/formatting` request (R2, R4, R6, R7).
    ///
    /// Runs inline on the main loop — single-file formatting is sub-millisecond
    /// and needs no salsa snapshot or debounce round-trip (R7): it reads only the
    /// rope, never the lint pipeline's expansion (KTD1/KTD4 — the formatter must
    /// see raw bytes, and `FormatPipeline` has no way to see anything else). It
    /// also reads no configuration: the style was resolved once, with everything
    /// else, and the handle was built then. A malformed params payload or an
    /// unopened URI both resolve to an empty edit list (`[]`) rather than a
    /// protocol error (R6). The tokenize→parse→format pipeline is panic-guarded
    /// inside the shared `FormatPipeline`.
    ///
    /// With `format` off in `[workspace.features]` the answer is `[]`.
    fn handle_formatting(&self, req: Request) -> Result<()> {
        let edits: Vec<TextEdit> = serde_json::from_value::<DocumentFormattingParams>(req.params)
            .ok()
            .filter(|_| self.features.format)
            .and_then(|params| {
                let uri = params.text_document.uri;
                Some((self.documents.get(&uri)?, uri))
            })
            .map(|(doc, uri)| {
                let text = doc.rope.to_string();
                let unit = self.raw_units().of(&uri, &text);
                crate::formatting::compute_formatting_edits_of(
                    doc,
                    &text,
                    unit.as_deref(),
                    &self.formatter,
                    &self.encoding,
                )
            })
            .unwrap_or_default();
        self.respond(Response::new_ok(req.id, edits))
    }

    /// The reader of the raw units of this session's open buffers.
    pub(crate) fn raw_units(&self) -> RawUnits {
        RawUnits {
            host: self.host.clone(),
            session_root: self.session_root.clone(),
        }
    }

    /// `textDocument/documentSymbol`: the outline of the open buffer's raw
    /// text, from the cache when the version matches. An unopened URI gives
    /// `null`; a contained panic is a request failure, never an empty list.
    fn handle_document_symbol(&mut self, req: Request) -> Result<()> {
        let params = match serde_json::from_value::<DocumentSymbolParams>(req.params) {
            Ok(params) => params,
            Err(error) => {
                return self.respond(Response::new_err(
                    req.id,
                    ErrorCode::InvalidParams as i32,
                    format!("oxabl-lsp: invalid documentSymbol params: {error}"),
                ));
            }
        };
        let uri = params.text_document.uri;
        let Some(doc) = self
            .read_only
            .document(&uri)
            .or_else(|| self.documents.get(&uri))
        else {
            return self.respond(Response::new_ok(req.id, serde_json::Value::Null));
        };
        // The declarations of the includes come from files that the text of a
        // read-only document may not match.
        if self.outline_settings.includes
            && !self.read_only.contains(&uri)
            && self.handle_document_symbol_includes(&req.id, &uri)
        {
            return Ok(());
        }
        let units = self.raw_units();
        let outline = self
            .outlines
            .get_or_compute(&uri, doc.version, || units.outline(&uri, &doc.text()));
        let response = match outline {
            Ok(symbols) => Response::new_ok(
                req.id,
                document_symbol::to_response(
                    symbols,
                    &uri,
                    &doc.rope,
                    &self.encoding,
                    self.hierarchical_symbols,
                ),
            ),
            Err(panic) => Response::new_err(
                req.id,
                ErrorCode::RequestFailed as i32,
                format!("oxabl-lsp: the outline failed: {panic}"),
            ),
        };
        self.respond(response)
    }

    /// `textDocument/foldingRange`: syntax blocks, comments and region markers
    /// of the open buffer's raw text. An unopened URI gives `null`.
    fn handle_folding_range(&mut self, req: Request) -> Result<()> {
        let params = match serde_json::from_value::<FoldingRangeParams>(req.params) {
            Ok(params) => params,
            Err(error) => {
                return self.respond(Response::new_err(
                    req.id,
                    ErrorCode::InvalidParams as i32,
                    format!("oxabl-lsp: invalid foldingRange params: {error}"),
                ));
            }
        };
        let uri = params.text_document.uri;
        let Some(doc) = self
            .read_only
            .document(&uri)
            .or_else(|| self.documents.get(&uri))
        else {
            return self.respond(Response::new_ok(req.id, serde_json::Value::Null));
        };
        let units = self.raw_units();
        let syntax = self
            .syntax
            .get_or_compute(&uri, doc.version, || units.syntax(&uri, &doc.text()));
        let response = match syntax {
            Ok(syntax) => Response::new_ok(
                req.id,
                editor_syntax::folding_ranges(
                    syntax,
                    self.folding_range_limit,
                    &doc.rope,
                    &self.encoding,
                ),
            ),
            Err(panic) => Response::new_err(
                req.id,
                ErrorCode::RequestFailed as i32,
                format!("oxabl-lsp: folding ranges failed: {panic}"),
            ),
        };
        self.respond(response)
    }

    /// `textDocument/selectionRange`: nested source ranges for every requested
    /// position. An unopened URI gives `null`.
    fn handle_selection_range(&mut self, req: Request) -> Result<()> {
        let params = match serde_json::from_value::<SelectionRangeParams>(req.params) {
            Ok(params) => params,
            Err(error) => {
                return self.respond(Response::new_err(
                    req.id,
                    ErrorCode::InvalidParams as i32,
                    format!("oxabl-lsp: invalid selectionRange params: {error}"),
                ));
            }
        };
        let uri = params.text_document.uri;
        let Some(doc) = self
            .read_only
            .document(&uri)
            .or_else(|| self.documents.get(&uri))
        else {
            return self.respond(Response::new_ok(req.id, serde_json::Value::Null));
        };
        let offsets: Vec<u32> = params
            .positions
            .iter()
            .map(|position| {
                crate::position::position_to_byte(&doc.rope, *position, &self.encoding) as u32
            })
            .collect();
        let units = self.raw_units();
        let syntax = self
            .syntax
            .get_or_compute(&uri, doc.version, || units.syntax(&uri, &doc.text()));
        let response = match syntax {
            Ok(syntax) => Response::new_ok(
                req.id,
                editor_syntax::selection_ranges(syntax, &offsets, &doc.rope, &self.encoding),
            ),
            Err(panic) => Response::new_err(
                req.id,
                ErrorCode::RequestFailed as i32,
                format!("oxabl-lsp: selection ranges failed: {panic}"),
            ),
        };
        self.respond(response)
    }

    fn respond(&self, response: Response) -> Result<()> {
        self.connection
            .sender
            .send(Message::Response(response))
            .context("sending LSP response")
    }
}

impl Drop for Server<'_> {
    fn drop(&mut self) {
        self.detach();
    }
}

/// Whether `params` reports r-code created or deleted. The server registers no
/// glob for r-code (a build writes thousands of files), but a client that
/// reports every file sends these events. The listing of an entry holds no
/// r-code (the compiler loads a class from r-code alone, so a directory with
/// r-code and no source is not a whole listing), so such an event drops it.
fn rcode_came_or_went(params: &DidChangeWatchedFilesParams) -> bool {
    params.changes.iter().any(|event| {
        let is_rcode = uri_to_path(&event.uri).is_some_and(|path| {
            path.extension()
                .is_some_and(|ext| ext.eq_ignore_ascii_case("r"))
        });
        is_rcode
            && matches!(
                event.typ,
                lsp_types::FileChangeType::CREATED | lsp_types::FileChangeType::DELETED
            )
    })
}

/// What `params` says of class files for the type listing of completion: the
/// paths created or deleted, which drop what they are under, and the class
/// files changed, which make it stale. R-code created or deleted drops the
/// listings it is under too, and a changed one drops nothing. A path with no extension may be a
/// folder, which a client reports alone when it moves or deletes the folder
/// (or reports nothing for, with a `**/*.cls` glob), so it counts as one.
fn class_file_events(params: &DidChangeWatchedFilesParams) -> (Vec<PathBuf>, Vec<PathBuf>) {
    let (mut gone, mut changed) = (Vec::new(), Vec::new());
    for event in &params.changes {
        let Some(path) = uri_to_path(&event.uri) else {
            continue;
        };
        let (class, rcode) = match path.extension() {
            None => (true, false),
            Some(ext) => (
                ext.eq_ignore_ascii_case("cls"),
                ext.eq_ignore_ascii_case("r"),
            ),
        };
        if !class && !rcode {
            continue;
        }
        match event.typ {
            lsp_types::FileChangeType::CREATED | lsp_types::FileChangeType::DELETED => {
                gone.push(path);
            }
            lsp_types::FileChangeType::CHANGED if class && path.extension().is_some() => {
                changed.push(path);
            }
            _ => {}
        }
    }
    (gone, changed)
}

/// What the analysis of one buffer reads (see [`Server::analysis_inputs`]).
struct AnalysisInputs {
    buffer: oxabl_daemon::db::Buffer,
    snapshot: oxabl_daemon::db::AnalysisDatabase,
    schema: oxabl_daemon::db::SchemaHandle,
    config_generation: u64,
    bases: std::sync::Arc<oxabl_daemon::completion::Bases>,
    /// The workspace root, when the client watches the files.
    watched: Option<PathBuf>,
    path: Option<PathBuf>,
}

/// Analyse `uri` on a thread of its own and send the result tagged with the
/// buffer `version` it read.
fn spawn_analysis(
    tx: crossbeam_channel::Sender<ComputeResult>,
    uri: Uri,
    version: i32,
    inputs: AnalysisInputs,
) {
    let started = oxabl_common::stack::builder().spawn(move || {
        let AnalysisInputs {
            buffer,
            snapshot,
            schema,
            config_generation,
            bases,
            watched,
            path,
        } = inputs;
        // The guard is inside `analyze_guarded` and the gate, so the send
        // below is reached on every path — a panic must not leave this
        // buffer waiting forever on a result that never arrives (R8).
        let mut analysis = analyze_guarded(&snapshot, buffer, schema, uri.as_str());
        let gate = match &mut analysis.diagnostics {
            Some(collected) => listing_gate::gate_diagnostics(
                collected,
                snapshot,
                buffer,
                (
                    path.as_deref(),
                    &listing_gate::Session {
                        bases: &bases,
                        watched: watched.as_deref(),
                    },
                ),
            ),
            None => listing_gate::Listing::Whole,
        };
        // A write cancelled the read of the entries: the result is not final,
        // and no diagnostics gives the `Retry` that analyses the buffer again.
        if gate == listing_gate::Listing::Cancelled {
            analysis.diagnostics = None;
        }
        // A send to a server that has gone fails, and nothing is left to do.
        tx.send(ComputeResult {
            uri,
            version,
            diagnostics: analysis.diagnostics,
            dependencies: analysis.dependencies,
            inactive_regions: analysis
                .inactive_regions
                .map(|regions| regions.iter().map(|span| (span.start, span.end)).collect()),
            panicked: analysis.panicked,
            config_generation,
            listing: gate.pending(&bases),
        })
        .ok();
    });
    if let Err(error) = started {
        // The buffer has no answer until its next edit. The client and the
        // other documents are not harmed.
        oxabl_daemon::stderr::log(&format!("oxabl lsp: cannot start an analysis: {error}"));
    }
}

#[cfg(test)]
mod tests {
    use std::str::FromStr;

    use super::*;

    /// A job that allows no breakaway refuses the first spawn with `ERROR_ACCESS_DENIED`.
    /// The daemon is then started inside the job, and the flag says so.
    #[test]
    fn a_spawn_that_the_job_refuses_is_made_again_without_breakaway() {
        let mut asked = Vec::new();
        let (made, broke_away) = spawn_with_breakaway(|breakaway| {
            asked.push(breakaway);
            if breakaway {
                Err(std::io::Error::from_raw_os_error(ERROR_ACCESS_DENIED))
            } else {
                Ok("process")
            }
        })
        .unwrap();

        assert_eq!((made, broke_away), ("process", false));
        assert_eq!(asked, [true, false]);
    }

    #[test]
    fn a_spawn_that_succeeds_is_made_once_with_breakaway() {
        let mut asked = Vec::new();
        let (_, broke_away) = spawn_with_breakaway(|breakaway| {
            asked.push(breakaway);
            Ok(())
        })
        .unwrap();

        assert!(broke_away);
        assert_eq!(asked, [true]);
    }

    /// Only the refusal of the job is retried. A missing executable fails the same way
    /// without the flag, so the error is the first one, after one try.
    #[test]
    fn any_other_spawn_error_is_returned_after_one_try() {
        let mut tries = 0;
        let error = spawn_with_breakaway(|_| {
            tries += 1;
            Err::<(), _>(std::io::Error::from(std::io::ErrorKind::NotFound))
        })
        .unwrap_err();

        assert_eq!(error.kind(), std::io::ErrorKind::NotFound);
        assert_eq!(tries, 1);
    }

    /// The refusal that the retry made is the second error too: it is not hidden.
    #[test]
    fn a_second_refusal_is_returned() {
        let error = spawn_with_breakaway(|_| {
            Err::<(), _>(std::io::Error::from_raw_os_error(ERROR_ACCESS_DENIED))
        })
        .unwrap_err();

        assert_eq!(error.raw_os_error(), Some(ERROR_ACCESS_DENIED));
    }

    #[cfg(unix)]
    #[test]
    fn the_commands_that_stop_a_daemon_are_kill() {
        assert_eq!(stop_command(7, false), "kill 7");
        assert_eq!(stop_command(7, true), "kill -9 7");
    }

    fn server(connection: &Connection) -> Server<'_> {
        Server::new(
            connection,
            Negotiated {
                options: code_lens::Options {
                    encoding: PositionEncodingKind::UTF8,
                    supported: false,
                    dynamic: false,
                    refresh: false,
                    reference_lenses: false,
                },
                completion: completion::Options::default(),
                inlay: inlay_hint::Options::from_client(&Default::default(), None),
                semantic: semantic_tokens::Options::from_client(&Default::default(), None),
                outline: outline_includes::Settings::default(),
                hierarchical_symbols: false,
                plain: navigation::PlainText::default(),
                inactive_regions: false,
                related_information: false,
                code_action_literals: false,
                edit_support: EditSupport::default(),
                folding_range_limit: None,
                work_done_progress: false,
                watches_files: false,
                client_root: None,
            },
            std::time::Duration::from_millis(10),
            None,
            anchor_or_current_dir(None),
            SessionHost::new(),
        )
    }

    /// The regression a cancellation used to cause (R17): `buffer_dependencies`
    /// had no `Cancelled::catch`, so a concurrent write turned into a contained
    /// panic, the result carried an *empty* dependency set, and the buffer was
    /// recorded as depending on nothing. From then on `buffers_depending_on`
    /// never matched it, so editing an `.i` it includes stopped re-triggering it
    /// and the file went stale until edited directly.
    ///
    /// A cancelled computation now reports `None`, and the previously-recorded
    /// set must survive it.
    #[test]
    fn a_cancelled_computation_keeps_the_recorded_dependency_set() {
        let (connection, _client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 1, "MESSAGE \"hi\".\n");
        let include = PathBuf::from("/w/decls.i");
        server.record_dependencies(&uri, Some(vec![include.clone()]));

        // What a cancelled run delivers: no diagnostics, no dependency set.
        server.handle_result(ComputeResult {
            uri: uri.clone(),
            version: 1,
            diagnostics: None,
            dependencies: None,
            inactive_regions: None,
            panicked: false,
            config_generation: 0, // no configuration is resolved in this test
            listing: None,
        });

        assert_eq!(
            server.dependencies.get(&uri),
            Some(&vec![include.clone()]),
            "a cancellation must not erase the buffer's watcher registration"
        );
        assert_eq!(
            server.buffers_depending_on(&include),
            vec![uri],
            "and the include must still match the buffer"
        );
    }

    /// The other half of the contract: a *successful* computation still replaces
    /// the recorded set, including with an empty one — a file that no longer
    /// includes anything must stop matching its old includes.
    #[test]
    fn a_successful_computation_replaces_the_recorded_dependency_set() {
        let (connection, _client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 1, "MESSAGE \"hi\".\n");
        let include = PathBuf::from("/w/decls.i");
        server.record_dependencies(&uri, Some(vec![include.clone()]));

        server.record_dependencies(&uri, Some(Vec::new()));

        assert_eq!(server.dependencies.get(&uri), Some(&Vec::new()));
        assert!(
            server.buffers_depending_on(&include).is_empty(),
            "an empty set is a real answer and must take effect"
        );
    }

    /// Salsa cancellation is **global**: a write to buffer A's input flags every
    /// live snapshot, so an edit in A cancels B's in-flight computation even
    /// though B did not change. B's timer was consumed when its worker was
    /// spawned, so without an explicit reschedule the cancelled result is simply
    /// dropped and B keeps showing pre-edit diagnostics until it is touched
    /// again. The cancelled arm must re-arm the timer.
    #[test]
    fn a_cancelled_computation_reschedules_the_recompute() {
        let (connection, _client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 1, "MESSAGE \"hi\".\n");
        assert!(server.debouncer.next_deadline().is_none());

        server.handle_result(ComputeResult {
            uri: uri.clone(),
            version: 1,
            diagnostics: None,
            dependencies: None,
            inactive_regions: None,
            panicked: false,
            config_generation: 0, // no configuration is resolved in this test
            listing: None,
        });

        assert!(
            server.debouncer.next_deadline().is_some(),
            "a cancelled computation must re-arm the buffer's debounce timer"
        );
    }

    /// The other side of that arm: a *contained panic* also arrives as absent
    /// diagnostics, and rescheduling it would spin the file forever — a panic is
    /// deterministic in the buffer's text, so every retry panics again. Only a
    /// cancellation is retried.
    #[test]
    fn a_contained_panic_does_not_reschedule() {
        let (connection, _client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 1, "MESSAGE \"hi\".\n");

        server.handle_result(ComputeResult {
            uri: uri.clone(),
            version: 1,
            diagnostics: None,
            dependencies: None,
            inactive_regions: None,
            panicked: true,
            config_generation: 0, // no configuration is resolved in this test
            listing: None,
        });

        assert!(
            server.debouncer.next_deadline().is_none(),
            "a contained panic must not be retried in a loop"
        );
    }

    /// A worker that finished just *before* an `oxabl.toml` change would
    /// otherwise publish one set of diagnostics computed under the old
    /// configuration — severities from the file the user just rewrote. The result
    /// carries the generation it was computed under and is dropped when that has
    /// moved, then recomputed under the current one.
    #[test]
    fn a_result_from_a_superseded_config_is_dropped_and_retried() {
        let (connection, client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 1, "MESSAGE \"hi\".\n");

        let stale = server.config_generation();
        server.install_config(PipelineConfig::default());
        assert_ne!(
            stale,
            server.config_generation(),
            "installing a configuration must move the generation"
        );

        server.handle_result(ComputeResult {
            uri: uri.clone(),
            version: 1,
            diagnostics: Some(oxabl_analyze::CollectedDiagnostics::default()),
            dependencies: None,
            inactive_regions: None,
            panicked: false,
            config_generation: stale,
            listing: None,
        });

        assert!(
            client.receiver.try_recv().is_err(),
            "a result from the old configuration must not be published"
        );
        assert!(
            server.debouncer.next_deadline().is_some(),
            "and the buffer must be recomputed under the new configuration"
        );
    }

    /// The two rules meet here: the generation gate is reached *before* the
    /// absent-diagnostics arm, so a contained panic that happened to land under a
    /// superseded generation was rescheduled by the gate — the one retry `panicked`
    /// exists to prevent, since the panic is deterministic in the buffer's text and
    /// the retry panics again. Dropped, not retried.
    #[test]
    fn a_panic_from_a_superseded_config_is_dropped_and_not_retried() {
        let (connection, client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 1, "MESSAGE \"hi\".\n");

        let stale = server.config_generation();
        server.install_config(PipelineConfig::default());
        assert_ne!(stale, server.config_generation());

        server.handle_result(ComputeResult {
            uri: uri.clone(),
            version: 1,
            diagnostics: None,
            dependencies: None,
            inactive_regions: None,
            panicked: true,
            config_generation: stale,
            listing: None,
        });

        assert!(
            client.receiver.try_recv().is_err(),
            "there is nothing to publish"
        );
        assert!(
            server.debouncer.next_deadline().is_none(),
            "and a panic must not be retried, whichever gate drops it"
        );
    }

    /// The gate must not swallow the ordinary case: a result computed under the
    /// current generation publishes.
    #[test]
    fn a_current_generation_result_publishes() {
        let (connection, client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 1, "MESSAGE \"hi\".\n");

        server.handle_result(ComputeResult {
            uri: uri.clone(),
            version: 1,
            diagnostics: Some(oxabl_analyze::CollectedDiagnostics::default()),
            dependencies: None,
            inactive_regions: None,
            panicked: false,
            config_generation: server.config_generation(),
            listing: None,
        });

        let message = client.receiver.try_recv().expect("a publish was sent");
        match message {
            Message::Notification(n) => assert_eq!(n.method, "textDocument/publishDiagnostics"),
            other => panic!("expected a publish, got {other:?}"),
        }
    }

    /// A superseded result must not reschedule either: the edit that superseded
    /// it already scheduled its own recompute, and re-arming here would only
    /// duplicate that timer.
    #[test]
    fn a_superseded_result_does_not_reschedule() {
        let (connection, _client) = Connection::memory();
        let mut server = server(&connection);
        let uri = Uri::from_str("file:///main.p").unwrap();
        server.documents.open(uri.clone(), 2, "MESSAGE \"hi\".\n");

        server.handle_result(ComputeResult {
            uri: uri.clone(),
            version: 1,
            diagnostics: None,
            dependencies: None,
            inactive_regions: None,
            panicked: false,
            config_generation: 0, // no configuration is resolved in this test
            listing: None,
        });

        assert!(server.debouncer.next_deadline().is_none());
    }

    /// Discovery has an answer that means "I do not know", and this is what the client
    /// owes it: keep polling, and when the attempts run out, report the cause.
    ///
    /// Two failures used to share this path. A refused registration directory read as
    /// absent, so the client started a rival daemon that walked the same directory and
    /// refused it identically; and whatever the reason, the message the user finally saw
    /// named a two-second timeout — sending them to look at a slow machine when the
    /// answer was a mode bit on a directory the error never mentioned.
    ///
    /// The wait is the real one, so the loop's give-up path is exercised as it ships.
    #[cfg(unix)]
    #[test]
    fn a_client_that_cannot_read_the_registration_gives_up_naming_the_cause() {
        use std::os::unix::fs::PermissionsExt;

        // The base-directory variables are process-wide, so this serialises against
        // itself; no other test in this binary reads them.
        static ENVIRONMENT: std::sync::Mutex<()> = std::sync::Mutex::new(());
        let _guard = ENVIRONMENT
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());

        // Every base variable, not just the cache one: the registration directory now
        // prefers `XDG_RUNTIME_DIR`, so redirecting `XDG_CACHE_HOME` alone would leave
        // this test reading the developer's real runtime directory.
        const BASE_VARIABLES: [&str; 3] = ["XDG_RUNTIME_DIR", "XDG_CACHE_HOME", "HOME"];

        let base = tempfile::tempdir().expect("a base directory");
        let workspace = tempfile::tempdir().expect("a workspace root");
        // A registration directory the daemon would never have created: every poll
        // refuses it, so discovery is undecided on every pass and never absent.
        let dir = base.path().join("oxabl").join("daemon");
        std::fs::create_dir_all(&dir).expect("a registration directory");
        std::fs::set_permissions(&dir, PermissionsExt::from_mode(0o755)).expect("widen it");
        let previous: Vec<_> = BASE_VARIABLES
            .iter()
            .map(|name| (*name, std::env::var_os(name)))
            .collect();
        // SAFETY: the lock above makes this the only thread mutating the environment.
        unsafe {
            for name in BASE_VARIABLES {
                std::env::set_var(name, base.path());
            }
        }

        let (editor, _client) = Connection::memory();
        let mut progress = StartProgress::new(&editor, &InitializeParams::default(), START_LIMIT);
        let outcome = find_or_start_daemon(workspace.path(), &mut Vec::new(), &mut progress);

        unsafe {
            for (name, value) in previous {
                match value {
                    Some(value) => std::env::set_var(name, value),
                    None => std::env::remove_var(name),
                }
            }
        }

        let message = outcome
            .expect_err("a client that never gets an answer must fail rather than connect")
            .to_string();
        assert!(
            message.contains(&dir.display().to_string()),
            "the give-up must name the cause it kept seeing, not only the timeout: \
             {message}"
        );
        assert_eq!(
            std::fs::read_dir(&dir)
                .expect("the refused directory")
                .count(),
            0,
            "and an answer that proves nothing must not have started a daemon"
        );
    }
}
