//! `oxabl/compileView` and `oxabl/checkSyntax`: the listing, the debug list,
//! the XREF, the preprocessed text and the messages of the compiler for one
//! file, made by a worker that `[build.workers]` starts (`oxabl_build::view`;
//! `docs/design/compile-views.md`).
//!
//! The text that the worker compiles is the open buffer when the file is open,
//! so an unsaved edit is what the compiler sees. The compile runs on a thread
//! of its own, since a worker takes seconds to start, and its answer goes
//! straight to the client. A failure is an error response and never an empty
//! answer that reads as a clean compile.

use std::collections::{BTreeMap, HashMap};
use std::path::{Path, PathBuf};
use std::sync::{Arc, LazyLock, Mutex, PoisonError};

use anyhow::Result;
use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use lsp_types::{Position, Range, Uri};
use oxabl_build::config::{BuildWorkspace, Overlay, OverlayOrigin};
use oxabl_build::error::BuildError;
use oxabl_build::view::{self, Text, ViewKind};
use oxabl_build::worker::Cancel;
use serde::{Deserialize, Serialize};

use crate::uri::ClientUriMap;
use crate::{Server, uri_to_path};

pub(crate) const VIEW_METHOD: &str = "oxabl/compileView";
pub(crate) const SYNTAX_METHOD: &str = "oxabl/checkSyntax";
pub(crate) const COMMAND_METHOD: &str = "oxabl/compileCommand";

/// How many compiles of one workspace run at the same time. Each one starts
/// an AVM, which may take a license seat and database connections.
const MAX_RUNNING: usize = 2;

/// The compiles that run for each workspace root, in this process: the clients
/// of one daemon share them.
static RUNNING: LazyLock<Mutex<HashMap<PathBuf, usize>>> =
    LazyLock::new(|| Mutex::new(HashMap::new()));

/// The compiles of one client that have not answered yet, by request id, so a
/// cancel or the end of the client can stop them.
#[derive(Clone)]
pub(crate) struct Views(Arc<Mutex<HashMap<RequestId, Cancel>>>);

impl Views {
    pub(crate) fn new() -> Views {
        Views(Arc::default())
    }

    /// Stops the compile of request `id`, if it runs.
    pub(crate) fn cancel(&self, id: &RequestId) {
        let found = self
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(id)
            .cloned();
        if let Some(cancel) = found {
            cancel.cancel();
        }
    }

    /// Stops every compile of the client.
    pub(crate) fn cancel_all(&self) {
        let all: Vec<Cancel> = self
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .values()
            .cloned()
            .collect();
        for cancel in all {
            cancel.cancel();
        }
    }
}

/// One running compile: a place of its workspace and an entry of its client.
/// It frees both when it is dropped, also when the compile thread panics.
struct Running {
    root: PathBuf,
    id: RequestId,
    views: Views,
}

impl Running {
    /// Takes a place, or `None` when the workspace runs `MAX_RUNNING` compiles.
    fn start(root: &Path, id: &RequestId, views: &Views, cancel: &Cancel) -> Option<Running> {
        let mut running = RUNNING.lock().unwrap_or_else(PoisonError::into_inner);
        let count = running.entry(root.to_path_buf()).or_insert(0);
        if *count >= MAX_RUNNING {
            return None;
        }
        *count += 1;
        views
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .insert(id.clone(), cancel.clone());
        Some(Running {
            root: root.to_path_buf(),
            id: id.clone(),
            views: views.clone(),
        })
    }
}

impl Drop for Running {
    fn drop(&mut self) {
        self.views
            .0
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .remove(&self.id);
        let mut running = RUNNING.lock().unwrap_or_else(PoisonError::into_inner);
        if let Some(count) = running.get_mut(&self.root) {
            *count = count.saturating_sub(1);
            if *count == 0 {
                running.remove(&self.root);
            }
        }
    }
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Params {
    text_document: lsp_types::TextDocumentIdentifier,
    /// `listing`, `debug-list`, `xref`, `xref-xml` or `preprocess`; none for
    /// check syntax.
    view: Option<String>,
}

#[derive(Serialize)]
struct CompilerMessage {
    severity: &'static str,
    /// `0` when the compiler gives no number.
    number: u32,
    /// The file as the workspace names it.
    file: String,
    /// The place of the file, `None` when the path has no URI.
    uri: Option<String>,
    /// From 0; a message with no position is at the start of the file.
    range: Range,
    message: String,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Link {
    /// The line of the text, from 0.
    output_line: u32,
    uri: Option<String>,
    file: String,
    /// The line of the source file, from 0.
    line: u32,
}

#[derive(Serialize)]
struct Answer {
    unit: String,
    view: &'static str,
    ok: bool,
    /// The text of the view; none for check syntax.
    text: Option<String>,
    messages: Vec<CompilerMessage>,
    links: Vec<Link>,
    notes: Vec<String>,
}

/// The file `file`, root-relative as the view names it, as a URI in the words
/// of the client (`uris`): the drive spelling of the client, and the root as it
/// declared it.
///
/// `Path::join` keeps an absolute `file` as it is, on every system.
fn uri_of((root, uris): (&Path, &ClientUriMap), file: &str) -> Option<String> {
    uris.uri_for_path(&root.join(file))
        .map(|uri| uri.as_str().to_string())
}

fn answer((root, uris): (&Path, &ClientUriMap), done: view::View) -> Answer {
    let messages = done
        .messages
        .iter()
        .map(|message| {
            let line = message.line.saturating_sub(1);
            let column = message.column.saturating_sub(1);
            CompilerMessage {
                severity: message.severity.name(),
                number: message.number,
                file: message.file.clone(),
                uri: uri_of((root, uris), &message.file),
                range: Range::new(Position::new(line, column), Position::new(line, column)),
                message: message.text.clone(),
            }
        })
        .collect();
    let links = done
        .links
        .iter()
        .map(|link| Link {
            output_line: link.output_line,
            uri: uri_of((root, uris), &link.file),
            file: link.file.clone(),
            line: link.line.saturating_sub(1),
        })
        .collect();
    Answer {
        unit: done.unit,
        view: done.kind.name(),
        ok: done.ok,
        text: done.output,
        messages,
        links,
        notes: done.notes,
    }
}

fn overlay() -> Option<Overlay> {
    std::env::var_os("OXABL_BUILD_OVERLAY")
        .filter(|path| !path.is_empty())
        .map(|path| Overlay {
            path: PathBuf::from(path),
            origin: OverlayOrigin::Environment,
        })
}

/// Why a compile gave no answer.
enum Failure {
    /// The client cancelled the request or left.
    Cancelled,
    Failed(String),
}

/// One compile, run on the thread that calls it. A panic anywhere in it is a
/// failure, so the client always gets an answer.
fn compile(
    (root, uris): (&Path, &ClientUriMap),
    file: &Path,
    text: Option<&str>,
    how: (ViewKind, Cancel),
) -> Result<Answer, Failure> {
    oxabl_common::catch_panic(|| compile_unguarded((root, uris), file, text, how))
        .map_err(|panic| Failure::Failed(format!("the compile failed: {panic}")))?
}

fn compile_unguarded(
    (root, uris): (&Path, &ClientUriMap),
    file: &Path,
    text: Option<&str>,
    (kind, cancel): (ViewKind, Cancel),
) -> Result<Answer, Failure> {
    oxabl_common::panic_if_injected("lsp.compile-view", text.unwrap_or_default());
    let workspace = BuildWorkspace::open_with(
        Some(root),
        overlay().as_ref(),
        oxabl_workspace::dlc_sources_from_environment().as_deref(),
    )
    .map_err(|error| Failure::Failed(error.to_string()))?;
    let request = view::Request {
        file,
        text: text.map(Text::Editor),
        kind,
        cancel,
    };
    let done = view::compile_view(&workspace, &request).map_err(|error| match error {
        BuildError::Cancelled => Failure::Cancelled,
        other => Failure::Failed(other.to_string()),
    })?;
    Ok(answer((root, uris), done))
}

#[derive(Serialize)]
struct CommandAnswer {
    /// The worker command the next compile starts; empty when none is configured.
    command: Vec<String>,
    /// The extra environment of that command (`[build.workers].env`), which also
    /// changes what runs, so a client that asks the person lists it.
    env: BTreeMap<String, String>,
}

fn failed(id: RequestId, code: ErrorCode, message: String) -> Response {
    Response::new_err(id, code as i32, format!("oxabl-lsp: {message}"))
}

/// What a request asks, or the error response that says why it cannot.
struct Asked {
    uri: Uri,
    file: PathBuf,
    kind: ViewKind,
}

/// The session root is resolved, and the path the editor opened may go through
/// a linked directory. Only the directory is resolved: a file that is itself a
/// link keeps its place in the workspace.
fn resolved_directory(path: &Path) -> PathBuf {
    match (path.parent(), path.file_name()) {
        (Some(parent), Some(name)) if !parent.as_os_str().is_empty() => {
            oxabl_daemon::canonical_path(parent).join(name)
        }
        _ => oxabl_daemon::canonical_path(path),
    }
}

fn asked(req: &Request) -> Result<Asked, Response> {
    let invalid = |message: String| failed(req.id.clone(), ErrorCode::InvalidParams, message);
    let params: Params = serde_json::from_value(req.params.clone())
        .map_err(|error| invalid(format!("invalid {} params: {error}", req.method)))?;
    let opened = uri_to_path(&params.text_document.uri).ok_or_else(|| {
        invalid(format!(
            "{} is not a file",
            params.text_document.uri.as_str()
        ))
    })?;
    let file = resolved_directory(&opened);
    let kind = match (req.method.as_str(), params.view.as_deref()) {
        (SYNTAX_METHOD, _) => ViewKind::CheckSyntax,
        (_, Some(name)) => ViewKind::parse(name)
            .filter(|kind| *kind != ViewKind::CheckSyntax)
            .ok_or_else(|| invalid(format!("unknown view `{name}`")))?,
        (_, None) => return Err(invalid("a view is needed".to_string())),
    };
    Ok(Asked {
        uri: params.text_document.uri,
        file,
        kind,
    })
}

impl Server<'_> {
    /// Answers `oxabl/compileCommand`: the worker command that a compile of
    /// this workspace starts, read as `compile` reads it (the same overlay),
    /// so a client can tell the person what a compile will run. It starts
    /// nothing.
    pub(crate) fn handle_compile_command(&mut self, req: Request) -> Result<()> {
        let root = self.session_root.clone();
        let response = match BuildWorkspace::open_with(
            Some(&root),
            overlay().as_ref(),
            oxabl_workspace::dlc_sources_from_environment().as_deref(),
        ) {
            Ok(workspace) => Response::new_ok(
                req.id,
                CommandAnswer {
                    command: workspace.settings.worker_command,
                    env: workspace.config.build.workers.env.clone(),
                },
            ),
            Err(error) => failed(req.id, ErrorCode::RequestFailed, error.to_string()),
        };
        self.respond(response)
    }

    /// Answers `oxabl/compileView` and `oxabl/checkSyntax` on a thread. At most
    /// `MAX_RUNNING` compiles of a workspace run at the same time; another
    /// request is refused. `$/cancelRequest` and the end of the client stop a
    /// compile and its AVM.
    pub(crate) fn handle_compile_view(&mut self, req: Request) -> Result<()> {
        let sender = self.connection.sender.clone();
        let asked = match asked(&req) {
            Ok(asked) => asked,
            Err(response) => return self.respond(response),
        };
        let text = self
            .documents
            .get(&asked.uri)
            .map(|document| document.text());
        let root = self.session_root.clone();
        let uris = self.client_uris.clone();
        let id = req.id.clone();
        let cancel = Cancel::new();
        let Some(running) = Running::start(&root, &id, &self.compile_views, &cancel) else {
            return self.respond(failed(
                id,
                ErrorCode::RequestFailed,
                format!(
                    "{MAX_RUNNING} compiles of this workspace are running already; wait for one to end"
                ),
            ));
        };
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-compile-view".to_string())
            .spawn({
                let (sender, id) = (sender.clone(), id.clone());
                move || {
                    let slot = running;
                    let outcome = compile(
                        (&root, &uris),
                        &asked.file,
                        text.as_deref(),
                        (asked.kind, cancel),
                    );
                    // Free the place before the answer, so a client that sends
                    // the next request on the answer is not refused.
                    drop(slot);
                    let response = match outcome {
                        Ok(answer) => Response::new_ok(id, answer),
                        Err(Failure::Cancelled) => failed(
                            id,
                            ErrorCode::RequestCanceled,
                            "the compile was cancelled".to_string(),
                        ),
                        Err(Failure::Failed(message)) => {
                            failed(id, ErrorCode::RequestFailed, message)
                        }
                    };
                    if sender.send(Message::Response(response)).is_err() {
                        oxabl_daemon::stderr::log(
                            "oxabl-lsp: the client left before the compile ended",
                        );
                    }
                    oxabl_common::hold_if_injected(
                        "lsp.compile-view-answered",
                        text.as_deref().unwrap_or_default(),
                    );
                }
            });
        if let Err(error) = spawned {
            return self.respond(failed(
                id,
                ErrorCode::InternalError,
                format!("cannot start the compile: {error}"),
            ));
        }
        Ok(())
    }
}
