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

use std::path::{Path, PathBuf};

use anyhow::Result;
use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use lsp_types::{Position, Range, Uri};
use oxabl_build::config::{BuildWorkspace, Overlay, OverlayOrigin};
use oxabl_build::view::{self, ViewKind};
use oxabl_build::worker::Cancel;
use serde::{Deserialize, Serialize};

use crate::{Server, path_to_uri, uri_to_path};

pub(crate) const VIEW_METHOD: &str = "oxabl/compileView";
pub(crate) const SYNTAX_METHOD: &str = "oxabl/checkSyntax";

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

/// The file `file`, root-relative as the view names it, as a URI.
fn uri_of(root: &Path, file: &str) -> Option<String> {
    let path = match file.starts_with('/') {
        true => PathBuf::from(file),
        false => root.join(file),
    };
    path_to_uri(&path).map(|uri| uri.as_str().to_string())
}

fn answer(root: &Path, done: view::View) -> Answer {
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
                uri: uri_of(root, &message.file),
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
            uri: uri_of(root, &link.file),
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

/// One compile, run on the thread that calls it.
fn compile(root: &Path, file: &Path, text: Option<&str>, kind: ViewKind) -> Result<Answer, String> {
    let workspace = BuildWorkspace::open_with(Some(root), overlay().as_ref())
        .map_err(|error| error.to_string())?;
    let request = view::Request {
        file,
        text,
        kind,
        cancel: Cancel::new(),
    };
    let done = oxabl_common::catch_panic(|| view::compile_view(&workspace, &request))
        .map_err(|panic| format!("the compile failed: {panic}"))?
        .map_err(|error| error.to_string())?;
    Ok(answer(root, done))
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
    // The session root is resolved; the path the editor opened may go through
    // a link.
    let file = oxabl_daemon::canonical_path(&opened);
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
    /// Answers `oxabl/compileView` and `oxabl/checkSyntax` on a thread.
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
        let id = req.id.clone();
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-compile-view".to_string())
            .spawn({
                let (sender, id) = (sender.clone(), id.clone());
                move || {
                    let response = match compile(&root, &asked.file, text.as_deref(), asked.kind) {
                        Ok(answer) => Response::new_ok(id, answer),
                        Err(message) => failed(id, ErrorCode::RequestFailed, message),
                    };
                    if sender.send(Message::Response(response)).is_err() {
                        eprintln!("oxabl-lsp: the client left before the compile ended");
                    }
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
