//! `oxabl/whatIf`: the findings of the code under a proposed schema, for a
//! schema view (`docs/design/what-if.md`).
//!
//! The answer comes from `oxabl_daemon::what_if`, the code the daemon serves
//! to other clients. The request waits for the workspace pass and analyses
//! each affected root twice, so it runs on a thread of its own, and a
//! workspace runs one at a time: a second request is refused until the first
//! one answers. `$/cancelRequest` and the end of the client set a cancel flag
//! that the daemon reads before each root.
//!
//! The daemon names a place by a path and a byte span. This module writes each
//! file as `uri`, each finding's span as `range` in the position encoding of
//! the session (in the include file when the finding has a `uri` of its own),
//! each place as `location` and each root as `rootUri`. Every other key is as
//! the daemon sends it. A request the daemon cannot answer (no schema is
//! loaded, the proposal does not load) is an error response with its reason.

use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};

use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use oxabl_daemon::{MethodError, SessionHost};
use oxabl_daemon_protocol::{Sourced, WhatIfRequest};
use serde_json::Value;

use crate::Server;
use crate::tools::{Calls, Pool, Running, pool};
use crate::usage::{Render, Texts, place_all, texts_for};

pub(crate) const METHOD: &str = "oxabl/whatIf";

/// Requests that run for each workspace root at a time.
const MOST_RUNNING: usize = 1;

/// The requests that run for each workspace root, in this process.
static RUNNING: Pool = pool();

impl Server<'_> {
    /// Answer a what-if request on a worker thread.
    pub(crate) fn handle_what_if(&mut self, req: Request) {
        let decoding = self
            .host
            .with(|sessions| {
                sessions
                    .get(&self.session_root)
                    .map(|session| session.database().config().pipeline.decoding)
            })
            .unwrap_or_default();
        let render = Render {
            encoding: self.encoding.clone(),
            uris: self.client_uris.clone(),
            decoding,
        };
        spawn(
            req,
            (self.host.clone(), self.session_root.clone()),
            (&self.tool_calls, self.connection.sender.clone()),
            render,
        );
    }
}

/// Answer a what-if request on a worker thread. The response goes straight to
/// the client.
fn spawn(
    req: Request,
    (host, root): (SessionHost, PathBuf),
    (calls, sender): (&Calls, crossbeam_channel::Sender<Message>),
    render: Render,
) {
    let id = req.id.clone();
    let params = req.params;
    let site = (&RUNNING, "lsp.what-if-calls", MOST_RUNNING);
    let Some(running) = Running::start_most(site, &root, &id, calls) else {
        reply(
            &sender,
            Response::new_err(
                id,
                ErrorCode::RequestFailed as i32,
                "oxabl-lsp: this workspace runs a what-if request already; wait for it to end"
                    .to_string(),
            ),
        );
        return;
    };
    let spawned = oxabl_common::stack::builder()
        .name("oxabl-what-if".to_string())
        .spawn({
            let sender = sender.clone();
            let id = id.clone();
            move || {
                let response = answer(id, params, (&host, &root), &running.cancel, &render);
                // Free the place before the answer, so a client that sends the
                // next request on the answer is not refused.
                drop(running);
                reply(&sender, response);
            }
        });
    if let Err(error) = spawned {
        reply(
            &sender,
            Response::new_err(
                id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: cannot start the what-if request: {error}"),
            ),
        );
    }
}

fn reply(sender: &crossbeam_channel::Sender<Message>, response: Response) {
    if sender.send(Message::Response(response)).is_err() {
        oxabl_daemon::stderr::log("oxabl-lsp: the client left before the what-if request ended");
    }
}

fn answer(
    id: RequestId,
    params: Value,
    (host, root): (&SessionHost, &Path),
    cancel: &AtomicBool,
    render: &Render,
) -> Response {
    let answered = oxabl_common::catch_panic(|| ask(params, host, root, cancel));
    // A request that the client cancelled has no answer to give, whatever the
    // daemon stopped with.
    if cancel.load(Ordering::Relaxed) {
        return Response::new_err(
            id,
            ErrorCode::RequestCanceled as i32,
            "oxabl-lsp: the what-if request was cancelled".to_string(),
        );
    }
    match answered {
        Ok(Ok(Sourced::Available { value })) => {
            Response::new_ok(id, rendered(value, host, root, render))
        }
        Ok(Ok(Sourced::Unavailable { reason })) => Response::new_err(
            id,
            ErrorCode::RequestFailed as i32,
            format!("oxabl-lsp: {reason}"),
        ),
        Ok(Err(error)) => Response::new_err(id, error.code, error.message),
        Err(panic) => Response::new_err(
            id,
            ErrorCode::InternalError as i32,
            format!("oxabl-lsp: the what-if request failed: {panic}"),
        ),
    }
}

/// Parse the request and ask the daemon.
fn ask(
    params: Value,
    host: &SessionHost,
    root: &Path,
    cancel: &AtomicBool,
) -> Result<Sourced<Value>, MethodError> {
    let request: WhatIfRequest =
        serde_json::from_value(params).map_err(MethodError::invalid_params)?;
    match oxabl_daemon::what_if::answer_what_if(host, root, &request, cancel)? {
        Some(Sourced::Available { value }) => Ok(Sourced::Available {
            value: serde_json::to_value(value).map_err(MethodError::internal)?,
        }),
        Some(Sourced::Unavailable { reason }) => Ok(Sourced::Unavailable { reason }),
        None => Ok(Sourced::unavailable("the request was cancelled")),
    }
}

fn rendered(mut value: Value, host: &SessionHost, root: &Path, render: &Render) -> Value {
    let mut texts = texts_for(host, root, render);
    place_all(&mut value, &mut texts);
    place_files(&mut value, &mut texts);
    value
}

/// Write the paths of the answer as URIs and the spans of the findings as
/// ranges.
fn place_files(value: &mut Value, texts: &mut Texts<'_>) {
    if let Some(files) = value.get_mut("files").and_then(Value::as_array_mut) {
        for file in files {
            place_file(file, texts);
        }
    }
    let left = value.get_mut("notAnalysed").and_then(Value::as_array_mut);
    if let Some(left) = left {
        for entry in left {
            if let Some(path) = entry.as_str() {
                *entry = texts.uri(Path::new(path));
            }
        }
    }
}

fn place_file(file: &mut Value, texts: &mut Texts<'_>) {
    let Some(map) = file.as_object_mut() else {
        return;
    };
    let Some(Value::String(path)) = map.remove("path") else {
        return;
    };
    let path = PathBuf::from(path);
    map.insert("uri".to_string(), texts.uri(&path));
    for list in ["added", "removed"] {
        let Some(rows) = map.get_mut(list).and_then(Value::as_array_mut) else {
            continue;
        };
        for row in rows {
            place_row(row, &path, texts);
        }
    }
}

/// A finding: its span is in the include file named by `path`, else in `file`.
fn place_row(row: &mut Value, file: &Path, texts: &mut Texts<'_>) {
    let Some(map) = row.as_object_mut() else {
        return;
    };
    let include = match map.remove("path") {
        Some(Value::String(path)) => Some(PathBuf::from(path)),
        _ => None,
    };
    let in_file = include.as_deref().unwrap_or(file);
    let span = map.remove("span").unwrap_or(Value::Null);
    let bound = |key: &str| {
        span.get(key)
            .and_then(Value::as_u64)
            .and_then(|n| u32::try_from(n).ok())
    };
    if let (Some(start), Some(end)) = (bound("start"), bound("end")) {
        map.insert("range".to_string(), texts.range(in_file, start, end));
    }
    if let Some(include) = include {
        map.insert("uri".to_string(), texts.uri(&include));
    }
}
