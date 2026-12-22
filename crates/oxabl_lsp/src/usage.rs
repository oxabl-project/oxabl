//! `oxabl/tableUsage`, `oxabl/fieldUsage` and `oxabl/indexUsage`: where the
//! workspace reads and writes a table, a field and the indexes of a table, for
//! a schema view (`docs/design/schema-usage.md`).
//!
//! The answers come from `oxabl_daemon::usage`, the same code the daemon
//! serves to other clients. The first request of a session makes the workspace
//! pass keep its usage rows, and waits for that pass, so each request runs on a
//! thread of its own. A workspace runs at most [`MAX_RUNNING`] such requests at
//! a time, and each has a cancel flag that `$/cancelRequest` and the end of the
//! client set (the machinery of the tool calls).
//!
//! The daemon names a place by a path and a byte span, and a root by a path.
//! This module writes each place as `location: { uri, range }` in the position
//! encoding of the session, and each root as `rootUri`. Every other key is as
//! the daemon sends it. A request the daemon cannot answer (no schema is
//! loaded) is an error response with its reason.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};

use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use lsp_types::PositionEncodingKind;
use oxabl_daemon::{MethodError, SessionHost};
use oxabl_daemon_protocol::{FieldUsageRequest, IndexUsageRequest, Sourced, TableUsageRequest};
use oxabl_pipeline::{TextPosition, TextRange};
use oxabl_workspace::{EncodedFileSystem, FileSystem, SourceDecoding};
use ropey::Rope;
use serde::Serialize;
use serde::de::DeserializeOwned;
use serde_json::{Value, json};

use crate::Server;
use crate::position::byte_to_position;
use crate::tools::{Calls, MAX_RUNNING, Pool, Running, pool};
use crate::uri::ClientUriMap;

pub(crate) const TABLE_METHOD: &str = "oxabl/tableUsage";
pub(crate) const FIELD_METHOD: &str = "oxabl/fieldUsage";
pub(crate) const INDEX_METHOD: &str = "oxabl/indexUsage";

/// The usage requests that run for each workspace root, in this process.
static RUNNING: Pool = pool();

impl Server<'_> {
    /// Answer a usage request on a worker thread.
    pub(crate) fn handle_usage(&mut self, req: Request) {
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

/// Whether `method` is one of the usage requests.
pub(crate) fn is_usage_method(method: &str) -> bool {
    matches!(method, TABLE_METHOD | FIELD_METHOD | INDEX_METHOD)
}

/// What the answer is written with.
pub(crate) struct Render {
    pub encoding: PositionEncodingKind,
    pub uris: ClientUriMap,
    pub decoding: SourceDecoding,
}

/// Answer a usage request on a worker thread. The response goes straight to the
/// client.
pub(crate) fn spawn(
    req: Request,
    (host, root): (SessionHost, PathBuf),
    (calls, sender): (&Calls, crossbeam_channel::Sender<Message>),
    render: Render,
) {
    let id = req.id.clone();
    let method = req.method.clone();
    let params = req.params;
    let Some(running) = Running::start((&RUNNING, "lsp.usage-calls"), &root, &id, calls) else {
        reply(
            &sender,
            Response::new_err(
                id,
                ErrorCode::RequestFailed as i32,
                format!(
                    "oxabl-lsp: this workspace runs the most {method} requests it may at the same \
                     time ({MAX_RUNNING}); wait for one to end"
                ),
            ),
        );
        return;
    };
    let spawned = oxabl_common::stack::builder()
        .name("oxabl-usage".to_string())
        .spawn({
            let sender = sender.clone();
            let id = id.clone();
            move || {
                let response = answer(
                    id,
                    (&method, params),
                    (&host, &root),
                    &running.cancel,
                    &render,
                );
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
                format!("oxabl-lsp: cannot start the usage request: {error}"),
            ),
        );
    }
}

fn reply(sender: &crossbeam_channel::Sender<Message>, response: Response) {
    if sender.send(Message::Response(response)).is_err() {
        oxabl_daemon::stderr::log("oxabl-lsp: the client left before the usage request ended");
    }
}

fn answer(
    id: RequestId,
    (method, params): (&str, Value),
    (host, root): (&SessionHost, &Path),
    cancel: &AtomicBool,
    render: &Render,
) -> Response {
    let answered = oxabl_common::catch_panic(|| ask(method, params, host, root, cancel));
    // A request that the client cancelled has no answer to give, whatever the
    // daemon stopped with.
    if cancel.load(Ordering::Relaxed) {
        return Response::new_err(
            id,
            ErrorCode::RequestCanceled as i32,
            "oxabl-lsp: the usage request was cancelled".to_string(),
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
            format!("oxabl-lsp: the usage request failed: {panic}"),
        ),
    }
}

/// Parse the request and ask the daemon.
fn ask(
    method: &str,
    params: Value,
    host: &SessionHost,
    root: &Path,
    cancel: &AtomicBool,
) -> Result<Sourced<Value>, MethodError> {
    match method {
        TABLE_METHOD => {
            let request: TableUsageRequest = parse(params)?;
            let answer = oxabl_daemon::usage::answer_table_usage(host, root, &request, cancel)?;
            json_of(answer)
        }
        FIELD_METHOD => {
            let request: FieldUsageRequest = parse(params)?;
            let answer = oxabl_daemon::usage::answer_field_usage(host, root, &request, cancel)?;
            json_of(answer)
        }
        INDEX_METHOD => {
            let request: IndexUsageRequest = parse(params)?;
            let answer = oxabl_daemon::usage::answer_index_usage(host, root, &request, cancel)?;
            json_of(answer)
        }
        other => Err(MethodError::unknown_method(other)),
    }
}

fn parse<T: DeserializeOwned>(params: Value) -> Result<T, MethodError> {
    serde_json::from_value(params).map_err(MethodError::invalid_params)
}

/// The daemon's answer as JSON. `None` is a request that the cancel flag
/// stopped: the caller turns that into `RequestCanceled`.
fn json_of<T: Serialize>(answer: Option<Sourced<T>>) -> Result<Sourced<Value>, MethodError> {
    match answer {
        Some(Sourced::Available { value }) => Ok(Sourced::Available {
            value: serde_json::to_value(value).map_err(MethodError::internal)?,
        }),
        Some(Sourced::Unavailable { reason }) => Ok(Sourced::Unavailable { reason }),
        None => Ok(Sourced::unavailable("the request was cancelled")),
    }
}

/// The text of the files an answer places spans in, read once for each file:
/// the open buffer of the editor, else the file on disk.
pub(crate) struct Texts<'a> {
    overlay: HashMap<PathBuf, std::sync::Arc<str>>,
    ropes: HashMap<PathBuf, Option<Rope>>,
    /// The URI of each path an answer names, made once.
    uris: HashMap<PathBuf, Value>,
    client: &'a ClientUriMap,
    decoding: SourceDecoding,
    encoding: &'a PositionEncodingKind,
}

impl Texts<'_> {
    pub(crate) fn uri(&mut self, path: &Path) -> Value {
        if let Some(known) = self.uris.get(path) {
            return known.clone();
        }
        let uri = self
            .client
            .uri_for_path(&oxabl_daemon::canonical_path(path))
            .map_or(Value::Null, |uri| json!(uri.as_str()));
        self.uris.insert(path.to_path_buf(), uri.clone());
        uri
    }

    fn rope(&mut self, path: &Path) -> Option<&Rope> {
        if !self.ropes.contains_key(path) {
            let text = match self.overlay.get(path) {
                Some(text) => Some(text.to_string()),
                None => EncodedFileSystem::new(self.decoding)
                    .read(path)
                    .ok()
                    .map(|text| text.to_string()),
            };
            self.ropes
                .insert(path.to_path_buf(), text.map(|text| Rope::from_str(&text)));
        }
        self.ropes.get(path)?.as_ref()
    }

    pub(crate) fn range(&mut self, path: &Path, start: u32, end: u32) -> Value {
        let encoding = self.encoding.clone();
        let Some(rope) = self.rope(path) else {
            return Value::Null;
        };
        let position = |offset: u32| {
            let at = byte_to_position(rope, offset as usize, &encoding);
            TextPosition {
                line: at.line,
                character: at.character,
            }
        };
        serde_json::to_value(TextRange {
            start: position(start),
            end: position(end),
        })
        .unwrap_or(Value::Null)
    }
}

fn rendered(mut value: Value, host: &SessionHost, root: &Path, render: &Render) -> Value {
    let mut texts = texts_for(host, root, render);
    place_all(&mut value, &mut texts);
    value
}

/// The texts that an answer of `root` places its spans in.
pub(crate) fn texts_for<'a>(host: &SessionHost, root: &Path, render: &'a Render) -> Texts<'a> {
    let overlay = host.with(|sessions| {
        sessions
            .get(root)
            .map(|session| session.buffer_overlay())
            .unwrap_or_default()
    });
    Texts {
        overlay,
        ropes: HashMap::new(),
        uris: HashMap::new(),
        client: &render.uris,
        decoding: render.decoding,
        encoding: &render.encoding,
    }
}

/// Write each `place` of the daemon as `location`, and each `root` as
/// `rootUri`, everywhere in `value`.
pub(crate) fn place_all(value: &mut Value, texts: &mut Texts<'_>) {
    match value {
        Value::Object(map) => {
            if let Some(place) = map.get("place").cloned()
                && let Some(location) = location_of(&place, texts)
            {
                map.remove("place");
                map.insert("location".to_string(), location);
                if let Some(include) = place.get("include") {
                    map.insert("include".to_string(), include.clone());
                }
            }
            if let Some(Value::String(root)) = map.remove("root") {
                let uri = texts.uri(Path::new(&root));
                map.insert("rootUri".to_string(), uri);
            }
            for child in map.values_mut() {
                place_all(child, texts);
            }
        }
        Value::Array(items) => {
            for item in items {
                place_all(item, texts);
            }
        }
        _ => {}
    }
}

fn location_of(place: &Value, texts: &mut Texts<'_>) -> Option<Value> {
    let path = PathBuf::from(place.get("path")?.as_str()?);
    let span = place.get("span")?;
    let start = u32::try_from(span.get("start")?.as_u64()?).ok()?;
    let end = u32::try_from(span.get("end")?.as_u64()?).ok()?;
    Some(json!({
        "uri": texts.uri(&path),
        "range": texts.range(&path, start, end),
    }))
}
