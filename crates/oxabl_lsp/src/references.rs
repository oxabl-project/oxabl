//! `textDocument/references` and the call hierarchy
//! (`textDocument/prepareCallHierarchy`, `callHierarchy/incomingCalls`,
//! `callHierarchy/outgoingCalls`). See `docs/design/references.md`.
//!
//! Each request runs on a worker thread ([`answer_references`]): it can wait
//! for a workspace pass, and `$/cancelRequest` stops it. An answer that can be
//! short is never shown as a complete one. A call hierarchy answer holds an
//! item named `incomplete` that names every gap, first in the list. A gap of
//! the referent is also sent as a `window/showMessage` warning. A standing gap
//! (the state of the workspace index, a limit of the analysis) is sent as a
//! `window/logMessage` once per session, so it does not interrupt each request.

use std::collections::{HashMap, HashSet};
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use lsp_server::{ErrorCode, Message, Notification, Request, RequestId, Response};
use lsp_types::notification::Notification as _;
use lsp_types::{
    CallHierarchyIncomingCall, CallHierarchyIncomingCallsParams, CallHierarchyItem,
    CallHierarchyOutgoingCall, CallHierarchyOutgoingCallsParams, CallHierarchyPrepareParams,
    Location, MessageType, PositionEncodingKind, Range, ReferenceParams, SymbolKind,
};
use oxabl_daemon::canonical_path;
use oxabl_daemon::references::{
    ReferenceAnswer, ReferenceError, ReferenceQuery, answer_references,
};
use oxabl_pipeline::{CallItem, CallItemKind, Gap, Span};
use serde::{Deserialize, Serialize};

use oxabl_common::test_tally;

use crate::position::{LineStarts, position_to_byte};
use crate::uri::ClientUriMap;
use crate::{Server, uri_to_path};

/// The requests in flight, by id, each with the flag that cancels it, and the
/// standing gaps this session has logged.
#[derive(Clone, Default)]
pub(crate) struct InFlight {
    requests: Arc<Mutex<HashMap<RequestId, Arc<AtomicBool>>>>,
    logged: Arc<Mutex<HashSet<String>>>,
}

impl InFlight {
    pub(crate) fn start(&self, id: &RequestId) -> Arc<AtomicBool> {
        let flag = Arc::new(AtomicBool::new(false));
        self.lock().insert(id.clone(), Arc::clone(&flag));
        flag
    }

    pub(crate) fn finish(&self, id: &RequestId) {
        self.lock().remove(id);
    }

    /// Cancel request `id`, if it is in flight.
    pub(crate) fn cancel(&self, id: &RequestId) {
        if let Some(flag) = self.lock().get(id) {
            flag.store(true, Ordering::Relaxed);
        }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, HashMap<RequestId, Arc<AtomicBool>>> {
        self.requests
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
    }

    /// Whether a standing gap is new to this session, recording it.
    fn first_time(&self, gap: &str) -> bool {
        self.logged
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner())
            .insert(gap.to_string())
    }
}

/// A rendered answer, and how many places it could not show.
pub(crate) type Rendered = serde_json::Result<(serde_json::Value, usize)>;

/// What a call hierarchy item carries back to the server, in `data`.
#[derive(Serialize, Deserialize)]
struct ItemData {
    root: PathBuf,
    path: PathBuf,
    name: String,
    kind: String,
    span: [u32; 2],
    selection: [u32; 2],
    declared: bool,
    unresolved: Option<String>,
}

/// The `data` of the item that says an answer is incomplete.
#[derive(Serialize, Deserialize)]
struct MarkerData {
    incomplete: bool,
}

const KINDS: &[(CallItemKind, &str)] = &[
    (CallItemKind::Program, "program"),
    (CallItemKind::Class, "class"),
    (CallItemKind::Procedure, "procedure"),
    (CallItemKind::Function, "function"),
    (CallItemKind::Method, "method"),
    (CallItemKind::Constructor, "constructor"),
    (CallItemKind::Destructor, "destructor"),
    (CallItemKind::Property, "property"),
    (CallItemKind::Trigger, "trigger"),
    (CallItemKind::External, "external"),
    (CallItemKind::Unresolved, "unresolved"),
    (CallItemKind::Other, "other"),
];

fn kind_name(kind: CallItemKind) -> &'static str {
    KINDS
        .iter()
        .find(|(known, _)| *known == kind)
        .map_or("other", |(_, name)| name)
}

fn symbol_kind(kind: CallItemKind) -> SymbolKind {
    match kind {
        CallItemKind::Program => SymbolKind::FILE,
        CallItemKind::Class => SymbolKind::CLASS,
        CallItemKind::Procedure | CallItemKind::Function | CallItemKind::External => {
            SymbolKind::FUNCTION
        }
        CallItemKind::Method | CallItemKind::Destructor => SymbolKind::METHOD,
        CallItemKind::Constructor => SymbolKind::CONSTRUCTOR,
        CallItemKind::Property => SymbolKind::PROPERTY,
        CallItemKind::Trigger => SymbolKind::EVENT,
        CallItemKind::Unresolved => SymbolKind::NULL,
        CallItemKind::Other => SymbolKind::OBJECT,
    }
}

fn to_data(item: &CallItem) -> ItemData {
    ItemData {
        root: item.root.clone(),
        path: item.path.clone(),
        name: item.name.clone(),
        kind: kind_name(item.kind).to_string(),
        span: [item.span.start, item.span.end],
        selection: [item.selection.start, item.selection.end],
        declared: item.declared,
        unresolved: item.unresolved.clone(),
    }
}

fn from_data(data: ItemData) -> Option<CallItem> {
    let kind = KINDS
        .iter()
        .find(|(_, name)| *name == data.kind)
        .map(|(kind, _)| *kind)?;
    Some(CallItem {
        name: data.name,
        kind,
        detail: None,
        path: data.path,
        span: Span {
            start: data.span[0],
            end: data.span[1],
        },
        selection: Span {
            start: data.selection[0],
            end: data.selection[1],
        },
        root: data.root,
        declared: data.declared,
        unresolved: data.unresolved,
    })
}

/// What a call hierarchy request's item is.
enum Asked {
    Item(CallItem),
    /// The item that says an answer is incomplete: it has no calls.
    Marker,
}

fn asked(item: &CallHierarchyItem) -> Result<Asked, String> {
    let data = item
        .data
        .clone()
        .ok_or_else(|| "the item has no data: it does not come from this server".to_string())?;
    if serde_json::from_value::<MarkerData>(data.clone()).is_ok_and(|marker| marker.incomplete) {
        return Ok(Asked::Marker);
    }
    let data: ItemData = serde_json::from_value(data)
        .map_err(|error| format!("the item's data is not this server's: {error}"))?;
    from_data(data)
        .map(Asked::Item)
        .ok_or_else(|| "the item's data names no known kind".to_string())
}

impl Server<'_> {
    pub(crate) fn handle_references(&mut self, req: Request) -> anyhow::Result<()> {
        let params: ReferenceParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let position = params.text_document_position;
        let Some((root, file, offset)) = self.cursor(&req.id, &position)? else {
            return Ok(());
        };
        let query = ReferenceQuery::References {
            file,
            offset,
            include_declaration: params.context.include_declaration,
        };
        self.spawn_references(
            req.id,
            root,
            query,
            "references",
            |answer, encoding, uris| {
                let wanted = answer.locations.len();
                let found = locations(answer, encoding, uris);
                let dropped = wanted - found.len();
                Ok((serde_json::to_value(found)?, dropped))
            },
        )
    }

    pub(crate) fn handle_prepare_call_hierarchy(&mut self, req: Request) -> anyhow::Result<()> {
        let params: CallHierarchyPrepareParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let position = params.text_document_position_params;
        let Some((root, file, offset)) = self.cursor(&req.id, &position)? else {
            return Ok(());
        };
        let query = ReferenceQuery::Prepare { file, offset };
        self.spawn_references(
            req.id,
            root,
            query,
            "the call hierarchy",
            |answer, encoding, uris| {
                let mut positions = Positions::new(&answer.texts);
                let items: Vec<CallHierarchyItem> = answer
                    .items
                    .iter()
                    .filter_map(|item| render_item(item, &mut positions, encoding, uris))
                    .collect();
                let dropped = answer.items.len() - items.len();
                Ok((
                    serde_json::to_value((!items.is_empty()).then_some(items))?,
                    dropped,
                ))
            },
        )
    }

    pub(crate) fn handle_incoming_calls(&mut self, req: Request) -> anyhow::Result<()> {
        let params: CallHierarchyIncomingCallsParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let item = match asked(&params.item) {
            Ok(Asked::Item(item)) => item,
            Ok(Asked::Marker) => {
                return self.respond(Response::new_ok(req.id, Vec::<()>::new()));
            }
            Err(error) => return self.respond(invalid(req.id, &error)),
        };
        let shown = params.item;
        let root = canonical_path(&item.root);
        let query = ReferenceQuery::Incoming(item);
        self.spawn_references(
            req.id,
            root,
            query,
            "the incoming calls",
            move |answer, encoding, uris| {
                let mut positions = Positions::new(&answer.texts);
                let mut calls: Vec<CallHierarchyIncomingCall> = Vec::new();
                let mut dropped = 0;
                for call in &answer.incoming {
                    let Some(from) = render_item(&call.from, &mut positions, encoding, uris) else {
                        dropped += 1;
                        continue;
                    };
                    let from_ranges: Vec<Range> = call
                        .spans
                        .iter()
                        .filter_map(|span| positions.range(&call.from.path, *span, encoding))
                        .collect();
                    dropped += call.spans.len() - from_ranges.len();
                    calls.push(CallHierarchyIncomingCall { from, from_ranges });
                }
                let gaps = with_dropped(&answer.gaps, dropped);
                if !gaps.is_empty() {
                    calls.insert(
                        0,
                        CallHierarchyIncomingCall {
                            from: marker(&shown, &gaps),
                            from_ranges: Vec::new(),
                        },
                    );
                }
                Ok((serde_json::to_value(calls)?, dropped))
            },
        )
    }

    pub(crate) fn handle_outgoing_calls(&mut self, req: Request) -> anyhow::Result<()> {
        let params: CallHierarchyOutgoingCallsParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let item = match asked(&params.item) {
            Ok(Asked::Item(item)) => item,
            Ok(Asked::Marker) => {
                return self.respond(Response::new_ok(req.id, Vec::<()>::new()));
            }
            Err(error) => return self.respond(invalid(req.id, &error)),
        };
        let shown = params.item;
        let caller = item.path.clone();
        let root = canonical_path(&item.root);
        let query = ReferenceQuery::Outgoing(item);
        self.spawn_references(
            req.id,
            root,
            query,
            "the outgoing calls",
            move |answer, encoding, uris| {
                let mut positions = Positions::new(&answer.texts);
                let mut calls: Vec<CallHierarchyOutgoingCall> = Vec::new();
                let mut dropped = 0;
                for call in &answer.outgoing {
                    let Some(to) = render_item(&call.to, &mut positions, encoding, uris) else {
                        dropped += 1;
                        continue;
                    };
                    let from_ranges: Vec<Range> = call
                        .spans
                        .iter()
                        .filter_map(|span| positions.range(&caller, *span, encoding))
                        .collect();
                    dropped += call.spans.len() - from_ranges.len();
                    calls.push(CallHierarchyOutgoingCall { to, from_ranges });
                }
                let gaps = with_dropped(&answer.gaps, dropped);
                if !gaps.is_empty() {
                    calls.insert(
                        0,
                        CallHierarchyOutgoingCall {
                            to: marker(&shown, &gaps),
                            from_ranges: Vec::new(),
                        },
                    );
                }
                Ok((serde_json::to_value(calls)?, dropped))
            },
        )
    }

    /// The unit to analyse, the file and the byte offset of a request's
    /// cursor. `None` when the request was already answered with an error.
    pub(crate) fn cursor(
        &mut self,
        id: &RequestId,
        position: &lsp_types::TextDocumentPositionParams,
    ) -> anyhow::Result<Option<(PathBuf, PathBuf, u32)>> {
        let uri = &position.text_document.uri;
        let Some(path) = uri_to_path(uri) else {
            self.respond(invalid(
                id.clone(),
                &format!("{} is not a file", uri.as_str()),
            ))?;
            return Ok(None);
        };
        let Some(document) = self.documents.get(uri) else {
            self.respond(invalid(
                id.clone(),
                &format!("{} is not open", uri.as_str()),
            ))?;
            return Ok(None);
        };
        let offset = position_to_byte(&document.rope, position.position, &self.encoding) as u32;
        let path = canonical_path(&path);
        let root = self
            .contexts
            .selected(uri)
            .cloned()
            .unwrap_or_else(|| path.clone());
        Ok(Some((root, path, offset)))
    }

    /// Answer a references or call hierarchy request on a worker thread. The
    /// response, and a warning when the answer can be incomplete, go straight
    /// to the client.
    fn spawn_references(
        &mut self,
        id: RequestId,
        root: PathBuf,
        query: ReferenceQuery,
        what: &'static str,
        render: impl FnOnce(ReferenceAnswer, &PositionEncodingKind, &ClientUriMap) -> Rendered
        + Send
        + 'static,
    ) -> anyhow::Result<()> {
        self.spawn_answer(
            id,
            root,
            (what, "references and calls"),
            move |host, session_root, root, cancel| {
                answer_references(host, session_root, root, &query, cancel)
            },
            |answer: &ReferenceAnswer| answer.gaps.clone(),
            render,
        )
    }

    /// Run `compute` on a worker thread and send its answer, rendered, as the
    /// response to `id`. A gap of the answer goes to the client as a warning
    /// that says what the answer is (`what`); a standing gap goes once per
    /// session to the log, as a gap of `standing`. Both are in `labels`.
    pub(crate) fn spawn_answer<A: Send + 'static>(
        &mut self,
        id: RequestId,
        root: PathBuf,
        (what, standing): (&'static str, &'static str),
        compute: impl FnOnce(
            &oxabl_daemon::SessionHost,
            &std::path::Path,
            &std::path::Path,
            &AtomicBool,
        ) -> Result<A, ReferenceError>
        + Send
        + 'static,
        gaps_of: impl FnOnce(&A) -> Vec<Gap> + Send + 'static,
        render: impl FnOnce(A, &PositionEncodingKind, &ClientUriMap) -> Rendered + Send + 'static,
    ) -> anyhow::Result<()> {
        let in_flight = self.references.clone();
        let cancel = in_flight.start(&id);
        let host = self.host.clone();
        let session_root = self.session_root.clone();
        let encoding = self.encoding.clone();
        let uris = self.client_uris.clone();
        let sender = self.connection.sender.clone();
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-references".to_string())
            .spawn({
                let sender = sender.clone();
                let id = id.clone();
                let in_flight = in_flight.clone();
                move || {
                    let answered =
                        oxabl_common::catch_panic(|| compute(&host, &session_root, &root, &cancel));
                    in_flight.finish(&id);
                    let response = match answered {
                        Ok(Ok(answer)) => {
                            let gaps = gaps_of(&answer);
                            match render(answer, &encoding, &uris) {
                                Ok((value, dropped)) => {
                                    warn(
                                        &sender,
                                        &in_flight,
                                        what,
                                        standing,
                                        &with_dropped(&gaps, dropped),
                                    );
                                    Response::new_ok(id, value)
                                }
                                Err(error) => Response::new_err(
                                    id,
                                    ErrorCode::InternalError as i32,
                                    format!("oxabl-lsp: cannot render the answer: {error}"),
                                ),
                            }
                        }
                        Ok(Err(error)) => error_response(id, &error, &root),
                        Err(panic) => Response::new_err(
                            id,
                            ErrorCode::InternalError as i32,
                            format!("oxabl-lsp: the analysis failed: {panic}"),
                        ),
                    };
                    let _ = sender.send(Message::Response(response));
                }
            });
        if let Err(error) = spawned {
            self.references.finish(&id);
            return self.respond(Response::new_err(
                id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: cannot start the analysis: {error}"),
            ));
        }
        Ok(())
    }
}

/// The response for a request that ended without an answer.
fn error_response(id: RequestId, error: &ReferenceError, root: &std::path::Path) -> Response {
    let (code, message) = match error {
        ReferenceError::Cancelled => (
            ErrorCode::RequestCanceled,
            "oxabl-lsp: the request was cancelled".to_string(),
        ),
        ReferenceError::Failed(reason) => (
            ErrorCode::RequestFailed,
            format!("oxabl-lsp: {} gives no answer: {reason}", root.display()),
        ),
        ReferenceError::Refused(reason) => {
            (ErrorCode::RequestFailed, format!("oxabl-lsp: {reason}"))
        }
        ReferenceError::Modified => (
            ErrorCode::ContentModified,
            "oxabl-lsp: an edit replaced this analysis".to_string(),
        ),
    };
    Response::new_err(id, code as i32, message)
}

/// `gaps`, and one more when the rendering dropped places.
pub(crate) fn with_dropped(gaps: &[Gap], dropped: usize) -> Vec<Gap> {
    let mut gaps = gaps.to_vec();
    if dropped > 0 {
        gaps.push(Gap::of_referent(format!(
            "{dropped} place(s) are not shown: the text of their file could not be read"
        )));
    }
    gaps
}

/// Tell the user that an answer can be incomplete and why: a gap of this
/// answer as a warning and in the log, a standing gap in the log once per
/// session.
fn warn(
    sender: &crossbeam_channel::Sender<Message>,
    in_flight: &InFlight,
    what: &str,
    standing: &str,
    gaps: &[Gap],
) {
    let send = |method: &str, message: &str| {
        let _ = sender.send(Message::Notification(Notification {
            method: method.to_string(),
            params: serde_json::json!({
                "type": MessageType::WARNING,
                "message": message,
            }),
        }));
    };
    let own: Vec<&str> = gaps
        .iter()
        .filter(|gap| !gap.standing)
        .map(|gap| gap.reason.as_str())
        .collect();
    if !own.is_empty() {
        let message = format!("oxabl: {what} may be incomplete: {}", own.join("; "));
        send(lsp_types::notification::ShowMessage::METHOD, &message);
        send(lsp_types::notification::LogMessage::METHOD, &message);
    }
    log_standing(sender, in_flight, standing, gaps);
}

/// Write each standing gap of `gaps` to the log, once per session.
pub(crate) fn log_standing(
    sender: &crossbeam_channel::Sender<Message>,
    in_flight: &InFlight,
    standing: &str,
    gaps: &[Gap],
) {
    for gap in gaps.iter().filter(|gap| gap.standing) {
        if in_flight.first_time(&gap.reason) {
            let _ = sender.send(Message::Notification(Notification {
                method: lsp_types::notification::LogMessage::METHOD.to_string(),
                params: serde_json::json!({
                    "type": MessageType::WARNING,
                    "message": format!("oxabl: {standing} may be incomplete: {}", gap.reason),
                }),
            }));
        }
    }
}

/// The item that says the answer for `shown` is incomplete, and why.
fn marker(shown: &CallHierarchyItem, gaps: &[Gap]) -> CallHierarchyItem {
    let reasons: Vec<&str> = gaps.iter().map(|gap| gap.reason.as_str()).collect();
    CallHierarchyItem {
        name: "incomplete".to_string(),
        kind: SymbolKind::NULL,
        tags: None,
        detail: Some(reasons.join("; ")),
        uri: shown.uri.clone(),
        range: shown.range,
        selection_range: shown.selection_range,
        data: Some(serde_json::json!({ "incomplete": true })),
    }
}

pub(crate) fn invalid(id: RequestId, message: &str) -> Response {
    Response::new_err(
        id,
        ErrorCode::InvalidParams as i32,
        format!("oxabl-lsp: {message}"),
    )
}

pub(crate) fn locations(
    answer: ReferenceAnswer,
    encoding: &PositionEncodingKind,
    uris: &ClientUriMap,
) -> Vec<Location> {
    locations_with(answer, encoding, uris, &mut LineCache::default())
}

/// [`locations`], with line starts that answers over the same texts share.
pub(crate) fn locations_with(
    answer: ReferenceAnswer,
    encoding: &PositionEncodingKind,
    uris: &ClientUriMap,
    lines: &mut LineCache,
) -> Vec<Location> {
    answer
        .locations
        .iter()
        .filter_map(|target| {
            let uri = uris.uri_for_path(&canonical_path(&target.path))?;
            let range = lines.range(&answer.texts, &target.path, target.span?, encoding)?;
            Some(Location { uri, range })
        })
        .collect()
}

fn render_item(
    item: &CallItem,
    positions: &mut Positions<'_>,
    encoding: &PositionEncodingKind,
    uris: &ClientUriMap,
) -> Option<CallHierarchyItem> {
    let uri = uris.uri_for_path(&canonical_path(&item.path))?;
    let (range, selection_range) = if item.span.end == 0 {
        (Range::default(), Range::default())
    } else {
        (
            positions.range(&item.path, item.span, encoding)?,
            positions.range(&item.path, item.selection, encoding)?,
        )
    };
    Some(CallHierarchyItem {
        name: item.name.clone(),
        kind: symbol_kind(item.kind),
        tags: None,
        detail: item.detail.clone(),
        uri,
        range,
        selection_range,
        data: serde_json::to_value(to_data(item)).ok(),
    })
}

/// Where the lines of answered texts start, found once for each text. The
/// titles of a batch share one, as they list places in the same files.
#[derive(Default)]
pub(crate) struct LineCache(HashMap<PathBuf, (Arc<str>, LineStarts)>);

impl LineCache {
    fn range(
        &mut self,
        texts: &HashMap<PathBuf, Arc<str>>,
        path: &std::path::Path,
        span: Span,
        encoding: &PositionEncodingKind,
    ) -> Option<Range> {
        let text = texts.get(path)?;
        // Another answer can have read the file before or after an edit.
        let held = self
            .0
            .get(path)
            .is_some_and(|(of, _)| Arc::ptr_eq(of, text));
        if !held {
            test_tally::count(test_tally::LINE_STARTS);
            let found = (Arc::clone(text), LineStarts::of(text));
            self.0.insert(path.to_path_buf(), found);
        }
        let (_, lines) = self.0.get(path)?;
        Some(Range::new(
            lines.position(text, span.start as usize, encoding),
            lines.position(text, span.end as usize, encoding),
        ))
    }
}

/// The places of one answer, as lines and columns.
pub(crate) struct Positions<'t> {
    texts: &'t HashMap<PathBuf, Arc<str>>,
    lines: LineCache,
}

impl<'t> Positions<'t> {
    pub(crate) fn new(texts: &'t HashMap<PathBuf, Arc<str>>) -> Self {
        Positions {
            texts,
            lines: LineCache::default(),
        }
    }

    pub(crate) fn range(
        &mut self,
        path: &std::path::Path,
        span: Span,
        encoding: &PositionEncodingKind,
    ) -> Option<Range> {
        self.lines.range(self.texts, path, span, encoding)
    }
}

#[cfg(test)]
mod line_cache_tests {
    use super::*;

    #[test]
    fn line_starts_are_found_once_for_a_text_and_again_for_another() {
        let path = PathBuf::from("a.p");
        let range = |cache: &mut LineCache, texts: &HashMap<PathBuf, Arc<str>>| {
            cache
                .range(
                    texts,
                    &path,
                    Span { start: 4, end: 5 },
                    &PositionEncodingKind::UTF8,
                )
                .expect("the text is held")
                .start
        };
        let first = HashMap::from([(path.clone(), Arc::from("one\ntwo\n"))]);
        let edited = HashMap::from([(path.clone(), Arc::from("o\n\n\ntwo\n"))]);
        let label = "line cache of a.p";
        test_tally::within(
            || label.to_string(),
            || {
                let mut cache = LineCache::default();
                for _ in 0..3 {
                    assert_eq!(range(&mut cache, &first), lsp_types::Position::new(1, 0));
                }
                assert_eq!(range(&mut cache, &edited), lsp_types::Position::new(3, 0));
            },
        );
        let built: usize = test_tally::counts()
            .expect("the test build counts events")
            .into_iter()
            .filter(|(held, event, _)| held == label && *event == test_tally::LINE_STARTS)
            .map(|(.., count)| count)
            .sum();
        assert_eq!(built, 2);
    }
}
