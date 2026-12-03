//! Read-only documents: the old side of a diff, or any other view of a file that
//! the editor shows from another URI scheme. See
//! `docs/design/read-only-documents.md`.
//!
//! The client announces the file that such a document shows with
//! `oxabl/readOnlyDocument`, before its `textDocument/didOpen`. The server never
//! reads the URI of another scheme to find a path: the query of a `git:` URI is
//! the business of the client that made it.
//!
//! A read-only document is **not** an open buffer. It has no session buffer, no
//! debounce timer, no diagnostics, no quick fix and no include context, and it
//! never appears in the overlay of unsaved text that other analyses read. Its
//! text lives here, and an analysis of it gives that text, for one request, as
//! the unsaved text at the path of its file.

use std::collections::VecDeque;
use std::path::{Path, PathBuf};

use lsp_server::{Request, Response};
use lsp_types::Uri;
use lsp_types::notification::Notification;

use crate::document::{Document, DocumentStore};
use crate::{Server, uri_to_path};

/// The notification that names the file a read-only document shows.
pub(crate) const METHOD: &str = "oxabl/readOnlyDocument";

/// The `experimental` server capability: the server takes `oxabl/readOnlyDocument`.
/// A client that does not see it must send the document of another scheme to no
/// one, because an older server would take it for a buffer. A test build with
/// [`HIDE_VARIABLE`] set says nothing, as an older server does.
pub(crate) fn capability() -> serde_json::Value {
    if oxabl_common::injected_env_flag(HIDE_VARIABLE) {
        return serde_json::Value::Null;
    }
    serde_json::json!({ "readOnlyDocuments": true })
}

/// The test-build variable that hides the capability, so an end-to-end test can
/// run a client against a server that predates read-only documents.
pub(crate) const HIDE_VARIABLE: &str = "OXABL_TEST_HIDE_READ_ONLY";

/// The most read-only documents one client has served at once. A walk through
/// the history of a file opens one old revision after another, and each holds its
/// text. The one announced or asked about the longest time ago stops being served
/// first.
pub(crate) const MAX_SERVED: usize = 32;

/// The most announcements one client keeps. An entry holds a URI and a path and
/// no text, but a limit it must have. The one used the longest time ago leaves
/// first.
pub(crate) const MAX_KNOWN: usize = 1024;

/// The most URIs of left announcements that are still refused as buffers. A
/// document whose announcement left must not become a buffer when its `didOpen`
/// comes late.
pub(crate) const MAX_LEFT: usize = 1024;

const _: () = assert!(MAX_SERVED <= MAX_KNOWN);

/// The requests that a served read-only document answers. Every other
/// `textDocument/*` request about a read-only document gets `null`: no edit, no
/// code action, no diagnostics.
const SERVED: [&str; 7] = [
    "textDocument/semanticTokens/full",
    "textDocument/semanticTokens/full/delta",
    "textDocument/semanticTokens/range",
    "textDocument/documentLink",
    "textDocument/documentSymbol",
    "textDocument/foldingRange",
    "textDocument/selectionRange",
];

/// One announced document.
struct Entry {
    uri: Uri,
    /// The canonical path of the file that the document shows. `None` when the
    /// server does not serve the document: it is still a read-only document, so
    /// it is never taken for a buffer.
    path: Option<PathBuf>,
}

/// The read-only documents of one client, announced or open.
#[derive(Default)]
pub(crate) struct ReadOnly {
    /// The announced documents, the one used the longest time ago first. At most [`MAX_KNOWN`], of which at
    /// most [`MAX_SERVED`] have a path.
    known: VecDeque<Entry>,
    /// The URIs whose announcement left [`known`](Self::known) for the bound. They
    /// stay read-only and unserved until their `didClose`.
    left: VecDeque<Uri>,
    /// The text of the served documents that the client opened.
    texts: DocumentStore,
}

impl ReadOnly {
    /// Record that `uri` is a read-only document that shows the file at `path`,
    /// or that the server does not serve (`None`). Gives the documents that
    /// lost their text or their place, for the caller to forget.
    pub(crate) fn announce(&mut self, uri: Uri, path: Option<PathBuf>) -> Vec<Uri> {
        self.forget(&uri);
        let mut dropped = Vec::new();
        let serves = path.is_some();
        self.known.push_back(Entry { uri, path });
        let served = self
            .known
            .iter()
            .filter(|entry| entry.path.is_some())
            .count();
        if serves && served > MAX_SERVED {
            let oldest = self.known.iter_mut().find(|entry| entry.path.is_some());
            if let Some(oldest) = oldest {
                oldest.path = None;
                self.texts.close(&oldest.uri);
                dropped.push(oldest.uri.clone());
            }
        }
        if self.known.len() > MAX_KNOWN
            && let Some(oldest) = self.known.pop_front()
        {
            self.texts.close(&oldest.uri);
            dropped.push(oldest.uri.clone());
            self.left.push_back(oldest.uri);
            if self.left.len() > MAX_LEFT {
                self.left.pop_front();
            }
        }
        assert!(self.known.len() <= MAX_KNOWN);
        assert!(self.left.len() <= MAX_LEFT);
        assert!(self.texts.len() <= MAX_SERVED);
        dropped
    }

    /// Whether `uri` was announced: it is read-only, served or not.
    pub(crate) fn contains(&self, uri: &Uri) -> bool {
        self.known.iter().any(|entry| entry.uri == *uri) || self.left.contains(uri)
    }

    /// Mark `uri` as used just now. The document that a client still asks about
    /// is the last one to stop being served.
    pub(crate) fn touch(&mut self, uri: &Uri) {
        if let Some(at) = self.known.iter().position(|entry| entry.uri == *uri) {
            let entry = self.known.remove(at);
            self.known.extend(entry);
        }
    }

    /// The path of the file that `uri` shows, when the server serves it.
    pub(crate) fn path(&self, uri: &Uri) -> Option<&Path> {
        self.known
            .iter()
            .find(|entry| entry.uri == *uri)?
            .path
            .as_deref()
    }

    pub(crate) fn document(&self, uri: &Uri) -> Option<&Document> {
        self.path(uri)?;
        self.texts.get(uri)
    }

    /// Keep the text of a served document `uri`. An unserved one keeps none.
    pub(crate) fn open(&mut self, uri: Uri, version: i32, text: &str) {
        if self.path(&uri).is_some() {
            self.texts.open(uri, version, text);
        }
    }

    pub(crate) fn change(
        &mut self,
        uri: &Uri,
        version: i32,
        changes: &[lsp_types::TextDocumentContentChangeEvent],
        encoding: &lsp_types::PositionEncodingKind,
    ) {
        self.texts.change(uri, version, changes, encoding);
    }

    /// Drop `uri`: its announcement and its text.
    pub(crate) fn forget(&mut self, uri: &Uri) {
        self.known.retain(|entry| entry.uri != *uri);
        self.left.retain(|left| left != uri);
        self.texts.close(uri);
    }
}

impl Server<'_> {
    /// The answer for a request about a read-only document that it does not
    /// serve, or whose text has not arrived yet (the client may ask before its
    /// `didOpen` is read): `null`, which the protocol allows for each
    /// `textDocument/*` request. `None` when the request is not about such a
    /// document or it is one that the document serves.
    pub(crate) fn read_only_refusal(&mut self, req: &Request) -> Option<Response> {
        if !req.method.starts_with("textDocument/") {
            return None;
        }
        let uri = uri_of(&req.params)?;
        if !self.read_only.contains(&uri) {
            return None;
        }
        let answered =
            SERVED.contains(&req.method.as_str()) && self.read_only.document(&uri).is_some();
        if answered {
            self.read_only.touch(&uri);
            return None;
        }
        Some(Response::new_ok(req.id.clone(), serde_json::Value::Null))
    }

    /// Whether `not` is a `didOpen`, `didChange`, `didSave` or `didClose` of a
    /// read-only document.
    pub(crate) fn is_read_only_notification(&self, not: &lsp_server::Notification) -> bool {
        use lsp_types::notification::{
            DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, DidSaveTextDocument,
        };
        let document_event = [
            DidOpenTextDocument::METHOD,
            DidChangeTextDocument::METHOD,
            DidSaveTextDocument::METHOD,
            DidCloseTextDocument::METHOD,
        ]
        .contains(&not.method.as_str());
        document_event && uri_of(&not.params).is_some_and(|uri| self.read_only.contains(&uri))
    }

    /// `oxabl/readOnlyDocument`: `{ "uri": …, "path": … }`. The announcement of
    /// a `file:` URI, or of a URI with an open buffer, is ignored: that is a
    /// buffer. Any other announced document is never a buffer. It is served only
    /// when its path is absolute and inside the root the client declared, and the
    /// client's own grammar colours the others.
    pub(crate) fn handle_read_only_announcement(&mut self, params: serde_json::Value) {
        let Some((uri, path)) = announcement(&params) else {
            return;
        };
        let is_file = uri
            .as_str()
            .get(..5)
            .is_some_and(|s| s.eq_ignore_ascii_case("file:"));
        if is_file || self.documents.get(&uri).is_some() {
            return;
        }
        if !path.is_absolute() {
            self.read_only.announce(uri, None);
            return;
        }
        let path = oxabl_daemon::canonical_path(&path);
        let inside = self
            .workspace_root
            .as_ref()
            .is_none_or(|root| path.starts_with(oxabl_daemon::canonical_path(root)));
        for dropped in self.read_only.announce(uri, inside.then_some(path)) {
            self.forget_read_only_caches(&dropped);
            self.note_semantic_version(&dropped, None);
        }
    }

    /// Apply a `didOpen`, `didChange` or `didClose` of a read-only document.
    pub(crate) fn handle_read_only_notification(&mut self, not: lsp_server::Notification) {
        use lsp_types::notification::{
            DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument,
        };
        use lsp_types::{
            DidChangeTextDocumentParams, DidCloseTextDocumentParams, DidOpenTextDocumentParams,
        };
        match not.method.as_str() {
            DidOpenTextDocument::METHOD => {
                let Ok(params) = serde_json::from_value::<DidOpenTextDocumentParams>(not.params)
                else {
                    return;
                };
                let doc = params.text_document;
                // An unserved document keeps nothing.
                let Some(file) = self.read_only.path(&doc.uri).and_then(crate::path_to_uri) else {
                    return;
                };
                self.read_only.open(doc.uri.clone(), doc.version, &doc.text);
                self.forget_read_only_caches(&doc.uri);
                self.note_semantic_version(&doc.uri, Some(doc.version));
                // The configuration of the workspace is that of the file the
                // document shows, as for a buffer of that file.
                self.ensure_config(&file);
            }
            DidChangeTextDocument::METHOD => {
                let Ok(params) = serde_json::from_value::<DidChangeTextDocumentParams>(not.params)
                else {
                    return;
                };
                let uri = params.text_document.uri;
                if self.read_only.document(&uri).is_none() {
                    return;
                }
                let encoding = self.encoding.clone();
                self.read_only.change(
                    &uri,
                    params.text_document.version,
                    &params.content_changes,
                    &encoding,
                );
                self.forget_read_only_caches(&uri);
                self.note_semantic_version(&uri, Some(params.text_document.version));
            }
            DidCloseTextDocument::METHOD => {
                let Ok(params) = serde_json::from_value::<DidCloseTextDocumentParams>(not.params)
                else {
                    return;
                };
                self.read_only.forget(&params.text_document.uri);
                self.forget_read_only_caches(&params.text_document.uri);
                self.note_semantic_version(&params.text_document.uri, None);
            }
            _ => {}
        }
    }

    /// Drop what the server kept for the text of a read-only document.
    fn forget_read_only_caches(&mut self, uri: &Uri) {
        self.outlines.invalidate(uri);
        self.syntax.invalidate(uri);
    }

    /// The document at `uri`, open as a buffer or read-only, with the canonical
    /// path of its file and whether it is read-only. A `file:` URI that is not a
    /// path gives `None`, as does a document that is not open.
    pub(crate) fn viewed(&self, uri: &Uri) -> Option<(&Document, PathBuf, bool)> {
        if let Some(path) = self.read_only.path(uri) {
            let document = self.read_only.document(uri)?;
            return Some((document, path.to_path_buf(), true));
        }
        let path = oxabl_daemon::canonical_path(&uri_to_path(uri)?);
        Some((self.documents.get(uri)?, path, false))
    }
}

fn uri_of(params: &serde_json::Value) -> Option<Uri> {
    params.pointer("/textDocument/uri")?.as_str()?.parse().ok()
}

fn announcement(params: &serde_json::Value) -> Option<(Uri, PathBuf)> {
    let uri = params.get("uri")?.as_str()?.parse().ok()?;
    let path = PathBuf::from(params.get("path")?.as_str()?);
    Some((uri, path))
}
