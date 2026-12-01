//! `textDocument/prepareRename` and `textDocument/rename`. See
//! `docs/design/rename.md`.
//!
//! Both run on a worker thread as find references does: they can wait for a
//! workspace pass, and `$/cancelRequest` stops them. A rename that is not safe
//! is an error response that names every reason, and makes no edit. The edit
//! carries the version of each open document it changes when the client takes
//! `documentChanges`, so an edit made in between makes the client refuse it.
//! A rename that skipped files that oxabl cannot read logs them each time, and
//! shows a warning once for each connection.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use lsp_server::{Message, Notification, Request};
use lsp_types::notification::Notification as _;
use lsp_types::{
    DocumentChanges, MessageType, OneOf, OptionalVersionedTextDocumentIdentifier,
    PositionEncodingKind, PrepareRenameResponse, RenameOptions, RenameParams, TextDocumentEdit,
    TextDocumentPositionParams, TextEdit, Uri, WorkspaceEdit,
};
use oxabl_daemon::canonical_path;
use oxabl_daemon::references::ReferenceError;
use oxabl_daemon::rename::{Ask, RenameEdits, rename_at};

use crate::references::{Rendered, Ropes, invalid};
use crate::uri::ClientUriMap;
use crate::{Server, uri_to_path};

/// The `renameProvider` capability: the client asks `prepareRename` first.
pub(crate) fn capability() -> OneOf<bool, RenameOptions> {
    OneOf::Right(RenameOptions {
        prepare_provider: Some(true),
        work_done_progress_options: Default::default(),
    })
}

/// Whether a connection was shown the warning about skipped files. Each
/// rename logs them; a warning that every rename showed would be noise.
#[derive(Clone, Default)]
pub(crate) struct SkipsShown(Arc<AtomicBool>);

impl SkipsShown {
    /// True the first time only.
    fn first(&self) -> bool {
        !self.0.swap(true, Ordering::Relaxed)
    }
}

/// The reasons of a refusal as one message.
fn refusal(old: &str, reasons: &[String]) -> ReferenceError {
    ReferenceError::Refused(format!("cannot rename {old}: {}", reasons.join("; ")))
}

/// What a client gets for a rename: the files, each with its edits and the
/// version of its open document, and the include files that change.
struct Planned {
    files: Vec<(Uri, Option<i32>, Vec<TextEdit>)>,
    includes: Vec<String>,
}

fn plan(
    edits: &RenameEdits,
    new_name: &str,
    versions: &HashMap<PathBuf, i32>,
    (encoding, uris): (&PositionEncodingKind, &ClientUriMap),
) -> Result<Planned, String> {
    let mut ropes = Ropes::new(&edits.texts);
    let mut planned = Planned {
        files: Vec::new(),
        includes: Vec::new(),
    };
    for (path, spans) in &edits.files {
        let canonical = canonical_path(path);
        let uri = uris
            .uri_for_path(&canonical)
            .ok_or_else(|| format!("{} has no URI", path.display()))?;
        let mut changes = Vec::with_capacity(spans.len());
        for span in spans {
            let range = ropes
                .range(path, *span, encoding)
                .ok_or_else(|| format!("a place in {} cannot be shown", path.display()))?;
            changes.push(TextEdit {
                range,
                new_text: new_name.to_string(),
            });
        }
        if oxabl_workspace::is_include_fragment(&canonical) {
            let name = canonical
                .file_name()
                .map(|n| n.to_string_lossy().into_owned());
            planned.includes.extend(name);
        }
        planned
            .files
            .push((uri, versions.get(&canonical).copied(), changes));
    }
    Ok(planned)
}

/// The edit as the client takes it: `documentChanges` with versions, or `changes`.
fn workspace_edit(files: Vec<(Uri, Option<i32>, Vec<TextEdit>)>, versioned: bool) -> WorkspaceEdit {
    if versioned {
        let edits = files
            .into_iter()
            .map(|(uri, version, edits)| TextDocumentEdit {
                text_document: OptionalVersionedTextDocumentIdentifier { uri, version },
                edits: edits.into_iter().map(OneOf::Left).collect(),
            })
            .collect();
        WorkspaceEdit {
            document_changes: Some(DocumentChanges::Edits(edits)),
            ..WorkspaceEdit::default()
        }
    } else {
        WorkspaceEdit {
            changes: Some(
                files
                    .into_iter()
                    .map(|(uri, _, edits)| (uri, edits))
                    .collect(),
            ),
            ..WorkspaceEdit::default()
        }
    }
}

/// The range and text of the name at `offset` of `asked`, from the edits.
fn prepared(
    edits: &RenameEdits,
    (asked, offset): (&Path, u32),
    encoding: &PositionEncodingKind,
) -> Rendered {
    let mut ropes = Ropes::new(&edits.texts);
    let here = edits.files.iter().find_map(|(path, spans)| {
        if canonical_path(path) != asked {
            return None;
        }
        let span = spans
            .iter()
            .find(|span| span.start <= offset && offset <= span.end)?;
        Some((path, *span))
    });
    let Some((path, span)) = here else {
        return Ok((serde_json::Value::Null, 0));
    };
    let Some(range) = ropes.range(path, span, encoding) else {
        return Ok((serde_json::Value::Null, 0));
    };
    let placeholder = edits
        .texts
        .get(path)
        .and_then(|text| text.get(span.start as usize..span.end as usize))
        .unwrap_or(&edits.old_name)
        .to_string();
    let response = PrepareRenameResponse::RangeWithPlaceholder { range, placeholder };
    Ok((serde_json::to_value(response)?, 0))
}

impl Server<'_> {
    pub(crate) fn handle_prepare_rename(&mut self, req: Request) -> anyhow::Result<()> {
        let params: TextDocumentPositionParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let Some((root, file, offset)) = self.cursor(&req.id, &params)? else {
            return Ok(());
        };
        let log_sender = self.connection.sender.clone();
        self.spawn_answer(
            req.id,
            root,
            ("the rename", "references and calls"),
            {
                let file = file.clone();
                move |host, session_root, root, cancel| {
                    let ask = Ask {
                        file: &file,
                        offset,
                        new_name: None,
                    };
                    match rename_at(host, session_root, root, &ask, cancel)? {
                        Ok(edits) => Ok(edits),
                        Err(refused) => {
                            log_blocking_files(&log_sender, &refused.blocking_files);
                            Err(refusal("the name", &refused.reasons))
                        }
                    }
                }
            },
            |_| Vec::new(),
            move |edits: RenameEdits, encoding, _| prepared(&edits, (&file, offset), encoding),
        )
    }

    pub(crate) fn handle_rename(&mut self, req: Request) -> anyhow::Result<()> {
        let params: RenameParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let Some((root, file, offset)) = self.cursor(&req.id, &params.text_document_position)?
        else {
            return Ok(());
        };
        let new_name = params.new_name;
        let versions = self.open_versions();
        let versioned = self.document_changes;
        let sender = self.connection.sender.clone();
        let log_sender = self.connection.sender.clone();
        let skips_shown = self.rename_skips_shown.clone();
        self.spawn_answer(
            req.id,
            root,
            ("the rename", "references and calls"),
            {
                let new_name = new_name.clone();
                move |host, session_root, root, cancel| {
                    let ask = Ask {
                        file: &file,
                        offset,
                        new_name: Some(&new_name),
                    };
                    match rename_at(host, session_root, root, &ask, cancel)? {
                        Ok(edits) => Ok(edits),
                        Err(refused) => {
                            log_blocking_files(&log_sender, &refused.blocking_files);
                            Err(refusal(&format!("to `{new_name}`"), &refused.reasons))
                        }
                    }
                }
            },
            |_| Vec::new(),
            move |edits: RenameEdits, encoding, uris| {
                let planned = plan(&edits, &new_name, &versions, (encoding, uris))
                    .map_err(serde::ser::Error::custom)?;
                if !planned.includes.is_empty() {
                    notify_includes(&sender, &planned.includes);
                }
                if !edits.skipped.is_empty() {
                    notify_skipped(&sender, &edits.skipped, skips_shown.first());
                }
                let edit = workspace_edit(planned.files, versioned);
                Ok((serde_json::to_value(edit)?, 0))
            },
        )
    }

    /// The version of each open document, by canonical path.
    fn open_versions(&self) -> HashMap<PathBuf, i32> {
        self.documents
            .uris()
            .filter_map(|uri| {
                let path = canonical_path(&uri_to_path(uri)?);
                Some((path, self.documents.get(uri)?.version))
            })
            .collect()
    }
}

/// Tell the user that a rename changes include files, so each unit that
/// includes them changes too.
fn notify_includes(sender: &crossbeam_channel::Sender<Message>, includes: &[String]) {
    let message = format!(
        "oxabl: the rename also changes include file(s) {}: every unit that includes them \
         changes too",
        includes.join(", ")
    );
    drop(sender.send(Message::Notification(Notification {
        method: lsp_types::notification::ShowMessage::METHOD.to_string(),
        params: serde_json::json!({"type": MessageType::INFO, "message": message}),
    })));
}

/// Tell the user which files a rename skipped because oxabl cannot read them:
/// the full list in the log at each rename, and a warning that names the first
/// few when `warn` is set.
fn notify_skipped(sender: &crossbeam_channel::Sender<Message>, skipped: &[String], warn: bool) {
    let log = format!(
        "oxabl: the rename skipped {} file(s) that oxabl cannot read in full; a use of the \
         name there is not changed:\n  {}",
        skipped.len(),
        skipped.join("\n  ")
    );
    drop(sender.send(Message::Notification(Notification {
        method: lsp_types::notification::LogMessage::METHOD.to_string(),
        params: serde_json::json!({"type": MessageType::WARNING, "message": log}),
    })));
    if !warn {
        return;
    }
    let shown = oxabl_pipeline::MAX_SHOWN_BLOCKERS;
    let mut named = skipped
        .iter()
        .take(shown)
        .map(String::as_str)
        .collect::<Vec<_>>()
        .join(", ");
    if skipped.len() > shown {
        named.push_str(&format!(", and {} more", skipped.len() - shown));
    }
    let message = format!(
        "oxabl: a rename skips the files that oxabl cannot read in full (encrypted source, or \
         an include that is encrypted or that no include path holds), and does not change a \
         use of the name there. This rename skipped {} file(s): {named}. The output log lists \
         them at each rename; this message shows once.",
        skipped.len()
    );
    drop(sender.send(Message::Notification(Notification {
        method: lsp_types::notification::ShowMessage::METHOD.to_string(),
        params: serde_json::json!({"type": MessageType::WARNING, "message": message}),
    })));
}

/// Write the full list of workspace files that blocked a rename to the
/// language server log channel, so a person can read every file when the
/// refusal message only names the first few.
fn log_blocking_files(sender: &crossbeam_channel::Sender<Message>, blocking: &[String]) {
    if blocking.is_empty() {
        return;
    }
    let message = format!(
        "oxabl: rename blocked by {} workspace file(s):\n  {}",
        blocking.len(),
        blocking.join("\n  ")
    );
    drop(sender.send(Message::Notification(Notification {
        method: lsp_types::notification::LogMessage::METHOD.to_string(),
        params: serde_json::json!({"type": MessageType::WARNING, "message": message}),
    })));
}
