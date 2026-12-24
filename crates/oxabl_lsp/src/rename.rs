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
    AnnotatedTextEdit, ChangeAnnotation, DocumentChangeOperation, DocumentChanges, MessageType,
    OneOf, OptionalVersionedTextDocumentIdentifier, PositionEncodingKind, PrepareRenameResponse,
    RenameFile, RenameOptions, RenameParams, ResourceOp, TextDocumentEdit,
    TextDocumentPositionParams, TextEdit, Uri, WorkspaceEdit,
};
use oxabl_daemon::canonical_path;
use oxabl_daemon::references::ReferenceError;
use oxabl_daemon::rename::{Ask, RenameEdits, rename_at, rename_schema_object};
use oxabl_pipeline::schema_document::{SchemaObject, name_at};
use serde_json::Value;

use crate::references::{Positions, Rendered, invalid};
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

/// Why a client that cannot move a file gets no rename of a class.
const NO_FILE_RENAME: &str = "the client cannot rename a file: the rename of a class or an \
    interface moves its `.cls` file, which needs `documentChanges` with the `rename` resource \
    operation";

/// The id of the change annotation that a rename of a database table or field
/// puts on the edit of the `.df`.
const ANNOTATION: &str = "oxabl.schema-rename";

/// What a client gets for a rename: the files, each with its edits and the
/// version of its open document, and the include files that change.
struct Planned {
    files: Vec<PlannedFile>,
    includes: Vec<String>,
    /// The file that the rename moves: its URI before and after.
    moved: Option<(Uri, Uri)>,
}

struct PlannedFile {
    uri: Uri,
    version: Option<i32>,
    edits: Vec<TextEdit>,
    /// The file is a `.df` that the rename edits.
    schema: bool,
}

/// The documents the client has open of each file, by canonical path: the URI it
/// opened each with, and its version. A link gives one file two URIs.
type OpenDocuments = HashMap<PathBuf, Vec<(Uri, i32)>>;

/// The URI and the version under which the client has the file open.
fn open_document<'a>(
    open: &'a OpenDocuments,
    canonical: &Path,
) -> Result<Option<&'a (Uri, i32)>, String> {
    match open.get(canonical).map(Vec::as_slice) {
        None => Ok(None),
        Some([document]) => Ok(Some(document)),
        Some(_) => Err(format!(
            "{} is open under two paths: close one of them",
            canonical.display()
        )),
    }
}

fn plan(
    edits: &RenameEdits,
    new_name: &str,
    open: &OpenDocuments,
    (encoding, uris): (&PositionEncodingKind, &ClientUriMap),
) -> Result<Planned, String> {
    let mut positions = Positions::new(&edits.texts);
    let mut planned = Planned {
        files: Vec::new(),
        includes: Vec::new(),
        moved: None,
    };
    if let Some((from, to)) = &edits.moved {
        let uri = |path: &Path| {
            uris.uri_for_path(path)
                .ok_or_else(|| format!("{} has no URI", path.display()))
        };
        // The new file is not there yet, so it takes the folder of the old one.
        let from = canonical_path(from);
        let name = to.file_name().unwrap_or_default();
        planned.moved = Some(match open_document(open, &from)? {
            // The move follows the edit of the open document, so it names the
            // same URI.
            Some((opened, _)) => {
                let path = uri_to_path(opened)
                    .filter(|path| !path.is_symlink())
                    .ok_or_else(|| {
                        format!(
                            "{} is open through a link: open it by its own path",
                            from.display()
                        )
                    })?;
                (opened.clone(), uri(&path.with_file_name(name))?)
            }
            None => (uri(&from)?, uri(&from.with_file_name(name))?),
        });
    }
    for (path, changes) in edits.changes(new_name) {
        let canonical = canonical_path(&path);
        let opened = open_document(open, &canonical)?;
        let uri = match opened {
            Some((opened, _)) => opened.clone(),
            None => uris
                .uri_for_path(&canonical)
                .ok_or_else(|| format!("{} has no URI", path.display()))?,
        };
        let mut text_edits = Vec::with_capacity(changes.len());
        for (span, new_text) in changes {
            let range = positions
                .range(&path, span, encoding)
                .ok_or_else(|| format!("a place in {} cannot be shown", path.display()))?;
            text_edits.push(TextEdit { range, new_text });
        }
        if oxabl_workspace::is_include_fragment(&canonical) {
            let name = canonical
                .file_name()
                .map(|n| n.to_string_lossy().into_owned());
            planned.includes.extend(name);
        }
        let schema = edits
            .schema
            .as_ref()
            .is_some_and(|change| change.df.contains_key(&path));
        planned.files.push(PlannedFile {
            uri,
            version: opened.map(|&(_, version)| version),
            edits: text_edits,
            schema,
        });
    }
    Ok(planned)
}

/// The change annotation of a rename of a database table or field: the label
/// says what was done to the `.df`, the description lists what is not changed,
/// and the edit needs the person's confirmation when a place can name the
/// object at run time.
fn annotation_of(edits: &RenameEdits) -> Option<ChangeAnnotation> {
    let change = edits.schema.as_ref()?;
    let mut description = Vec::new();
    description.extend(change.dynamic_summary());
    for place in &change.dynamic {
        description.push(match place.line {
            Some(line) => format!("{}:{line}: {}", place.path.display(), place.what),
            None => format!("{}: {}", place.path.display(), place.what),
        });
    }
    description.extend(
        change
            .untouched
            .iter()
            .map(|line| format!("not changed: {line}")),
    );
    Some(ChangeAnnotation {
        label: change.summary(&edits.old_name),
        needs_confirmation: Some(change.dynamic_total > 0),
        description: (!description.is_empty()).then(|| description.join("\n")),
    })
}

/// The edit as the client takes it: `documentChanges` with versions, or `changes`.
/// The edit of a `.df` carries `annotation` when the client takes one. A file
/// moves after its text edits, and only a versioned edit can say so.
fn workspace_edit(
    files: Vec<PlannedFile>,
    moved: Option<(Uri, Uri)>,
    versioned: bool,
    annotation: Option<ChangeAnnotation>,
) -> WorkspaceEdit {
    if versioned {
        let annotate = annotation.is_some();
        let edits = files
            .into_iter()
            .map(|file| TextDocumentEdit {
                text_document: OptionalVersionedTextDocumentIdentifier {
                    uri: file.uri,
                    version: file.version,
                },
                edits: file
                    .edits
                    .into_iter()
                    .map(|edit| {
                        if annotate && file.schema {
                            OneOf::Right(AnnotatedTextEdit {
                                text_edit: edit,
                                annotation_id: ANNOTATION.to_string(),
                            })
                        } else {
                            OneOf::Left(edit)
                        }
                    })
                    .collect(),
            })
            .collect::<Vec<_>>();
        let changes = match moved {
            None => DocumentChanges::Edits(edits),
            Some((old_uri, new_uri)) => {
                let rename = ResourceOp::Rename(RenameFile {
                    old_uri,
                    new_uri,
                    options: None,
                    annotation_id: None,
                });
                let edits = edits.into_iter().map(DocumentChangeOperation::Edit);
                let rename = DocumentChangeOperation::Op(rename);
                DocumentChanges::Operations(edits.chain([rename]).collect())
            }
        };
        WorkspaceEdit {
            document_changes: Some(changes),
            change_annotations: annotation
                .map(|annotation| HashMap::from([(ANNOTATION.to_string(), annotation)])),
            ..WorkspaceEdit::default()
        }
    } else {
        WorkspaceEdit {
            changes: Some(
                files
                    .into_iter()
                    .map(|file| (file.uri, file.edits))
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
    let mut positions = Positions::new(&edits.texts);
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
    let Some(range) = positions.range(path, span, encoding) else {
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

/// What the response of a rename needs besides its edits.
struct Render {
    new_name: String,
    open: OpenDocuments,
    versioned: bool,
    annotated: bool,
    sender: crossbeam_channel::Sender<Message>,
    skips_shown: SkipsShown,
}

impl Render {
    /// The workspace edit, and the messages that go with it.
    fn render(
        self,
        edits: &RenameEdits,
        encoding: &PositionEncodingKind,
        uris: &ClientUriMap,
    ) -> Rendered {
        let planned = plan(edits, &self.new_name, &self.open, (encoding, uris))
            .map_err(serde::ser::Error::custom)?;
        if !planned.includes.is_empty() {
            notify_includes(&self.sender, &planned.includes);
        }
        if !edits.skipped.is_empty() {
            notify_skipped(&self.sender, &edits.skipped, self.skips_shown.first());
        }
        if let Some(warning) = edits.run_time_warning() {
            drop(self.sender.send(Message::Notification(Notification {
                method: lsp_types::notification::ShowMessage::METHOD.to_string(),
                params: serde_json::json!({
                    "type": MessageType::WARNING,
                    "message": format!("oxabl: {warning}"),
                }),
            })));
        }
        let annotate = self.annotated && self.versioned;
        if edits.schema.is_some() {
            notify_schema(&self.sender, edits, annotate);
        }
        let annotation = if annotate { annotation_of(edits) } else { None };
        let edit = workspace_edit(planned.files, planned.moved, self.versioned, annotation);
        Ok((serde_json::to_value(edit)?, 0))
    }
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
        let documents = self.open_df_documents();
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
                        documents: &texts_of(&documents),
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
        let render = self.render_of(&new_name);
        let log_sender = self.connection.sender.clone();
        let documents = self.open_df_documents();
        let moves_files = self.edit_support.document_changes && self.edit_support.rename_files;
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
                        documents: &texts_of(&documents),
                    };
                    match rename_at(host, session_root, root, &ask, cancel)? {
                        Ok(edits) if edits.moved.is_some() && !moves_files => Err(refusal(
                            &format!("to `{new_name}`"),
                            &[NO_FILE_RENAME.to_string()],
                        )),
                        Ok(edits) => Ok(edits),
                        Err(refused) => {
                            log_blocking_files(&log_sender, &refused.blocking_files);
                            Err(refusal(&format!("to `{new_name}`"), &refused.reasons))
                        }
                    }
                }
            },
            |_| Vec::new(),
            move |edits: RenameEdits, encoding, uris| render.render(&edits, encoding, uris),
        )
    }

    /// `textDocument/prepareRename` of a `.df` document: the name at the cursor,
    /// when it is a table or a field. The refusals of the rename itself come with
    /// the rename: they need the whole workspace.
    pub(crate) fn df_prepare_rename(
        &mut self,
        req: &Request,
        uri: &Uri,
    ) -> Option<crate::df_document::DfAnswer> {
        use crate::df_document::{DfAnswer, offset_of, range_of};
        let null = || Some(DfAnswer::Value(Value::Null));
        let Some(document) = self.df.document(uri) else {
            return null();
        };
        let rope = document.rope.clone();
        let tree = match self.tree_for_request(uri) {
            Ok(tree) => tree,
            Err(reply) => return reply,
        };
        if !self.is_schema_file(uri) {
            return null();
        }
        let Some(offset) = offset_of(&req.params, &rope, &self.encoding) else {
            return null();
        };
        let Some((object, span)) = name_at(&tree, offset) else {
            return null();
        };
        if !matches!(
            object,
            SchemaObject::Table { .. } | SchemaObject::Field { .. }
        ) {
            return null();
        }
        let placeholder = rope
            .get_byte_slice(span.start as usize..span.end as usize)
            .map(|slice| slice.to_string())
            .unwrap_or_default();
        let range = range_of(&rope, span.start, span.end, &self.encoding);
        let response = PrepareRenameResponse::RangeWithPlaceholder { range, placeholder };
        serde_json::to_value(response).ok().map(DfAnswer::Value)
    }

    /// `textDocument/rename` of a `.df` document, on a worker thread.
    pub(crate) fn df_rename(
        &mut self,
        req: &Request,
        uri: &Uri,
    ) -> Option<crate::df_document::DfAnswer> {
        use crate::df_document::{DfAnswer, offset_of};
        let null = || Some(DfAnswer::Value(Value::Null));
        let Ok(params) = serde_json::from_value::<RenameParams>(req.params.clone()) else {
            return null();
        };
        let Some(document) = self.df.document(uri) else {
            return null();
        };
        let rope = document.rope.clone();
        let tree = match self.tree_for_request(uri) {
            Ok(tree) => tree,
            Err(reply) => return reply,
        };
        let Some(offset) = offset_of(&req.params, &rope, &self.encoding) else {
            return null();
        };
        let Some((object, _)) = name_at(&tree, offset) else {
            return null();
        };
        let Some(path) = uri_to_path(uri).map(|path| canonical_path(&path)) else {
            return null();
        };
        let new_name = params.new_name;
        let render = self.render_of(&new_name);
        let log_sender = self.connection.sender.clone();
        let documents = self.open_df_documents();
        let spawned = self.spawn_answer(
            req.id.clone(),
            path.clone(),
            ("the rename", "references and calls"),
            {
                let new_name = new_name.clone();
                move |host, session_root, _root, cancel| {
                    if !matches!(
                        object,
                        SchemaObject::Table { .. } | SchemaObject::Field { .. }
                    ) {
                        return Err(ReferenceError::Refused(
                            "only a table or a field can be renamed".to_string(),
                        ));
                    }
                    let ask = Ask {
                        file: &path,
                        offset,
                        new_name: Some(&new_name),
                        documents: &texts_of(&documents),
                    };
                    match rename_schema_object(host, session_root, &object, &ask, cancel)? {
                        Ok(edits) => Ok(edits),
                        Err(refused) => {
                            log_blocking_files(&log_sender, &refused.blocking_files);
                            Err(refusal(&format!("to `{new_name}`"), &refused.reasons))
                        }
                    }
                }
            },
            |_| Vec::new(),
            move |edits: RenameEdits, encoding, uris| render.render(&edits, encoding, uris),
        );
        spawned.ok().map(|()| DfAnswer::Deferred)
    }

    fn render_of(&self, new_name: &str) -> Render {
        Render {
            new_name: new_name.to_string(),
            open: self.open_by_path(),
            versioned: self.edit_support.document_changes,
            annotated: self.edit_support.change_annotations,
            sender: self.connection.sender.clone(),
            skips_shown: self.rename_skips_shown.clone(),
        }
    }

    /// The open ABL and `.df` documents, by canonical path.
    fn open_by_path(&self) -> OpenDocuments {
        let abl = self
            .documents
            .uris()
            .filter_map(|uri| Some((uri.clone(), self.documents.get(uri)?.version)));
        let df = self
            .df
            .open_uris()
            .into_iter()
            .filter_map(|uri| Some((uri.clone(), self.df.document(&uri)?.version)));
        let mut open = OpenDocuments::new();
        for (uri, version) in abl.chain(df) {
            let Some(path) = uri_to_path(&uri) else {
                continue;
            };
            let documents = open.entry(canonical_path(&path)).or_default();
            if !documents.iter().any(|(held, _)| *held == uri) {
                documents.push((uri, version));
            }
        }
        open
    }

    /// The path and the rope of each open `.df` document. A rope is cloned for
    /// the cost of a reference count; the worker makes the text.
    fn open_df_documents(&self) -> Vec<(PathBuf, ropey::Rope)> {
        self.df
            .open_uris()
            .into_iter()
            .filter_map(|uri| {
                let path = canonical_path(&uri_to_path(&uri)?);
                Some((path, self.df.document(&uri)?.rope.clone()))
            })
            .collect()
    }
}

/// The text of each open `.df` document, made on the worker: a schema dump of
/// several megabytes is never copied on the loop.
fn texts_of(documents: &[(PathBuf, ropey::Rope)]) -> Vec<(PathBuf, Arc<str>)> {
    documents
        .iter()
        .map(|(path, rope)| (path.clone(), Arc::from(rope.to_string())))
        .collect()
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

/// Tell the user what a rename of a database table or field did to the `.df`,
/// and which places it leaves: the full list in the log, and a message when the
/// client cannot show them in the annotation of the edit.
fn notify_schema(sender: &crossbeam_channel::Sender<Message>, edits: &RenameEdits, shown: bool) {
    let Some(change) = &edits.schema else {
        return;
    };
    let mut lines = vec![format!("oxabl: {}", change.summary(&edits.old_name))];
    lines.extend(
        change
            .dynamic_summary()
            .map(|line| format!("oxabl: {line}")),
    );
    for place in &change.dynamic {
        lines.push(match place.line {
            Some(line) => format!("  {}:{line}: {}", place.path.display(), place.what),
            None => format!("  {}: {}", place.path.display(), place.what),
        });
    }
    lines.extend(
        change
            .untouched
            .iter()
            .map(|line| format!("  not changed: {line}")),
    );
    let send = |method: &str, kind: MessageType, message: String| {
        drop(sender.send(Message::Notification(Notification {
            method: method.to_string(),
            params: serde_json::json!({"type": kind, "message": message}),
        })));
    };
    send(
        lsp_types::notification::LogMessage::METHOD,
        MessageType::INFO,
        lines.join("\n"),
    );
    if !shown {
        let mut message = lines[0].clone();
        if let Some(dynamic) = change.dynamic_summary() {
            message.push_str(&format!(". oxabl: {dynamic}; the output log lists them"));
        }
        let kind = if change.dynamic_total > 0 {
            MessageType::WARNING
        } else {
            MessageType::INFO
        };
        send(lsp_types::notification::ShowMessage::METHOD, kind, message);
    }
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
