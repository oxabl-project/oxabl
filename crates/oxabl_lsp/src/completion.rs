//! `textDocument/completion` and `completionItem/resolve`. See
//! `docs/design/completion.md`.
//!
//! The daemon computes the items on a worker thread
//! ([`oxabl_daemon::completion`]); this module negotiates what the client
//! takes, orders the requests of each document, and renders the items in the
//! negotiated position encoding.
//!
//! The requests of one document run one at a time ([`HoverGate`]). A request
//! that a newer one replaced before it started, or that the client cancelled
//! with `$/cancelRequest`, answers `RequestCanceled` and computes nothing. A
//! request holds no database snapshot, so an edit never waits for it. A
//! failed analysis answers an error, never an empty list.

use std::collections::HashMap;

use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use lsp_types::{
    Command, CompletionItem, CompletionItemKind, CompletionItemTag, CompletionOptions,
    CompletionParams, CompletionTextEdit, Documentation, InsertReplaceEdit, InsertTextFormat,
    MarkupContent, MarkupKind, PositionEncodingKind, Range, TextEdit, Uri,
};
use oxabl_daemon::canonical_path;
use oxabl_daemon::completion::{
    BaseKey, CompletionQuery, PrewarmJob, ResolveQuery, Resolved, compute_completion,
    compute_resolve,
};
use oxabl_pipeline::completion::{CallArguments, CompletionList, ItemAction, ItemData, ItemKind};
use oxabl_pipeline::plain_text;
use ropey::Rope;
use serde_json::{Value, json};

use crate::call_fill;
use crate::navigation::HoverGate;
use crate::position::{byte_to_position, position_to_byte};
use crate::{Server, uri_to_path};

/// The characters after which a client asks for completion by itself.
pub(crate) const TRIGGER_CHARACTERS: [&str; 5] = [":", ".", "{", "&", "/"];

/// The capability the server advertises to every client.
pub(crate) fn capability() -> CompletionOptions {
    CompletionOptions {
        resolve_provider: Some(true),
        trigger_characters: Some(TRIGGER_CHARACTERS.iter().map(|c| c.to_string()).collect()),
        ..Default::default()
    }
}

/// What the client takes in a completion item, and the completion settings.
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct Options {
    /// The client declares `textDocument.completion`: it asks for completion,
    /// so the server makes the first base of a document when it opens.
    pub asks: bool,
    /// `snippetSupport`: snippet items.
    pub snippets: bool,
    /// `insertReplaceSupport`: an `InsertReplaceEdit`.
    pub insert_replace: bool,
    /// `completion.callArguments`.
    pub call_arguments: CallArguments,
    /// The client has the command [`call_fill::COMMAND`].
    pub fill_command: bool,
    /// `documentationFormat` has no `markdown`.
    pub plain_docs: bool,
    /// `tagSupport` holds `Deprecated`.
    pub deprecated_tag: bool,
}

impl Options {
    pub(crate) fn from_client(
        caps: &lsp_types::ClientCapabilities,
        initialization: Option<&Value>,
    ) -> Self {
        let item = caps
            .text_document
            .as_ref()
            .and_then(|c| c.completion.as_ref())
            .and_then(|c| c.completion_item.as_ref());
        Options {
            asks: caps
                .text_document
                .as_ref()
                .is_some_and(|c| c.completion.is_some()),
            snippets: item.and_then(|i| i.snippet_support).unwrap_or(false),
            insert_replace: item.and_then(|i| i.insert_replace_support).unwrap_or(false),
            call_arguments: initialization
                .and_then(call_fill::call_arguments_in)
                .unwrap_or_default(),
            fill_command: initialization.is_some_and(call_fill::fill_command_in),
            plain_docs: item
                .and_then(|i| i.documentation_format.as_ref())
                .is_some_and(|formats| !formats.contains(&MarkupKind::Markdown)),
            deprecated_tag: item
                .and_then(|i| i.tag_support.as_ref())
                .is_some_and(|support| support.value_set.contains(&CompletionItemTag::DEPRECATED)),
        }
    }
}

/// The completion requests of each open document, one at a time.
pub(crate) type Gates = HashMap<Uri, HoverGate>;

impl Server<'_> {
    pub(crate) fn handle_completion(&mut self, req: Request) -> anyhow::Result<()> {
        let params: CompletionParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let position = params.text_document_position;
        let uri = position.text_document.uri;
        let Some(path) = uri_to_path(&uri) else {
            return self.respond(invalid(req.id, &format!("{} is not a file", uri.as_str())));
        };
        let Some(document) = self.documents.get(&uri) else {
            return self.respond(invalid(req.id, &format!("{} is not open", uri.as_str())));
        };
        let rope = document.rope.clone();
        self.documents.touch(&uri);
        let offset = position_to_byte(&rope, position.position, &self.encoding) as u32;
        let path = canonical_path(&path);
        let root = self
            .contexts
            .selected(&uri)
            .cloned()
            .filter(|root| *root != path);
        let ticket = self
            .completions
            .entry(uri.clone())
            .or_default()
            .ticket(&req.id);
        let options = self.completion;
        let trigger = params
            .context
            .and_then(|context| context.trigger_character)
            .and_then(|trigger| trigger.chars().next());
        let text: std::sync::Arc<str> = std::sync::Arc::from(rope.to_string());
        // No database snapshot: the request reads copied inputs only, so it
        // never makes an edit wait (see `oxabl_daemon::completion`).
        let Some((bases, query)) = self.host.with(|sessions| {
            let session = sessions.get(&self.session_root)?;
            let query = CompletionQuery {
                key: BaseKey {
                    document: uri.as_str().to_string(),
                    root: root.clone(),
                },
                path: path.clone(),
                text,
                offset,
                snippets: options.snippets,
                call_arguments: options.call_arguments,
                trigger,
                overlay: if root.is_some() {
                    session.buffer_overlay()
                } else {
                    HashMap::new()
                },
                config: session.database().config().clone(),
                generation: (session.config_generation(), session.schema_revision()),
                watched: session
                    .files_watched()
                    .then(|| session.root().to_path_buf()),
                usage: Some(oxabl_daemon::relations::UsageSource {
                    host: self.host.clone(),
                    root: self.session_root.clone(),
                }),
            };
            Some((session.completion_bases(), query))
        }) else {
            return self.respond(Response::new_err(
                req.id,
                ErrorCode::RequestFailed as i32,
                "oxabl-lsp: no session".to_string(),
            ));
        };
        let encoding = self.encoding.clone();
        let sender = self.connection.sender.clone();
        let id = req.id.clone();
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-completion".to_string())
            .spawn(move || {
                let Some(_running) = ticket.start() else {
                    let _ = sender.send(Message::Response(Response::new_err(
                        id,
                        ErrorCode::RequestCanceled as i32,
                        "oxabl-lsp: a newer completion or the client cancelled this one"
                            .to_string(),
                    )));
                    return;
                };
                let answered = oxabl_common::catch_panic(|| compute_completion(&bases, &query));
                let response = match answered {
                    Ok(Ok(answer)) => {
                        let value = match answer.list {
                            Some(list) => serde_json::to_value(render(
                                list,
                                answer.base,
                                &rope,
                                &encoding,
                                options,
                            )),
                            None => Ok(Value::Null),
                        };
                        match value {
                            Ok(value) => Response::new_ok(id, value),
                            Err(error) => Response::new_err(
                                id,
                                ErrorCode::InternalError as i32,
                                format!("oxabl-lsp: cannot render the completion: {error}"),
                            ),
                        }
                    }
                    Ok(Err(reason)) => Response::new_err(
                        id,
                        ErrorCode::RequestFailed as i32,
                        format!("oxabl-lsp: no completion: {reason}"),
                    ),
                    Err(panic) => Response::new_err(
                        id,
                        ErrorCode::InternalError as i32,
                        format!("oxabl-lsp: the completion failed: {panic}"),
                    ),
                };
                let _ = sender.send(Message::Response(response));
            });
        if let Err(error) = spawned {
            return self.respond(Response::new_err(
                req.id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: cannot start the completion: {error}"),
            ));
        }
        Ok(())
    }

    /// Start the first base of a document that just opened, on a daemon
    /// thread, so its first completion request finds one. A document in a
    /// selected root context gets none: only a request knows that root. A
    /// client that does not declare completion gets none.
    pub(crate) fn prewarm_completion(&mut self, uri: &Uri) {
        if !self.completion.asks {
            return;
        }
        let Some(path) = uri_to_path(uri).map(|path| canonical_path(&path)) else {
            return;
        };
        if self
            .contexts
            .selected(uri)
            .is_some_and(|root| *root != path)
        {
            return;
        }
        let Some(document) = self.documents.get(uri) else {
            return;
        };
        // The same bound as the daemon's, before the copy of the text.
        if document.rope.len_bytes() > oxabl_daemon::completion::MAX_PREWARM_BYTES {
            return;
        }
        let text: std::sync::Arc<str> = std::sync::Arc::from(document.rope.to_string());
        let options = self.completion;
        let key = BaseKey {
            document: uri.as_str().to_string(),
            root: None,
        };
        self.host.with(|sessions| {
            let Some(session) = sessions.get(&self.session_root) else {
                return;
            };
            session.completion_bases().prewarm(PrewarmJob {
                key,
                path,
                text,
                config: session.database().config().clone(),
                generation: (session.config_generation(), session.schema_revision()),
                callees: options.snippets && options.call_arguments != CallArguments::None,
            });
        });
    }

    /// Queue the first base of every open document again, after a change of
    /// the configuration or the schema dropped the bases and the waiting jobs.
    /// The document used last goes last: it is the newest, so it runs first
    /// and keeps its base when more than a few documents are open.
    pub(crate) fn prewarm_open_completion(&mut self) {
        for uri in self.documents.uris_by_activity() {
            self.prewarm_completion(&uri);
        }
    }

    /// Drop the waiting prewarm of an edited document.
    pub(crate) fn cancel_completion_prewarm(&mut self, uri: &Uri) {
        self.host.with(|sessions| {
            if let Some(session) = sessions.get(&self.session_root) {
                session.completion_bases().cancel_prewarm(uri.as_str());
            }
        });
    }

    pub(crate) fn handle_completion_resolve(&mut self, req: Request) -> anyhow::Result<()> {
        let mut item: CompletionItem = match serde_json::from_value(req.params) {
            Ok(item) => item,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let Some(query) = item.data.as_ref().and_then(resolve_query) else {
            return self.respond(Response::new_ok(req.id, item));
        };
        let Some(bases) = self
            .host
            .with(|sessions| Some(sessions.get(&self.session_root)?.completion_bases()))
        else {
            return self.respond(Response::new_ok(req.id, item));
        };
        let sender = self.connection.sender.clone();
        let id = req.id.clone();
        let options = self.completion;
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-completion-resolve".to_string())
            .spawn(move || {
                let resolved = oxabl_common::catch_panic(|| compute_resolve(&bases, query));
                let response = match resolved {
                    Ok(resolved) => {
                        add_resolved(&mut item, resolved, options);
                        Response::new_ok(id, item)
                    }
                    Err(panic) => Response::new_err(
                        id,
                        ErrorCode::InternalError as i32,
                        format!("oxabl-lsp: the resolve failed: {panic}"),
                    ),
                };
                let _ = sender.send(Message::Response(response));
            });
        if let Err(error) = spawned {
            return self.respond(Response::new_err(
                req.id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: cannot start the resolve: {error}"),
            ));
        }
        Ok(())
    }

    /// `$/cancelRequest` for `id`: a completion that has not started.
    pub(crate) fn cancel_completion(&self, id: &RequestId) {
        for gate in self.completions.values() {
            gate.cancel(id);
        }
    }
}

/// Put what resolve found in `item`, in the form that the client takes.
fn add_resolved(item: &mut CompletionItem, resolved: Resolved, options: Options) {
    if let Some(markdown) = resolved.documentation {
        let (kind, value) = match options.plain_docs {
            true => (MarkupKind::PlainText, plain_text(&markdown)),
            false => (MarkupKind::Markdown, markdown),
        };
        item.documentation = Some(Documentation::MarkupContent(MarkupContent { kind, value }));
    }
    if resolved.deprecated {
        match options.deprecated_tag {
            true => item.tags = Some(vec![CompletionItemTag::DEPRECATED]),
            false => item.deprecated = Some(true),
        }
    }
}

/// What resolve reads from an item's `data`.
fn resolve_query(data: &Value) -> Option<ResolveQuery> {
    if let Some(doc) = data.get("doc").and_then(Value::as_u64) {
        return Some(ResolveQuery::Doc(u16::try_from(doc).ok()?));
    }
    if let Some(key) = data.get("reference").and_then(Value::as_str) {
        return Some(ResolveQuery::Reference(key.to_string()));
    }
    if let Some(path) = data.get("path").and_then(Value::as_str) {
        let entry = data.get("entry").and_then(Value::as_str)?;
        return Some(ResolveQuery::Path {
            base: data.get("base").and_then(Value::as_u64),
            path: path.to_string(),
            entry: entry.into(),
        });
    }
    let number = |key: &str| {
        data.get(key)
            .and_then(Value::as_u64)
            .and_then(|n| u32::try_from(n).ok())
    };
    let base = data.get("base").and_then(Value::as_u64)?;
    if let Some(name) = data.get("type").and_then(Value::as_str) {
        return Some(ResolveQuery::Class {
            base,
            name: name.to_string(),
        });
    }
    if let Some(member) = data.get("member").and_then(Value::as_str) {
        return Some(ResolveQuery::Member {
            base,
            class: data.get("class").and_then(Value::as_str)?.to_string(),
            kind: data.get("kind").and_then(Value::as_str)?.to_string(),
            name: member.to_string(),
        });
    }
    if let Some(table) = number("table") {
        return Some(match number("field") {
            Some(field) => ResolveQuery::Field { base, table, field },
            None => ResolveQuery::Table { base, table },
        });
    }
    Some(ResolveQuery::Symbol {
        base,
        symbol: number("symbol")?,
    })
}

fn render(
    list: CompletionList,
    base: u64,
    rope: &Rope,
    encoding: &PositionEncodingKind,
    options: Options,
) -> lsp_types::CompletionList {
    let position = |at: u32| byte_to_position(rope, at as usize, encoding);
    let start = position(list.word_start);
    let insert = Range::new(start, position(list.cursor));
    let replace = Range::new(start, position(list.word_end.max(list.cursor)));
    let items = list
        .items
        .into_iter()
        .map(|item| {
            let command = item_command(item.kind, &item.insert, item.action, options);
            let edit = if options.insert_replace {
                CompletionTextEdit::InsertAndReplace(InsertReplaceEdit {
                    new_text: item.insert,
                    insert,
                    replace,
                })
            } else {
                CompletionTextEdit::Edit(TextEdit {
                    range: insert,
                    new_text: item.insert,
                })
            };
            let data = match item.data {
                ItemData::None => None,
                ItemData::Doc(doc) => Some(json!({ "doc": doc })),
                ItemData::Symbol(symbol) => Some(json!({ "base": base, "symbol": symbol })),
                ItemData::Table(table) => Some(json!({ "base": base, "table": table })),
                ItemData::Field { table, field } => {
                    Some(json!({ "base": base, "table": table, "field": field }))
                }
                ItemData::Path(data) => Some(
                    json!({ "base": base, "path": data.path, "entry": data.entry.to_string_lossy() }),
                ),
                ItemData::Class(name) => Some(json!({ "base": base, "type": name })),
                ItemData::Reference(key) => Some(json!({ "reference": key })),
                ItemData::Member(data) => Some(json!({
                    "base": base,
                    "class": data.class,
                    "kind": data.kind,
                    "member": data.name,
                })),
                // The answer moved it to `additional_edits`.
                ItemData::Using(_) | ItemData::Spelled { .. } => None,
            };
            let additional = item
                .additional_edits
                .iter()
                .map(|edit| {
                    let at = position(edit.at);
                    TextEdit::new(Range::new(at, at), edit.text.clone())
                })
                .collect::<Vec<_>>();
            CompletionItem {
                filter_text: Some(item.label.clone()),
                label: item.label,
                kind: Some(kind(item.kind)),
                detail: item.detail,
                sort_text: Some(item.sort_text),
                text_edit: Some(edit),
                insert_text_format: item.snippet.then_some(InsertTextFormat::SNIPPET),
                additional_text_edits: (!additional.is_empty()).then_some(additional),
                data,
                command,
                ..Default::default()
            }
        })
        .collect();
    lsp_types::CompletionList {
        is_incomplete: list.incomplete,
        items,
    }
}

fn kind(kind: ItemKind) -> CompletionItemKind {
    match kind {
        ItemKind::Keyword => CompletionItemKind::KEYWORD,
        ItemKind::Snippet => CompletionItemKind::SNIPPET,
        ItemKind::Variable => CompletionItemKind::VARIABLE,
        ItemKind::Property => CompletionItemKind::PROPERTY,
        ItemKind::Method => CompletionItemKind::METHOD,
        ItemKind::Function => CompletionItemKind::FUNCTION,
        ItemKind::Struct => CompletionItemKind::STRUCT,
        ItemKind::Field => CompletionItemKind::FIELD,
        ItemKind::Class => CompletionItemKind::CLASS,
        ItemKind::Interface => CompletionItemKind::INTERFACE,
        ItemKind::Enum => CompletionItemKind::ENUM,
        ItemKind::EnumMember => CompletionItemKind::ENUM_MEMBER,
        ItemKind::Event => CompletionItemKind::EVENT,
        ItemKind::Module => CompletionItemKind::MODULE,
        ItemKind::File => CompletionItemKind::FILE,
        ItemKind::Folder => CompletionItemKind::FOLDER,
        ItemKind::Constant => CompletionItemKind::CONSTANT,
    }
}

fn invalid(id: RequestId, message: &str) -> Response {
    Response::new_err(
        id,
        ErrorCode::InvalidParams as i32,
        format!("oxabl-lsp: {message}"),
    )
}

fn item_command(
    kind: ItemKind,
    insert: &str,
    action: ItemAction,
    options: Options,
) -> Option<Command> {
    let command = |title: &str, command: &str| {
        Some(Command {
            title: title.to_string(),
            command: command.to_string(),
            arguments: None,
        })
    };
    match action {
        // A directory asks for the list of its entries.
        _ if kind == ItemKind::Folder => command("Suggest", "editor.action.triggerSuggest"),
        // A package writes its name and a `.`: the next list is its members.
        _ if kind == ItemKind::Module && insert.ends_with('.') => {
            command("Suggest", "editor.action.triggerSuggest")
        }
        ItemAction::ParameterHints => {
            command("Signature help", "editor.action.triggerParameterHints")
        }
        ItemAction::FillCall if options.fill_command => {
            command("Fill the call", call_fill::COMMAND)
        }
        ItemAction::FillCall | ItemAction::None => None,
    }
}
