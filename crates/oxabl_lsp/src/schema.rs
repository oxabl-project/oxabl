//! `oxabl/schema` and `oxabl/schemaTable`: the configured `.df` files as a
//! tree of databases, tables, fields, indexes and sequences, for a schema
//! browser, and one table of one database, for a detail view.
//!
//! Both read the `oxabl.toml` and the `.df` files at each request, so the
//! answer follows the disk; a client asks again when a `.df` or `oxabl.toml`
//! changes. `oxabl/schemaTable` reads only the file it is asked about (and the
//! earlier files when that file adds to a table it does not declare). Each node has the range of
//! its name in its `.df`, in the negotiated position encoding.

use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::Ordering;

use lsp_server::{ErrorCode, Message, Request, RequestId, Response};
use lsp_types::PositionEncodingKind;
use oxabl_daemon::{SessionHost, canonical_path};
use oxabl_daemon_protocol::{
    SchemaTableAnswer, SchemaTableQuery, SchemaTreeAnswer, SchemaTreeDatabase, SchemaTreeRequest,
    SchemaTreeView,
};
use oxabl_pipeline::{TextPosition, TextRange};
use oxabl_workspace::{EncodedFileSystem, FileSystem, SourceDecoding};
use ropey::Rope;
use serde::Deserialize;
use serde_json::{Value, json};

use crate::position::byte_to_position;
use crate::uri::ClientUriMap;
use crate::{Server, uri_to_path};

pub(crate) const METHOD: &str = "oxabl/schema";
pub(crate) const TABLE_METHOD: &str = "oxabl/schemaTable";

#[derive(Deserialize)]
struct TableParams {
    /// The `uri` of a database in the `oxabl/schema` answer.
    database: String,
    /// Its `logicalName` there, which chooses the database of a shared file.
    #[serde(default, rename = "logicalName")]
    logical_name: Option<String>,
    table: String,
}

/// What a request asks for, decided on the main loop.
enum Query {
    Tree,
    Table {
        database: PathBuf,
        logical_name: Option<String>,
        table: String,
    },
}

/// The session and rendering state of one schema request.
struct SchemaContext {
    host: SessionHost,
    session_root: PathBuf,
    encoding: PositionEncodingKind,
    uris: ClientUriMap,
    decoding: SourceDecoding,
}

impl Server<'_> {
    pub(crate) fn handle_schema(&mut self, req: Request) -> anyhow::Result<()> {
        self.spawn_schema(req.id, Query::Tree)
    }

    pub(crate) fn handle_schema_table(&mut self, req: Request) -> anyhow::Result<()> {
        let params: TableParams = match serde_json::from_value(req.params) {
            Ok(params) => params,
            Err(error) => return self.respond(invalid(req.id, &error.to_string())),
        };
        let database = match params.database.parse().ok().as_ref().and_then(uri_to_path) {
            Some(path) => path,
            None => {
                return self.respond(invalid(
                    req.id,
                    &format!("{} is not a file URI", params.database),
                ));
            }
        };
        self.spawn_schema(
            req.id,
            Query::Table {
                database,
                logical_name: params.logical_name,
                table: params.table,
            },
        )
    }

    /// Answer on a worker thread: the request reads files. A tree request
    /// that a newer one replaced stops between two files and answers
    /// `ContentModified`.
    fn spawn_schema(&mut self, id: RequestId, query: Query) -> anyhow::Result<()> {
        let anchor = self.workspace_anchor.clone();
        let sender = self.connection.sender.clone();
        let latest = Arc::clone(&self.schema_requests);
        let decoding = self
            .host
            .with(|sessions| {
                sessions
                    .get(&self.session_root)
                    .map(|session| session.database().config().pipeline.decoding)
            })
            .unwrap_or_default();
        let context = SchemaContext {
            host: self.host.clone(),
            session_root: self.session_root.clone(),
            encoding: self.encoding.clone(),
            uris: self.client_uris.clone(),
            decoding,
        };
        let generation = match query {
            Query::Tree => latest.fetch_add(1, Ordering::SeqCst) + 1,
            Query::Table { .. } => 0,
        };
        let spawned = oxabl_common::stack::builder()
            .name("oxabl-schema".to_string())
            .spawn({
                let sender = sender.clone();
                let id = id.clone();
                move || {
                    let stop = || generation != 0 && latest.load(Ordering::SeqCst) != generation;
                    let answered = oxabl_common::catch_panic(|| {
                        answer(&context, anchor.as_deref(), &query, &stop)
                    });
                    let response = match answered {
                        Ok(Ok(Some(value))) => Response::new_ok(id, value),
                        Ok(Ok(None)) => Response::new_err(
                            id,
                            ErrorCode::ContentModified as i32,
                            format!("oxabl-lsp: a newer {METHOD} request replaced this one"),
                        ),
                        Ok(Err(failure)) => {
                            Response::new_err(id, failure.code as i32, failure.message)
                        }
                        Err(panic) => Response::new_err(
                            id,
                            ErrorCode::InternalError as i32,
                            format!("oxabl-lsp: the schema could not be read: {panic}"),
                        ),
                    };
                    let _ = sender.send(Message::Response(response));
                }
            });
        if let Err(error) = spawned {
            return self.respond(Response::new_err(
                id,
                ErrorCode::InternalError as i32,
                format!("oxabl-lsp: cannot start the schema read: {error}"),
            ));
        }
        Ok(())
    }
}

fn invalid(id: RequestId, message: &str) -> Response {
    Response::new_err(
        id,
        ErrorCode::InvalidParams as i32,
        format!("oxabl-lsp: invalid {TABLE_METHOD} params: {message}"),
    )
}

/// Why a request has no answer.
struct Failure {
    code: ErrorCode,
    message: String,
}

impl Failure {
    fn render(error: serde_json::Error) -> Self {
        Failure {
            code: ErrorCode::InternalError,
            message: format!("oxabl-lsp: cannot render the schema: {error}"),
        }
    }
}

/// The answer; `None` when `stop` said so.
fn answer(
    context: &SchemaContext,
    anchor: Option<&Path>,
    query: &Query,
    stop: &dyn Fn() -> bool,
) -> Result<Option<Value>, Failure> {
    let Some(anchor) = anchor else {
        let reason = "the language server has no workspace yet: open a folder or an ABL file.";
        return match query {
            Query::Tree => Ok(Some(json!({
                "config": null, "reason": reason, "warnings": [], "databases": [], "directories": [],
            }))),
            Query::Table { .. } => Err(Failure {
                code: ErrorCode::InvalidParams,
                message: format!("oxabl-lsp: {reason}"),
            }),
        };
    };
    let request = match query {
        Query::Tree => SchemaTreeRequest::default(),
        Query::Table {
            database,
            logical_name,
            table,
        } => SchemaTreeRequest {
            table: Some(SchemaTableQuery {
                database: database.clone(),
                logical_name: logical_name.clone(),
                table: table.clone(),
            }),
            attributes: false,
        },
    };
    let response = match oxabl_daemon::schema_tree::answer(
        &context.host,
        &context.session_root,
        anchor,
        &request,
        stop,
    ) {
        Ok(Some(response)) => response,
        Ok(None) => return Ok(None),
        Err(error) => {
            return Err(Failure {
                code: ErrorCode::InvalidParams,
                message: error.message,
            });
        }
    };
    match response.answer {
        SchemaTreeAnswer::Tree(view) => tree(view, context).map(Some),
        SchemaTreeAnswer::Table(answer) => one_table(answer, context).map(Some),
    }
}

fn tree(view: SchemaTreeView, context: &SchemaContext) -> Result<Value, Failure> {
    let mut databases = Vec::with_capacity(view.databases.len());
    for database in &view.databases {
        databases.push(database_value(database, context)?);
    }
    let mut value = serde_json::to_value(&view).map_err(Failure::render)?;
    value["databases"] = Value::Array(databases);
    Ok(value)
}

/// The database with its `uri`, which a client hands back to
/// `oxabl/schemaTable`, and its `range`s in the negotiated encoding. `uri` is
/// `null` for a path a URI cannot name.
fn database_value(
    database: &SchemaTreeDatabase,
    context: &SchemaContext,
) -> Result<Value, Failure> {
    let mut value = serde_json::to_value(database).map_err(Failure::render)?;
    value["uri"] = json!(uri_of(&database.path, &context.uris));
    let text = read_text(&database.path, context.decoding);
    let rope = Rope::from_str(&text);
    place_spans(&mut value, &rope, &context.encoding);
    Ok(value)
}

fn uri_of(path: &Path, uris: &ClientUriMap) -> Option<String> {
    uris.uri_for_path(&canonical_path(path))
        .map(|uri| uri.as_str().to_string())
}

/// The table answer with its `uri` and its `range`s. `Value::Null` when the
/// database has no such table.
fn one_table(answer: Option<SchemaTableAnswer>, context: &SchemaContext) -> Result<Value, Failure> {
    let Some(answer) = answer else {
        return Ok(Value::Null);
    };
    let text = read_text(&answer.database.path, context.decoding);
    let rope = Rope::from_str(&text);
    let mut table = serde_json::to_value(&answer.table).map_err(Failure::render)?;
    place_spans(&mut table, &rope, &context.encoding);
    let mut database = serde_json::to_value(&answer.database).map_err(Failure::render)?;
    database["uri"] = json!(uri_of(&answer.database.path, &context.uris));
    Ok(json!({
        "database": database,
        "table": table,
    }))
}

/// The text of a `.df` file, read with the configured source encoding. A file
/// that cannot be read gives no ranges; the answer's `problems` say why.
fn read_text(path: &Path, decoding: SourceDecoding) -> String {
    EncodedFileSystem::new(decoding)
        .read(path)
        .map(|text| text.to_string())
        .unwrap_or_default()
}

/// Replace every `span` of the serialized tree with a `range`, in the
/// negotiated position encoding. The protocol carries byte spans; the LSP
/// surface carries ranges. A `span` of `null` becomes a `range` of `null`.
fn place_spans(value: &mut Value, rope: &Rope, encoding: &PositionEncodingKind) {
    match value {
        Value::Object(map) => {
            if let Some(span) = map.remove("span") {
                let range = span_range(&span, rope, encoding);
                map.insert("range".to_string(), range);
            }
            for child in map.values_mut() {
                place_spans(child, rope, encoding);
            }
        }
        Value::Array(items) => {
            for item in items {
                place_spans(item, rope, encoding);
            }
        }
        _ => {}
    }
}

fn span_range(span: &Value, rope: &Rope, encoding: &PositionEncodingKind) -> Value {
    let (Some(start), Some(end)) = (
        span.get("start").and_then(Value::as_u64),
        span.get("end").and_then(Value::as_u64),
    ) else {
        return Value::Null;
    };
    let start = u32::try_from(start).unwrap_or(u32::MAX);
    let end = u32::try_from(end).unwrap_or(u32::MAX);
    serde_json::to_value(range(rope, start, end, encoding)).unwrap_or(Value::Null)
}

fn range(rope: &Rope, start: u32, end: u32, encoding: &PositionEncodingKind) -> TextRange {
    let position = |offset: u32| {
        let at = byte_to_position(rope, offset as usize, encoding);
        TextPosition {
            line: at.line,
            character: at.character,
        }
    };
    TextRange {
        start: position(start),
        end: position(end),
    }
}
