//! `oxabl/schemaTree`: the configured `.df` files as a tree, or one table of
//! one of them, with byte spans.
//!
//! The tree is the one `oxabl_pipeline::schema_view` makes, read at each
//! request, so a client asks again when a `.df` or an `oxabl.toml` changes.
//! The answer also carries the schema identity of the session's installed
//! configuration, which can be one debounce behind the files on disk. A client
//! that wants the places of the attributes in a directive asks for them with
//! `attributes`; they come from the lossless tree of the same text.

use std::path::Path;

use oxabl_ast::Span;
use oxabl_daemon_protocol::{
    ByteSpan, SchemaAttributeRef, SchemaIdentity, SchemaTableAnswer, SchemaTableDatabase,
    SchemaTreeAnswer, SchemaTreeDatabase, SchemaTreeField, SchemaTreeIndex, SchemaTreeIndexField,
    SchemaTreeProblem, SchemaTreeRequest, SchemaTreeResponse, SchemaTreeSequence, SchemaTreeTable,
    SchemaTreeTrigger, SchemaTreeView, method,
};
use oxabl_pipeline::{
    ROOT_FILE_ID, SchemaDatabase, SchemaField, SchemaIndex, SchemaProblem, SchemaSequence,
    SchemaTable, SchemaTrigger, SchemaView, schema_view_table, schema_view_until,
};
use oxabl_schema::{AttributeValue, DfTree, parse_df_tree};
use serde_json::Value;

use crate::dispatch::{ClientContext, Dispatch, MethodError};
use crate::session::SessionHost;

/// Register `oxabl/schemaTree` on `dispatch`.
pub fn register_schema_tree(dispatch: &mut Dispatch) {
    dispatch.register(method::SCHEMA_TREE, schema_tree);
}

/// The tree of the configuration above `anchor`, or the table the request
/// names. `None` when `stop` fires between two files.
///
/// `anchor` outside `root` is `InvalidParams`: a client must not make the
/// daemon read a configuration elsewhere on the disk.
pub fn answer(
    host: &SessionHost,
    root: &Path,
    anchor: &Path,
    request: &SchemaTreeRequest,
    stop: &dyn Fn() -> bool,
) -> Result<Option<SchemaTreeResponse>, MethodError> {
    if !inside(root, anchor) {
        return Err(MethodError::invalid_params(format!(
            "{} is outside the workspace root {}",
            anchor.display(),
            root.display()
        )));
    }
    let overrides = host.config_overrides();
    let answer = match &request.table {
        Some(query) => {
            let found = schema_view_table(
                anchor,
                &overrides,
                &query.database,
                query.logical_name.as_deref(),
                &query.table,
            )
            .map_err(MethodError::invalid_params)?;
            SchemaTreeAnswer::Table(
                found.map(|(database, table)| table_answer(&database, table, request.attributes)),
            )
        }
        None => {
            let Some(view) = schema_view_until(anchor, &overrides, stop) else {
                return Ok(None);
            };
            // Building the answer of a large schema costs more than reading it.
            if stop() {
                return Ok(None);
            }
            SchemaTreeAnswer::Tree(tree_answer(view, request.attributes))
        }
    };
    Ok(Some(SchemaTreeResponse {
        schema: schema_identity(host, root),
        answer,
    }))
}

fn schema_tree(
    host: &SessionHost,
    context: &mut ClientContext,
    params: Value,
) -> Result<Value, MethodError> {
    let request = request_params(params)?;
    let root = context.workspace_root()?.to_path_buf();
    // The handler's anchor is the root itself: a client names no path here.
    let answered = answer(host, &root, &root, &request, &|| false)?;
    match answered {
        Some(response) => serde_json::to_value(response).map_err(MethodError::internal),
        // The stop never fires, so this is unreachable; an empty answer is
        // still a value, never an error.
        None => Ok(Value::Null),
    }
}

/// The request of a method that takes no required argument. JSON-RPC lets a
/// caller omit `params`, and the transport reads an omitted member as null, so
/// null, `{}` and an explicit empty object all mean the whole tree.
fn request_params(params: Value) -> Result<SchemaTreeRequest, MethodError> {
    let params = match params {
        Value::Null => Value::Object(serde_json::Map::new()),
        given => given,
    };
    serde_json::from_value(params).map_err(MethodError::invalid_params)
}

/// Whether `anchor` is `root` or lies under it.
fn inside(root: &Path, anchor: &Path) -> bool {
    let canonical =
        |path: &Path| oxabl_common::canonical_path(path).unwrap_or_else(|_| path.to_path_buf());
    oxabl_common::path_starts_with_os(&canonical(anchor), &canonical(root))
}

/// The identity of the schema the session's installed configuration holds.
fn schema_identity(host: &SessionHost, root: &Path) -> SchemaIdentity {
    host.with(|sessions| {
        let Some(session) = sessions.get(root) else {
            return SchemaIdentity {
                revision: 0,
                table_count: 0,
                loaded: false,
            };
        };
        let config = &session.database().config().pipeline;
        SchemaIdentity {
            revision: config.schema.revision().raw(),
            table_count: u32::try_from(config.schema.len()).unwrap_or(u32::MAX),
            loaded: config.schema_loaded,
        }
    })
}

fn tree_answer(view: SchemaView, attributes: bool) -> SchemaTreeView {
    SchemaTreeView {
        config: view.config,
        databases: view
            .databases
            .into_iter()
            .map(|database| database_tree(database, attributes))
            .collect(),
        directories: view.directories,
        reason: view.reason,
        warnings: view.warnings,
    }
}

fn database_tree(database: SchemaDatabase, attributes: bool) -> SchemaTreeDatabase {
    let tree = attributes.then(|| parse_df_tree(&database.text, ROOT_FILE_ID));
    SchemaTreeDatabase {
        name: database.name,
        logical_name: database.logical_name,
        path: database.path,
        complete: database.complete,
        problems: database.problems.into_iter().map(problem).collect(),
        tables: database
            .tables
            .into_iter()
            .map(|table| table_tree(table, tree.as_ref()))
            .collect(),
        sequences: database
            .sequences
            .into_iter()
            .map(|sequence| sequence_tree(sequence, tree.as_ref()))
            .collect(),
    }
}

fn problem(problem: SchemaProblem) -> SchemaTreeProblem {
    SchemaTreeProblem {
        severity: problem.severity.to_string(),
        code: problem.code.to_string(),
        message: problem.message,
        span: problem.span.map(byte_span),
    }
}

fn table_tree(table: SchemaTable, tree: Option<&DfTree>) -> SchemaTreeTable {
    let span = byte_span(table.span);
    SchemaTreeTable {
        name: table.name,
        declared: table.declared,
        label: table.label,
        description: table.description,
        dump_name: table.dump_name,
        area: table.area,
        hidden: table.hidden,
        frozen: table.frozen,
        category: table.category,
        multitenant: table.multitenant,
        keep_default_area: table.keep_default_area,
        buffer_pool: table.buffer_pool,
        encryption: table.encryption,
        cipher_name: table.cipher_name,
        triggers: table.triggers.into_iter().map(trigger).collect(),
        fields: table
            .fields
            .into_iter()
            .map(|field| field_tree(field, tree))
            .collect(),
        indexes: table
            .indexes
            .into_iter()
            .map(|index| index_tree(index, tree))
            .collect(),
        span,
        attributes: attributes_of(tree, span),
    }
}

fn field_tree(field: SchemaField, tree: Option<&DfTree>) -> SchemaTreeField {
    let span = byte_span(field.span);
    SchemaTreeField {
        name: field.name,
        data_type: field.data_type,
        extent: field.extent,
        format: field.format,
        label: field.label,
        initial: field.initial,
        mandatory: field.mandatory,
        description: field.description,
        decimals: field.decimals,
        case_sensitive: field.case_sensitive,
        help: field.help,
        order: field.order,
        column_label: field.column_label,
        lob_area: field.lob_area,
        lob_bytes: field.lob_bytes,
        lob_size: field.lob_size,
        clob_codepage: field.clob_codepage,
        clob_collation: field.clob_collation,
        clob_type: field.clob_type,
        triggers: field.triggers.into_iter().map(trigger).collect(),
        span,
        attributes: attributes_of(tree, span),
    }
}

fn trigger(trigger: SchemaTrigger) -> SchemaTreeTrigger {
    SchemaTreeTrigger {
        event: trigger.event,
        procedure: trigger.procedure,
        overridable: trigger.overridable,
        crc: trigger.crc,
    }
}

fn index_tree(index: SchemaIndex, tree: Option<&DfTree>) -> SchemaTreeIndex {
    let span = byte_span(index.span);
    SchemaTreeIndex {
        name: index.name,
        unique: index.unique,
        primary: index.primary,
        word: index.word,
        inactive: index.inactive,
        is_local: index.is_local,
        description: index.description,
        fields: index
            .fields
            .into_iter()
            .map(|field| SchemaTreeIndexField {
                name: field.name,
                ascending: field.ascending,
                abbreviated: field.abbreviated,
            })
            .collect(),
        span,
        attributes: attributes_of(tree, span),
    }
}

fn sequence_tree(sequence: SchemaSequence, tree: Option<&DfTree>) -> SchemaTreeSequence {
    let span = byte_span(sequence.span);
    SchemaTreeSequence {
        name: sequence.name,
        initial: sequence.initial,
        increment: sequence.increment,
        min_value: sequence.min_value,
        max_value: sequence.max_value,
        cycle_on_limit: sequence.cycle_on_limit,
        span,
        attributes: attributes_of(tree, span),
    }
}

fn table_answer(
    database: &SchemaDatabase,
    table: SchemaTable,
    attributes: bool,
) -> SchemaTableAnswer {
    let tree = attributes.then(|| parse_df_tree(&database.text, ROOT_FILE_ID));
    SchemaTableAnswer {
        database: SchemaTableDatabase {
            name: database.name.clone(),
            logical_name: database.logical_name.clone(),
            path: database.path.clone(),
            complete: database.complete,
        },
        table: table_tree(table, tree.as_ref()),
    }
}

/// The attributes of the directive that holds the node whose name starts at
/// `span.start`. Empty when no tree was asked for or the span is in no
/// directive.
fn attributes_of(tree: Option<&DfTree>, span: ByteSpan) -> Vec<SchemaAttributeRef> {
    let Some(tree) = tree else {
        return Vec::new();
    };
    let Some(directive) = tree.directive_at(span.start) else {
        return Vec::new();
    };
    directive
        .attributes
        .iter()
        .map(|attribute| {
            let keyword = tree.tokens()[token_index(attribute.name)].span;
            let value = match attribute.value {
                AttributeValue::Quoted(at) | AttributeValue::Word(at) => {
                    Some(byte_span(tree.tokens()[token_index(at)].span))
                }
                _ => None,
            };
            SchemaAttributeRef {
                name: attribute.name(tree).to_string(),
                keyword: byte_span(keyword),
                value,
            }
        })
        .collect()
}

fn byte_span(span: Span) -> ByteSpan {
    ByteSpan {
        start: span.start,
        end: span.end,
    }
}

fn token_index(index: u32) -> usize {
    usize::try_from(index).unwrap_or(usize::MAX)
}
