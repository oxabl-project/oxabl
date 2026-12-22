//! The questions of a coding agent about ABL code: `oxabl/tools` lists them and
//! `oxabl/tool` answers one.
//!
//! The logic lives here, in the daemon, so every client that offers these to an
//! agent shares it: the MCP server (`oxabl mcp`) and, later, an editor's language
//! model tools only adapt the wire. Each tool reads the session's database, so it
//! shares the analysis, the open buffers and the caches of an attached editor, and
//! each answer is text that an agent reads.
//!
//! # Bounds
//!
//! An answer holds at most [`text::MAX_TEXT_BYTES`] bytes and 300 characters in a
//! line. When something was left out, the text says so and `truncated` is set.
//!
//! # Failures
//!
//! A question that cannot be answered (a file that does not exist, a position that
//! is outside the file, an analysis that failed) is a [`ToolResult`] with
//! `is_error` and the reason as its text, so the agent reads why. A request that is
//! not a tool of this list, or whose arguments have the wrong shape, is an
//! `InvalidParams` error of the method.
//!
//! # Freshness
//!
//! A client of these tools need not send file events. Before a call, the tools
//! resolve the configuration of the root when no client installed one (and again
//! when its files change), and the index bumps each file that changed on disk since
//! it was read. A workspace pass for `workspace_symbols` analyses again the files
//! that changed.

mod browse;
mod check;
mod effects;
mod expand;
mod navigate;
mod schema_diff;
mod text;
pub(crate) mod unit;
mod unused;
mod usage;
mod what_if;

use std::sync::atomic::AtomicBool;
use std::time::Duration;

use oxabl_daemon_protocol::{ToolCall, ToolResult, method};
use serde_json::{Value, json};

use crate::dispatch::{ClientContext, Dispatch, MethodError};
use crate::session::SessionHost;
use unit::Unit;
pub use unused::{UnreadFiles, UnusedMember, UnusedQuery, UnusedReport};

/// The bounded text of an answer, for the clients that add tools of their own.
pub use text::Report;

/// Register `oxabl/tools` and `oxabl/tool`.
pub fn register_tools(dispatch: &mut Dispatch) {
    dispatch.register(method::TOOLS, |_, _, _| Ok(descriptors()));
    dispatch.register(method::TOOL, call);
}

fn call(
    host: &SessionHost,
    context: &mut ClientContext,
    params: Value,
) -> Result<Value, MethodError> {
    let root = context.workspace_root()?.to_path_buf();
    // A socket client sends one call at a time and has no way to cancel it.
    answer(host, &root, params, &AtomicBool::new(false))
}

/// The most a call of the whole workspace (`check` with no path, `effects`) runs
/// before it stops and says how far it got. A test moves it with
/// `OXABL-TEST-LIMIT:daemon.workspace-budget@<ms>` in the path of the root.
const WORKSPACE_BUDGET: Duration = Duration::from_secs(25);

/// The text a call that `cancel` stopped answers with.
const CANCELLED: &str = "the call was cancelled";

/// [`WORKSPACE_BUDGET`], or the limit that a test build's root path asks for.
fn workspace_budget(root: &std::path::Path) -> Duration {
    oxabl_common::injected_limit_at("daemon.workspace-budget", &root.to_string_lossy())
        .unwrap_or(WORKSPACE_BUDGET)
}

/// The answer to an `oxabl/tool` request for the workspace `root`: `params` is a
/// [`ToolCall`], and the answer a [`ToolResult`] as JSON. The language server serves
/// the same request to an editor's language model tools through this function.
///
/// `cancel` is set by a client that no longer wants the answer. A call that walks
/// the workspace (`check`, `effects`, `references`) reads it before each file and
/// ends with a tool error; the caller decides what the client sees.
pub fn answer(
    host: &SessionHost,
    root: &std::path::Path,
    params: Value,
    cancel: &AtomicBool,
) -> Result<Value, MethodError> {
    inject_for_tests(&params);
    let call: ToolCall = serde_json::from_value(params).map_err(MethodError::invalid_params)?;
    let result = match run(host, root, call, cancel) {
        Ok(result) => result,
        Err(reason) => ToolResult {
            text: reason,
            truncated: false,
            is_error: true,
        },
    };
    serde_json::to_value(result).map_err(MethodError::internal)
}

/// Test builds only: a call whose text carries a marker of the site
/// [`DAEMON_TOOL`](oxabl_common::panic_sites::DAEMON_TOOL) reports that it started
/// (`OXABL-TEST-COUNT`), waits (`OXABL-TEST-HOLD`) or ends the daemon
/// (`OXABL-TEST-ABORT`), so a test sees what a client does with a call that is
/// slow, or that the daemon does not survive.
fn inject_for_tests(params: &Value) {
    if !oxabl_common::INJECTION_ENABLED {
        return;
    }
    let site = oxabl_common::panic_sites::DAEMON_TOOL;
    let text = params.to_string();
    if oxabl_common::count_requested(site, &text) {
        crate::stderr::log("oxabl-test: tool call started");
    }
    oxabl_common::hold_if_injected(site, &text);
    oxabl_common::abort_if_injected(site, &text);
}

fn run(
    host: &SessionHost,
    root: &std::path::Path,
    call: ToolCall,
    cancel: &AtomicBool,
) -> Result<ToolResult, String> {
    let unit = Unit::open(host, root, cancel)?;
    match call {
        ToolCall::Check { path } => check::check(&unit, path.as_deref()),
        ToolCall::Definition { path, line, column } => {
            navigate::definition(&unit, &path, line, column)
        }
        ToolCall::References {
            path,
            line,
            column,
            include_declaration,
        } => navigate::references(
            &unit,
            &path,
            line,
            column,
            include_declaration.unwrap_or(true),
        ),
        ToolCall::Hover { path, line, column } => navigate::hover(&unit, &path, line, column),
        ToolCall::Outline { path } => browse::outline(&unit, &path),
        ToolCall::WorkspaceSymbols {
            query,
            limit,
            exact,
        } => browse::workspace_symbols(&unit, &query, limit, exact.unwrap_or(false)),
        ToolCall::Explain { path, line } => browse::explain(&unit, &path, line),
        ToolCall::Expand { path } => expand::expand(&unit, &path),
        ToolCall::Effects { table, limit } => effects::effects(&unit, &table, limit),
        ToolCall::TableUsage { table, limit } => usage::table_usage(&unit, &table, limit),
        ToolCall::FieldUsage {
            table,
            field,
            limit,
        } => usage::field_usage(&unit, &table, &field, limit),
        ToolCall::IndexUsage { table } => usage::index_usage(&unit, &table),
        ToolCall::SchemaDiff {
            a,
            b,
            renames,
            databases,
        } => schema_diff::schema_diff(
            &unit,
            (&a, &b),
            renames.as_deref(),
            databases.unwrap_or(false),
        ),
        ToolCall::WhatIf {
            delta,
            files,
            delta_databases,
        } => what_if::what_if(
            &unit,
            delta.as_deref(),
            files.as_deref().unwrap_or_default(),
            delta_databases.unwrap_or_default(),
        ),
    }
}

/// The tools, each with its name, a short description and the JSON Schema of its
/// arguments, in the shape of the Model Context Protocol (`inputSchema`).
///
/// One list for every client, so a client does not keep its own copy of a
/// description or a schema that could drift from the arguments `oxabl/tool` takes.
pub fn descriptors() -> Value {
    json!([
        check_tool(),
        place_tool(
            "definition",
            "Where the ABL name at a position is declared: variable, procedure, function, \
             class member, include file, table or field.",
            json!({})
        ),
        place_tool(
            "references",
            "Where the ABL name at a position is used, across the workspace. Says when the \
             list can be incomplete.",
            json!({
                "include_declaration": {
                    "type": "boolean",
                    "description": "Also list the declaration. Default true."
                }
            })
        ),
        place_tool(
            "hover",
            "What the ABL name or keyword at a position is: its kind, type or signature, and \
             the database effects of a routine.",
            json!({})
        ),
        outline_tool(),
        symbols_tool(),
        explain_tool(),
        expand_tool(),
        effects_tool(),
        table_usage_tool(),
        field_usage_tool(),
        index_usage_tool(),
        schema_diff_tool(),
        what_if_tool(),
    ])
}

/// What a rename from the command line asks and gets: the edits, or every reason
/// the rename is refused, with the root of the workspace the paths are under.
pub type RenameResult = Result<crate::rename::RenameEdits, crate::rename::RenameRefusal>;

/// The routines and members of the workspace of `root` that nothing calls, for
/// `oxabl unused`.
pub fn unused_members(
    host: &SessionHost,
    root: &std::path::Path,
    query: &UnusedQuery,
) -> Result<UnusedReport, String> {
    let cancel = AtomicBool::new(false);
    unused::unused(host, root, query, &cancel)
}

/// Rename the name at `line` and `column` (counted from 1) of `path` to
/// `new_name`, with no editor attached: the session reads the disk. `path` is
/// absolute or relative to `root`. Blocks while a workspace pass runs. This is
/// the entry of `oxabl rename`; the language server uses
/// [`crate::rename::rename_at`] over its open buffers.
pub fn rename_place(
    host: &SessionHost,
    root: &std::path::Path,
    place: (&str, u32, u32),
    new_name: &str,
) -> Result<RenameResult, String> {
    let (path, line, column) = place;
    let cancel = std::sync::atomic::AtomicBool::new(false);
    let unit = Unit::open(host, root, &cancel)?;
    let file = unit.file(path)?;
    let text = unit.read(&file)?;
    let offset = text::Lines::new(text.clone()).offset(line, column)?;
    // A name in a `.df` file is a table or a field of the schema.
    let schema_object = if file
        .extension()
        .is_some_and(|extension| extension.eq_ignore_ascii_case("df"))
    {
        let tree = oxabl_pipeline::schema_document::parse(&text);
        match oxabl_pipeline::schema_document::object_at(&tree, offset) {
            Some(object) => Some(object),
            None => {
                return Err(format!(
                    "{path}:{line}:{column} is not on the name of a table or a field"
                ));
            }
        }
    } else {
        None
    };
    unit.attempts(|| {
        let ask = crate::rename::Ask {
            file: &file,
            offset,
            new_name: Some(new_name),
            documents: &[],
        };
        let outcome = match &schema_object {
            Some(object) => crate::rename::rename_schema_object(host, root, object, &ask, &cancel),
            None => crate::rename::rename_at(host, root, &file, &ask, &cancel),
        };
        match outcome {
            Ok(outcome) => Some(Ok(outcome)),
            Err(crate::references::ReferenceError::Modified) => None,
            Err(crate::references::ReferenceError::Failed(reason)) => Some(Err(reason)),
            Err(crate::references::ReferenceError::Refused(reason)) => {
                Some(Ok(Err(crate::rename::RenameRefusal::only(vec![reason]))))
            }
            Err(crate::references::ReferenceError::Cancelled) => {
                Some(Err("the rename was cancelled".to_string()))
            }
        }
    })
}

fn path_property() -> Value {
    json!({
        "type": "string",
        "description": "File path, absolute or relative to the workspace root."
    })
}

fn check_tool() -> Value {
    json!({
        "name": "check",
        "description": "Diagnostics (parse errors, semantic errors, lint findings) of one ABL \
            file, or of every program in the workspace when `path` is absent, as text.",
        "inputSchema": {
            "type": "object",
            "properties": {"path": path_property()},
            "additionalProperties": false
        }
    })
}

/// A tool that asks about the name at a file, a line and a column, with the
/// `extra` properties of its own.
fn place_tool(name: &str, description: &str, extra: Value) -> Value {
    let mut properties = json!({
        "path": path_property(),
        "line": {"type": "integer", "minimum": 1, "description": "1-based line."},
        "column": {
            "type": "integer",
            "minimum": 1,
            "description": "1-based column, counted in characters."
        }
    });
    if let (Some(properties), Some(extra)) = (properties.as_object_mut(), extra.as_object()) {
        properties.extend(extra.clone());
    }
    json!({
        "name": name,
        "description": description,
        "inputSchema": {
            "type": "object",
            "properties": properties,
            "required": ["path", "line", "column"],
            "additionalProperties": false
        }
    })
}

fn outline_tool() -> Value {
    json!({
        "name": "outline",
        "description": "The declarations of one ABL file, nested: procedures, functions, \
            classes, members, variables, temp-tables, with their lines.",
        "inputSchema": {
            "type": "object",
            "properties": {"path": path_property()},
            "required": ["path"],
            "additionalProperties": false
        }
    })
}

fn symbols_tool() -> Value {
    json!({
        "name": "workspace_symbols",
        "description": "Search the workspace for programs, classes, procedures, functions and \
            database tables whose name contains the query.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "query": {"type": "string", "description": "Part of a name. Case is ignored."},
                "exact": {
                    "type": "boolean",
                    "description": "Only the symbols whose whole name is the query. Default false."
                },
                "limit": {
                    "type": "integer",
                    "minimum": 1,
                    "maximum": 200,
                    "description": "Most matches to return. Default 50."
                }
            },
            "required": ["query"],
            "additionalProperties": false
        }
    })
}

fn explain_tool() -> Value {
    json!({
        "name": "explain",
        "description": "The database effects of one ABL program, as `oxabl explain` gives them: \
            for each routine, the tables it reads, writes and locks, and what it calls.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "path": path_property(),
                "line": {
                    "type": "integer",
                    "minimum": 1,
                    "description": "Only the routine that contains this 1-based line."
                }
            },
            "required": ["path"],
            "additionalProperties": false
        }
    })
}

fn expand_tool() -> Value {
    json!({
        "name": "expand",
        "description": "The compilation unit of one ABL file after preprocessing: includes, \
            `&IF` branches and `{&name}` references resolved as the compiler reads them.",
        "inputSchema": {
            "type": "object",
            "properties": {"path": path_property()},
            "required": ["path"],
            "additionalProperties": false
        }
    })
}

fn effects_tool() -> Value {
    json!({
        "name": "effects",
        "description": "The routines of the workspace that read, write or lock a database \
            table, with the operations and locks of each, from the usage index of the \
            workspace pass. Needs a loaded schema. Lists what is not known. The first call \
            waits for the pass.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "table": {
                    "type": "string",
                    "description": "Table name. Case is ignored. With two or more databases, \
                        `db.table` names the database."
                },
                "limit": {
                    "type": "integer",
                    "minimum": 1,
                    "maximum": 200,
                    "description": "Most routines to list. Default 50."
                }
            },
            "required": ["table"],
            "additionalProperties": false
        }
    })
}

fn table_property() -> Value {
    json!({
        "type": "string",
        "description": "Table name, as the schema spells it or a unique prefix of it. Case is \
            ignored. With two or more databases, `db.table` names the database."
    })
}

fn table_usage_tool() -> Value {
    json!({
        "name": "table_usage",
        "description": "Every statement of the workspace that reads, writes or locks a database \
            table, unit by unit, with its operation, lock, index and fields, from the usage \
            index of the workspace pass. Lists what is not known (dynamic queries, statements \
            oxabl does not read, files not analysed): a table is not used only when none of \
            these can hide a use. The first call waits for the pass.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "table": table_property(),
                "limit": {
                    "type": "integer",
                    "minimum": 1,
                    "maximum": 200,
                    "description": "Most units to list. Default 50."
                }
            },
            "required": ["table"],
            "additionalProperties": false
        }
    })
}

fn field_usage_tool() -> Value {
    json!({
        "name": "field_usage",
        "description": "Every reference to one field of a database table, with its file and \
            line, and whether it reads or writes the field, from the usage index of the \
            workspace pass. Lists what is not known: a field is not used only when no gap can \
            hide a use. The first call waits for the pass.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "table": table_property(),
                "field": {
                    "type": "string",
                    "description": "Field name, or a unique prefix of it. Case is ignored."
                },
                "limit": {
                    "type": "integer",
                    "minimum": 1,
                    "maximum": 200,
                    "description": "Most references to list. Default 50."
                }
            },
            "required": ["table", "field"],
            "additionalProperties": false
        }
    })
}

fn index_usage_tool() -> Value {
    json!({
        "name": "index_usage",
        "description": "What the searches of the workspace do to each index of a database \
            table: how many choose it, how many read the whole index, and which indexes no \
            search uses or are redundant. Says when a dynamic search makes the use of an index \
            not known. The first call waits for the pass.",
        "inputSchema": {
            "type": "object",
            "properties": {"table": table_property()},
            "required": ["table"],
            "additionalProperties": false
        }
    })
}

fn schema_diff_tool() -> Value {
    json!({
        "name": "schema_diff",
        "description": "The structural difference of two database schemas, as `oxabl db diff` \
            prints it: one line for each added, removed, changed or renamed table, field, \
            index and sequence. Each side is a `.df` file or a folder of `.df` files below the \
            workspace root.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "a": {
                    "type": "string",
                    "description": "The first schema: a `.df` file or a folder of `.df` files."
                },
                "b": {
                    "type": "string",
                    "description": "The second schema: a `.df` file or a folder of `.df` files."
                },
                "renames": {
                    "type": "string",
                    "description": "A rename file in the form of `prodict/dump_inc.p`: \
                        `T,old,new`, `F,table,old,new`, `I,table,old,new`, one for each line."
                },
                "databases": {
                    "type": "boolean",
                    "description": "Compare two folders database by database: the stem of each \
                        `.df` file names its database."
                }
            },
            "required": ["a", "b"],
            "additionalProperties": false
        }
    })
}

fn what_if_tool() -> Value {
    json!({
        "name": "what_if",
        "description": "What changes in the findings of the code if the database schema \
            changes this way: the differences of the two schemas, and for each program that the \
            change can affect, the findings that only the new schema gives and the ones that \
            only the current schema gives. Give a delta (the text of a `.df` of ADD, UPDATE, \
            RENAME and DROP directives) and, or, the new text of a configured schema file. \
            Says what it cannot see: a file it could not read, a dynamic query, an affected \
            file past the limit. The first call waits for the workspace pass.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "delta": {
                    "type": "string",
                    "description": "The text of a `.df` of changes, read after every configured \
                        schema file."
                },
                "deltaDatabases": {
                    "type": "array",
                    "description": "The databases that `delta` changes. Needed with two or more \
                        databases.",
                    "items": {"type": "string"}
                },
                "files": {
                    "type": "array",
                    "description": "The new text of configured schema files. A file that \
                        `[workspace.schema]` does not name is refused.",
                    "items": {
                        "type": "object",
                        "properties": {
                            "path": {
                                "type": "string",
                                "description": "A configured schema file, absolute or relative \
                                    to the workspace root."
                            },
                            "text": {
                                "type": "string",
                                "description": "The whole new text of the file."
                            }
                        },
                        "required": ["path", "text"],
                        "additionalProperties": false
                    }
                }
            },
            "additionalProperties": false
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The list names exactly the tools that `ToolCall` can carry: a tool added
    /// to one and not to the other fails here.
    #[test]
    fn every_listed_tool_deserializes_and_every_call_is_listed() {
        let listed = descriptors();
        let names: Vec<&str> = listed
            .as_array()
            .expect("a list")
            .iter()
            .map(|tool| tool["name"].as_str().expect("a name"))
            .collect();
        let calls = [
            json!({"tool": "check"}),
            json!({"tool": "definition", "path": "a.p", "line": 1, "column": 1}),
            json!({"tool": "references", "path": "a.p", "line": 1, "column": 1}),
            json!({"tool": "hover", "path": "a.p", "line": 1, "column": 1}),
            json!({"tool": "outline", "path": "a.p"}),
            json!({"tool": "workspace_symbols", "query": "x"}),
            json!({"tool": "explain", "path": "a.p"}),
            json!({"tool": "expand", "path": "a.p"}),
            json!({"tool": "effects", "table": "Customer"}),
            json!({"tool": "table_usage", "table": "Customer"}),
            json!({"tool": "field_usage", "table": "Customer", "field": "Name"}),
            json!({"tool": "index_usage", "table": "Customer"}),
            json!({"tool": "schema_diff", "a": "a.df", "b": "b.df"}),
            json!({"tool": "what_if", "delta": "DROP TABLE \"t\"\n.\n"}),
        ];
        assert_eq!(names.len(), calls.len());
        for call in calls {
            let parsed: ToolCall = serde_json::from_value(call.clone()).expect("a tool call");
            let name = call["tool"].as_str().expect("a tool");
            assert!(names.contains(&name), "{name} is not listed");
            let again = serde_json::to_value(&parsed).expect("serializes");
            assert_eq!(
                serde_json::from_value::<ToolCall>(again).expect("reads again"),
                parsed
            );
        }
    }

    #[test]
    fn a_schema_requires_what_the_call_requires() {
        for tool in descriptors().as_array().expect("a list") {
            let schema = &tool["inputSchema"];
            assert_eq!(schema["type"], "object");
            assert_eq!(schema["additionalProperties"], false);
            for required in schema["required"].as_array().into_iter().flatten() {
                let name = required.as_str().expect("a name");
                assert!(
                    schema["properties"].get(name).is_some(),
                    "{} requires {name}, which has no property",
                    tool["name"]
                );
            }
        }
    }
}
