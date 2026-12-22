//! `table-write-policy` lint (ABLSEC019), group `security`.
//!
//! Fires on a statement that creates, updates or deletes a record of a table
//! whose writers the policy lists, in a file that the list does not name.
//!
//! # Why
//!
//! Some tables must have one set of programs that write them, so that every
//! write runs the same checks.
//!
//! ```toml
//! [workspace.lint.security.writers]
//! AccountEntry = ["ledger/**"]
//! ```
//!
//! # What is and is not reported
//!
//! With two or more databases a key may be `db.table`, with the logical name of
//! the database or an alias of it, and the finding names `db.table`.
//!
//! The writes are those of [`oxabl_effects`]. The statement is judged by the
//! file that holds it: an include file by its own path, whichever program
//! includes it. A trigger procedure is a file like any other.
//!
//! Not reported:
//!
//! - a table with no entry;
//! - a temp-table;
//! - with two or more databases, a name that is ambiguous or whose table is
//!   not known;
//! - with a schema, a table that the schema does not have;
//! - with no schema, a table that only a pattern covers: nothing shows that the
//!   name is a table;
//! - a write that the effects do not show, such as one through a dynamic
//!   buffer.

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::FileEffects;
use oxabl_schema::TableId;
use oxabl_scope::{FileScopes, Table};
use oxabl_semantic::AnalysisContext;

use super::ABLSEC019;
use super::handle_support::warning;
use super::security_support;
use crate::groups;

pub const NAME: &str = "table-write-policy";
pub const GROUP: &str = groups::SECURITY;
pub const DESCRIPTION: &str = "A write of a table from a file that the policy does not allow";
pub const HELP: &str = "Write the table through a program that the policy allows, or add this \
                        file to the list of the table in `[workspace.lint.security.writers]`.";
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;

/// Run the check over one file.
pub fn check(
    effects: &FileEffects,
    _scopes: &FileScopes,
    program: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    let policy = ctx.lint_severities.security_policy();
    if policy.is_empty() {
        return Vec::new();
    }
    security_support::writes(effects, program, ctx, |e| written_table(ctx, &e.table))
        .into_iter()
        .filter(|write| {
            let file = security_support::file_of(ctx, write.statement);
            let (table, id, in_schema) = write.what;
            let databases: Vec<&str> = id
                .map(|id| ctx.schema.declared_names(ctx.schema.database_of(id)))
                .into_iter()
                .flatten()
                .collect();
            !policy.may_write(table, &databases, in_schema, file)
        })
        .map(|write| {
            let (name, id, _) = write.what;
            let shown = id.map_or(name, |id| ctx.schema.qualified_name(id));
            warning(
                ctx,
                ABLSEC019,
                format!(
                    "This statement {} `{}`, and `[workspace.lint.security.writers]` \
                     does not allow this file to write that table",
                    security_support::verb(write.effect.op),
                    shown
                ),
                HELP.to_string(),
                write.statement,
            )
        })
        .collect()
}

/// The name of a written database table, its id when the schema has two or
/// more databases, and whether the schema has it.
fn written_table<'a>(
    ctx: &AnalysisContext,
    table: &'a Table,
) -> Option<(&'a str, Option<TableId>, bool)> {
    let (written, id, in_schema) = match table {
        Table::Database { name, id, .. } => (name, ctx.schema.is_multi().then_some(*id), true),
        // With a schema, an unknown name is not a table of the database.
        Table::Unknown(name) if !ctx.schema_loaded => (name, None, false),
        Table::Unknown(_)
        | Table::TempTable { .. }
        | Table::Ambiguous { .. }
        | Table::NotKnown { .. } => return None,
    };
    let name = written.rsplit_once('.').map_or(&**written, |(_, t)| t);
    Some((name, id, in_schema))
}
