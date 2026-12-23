//! `metaschema-write` lint (ABLSEC018), group `security`.
//!
//! Fires on a statement that creates, updates or deletes a record of a table of
//! the OpenEdge metaschema, such as `_User`.
//!
//! # Why
//!
//! The metaschema holds the users, the permissions and the schema of the
//! database. A program that writes it can add a user or change who may read a
//! table.
//!
//! ```abl
//! CREATE _User.
//! ```
//!
//! # What is and is not reported
//!
//! The writes are those of [`oxabl_effects`]: through a buffer, with a
//! database name (`db._User`), `BUFFER-COPY`, a field assignment and the
//! rest. With two or more databases each one has a metaschema: the finding
//! names `db._User`, and a bare `_User`, which the compiler may find
//! ambiguous, is reported because each table it may be is a metaschema table. The tables are those of the built-in metaschema
//! (`oxabl_schema::metaschema`), so the rule needs no schema of the project.
//!
//! Not reported:
//!
//! - a temp-table, and a table of the loaded schema that has the name of a
//!   metaschema table;
//! - a write that the effects do not show, such as one through a dynamic
//!   buffer (`CREATE BUFFER h FOR TABLE "_User"`).

use std::borrow::Cow;

use oxabl_ast::StmtList;
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::FileEffects;
use oxabl_schema::{fold_atom, metaschema};
use oxabl_scope::{FileScopes, Table};
use oxabl_semantic::AnalysisContext;

use super::ABLSEC018;
use super::handle_support::warning;
use super::security_support;
use crate::groups;

pub const NAME: &str = "metaschema-write";
pub const GROUP: &str = groups::SECURITY;
pub const DESCRIPTION: &str = "A write of a metaschema table such as `_User`";
pub const HELP: &str = "The metaschema holds the users, permissions and schema of the database. \
                        Leave the write to the data administration tools, or turn the rule off \
                        for the directory of an administration program.";
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;

/// Run the check over one file.
pub fn check(
    effects: &FileEffects,
    _scopes: &FileScopes,
    program: StmtList,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    security_support::writes(effects, program, ctx, |e| metaschema_table(ctx, &e.table))
        .into_iter()
        .map(|write| {
            warning(
                ctx,
                ABLSEC018,
                format!(
                    "This statement {} the metaschema table `{}`",
                    security_support::verb(write.effect.op),
                    write.what
                ),
                HELP.to_string(),
                write.statement,
            )
        })
        .collect()
}

/// The metaschema table that `table` is, by its own spelling, with its
/// database when the schema has two or more.
fn metaschema_table<'a>(ctx: &AnalysisContext<'a>, table: &'a Table) -> Option<Cow<'a, str>> {
    let written = match table {
        Table::Database { id, .. } if ctx.schema.is_multi() => {
            return table.qualified_name().filter(|_| id.is_builtin());
        }
        // The name has no one table. It is a write of a metaschema table when
        // each table it may be is one.
        Table::Ambiguous { candidates, .. } | Table::NotKnown { candidates, .. } => {
            let first = candidates
                .iter()
                .all(|id| id.is_builtin())
                .then(|| candidates.first());
            let found = ctx.schema.get_by_id(*first??)?;
            return Some(Cow::Borrowed(&found.display_name));
        }
        Table::Database { name, .. } | Table::Unknown(name) => name,
        Table::TempTable { .. } => return None,
    };
    let name = written.rsplit_once('.').map_or(&**written, |(_, t)| t);
    // Every metaschema table starts with `_`. With two or more databases the scope analysis
    // names the table: a name it left unknown is not reported.
    if !name.starts_with('_') || ctx.schema.is_multi() {
        return None;
    }
    let catalog = metaschema();
    let found = catalog.get_by_id(catalog.resolve_table(&fold_atom(name))?)?;
    // A table of the loaded schema with that name is the project's own.
    if ctx.schema_loaded
        && !ctx
            .schema
            .table(&found.display_name)
            .is_some_and(|t| std::ptr::eq(t, found))
    {
        return None;
    }
    Some(Cow::Borrowed(&found.display_name))
}
