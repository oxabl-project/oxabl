//! Whether an `&IF` stands around a declaration: another compile may then
//! declare other members than this one.

use oxabl_ast::{AstPools, StatementKind, StmtList};
use oxabl_parser::Program;

/// Whether an `&IF` of `program`, outside every body, holds a declaration or
/// an include.
pub(crate) fn declares_conditionally(program: &Program) -> bool {
    conditional(program.statements, &program.pools)
}

/// Recursion is bounded by the nesting limit of the parser.
fn conditional(list: StmtList, pools: &AstPools) -> bool {
    pools.stmt_iter(list).any(|stmt| match &stmt.kind {
        StatementKind::PreprocIf(branches) => std::iter::once(branches.then_branch)
            .chain(branches.elseif_branches.iter().map(|(_, b)| *b))
            .chain(branches.else_branch)
            .any(|list| declares(list, pools)),
        StatementKind::Block(inner) | StatementKind::VariableDeclarationList(inner) => {
            conditional(*inner, pools)
        }
        StatementKind::Class { body, .. } | StatementKind::Interface { body, .. } => {
            conditional(*body, pools)
        }
        _ => false,
    })
}

fn declares(list: StmtList, pools: &AstPools) -> bool {
    pools.stmt_iter(list).any(|stmt| match &stmt.kind {
        StatementKind::Block(inner) | StatementKind::VariableDeclarationList(inner) => {
            declares(*inner, pools)
        }
        StatementKind::PreprocIf(branches) => std::iter::once(branches.then_branch)
            .chain(branches.elseif_branches.iter().map(|(_, b)| *b))
            .chain(branches.else_branch)
            .any(|list| declares(list, pools)),
        StatementKind::IncludeReference { .. }
        | StatementKind::IncludeArgReference { .. }
        | StatementKind::Class { .. }
        | StatementKind::Interface { .. }
        | StatementKind::Method { .. }
        | StatementKind::Constructor { .. }
        | StatementKind::Property(_)
        | StatementKind::VariableDeclaration { .. }
        | StatementKind::DefineTempTable(_)
        | StatementKind::DefineBuffer { .. }
        | StatementKind::DefineDataset(_)
        | StatementKind::DefineEvent { .. } => true,
        _ => false,
    })
}
