//! What a statement holds: the statements inside it, and the name it declares.

use crate::{
    AstPools, Identifier, OnAction, OnKind, ParameterType, Statement, StatementKind, StmtId,
    StmtList,
};

/// Calls `f` with the statement lists that `statement` holds, last list first,
/// so a stack that pops them sees source order.
pub fn child_lists<'a>(
    pools: &'a AstPools,
    statement: &'a Statement,
    mut f: impl FnMut(&'a [StmtId]),
) {
    use std::slice::from_ref;
    let mut list = |list: &StmtList| f(pools.stmts(*list));
    match &statement.kind {
        StatementKind::Do { body, .. }
        | StatementKind::Repeat { body, .. }
        | StatementKind::ForEach { body, .. }
        | StatementKind::Catch { body, .. }
        | StatementKind::Finally { body }
        | StatementKind::Block(body)
        | StatementKind::Class { body, .. }
        | StatementKind::Interface { body, .. }
        | StatementKind::Procedure { body, .. }
        | StatementKind::Destructor { body } => list(body),
        StatementKind::Function {
            body,
            prototype_parameters,
            ..
        } => {
            list(body);
            list(prototype_parameters);
        }
        StatementKind::Method {
            parameters, body, ..
        }
        | StatementKind::Constructor {
            parameters, body, ..
        } => {
            list(body);
            list(parameters);
        }
        StatementKind::DefineEvent { parameters, .. } => list(parameters),
        StatementKind::Property(_)
        | StatementKind::If { .. }
        | StatementKind::Case { .. }
        | StatementKind::PreprocIf(_) => branch_lists(pools, statement, f),
        StatementKind::On {
            kind:
                OnKind::UiEvent {
                    action: OnAction::Block(block),
                    ..
                }
                | OnKind::DbEvent {
                    action: OnAction::Block(block),
                    ..
                },
        } => f(from_ref(block)),
        StatementKind::Label { body, .. } => f(from_ref(body)),
        _ => {}
    }
}

/// [`child_lists`] of a statement that holds more than one list.
fn branch_lists<'a>(
    pools: &'a AstPools,
    statement: &'a Statement,
    mut f: impl FnMut(&'a [StmtId]),
) {
    use std::slice::from_ref;
    let mut list = |list: &StmtList| f(pools.stmts(*list));
    match &statement.kind {
        StatementKind::Property(def) => {
            // The parser reads GET before SET, and the parameters of each precede its body.
            list(&def.set_body.unwrap_or_default());
            list(&def.set_parameters);
            list(&def.get_body.unwrap_or_default());
            list(&def.get_parameters);
        }
        StatementKind::If {
            then_branch,
            else_branch,
            ..
        } => {
            if let Some(else_branch) = else_branch {
                f(from_ref(else_branch));
            }
            f(from_ref(then_branch));
        }
        StatementKind::Case {
            when_branches,
            otherwise,
            ..
        } => {
            if let Some(otherwise) = otherwise {
                list(otherwise);
            }
            for branch in when_branches.iter().rev() {
                list(&branch.body);
            }
        }
        StatementKind::PreprocIf(preproc) => {
            if let Some(else_branch) = &preproc.else_branch {
                list(else_branch);
            }
            for (_, branch) in preproc.elseif_branches.iter().rev() {
                list(branch);
            }
            list(&preproc.then_branch);
        }
        _ => {}
    }
}

/// The name that `kind` declares, for a statement that declares one.
#[must_use]
pub fn declared_name(kind: &StatementKind) -> Option<&Identifier> {
    Some(match kind {
        StatementKind::VariableDeclaration { name, .. }
        | StatementKind::Procedure { name, .. }
        | StatementKind::Function { name, .. }
        | StatementKind::Method { name, .. }
        | StatementKind::DefineBuffer { name, .. }
        | StatementKind::DefineDataSource { name, .. }
        | StatementKind::DefineEvent { name, .. }
        | StatementKind::DefineStream { name }
        | StatementKind::DefineFrame { name, .. }
        | StatementKind::DefineWidget { name }
        | StatementKind::Class { name, .. }
        | StatementKind::Interface { name, .. } => name,
        StatementKind::DefineParameter { param_type, .. } => match param_type {
            ParameterType::Variable { name, .. }
            | ParameterType::Handle { name, .. }
            | ParameterType::Buffer { name, .. } => name,
        },
        StatementKind::Property(def) => &def.name,
        StatementKind::DefineDataset(def) => &def.name,
        StatementKind::DefineTempTable(def) => &def.name,
        _ => return None,
    })
}
