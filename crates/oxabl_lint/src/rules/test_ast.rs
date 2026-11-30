//! Hand-built ASTs for the rule tests. Names, expressions and statements go into
//! one pool for each test thread, and [`with_ctx`] lends that pool to the
//! analysis, as `oxabl_parser::Program::pools` does for a parsed file.

use std::cell::RefCell;

use oxabl_ast::{
    AssignList, AssignPair, AstPools, ExprId, ExprList, Expression, NameId, RunArgList,
    RunArgument, Statement, StmtId, StmtList,
};
use oxabl_common::FileId;
use oxabl_schema::Schema;
use oxabl_semantic::AnalysisContext;

thread_local! {
    static POOLS: RefCell<AstPools> = const { RefCell::new(AstPools::new()) };
}

/// Store `text` and return its handle.
pub(crate) fn name(text: &str) -> NameId {
    POOLS.with(|pools| pools.borrow_mut().names.push(text))
}

/// Store `expression` and return its handle.
pub(crate) fn expr(expression: Expression) -> ExprId {
    POOLS.with(|pools| pools.borrow_mut().exprs.push(expression))
}

/// Store `items` as one list and return its handle.
pub(crate) fn list(items: &[ExprId]) -> ExprList {
    POOLS.with(|pools| pools.borrow_mut().exprs.push_list(items))
}

/// Store `pairs` as one list and return its handle.
pub(crate) fn assigns(pairs: &[AssignPair]) -> AssignList {
    POOLS.with(|pools| pools.borrow_mut().stmts.push_assigns(pairs))
}

/// Store `arguments` as one list and return its handle.
pub(crate) fn run_args(arguments: &[RunArgument]) -> RunArgList {
    POOLS.with(|pools| pools.borrow_mut().stmts.push_run_args(arguments))
}

/// Store `statement` and return its handle.
pub(crate) fn stmt(statement: Statement) -> StmtId {
    POOLS.with(|pools| pools.borrow_mut().stmts.push(statement))
}

/// Store `statements` and one list of them, and return the list. Children of
/// a statement must be stored first.
pub(crate) fn stmts(statements: &[Statement]) -> StmtList {
    POOLS.with(|pools| {
        let mut pools = pools.borrow_mut();
        let ids: Vec<StmtId> = statements
            .iter()
            .map(|s| pools.stmts.push(s.clone()))
            .collect();
        pools.stmts.push_list(&ids)
    })
}

/// Run `f` with a context over `source` and `schema` that reads this thread's
/// pool. Build the tree first: `f` cannot store names, expressions or statements.
pub(crate) fn with_ctx<R>(
    source: &str,
    schema: &Schema,
    f: impl FnOnce(&mut AnalysisContext<'_>) -> R,
) -> R {
    POOLS.with(|pools| {
        let pools = pools.borrow();
        let mut ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &pools);
        f(&mut ctx)
    })
}
