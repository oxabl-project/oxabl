//! The expressions of a file by kind, from one walk of its tree. A rule that
//! looks at one kind reads that list and walks nothing.

use oxabl_ast::{AstPools, ExprId, Expression, ExpressionKind, StmtList};

use super::syntactic::{Visitor, walk_block};

/// The expressions that rules ask for, each list in walk order.
#[derive(Default)]
pub(crate) struct ExpressionIndex {
    pub(crate) function_calls: Vec<ExprId>,
    pub(crate) method_calls: Vec<ExprId>,
    /// `NEW` expressions.
    pub(crate) news: Vec<ExprId>,
    /// Array subscripts, `a[i]`.
    pub(crate) subscripts: Vec<ExprId>,
}

impl ExpressionIndex {
    pub(crate) fn of(program: StmtList, pools: &AstPools) -> Self {
        let mut builder = Builder {
            pools,
            index: ExpressionIndex::default(),
        };
        walk_block(&mut builder, pools, program);
        builder.index
    }
}

struct Builder<'a> {
    pools: &'a AstPools,
    index: ExpressionIndex,
}

impl Visitor for Builder<'_> {
    fn expression_id(&mut self, id: ExprId) {
        let list = match self.pools.expr(id).kind {
            ExpressionKind::FunctionCall { .. } => &mut self.index.function_calls,
            ExpressionKind::MethodCall { .. } => &mut self.index.method_calls,
            ExpressionKind::New { .. } => &mut self.index.news,
            ExpressionKind::ArrayAccess { .. } => &mut self.index.subscripts,
            _ => return,
        };
        list.push(id);
    }

    fn expression(&mut self, _expr: &Expression) {}
}
