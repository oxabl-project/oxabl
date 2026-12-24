//! The statements of a file, from one walk of its tree. A rule that looks at
//! statements reads a list and walks nothing.

use oxabl_ast::{AstPools, Statement, StatementKind, StmtId, StmtList};

use super::syntactic::{Visitor, walk_block};

/// The statements that rules ask for, each list in walk order.
#[derive(Default)]
pub(crate) struct StatementIndex {
    /// Every statement, each one before the statements it holds.
    all: Vec<StmtId>,
    /// `RUN` statements.
    runs: Vec<StmtId>,
    /// `ASSIGN` statements.
    assigns: Vec<StmtId>,
    /// `IF` statements.
    ifs: Vec<StmtId>,
}

impl StatementIndex {
    pub(crate) fn of(program: StmtList, pools: &AstPools) -> Self {
        let mut builder = Builder {
            pools,
            index: StatementIndex::default(),
        };
        walk_block(&mut builder, pools, program);
        builder.index
    }

    pub(crate) fn all<'a>(&self, pools: &'a AstPools) -> impl Iterator<Item = &'a Statement> {
        each(&self.all, pools)
    }

    pub(crate) fn runs<'a>(&self, pools: &'a AstPools) -> impl Iterator<Item = &'a Statement> {
        each(&self.runs, pools)
    }

    pub(crate) fn assigns<'a>(&self, pools: &'a AstPools) -> impl Iterator<Item = &'a Statement> {
        each(&self.assigns, pools)
    }

    pub(crate) fn ifs<'a>(&self, pools: &'a AstPools) -> impl Iterator<Item = &'a Statement> {
        each(&self.ifs, pools)
    }
}

fn each<'a>(ids: &[StmtId], pools: &'a AstPools) -> impl Iterator<Item = &'a Statement> {
    ids.iter().map(|&id| pools.stmt(id))
}

struct Builder<'a> {
    pools: &'a AstPools,
    index: StatementIndex,
}

impl Visitor for Builder<'_> {
    const EXPRESSIONS: bool = false;

    fn statement_id(&mut self, id: StmtId) {
        self.index.all.push(id);
        let list = match self.pools.stmt(id).kind {
            StatementKind::Run { .. } => &mut self.index.runs,
            StatementKind::Assign { .. } => &mut self.index.assigns,
            StatementKind::If { .. } => &mut self.index.ifs,
            _ => return,
        };
        list.push(id);
    }
}
