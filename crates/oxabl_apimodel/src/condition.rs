//! Whether a branch that another compile could choose otherwise stands around
//! a declaration: that compile may then declare other items than this one.

use oxabl_ast::{AstPools, Span, Statement, StatementKind, StmtList};
use oxabl_lexer::{Kind, Token};
use oxabl_parser::Program;
use rustc_hash::FxHashSet;

/// Parts of one file, sorted and merged: the bodies of the branches that
/// another compile could choose otherwise, or of the routines.
#[derive(Debug, Default)]
pub(crate) struct Varying(Vec<Span>);

impl Varying {
    pub fn new(mut bodies: Vec<Span>) -> Varying {
        bodies.sort_unstable_by_key(|b| b.start);
        bodies.dedup_by(|next, kept| {
            let overlaps = next.start <= kept.end;
            if overlaps {
                kept.end = kept.end.max(next.end);
            }
            overlaps
        });
        Varying(bodies)
    }

    /// Whether `at` is in a body and is not its first byte.
    pub fn surrounds(&self, at: u32) -> bool {
        let after = self.0.partition_point(|b| b.start < at);
        after > 0 && at < self.0[after - 1].end
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    pub fn contains(&self, at: u32) -> bool {
        let after = self.0.partition_point(|b| b.start <= at);
        after > 0 && at < self.0[after - 1].end
    }

    /// Whether a body starts after `from` and not after `to`.
    pub fn starts_within(&self, from: u32, to: u32) -> bool {
        let next = self.0.partition_point(|b| b.start <= from);
        self.0.get(next).is_some_and(|b| b.start <= to)
    }
}

/// What a varying branch stands around.
#[derive(Debug, Default)]
pub(crate) struct Conditions {
    /// A declaration or an include outside every body.
    pub unit: bool,
    /// The internal procedures, by name in lower case, with a parameter that
    /// a varying branch of their body is around.
    pub routines: FxHashSet<String>,
}

impl Conditions {
    pub fn add(&mut self, other: Conditions) {
        self.unit |= other.unit;
        self.routines.extend(other.routines);
    }
}

/// The conditions of `program`, the parse of a file as written. In a procedure
/// or window file, a variable or buffer that is not shared is no part of the
/// surface.
pub(crate) fn conditions(
    program: &Program,
    tokens: &[Token],
    is_procedure: bool,
    varying: &Varying,
) -> Conditions {
    let walk = Walk {
        pools: &program.pools,
        tokens,
        is_procedure,
        varying,
    };
    let mut found = Conditions::default();
    walk.list(program.statements, &mut found);
    found
}

/// Whether `list` has a `DEFINE PARAMETER` that a varying branch is around.
pub(crate) fn has_conditional_parameter(program: &Program, varying: &Varying) -> bool {
    conditional_parameter(program.statements, &program.pools, varying)
}

/// The lists of the branches of an `&IF`.
fn branches(statement: &Statement) -> impl Iterator<Item = StmtList> + '_ {
    let chain = match &statement.kind {
        StatementKind::PreprocIf(chain) => Some(chain),
        _ => None,
    };
    chain.into_iter().flat_map(|chain| {
        std::iter::once(chain.then_branch)
            .chain(chain.elseif_branches.iter().map(|(_, b)| *b))
            .chain(chain.else_branch)
    })
}

/// Recursion is bounded by the nesting limit of the parser.
fn conditional_parameter(list: StmtList, pools: &AstPools, varying: &Varying) -> bool {
    pools.stmt_iter(list).any(|stmt| match &stmt.kind {
        StatementKind::DefineParameter { .. }
        | StatementKind::IncludeReference { .. }
        | StatementKind::IncludeArgReference { .. } => varying.contains(stmt.span.start),
        StatementKind::Block(inner) => conditional_parameter(*inner, pools, varying),
        StatementKind::PreprocIf(_) => {
            branches(stmt).any(|list| conditional_parameter(list, pools, varying))
        }
        _ => false,
    })
}

struct Walk<'a> {
    pools: &'a AstPools,
    tokens: &'a [Token],
    is_procedure: bool,
    varying: &'a Varying,
}

impl Walk<'_> {
    /// Recursion is bounded by the nesting limit of the parser.
    fn list(&self, list: StmtList, found: &mut Conditions) {
        for stmt in self.pools.stmt_iter(list) {
            let varies = self.varying.contains(stmt.span.start);
            match &stmt.kind {
                StatementKind::PreprocIf(_) => {
                    for branch in branches(stmt) {
                        self.list(branch, found);
                    }
                }
                StatementKind::Block(inner) | StatementKind::VariableDeclarationList(inner) => {
                    self.list(*inner, found);
                }
                StatementKind::Class { body, .. } | StatementKind::Interface { body, .. } => {
                    found.unit |= varies;
                    self.list(*body, found);
                }
                StatementKind::Procedure { name, body, .. } => {
                    found.unit |= varies;
                    if conditional_parameter(*body, self.pools, self.varying) {
                        let name = self.pools.ident(*name).to_ascii_lowercase();
                        found.routines.insert(name);
                    }
                }
                kind => found.unit |= varies && (self.declares(kind) || self.defines_shared(stmt)),
            }
        }
    }

    /// `DEFINE [NEW [GLOBAL]] SHARED`, from the words: the tree does not keep
    /// them for a stream, a query or a frame.
    fn defines_shared(&self, stmt: &Statement) -> bool {
        let from = self.tokens.partition_point(|t| t.start < stmt.span.start);
        let mut words = self.tokens[from..]
            .iter()
            .filter(|t| t.kind != Kind::Comment);
        words.next().is_some_and(|t| t.kind == Kind::Define)
            && words
                .find(|t| !matches!(t.kind, Kind::New | Kind::Global))
                .is_some_and(|t| t.kind == Kind::Shared)
    }

    fn declares(&self, kind: &StatementKind) -> bool {
        match kind {
            StatementKind::IncludeReference { .. }
            | StatementKind::IncludeArgReference { .. }
            | StatementKind::Method { .. }
            | StatementKind::Constructor { .. }
            | StatementKind::Property(_)
            | StatementKind::Function { .. }
            | StatementKind::DefineParameter { .. }
            | StatementKind::DefineTempTable(_)
            | StatementKind::DefineDataset(_)
            | StatementKind::DefineEvent { .. } => true,
            StatementKind::VariableDeclaration {
                is_shared,
                is_new_shared,
                is_new_global_shared,
                ..
            }
            | StatementKind::DefineBuffer {
                is_shared,
                is_new_shared,
                is_new_global_shared,
                ..
            } => !self.is_procedure || *is_shared || *is_new_shared || *is_new_global_shared,
            _ => false,
        }
    }
}
