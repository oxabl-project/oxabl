//! Whether an `&IF` stands around a declaration: another compile may then
//! declare other items than this one.

use oxabl_ast::{AstPools, StatementKind, StmtList};
use oxabl_parser::Program;
use rustc_hash::FxHashSet;

/// What an `&IF` stands around.
#[derive(Debug, Default)]
pub(crate) struct Conditions {
    /// A declaration or an include outside every body.
    pub unit: bool,
    /// The internal procedures, by name in lower case, with a parameter that
    /// an `&IF` of their body is around.
    pub routines: FxHashSet<String>,
}

impl Conditions {
    pub fn add(&mut self, other: Conditions) {
        self.unit |= other.unit;
        self.routines.extend(other.routines);
    }
}

/// The conditions of `program`. In a procedure or window file, a variable or
/// buffer that is not shared is no part of the surface.
pub(crate) fn conditions(program: &Program, is_procedure: bool) -> Conditions {
    let walk = Walk {
        pools: &program.pools,
        is_procedure,
    };
    let mut found = Conditions::default();
    walk.list(program.statements, false, &mut found);
    found
}

/// Whether `list` has a `DEFINE PARAMETER` that an `&IF` is around.
pub(crate) fn has_conditional_parameter(program: &Program) -> bool {
    conditional_parameter(program.statements, &program.pools, false)
}

/// Recursion is bounded by the nesting limit of the parser.
fn conditional_parameter(list: StmtList, pools: &AstPools, inside_if: bool) -> bool {
    pools.stmt_iter(list).any(|stmt| match &stmt.kind {
        StatementKind::DefineParameter { .. } => inside_if,
        StatementKind::IncludeReference { .. } | StatementKind::IncludeArgReference { .. } => {
            inside_if
        }
        StatementKind::Block(inner) => conditional_parameter(*inner, pools, inside_if),
        StatementKind::PreprocIf(branches) => std::iter::once(branches.then_branch)
            .chain(branches.elseif_branches.iter().map(|(_, b)| *b))
            .chain(branches.else_branch)
            .any(|list| conditional_parameter(list, pools, true)),
        _ => false,
    })
}

struct Walk<'a> {
    pools: &'a AstPools,
    is_procedure: bool,
}

impl Walk<'_> {
    /// Recursion is bounded by the nesting limit of the parser.
    fn list(&self, list: StmtList, inside_if: bool, found: &mut Conditions) {
        for stmt in self.pools.stmt_iter(list) {
            match &stmt.kind {
                StatementKind::PreprocIf(branches) => {
                    let all = std::iter::once(branches.then_branch)
                        .chain(branches.elseif_branches.iter().map(|(_, b)| *b))
                        .chain(branches.else_branch);
                    for branch in all {
                        self.list(branch, true, found);
                    }
                }
                StatementKind::Block(inner) | StatementKind::VariableDeclarationList(inner) => {
                    self.list(*inner, inside_if, found);
                }
                StatementKind::Class { body, .. } | StatementKind::Interface { body, .. } => {
                    found.unit |= inside_if;
                    self.list(*body, inside_if, found);
                }
                StatementKind::Procedure { name, body, .. } => {
                    found.unit |= inside_if;
                    if conditional_parameter(*body, self.pools, false) {
                        let name = self.pools.ident(*name).to_ascii_lowercase();
                        found.routines.insert(name);
                    }
                }
                kind => found.unit |= inside_if && self.declares(kind),
            }
        }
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
