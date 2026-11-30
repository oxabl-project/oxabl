//! The routines of a text: where a declared name is visible.
//!
//! A variable, a parameter or a `CATCH` name that a routine or a trigger block
//! declares hides a class of the same name only inside it. A declaration
//! outside every routine is visible in the whole text.

use oxabl_ast::StatementKind;
use oxabl_parser::Program;

/// The byte range where a declaration is visible.
pub(super) type Scope = (usize, usize);

/// The scope of a declaration outside every routine.
const FILE: Scope = (0, usize::MAX);

/// The byte ranges of the routines of one text.
#[derive(Debug, Default)]
pub(super) struct Scopes {
    /// `None` when the text has no usable tree: no declaration is then known
    /// to hide a name.
    ranges: Option<Vec<Scope>>,
}

impl Scopes {
    /// The routines of `program`, or no knowledge when it has a parse error.
    pub fn of_program(program: &Program) -> Self {
        if !program.errors.is_empty() {
            return Scopes::default();
        }
        let mut ranges = Vec::new();
        for stmt in program.pools.stmts.nodes() {
            let span = |s: oxabl_ast::Span| (s.start as usize, s.end as usize);
            match &stmt.kind {
                StatementKind::Procedure { .. }
                | StatementKind::Function { .. }
                | StatementKind::Method { .. }
                | StatementKind::Constructor { .. }
                | StatementKind::Destructor { .. }
                | StatementKind::Catch { .. }
                | StatementKind::On { .. } => ranges.push(span(stmt.span)),
                StatementKind::Property(property) => {
                    ranges.extend(property.get_span.into_iter().map(span));
                    ranges.extend(property.set_span.into_iter().map(span));
                }
                _ => {}
            }
        }
        Scopes {
            ranges: Some(ranges),
        }
    }

    /// The scope of a declaration at byte `at`: the smallest routine that holds
    /// it, or the whole text. `None` when no declaration can be trusted.
    pub fn declared_at(&self, at: usize) -> Option<Scope> {
        Some(self.innermost(self.ranges.as_ref()?, at))
    }

    /// The scope that a use at byte `at` stands in.
    pub fn used_at(&self, at: usize) -> Scope {
        self.ranges
            .as_ref()
            .map_or(FILE, |ranges| self.innermost(ranges, at))
    }

    fn innermost(&self, ranges: &[Scope], at: usize) -> Scope {
        ranges
            .iter()
            .filter(|&&(start, end)| start <= at && at < end)
            .min_by_key(|&&(start, end)| end - start)
            .copied()
            .unwrap_or(FILE)
    }
}

/// Whether a declaration with `declared` hides a use that stands in `used`.
pub(super) fn hides(declared: Scope, used: Scope) -> bool {
    declared.0 <= used.0 && used.1 <= declared.1
}
