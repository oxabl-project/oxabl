//! `descending-inherited` lint (DB015), group `strict.access`.
//!
//! Fires on a temp-table index in which a component with no direction of its
//! own follows a `DESCENDING` one.
//!
//! # Why
//!
//! In `INDEX i a b DESCENDING c` the component `c` is descending too: a
//! component that has no `ASCENDING` or `DESCENDING` of its own takes the
//! direction of the one before it. OpenEdge 12.8.9 gave `a,0,b,1,c,1` for
//! `INDEX-INFORMATION(1)` of that index (the digit after a field name is 1 for
//! descending), and `a,0,b,1,c,0` when `c` is written `c ASCENDING`. The order
//! can be what the author wants. The word makes it plain, and a reader does not
//! have to remember the rule.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD OrderNum AS INTEGER
//!     FIELD LineNum AS INTEGER
//!     FIELD Price AS DECIMAL
//!     INDEX ByPrice IS PRIMARY OrderNum LineNum DESCENDING Price.
//! ```
//!
//! Fixed: each component says its direction.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD OrderNum AS INTEGER
//!     FIELD LineNum AS INTEGER
//!     FIELD Price AS DECIMAL
//!     INDEX ByPrice IS PRIMARY OrderNum LineNum DESCENDING Price DESCENDING.
//! ```
//!
//! # What is and is not reported
//!
//! One finding for each index, on its first component with no direction that
//! follows a `DESCENDING` one, directly or through other components with no
//! direction. The fix writes `DESCENDING` after each component of the index that
//! takes its direction from one before it, which keeps the order that the index
//! has and leaves nothing for a second run. OpenEdge 12.8.9 gave these `INDEX-INFORMATION`
//! rows:
//!
//! | Index | Directions of a, b, c, d |
//! | --- | --- |
//! | `a b DESCENDING c` | 0, 1, 1 |
//! | `a b DESCENDING c ASCENDING` | 0, 1, 0 |
//! | `a DESCENDING b c ASCENDING d` | 1, 1, 0, 0 |
//! | `a DESCENDING b ASCENDING c` | 1, 0, 0 |
//! | `a ASCENDING b DESCENDING c ASCENDING` | 0, 1, 0 |
//! | `a DESC b` | 1, 1 |
//!
//! Not reported:
//!
//! - an index with a component before `DESCENDING` that has no direction (`a b
//!   DESCENDING`): it is ascending, and says nothing about the next one;
//! - a component after `ASCENDING`, which is ascending;
//! - an index of a database table, which the schema file writes with a
//!   direction on every component;
//! - a definition in which an `&IF` chain starts or ends, or a reference gave no
//!   text: another build can have other words there, and a fix would write
//!   `DESCENDING` into all of them;
//! - a file the parser recovered from, or where an include did not arrive.
//!
//! The fix is offered for a definition that the file itself writes. It is not
//! offered for text from an include.

use oxabl_ast::{Identifier, SortDirection, Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Edit, Fix, Label, Severity};
use oxabl_semantic::{AnalysisContext, Semantic};

use crate::RunShared;

use super::DB015;
use super::pitfall_support::may_differ;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "descending-inherited";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Info;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A temp-table index component with no direction after a DESCENDING one: it is descending too";

/// The title of the fix.
pub const FIX_TITLE: &str = "Add DESCENDING";

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// [`run`] over what a registry run shares.
pub(crate) fn check(
    program: StmtList,
    _sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    if ctx.parse_recovered || !ctx.elided_includes.is_empty() {
        return Vec::new();
    }
    let mut v = Definitions {
        ctx,
        diags: Vec::new(),
    };
    for stmt in shared.statement_lists(program, ctx).all(ctx.pools) {
        v.statement(stmt);
    }
    v.diags
}

struct Definitions<'a> {
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
}

impl Definitions<'_> {
    fn statement(&mut self, stmt: &Statement) {
        let StatementKind::DefineTempTable(def) = &stmt.kind else {
            return;
        };
        let pools = self.ctx.pools;
        // An `&IF` chain or a lost reference can change the directions that
        // the compiler reads, and a fix could write a word into the wrong
        // build.
        if may_differ(self.ctx, stmt.span) {
            return;
        }
        for index in &def.indexes {
            let mut from: Option<&Identifier> = None;
            let mut inherited: Vec<&Identifier> = Vec::new();
            let mut first_from = None;
            for field in &index.fields {
                match field.direction {
                    Some(SortDirection::Descending) => from = Some(&field.name),
                    Some(SortDirection::Ascending) => from = None,
                    None if from.is_some() => {
                        first_from = first_from.or(from);
                        inherited.push(&field.name);
                    }
                    None => {}
                }
            }
            if !inherited.is_empty() {
                self.report(stmt, pools.ident(index.name), &inherited, first_from);
            }
        }
    }
}

impl Definitions<'_> {
    fn report(
        &mut self,
        stmt: &Statement,
        index: &str,
        inherited: &[&Identifier],
        from: Option<&Identifier>,
    ) {
        let pools = self.ctx.pools;
        let field = inherited[0];
        let name = pools.ident(*field);
        let mut d = Diagnostic::info(
            DB015,
            format!("`{name}` has no direction in the index `{index}`, and sorts descending like the component before it"),
            file_span(self.ctx, field.span),
        )
        .with_help(format!(
            "Write `{name} DESCENDING` to say so, or `{name} ASCENDING` to sort it ascending."
        ));
        if let Some(from) = from {
            d.labels.push(Label {
                span: file_span(self.ctx, from.span),
                message: format!("`{}` is DESCENDING", pools.ident(*from)),
            });
        }
        if let Some(fix) = self.fix(stmt, inherited) {
            d = d.with_fix(fix);
        }
        self.diags.push(d);
    }

    /// The `Add DESCENDING` fix, with one insertion after each inherited
    /// component of the index, or `None` when the place is not certain.
    fn fix(&self, stmt: &Statement, inherited: &[&Identifier]) -> Option<Fix> {
        // The collector never keeps a fix in an include: no work for it.
        if self.ctx.in_include(stmt.span) {
            return None;
        }
        let edit = |name: &Identifier| Edit {
            span: file_span(
                self.ctx,
                Span {
                    start: name.span.end,
                    end: name.span.end,
                },
            ),
            new_text: " DESCENDING".to_string(),
            statement: file_span(self.ctx, stmt.span),
        };
        let mut fix = Fix::new(FIX_TITLE, edit(inherited[0]), true);
        fix.edits
            .extend(inherited[1..].iter().map(|name| edit(name)));
        Some(fix)
    }
}
