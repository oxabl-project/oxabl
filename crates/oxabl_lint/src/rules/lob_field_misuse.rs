//! `lob-field-misuse` lint (LINT0008).
//!
//! Fires where a BLOB or CLOB field is used in a way that the compiler refuses.
//! Every context below was compiled against a real OpenEdge 12.8 AVM and
//! refused; the snippet ids (`L01` ...) name those compiles, and the numbers
//! are the compiler's message numbers.
//!
//! # Why
//!
//! A large object is not a value that ABL operators take. A program that
//! compares, joins or prints one does not compile, and the schema says which
//! fields are large objects, so the check needs no flow analysis. The fix is to
//! move the data with `COPY-LOB` into a `LONGCHAR` or a `MEMPTR`, and to work on
//! that.
//!
//! ```abl
//! /* lobt.cl is a CLOB field, lobt.b is a BLOB field */
//! IF lobt.cl = "x" THEN RETURN.
//! lobt.b = "abc".
//! DISPLAY lobt.cl.
//! ```
//!
//! # What is reported
//!
//! | Context | Snippets | Error |
//! |---|---|---|
//! | a character value assigned to a BLOB field (`lobt.b = "abc".`) | L01 | 223 |
//! | a BLOB field assigned to a CLOB field (`lobt.cl = lobt.b.`) | L12 | 223 |
//! | a CLOB field `=` a character value | L16 | 223 |
//! | a CLOB field `>`, `<`, `>=` or `<=` a character value | L19 | 11837, 223 |
//! | a CLOB field `BEGINS` a character value | L20 | 223 |
//! | a CLOB field `MATCHES` a character value | L21 | 223 |
//! | a BLOB or CLOB field in the `WHERE` of `FOR EACH` or `FIND`, also inside
//!   a function call such as `LENGTH(lobt.cl)` | L22, L23, L24, and the
//!   `LENGTH` compile | 11420 |
//! | a BLOB or CLOB field shown by `DISPLAY`, `MESSAGE` or `PUT`, also in an
//!   editor (`VIEW-AS EDITOR [LARGE] SIZE`) and with a frame | L25, L26, L27,
//!   L28, and the editor compiles | 11382 |
//! | a CLOB field as the first argument of `SUBSTRING` | L32 | 223 |
//! | a CLOB field `+` a character value | L33 | 223 |
//!
//! The compiler gave the same result for a temp-table field as for a database
//! field (L01 to L33 ran on both). The rule judges the type of each operand, so
//! a field whose type is not known gives no finding: no schema loaded, an
//! unresolved name, or a temp-table field written with its table name
//! (`tt.cl`), which the semantic pass does not type yet. A temp-table field
//! written bare inside a block of its table is typed and is judged.
//!
//! Three editor shapes were compiled on OpenEdge 12.8.9 after a review, and all
//! were refused with 11382: `DISPLAY lobt.cl VIEW-AS EDITOR LARGE SIZE 60 BY 5.`,
//! the same without `LARGE`, and `DEFINE FRAME fr lobt.cl VIEW-AS EDITOR LARGE
//! SIZE 60 BY 5.` followed by `DISPLAY lobt.cl WITH FRAME fr.`. The rule reports
//! the `DISPLAY` item. It does not read the body of a `DEFINE FRAME`.
//!
//! # What is not reported, and why
//!
//! A context is left out when its compile gave no error, or when no compile was
//! run for it. Only a plain `=` assignment is judged; the `ASSIGN` form is not.
//! Only the written shapes above are judged: the mirrored form (`"x" = lobt.cl`)
//! and the other types are not reported until a compile confirms them.
//!
//! `UPDATE` and `SET` are not judged. `UPDATE lobt.cl VIEW-AS EDITOR LARGE
//! SIZE 60 BY 5.` was refused with 11382, but the rule does not read the
//! targets of these statements yet.
//!
//! These contexts compiled with no error, so they are never reported:
//!
//! - MEMPTR to BLOB and BLOB to MEMPTR (L02, L03).
//! - CHARACTER to CLOB, LONGCHAR to CLOB, CLOB to LONGCHAR, CLOB to a CHARACTER
//!   variable and CLOB to a CHARACTER field (L04, L05, L06, L07, L14), also
//!   with `ASSIGN` (L13).
//! - The unknown value to a BLOB or CLOB (L08, L09).
//! - BLOB to BLOB and CLOB to CLOB (L10, L11).
//! - BLOB = BLOB (L15), BLOB = `?` (L17) and CLOB `<>` `?` (L18).
//! - `LENGTH` and `STRING` of a BLOB or CLOB (L29, L30, L31).
//! - `COPY-LOB` of a BLOB to a MEMPTR and of a CLOB to a LONGCHAR (L34, L35).

use oxabl_ast::{ExprId, Expression, ExpressionKind, NodeId, Span, Statement, StatementKind};
use oxabl_common::Diagnostic;
use oxabl_semantic::{AnalysisContext, PrimitiveTy, ResolvedType, Semantic};

use super::LINT0008;
use super::syntactic::{Visitor, file_span, walk_block};

/// The test-build event of one walk of the tree.
pub const WALK_EVENT: &str = "lint.lob-walk";

/// Entry point.
pub fn run(program: oxabl_ast::StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    // Every context below needs an operand that the type pass typed as a BLOB
    // or CLOB. A file with no such node (no schema, or no large object in it)
    // has nothing to report, so it costs one scan of the type table and no
    // walk of the tree.
    if !sem.types.iter().any(|(_, ty)| is_lob(ty)) {
        return Vec::new();
    }
    oxabl_common::test_tally::count(WALK_EVENT);
    let mut v = Misuse {
        sem,
        ctx,
        where_clauses: Vec::new(),
        diags: Vec::new(),
    };
    walk_block(&mut v, ctx.pools, program);
    v.diags
}

/// One context that the compiler refuses.
struct Case {
    /// The compiler's message numbers.
    errors: &'static str,
    /// What is wrong, for the finding.
    what: &'static str,
}

// Each case names the snippets of the compile that confirmed it.
/// Snippets L01.
const CHAR_TO_BLOB: Case = Case {
    errors: "223",
    what: "a character value cannot be assigned to a BLOB field",
};
/// Snippets L12.
const BLOB_TO_CLOB: Case = Case {
    errors: "223",
    what: "a BLOB field cannot be assigned to a CLOB field",
};
/// Snippets L16.
const CLOB_EQUALS: Case = Case {
    errors: "223",
    what: "a CLOB field cannot be compared with `=` to a character value",
};
/// Snippets L19.
const CLOB_ORDERING: Case = Case {
    errors: "11837, 223",
    what: "a CLOB field cannot be compared with `>`, `<`, `>=` or `<=`",
};
/// Snippets L20.
const CLOB_BEGINS: Case = Case {
    errors: "223",
    what: "a CLOB field cannot be the left operand of BEGINS",
};
/// Snippets L21.
const CLOB_MATCHES: Case = Case {
    errors: "223",
    what: "a CLOB field cannot be the left operand of MATCHES",
};
/// Snippets L22, L23, L24.
const LOB_IN_WHERE: Case = Case {
    errors: "11420",
    what: "a BLOB or CLOB field cannot be used in a WHERE clause",
};
/// Snippets L25, L26, L27, L28.
const LOB_IN_IO: Case = Case {
    errors: "11382",
    what: "a BLOB or CLOB field cannot be shown with DISPLAY, MESSAGE or PUT",
};
/// Snippets L32.
const CLOB_SUBSTRING: Case = Case {
    errors: "223",
    what: "a CLOB field cannot be an argument of SUBSTRING",
};
/// Snippets L33.
const CLOB_CONCAT: Case = Case {
    errors: "223",
    what: "a CLOB field cannot be joined to a character value with `+`",
};

struct Misuse<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    /// The `WHERE` expressions of the `FOR EACH`, `FIND` or `OPEN QUERY` being
    /// walked. The walk is depth first and visits a statement before its
    /// expressions, so one list is enough: a later expression is in one only by
    /// its span.
    where_clauses: Vec<Span>,
    diags: Vec<Diagnostic>,
}

impl Visitor for Misuse<'_> {
    fn statement(&mut self, stmt: &Statement) -> bool {
        match &stmt.kind {
            StatementKind::Assignment { target, value } => {
                self.assignment(stmt.span, *target, *value)
            }
            StatementKind::ForEach { where_clause, .. }
            | StatementKind::Find { where_clause, .. } => {
                self.where_clauses.clear();
                self.where_clauses
                    .extend(where_clause.map(|w| self.ctx.pools.expr(w).span));
            }
            StatementKind::OpenQuery { records, .. } => {
                let records = self.ctx.pools.stmts.query_records(*records);
                let wheres = records.iter().filter_map(|record| record.where_clause);
                self.where_clauses.clear();
                self.where_clauses
                    .extend(wheres.map(|w| self.ctx.pools.expr(w).span));
            }
            StatementKind::Display { items, .. } => {
                for item in items {
                    self.shown(item.expression);
                }
            }
            StatementKind::Message { items, .. } | StatementKind::Put { items, .. } => {
                for &item in self.ctx.pools.exprs(*items) {
                    self.shown(item);
                }
            }
            _ => {}
        }
        true
    }

    fn expression(&mut self, expr: &Expression) {
        if self.in_where(expr.span) {
            if self.node_is_lob(expr.id) && is_field_reference(&expr.kind) {
                self.report(&LOB_IN_WHERE, expr.span);
            }
            return;
        }
        match &expr.kind {
            ExpressionKind::Equal(l, r) => self.compare(&CLOB_EQUALS, expr.span, *l, *r),
            ExpressionKind::GreaterThan(l, r)
            | ExpressionKind::GreaterThanOrEqual(l, r)
            | ExpressionKind::LessThan(l, r)
            | ExpressionKind::LessThanOrEqual(l, r) => {
                self.compare(&CLOB_ORDERING, expr.span, *l, *r);
            }
            ExpressionKind::Begins(l, r) => self.compare(&CLOB_BEGINS, expr.span, *l, *r),
            ExpressionKind::Matches(l, r) => self.compare(&CLOB_MATCHES, expr.span, *l, *r),
            ExpressionKind::Add(l, r) => self.compare(&CLOB_CONCAT, expr.span, *l, *r),
            ExpressionKind::FunctionCall { name, arguments } => {
                let name = self.ctx.pools.ident(*name);
                let first = self.ctx.pools.exprs(*arguments).first();
                if is_substring(name) && first.is_some_and(|&a| self.is_type(a, PrimitiveTy::Clob))
                {
                    self.report(&CLOB_SUBSTRING, expr.span);
                }
            }
            _ => {}
        }
    }
}

impl Misuse<'_> {
    fn in_where(&self, span: Span) -> bool {
        self.where_clauses
            .iter()
            .any(|w| w.start <= span.start && span.end <= w.end)
    }

    fn node_is(&self, node: NodeId, want: PrimitiveTy) -> bool {
        matches!(self.sem.types.get(node), Some(ResolvedType::Primitive(t)) if *t == want)
    }

    fn is_type(&self, id: ExprId, want: PrimitiveTy) -> bool {
        self.node_is(self.ctx.pools.expr(id).id, want)
    }

    fn node_is_lob(&self, node: NodeId) -> bool {
        self.sem.types.get(node).is_some_and(is_lob)
    }

    fn report(&mut self, case: &Case, span: Span) {
        let help = format!(
            "The compiler refuses this (error {}). Move the data with COPY-LOB into a \
             LONGCHAR or MEMPTR variable, and use that.",
            case.errors
        );
        self.diags.push(
            Diagnostic::error(LINT0008, case.what.to_string(), file_span(self.ctx, span))
                .with_help(help),
        );
    }

    /// A CLOB on the left of an operator and a character value on the right.
    fn compare(&mut self, case: &Case, span: Span, left: ExprId, right: ExprId) {
        if self.is_type(left, PrimitiveTy::Clob) && self.is_type(right, PrimitiveTy::Character) {
            self.report(case, span);
        }
    }

    fn assignment(&mut self, span: Span, target: ExprId, value: ExprId) {
        if self.is_type(target, PrimitiveTy::Blob) && self.is_type(value, PrimitiveTy::Character) {
            self.report(&CHAR_TO_BLOB, span);
        } else if self.is_type(target, PrimitiveTy::Clob) && self.is_type(value, PrimitiveTy::Blob)
        {
            self.report(&BLOB_TO_CLOB, span);
        }
    }

    fn shown(&mut self, item: ExprId) {
        let item = self.ctx.pools.expr(item);
        if self.node_is_lob(item.id) {
            self.report(&LOB_IN_IO, item.span);
        }
    }
}

fn is_lob(ty: &ResolvedType) -> bool {
    matches!(
        ty,
        ResolvedType::Primitive(PrimitiveTy::Blob | PrimitiveTy::Clob)
    )
}

fn is_field_reference(kind: &ExpressionKind) -> bool {
    matches!(
        kind,
        ExpressionKind::FieldAccess { .. } | ExpressionKind::Identifier(_)
    )
}

fn is_substring(name: &str) -> bool {
    name.eq_ignore_ascii_case("SUBSTRING")
}
