//! `type-mismatch-assignment` lint (LINT0004).
//!
//! Fires on assignments whose RHS type is not [`assignable`] to the LHS
//! type, and on assignments whose RHS is a narrowing conversion flagged
//! by [`is_narrowing_warning`]. Covers:
//! - `target = value` (`StatementKind::Assignment`)
//! - `ASSIGN target = value ...` (`StatementKind::Assign`)
//! - `DEFINE VARIABLE ... INITIAL expr` (initial value vs declared type). An
//!   `INITIAL` constant that the compiler converts from its text (a character
//!   constant for a LOGICAL, any constant for a CHARACTER) is not judged: see
//!   [`converted_from_text`].
//!
//! A finding sits on the assignment target (`iQty[1]`) or on the `INITIAL`
//! value. An expression with no span gives its statement's span, never an
//! empty one.
//!
//! Skips (captured as tests below):
//! - A plain assignment of a character value to a BLOB or of a BLOB to a CLOB:
//!   `lob-field-misuse` (LINT0008) reports it, so a place has one finding. The
//!   skip does not look at the configuration: with LINT0008 set to `off`, the
//!   plain assignment `lobt.b = "abc".` has no finding at all, though the
//!   compiler refuses it. The same pair in an `ASSIGN` statement still gets
//!   LINT0004.
//! - Either side `Unknown` or `Error` (suppresses cascades; `?` is ABL's
//!   universal bottom).
//! - An assignment with a reference the preprocessor replaced with no text
//!   inside it: the text around the gap may not be the statement the file
//!   holds (`c = {&none}` followed by `d = "x".` reads as `c = (d = "x")`).
//! - The value side bound to an *unresolved* cross-file reference (`External`,
//!   `AbsentFromWorkspace`, `PresentButUnusable`, `Unknowable`) — there is no
//!   symbol behind it, so no verdict is possible. A cross-file reference that
//!   *resolved* is judged like any other now: its type is on the symbol.
//! - A member or a method call through a receiver whose type oxabl does not
//!   know (`docs/design/class-members.md`): the type-check pass gives it
//!   `Unknown`. One it knows is judged like any other value or target.

use oxabl_ast::{
    AssignPair, AstPools, ExprId, Expression, ExpressionKind, Literal, Statement, StatementKind,
    StmtList, TypeSource,
};
use oxabl_common::{Diagnostic, FileSpan, Severity};
use oxabl_semantic::{
    AnalysisContext, ClassLattice, PrimitiveTy, Resolution, ResolvedType, Semantic,
    UnresolvedReason, assignable, is_narrowing_warning,
};

use super::LINT0004;

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut v = Visitor {
        sem,
        ctx,
        diags: Vec::new(),
    };
    v.walk_block(program);
    v.diags
}

struct Visitor<'a> {
    sem: &'a Semantic,
    /// Supplies the schema half of the ABL type rendering — a
    /// `ResolvedType::Table` names a `TableId` the symbol table cannot resolve.
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
}

impl<'a> Visitor<'a> {
    fn walk_block(&mut self, stmts: StmtList) {
        let pools = self.ctx.pools;
        for stmt in pools.stmt_iter(stmts) {
            self.walk_statement(stmt);
        }
    }

    fn walk_statement(&mut self, stmt: &Statement) {
        match &stmt.kind {
            StatementKind::VariableDeclaration {
                type_source: TypeSource::Explicit(_),
                initial_value: Some(init),
                ..
            } if !self.holds_elided(stmt.span) => {
                // Target type = the symbol's data_type (on the declaration
                // stmt.id slot of the types side table).
                let init = self.ctx.pools.expr(*init);
                let target_ty = self.sem.types.get(stmt.id).cloned();
                let value_ty = self.sem.types.get(init.id).cloned();
                if let (Some(to), Some(from)) = (target_ty, value_ty)
                    && !converted_from_text(self.ctx.pools, init, &to)
                {
                    self.check_pair(&from, &to, init.id, &anchor(init, stmt.span));
                }
            }
            StatementKind::Assignment { target, value } if !self.holds_elided(stmt.span) => {
                self.check_assignment(*target, *value, stmt.span, true);
            }
            StatementKind::Assign { assignments } => {
                for &AssignPair { target, value } in self.ctx.pools.assigns(*assignments) {
                    let pair = oxabl_ast::Span {
                        start: self.ctx.pools.expr(target).span.start,
                        end: self.ctx.pools.expr(value).span.end,
                    };
                    if !self.holds_elided(pair) {
                        self.check_assignment(target, value, stmt.span, false);
                    }
                }
            }

            // Recurse into bodies.
            StatementKind::Procedure { body, .. }
            | StatementKind::Function { body, .. }
            | StatementKind::Class { body, .. }
            | StatementKind::Interface { body, .. }
            | StatementKind::Destructor { body }
            | StatementKind::Finally { body } => self.walk_block(*body),
            StatementKind::Method {
                parameters, body, ..
            }
            | StatementKind::Constructor {
                parameters, body, ..
            } => {
                self.walk_block(*parameters);
                self.walk_block(*body);
            }
            StatementKind::Catch { body, .. } => self.walk_block(*body),
            StatementKind::Property(def) => {
                if let Some(b) = &def.get_body {
                    self.walk_block(*b);
                }
                if let Some(b) = &def.set_body {
                    self.walk_block(*b);
                }
            }
            StatementKind::Do { body, .. } | StatementKind::Repeat { body, .. } => {
                self.walk_block(*body);
            }
            StatementKind::ForEach { body, .. } => self.walk_block(*body),
            StatementKind::If {
                then_branch,
                else_branch,
                ..
            } => {
                self.walk_statement(self.ctx.pools.stmt(*then_branch));
                if let Some(eb) = else_branch {
                    self.walk_statement(self.ctx.pools.stmt(*eb));
                }
            }
            StatementKind::Case {
                when_branches,
                otherwise,
                ..
            } => {
                for wb in when_branches {
                    self.walk_block(wb.body);
                }
                if let Some(o) = otherwise {
                    self.walk_block(*o);
                }
            }
            StatementKind::Block(body) | StatementKind::VariableDeclarationList(body) => {
                self.walk_block(*body)
            }
            StatementKind::Label { body, .. } => self.walk_statement(self.ctx.pools.stmt(*body)),
            StatementKind::PreprocIf(pif) => {
                self.walk_block(pif.then_branch);
                for (_, br) in &pif.elseif_branches {
                    self.walk_block(*br);
                }
                if let Some(eb) = &pif.else_branch {
                    self.walk_block(*eb);
                }
            }
            _ => {}
        }
    }

    /// Whether a reference that the preprocessor replaced with no text lies
    /// inside `span`.
    fn holds_elided(&self, span: oxabl_ast::Span) -> bool {
        let from = self.ctx.elided.partition_point(|&o| o <= span.start);
        self.ctx.elided.get(from).is_some_and(|&o| o < span.end)
    }

    /// `plain` is true for `target = value`, false for a pair of an `ASSIGN`.
    fn check_assignment(
        &mut self,
        target: ExprId,
        value: ExprId,
        statement: oxabl_ast::Span,
        plain: bool,
    ) {
        let target = self.ctx.pools.expr(target);
        let value = self.ctx.pools.expr(value);
        // Target type: look up the resolved symbol's declared type. For a
        // bare identifier target, that's the symbol's data_type.
        let target_ty = self.target_type(target);
        let value_ty = self.sem.types.get(value.id).cloned();
        if let (Some(to), Some(from)) = (target_ty, value_ty) {
            if plain && lob_misuse_owns(&from, &to) {
                return;
            }
            self.check_pair(&from, &to, value.id, &anchor(target, statement));
        }
    }

    fn target_type(&self, target: &Expression) -> Option<ResolvedType> {
        match &target.kind {
            ExpressionKind::Identifier(_) => match self.sem.references.get(target.id) {
                Some(Resolution::Resolved(sym)) => self.sem.symbols.get(*sym).data_type.clone(),
                _ => None,
            },
            _ => self.sem.types.get(target.id).cloned(),
        }
    }

    fn check_pair(
        &mut self,
        from: &ResolvedType,
        to: &ResolvedType,
        value_node: oxabl_ast::NodeId,
        span: &FileSpan,
    ) {
        // Skip if either is Unknown/Error (lattice bottom / poison).
        if matches!(from, ResolvedType::Unknown | ResolvedType::Error)
            || matches!(to, ResolvedType::Unknown | ResolvedType::Error)
        {
            return;
        }
        // Skip if the value expression is a cross-file reference — its type
        // is not known here, so any verdict would be guesswork. Named
        // exhaustively rather than with a wildcard: this early return is the
        // one place the compiler cannot flag a new reason for us, so an added
        // reason must be a compile error here too.
        //
        // **Defense in depth, not the load-bearing guard.** This match is
        // semantically unreachable today, and knowing that matters to a reader
        // trying to work out what actually keeps LINT0004 silent on a cross-file
        // reference: `check.rs::type_from_reference` collapses *every*
        // `Unresolved` reason to `ResolvedType::Unknown`, so the `Unknown | Error`
        // check just above returns first, on every reason including the two this
        // match falls through. That collapse is the real mechanism, and it is
        // pinned by `check.rs`'s
        // `every_unresolved_reason_types_to_unknown` — because it is an
        // invariant of another module, which is exactly the kind that rots
        // silently.
        //
        // The match stays anyway. Its value is not the runtime skip but the
        // compile error: adding an `UnresolvedReason` variant has to be a decision
        // taken here, in the rule that would have to judge it, rather than an
        // accident absorbed by a wildcard. Deleting it would trade a tripwire for
        // nothing.
        if let Some(Resolution::Unresolved { reason, .. }) = self.sem.references.get(value_node) {
            match reason {
                UnresolvedReason::External
                | UnresolvedReason::AbsentFromWorkspace
                | UnresolvedReason::PresentButUnusable
                | UnresolvedReason::Unknowable => return,
                UnresolvedReason::NotInScope | UnresolvedReason::NoSchema => {}
            }
        }

        // A scalar assigned to an array assigns every element, so it is judged
        // against the element type; messages still name the declared type.
        let judged = match (from, to) {
            (ResolvedType::Array { .. }, _) => to,
            (_, ResolvedType::Array { element, .. }) => element,
            _ => to,
        };

        // The lattice is the file's own symbol table: assignability between two
        // class types is a question about the inheritance graph recorded there,
        // not about the two types. Constructed here rather than held on the
        // visitor because it is a one-pointer `Copy` view — there is nothing to
        // amortize, and a stored copy would only add a lifetime.
        if !assignable(from, judged, ClassLattice::new(&self.sem.symbols)) {
            self.diags.push(Diagnostic::error(
                LINT0004,
                format!(
                    "type mismatch: cannot assign `{}` to `{}`",
                    self.abl(from),
                    self.abl(to)
                ),
                *span,
            ));
        } else if is_narrowing_warning(from, judged) {
            self.diags.push(Diagnostic::warning(
                LINT0004,
                format!(
                    "narrowing conversion: `{}` assigned to `{}` may discard data",
                    self.abl(from),
                    self.abl(to)
                ),
                *span,
            ));
        }
    }

    /// Render a type the way the user declared it. Both messages go through
    /// here, so neither can drift back to a debug print.
    fn abl<'t>(&self, ty: &'t ResolvedType) -> oxabl_semantic::AblType<'t>
    where
        'a: 't,
    {
        ty.display_abl(&self.sem.symbols, self.ctx.schema)
    }
}

/// Whether `lob-field-misuse` (LINT0008) reports the plain assignment of `from`
/// to `to`: a character value to a BLOB, and a BLOB to a CLOB. The compiler
/// refuses both (error 223). This rule stays silent there, so a place has one
/// finding. LINT0008 judges no `ASSIGN` pair, so this rule still reports those.
fn lob_misuse_owns(from: &ResolvedType, to: &ResolvedType) -> bool {
    use PrimitiveTy::*;
    matches!(
        (from, to),
        (
            ResolvedType::Primitive(Character),
            ResolvedType::Primitive(Blob)
        ) | (ResolvedType::Primitive(Blob), ResolvedType::Primitive(Clob))
    )
}

/// Whether the compiler converts the `INITIAL` constant `init` from its text to
/// `to`, so the constant's own type is not what is assigned. A character
/// constant converts to every type below (`INITIAL "yes"` for a LOGICAL, `"5"`
/// for an INTEGER), and every constant converts to CHARACTER and LONGCHAR.
/// Whether the text converts depends on it, on `FORMAT` and on the `-d` and
/// `-numsep` startup parameters, so no verdict is given.
fn converted_from_text(pools: &AstPools, init: &Expression, to: &ResolvedType) -> bool {
    use PrimitiveTy::*;
    let literal = match &init.kind {
        ExpressionKind::Literal(literal) => literal,
        // A signed numeric constant (`INITIAL -5`); a unary plus leaves the literal.
        ExpressionKind::Negate(inner) => match &pools.expr(*inner).kind {
            ExpressionKind::Literal(l @ (Literal::Integer(_) | Literal::Decimal(_))) => l,
            _ => return false,
        },
        _ => return false,
    };
    let to = match to {
        ResolvedType::Array { element, .. } => element,
        _ => to,
    };
    let ResolvedType::Primitive(to) = to else {
        return false;
    };
    match to {
        Character | Longchar => true,
        Logical | Integer | Int64 | Decimal | Date | Datetime | DatetimeTz | Handle | ComHandle
        | Recid => matches!(literal, Literal::String(_)),
        Rowid | Raw | Memptr | Clob | Blob => false,
    }
}

/// Where a finding about `expr` goes: the name of an identifier or field, else
/// the expression's own span, else the statement's. Never an empty span.
fn anchor(expr: &Expression, statement: oxabl_ast::Span) -> FileSpan {
    let span = match &expr.kind {
        ExpressionKind::Identifier(id) => id.span,
        ExpressionKind::FieldAccess { field, .. } => field.span,
        _ => expr.span,
    };
    FileSpan {
        file: oxabl_common::FileId::UNKNOWN,
        span: if span.start < span.end {
            span
        } else {
            statement
        },
    }
}

// Silence an unused helper — severity enum is consumed only when a caller
// needs it for post-filter tests; keep the import stable for future use.
#[allow(dead_code)]
fn _keep_severity_in_scope(s: Severity) -> Severity {
    s
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::test_ast;
    use oxabl_ast::{
        DataType, Expression, ExpressionKind, Identifier, IntegerLiteral, Literal, NodeId, Span,
        Statement, StatementKind, StringLiteral, TypeSource,
    };
    use oxabl_schema::Schema;
    use oxabl_semantic::analyze_file;
    use std::sync::atomic::{AtomicU32, Ordering};

    fn next_nid() -> NodeId {
        static C: AtomicU32 = AtomicU32::new(1);
        NodeId::from_u32(C.fetch_add(1, Ordering::Relaxed))
    }
    fn id(n: &str) -> Identifier {
        Identifier {
            span: Span {
                start: 0,
                end: n.len() as u32,
            },
            name: test_ast::name(n),
        }
    }
    fn stmt_n(k: StatementKind) -> Statement {
        Statement::with_id(next_nid(), oxabl_ast::Span::DUMMY, k)
    }
    fn expr_n(k: ExpressionKind) -> Expression {
        Expression::with_id(next_nid(), oxabl_ast::Span::DUMMY, k)
    }
    fn int_lit(v: i64) -> Expression {
        expr_n(ExpressionKind::Literal(Literal::Integer(IntegerLiteral {
            span: Span { start: 0, end: 1 },
            value: v,
        })))
    }
    fn str_lit(s: &str) -> Expression {
        expr_n(ExpressionKind::Literal(Literal::String(StringLiteral {
            span: Span { start: 0, end: 1 },
            value: test_ast::name(s),
        })))
    }
    fn bool_lit(b: bool) -> Expression {
        expr_n(ExpressionKind::Literal(Literal::Boolean(
            oxabl_ast::BooleanLiteral {
                span: Span { start: 0, end: 4 },
                value: b,
            },
        )))
    }
    fn unknown_lit() -> Expression {
        expr_n(ExpressionKind::Literal(Literal::Unknown(
            oxabl_ast::UnknownLiteral {
                span: Span { start: 0, end: 1 },
            },
        )))
    }
    fn id_expr(n: &str) -> Expression {
        expr_n(ExpressionKind::Identifier(id(n)))
    }

    fn analyze_and_lint(stmts: Vec<Statement>) -> Vec<Diagnostic> {
        let schema = Schema::empty();
        let stmts = test_ast::stmts(&stmts);
        test_ast::with_ctx("", &schema, |ctx| {
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        })
    }

    fn var_with_init(n: &str, ty: DataType, init: Expression) -> Statement {
        stmt_n(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(n),
            type_source: TypeSource::Explicit(ty),
            initial_value: Some(test_ast::expr(init)),
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }

    fn var_decl(n: &str, ty: DataType) -> Statement {
        stmt_n(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(n),
            type_source: TypeSource::Explicit(ty),
            initial_value: None,
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }

    #[test]
    fn widening_silent() {
        // Integer → Decimal is legal widening — no diagnostic.
        let diags = analyze_and_lint(vec![var_with_init("d", DataType::Decimal, int_lit(1))]);
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }

    #[test]
    fn decimal_to_integer_is_silent_v1() {
        use rust_decimal::Decimal;
        let dec_expr = expr_n(ExpressionKind::Literal(Literal::Decimal(
            oxabl_ast::DecimalLiteral {
                span: Span { start: 0, end: 1 },
                value: Decimal::from(3),
            },
        )));
        let diags = analyze_and_lint(vec![var_with_init("n", DataType::Integer, dec_expr)]);
        assert!(
            diags.is_empty(),
            "Decimal→Integer is silent in v1: {diags:?}"
        );
    }

    #[test]
    fn type_mismatch_logical_to_integer_errors() {
        let diags = analyze_and_lint(vec![var_with_init("n", DataType::Integer, bool_lit(true))]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].severity, Severity::Error);
        assert_eq!(diags[0].code.0, LINT0004);
    }

    #[test]
    fn a_value_without_a_span_is_reported_at_its_statement_never_at_0_0() {
        let span = Span { start: 10, end: 30 };
        let stmt = Statement::with_id(
            next_nid(),
            span,
            var_with_init("b", DataType::Logical, int_lit(1)).kind,
        );
        let diags = analyze_and_lint(vec![stmt]);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(diags[0].span.span, span);
    }

    #[test]
    fn integer_to_logical_errors() {
        let diags = analyze_and_lint(vec![var_with_init("b", DataType::Logical, int_lit(1))]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].severity, Severity::Error);
    }

    #[test]
    fn narrowing_longchar_to_character_warns() {
        let diags = analyze_and_lint(vec![
            var_decl("lc", DataType::Longchar),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr("c")),
                value: test_ast::expr(id_expr("lc")),
            }),
            var_decl("c", DataType::Character),
        ]);
        // c is declared *after*, but declare pass walks top-down and scope
        // is file-level for both; assignment target resolves `c` to the
        // Character var; rhs `lc` is Longchar.
        assert!(
            diags.iter().any(|d| d.severity == Severity::Warning),
            "expected narrowing warning: {diags:?}"
        );
    }

    #[test]
    fn skip_when_value_is_unknown_literal() {
        // `?` → any — universal bottom, no diagnostic.
        let diags = analyze_and_lint(vec![var_with_init("n", DataType::Integer, unknown_lit())]);
        assert!(diags.is_empty());
    }

    #[test]
    fn skip_when_value_is_unresolved_identifier() {
        // Unresolved identifier surfaces as Unknown type → no mismatch.
        let diags = analyze_and_lint(vec![var_with_init(
            "n",
            DataType::Integer,
            id_expr("ghost"),
        )]);
        assert!(diags.is_empty());
    }

    #[test]
    fn assign_statement_mismatch_errors() {
        let diags = analyze_and_lint(vec![
            var_decl("b", DataType::Logical),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr("b")),
                value: test_ast::expr(int_lit(42)),
            }),
        ]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].severity, Severity::Error);
    }

    #[test]
    fn multi_assign_flags_each_bad_pair() {
        let v = test_ast::assigns(&[
            oxabl_ast::AssignPair {
                target: test_ast::expr(id_expr("b")),
                value: test_ast::expr(int_lit(1)),
            },
            oxabl_ast::AssignPair {
                target: test_ast::expr(id_expr("n")),
                value: test_ast::expr(str_lit("hi")),
            },
        ]);
        let diags = analyze_and_lint(vec![
            var_decl("b", DataType::Logical),
            var_decl("n", DataType::Integer),
            stmt_n(StatementKind::Assign { assignments: v }),
        ]);
        assert_eq!(diags.len(), 2);
    }

    #[test]
    fn class_upcast_single_file_ok() {
        // Class identity match — no diagnostic on assigning Foo to Foo.
        let stmts = vec![
            stmt_n(StatementKind::Class {
                type_parameters: None,
                supertype_arguments: None,
                name: id("Foo"),
                inherits: None,
                implements: vec![],
                is_abstract: false,
                is_final: false,
                use_widget_pool: false,
                body: StmtList::EMPTY,
            }),
            var_decl("a", DataType::Class("Foo".into())),
            var_decl("b", DataType::Class("Foo".into())),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr("a")),
                value: test_ast::expr(id_expr("b")),
            }),
        ];
        let diags = analyze_and_lint(stmts);
        assert!(diags.is_empty(), "Foo = Foo must be silent: {diags:?}");
    }

    #[test]
    fn cross_file_class_assignment_silent() {
        // Unknown class (external) → data_type stays Unknown → skipped.
        let stmts = vec![
            var_decl("a", DataType::Class("External".into())),
            var_with_init("b", DataType::Integer, int_lit(1)),
        ];
        let diags = analyze_and_lint(stmts);
        assert!(diags.is_empty());
    }

    #[test]
    fn integer_widening_to_int64_silent() {
        let diags = analyze_and_lint(vec![var_with_init("n", DataType::Int64, int_lit(1))]);
        assert!(diags.is_empty());
    }

    #[test]
    fn no_diagnostic_when_no_initial_value() {
        let diags = analyze_and_lint(vec![var_decl("n", DataType::Integer)]);
        assert!(diags.is_empty());
    }

    #[test]
    fn character_assignment_ok() {
        let diags = analyze_and_lint(vec![var_with_init("s", DataType::Character, str_lit("hi"))]);
        assert!(diags.is_empty());
    }

    // ---- Schema-backed field types ---------------------------------------

    use oxabl_schema::test_support::customer_schema as test_schema;

    fn analyze_and_lint_with_schema(stmts: Vec<Statement>, schema: &Schema) -> Vec<Diagnostic> {
        let stmts = test_ast::stmts(&stmts);
        test_ast::with_ctx("", schema, |ctx| {
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        })
    }

    /// `DEFINE BUFFER bCust FOR Customer.` + `target = bCust.CustNum`.
    fn assign_from_custnum(target: &str, target_ty: DataType) -> Vec<Statement> {
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("bCust")),
            field: id("CustNum"),
        });
        vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: oxabl_ast::BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            var_decl(target, target_ty),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr(target)),
                value: test_ast::expr(fa),
            }),
        ]
    }

    #[test]
    fn no_false_positive_on_matching_field_type() {
        // `i = bCust.CustNum` — the field types as INTEGER from the schema
        // (previously Unknown → skipped), so a matching assignment stays
        // silent for the *right* reason.
        let schema = test_schema();
        let diags =
            analyze_and_lint_with_schema(assign_from_custnum("i", DataType::Integer), &schema);
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }

    // ---- ABL-facing message text (U1) ------------------------------------

    /// No message a rule renders may leak an internal id. Asserted on every
    /// diagnostic every message-producing path below emits, not just the one
    /// that regressed — the defect reappears wherever a `ResolvedType` is
    /// interpolated.
    fn assert_no_internal_ids(diags: &[Diagnostic]) {
        for d in diags {
            assert!(
                !d.message.contains("SymbolId("),
                "diagnostic leaks an internal id: {}",
                d.message
            );
            assert!(
                !d.message.contains("Primitive("),
                "diagnostic debug-prints a ResolvedType: {}",
                d.message
            );
        }
    }

    #[test]
    fn buffer_mismatch_names_the_table_not_a_symbol_id() {
        // `c = bCust` — a whole buffer assigned into a CHARACTER variable.
        let schema = test_schema();
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: oxabl_ast::BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            var_decl("c", DataType::Character),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr("c")),
                value: test_ast::expr(id_expr("bCust")),
            }),
        ];
        let diags = analyze_and_lint_with_schema(stmts, &schema);
        assert_eq!(diags.len(), 1, "expected one mismatch: {diags:?}");
        assert_no_internal_ids(&diags);
        assert!(
            diags[0].message.contains("buffer Customer"),
            "expected the table's name: {}",
            diags[0].message
        );
        assert!(diags[0].message.contains("CHARACTER"));
    }

    #[test]
    fn class_mismatch_names_the_class() {
        let stmts = vec![
            stmt_n(StatementKind::Class {
                type_parameters: None,
                supertype_arguments: None,
                name: id("Foo"),
                inherits: None,
                implements: vec![],
                is_abstract: false,
                is_final: false,
                use_widget_pool: false,
                body: StmtList::EMPTY,
            }),
            var_decl("a", DataType::Class("Foo".into())),
            var_decl("n", DataType::Integer),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr("n")),
                value: test_ast::expr(id_expr("a")),
            }),
        ];
        let diags = analyze_and_lint(stmts);
        assert_eq!(diags.len(), 1, "expected one mismatch: {diags:?}");
        assert_no_internal_ids(&diags);
        assert!(
            diags[0].message.to_lowercase().contains("foo"),
            "expected the class name: {}",
            diags[0].message
        );
        assert!(diags[0].message.contains("INTEGER"));
    }

    #[test]
    fn array_target_renders_element_type_and_extent() {
        let stmts = vec![
            stmt_n(StatementKind::VariableDeclaration {
                access: None,
                is_static: false,
                name: id("arr"),
                type_source: TypeSource::Explicit(DataType::Integer),
                initial_value: None,
                no_undo: false,
                extent: Some(3),
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr("arr")),
                value: test_ast::expr(str_lit("hi")),
            }),
        ];
        let diags = analyze_and_lint(stmts);
        assert_eq!(diags.len(), 1, "expected one mismatch: {diags:?}");
        assert_no_internal_ids(&diags);
        assert!(
            diags[0].message.contains("INTEGER EXTENT 3"),
            "expected element type and extent: {}",
            diags[0].message
        );
    }

    #[test]
    fn narrowing_warning_names_both_keywords() {
        // The narrowing message is the easy one to miss: it fires between two
        // primitives, so no `SymbolId(` assertion would have caught it. The
        // v1 narrowing set is LONGCHAR→CHARACTER and the two DATETIME→DATE
        // pairs; DECIMAL→INTEGER is silent (see `decimal_to_integer_is_silent_v1`).
        let diags = analyze_and_lint(vec![
            var_decl("lc", DataType::Longchar),
            var_decl("c", DataType::Character),
            stmt_n(StatementKind::Assignment {
                target: test_ast::expr(id_expr("c")),
                value: test_ast::expr(id_expr("lc")),
            }),
        ]);
        let warn = diags
            .iter()
            .find(|d| d.severity == Severity::Warning)
            .expect("expected a narrowing warning");
        assert_no_internal_ids(&diags);
        assert!(
            warn.message.contains("LONGCHAR") && warn.message.contains("CHARACTER"),
            "expected both ABL keywords: {}",
            warn.message
        );
    }

    #[test]
    fn fires_on_mismatched_field_type() {
        // Companion proof that the field type flows: `c = bCust.CustNum`
        // (CHARACTER ← INTEGER) is a genuine mismatch — only diagnosable
        // because the field access no longer types as Unknown.
        let schema = test_schema();
        let diags =
            analyze_and_lint_with_schema(assign_from_custnum("c", DataType::Character), &schema);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, LINT0004);
    }
}
