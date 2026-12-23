//! The validation expression of a `.df` table or field, read as ABL.
//!
//! A `VALEXP` is one ABL expression. [`check_valexp`] parses it and checks its
//! names against the table that holds it. [`check_tree_valexps`] does this for
//! every `VALEXP` of a [`DfTree`] and places each problem in the `.df` text
//! through [`Attribute::source_offset`].
//!
//! A name can be a field of the table, a built-in function, a table of the
//! schema (of any database: a `VALEXP` compiles with all of them connected) or
//! a system handle (`SESSION`, `SELF`, `FOCUS`; the object of a
//! member access or a method call is one of these names too). A name qualified by another table and the record operands of
//! `CAN-FIND` are not checked here: a validation expression can name records
//! that this schema does not hold.

use std::borrow::Cow;

use oxabl_ast::{AstPools, ExprId, ExpressionKind, Identifier, Span};
use oxabl_common::SYSTEM_HANDLES;
use oxabl_lexer::is_builtin_function;
use oxabl_parser::try_parse_expression;
use oxabl_schema::{
    Attribute, DfTree, Directive, FieldResolution, ObjectKind, Schema, Table, fold_atom,
};

/// The kind of a problem in a validation expression.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ValexpProblemKind {
    /// The expression is not ABL.
    Syntax,
    /// A name is not a field of the table.
    UnknownField,
}

/// One problem in a validation expression. The span is in the text that
/// [`check_valexp`] got, or in the `.df` text for [`check_tree_valexps`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ValexpProblem {
    pub kind: ValexpProblemKind,
    pub message: String,
    pub span: Span,
}

/// Parse `text` as one expression of `table` and check its names.
///
/// A syntax error gives a [`ValexpProblemKind::Syntax`] problem. When the
/// expression parsed, an unqualified name that is not a field of `table`, a
/// built-in function or a table of `schema` gives
/// [`ValexpProblemKind::UnknownField`]. A `<table>.<field>` whose table is
/// `table` checks the field. A name qualified by another table, and the record
/// operands of `CAN-FIND`, are not checked.
#[must_use]
pub fn check_valexp(schema: &Schema, table: &Table, text: &str) -> Vec<ValexpProblem> {
    problems_of([schema, schema], table, text)
}

/// As [`check_valexp`], where a table of either of `schemas` is a name.
fn problems_of(schemas: [&Schema; 2], table: &Table, text: &str) -> Vec<ValexpProblem> {
    let mut problems = Vec::new();
    let unit = match try_parse_expression(text) {
        Ok(unit) => unit,
        Err(panic) => {
            problems.push(ValexpProblem {
                kind: ValexpProblemKind::Syntax,
                message: panic.to_string(),
                span: Span {
                    start: 0,
                    end: u32::try_from(text.len()).unwrap_or(u32::MAX),
                },
            });
            return problems;
        }
    };
    for error in &unit.errors {
        problems.push(ValexpProblem {
            kind: ValexpProblemKind::Syntax,
            message: error.message.clone(),
            span: error.span,
        });
    }
    if !unit.errors.is_empty() {
        return problems;
    }
    let Some(root) = unit.root else {
        return problems;
    };
    let mut names = Names {
        schemas,
        table,
        pools: &unit.pools,
        problems: &mut problems,
    };
    names.expression(root);
    problems
}

/// Check every `VALEXP` of `tree` against the table its directive names.
///
/// The table comes from `schema`, the schema of the database of the file. A
/// directive that names no table of it is skipped, and a `VALEXP` whose value
/// is not one string is skipped. A table that the expression names can also be
/// one of `all_databases`; with one database, that is `schema`.
#[must_use]
pub fn check_tree_valexps(
    tree: &DfTree,
    schema: &Schema,
    all_databases: &Schema,
) -> Vec<ValexpProblem> {
    let mut problems = Vec::new();
    for directive in tree.directives() {
        let Some(table) = directive_table(tree, schema, directive) else {
            continue;
        };
        for attribute in &directive.attributes {
            if !attribute.name(tree).eq_ignore_ascii_case("VALEXP") {
                continue;
            }
            let Some(text) = attribute.decoded(tree) else {
                continue;
            };
            for problem in problems_of([schema, all_databases], table, &text) {
                problems.push(in_tree(tree, attribute, problem));
            }
        }
    }
    problems
}

/// The table an `ADD`/`UPDATE TABLE` or `ADD`/`UPDATE FIELD` directive names.
fn directive_table<'t>(
    tree: &DfTree,
    schema: &'t Schema,
    directive: &Directive,
) -> Option<&'t Table> {
    let name_at = match directive.object {
        ObjectKind::Table => 0,
        ObjectKind::Field => 1,
        _ => return None,
    };
    let index = *directive.names.get(name_at)?;
    let name = unquote(tree.token_text(index))?;
    schema.table(&name)
}

/// A quoted name of a header, with its quotes removed and each `""` read as
/// one quote.
fn unquote(raw: &str) -> Option<Cow<'_, str>> {
    let inner = raw.strip_prefix('"')?;
    let inner = inner.strip_suffix('"').unwrap_or(inner);
    if inner.contains("\"\"") {
        Some(Cow::Owned(inner.replace("\"\"", "\"")))
    } else {
        Some(Cow::Borrowed(inner))
    }
}

/// Put a problem of a decoded value back into the `.df` text.
fn in_tree(tree: &DfTree, attribute: &Attribute, problem: ValexpProblem) -> ValexpProblem {
    let start = attribute.source_offset(tree, problem.span.start);
    let end = attribute.source_offset(tree, problem.span.end);
    let span = match (start, end) {
        (Some(start), Some(end)) => Span { start, end },
        _ => attribute.span,
    };
    ValexpProblem { span, ..problem }
}

/// A system handle, in any case. The runs V06 to V14 compiled a `VALEXP` that
/// names one.
fn is_system_handle(name: &str) -> bool {
    SYSTEM_HANDLES
        .iter()
        .any(|handle| handle.eq_ignore_ascii_case(name))
}

struct Names<'a> {
    schemas: [&'a Schema; 2],
    table: &'a Table,
    pools: &'a AstPools,
    problems: &'a mut Vec<ValexpProblem>,
}

impl Names<'_> {
    fn expression(&mut self, id: ExprId) {
        let expression = self.pools.expr(id);
        match expression.kind {
            ExpressionKind::Literal(_)
            | ExpressionKind::IncludeReference { .. }
            | ExpressionKind::IncludeArgReference { .. }
            | ExpressionKind::PreprocReference(_) => {}
            ExpressionKind::Identifier(ident) => self.identifier(ident),
            ExpressionKind::Add(left, right)
            | ExpressionKind::Minus(left, right)
            | ExpressionKind::Multiply(left, right)
            | ExpressionKind::Divide(left, right)
            | ExpressionKind::Modulo(left, right)
            | ExpressionKind::Equal(left, right)
            | ExpressionKind::NotEqual(left, right)
            | ExpressionKind::LessThan(left, right)
            | ExpressionKind::LessThanOrEqual(left, right)
            | ExpressionKind::GreaterThan(left, right)
            | ExpressionKind::GreaterThanOrEqual(left, right)
            | ExpressionKind::Begins(left, right)
            | ExpressionKind::Matches(left, right)
            | ExpressionKind::Contains(left, right)
            | ExpressionKind::And(left, right)
            | ExpressionKind::Or(left, right) => {
                self.expression(left);
                self.expression(right);
            }
            ExpressionKind::Negate(inner) | ExpressionKind::Not(inner) => self.expression(inner),
            ExpressionKind::IfThenElse(condition, then_expr, else_expr) => {
                self.expression(condition);
                self.expression(then_expr);
                self.expression(else_expr);
            }
            ExpressionKind::FunctionCall { name, arguments } => {
                self.identifier(name);
                self.expressions(arguments);
            }
            ExpressionKind::MethodCall {
                object, arguments, ..
            } => {
                self.expression(object);
                self.expressions(arguments);
            }
            ExpressionKind::MemberAccess { object, .. } => self.expression(object),
            ExpressionKind::ArrayAccess { array, index } => {
                self.expression(array);
                self.expression(index);
            }
            ExpressionKind::FieldAccess { qualifier, field } => {
                self.field_access(qualifier, field);
            }
            ExpressionKind::PreprocIf(id) => self.preproc_if(id),
            ExpressionKind::New { arguments, .. } => self.expressions(arguments),
            // The record operands of `CAN-FIND` are not checked: the record can
            // come from another table, and its fields are not this table's.
            ExpressionKind::CanFind { .. } => {}
        }
    }

    fn expressions(&mut self, list: oxabl_ast::ExprList) {
        for id in self.pools.exprs(list) {
            self.expression(*id);
        }
    }

    fn preproc_if(&mut self, id: oxabl_ast::PreprocIfId) {
        let preproc = self.pools.preproc_if(id);
        self.expression(preproc.condition);
        self.expression(preproc.then_branch);
        for (condition, branch) in &preproc.elseif_branches {
            self.expression(*condition);
            self.expression(*branch);
        }
        if let Some(branch) = preproc.else_branch {
            self.expression(branch);
        }
    }

    fn field_access(&mut self, qualifier: ExprId, field: Identifier) {
        let ExpressionKind::Identifier(qualifier_ident) = self.pools.expr(qualifier).kind else {
            self.expression(qualifier);
            return;
        };
        if fold_atom(self.pools.ident(qualifier_ident)) != self.table.name {
            // A name qualified by another table is not checked.
            return;
        }
        if !self.resolves_field(self.pools.ident(field)) {
            self.unknown(field);
        }
    }

    fn identifier(&mut self, ident: Identifier) {
        let name = self.pools.ident(ident);
        if self.resolves_field(name)
            || self.is_builtin(name)
            || is_system_handle(name)
            || self.names_table(name)
        {
            return;
        }
        self.unknown(ident);
    }

    fn names_table(&self, name: &str) -> bool {
        let name = fold_atom(name);
        let named = |schema: &&Schema| !schema.tables_named(&name).is_empty();
        self.schemas.iter().any(named)
    }

    fn resolves_field(&self, name: &str) -> bool {
        matches!(
            self.table.resolve_field_by_name(name),
            FieldResolution::Unique(_)
        )
    }

    fn is_builtin(&self, name: &str) -> bool {
        is_builtin_function(&name.to_ascii_lowercase())
    }

    fn unknown(&mut self, ident: Identifier) {
        let name = self.pools.ident(ident);
        let message = format!(
            "`{name}` is not a field of table `{}`",
            self.table.display_name
        );
        self.problems.push(ValexpProblem {
            kind: ValexpProblemKind::UnknownField,
            message,
            span: ident.span,
        });
    }
}
