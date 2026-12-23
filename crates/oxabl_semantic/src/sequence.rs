//! Sequence operands of `NEXT-VALUE`, `CURRENT-VALUE` and their dynamic forms.

use oxabl_ast::{AstPools, ExprList, Expression, ExpressionKind, Identifier, Literal, Span};

/// The operand of a sequence function that names a database sequence.
#[derive(Debug, Clone, Copy)]
pub struct SequenceOperand<'e> {
    /// The expression carrying the operand's [`Resolution`](crate::Resolution).
    pub expr: &'e Expression,
    /// The sequence name as written, without any database qualifier.
    pub name: &'e str,
    /// Where `name` sits in the source.
    pub span: Span,
    /// `NEXT-VALUE` / `CURRENT-VALUE`: the operand is a bare name (or
    /// `db.seq`) and every argument is part of the sequence reference, the
    /// second being a logical database name. The dynamic forms take ordinary
    /// string expressions instead.
    pub is_static: bool,
    /// The database that the second argument names. Only a schema of two or
    /// more databases reads it.
    pub database: SequenceDatabase<'e>,
    /// The static operand is written `db.seq`, which the compiler refuses with
    /// two or more databases (201).
    pub qualified: bool,
}

/// The second argument of a sequence function.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SequenceDatabase<'e> {
    Absent,
    /// A name of a static form, or a string literal of a dynamic form.
    Named(&'e str),
    /// An expression whose value the source does not give.
    Computed,
}

/// The sequence operand of a call, if `name` is one of the four sequence
/// functions and the operand has the shape that names a sequence: a name or
/// `db.name` for the static pair, a string literal for the dynamic pair.
pub fn sequence_operand<'e>(
    name: &Identifier,
    arguments: ExprList,
    pools: &'e AstPools,
) -> Option<SequenceOperand<'e>> {
    let callee = pools.ident(*name);
    let first = pools.expr(*pools.exprs(arguments).first()?);
    let second = pools.exprs(arguments).get(1).map(|&id| pools.expr(id));
    if callee.eq_ignore_ascii_case("next-value") || callee.eq_ignore_ascii_case("current-value") {
        let (name, span, qualified) = match &first.kind {
            ExpressionKind::Identifier(id) => (pools.ident(*id), id.span, false),
            ExpressionKind::FieldAccess { field, .. } => (pools.ident(*field), field.span, true),
            _ => return None,
        };
        let database = match second.map(|second| &second.kind) {
            None => SequenceDatabase::Absent,
            Some(ExpressionKind::Identifier(id)) => SequenceDatabase::Named(pools.ident(*id)),
            Some(_) => SequenceDatabase::Computed,
        };
        return Some(SequenceOperand {
            expr: first,
            name,
            span,
            is_static: true,
            database,
            qualified,
        });
    }
    if callee.eq_ignore_ascii_case("dynamic-next-value")
        || callee.eq_ignore_ascii_case("dynamic-current-value")
    {
        let ExpressionKind::Literal(Literal::String(s)) = &first.kind else {
            return None;
        };
        let database = match second.map(|second| &second.kind) {
            None => SequenceDatabase::Absent,
            Some(ExpressionKind::Literal(Literal::String(db))) => {
                SequenceDatabase::Named(pools.name(db.value))
            }
            Some(_) => SequenceDatabase::Computed,
        };
        return Some(SequenceOperand {
            expr: first,
            name: pools.name(s.value),
            span: s.span,
            is_static: false,
            database,
            qualified: false,
        });
    }
    None
}
