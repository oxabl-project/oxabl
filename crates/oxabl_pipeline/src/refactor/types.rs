//! The type of the variable that holds a value: the table "Types" of the design.

use oxabl_ast::{ExprId, ExpressionKind, Literal, StatementKind, StmtId};
use oxabl_lexer::Kind;
use oxabl_semantic::{PrimitiveTy, ResolvedType, SymbolKind};

use super::place::operands;
use super::unit::Unit;
use super::{Stop, refused};

pub(super) struct Declared {
    /// The type as a `DEFINE VARIABLE` writes it.
    pub name: &'static str,
    /// The value is integer arithmetic, so its static type can differ from the
    /// declared one.
    pub arithmetic: bool,
}

fn primitive(unit: &Unit<'_>, expr: ExprId) -> Option<PrimitiveTy> {
    let id = unit.program.pools.expr(expr).id;
    match unit.semantic.types.get(id) {
        Some(ResolvedType::Primitive(ty)) => Some(*ty),
        _ => None,
    }
}

/// The type of a variable that holds the value of `expr`, which the statements
/// `used_in` read.
pub(super) fn declared_type(
    unit: &Unit<'_>,
    expr: ExprId,
    used_in: &[StmtId],
) -> Result<Declared, Stop> {
    use PrimitiveTy as T;
    let Some(ty) = primitive(unit, expr) else {
        return Err(refused(
            "oxabl does not know a type for the value that a variable can hold",
        ));
    };
    let arithmetic = ty == T::Integer && !is_leaf(unit, expr);
    let name = match ty {
        T::Integer if arithmetic => "INT64",
        T::Integer => "INTEGER",
        T::Int64 => "INT64",
        T::Decimal if keeps_ten_places(unit, expr) => "DECIMAL",
        T::Decimal => {
            return Err(refused(
                "the value can have more decimal places than a `DECIMAL` variable keeps",
            ));
        }
        T::Character => {
            character(unit, expr, used_in)?;
            "CHARACTER"
        }
        T::Logical => "LOGICAL",
        T::Date => "DATE",
        T::Datetime => "DATETIME",
        T::DatetimeTz => "DATETIME-TZ",
        T::Rowid => "ROWID",
        T::Recid => "RECID",
        T::Handle | T::ComHandle => {
            return Err(refused("a handle can name an object that no longer lives"));
        }
        T::Longchar | T::Clob | T::Blob | T::Raw | T::Memptr => {
            return Err(refused("a large value type is not copied into a variable"));
        }
    };
    Ok(Declared { name, arithmetic })
}

fn is_leaf(unit: &Unit<'_>, expr: ExprId) -> bool {
    matches!(
        unit.program.pools.expr(expr).kind,
        ExpressionKind::Literal(_)
            | ExpressionKind::Identifier(_)
            | ExpressionKind::FieldAccess { .. }
            | ExpressionKind::ArrayAccess { .. }
            | ExpressionKind::FunctionCall { .. }
            | ExpressionKind::MethodCall { .. }
    )
}

fn keeps_ten_places(unit: &Unit<'_>, expr: ExprId) -> bool {
    use ExpressionKind as E;
    if matches!(
        primitive(unit, expr),
        Some(PrimitiveTy::Integer | PrimitiveTy::Int64)
    ) {
        return true;
    }
    match &unit.program.pools.expr(expr).kind {
        E::Literal(Literal::Decimal(_)) => {
            let span = unit.expr_span(expr);
            unit.expanded
                .text
                .get(span.start as usize..span.end as usize)
                .and_then(|text| text.split_once('.'))
                .is_none_or(|(_, places)| places.trim_end_matches(')').len() <= 10)
        }
        E::Identifier(_) | E::FieldAccess { .. } | E::ArrayAccess { .. } => true,
        E::Add(a, b) | E::Minus(a, b) | E::IfThenElse(_, a, b) => {
            keeps_ten_places(unit, *a) && keeps_ten_places(unit, *b)
        }
        E::Negate(a) => keeps_ten_places(unit, *a),
        _ => false,
    }
}

fn character(unit: &Unit<'_>, expr: ExprId, used_in: &[StmtId]) -> Result<(), Stop> {
    if case_sensitive(unit, expr) {
        return Err(refused(
            "the file or the schema declares a case-sensitive value, and a new variable compares \
             without case",
        ));
    }
    let (mut joins, mut long) = (false, false);
    let mut rest = vec![expr];
    while let Some(next) = rest.pop() {
        joins |= matches!(unit.program.pools.expr(next).kind, ExpressionKind::Add(..));
        long |= matches!(
            primitive(unit, next),
            Some(PrimitiveTy::Longchar | PrimitiveTy::Clob)
        );
        rest.extend(operands(unit, next));
    }
    if long {
        return Err(refused("the value reads a `LONGCHAR`"));
    }
    if joins && !used_in.iter().all(|&stmt| assigns_character(unit, stmt)) {
        return Err(refused(
            "the result of `+` can be longer than a `CHARACTER` variable holds, and the statement \
             does not assign it to a `CHARACTER`",
        ));
    }
    Ok(())
}

fn case_sensitive(unit: &Unit<'_>, expr: ExprId) -> bool {
    let word = |t: &oxabl_lexer::Token| {
        unit.expanded
            .text
            .get(t.start as usize..t.end as usize)
            .is_some_and(|w| w.len() >= 8 && w.as_bytes()[..8].eq_ignore_ascii_case(b"case-sen"))
    };
    if unit.tokens.iter().any(word) {
        return true;
    }
    let schema = &unit.run.config().schema;
    let marked = schema
        .tables()
        .any(|(_, table)| table.fields.iter().any(|field| field.case_sensitive));
    marked && (unit.tokens.iter().any(|t| t.kind == Kind::Like) || reads_field(unit, expr))
}

/// Whether the value of `expr` reads a field of a buffer.
pub(super) fn reads_field(unit: &Unit<'_>, expr: ExprId) -> bool {
    let field = matches!(
        unit.program.pools.expr(expr).kind,
        ExpressionKind::FieldAccess { .. }
    ) || unit
        .symbol_of(expr)
        .is_some_and(|s| unit.semantic.symbols.get(s).kind == SymbolKind::Field);
    field
        || operands(unit, expr)
            .into_iter()
            .any(|child| reads_field(unit, child))
}

fn assigns_character(unit: &Unit<'_>, stmt: StmtId) -> bool {
    let pools = &unit.program.pools;
    let target = match &pools.stmt(stmt).kind {
        StatementKind::Assignment { target, .. } => Some(*target),
        StatementKind::Assign { assignments } => match pools.assigns(*assignments) {
            [pair] => Some(pair.target),
            _ => None,
        },
        _ => None,
    };
    target.is_some_and(|t| primitive(unit, t) == Some(PrimitiveTy::Character))
}
