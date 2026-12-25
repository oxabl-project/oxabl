//! The type of the variable that holds a value: the table "Types" of the design.

use oxabl_ast::{ExprId, ExpressionKind, Literal, StatementKind, StmtId};
use oxabl_lexer::Kind;
use oxabl_semantic::{PrimitiveTy, ResolvedType, SymbolFlags, SymbolKind};

use super::place::{operands, path};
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

/// The type of a variable that holds the value of `expr`, which is read at
/// each place of `used_in`: a statement and the expression there.
pub(super) fn declared_type(
    unit: &Unit<'_>,
    expr: ExprId,
    used_in: &[(StmtId, ExprId)],
) -> Result<Declared, Stop> {
    use PrimitiveTy as T;
    let Some(ty) = primitive(unit, expr).filter(|_| whole_type(unit, expr)) else {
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

/// Whether each part that gives `expr` its type has one. The pass types an
/// operator or `IF` from the operand that it knows.
fn whole_type(unit: &Unit<'_>, expr: ExprId) -> bool {
    use ExpressionKind as E;
    let known = |e| primitive(unit, e).is_some() && whole_type(unit, e);
    match &unit.program.pools.expr(expr).kind {
        E::Add(a, b) | E::Minus(a, b) | E::Multiply(a, b) | E::Divide(a, b) | E::Modulo(a, b) => {
            known(*a) && known(*b)
        }
        E::Negate(a) => known(*a),
        E::IfThenElse(_, a, b) => {
            known(*a) && known(*b) && primitive(unit, *a) == primitive(unit, *b)
        }
        _ => true,
    }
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

fn character(unit: &Unit<'_>, expr: ExprId, used_in: &[(StmtId, ExprId)]) -> Result<(), Stop> {
    if reads_shared(unit, expr) {
        return Err(refused(
            "the value reads a `SHARED` name, which another file can declare case-sensitive",
        ));
    }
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
    let stored = |&(stmt, at): &(StmtId, ExprId)| assigns_character(unit, stmt, at);
    if joins && !used_in.iter().all(stored) {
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

fn reads_shared(unit: &Unit<'_>, expr: ExprId) -> bool {
    let shared = unit.symbol_of(expr).is_some_and(|s| {
        unit.semantic
            .symbols
            .get(s)
            .flags
            .contains(SymbolFlags::SHARED)
    });
    shared
        || (reads_field(unit, expr) && unit.tokens.iter().any(|t| t.kind == Kind::Shared))
        || operands(unit, expr)
            .into_iter()
            .any(|child| reads_shared(unit, child))
}

/// Whether `stmt` assigns the text at `at`, joined with other text or not, to a
/// `CHARACTER`.
fn assigns_character(unit: &Unit<'_>, stmt: StmtId, at: ExprId) -> bool {
    let pools = &unit.program.pools;
    let pair = match &pools.stmt(stmt).kind {
        StatementKind::Assignment { target, value } => Some((*target, *value)),
        StatementKind::Assign { assignments } => match pools.assigns(*assignments) {
            [pair] => Some((pair.target, pair.value)),
            _ => None,
        },
        _ => None,
    };
    pair.is_some_and(|(target, value)| {
        let joined = path(unit, value, at).is_some_and(|path| {
            path.iter()
                .rev()
                .skip(1)
                .all(|&e| matches!(pools.expr(e).kind, ExpressionKind::Add(..)))
        });
        joined && primitive(unit, target) == Some(PrimitiveTy::Character)
    })
}
