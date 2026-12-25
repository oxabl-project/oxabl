//! Where an expression can move: the table "Where an expression can move" of
//! the design.

use oxabl_ast::{
    ExprId, ExpressionKind, Identifier, ParameterDirection, RunTarget, StatementKind, StmtId,
};
use oxabl_lexer::{Kind, is_builtin_function};
use oxabl_semantic::{PrimitiveTy, SymbolKind};

use super::types::{primitive, reads_field};
use super::unit::Unit;
use super::{Stop, refused};

/// The expressions of a statement, by what the statement does with each.
#[derive(Default)]
struct Parts {
    /// Evaluated once, when the statement starts.
    values: Vec<ExprId>,
    /// Every other expression.
    others: Vec<ExprId>,
    /// What an assignment writes.
    written: Option<ExprId>,
}

const NOT_A_VALUE: &str = "the expression is not a value that this statement evaluates once: \
     a refactoring moves the value of an assignment, the condition of `IF`, the value of `CASE` or \
     `RETURN`, or an argument of `RUN` or of a call";

/// Whether the value at `target` in `stmt` is the same when it is evaluated on
/// the line before the statement. `value` is the expression that moves: the one
/// at `target`, or the one that replaces the name there.
pub(super) fn movable(
    unit: &Unit<'_>,
    stmt: StmtId,
    target: ExprId,
    value: ExprId,
) -> Result<(), Stop> {
    let value_has_call = !is_call_free(unit, value);
    if unit.block(stmt).is_none() {
        return Err(refused(
            "the statement is not directly in a block: put it in a `DO:` block first",
        ));
    }
    let parts = parts(unit, stmt, target)?;
    let mut others = parts.others;
    let mut found = false;
    for &root in &parts.values {
        match path(unit, root, target) {
            Some(mut path) if !found => {
                found = true;
                beside(unit, &path, &mut others)?;
                // The arguments of a call statement are its values.
                if let StatementKind::ExpressionStatement(call) = unit.program.pools.stmt(stmt).kind
                {
                    path.insert(0, call);
                }
                errors_still_leave(unit, stmt, &path, value)?;
            }
            _ => others.push(root),
        }
    }
    if !found {
        return Err(refused(NOT_A_VALUE));
    }
    for other in others {
        let kept = if value_has_call {
            is_constant(unit, other)
        } else {
            is_call_free(unit, other)
        };
        if !kept {
            return Err(refused(if value_has_call {
                "the value has a call, and another part of the statement is not a literal"
            } else {
                "another part of the statement has a call, which can change the value"
            }));
        }
    }
    written(unit, parts.written, value_has_call)
}

/// An error leaves the block from where the value is and from where it goes.
/// `path` leads from the statement to the place of the value.
fn errors_still_leave(
    unit: &Unit<'_>,
    stmt: StmtId,
    path: &[ExprId],
    value: ExprId,
) -> Result<(), Stop> {
    use ExpressionKind as E;
    use StatementKind as S;
    if !can_raise(unit, value) {
        return Ok(());
    }
    let pools = &unit.program.pools;
    // Where `OpenEdge` was seen to go on in the same way after such an error.
    let goes_on = goes_on_after_an_error(unit, value);
    let measured = matches!(
        pools.stmt(stmt).kind,
        S::Assignment { .. } | S::If { .. } | S::Case { .. }
    );
    let mut unmeasured = goes_on && !measured;
    for pair in path.windows(2) {
        let (parent, child) = (pair[0], pair[1]);
        match &pools.expr(parent).kind {
            E::FunctionCall { name, arguments } if pools.exprs(*arguments).contains(&child) => {
                if !is_built_in_or_method(unit, parent, *name) {
                    return Err(refused(
                        "the value can raise an error, and an error in the argument of a \
                         `FUNCTION` does not leave the block",
                    ));
                }
                unmeasured |= goes_on;
            }
            E::MethodCall { .. } | E::New { .. } | E::ArrayAccess { .. } => unmeasured |= goes_on,
            _ => {}
        }
    }
    if unmeasured {
        return Err(refused(
            "the value calls a `FUNCTION` with an argument that can raise an error: it moves only \
             from or to the value of an assignment, `IF` or `CASE`, outside a call or an index",
        ));
    }
    Ok(())
}

/// Whether an error in an argument of the call leaves the block: a built-in
/// function or a method. Not so a name that is not known, `SUPER` (it has a
/// symbol of its own) or `DYNAMIC-FUNCTION`.
fn is_built_in_or_method(unit: &Unit<'_>, call: ExprId, name: Identifier) -> bool {
    if let Some(symbol) = unit.symbol_of(call) {
        return unit.semantic.symbols.is_method(symbol);
    }
    let name = unit.program.pools.ident(name).to_ascii_lowercase();
    is_builtin_function(&name) && !name.starts_with("dynamic-")
}

/// Whether `expr` calls a `FUNCTION` with an argument that can raise an error:
/// `OpenEdge` then goes on with `?` in place of leaving the block.
fn goes_on_after_an_error(unit: &Unit<'_>, expr: ExprId) -> bool {
    let swallows = match &unit.program.pools.expr(expr).kind {
        ExpressionKind::FunctionCall { name, arguments } => {
            !is_built_in_or_method(unit, expr, *name)
                && unit
                    .program
                    .pools
                    .exprs(*arguments)
                    .iter()
                    .any(|&argument| can_raise(unit, argument))
        }
        _ => false,
    };
    swallows
        || operands(unit, expr)
            .into_iter()
            .any(|child| goes_on_after_an_error(unit, child))
}

/// Whether to evaluate `value` can raise an error: a call, a field of a record
/// that is not there, an element outside its array, or arithmetic.
pub(super) fn can_raise(unit: &Unit<'_>, value: ExprId) -> bool {
    !is_call_free(unit, value) || reads_field(unit, value) || raising_operation(unit, value)
}

fn raising_operation(unit: &Unit<'_>, expr: ExprId) -> bool {
    use ExpressionKind as E;
    let raises = match unit.program.pools.expr(expr).kind {
        E::ArrayAccess { .. } | E::Divide(..) | E::Modulo(..) | E::Negate(_) => true,
        E::Add(a, b) | E::Minus(a, b) | E::Multiply(a, b) => {
            !(small_integer(unit, a) && small_integer(unit, b))
        }
        _ => false,
    };
    raises
        || operands(unit, expr)
            .into_iter()
            .any(|child| raising_operation(unit, child))
}

/// A name or a literal of the type `INTEGER`. `+`, `-` and `*` of two of them
/// cannot overflow an `INT64`.
fn small_integer(unit: &Unit<'_>, expr: ExprId) -> bool {
    let leaf = matches!(
        unit.program.pools.expr(expr).kind,
        ExpressionKind::Literal(_) | ExpressionKind::Identifier(_)
    );
    leaf && primitive(unit, expr) == Some(PrimitiveTy::Integer)
}

/// What an assignment writes is safe to leave after the value.
fn written(unit: &Unit<'_>, target: Option<ExprId>, value_has_call: bool) -> Result<(), Stop> {
    let Some(target) = target else {
        return Ok(());
    };
    let kept = match &unit.program.pools.expr(target).kind {
        ExpressionKind::Identifier(_) => is_data(unit, target),
        ExpressionKind::MemberAccess { object, .. } if !value_has_call => {
            is_call_free(unit, *object)
        }
        _ => !value_has_call && is_call_free(unit, target),
    };
    if kept {
        return Ok(());
    }
    Err(refused(if value_has_call {
        "the value has a call, which can change what the assignment writes to"
    } else {
        "what the assignment writes to has a call"
    }))
}

fn parts(unit: &Unit<'_>, stmt: StmtId, target: ExprId) -> Result<Parts, Stop> {
    use StatementKind as S;
    let pools = &unit.program.pools;
    let statement = pools.stmt(stmt);
    let mut parts = Parts::default();
    let simple = !matches!(statement.kind, S::If { .. } | S::Case { .. });
    if simple && unit.holds_token(statement.span, &[Kind::NoError]) {
        return Err(refused(
            "the statement has `NO-ERROR`, which would no longer catch an error of the value",
        ));
    }
    match &statement.kind {
        S::Assignment { target, value } => assignment(unit, &mut parts, *target, *value)?,
        S::Assign { assignments } => {
            let [pair] = pools.assigns(*assignments) else {
                return Err(refused("`ASSIGN` with more than one pair"));
            };
            if unit.holds_token(statement.span, &[Kind::When]) {
                return Err(refused("the assignment has `WHEN`"));
            }
            assignment(unit, &mut parts, pair.target, pair.value)?;
        }
        S::If { condition, .. } => parts.values.push(*condition),
        S::Case {
            expression,
            when_branches,
            ..
        } => {
            parts.values.push(*expression);
            for when in when_branches {
                parts.others.extend(pools.exprs(when.values));
            }
        }
        S::Return(Some(value)) => parts.values.push(*value),
        S::Run {
            target,
            arguments,
            in_handle,
            persistent_handle,
            async_handle,
            event_procedure,
            ..
        } => {
            for argument in pools.run_args(*arguments) {
                if argument.direction == ParameterDirection::Input {
                    parts.values.push(argument.expression);
                } else {
                    parts.others.push(argument.expression);
                }
            }
            if let RunTarget::Dynamic(name) = target {
                parts.others.push(*name);
            }
            let rest = [in_handle, persistent_handle, async_handle, event_procedure];
            parts.others.extend(rest.into_iter().filter_map(|e| *e));
        }
        S::ExpressionStatement(call) => call_statement(unit, &mut parts, *call, target)?,
        _ => return Err(refused(NOT_A_VALUE)),
    }
    Ok(parts)
}

fn call_statement(
    unit: &Unit<'_>,
    parts: &mut Parts,
    call: ExprId,
    target: ExprId,
) -> Result<(), Stop> {
    let pools = &unit.program.pools;
    match &pools.expr(call).kind {
        ExpressionKind::FunctionCall { arguments, .. } => {
            for &argument in pools.exprs(*arguments) {
                name_argument(unit, argument, target)?;
                parts.values.push(argument);
            }
        }
        ExpressionKind::MethodCall {
            object, arguments, ..
        } => {
            parts.others.push(*object);
            for &argument in pools.exprs(*arguments) {
                if argument == target {
                    name_argument(unit, argument, target)?;
                }
                parts.values.push(argument);
            }
        }
        _ => return Err(refused(NOT_A_VALUE)),
    }
    Ok(())
}

fn assignment(
    unit: &Unit<'_>,
    parts: &mut Parts,
    target: ExprId,
    value: ExprId,
) -> Result<(), Stop> {
    let start = unit.expr_span(value).start;
    let before = unit.tokens.partition_point(|t| t.start < start);
    let equals = before
        .checked_sub(1)
        .is_some_and(|at| unit.tokens[at].kind == Kind::Equals);
    if !equals {
        return Err(refused("the assignment is not a plain `=`"));
    }
    parts.values.push(value);
    parts.written = Some(target);
    Ok(())
}

/// The expressions from `root` down to `target`, both included.
pub(super) fn path(unit: &Unit<'_>, root: ExprId, target: ExprId) -> Option<Vec<ExprId>> {
    if root == target {
        return Some(vec![root]);
    }
    for child in operands(unit, root) {
        if let Some(mut below) = path(unit, child, target) {
            below.insert(0, root);
            return Some(below);
        }
    }
    None
}

/// Check each expression above the target, and add the operands beside the
/// path to `others`.
fn beside(unit: &Unit<'_>, path: &[ExprId], others: &mut Vec<ExprId>) -> Result<(), Stop> {
    use ExpressionKind as E;
    for pair in path.windows(2) {
        let (parent, child) = (pair[0], pair[1]);
        match &unit.program.pools.expr(parent).kind {
            E::And(..) | E::Or(..) => {
                return Err(refused(
                    "the expression is an operand of `AND` or `OR`, which ABL need not evaluate",
                ));
            }
            E::IfThenElse(condition, ..) if *condition != child => {
                return Err(refused(
                    "the expression is a branch of `IF ... THEN ... ELSE`, which ABL need not \
                     evaluate",
                ));
            }
            E::CanFind { .. } => {
                return Err(refused("the expression is inside `CAN-FIND`"));
            }
            E::FunctionCall { arguments, .. }
            | E::MethodCall { arguments, .. }
            | E::New { arguments, .. }
                if unit.program.pools.exprs(*arguments).contains(&child) =>
            {
                name_argument(unit, child, *path.last().unwrap_or(&child))?;
            }
            _ => {}
        }
        others.extend(operands(unit, parent).into_iter().filter(|&o| o != child));
    }
    Ok(())
}

/// A bare name in the argument of a call can be written by the call, and so
/// can an element or an attribute that is the whole argument.
fn name_argument(unit: &Unit<'_>, argument: ExprId, target: ExprId) -> Result<(), Stop> {
    use ExpressionKind as E;
    let written = match unit.program.pools.expr(argument).kind {
        E::Identifier(_) | E::FieldAccess { .. } => true,
        E::ArrayAccess { .. } | E::MemberAccess { .. } => argument == target,
        _ => false,
    };
    if written {
        return Err(refused(
            "a name in the argument of a call can be an `OUTPUT` argument or a name and not a value",
        ));
    }
    Ok(())
}

/// The expressions that `expr` evaluates, as far as a refactoring reads them.
pub(super) fn operands(unit: &Unit<'_>, expr: ExprId) -> Vec<ExprId> {
    use ExpressionKind as E;
    let pools = &unit.program.pools;
    match &pools.expr(expr).kind {
        E::Add(a, b)
        | E::Minus(a, b)
        | E::Multiply(a, b)
        | E::Divide(a, b)
        | E::Modulo(a, b)
        | E::Equal(a, b)
        | E::NotEqual(a, b)
        | E::LessThan(a, b)
        | E::LessThanOrEqual(a, b)
        | E::GreaterThan(a, b)
        | E::GreaterThanOrEqual(a, b)
        | E::Begins(a, b)
        | E::Matches(a, b)
        | E::Contains(a, b)
        | E::And(a, b)
        | E::Or(a, b) => vec![*a, *b],
        E::Negate(a) | E::Not(a) => vec![*a],
        E::IfThenElse(a, b, c) => vec![*a, *b, *c],
        E::ArrayAccess { array, index } => vec![*array, *index],
        E::FunctionCall { arguments, .. } | E::New { arguments, .. } => {
            pools.exprs(*arguments).to_vec()
        }
        E::MethodCall {
            object, arguments, ..
        } => {
            let mut all = vec![*object];
            all.extend(pools.exprs(*arguments));
            all
        }
        E::MemberAccess { object, .. } => vec![*object],
        E::CanFind { where_clause, .. } => where_clause.iter().copied().collect(),
        _ => Vec::new(),
    }
}

/// Whether the name `expr` is a variable, a parameter or a field.
fn is_data(unit: &Unit<'_>, expr: ExprId) -> bool {
    unit.symbol_of(expr).is_some_and(|symbol| {
        matches!(
            unit.semantic.symbols.get(symbol).kind,
            SymbolKind::Variable | SymbolKind::Parameter | SymbolKind::Field
        )
    })
}

/// Whether to evaluate `expr` runs no code and reads only data.
pub(super) fn is_call_free(unit: &Unit<'_>, expr: ExprId) -> bool {
    use ExpressionKind as E;
    match &unit.program.pools.expr(expr).kind {
        E::Literal(_) => true,
        E::Identifier(_) | E::FieldAccess { .. } => is_data(unit, expr),
        E::FunctionCall { .. }
        | E::MethodCall { .. }
        | E::MemberAccess { .. }
        | E::New { .. }
        | E::CanFind { .. }
        | E::IncludeReference { .. }
        | E::IncludeArgReference { .. }
        | E::PreprocReference(_)
        | E::PreprocIf(_) => false,
        _ => operands(unit, expr)
            .into_iter()
            .all(|child| is_call_free(unit, child)),
    }
}

/// Whether `expr` is literals and operators alone.
fn is_constant(unit: &Unit<'_>, expr: ExprId) -> bool {
    match &unit.program.pools.expr(expr).kind {
        ExpressionKind::Literal(_) => true,
        ExpressionKind::Identifier(_)
        | ExpressionKind::FieldAccess { .. }
        | ExpressionKind::ArrayAccess { .. } => false,
        _ => {
            is_call_free(unit, expr)
                && operands(unit, expr)
                    .into_iter()
                    .all(|child| is_constant(unit, child))
        }
    }
}
