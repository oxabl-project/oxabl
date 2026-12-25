//! Inline variable.

use std::ops::Range;

use oxabl_ast::{ExprId, ExpressionKind, StatementKind, StmtId, TypeSource};
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::{ScopeKind, SymbolId, SymbolKind};

use super::extract::{overload_free, unwrapped};
use super::place::{can_raise, is_call_free, movable, operands, raise_safe};
use super::types::declared_type;
use super::unit::Unit;
use super::{Stop, refused};
use crate::RangeEdit;
use crate::rename::holds_word;

struct Variable {
    symbol: SymbolId,
    declaration: StmtId,
}

pub(super) fn inline(unit: &Unit<'_>, cursor: usize) -> Result<Vec<RangeEdit>, Stop> {
    let variable = variable_at(unit, cursor).ok_or(Stop::NotHere)?;
    unit.whole()?;
    let declared = plain_declaration(unit, &variable)?;
    let refs = references(unit, variable.symbol);
    every_name_is_a_reference(unit, &variable, &refs)?;
    let (assignment, target, value) = only_assignment(unit, &refs)?;
    let reads: Vec<ExprId> = refs.iter().copied().filter(|&e| e != target).collect();
    let has_call = !is_call_free(unit, value);
    movable(unit, assignment, value, has_call)?;
    raise_safe(unit, value)?;
    let raises = can_raise(unit, value);
    let readers = readers(unit, assignment, &reads, has_call)?;
    if raises && reads.len() > 1 {
        return Err(refused(
            "the value has a call, reads a field or an element, and the variable is read more \
             than once",
        ));
    }
    let places: Vec<(StmtId, ExprId)> = readers.iter().copied().zip(reads.clone()).collect();
    let ty = declared_type(unit, value, &places)?;
    if !ty.name.eq_ignore_ascii_case(declared) {
        return Err(refused(format!(
            "the variable is `{declared}` and the value is `{}`: the assignment converts it",
            ty.name
        )));
    }
    if ty.arithmetic {
        for &(stmt, read) in &places {
            overload_free(unit, stmt, read)?;
        }
    }
    between(unit, assignment, &readers, value, raises)?;
    edits(unit, &variable, assignment, value, &reads)
}

/// The local variable whose name or declaration is at the source byte `cursor`.
fn variable_at(unit: &Unit<'_>, cursor: usize) -> Option<Variable> {
    let at = unit.to_expanded(cursor).or_else(|| {
        let before = cursor.checked_sub(1)?;
        unit.to_expanded(before).map(|at| at + 1)
    })?;
    let symbols = &unit.semantic.symbols;
    let declaration_of = |symbol: SymbolId| {
        let node = symbols.get(symbol).declaration;
        unit.statements
            .iter()
            .copied()
            .find(|&s| unit.program.pools.stmt(s).id == node)
            .filter(|&s| {
                matches!(
                    unit.program.pools.stmt(s).kind,
                    StatementKind::VariableDeclaration { .. }
                )
            })
    };
    let variable = |symbol: SymbolId| {
        (symbols.get(symbol).kind == SymbolKind::Variable).then_some(())?;
        Some(Variable {
            symbol,
            declaration: declaration_of(symbol)?,
        })
    };
    for expr in unit.expressions() {
        let found = unit.program.pools.expr(expr);
        if matches!(found.kind, ExpressionKind::Identifier(_))
            && found.span.start <= at
            && at <= found.span.end
            && let Some(symbol) = unit.symbol_of(expr)
        {
            return variable(symbol);
        }
    }
    let stmt = unit.statement_at(oxabl_ast::Span { start: at, end: at })?;
    let StatementKind::VariableDeclaration { name, .. } = unit.program.pools.stmt(stmt).kind else {
        return None;
    };
    let symbol = symbols
        .iter()
        .find(|(_, s)| s.name_span.start == name.span.start && s.name_span.end == name.span.end)?
        .0;
    variable(symbol)
}

/// The type of the declaration, when it is a plain local variable.
fn plain_declaration(unit: &Unit<'_>, variable: &Variable) -> Result<&'static str, Stop> {
    let scope = unit.semantic.symbols.get(variable.symbol).declared_in;
    let member = matches!(
        unit.semantic.scope_tree.get(scope).kind(),
        ScopeKind::Class | ScopeKind::Interface
    );
    let statement = unit.program.pools.stmt(variable.declaration);
    let StatementKind::VariableDeclaration {
        type_source: TypeSource::Explicit(_),
        extent: None,
        access: None,
        is_static: false,
        is_shared: false,
        is_new_shared: false,
        is_new_global_shared: false,
        name,
        ..
    } = &statement.kind
    else {
        return Err(refused(
            "the variable is shared, a class member, an array or declared with `LIKE`",
        ));
    };
    if member || unit.block(variable.declaration).is_none() {
        return Err(refused("the variable is not a local variable"));
    }
    let converts = |t: &Token| {
        let word = &unit.expanded.text[t.start as usize..t.end as usize];
        t.kind == Kind::Decimals
            || (word.len() >= 8 && word.as_bytes()[..8].eq_ignore_ascii_case(b"case-sen"))
    };
    if unit.tokens_in(statement.span).iter().any(converts) {
        return Err(refused(
            "the variable is declared with `DECIMALS` or `CASE-SENSITIVE`",
        ));
    }
    // The type word after the name and `AS`.
    let word = unit
        .tokens_in(statement.span)
        .iter()
        .skip_while(|t| t.start < name.span.end)
        .skip_while(|t| t.kind != Kind::KwAs)
        .nth(1)
        .map(|t| &unit.expanded.text[t.start as usize..t.end as usize])
        .unwrap_or_default();
    TYPES
        .iter()
        .find(|(full, least)| {
            word.len() >= *least
                && full
                    .get(..word.len())
                    .is_some_and(|start| start.eq_ignore_ascii_case(word))
        })
        .map(|&(full, _)| full)
        .ok_or_else(|| refused("a variable of this type is not inlined"))
}

/// Each type that a value can have, with the shortest abbreviation of it.
const TYPES: [(&str, usize); 10] = [
    ("INTEGER", 3),
    ("INT64", 5),
    ("DECIMAL", 3),
    ("CHARACTER", 4),
    ("LOGICAL", 3),
    ("DATE", 4),
    ("DATETIME", 8),
    ("DATETIME-TZ", 11),
    ("ROWID", 5),
    ("RECID", 5),
];

/// Each expression that names the variable, in source order.
fn references(unit: &Unit<'_>, symbol: SymbolId) -> Vec<ExprId> {
    let mut refs: Vec<ExprId> = unit
        .expressions()
        .filter(|&expr| {
            matches!(
                unit.program.pools.expr(expr).kind,
                ExpressionKind::Identifier(_)
            ) && unit.symbol_of(expr) == Some(symbol)
        })
        .collect();
    refs.sort_by_key(|&e| unit.expr_span(e).start);
    refs.dedup_by_key(|e| unit.expr_span(*e).start);
    refs
}

/// Nothing in the file writes the name but the declaration and the references.
fn every_name_is_a_reference(
    unit: &Unit<'_>,
    variable: &Variable,
    refs: &[ExprId],
) -> Result<(), Stop> {
    let name = unit.semantic.symbols.get(variable.symbol).name.to_string();
    let written = |tokens: &[Token], text: &str| {
        tokens
            .iter()
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::StringLiteral))
            .filter(|t| holds_word(&text[t.start as usize..t.end as usize], &name))
            .count()
    };
    let expected = refs.len() + 1;
    let in_source = written(&unit.raw, unit.source);
    let resolved = refs
        .iter()
        .all(|&e| unit.to_source(unit.expr_span(e)).is_some());
    if written(unit.tokens, &unit.expanded.text) != expected || in_source != expected || !resolved {
        return Err(refused(format!(
            "the file writes `{name}` where oxabl does not read it as this variable"
        )));
    }
    Ok(())
}

/// The one statement that writes the variable, the expression that it writes
/// and the value.
fn only_assignment(unit: &Unit<'_>, refs: &[ExprId]) -> Result<(StmtId, ExprId, ExprId), Stop> {
    let pools = &unit.program.pools;
    let mut found = Vec::new();
    for &stmt in &unit.statements {
        let pair = match &pools.stmt(stmt).kind {
            StatementKind::Assignment { target, value } => Some((*target, *value)),
            StatementKind::Assign { assignments } => {
                let pairs = pools.assigns(*assignments);
                if pairs.len() > 1 && pairs.iter().any(|p| refs.contains(&p.target)) {
                    return Err(refused(
                        "`ASSIGN` with more than one pair writes the variable",
                    ));
                }
                pairs.first().map(|p| (p.target, p.value))
            }
            _ => None,
        };
        if let Some((target, value)) = pair
            && refs.contains(&target)
        {
            found.push((stmt, target, value));
        }
    }
    match found.as_slice() {
        [one] => Ok(*one),
        [] => Err(refused("no assignment gives the variable its value")),
        _ => Err(refused("the variable is assigned more than once")),
    }
}

/// The statements that read the variable: each a later one of the block of
/// the assignment.
fn readers(
    unit: &Unit<'_>,
    assignment: StmtId,
    reads: &[ExprId],
    has_call: bool,
) -> Result<Vec<StmtId>, Stop> {
    let Some((block, assigned_at)) = unit.block(assignment) else {
        return Err(refused("the assignment is not directly in a block"));
    };
    if reads.is_empty() {
        return Err(refused("nothing reads the variable"));
    }
    let mut readers = Vec::with_capacity(reads.len());
    for &read in reads {
        let stmt = unit
            .statement_at(unit.expr_span(read))
            .filter(|&s| {
                unit.block(s)
                    .is_some_and(|(list, at)| list == block && at > assigned_at)
            })
            .ok_or_else(|| {
                refused("a read is not in a later statement of the block of the assignment")
            })?;
        unit.editable(stmt)?;
        movable(unit, stmt, read, has_call)?;
        readers.push(stmt);
    }
    Ok(readers)
}

/// No statement between the assignment and the last read can change the value.
fn between(
    unit: &Unit<'_>,
    assignment: StmtId,
    readers: &[StmtId],
    value: ExprId,
    raises: bool,
) -> Result<(), Stop> {
    let Some((block, assigned_at)) = unit.block(assignment) else {
        return Ok(());
    };
    let last = readers
        .iter()
        .filter_map(|&s| unit.block(s).map(|(_, at)| at))
        .max()
        .unwrap_or(assigned_at);
    let read = symbols_read(unit, value);
    let list = unit.program.pools.stmts(block);
    conditional_free(unit, assignment, list[last])?;
    let value_span = unit.expr_span(value);
    let written = &unit.expanded.text[value_span.start as usize..value_span.end as usize];
    for &stmt in &list[assigned_at + 1..last] {
        let keeps = match &unit.program.pools.stmt(stmt).kind {
            // A new name can change what a name of the value means below it.
            StatementKind::VariableDeclaration { name, .. } => {
                let span = name.span;
                !holds_word(
                    written,
                    &unit.expanded.text[span.start as usize..span.end as usize],
                )
            }
            // An error of the value would now come after this assignment.
            StatementKind::Assignment { target, value } if !raises => {
                let other = unit.symbol_of(*target).is_some_and(|s| {
                    unit.semantic.symbols.get(s).kind == SymbolKind::Variable && !read.contains(&s)
                });
                matches!(
                    unit.program.pools.expr(*target).kind,
                    ExpressionKind::Identifier(_)
                ) && other
                    && is_call_free(unit, *value)
            }
            _ => false,
        };
        if !keeps {
            return Err(refused(
                "a statement between the assignment and a read can change the value",
            ));
        }
    }
    Ok(())
}

/// The value moves over no `&IF`, whose other branch oxabl does not analyse.
fn conditional_free(unit: &Unit<'_>, from: StmtId, to: StmtId) -> Result<(), Stop> {
    let (from, to) = (unit.editable(from)?, unit.editable(to)?);
    let conditional = unit.raw.iter().any(|t| {
        matches!(t.kind, Kind::PreprocIf | Kind::PreprocEndif)
            && (from.start..to.end).contains(&(t.start as usize))
    });
    if conditional {
        return Err(refused(
            "there is `&IF` between the assignment and a read of the variable",
        ));
    }
    Ok(())
}

fn symbols_read(unit: &Unit<'_>, expr: ExprId) -> Vec<SymbolId> {
    let mut found = Vec::new();
    let mut rest = vec![expr];
    while let Some(next) = rest.pop() {
        found.extend(unit.symbol_of(next));
        rest.extend(operands(unit, next));
    }
    found
}

/// The lines of a statement that is alone on them.
fn own_lines(unit: &Unit<'_>, stmt: StmtId) -> Result<Range<usize>, Stop> {
    let source = unit.source;
    let range = unit.editable(stmt)?;
    let from = source[..range.start].rfind('\n').map_or(0, |at| at + 1);
    let to = source[range.end..]
        .find('\n')
        .map_or(source.len(), |at| range.end + at + 1);
    let comment = unit
        .raw
        .iter()
        .any(|t| t.kind == Kind::Comment && (t.start as usize) < to && (t.end as usize) > from);
    let alone =
        source[from..range.start].trim().is_empty() && source[range.end..to].trim().is_empty();
    if comment || !alone {
        return Err(refused(
            "the declaration or the assignment shares its line with a comment or other code",
        ));
    }
    Ok(from..to)
}

fn edits(
    unit: &Unit<'_>,
    variable: &Variable,
    assignment: StmtId,
    value: ExprId,
    reads: &[ExprId],
) -> Result<Vec<RangeEdit>, Stop> {
    let held = || refused("the value or a read holds an include or a preprocessor name");
    let value_range = unit.to_source(unit.expr_span(value)).ok_or_else(held)?;
    let mut text = unit.source[value_range].to_string();
    let bare = matches!(
        unit.program.pools.expr(value).kind,
        ExpressionKind::Literal(_)
            | ExpressionKind::Identifier(_)
            | ExpressionKind::FieldAccess { .. }
            | ExpressionKind::ArrayAccess { .. }
            | ExpressionKind::FunctionCall { .. }
            | ExpressionKind::MethodCall { .. }
    ) && !text.starts_with('-');
    if !bare && unwrapped(&text).is_none() {
        text = format!("({text})");
    }
    let mut edits = Vec::with_capacity(reads.len() + 2);
    for stmt in [variable.declaration, assignment] {
        let lines = own_lines(unit, stmt)?;
        edits.push(RangeEdit {
            start: lines.start,
            end: lines.end,
            new_text: String::new(),
        });
    }
    for &read in reads {
        let range = unit.to_source(unit.expr_span(read)).ok_or_else(held)?;
        edits.push(RangeEdit {
            start: range.start,
            end: range.end,
            new_text: text.clone(),
        });
    }
    edits.sort_by_key(|edit| edit.start);
    Ok(edits)
}
