//! Extract variable.

use std::ops::Range;

use oxabl_ast::{ExprId, ExpressionKind, Span, StmtId};
use oxabl_lexer::Kind;

use super::place::{is_call_free, movable, path, raise_safe};
use super::types::declared_type;
use super::unit::Unit;
use super::{Stop, refused};
use crate::RangeEdit;
use crate::fix::{cased, line_break};
use crate::rename::{holds_word, in_name};

/// How many names `newVariable`, `newVariable2`, ... are tried.
const NAMES_TRIED: u32 = 100;

pub(super) fn extract(unit: &Unit<'_>, selection: Range<usize>) -> Result<Vec<RangeEdit>, Stop> {
    let expr = selected(unit, selection)?;
    unit.whole()?;
    let span = unit.expr_span(expr);
    let stmt = unit.statement_at(span).ok_or(Stop::NotHere)?;
    movable(unit, stmt, expr, !is_call_free(unit, expr))?;
    let statement = unit.editable(stmt)?;
    let value = unit
        .to_source(span)
        .ok_or_else(|| refused("the expression holds an include or a preprocessor name"))?;
    let declared = declared_type(unit, expr, &[(stmt, expr)])?;
    raise_safe(unit, expr)?;
    if declared.arithmetic {
        overload_free(unit, stmt, expr)?;
    }
    // `ACCUM` names an expression of an `ACCUMULATE` by its text.
    if unit.holds_token(unit.span(stmt), &[Kind::Accum, Kind::Accumulate]) {
        return Err(refused("the statement reads an accumulated value"));
    }
    let name = new_name(unit)?;
    Ok(edits(unit, statement, value, &name, declared.name))
}

/// The expression that the selection is.
fn selected(unit: &Unit<'_>, selection: Range<usize>) -> Result<ExprId, Stop> {
    let text = unit.source.get(selection.clone()).ok_or(Stop::NotHere)?;
    let start = selection.start + (text.len() - text.trim_start().len());
    let text = text.trim();
    if text.is_empty() {
        return Err(Stop::NotHere);
    }
    let end = start + text.len();
    let expanded = unit
        .to_expanded(start)
        .zip(unit.to_expanded(end - 1).map(|at| at + 1));
    let Some((from, to)) = expanded.filter(|(from, to)| from < to) else {
        return Err(Stop::NotHere);
    };
    let is_selection = |span: Span| {
        if span.start > from || span.end < to {
            return false;
        }
        let Some(mut whole) = unit
            .expanded
            .text
            .get(span.start as usize..span.end as usize)
        else {
            return false;
        };
        let mut at = span.start;
        loop {
            if at == from && at as usize + whole.len() == to as usize {
                return true;
            }
            let Some(inner) = unwrapped(whole) else {
                return false;
            };
            let Ok(blank) = u32::try_from(inner.len() - inner.trim_start().len()) else {
                return false;
            };
            at += 1 + blank;
            whole = inner.trim();
        }
    };
    let pools = &unit.program.pools;
    unit.expressions()
        .filter(|&expr| {
            let node = pools.expr(expr);
            is_selection(node.span) && !matches!(node.kind, ExpressionKind::PreprocIf(_))
        })
        .last()
        .ok_or(Stop::NotHere)
}

/// `text` without the parentheses that wrap the whole of it.
pub(super) fn unwrapped(text: &str) -> Option<&str> {
    let inner = text.strip_prefix('(')?.strip_suffix(')')?;
    let tokens = oxabl_lexer::tokenize(inner);
    let mut depth = 0i32;
    for token in &tokens {
        match token.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth -= 1,
            _ => {}
        }
        if depth < 0 {
            return None;
        }
    }
    (depth == 0).then_some(inner)
}

/// An argument whose static type picks an overload keeps its type, and so
/// does each part of it.
pub(super) fn overload_free(unit: &Unit<'_>, stmt: StmtId, expr: ExprId) -> Result<(), Stop> {
    let pools = &unit.program.pools;
    let picks = |e: ExprId| {
        let arguments = match &pools.expr(e).kind {
            ExpressionKind::MethodCall { arguments, .. }
            | ExpressionKind::New { arguments, .. } => arguments,
            // A method of this class or of a parent, called by its bare name.
            ExpressionKind::FunctionCall { arguments, .. }
                if unit
                    .symbol_of(e)
                    .is_none_or(|s| unit.semantic.symbols.is_method(s)) =>
            {
                arguments
            }
            _ => return false,
        };
        // The type of an element does not depend on the type of its index.
        let typed_by = |path: Vec<ExprId>| {
            !path.windows(2).any(|pair| {
                matches!(
                    pools.expr(pair[0]).kind,
                    ExpressionKind::ArrayAccess { index, .. } if index == pair[1]
                )
            })
        };
        pools
            .exprs(*arguments)
            .iter()
            .any(|&argument| path(unit, argument, expr).is_some_and(typed_by))
    };
    let run = matches!(pools.stmt(stmt).kind, oxabl_ast::StatementKind::Run { .. });
    if run || unit.expressions_of(stmt).any(picks) {
        return Err(refused(
            "the argument is integer arithmetic, and the type of a variable can pick another \
             method or parameter",
        ));
    }
    Ok(())
}

fn new_name(unit: &Unit<'_>) -> Result<String, Stop> {
    let schema = &unit.run.config().schema;
    for at in 1..=NAMES_TRIED {
        let name = match at {
            1 => "newVariable".to_string(),
            _ => format!("newVariable{at}"),
        };
        let written = holds_word(unit.source, &name) || holds_word(&unit.expanded.text, &name);
        let field = schema.tables().any(|(_, table)| {
            table
                .fields
                .iter()
                .any(|field| str::eq_ignore_ascii_case(&field.name, &name))
        });
        if !written && !field {
            return Ok(name);
        }
    }
    Err(refused("no free name for the new variable"))
}

fn edits(
    unit: &Unit<'_>,
    statement: Range<usize>,
    value: Range<usize>,
    name: &str,
    ty: &str,
) -> Vec<RangeEdit> {
    let source = unit.source;
    let line = source[..statement.start].rfind('\n').map_or(0, |at| at + 1);
    let indent: String = source[line..statement.start]
        .chars()
        .take_while(|c| matches!(c, ' ' | '\t'))
        .collect();
    let mut text = &source[value.clone()];
    while let Some(inner) = unwrapped(text) {
        text = inner.trim();
    }
    let keyword_case = unit.run.config().style.keyword_case;
    let declaration = cased(
        source,
        keyword_case,
        statement.clone(),
        &format!("DEFINE VARIABLE {name} AS {ty} NO-UNDO."),
    );
    let newline = line_break(source);
    let before = format!("{declaration}{newline}{indent}{name} = {text}.{newline}{indent}");
    // A name must not run into the word next to the replaced text.
    let bytes = source.as_bytes();
    let mut replacement = name.to_string();
    if value.start > 0 && in_name(bytes[value.start - 1]) {
        replacement.insert(0, ' ');
    }
    if bytes.get(value.end).is_some_and(|&b| in_name(b)) {
        replacement.push(' ');
    }
    vec![
        RangeEdit {
            start: statement.start,
            end: statement.start,
            new_text: before,
        },
        RangeEdit {
            start: value.start,
            end: value.end,
            new_text: replacement,
        },
    ]
}
