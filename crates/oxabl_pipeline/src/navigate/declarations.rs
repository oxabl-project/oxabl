//! Whether an edit of a file changed what a call into it can read: its
//! routine headers, parameters and class headers, and the preprocessor lines
//! and include references that can rewrite them.

use oxabl_ast::{Span, Statement, StatementKind, StmtList};
use oxabl_lexer::{Kind, Token};

use super::Parsed;

/// Whether `old` and `new`, two texts of one file, declare the same parameter
/// lists. `fragment` is true for an include file, which need not parse alone.
pub fn same_declarations(old: &str, new: &str, fragment: bool) -> bool {
    if old == new {
        return true;
    }
    let after = Parsed::of(new);
    let readable = after.program.errors.is_empty();
    // A file that does not parse gives no signature, so a call into it has
    // nothing new to show until it parses again.
    if !readable && !fragment {
        return true;
    }
    let before = Parsed::of(old);
    let was_readable = before.program.errors.is_empty();
    match (was_readable, readable) {
        (true, true) => declarations(old, &before) == declarations(new, &after),
        (true, false) => true,
        (false, true) => false,
        // An include that holds only a part of a statement, such as a part of a
        // parameter list: any token of it can be a part of a parameter list.
        (false, false) => significant(old, &before.tokens).eq(significant(new, &after.tokens)),
    }
}

fn significant<'t>(text: &'t str, tokens: &'t [Token]) -> impl Iterator<Item = &'t str> {
    tokens
        .iter()
        .filter(|token| token.kind != Kind::Comment)
        .map(|token| &text[token.start as usize..token.end as usize])
}

enum Step<'p> {
    Visit(&'p Statement),
    /// The end of a body, so that a parameter that moves out of one differs.
    End,
}

/// The tokens of `text` that a signature is read from, in their order.
fn declarations<'t>(text: &'t str, parsed: &'t Parsed) -> Vec<&'t str> {
    let tokens = parsed.tokens.as_slice();
    let pools = &parsed.program.pools;
    let mut out = preprocessor(text, tokens);
    let mut steps = Vec::new();
    let push = |steps: &mut Vec<Step<'t>>, list: StmtList| {
        let start = steps.len();
        steps.extend(pools.stmt_iter(list).map(Step::Visit));
        steps[start..].reverse();
    };
    push(&mut steps, parsed.program.statements);
    while let Some(step) = steps.pop() {
        let Step::Visit(statement) = step else {
            out.push("");
            continue;
        };
        let body = match &statement.kind {
            StatementKind::DefineParameter { .. } | StatementKind::DefineEvent { .. } => {
                extend(&mut out, text, tokens, statement.span);
                continue;
            }
            StatementKind::Procedure { body, .. }
            | StatementKind::Function { body, .. }
            | StatementKind::Class { body, .. }
            | StatementKind::Interface { body, .. } => Some(*body),
            // The parameters are part of the header, and the body declares none.
            StatementKind::Method { body, .. } | StatementKind::Constructor { body, .. } => {
                let end = pools.stmt_iter(*body).next().map(|first| first.span.start);
                let header = Span {
                    start: statement.span.start,
                    end: end.unwrap_or(statement.span.end),
                };
                extend(&mut out, text, tokens, header);
                continue;
            }
            StatementKind::Block(list) => {
                push(&mut steps, *list);
                continue;
            }
            StatementKind::PreprocIf(branches) => {
                if let Some(list) = branches.else_branch {
                    steps.push(Step::End);
                    push(&mut steps, list);
                }
                for (_, list) in branches.elseif_branches.iter().rev() {
                    steps.push(Step::End);
                    push(&mut steps, *list);
                }
                steps.push(Step::End);
                push(&mut steps, branches.then_branch);
                continue;
            }
            _ => None,
        };
        if let Some(body) = body {
            let end = pools.stmt_iter(body).next().map(|first| first.span.start);
            let header = Span {
                start: statement.span.start,
                end: end.unwrap_or(statement.span.end),
            };
            extend(&mut out, text, tokens, header);
            steps.push(Step::End);
            push(&mut steps, body);
        }
    }
    out
}

fn extend<'t>(out: &mut Vec<&'t str>, text: &'t str, tokens: &'t [Token], span: Span) {
    let from = tokens.partition_point(|token| token.start < span.start);
    let to = from + tokens[from..].partition_point(|token| token.start < span.end);
    out.extend(significant(text, &tokens[from..to]));
}

/// The preprocessor directives, each to the end of its line, and the include
/// references.
fn preprocessor<'t>(text: &'t str, tokens: &'t [Token]) -> Vec<&'t str> {
    let word = |token: &Token| &text[token.start as usize..token.end as usize];
    let mut out = Vec::new();
    let mut line_of_directive = false;
    let mut end = 0;
    for token in tokens {
        if line_of_directive && text[end..token.start as usize].contains('\n') {
            line_of_directive = false;
        }
        end = token.end as usize;
        line_of_directive |= matches!(
            token.kind,
            Kind::PreprocScopedDefine
                | Kind::PreprocGlobalDefine
                | Kind::PreprocUndefine
                | Kind::PreprocIf
                | Kind::PreprocElseif
                | Kind::PreprocElse
                | Kind::PreprocEndif
        );
        if token.kind != Kind::Comment
            && (line_of_directive || token.kind == Kind::IncludeReference)
        {
            out.push(word(token));
        }
    }
    out
}
