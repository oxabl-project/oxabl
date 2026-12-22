//! The white space before a period, a comma and a block colon, which the
//! formatter removes where the compiler reads the joined text as it read the
//! spaced one. `docs/design/style-guide.md` records the compiler facts.

use std::ops::Range;

use oxabl_ast::{AstPools, Statement, StatementKind};
use oxabl_lexer::{Kind, Token};

use crate::tree::block_children;

/// The byte offset of the `:` that ends the header of a block or a label: the
/// first `:` that white space follows, before the first statement of the body.
pub(crate) fn header_colon(
    pools: &AstPools,
    stmt: &Statement,
    source: &str,
    toks: &[Token],
) -> Option<usize> {
    let from = toks.partition_point(|t| t.start < stmt.span.start);
    let end = match &stmt.kind {
        // The parser skips an `ENUM` block and leaves an empty statement.
        StatementKind::Empty => (toks.get(from)?.kind == Kind::KwEnum).then_some(stmt.span.end)?,
        kind => block_children(pools, kind)?
            .first()
            .map_or(stmt.span.end, |s| s.span.start),
    };
    toks[from..]
        .iter()
        .take_while(|t| t.start < end)
        .find(|t| t.kind == Kind::Colon && ends_before_space(source, t))
        .map(|t| t.start as usize)
}

/// True when white space or the end of the text follows the token. Such a
/// period or colon ends a statement or a header, and no other one does.
fn ends_before_space(source: &str, t: &Token) -> bool {
    source
        .as_bytes()
        .get(t.end as usize)
        .is_none_or(u8::is_ascii_whitespace)
}

/// The white space to remove, as byte ranges of `source` in source order, each
/// inside one line. `colons` holds the sorted offsets of the header colons.
pub(crate) fn joins(source: &str, toks: &[Token], colons: &[usize]) -> Vec<Range<usize>> {
    let mut out = Vec::new();
    // In `&SCOPED-DEFINE` and `&GLOBAL-DEFINE`, up to its `PreprocEnd`.
    let mut in_define = false;
    // The end of the line of a `&MESSAGE` or `&UNDEFINE`.
    let mut directive_end = 0;
    // In a statement that hands its text to the operating system as written.
    let mut in_command = false;
    let mut previous: Option<&Token> = None;
    for t in toks {
        let start = t.start as usize;
        match t.kind {
            Kind::Eof => break,
            Kind::PreprocScopedDefine | Kind::PreprocGlobalDefine => in_define = true,
            Kind::PreprocEnd => in_define = false,
            Kind::PreprocMessage | Kind::PreprocUndefine => {
                directive_end = logical_line_end(source, start);
            }
            Kind::OsCommand | Kind::Dos | Kind::Unix | Kind::Through | Kind::Thru => {
                in_command = true;
            }
            _ => {}
        }
        let wanted = match t.kind {
            Kind::Period => ends_before_space(source, t),
            Kind::Comma => !in_command,
            Kind::Colon => colons.binary_search(&start).is_ok(),
            _ => false,
        };
        if wanted
            && !in_define
            && start >= directive_end
            && let Some(p) = previous
            && let Some(gap) = gap(source, p, t)
        {
            out.push(gap);
        }
        if t.kind == Kind::Period && ends_before_space(source, t) {
            in_command = false;
        }
        previous = Some(t);
    }
    out
}

/// The white space between `previous` and `next`, when both are on one line and
/// the compiler reads them the same way with nothing between them.
fn gap(source: &str, previous: &Token, next: &Token) -> Option<Range<usize>> {
    let range = previous.end as usize..next.start as usize;
    let space = source.as_bytes().get(range.clone())?;
    if space.is_empty() || !space.iter().all(|b| matches!(b, b' ' | b'\t' | b'\r')) {
        return None;
    }
    // The span of a token that follows a `~` starts at the `~`.
    if !next.slice(source).starts_with(['.', ',', ':']) {
        return None;
    }
    let text = previous.slice(source);
    // A preprocessor value or an include argument can end in a period, and `..`
    // does not compile. A directive keyword is left as it is.
    let is_reference = text.starts_with('{') && previous.kind != Kind::IncludeReference;
    if next.kind == Kind::Period && (text.ends_with('.') || text.starts_with('&') || is_reference) {
        return None;
    }
    Some(range)
}

/// The offset of the first line feed after `from` that `~` does not continue.
fn logical_line_end(source: &str, from: usize) -> usize {
    let mut at = from;
    while let Some(found) = source[at..].find('\n') {
        let line_feed = at + found;
        if !source[..line_feed].trim_end_matches('\r').ends_with('~') {
            return line_feed;
        }
        at = line_feed + 1;
    }
    source.len()
}
