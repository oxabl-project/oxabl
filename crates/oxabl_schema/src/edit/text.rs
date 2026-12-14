//! The places of a text that an edit changes: where a line ends, which bytes
//! a removal takes with it, and how a text that the printer wrote takes the
//! line end of the file it goes into.

use oxabl_ast::Span;

use crate::tree::{DfTree, TreeTokenKind};

/// `text` in quotes, each `"` doubled.
pub(super) fn quote(text: &str) -> String {
    let mut out = String::with_capacity(text.len() + 2);
    out.push('"');
    for ch in text.chars() {
        if ch == '"' {
            out.push('"');
        }
        out.push(ch);
    }
    out.push('"');
    out
}

/// The line end of the first line of `text`: `\r\n` when the first line feed
/// has a carriage return before it, else `\n`.
pub(super) fn file_line_end(text: &str) -> &'static str {
    match text.find('\n') {
        Some(at) if at > 0 && text.as_bytes()[at - 1] == b'\r' => "\r\n",
        _ => "\n",
    }
}

/// `text` with each line feed outside a quoted string written as `line_end`.
/// A line break inside a quoted string is a value and stays as it is.
pub(super) fn with_line_end(text: &str, line_end: &str) -> String {
    if line_end == "\n" {
        return text.to_string();
    }
    let mut out = String::with_capacity(text.len() + text.len() / 16);
    let mut quoted = false;
    let mut previous = '\0';
    for ch in text.chars() {
        match ch {
            '"' => quoted = !quoted,
            '\n' if !quoted && previous != '\r' => out.push('\r'),
            _ => {}
        }
        out.push(ch);
        previous = ch;
    }
    out
}

/// The offset where an insertion goes so that its text is a new line after the
/// token `last`: the end of the line of that token, trailing white space and a
/// line comment included, before the carriage return of a `\r\n`.
pub(super) fn end_of_line_after(tree: &DfTree, last: u32) -> u32 {
    let tokens = tree.tokens();
    let mut next = last as usize + 1;
    let mut end = tokens[last as usize].span.end;
    while let Some(token) = tokens.get(next) {
        if !matches!(
            token.kind,
            TreeTokenKind::Whitespace | TreeTokenKind::LineComment
        ) {
            break;
        }
        end = token.span.end;
        next += 1;
    }
    let before_line_feed = tokens
        .get(next)
        .is_some_and(|token| token.kind == TreeTokenKind::Newline);
    if before_line_feed && tree.text().as_bytes()[end as usize - 1] == b'\r' {
        end -= 1;
    }
    end
}

/// The bytes that removing the tokens `first..=last` takes away. When they are
/// alone on their lines, whole lines go. When a comment follows them, the
/// comment stays. Else the tokens and the white space around them go.
pub(super) fn removal(tree: &DfTree, first: u32, last: u32) -> Span {
    let tokens = tree.tokens();
    let (first, last) = (first as usize, last as usize);
    let mut lead = first;
    while lead > 0 && tokens[lead - 1].kind == TreeTokenKind::Whitespace {
        lead -= 1;
    }
    let at_line_start = lead == 0
        || matches!(
            tokens[lead - 1].kind,
            TreeTokenKind::Newline | TreeTokenKind::Bom
        );
    let mut trail = last + 1;
    while trail < tokens.len() && tokens[trail].kind == TreeTokenKind::Whitespace {
        trail += 1;
    }
    let at_line_end = trail == tokens.len() || tokens[trail].kind == TreeTokenKind::Newline;
    let end_of_text = to_offset(tree.text().len());
    if at_line_start && at_line_end {
        let end = tokens
            .get(trail)
            .map_or(end_of_text, |token| token.span.end);
        return Span {
            start: tokens[lead].span.start,
            end,
        };
    }
    let start = if at_line_end {
        tokens[lead].span.start
    } else {
        tokens[first].span.start
    };
    Span {
        start,
        end: tokens[trail - 1].span.end,
    }
}

/// The bytes that removing a directive takes away: its lines, a comment that
/// ends its last line, and the blank lines after it. A comment line stays.
pub(super) fn directive_removal(tree: &DfTree, first: u32, last: u32) -> Span {
    let tokens = tree.tokens();
    let (first, last) = (first as usize, last as usize);
    let mut lead = first;
    while lead > 0 && tokens[lead - 1].kind == TreeTokenKind::Whitespace {
        lead -= 1;
    }
    let at_line_start = lead == 0
        || matches!(
            tokens[lead - 1].kind,
            TreeTokenKind::Newline | TreeTokenKind::Bom
        );
    let start = tokens[if at_line_start { lead } else { first }].span.start;
    let mut next = last + 1;
    while next < tokens.len()
        && matches!(
            tokens[next].kind,
            TreeTokenKind::Whitespace | TreeTokenKind::LineComment
        )
    {
        next += 1;
    }
    if next >= tokens.len() {
        return Span {
            start,
            end: to_offset(tree.text().len()),
        };
    }
    if tokens[next].kind != TreeTokenKind::Newline {
        return Span {
            start,
            end: tokens[next - 1].span.end,
        };
    }
    next = skip_blank_lines(tree, next + 1);
    let end = tokens
        .get(next)
        .map_or(to_offset(tree.text().len()), |token| token.span.start);
    Span {
        start,
        end: end.max(start),
    }
}

/// The index of the first token after the blank lines that start at `from`.
fn skip_blank_lines(tree: &DfTree, from: usize) -> usize {
    let tokens = tree.tokens();
    let mut next = from;
    loop {
        let mut line = next;
        while line < tokens.len() && tokens[line].kind == TreeTokenKind::Whitespace {
            line += 1;
        }
        if line == tokens.len() {
            return line;
        }
        if tokens[line].kind != TreeTokenKind::Newline {
            return next;
        }
        next = line + 1;
    }
}

fn to_offset(len: usize) -> u32 {
    u32::try_from(len).unwrap_or(u32::MAX)
}
