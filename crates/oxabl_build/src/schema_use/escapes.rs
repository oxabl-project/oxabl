//! The spellings that the compiler reads as other bytes
//! (`docs/design/build-tool/compile-key.md`, "Digraphs and escapes").

use std::borrow::Cow;

pub(super) fn is_escape(byte: u8) -> bool {
    matches!(byte, b'~' | b'\\')
}

/// `text` with `{`, `}` and `~` in place of `;(`, `;)` and `;?`.
pub(super) fn without_digraphs(text: &[u8]) -> Cow<'_, [u8]> {
    let spelled = |pair: &[u8]| match pair {
        b";(" => Some(b'{'),
        b";)" => Some(b'}'),
        b";?" => Some(b'~'),
        _ => None,
    };
    if !text.windows(2).any(|pair| spelled(pair).is_some()) {
        return Cow::Borrowed(text);
    }
    let mut out = Vec::with_capacity(text.len());
    let mut at = 0;
    while at < text.len() {
        match text.get(at..at + 2).and_then(spelled) {
            Some(byte) => {
                out.push(byte);
                at += 2;
            }
            None => {
                out.push(text[at]);
                at += 1;
            }
        }
    }
    Cow::Owned(out)
}

/// Whether an octal escape of `text` gives a byte that can be a part of a name,
/// of a reference or of another escape, or can get one with the text of a
/// reference. An escape that a value holds as `~~143` counts.
pub(super) fn spells_a_byte(text: &[u8]) -> bool {
    text.iter().enumerate().any(|(at, &byte)| {
        if !is_escape(byte) {
            return false;
        }
        let digits: Vec<u8> = text[at + 1..]
            .iter()
            .take(3)
            .take_while(|digit| matches!(digit, b'0'..=b'7'))
            .map(|digit| digit - b'0')
            .collect();
        match digits[..] {
            [] => false,
            [high, middle, low] => {
                let value = high
                    .wrapping_mul(64)
                    .wrapping_add(middle * 8)
                    .wrapping_add(low);
                super::is_name_byte(value) || matches!(value, b'{' | b'}' | b'~' | b'\\' | b';')
            }
            _ => text.get(at + 1 + digits.len()) == Some(&b'{'),
        }
    })
}

/// Where a value that `text` gives can end in an escape or in a part of an
/// octal escape. For each place, the name right before it, which then joins
/// what follows the reference, or `None` when that name comes from a reference.
pub(super) fn value_ends(text: &[u8]) -> impl Iterator<Item = Option<&[u8]>> {
    let is_break = |byte: &u8| matches!(byte, b'\r' | b'\n');
    let ends = |rest: &[u8]| {
        rest.first().is_none_or(|byte| {
            byte.is_ascii_whitespace() || matches!(byte, b'"' | b'\'' | b'{' | b'}' | b'/')
        })
    };
    text.iter().enumerate().filter_map(move |(at, &byte)| {
        if !is_escape(byte) {
            return None;
        }
        let rest = &text[at + 1..];
        let digits = rest
            .iter()
            .take_while(|digit| matches!(digit, b'0'..=b'7'))
            .count();
        let continued = rest
            .strip_prefix(b"\r\n")
            .or_else(|| rest.strip_prefix(b"\n"))
            .or_else(|| rest.strip_prefix(b"\r"));
        let open = rest.is_empty()
            || rest.first().copied().is_some_and(is_escape) && ends(&rest[1..])
            || matches!(digits, 1 | 2) && ends(&rest[digits..])
            || continued.is_some_and(|line| line.first().is_none_or(is_break));
        open.then(|| name_before(&text[..at]))
    })
}

/// The name before the escape that follows `text`. A comment between the two
/// is not part of the value, so the name stands before it.
fn name_before(mut text: &[u8]) -> Option<&[u8]> {
    let is_gap = |byte: &&u8| is_escape(**byte) || matches!(byte, b'\r' | b'\n');
    loop {
        text = &text[..text.len() - text.iter().rev().take_while(is_gap).count()];
        if !text.ends_with(b"*/") {
            break;
        }
        text = &text[..comment_start(text)?];
    }
    let name = |byte: &&u8| super::is_name_byte(**byte);
    let start = text.len() - text.iter().rev().take_while(name).count();
    let from_a_reference = start == text.len() && text.last() == Some(&b'}');
    (!from_a_reference).then(|| &text[start..])
}

/// Where the comment starts that `text` ends with, or `None` when none does.
fn comment_start(text: &[u8]) -> Option<usize> {
    let mut depth = 0usize;
    let mut end = text.len();
    while end >= 2 {
        match &text[end - 2..end] {
            b"*/" => depth += 1,
            b"/*" => depth -= 1,
            _ => {
                end -= 1;
                continue;
            }
        }
        end -= 2;
        if depth == 0 {
            return Some(end);
        }
    }
    None
}

/// `text` without its escape bytes and the line breaks behind them.
pub(super) fn joined(text: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(text.len());
    let mut bytes = text.iter().copied().peekable();
    while let Some(byte) = bytes.next() {
        if is_escape(byte) {
            bytes.next_if_eq(&b'\r');
            bytes.next_if_eq(&b'\n');
            continue;
        }
        out.push(byte);
    }
    out
}

/// `text` with a space in place of `~t`, `~n` and `~r`.
pub(super) fn spaced(text: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(text.len());
    let mut bytes = text.iter().copied().peekable();
    while let Some(byte) = bytes.next() {
        if is_escape(byte)
            && bytes
                .next_if(|next| matches!(next, b't' | b'n' | b'r'))
                .is_some()
        {
            out.push(b' ');
            continue;
        }
        out.push(byte);
    }
    out
}
