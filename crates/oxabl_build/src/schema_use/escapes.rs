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

/// Whether a value that `text` gives can end in an escape or in a part of an
/// octal escape: two escapes, a continuation before an empty line or the end of
/// the file, an escape at the end of the file, or one or two octal digits.
pub(super) fn can_end_a_value(text: &[u8]) -> bool {
    let is_break = |byte: &u8| matches!(byte, b'\r' | b'\n');
    text.iter().enumerate().any(|(at, &byte)| {
        if !is_escape(byte) {
            return false;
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
        rest.is_empty()
            || rest.first().copied().is_some_and(is_escape)
            || matches!(digits, 1 | 2)
            || continued.is_some_and(|line| line.first().is_none_or(is_break))
    })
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
