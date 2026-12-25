//! What a preprocessor reference of a file can join
//! (`docs/design/build-tool/compile-key.md`, "Names that the preprocessor
//! joins").

use super::escapes::is_escape;

/// The names that the compiler defines.
const BUILT_IN: [&[u8]; 8] = [
    b"batch-mode",
    b"file-name",
    b"line-number",
    b"opsys",
    b"process-architecture",
    b"proversion",
    b"sequence",
    b"window-system",
];

/// Whether `text` references a name that the compiler defines, or `{0}`, the
/// name of the file.
pub(super) fn names_a_built_in(text: &[u8]) -> bool {
    fn name(text: &[u8]) -> &[u8] {
        let length = text
            .iter()
            .take_while(|&&byte| super::is_name_byte(byte))
            .count();
        &text[..length]
    }
    text.iter().enumerate().any(|(at, &byte)| {
        if byte != b'{' {
            return false;
        }
        let inner = text[at + 1..].trim_ascii_start();
        match inner.strip_prefix(b"&") {
            Some(named) => {
                let named = name(named.trim_ascii_start());
                BUILT_IN
                    .iter()
                    .any(|built_in| named.eq_ignore_ascii_case(built_in))
            }
            None => name(inner) == b"0",
        }
    })
}

/// Whether an escape, also with line breaks, stands between the name part at
/// `start..end` and a reference. The escape can take the first byte of the
/// part, or join it with the value.
pub(super) fn is_behind_an_escape(text: &[u8], start: usize, end: usize) -> bool {
    let is_gap = |byte: &&u8| is_escape(**byte) || matches!(byte, b'\r' | b'\n');
    let before = text[..start].iter().rev().take_while(is_gap).count();
    let after = text[end..].iter().take_while(is_gap).count();
    let escaped = |gap: &[u8]| gap.iter().copied().any(is_escape);
    let behind_one =
        escaped(&text[start - before..start]) && text[..start - before].last() == Some(&b'}');
    let before_one = escaped(&text[end..end + after]) && text.get(end + after) == Some(&b'{');
    behind_one || before_one
}
