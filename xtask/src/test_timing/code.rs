//! The clock reads of a source text, with its comments and literals left out.

use crate::tigerstyle::allows::{
    attribute_body, block_comment_end, char_end, is_ident, line_end, raw_string_end,
    raw_string_starts, string_end,
};

const RUST_READS: [&str; 3] = ["Instant::now", ".elapsed()", "SystemTime::now"];
const SCRIPT_READS: [&str; 3] = ["performance.now", "Date.now", "process.hrtime"];

fn blank(code: &mut [u8], from: usize, to: usize) {
    let to = to.min(code.len());
    for byte in &mut code[from.min(to)..to] {
        if *byte != b'\n' {
            *byte = b' ';
        }
    }
}

/// `source` with comments, strings and characters blanked.
pub(super) fn rust(source: &str) -> String {
    let bytes = source.as_bytes();
    let mut code = bytes.to_vec();
    let mut at = 0;
    while at < bytes.len() {
        let end = match bytes[at] {
            b'/' if bytes.get(at + 1) == Some(&b'/') => line_end(bytes, at),
            b'/' if bytes.get(at + 1) == Some(&b'*') => block_comment_end(bytes, at),
            b'"' => string_end(bytes, at),
            b'r' if raw_string_starts(bytes, at) => raw_string_end(bytes, at),
            b'\'' => char_end(source, at),
            _ => {
                at += 1;
                continue;
            }
        };
        assert!(end > at);
        // The quote of a lifetime is one byte.
        blank(&mut code, at, end);
        at = end;
    }
    String::from_utf8_lossy(&code).into_owned()
}

fn occurrences(code: &str, words: &[&str]) -> usize {
    words
        .iter()
        .map(|word| {
            code.match_indices(word)
                .filter(|(at, _)| {
                    let first = word.as_bytes()[0];
                    !is_ident(first) || *at == 0 || !is_ident(code.as_bytes()[at - 1])
                })
                .count()
        })
        .sum()
}

pub(super) fn rust_clock_reads(code: &str) -> usize {
    occurrences(code, &RUST_READS)
}

pub(super) fn script_clock_reads(code: &str) -> usize {
    occurrences(code, &SCRIPT_READS)
}

/// The `cfg(test)` items of one file.
#[derive(Default)]
pub(super) struct TestItems {
    /// Clock reads in the items that the file holds.
    pub clock_reads: usize,
    /// The names of the test modules that have a file of their own.
    pub modules: Vec<String>,
}

fn is_test_attribute(body: &str) -> bool {
    let body: String = body.chars().filter(|c| !c.is_whitespace()).collect();
    body.starts_with("cfg(")
        && !body.contains("not(test")
        && body
            .split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
            .any(|word| word == "test")
}

/// Reads `code`, which [`rust`] made.
pub(super) fn test_items(code: &str) -> TestItems {
    let bytes = code.as_bytes();
    let mut items = TestItems::default();
    let mut at = 0;
    while at < bytes.len() {
        let attribute = (bytes[at] == b'#')
            .then(|| attribute_body(bytes, at))
            .flatten();
        let Some((open, close)) = attribute else {
            at += 1;
            continue;
        };
        at = close + 1;
        if !is_test_attribute(&code[open..close]) {
            continue;
        }
        let end = item_end(bytes, at);
        let item = &code[at..end];
        if item.ends_with(';') {
            let mut words = item.trim_end_matches(';').split_whitespace().rev();
            if let (Some(name), Some("mod")) = (words.next(), words.next()) {
                items.modules.push(name.to_owned());
            }
        }
        items.clock_reads += rust_clock_reads(item);
        at = end;
    }
    items
}

/// The index after the item that starts at `from`: after its `;`, or the brace that closes it.
fn item_end(bytes: &[u8], from: usize) -> usize {
    let mut depth = 0_usize;
    for (at, byte) in bytes.iter().enumerate().skip(from) {
        match byte {
            b'{' | b'(' | b'[' => depth += 1,
            b')' | b']' => depth = depth.saturating_sub(1),
            b'}' => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    return at + 1;
                }
            }
            b';' if depth == 0 => return at + 1,
            _ => {}
        }
    }
    bytes.len()
}

/// `source` of TypeScript or JavaScript with comments, strings, regular expressions and the text
/// of template literals blanked. The code inside `${}` stays.
pub(super) fn script(source: &str) -> String {
    let bytes = source.as_bytes();
    let mut code = bytes.to_vec();
    // The brace depth inside each open `${`.
    let mut templates: Vec<usize> = Vec::new();
    let mut at = 0;
    while at < bytes.len() {
        let end = match bytes[at] {
            b'/' if bytes.get(at + 1) == Some(&b'/') => line_end(bytes, at),
            b'/' if bytes.get(at + 1) == Some(&b'*') => block_comment_end(bytes, at),
            b'/' if starts_expression(&code[..at]) => quoted_end(bytes, at, b'/'),
            quote @ (b'"' | b'\'') => quoted_end(bytes, at, quote),
            b'`' => template_end(bytes, at + 1, &mut templates),
            b'{' => {
                if let Some(depth) = templates.last_mut() {
                    *depth += 1;
                }
                at += 1;
                continue;
            }
            b'}' => match templates.last_mut() {
                Some(0) => {
                    templates.pop();
                    template_end(bytes, at + 1, &mut templates)
                }
                Some(depth) => {
                    *depth -= 1;
                    at += 1;
                    continue;
                }
                None => {
                    at += 1;
                    continue;
                }
            },
            _ => {
                at += 1;
                continue;
            }
        };
        assert!(end > at);
        blank(&mut code, at, end);
        at = end;
    }
    String::from_utf8_lossy(&code).into_owned()
}

/// Whether a `/` after `before` starts a regular expression and is no division.
fn starts_expression(before: &[u8]) -> bool {
    let text = before.trim_ascii_end();
    let Some(last) = text.last() else {
        return true;
    };
    b"(,=:[!&|?{};+-*%<>~^".contains(last) || text.ends_with(b"return")
}

/// The index after the closing `quote`, or after the line, which ends a literal too.
fn quoted_end(bytes: &[u8], at: usize, quote: u8) -> usize {
    let mut i = at + 1;
    let mut in_class = false;
    while i < bytes.len() {
        match bytes[i] {
            b'\\' => i += 1,
            b'\n' => return i,
            b'[' if quote == b'/' => in_class = true,
            b']' if quote == b'/' => in_class = false,
            byte if byte == quote && !in_class => return i + 1,
            _ => {}
        }
        i += 1;
    }
    bytes.len()
}

/// The index after the closing backquote, or after the next `${`.
fn template_end(bytes: &[u8], from: usize, templates: &mut Vec<usize>) -> usize {
    let mut i = from;
    while i < bytes.len() {
        match bytes[i] {
            b'\\' => i += 1,
            b'`' => return i + 1,
            b'$' if bytes.get(i + 1) == Some(&b'{') => {
                templates.push(0);
                return i + 2;
            }
            _ => {}
        }
        i += 1;
    }
    bytes.len()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn comments_and_literals_hold_no_clock_read() {
        let rust_source = "// Instant::now\n/* .elapsed() */\nlet a = \"SystemTime::now\";\nlet b = r#\"Instant::now\"#;\nlet c: &'a str; Instant::now();\n";
        assert_eq!(rust_clock_reads(&rust(rust_source)), 1);
        let script_source = "// Date.now()\n/* Date.now() */\nconst a = 'Date.now()', b = \"performance.now()\";\nconst r = /['`]/g;\nconst t = `Date.now() ${ {a: Date.now()}.a } process.hrtime`;\nperformance.now(); x / 2; process.hrtime();\n";
        assert_eq!(script_clock_reads(&script(script_source)), 3);
    }

    #[test]
    fn only_cfg_test_items_count() {
        let source = "fn a() { Instant::now(); }\n#[cfg(test)]\nfn b(x: [u8; 2]) { Instant::now(); }\n#[cfg(not(test))]\nfn c() { Instant::now(); }\n#[cfg(all(unix, test))]\nmod d { fn e() { Instant::now(); } }\n#[cfg(test)]\nmod later;\n";
        let items = test_items(&rust(source));
        assert_eq!(items.clock_reads, 2);
        assert_eq!(items.modules, ["later"]);
    }
}
