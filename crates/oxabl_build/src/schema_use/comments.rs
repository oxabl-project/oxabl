//! The comments of a source file that no compile can read.
//!
//! The compiler can be in another state at a `/*` or `//` than this file alone
//! shows: a preprocessor value and an include can open a string or a comment.
//! So a comment is left out only when its text is not compiled in any of these
//! states, and no state is tracked for the whole file.
//! `docs/design/build-tool/compile-key.md`, "Comments", has the cases that
//! OpenEdge 12.8.9 showed.

use std::borrow::Cow;

/// `text` with a space in place of each comment that no compile reads.
pub(super) fn without_comments(text: &[u8]) -> Cow<'_, [u8]> {
    if spells_a_brace(text) {
        return Cow::Borrowed(text);
    }
    let mut kept = Vec::new();
    let mut copied = 0;
    let mut walk = Walk::default();
    let mut at = 0;
    while at < text.len() {
        if let Some(end) = walk.left_out(text, at) {
            kept.extend_from_slice(&text[copied..at]);
            kept.push(b' ');
            copied = end;
            at = end;
        } else {
            at += walk.read(text, at);
        }
    }
    if copied == 0 {
        return Cow::Borrowed(text);
    }
    kept.extend_from_slice(&text[copied..]);
    Cow::Owned(kept)
}

#[derive(Default)]
struct Walk {
    /// At least the number of open `{` references of the compiler. Inside a
    /// reference, a comment marker is argument text.
    braces: usize,
    /// The line holds a reference or a `//`, so the compiler can be in a `//`
    /// comment that ends before a `/* */` comment of this line does.
    marked_line: bool,
    /// The text is on the line of a `&SCOPED-DEFINE` or `&GLOBAL-DEFINE`,
    /// whose value keeps a `//` comment. The line goes on while a comment of
    /// it is open.
    define: bool,
    define_comments: usize,
    /// The end of the last comment that was left out.
    left_out_end: usize,
    /// No comment that starts before this offset is left out, so that each
    /// byte is read at most twice.
    kept_until: usize,
}

impl Walk {
    /// The end of the comment that starts at `at` when it is left out.
    fn left_out(&mut self, text: &[u8], at: usize) -> Option<usize> {
        if !matches!(&text[at..], [b'/', b'*' | b'/', ..]) || !self.may_leave_out(text, at) {
            return None;
        }
        match comment_end(text, at, self) {
            Ok(end) if at > 0 || fails_unopened(&text[..end]) => {
                self.left_out_end = end;
                Some(end)
            }
            Ok(_) => None,
            Err(stop) => {
                self.kept_until = stop;
                None
            }
        }
    }

    /// Reads what stays at `at` and gives its length.
    fn read(&mut self, text: &[u8], at: usize) -> usize {
        match (text[at], text.get(at + 1).copied()) {
            (b'\n' | b'\r', _) => self.end_line(),
            (marker @ (b'~' | b'\\'), _) => return self.escape(marker, text, at),
            // `;?` is `~`.
            (b';', Some(b'?')) => return 1 + self.escape(b'~', text, at + 1),
            // `;(` is `{`; `;)` is `}`, which may stay uncounted.
            (b';', Some(b'(')) | (b'{', _) => {
                self.braces += 1;
                self.marked_line = true;
            }
            (b'}', _) => {
                // The trail byte of a double-byte character can be `}`.
                if at == 0 || text[at - 1].is_ascii() {
                    self.braces = self.braces.saturating_sub(1);
                }
                self.marked_line = true;
            }
            (b'&', Some(b's' | b'S' | b'g' | b'G')) => {
                self.define = true;
                self.marked_line = true;
            }
            (b'*', Some(b'/')) if self.define => {
                self.define_comments = self.define_comments.saturating_sub(1);
                return 2;
            }
            (b'/', Some(b'/')) => self.marked_line = true,
            (b'/', Some(b'*')) if self.define => {
                self.define_comments += 1;
                return 2;
            }
            _ => {}
        }
        1
    }

    fn end_line(&mut self) {
        self.marked_line = false;
        self.define &= self.define_comments > 0;
    }

    /// Reads the escape `marker` at `at` and gives its length. An escaped `}`
    /// never closes a reference; an escaped `{` opens one inside a reference.
    fn escape(&mut self, marker: u8, text: &[u8], at: usize) -> usize {
        match (marker, text.get(at + 1), text.get(at + 2)) {
            // A line continuation: the line goes on.
            (_, Some(b'\r'), Some(b'\n')) => 3,
            (_, Some(b'\r' | b'\n'), _) => 2,
            (b'~', Some(b'~' | b'}'), _) | (b'\\', Some(b'\\' | b'}'), _) => 2,
            // Only `~`: `\` is no escape on Windows.
            (b'~', Some(b'{'), _) if self.braces == 0 && (at == 0 || text[at - 1].is_ascii()) => 2,
            (_, Some(b'/' | b'0'..=b'9'), _) => {
                self.marked_line = true;
                1
            }
            _ => 1,
        }
    }

    /// Whether the compiler reads a comment at `at` when it is in code there.
    /// `/` is a part of a name, so after a name it opens nothing.
    fn may_leave_out(&self, text: &[u8], at: usize) -> bool {
        self.braces == 0
            && at >= self.kept_until
            && (at == self.left_out_end || opens_after(&text[..at]))
    }
}

/// Whether a `/*` or `//` after `before` opens a comment.
fn opens_after(before: &[u8]) -> bool {
    match before {
        [rest @ .., b'[' | b']'] => rest.last().is_none_or(u8::is_ascii),
        [.., last] => matches!(
            last,
            b' ' | b'\t' | b'\n' | b'\r' | b'(' | b')' | b',' | b'=' | b'<' | b'>' | b'"' | b'\''
        ),
        [] => true,
    }
}

/// Whether the text of a comment at the start of a file fails to compile when
/// its `/*` opens nothing. An include that is placed directly after a name
/// makes its first `/*` or `//` a part of that name. The words after it are
/// then code, and only the `*/` of a block comment is sure to stop the compile,
/// when no directive and no `//` comment in it can take that `*/`.
fn fails_unopened(comment: &[u8]) -> bool {
    comment.starts_with(b"/*")
        && !comment
            .windows(2)
            .any(|pair| pair[0] == b'&' && pair[1].is_ascii_alphabetic())
        && !comment
            .windows(3)
            .any(|bytes| bytes[0] != b':' && bytes[1..] == *b"//")
}

/// Whether an escape spells `{` as `173`, so that not every reference is visible.
fn spells_a_brace(text: &[u8]) -> bool {
    text.windows(3).enumerate().any(|(at, digits)| {
        let before = &text[..at];
        digits == b"173"
            && [&b"~"[..], b"\\", b";?"]
                .iter()
                .any(|&escape| before.ends_with(escape))
    })
}

/// The end of the comment that starts at `open` when it is safe to leave out,
/// else the offset of what keeps it.
///
/// A quote can end a string that holds the comment, `{` or `;(` can put a value
/// into that string, and an escape or `;*` can move the end of the comment.
fn comment_end(text: &[u8], open: usize, walk: &Walk) -> Result<usize, usize> {
    let block = text[open + 1] == b'*';
    if walk.define || (block && walk.marked_line) {
        return Err(open + 2);
    }
    let mut depth = 1_usize;
    let mut at = open + 2;
    while at < text.len() {
        let next = text.get(at + 1).copied();
        match text[at] {
            b'"' | b'\'' | b'{' | b'~' | b'\\' => return Err(at),
            b';' if matches!(next, Some(b'(' | b'?' | b'*')) => return Err(at),
            b'\n' | b'\r' if !block => return Ok(at),
            // A `//` comment can be inside a `/* */` comment of the compiler,
            // which a `*/` would end and a `/*` would make deeper.
            b'*' if next == Some(b'/') => {
                if !block {
                    return Err(at);
                }
                depth -= 1;
                at += 2;
                if depth == 0 {
                    return Ok(at);
                }
                continue;
            }
            b'/' if next == Some(b'*') => {
                if !block {
                    return Err(at);
                }
                depth += 1;
                at += 2;
                continue;
            }
            _ => {}
        }
        at += 1;
    }
    if block { Err(at) } else { Ok(at) }
}
