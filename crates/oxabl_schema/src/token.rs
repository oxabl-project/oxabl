//! The `.df` tokenizer, shared by the model parser and the syntax tree.
//!
//! `Tokenizer<false>` is the fast path that [`crate::parse_df`] runs: it drops
//! whitespace, comments and the byte order mark. `Tokenizer<true>` also emits
//! those as trivia tokens, so that the tokens cover the text with no gap and
//! [`crate::DfTree`] can print it back. Both give the same tokens for the same
//! non-trivia text, with the same `line_start` flags.

use std::borrow::Cow;

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan};

use crate::diagnostics::SCHEMA0001;

/// What a token of a `.df` text is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TreeTokenKind {
    /// A run of characters outside quotes that no delimiter ends.
    Word,
    /// A `"…"` string, quotes included. A doubled quote inside is one quote.
    QuotedString,
    /// `@name`.
    Annotation,
    LParen,
    RParen,
    Equals,
    Comma,
    Dot,
    /// A run of spaces, tabs and carriage returns.
    Whitespace,
    /// One line feed.
    Newline,
    /// `#` to the end of the line, the line feed excluded.
    LineComment,
    /// `/* … */`, or from `/*` to the end of the text when it has no end.
    BlockComment,
    /// The UTF-8 byte order mark at the start of the text.
    Bom,
    /// A byte that starts no token. The model drops it.
    Error,
}

impl TreeTokenKind {
    /// Whether the model parser never sees tokens of this kind.
    #[must_use]
    pub fn is_trivia(self) -> bool {
        matches!(
            self,
            TreeTokenKind::Whitespace
                | TreeTokenKind::Newline
                | TreeTokenKind::LineComment
                | TreeTokenKind::BlockComment
                | TreeTokenKind::Bom
                | TreeTokenKind::Error
        )
    }
}

pub(crate) type TokKind = TreeTokenKind;

#[derive(Debug)]
pub(crate) struct Token {
    pub kind: TokKind,
    pub start: u32,
    pub end: u32,
    /// `true` iff this is the first non-whitespace/comment token on its
    /// physical line. Used to detect directive boundaries — a top-level
    /// keyword at `line_start` terminates the previous directive's option
    /// list. Trivia tokens have `false`.
    pub line_start: bool,
}

const _: () = assert!(std::mem::size_of::<Token>() == 12);

pub(crate) struct Tokenizer<'a, const TRIVIA: bool> {
    bytes: &'a [u8],
    pos: usize,
    at_line_start: bool,
    tokens: Vec<Token>,
    diagnostics: Vec<Diagnostic>,
    file_id: FileId,
}

impl<'a, const TRIVIA: bool> Tokenizer<'a, TRIVIA> {
    pub(crate) fn run(source: &'a str, file_id: FileId) -> (Vec<Token>, Vec<Diagnostic>) {
        let mut t: Tokenizer<'_, TRIVIA> = Tokenizer {
            bytes: source.as_bytes(),
            pos: 0,
            at_line_start: true,
            tokens: Vec::with_capacity(source.len() / if TRIVIA { 3 } else { 6 }),
            diagnostics: Vec::new(),
            file_id,
        };
        t.skip_bom();
        t.run_loop();
        (t.tokens, t.diagnostics)
    }

    fn skip_bom(&mut self) {
        if self.bytes.starts_with(&[0xEF, 0xBB, 0xBF]) {
            self.pos = 3;
            if TRIVIA {
                self.push_trivia(TokKind::Bom, 0);
            }
        }
    }

    fn run_loop(&mut self) {
        while self.pos < self.bytes.len() {
            let before = self.pos;
            let b = self.bytes[self.pos];
            match b {
                b' ' | b'\t' | b'\r' => self.skip_whitespace(),
                b'\n' => {
                    let start = self.pos;
                    self.pos += 1;
                    self.at_line_start = true;
                    if TRIVIA {
                        self.push_trivia(TokKind::Newline, start);
                    }
                }
                b'#' => {
                    // Line comment: skip to end of line (common in hand-edited .df).
                    let start = self.pos;
                    self.skip_while(|b| b != b'\n');
                    if TRIVIA {
                        self.push_trivia(TokKind::LineComment, start);
                    }
                }
                b'/' if self.peek(1) == Some(b'*') => {
                    self.skip_block_comment();
                }
                b'(' => self.push_punct(TokKind::LParen, 1),
                b')' => self.push_punct(TokKind::RParen, 1),
                b'=' => self.push_punct(TokKind::Equals, 1),
                b',' => self.push_punct(TokKind::Comma, 1),
                b'.' => self.push_punct(TokKind::Dot, 1),
                b'"' => self.read_quoted_string(),
                b'@' => self.read_annotation(),
                _ => self.read_word(),
            }
            // Every arm takes at least one byte, so the loop ends within one
            // round for each byte of the text.
            assert!(
                self.pos > before,
                "the tokenizer made no progress at byte {before}"
            );
        }
    }

    /// Move past the bytes from the current position on that satisfy `keep`.
    fn skip_while(&mut self, keep: impl Fn(u8) -> bool) {
        let run = self.bytes[self.pos..]
            .iter()
            .take_while(|&&b| keep(b))
            .count();
        self.pos += run;
    }

    fn peek(&self, offset: usize) -> Option<u8> {
        self.bytes.get(self.pos + offset).copied()
    }

    /// A trivia token from `start` to the current position.
    fn push_trivia(&mut self, kind: TokKind, start: usize) {
        self.tokens.push(Token {
            kind,
            start: to_u32(start),
            end: to_u32(self.pos),
            line_start: false,
        });
    }

    fn skip_whitespace(&mut self) {
        if !TRIVIA {
            self.pos += 1;
            return;
        }
        let start = self.pos;
        self.skip_while(|b| matches!(b, b' ' | b'\t' | b'\r'));
        self.push_trivia(TokKind::Whitespace, start);
    }

    fn push_punct(&mut self, kind: TokKind, len: usize) {
        let start = self.pos as u32;
        self.pos += len;
        let end = self.pos as u32;
        let line_start = self.at_line_start;
        self.at_line_start = false;
        self.tokens.push(Token {
            kind,
            start,
            end,
            line_start,
        });
    }

    fn skip_block_comment(&mut self) {
        let start = self.pos;
        let body = start + 2; // after `/*`
        let rest = &self.bytes[body..];
        let end = rest.windows(2).position(|pair| pair == b"*/");
        let inside = &rest[..end.unwrap_or(rest.len())];
        if inside.contains(&b'\n') {
            self.at_line_start = true;
        }
        if let Some(end) = end {
            self.pos = body + end + 2;
            if TRIVIA {
                self.push_trivia(TokKind::BlockComment, start);
            }
            return;
        }
        // Unterminated — consume to EOF and flag.
        self.pos = self.bytes.len();
        if TRIVIA {
            self.push_trivia(TokKind::BlockComment, start);
        }
        self.diagnostics.push(Diagnostic::error(
            SCHEMA0001,
            "unterminated `/* ... */` comment".to_string(),
            self.span(start, self.pos),
        ));
    }

    fn read_quoted_string(&mut self) {
        let start = self.pos;
        let line_start = self.at_line_start;
        self.at_line_start = false;
        self.pos += 1; // consume opening "
        if !self.skip_string_body() {
            self.diagnostics.push(Diagnostic::error(
                SCHEMA0001,
                "unterminated quoted string".to_string(),
                self.span(start, self.pos),
            ));
        }
        let end = self.pos as u32;
        self.tokens.push(Token {
            kind: TokKind::QuotedString,
            start: start as u32,
            end,
            line_start,
        });
    }

    /// Move past the rest of a quoted string, closing quote included, and say
    /// whether it had one. `""` is an embedded quote.
    ///
    /// `.df` quoted strings may span multiple source lines (see Riverside
    /// `DumpFileGrammar.g4` — `QUOTED_STRING`'s `~'"'` matches any non-quote
    /// char, newlines included). `at_line_start` is set when one does, so
    /// tokens following the close-quote stay correctly classified.
    fn skip_string_body(&mut self) -> bool {
        // A round passes at least one byte, so a round for each byte of the
        // text always reaches an end.
        for _ in 0..=self.bytes.len() {
            let rest = &self.bytes[self.pos..];
            let quote = rest.iter().position(|&b| b == b'"');
            if rest[..quote.unwrap_or(rest.len())].contains(&b'\n') {
                self.at_line_start = true;
            }
            let Some(quote) = quote else {
                self.pos = self.bytes.len();
                return false;
            };
            let at = self.pos + quote;
            if self.bytes.get(at + 1) == Some(&b'"') {
                self.pos = at + 2;
            } else {
                self.pos = at + 1;
                return true;
            }
        }
        unreachable!("every round of a string scan passes a byte")
    }

    fn read_annotation(&mut self) {
        let start = self.pos;
        self.pos += 1; // @
        self.skip_while(|b| b.is_ascii_alphanumeric() || b == b'.' || b == b'_');
        let end = self.pos as u32;
        let line_start = self.at_line_start;
        self.at_line_start = false;
        self.tokens.push(Token {
            kind: TokKind::Annotation,
            start: start as u32,
            end,
            line_start,
        });
    }

    fn read_word(&mut self) {
        let start = self.pos;
        // UNQUOTED_STRING excludes: space tab newline " ' ( ) = , . #
        // `.` is excluded so `.` is always a standalone terminator token.
        self.skip_while(|b| {
            !matches!(
                b,
                b' ' | b'\t'
                    | b'\r'
                    | b'\n'
                    | b'"'
                    | b'\''
                    | b'('
                    | b')'
                    | b'='
                    | b','
                    | b'.'
                    | b'#'
            )
        });
        let end = self.pos as u32;
        if end == start as u32 {
            // Defensive: a char we don't know how to tokenize. Skip it with
            // a diagnostic rather than looping forever.
            self.diagnostics.push(Diagnostic::error(
                SCHEMA0001,
                format!("unexpected byte 0x{:02x}", self.bytes[start]),
                self.span(start, start + 1),
            ));
            self.pos = start + 1;
            if TRIVIA {
                self.push_trivia(TokKind::Error, start);
            }
            return;
        }
        let line_start = self.at_line_start;
        self.at_line_start = false;
        self.tokens.push(Token {
            kind: TokKind::Word,
            start: start as u32,
            end,
            line_start,
        });
    }

    fn span(&self, start: usize, end: usize) -> FileSpan {
        FileSpan {
            file: self.file_id,
            span: Span {
                start: start as u32,
                end: end as u32,
            },
        }
    }
}

/// A position that the 4 GiB bound of a `.df` text keeps inside `u32`.
pub(crate) fn to_u32(value: usize) -> u32 {
    u32::try_from(value).unwrap_or(u32::MAX)
}

/// The text of a quoted string token, quotes removed and `""` decoded to `"`.
pub(crate) fn quoted_contents(raw: &str) -> Cow<'_, str> {
    let (_, inner) = quoted_inner(raw);
    if !inner.contains("\"\"") {
        return Cow::Borrowed(inner);
    }
    Cow::Owned(inner.replace("\"\"", "\""))
}

/// The part of a quoted string token between its quotes, with its byte offset
/// in the token. A token that is not a quoted string (a lone `"` at the end of
/// the text) is its own contents, at offset 0.
pub(crate) fn quoted_inner(raw: &str) -> (usize, &str) {
    if raw.len() < 2 || !raw.starts_with('"') {
        return (0, raw);
    }
    let end = if raw.ends_with('"') {
        raw.len() - 1
    } else {
        raw.len()
    };
    (1, &raw[1..end])
}
