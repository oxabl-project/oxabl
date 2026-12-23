//! What the tokens of one file say to a rename that moves a file: the strings,
//! the computed names and the words that the semantic model has no site for.

use std::borrow::Cow;

use oxabl_lexer::{Kind, Token};

use super::holds_word;
use crate::Span;

/// The names that the text of the workspace can write the class by.
pub struct ClassNames<'a> {
    pub qualified: &'a str,
    pub simple: &'a str,
}

impl ClassNames<'_> {
    pub fn packaged(&self) -> bool {
        self.qualified.len() > self.simple.len()
    }

    /// Whether the content of a string can mean the class.
    fn meant_by(&self, content: &str) -> bool {
        let listed = content.split(',').any(|item| {
            let item = item.trim();
            item.eq_ignore_ascii_case(self.simple) || item.eq_ignore_ascii_case(self.qualified)
        });
        let file = [".cls", ".r"]
            .iter()
            .any(|extension| holds_word(content, &format!("{}{extension}", self.simple)));
        let packaged = || {
            let path = self.qualified.replace('.', "/");
            let windows = self.qualified.replace('.', "\\");
            let glued = content.contains('{')
                && content
                    .to_ascii_lowercase()
                    .ends_with(&format!(".{}", self.simple.to_ascii_lowercase()));
            holds_word(content, self.qualified)
                || holds_word(content, &path)
                || holds_word(content, &windows)
                || glued
        };
        listed || file || (self.packaged() && packaged())
    }
}

/// What one file holds that concerns the rename.
#[derive(Debug, Default)]
pub struct ClassText {
    /// The strings that are the class name where a rename changes them: the
    /// last part of each.
    pub edits: Vec<Span>,
    /// Each other string that can mean the class.
    pub strings: Vec<Span>,
    /// The places that write the full name in code, and whether a `USING`
    /// statement writes each.
    pub written: Vec<(Span, bool)>,
    /// The first `USING` whose name a preprocessor reference writes in part,
    /// and that ends in the name of the class.
    pub glued_using: Option<u32>,
}

/// The content of a string literal, without its quotes and its attributes.
fn content_of(literal: &str) -> Option<&str> {
    let quote = literal.chars().next()?;
    let end = literal.rfind(quote)?;
    literal.get(1..end)
}

/// What `text` holds that concerns a rename of the class of `names`.
pub fn class_text(text: &str, names: &ClassNames<'_>) -> ClassText {
    let tokens: Vec<Token> = oxabl_lexer::tokenize(text)
        .into_iter()
        .filter(|token| !matches!(token.kind, Kind::Comment | Kind::Eof))
        .collect();
    let slice = |token: &Token| {
        text.get(token.start as usize..token.end as usize)
            .unwrap_or_default()
    };
    let kind_at = |at: usize| tokens.get(at).map(|token| token.kind);
    let string_then = |at: usize, next: Kind| {
        kind_at(at) == Some(Kind::StringLiteral) && kind_at(at + 1) == Some(next)
    };
    let mut found = ClassText::default();
    // The strings that are a class name by the form that holds them.
    let mut arguments = std::collections::HashSet::new();
    for (at, token) in tokens.iter().enumerate() {
        let word = slice(token);
        if token.kind == Kind::Using && using_glues(text, token.end as usize, names.simple) {
            found.glued_using.get_or_insert(token.start);
        }
        if token.kind == Kind::DynamicNew {
            if string_then(at + 1, Kind::LeftParen) {
                arguments.insert(at + 1);
            }
        } else if word.eq_ignore_ascii_case("GetClass")
            && at.checked_sub(1).and_then(kind_at) == Some(Kind::Colon)
            && kind_at(at + 1) == Some(Kind::LeftParen)
            && string_then(at + 2, Kind::RightParen)
        {
            arguments.insert(at + 2);
        }
        if token.kind == Kind::StringLiteral {
            let Some(content) = content_of(word) else {
                continue;
            };
            if arguments.contains(&at) && content.eq_ignore_ascii_case(names.qualified) {
                let package = names.qualified.len() - names.simple.len();
                let start = token.start + 1 + u32::try_from(package).unwrap_or(0);
                let length = u32::try_from(names.simple.len()).unwrap_or(0);
                found.edits.push(Span {
                    start,
                    end: start + length,
                });
            } else if names.meant_by(content) {
                found.strings.push(Span {
                    start: token.start,
                    end: token.end,
                });
            }
        }
    }
    if names.packaged() {
        written_names(text, &tokens, names, &mut found.written);
    }
    found
}

/// Whether the name of the `USING` that ends at `from` holds a preprocessor
/// reference and ends in `name`.
fn using_glues(text: &str, from: usize, name: &str) -> bool {
    let rest = text.get(from..).unwrap_or_default().trim_start();
    let end = rest.find(char::is_whitespace).unwrap_or(rest.len());
    let written = rest.get(..end).unwrap_or_default().trim_end_matches('.');
    let last = written.rsplit('.').next().unwrap_or_default();
    written.contains('{') && last.eq_ignore_ascii_case(name)
}

/// The places where `tokens` write the full name: its parts with a period
/// between them and no space.
fn written_names(
    text: &str,
    tokens: &[Token],
    names: &ClassNames<'_>,
    out: &mut Vec<(Span, bool)>,
) {
    let parts = names.qualified.split('.').count();
    let width = 2 * parts - 1;
    for (at, run) in tokens.windows(width).enumerate() {
        let joined = run.windows(2).all(|pair| pair[0].end == pair[1].start);
        let (start, end) = (run[0].start, run[width - 1].end);
        if joined
            && text
                .get(start as usize..end as usize)
                .is_some_and(|written| written.eq_ignore_ascii_case(names.qualified))
        {
            let using = at
                .checked_sub(1)
                .is_some_and(|before| tokens[before].kind == Kind::Using);
            out.push((Span { start, end }, using));
        }
    }
}

fn blank(text: &str, tokens: &[Token]) -> String {
    let mut bytes = text.as_bytes().to_vec();
    for token in tokens.iter().filter(|token| token.kind == Kind::Comment) {
        let range = token.start as usize..token.end as usize;
        if let Some(comment) = bytes.get_mut(range) {
            comment.fill(b' ');
        }
    }
    String::from_utf8_lossy(&bytes).into_owned()
}

/// `text` with spaces for its comments, at the same offsets.
pub(crate) fn without_comments(text: &str) -> Cow<'_, str> {
    if !text.contains("/*") && !text.contains("//") {
        return Cow::Borrowed(text);
    }
    Cow::Owned(blank(text, &oxabl_lexer::tokenize(text)))
}

/// A file as a rename of a program reads it.
pub struct ProgramText<'a> {
    text: &'a str,
    code: String,
    tokens: Vec<Token>,
}

impl<'a> ProgramText<'a> {
    pub fn new(text: &'a str) -> Self {
        let tokens = oxabl_lexer::tokenize(text);
        let code = blank(text, &tokens);
        let tokens = tokens
            .into_iter()
            .filter(|token| !matches!(token.kind, Kind::Comment | Kind::Eof))
            .collect();
        ProgramText { text, code, tokens }
    }

    /// The text without its comments, at the same offsets.
    pub fn code(&self) -> &str {
        &self.code
    }

    fn slice(&self, token: &Token) -> &str {
        let range = token.start as usize..token.end as usize;
        self.text.get(range).unwrap_or_default()
    }

    fn is(&self, token: &Token, word: &str) -> bool {
        self.slice(token).eq_ignore_ascii_case(word)
    }

    /// The content of the string that holds `offset`, when one does.
    pub fn string_at(&self, offset: u32) -> Option<&'a str> {
        let at = self.tokens.partition_point(|token| token.end <= offset);
        let token = self.tokens.get(at);
        let token =
            token.filter(|token| token.kind == Kind::StringLiteral && token.start <= offset)?;
        content_of(self.text.get(token.start as usize..token.end as usize)?)
    }

    /// Whether `RUN` comes before the path that starts at `path`, or before
    /// the string that holds `offset`.
    pub fn runs(&self, path: usize, offset: u32) -> bool {
        let at = self.tokens.partition_point(|token| token.end <= offset);
        let Some(before) = at.checked_sub(1).and_then(|at| self.tokens.get(at)) else {
            return false;
        };
        let string = self
            .tokens
            .get(at)
            .is_some_and(|token| token.kind == Kind::StringLiteral && token.start <= offset);
        let end = if string { before.end as usize } else { path };
        let written = self.code.get(..end).unwrap_or_default().trim_end();
        let word = written.rsplit(char::is_whitespace).next();
        word.is_some_and(|word| word.eq_ignore_ascii_case("RUN"))
    }

    /// Whether the string that holds `offset` is the whole name that a `RUN
    /// VALUE` of a program reads. With `IN` it names an internal procedure.
    pub fn runs_value(&self, offset: u32) -> bool {
        let at = self.tokens.partition_point(|token| token.end <= offset);
        let word = |at: usize, word: &str| {
            self.tokens
                .get(at)
                .is_some_and(|token| self.is(token, word))
        };
        let Some(start) = at.checked_sub(3) else {
            return false;
        };
        word(start, "RUN")
            && word(start + 1, "VALUE")
            && word(start + 2, "(")
            && word(at + 1, ")")
            && !word(at + 2, "IN")
    }

    /// Whether the file declares a procedure or a function `name`.
    pub fn declares_routine(&self, name: &str) -> bool {
        self.tokens.windows(2).any(|pair| {
            matches!(pair[0].kind, Kind::Procedure | Kind::Function) && self.is(&pair[1], name)
        })
    }
}
