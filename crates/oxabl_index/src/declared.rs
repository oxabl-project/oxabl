//! The name a class source declares.

use std::ops::Range;

use oxabl_lexer::{Kind, Lexer, Token};

const MODIFIERS: [&str; 3] = ["final", "abstract", "serializable"];

fn is_word(text: &str) -> bool {
    text.starts_with(|c: char| c.is_alphabetic() || c == '_')
}

/// What a class source says about its own name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Declared {
    /// The name of the first statement, as written.
    Name(String),
    /// The statement or its name sits in a preprocessor condition: the name
    /// depends on which branch the compile takes.
    Conditional,
    /// The source has no such statement in its own text, for example when an
    /// include supplies it.
    Absent,
}

impl Declared {
    pub fn name(&self) -> Option<&str> {
        match self {
            Declared::Name(name) => Some(name),
            _ => None,
        }
    }
}

fn is_directive(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::PreprocIf
            | Kind::PreprocElseif
            | Kind::PreprocElse
            | Kind::PreprocEndif
            | Kind::PreprocThen
    )
}

/// The tokens of a source other than comments, lexed only as far as they are
/// read: the statement that names a class is near the top of its file, and a
/// build reads the name of every class unit.
struct Tokens<'a> {
    lexer: Lexer<'a>,
    seen: Vec<Token>,
}

impl Tokens<'_> {
    fn get(&mut self, at: usize) -> Option<Token> {
        while self.seen.len() <= at {
            let token = self.lexer.next()?;
            if token.kind != Kind::Comment {
                self.seen.push(token);
            }
        }
        Some(self.seen[at])
    }
}

/// The name of the first `CLASS`, `INTERFACE` or `ENUM` statement of a source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Header {
    /// [`Kind::Class`], [`Kind::Interface`] or [`Kind::KwEnum`].
    pub keyword: Kind,
    /// The name as written.
    pub name: String,
    /// The bytes of the name in the source.
    pub span: Range<u32>,
}

/// The name in the first `CLASS`, `INTERFACE` or `ENUM` statement of `source`.
pub fn declared_name(source: &str) -> Declared {
    match scan(source) {
        Ok(header) => Declared::Name(header.name),
        Err(declared) => declared,
    }
}

/// [`declared_name`] with the statement's keyword and the place of the name, or
/// `None` when the source writes no such name outright.
pub fn declared_header(source: &str) -> Option<Header> {
    scan(source).ok()
}

/// The header of a name written as a string (`CLASS "ap.Thing":`). The name
/// and its span are the text between the quotes.
fn quoted_header(source: &str, keyword: Kind, literal: Token) -> Option<Header> {
    let written = literal.slice(source);
    let quote = written.chars().next().filter(|c| matches!(c, '"' | '\''))?;
    let close = u32::try_from(written.rfind(quote)?).ok()?;
    let span = literal.start + 1..literal.start + close;
    (close > 1).then(|| Header {
        keyword,
        name: source[span.start as usize..span.end as usize].to_string(),
        span,
    })
}

/// The header, or what the source says in place of one.
fn scan(source: &str) -> Result<Header, Declared> {
    // A lexer that starts at 0 counts the bytes it read, not the whole source,
    // in a build with the test-only `test-counters` feature.
    let mut tokens = Tokens {
        lexer: Lexer::starting_at(source, 0),
        seen: Vec::new(),
    };
    let text = |token: Token| token.slice(source);
    let mut depth = 0usize;
    // Inside the line of an `&UNDEFINE` or `&MESSAGE`, which have no end token.
    let mut in_line_directive = false;
    for at in 0usize.. {
        let Some(token) = tokens.get(at) else {
            break;
        };
        let before = at.checked_sub(1).and_then(|before| tokens.get(before));
        let after_line_directive = in_line_directive
            && before.is_some_and(|before| {
                source[before.end as usize..token.start as usize].contains('\n')
            });
        if after_line_directive {
            in_line_directive = false;
        }
        match token.kind {
            Kind::PreprocIf => depth += 1,
            Kind::PreprocEndif => depth = depth.saturating_sub(1),
            Kind::PreprocUndefine | Kind::PreprocMessage => in_line_directive = true,
            _ => {}
        }
        if !matches!(token.kind, Kind::Class | Kind::Interface | Kind::KwEnum) {
            continue;
        }
        let starts_statement = match before {
            None => true,
            Some(before) if before.kind == Kind::Period => {
                let inside_name = before.end == token.start
                    && at
                        .checked_sub(2)
                        .is_some_and(|word| tokens.seen[word].end == before.start);
                !inside_name
            }
            Some(before) => {
                matches!(
                    before.kind,
                    Kind::PreprocThen | Kind::PreprocElse | Kind::PreprocEndif | Kind::PreprocEnd
                ) || after_line_directive
                    || MODIFIERS.contains(&text(before).to_ascii_lowercase().as_str())
            }
        };
        if !starts_statement {
            continue;
        }
        if depth > 0 {
            return Err(Declared::Conditional);
        }
        let Some(first) = tokens.get(at + 1) else {
            return Err(Declared::Absent);
        };
        if is_directive(first.kind) {
            return Err(Declared::Conditional);
        }
        let keyword = token.kind;
        if first.kind == Kind::StringLiteral {
            return quoted_header(source, keyword, first).ok_or(Declared::Absent);
        }
        if !is_word(text(first)) {
            return Err(Declared::Absent);
        }
        let start = first.start;
        let first = text(first);
        let mut name = first.to_string();
        let mut next = at + 2;
        while let (Some(dot), Some(word)) = (tokens.get(next), tokens.get(next + 1)) {
            let joined = dot.kind == Kind::Period
                && dot.start == tokens.seen[next - 1].end
                && word.start == dot.end
                && is_word(text(word));
            if !joined {
                break;
            }
            name.push('.');
            name.push_str(text(word));
            next += 2;
        }
        let cut_by_directive =
            tokens
                .get(next)
                .zip(tokens.get(next + 1))
                .is_some_and(|(dot, word)| {
                    dot.kind == Kind::Period
                        && dot.start == tokens.seen[next - 1].end
                        && is_directive(word.kind)
                });
        return if cut_by_directive {
            Err(Declared::Conditional)
        } else {
            Ok(Header {
                keyword,
                name,
                span: start..tokens.seen[next - 1].end,
            })
        };
    }
    Err(Declared::Absent)
}
