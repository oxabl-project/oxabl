//! Where the comment that documents an item stands: before it, at the end of
//! its line, first in its body or at the top of the file.

use oxabl_ast::Span;
use oxabl_lexer::{Kind, Token};

use crate::doc::{has_file_heading, is_marked, parse};
use crate::model::{Annotation, Deprecation, Doc, Finding, FindingKind, Parameter};
use crate::view::{View, has_directive};

/// Which file holds the bytes of a text that includes can have built.
pub trait Origin {
    /// Whether the bytes at `first` and `second` are of one file.
    fn same_file(&self, first: u32, second: u32) -> bool;
    /// What the file has between the comment that ends at `said` and the
    /// declaration at `at`, when the text does not hold all of it. `None` when
    /// it does, or when the two are of different files.
    fn written_between(&self, said: u32, at: u32) -> Option<&str>;
    /// Whether the byte at `offset` is of the file that is read.
    fn is_root(&self, offset: u32) -> bool;
}

/// A text with its tokens, comments included.
#[derive(Clone, Copy)]
pub(crate) struct Comments<'a> {
    pub text: &'a str,
    pub tokens: &'a [Token],
    /// `None` for the text of one file on its own.
    origin: Option<&'a dyn Origin>,
    /// Where the comment that documents the file starts.
    header: Option<u32>,
}

impl<'a> Comments<'a> {
    pub fn of(view: &'a View) -> Self {
        Comments {
            text: &view.text,
            tokens: &view.tokens,
            origin: Some(view),
            header: view.header.as_ref().map(|(start, _)| *start),
        }
    }

    pub fn alone(text: &'a str, tokens: &'a [Token]) -> Self {
        Comments {
            text,
            tokens,
            origin: None,
            header: None,
        }
    }

    /// [`Self::alone`] with the origin of its bytes, and the comment that
    /// documents the file found.
    pub fn read(text: &'a str, tokens: &'a [Token], origin: Option<&'a dyn Origin>) -> Self {
        let mut comments = Comments {
            origin,
            ..Comments::alone(text, tokens)
        };
        comments.header = comments.header().map(|(start, _)| start);
        comments
    }

    /// The tokens that start in `span`, comments left out.
    pub fn tokens_in(&self, span: Span) -> impl Iterator<Item = &'a Token> {
        let from = self.tokens.partition_point(|t| t.start < span.start);
        self.tokens[from..]
            .iter()
            .take_while(move |t| t.start < span.end && t.kind != Kind::Eof)
            .filter(|t| t.kind != Kind::Comment)
    }

    /// The header of the statement at `stmt`: from its start to the `:` or `.`
    /// that follows the offset `after` outside parentheses, or to its end.
    pub fn statement_header(&self, stmt: Span, after: u32) -> Span {
        let mut depth = 0u32;
        let rest = Span {
            start: after,
            end: stmt.end,
        };
        let end = self.tokens_in(rest).find(|t| {
            match t.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth = depth.saturating_sub(1),
                // In `acme.Name` the period ends nothing.
                Kind::Colon | Kind::Period => {
                    let next = self.text[t.end as usize..].chars().next();
                    return depth == 0 && !next.is_some_and(|c| c.is_alphanumeric() || c == '_');
                }
                _ => {}
            }
            false
        });
        Span {
            start: stmt.start,
            end: end.map_or(stmt.end, |t| t.end),
        }
    }

    fn slice(&self, at: usize) -> &'a str {
        let token = &self.tokens[at];
        &self.text[token.start as usize..token.end as usize]
    }

    /// The lexer also gives `&ANALYZE-SUSPEND` and its like as comments.
    fn is_comment(&self, at: usize) -> bool {
        self.tokens.get(at).is_some_and(|t| t.kind == Kind::Comment) && !self.is_directive(at)
    }

    fn is_directive(&self, at: usize) -> bool {
        self.tokens.get(at).is_some_and(|t| t.kind == Kind::Comment)
            && self.slice(at).starts_with('&')
    }

    /// Whether only blanks stand before the token on its line.
    fn starts_line(&self, at: usize) -> bool {
        let before = &self.text[..self.tokens[at].start as usize];
        let blanks = before.trim_end_matches([' ', '\t', '\r']);
        blanks.is_empty() || blanks.ends_with('\n')
    }

    /// Where the text of the token at `at` ends: a line comment holds its line
    /// break.
    fn said_end(&self, at: usize) -> u32 {
        let written = self.slice(at);
        let blank = written.len() - written.trim_end().len();
        self.tokens[at].end - u32::try_from(blank).unwrap_or(0)
    }

    fn line_breaks(&self, from: u32, to: u32) -> usize {
        let between = self.text.get(from as usize..to as usize).unwrap_or("");
        between.matches('\n').count()
    }

    /// The kind of comments that the one at `at` can be a part of a run of. A
    /// marked block comment stands alone.
    fn run_kind(&self, at: usize) -> Option<&'static str> {
        if !self.is_comment(at) || !self.starts_line(at) {
            return None;
        }
        let written = self.slice(at);
        ["///", "//", "/*"]
            .into_iter()
            .find(|opening| written.starts_with(opening))
            .filter(|opening| *opening != "/*" || !is_marked(written))
    }

    /// Whether the comment at `first` and the token after it are one comment:
    /// comments of one kind on following lines.
    fn joined(&self, first: usize) -> bool {
        let second = first + 1;
        let kind = self.run_kind(first);
        kind.is_some()
            && kind == self.run_kind(second)
            && self.line_breaks(self.said_end(first), self.tokens[second].start) == 1
    }

    fn run_end(&self, first: usize) -> usize {
        let mut last = first;
        while self.joined(last) {
            last += 1;
        }
        last
    }

    /// The comments `first..=last`, each with its delimiters.
    fn run(&self, first: usize, last: usize) -> Vec<&'a str> {
        (first..=last).map(|at| self.slice(at).trim_end()).collect()
    }

    /// The doc before the declaration that starts at `at`. A plain comment has
    /// no blank line between it and the declaration. The comment that documents
    /// the file is not taken.
    pub fn leading(&self, at: u32) -> Option<Doc> {
        let (first, last) = self.run_before(at)?;
        self.doc_of_run(first, last, at)
    }

    /// The first and last token of the comment, or run of comments, directly
    /// before `at`.
    fn run_before(&self, at: u32) -> Option<(usize, usize)> {
        let next = self.tokens.partition_point(|t| t.start < at);
        let last = next.checked_sub(1)?;
        if !self.is_comment(last) || !self.starts_line(last) {
            return None;
        }
        let written = self.slice(last);
        if written.starts_with("//") && !written.starts_with("///") {
            return None;
        }
        let mut first = last;
        while first > 0 && self.joined(first - 1) {
            first -= 1;
        }
        Some((first, last))
    }

    fn doc_of_run(&self, first: usize, last: usize, at: u32) -> Option<Doc> {
        let start = self.tokens[first].start;
        if self.header == Some(start) {
            return None;
        }
        let said = self.said_end(last);
        if self.origin.is_some_and(|origin| {
            !origin.same_file(start, at)
                || origin.written_between(said, at).is_some_and(has_directive)
        }) {
            return None;
        }
        let doc = parse(&self.run(first, last))?;
        (doc.strong || self.line_breaks(said, at) <= 1).then_some(doc)
    }

    /// The doc of the declaration at `at`, above or below its annotations.
    /// `annotation` is the name of the first of them.
    pub fn declaration(&self, annotation: Option<Span>, at: u32) -> Option<Doc> {
        let above = annotation.and_then(|name| self.leading(self.annotation_start(name)));
        pick(above, self.leading(at))
    }

    /// Where the `@` of the annotation named at `name` is.
    fn annotation_start(&self, name: Span) -> u32 {
        let after = self.tokens.partition_point(|t| t.start <= name.start);
        let mut at = after.saturating_sub(1);
        while at > 0
            && !self.slice(at).starts_with('@')
            && self.tokens[at - 1].end == self.tokens[at].start
        {
            at -= 1;
        }
        self.tokens.get(at).map_or(name.start, |t| t.start)
    }

    /// The doc of the parameter that starts at `at` with the name at `name`. A
    /// comment that is first in a body documents the routine, not a parameter.
    pub fn parameter(&self, at: u32, name: Span) -> Option<Doc> {
        let above = self.run_before(at).and_then(|(first, last)| {
            let opens_body = first
                .checked_sub(1)
                .is_some_and(|before| self.tokens[before].kind == Kind::Colon);
            (!opens_body).then(|| self.doc_of_run(first, last, at))?
        });
        pick(above, self.trailing(name))
    }

    /// The doc at the end of the line of the name at `name`.
    pub fn trailing(&self, name: Span) -> Option<Doc> {
        let from = self.tokens.partition_point(|t| t.start < name.end);
        let mut depth = 0u32;
        for at in from..self.tokens.len() {
            let token = &self.tokens[at];
            if self.line_breaks(name.start, token.start) > 0 {
                return None;
            }
            if self.is_comment(at) {
                return self.ends_line(at).then(|| parse(&self.run(at, at)))?;
            }
            match token.kind {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth = depth.checked_sub(1)?,
                Kind::Colon | Kind::Field | Kind::Index | Kind::Eof => return None,
                // What follows a comma on the same line is another item.
                Kind::Comma if depth == 0 && !self.ends_line(at) => return None,
                _ => {}
            }
        }
        None
    }

    /// Whether only comments and closing punctuation follow the token on its
    /// line.
    fn ends_line(&self, at: usize) -> bool {
        let from = self.tokens[at].start;
        self.tokens[at + 1..]
            .iter()
            .take_while(|t| self.line_breaks(from, t.start) == 0)
            .all(|t| {
                matches!(
                    t.kind,
                    Kind::Comment
                        | Kind::RightParen
                        | Kind::Colon
                        | Kind::Comma
                        | Kind::Period
                        | Kind::Eof
                )
            })
    }

    /// The doc that is first in the body that starts at `from`.
    pub fn body(&self, from: u32) -> Option<Doc> {
        let mut first = self.tokens.partition_point(|t| t.start < from);
        while self.is_directive(first) {
            first += 1;
        }
        if !self.is_comment(first) {
            return None;
        }
        parse(&self.run(first, self.run_end(first)))
    }

    /// The first comment of the file that is read, when no code is before it.
    fn first_comment(&self) -> Option<usize> {
        let other_file = |at: usize| {
            self.origin
                .is_some_and(|origin| self.is_comment(at) && !origin.is_root(self.tokens[at].start))
        };
        let mut first = 0;
        while self.is_directive(first) || other_file(first) {
            first += 1;
        }
        self.is_comment(first).then_some(first)
    }

    /// The doc of the first comment of an include file, whatever follows it.
    pub fn include(&self) -> Option<Doc> {
        let first = self.first_comment()?;
        parse(&self.run(first, self.run_end(first)))
    }

    /// Where the comment that documents the file starts, and its doc: the
    /// first comment before any code, when no declaration follows it directly.
    pub fn header(&self) -> Option<(u32, Option<Doc>)> {
        let first = self.first_comment()?;
        let last = self.run_end(first);
        let run = self.run(first, last);
        let said = self.said_end(last);
        let next = self.tokens[last + 1..]
            .iter()
            .find(|t| t.kind != Kind::Comment);
        let apart = self
            .tokens
            .get(last + 1)
            .is_none_or(|t| self.line_breaks(said, t.start) > 1)
            || next.is_none_or(|t| {
                matches!(
                    t.kind,
                    Kind::Using | Kind::BlockLevel | Kind::RoutineLevel | Kind::Eof
                )
            });
        (apart || has_file_heading(&run)).then(|| (self.tokens[first].start, parse(&run)))
    }
}

/// The doc of an item with two comments: the one that was written as a doc,
/// else the first.
pub(crate) fn pick(first: Option<Doc>, second: Option<Doc>) -> Option<Doc> {
    match (first, second) {
        (Some(first), Some(second)) if !first.strong && second.strong => Some(second),
        (first, second) => first.or(second),
    }
}

/// What the item says about its doc: the deprecation of its annotation, and
/// the findings that its parameters give. `parameters` is `None` when the
/// model does not see all of them.
pub(crate) fn finish(
    doc: Option<Doc>,
    annotations: &[Annotation],
    parameters: Option<&[Parameter]>,
    is_void: bool,
) -> Option<Box<Doc>> {
    let deprecated = annotations
        .iter()
        .find(|a| a.name.eq_ignore_ascii_case("Deprecated"));
    if doc.is_none() && deprecated.is_none() {
        return None;
    }
    let mut doc = doc.unwrap_or_default();
    if let Some(annotation) = deprecated {
        let value = |wanted: &str| {
            let found = annotation
                .attributes
                .iter()
                .find(|a| a.name.eq_ignore_ascii_case(wanted));
            found.map(|a| a.value.clone())
        };
        let written = doc.deprecated.take().unwrap_or_default();
        doc.deprecated = Some(Deprecation {
            since: value("since"),
            message: value("message").or(written.message),
        });
    }
    if let Some(parameters) = parameters {
        for param in &doc.params {
            let known = parameters
                .iter()
                .any(|p| p.name.eq_ignore_ascii_case(&param.name));
            if !known {
                doc.findings.push(Finding {
                    kind: FindingKind::UnknownParam,
                    name: Some(param.name.clone()),
                });
            }
        }
    }
    if is_void && doc.returns.is_some() {
        doc.findings.push(Finding {
            kind: FindingKind::ReturnOnVoid,
            name: None,
        });
    }
    Some(Box::new(doc))
}
