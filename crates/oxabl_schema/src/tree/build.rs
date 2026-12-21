//! Builds the directives of a [`super::DfTree`] from its tokens.
//!
//! A position (`pos`) counts the tokens that are not trivia. A token index
//! counts all tokens. The two are kept apart by `Cursor::solid`.

use oxabl_ast::Span;

use super::{Attribute, AttributeValue, Directive, IndexFieldTokens, Trailer, TriggerTokens, Verb};
use crate::grammar::{ObjectKind, starts_directive};
use crate::token::{TokKind, Token, to_u32};

pub(super) struct Built {
    pub directives: Vec<Directive>,
    pub trailer: Option<Trailer>,
}

/// Words between the verb and the object keyword: `ADD UNIQUE INDEX`,
/// `UPDATE PRIMARY INDEX`, `UPDATE INACTIVE INDEX`.
const MODIFIERS: [&str; 3] = ["UNIQUE", "PRIMARY", "INACTIVE"];

pub(super) fn build(text: &str, tokens: &[Token]) -> Built {
    let solid = tokens
        .iter()
        .enumerate()
        .filter(|(_, token)| !token.kind.is_trivia())
        .map(|(index, _)| index)
        .collect();
    Cursor {
        text,
        tokens,
        solid,
    }
    .built()
}

struct Cursor<'a> {
    text: &'a str,
    tokens: &'a [Token],
    /// The index of each token that is not trivia.
    solid: Vec<usize>,
}

impl Cursor<'_> {
    fn token(&self, pos: usize) -> &Token {
        &self.tokens[self.solid[pos]]
    }

    fn word(&self, pos: usize) -> &str {
        let token = self.token(pos);
        &self.text[token.start as usize..token.end as usize]
    }

    fn kind_at(&self, pos: usize, end: usize) -> Option<TokKind> {
        (pos < end).then(|| self.token(pos).kind)
    }

    /// Whether the token at `pos` is the word `keyword`, in any case.
    fn is_word(&self, pos: usize, end: usize, keyword: &str) -> bool {
        self.kind_at(pos, end) == Some(TokKind::Word)
            && self.word(pos).eq_ignore_ascii_case(keyword)
    }

    fn starts_directive_at(&self, pos: usize) -> bool {
        let token = self.token(pos);
        starts_directive(token.kind, token.line_start, self.word(pos))
    }

    fn index(&self, pos: usize) -> u32 {
        to_u32(self.solid[pos])
    }

    /// The token indexes and the span from the token at `from` to the token
    /// before `to`.
    fn region(&self, from: usize, to: usize) -> (std::ops::Range<u32>, Span) {
        let (first, last) = (self.token(from), self.token(to - 1));
        let tokens = self.index(from)..self.index(to - 1) + 1;
        (
            tokens,
            Span {
                start: first.start,
                end: last.end,
            },
        )
    }

    fn built(&self) -> Built {
        let count = self.solid.len();
        let mut built = Built {
            directives: Vec::new(),
            trailer: None,
        };
        let mut pos = 0;
        while pos < count {
            let token = self.token(pos);
            if token.kind == TokKind::Dot && token.line_start {
                // The footer. The model reads no directive after it.
                let (tokens, span) = self.region(pos, count);
                built.trailer = Some(Trailer { tokens, span });
                break;
            }
            let end = if token.kind == TokKind::Annotation {
                self.annotation_end(pos)
            } else {
                self.directive_end(pos)
            };
            built.directives.push(self.directive(pos, end));
            pos = end;
        }
        built
    }

    /// The end of the directive that starts at `pos`: the next token that
    /// starts a directive.
    fn directive_end(&self, pos: usize) -> usize {
        let count = self.solid.len();
        let mut end = pos + 1;
        while end < count && !self.starts_directive_at(end) {
            end += 1;
        }
        end
    }

    /// `@name ( … ) .` with the parentheses counted, as the model reads it.
    fn annotation_end(&self, pos: usize) -> usize {
        let count = self.solid.len();
        let mut end = pos + 1;
        if self.kind_at(end, count) == Some(TokKind::LParen) {
            let mut depth = 0u32;
            while end < count {
                match self.token(end).kind {
                    TokKind::LParen => depth += 1,
                    TokKind::RParen => depth = depth.saturating_sub(1),
                    _ => {}
                }
                end += 1;
                if depth == 0 {
                    break;
                }
            }
        }
        if self.kind_at(end, count) == Some(TokKind::Dot) {
            end += 1;
        }
        end
    }

    fn directive(&self, from: usize, to: usize) -> Directive {
        let (tokens, span) = self.region(from, to);
        let mut directive = Directive {
            verb: Verb::Unknown,
            object: ObjectKind::Unknown,
            span,
            tokens,
            names: Vec::new(),
            attributes: Vec::new(),
        };
        if self.token(from).kind == TokKind::Annotation {
            directive.verb = Verb::Annotation;
            return directive;
        }
        // A verb starts a directive only at the start of a line, as in the
        // model. After an annotation on the same line it is unknown text.
        directive.verb = if self.token(from).line_start {
            self.verb(from)
        } else {
            Verb::Unknown
        };
        if directive.verb == Verb::Unknown {
            return directive;
        }
        let mut pos = from + 1;
        while MODIFIERS.iter().any(|word| self.is_word(pos, to, word)) {
            pos += 1;
        }
        if self.kind_at(pos, to) == Some(TokKind::Word) {
            directive.object = ObjectKind::from_word(self.word(pos));
        }
        if directive.object == ObjectKind::Unknown {
            return directive;
        }
        pos = self.header(pos + 1, to, &mut directive.names);
        directive.attributes = self.attributes(pos, to, directive.object);
        directive
    }

    fn verb(&self, pos: usize) -> Verb {
        const VERBS: [(&str, Verb); 5] = [
            ("ADD", Verb::Add),
            ("UPDATE", Verb::Update),
            ("DROP", Verb::Drop),
            ("RENAME", Verb::Rename),
            ("CHANGE", Verb::Change),
        ];
        if self.token(pos).kind != TokKind::Word {
            return Verb::Unknown;
        }
        let word = self.word(pos);
        VERBS
            .iter()
            .find(|(keyword, _)| word.eq_ignore_ascii_case(keyword))
            .map_or(Verb::Unknown, |&(_, verb)| verb)
    }

    /// Reads the names and the `OF`, `ON`, `TO`, `AS` and `TYPE` words after
    /// the object keyword, with no regard for line breaks, as the model does.
    /// Returns the position where the attributes start.
    fn header(&self, mut pos: usize, end: usize, names: &mut Vec<u32>) -> usize {
        if self.kind_at(pos, end) != Some(TokKind::QuotedString) {
            return pos;
        }
        names.push(self.index(pos));
        pos += 1;
        loop {
            if ["OF", "ON", "TO"].iter().any(|k| self.is_word(pos, end, k)) {
                pos += 1;
                if self.kind_at(pos, end) == Some(TokKind::QuotedString) {
                    names.push(self.index(pos));
                    pos += 1;
                }
            } else if ["AS", "TYPE"].iter().any(|k| self.is_word(pos, end, k)) {
                pos += 1;
                if self.kind_at(pos, end) == Some(TokKind::Word) {
                    pos += 1;
                }
            } else {
                return pos;
            }
        }
    }

    /// An attribute starts at a known attribute word of the kind or at a word
    /// that starts a line, and ends before the next one.
    fn attributes(&self, from: usize, to: usize, object: ObjectKind) -> Vec<Attribute> {
        let starts: Vec<usize> = (from..to)
            .filter(|&pos| {
                let token = self.token(pos);
                token.kind == TokKind::Word
                    && (token.line_start || object.attribute(self.word(pos)).is_some())
            })
            .collect();
        let mut attributes = Vec::with_capacity(starts.len());
        for (at, &start) in starts.iter().enumerate() {
            let end = starts.get(at + 1).copied().unwrap_or(to);
            let (tokens, span) = self.region(start, end);
            attributes.push(Attribute {
                name: self.index(start),
                tokens,
                span,
                value: self.value(start, end),
            });
        }
        attributes
    }

    fn value(&self, name: usize, end: usize) -> AttributeValue {
        let first = name + 1;
        let Some(kind) = self.kind_at(first, end) else {
            return AttributeValue::Flag;
        };
        let word = self.word(name);
        if word.eq_ignore_ascii_case("TABLE-TRIGGER") || word.eq_ignore_ascii_case("FIELD-TRIGGER")
        {
            return AttributeValue::Trigger(self.trigger(first, end));
        }
        if word.eq_ignore_ascii_case("INDEX-FIELD") {
            return AttributeValue::IndexField(self.index_field(first, end));
        }
        match kind {
            TokKind::QuotedString if first + 1 == end => AttributeValue::Quoted(self.index(first)),
            TokKind::Word if first + 1 == end => AttributeValue::Word(self.index(first)),
            _ => AttributeValue::Other,
        }
    }

    /// The token index of the quoted string after `pos`, if there is one.
    fn quoted_after(&self, pos: usize, end: usize) -> Option<u32> {
        (self.kind_at(pos + 1, end) == Some(TokKind::QuotedString)).then(|| self.index(pos + 1))
    }

    /// `"event" [OVERRIDE | NO-OVERRIDE] PROCEDURE "name" [CRC "x"]`, or
    /// `"event" DELETE`.
    fn trigger(&self, from: usize, end: usize) -> TriggerTokens {
        let mut trigger = TriggerTokens::default();
        if self.kind_at(from, end) == Some(TokKind::QuotedString) {
            trigger.event = Some(self.index(from));
        }
        for pos in from..end {
            if self.is_word(pos, end, "OVERRIDE") || self.is_word(pos, end, "NO-OVERRIDE") {
                trigger.override_word = Some(self.index(pos));
            } else if self.is_word(pos, end, "PROCEDURE") {
                trigger.procedure = self.quoted_after(pos, end);
            } else if self.is_word(pos, end, "CRC") {
                trigger.crc = self.quoted_after(pos, end);
            } else if self.is_word(pos, end, "DELETE") {
                trigger.delete = true;
            }
        }
        trigger
    }

    /// `"field" [ASCENDING | DESCENDING] [ABBREVIATED] [UNSORTED]`.
    fn index_field(&self, from: usize, end: usize) -> IndexFieldTokens {
        let mut field = IndexFieldTokens::default();
        if self.kind_at(from, end) == Some(TokKind::QuotedString) {
            field.field = Some(self.index(from));
        }
        for pos in from..end {
            if self.is_word(pos, end, "ASCENDING") || self.is_word(pos, end, "DESCENDING") {
                field.direction = Some(self.index(pos));
            } else if self.is_word(pos, end, "ABBREVIATED") {
                field.abbreviated = Some(self.index(pos));
            } else if self.is_word(pos, end, "UNSORTED") {
                field.unsorted = Some(self.index(pos));
            }
        }
        field
    }
}
