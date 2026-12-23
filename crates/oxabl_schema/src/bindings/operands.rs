//! The table operands of a statement that its AST node does not hold
//! (`docs/design/multi-database.md`, "The table operands of a statement").
//! Both drivers of [`Bindings`](super::Bindings) read them here, so they cannot
//! read one statement in two ways.

use std::borrow::Cow;

use oxabl_ast::{Identifier, Span, Statement, StatementKind, StmtPool};
use oxabl_lexer::{Kind, Token, is_reserved_keyword, normalize_identifier};
use smallvec::SmallVec;

use super::{Operand, StatementForm};

/// The most operands of one statement. Past it the statement is
/// [`truncated`](StatementOperands::truncated).
pub const OPERANDS_MAX: usize = 4096;

/// A run of names and `.` with no space between them. It may name a table, a
/// field of one, or neither: the caller decides with the order of name
/// resolution, and drops a run that names no table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TableOperand<'s> {
    pub span: Span,
    pub written: Cow<'s, str>,
    /// The position that [`cell`](super::cell) reads.
    pub place: Operand,
}

#[derive(Debug, Clone, Default)]
pub struct StatementOperands<'s> {
    pub operands: SmallVec<[TableOperand<'s>; 4]>,
    /// The statement has more than [`OPERANDS_MAX`] operands, so the rest are
    /// not here. The caller must [`give_up`](super::Bindings::give_up).
    pub truncated: bool,
}

/// The operands of `stmt` that the AST does not hold as a record name.
///
/// `ranges` are the dropped ranges that [`range_owner`] gives to `stmt`, and
/// `tokens` are the tokens of the file in source order.
pub fn statement_operands<'s>(
    stmt: &Statement,
    pools: &StmtPool,
    ranges: &[Span],
    tokens: &[Token],
    source: &'s str,
) -> StatementOperands<'s> {
    let form = StatementForm::of(stmt, tokens);
    let mut reader = Reader {
        source,
        tokens,
        names: Names::of(stmt, pools),
        out: StatementOperands::default(),
    };
    if let Some(of) = of_operand(stmt) {
        reader.push(of.span, Operand::Of);
    }
    let mut regions: SmallVec<[Span; 4]> = SmallVec::from_slice(ranges);
    let mut places = Places::Uniform(Operand::Tail);
    match &stmt.kind {
        // The text of an `OPEN QUERY` says where each name stands, modelled or not.
        StatementKind::Skipped { .. } | StatementKind::OpenQuery { .. } => {
            regions.push(stmt.span);
            places = Places::of(form);
        }
        StatementKind::Do { body, .. } | StatementKind::Repeat { body, .. } => {
            let first = pools.list(*body).first();
            let end = first.map_or(stmt.span.end, |&id| pools[id].span.start);
            regions.push(Span {
                start: stmt.span.start,
                end,
            });
        }
        _ if form == StatementForm::SqlDml => {
            regions.push(stmt.span);
            places = Places::Uniform(Operand::Record);
        }
        _ => {
            if let Some(tail) = stmt.skipped_tail.as_deref() {
                regions.push(tail.span);
                if form == StatementForm::ForEach {
                    places = Places::ForTail { by_next: false };
                }
            }
            // The parser keeps the whole body of the frame as text.
            if matches!(stmt.kind, StatementKind::DefineFrame { .. }) {
                places = Places::Frame {
                    options: false,
                    depth: 0,
                };
            }
        }
    }
    reader.regions(&mut regions, &mut places);
    reader.out
}

/// The operands of a dropped range that no statement holds, which a parse that
/// failed may leave.
pub fn range_operands<'s>(range: Span, tokens: &[Token], source: &'s str) -> StatementOperands<'s> {
    let mut reader = Reader {
        source,
        tokens,
        names: Names::default(),
        out: StatementOperands::default(),
    };
    reader.regions(&mut [range], &mut Places::Uniform(Operand::Tail));
    reader.out
}

/// The statement that reads the dropped range `range`: the innermost one whose
/// span holds it. `statements` are the spans of the statements that the walk of
/// the driver reaches, each with the index of its parent, in pre-order.
pub fn range_owner(statements: &[(Span, Option<usize>)], range: Span) -> Option<usize> {
    let after = statements.partition_point(|(span, _)| span.start <= range.start);
    // The statement found may be an earlier sibling that has ended.
    let mut found = after.checked_sub(1);
    while let Some(index) = found {
        let (span, parent) = statements[index];
        if span.end >= range.end {
            break;
        }
        assert!(
            parent.is_none_or(|parent| parent < index),
            "a parent comes before its child"
        );
        found = parent;
    }
    found
}

/// The `OF` operand of a statement, which the AST holds.
fn of_operand(stmt: &Statement) -> Option<Identifier> {
    match &stmt.kind {
        StatementKind::Find { of, .. } => *of,
        StatementKind::ForEach { of_relation, .. } => *of_relation,
        _ => None,
    }
}

/// The spans of the header records and joins of a statement.
#[derive(Default)]
struct Names<'p> {
    records: &'p [oxabl_ast::HeaderRecord],
    joins: &'p [oxabl_ast::JoinRecord],
}

impl<'p> Names<'p> {
    fn of(stmt: &Statement, pools: &'p StmtPool) -> Self {
        let mut names = Names::default();
        match &stmt.kind {
            StatementKind::Do { records, .. } | StatementKind::Repeat { records, .. } => {
                names.records = pools.header_records(*records);
            }
            StatementKind::ForEach { joins, .. } => names.joins = pools.join_records(*joins),
            _ => {}
        }
        names
    }

    /// Whether `span` is the name of a header record or a join, which the AST
    /// holds, so no reader of text does.
    fn holds(&self, span: Span) -> bool {
        self.records.iter().any(|record| record.name.span == span)
            || self.joins.iter().any(|join| join.name.span == span)
    }

    fn in_phrase(&self, span: Span) -> bool {
        let holds = |phrase: Span| phrase.start <= span.start && span.end <= phrase.end;
        self.records.iter().any(|record| holds(record.phrase))
            || self.joins.iter().any(|join| holds(join.phrase))
    }
}

struct Reader<'s, 'a> {
    source: &'s str,
    tokens: &'a [Token],
    names: Names<'a>,
    out: StatementOperands<'s>,
}

impl<'s> Reader<'s, '_> {
    /// Read each byte of `regions` once, in source order.
    fn regions(&mut self, regions: &mut [Span], places: &mut Places) {
        regions.sort_unstable_by_key(|region| region.start);
        let mut read = 0;
        for region in regions.iter() {
            // A region that has been read, and an empty one, hold no token.
            self.region(region.start.max(read), region.end, places);
            read = read.max(region.end);
        }
    }

    fn region(&mut self, start: u32, end: u32, places: &mut Places) {
        let first = self.tokens.partition_point(|token| token.start < start);
        let mut rest = &self.tokens[first..];
        // The end of the `:` before the next token, of `handle:attribute`.
        let mut colon_end = None;
        while let Some((token, after)) = rest.split_first().filter(|(token, _)| token.end <= end) {
            rest = after;
            if token.kind == Kind::Comment {
                continue;
            }
            let attribute = colon_end == Some(token.start);
            colon_end = matches!(token.kind, Kind::Colon | Kind::DoubleColon).then_some(token.end);
            if !self.is_word(token) {
                places.punctuation(token.kind);
                continue;
            }
            let (span, parts) = self.run(token, &mut rest, end);
            let place = places.name(token.kind, parts > 1);
            let text = &self.source[span.start as usize..span.end as usize];
            let keyword = parts == 1 && is_reserved_keyword(text);
            if attribute || keyword || self.names.holds(span) {
                continue;
            }
            if self.names.in_phrase(span) {
                self.push(span, Operand::Phrase);
            } else if let Some(place) = place {
                self.push(span, place);
            }
        }
    }

    fn is_word(&self, token: &Token) -> bool {
        let text = self.source.get(token.start as usize..token.end as usize);
        let first = text.and_then(|text| text.chars().next());
        first.is_some_and(|first| first.is_alphabetic() || first == '_')
    }

    /// The run that starts at `first`, and its number of names. `rest` are the
    /// tokens after `first`, and then those after the run.
    fn run(&self, first: &Token, rest: &mut &[Token], end: u32) -> (Span, u32) {
        let mut span = Span {
            start: first.start,
            end: first.end,
        };
        let mut parts = 1;
        while let Some(([dot, name], after)) = rest.split_first_chunk::<2>() {
            let adjacent = dot.start == span.end && name.start == dot.end;
            if !(adjacent && dot.kind == Kind::Period && self.is_word(name) && name.end <= end) {
                break;
            }
            span.end = name.end;
            parts += 1;
            *rest = after;
        }
        (span, parts)
    }

    fn push(&mut self, span: Span, place: Operand) {
        if self.out.operands.len() == OPERANDS_MAX {
            self.out.truncated = true;
            return;
        }
        let text = &self.source[span.start as usize..span.end as usize];
        self.out.operands.push(TableOperand {
            span,
            written: normalize_identifier(text),
            place,
        });
        assert!(self.out.operands.len() <= OPERANDS_MAX);
    }
}

/// The position of each name of a statement, as the words before it say.
enum Places {
    Uniform(Operand),
    /// `DEFINE QUERY q FOR a, b.`
    DefineQuery {
        record_next: bool,
        after_for: bool,
        depth: u32,
    },
    /// `OPEN QUERY q FOR EACH a WHERE ..., EACH b OF a BY a.k.`
    OpenQuery {
        record_next: bool,
        clause: Option<Operand>,
        of_next: bool,
        joined: bool,
        depth: u32,
    },
    /// `INSERT t`, the target.
    Insert {
        record_next: bool,
    },
    /// `RAW-TRANSFER BUFFER a TO BUFFER b.`
    RawTransfer {
        next: Option<Operand>,
    },
    /// The field list of `UNDERLINE` and `CHOOSE`, up to `WITH`.
    Fields {
        keyword: bool,
        listed: bool,
    },
    /// The items of `DEFINE FRAME`, up to `WITH`. A name inside parentheses is
    /// that of an option of an item.
    Frame {
        options: bool,
        depth: u32,
    },
    /// The text after the header of `FOR EACH`: a bare field may follow `BY`.
    ForTail {
        by_next: bool,
    },
}

impl Places {
    /// The places of a statement that the parser skips.
    fn of(form: StatementForm) -> Self {
        use StatementForm as S;
        match form {
            S::DefineQuery => Places::DefineQuery {
                record_next: false,
                after_for: false,
                depth: 0,
            },
            S::OpenQuery => Places::OpenQuery {
                record_next: false,
                clause: None,
                of_next: false,
                joined: false,
                depth: 0,
            },
            S::Insert => Places::Insert { record_next: false },
            S::RawTransfer => Places::RawTransfer { next: None },
            S::Underline | S::Choose => Places::Fields {
                keyword: true,
                listed: true,
            },
            // The table of statement kinds has one row for the whole text.
            _ => Places::Uniform(Operand::Record),
        }
    }

    fn punctuation(&mut self, kind: Kind) {
        let (Places::DefineQuery { depth, .. }
        | Places::OpenQuery { depth, .. }
        | Places::Frame { depth, .. }) = self
        else {
            return;
        };
        match kind {
            Kind::LeftParen => *depth = depth.saturating_add(1),
            Kind::RightParen => *depth = depth.saturating_sub(1),
            Kind::Comma if *depth == 0 => match self {
                Places::DefineQuery {
                    record_next,
                    after_for,
                    ..
                } => *record_next = *after_for,
                Places::OpenQuery { joined, .. } => *joined = true,
                _ => unreachable!("only the two queries count parentheses"),
            },
            _ => {}
        }
    }

    /// The place of the name whose first word has `kind`, when it has one. A
    /// name with no place of its own is `Tail` when it is qualified.
    fn name(&mut self, kind: Kind, qualified: bool) -> Option<Operand> {
        let other = qualified.then_some(Operand::Tail);
        match self {
            Places::Uniform(place) => Some(*place),
            Places::ForTail { by_next } => {
                if kind == Kind::By {
                    *by_next = true;
                    Some(Operand::Tail)
                } else if std::mem::take(by_next) && !qualified {
                    Some(Operand::By)
                } else {
                    Some(Operand::Tail)
                }
            }
            Places::DefineQuery {
                record_next,
                after_for,
                ..
            } => {
                if kind == Kind::KwFor {
                    (*record_next, *after_for) = (true, true);
                    None
                } else if std::mem::take(record_next) {
                    Some(Operand::Record)
                } else {
                    other
                }
            }
            Places::OpenQuery { .. } => self.open_query(kind, other),
            Places::Insert { record_next } => {
                if kind == Kind::Insert {
                    *record_next = true;
                    None
                } else if std::mem::take(record_next) {
                    Some(Operand::Record)
                } else {
                    other
                }
            }
            Places::RawTransfer { next } => match kind {
                Kind::RawTransfer => {
                    *next = Some(Operand::Source);
                    None
                }
                Kind::Buffer => None,
                Kind::Field => {
                    *next = Some(Operand::Field);
                    None
                }
                Kind::To => {
                    *next = Some(Operand::Target);
                    None
                }
                _ => next.take().or(other),
            },
            Places::Fields { keyword, listed } => {
                if std::mem::take(keyword) {
                    return None;
                }
                *listed &= kind != Kind::With;
                if *listed { Some(Operand::Field) } else { other }
            }
            Places::Frame { options, depth } => {
                *options |= kind == Kind::With;
                if qualified && !*options && *depth == 0 {
                    Some(Operand::Field)
                } else {
                    Some(Operand::Tail)
                }
            }
        }
    }

    fn open_query(&mut self, kind: Kind, other: Option<Operand>) -> Option<Operand> {
        let Places::OpenQuery {
            record_next,
            clause,
            of_next,
            joined,
            ..
        } = self
        else {
            unreachable!("only OPEN QUERY has these places");
        };
        match kind {
            Kind::Each | Kind::First | Kind::Last => {
                *record_next = !*joined;
                None
            }
            Kind::By => {
                *clause = Some(Operand::By);
                None
            }
            Kind::Of => {
                *of_next = true;
                None
            }
            _ if std::mem::take(record_next) => {
                *clause = Some(Operand::Where);
                Some(Operand::Record)
            }
            _ if std::mem::take(of_next) => Some(Operand::Phrase),
            _ if *joined && *clause != Some(Operand::By) => Some(Operand::Phrase),
            _ => clause.or(other),
        }
    }
}
