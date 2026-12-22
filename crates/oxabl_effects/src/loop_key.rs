//! What the key of a search inside a loop depends on: a row of the loop, or
//! nothing that the loop changes.
//!
//! `Invariant` advises moving the read, so it is claimed only for operands the
//! loop visibly leaves alone. Every other shape of operand is no answer.

use std::cell::RefCell;
use std::ops::Range;

use oxabl_ast::Span;
use oxabl_flow::{BlockId, FileFlow, UnitId};
use oxabl_index::calls::FileCalls;
use oxabl_lexer::Kind;
use oxabl_scope::{BufferId, FileScopes, Lock, LockMode, ReadKind, RecordRead, Reference, Table};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::LoopKey;
use crate::model::FindForm;
use crate::phrase::{Phrase, Reader};
use crate::select::TableInfo;

const WORDS: [&str; 15] = [
    "and", "or", "not", "eq", "ne", "lt", "le", "gt", "ge", "begins", "true", "false", "yes", "no",
    "matches",
];

/// What one loop does, as far as a key of a search in it can depend on it.
struct LoopFacts {
    span: Span,
    /// The buffers each read in the loop positions, with the read's offset.
    positioned: Vec<(BufferId, u32)>,
    /// The `WHERE` token ranges of the reads in the loop.
    criteria: Vec<Range<usize>>,
    /// The buffers whose record a statement of the loop may change.
    changed: FxHashSet<BufferId>,
    /// By folded name, whether the loop names a variable only in search
    /// criteria. Read once for each name, because it walks the whole loop.
    criteria_only: RefCell<FxHashMap<String, bool>>,
    /// Code the loop calls may change any variable or table.
    calls: bool,
}

/// The loop facts of one file, made on first use.
pub(crate) struct LoopKeys<'a> {
    pub flow: &'a FileFlow,
    pub scopes: &'a FileScopes,
    pub reader: &'a Reader<'a>,
    pub calls: &'a FileCalls,
    /// Folded names of variables, parameters, properties and class members.
    pub variables: &'a FxHashSet<String>,
    /// Where the file reaches records through a handle, sorted.
    pub dynamic: Vec<u32>,
    facts: FxHashMap<(UnitId, BlockId), LoopFacts>,
}

/// One search inside a loop.
pub(crate) struct Search<'a> {
    pub read: &'a RecordRead,
    pub phrase: &'a Phrase,
    pub find: Option<FindForm>,
    /// The loop [`per_row_of`](crate::Effect::per_row_of) names.
    pub lp: BlockId,
    pub counter: Option<&'a str>,
    pub table: Option<&'a TableInfo>,
}

/// What one operand of the criteria depends on.
enum Operand {
    /// Nothing the loop changes.
    Fixed,
    /// The row or the pass of the loop, through this name.
    Row(String),
    Unknown,
}

impl<'a> LoopKeys<'a> {
    pub fn new(
        flow: &'a FileFlow,
        scopes: &'a FileScopes,
        reader: &'a Reader<'a>,
        calls: &'a FileCalls,
        variables: &'a FxHashSet<String>,
    ) -> Self {
        LoopKeys {
            flow,
            scopes,
            reader,
            calls,
            variables,
            dynamic: Vec::new(),
            facts: FxHashMap::default(),
        }
    }

    pub fn with_dynamic(mut self, spans: &[Span]) -> Self {
        self.dynamic = spans.iter().map(|s| s.start).collect();
        self.dynamic.sort_unstable();
        self
    }

    pub fn of(&mut self, search: &Search<'_>) -> Option<LoopKey> {
        let unit = search.read.unit;
        let (flow, scopes, reader, calls) = (self.flow, self.scopes, self.reader, self.calls);
        self.facts.entry((unit, search.lp)).or_insert_with(|| {
            let span = flow.unit(unit).block(search.lp).span;
            loop_facts(span, scopes, reader, calls)
        });
        let facts = &self.facts[&(unit, search.lp)];

        let mut row: Vec<String> = Vec::new();
        let mut fixed = true;
        let mut add = |operand| match operand {
            Operand::Fixed => {}
            Operand::Row(name) if !row.contains(&name) => row.push(name),
            Operand::Row(_) => {}
            Operand::Unknown => fixed = false,
        };
        if let Some(of) = &search.phrase.of {
            let reference = search.phrase.of_at.and_then(|at| self.reference_within(at));
            add(reference.map_or(Operand::Unknown, |r| {
                self.record(search, facts, r, of.1.clone())
            }));
        }
        let mut i = search.phrase.criteria.as_ref().map_or(0, |c| c.start);
        let end = search.phrase.criteria.as_ref().map_or(0, |c| c.end);
        while i < end {
            let (next, operand) = self.operand(search, facts, i);
            add(operand);
            i = next;
        }

        if !row.is_empty() {
            return Some(LoopKey::Row(row));
        }
        (fixed && self.repeats(search, facts)).then_some(LoopKey::Invariant)
    }

    /// The operand or operator at token `i`, and the token after it.
    fn operand(&self, search: &Search<'_>, facts: &LoopFacts, i: usize) -> (usize, Operand) {
        let reader = self.reader;
        match reader.toks[i].kind {
            Kind::LeftParen
            | Kind::RightParen
            | Kind::Equals
            | Kind::Eq
            | Kind::NotEqual
            | Kind::LessThan
            | Kind::LessThanOrEqual
            | Kind::GreaterThan
            | Kind::GreaterThanOrEqual
            | Kind::Plus
            | Kind::Minus
            | Kind::Star
            | Kind::Slash
            | Kind::Question
            | Kind::IntegerLiteral
            | Kind::DecimalLiteral
            | Kind::StringLiteral => return (i + 1, Operand::Fixed),
            _ => {}
        }
        let (next, name) = reader.name(i);
        let word = name.to_ascii_lowercase();
        // A call, an attribute or a method: its value is not followed.
        if reader.toks.get(next).is_some_and(|t| {
            t.start == reader.toks[next - 1].end && matches!(t.kind, Kind::LeftParen | Kind::Colon)
        }) {
            return (next, Operand::Unknown);
        }
        if search
            .counter
            .is_some_and(|c| c.eq_ignore_ascii_case(&name))
        {
            return (next, Operand::Row(name));
        }
        if WORDS.contains(&word.as_str()) {
            return (next, Operand::Fixed);
        }
        let qualified = name.contains('.');
        let own_field = |field: &str| {
            search
                .table
                .is_some_and(|t| t.field(&field.to_ascii_lowercase()).is_some())
        };
        // A variable hides a field of the same name.
        let variable = !qualified && self.variables.contains(&word);
        if !qualified && !variable && own_field(&word) {
            return (next, Operand::Fixed);
        }
        let at = Span {
            start: reader.toks[i].start,
            end: reader.toks[next - 1].end,
        };
        if let Some(r) = self.reference_within(at) {
            return (next, self.record(search, facts, r, name));
        }
        // A `CAN-FIND` reads a buffer of its own, which no reference names.
        if let Some((qualifier, field)) = name.rsplit_once('.')
            && qualifier.eq_ignore_ascii_case(&search.read.name)
            && own_field(field)
        {
            return (next, Operand::Fixed);
        }
        let untouched = variable && self.only_in_criteria(facts, word, &name);
        (
            next,
            if untouched {
                Operand::Fixed
            } else {
                Operand::Unknown
            },
        )
    }

    /// What a use of another record's buffer depends on, `name` as written.
    fn record(
        &self,
        search: &Search<'_>,
        facts: &LoopFacts,
        r: &Reference,
        name: String,
    ) -> Operand {
        if search.read.buffer == Some(r.buffer) {
            Operand::Fixed
        } else if positions(facts, r.buffer, search.read.at.start) {
            Operand::Row(name)
        } else if facts.changed.contains(&r.buffer) {
            Operand::Unknown
        } else {
            Operand::Fixed
        }
    }

    fn reference_within(&self, at: Span) -> Option<&'a Reference> {
        let refs = self.scopes.references();
        let from = refs.partition_point(|r| r.at.start < at.start);
        refs[from..].iter().find(|r| r.at.end <= at.end)
    }

    /// Whether the loop names the variable only in search criteria, which
    /// cannot assign it. `word` is `name` in lower case.
    fn only_in_criteria(&self, facts: &LoopFacts, word: String, name: &str) -> bool {
        let mut known = facts.criteria_only.borrow_mut();
        *known
            .entry(word)
            .or_insert_with(|| self.walk_for_criteria(facts, name))
    }

    fn walk_for_criteria(&self, facts: &LoopFacts, name: &str) -> bool {
        let toks = self.reader.toks;
        let from = toks.partition_point(|t| t.start < facts.span.start);
        (from..toks.len())
            .take_while(|&i| toks[i].start < facts.span.end)
            .filter(|&i| self.reader.is_name(i, name))
            .all(|i| facts.criteria.iter().any(|c| c.contains(&i)))
    }

    /// Whether the search gives the same answer on every pass: nothing in the
    /// loop writes its table or moves its buffer.
    fn repeats(&self, search: &Search<'_>, facts: &LoopFacts) -> bool {
        let read = search.read;
        let span = facts.span;
        let no_lock =
            read.kind == ReadKind::CanFind || matches!(read.lock, Lock::Explicit(LockMode::NoLock));
        let moves = matches!(search.find, Some(FindForm::Next | FindForm::Prev));
        if !no_lock || moves || facts.calls {
            return false;
        }
        let writes = within(self.scopes.updates(), span, |u| u.update.at.start)
            .iter()
            .any(|u| {
                u.update
                    .buffer
                    .is_none_or(|b| may_be_the_table(&self.scopes.buffer(b).table, &read.table))
            });
        let unknown_writes = within(self.scopes.write_unknowns(), span, |w| w.unknown.at.start);
        let shared_buffer = || {
            read.buffer
                .is_some_and(|b| positions(facts, b, read.at.start) || facts.changed.contains(&b))
        };
        !writes
            && unknown_writes.is_empty()
            && within(&self.dynamic, span, |&at| at).is_empty()
            && !shared_buffer()
    }
}

/// The part of `items`, which are in source order, that starts in `span`.
fn within<T>(items: &[T], span: Span, at: impl Fn(&T) -> u32) -> &[T] {
    debug_assert!(items.is_sorted_by_key(&at), "the items are in source order");
    let from = items.partition_point(|item| at(item) < span.start);
    let rest = &items[from..];
    &rest[..rest.partition_point(|item| at(item) < span.end)]
}

/// Whether a read of the loop, other than the one at `except`, moves `buffer`.
fn positions(facts: &LoopFacts, buffer: BufferId, except: u32) -> bool {
    facts
        .positioned
        .iter()
        .any(|&(b, at)| b == buffer && at != except)
}

/// Whether a write of `written` may change what a read of `read` finds. A table
/// that is not known may be the one that the search reads.
fn may_be_the_table(written: &Table, read: &Table) -> bool {
    match (written, read) {
        (Table::Database { id: a, .. }, Table::Database { id: b, .. }) => a == b,
        (Table::Ambiguous { .. } | Table::NotKnown { .. }, _) => true,
        _ => false,
    }
}

fn loop_facts(
    span: Span,
    scopes: &FileScopes,
    reader: &Reader<'_>,
    calls: &FileCalls,
) -> LoopFacts {
    let mut positioned = Vec::new();
    let mut criteria = Vec::new();
    for read in within(scopes.reads(), span, |r| r.at.start) {
        if let Some(buffer) = read.buffer {
            positioned.push((buffer, read.at.start));
        }
        if let Some(name) = reader.at(read.at.start)
            && let Some(range) = reader
                .phrase(name, span.end, read.kind == ReadKind::Find)
                .criteria
        {
            criteria.push(range);
        }
    }
    LoopFacts {
        span,
        changed: within(scopes.references(), span, |r| r.at.start)
            .iter()
            .filter(|r| r.write.is_some() || r.passed || r.opaque)
            .map(|r| r.buffer)
            .collect(),
        criteria_only: RefCell::default(),
        positioned,
        criteria,
        calls: calls.truncated || !within(&calls.sites, span, |c| c.at.start).is_empty(),
    }
}
