//! The default buffers of a schema of two or more databases: the collector
//! logs what it reads in source order, and the log drives [`Bindings`], which
//! gives the table of each record name at its place
//! (`docs/design/multi-database.md`, "Name resolution").

use oxabl_ast::{AstPools, Span, Statement, StatementKind as SK};
use oxabl_flow::{FileFlow, UnitId, UnitKind as FlowUnit};
use oxabl_lexer::Token;
use oxabl_schema::{
    Binding, Bindings, BlockKind, Buffer, Candidates, Cell, DatabaseScope, Lookup, LookupKey,
    LookupVia, NotKnownReason, Operand, Place, Qualifier, Schema, Spelling, StatementForm, TableId,
    TableOperand, TaintAt, TriggerEvent, UnitKind, Written, cell, range_operands, range_owner,
    spelling, statement_operands,
};
use rustc_hash::FxHashMap;
use smallvec::SmallVec;

use super::Resolver;
use crate::collect::{RawRef, What, fold, last_segment};
use crate::model::{BufferKind, InheritedKind, Table};

/// One thing the collector read, in source order.
pub(crate) enum Event<'a> {
    Statement(&'a Statement),
    EnterUnit(UnitId),
    /// The unit of the block of `ON <event> OF t`.
    EnterTrigger(UnitId, TriggerEvent),
    LeaveUnit,
    EnterBlock(BlockKind),
    LeaveBlock,
    EnterPreprocIf,
    LeavePreprocIf,
    /// A header record that has no reference: the `DO` of an `ON` statement.
    HeaderName {
        name: &'a str,
        form: StatementForm,
    },
    /// A name of `Collected::refs`. `place` is set where the collector knows
    /// the position and the AST or the operand reader does not.
    Reference {
        index: u32,
        place: Option<Operand>,
    },
    /// A table name of a statement whose names are no references of the model:
    /// it binds, and nothing else reads it.
    Name {
        name: &'a str,
        at: Span,
        place: Operand,
    },
    /// A record of `Collected::refs` that a block header names.
    Header {
        index: u32,
        form: StatementForm,
    },
    /// The table of a buffer of `Collected::buffers`.
    Definition(usize),
    /// The `LIKE` of a temp-table of `Collected::temp_tables`.
    Like(usize),
    /// The buffers of a query of `Collected::queries`.
    Query(usize),
    /// A `CAN-FIND`: its read and its buffer in `Collected::privates`.
    CanFind {
        read: usize,
        private: usize,
    },
    /// The table of `ON <event> OF t`, after the statement.
    OnTable {
        event: TriggerEvent,
        table: &'a str,
    },
    /// The table of a trigger, at the start of its block.
    OpenTrigger {
        event: TriggerEvent,
        table: &'a str,
    },
}

/// What the collector logs for the driver.
pub(crate) struct Log<'a> {
    pub events: Vec<Event<'a>>,
    pub pools: &'a AstPools,
    pub source: &'a str,
    pub tokens: &'a [Token],
    /// The ranges the parser dropped, sorted by start.
    pub dropped: &'a [Span],
    /// The parse failed somewhere.
    pub recovered: bool,
}

/// The table a reference means, and whether it names a field of it.
#[derive(Clone)]
pub(super) struct Answer {
    pub table: Table,
    pub field: bool,
    /// More than one table answers a bare word where a field may stand, so a
    /// field of a record in scope takes it.
    pub field_first: bool,
}

impl Answer {
    /// `bare` is the place of a name that is one word.
    fn new(table: Table, field: bool, bare: Option<Operand>) -> Self {
        let field_first =
            bare.is_some_and(Operand::takes_field) && matches!(table, Table::Ambiguous { .. });
        Answer {
            table,
            field,
            field_first,
        }
    }
}

/// The tables the log gave. A name of a buffer or temp-table, and a name of no
/// table, has no entry.
#[derive(Default)]
pub(super) struct Answers {
    /// By index into `Collected::refs`.
    pub refs: FxHashMap<usize, Answer>,
    /// By index into `Collected::buffers`.
    pub definitions: FxHashMap<usize, Table>,
    /// By index into `Collected::reads`.
    pub reads: FxHashMap<usize, Table>,
    /// By index into `Collected::privates`.
    pub privates: FxHashMap<usize, Table>,
    /// By index into `Collected::temp_tables`.
    pub likes: FxHashMap<usize, Table>,
    /// By index into `Collected::queries`, then by the place of the buffer.
    pub queries: FxHashMap<(usize, usize), Table>,
    /// The tables of the [`Event::Name`]s, by the offset of the name.
    #[cfg(feature = "test-names")]
    pub bound: Vec<(u32, Table)>,
    /// By the offset of an abbreviated table name.
    pub spellings: FxHashMap<u32, Spelling>,
    /// A statement had more operands than oxabl reads: its span.
    pub truncated: Vec<Span>,
}

struct Meant<'n> {
    table: Option<Table>,
    effect: Effect<'n>,
}

/// What a name does to the bindings.
enum Effect<'n> {
    Opens(Buffer<'n>),
    NotKnown(Written<'n>),
    Nothing,
}

/// The operands of the current statement that no reference has taken yet.
#[derive(Default)]
struct Pending<'a> {
    operands: SmallVec<[Option<TableOperand<'a>>; 4]>,
    by_start: FxHashMap<u32, usize>,
}

impl<'a> Pending<'a> {
    fn add(&mut self, operand: TableOperand<'a>) {
        self.by_start
            .insert(operand.span.start, self.operands.len());
        self.operands.push(Some(operand));
    }

    fn take(&mut self, start: u32) -> Option<Operand> {
        let at = self.by_start.remove(&start)?;
        self.operands[at].take().map(|o| o.place)
    }
}

struct Walk<'r, 'a> {
    resolver: &'r Resolver<'a>,
    schema: &'a Schema,
    log: &'r Log<'a>,
    flow: &'r FileFlow,
    bindings: Bindings,
    answers: Answers,
    units: SmallVec<[(UnitId, UnitKind); 4]>,
    pending: Pending<'a>,
    /// The form of the current statement.
    form: StatementForm,
    /// The dropped ranges read so far.
    read: Vec<Span>,
}

/// Replay `log`. `schema` has two or more databases.
pub(super) fn bind<'a>(
    resolver: &Resolver<'a>,
    schema: &'a Schema,
    log: &Log<'a>,
    flow: &FileFlow,
) -> Answers {
    assert!(schema.is_multi(), "one database binds by name");
    let mut walk = Walk {
        resolver,
        schema,
        log,
        flow,
        bindings: Bindings::new(),
        answers: Answers::default(),
        units: SmallVec::new(),
        pending: Pending::default(),
        form: StatementForm::Unmodelled,
        read: Vec::new(),
    };
    let ranges = walk.ranges();
    let class = log.events.iter().any(|e| {
        matches!(e, Event::Statement(s) if matches!(s.kind, SK::Class { .. } | SK::Interface { .. }))
    });
    let kind = if class {
        UnitKind::ClassBody
    } else {
        UnitKind::Main
    };
    walk.units.push((UnitId::from_index(0), kind));
    walk.bindings.enter_unit(kind, resolver.c.fragment);
    // A range that no statement holds: a parse that failed may leave one.
    debug_assert!(
        log.recovered || ranges.unowned.is_empty(),
        "a statement holds each dropped range of a whole parse"
    );
    for &range in &ranges.unowned {
        walk.read.push(range);
        for operand in range_operands(range, log.tokens, log.source).operands {
            walk.operand(StatementForm::Unmodelled, &operand);
        }
    }
    let mut statement = 0;
    for event in &log.events {
        walk.event(event, &ranges, &mut statement);
    }
    walk.flush();
    walk.bindings.leave_unit();
    walk.read.sort_unstable_by_key(|range| range.start);
    debug_assert_eq!(walk.read, log.dropped, "each dropped range is read once");
    walk.answers
}

/// The dropped ranges by the statement that reads them.
#[derive(Default)]
struct Ranges {
    /// By the number of the statement in the log.
    owned: FxHashMap<usize, SmallVec<[Span; 2]>>,
    unowned: Vec<Span>,
}

impl<'a> Walk<'_, 'a> {
    fn ranges(&self) -> Ranges {
        let mut out = Ranges::default();
        if self.log.dropped.is_empty() {
            return out;
        }
        let mut spans: Vec<(Span, usize)> = self
            .log
            .events
            .iter()
            .filter_map(|e| match e {
                Event::Statement(s) => Some(s.span),
                _ => None,
            })
            .enumerate()
            .map(|(number, span)| (span, number))
            .collect();
        spans.sort_by_key(|(span, _)| (span.start, std::cmp::Reverse(span.end)));
        let mut tree: Vec<(Span, Option<usize>)> = Vec::with_capacity(spans.len());
        let mut open: Vec<usize> = Vec::new();
        for (at, (span, _)) in spans.iter().enumerate() {
            while open.last().is_some_and(|&p| spans[p].0.end < span.end) {
                open.pop();
            }
            tree.push((*span, open.last().copied()));
            open.push(at);
        }
        for &range in self.log.dropped {
            match range_owner(&tree, range) {
                Some(at) => out.owned.entry(spans[at].1).or_default().push(range),
                None => out.unowned.push(range),
            }
        }
        out
    }

    fn unit(&self) -> UnitId {
        self.units[self.units.len() - 1].0
    }

    fn event(&mut self, event: &Event<'a>, ranges: &Ranges, statement: &mut usize) {
        match *event {
            Event::Statement(s) => {
                self.flush();
                let number = *statement;
                *statement += 1;
                let owned = ranges.owned.get(&number).map_or(&[][..], |r| r.as_slice());
                self.statement(s, owned);
            }
            Event::EnterUnit(unit) => self.enter(unit, self.kind_of(unit)),
            Event::EnterTrigger(unit, event) => {
                let kind = match event {
                    TriggerEvent::Assign => UnitKind::FieldTrigger,
                    _ => UnitKind::TableTrigger,
                };
                self.enter(unit, kind);
            }
            Event::LeaveUnit => {
                self.flush();
                self.units.pop();
                self.bindings.leave_unit();
            }
            // The operands of the block statement follow its header records.
            Event::EnterBlock(kind) => self.bindings.enter_block(kind),
            Event::LeaveBlock => {
                self.flush();
                self.bindings.leave_block();
            }
            Event::EnterPreprocIf => {
                self.flush();
                self.bindings.enter_preproc_if();
            }
            Event::LeavePreprocIf => {
                self.flush();
                self.bindings.leave_preproc_if();
            }
            Event::Reference { index, place } => self.reference(index, place),
            Event::Header { index, form } => self.header(index, form),
            Event::Name { name, at, place } => self.name(name, at, place),
            Event::HeaderName { name, form } => {
                if let Some(meant) = self.record(name) {
                    self.open_header(form, meant.effect);
                }
            }
            Event::Definition(index) => self.definition(index),
            Event::Like(index) => self.like(index),
            Event::Query(index) => self.query(index),
            Event::CanFind { read, private } => self.can_find(read, private),
            Event::OnTable { event, table } => {
                if let Some(meant) = self.record(table) {
                    self.apply(StatementForm::On, Operand::Event(event), meant.effect);
                }
            }
            Event::OpenTrigger { event, table } => {
                let Some(meant) = self.record(table) else {
                    return;
                };
                match meant.effect {
                    Effect::Opens(buffer) => {
                        self.bindings.open_event_table(self.schema, event, buffer);
                    }
                    Effect::NotKnown(written) => {
                        self.bindings
                            .taint_written(self.schema, written, TaintAt::Statement);
                    }
                    Effect::Nothing => {}
                }
            }
        }
    }

    fn enter(&mut self, unit: UnitId, kind: UnitKind) {
        self.flush();
        self.units.push((unit, kind));
        self.bindings.enter_unit(kind, false);
    }

    fn statement(&mut self, s: &'a Statement, ranges: &[Span]) {
        self.bindings.begin_statement();
        debug_assert!(
            ranges
                .iter()
                .all(|r| s.span.start <= r.start && r.end <= s.span.end),
            "a statement reads the dropped ranges inside it"
        );
        self.read.extend_from_slice(ranges);
        let log = self.log;
        let form = StatementForm::of(s, log.tokens);
        self.form = form;
        let read = statement_operands(s, &log.pools.stmts, ranges, log.tokens, log.source);
        if read.truncated {
            self.bindings.give_up();
            self.answers.truncated.push(s.span);
        }
        for operand in read.operands {
            self.pending.add(operand);
        }
    }

    /// Read the operands that no reference took.
    fn flush(&mut self) {
        if self.pending.operands.is_empty() {
            return;
        }
        let pending = std::mem::take(&mut self.pending);
        let form = self.form;
        for operand in pending.operands.into_iter().flatten() {
            self.operand(form, &operand);
        }
    }

    fn operand(&mut self, form: StatementForm, operand: &TableOperand<'_>) {
        let words: SmallVec<[&str; 3]> = operand.written.split('.').collect();
        let meant = match (operand.place, words.len()) {
            (Operand::Record, 1 | 2) => self.record(&operand.written),
            (_, 1) => self.word(&operand.written),
            (_, 2) => {
                let chain = is_chain_link(self.log.source, operand.span);
                self.two_part(words[0], words[1], chain)
                    .map(|(meant, _)| meant)
            }
            (_, 3) => operand
                .written
                .rsplit_once('.')
                .and_then(|(table, _)| self.record(table)),
            _ => None,
        };
        if let Some(meant) = meant {
            self.apply(form, operand.place, meant.effect);
        }
    }

    fn apply(&mut self, form: StatementForm, place: Operand, effect: Effect<'_>) {
        match effect {
            Effect::Opens(buffer) => {
                self.bindings.reference(self.schema, form, place, buffer);
            }
            Effect::NotKnown(written) => {
                let kind = self.units[self.units.len() - 1].1;
                if matches!(cell(form, place, kind), Cell::Open | Cell::Taint) {
                    self.bindings
                        .taint_written(self.schema, written, TaintAt::Statement);
                }
            }
            Effect::Nothing => {}
        }
    }

    /// The name in a record position.
    fn record<'n>(&self, name: &'n str) -> Option<Meant<'n>> {
        meant(
            self.resolver,
            self.schema,
            &self.bindings,
            name,
            self.unit(),
        )
    }

    /// One word where a field may stand: a record only if a table answers it.
    fn word<'n>(&self, name: &'n str) -> Option<Meant<'n>> {
        if reserved_abbreviation(self.schema, name) {
            return None;
        }
        let atom = oxabl_schema::fold_atom(name);
        let bound = self.bindings.lookup(name, self.schema).binding != Binding::None;
        let answer = self.schema.lookup_table(&atom, DatabaseScope::Any);
        if !bound && answer.lookup == Lookup::None {
            return None;
        }
        self.record(name)
    }

    /// `x.y` where a field may stand ("A two-part name in a field position"):
    /// the record it means, and whether it is a field of that record.
    fn two_part<'n>(&self, x: &'n str, y: &'n str, chain: bool) -> Option<(Meant<'n>, bool)> {
        let schema = self.schema;
        let atom = oxabl_schema::fold_atom(y);
        if let Some(database) = schema.database_named(&oxabl_schema::fold_atom(x)) {
            if schema
                .lookup_table(&atom, DatabaseScope::In(database))
                .lookup
                != Lookup::None
            {
                return Some((qualified(schema, x, y), false));
            }
            let (candidates, _) = schema.table_candidates(&atom);
            let here: Candidates<TableId> = candidates
                .iter()
                .copied()
                .filter(|&id| schema.database_of(id) == database)
                .collect();
            if here.len() > 1 {
                let key = schema.lookup_table(&atom, DatabaseScope::In(database)).key;
                let reason = NotKnownReason::FieldPositionAbbreviation;
                let written = after_qualifier(y, reason);
                return Some((not_known(schema, written, here, key), false));
            }
        }
        if self.resolver.privates_name(x) {
            return None;
        }
        if self.in_scope(x) {
            return None;
        }
        if let Some(meant) = self.word(x) {
            return Some((meant, true));
        }
        // A database with no file may hold a table of any name.
        if schema.database_named(&oxabl_schema::fold_atom(x)).is_some()
            && schema.a_database_has_no_file()
        {
            return self.record(x).map(|meant| (meant, true));
        }
        // `x` may be an alias of a database that nothing declares, unless the
        // name is a part of a package path.
        if !chain
            && schema.database_named(&oxabl_schema::fold_atom(x)).is_none()
            && !self.resolver.is_variable(&fold(x), self.unit())
        {
            let answer = schema.lookup_table(&atom, DatabaseScope::Any);
            let (candidates, _) = schema.table_candidates(&atom);
            // A database with no file may hold a table of any name.
            if !candidates.is_empty() || answer.no_file {
                let reason = NotKnownReason::UnknownQualifier;
                let written = after_qualifier(y, reason);
                let meant = not_known(schema, written, candidates, answer.key);
                return Some((meant, false));
            }
        }
        None
    }

    fn in_scope(&self, name: &str) -> bool {
        in_scope(self.resolver, &fold(name), self.unit())
    }

    /// The text of a reference as written, and its place in the statement.
    fn name_of(&self, r: &'a RawRef) -> &'a str {
        match &r.what {
            What::Buffer(name) => name,
            What::Dotted(_) | What::Bare { .. } => {
                &self.log.source[r.at.start as usize..r.at.end as usize]
            }
        }
    }

    fn reference(&mut self, index: u32, place: Option<Operand>) {
        let r = &self.resolver.c.refs[index as usize];
        let read = self.pending.take(r.at.start);
        let form = self.form;
        let written = self.name_of(r);
        let unit = self.unit();
        let privates = self.resolver.privates(r);
        let words: SmallVec<[&str; 3]> = written.split('.').collect();
        let (meant, field, default_place) = match &r.what {
            What::Buffer(_) => (self.record(written), false, Operand::Record),
            What::Bare { word, .. } => {
                if privates.contains(&&**word) || self.resolver.is_variable(word, unit) {
                    return;
                }
                (self.word(written), false, Operand::Field)
            }
            What::Dotted(folded) => {
                let qualifier = match folded.len() {
                    2 => &folded[0],
                    3 => &folded[1],
                    _ => return,
                };
                let database = (folded.len() == 3).then(|| &*folded[0]);
                let private = self
                    .resolver
                    .private_shadows(r, database, qualifier, &self.answers);
                if private {
                    return;
                }
                let chain = is_chain_link(self.log.source, r.at);
                match words[..] {
                    // A package path, or a member of a name: only its first
                    // word may be a record.
                    [q, _, _]
                        if chain
                            && self
                                .schema
                                .database_named(&oxabl_schema::fold_atom(q))
                                .is_none() =>
                    {
                        self.path_head(index, q, read.or(place));
                        return;
                    }
                    [x, y] => match self.two_part(x, y, chain) {
                        Some((meant, field)) => (Some(meant), field, Operand::Field),
                        None => return,
                    },
                    [q, t, _] => (Some(qualified(self.schema, q, t)), true, Operand::Field),
                    _ => return,
                }
            }
        };
        let Some(meant) = meant else {
            return;
        };
        let mut place = read.or(place).unwrap_or(default_place);
        if form == StatementForm::Run && place == Operand::Field {
            place = Operand::FieldArgument;
        }
        if let Some(table) = &meant.table {
            let at = match (&r.what, words.len()) {
                // A field follows the record.
                (What::Dotted(_), length) => length - 1 - usize::from(field),
                _ => words.len() - 1,
            };
            let before: usize = words[..at].iter().map(|w| w.len() + 1).sum();
            self.spell(table, words[at], r.at.start, before);
        }
        self.apply(form, place, meant.effect);
        if let Some(table) = meant.table {
            let bare = matches!(r.what, What::Bare { .. });
            let answer = Answer::new(table, field, bare.then_some(place));
            self.answers.refs.insert(index as usize, answer);
        }
    }

    /// The record `head` of a package path, or of a member of a name.
    fn path_head(&mut self, index: u32, head: &'a str, place: Option<Operand>) {
        let start = self.resolver.c.refs[index as usize].at.start;
        let hidden = self.schema.a_database_has_no_file();
        let meant = self
            .word(head)
            .or_else(|| hidden.then(|| self.record(head)).flatten());
        let Some(meant) = meant else {
            return;
        };
        if let Some(table) = &meant.table {
            self.spell(table, head, start, 0);
        }
        self.apply(self.form, place.unwrap_or(Operand::Field), meant.effect);
        if let Some(table) = meant.table {
            let answer = Answer::new(table, false, None);
            self.answers.refs.insert(index as usize, answer);
        }
    }

    /// Note how to write the full name of `table`, which the code abbreviates
    /// as `written`, `before` bytes after `start`.
    fn spell(&mut self, table: &Table, written: &str, start: u32, before: usize) {
        let Table::Database { id, name, .. } = table else {
            return;
        };
        if written.len() >= name.len() {
            return;
        }
        let Ok(before) = u32::try_from(before) else {
            return;
        };
        let (resolver, unit) = (self.resolver, self.unit());
        let hidden = resolver.opaque || resolver.c.fragment;
        let in_scope = |name: &str| hidden || in_scope(resolver, name, unit);
        let place = Place {
            bindings: &self.bindings,
            in_scope: &in_scope,
        };
        let spelling = spelling(self.schema, *id, &place);
        self.answers.spellings.insert(start + before, spelling);
    }

    /// [`spell`](Self::spell) for a name in a record position, at `start`.
    fn spell_record(&mut self, table: &Table, name: &str, start: u32) {
        let before = name.rfind('.').map_or(0, |at| at + 1);
        self.spell(table, &name[before..], start, before);
    }

    /// [`Event::Name`].
    fn name(&mut self, written: &'a str, at: Span, place: Operand) {
        let words: SmallVec<[&str; 3]> = written.split('.').collect();
        let record = matches!(
            place,
            Operand::Record
                | Operand::Available
                | Operand::MarkedFunction
                | Operand::RecordFunction
                | Operand::BufferGroupFunction
        );
        let meant = match (place, words.len()) {
            (_, 1 | 2) if record => self.record(written),
            (_, 1) if !self.resolver.is_variable(&fold(written), self.unit()) => self.word(written),
            (_, 2) => {
                let chain = is_chain_link(self.log.source, at);
                self.two_part(words[0], words[1], chain)
                    .map(|(meant, _)| meant)
            }
            (_, 3) => written
                .rsplit_once('.')
                .and_then(|(table, _)| self.record(table)),
            _ => None,
        };
        let Some(meant) = meant else {
            return;
        };
        self.apply(self.form, place, meant.effect);
        #[cfg(feature = "test-names")]
        if let Some(table) = meant.table {
            self.answers.bound.push((at.start, table));
        }
        #[cfg(not(feature = "test-names"))]
        let _ = at;
    }

    fn header(&mut self, index: u32, form: StatementForm) {
        let r = &self.resolver.c.refs[index as usize];
        self.pending.take(r.at.start);
        let written = self.name_of(r);
        let Some(meant) = self.record(written) else {
            return;
        };
        if let Some(table) = &meant.table {
            self.spell_record(table, written, r.at.start);
        }
        self.open_header(form, meant.effect);
        if let Some(table) = meant.table {
            let answer = Answer::new(table, false, None);
            self.answers.refs.insert(index as usize, answer);
        }
    }

    fn open_header(&mut self, form: StatementForm, effect: Effect<'_>) {
        match effect {
            Effect::Opens(buffer) => self.bindings.header(self.schema, form, buffer),
            Effect::NotKnown(written) => {
                self.bindings
                    .taint_written(self.schema, written, TaintAt::Header);
            }
            Effect::Nothing => {}
        }
    }

    /// `DEFINE BUFFER b FOR t`, and the buffers of a trigger. `t` is a table,
    /// never a buffer.
    fn definition(&mut self, index: usize) {
        let d = &self.resolver.c.buffers[index];
        // A header parameter has no statement of its own.
        let form = match d.kind {
            BufferKind::Parameter => StatementForm::DefineParameter,
            _ => StatementForm::DefineBuffer,
        };
        self.pending.take(d.at.start);
        if d.temp_table {
            return;
        }
        let key = fold(last_segment(&d.table));
        // A temp-table, of the file or of a superclass, takes the name first.
        let inherited = self.resolver.inherited.get(key.as_str());
        let temp_table = self.resolver.temp_table_in(&key, d.unit).is_some()
            || inherited.is_some_and(|r| r.kind == InheritedKind::TempTable);
        if !d.table.contains('.') && temp_table {
            return;
        }
        let meant = match d.table.split_once('.') {
            Some((q, t)) => qualified(self.schema, q, t),
            None => unbound(self.resolver, self.schema, &self.bindings, &d.table),
        };
        if let Some(table) = &meant.table {
            self.spell_record(table, &d.table, d.table_at.start);
        }
        if d.kind != BufferKind::Trigger {
            self.apply(form, Operand::Record, meant.effect);
        }
        if let Some(table) = meant.table {
            self.answers.definitions.insert(index, table);
        }
    }

    fn can_find(&mut self, index: usize, private: usize) {
        let read = &self.resolver.c.reads[index];
        self.pending.take(read.at.start);
        let Some(meant) = self.record(&read.name) else {
            return;
        };
        // `CAN-FIND` binds nothing: its cell is `none` in every unit.
        if let Some(table) = meant.table {
            self.spell_record(&table, &read.name, read.at.start);
            self.answers.privates.insert(private, table.clone());
            self.answers.reads.insert(index, table);
        }
    }

    /// The `LIKE` of a temp-table, which binds nothing. It skips a
    /// `DEFINE BUFFER` name and the temp-table that it defines.
    fn like(&mut self, index: usize) {
        let temp_table = &self.resolver.c.temp_tables[index];
        let Some(like) = &temp_table.like else {
            return;
        };
        let other = self.resolver.temp_table_in(like, temp_table.unit);
        if !like.contains('.') && other.is_some_and(|other| other != index) {
            return;
        }
        let meant = match like.split_once('.') {
            Some((q, t)) => qualified(self.schema, q, t),
            None => unbound(self.resolver, self.schema, &self.bindings, like),
        };
        if let Some(table) = meant.table {
            self.answers.likes.insert(index, table);
        }
    }

    /// The buffers of `DEFINE QUERY` and `OPEN QUERY`, for the `GET`s that
    /// read them elsewhere. The operands of the statement bind them.
    fn query(&mut self, index: usize) {
        let query = &self.resolver.c.queries[index];
        for (place, name) in query.buffers.iter().enumerate() {
            let table = self.record(name).and_then(|meant| meant.table);
            if let Some(table) = table {
                self.answers.queries.insert((index, place), table);
            }
        }
    }

    fn kind_of(&self, unit: UnitId) -> UnitKind {
        let cfg = self.flow.unit(unit);
        match cfg.unit().kind {
            FlowUnit::Main | FlowUnit::DbTrigger => UnitKind::Main,
            FlowUnit::Procedure => UnitKind::Procedure,
            FlowUnit::Function => UnitKind::Function,
            FlowUnit::Method => UnitKind::Method,
            FlowUnit::Constructor => UnitKind::Constructor,
            FlowUnit::Destructor => UnitKind::Destructor,
            FlowUnit::PropertyGet => UnitKind::GetAccessor,
            FlowUnit::PropertySet => UnitKind::SetAccessor,
            FlowUnit::Trigger => UnitKind::UiTrigger,
        }
    }
}

fn in_scope(resolver: &Resolver, key: &str, unit: UnitId) -> bool {
    resolver.find(&resolver.defined, key, unit).is_some()
        || resolver.temp_table_in(key, unit).is_some()
        || resolver.inherited.contains_key(key)
}

/// Whether a member or another name follows `span`: the name is a part of a
/// longer chain, such as a package path.
fn is_chain_link(source: &str, span: Span) -> bool {
    let mut rest = source.get(span.end as usize..).unwrap_or_default().chars();
    matches!(rest.next(), Some('.' | ':'))
        && rest.next().is_some_and(|c| c.is_alphabetic() || c == '_')
}

/// What the record name `name` means in `unit`; `None` when a buffer or
/// temp-table of the file or of a superclass has the name.
fn meant<'n>(
    resolver: &Resolver,
    schema: &Schema,
    bindings: &Bindings,
    name: &'n str,
    unit: UnitId,
) -> Option<Meant<'n>> {
    if let Some((qualifier, table)) = name.split_once('.') {
        return Some(qualified(schema, qualifier, table));
    }
    if in_scope(resolver, &fold(name), unit) {
        return None;
    }
    Some(unbound(resolver, schema, bindings, name))
}

/// Steps 3 and 4 for an unqualified name that no buffer or temp-table has.
fn unbound<'n>(
    resolver: &Resolver,
    schema: &Schema,
    bindings: &Bindings,
    name: &'n str,
) -> Meant<'n> {
    let atom = oxabl_schema::fold_atom(name);
    let answer = schema.lookup_table(&atom, DatabaseScope::Any);
    // What may hide a buffer of the name that two tables answer (MB17).
    let hidden = if resolver.opaque {
        Some(NotKnownReason::UnreadBase)
    } else if resolver.c.fragment {
        Some(NotKnownReason::Fragment)
    } else {
        None
    };
    match bindings.lookup(name, schema).binding {
        // The database with no file may hold the name of an abbreviation, and
        // the exact name takes it from the binding.
        Binding::Bound(id)
            if schema.a_database_has_no_file() && schema.tables_named(&atom).is_empty() =>
        {
            let candidates = Candidates::from_slice(&[id]);
            let written = unqualified(name, NotKnownReason::NoFile);
            not_known(schema, written, candidates, answer.key)
        }
        Binding::Bound(id) => {
            let buffer = Buffer {
                table: id,
                written: name,
                qualifier: Qualifier::None,
            };
            one(schema, buffer, answer.key, false)
        }
        Binding::Many(candidates) => match hidden.or_else(|| {
            // The database with no file may hold the name of an abbreviation.
            (schema.a_database_has_no_file() && schema.tables_named(&atom).len() < 2)
                .then_some(NotKnownReason::NoFile)
        }) {
            Some(reason) => {
                let written = unqualified(name, reason);
                not_known(schema, written, candidates, answer.key)
            }
            None => ambiguous(name, candidates, answer.key),
        },
        Binding::Unknown => {
            let (candidates, _) = schema.table_candidates(&atom);
            let written = unqualified(name, NotKnownReason::Binding);
            not_known(schema, written, candidates, answer.key)
        }
        Binding::None => by_schema(schema, name, answer, hidden),
    }
}

/// The table of a name where no binding state applies: step 1, or step 4.
pub(super) fn schema_answer(schema: &Schema, name: &str) -> Option<Table> {
    match name.split_once('.') {
        Some((qualifier, table)) => qualified(schema, qualifier, table).table,
        None => {
            let atom = oxabl_schema::fold_atom(name);
            let answer = schema.lookup_table(&atom, DatabaseScope::Any);
            by_schema(schema, name, answer, None).table
        }
    }
}

/// The name that no buffer binds (step 4).
fn by_schema<'n>(
    schema: &Schema,
    name: &'n str,
    answer: oxabl_schema::TableAnswer,
    hidden: Option<NotKnownReason>,
) -> Meant<'n> {
    let key = answer.key;
    let exact = !schema
        .tables_named(&oxabl_schema::fold_atom(name))
        .is_empty();
    match answer.lookup {
        Lookup::One(id) if answer.no_file && !exact => {
            let candidates = Candidates::from_slice(&[id]);
            let written = unqualified(name, NotKnownReason::NoFile);
            not_known(schema, written, candidates, key)
        }
        Lookup::One(id) => {
            let buffer = Buffer {
                table: id,
                written: name,
                qualifier: Qualifier::None,
            };
            one(schema, buffer, key, answer.no_file)
        }
        // Two exact names are refused whatever a database with no file holds.
        // An abbreviation may be the exact name of a table of that database.
        Lookup::Ambiguous { candidates, .. } => match hidden.or_else(|| {
            (answer.no_file && schema.tables_named(&oxabl_schema::fold_atom(name)).len() < 2)
                .then_some(NotKnownReason::NoFile)
        }) {
            Some(reason) => not_known(schema, unqualified(name, reason), candidates, key),
            None => ambiguous(name, candidates, key),
        },
        Lookup::NotKnown {
            candidates, reason, ..
        } => not_known(schema, unqualified(name, reason), candidates, key),
        Lookup::None if answer.no_file => {
            let written = unqualified(name, NotKnownReason::NoFile);
            not_known(schema, written, Candidates::new(), key)
        }
        Lookup::None => Meant {
            table: None,
            effect: Effect::Nothing,
        },
    }
}

/// `qualifier.table` in a record position (step 1).
fn qualified<'n>(schema: &Schema, qualifier: &'n str, table: &'n str) -> Meant<'n> {
    let atom = oxabl_schema::fold_atom(table);
    let database = schema.database_named(&oxabl_schema::fold_atom(qualifier));
    let scope = database.map_or(DatabaseScope::Any, DatabaseScope::In);
    let answer = schema.lookup_table(&atom, scope);
    let Some(database) = database else {
        let (candidates, _) = schema.table_candidates(&atom);
        let written = after_qualifier(table, NotKnownReason::UnknownQualifier);
        return not_known(schema, written, candidates, answer.key);
    };
    let folded = oxabl_schema::fold_atom(qualifier);
    let mut key = answer.key;
    key.via = schema.lookup_via(&folded, database);
    let written_qualifier = match key.via {
        None => Qualifier::Logical,
        Some(LookupVia::DictDb) => Qualifier::DictDb,
        Some(LookupVia::Alias) => Qualifier::Alias(qualifier),
    };
    match answer.lookup {
        Lookup::One(id) if !answer.no_file => {
            let buffer = Buffer {
                table: id,
                written: table,
                qualifier: written_qualifier,
            };
            one(schema, buffer, key, false)
        }
        _ if answer.no_file => {
            let written = after_qualifier(table, NotKnownReason::NoFileQualifier);
            not_known(schema, written, Candidates::new(), key)
        }
        _ => Meant {
            table: Some(Table::Unknown(table.to_string())),
            effect: Effect::Nothing,
        },
    }
}

fn one<'n>(schema: &Schema, buffer: Buffer<'n>, key: LookupKey, no_file: bool) -> Meant<'n> {
    let id = buffer.table;
    let database = &schema.databases()[schema.database_of(id).index()];
    let table = schema.get_by_id(id).map(|t| Table::Database {
        name: t.display_name.clone(),
        database: Some(database.display_name.clone()),
        id,
        key,
        no_file,
    });
    Meant {
        table,
        effect: Effect::Opens(buffer),
    }
}

/// Whether `word` is a reserved word of ABL that no table has for its whole
/// name. It abbreviates none: the `LEAVE` of `UNDO, LEAVE` is an action, also
/// beside a table `leave-rate`.
pub(super) fn reserved_abbreviation(schema: &Schema, word: &str) -> bool {
    if !oxabl_lexer::is_reserved_keyword(word) {
        return false;
    }
    let (candidates, _) = schema.table_candidates(&oxabl_schema::fold_atom(word));
    candidates
        .iter()
        .filter_map(|&id| schema.get_by_id(id))
        .all(|table| !table.display_name.eq_ignore_ascii_case(word))
}

/// The compiler refuses the statement, so it binds nothing.
fn ambiguous<'n>(name: &str, candidates: Candidates<TableId>, key: LookupKey) -> Meant<'n> {
    Meant {
        table: Some(Table::Ambiguous {
            name: name.to_string(),
            candidates,
            key,
        }),
        effect: Effect::Nothing,
    }
}

fn unqualified(table: &str, reason: NotKnownReason) -> Written<'_> {
    Written {
        table,
        qualified: false,
        reason,
    }
}

fn after_qualifier(table: &str, reason: NotKnownReason) -> Written<'_> {
    Written {
        table,
        qualified: true,
        reason,
    }
}

fn not_known<'n>(
    schema: &Schema,
    written: Written<'n>,
    candidates: Candidates<TableId>,
    key: LookupKey,
) -> Meant<'n> {
    assert!(schema.is_multi(), "one database gives an unknown table");
    Meant {
        table: Some(Table::NotKnown {
            name: written.table.to_string(),
            candidates,
            reason: written.reason,
            key,
        }),
        effect: Effect::NotKnown(written),
    }
}
