//! The walk: definitions, buffer references, record reads and update events,
//! with the unit and block each one is in. Names are resolved later
//! ([`crate::resolve`]), once every definition of the file is known.

use oxabl_ast::{
    AstPools, BufferTarget, CreateTarget, DbTriggerEvent, ExprId, ExpressionKind as EK,
    HeaderStrength, NodeId, OnAction, OnKind, ParameterType, RunTarget, Span, Statement,
    StatementKind as SK, StmtList, StreamOperation, StreamTarget, TriggerReferencing,
};
use oxabl_flow::{BlockId, Cfg, FileFlow, UnitId, UnitKind};
use oxabl_lexer::{Kind, Token as LexToken, is_callable_kind};
use oxabl_schema::{
    BlockKind as Binder, Operand, StatementForm, TriggerEvent, record_function_operand,
};
use rustc_hash::FxHashMap;
use smallvec::SmallVec;

use crate::ScopeOptions;
use crate::model::{BufferKind, LockMode, ReadKind, UnknownReason, UpdateKind};
use crate::resolve::Event;

/// Lowercase ASCII copy of a name, the key of every lookup.
pub(crate) fn fold(s: &str) -> String {
    s.to_ascii_lowercase()
}

/// A name folded to lowercase ASCII, held inline when it is short: the words
/// of a reference, made without a heap allocation for most names.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct Folded(SmallVec<[u8; 32]>);

impl Folded {
    pub(crate) fn new(s: &str) -> Self {
        let mut folded = SmallVec::from_slice(s.as_bytes());
        folded.make_ascii_lowercase();
        Folded(folded)
    }
}

impl std::ops::Deref for Folded {
    type Target = str;

    fn deref(&self) -> &str {
        // ASCII folding keeps the bytes valid UTF-8.
        std::str::from_utf8(&self.0).unwrap_or("")
    }
}

/// How a reference uses its buffer.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Role {
    Strong,
    Weak,
    Free,
}

/// What a reference names, before resolution.
#[derive(Debug, Clone)]
pub(crate) enum What {
    /// A buffer position (`FIND b`, `FOR EACH b`, `CREATE b`): the name is a
    /// buffer, possibly database-qualified.
    Buffer(String),
    /// Dotted words in an expression: `b.f`, `db.t`, `db.t.f` (folded).
    Dotted(SmallVec<[Folded; 3]>),
    /// A bare word in an expression (folded): a buffer, a field, a variable
    /// or something else. A word the lexer reads as a keyword is a field only
    /// by its exact name, never as an abbreviation.
    Bare { word: Folded, keyword: bool },
}

/// The record phrases a bare field of a statement resolves against first.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Phrase {
    /// A reference of the statement (by index).
    Ref(u32),
    /// The private buffer of a `CAN-FIND` (index into `Collected::privates`).
    Private(u32),
}

/// Where a bare field looks for its buffer.
#[derive(Debug, Clone, Default)]
pub(crate) struct Context {
    pub phrase: SmallVec<[Phrase; 2]>,
    /// The enclosing `FOR`, `DO FOR`, `REPEAT FOR` and `PRESELECT` blocks of
    /// the unit, innermost first.
    pub enclosing: SmallVec<[BlockId; 4]>,
}

/// The form of the statement a reference is in, for transactions.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Form {
    /// A statement the model reads fully.
    Known,
    /// A skipped statement of a form the model does not know: a database
    /// buffer it names makes the block's transaction Unknown.
    UnknownSkipped,
}

#[derive(Debug, Clone)]
pub(crate) struct RawRef {
    pub unit: UnitId,
    pub block: BlockId,
    /// A reference in the header of this block: it is in the block when it
    /// names one of the block's own buffers, else in `block`.
    pub header_of: Option<BlockId>,
    pub at: Span,
    pub role: Role,
    pub what: What,
    pub write: Option<UpdateKind>,
    /// `BUFFER b` passed to a call, which may change the record.
    pub passed: bool,
    /// The position takes a record and no field, as after `BUFFER`.
    pub record: bool,
    pub form: Form,
    /// Where the statement starts.
    pub origin: u32,
    pub context: u32,
    /// The statement of a reference that a token scan found.
    pub stmt: Option<NodeId>,
}

// A walk keeps one for each record reference until they are resolved.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<RawRef>() <= 184);

#[derive(Debug, Clone)]
pub(crate) struct RawRead {
    pub unit: UnitId,
    pub block: BlockId,
    pub stmt: NodeId,
    pub kind: ReadKind,
    pub name: String,
    pub at: Span,
    pub lock: Option<LockMode>,
    pub target: ReadTarget,
    /// For `OPEN QUERY` and `GET`, the query (folded).
    pub query: Option<String>,
    /// Text the file does not show may stand where a lock phrase would.
    pub hidden: bool,
    /// The statement's start up to where a lock phrase goes, when that place
    /// is known and the file shows the text there.
    pub phrase: Option<Span>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) enum ReadTarget {
    /// The reference of the phrase.
    Ref(u32),
    /// The private buffer of a `CAN-FIND`.
    Private,
    /// The buffers of a query, by its position in `Collected::query_uses`.
    Query(u32),
}

#[derive(Debug, Clone)]
pub(crate) struct RawUnknown {
    pub unit: UnitId,
    pub block: BlockId,
    pub reason: UnknownReason,
    pub at: Span,
    /// Whether it also makes the scopes of the unit's buffers Unknown.
    pub scopes: bool,
}

#[derive(Debug, Clone)]
pub(crate) struct DefBuffer {
    pub name: String,
    pub unit: UnitId,
    pub kind: BufferKind,
    /// The table as written.
    pub table: String,
    /// `FOR TEMP-TABLE tt`.
    pub temp_table: bool,
    pub at: Span,
    pub table_at: Span,
}

#[derive(Debug, Clone)]
pub(crate) struct DefTempTable {
    pub name: String,
    pub unit: UnitId,
    pub no_undo: bool,
    /// Folded field names.
    pub fields: Vec<String>,
    /// `LIKE t`, folded.
    pub like: Option<String>,
    /// Where the name after `LIKE` starts.
    pub like_at: u32,
}

/// A query and the buffers it reads, by name.
#[derive(Debug, Clone)]
pub(crate) struct Query {
    pub unit: UnitId,
    pub name: String,
    pub buffers: SmallVec<[String; 2]>,
}

#[derive(Debug, Default)]
pub(crate) struct Collected {
    pub refs: Vec<RawRef>,
    pub contexts: Vec<Context>,
    pub reads: Vec<RawRead>,
    pub unknowns: Vec<RawUnknown>,
    pub buffers: Vec<DefBuffer>,
    pub temp_tables: Vec<DefTempTable>,
    /// `(unit, folded name)` of every variable, parameter and property.
    pub variables: Vec<(UnitId, String)>,
    /// Folded names of the `CAN-FIND` buffers, with their unit.
    pub privates: Vec<(UnitId, String)>,
    pub queries: Vec<Query>,
    /// Every `RUN`: its unit, its block and where it starts.
    pub runs: Vec<(UnitId, BlockId, u32)>,
    /// `(unit, folded name)` of the query each `GET` reads.
    pub query_uses: Vec<(UnitId, String)>,
    /// Block statements whose header names buffers: `(unit, block)` to the
    /// references of the header's own phrases (strong, weak).
    pub block_phrases: FxHashMap<(UnitId, BlockId), SmallVec<[u32; 2]>>,
    /// The source is an include file checked alone: the includer may define
    /// names it does not show.
    pub fragment: bool,
    /// An include did not arrive: the text it held may define a temp-table or
    /// buffer of any name.
    pub lost_include: bool,
    /// The parser recovered from an error, so a definition may be skipped.
    pub recovered: bool,
}

/// A token without its value: what the scans need, cheap to copy.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Token {
    pub kind: Kind,
    pub start: usize,
    pub end: usize,
}

/// The significant tokens of the analysed text: the lexer's, without
/// comments.
fn significant(tokens: &[LexToken]) -> Vec<Token> {
    let mut out = Vec::with_capacity(tokens.len());
    out.extend(
        tokens
            .iter()
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
            .map(|t| Token {
                kind: t.kind,
                start: t.start as usize,
                end: t.end as usize,
            }),
    );
    out
}

/// `events` gets the log of a schema of two or more databases.
pub(crate) fn collect<'a>(
    program: StmtList,
    pools: &'a AstPools,
    source: &'a str,
    tokens: &[LexToken],
    flow: &'a FileFlow,
    options: &ScopeOptions<'a>,
    events: Option<&mut Vec<Event<'a>>>,
) -> Collected {
    let mut units_of: FxHashMap<NodeId, SmallVec<[UnitId; 2]>> = FxHashMap::default();
    for cfg in flow.units().iter().skip(1) {
        units_of.entry(cfg.unit().stmt).or_default().push(cfg.id());
    }
    let mut c = Collector {
        pools,
        src: source,
        tokens: significant(tokens),
        flow,
        units_of,
        elided: options.elided,
        fragment: options.fragment,
        events: events.is_some().then(Vec::new),
        where_span: None,
        run_target_span: None,
        out: Collected {
            fragment: options.fragment,
            lost_include: !options.elided_includes.is_empty(),
            recovered: options.parse_recovered,
            ..Collected::default()
        },
    };
    let main = UnitId::from_index(0);
    c.list(program, main, BlockId::ROUTINE, &mut SmallVec::new());
    if let (Some(events), Some(log)) = (events, c.events) {
        *events = log;
    }
    c.out
}

struct Collector<'a> {
    pools: &'a AstPools,
    src: &'a str,
    tokens: Vec<Token>,
    flow: &'a FileFlow,
    units_of: FxHashMap<NodeId, SmallVec<[UnitId; 2]>>,
    /// Where the preprocessor replaced a reference with no text, sorted.
    elided: &'a [u32],
    /// An include file checked alone.
    fragment: bool,
    events: Option<Vec<Event<'a>>>,
    /// The `WHERE` of the `FIND` being read.
    where_span: Option<Span>,
    /// The target of the `RUN VALUE(...)` being read, which is no argument.
    run_target_span: Option<Span>,
    out: Collected,
}

/// Where a statement is, for [`Collector::scan_stmt`].
#[derive(Clone, Copy)]
struct Place {
    unit: UnitId,
    block: BlockId,
    stmt: NodeId,
    origin: u32,
    form: Form,
}

/// The parts of a statement a scan treats apart.
#[derive(Clone, Copy, Default)]
struct Spans<'c> {
    /// Spans whose first reference is a write of the given kind.
    writes: &'c [(Span, UpdateKind)],
    /// Assignment targets, attributes included.
    targets: &'c [Span],
    /// Spans already read as buffer positions.
    consumed: &'c [Span],
}

/// What a scan of a token range does with the references it finds.
struct Scan<'c> {
    unit: UnitId,
    block: BlockId,
    header_of: Option<BlockId>,
    stmt: NodeId,
    origin: u32,
    form: Form,
    write: Option<UpdateKind>,
    /// Spans whose first reference is a write of the given kind.
    writes: &'c [(Span, UpdateKind)],
    /// Spans already read as buffer positions.
    consumed: &'c [Span],
    /// Assignment targets, attributes included: where `h:BUFFER-VALUE` and
    /// `h::f` write.
    targets: &'c [Span],
    context: u32,
    /// Log the names for the bound buffers, and make no reference.
    names_only: bool,
}

impl Scan<'static> {
    /// The scan that logs the names of `s` and makes no reference.
    fn names(s: &Statement, unit: UnitId, block: BlockId, context: u32) -> Self {
        Self {
            unit,
            block,
            header_of: None,
            stmt: s.id,
            origin: s.span.start,
            form: Form::Known,
            write: None,
            writes: &[],
            consumed: &[],
            targets: &[],
            context,
            names_only: true,
        }
    }
}

impl<'a> Collector<'a> {
    fn cfg(&self, unit: UnitId) -> &'a Cfg {
        self.flow.unit(unit)
    }

    fn text(&self, t: &Token) -> &'a str {
        self.src.get(t.start..t.end).unwrap_or("")
    }

    /// The token indices inside `span`.
    fn range(&self, span: Span) -> std::ops::Range<usize> {
        let lo = self
            .tokens
            .partition_point(|t| t.start < span.start as usize);
        let hi = self.tokens.partition_point(|t| t.start < span.end as usize);
        lo..hi.max(lo)
    }

    fn log(&mut self, event: Event<'a>) {
        if let Some(events) = &mut self.events {
            events.push(event);
        }
    }

    fn list(
        &mut self,
        stmts: StmtList,
        unit: UnitId,
        block: BlockId,
        enclosing: &mut SmallVec<[BlockId; 4]>,
    ) {
        let pools = self.pools;
        for s in pools.stmt_iter(stmts) {
            self.stmt(s, unit, block, enclosing);
        }
    }

    fn stmt(
        &mut self,
        s: &'a Statement,
        unit: UnitId,
        block: BlockId,
        enclosing: &mut SmallVec<[BlockId; 4]>,
    ) {
        let pools = self.pools;
        self.log(Event::Statement(s));
        let place = Place {
            unit,
            block,
            stmt: s.id,
            origin: s.span.start,
            form: Form::Known,
        };
        match &s.kind {
            SK::Procedure {
                body, is_prototype, ..
            } => {
                if !*is_prototype {
                    self.unit_body(s, *body, None);
                }
            }
            SK::Function { body, .. } => self.unit_body(s, *body, None),
            SK::Method {
                body, parameters, ..
            } => self.unit_body(s, *body, Some(*parameters)),
            SK::Constructor {
                body, parameters, ..
            } => self.unit_body(s, *body, Some(*parameters)),
            SK::Destructor { body } => self.unit_body(s, *body, None),
            SK::Property(def) => {
                self.out
                    .variables
                    .push((unit, fold(self.pools.ident(def.name))));
                let units: SmallVec<[UnitId; 2]> =
                    self.units_of.get(&s.id).cloned().unwrap_or_default();
                for u in units {
                    let (body, parameters) = match self.cfg(u).unit().kind {
                        UnitKind::PropertyGet => (def.get_body, Some(def.get_parameters)),
                        _ => (def.set_body, Some(def.set_parameters)),
                    };
                    self.log(Event::EnterUnit(u));
                    if let Some(parameters) = parameters {
                        self.declare_list(parameters, u);
                    }
                    if let Some(body) = body {
                        self.list(body, u, BlockId::ROUTINE, &mut SmallVec::new());
                    }
                    self.log(Event::LeaveUnit);
                }
            }
            SK::Class { body, .. } => self.list(*body, unit, block, enclosing),
            SK::Interface { .. } => {}
            SK::On { kind } => self.on(s, kind, unit),
            SK::TriggerProcedure(def) => {
                let table = trigger_table(def.event, pools.ident(def.target));
                let event = event_of(def.event);
                self.log(Event::OpenTrigger { event, table });
                self.trigger_buffers(unit, table, &def.referencing, def.target.span);
            }
            SK::Do { body, .. } | SK::Repeat { body, .. } | SK::ForEach { body, .. } => {
                self.block_stmt(s, *body, unit, block, enclosing)
            }
            SK::Label { body, .. } => self.stmt(pools.stmt(*body), unit, block, enclosing),
            SK::Catch {
                body, error_var, ..
            } => {
                self.out
                    .variables
                    .push((unit, fold(self.pools.ident(*error_var))));
                let b = self.cfg(unit).block_of(s.id).unwrap_or(block);
                self.log(Event::EnterBlock(Binder::Plain));
                self.list(*body, unit, b, enclosing);
                self.log(Event::LeaveBlock);
            }
            SK::Finally { body } => {
                let b = self.cfg(unit).block_of(s.id).unwrap_or(block);
                self.log(Event::EnterBlock(Binder::Plain));
                self.list(*body, unit, b, enclosing);
                self.log(Event::LeaveBlock);
            }
            SK::If {
                then_branch,
                else_branch,
                ..
            } => {
                let mut children: SmallVec<[Span; 2]> = SmallVec::new();
                children.push(pools.stmt(*then_branch).span);
                if let Some(e) = else_branch {
                    children.push(pools.stmt(*e).span);
                }
                self.scan_gaps(s, &children, unit, block, enclosing);
                self.stmt(pools.stmt(*then_branch), unit, block, enclosing);
                if let Some(e) = else_branch {
                    self.stmt(pools.stmt(*e), unit, block, enclosing);
                }
            }
            SK::Case {
                when_branches,
                otherwise,
                ..
            } => {
                let mut children: SmallVec<[Span; 4]> = when_branches
                    .iter()
                    .filter_map(|w| list_span(pools, w.body))
                    .collect();
                children.extend(otherwise.and_then(|o| list_span(pools, o)));
                self.scan_gaps(s, &children, unit, block, enclosing);
                for w in when_branches {
                    self.list(w.body, unit, block, enclosing);
                }
                if let Some(o) = otherwise {
                    self.list(*o, unit, block, enclosing);
                }
            }
            SK::PreprocIf(p) => {
                self.log(Event::EnterPreprocIf);
                self.list(p.then_branch, unit, block, enclosing);
                for (_, b) in &p.elseif_branches {
                    self.list(*b, unit, block, enclosing);
                }
                if let Some(e) = &p.else_branch {
                    self.list(*e, unit, block, enclosing);
                }
                self.log(Event::LeavePreprocIf);
            }
            SK::Block(list) => self.list(*list, unit, block, enclosing),
            SK::VariableDeclarationList(list) => {
                for d in pools.stmt_iter(*list) {
                    self.declare(d, unit);
                }
            }
            SK::VariableDeclaration { .. }
            | SK::DefineParameter { .. }
            | SK::DefineBuffer { .. }
            | SK::DefineTempTable { .. } => self.declare(s, unit),
            SK::DefineDataSource { source_buffers, .. } => {
                for buffer in source_buffers {
                    let at = buffer.name.span;
                    self.log(Event::Name {
                        name: &self.src[at.start as usize..at.end as usize],
                        at,
                        place: Operand::Record,
                    });
                }
            }
            SK::DefineDataset { .. }
            | SK::DefineStream { .. }
            | SK::DefineFrame { .. }
            | SK::DefineEvent { .. }
            | SK::Using { .. }
            | SK::Annotation(_)
            | SK::PreprocDefine { .. }
            | SK::PreprocUndefine { .. }
            | SK::PreprocMessage { .. }
            | SK::Empty
            | SK::Leave(_)
            | SK::Next(_) => {}
            SK::IncludeReference { span, .. } => self.out.unknowns.push(RawUnknown {
                unit,
                block,
                reason: UnknownReason::UnexpandedInclude,
                at: *span,
                scopes: true,
            }),
            SK::IncludeArgReference { span, .. } => self.out.unknowns.push(RawUnknown {
                unit,
                block,
                reason: UnknownReason::UnexpandedInclude,
                at: *span,
                scopes: true,
            }),
            // Statements the parser head-parses but whose options it skips are
            // read from their tokens, like a skipped statement. So is `OPEN
            // QUERY`: a head that the parser does not model is a skipped one,
            // and both must record the same reads.
            SK::Skipped { .. }
            | SK::OpenQuery { .. }
            | SK::Update { .. }
            | SK::Set { .. }
            | SK::PromptFor { .. }
            | SK::Get { .. }
            | SK::Close { .. }
            | SK::Reposition { .. }
            | SK::Clear { .. }
            | SK::Accumulate { .. }
            | SK::Color { .. }
            | SK::Operands { .. }
            | SK::CopyLob { .. }
            | SK::Import { .. }
            | SK::Export { .. }
            | SK::Put { .. }
            | SK::Form { .. }
            | SK::DefineWidget { .. }
            | SK::Enable { .. }
            | SK::Disable { .. }
            | SK::Hide { .. }
            | SK::View { .. }
            | SK::Pause { .. }
            | SK::Down { .. }
            | SK::Up { .. }
            | SK::WaitFor { .. } => self.skipped(s, unit, block, enclosing),
            SK::Find {
                buffer,
                where_clause,
                ..
            } => {
                let context = self.context(enclosing);
                let lock = self.lock_in(s.span, Some(buffer.span));
                let end = self.phrase_end(self.range(s.span), s.span.end);
                let hidden = self.hidden(s.span.start, buffer.span.end, end);
                let statement = &self.tokens[self.range(s.span)];
                let after_name = statement.partition_point(|t| t.start < buffer.span.end as usize);
                let phrase = self.lock_place(
                    &statement[after_name..],
                    Span {
                        start: s.span.start,
                        end: buffer.span.end,
                    },
                    hidden,
                    false,
                );
                let r = self.buffer_ref(unit, block, buffer, None, context);
                self.out.contexts[context as usize]
                    .phrase
                    .push(Phrase::Ref(r));
                if let Some(where_clause) = where_clause {
                    self.where_span = Some(self.pools.expr(*where_clause).span);
                }
                self.out.reads.push(RawRead {
                    unit,
                    block,
                    stmt: s.id,
                    kind: ReadKind::Find,
                    name: self.pools.ident(*buffer).to_string(),
                    at: buffer.span,
                    lock,
                    target: ReadTarget::Ref(r),
                    query: None,
                    hidden,
                    phrase,
                });
                let spans = Spans {
                    consumed: &[buffer.span],
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
                self.where_span = None;
            }
            SK::Create {
                target: CreateTarget::Name(name),
                ..
            } => {
                let context = self.context(enclosing);
                let r = self.buffer_ref(unit, block, name, Some(UpdateKind::Create), context);
                self.out.contexts[context as usize]
                    .phrase
                    .push(Phrase::Ref(r));
                let spans = Spans {
                    consumed: &[name.span],
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
            }
            SK::Delete { buffer, .. } => {
                let context = self.context(enclosing);
                self.buffer_ref(unit, block, buffer, Some(UpdateKind::Delete), context);
                let spans = Spans {
                    consumed: &[buffer.span],
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
            }
            SK::Release { buffer, .. } | SK::Validate { buffer, .. } => {
                let context = self.context(enclosing);
                self.buffer_ref(unit, block, buffer, None, context);
            }
            SK::BufferCopy {
                source: from,
                target,
                ..
            } => {
                let context = self.context(enclosing);
                let r = self.buffer_ref(unit, block, from, None, context);
                self.place_last(r, Operand::Source);
                let r = self.buffer_ref(unit, block, target, Some(UpdateKind::BufferCopy), context);
                self.place_last(r, Operand::Target);
                self.out.contexts[context as usize]
                    .phrase
                    .push(Phrase::Ref(r));
                // The field list between the buffers names fields of the
                // source record, not references.
                let spans = Spans {
                    consumed: &[from.span.cover(target.span)],
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
            }
            SK::BufferCompare {
                source: from,
                target,
                ..
            } => {
                let context = self.context(enclosing);
                let r = self.buffer_ref(unit, block, from, None, context);
                self.place_last(r, Operand::Source);
                let r = self.buffer_ref(unit, block, target, None, context);
                self.place_last(r, Operand::Target);
                let spans = Spans {
                    consumed: &[from.span.cover(target.span)],
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
            }
            // An `EXCEPT` entry names a field the statement leaves out: it is
            // not displayed, so it is not a reference.
            SK::Display { except, .. } if !except.is_empty() => {
                let context = self.context(enclosing);
                let except = self.pools.exprs(*except);
                let first = self.pools.expr(except[0]).span;
                let last = self.pools.expr(except[except.len() - 1]).span;
                let spans = Spans {
                    consumed: &[first.cover(last)],
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
            }
            SK::Run { target, .. } => {
                let context = self.context(enclosing);
                self.out.runs.push((unit, block, s.span.start));
                // The target names a procedure, not a record.
                let name: SmallVec<[Span; 1]> = match target {
                    RunTarget::Literal { name_span, .. } => smallvec::smallvec![*name_span],
                    RunTarget::Dynamic(_) => SmallVec::new(),
                };
                if let RunTarget::Dynamic(target) = target {
                    self.run_target_span = Some(self.pools.expr(*target).span);
                }
                let spans = Spans {
                    consumed: &name,
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
                self.run_target_span = None;
            }
            SK::StreamIo { operation, .. } => {
                let context = self.context(enclosing);
                // A bare file name, or any target written without `VALUE(...)`,
                // names a file and no record.
                let file: SmallVec<[Span; 1]> = match operation {
                    StreamOperation::From(target)
                    | StreamOperation::To { target, .. }
                    | StreamOperation::Through(target) => match target {
                        StreamTarget::FileName(f) => smallvec::smallvec![f.span],
                        StreamTarget::Expression(e)
                            if self.tokens[self.range(self.pools.expr(*e).span)]
                                .first()
                                .is_some_and(|t| t.kind != Kind::Value) =>
                        {
                            smallvec::smallvec![self.pools.expr(*e).span]
                        }
                        StreamTarget::Expression(_) => SmallVec::new(),
                    },
                    _ => SmallVec::new(),
                };
                let spans = Spans {
                    consumed: &file,
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
            }
            SK::Assignment { target, .. } => {
                let context = self.context(enclosing);
                let writes: SmallVec<[(Span, UpdateKind); 1]> = write_span(self.pools, *target)
                    .map(|w| (w, UpdateKind::Assign))
                    .into_iter()
                    .collect();
                let target_span = self.pools.expr(*target).span;
                let spans = Spans {
                    writes: &writes,
                    targets: &[target_span],
                    ..Spans::default()
                };
                self.scan_stmt(s.span, place, spans, context);
            }
            SK::Assign { assignments } => {
                let context = self.context(enclosing);
                let assignments = self.pools.assigns(*assignments);
                let mut writes: SmallVec<[(Span, UpdateKind); 4]> = assignments
                    .iter()
                    .filter_map(|p| write_span(self.pools, p.target))
                    .map(|w| (w, UpdateKind::Assign))
                    .collect();
                let targets: SmallVec<[Span; 4]> = assignments
                    .iter()
                    .map(|p| self.pools.expr(p.target).span)
                    .collect();
                // The parser keeps only the `=` pairs before the first element
                // without `=`; the screen form that follows assigns fields too.
                let tail = assignments.last().map_or(s.span.start + 1, |p| {
                    self.pools
                        .expr(p.value)
                        .span
                        .end
                        .max(self.pools.expr(p.target).span.end)
                });
                let opaque = self.screen_assign(tail, s.span, &mut writes);
                let spans = Spans {
                    writes: &writes,
                    targets: &targets,
                    ..Spans::default()
                };
                let known = Span {
                    start: s.span.start,
                    end: opaque.unwrap_or(s.span.end),
                };
                self.scan_stmt(known, place, spans, context);
                if let Some(from) = opaque {
                    let rest = Span {
                        start: from,
                        end: s.span.end,
                    };
                    let place = Place {
                        form: Form::UnknownSkipped,
                        ..place
                    };
                    self.scan_stmt(rest, place, Spans::default(), context);
                }
            }
            // A word the parser did not know, followed by more: a statement
            // form the model does not know either.
            SK::ExpressionStatement(e)
                if matches!(self.pools.expr(*e).kind, EK::Identifier(_))
                    && self.has_more(self.pools.expr(*e).span, s.span) =>
            {
                let context = self.context(enclosing);
                let place = Place {
                    form: Form::UnknownSkipped,
                    ..place
                };
                self.scan_stmt(s.span, place, Spans::default(), context);
            }
            _ => {
                let context = self.context(enclosing);
                self.scan_stmt(s.span, place, Spans::default(), context);
            }
        }
    }

    /// The screen form of `ASSIGN` from `from` to the end of `stmt`:
    /// `[INPUT] [FRAME f | BROWSE b] field ...` and `record [EXCEPT field ...]`.
    /// Each field or record is a write. Returns where the text stops being
    /// that form (an `=` or `WHEN` whose expression has no known end).
    fn screen_assign(
        &self,
        from: u32,
        stmt: Span,
        writes: &mut SmallVec<[(Span, UpdateKind); 4]>,
    ) -> Option<u32> {
        let range = self.range(Span {
            start: from,
            end: stmt.end,
        });
        let mut except = false;
        let mut i = range.start;
        while i < range.end {
            let t = &self.tokens[i];
            match t.kind {
                Kind::Period | Kind::NoError | Kind::Input => i += 1,
                Kind::Frame | Kind::Browse => i += 2,
                Kind::KwIn
                    if matches!(
                        self.tokens.get(i + 1).map(|t| t.kind),
                        Some(Kind::Frame | Kind::Browse)
                    ) =>
                {
                    i += 3
                }
                Kind::Except => {
                    except = true;
                    i += 1;
                }
                Kind::When | Kind::Equals => match self.skip_expression(i + 1, range.end) {
                    Some(end) => i = end,
                    None => return Some(t.start as u32),
                },
                k if is_word(k, self.text(t)) => {
                    let mut end = self.skip_name(&self.tokens, i);
                    if self.tokens.get(end).map(|t| t.kind) == Some(Kind::LeftBracket) {
                        end = close_bracket(&self.tokens, end);
                    }
                    if !except {
                        let last = &self.tokens[end.min(self.tokens.len()) - 1];
                        writes.push((
                            Span {
                                start: t.start as u32,
                                end: last.end as u32,
                            },
                            UpdateKind::Assign,
                        ));
                    }
                    i = end;
                }
                _ => return Some(t.start as u32),
            }
        }
        None
    }

    /// The index after the expression that starts at `i`, read as operands
    /// and binary operators; `None` when a token fits neither.
    fn skip_expression(&self, mut i: usize, limit: usize) -> Option<usize> {
        let kind = |i: usize| self.tokens.get(i).filter(|_| i < limit).map(|t| t.kind);
        loop {
            while matches!(
                kind(i),
                Some(
                    Kind::Not
                        | Kind::Minus
                        | Kind::Plus
                        | Kind::Available
                        | Kind::Locked
                        | Kind::Ambiguous
                        | Kind::New
                        | Kind::Input
                )
            ) {
                i += 1;
            }
            match kind(i)? {
                Kind::LeftParen => i = close_paren(&self.tokens, i),
                Kind::StringLiteral
                | Kind::IntegerLiteral
                | Kind::BigIntLiteral
                | Kind::DecimalLiteral
                | Kind::DateLiteral
                | Kind::Question => i += 1,
                Kind::KwIf => return None,
                k if is_word(k, self.text(&self.tokens[i])) => i = self.skip_name(&self.tokens, i),
                _ => return None,
            }
            loop {
                match kind(i) {
                    Some(Kind::LeftParen) => i = close_paren(&self.tokens, i),
                    Some(Kind::LeftBracket) => i = close_bracket(&self.tokens, i),
                    Some(Kind::Colon | Kind::DoubleColon) => i += 2,
                    _ => break,
                }
            }
            match kind(i) {
                Some(
                    Kind::Equals
                    | Kind::Eq
                    | Kind::Ne
                    | Kind::Lt
                    | Kind::Le
                    | Kind::Gt
                    | Kind::Ge
                    | Kind::LessThan
                    | Kind::GreaterThan
                    | Kind::LessThanOrEqual
                    | Kind::GreaterThanOrEqual
                    | Kind::NotEqual
                    | Kind::Plus
                    | Kind::Minus
                    | Kind::Star
                    | Kind::Slash
                    | Kind::Modulo
                    | Kind::And
                    | Kind::Or
                    | Kind::Begins
                    | Kind::Matches
                    | Kind::Contains,
                ) => i += 1,
                _ => return Some(i.min(limit)),
            }
        }
    }

    /// Whether tokens other than `NO-ERROR` and the period follow `inner`
    /// in `outer`.
    fn has_more(&self, inner: Span, outer: Span) -> bool {
        let rest = Span {
            start: inner.end,
            end: outer.end,
        };
        self.tokens[self.range(rest)]
            .iter()
            .any(|t| !matches!(t.kind, Kind::Period | Kind::NoError))
    }

    /// The `parameters` of a method or constructor header are definitions of
    /// its unit.
    fn unit_body(&mut self, s: &'a Statement, body: StmtList, mut parameters: Option<StmtList>) {
        let Some(units) = self.units_of.get(&s.id).cloned() else {
            return;
        };
        for u in units {
            self.log(Event::EnterUnit(u));
            if let Some(parameters) = parameters.take() {
                self.declare_list(parameters, u);
            }
            self.list(body, u, BlockId::ROUTINE, &mut SmallVec::new());
            self.log(Event::LeaveUnit);
        }
    }

    fn on(&mut self, s: &'a Statement, kind: &'a OnKind, unit: UnitId) {
        let body = match kind {
            OnKind::UiEvent {
                action: OnAction::Block(b),
                ..
            }
            | OnKind::DbEvent {
                action: OnAction::Block(b),
                ..
            } => b,
            _ => return,
        };
        let Some(&u) = self.units_of.get(&s.id).and_then(|v| v.first()) else {
            return;
        };
        let pools = self.pools;
        let db_event = match kind {
            OnKind::DbEvent {
                event,
                target,
                referencing,
                ..
            } => {
                let table = trigger_table(*event, pools.ident(*target));
                Some((event_of(*event), table, referencing, target.span))
            }
            _ => None,
        };
        if let Some((event, table, ..)) = db_event {
            self.log(Event::OnTable { event, table });
        }
        match db_event {
            Some((event, ..)) => self.log(Event::EnterTrigger(u, event)),
            None => self.log(Event::EnterUnit(u)),
        }
        if let Some((event, table, referencing, at)) = db_event {
            self.log(Event::OpenTrigger { event, table });
            self.trigger_buffers(u, table, referencing, at);
        }
        let _ = unit;
        let body = pools.stmt(*body);
        match &body.kind {
            // The `DO` of the trigger block has no flow block of its own.
            SK::Do {
                body: inner,
                records,
                ..
            } => {
                self.log(Event::Statement(body));
                self.log(Event::EnterBlock(self.binder(body)));
                for record in pools.stmts.header_records(*records) {
                    let name = pools.ident(record.name);
                    let form = StatementForm::of_header(&body.kind, record.strength);
                    self.log(Event::HeaderName { name, form });
                }
                self.list(*inner, u, BlockId::ROUTINE, &mut SmallVec::new());
                self.log(Event::LeaveBlock);
            }
            _ => self.stmt(body, u, BlockId::ROUTINE, &mut SmallVec::new()),
        }
        self.log(Event::LeaveUnit);
    }

    fn trigger_buffers(&mut self, unit: UnitId, table: &str, r: &TriggerReferencing, at: Span) {
        let mut names: SmallVec<[(&str, Span); 3]> = SmallVec::new();
        names.push((last_segment(table), at));
        for b in [&r.new_buffer, &r.old_buffer].into_iter().flatten() {
            names.push((self.pools.ident(*b), b.span));
        }
        for (name, span) in names {
            self.define(DefBuffer {
                name: name.to_string(),
                unit,
                kind: BufferKind::Trigger,
                table: table.to_string(),
                temp_table: false,
                at: span,
                table_at: at,
            });
        }
    }

    fn temp_table(&mut self, temp_table: DefTempTable) {
        let like = temp_table.like.is_some();
        self.out.temp_tables.push(temp_table);
        if like {
            self.log(Event::Like(self.out.temp_tables.len() - 1));
        }
    }

    fn define(&mut self, buffer: DefBuffer) {
        self.out.buffers.push(buffer);
        self.log(Event::Definition(self.out.buffers.len() - 1));
    }

    fn declare_list(&mut self, stmts: StmtList, unit: UnitId) {
        let pools = self.pools;
        for s in pools.stmt_iter(stmts) {
            self.declare(s, unit);
        }
    }

    fn declare(&mut self, s: &Statement, unit: UnitId) {
        let pools = self.pools;
        match &s.kind {
            SK::VariableDeclaration { name, .. } => {
                self.out.variables.push((unit, fold(pools.ident(*name))));
            }
            SK::VariableDeclarationList(list) => self.declare_list(*list, unit),
            SK::DefineParameter { param_type, .. } => match param_type {
                ParameterType::Variable { name, .. } => {
                    self.out.variables.push((unit, fold(pools.ident(*name))));
                }
                ParameterType::Buffer { name, target } => self.define(DefBuffer {
                    name: pools.ident(*name).to_string(),
                    unit,
                    kind: BufferKind::Parameter,
                    table: pools.ident(*target).to_string(),
                    temp_table: false,
                    at: name.span,
                    table_at: target.span,
                }),
                ParameterType::Handle { .. } => {}
            },
            SK::DefineBuffer {
                name,
                target,
                is_new_shared,
                is_shared,
                is_new_global_shared,
                ..
            } => {
                let (table_at, temp_table) = match target {
                    BufferTarget::Table(t) => (*t, false),
                    BufferTarget::TempTable(t) => (*t, true),
                };
                let table = pools.ident(table_at).to_string();
                let kind = if *is_new_shared || *is_new_global_shared {
                    BufferKind::NewShared
                } else if *is_shared {
                    BufferKind::Shared
                } else {
                    BufferKind::Defined
                };
                self.define(DefBuffer {
                    name: pools.ident(*name).to_string(),
                    unit,
                    kind,
                    table,
                    temp_table,
                    at: name.span,
                    table_at: table_at.span,
                });
            }
            SK::DefineTempTable(def) => self.temp_table(DefTempTable {
                name: pools.ident(def.name).to_string(),
                unit,
                no_undo: def.no_undo,
                fields: def
                    .fields
                    .iter()
                    .map(|f| fold(pools.ident(f.name)))
                    .collect(),
                like: def.like_table.as_ref().map(|l| fold(pools.ident(*l))),
                like_at: def.like_table.map_or(0, |l| l.span.start),
            }),
            _ => {}
        }
    }

    fn context(&mut self, enclosing: &SmallVec<[BlockId; 4]>) -> u32 {
        self.out.contexts.push(Context {
            phrase: SmallVec::new(),
            enclosing: enclosing.iter().rev().copied().collect(),
        });
        (self.out.contexts.len() - 1) as u32
    }

    fn push_ref(&mut self, r: RawRef) -> u32 {
        self.out.refs.push(r);
        (self.out.refs.len() - 1) as u32
    }

    /// Set the position of the reference `index`, which was logged last.
    fn place_last(&mut self, index: u32, operand: Operand) {
        if let Some(Event::Reference { index: last, place }) =
            self.events.as_mut().and_then(|e| e.last_mut())
        {
            assert!(*last == index, "the reference was logged last");
            *place = Some(operand);
        }
    }

    fn buffer_ref(
        &mut self,
        unit: UnitId,
        block: BlockId,
        name: &oxabl_ast::Identifier,
        write: Option<UpdateKind>,
        context: u32,
    ) -> u32 {
        let index = self.push_ref(RawRef {
            unit,
            block,
            header_of: None,
            at: name.span,
            role: Role::Free,
            what: What::Buffer(self.pools.ident(*name).to_string()),
            write,
            passed: false,
            record: true,
            origin: name.span.start,
            form: Form::Known,
            context,
            stmt: None,
        });
        self.log(Event::Reference { index, place: None });
        index
    }

    /// Whether text the file does not show may stand in a read from `start`
    /// to `end` (the start of the token that ends the phrase): an elided
    /// reference outside a string, or a reference left unexpanded. `name` is
    /// where the record phrase ends; before it only counts in a fragment.
    fn hidden(&self, start: u32, name: u32, end: u32) -> bool {
        let lo = if self.fragment { start } else { name };
        let from = self.elided.partition_point(|&o| o < lo);
        let elided = self.elided[from..]
            .iter()
            .take_while(|&&o| o <= end)
            .any(|&o| !self.in_string(o));
        elided
            || self.tokens[self.range(Span { start: lo, end })]
                .iter()
                .any(|t| self.src.as_bytes().get(t.start) == Some(&b'{'))
    }

    /// Whether offset `at` lies inside a string literal.
    fn in_string(&self, at: u32) -> bool {
        let at = at as usize;
        let i = self.tokens.partition_point(|t| t.start < at);
        i.checked_sub(1)
            .map(|p| &self.tokens[p])
            .is_some_and(|t| t.kind == Kind::StringLiteral && at < t.end)
    }

    /// Where the token that ends a phrase or statement starts: the last token
    /// of `range` when it is a period or colon, else the end of `span`.
    fn phrase_end(&self, range: std::ops::Range<usize>, span_end: u32) -> u32 {
        match range.end.checked_sub(1).map(|i| &self.tokens[i]) {
            Some(t) if range.end > range.start && matches!(t.kind, Kind::Period | Kind::Colon) => {
                t.start as u32
            }
            _ => span_end,
        }
    }

    /// Where a lock phrase goes in the record phrase whose tokens after the
    /// table name are `rest`: after the last token that belongs to the phrase,
    /// before `NO-WAIT`, `NO-PREFETCH`, `NO-ERROR` and `TRANSACTION`, and before
    /// the period or colon that ends the statement or the block header. The
    /// answer is the span from the start of the statement to that place, `None`
    /// when text the file does not show may stand there (`hidden`).
    ///
    /// A colon or period inside the phrase is part of an expression
    /// (`obj:Name`), so only the last token of `rest` can end it. `extra`
    /// stops at the words that follow an `OPEN QUERY` record phrase.
    fn lock_place(&self, rest: &[Token], name: Span, hidden: bool, extra: bool) -> Option<Span> {
        if hidden {
            return None;
        }
        let rest = match rest.last() {
            Some(t) if matches!(t.kind, Kind::Period | Kind::Colon) => &rest[..rest.len() - 1],
            _ => rest,
        };
        let mut depth = 0i32;
        let mut end = name.end as usize;
        for t in rest {
            match t.kind {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth -= 1,
                _ if depth > 0 => {}
                Kind::NoWait
                | Kind::NoPrefetch
                | Kind::NoError
                | Kind::Transaction
                | Kind::QueryTuning => break,
                _ if extra && self.is_query_option(t) => break,
                _ => {}
            }
            if depth < 0 {
                return None;
            }
            end = t.end;
        }
        let end = u32::try_from(end).ok()?;
        (depth == 0).then_some(Span {
            start: name.start,
            end,
        })
    }

    /// Whether `t` starts a part of an `OPEN QUERY` statement that comes after
    /// its record phrases.
    fn is_query_option(&self, t: &Token) -> bool {
        let text = self.text(t);
        ["MAX-ROWS", "INDEXED-REPOSITION", "QUERY-TUNING"]
            .iter()
            .any(|word| text.eq_ignore_ascii_case(word))
    }

    /// The lock phrase of a one-buffer statement, at paren depth 0, outside
    /// `skip`.
    fn lock_in(&self, span: Span, skip: Option<Span>) -> Option<LockMode> {
        let mut depth = 0i32;
        let mut lock = None;
        for i in self.range(span) {
            let t = &self.tokens[i];
            if skip.is_some_and(|s| inside(s, t.start)) {
                continue;
            }
            match t.kind {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth -= 1,
                _ if depth > 0 => {}
                _ => lock = lock.or(lock_kind(t.kind)),
            }
        }
        lock
    }

    // ----- blocks -----

    fn block_stmt(
        &mut self,
        s: &'a Statement,
        body: StmtList,
        unit: UnitId,
        parent: BlockId,
        enclosing: &mut SmallVec<[BlockId; 4]>,
    ) {
        let cfg = self.cfg(unit);
        let b = cfg.block_of(s.id).unwrap_or(parent);
        let header = Span {
            start: s.span.start,
            end: self
                .pools
                .stmts(body)
                .first()
                .map(|&f| self.pools.stmt(f).span.start)
                .filter(|&e| e >= s.span.start && e <= s.span.end)
                .unwrap_or(s.span.end),
        };
        self.log(Event::EnterBlock(self.binder(s)));
        if let SK::ForEach {
            where_clause: Some(where_clause),
            ..
        } = &s.kind
        {
            self.where_span = Some(self.pools.expr(*where_clause).span);
        }
        let phrases = self.header(s, header, unit, parent, b, enclosing);
        self.where_span = None;
        let pushed = !phrases.is_empty();
        if pushed {
            self.out.block_phrases.insert((unit, b), phrases);
            enclosing.push(b);
        }
        self.list(body, unit, b, enclosing);
        if pushed {
            enclosing.pop();
        }
        self.log(Event::LeaveBlock);
    }

    /// The kind of the block of `s` for the default buffers.
    fn binder(&self, s: &Statement) -> Binder {
        let records = match &s.kind {
            SK::ForEach { .. } => return Binder::For,
            SK::Repeat { .. } => return Binder::Repeat,
            SK::Do { records, .. } => self.pools.stmts.header_records(*records),
            _ => &[],
        };
        match records.first().map(|r| r.strength) {
            Some(HeaderStrength::Strong) => Binder::DoFor,
            Some(HeaderStrength::Preselect) => Binder::DoPreselect,
            None => Binder::Plain,
        }
    }

    /// Read a block header: the record phrases of a `FOR`, the buffers of
    /// `DO FOR` / `REPEAT FOR`, `PRESELECT` phrases, and the references in
    /// `WHERE`, `OF`, `WHILE`, `BY`. Returns the references of the block's
    /// own buffers.
    #[allow(clippy::too_many_arguments)]
    fn header(
        &mut self,
        s: &Statement,
        header: Span,
        unit: UnitId,
        parent: BlockId,
        b: BlockId,
        enclosing: &SmallVec<[BlockId; 4]>,
    ) -> SmallVec<[u32; 2]> {
        let range = self.range(header);
        let toks: Vec<Token> = self.tokens[range.clone()].to_vec();
        let toks = toks.as_slice();
        let mut own: SmallVec<[u32; 2]> = SmallVec::new();
        let mut consumed: SmallVec<[Span; 4]> = SmallVec::new();
        let context = self.context(enclosing);
        // By the statement: a loop directly in a class body has no flow block of its own.
        let is_for = matches!(s.kind, SK::ForEach { .. });
        // Record phrases: (name token index, read kind, phrase token range).
        let mut phrases: SmallVec<[(usize, ReadKind, std::ops::Range<usize>); 2]> = SmallVec::new();
        let mut strong: SmallVec<[usize; 2]> = SmallVec::new();
        let mut depth = 0i32;
        let mut i = 0;
        let mut phrase_mode: Option<ReadKind> = if is_for { Some(ReadKind::For) } else { None };
        // The first token of a FOR header is FOR; the phrase starts after it.
        if is_for {
            let at = 1 + usize::from(qualifier(toks.get(1).map(|t| t.kind)));
            if self.name_at(toks, at) {
                phrases.push((at, ReadKind::For, at..toks.len()));
            }
            i = at + 1;
        }
        while i < toks.len() {
            let k = toks[i].kind;
            match k {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth -= 1,
                _ if depth > 0 => {}
                Kind::Comma if phrase_mode.is_some() => {
                    let next = toks.get(i + 1).map(|t| t.kind);
                    if qualifier(next) && self.name_at(toks, i + 2) {
                        if let Some(last) = phrases.last_mut() {
                            last.2.end = i;
                        }
                        let rk = phrase_mode.unwrap_or(ReadKind::For);
                        phrases.push((i + 2, rk, i + 2..toks.len()));
                        i += 3;
                        continue;
                    }
                }
                Kind::KwFor if !is_for && phrases.is_empty() => {
                    let mut j = i + 1;
                    while self.name_at(toks, j) {
                        strong.push(j);
                        j = self.skip_name(toks, j);
                        if toks.get(j).map(|t| t.kind) == Some(Kind::Comma) {
                            j += 1;
                        } else {
                            break;
                        }
                    }
                    i = j;
                    continue;
                }
                Kind::Preselect if !is_for => {
                    phrase_mode = Some(ReadKind::Preselect);
                    let at = i + 1 + usize::from(qualifier(toks.get(i + 1).map(|t| t.kind)));
                    if self.name_at(toks, at) {
                        phrases.push((at, ReadKind::Preselect, at..toks.len()));
                    }
                    i = at + 1;
                    continue;
                }
                Kind::By | Kind::KwBreak | Kind::KwWhile | Kind::On | Kind::With
                    if phrase_mode.is_some() =>
                {
                    if let Some(last) = phrases.last_mut() {
                        last.2.end = last.2.end.min(i);
                    }
                    phrase_mode = None;
                }
                _ => {}
            }
            i += 1;
        }
        for &j in &strong {
            let (name, span) = self.name_text(toks, j);
            consumed.push(span);
            let r = self.push_ref(RawRef {
                unit,
                block: b,
                header_of: None,
                at: span,
                role: Role::Strong,
                what: What::Buffer(name),
                write: None,
                passed: false,
                record: true,
                origin: s.span.start,
                form: Form::Known,
                context,
                stmt: None,
            });
            own.push(r);
            let form = StatementForm::of_header(&s.kind, HeaderStrength::Strong);
            self.log(Event::Header { index: r, form });
        }
        for (j, rk, prange) in &phrases {
            let (name, span) = self.name_text(toks, *j);
            consumed.push(span);
            let lock = phrase_lock(toks, prange.clone());
            let r = self.push_ref(RawRef {
                unit,
                block: b,
                header_of: None,
                at: span,
                role: Role::Weak,
                what: What::Buffer(name.clone()),
                write: None,
                passed: false,
                record: true,
                origin: s.span.start,
                form: Form::Known,
                context,
                stmt: None,
            });
            own.push(r);
            let form = if is_for {
                StatementForm::ForEach
            } else {
                StatementForm::of_header(&s.kind, HeaderStrength::Preselect)
            };
            self.log(Event::Header { index: r, form });
            let end = match toks.get(prange.end) {
                Some(t) => t.start as u32,
                None => self.phrase_end(range.clone(), header.end),
            };
            let hidden = self.hidden(s.span.start, span.end, end);
            let after = self.skip_name(toks, *j);
            let phrase = self.lock_place(
                toks.get(after..prange.end.max(after)).unwrap_or(&[]),
                Span {
                    start: s.span.start,
                    end: span.end,
                },
                hidden,
                false,
            );
            self.out.reads.push(RawRead {
                unit,
                block: b,
                stmt: s.id,
                kind: *rk,
                name,
                at: span,
                lock,
                target: ReadTarget::Ref(r),
                query: None,
                hidden,
                phrase,
            });
        }
        for &r in &own {
            self.out.contexts[context as usize]
                .phrase
                .push(Phrase::Ref(r));
        }
        let scan = Scan {
            unit,
            block: parent,
            header_of: Some(b),
            stmt: s.id,
            origin: s.span.start,
            form: Form::Known,
            write: None,
            writes: &[],
            consumed: &consumed,
            targets: &[],
            context,
            names_only: false,
        };
        self.scan(range, &scan);
        own
    }

    fn name_at(&self, toks: &[Token], i: usize) -> bool {
        toks.get(i).is_some_and(|t| is_word(t.kind, self.text(t)))
    }

    /// The index after a possibly database-qualified name at `i`.
    fn skip_name(&self, toks: &[Token], i: usize) -> usize {
        let mut j = i + 1;
        while toks.get(j).map(|t| t.kind) == Some(Kind::Period)
            && adjacent(toks, j)
            && adjacent(toks, j + 1)
            && self.name_at(toks, j + 1)
        {
            j += 2;
        }
        j
    }

    fn name_text(&self, toks: &[Token], i: usize) -> (String, Span) {
        let end = self.skip_name(toks, i);
        let span = token_span(toks, i, end);
        (
            self.src[span.start as usize..span.end as usize].to_string(),
            span,
        )
    }

    // ----- skipped statements -----

    fn skipped(
        &mut self,
        s: &Statement,
        unit: UnitId,
        block: BlockId,
        enclosing: &mut SmallVec<[BlockId; 4]>,
    ) {
        let range = self.range(s.span);
        if range.is_empty() {
            return;
        }
        let toks: Vec<Token> = self.tokens[range.clone()].to_vec();
        let toks = toks.as_slice();
        let first = toks[0].kind;
        let second = toks.get(1).map(|t| t.kind);
        let context = self.context(enclosing);
        self.bound_names(first, range.clone(), &Scan::names(s, unit, block, context));
        let (form, write) = match first {
            Kind::Define | Kind::Form => {
                self.skipped_definition(toks, unit);
                return;
            }
            Kind::Update | Kind::Set | Kind::Import => (Form::Known, Some(UpdateKind::Input)),
            Kind::Insert => (Form::Known, Some(UpdateKind::Create)),
            Kind::Open if second == Some(Kind::Query) => {
                self.open_query(s, toks, range.start, unit, block, context);
                return;
            }
            Kind::Get => {
                self.get(s, toks, unit, block);
                return;
            }
            Kind::Empty | Kind::Close | Kind::Reposition => return,
            // A head that the parser read has its write in `writes` below.
            Kind::GetKeyValue if matches!(s.kind, SK::Operands { .. }) => (Form::Known, None),
            // `skipped_writes` gives the target of a `COPY-LOB`.
            Kind::CopyLob => (Form::Known, None),
            k if read_only_statement(k) => (Form::Known, None),
            _ => (Form::UnknownSkipped, None),
        };
        let writes = self.skipped_writes(s, toks);
        // The names of an `EXCEPT` list are fields the statement leaves out,
        // so they are no reference, read or write.
        let except = self.except_names(first, toks);
        let scan = Scan {
            unit,
            block,
            header_of: None,
            stmt: s.id,
            origin: s.span.start,
            form,
            write,
            writes: &writes,
            consumed: except.as_slice(),
            targets: &[],
            context,
            names_only: false,
        };
        self.scan(range, &scan);
    }

    /// What a statement read from its tokens writes, apart from what its first
    /// word says.
    fn skipped_writes(&self, s: &Statement, toks: &[Token]) -> SmallVec<[(Span, UpdateKind); 1]> {
        let mut writes = SmallVec::new();
        // `COPY-LOB FROM x TO [OBJECT] y`: what follows TO is written, unless
        // it is `FILE name`, which writes a file.
        if toks.first().is_some_and(|t| t.kind == Kind::CopyLob) {
            let to = toks.iter().position(|t| t.kind == Kind::To).map(|i| {
                if toks.get(i + 1).is_some_and(|t| t.kind == Kind::Object) {
                    i + 1
                } else {
                    i
                }
            });
            let target = to
                .and_then(|i| toks.get(i + 1))
                .filter(|t| t.kind != Kind::File);
            if let Some(to) = target {
                writes.push((
                    Span {
                        start: to.start as u32,
                        end: s.span.end,
                    },
                    UpdateKind::Assign,
                ));
            }
        }
        if let SK::Operands {
            write: Some(target),
            ..
        } = s.kind
            && let Some(span) = write_span(self.pools, target)
        {
            writes.push((span, UpdateKind::Assign));
        }
        writes
    }

    /// The names that bind with two databases and are no references: those of
    /// a `FORM`, which displays no record until a later statement, and the
    /// records of the functions of a `REPOSITION`, as in `ROWID(t)`.
    fn bound_names(&mut self, first: Kind, range: std::ops::Range<usize>, names: &Scan) {
        if self.events.is_none() {
            return;
        }
        if first == Kind::Form {
            return self.scan(range, names);
        }
        if first != Kind::Reposition {
            return;
        }
        for i in range.clone() {
            let prev = (i > range.start).then(|| self.tokens[i - 1].kind);
            if self.record_function(i, prev).is_none() {
                continue;
            }
            let end = (i..range.end)
                .find(|&at| self.tokens[at].kind == Kind::RightParen)
                .unwrap_or(range.end);
            self.scan(i..end, names);
        }
    }

    /// The span of each name of the `EXCEPT` list of an `UPDATE`, `SET`,
    /// `IMPORT`, `INSERT` or `EXPORT`.
    fn except_names(&self, first: Kind, toks: &[Token]) -> SmallVec<[Span; 4]> {
        let mut spans = SmallVec::new();
        if !matches!(
            first,
            Kind::Update | Kind::Set | Kind::Import | Kind::Insert | Kind::Export
        ) {
            return spans;
        }
        let Some(at) = toks.iter().position(|t| t.kind == Kind::Except) else {
            return spans;
        };
        let record = at.checked_sub(1).map_or("", |i| self.text(&toks[i]));
        let list = crate::except::except_list(self.src, at + 1, record, |i| {
            toks.get(i).map(|t| (t.kind, t.start, t.end))
        });
        // A list that is not understood consumes nothing: the names stay
        // references, so a name of another record keeps its use.
        if !list.complete {
            return spans;
        }
        for name in list.names {
            let (a, b) = (&toks[name.start], &toks[name.end - 1]);
            let (Ok(start), Ok(end)) = (u32::try_from(a.start), u32::try_from(b.end)) else {
                continue;
            };
            spans.push(Span { start, end });
        }
        spans
    }

    /// `DEFINE QUERY q FOR b1, b2` and `DEFINE WORK-TABLE`; other definitions
    /// the parser skips name no buffer.
    fn skipped_definition(&mut self, toks: &[Token], unit: UnitId) {
        // A definition the parser could not read still declares its name.
        if let Some(v) = toks
            .iter()
            .position(|t| matches!(t.kind, Kind::Variable | Kind::Parameter))
            && self.name_at(toks, v + 1)
            && !matches!(toks[v + 1].kind, Kind::Buffer | Kind::Table | Kind::Dataset)
        {
            self.out
                .variables
                .push((unit, fold(self.text(&toks[v + 1]))));
            return;
        }
        let Some(at) = toks
            .iter()
            .position(|t| matches!(t.kind, Kind::Query | Kind::WorkTable | Kind::Workfile))
        else {
            return;
        };
        if !self.name_at(toks, at + 1) {
            return;
        }
        let name = self.text(&toks[at + 1]).to_string();
        if toks[at].kind == Kind::Query {
            let mut buffers = SmallVec::new();
            if toks.get(at + 2).map(|t| t.kind) == Some(Kind::KwFor) {
                let mut j = at + 3;
                while self.name_at(toks, j) {
                    buffers.push(self.name_text(toks, j).0);
                    j = self.skip_name(toks, j);
                    // `FIELDS (...)` / `EXCEPT (...)` after a buffer.
                    if toks.get(j).map(|t| t.kind) == Some(Kind::LeftParen) {
                        j = close_paren(toks, j);
                    }
                    if toks.get(j).map(|t| t.kind) == Some(Kind::Comma) {
                        j += 1;
                    } else {
                        break;
                    }
                }
            }
            self.out.queries.push(Query {
                unit,
                name,
                buffers,
            });
            self.log(Event::Query(self.out.queries.len() - 1));
            return;
        }
        let mut fields = Vec::new();
        let mut like = None;
        let mut like_at = 0;
        for (j, t) in toks.iter().enumerate() {
            if t.kind == Kind::Field && self.name_at(toks, j + 1) {
                fields.push(fold(self.text(&toks[j + 1])));
            }
            if t.kind == Kind::Like && j == at + 2 && self.name_at(toks, j + 1) {
                like = Some(fold(&self.name_text(toks, j + 1).0));
                like_at = u32::try_from(toks[j + 1].start).unwrap_or(u32::MAX);
            }
        }
        self.temp_table(DefTempTable {
            name,
            unit,
            no_undo: true,
            fields,
            like,
            like_at,
        });
    }

    /// `OPEN QUERY q FOR EACH b ... , EACH c ...`.
    fn open_query(
        &mut self,
        s: &Statement,
        toks: &[Token],
        base: usize,
        unit: UnitId,
        block: BlockId,
        context: u32,
    ) {
        let qname = toks.get(2).map(|t| self.text(t).to_string());
        let mut consumed: SmallVec<[Span; 4]> = SmallVec::new();
        let mut buffers: SmallVec<[String; 2]> = SmallVec::new();
        let mut phrases: SmallVec<[(usize, std::ops::Range<usize>); 2]> = SmallVec::new();
        let mut depth = 0i32;
        for i in 3..toks.len() {
            match toks[i].kind {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth -= 1,
                _ if depth > 0 => {}
                Kind::KwFor | Kind::Preselect | Kind::Comma
                    if qualifier(toks.get(i + 1).map(|t| t.kind)) && self.name_at(toks, i + 2) =>
                {
                    if let Some(last) = phrases.last_mut() {
                        last.1.end = i;
                    }
                    phrases.push((i + 2, i + 2..toks.len()));
                }
                Kind::By | Kind::KwBreak | Kind::With => {
                    if let Some(last) = phrases.last_mut() {
                        last.1.end = last.1.end.min(i);
                    }
                }
                _ => {}
            }
        }
        for (j, prange) in &phrases {
            let (name, span) = self.name_text(toks, *j);
            consumed.push(span);
            buffers.push(name.clone());
            let r = self.push_ref(RawRef {
                unit,
                block,
                header_of: None,
                at: span,
                role: Role::Free,
                what: What::Buffer(name.clone()),
                write: None,
                passed: false,
                record: true,
                origin: s.span.start,
                form: Form::Known,
                context,
                stmt: None,
            });
            self.log(Event::Reference {
                index: r,
                place: None,
            });
            self.out.contexts[context as usize]
                .phrase
                .push(Phrase::Ref(r));
            let end = match toks.get(prange.end) {
                Some(t) => t.start as u32,
                None => self.phrase_end(base..base + toks.len(), s.span.end),
            };
            let hidden = self.hidden(s.span.start, span.end, end);
            let after = self.skip_name(toks, *j);
            let phrase = self.lock_place(
                toks.get(after..prange.end.max(after)).unwrap_or(&[]),
                Span {
                    start: s.span.start,
                    end: span.end,
                },
                hidden,
                true,
            );
            self.out.reads.push(RawRead {
                unit,
                block,
                stmt: s.id,
                kind: ReadKind::OpenQuery,
                name,
                at: span,
                lock: phrase_lock(toks, prange.clone()),
                target: ReadTarget::Ref(r),
                query: qname.as_deref().map(fold),
                hidden,
                phrase,
            });
        }
        if let Some(name) = qname {
            self.out.queries.push(Query {
                unit,
                name,
                buffers,
            });
            self.log(Event::Query(self.out.queries.len() - 1));
        }
        let scan = Scan {
            unit,
            block,
            header_of: None,
            stmt: s.id,
            origin: s.span.start,
            form: Form::Known,
            write: None,
            writes: &[],
            consumed: &consumed,
            targets: &[],
            context,
            names_only: false,
        };
        self.scan(base..base + toks.len(), &scan);
    }

    /// `GET [FIRST|NEXT|PREV|LAST|CURRENT] q [lock]`: a read of each buffer of
    /// the query (resolved by name later).
    fn get(&mut self, s: &Statement, toks: &[Token], unit: UnitId, block: BlockId) {
        let at = 1 + usize::from(matches!(
            toks.get(1).map(|t| t.kind),
            Some(Kind::First | Kind::Next | Kind::Prev | Kind::Last | Kind::Current)
        ));
        let Some(t) = toks.get(at) else {
            return;
        };
        let name = self.text(t).to_string();
        let lock = phrase_lock(toks, 0..toks.len());
        let end = self.phrase_end(self.range(s.span), s.span.end);
        let hidden = self.hidden(s.span.start, t.end as u32, end);
        let query = Some(fold(&name));
        self.out.query_uses.push((unit, fold(&name)));
        let q = (self.out.query_uses.len() - 1) as u32;
        self.out.reads.push(RawRead {
            unit,
            block,
            stmt: s.id,
            kind: ReadKind::Get,
            name,
            at: Span {
                start: t.start as u32,
                end: t.end as u32,
            },
            lock,
            target: ReadTarget::Query(q),
            query,
            hidden,
            phrase: None,
        });
    }

    // ----- token scans -----

    fn scan_gaps(
        &mut self,
        s: &Statement,
        children: &[Span],
        unit: UnitId,
        block: BlockId,
        enclosing: &SmallVec<[BlockId; 4]>,
    ) {
        let context = self.context(enclosing);
        let mut sorted: SmallVec<[Span; 4]> = children.iter().copied().collect();
        sorted.sort_by_key(|c| c.start);
        let mut at = s.span.start;
        for c in sorted.iter().chain(std::iter::once(&Span {
            start: s.span.end,
            end: s.span.end,
        })) {
            if c.start > at {
                let gap = Span {
                    start: at,
                    end: c.start,
                };
                let place = Place {
                    unit,
                    block,
                    stmt: s.id,
                    origin: s.span.start,
                    form: Form::Known,
                };
                self.scan_stmt(gap, place, Spans::default(), context);
            }
            at = at.max(c.end);
        }
    }

    /// Scan a statement's own tokens in `span`.
    fn scan_stmt(&mut self, span: Span, at: Place, spans: Spans, context: u32) {
        let range = self.range(span);
        let scan = Scan {
            unit: at.unit,
            block: at.block,
            header_of: None,
            stmt: at.stmt,
            origin: at.origin,
            form: at.form,
            write: None,
            writes: spans.writes,
            consumed: spans.consumed,
            targets: spans.targets,
            context,
            names_only: false,
        };
        self.scan(range, &scan);
    }

    /// Find the references in a token range.
    fn scan(&mut self, range: std::ops::Range<usize>, sc: &Scan) {
        let mut used_writes: SmallVec<[bool; 4]> = SmallVec::from_elem(false, sc.writes.len());
        let mut depth = 0i32;
        let mut i = range.start;
        while i < range.end {
            let t = self.tokens[i];
            let k = t.kind;
            if sc.consumed.iter().any(|c| inside(*c, t.start)) {
                i += 1;
                continue;
            }
            match k {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => depth -= 1,
                // The frame phrase and what follows name no record.
                Kind::With if depth <= 0 => return,
                _ => {}
            }
            if k == Kind::CanFind && self.tokens.get(i + 1).map(|t| t.kind) == Some(Kind::LeftParen)
            {
                i = self.can_find(i, range.end, sc);
                continue;
            }
            // A dynamic method that may write a record.
            if matches!(k, Kind::Colon | Kind::DoubleColon) {
                if i + 1 < range.end && self.dynamic_update(i, range.end, sc) {
                    let end = self.tokens[i + 1].end;
                    self.out.unknowns.push(RawUnknown {
                        unit: sc.unit,
                        block: sc.block,
                        reason: UnknownReason::DynamicBuffer,
                        at: Span {
                            start: t.start as u32,
                            end: end as u32,
                        },
                        scopes: false,
                    });
                }
                // Skip the attribute or method name.
                i += 2;
                continue;
            }
            if !is_word(k, self.text(&t)) {
                i += 1;
                continue;
            }
            let prev = i
                .checked_sub(1)
                .filter(|&p| p >= range.start)
                .map(|p| self.tokens[p].kind);
            if prev.is_some_and(names_no_record) {
                let end = self.skip_name(&self.tokens, i);
                if prev == Some(Kind::New)
                    && self.tokens.get(end).map(|t| t.kind) != Some(Kind::LeftParen)
                    && let Some(name) = self.src.get(t.start..self.tokens[end - 1].end)
                {
                    self.log(Event::Name {
                        name,
                        at: token_span(&self.tokens, i, end),
                        place: Operand::MarkedFunction,
                    });
                }
                i = end;
                continue;
            }
            let end = self.skip_name(&self.tokens, i);
            // A call: a function, or a method of a class named with dots. A
            // field before an aggregate phrase (`qty (TOTAL)`) is no call.
            if self.tokens.get(end).map(|t| t.kind) == Some(Kind::LeftParen)
                && !self.aggregate_phrase(end + 1)
            {
                i = end;
                continue;
            }
            let words = (end - i).div_ceil(2);
            let span = Span {
                start: t.start as u32,
                end: self.tokens[end - 1].end as u32,
            };
            let mut write = sc.write;
            for (w, (ws, kind)) in sc.writes.iter().enumerate() {
                if !used_writes[w] && inside(*ws, t.start) {
                    used_writes[w] = true;
                    write = Some(*kind);
                }
            }
            let what = if words == 1 {
                // A keyword is a field name only where an operand can stand,
                // and never a built-in function's.
                let target = sc.writes.iter().any(|(w, _)| w.start as usize == t.start);
                let keyword = !named_like_identifier(k);
                if keyword && (is_callable_kind(k) || !target && !prev.is_some_and(operand_before))
                {
                    i = end;
                    continue;
                }
                What::Bare {
                    word: Folded::new(self.text(&t)),
                    keyword,
                }
            } else if words <= 3 {
                What::Dotted(
                    (i..end)
                        .step_by(2)
                        .map(|j| Folded::new(self.text(&self.tokens[j])))
                        .collect(),
                )
            } else {
                i = end;
                continue;
            };
            if sc.names_only {
                if let Some(name) = self.src.get(span.start as usize..span.end as usize) {
                    self.log(Event::Name {
                        name,
                        at: span,
                        place: self.record_function(i, prev).unwrap_or(Operand::Field),
                    });
                }
                i = end;
                continue;
            }
            let passed = prev == Some(Kind::Buffer)
                && self.tokens.get(end).map(|t| t.kind) != Some(Kind::Colon);
            // `AVAILABLE(db.t)` as much as `AVAILABLE db.t`.
            let taker = match prev {
                Some(Kind::LeftParen) => i.checked_sub(2).map(|at| self.tokens[at].kind),
                _ => prev,
            };
            let record = matches!(
                taker,
                Some(
                    Kind::Buffer
                        | Kind::Available
                        | Kind::Locked
                        | Kind::Ambiguous
                        | Kind::CurrentChanged
                        | Kind::New
                        | Kind::Recid
                        | Kind::Rowid
                )
            );
            let place = self.events.is_some().then(|| self.place(i, end, prev));
            let index = self.push_ref(RawRef {
                unit: sc.unit,
                block: sc.block,
                header_of: sc.header_of,
                at: span,
                role: Role::Free,
                what,
                write,
                passed,
                record,
                origin: sc.origin,
                form: sc.form,
                context: sc.context,
                stmt: Some(sc.stmt),
            });
            let place = place.flatten();
            self.log(Event::Reference { index, place });
            i = end;
        }
    }

    /// The position of the name from the token `i` to `end`, where its words
    /// show it: a record function, `BUFFER t` or a `WHERE` of `FIND`.
    fn place(&self, i: usize, end: usize, prev: Option<Kind>) -> Option<Operand> {
        if prev == Some(Kind::Buffer) {
            let attribute = self.tokens.get(end).map(|t| t.kind) == Some(Kind::Colon);
            return Some(if attribute {
                Operand::BufferAttribute
            } else {
                Operand::BufferArgument
            });
        }
        if let Some(operand) = self.record_function(i, prev) {
            return Some(operand);
        }
        let at = self.tokens[i].start;
        if self.run_target_span.is_some_and(|t| inside(t, at)) {
            return Some(Operand::Tail);
        }
        self.where_span
            .is_some_and(|w| inside(w, at))
            .then_some(Operand::Where)
    }

    /// The operand kind that the built-in before the name at `i` gives it.
    fn record_function(&self, i: usize, prev: Option<Kind>) -> Option<Operand> {
        let parenthesized = prev == Some(Kind::LeftParen);
        let at = i.checked_sub(if parenthesized { 2 } else { 1 })?;
        let function = self.tokens[at];
        // `h:ERROR` is an attribute, and only some functions go without
        // parentheses: `RETURN ERROR x` calls none.
        if at > 0 && self.tokens[at - 1].kind == Kind::Colon {
            return None;
        }
        let bare = matches!(
            function.kind,
            Kind::Available | Kind::Ambiguous | Kind::Locked | Kind::CurrentChanged | Kind::New
        );
        (parenthesized || bare)
            .then(|| record_function_operand(self.text(&function)))
            .flatten()
    }

    /// Whether the token at `i` starts an aggregate phrase: `TOTAL`, `COUNT`,
    /// `AVERAGE`, `MAXIMUM`, `MINIMUM` and their `SUB-` forms.
    fn aggregate_phrase(&self, i: usize) -> bool {
        self.tokens.get(i).is_some_and(|t| {
            matches!(
                t.kind,
                Kind::Total
                    | Kind::Count
                    | Kind::Average
                    | Kind::Maximum
                    | Kind::Minimum
                    | Kind::SubTotal
                    | Kind::SubCount
                    | Kind::SubAverage
                    | Kind::SubMaximum
                    | Kind::SubMinimum
            )
        })
    }

    /// Whether the `:` or `::` at `i` starts a dynamic buffer access that may
    /// change a record: `h:BUFFER-CREATE()`, `h:BUFFER-DELETE()`,
    /// `h:BUFFER-COPY(...)`, `h:BUFFER-VALUE = v`, `h::f = v`, and
    /// `h:FIND-FIRST(..., EXCLUSIVE-LOCK)` and its siblings.
    fn dynamic_update(&self, i: usize, limit: usize, sc: &Scan) -> bool {
        let at = self.tokens[i].start;
        let in_write = sc.targets.iter().any(|w| inside(*w, at));
        if self.tokens[i].kind == Kind::DoubleColon {
            return in_write;
        }
        let name = self.text(&self.tokens[i + 1]);
        let is = |m: &str| name.eq_ignore_ascii_case(m);
        if is("buffer-create")
            || is("buffer-delete")
            || is("buffer-copy")
            || is("raw-transfer")
            || is("save-row-changes")
        {
            return true;
        }
        if is("buffer-value") {
            return in_write;
        }
        let finds = [
            "find-first",
            "find-last",
            "find-unique",
            "find-by-rowid",
            "find-current",
        ];
        if finds.iter().any(|m| is(m))
            && self.tokens.get(i + 2).map(|t| t.kind) == Some(Kind::LeftParen)
        {
            let close = close_paren(&self.tokens, i + 2).min(limit);
            return self.tokens[i + 2..close]
                .iter()
                .any(|t| t.kind == Kind::ExclusiveLock);
        }
        false
    }

    /// `CAN-FIND([FIRST|LAST|...] t ... [lock])` at `i`. Its own buffer is
    /// private; references to other buffers inside it are free references.
    /// Returns the index after the closing parenthesis.
    fn can_find(&mut self, i: usize, limit: usize, sc: &Scan) -> usize {
        let close = close_paren(&self.tokens, i + 1).min(limit);
        let at = i + 2 + usize::from(qualifier(self.tokens.get(i + 2).map(|t| t.kind)));
        if at >= close || !self.name_at(&self.tokens, at) {
            return close;
        }
        let (name, span) = self.name_text(&self.tokens, at);
        let after = self.skip_name(&self.tokens, at);
        let lock = phrase_lock(&self.tokens, at..close.saturating_sub(1).max(at));
        let end = self.tokens[close - 1].start as u32;
        let hidden = self.hidden(self.tokens[i].start as u32, span.end, end);
        self.out.privates.push((sc.unit, fold(last_segment(&name))));
        let private = (self.out.privates.len() - 1) as u32;
        let phrase = self.lock_place(
            self.tokens
                .get(after..close.saturating_sub(1).max(after))
                .unwrap_or(&[]),
            Span {
                start: sc.origin,
                end: span.end,
            },
            hidden,
            false,
        );
        self.log(Event::CanFind {
            read: self.out.reads.len(),
            private: private as usize,
        });
        self.out.reads.push(RawRead {
            unit: sc.unit,
            block: sc.block,
            stmt: sc.stmt,
            kind: ReadKind::CanFind,
            name,
            at: span,
            lock,
            target: ReadTarget::Private,
            query: None,
            hidden,
            phrase,
        });
        let mut inner = self.out.contexts[sc.context as usize].clone();
        inner.phrase.insert(0, Phrase::Private(private));
        self.out.contexts.push(inner);
        let context = (self.out.contexts.len() - 1) as u32;
        let scan = Scan {
            unit: sc.unit,
            block: sc.block,
            header_of: sc.header_of,
            stmt: sc.stmt,
            origin: sc.origin,
            form: sc.form,
            write: None,
            writes: &[],
            consumed: sc.consumed,
            targets: sc.targets,
            context,
            names_only: sc.names_only,
        };
        self.scan(after..close.saturating_sub(1).max(after), &scan);
        close
    }
}

trait Cover {
    fn cover(self, other: Span) -> Span;
}

impl Cover for Span {
    /// The span from the start of one to the end of the other.
    fn cover(self, other: Span) -> Span {
        Span {
            start: self.start.min(other.start),
            end: self.end.max(other.end),
        }
    }
}

/// The span of the tokens `start..end`.
fn token_span(toks: &[Token], start: usize, end: usize) -> Span {
    Span {
        start: toks[start].start as u32,
        end: toks[end - 1].end as u32,
    }
}

fn inside(span: Span, at: usize) -> bool {
    (span.start as usize) <= at && at < span.end as usize
}

fn adjacent(toks: &[Token], i: usize) -> bool {
    i > 0 && matches!((toks.get(i - 1), toks.get(i)), (Some(a), Some(b)) if a.end == b.start)
}

fn list_span(pools: &AstPools, list: StmtList) -> Option<Span> {
    let ids = pools.stmts(list);
    Some(Span {
        start: pools.stmt(*ids.first()?).span.start,
        end: pools.stmt(*ids.last()?).span.end,
    })
}

/// The table of a trigger target: `[db.]table` of a table event, and `[db.]table` of the
/// `[db.]table.field` of `ASSIGN`.
fn trigger_table(event: DbTriggerEvent, target: &str) -> &str {
    match event {
        DbTriggerEvent::Assign => target.rsplit_once('.').map_or(target, |(table, _)| table),
        _ => target,
    }
}

fn event_of(event: DbTriggerEvent) -> TriggerEvent {
    match event {
        DbTriggerEvent::Write => TriggerEvent::Write,
        DbTriggerEvent::Create => TriggerEvent::Create,
        DbTriggerEvent::Delete => TriggerEvent::Delete,
        DbTriggerEvent::Find => TriggerEvent::Find,
        DbTriggerEvent::Assign => TriggerEvent::Assign,
        DbTriggerEvent::ReplicationCreate => TriggerEvent::ReplicationCreate,
        DbTriggerEvent::ReplicationDelete | DbTriggerEvent::ReplicationWrite => TriggerEvent::Other,
    }
}

/// The last dotted segment: `db.table` gives `table`.
pub(crate) fn last_segment(name: &str) -> &str {
    name.rsplit('.').next().unwrap_or(name)
}

/// A word that may name a buffer, field or variable.
fn is_word(kind: Kind, text: &str) -> bool {
    !matches!(
        kind,
        Kind::StringLiteral
            | Kind::IntegerLiteral
            | Kind::BigIntLiteral
            | Kind::DecimalLiteral
            | Kind::DateLiteral
            | Kind::Preprop
            | Kind::Invalid
    ) && text
        .bytes()
        .next()
        .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
}

/// An identifier, or an unreserved keyword that lexed as one until the lexer
/// learned it (the aggregate words, `FILE`): a name like any other.
fn named_like_identifier(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Identifier
            | Kind::File
            | Kind::Total
            | Kind::Count
            | Kind::Average
            | Kind::Maximum
            | Kind::Minimum
            | Kind::SubTotal
            | Kind::SubCount
            | Kind::SubAverage
            | Kind::SubMaximum
            | Kind::SubMinimum
    )
}

/// `EACH`, `FIRST`, `LAST`, `NEXT`, `PREV` before a record phrase's buffer.
fn qualifier(kind: Option<Kind>) -> bool {
    matches!(
        kind,
        Some(Kind::Each | Kind::First | Kind::Last | Kind::Next | Kind::Prev)
    )
}

fn lock_kind(kind: Kind) -> Option<LockMode> {
    match kind {
        Kind::NoLock => Some(LockMode::NoLock),
        Kind::ShareLock => Some(LockMode::ShareLock),
        Kind::ExclusiveLock => Some(LockMode::ExclusiveLock),
        _ => None,
    }
}

/// The lock of a record phrase: a lock keyword at paren depth 0.
fn phrase_lock(toks: &[Token], range: std::ops::Range<usize>) -> Option<LockMode> {
    let mut depth = 0i32;
    for t in toks.get(range).unwrap_or(&[]) {
        match t.kind {
            Kind::LeftParen | Kind::LeftBracket => depth += 1,
            Kind::RightParen | Kind::RightBracket => depth -= 1,
            k if depth == 0 => {
                if let Some(m) = lock_kind(k) {
                    return Some(m);
                }
            }
            _ => {}
        }
    }
    None
}

/// The index after the bracket that closes the one at `open`.
fn close_bracket(toks: &[Token], open: usize) -> usize {
    let mut depth = 0i32;
    for (j, t) in toks.iter().enumerate().skip(open) {
        match t.kind {
            Kind::LeftBracket => depth += 1,
            Kind::RightBracket => {
                depth -= 1;
                if depth == 0 {
                    return j + 1;
                }
            }
            _ => {}
        }
    }
    toks.len()
}

/// The index after the parenthesis that closes the one at `open`.
fn close_paren(toks: &[Token], open: usize) -> usize {
    let mut depth = 0i32;
    let mut j = open;
    while j < toks.len() {
        match toks[j].kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => {
                depth -= 1;
                if depth == 0 {
                    return j + 1;
                }
            }
            _ => {}
        }
        j += 1;
    }
    toks.len()
}

/// The span of an assignment target that a write lands in: a field, an array
/// element, or the first argument of `ENTRY`, `SUBSTRING`, `OVERLAY` and the
/// like. An attribute (`x:SCREEN-VALUE`) is no record write.
fn write_span(pools: &AstPools, target: ExprId) -> Option<Span> {
    let expr = pools.expr(target);
    match &expr.kind {
        EK::Identifier(_) | EK::FieldAccess { .. } => Some(expr.span),
        EK::ArrayAccess { array, .. } => write_span(pools, *array),
        EK::FunctionCall { arguments, .. } => pools
            .exprs(*arguments)
            .first()
            .copied()
            .and_then(|a| write_span(pools, a)),
        _ => None,
    }
}

/// Keywords after which a word names no record: a frame, stream, query,
/// class, type, label or procedure.
fn names_no_record(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Frame
            | Kind::Stream
            | Kind::Query
            | Kind::Browse
            | Kind::Menu
            | Kind::TempTable
            | Kind::Table
            | Kind::Dataset
            | Kind::Like
            | Kind::Leave
            | Kind::Next
            | Kind::Undo
            | Kind::Retry
            | Kind::New
            | Kind::KwAs
            | Kind::Class
            | Kind::Inherits
            | Kind::Implements
            | Kind::Procedure
            | Kind::Function
            | Kind::Run
            | Kind::Format
            | Kind::Label
            | Kind::ColumnLabel
    )
}

/// Tokens after which a keyword-spelled word can be an operand (a field).
fn operand_before(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Equals
            | Kind::Eq
            | Kind::Ne
            | Kind::Lt
            | Kind::Le
            | Kind::Gt
            | Kind::Ge
            | Kind::LessThan
            | Kind::GreaterThan
            | Kind::LessThanOrEqual
            | Kind::GreaterThanOrEqual
            | Kind::NotEqual
            | Kind::Plus
            | Kind::Minus
            | Kind::Star
            | Kind::Slash
            | Kind::LeftParen
            | Kind::Comma
            | Kind::KwWhere
            | Kind::And
            | Kind::Or
            | Kind::Not
            | Kind::Then
            | Kind::KwElse
            | Kind::By
            | Kind::Begins
            | Kind::Matches
            | Kind::Contains
            | Kind::Available
            | Kind::Locked
            | Kind::Ambiguous
            | Kind::Of
            | Kind::Buffer
            | Kind::Using
    )
}

/// Statements the parser skips that read records but never change one.
fn read_only_statement(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Export
            | Kind::Put
            | Kind::Enable
            | Kind::Disable
            | Kind::PromptFor
            | Kind::Choose
            | Kind::Readkey
            | Kind::PutKeyValue
            | Kind::Seek
            | Kind::Accumulate
            | Kind::View
            | Kind::Hide
            | Kind::Clear
            | Kind::Color
            | Kind::Down
            | Kind::Up
            | Kind::Underline
            | Kind::Page
            | Kind::Pause
            | Kind::WaitFor
            | Kind::Apply
            | Kind::Status
            | Kind::Bell
            | Kind::Process
            | Kind::Quit
            | Kind::Undo
            | Kind::NextPrompt
            | Kind::OsCommand
            | Kind::Unix
            | Kind::Dos
            | Kind::Compile
            | Kind::Connect
            | Kind::Disconnect
            | Kind::SystemDialog
            | Kind::Scroll
            | Kind::Input
            | Kind::Output
            | Kind::Display
            | Kind::Message
            | Kind::KwReturn
            | Kind::Leave
            | Kind::Next
            | Kind::Release
            | Kind::Validate
            | Kind::On
            | Kind::FrameField
            | Kind::Accum
            | Kind::OsCopy
            | Kind::OsAppend
            | Kind::OsDelete
            | Kind::OsRename
            | Kind::OsCreateDir
    )
}
