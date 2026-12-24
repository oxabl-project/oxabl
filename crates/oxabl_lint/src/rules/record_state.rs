//! What each CFG node does to the records of a file's buffers, read from the
//! scope analysis and the statement of the node. The class default buffer rules
//! (DB008, DB009) and `condition-always-false` (DB010) solve their dataflow
//! over these events.

use oxabl_ast::{
    AstPools, CreateTarget, ExprId, ExpressionKind, FindType, NodeId, Span, Statement,
    StatementKind, StmtList,
};
use oxabl_flow::{BlockKind, Cfg, EdgeKind, ForQualifier, NodeIx, NodeKind, UnitKind};
use oxabl_lexer::{Kind, Token};
use oxabl_scope::{BufferId, FileScopes, ReadKind, UpdateKind};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashMap;

use super::lock_support::names_buffer;
use super::syntactic::{Visitor, walk_block};

/// Buffers one analysis can follow: one bit of a mask each.
pub(super) const MAX_BUFFERS: usize = 64;

/// The buffers an analysis follows, by their bit.
pub(super) struct Followed {
    bits: Vec<Option<u32>>,
    pub ids: Vec<BufferId>,
}

impl Followed {
    /// The first [`MAX_BUFFERS`] buffers `keep` accepts.
    pub fn new(scopes: &FileScopes, keep: impl Fn(BufferId) -> bool) -> Self {
        let mut bits = vec![None; scopes.buffers().len()];
        let mut ids = Vec::new();
        let mut bit = 0u32;
        for buffer in scopes.buffers() {
            if ids.len() < MAX_BUFFERS && keep(buffer.id) {
                bits[buffer.id.index()] = Some(bit);
                bit += 1;
                ids.push(buffer.id);
            }
        }
        Followed { bits, ids }
    }

    pub fn bit(&self, id: BufferId) -> u64 {
        self.bits[id.index()].map_or(0, |b| 1 << b)
    }
}

/// One place that reads or writes the record a buffer holds.
#[derive(Debug, Clone, Copy)]
pub(super) struct Use {
    pub buffer: u64,
    pub at: Span,
    /// The target of an assignment or `BUFFER-COPY`, which OpenEdge writes
    /// after it evaluates the rest of the statement, calls included.
    pub written_last: bool,
}

/// What one CFG node does, as masks over the followed buffers.
#[derive(Debug, Clone, Default)]
pub(super) struct Event {
    /// `FIND` (not `CURRENT`), a `FOR` phrase, `CREATE` or `INSERT`: the buffer
    /// holds another record, or none after a failed `FIND`.
    pub positions: u64,
    /// `RELEASE` and `DELETE`: the buffer holds no record.
    pub drops: u64,
    /// The record is given to code or a statement the model cannot follow.
    pub escapes: u64,
    /// `AVAILABLE b` is evaluated here.
    pub tested: u64,
    /// `ROWID(b)` or `RECID(b)`: the routine may find the record again.
    pub remembered: u64,
    /// `FIND NEXT`, `PREV` or `CURRENT`: the statement starts from the record
    /// the buffer holds.
    pub continues: u64,
    /// The condition holds no record in these buffers when it is true.
    pub none_if_true: u64,
    /// The same when it is false.
    pub none_if_false: u64,
    pub uses: Vec<Use>,
}

/// What [`events`] reads for every routine of a file.
#[derive(Clone, Copy)]
pub(super) struct Records<'a> {
    pub ctx: &'a AnalysisContext<'a>,
    pub scopes: &'a FileScopes,
    pub tokens: &'a [Token],
    pub followed: &'a Followed,
    pub statements: &'a Statements,
}

/// The events of every node of `cfg`, by node index.
pub(super) fn events(records: &Records, cfg: &Cfg) -> Vec<Event> {
    let mut events = vec![Event::default(); cfg.node_count()];
    for (n, node) in cfg.nodes() {
        if !matches!(node.kind, NodeKind::Stmt | NodeKind::Head) {
            continue;
        }
        let Some(facts) = node.stmt.and_then(|stmt| records.statements.0.get(&stmt)) else {
            continue;
        };
        let event = &mut events[n.index()];
        records.reads(facts, event);
        records.shape(facts, event);
        records.references(facts, event);
        event.uses.sort_by_key(|u| u.at.start);
    }
    events
}

impl Records<'_> {
    /// The bit of the buffer named at `span`.
    fn named(&self, span: Span) -> u64 {
        buffer_at(self.scopes, span.start).map_or(0, |b| self.followed.bit(b))
    }

    /// The `FIND` and `FOR` phrases of a statement.
    fn reads(&self, facts: &Facts, event: &mut Event) {
        for &i in &facts.reads {
            let read = &self.scopes.reads()[i as usize];
            let bit = read.buffer.map_or(0, |b| self.followed.bit(b));
            if !matches!(
                read.kind,
                ReadKind::Find | ReadKind::For | ReadKind::Preselect
            ) || bit == 0
            {
                continue;
            }
            let how = match facts.shape {
                Some(Shape::Find(how)) if read.kind == ReadKind::Find => Some(how),
                _ => None,
            };
            if matches!(
                how,
                Some(FindType::Next | FindType::Prev | FindType::Current)
            ) {
                event.continues |= bit;
                event.uses.push(Use {
                    buffer: bit,
                    at: read.at,
                    written_last: false,
                });
            }
            // `FIND CURRENT` reads the record the buffer already holds again.
            if how != Some(FindType::Current) {
                event.positions |= bit;
            }
        }
    }

    /// What the form of the statement does.
    fn shape(&self, facts: &Facts, event: &mut Event) {
        match facts.shape {
            Some(Shape::Release { buffer, .. }) => event.drops |= self.named(buffer),
            Some(Shape::Delete(buffer)) => {
                let bit = self.named(buffer);
                event.drops |= bit;
                if bit != 0 {
                    event.uses.push(Use {
                        buffer: bit,
                        at: buffer,
                        written_last: false,
                    });
                }
            }
            Some(Shape::Create(name)) => event.positions |= self.named(name),
            Some(Shape::BufferCopy { source, target }) => {
                for (name, written_last) in [(source, false), (target, true)] {
                    let bit = self.named(name);
                    if bit != 0 {
                        event.uses.push(Use {
                            buffer: bit,
                            at: name,
                            written_last,
                        });
                    }
                }
            }
            Some(Shape::If { condition, .. } | Shape::While(condition)) => {
                (event.none_if_true, event.none_if_false) = absent(
                    self.ctx.pools,
                    condition,
                    &|span| self.named(span),
                    MAX_CONDITION_DEPTH,
                );
            }
            _ => {}
        }
    }

    /// The names of a buffer in the statement. [`Records::reads`] runs first.
    fn references(&self, facts: &Facts, event: &mut Event) {
        for &i in &facts.refs {
            let r = &self.scopes.references()[i as usize];
            let bit = self.followed.bit(r.buffer);
            if bit == 0 {
                continue;
            }
            if r.passed || r.opaque {
                event.escapes |= bit;
                continue;
            }
            // `INSERT` is a statement the parser skips: the scope analysis
            // marks its record as created.
            if r.write == Some(UpdateKind::Create) {
                event.positions |= bit;
                continue;
            }
            // A field in the record phrase of a `FIND` or `FOR` is a field of
            // the records searched, not of the record the buffer holds.
            if event.positions & bit != 0 {
                continue;
            }
            match preceding(self.tokens, r.at.start) {
                Some(Kind::Available) => event.tested |= bit,
                Some(Kind::Rowid | Kind::Recid) => event.remembered |= bit,
                _ => {}
            }
            event.uses.push(Use {
                buffer: bit,
                at: r.at,
                written_last: r.write.is_some(),
            });
        }
    }
}

/// What the analyses read of one statement.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Shape {
    Find(FindType),
    Release {
        buffer: Span,
        no_error: bool,
    },
    Delete(Span),
    Create(Span),
    BufferCopy {
        source: Span,
        target: Span,
    },
    /// An `IF`, with the span of the whole statement.
    If {
        condition: ExprId,
        whole: Span,
    },
    /// `DO WHILE` or `REPEAT WHILE`.
    While(ExprId),
}

/// Each statement of a file with the records and references it holds.
#[derive(Default)]
pub(crate) struct Statements(FxHashMap<NodeId, Facts>);

#[derive(Default)]
struct Facts {
    shape: Option<Shape>,
    refs: Vec<u32>,
    reads: Vec<u32>,
}

impl Statements {
    pub fn new(program: StmtList, pools: &AstPools, scopes: &FileScopes) -> Self {
        let mut out = Statements::default();
        walk_block(&mut out, pools, program);
        for (i, r) in (0u32..).zip(scopes.references()) {
            if let Some(stmt) = r.stmt {
                out.0.entry(stmt).or_default().refs.push(i);
            }
        }
        for (i, r) in (0u32..).zip(scopes.reads()) {
            out.0.entry(r.stmt).or_default().reads.push(i);
        }
        out
    }

    pub fn shape(&self, stmt: NodeId) -> Option<Shape> {
        self.0.get(&stmt).and_then(|f| f.shape)
    }

    /// Every statement with a shape, in no order.
    pub fn shapes(&self) -> impl Iterator<Item = (NodeId, Shape)> + '_ {
        self.0.iter().filter_map(|(&id, f)| Some((id, f.shape?)))
    }
}

impl Visitor for Statements {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        let shape = match &stmt.kind {
            StatementKind::Find { find_type, .. } => Shape::Find(*find_type),
            StatementKind::Release { buffer, no_error } => Shape::Release {
                buffer: buffer.span,
                no_error: *no_error,
            },
            StatementKind::Delete { buffer, .. } => Shape::Delete(buffer.span),
            StatementKind::Create {
                target: CreateTarget::Name(name),
                ..
            } => Shape::Create(name.span),
            StatementKind::BufferCopy { source, target, .. } => Shape::BufferCopy {
                source: source.span,
                target: target.span,
            },
            StatementKind::If { condition, .. } => Shape::If {
                condition: *condition,
                whole: stmt.span,
            },
            StatementKind::Do {
                while_condition: Some(condition),
                ..
            }
            | StatementKind::Repeat {
                while_condition: Some(condition),
                ..
            } => Shape::While(*condition),
            _ => return true,
        };
        self.0.entry(stmt.id).or_default().shape = Some(shape);
        true
    }
}

/// The buffer named at `start`.
pub(super) fn buffer_at(scopes: &FileScopes, start: u32) -> Option<BufferId> {
    let refs = scopes.references();
    let at = refs.partition_point(|r| r.at.start < start);
    refs.get(at)
        .filter(|r| r.at.start == start)
        .map(|r| r.buffer)
}

/// The token before the one at `start`, past comments and a parenthesis.
pub(super) fn preceding(tokens: &[Token], start: u32) -> Option<Kind> {
    let at = tokens.partition_point(|t| t.start < start);
    tokens[..at]
        .iter()
        .rev()
        .find(|t| !matches!(t.kind, Kind::Comment | Kind::LeftParen))
        .map(|t| t.kind)
}

/// The buffers that something other than a statement naming them can move: a
/// query, a data source, a buffer handle, a trigger or a property accessor.
/// Indexed by [`BufferId`].
pub(super) fn moved_elsewhere(
    ctx: &AnalysisContext,
    tokens: &[Token],
    scopes: &FileScopes,
) -> Vec<bool> {
    let named = named_elsewhere(ctx.source, tokens);
    let multi = ctx.schema.is_multi();
    let mut out: Vec<bool> = scopes
        .buffers()
        .iter()
        .map(|b| {
            named.iter().any(|&(written, at)| {
                if multi {
                    names_buffer(scopes, multi, (written, at), (b.id, &b.name))
                } else {
                    written.eq_ignore_ascii_case(&b.name)
                }
            })
        })
        .collect();
    for read in scopes.reads() {
        if let Some(buffer) = read.buffer
            && (matches!(read.kind, ReadKind::OpenQuery | ReadKind::Get)
                || matches!(
                    scopes.unit(read.unit).kind,
                    UnitKind::Trigger | UnitKind::PropertyGet | UnitKind::PropertySet
                ))
        {
            out[buffer.index()] = true;
        }
    }
    out
}

/// The names that a `DEFINE QUERY`, a `DEFINE DATA-SOURCE` or a `BUFFER b:`
/// handle gives to code that can move the buffer at any time.
fn named_elsewhere<'a>(source: &'a str, tokens: &[Token]) -> Vec<(&'a str, u32)> {
    let tokens: Vec<&Token> = tokens.iter().filter(|t| t.kind != Kind::Comment).collect();
    let text = |t: &Token| (&source[t.start as usize..t.end as usize], t.start);
    let ends = |t: &Token| {
        t.kind == Kind::Eof
            || t.kind == Kind::Period
                && source[t.end as usize..]
                    .chars()
                    .next()
                    .is_none_or(char::is_whitespace)
    };
    let mut names = Vec::new();
    let mut defining = false;
    let mut listing = false;
    for (i, t) in tokens.iter().enumerate() {
        match t.kind {
            _ if ends(t) => (defining, listing) = (false, false),
            Kind::Define => defining = true,
            Kind::Query | Kind::DataSource if defining => listing = true,
            Kind::Buffer => names.extend(handle_name(source, &tokens[i + 1..])),
            _ if listing => names.push(text(t)),
            _ => {}
        }
    }
    names
}

/// The name of `BUFFER name:`, which starts `rest`, with where it starts. The
/// lexer splits `database.table`, so the adjacent parts are joined.
fn handle_name<'a>(source: &'a str, rest: &[&Token]) -> Option<(&'a str, u32)> {
    let first = rest.first()?;
    let mut end = first.end;
    for token in &rest[1..] {
        if token.kind == Kind::Colon {
            return Some((&source[first.start as usize..end as usize], first.start));
        }
        if token.start != end {
            break;
        }
        end = token.end;
    }
    None
}

/// Operators of one condition that are followed.
pub(super) const MAX_CONDITION_DEPTH: u8 = 16;

/// The argument of an `AVAILABLE` test, when `call` is one.
pub(super) fn available_argument(pools: &AstPools, condition: ExprId) -> Option<Span> {
    let ExpressionKind::FunctionCall { name, arguments } = &pools.expr(condition).kind else {
        return None;
    };
    let word = pools.ident(*name);
    let available = word.len() >= 5 && "available".starts_with(&word.to_ascii_lowercase());
    match pools.exprs(*arguments) {
        [argument] if available => Some(pools.expr(*argument).span),
        _ => None,
    }
}

/// The buffers that hold no record when `condition` is true, and those that
/// hold none when it is false.
fn absent(
    pools: &AstPools,
    condition: ExprId,
    named: &impl Fn(Span) -> u64,
    depth: u8,
) -> (u64, u64) {
    let Some(depth) = depth.checked_sub(1) else {
        return (0, 0);
    };
    match &pools.expr(condition).kind {
        ExpressionKind::FunctionCall { .. } => {
            let buffer = available_argument(pools, condition);
            (0, buffer.map_or(0, named))
        }
        ExpressionKind::Not(inner) => {
            let (t, f) = absent(pools, *inner, named, depth);
            (f, t)
        }
        ExpressionKind::And(l, r) => {
            let (lt, lf) = absent(pools, *l, named, depth);
            let (rt, rf) = absent(pools, *r, named, depth);
            (lt | rt, lf & rf)
        }
        ExpressionKind::Or(l, r) => {
            let (lt, lf) = absent(pools, *l, named, depth);
            let (rt, rf) = absent(pools, *r, named, depth);
            (lt & rt, lf | rf)
        }
        _ => (0, 0),
    }
}

/// The buffers that hold no record on `edge` out of node `n`: the branch of an
/// `AVAILABLE` test, or a `FOR EACH` that ran out of records. A `FOR FIRST` or
/// `FOR LAST` keeps its record after the block.
pub(super) fn emptied_on(cfg: &Cfg, n: NodeIx, event: &Event, edge: EdgeKind) -> u64 {
    match edge {
        EdgeKind::True => event.none_if_true,
        EdgeKind::False => event.none_if_false,
        EdgeKind::LoopDone => {
            let each = matches!(
                cfg.block(cfg.node(n).block).kind,
                BlockKind::For(q) if !matches!(q, ForQualifier::First | ForQualifier::Last)
            );
            let exhausted = if each { event.positions } else { 0 };
            exhausted | event.none_if_false
        }
        _ => 0,
    }
}
