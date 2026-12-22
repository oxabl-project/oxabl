//! What each CFG node does to the records of a file's buffers, read from the
//! scope analysis and the statement of the node. The class default buffer
//! analysis solves its dataflow over these events.

use oxabl_ast::{
    AstPools, CreateTarget, FindType, NodeId, Span, Statement, StatementKind, StmtList,
};
use oxabl_flow::{Cfg, NodeKind};
use oxabl_lexer::{Kind, Token};
use oxabl_scope::{BufferId, FileScopes, ReadKind, UpdateKind};
use rustc_hash::FxHashMap;

use super::syntactic::{Visitor, walk_block};

/// Buffers one analysis can follow: one bit of a mask each.
pub(super) const MAX_BUFFERS: usize = 64;

/// The buffers an analysis follows, by their bit.
pub(super) struct Followed {
    bits: Vec<Option<u8>>,
    pub ids: Vec<BufferId>,
}

impl Followed {
    /// The first [`MAX_BUFFERS`] buffers `keep` accepts.
    pub fn new(scopes: &FileScopes, keep: impl Fn(BufferId) -> bool) -> Self {
        let mut bits = vec![None; scopes.buffers().len()];
        let mut ids = Vec::new();
        for buffer in scopes.buffers() {
            if ids.len() < MAX_BUFFERS && keep(buffer.id) {
                bits[buffer.id.index()] = Some(ids.len() as u8);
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
    pub uses: Vec<Use>,
}

/// The events of every node of `cfg`, by node index. `unit` is the unit of the
/// CFG in `scopes`.
pub(super) fn events(
    scopes: &FileScopes,
    tokens: &[Token],
    cfg: &Cfg,
    followed: &Followed,
    statements: &Statements,
) -> Vec<Event> {
    let mut events = vec![Event::default(); cfg.node_count()];
    for (n, node) in cfg.nodes() {
        if !matches!(node.kind, NodeKind::Stmt | NodeKind::Head) {
            continue;
        }
        let Some(facts) = node.stmt.and_then(|stmt| statements.0.get(&stmt)) else {
            continue;
        };
        let event = &mut events[n.index()];
        let named = |span: Span| buffer_at(scopes, span.start).map_or(0, |b| followed.bit(b));

        for read in facts.reads.iter().map(|&i| &scopes.reads()[i as usize]) {
            let bit = read.buffer.map_or(0, |b| followed.bit(b));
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

        match facts.shape {
            Some(Shape::Release(buffer)) => event.drops |= named(buffer),
            Some(Shape::Delete(buffer)) => {
                let bit = named(buffer);
                event.drops |= bit;
                if bit != 0 {
                    event.uses.push(Use {
                        buffer: bit,
                        at: buffer,
                        written_last: false,
                    });
                }
            }
            Some(Shape::Create(name)) => event.positions |= named(name),
            Some(Shape::BufferCopy { source, target }) => {
                for (name, written_last) in [(source, false), (target, true)] {
                    let bit = named(name);
                    if bit != 0 {
                        event.uses.push(Use {
                            buffer: bit,
                            at: name,
                            written_last,
                        });
                    }
                }
            }
            _ => {}
        }

        for r in facts.refs.iter().map(|&i| &scopes.references()[i as usize]) {
            let bit = followed.bit(r.buffer);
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
            match preceding(tokens, r.at.start) {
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
        event.uses.sort_by_key(|u| u.at.start);
    }
    events
}

/// What the analyses read of one statement.
#[derive(Debug, Clone, Copy)]
pub(super) enum Shape {
    Find(FindType),
    Release(Span),
    Delete(Span),
    Create(Span),
    BufferCopy {
        source: Span,
        target: Span,
    },
    /// An `IF`, with the span of the whole statement.
    If {
        whole: Span,
    },
}

/// Each statement of a file with the records and references it holds.
#[derive(Default)]
pub(super) struct Statements(FxHashMap<NodeId, Facts>);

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
        for (i, r) in scopes.references().iter().enumerate() {
            if let Some(stmt) = r.stmt {
                out.0.entry(stmt).or_default().refs.push(i as u32);
            }
        }
        for (i, r) in scopes.reads().iter().enumerate() {
            out.0.entry(r.stmt).or_default().reads.push(i as u32);
        }
        out
    }

    pub fn shape(&self, stmt: NodeId) -> Option<Shape> {
        self.0.get(&stmt).and_then(|f| f.shape)
    }
}

impl Visitor for Statements {
    fn statement(&mut self, stmt: &Statement) -> bool {
        let shape = match &stmt.kind {
            StatementKind::Find { find_type, .. } => Shape::Find(*find_type),
            StatementKind::Release { buffer, .. } => Shape::Release(buffer.span),
            StatementKind::Delete { buffer, .. } => Shape::Delete(buffer.span),
            StatementKind::Create {
                target: CreateTarget::Name(name),
                ..
            } => Shape::Create(name.span),
            StatementKind::BufferCopy { source, target, .. } => Shape::BufferCopy {
                source: source.span,
                target: target.span,
            },
            StatementKind::If { .. } => Shape::If { whole: stmt.span },
            _ => return true,
        };
        self.0.entry(stmt.id).or_default().shape = Some(shape);
        true
    }
}

/// The buffer named at `start`.
fn buffer_at(scopes: &FileScopes, start: u32) -> Option<BufferId> {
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
