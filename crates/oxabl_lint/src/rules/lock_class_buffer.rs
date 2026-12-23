//! LK002 in a class file: a class default buffer is scoped to the class block
//! (rule B3), so a record a method locks in a transaction stays in it after the
//! method returns, until the object is deleted or the buffer moves.

use oxabl_ast::{Span, StmtList};
use oxabl_common::Diagnostic;
use oxabl_flow::{
    BlockId, Cfg, EdgeKind, ExitKind, FlowOptions, NodeIx, NodeKind, UnitBuilder, UnitId, UnitKind,
    dataflow::BitSet,
};
use oxabl_lexer::{Kind, Lexer};
use oxabl_scope::{
    Buffer, BufferKind, FileScopes, Lock, LockMode, ReadKind, RecordRead, Table, UnitScopes,
};
use oxabl_semantic::AnalysisContext;

use super::LK002;
use super::handle_support::warning;
use super::lock_outlives_transaction::{released_after, scope_documented, scope_of, takes_lock};
use super::lock_support::{buffer_label, describe_block, names_buffer, table_label};

/// The class file under judgement.
pub(super) struct ClassFile<'a> {
    scopes: &'a FileScopes,
    ctx: &'a AnalysisContext<'a>,
    builder: UnitBuilder<'a>,
}

impl<'a> ClassFile<'a> {
    pub(super) fn new(
        scopes: &'a FileScopes,
        program: StmtList,
        ctx: &'a AnalysisContext<'a>,
    ) -> Self {
        let builder = UnitBuilder::with_tokens(
            program,
            ctx.pools,
            ctx.source,
            ctx.tokens,
            &FlowOptions::default(),
        );
        ClassFile {
            scopes,
            ctx,
            builder,
        }
    }

    /// The finding for the reads into one buffer inside one outermost
    /// transaction block. Only what a compiler confirmed or what follows from
    /// it: a `FIND` of the default buffer in a method or a constructor.
    pub(super) fn finding(
        &mut self,
        buffer: &Buffer,
        unit: &UnitScopes,
        tx: BlockId,
        reads: &[&RecordRead],
    ) -> Option<Diagnostic> {
        let scopes = self.scopes;
        if buffer.kind != BufferKind::Default
            || !matches!(buffer.table, Table::Database { .. })
            || !matches!(unit.kind, UnitKind::Method | UnitKind::Constructor)
        {
            return None;
        }
        // Unknown too for a table that an unread base class may shadow.
        let buffer_scopes = buffer.scopes()?;
        if reads.iter().any(|r| matches!(r.lock, Lock::Unknown(_))) {
            return None;
        }
        let last = reads.iter().max_by_key(|r| r.at.start)?;
        let first = reads.iter().find(|r| takes_lock(r))?;
        // A `FOR` phrase that another method's reference raises to the class
        // scope is not confirmed.
        if !takes_lock(last) || first.kind != ReadKind::Find || last.kind != ReadKind::Find {
            return None;
        }
        let scope = scope_of(scopes, buffer_scopes, first)?;
        // The class block owns the buffer. A method's own implicit transaction,
        // which is not confirmed, is its routine block: no path leaves it.
        if scope.unit != buffer.owner
            || reads
                .iter()
                .any(|r| !scope_documented(scopes, buffer.id, scope, r))
        {
            return None;
        }
        let tx_span = unit.block(tx).span;
        if released_after(self.ctx.source, tx_span, last.at.start, self.names(buffer)) {
            return None;
        }
        let clearing = self.clearing_methods(buffer);
        let rest_of_tx = Span {
            start: last.at.start,
            end: tx_span.end,
        };
        if calls_one(self.ctx.source, rest_of_tx, &clearing)
            || !self.held_at_a_return(buffer, unit.unit, tx, &clearing)
        {
            return None;
        }
        Some(self.report(buffer, unit, tx, first))
    }

    /// Whether the name written at an offset is `buffer`.
    fn names<'b>(&'b self, buffer: &'b Buffer) -> impl Fn(&str, u32) -> bool + 'b {
        let multi = self.ctx.schema.is_multi();
        move |written, at| {
            names_buffer(self.scopes, multi, (written, at), (buffer.id, &buffer.name))
        }
    }

    /// Whether the read moves the buffer off the locked record. What a `FOR`
    /// or `PRESELECT` leaves in it is not decided.
    fn unlocks(&self, buffer: &Buffer, read: &RecordRead) -> bool {
        read.buffer == Some(buffer.id)
            && matches!(
                read.kind,
                ReadKind::Find | ReadKind::For | ReadKind::Preselect
            )
            && read.lock.effective() == Some(LockMode::NoLock)
    }

    /// The methods of the class that release the buffer or read it with
    /// `NO-LOCK`: a call of one may let the record go.
    fn clearing_methods(&self, buffer: &Buffer) -> Vec<&'a str> {
        let scopes = self.scopes;
        scopes
            .units()
            .iter()
            .filter(|u| u.kind == UnitKind::Method)
            .filter(|u| {
                released_after(self.ctx.source, u.span, u.span.start, self.names(buffer))
                    || scopes
                        .reads()
                        .iter()
                        .any(|r| r.unit == u.unit && self.unlocks(buffer, r))
            })
            .filter_map(|u| u.name.as_deref())
            .collect()
    }

    /// Whether a path leaves the transaction block and returns from the
    /// routine with the record still in the buffer. Raised conditions are not
    /// followed.
    fn held_at_a_return(
        &mut self,
        buffer: &Buffer,
        unit: UnitId,
        tx: BlockId,
        clearing: &[&str],
    ) -> bool {
        let cfg = self.builder.build(unit);
        let mut clears = BitSet::new_empty(cfg.node_count());
        for read in self.scopes.reads() {
            if read.unit == unit && self.unlocks(buffer, read) {
                for n in cfg.nodes_of(read.stmt) {
                    clears.insert(n.index());
                }
            }
        }
        for (n, node) in cfg.nodes() {
            let at = node.span;
            if node.kind == NodeKind::Stmt
                && (released_after(self.ctx.source, at, at.start, self.names(buffer))
                    || calls_one(self.ctx.source, at, clearing))
            {
                clears.insert(n.index());
            }
        }
        returns_around(&cfg, tx, &clears)
    }

    fn report(
        &self,
        buffer: &Buffer,
        unit: &UnitScopes,
        tx: BlockId,
        first: &RecordRead,
    ) -> Diagnostic {
        let source = self.ctx.source;
        let routine = match unit.kind {
            UnitKind::Constructor => "constructor",
            _ => "method",
        };
        // A static method has no object whose deletion would free the record.
        let until = if is_static(source, unit.span) {
            "until the buffer moves"
        } else {
            "until the object is deleted or the buffer moves"
        };
        let label = buffer_label(buffer);
        warning(
            self.ctx,
            LK002,
            format!(
                "`{label}` is the class default buffer: its record stays SHARE-LOCKed after the \
                 transaction of {} ends, {until}",
                describe_block(source, unit, tx),
            ),
            format!(
                "Define a buffer in the {routine} (`DEFINE BUFFER {name} FOR {table}.`), or \
                 `RELEASE {label}` before the transaction ends.",
                name = buffer.name,
                table = table_label(&buffer.table),
            ),
            first.at,
        )
    }
}

/// Whether a path from the end of block `tx` leaves the routine without passing
/// a node of `avoid`.
fn returns_around(cfg: &Cfg, tx: BlockId, avoid: &BitSet) -> bool {
    let mut seen = BitSet::new_empty(cfg.node_count());
    let mut stack: Vec<NodeIx> = cfg
        .nodes()
        .filter(|(_, node)| node.kind == NodeKind::After(tx))
        .map(|(n, _)| n)
        .collect();
    while let Some(n) = stack.pop() {
        if avoid.contains(n.index()) || !seen.insert(n.index()) {
            continue;
        }
        // `RETURN ERROR` and `THROW` leave the record in the buffer too.
        if matches!(
            cfg.node(n).kind,
            NodeKind::Exit(ExitKind::Return | ExitKind::Error)
        ) {
            return true;
        }
        stack.extend(
            cfg.successors(n)
                .filter(|e| !matches!(e.kind, EdgeKind::Raise(_)))
                .map(|e| e.to),
        );
    }
    false
}

/// Whether the text at `span` calls one of `methods`: the name, then `(`.
fn calls_one(source: &str, span: Span, methods: &[&str]) -> bool {
    let Some(text) = source.get(span.start as usize..span.end as usize) else {
        return false;
    };
    let mut tokens = Lexer::new(text)
        .filter(|t| t.kind != Kind::Comment)
        .peekable();
    while let Some(t) = tokens.next() {
        if t.kind == Kind::Eof {
            break;
        }
        if tokens.peek().is_some_and(|n| n.kind == Kind::LeftParen)
            && methods
                .iter()
                .any(|m| m.eq_ignore_ascii_case(t.slice(text)))
        {
            return true;
        }
    }
    false
}

/// Whether the method header at `span` says `STATIC`.
fn is_static(source: &str, span: Span) -> bool {
    let Some(text) = source.get(span.start as usize..span.end as usize) else {
        return false;
    };
    Lexer::new(text)
        .take_while(|t| !matches!(t.kind, Kind::LeftParen | Kind::Eof))
        .any(|t| t.kind == Kind::KwStatic)
}
