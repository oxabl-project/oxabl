//! The transaction blocks and buffer scopes of one file, and the run of the
//! analysis that they share with the database inlay hints
//! (`docs/design/transaction-view.md`).
//!
//! A kind is named only where the transaction rules would name it; every
//! other block that may be a transaction block is
//! [`Unknown`](ViewKind::Unknown) with the reason.

use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap};
use std::path::PathBuf;
use std::sync::Arc;

use oxabl_analyze::ExpandedFile;
use oxabl_ast::Span;
use oxabl_flow::{BlockId, BlockKind, UnitKind};
use oxabl_lexer::{Kind, Token};
use oxabl_lint::hints::{DatabaseHint, HintKinds};
use oxabl_parser::Program;
use oxabl_scope::{
    BlockScopes, Buffer, FileScopes, LockMode, ReadKind, ScopeKind, Table, TxKind, UnitScopes,
    UnknownReason, Update, UpdateKind,
};
use oxabl_semantic::{AnalysisContext, SourceContext, WorkspaceIndex};

use crate::PipelineConfig;

/// What an entry of the view is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ViewKind {
    Explicit,
    Implicit,
    ProcedureWide,
    Subtransaction,
    Unknown,
    BufferScope,
    TempTableBufferScope,
}

impl ViewKind {
    fn is_scope(self) -> bool {
        matches!(self, ViewKind::BufferScope | ViewKind::TempTableBufferScope)
    }
}

/// A statement that another file than the shown one wrote.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ViewPlace {
    pub path: PathBuf,
    /// In the bytes of `path`.
    pub span: Span,
    /// The text of `path` as the run read it, for a client that counts lines.
    pub text: Arc<str>,
}

/// One transaction block or buffer scope, in the shown file's own bytes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ViewBlock {
    pub kind: ViewKind,
    pub span: Span,
    pub head: Span,
    pub label: String,
    pub reason: String,
    /// The statements of the block run in a transaction.
    pub in_transaction: bool,
    pub cause: Option<Span>,
    /// The cause, when another file wrote it; `cause` is then `None`.
    pub cause_file: Option<ViewPlace>,
    /// The index of the closest block around this one; a buffer scope is
    /// never a parent.
    pub parent: Option<u32>,
    /// The tables that statements of the block lock, each with the
    /// strongest lock: `share-lock` or `exclusive-lock`.
    pub locks: Vec<(String, &'static str)>,
    /// The routines written inside the block, which are not part of it.
    pub excluded: Vec<Span>,
    pub buffer: Option<String>,
    pub table: Option<String>,
}

/// A buffer whose scope is not known.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ViewUnknownScope {
    pub buffer: String,
    pub table: String,
    pub temp_table: bool,
    pub reason: String,
}

/// The view of one file.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TransactionView {
    /// In source order; a block comes before the blocks inside it.
    pub blocks: Vec<ViewBlock>,
    pub unknown_scopes: Vec<ViewUnknownScope>,
    /// Why a line that no block covers may still run in a transaction of this
    /// file; `None` when the file shows every answer.
    pub incomplete: Option<String>,
}

/// A view that has no answer, with the reason; empty when none was asked for.
pub(crate) fn unavailable(asked: bool, why: &str) -> TransactionView {
    TransactionView {
        incomplete: asked.then(|| why.to_string()),
        ..TransactionView::default()
    }
}

pub(crate) fn not_preprocessed(asked: bool) -> TransactionView {
    unavailable(asked, "the file does not preprocess")
}

/// How a span of the expanded text is found in the shown file.
#[derive(Clone, Copy)]
pub(crate) struct Places<'a> {
    /// Its place, when the shown file's own bytes wrote it.
    pub own: &'a dyn Fn(Span) -> Option<Span>,
    /// Its place, when another file wrote it.
    pub elsewhere: &'a dyn Fn(Span) -> Option<ViewPlace>,
    /// For a shown root, the `{...}` in it that brought the span in; `None`
    /// for a shown include, whose main block belongs to the root.
    pub site: Option<&'a dyn Fn(Span) -> Option<Span>>,
}

/// What one run of the analysis reads.
pub(crate) struct Input<'a> {
    pub expanded: &'a ExpandedFile,
    pub tokens: &'a [Token],
    pub program: &'a Program,
    pub config: &'a PipelineConfig,
    pub source_context: SourceContext,
    pub index: &'a dyn WorkspaceIndex,
}

/// The hint facts of `kinds`, and the view when `places` is given, from one
/// analysis of the expanded file.
pub(crate) fn analyse(
    input: &Input<'_>,
    kinds: HintKinds,
    places: Option<Places<'_>>,
) -> (Vec<DatabaseHint>, TransactionView) {
    let Input {
        expanded,
        tokens,
        program,
        config,
        ..
    } = *input;
    assert!(
        tokens
            .last()
            .is_none_or(|t| t.end as usize <= expanded.text.len()),
        "the tokens are not the tokens of the expansion"
    );
    let include_spans = expanded.include_spans();
    // The context of the lint run, so the view and the rules read one input.
    let mut ctx = AnalysisContext::new(
        expanded.root_file(),
        &expanded.text,
        &config.schema,
        &program.pools,
    )
    .with_include_regions(&include_spans)
    .with_dropped_ranges(&program.dropped_ranges)
    .with_source_context(input.source_context)
    .with_tokens(tokens)
    .with_elided(expanded.elided_offsets())
    .with_elided_includes(expanded.elided_include_offsets())
    .with_index(input.index)
    .with_parse_recovered(!program.errors.is_empty());
    ctx.schema_loaded = config.schema_loaded;
    let shared = oxabl_lint::RunShared::default();
    let hints = oxabl_lint::hints::database_hints(program.statements, &ctx, &shared, kinds);
    let view = places.map_or_else(TransactionView::default, |places| {
        let scopes = shared.scopes(program.statements, &ctx);
        Builder::new(scopes, &ctx, tokens, places).view()
    });
    (hints, view)
}

/// Why the rules do not judge the file, when they do not.
fn not_judged(scopes: &FileScopes, ctx: &AnalysisContext) -> Option<&'static str> {
    if !ctx.elided_includes.is_empty() {
        Some("an include did not arrive")
    } else if ctx.parse_recovered {
        Some("the file has a syntax error")
    } else {
        scopes.unknown().first().map(|u| reason_text(u.reason))
    }
}

/// The kind, the reason and `in_transaction` of an entry.
type Verdict = (ViewKind, String, bool);

fn unknown(why: &str, in_transaction: bool) -> Verdict {
    (
        ViewKind::Unknown,
        format!("Not known: {why}."),
        in_transaction,
    )
}

/// An entry before its parent is known.
struct Entry {
    block: ViewBlock,
    unit: usize,
}

struct Builder<'a> {
    scopes: &'a FileScopes,
    text: &'a str,
    tokens: &'a [Token],
    places: Places<'a>,
    fragment: bool,
    schema_loaded: bool,
    unjudged: Option<&'static str>,
    /// The locks of each block, from its statements and those of its blocks.
    locks: HashMap<(usize, BlockId), BTreeMap<String, LockMode>>,
}

impl<'a> Builder<'a> {
    fn new(
        scopes: &'a FileScopes,
        ctx: &AnalysisContext<'a>,
        tokens: &'a [Token],
        places: Places<'a>,
    ) -> Self {
        let mut builder = Builder {
            scopes,
            text: ctx.source,
            tokens,
            places,
            fragment: ctx.source_context.is_include_fragment(),
            schema_loaded: ctx.schema_loaded,
            unjudged: not_judged(scopes, ctx),
            locks: HashMap::new(),
        };
        builder.collect_locks();
        builder
    }

    fn collect_locks(&mut self) {
        let writes = self.scopes.updates().iter().filter_map(|u| {
            let buffer = self.scopes.buffer(u.update.buffer?);
            // The record may be one of a base class that cannot be read.
            (!buffer.unread).then_some((u.unit, u.block, &buffer.table, LockMode::ExclusiveLock))
        });
        // A `CAN-FIND` keeps no record, so it holds no lock.
        let kept = self
            .scopes
            .reads()
            .iter()
            .filter(|r| r.kind != ReadKind::CanFind);
        let reads = kept.filter_map(|r| {
            let lock = r.lock.effective().filter(|&l| l != LockMode::NoLock)?;
            Some((r.unit, r.block, &r.table, lock))
        });
        for (unit, block, table, lock) in writes.chain(reads) {
            let Some(name) = table.qualified_name() else {
                continue;
            };
            for id in ancestors(self.scopes.unit(unit), block) {
                let held = self.locks.entry((unit.index(), id)).or_default();
                let now = held.entry(name.to_string()).or_insert(lock);
                *now = (*now).max(lock);
            }
        }
    }

    fn view(&self) -> TransactionView {
        let mut entries = Vec::new();
        let mut dropped = None;
        for (ui, unit) in self.scopes.units().iter().enumerate() {
            for block in &unit.blocks {
                let Some(found) = self.transaction(unit, block) else {
                    continue;
                };
                if let Some(entry) = self.entry(ui, unit, block.id, found) {
                    entries.push(entry);
                } else if self.places.site.is_some()
                    && (unit.kind == UnitKind::Main || self.written(unit.span))
                {
                    // Lines of a shown root run in it, though it has no entry.
                    // A shown include says more of its root by itself.
                    dropped = Some(
                        "a transaction block, or its start or end, comes from an include or a \
                         preprocessor name",
                    );
                }
            }
        }
        let unknown_scopes = self.buffer_scopes(&mut entries);
        let fragment = self
            .fragment
            .then_some("an include file runs inside the blocks of the file that includes it");
        TransactionView {
            blocks: self.nest(entries),
            unknown_scopes,
            incomplete: self.unjudged.or(fragment).or(dropped).map(str::to_string),
        }
    }

    /// Whether the transaction rules take `block` as a transaction block: the
    /// `TRANSACTION` keyword, or a documented implicit transaction of a table
    /// of the loaded schema (`known_transaction` in `oxabl_lint`).
    fn known(&self, unit: &UnitScopes, block: BlockId) -> bool {
        let b = unit.block(block);
        match b.transaction.kind {
            TxKind::Explicit => true,
            TxKind::Implicit(update) => {
                self.unjudged.is_none()
                    && !(self.fragment && unit.parent.is_none() && block == BlockId::ROUTINE)
                    && !inferred_routine(b)
                    && self.doubt_of_table(update).is_none()
            }
            TxKind::None | TxKind::Unknown(_) => false,
        }
    }

    /// Why the table of `update` is not known to be a database table.
    fn doubt_of_table(&self, update: Update) -> Option<&'static str> {
        let Some(buffer) = update.buffer.map(|b| self.scopes.buffer(b)) else {
            return Some("the buffer of the update is not known");
        };
        match buffer.table {
            Table::TempTable { .. } => Some("the update is not of a database table"),
            _ => self.doubt_of_buffer(buffer),
        }
    }

    /// Why the table of `buffer` is not known.
    fn doubt_of_buffer(&self, buffer: &Buffer) -> Option<&'static str> {
        if buffer.unread {
            Some("a base class that oxabl cannot read may define the table")
        } else if !matches!(buffer.table, Table::Unknown(_)) {
            None
        } else if self.schema_loaded {
            Some("the schema does not have the table")
        } else {
            Some("no schema is loaded, so the table is not known")
        }
    }

    /// The kind, the reason and `in_transaction` of `b`, when it is or may be
    /// a transaction block.
    fn transaction(&self, unit: &UnitScopes, b: &BlockScopes) -> Option<Verdict> {
        let outer = ancestors(unit, b.id).skip(1).find(|&p| self.known(unit, p));
        let inside = outer.is_some();
        match b.transaction.kind {
            TxKind::Explicit => {
                let kind = if inside {
                    ViewKind::Subtransaction
                } else {
                    ViewKind::Explicit
                };
                let why = "The `TRANSACTION` keyword makes this a transaction block.";
                Some((kind, self.nested(unit, outer, why.to_string()), true))
            }
            TxKind::Implicit(update) => Some(self.implicit(unit, b, update, outer)),
            TxKind::Unknown(u) => Some(unknown(reason_text(u.reason), inside)),
            TxKind::None => match self.unjudged {
                Some(why) if b.transaction_capable => Some(unknown(why, inside)),
                _ => None,
            },
        }
    }

    /// [`transaction`](Self::transaction) for a block that `update` makes a
    /// transaction block; `outer` is the known transaction block around it.
    fn implicit(
        &self,
        unit: &UnitScopes,
        b: &BlockScopes,
        update: Update,
        outer: Option<BlockId>,
    ) -> Verdict {
        let inside = outer.is_some();
        if let Some(why) = self.unjudged {
            return unknown(why, inside);
        }
        if self.fragment && unit.parent.is_none() && b.id == BlockId::ROUTINE {
            return unknown("the file that includes this one decides its block", false);
        }
        if inferred_routine(b) {
            let why = "the transaction rules do not judge the block of a function, method, \
                       property or trigger";
            return unknown(why, inside);
        }
        if let Some(why) = self.doubt_of_table(update) {
            return unknown(why, inside);
        }
        if matches!(b.kind, BlockKind::Routine(UnitKind::DbTrigger)) {
            let why = "a trigger procedure runs in the transaction of the write that fires it";
            return unknown(why, true);
        }
        let because = self.update_phrase(update);
        if inside {
            let why = format!("This is a transaction block because {because}.");
            return (
                ViewKind::Subtransaction,
                self.nested(unit, outer, why),
                true,
            );
        }
        let open = ancestors(unit, b.id).skip(1).any(|p| {
            let kind = unit.block(p).transaction.kind;
            kind.is_transaction() || matches!(kind, TxKind::Unknown(_))
        });
        if open {
            let why = "an enclosing block may have started the transaction of this block";
            return unknown(why, true);
        }
        if matches!(b.kind, BlockKind::Routine(UnitKind::Main)) {
            let why = format!(
                "The whole procedure is a transaction block (TX002) because, in the main block, \
                 {because}. The transaction starts with the procedure unless a caller has one active, and \
                 lasts until the procedure returns."
            );
            (ViewKind::ProcedureWide, why, true)
        } else {
            let why = format!(
                "This is a transaction block (TX001) because {because}. A transaction starts here \
                 unless one is already active."
            );
            (ViewKind::Implicit, why, true)
        }
    }

    /// `why`, saying which transaction the block is inside.
    fn nested(&self, unit: &UnitScopes, outer: Option<BlockId>, why: String) -> String {
        match outer {
            Some(outer) => format!(
                "{why} It is inside the transaction of `{}`, so it is a subtransaction.",
                self.label(unit, outer)
            ),
            None => why,
        }
    }

    /// Why `update` makes its block a transaction, as TX001 words it.
    fn update_phrase(&self, update: Update) -> String {
        let table = update.buffer.map_or("a database table".into(), |b| {
            table_name(&self.scopes.buffer(b).table)
        });
        match update.kind {
            UpdateKind::Create => format!("it creates a record of `{table}`"),
            UpdateKind::Delete => format!("it deletes a record of `{table}`"),
            UpdateKind::Assign => {
                let field = self.quote(update.at);
                format!("it assigns `{field}`, a field of `{table}`")
            }
            UpdateKind::BufferCopy => format!("it copies into a record of `{table}`"),
            UpdateKind::Input => format!("it reads user input into `{}`", self.quote(update.at)),
            UpdateKind::ExclusiveRead => format!("it reads `{table}` with `EXCLUSIVE-LOCK`"),
        }
    }

    /// The entry of a block, when its start and its end are in the shown file.
    fn entry(
        &self,
        ui: usize,
        unit: &UnitScopes,
        id: BlockId,
        (kind, reason, in_transaction): Verdict,
    ) -> Option<Entry> {
        let block = unit.block(id);
        let (Span { start, end }, head) = self.placed(unit, block)?;
        if start >= end {
            return None;
        }
        let update = match block.transaction.kind {
            TxKind::Implicit(update) if !kind.is_scope() => Some(update.at),
            _ => None,
        };
        let cause = update.and_then(self.places.own);
        let cause_file = update
            .filter(|_| cause.is_none())
            .and_then(self.places.elsewhere);
        let locks = if kind.is_scope() || !in_transaction {
            Vec::new()
        } else {
            self.locks
                .get(&(ui, id))
                .map(|held| held.iter().map(|(t, l)| (t.clone(), l.as_str())).collect())
                .unwrap_or_default()
        };
        let excluded = self
            .routines_of(unit)
            .filter(|u| block.span.start <= u.span.start && u.span.end <= block.span.end)
            .filter_map(|u| self.routine_range(u))
            .collect();
        Some(Entry {
            unit: ui,
            block: ViewBlock {
                kind,
                span: Span { start, end },
                head,
                label: self.label(unit, id),
                reason,
                in_transaction,
                cause,
                cause_file,
                parent: None,
                locks,
                excluded,
                buffer: None,
                table: None,
            },
        })
    }

    /// The range and the header of `block` in the shown file, when its start
    /// and its end are in it. The main block of a shown root is the whole
    /// file, so an include may write its first or its last text.
    fn placed(&self, unit: &UnitScopes, block: &BlockScopes) -> Option<(Span, Span)> {
        let span = self.trim(block.span);
        let main = matches!(block.kind, BlockKind::Routine(UnitKind::Main));
        if main && self.places.site.is_some() {
            let range = self.extent(span)?;
            let routine = |t: &Token| {
                self.routines_of(unit)
                    .any(|u| u.span.start <= t.start && t.end <= u.span.end)
            };
            let head = self
                .code(span)
                .filter(|t| !routine(t))
                .find_map(|t| self.shown(t))
                .unwrap_or(range);
            return Some((range, head));
        }
        let (start, end) = (self.start_of(span)?, self.end_of(span)?);
        // A preprocessor name can write the end of a header, as in `DO {&TX}:`.
        let head_end = self
            .code(self.head(block, span))
            .rev()
            .find_map(|t| {
                self.end_of(Span {
                    start: t.start,
                    end: t.end,
                })
            })
            .filter(|&e| e > start && e <= end)?;
        let head = Span {
            start,
            end: head_end,
        };
        Some((Span { start, end }, head))
    }

    /// The routines written in `unit`.
    fn routines_of<'s>(&'s self, unit: &UnitScopes) -> impl Iterator<Item = &'a UnitScopes> + 's {
        let id = unit.unit;
        self.scopes
            .units()
            .iter()
            .filter(move |u| u.parent == Some(id))
    }

    /// The lines of the routine `u` in the shown file. In a shown root, an
    /// include can write the header or the end of a routine whose other text
    /// the root wrote; a routine that an include holds has no lines there.
    fn routine_range(&self, u: &UnitScopes) -> Option<Span> {
        let span = self.trim(u.span);
        if self.places.site.is_some() && self.written(span) {
            return self.extent(span);
        }
        Some(Span {
            start: self.start_of(span)?,
            end: self.end_of(span)?,
        })
    }

    /// Whether the shown file's own bytes wrote a token of `span`.
    fn written(&self, span: Span) -> bool {
        self.code(span).any(|t| {
            let span = Span {
                start: t.start,
                end: t.end,
            };
            (self.places.own)(span).is_some()
        })
    }

    /// The tokens of `span` that are not comments.
    fn code(&self, span: Span) -> impl DoubleEndedIterator<Item = &'a Token> + use<'a> {
        let first = self.tokens.partition_point(|t| t.start < span.start);
        let last = self.tokens.partition_point(|t| t.end <= span.end);
        self.tokens[first..last.max(first)]
            .iter()
            .filter(|t| !matches!(t.kind, Kind::Comment | Kind::Eof))
    }

    /// Where `token` is in the shown file: its own bytes, or the `{...}` that
    /// brought it into a shown root.
    fn shown(&self, token: &Token) -> Option<Span> {
        let span = Span {
            start: token.start,
            end: token.end,
        };
        (self.places.own)(span).or_else(|| self.places.site.and_then(|site| site(span)))
    }

    /// From the first to the last place of a token of `span`.
    fn extent(&self, span: Span) -> Option<Span> {
        let mut shown = self.code(span).filter_map(|t| self.shown(t));
        let first = shown.next()?;
        let last = shown.next_back().unwrap_or(first);
        Some(Span {
            start: first.start,
            end: last.end,
        })
    }

    /// Add the entry of each known scope, and name the other buffers.
    fn buffer_scopes(&self, entries: &mut Vec<Entry>) -> Vec<ViewUnknownScope> {
        let class = self.scopes.units().iter().any(|u| {
            matches!(
                u.kind,
                UnitKind::Method
                    | UnitKind::Constructor
                    | UnitKind::Destructor
                    | UnitKind::PropertyGet
                    | UnitKind::PropertySet
            )
        });
        self.scopes
            .buffers()
            .iter()
            .filter(|b| !b.is_external() && !(b.seen.is_empty() && b.unknown.is_empty()))
            .filter_map(|buffer| {
                let why = self.scopes_of(buffer, class, entries)?;
                Some(ViewUnknownScope {
                    buffer: buffer.label().into_owned(),
                    table: table_name(&buffer.table).into_owned(),
                    temp_table: buffer.table.is_temp_table(),
                    reason: format!("Not known: {why}."),
                })
            })
            .collect()
    }

    /// Add the entry of each known scope of `buffer`. Returns why a scope of
    /// it is not known.
    fn scopes_of(
        &self,
        buffer: &Buffer,
        class: bool,
        entries: &mut Vec<Entry>,
    ) -> Option<&'static str> {
        let doubt = self
            .unjudged
            .or_else(|| buffer.unknown.first().map(|u| reason_text(u.reason)))
            .or_else(|| self.doubt_of_buffer(buffer));
        if doubt.is_some() {
            return doubt;
        }
        let kind = if buffer.table.is_temp_table() {
            ViewKind::TempTableBufferScope
        } else {
            ViewKind::BufferScope
        };
        let mut doubt = None;
        for scope in &buffer.seen {
            if class && scope.kind != ScopeKind::Strong {
                doubt = Some("the scope rules of a class are not documented");
                break;
            }
            let why = match scope.kind {
                ScopeKind::Strong => "`DO FOR` or `REPEAT FOR` scopes the buffer to this block.",
                ScopeKind::Weak => "The `FOR` record phrase scopes the buffer to this block.",
                ScopeKind::Free => "The references to the buffer scope it to this block.",
                ScopeKind::Raised => {
                    "References in another routine, or around a narrower scope, raise the scope \
                     to this block."
                }
            };
            let unit = self.scopes.unit(scope.unit);
            let found = (kind, why.to_string(), false);
            if let Some(mut entry) = self.entry(scope.unit.index(), unit, scope.block, found) {
                entry.block.buffer = Some(buffer.label().into_owned());
                entry.block.table = Some(table_name(&buffer.table).into_owned());
                entries.push(entry);
            }
        }
        doubt
    }

    /// The entries in source order, each with the closest block around it: a
    /// buffer scope of a transaction block has that block as its parent.
    fn nest(&self, mut entries: Vec<Entry>) -> Vec<ViewBlock> {
        entries.sort_by_key(|e| {
            (
                e.block.span.start,
                std::cmp::Reverse(e.block.span.end),
                e.block.kind.is_scope(),
                e.unit,
            )
        });
        let contains = |outer: &ViewBlock, inner: &ViewBlock| {
            !outer.kind.is_scope()
                && outer.span.start <= inner.span.start
                && inner.span.end <= outer.span.end
                && !outer
                    .excluded
                    .iter()
                    .any(|x| x.start <= inner.span.start && inner.span.end <= x.end)
        };
        let mut blocks: Vec<ViewBlock> = Vec::with_capacity(entries.len());
        let mut open: Vec<usize> = Vec::new();
        for entry in entries {
            let mut block = entry.block;
            while open
                .last()
                .is_some_and(|&i| blocks[i].span.end <= block.span.start)
            {
                open.pop();
            }
            let parent = open.iter().rev().find(|&&i| contains(&blocks[i], &block));
            block.parent = parent.and_then(|&i| u32::try_from(i).ok());
            open.push(blocks.len());
            blocks.push(block);
        }
        blocks
    }

    /// The header of the block: its text before the colon (or the period,
    /// which ABL also accepts), or the first token of the main block.
    fn head(&self, block: &BlockScopes, span: Span) -> Span {
        let first = self.tokens.partition_point(|t| t.start < span.start);
        let inside = self.tokens[first..]
            .iter()
            .take_while(|t| t.end <= span.end);
        let end = if matches!(block.kind, BlockKind::Routine(UnitKind::Main)) {
            inside.take(1).map(|t| t.end).next()
        } else {
            let mut before = None;
            let mut end = None;
            for token in inside {
                let closes = matches!(token.kind, Kind::Colon | Kind::Period)
                    && self.text[token.end as usize..]
                        .chars()
                        .next()
                        .is_none_or(char::is_whitespace);
                if closes {
                    end = before;
                    break;
                }
                before = Some(token.end);
            }
            end
        };
        Span {
            start: span.start,
            end: end.unwrap_or(span.end),
        }
    }

    fn label(&self, unit: &UnitScopes, id: BlockId) -> String {
        let block = unit.block(id);
        match (block.kind, &unit.name) {
            (BlockKind::Routine(UnitKind::Procedure), Some(name)) => format!("procedure {name}"),
            (BlockKind::Routine(UnitKind::Function), Some(name)) => format!("function {name}"),
            (BlockKind::Routine(_), Some(name)) => name.clone(),
            (BlockKind::Routine(UnitKind::Main), None) => "main block".to_string(),
            (BlockKind::Routine(_), None) => "trigger block".to_string(),
            _ => self.quote(self.head(block, self.trim(block.span))),
        }
    }

    /// `span` from its first to its last token that is not a comment: the main
    /// block's span holds the file's leading comments and trailing lines.
    fn trim(&self, span: Span) -> Span {
        let mut inside = self.code(span);
        let Some(a) = inside.next() else {
            return span;
        };
        Span {
            start: a.start,
            end: inside.next_back().map_or(a.end, |b| b.end),
        }
    }

    fn start_of(&self, span: Span) -> Option<u32> {
        let first = Span {
            start: span.start,
            end: span.start.saturating_add(1).min(span.end),
        };
        (self.places.own)(first).map(|s| s.start)
    }

    fn end_of(&self, span: Span) -> Option<u32> {
        let last = Span {
            start: span.end.saturating_sub(1).max(span.start),
            end: span.end,
        };
        (self.places.own)(last).map(|s| s.end)
    }

    /// The text of `span` on one line, shortened.
    fn quote(&self, span: Span) -> String {
        let raw = self
            .text
            .get(span.start as usize..span.end as usize)
            .unwrap_or("");
        let line = raw.split_whitespace().collect::<Vec<_>>().join(" ");
        if line.chars().count() > 60 {
            let mut short: String = line.chars().take(57).collect();
            short.push_str("...");
            short
        } else {
            line
        }
    }
}

/// `block` and the blocks around it in its unit, innermost first.
fn ancestors(unit: &UnitScopes, block: BlockId) -> impl Iterator<Item = BlockId> + '_ {
    std::iter::successors(Some(block), |&b| unit.block(b).parent)
}

/// The implicit block of a function, method, property accessor or `ON ... DO`
/// trigger, whose transaction the rules infer and do not judge.
/// The name of `table`, with its database in a schema of two or more.
fn table_name(table: &Table) -> Cow<'_, str> {
    table
        .qualified_name()
        .unwrap_or_else(|| Cow::Borrowed(table.name()))
}

fn inferred_routine(block: &BlockScopes) -> bool {
    matches!(
        block.kind,
        BlockKind::Routine(kind)
            if !matches!(kind, UnitKind::Main | UnitKind::Procedure | UnitKind::DbTrigger)
    )
}

fn reason_text(reason: UnknownReason) -> &'static str {
    match reason {
        UnknownReason::Conflict => "two scopes of a buffer conflict",
        UnknownReason::AmbiguousField => "a field name matches two buffers",
        UnknownReason::UnexpandedInclude => "an include did not expand",
        UnknownReason::SkippedStatement => {
            "a statement that oxabl does not read names a database buffer"
        }
        UnknownReason::DynamicBuffer => "a dynamic buffer method may update a record",
        UnknownReason::NoSchema => "no schema is loaded",
        UnknownReason::UnknownTable => "the schema does not have a table that the block names",
        UnknownReason::UnplacedTable => "a name may be a table that the file does not show",
        UnknownReason::QueryLock => "the lock of a query is not known",
        UnknownReason::Callee => "a call may change the record",
        UnknownReason::UnitOrder => "another routine writes the record",
        UnknownReason::RecoveredParse => "the file has a syntax error",
        UnknownReason::TooComplex => "the file is too large to analyse",
    }
}
