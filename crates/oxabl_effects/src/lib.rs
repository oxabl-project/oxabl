//! Database effects in Progress ABL.
//!
//! [`analyze_file`] lists, for every unit of a file (the main block, internal
//! procedures, functions, methods, triggers), what it does to the database:
//! each record read with its lock (from `oxabl_scope`), each create, update
//! and delete, the access shape of each (once, or per row of the record loops
//! and counted loops around it), and for each search the index the compiler is expected to use
//! with the reason, `WHOLE-INDEX` when no criterion brackets it, or Unknown
//! with a reason. It also places the file's calls (`oxabl_index::calls`) in
//! their units and shapes.
//!
//! [`summary::summarize`] combines the direct effects of many units over the
//! call graph into transitive summaries, with a fixed point over cycles.
//! [`xref`] parses the compiler's `COMPILE ... XREF` output and compares its
//! `SEARCH` rows with the model's index choices: the oracle for the index
//! rules. [`xref_xml`] reads the files that `XREF-XML` says the compiler
//! opened.
//!
//! The ABL rules this follows, with confidence marks, are in
//! `docs/design/strict-analysis-open-questions.md`, section 8.
//!
//! # Unknown
//!
//! Nothing is guessed. A search whose index the model cannot tell is
//! [`Access::Unknown`] with a reason; a unit whose effects the file does not
//! show in full (a dynamic query, an unexpanded include, a statement the
//! parser skips) lists the reasons in [`UnitEffects::unknown`]; a call whose
//! target is not known is a [`CallTarget::Unknown`](oxabl_index::calls::CallTarget).

mod dump;
mod dump_fields;
mod fields;
mod join;
mod loop_key;
mod model;
mod phrase;
mod select;
pub mod summary;
pub mod xref;
pub mod xref_xml;

pub use fields::MAX_FIELD_USES;
pub use model::{
    Access, Effect, EffectUnknown, FieldAccess, FieldList, FieldSet, FieldUse, FindForm,
    IndexChoice, IndexPart, IndexReason, IndexUnknown, Join, JoinKind, JoinOp, LoopKey, Negation,
    NegationKind, Op, RecordUse, RecordUseKind, RowidKey, Shape, SortKey, TableNameUse, TieBreak,
    UnansweredUse, UnitCall, UnitEffects, UseIndexFault,
};

use oxabl_ast::{
    AstPools, ParameterType, Span, Statement, StatementKind, StmtId, StmtList, TempTableDef,
};
use oxabl_flow::{BlockId, BlockKind, FileFlow, UnitId};
use oxabl_index::calls::FileCalls;
use oxabl_lexer::{Kind, Token};
use oxabl_schema::{EffectiveTable, Schema, TableId, of_join_fields};
use oxabl_scope::{FileScopes, ReadKind, Table, UnknownReason, UpdateKind};
use rustc_hash::{FxHashMap, FxHashSet};
use std::rc::Rc;
use std::sync::Arc;

use loop_key::LoopKeys;
use phrase::Reader;
use select::{Context, Idx, Search, TableInfo};

/// Options for [`analyze_file`].
#[derive(Debug, Clone, Copy, Default)]
pub struct EffectOptions<'a> {
    /// Offsets in the source where the preprocessor replaced a reference with
    /// no text, sorted. One inside a record phrase makes its index Unknown.
    pub elided: &'a [u32],
    /// The file is an include file read on its own. The file that includes it
    /// may declare names it does not show, so a bare word that is also a
    /// field of the phrase's table is not known to be that field.
    pub fragment: bool,
    /// How much to keep. [`Detail::Fields`] is the default: every consumer
    /// that reads the fields of a statement gets them with no option set.
    pub detail: Detail,
}

/// How much of the field facts [`analyze_file`] computes and keeps.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum Detail {
    /// Everything: the field uses, the record uses, the table names, the
    /// fields and joins of each effect, and the [`EffectUnknown::DynamicField`]
    /// reason.
    #[default]
    Fields,
    /// The table level only: effects, access shapes, calls and unknown
    /// reasons, as the rules over tables and the call summaries read them.
    /// The field facts are empty and [`FileEffects::field_uses`] and its
    /// siblings panic, so a consumer that needs them never reads an empty
    /// answer as "no field is used". A run with nothing that reads fields
    /// pays for none of them.
    Tables,
}

/// The effects of one file.
#[derive(Debug, Clone, Default)]
pub struct FileEffects {
    units: Vec<UnitEffects>,
    effects: Vec<Effect>,
    field_uses: Vec<FieldUse>,
    record_uses: Vec<RecordUse>,
    table_name_uses: Vec<TableNameUse>,
    unanswered_uses: Vec<UnansweredUse>,
    tables_only: bool,
    effects_dropped: bool,
}

impl FileEffects {
    /// Every unit, in source pre-order; the main block is first.
    pub fn units(&self) -> &[UnitEffects] {
        &self.units
    }

    /// One unit.
    pub fn unit(&self, id: UnitId) -> &UnitEffects {
        &self.units[id.index()]
    }

    /// Every effect, in source order.
    ///
    /// # Panics
    ///
    /// After [`drop_effects`](Self::drop_effects).
    pub fn effects(&self) -> &[Effect] {
        self.need_effects();
        &self.effects
    }

    /// Free the effects and the field facts and keep what the call summaries
    /// read: the units with their calls and unknown reasons. For a holder that
    /// keeps the file for a whole run and asks nothing of its effects.
    /// [`effects`](Self::effects), [`unit_effects`](Self::unit_effects) and the
    /// field facts then panic, so a missing effect is never read as "none".
    pub fn drop_effects(&mut self) {
        self.effects = Vec::new();
        self.field_uses = Vec::new();
        self.record_uses = Vec::new();
        self.table_name_uses = Vec::new();
        self.unanswered_uses = Vec::new();
        for u in &mut self.units {
            u.effects = Vec::new();
        }
        self.tables_only = true;
        self.effects_dropped = true;
    }

    fn need_effects(&self) {
        assert!(
            !self.effects_dropped,
            "the effects were freed with drop_effects"
        );
    }

    /// The effects of one unit, in source order.
    ///
    /// # Panics
    ///
    /// After [`drop_effects`](Self::drop_effects).
    pub fn unit_effects(&self, id: UnitId) -> impl Iterator<Item = &Effect> {
        self.need_effects();
        self.units[id.index()]
            .effects
            .iter()
            .map(|&i| &self.effects[i as usize])
    }

    /// Whether this analysis kept the table level only ([`Detail::Tables`]).
    /// Then [`Effect::fields`] and [`Effect::joins`] are empty, and the three
    /// lists of field facts are not available.
    pub fn tables_only(&self) -> bool {
        self.tables_only
    }

    fn need_fields(&self) {
        assert!(
            !self.tables_only,
            "the effects were analysed with Detail::Tables: ask for Detail::Fields to read field facts"
        );
    }

    /// Every reference to a field of a table the file knows, in source order.
    ///
    /// # Panics
    ///
    /// When the file was analysed with [`Detail::Tables`].
    pub fn field_uses(&self) -> &[FieldUse] {
        self.need_fields();
        &self.field_uses
    }

    /// Every statement that names a whole record or a list of its fields, in
    /// source order.
    ///
    /// # Panics
    ///
    /// When the file was analysed with [`Detail::Tables`].
    pub fn record_uses(&self) -> &[RecordUse] {
        self.need_fields();
        &self.record_uses
    }

    /// Every table name written in a read or a `DEFINE BUFFER`, in source
    /// order.
    ///
    /// # Panics
    ///
    /// When the file was analysed with [`Detail::Tables`].
    pub fn table_name_uses(&self) -> &[TableNameUse] {
        self.need_fields();
        &self.table_name_uses
    }

    /// The uses of tables that no one name answers, in source order. Empty in
    /// a schema of one database.
    pub fn unanswered_uses(&self) -> &[UnansweredUse] {
        &self.unanswered_uses
    }

    /// A stable text rendering of the field uses, the record uses, the table
    /// names and the fields and joins of each effect: a second snapshot text
    /// beside [`dump`](Self::dump).
    pub fn dump_fields(&self, source: &str) -> String {
        dump_fields::dump_fields(self, source)
    }

    /// A stable text rendering, for snapshot tests and debugging. `source` is
    /// the text that was analysed; sites show as `@line`.
    pub fn dump(&self, source: &str) -> String {
        dump::dump(self, source)
    }
}

/// Analyse a file. `tokens` are the tokens `program` was parsed from, `flow`
/// its flow graphs and `scopes` its scope analysis over them (see
/// `oxabl_scope::analyze_flow`), `calls` its calls; `schema` is `None` when
/// no schema is loaded.
#[allow(clippy::too_many_arguments)]
pub fn analyze_file(
    program: StmtList,
    pools: &AstPools,
    source: &str,
    tokens: &[Token],
    flow: &FileFlow,
    scopes: &FileScopes,
    calls: &FileCalls,
    schema: Option<&Schema>,
    options: &EffectOptions<'_>,
) -> FileEffects {
    let toks = phrase::significant(tokens);
    let reader = Reader {
        source,
        toks: &toks,
    };
    let mut decls = Decls::collect(program, pools, &reader, scopes, schema);
    decls.fragment = options.fragment;
    let loops = Loops::find(flow, scopes, &reader);
    let mut tables: TableCache = FxHashMap::default();
    let with_fields = options.detail == Detail::Fields;
    let join_env = with_fields.then(|| join::JoinEnv::new(scopes));
    let collected = if with_fields {
        fields::collect(
            &fields::Inputs {
                program,
                pools,
                flow,
                scopes,
                reader: &reader,
                schema,
                decls: &decls,
            },
            &mut tables,
        )
    } else {
        fields::Collected::default()
    };

    let mut units: Vec<UnitEffects> = flow
        .units()
        .iter()
        .map(|cfg| {
            let u = cfg.unit();
            UnitEffects {
                unit: cfg.id(),
                kind: u.kind,
                name: u.name.clone(),
                span: u.span,
                parent: u.parent,
                effects: Vec::new(),
                calls: Vec::new(),
                unknown: Vec::new(),
            }
        })
        .collect();
    let mut effects: Vec<Effect> = Vec::new();

    // Reads: one effect per read, with the index of each search.
    // Per statement: the phrases seen so far, and how many were EACH.
    let mut stmt_phrases: FxHashMap<oxabl_ast::NodeId, (u8, u8)> = FxHashMap::default();
    // Reads of a table the loaded schema does not have: the table is not
    // known, so the unit's effects are not established, as for a write.
    let mut unknown_reads: Vec<(UnitId, Span, EffectUnknown)> = Vec::new();
    let dynamic = dynamic_access(&reader);
    let mut keys =
        LoopKeys::new(flow, scopes, &reader, calls, &decls.variables).with_dynamic(&dynamic);
    for read in scopes.reads() {
        if schema.is_some() && matches!(read.table, Table::Unknown(_)) {
            let reason = if read.unplaced {
                EffectUnknown::UnplacedTable
            } else {
                EffectUnknown::UnknownTable
            };
            unknown_reads.push((read.unit, read.at, reason));
        }
        let name_tok = reader.at(read.at.start);
        let statement = statement_span(flow, read.unit, read.stmt);
        let limit = statement.map_or(u32::MAX, |s| s.end);
        let phrase = name_tok.map(|i| reader.phrase(i, limit, read.kind == ReadKind::Find));
        let joined = matches!(
            read.kind,
            ReadKind::For | ReadKind::Preselect | ReadKind::OpenQuery
        );
        let (seen, earlier_each) = if joined {
            let slot = stmt_phrases.entry(read.stmt).or_insert((0, 0));
            let before = *slot;
            slot.0 += 1;
            if phrase.as_ref().is_some_and(|p| p.each) {
                slot.1 += 1;
            }
            before
        } else {
            (0, 0)
        };
        let first_phrase = seen == 0;
        let driver = is_driver(&reader, read, name_tok);
        let mut depth = match read.kind {
            ReadKind::For | ReadKind::Preselect => {
                loops.depth_outside(flow, read.unit, read.block) + earlier_each
            }
            ReadKind::OpenQuery => loops.depth(flow, read.unit, read.block) + earlier_each,
            _ => loops.depth(flow, read.unit, read.block),
        };
        let mut per_row_of = match read.kind {
            _ if earlier_each > 0 && read.kind != ReadKind::OpenQuery => Some(read.block),
            ReadKind::For | ReadKind::Preselect => {
                loops.innermost_outside(flow, read.unit, read.block)
            }
            _ => loops.innermost(flow, read.unit, read.block),
        };
        if driver && per_row_of.is_some_and(|b| loops.query_loops.contains(&(read.unit, b))) {
            depth = depth.saturating_sub(1);
            per_row_of = per_row_of.and_then(|b| {
                flow.unit(read.unit)
                    .block(b)
                    .parent
                    .and_then(|p| loops.innermost(flow, read.unit, p))
            });
        }
        let searches =
            !matches!(read.kind, ReadKind::Get) && !is_find_current(&reader, read, name_tok);
        let hidden = matches!(read.lock, oxabl_scope::Lock::Unknown(_))
            || phrase
                .as_ref()
                .is_some_and(|p| elided_in(options.elided, read.at.start, p.end));
        let access = searches.then(|| match &phrase {
            _ if read.unread => Access::Unknown(IndexUnknown::UnplacedTable),
            None => Access::Unknown(IndexUnknown::Unreadable),
            Some(p) => {
                if hidden {
                    return Access::Unknown(IndexUnknown::Unexpanded);
                }
                let by = if first_phrase
                    && read.kind != ReadKind::Find
                    && read.kind != ReadKind::CanFind
                {
                    name_tok.map_or_else(Vec::new, |i| reader.by_fields(i, limit))
                } else {
                    Vec::new()
                };
                access_of(read, p, by, &reader, scopes, schema, &decls, &mut tables)
            }
        });
        let use_index_fault = phrase
            .as_ref()
            .filter(|p| searches && p.use_index.is_some() && !hidden)
            .and_then(|p| {
                let info = table_info(&read.table, schema, &decls, &mut tables).ok()?;
                select::use_index_fault(&info, p)
            });
        // A counted loop repeats this search only when the search uses its
        // counter; a retry loop asks for the same record again.
        while let Some(b) = per_row_of
            && let Some(counter) = loops.counter(read.unit, b)
            && !phrase.as_ref().is_some_and(|p| reader.names(p, counter))
        {
            per_row_of = loops.innermost_outside(flow, read.unit, b);
        }
        let per_row_of = per_row_of.filter(|_| depth > 0);
        let shape = Shape::from_depth(depth);
        let find = find_form(&reader, read, name_tok);
        let loop_key = match (read.kind, per_row_of, &phrase) {
            (ReadKind::Find | ReadKind::CanFind, Some(lp), Some(p))
                if !hidden && matches!(read.table, Table::Database { .. }) =>
            {
                let info = table_info(&read.table, schema, &decls, &mut tables).ok();
                keys.of(&loop_key::Search {
                    read,
                    phrase: p,
                    find,
                    lp,
                    counter: loops.counter(read.unit, lp),
                    table: info.as_deref(),
                })
            }
            _ => None,
        };
        let (fields, joins) = match phrase
            .as_ref()
            .filter(|_| with_fields && searches && !hidden)
            .zip(join_env.as_ref())
        {
            Some((p, join_env)) => {
                let by_end = (first_phrase && read.kind != ReadKind::Find && name_tok.is_some())
                    .then(|| reader.header_end(name_tok.unwrap_or(0), limit));
                let span = fields::ReadSpan {
                    buffer: read.buffer,
                    from: read.at.start,
                    phrase_end: p.end,
                    by_end,
                };
                let mut set = collected.read_set(&reader, &span);
                // A `CAN-FIND` reads a buffer of its own, which no field
                // reference of the file belongs to: read its criteria.
                if let (None, Some(criteria), Ok(info)) = (
                    read.buffer,
                    p.criteria.clone(),
                    table_info(&read.table, schema, &decls, &mut tables),
                ) {
                    let ctx = phrase_context(read, &info, &reader, &decls);
                    set.read = fields::own_fields(&ctx, &info, criteria);
                }
                let site = join::ReadJoins {
                    read,
                    phrase: p,
                    reader: &reader,
                    env: Env {
                        scopes,
                        schema,
                        decls: &decls,
                    },
                    joins: join_env,
                };
                let joins = join::read_joins(&site, &mut tables);
                for j in joins.iter().filter(|j| j.kind == JoinKind::Of) {
                    if !set.read.contains(&j.field) {
                        set.read.push(j.field.clone());
                    }
                }
                (set, joins)
            }
            None => (FieldSet::default(), Vec::new()),
        };
        units[read.unit.index()].effects.push(effects.len() as u32);
        effects.push(Effect {
            unit: read.unit,
            block: read.block,
            at: read.at,
            statement: statement.unwrap_or(read.at),
            stmt: Some(read.stmt),
            table: read.table.clone(),
            op: Op::Read,
            read: Some(read.kind),
            lock: Some(read.lock),
            shape,
            per_row_of,
            counted_loop: per_row_of.is_some_and(|b| loops.counter(read.unit, b).is_some()),
            loop_key,
            access,
            find,
            use_index: phrase.as_ref().and_then(|p| p.use_index.clone()),
            use_index_fault,
            buffer: read.buffer,
            fields,
            joins,
        });
    }

    // Writes.
    let write_stmts: FxHashMap<u32, oxabl_ast::NodeId> = scopes
        .references()
        .iter()
        .filter_map(|r| Some((r.at.start, r.stmt?)))
        .collect();
    for u in scopes.updates() {
        let op = match u.update.kind {
            UpdateKind::Create => Op::Create,
            UpdateKind::Delete => Op::Delete,
            UpdateKind::Assign | UpdateKind::BufferCopy | UpdateKind::Input => Op::Update,
            UpdateKind::ExclusiveRead => continue,
        };
        let Some(b) = u.update.buffer else {
            continue;
        };
        let depth = loops.depth(flow, u.unit, u.block);
        let per_row_of = loops.innermost(flow, u.unit, u.block).filter(|_| depth > 0);
        units[u.unit.index()].effects.push(effects.len() as u32);
        effects.push(Effect {
            unit: u.unit,
            block: u.block,
            at: u.update.at,
            statement: u.update.at,
            stmt: write_stmts.get(&u.update.at.start).copied(),
            table: scopes.buffer(b).table.clone(),
            op,
            read: None,
            lock: None,
            shape: Shape::from_depth(depth),
            per_row_of,
            counted_loop: per_row_of.is_some_and(|b| loops.counter(u.unit, b).is_some()),
            loop_key: None,
            access: None,
            find: None,
            use_index: None,
            use_index_fault: None,
            buffer: Some(b),
            fields: if with_fields {
                collected.write_set(scopes, u.update.kind, u.update.at)
            } else {
                FieldSet::default()
            },
            joins: Vec::new(),
        });
    }
    for u in &mut units {
        u.effects.sort_by_key(|&i| effects[i as usize].at.start);
    }

    // Why a unit's effects may be incomplete.
    let mut unknown = |unit: UnitId, reason: EffectUnknown, at: Span| {
        let list = &mut units[unit.index()].unknown;
        match list.iter_mut().find(|(r, _)| *r == reason) {
            Some(slot) if at.start < slot.1.start => slot.1 = at,
            Some(_) => {}
            None => list.push((reason, at)),
        }
    };
    for (unit, at, reason) in unknown_reads {
        unknown(unit, reason, at);
    }
    if calls.truncated {
        for cfg in flow.units() {
            unknown(cfg.id(), EffectUnknown::TooComplex, cfg.unit().span);
        }
    }
    for w in scopes.write_unknowns() {
        if let Some(r) = effect_unknown(w.unknown.reason) {
            unknown(w.unit, r, w.unknown.at);
        }
    }
    for (at, unit) in dynamic
        .into_iter()
        .filter_map(|at| locate(flow, at.start).map(|(u, _)| (at, u)))
    {
        unknown(unit, EffectUnknown::Dynamic, at);
    }
    if with_fields {
        for at in dynamic_field_access(&reader) {
            if let Some((unit, _)) = locate(flow, at.start) {
                unknown(unit, EffectUnknown::DynamicField, at);
            }
        }
    }
    for &at in &collected.unread {
        if let Some((unit, _)) = locate(flow, at.start) {
            unknown(unit, EffectUnknown::SkippedStatement, at);
        }
    }
    if let Some(at) = collected.dropped {
        for cfg in flow.units() {
            unknown(cfg.id(), EffectUnknown::TooComplex, at);
        }
    }
    for f in scopes.unknown() {
        if let Some(r) = effect_unknown(f.reason) {
            for cfg in flow.units() {
                unknown(cfg.id(), r, f.at);
            }
        }
    }
    for u in &mut units {
        u.unknown.sort_by_key(|(r, at)| (*r, at.start));
    }

    // Calls.
    for site in &calls.sites {
        let Some((unit, block)) = locate(flow, site.at.start) else {
            continue;
        };
        let depth = loops.depth(flow, unit, block);
        units[unit.index()].calls.push(UnitCall {
            at: site.at,
            block,
            kind: site.kind,
            target: site.target.clone(),
            shape: Shape::from_depth(depth),
        });
    }

    let mut file = effects_sorted(units, effects, collected, !with_fields);
    file.unanswered_uses = unanswered_uses(scopes, schema);
    file
}

/// Renumber effects into source order.
fn effects_sorted(
    mut units: Vec<UnitEffects>,
    effects: Vec<Effect>,
    collected: fields::Collected,
    tables_only: bool,
) -> FileEffects {
    let mut order: Vec<u32> = (0..effects.len() as u32).collect();
    order.sort_by_key(|&i| (effects[i as usize].at.start, i));
    let mut new_of = vec![0u32; effects.len()];
    for (new, &old) in order.iter().enumerate() {
        new_of[old as usize] = new as u32;
    }
    for u in &mut units {
        for e in &mut u.effects {
            *e = new_of[*e as usize];
        }
        u.effects.sort_unstable();
    }
    let mut slots: Vec<Option<Effect>> = effects.into_iter().map(Some).collect();
    let effects = order
        .iter()
        .map(|&i| slots[i as usize].take().expect("each effect once"))
        .collect();
    FileEffects {
        units,
        effects,
        field_uses: collected.field_uses,
        record_uses: collected.record_uses,
        table_name_uses: collected.table_name_uses,
        unanswered_uses: Vec::new(),
        tables_only,
        effects_dropped: false,
    }
}

/// The uses that no row of the effects may show: a field of an unknown table
/// gives none, and neither does a buffer that no statement uses.
fn unanswered_uses(scopes: &FileScopes, schema: Option<&Schema>) -> Vec<UnansweredUse> {
    if !schema.is_some_and(Schema::is_multi) {
        return Vec::new();
    }
    let unanswered =
        |table: &Table| matches!(table, Table::Ambiguous { .. } | Table::NotKnown { .. });
    let references = scopes
        .references()
        .iter()
        .map(|r| (r.unit, r.at, &scopes.buffer(r.buffer).table));
    let reads = scopes.reads().iter().map(|r| (r.unit, r.at, &r.table));
    let definitions = scopes
        .buffers()
        .iter()
        .filter_map(|b| Some((b.owner, b.defined?, &b.table)));
    let mut uses: Vec<UnansweredUse> = references
        .chain(reads)
        .chain(definitions)
        .filter(|(_, _, table)| unanswered(table))
        .map(|(unit, at, table)| UnansweredUse {
            unit,
            at,
            table: table.clone(),
        })
        .collect();
    uses.sort_by_key(|u| (u.at.start, u.at.end));
    uses.dedup();
    uses
}

fn effect_unknown(reason: UnknownReason) -> Option<EffectUnknown> {
    Some(match reason {
        UnknownReason::DynamicBuffer => EffectUnknown::Dynamic,
        UnknownReason::SkippedStatement => EffectUnknown::SkippedStatement,
        UnknownReason::UnknownTable => EffectUnknown::UnknownTable,
        UnknownReason::UnplacedTable => EffectUnknown::UnplacedTable,
        UnknownReason::NoSchema => EffectUnknown::NoSchema,
        UnknownReason::UnexpandedInclude => EffectUnknown::UnexpandedInclude,
        UnknownReason::RecoveredParse => EffectUnknown::RecoveredParse,
        UnknownReason::TooComplex => EffectUnknown::TooComplex,
        _ => return None,
    })
}

fn elided_in(elided: &[u32], from: u32, to: u32) -> bool {
    let i = elided.partition_point(|&o| o < from);
    elided.get(i).is_some_and(|&o| o < to)
}

/// The span of a statement, from its flow nodes.
fn statement_span(flow: &FileFlow, unit: UnitId, stmt: oxabl_ast::NodeId) -> Option<Span> {
    let cfg = flow.unit(unit);
    let nodes = cfg.nodes_of(stmt);
    let start = nodes.iter().map(|&n| cfg.node(n).span.start).min()?;
    let end = nodes.iter().map(|&n| cfg.node(n).span.end).max()?;
    Some(Span { start, end })
}

/// `FIND CURRENT`: re-reads the record in the buffer, no search.
fn is_find_current(
    reader: &Reader<'_>,
    read: &oxabl_scope::RecordRead,
    name: Option<usize>,
) -> bool {
    read.kind == ReadKind::Find
        && name.is_some_and(|i| i > 0 && reader.toks[i - 1].kind == Kind::Current)
}

/// The form of a `FIND`, from the token before the buffer name. `None` for
/// another statement, or when the buffer name is not found in the tokens.
fn find_form(
    reader: &Reader<'_>,
    read: &oxabl_scope::RecordRead,
    name: Option<usize>,
) -> Option<FindForm> {
    if read.kind != ReadKind::Find {
        return None;
    }
    let before = reader.toks[name?.checked_sub(1)?].kind;
    Some(match before {
        Kind::First => FindForm::First,
        Kind::Last => FindForm::Last,
        Kind::Next => FindForm::Next,
        Kind::Prev => FindForm::Prev,
        Kind::Current => FindForm::Current,
        _ => FindForm::Unique,
    })
}

/// `FIND NEXT`/`PREV` and `GET NEXT`/`PREV`: the read that drives a query
/// loop.
fn is_driver(reader: &Reader<'_>, read: &oxabl_scope::RecordRead, name: Option<usize>) -> bool {
    match read.kind {
        ReadKind::Find => name
            .is_some_and(|i| i > 0 && matches!(reader.toks[i - 1].kind, Kind::Next | Kind::Prev)),
        ReadKind::Get => get_moves(reader, read.at.start),
        _ => false,
    }
}

/// Whether the `GET` statement around offset `at` is `GET NEXT` or `GET PREV`.
fn get_moves(reader: &Reader<'_>, at: u32) -> bool {
    let i = reader.toks.partition_point(|t| t.start < at);
    reader.toks[..i.min(reader.toks.len())]
        .iter()
        .rev()
        .take(64)
        .position(|t| t.kind == Kind::Get)
        .is_some_and(|back| {
            let g = i - 1 - back;
            reader
                .toks
                .get(g + 1)
                .is_some_and(|t| matches!(t.kind, Kind::Next | Kind::Prev))
        })
}

/// The innermost unit and block whose text holds the offset.
fn locate(flow: &FileFlow, at: u32) -> Option<(UnitId, BlockId)> {
    let inside = |span: Span| span.start <= at && at < span.end;
    let cfg = flow
        .units()
        .iter()
        .filter(|c| inside(c.unit().span) || c.unit().parent.is_none())
        .max_by_key(|c| (inside(c.unit().span), c.unit().span.start))?;
    let block = cfg
        .blocks()
        .filter(|(_, b)| inside(b.span))
        .max_by_key(|(_, b)| b.span.start)
        .map_or(BlockId::ROUTINE, |(id, _)| id);
    Some((cfg.id(), block))
}

/// Dynamic database access the compiler does not see: `CREATE QUERY`,
/// `CREATE BUFFER`, and the methods of dynamic queries, buffers and datasets
/// that read or write records. Most work on temp-tables, which the model
/// cannot tell apart without following the handle.
fn dynamic_access(reader: &Reader<'_>) -> Vec<Span> {
    const METHODS: [&str; 15] = [
        "query-prepare",
        "query-open",
        "get-first",
        "get-next",
        "get-prev",
        "get-last",
        "find-first",
        "find-last",
        "find-unique",
        "find-by-rowid",
        "find-current",
        "buffer-create",
        "buffer-delete",
        "fill",
        "save-row-changes",
    ];
    let toks = reader.toks;
    let mut out = Vec::new();
    for i in 0..toks.len() {
        let t = toks[i];
        let span = Span {
            start: t.start,
            end: t.end,
        };
        let create = t.kind == Kind::Create
            && toks
                .get(i + 1)
                .is_some_and(|n| matches!(n.kind, Kind::Query | Kind::Buffer));
        let method = t.kind == Kind::Colon
            && toks.get(i + 1).is_some_and(|n| n.start == t.end)
            && toks.get(i + 2).is_some_and(|n| n.kind == Kind::LeftParen)
            && METHODS
                .iter()
                .any(|m| reader.text(i + 1).eq_ignore_ascii_case(m));
        if create || method {
            out.push(span);
        }
    }
    out
}

/// The handle members that name a field, or every field of a record, at run
/// time: the field of a buffer, and the methods that copy, compare, transfer
/// or serialize a whole record.
const RECORD_OR_FIELD_METHODS: [&str; 10] = [
    "buffer-field",
    "buffer-value",
    "buffer-copy",
    "buffer-compare",
    "raw-transfer",
    "write-json",
    "write-xml",
    "read-json",
    "read-xml",
    "serialize-row",
];

/// Fields named at run time: `h:BUFFER-FIELD(`, `h::name`, `h:BUFFER-VALUE`,
/// and the handle methods of [`RECORD_OR_FIELD_METHODS`]. The model cannot
/// tell which field.
fn dynamic_field_access(reader: &Reader<'_>) -> Vec<Span> {
    let toks = reader.toks;
    let mut out = Vec::new();
    for i in 0..toks.len() {
        let t = toks[i];
        let next_touches = toks.get(i + 1).is_some_and(|n| n.start == t.end);
        let hit = match t.kind {
            Kind::DoubleColon => next_touches,
            Kind::Colon => {
                next_touches
                    && RECORD_OR_FIELD_METHODS
                        .iter()
                        .any(|m| reader.text(i + 1).eq_ignore_ascii_case(m))
            }
            _ => false,
        };
        if hit {
            out.push(Span {
                start: t.start,
                end: t.end,
            });
        }
    }
    out
}

/// The loops of each unit (section 8.3): record loops, which are `FOR` blocks
/// with an `EACH` phrase and iterating blocks that `GET NEXT`/`PREV` or
/// `FIND NEXT`/`PREV` drive (query loops), and counted loops (`DO` or `REPEAT`
/// `i = a TO b`).
struct Loops<'a> {
    loops: FxHashSet<(UnitId, BlockId)>,
    query_loops: FxHashSet<(UnitId, BlockId)>,
    /// The counter of each counted loop that is not also a query loop.
    counted: FxHashMap<(UnitId, BlockId), &'a str>,
}

impl<'a> Loops<'a> {
    fn find(flow: &FileFlow, scopes: &FileScopes, reader: &Reader<'a>) -> Loops<'a> {
        let mut loops = FxHashSet::default();
        let mut query_loops = FxHashSet::default();
        for cfg in flow.units() {
            for (id, b) in cfg.blocks() {
                if matches!(b.kind, BlockKind::For(_)) && header_has_each(reader, b.span) {
                    loops.insert((cfg.id(), id));
                }
            }
        }
        let mut mark = |unit: UnitId, block: BlockId| {
            let cfg = flow.unit(unit);
            let mut b = Some(block);
            while let Some(id) = b {
                let blk = cfg.block(id);
                if blk.iterating {
                    if !matches!(blk.kind, BlockKind::For(_)) {
                        loops.insert((unit, id));
                        query_loops.insert((unit, id));
                    }
                    return;
                }
                b = blk.parent;
            }
        };
        for read in scopes.reads() {
            let name = reader.at(read.at.start);
            if is_driver(reader, read, name) {
                mark(read.unit, read.block);
            }
        }
        let toks = reader.toks;
        for i in 0..toks.len() {
            if toks[i].kind == Kind::Colon
                && toks.get(i + 1).is_some_and(|n| n.start == toks[i].end)
                && ["get-next", "get-prev"]
                    .iter()
                    .any(|m| reader.text(i + 1).eq_ignore_ascii_case(m))
                && let Some((unit, block)) = locate(flow, toks[i].start)
            {
                mark(unit, block);
            }
        }
        let mut counted = FxHashMap::default();
        for cfg in flow.units() {
            for (id, b) in cfg.blocks() {
                if b.iterating
                    && matches!(b.kind, BlockKind::Do | BlockKind::Repeat)
                    && !loops.contains(&(cfg.id(), id))
                    && let Some(counter) = reader.loop_counter(b.span)
                {
                    counted.insert((cfg.id(), id), counter);
                }
            }
        }
        Loops {
            loops,
            query_loops,
            counted,
        }
    }

    fn is_loop(&self, unit: UnitId, block: BlockId) -> bool {
        self.loops.contains(&(unit, block)) || self.counted.contains_key(&(unit, block))
    }

    fn counter(&self, unit: UnitId, block: BlockId) -> Option<&'a str> {
        self.counted.get(&(unit, block)).copied()
    }

    /// Loops among `block` and the blocks around it in the unit.
    fn depth(&self, flow: &FileFlow, unit: UnitId, block: BlockId) -> u8 {
        let cfg = flow.unit(unit);
        std::iter::successors(Some(block), |b| cfg.block(*b).parent)
            .filter(|b| self.is_loop(unit, *b))
            .count()
            .min(u8::MAX as usize) as u8
    }

    /// Loops around `block`, not counting it.
    fn depth_outside(&self, flow: &FileFlow, unit: UnitId, block: BlockId) -> u8 {
        match flow.unit(unit).block(block).parent {
            Some(p) => self.depth(flow, unit, p),
            None => 0,
        }
    }

    fn innermost(&self, flow: &FileFlow, unit: UnitId, block: BlockId) -> Option<BlockId> {
        let cfg = flow.unit(unit);
        std::iter::successors(Some(block), |b| cfg.block(*b).parent)
            .find(|b| self.is_loop(unit, *b))
    }

    fn innermost_outside(&self, flow: &FileFlow, unit: UnitId, block: BlockId) -> Option<BlockId> {
        flow.unit(unit)
            .block(block)
            .parent
            .and_then(|p| self.innermost(flow, unit, p))
    }
}

/// Whether a `FOR` header has an `EACH` phrase (at depth 0, before the colon
/// that opens the body).
fn header_has_each(reader: &Reader<'_>, span: Span) -> bool {
    let from = reader.toks.partition_point(|t| t.start < span.start);
    let mut depth = 0i32;
    for t in &reader.toks[from..] {
        if t.start >= span.end {
            break;
        }
        match t.kind {
            Kind::LeftParen | Kind::LeftBracket => depth += 1,
            Kind::RightParen | Kind::RightBracket => depth -= 1,
            Kind::Each if depth == 0 => return true,
            Kind::Colon | Kind::Period if depth == 0 => {
                let next = reader.source[t.end as usize..].chars().next();
                if next.is_none_or(char::is_whitespace) {
                    return false;
                }
            }
            _ => {}
        }
    }
    false
}

/// The folded names of the buffers that are a database table, leaving out a
/// name that another buffer of the file also uses for a temp-table.
fn database_buffers(scopes: &FileScopes) -> FxHashSet<String> {
    let name = |b: &oxabl_scope::Buffer| last(&b.name).to_ascii_lowercase();
    let other: FxHashSet<String> = scopes
        .buffers()
        .iter()
        .filter(|b| !b.table.is_database())
        .map(name)
        .collect();
    scopes
        .buffers()
        .iter()
        .filter(|b| b.table.is_database())
        .map(name)
        .filter(|n| !other.contains(n))
        .collect()
}

/// What the file declares that index selection needs: variable names, and the
/// temp-tables with their indexes.
struct Decls {
    /// Folded names of variables, parameters, properties and class members.
    variables: FxHashSet<String>,
    /// Folded names of the buffers of the file.
    buffers: FxHashSet<String>,
    /// Folded names of the buffers of the file that are database tables only.
    database_buffers: FxHashSet<String>,
    /// The file is an include file read on its own.
    fragment: bool,
    /// A class of the file has a base class, whose members the file does not
    /// show.
    inherits: bool,
    /// Where the scope analysis resolved a bare word to a field.
    field_refs: FxHashSet<u32>,
    /// Where the scope analysis resolved a name to a buffer, and whether that
    /// buffer is a database table. Empty in a schema of one database, which
    /// reads names by their text.
    buffer_at: FxHashMap<u32, (oxabl_scope::BufferId, bool)>,
    temp_tables: FxHashMap<String, TableInfo>,
}

impl Decls {
    fn collect(
        program: StmtList,
        pools: &AstPools,
        reader: &Reader<'_>,
        scopes: &FileScopes,
        schema: Option<&Schema>,
    ) -> Decls {
        let mut d = Decls {
            variables: FxHashSet::default(),
            buffers: scopes
                .buffers()
                .iter()
                .map(|b| last(&b.name).to_ascii_lowercase())
                .collect(),
            database_buffers: database_buffers(scopes),
            fragment: false,
            inherits: false,
            field_refs: scopes
                .references()
                .iter()
                .filter(|r| r.field)
                .map(|r| r.at.start)
                .collect(),
            buffer_at: buffers_at(scopes, schema),
            temp_tables: FxHashMap::default(),
        };
        walk(pools, pools.stmts(program), &mut |s| match &s.kind {
            StatementKind::VariableDeclaration { name, .. } => {
                d.variables.insert(pools.ident(*name).to_ascii_lowercase());
            }
            StatementKind::Class {
                inherits: Some(_), ..
            } => d.inherits = true,
            StatementKind::Catch { error_var, .. } => {
                d.variables
                    .insert(pools.ident(*error_var).to_ascii_lowercase());
            }
            StatementKind::Property(def) => {
                d.variables
                    .insert(pools.ident(def.name).to_ascii_lowercase());
                d.declare_parameters(pools, def.get_parameters);
                d.declare_parameters(pools, def.set_parameters);
            }
            StatementKind::Method { parameters, .. }
            | StatementKind::Constructor { parameters, .. } => {
                d.declare_parameters(pools, *parameters);
            }
            StatementKind::Function {
                prototype_parameters,
                ..
            } => d.declare_parameters(pools, *prototype_parameters),
            kind @ StatementKind::DefineParameter { .. } => d.declare_parameter(pools, kind),
            StatementKind::DefineTempTable(def) => {
                d.declare_temp_table(pools, def, scopes, schema);
            }
            _ => {}
        });
        d.declare_parameter_words(reader);
        d
    }

    /// A temp-table with its fields and indexes. A table whose `LIKE` source
    /// is not known is left out: neither are its fields.
    fn declare_temp_table(
        &mut self,
        pools: &AstPools,
        def: &TempTableDef,
        scopes: &FileScopes,
        schema: Option<&Schema>,
    ) {
        let TempTableDef {
            name,
            like_table,
            use_indexes,
            fields,
            indexes,
            ..
        } = def;
        let source = match like_table {
            None => None,
            Some(like) => {
                let like_name = pools.ident(*like);
                let known = self
                    .temp_tables
                    .get(&like_name.to_ascii_lowercase())
                    .cloned()
                    .map(EffectiveTable::from)
                    .or_else(|| {
                        let table = schema.and_then(|s| {
                            if s.is_multi() {
                                s.get_by_id(scopes.like_table(like.span.start)?)
                            } else {
                                s.table(last(like_name))
                            }
                        });
                        table.map(EffectiveTable::from_schema)
                    });
                let Some(known) = known else { return };
                Some(known)
            }
        };
        let declared = EffectiveTable::declare(
            source,
            use_indexes,
            fields.iter().map(|f| pools.ident(f.name)),
            indexes,
            &pools.names,
        );
        let info = TableInfo::from(declared);
        self.temp_tables
            .insert(pools.ident(*name).to_ascii_lowercase(), info);
    }

    /// Parameters: the word after PARAMETER.
    fn declare_parameter_words(&mut self, reader: &Reader<'_>) {
        for i in 0..reader.toks.len() {
            if reader.toks[i].kind == Kind::Parameter
                && let Some(n) = reader.toks.get(i + 1)
                && !matches!(
                    n.kind,
                    Kind::Buffer | Kind::Table | Kind::TableHandle | Kind::Dataset
                )
            {
                self.variables
                    .insert(reader.text(i + 1).to_ascii_lowercase());
            }
        }
    }

    fn declare_parameters(&mut self, pools: &AstPools, list: StmtList) {
        for s in pools.stmt_iter(list) {
            self.declare_parameter(pools, &s.kind);
        }
    }

    /// A parameter that is a variable. A buffer, table or dataset parameter
    /// is no value.
    fn declare_parameter(&mut self, pools: &AstPools, kind: &StatementKind) {
        if let StatementKind::DefineParameter {
            param_type: ParameterType::Variable { name, .. },
            ..
        } = kind
        {
            self.variables
                .insert(pools.ident(*name).to_ascii_lowercase());
        }
    }
}

fn buffers_at(
    scopes: &FileScopes,
    schema: Option<&Schema>,
) -> FxHashMap<u32, (oxabl_scope::BufferId, bool)> {
    if !schema.is_some_and(Schema::is_multi) {
        return FxHashMap::default();
    }
    let references = scopes.references().iter();
    references
        .map(|r| {
            let database = scopes.buffer(r.buffer).table.is_database();
            (r.at.start, (r.buffer, database))
        })
        .collect()
}

fn last(name: &str) -> &str {
    name.rsplit('.').next().unwrap_or(name)
}

/// The table information of each table the file touches, made once.
type TableCache = FxHashMap<CacheKey, Option<Rc<TableInfo>>>;

/// Two databases may each hold a table of one name, so a database table is
/// kept by its id.
#[derive(PartialEq, Eq, Hash)]
enum CacheKey {
    TempTable(String),
    Database(TableId),
}

/// The table information for a read's table.
fn table_info(
    table: &Table,
    schema: Option<&Schema>,
    decls: &Decls,
    cache: &mut TableCache,
) -> Result<Rc<TableInfo>, IndexUnknown> {
    let key = match table {
        Table::TempTable { name, .. } => CacheKey::TempTable(name.to_ascii_lowercase()),
        Table::Database { id, .. } => CacheKey::Database(*id),
        Table::Unknown(_) | Table::Ambiguous { .. } | Table::NotKnown { .. } => {
            return Err(if schema.is_none() {
                IndexUnknown::NoSchema
            } else {
                IndexUnknown::UnknownTable
            });
        }
    };
    let entry = cache.entry(key).or_insert_with(|| match table {
        Table::TempTable { name, .. } => decls
            .temp_tables
            .get(&name.to_ascii_lowercase())
            .cloned()
            .map(|mut info| {
                // A temp-table without an index has the default one, which a
                // `LIKE` does not inherit.
                if info.indexes.is_empty() {
                    info.indexes.push(Idx {
                        name: "default".to_string(),
                        unique: false,
                        primary: true,
                        word: false,
                        inactive: false,
                        components: Vec::new(),
                        parts: Arc::from([]),
                    });
                }
                Rc::new(info)
            }),
        Table::Database { id, .. } => schema
            .and_then(|s| s.get_by_id(*id))
            .map(|t| Rc::new(TableInfo::from_schema(t))),
        Table::Unknown(_) | Table::Ambiguous { .. } | Table::NotKnown { .. } => None,
    });
    entry.clone().ok_or(IndexUnknown::UnknownTable)
}

/// The buffer an `OF` phrase names and its table information, with the
/// phrase's own.
struct OfSides {
    other: oxabl_scope::BufferId,
    other_info: Rc<TableInfo>,
    own_info: Rc<TableInfo>,
}

/// What the tables of a file's buffers are found from.
struct Env<'a> {
    scopes: &'a FileScopes,
    schema: Option<&'a Schema>,
    decls: &'a Decls,
}

/// The two sides of an `OF` join, or why the access is Unknown.
fn of_sides(
    env: &Env<'_>,
    read: &oxabl_scope::RecordRead,
    of: (u32, &str),
    cache: &mut TableCache,
) -> Result<OfSides, IndexUnknown> {
    let Env {
        scopes,
        schema,
        decls,
    } = *env;
    // The first buffer of that name, else the default buffer of the one table
    // that the name abbreviates (the compiler takes an abbreviated table name
    // here as everywhere, AB06).
    let (at, of) = of;
    let other = match decls.buffer_at.get(&at) {
        Some(&(buffer, _)) => Some(scopes.buffer(buffer)),
        None => scopes
            .buffers()
            .iter()
            .find(|b| b.name.eq_ignore_ascii_case(last(of)))
            .or_else(|| abbreviated_buffer(scopes, schema, decls, last(of))),
    };
    let other = other.ok_or(IndexUnknown::OfJoin)?;
    let other_info =
        table_info(&other.table, schema, decls, cache).map_err(|_| IndexUnknown::OfJoin)?;
    let own_info = table_info(&read.table, schema, decls, cache)?;
    Ok(OfSides {
        other: other.id,
        other_info,
        own_info,
    })
}

/// The default buffer of the one schema table that `name` abbreviates. A file
/// that may define the name itself (an include file read alone, a class with a
/// base class) shows no abbreviation.
fn abbreviated_buffer<'a>(
    scopes: &'a FileScopes,
    schema: Option<&Schema>,
    decls: &Decls,
    name: &str,
) -> Option<&'a oxabl_scope::Buffer> {
    if decls.fragment || decls.inherits {
        return None;
    }
    // With two or more databases the bound names of the scope analysis say
    // which table an operand means; a name alone gives none.
    let schema = schema.filter(|s| !s.is_multi())?;
    let id = schema.resolve_table(&oxabl_schema::fold_atom(name))?;
    scopes.buffers().iter().find(|b| {
        let is_table = matches!(b.table, Table::Database { id: found, .. } if found == id);
        b.kind == oxabl_scope::BufferKind::Default && is_table
    })
}

/// The common fields of an `OF` join, folded; `None` when the compiler has
/// no unique index to join on.
fn of_fields(sides: &OfSides) -> Option<Vec<String>> {
    let own = EffectiveTable::from(TableInfo::clone(&sides.own_info));
    let other = EffectiveTable::from(TableInfo::clone(&sides.other_info));
    of_join_fields(&own, &other).map(|f| f.iter().map(|n| n.to_ascii_lowercase()).collect())
}

#[allow(clippy::too_many_arguments)]
fn access_of(
    read: &oxabl_scope::RecordRead,
    phrase: &phrase::Phrase,
    by: Vec<phrase::ByItem>,
    reader: &Reader<'_>,
    scopes: &FileScopes,
    schema: Option<&Schema>,
    decls: &Decls,
    cache: &mut TableCache,
) -> Access {
    let of_fields = match &phrase.of {
        None => Vec::new(),
        Some((at, of)) => match of_sides(
            &Env {
                scopes,
                schema,
                decls,
            },
            read,
            (*at, of),
            cache,
        ) {
            Err(u) => return Access::Unknown(u),
            Ok(sides) => match of_fields(&sides) {
                Some(f) => f,
                None => return Access::Unknown(IndexUnknown::OfJoin),
            },
        },
    };
    let info = match table_info(&read.table, schema, decls, cache) {
        Ok(t) => t,
        Err(u) => return Access::Unknown(u),
    };
    let ctx = phrase_context(read, &info, reader, decls);
    // BY fields of the table, in order, up to the first that is not one.
    let mut by_fields = Vec::new();
    let mut sort = Vec::with_capacity(by.len());
    let mut open = true;
    for item in &by {
        let (at, b) = (item.name_at, &item.name);
        let field = match b.rsplit_once('.') {
            Some((q, f)) if ctx.own_qualifier(q, at) => info.field(f),
            Some(_) => None,
            None if !b.is_empty() && !decls.variables.contains(&b.to_ascii_lowercase()) => {
                info.field(b)
            }
            None => None,
        };
        open &= field.is_some();
        if open && let Some(f) = field {
            by_fields.push(f.to_string());
        }
        sort.push(SortKey {
            at: Span {
                start: item.start,
                end: item.end,
            },
            field: field.map(str::to_string),
            descending: item.descending,
        });
    }
    let search = Search {
        phrase,
        multi: matches!(
            read.kind,
            ReadKind::For | ReadKind::Preselect | ReadKind::OpenQuery
        ),
        by: by_fields,
        sort,
        of_fields,
    };
    select::choose(&ctx, &search)
}

/// The names that the criteria of a read's phrase may refer to.
fn phrase_context<'a>(
    read: &'a oxabl_scope::RecordRead,
    info: &'a TableInfo,
    reader: &'a Reader<'a>,
    decls: &'a Decls,
) -> Context<'a> {
    Context {
        reader,
        buffer: &read.name,
        table: info,
        variables: &decls.variables,
        buffers: &decls.buffers,
        database_buffers: &decls.database_buffers,
        hidden_names: decls.fragment || decls.inherits,
        field_refs: &decls.field_refs,
        buffer_at: &decls.buffer_at,
        own: read.buffer,
        unresolved: std::cell::Cell::new(false),
    }
}

/// Visit every statement, nested bodies included.
fn walk(pools: &AstPools, stmts: &[StmtId], f: &mut impl FnMut(&Statement)) {
    for &id in stmts {
        let s = pools.stmt(id);
        f(s);
        match &s.kind {
            StatementKind::Procedure { body, .. }
            | StatementKind::Function { body, .. }
            | StatementKind::Class { body, .. }
            | StatementKind::Destructor { body }
            | StatementKind::Finally { body }
            | StatementKind::Catch { body, .. }
            | StatementKind::Block(body)
            | StatementKind::VariableDeclarationList(body)
            | StatementKind::Method { body, .. }
            | StatementKind::Constructor { body, .. }
            | StatementKind::Do { body, .. }
            | StatementKind::Repeat { body, .. }
            | StatementKind::ForEach { body, .. } => walk(pools, pools.stmts(*body), f),
            StatementKind::Property(def) => {
                for body in [&def.get_body, &def.set_body].into_iter().flatten() {
                    walk(pools, pools.stmts(*body), f);
                }
            }
            StatementKind::If {
                then_branch,
                else_branch,
                ..
            } => {
                walk(pools, std::slice::from_ref(then_branch), f);
                if let Some(e) = else_branch {
                    walk(pools, std::slice::from_ref(e), f);
                }
            }
            StatementKind::Case {
                when_branches,
                otherwise,
                ..
            } => {
                for wb in when_branches {
                    walk(pools, pools.stmts(wb.body), f);
                }
                if let Some(o) = otherwise {
                    walk(pools, pools.stmts(*o), f);
                }
            }
            StatementKind::Label { body, .. } => walk(pools, std::slice::from_ref(body), f),
            StatementKind::On {
                kind:
                    oxabl_ast::OnKind::UiEvent {
                        action: oxabl_ast::OnAction::Block(body),
                        ..
                    }
                    | oxabl_ast::OnKind::DbEvent {
                        action: oxabl_ast::OnAction::Block(body),
                        ..
                    },
            } => walk(pools, std::slice::from_ref(body), f),
            StatementKind::PreprocIf(pif) => {
                walk(pools, pools.stmts(pif.then_branch), f);
                for (_, b) in &pif.elseif_branches {
                    walk(pools, pools.stmts(*b), f);
                }
                if let Some(b) = &pif.else_branch {
                    walk(pools, pools.stmts(*b), f);
                }
            }
            _ => {}
        }
    }
}
