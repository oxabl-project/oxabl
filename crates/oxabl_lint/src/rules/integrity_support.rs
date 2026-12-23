//! The window of a created record, shared by the `strict.integrity` rules
//! IG001 and IG002.
//!
//! A `CREATE b` gives a record that the database checks when it is written:
//! at the end of the buffer's scope, at the next `CREATE b`, at `RELEASE b`
//! and at `VALIDATE b`. The window is the text between the `CREATE` and that
//! point. The rules ask which fields the window assigns, and whether the
//! window holds something that may assign them without showing it.
//!
//! An `INSERT b` is a `CREATE b` that reads the fields of the record from the
//! user: its window starts at the statement, whose own write (every field, less
//! an `EXCEPT` list) counts.
//!
//! The window is not path-sensitive: an assignment on any branch counts, so
//! the rules can miss a case and never report one the window assigns. A
//! window with a statement that the model cannot follow gives no answer
//! (`None`), and a rule that gets none reports nothing.
//!
//! # What makes a window unknown
//!
//! | Cause | Why | OpenEdge result |
//! |---|---|---|
//! | the file is not judged (see [`not_judged`]), or its unit has an unknown (a dynamic access, a skipped statement, past the work budget) | a statement the model does not see may assign the field | none needed |
//! | a call in the window | the callee may assign the buffer's fields | MM02: `CREATE t. RUN setf.` runs |
//! | a `WAIT-FOR`, `APPLY` or `PROCESS EVENTS` in the window | they run the triggers of the file, and a trigger can assign the buffer's fields | none needed |
//! | a `WAIT-FOR`, `APPLY` or `PROCESS EVENTS` in the window | they run the triggers of the file, and a trigger can assign the buffer's fields | none needed |
//! | a `DELETE` of the buffer in the window | the record is gone before it is written | MM05: runs |
//! | an `UNDO` in the window | the create is undone | MM06: runs |
//! | the buffer is passed to a call, or a statement of a form the model does not know names it | the record may change: the scope analysis then has no scopes for the buffer, and the window has no end | none needed |
//! | the table has a `CREATE` trigger | the trigger may assign the fields | UK04: runs |
//! | the file has an `ON CREATE OF t` trigger for the table | a session trigger is the same unknown as a schema trigger | UK04 |
//! | the file has an `ON ASSIGN OF t.f` trigger and the window assigns `f` | the trigger runs at that assignment and may assign the other fields | none needed |
//! | (not a cause) the table has a `WRITE` trigger | the mandatory and unique checks run before it | WT01, WT02: the error shows |
//! | the scopes of the buffer are not known, or the buffer belongs to another routine | the end of the window is not known | none needed |
//!
//! `RELEASE b` and `VALIDATE b` end the window and are not unknowns: the
//! record is checked at that statement (MM07, MM10).

use std::cell::RefCell;

use oxabl_ast::{DbTriggerEvent, OnKind, Span, Statement, StatementKind, StmtList};
use oxabl_effects::{
    Effect, EffectUnknown, FieldAccess, FieldList, FileEffects, Op, RecordUseKind,
};
use oxabl_flow::{BlockId, UnitId};
use oxabl_lexer::Kind;
use oxabl_schema::{
    Candidates, DatabaseScope, FieldResolution, Lookup, Table as SchemaTable, TableId, fold_atom,
};
use oxabl_scope::{BufferId, BufferKind, FileScopes, Table};
use oxabl_semantic::AnalysisContext;
use rustc_hash::{FxHashMap, FxHashSet};

pub(super) use super::lock_support::not_judged;
use super::syntactic::{Visitor, walk_block};

/// What a rule needs of one created record: where its window runs.
#[derive(Debug, Clone, Copy)]
pub(super) struct Window {
    pub buffer: BufferId,
    /// The statement that creates the record: `CREATE` or `INSERT`.
    pub verb: &'static str,
    /// Where the writes that count begin: the end of a `CREATE` statement, or
    /// the start of an `INSERT`, which reads its fields in the statement itself.
    pub first_write: u32,
    /// The statement that checks the record, or the end of the buffer's
    /// scope.
    pub end: u32,
}

/// What one statement assigns.
#[derive(Debug)]
enum Write<'a> {
    Field(&'a str),
    Record(&'a FieldList),
}

/// The fields a window assigns.
#[derive(Debug, Default)]
pub(super) struct Assigned {
    /// Fields named one by one, in ASCII lower case.
    names: FxHashSet<String>,
    /// Every field but these: set by a statement that assigns a whole record.
    all_but: Option<FxHashSet<String>>,
}

impl Assigned {
    /// Whether the window assigns the field `name`, in any case.
    pub fn contains(&self, name: &str) -> bool {
        let folded = name.to_ascii_lowercase();
        self.names.contains(&folded) || self.all_but.as_ref().is_some_and(|e| !e.contains(&folded))
    }

    /// Whether the window assigns any field.
    fn any(&self) -> bool {
        !self.names.is_empty() || self.all_but.is_some()
    }

    fn add(&mut self, write: &Write<'_>) {
        match write {
            Write::Field(name) => {
                self.names.insert(name.to_ascii_lowercase());
            }
            Write::Record(FieldList::Only(names)) => {
                self.names
                    .extend(names.iter().map(|n| n.to_ascii_lowercase()));
            }
            Write::Record(FieldList::All) => self.all_but = Some(FxHashSet::default()),
            Write::Record(FieldList::Except(names)) => {
                let except: FxHashSet<String> =
                    names.iter().map(|n| n.to_ascii_lowercase()).collect();
                self.all_but = Some(match self.all_but.take() {
                    None => except,
                    Some(old) => old.intersection(&except).cloned().collect(),
                });
            }
        }
    }
}

/// The facts the windows of one file are asked about, collected once: each
/// answer is a binary search and a walk over the entries of its own window,
/// and the windows of one buffer do not overlap, so a file of many creates
/// costs a pass over its statements and no more.
pub(super) struct Facts<'a> {
    effects: &'a FileEffects,
    scopes: &'a FileScopes,
    ctx: &'a AnalysisContext<'a>,
    judged: bool,
    /// Starts of the statements that end a window: `CREATE b`, `RELEASE b`
    /// and `VALIDATE b`. Sorted.
    stops: FxHashMap<BufferId, Vec<u32>>,
    /// Starts of the `DELETE b` statements. Sorted.
    kills: FxHashMap<BufferId, Vec<u32>>,
    /// Starts of the calls of each unit. Sorted.
    calls: FxHashMap<UnitId, Vec<u32>>,
    /// Starts of the `UNDO` statements of the file. Sorted.
    undo: Vec<u32>,
    /// Starts of the statements that run the triggers of the file (`WAIT-FOR`,
    /// `APPLY`, `PROCESS EVENTS`). Sorted.
    event_runs: Vec<u32>,
    /// Starts of the `INSERT` tokens of the file. Sorted.
    insert_tokens: Vec<u32>,
    /// Where the buffer name of each `INSERT` starts: the statement creates
    /// the record and reads its fields from the user. Sorted.
    inserts: Vec<u32>,
    /// The session triggers of the file for a database event that can assign
    /// a field, by the table they are on.
    triggers: FxHashMap<TableId, Triggers>,
    /// What each buffer assigns, by place. Sorted.
    writes: FxHashMap<BufferId, Vec<(u32, Write<'a>)>>,
    /// The scopes of each buffer, made on the first question about it.
    scope_lists: RefCell<FxHashMap<BufferId, Vec<ScopeEntry>>>,
}

/// The `ON CREATE OF t` and `ON ASSIGN OF t.f` triggers of one table.
#[derive(Default)]
struct Triggers {
    create: bool,
    /// The field of each `ON ASSIGN OF t.f`, in lower case as written; `None`
    /// when the trigger names no field.
    assign: Vec<Option<String>>,
}

/// One scope of a buffer, with the scope around it.
struct ScopeEntry {
    start: u32,
    end: u32,
    unit: UnitId,
    block: BlockId,
    /// The entry of the scope that holds this one.
    parent: Option<usize>,
}

impl ScopeEntry {
    /// Whether the scope runs past `at` in `unit`. Every match of a statement
    /// to a scope goes through here, so a test can count them.
    fn holds(&self, at: u32, unit: UnitId) -> bool {
        oxabl_common::test_tally::count("integrity.scope_probes");
        self.end > at && self.unit == unit
    }
}

/// The scopes of a buffer, sorted so that an enclosing scope comes before the
/// ones it holds, with the enclosing scope of each.
fn scope_list(scopes: &FileScopes, scoped: &[oxabl_scope::Scope]) -> Vec<ScopeEntry> {
    let mut list: Vec<ScopeEntry> = scoped
        .iter()
        .map(|s| {
            let span = scopes.unit(s.unit).block(s.block).span;
            ScopeEntry {
                start: span.start,
                end: span.end,
                unit: s.unit,
                block: s.block,
                parent: None,
            }
        })
        .collect();
    list.sort_by_key(|e| (e.start, std::cmp::Reverse(e.end)));
    let mut open: Vec<usize> = Vec::new();
    for i in 0..list.len() {
        while open
            .last()
            .is_some_and(|&top| list[top].end <= list[i].start)
        {
            open.pop();
        }
        list[i].parent = open.last().copied();
        open.push(i);
    }
    list
}

impl<'a> Facts<'a> {
    pub fn new(
        effects: &'a FileEffects,
        scopes: &'a FileScopes,
        program: StmtList,
        ctx: &'a AnalysisContext<'a>,
    ) -> Self {
        let mut facts = Facts {
            effects,
            scopes,
            ctx,
            judged: !not_judged(scopes, ctx),
            stops: FxHashMap::default(),
            kills: FxHashMap::default(),
            calls: FxHashMap::default(),
            undo: Vec::new(),
            event_runs: Vec::new(),
            insert_tokens: Vec::new(),
            inserts: Vec::new(),
            triggers: FxHashMap::default(),
            writes: FxHashMap::default(),
            scope_lists: RefCell::default(),
        };
        facts.collect_tokens();
        facts.collect_effects();
        facts.collect_statements(program);
        for list in facts.stops.values_mut().chain(facts.kills.values_mut()) {
            list.sort_unstable();
        }
        for list in facts.calls.values_mut() {
            list.sort_unstable();
        }
        facts.undo.sort_unstable();
        facts.event_runs.sort_unstable();
        facts.inserts.sort_unstable();
        for list in facts.writes.values_mut() {
            list.sort_by_key(|(at, _)| *at);
        }
        facts
    }

    fn collect_effects(&mut self) {
        for e in self.effects.effects() {
            let Some(buffer) = e.buffer else { continue };
            match e.op {
                Op::Create => self
                    .stops
                    .entry(buffer)
                    .or_default()
                    .push(e.statement.start),
                Op::Delete => self.kills.entry(buffer).or_default().push(e.at.start),
                _ => {}
            }
        }
        for unit in self.effects.units() {
            if !unit.calls.is_empty() {
                self.calls
                    .entry(unit.unit)
                    .or_default()
                    .extend(unit.calls.iter().map(|c| c.at.start));
            }
        }
        for u in self.effects.field_uses() {
            if let FieldAccess::Write(_) = u.access {
                self.writes
                    .entry(u.buffer)
                    .or_default()
                    .push((u.at.start, Write::Field(&u.field)));
            }
        }
        for u in self
            .effects
            .record_uses()
            .iter()
            .filter(|u| u.kind.writes())
        {
            if u.kind == RecordUseKind::Input
                && self.insert_tokens.binary_search(&u.statement.start).is_ok()
            {
                self.inserts.push(u.at.start);
            }
            self.writes
                .entry(u.buffer)
                .or_default()
                .push((u.at.start, Write::Record(&u.fields)));
        }
    }

    fn collect_statements(&mut self, program: StmtList) {
        let mut found = Vec::new();
        let mut triggers = Vec::new();
        walk_block(
            &mut Checks {
                found: &mut found,
                triggers: &mut triggers,
            },
            self.ctx.pools,
            program,
        );
        for (start, name) in found {
            if let Some(buffer) = self.buffer_at(name) {
                self.stops.entry(buffer).or_default().push(start);
            }
        }
        for (event, target) in triggers {
            self.add_trigger(event, target);
        }
    }

    /// Records `ON <event> OF <target>`: the table of the trigger is the part
    /// of the target before the field (`[db.]t`), a buffer of the file or a
    /// table of the schema, possibly written as an abbreviation.
    fn add_trigger(&mut self, event: DbTriggerEvent, target: Span) {
        let Some(text) = self
            .ctx
            .source
            .get(target.start as usize..target.end as usize)
        else {
            return;
        };
        let parts: Vec<&str> = text.split('.').collect();
        // `ON CREATE OF [db.]t`, `ON ASSIGN OF [db.]t.f`.
        let (database, table, field) = match (event, parts.as_slice()) {
            (DbTriggerEvent::Create, [.., d, t]) => (Some(*d), *t, None),
            (DbTriggerEvent::Create, [t]) | (DbTriggerEvent::Assign, [t]) => (None, *t, None),
            (DbTriggerEvent::Assign, [t, f]) => (None, *t, Some(*f)),
            (DbTriggerEvent::Assign, [d, t, f, ..]) => (Some(*d), *t, Some(*f)),
            _ => return,
        };
        for id in self.trigger_tables(database, table) {
            let entry = self.triggers.entry(id).or_default();
            match event {
                DbTriggerEvent::Create => entry.create = true,
                DbTriggerEvent::Assign => entry.assign.push(field.map(|f| f.to_ascii_lowercase())),
                _ => {}
            }
        }
    }

    /// The tables that `[database.]name` can be in a trigger: more than one
    /// only where a schema of two or more databases does not say which, and
    /// then the trigger counts for each.
    fn trigger_tables(&self, database: Option<&str>, name: &str) -> Candidates<TableId> {
        let schema = &self.ctx.schema;
        if !self.ctx.schema_loaded {
            return Candidates::new();
        }
        let multi = schema.is_multi();
        // In two or more databases a default buffer and a trigger buffer have
        // the name of one table of several, so only a definition names one.
        let buffer = self.scopes.buffers().iter().find(|b| {
            database.is_none()
                && b.name.eq_ignore_ascii_case(name)
                && !(multi && matches!(b.kind, BufferKind::Default | BufferKind::Trigger))
        });
        let mut name = name;
        match buffer.map(|b| &b.table) {
            Some(Table::Database { id, .. }) => return std::iter::once(*id).collect(),
            Some(Table::Ambiguous { candidates, .. } | Table::NotKnown { candidates, .. }) => {
                return candidates.clone();
            }
            Some(Table::Unknown(table)) => name = table,
            Some(Table::TempTable { .. }) | None => {}
        }
        let folded = fold_atom(name);
        if !multi {
            return schema.resolve_table(&folded).into_iter().collect();
        }
        let scope = database
            .and_then(|d| schema.database_named(&fold_atom(d)))
            .map_or(DatabaseScope::Any, DatabaseScope::In);
        match schema.lookup_table(&folded, scope).lookup {
            Lookup::One(id) => std::iter::once(id).collect(),
            Lookup::Ambiguous { candidates, .. } | Lookup::NotKnown { candidates, .. } => {
                candidates
            }
            Lookup::None => Candidates::new(),
        }
    }

    /// The buffer that a reference to a buffer name (not a field) starts at.
    fn buffer_at(&self, name: Span) -> Option<BufferId> {
        let refs = self.scopes.references();
        let first = refs.partition_point(|r| r.at.start < name.start);
        refs[first..]
            .iter()
            .take_while(|r| r.at.start == name.start)
            .find(|r| !r.field)
            .map(|r| r.buffer)
    }

    fn collect_tokens(&mut self) {
        let lexed;
        let tokens = if self.ctx.tokens.is_empty() {
            lexed = oxabl_lexer::tokenize(self.ctx.source);
            lexed.as_slice()
        } else {
            self.ctx.tokens
        };
        self.undo.extend(
            tokens
                .iter()
                .filter(|t| t.kind == Kind::Undo)
                .map(|t| t.start),
        );
        self.event_runs.extend(
            tokens
                .iter()
                .filter(|t| matches!(t.kind, Kind::WaitFor | Kind::Apply | Kind::Process))
                .map(|t| t.start),
        );
        self.insert_tokens.extend(
            tokens
                .iter()
                .filter(|t| t.kind == Kind::Insert)
                .map(|t| t.start),
        );
    }

    /// The window of `create`, or `None` when something in it can assign a
    /// field without the model seeing it (see the module documentation).
    pub fn window(&self, create: &Effect) -> Option<Window> {
        let buffer = create.buffer?;
        if !self.judged || create.op != Op::Create || self.unit_unknown(create.unit) {
            return None;
        }
        let table = schema_table(self.ctx, &create.table);
        let triggers = table.and_then(|(id, _)| self.triggers.get(&id));
        // The `CREATE` runs `ON CREATE OF t`, which may assign any field.
        if triggers.is_some_and(|t| t.create) {
            return None;
        }
        let end_of_scope = self.scope_end(create, buffer)?;
        let start = create.statement.end;
        let stop = first_at(self.stops.get(&buffer), start);
        let end = stop.map_or(end_of_scope, |s| s.min(end_of_scope));
        let holds = |list: Option<&Vec<u32>>| first_at(list, start).is_some_and(|at| at < end);
        let silent = holds(self.calls.get(&create.unit))
            || holds(self.kills.get(&buffer))
            || holds(Some(&self.undo))
            || holds(Some(&self.event_runs));
        let insert = self.inserts.binary_search(&create.statement.start).is_ok();
        let (verb, first_write) = if insert {
            ("INSERT", create.statement.start)
        } else {
            ("CREATE", start)
        };
        if silent {
            return None;
        }
        let window = Window {
            buffer,
            verb,
            first_write,
            end,
        };
        // An assignment of the field runs `ON ASSIGN OF t.f`, which may assign
        // any other field.
        if let (Some(t), Some((_, table))) = (triggers, table)
            && !t.assign.is_empty()
            && self.runs_assign_trigger(&window, t, table)
        {
            return None;
        }
        Some(window)
    }

    /// Whether the window assigns a field that an `ON ASSIGN` trigger of the
    /// table is on. A trigger that names no field, or one the schema does not
    /// resolve to one field, counts for every assignment.
    fn runs_assign_trigger(
        &self,
        window: &Window,
        triggers: &Triggers,
        table: &SchemaTable,
    ) -> bool {
        let assigned = self.assigned(window);
        triggers.assign.iter().any(|field| {
            let Some(field) = field else {
                return assigned.any();
            };
            match table.resolve_field_by_name(field) {
                FieldResolution::Unique(f) => assigned.contains(&f.display_name),
                _ => assigned.any(),
            }
        })
    }

    /// Whether the unit has an unknown that can hide an assignment. A table
    /// that the schema lacks, or no schema, hides nothing about a table that
    /// the schema has.
    fn unit_unknown(&self, unit: UnitId) -> bool {
        self.effects.unit(unit).unknown.iter().any(|(reason, _)| {
            !matches!(
                reason,
                EffectUnknown::UnknownTable | EffectUnknown::NoSchema
            )
        })
    }

    /// Where the scope of the buffer ends around `create`: the end of the
    /// innermost block of the unit that is a scope of the buffer and holds
    /// the statement.
    fn scope_end(&self, create: &Effect, buffer: BufferId) -> Option<u32> {
        let scoped = self.scopes.buffer(buffer).scopes()?;
        let mut lists = self.scope_lists.borrow_mut();
        let list = lists
            .entry(buffer)
            .or_insert_with(|| scope_list(self.scopes, scoped));
        let at = create.statement.start;
        // The last scope that starts at or before the statement is the
        // innermost one that can hold it, or sits after one that does.
        let mut next = list.partition_point(|e| e.start <= at).checked_sub(1);
        while let Some(i) = next {
            let e = &list[i];
            if e.holds(at, create.unit) {
                // An include read on its own does not show where its includer
                // ends the scope of a buffer the main block holds.
                let main = self.scopes.unit(e.unit).parent.is_none();
                let fragment = self.ctx.source_context.is_include_fragment();
                return (!(fragment && main && e.block == BlockId::ROUTINE)).then_some(e.end);
            }
            next = e.parent;
        }
        None
    }

    /// The fields the statements of the window assign to its buffer.
    pub fn assigned(&self, window: &Window) -> Assigned {
        let mut assigned = Assigned::default();
        let Some(list) = self.writes.get(&window.buffer) else {
            return assigned;
        };
        let from = list.partition_point(|(at, _)| *at < window.first_write);
        for (at, write) in &list[from..] {
            if *at >= window.end {
                break;
            }
            oxabl_common::test_tally::count("integrity.window_entries");
            assigned.add(write);
        }
        assigned
    }
}

/// The first entry of a sorted list that is at least `from`.
fn first_at(list: Option<&Vec<u32>>, from: u32) -> Option<u32> {
    let list = list?;
    list.get(list.partition_point(|&at| at < from)).copied()
}

/// Finds the statements that check a record, `RELEASE b` and `VALIDATE b`, and
/// the session triggers that can assign a field.
struct Checks<'f> {
    found: &'f mut Vec<(u32, Span)>,
    /// The database triggers of the file for `CREATE` and `ASSIGN`, with the
    /// span of the table (and field) they are on.
    triggers: &'f mut Vec<(DbTriggerEvent, Span)>,
}

impl Visitor for Checks<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        if let StatementKind::Release { buffer, .. } | StatementKind::Validate { buffer, .. } =
            &stmt.kind
        {
            self.found.push((stmt.span.start, buffer.span));
        }
        if let StatementKind::On {
            kind: OnKind::DbEvent { event, target, .. },
        } = &stmt.kind
            && matches!(event, DbTriggerEvent::Create | DbTriggerEvent::Assign)
        {
            self.triggers.push((*event, target.span));
        }
        true
    }
}

/// The table of the effect when it is a database table the schema has. A
/// schema of two or more databases answers only by id.
pub(super) fn schema_table<'s>(
    ctx: &'s AnalysisContext,
    table: &Table,
) -> Option<(TableId, &'s SchemaTable)> {
    match table {
        Table::Database { id, .. } if ctx.schema_loaded => {
            ctx.schema.get_by_id(*id).map(|table| (*id, table))
        }
        _ => None,
    }
}

/// Whether the table has a `CREATE` trigger: the trigger may assign any
/// field (UK04).
pub(super) fn has_create_trigger(table: &SchemaTable) -> bool {
    table
        .triggers
        .iter()
        .any(|t| t.event.eq_ignore_ascii_case("CREATE"))
}

/// The creates a rule judges: a record of a table that the schema has, with
/// no `CREATE` trigger.
pub(super) fn creates<'a>(
    effects: &'a FileEffects,
    ctx: &'a AnalysisContext,
) -> impl Iterator<Item = (&'a Effect, TableId, &'a SchemaTable)> {
    effects.effects().iter().filter_map(move |e| {
        let (id, table) = schema_table(ctx, &e.table)?;
        (e.op == Op::Create && e.buffer.is_some() && !has_create_trigger(table))
            .then_some((e, id, table))
    })
}
