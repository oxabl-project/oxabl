//! Local unknown-value facts. Low-confidence operations produce Unknown.
use std::borrow::Cow;
use std::sync::Arc;

use oxabl_ast::{
    AstPools, DataType, ExprId, ExprList, ExpressionKind as E, FoldedNameId, FoldedNames, Literal,
    NameId, NodeId, OnAction, OnKind, ParameterDirection, ParameterType, Span, Statement,
    StatementKind as S, StmtList, TypeSource,
};
use oxabl_flow::dataflow::{
    Analysis, BitSet, Direction, Entries, Limits, default_budget, solve_before,
};
use oxabl_flow::{Cfg, Edge, EdgeKind, FileFlow, FileInput, NodeIx, NodeKind, UnitId};
use oxabl_scope::{BufferId, ReadKind, UpdateKind};
use rustc_hash::{FxHashMap, FxHashSet};

use crate::analysis::of_databases;
use crate::fields::{self, Effects, FieldSources};

#[path = "value_fact.rs"]
mod fact;
use fact::{Fact, Required};

const KNOWN: u8 = 1;
const QUESTION: u8 = 2;
// Keep source evidence separate from paths whose value is not known.
const OPAQUE: u8 = 4;
const UNKNOWN: u8 = OPAQUE;
/// A database field that may hold `?` or a value.
const FIELD: u8 = KNOWN | QUESTION;

/// A variable use with a known possible source of `?`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ValueUse {
    pub unit: UnitId,
    pub at: Span,
    pub name: String,
    /// An arithmetic result reaches a store or display; otherwise a condition.
    pub propagation: bool,
    /// Where the `?` may come from, in source order. Found for the uses that
    /// [`FileNulls::first_values`](crate::FileNulls::first_values) and
    /// [`FileNulls::first_field_values`](crate::FileNulls::first_field_values)
    /// give; `None` for the other uses, when the search ran past its work
    /// budget, and when it cannot account for every path that brings the `?`.
    pub sources: Option<Vec<ValueSource>>,
}

/// A statement on a path to a [`ValueUse`] where its value may become `?`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ValueSource {
    /// The statement (the whole block for a block header or the unit start),
    /// the pair of an `ASSIGN`, or the condition of a test.
    pub at: Span,
    pub kind: ValueSourceKind,
}

/// How a [`ValueSource`] gives `?`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum ValueSourceKind {
    /// The declaration: the variable starts at `?`.
    Declaration,
    /// An assignment that may store `?`.
    Assignment,
    /// A test after which the value is `?` on one branch.
    Test,
    /// A statement that reads the record whose field may hold `?`.
    RecordRead,
    /// The start of the unit: the record comes from outside it. The span is
    /// the definition of a parameter, shared or trigger buffer, or the unit
    /// header for a buffer of an outer unit.
    UnitStart,
}

/// The value of a local variable before a flow node.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum ValueState {
    /// No feasible path reaches this point.
    Unreachable,
    /// Every modelled value differs from `?`.
    Known,
    /// A modelled source of `?` can reach this point.
    PossiblyUnknown,
    /// The analysis cannot decide. Rules produce no finding.
    Unknown,
}

#[derive(Debug, Clone)]
pub(crate) struct UnitValues {
    pub unit: UnitId,
    /// The index of each local, by the folded id of its name in `table`.
    names: FxHashMap<FoldedNameId, usize>,
    /// The folded names of the program the units come from; the ids of
    /// `names` are its ids.
    table: Arc<FoldedNames>,
    before: Vec<Vec<u8>>,
    /// The solve ran out of its work budget: every local is Unknown.
    pub exhausted: bool,
}
impl UnitValues {
    pub fn before(&self, node: NodeIx, name: &str) -> Option<ValueState> {
        let index = *self.names.get(&self.table.lookup(name)?)?;
        if self.exhausted {
            return Some(ValueState::Unknown);
        }
        let value = *self.before.get(node.index())?.get(index)?;
        Some(if value == 0 {
            ValueState::Unreachable
        } else if value & QUESTION != 0 {
            ValueState::PossiblyUnknown
        } else if value & OPAQUE != 0 {
            ValueState::Unknown
        } else {
            ValueState::Known
        })
    }
}

#[derive(Clone)]
struct Variable {
    name: String,
    /// Lowercase name of a local; unique key of a field.
    key: String,
    /// The folded id of a local's name; `None` for a field.
    folded: Option<FoldedNameId>,
    initial: u8,
    constant: Option<i64>,
    /// The declaration of a local.
    declared: Option<Span>,
    /// For a field whose buffer may hold a record when the unit starts (a
    /// parameter, shared or trigger buffer, or one of an outer unit): where
    /// that record comes from.
    entry: Option<Span>,
}
struct Problem<'a> {
    pools: &'a AstPools,
    statements: FxHashMap<NodeId, &'a Statement>,
    /// The statements that cannot change which record a buffer holds, see
    /// [`keeps_buffers`]. A solve asks on each visit of a node.
    keeping_buffers: FxHashSet<NodeId>,
    variables: Vec<Variable>,
    /// The index of each local, by the folded id of its name in `table`.
    names: FxHashMap<FoldedNameId, usize>,
    /// The folded names of the program; empty in a run over fields.
    table: &'a FoldedNames,
    elided: &'a [u32],
    /// The loop variable of each `REPEAT var = ... TO ...`, which the AST does
    /// not keep.
    repeat_vars: &'a FxHashMap<NodeId, String>,
    call_writes: Vec<usize>,
    /// Buffers named by `AVAILABLE` in the unit, for correlated tests.
    buffers: FxHashMap<String, usize>,
    /// See [`resolved_buffers`].
    available: &'a FxHashMap<u32, BufferId>,
    /// The header of each counted loop whose constant bounds make its body
    /// run, with the index of its [`Fact::fresh`] atom.
    counted: FxHashMap<NodeIx, usize>,
    /// The leading variables that some test reads (section 9.9).
    tracked: usize,
    /// The variables are database fields, found by the span of their
    /// reference, not locals found by name (section 9.11).
    fields_only: bool,
    field_spans: FxHashMap<(u32, u32), usize>,
    /// What each statement does to the fields, by statement.
    effects: FxHashMap<NodeId, Effects>,
    /// The values of `ASSIGN` pairs with a `WHEN`, which the AST does not keep.
    when_values: &'a FxHashSet<NodeId>,
}

/// The operator of a comparison.
#[derive(Clone, Copy, PartialEq, Eq)]
enum CmpOp {
    Equal,
    NotEqual,
    LessThan,
    LessThanOrEqual,
    GreaterThan,
    GreaterThanOrEqual,
    Begins,
    Matches,
    Contains,
}

impl CmpOp {
    /// An operator whose result is `?` when an operand is `?`, and whose true
    /// result proves both operands known.
    fn needs_known_operands(self) -> bool {
        matches!(
            self,
            CmpOp::LessThan
                | CmpOp::LessThanOrEqual
                | CmpOp::GreaterThan
                | CmpOp::GreaterThanOrEqual
                | CmpOp::Begins
                | CmpOp::Matches
        )
    }
}

/// A comparison `a op b`: one in the tree, or the `NOT (a op b)` that
/// [`loosen_not`] reads from a `(NOT a) op b`, which the tree cannot hold.
#[derive(Clone, Copy)]
struct Cmp {
    op: CmpOp,
    a: ExprId,
    b: ExprId,
}

impl Cmp {
    /// The comparison that `kind` is, if it is one.
    fn of(kind: &E) -> Option<Cmp> {
        let (op, a, b) = match kind {
            E::Equal(a, b) => (CmpOp::Equal, *a, *b),
            E::NotEqual(a, b) => (CmpOp::NotEqual, *a, *b),
            E::LessThan(a, b) => (CmpOp::LessThan, *a, *b),
            E::LessThanOrEqual(a, b) => (CmpOp::LessThanOrEqual, *a, *b),
            E::GreaterThan(a, b) => (CmpOp::GreaterThan, *a, *b),
            E::GreaterThanOrEqual(a, b) => (CmpOp::GreaterThanOrEqual, *a, *b),
            E::Begins(a, b) => (CmpOp::Begins, *a, *b),
            E::Matches(a, b) => (CmpOp::Matches, *a, *b),
            E::Contains(a, b) => (CmpOp::Contains, *a, *b),
            _ => return None,
        };
        Some(Cmp { op, a, b })
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Builtin {
    Propagates,
    Absorbs,
    Unknown,
}

// The AST gives a function name as text, and most of these names have no
// `Kind`, so they are matched by name, folded on the stack (as in
// `oxabl_handles`).
fn builtin(name: &str) -> Builtin {
    let mut folded = [0u8; 64];
    if name.len() > folded.len() {
        return Builtin::Unknown;
    }
    for (out, byte) in folded.iter_mut().zip(name.bytes()) {
        *out = byte.to_ascii_uppercase();
    }
    let Ok(name) = std::str::from_utf8(&folded[..name.len()]) else {
        return Builtin::Unknown;
    };
    match name {
        "STRING" | "VALID-HANDLE" | "VALID-OBJECT" | "AVAIL" | "AVAILA" | "AVAILAB"
        | "AVAILABL" | "AVAILABLE" | "CAN-FIND" | "LOCKED" => Builtin::Absorbs,
        "ENTRY" | "NUM-ENTRIES" | "LOOKUP" | "SUBSTR" | "SUBSTRI" | "SUBSTRIN" | "SUBSTRING"
        | "LENGTH" | "TRIM" | "CAPS" | "INDEX" | "REPLACE" | "MAX" | "MAXI" | "MAXIM"
        | "MAXIMU" | "MAXIMUM" | "MIN" | "MINI" | "MINIM" | "MINIMU" | "MINIMUM" | "ABS"
        | "ABSO" | "ABSOL" | "ABSOLU" | "ABSOLUT" | "ABSOLUTE" | "ROUND" | "TRUNC" | "TRUNCA"
        | "TRUNCAT" | "TRUNCATE" | "INT" | "INTE" | "INTEG" | "INTEGE" | "INTEGER" | "DEC"
        | "DECI" | "DECIM" | "DECIMA" | "DECIMAL" | "DATE" | "DAY" | "MONTH" | "YEAR" => {
            Builtin::Propagates
        }
        // SUBSTITUTE's absorption remains low confidence.
        _ => Builtin::Unknown,
    }
}

/// Look `name` up in a map of lowercase names without allocating.
fn lookup<V: Copy>(map: &FxHashMap<String, V>, name: &str) -> Option<V> {
    let mut folded = [0u8; 64];
    if name.len() > folded.len() {
        return map.get(&name.to_ascii_lowercase()).copied();
    }
    for (out, byte) in folded.iter_mut().zip(name.bytes()) {
        *out = byte.to_ascii_lowercase();
    }
    map.get(std::str::from_utf8(&folded[..name.len()]).ok()?)
        .copied()
}

fn propagates(name: &str) -> bool {
    builtin(name) == Builtin::Propagates
}

fn is_available(name: &str) -> bool {
    (5..=9).contains(&name.len()) && "AVAILABLE"[..name.len()].eq_ignore_ascii_case(name)
}

/// The key of the buffer `AVAILABLE` tests: its name, or the buffer that the
/// scope analysis resolved at the operand, where `resolved` has it.
fn available_key<'p>(
    pools: &'p AstPools,
    e: ExprId,
    resolved: &FxHashMap<u32, BufferId>,
) -> Option<Cow<'p, str>> {
    let (name, at) = available_buffer(pools, e)?;
    Some(match resolved.get(&at) {
        Some(buffer) => Cow::Owned(format!("#{}", buffer.index())),
        None => Cow::Borrowed(name),
    })
}

/// The buffers that `AVAILABLE` operands resolve to, by their offset. Empty
/// where a name is one buffer, so that the name is the key.
fn resolved_buffers(scopes: Option<&oxabl_scope::FileScopes>) -> FxHashMap<u32, BufferId> {
    scopes
        .filter(|s| s.buffers().iter().any(|b| of_databases(&b.table)))
        .map(|s| {
            let records = s.references().iter().filter(|r| !r.field);
            records.map(|r| (r.at.start, r.buffer)).collect()
        })
        .unwrap_or_default()
}

/// The name in `AVAILABLE b` or `AVAILABLE(db.b)`, and where it is written.
fn available_buffer(pools: &AstPools, e: ExprId) -> Option<(&str, u32)> {
    let E::FunctionCall { name, arguments } = &pools.expr(e).kind else {
        return None;
    };
    let args = pools.exprs(*arguments);
    if !is_available(pools.ident(*name)) || args.len() != 1 {
        return None;
    }
    let operand = pools.expr(args[0]);
    let name = match &operand.kind {
        E::Identifier(i) => pools.ident(*i),
        E::FieldAccess { field, .. } => pools.ident(*field),
        _ => return None,
    };
    Some((name, operand.span.start))
}

/// Visit `e` and every subexpression.
fn walk(pools: &AstPools, e: ExprId, visit: &mut impl FnMut(ExprId)) {
    visit(e);
    match &pools.expr(e).kind {
        E::Add(a, b)
        | E::Minus(a, b)
        | E::Multiply(a, b)
        | E::Divide(a, b)
        | E::Modulo(a, b)
        | E::Equal(a, b)
        | E::NotEqual(a, b)
        | E::LessThan(a, b)
        | E::LessThanOrEqual(a, b)
        | E::GreaterThan(a, b)
        | E::GreaterThanOrEqual(a, b)
        | E::Begins(a, b)
        | E::Matches(a, b)
        | E::Contains(a, b)
        | E::And(a, b)
        | E::Or(a, b)
        | E::ArrayAccess { array: a, index: b } => {
            walk(pools, *a, visit);
            walk(pools, *b, visit);
        }
        E::Negate(a)
        | E::Not(a)
        | E::MemberAccess { object: a, .. }
        | E::FieldAccess { qualifier: a, .. } => walk(pools, *a, visit),
        E::IfThenElse(c, a, b) => {
            walk(pools, *c, visit);
            walk(pools, *a, visit);
            walk(pools, *b, visit);
        }
        E::FunctionCall { arguments, .. } | E::New { arguments, .. } => {
            for &a in pools.exprs(*arguments) {
                walk(pools, a, visit);
            }
        }
        E::MethodCall {
            object, arguments, ..
        } => {
            walk(pools, *object, visit);
            for &a in pools.exprs(*arguments) {
                walk(pools, a, visit);
            }
        }
        _ => {}
    }
}

/// Whether evaluating `e` may run code the model does not see.
fn calls(pools: &AstPools, e: ExprId) -> bool {
    let mut found = false;
    walk(pools, e, &mut |e| {
        found |= match &pools.expr(e).kind {
            E::FunctionCall { name, .. } => builtin(pools.ident(*name)) == Builtin::Unknown,
            E::MethodCall { .. } | E::New { .. } => true,
            _ => false,
        }
    });
    found
}

/// The expressions of a statement the model reads.
fn expressions(pools: &AstPools, s: &Statement) -> Vec<ExprId> {
    match &s.kind {
        S::Assignment { target, value } => vec![*target, *value],
        S::Assign { assignments } => pools
            .assigns(*assignments)
            .iter()
            .flat_map(|a| [a.target, a.value])
            .collect(),
        S::If { condition, .. } => vec![*condition],
        S::Do {
            from,
            to,
            by,
            while_condition,
            ..
        } => [from, to, by, while_condition]
            .into_iter()
            .flatten()
            .copied()
            .collect(),
        S::Repeat {
            while_condition, ..
        } => while_condition.iter().copied().collect(),
        S::Display { items, .. } => items.iter().map(|i| i.expression).collect(),
        S::Message { items, .. } | S::Put { items, .. } | S::Export { items, .. } => {
            pools.exprs(*items).to_vec()
        }
        S::Case { expression, .. } => vec![*expression],
        _ => Vec::new(),
    }
}

/// `NOT a = b` is `NOT (a = b)` in ABL: `NOT` binds looser than a comparison,
/// while the parser reads `(NOT a) = b`.
fn loosen_not(pools: &AstPools, e: ExprId) -> Option<Cmp> {
    let cmp = Cmp::of(&pools.expr(e).kind)?;
    let E::Not(inner_a) = pools.expr(cmp.a).kind else {
        return None;
    };
    Some(Cmp { a: inner_a, ..cmp })
}

// Bound the relations between locals without limiting the value facts.
const TRACKED_LIMIT: usize = 256;
/// The most work the solve of one unit may do (see [`Fact::cost`]). Past it
/// the unit is Unknown.
const WORK_LIMIT: usize = 1_000_000;
/// The most work the search for the sources of the uses of one unit may do,
/// in the same units. It replays the statements on the paths to the uses
/// about once each, as the solve does, with a test per use.
const SEARCH_LIMIT: usize = 2 * WORK_LIMIT;

/// The locals (by folded id), or the fields given by `spans` (by key), that a
/// condition, comparison or loop limit reads.
#[derive(Default)]
struct Tested {
    locals: FxHashSet<FoldedNameId>,
    fields: FxHashSet<String>,
}

impl Tested {
    fn contains(&self, v: &Variable) -> bool {
        match v.folded {
            Some(id) => self.locals.contains(&id),
            None => self.fields.contains(&v.key),
        }
    }
}

fn tested_names<'a>(
    pools: &AstPools,
    table: &FoldedNames,
    statements: impl Iterator<Item = &'a Statement>,
    spans: Option<&FxHashMap<(u32, u32), String>>,
) -> Tested {
    let mut out = Tested::default();
    let mut collect = |e: ExprId| {
        walk(pools, e, &mut |e| {
            let expr = pools.expr(e);
            match (spans, &expr.kind) {
                (Some(spans), E::Identifier(_) | E::FieldAccess { .. }) => {
                    if let Some(key) = spans.get(&(expr.span.start, expr.span.end)) {
                        out.fields.insert(key.clone());
                    }
                }
                (None, E::Identifier(i)) => {
                    out.locals.extend(table.try_id_of(i.name));
                }
                _ => {}
            }
        })
    };
    for s in statements {
        let whole: Vec<ExprId> = match &s.kind {
            S::If { condition, .. } => vec![*condition],
            S::Do {
                from,
                to,
                while_condition,
                ..
            } => [from, to, while_condition]
                .into_iter()
                .flatten()
                .copied()
                .collect(),
            S::Repeat {
                while_condition, ..
            } => while_condition.iter().copied().collect(),
            _ => Vec::new(),
        };
        for e in whole {
            collect(e);
        }
        for e in expressions(pools, s) {
            walk(pools, e, &mut |e| match &pools.expr(e).kind {
                E::Equal(a, b)
                | E::NotEqual(a, b)
                | E::LessThan(a, b)
                | E::LessThanOrEqual(a, b)
                | E::GreaterThan(a, b)
                | E::GreaterThanOrEqual(a, b)
                | E::Begins(a, b)
                | E::Matches(a, b)
                | E::Contains(a, b)
                | E::And(a, b)
                | E::Or(a, b) => {
                    collect(*a);
                    collect(*b);
                }
                E::Not(c) | E::IfThenElse(c, ..) => collect(*c),
                _ => {}
            });
        }
    }
    out
}

/// A statement that cannot change which record a buffer holds.
fn keeps_buffers(pools: &AstPools, s: &Statement) -> bool {
    oxabl_common::test_tally::count("nulls.keeps_buffers");
    matches!(
        s.kind,
        S::Assignment { .. }
            | S::Assign { .. }
            | S::If { .. }
            | S::Do { .. }
            | S::Repeat { .. }
            | S::Display { .. }
            | S::Message { .. }
            | S::Put { .. }
            | S::Export { .. }
            | S::Case { .. }
            | S::Leave(_)
            | S::Next(_)
            | S::VariableDeclaration { .. }
    ) && !expressions(pools, s).into_iter().any(|e| calls(pools, e))
}

fn default_value(t: &TypeSource) -> u8 {
    match t {
        TypeSource::Explicit(
            DataType::Date
            | DataType::DateTime
            | DataType::DateTimeTz
            | DataType::Handle
            | DataType::Rowid
            | DataType::Recid
            | DataType::Class(_)
            | DataType::Generic(_),
        ) => QUESTION,
        TypeSource::Explicit(_) => KNOWN,
        _ => UNKNOWN,
    }
}
fn children<'a>(pools: &'a AstPools, s: &'a Statement, out: &mut Vec<&'a Statement>) {
    out.push(s);
    match &s.kind {
        S::If {
            then_branch,
            else_branch,
            ..
        } => {
            children(pools, pools.stmt(*then_branch), out);
            if let Some(s) = else_branch {
                children(pools, pools.stmt(*s), out);
            }
        }
        S::Block(body)
        | S::VariableDeclarationList(body)
        | S::Do { body, .. }
        | S::Repeat { body, .. }
        | S::ForEach { body, .. }
        | S::Procedure { body, .. }
        | S::Function { body, .. }
        | S::Class { body, .. }
        | S::Interface { body, .. }
        | S::Destructor { body, .. }
        | S::Catch { body, .. }
        | S::Finally { body } => {
            for s in pools.stmt_iter(*body) {
                children(pools, s, out);
            }
        }
        S::Method {
            parameters, body, ..
        }
        | S::Constructor {
            parameters, body, ..
        } => {
            for s in pools.stmt_iter(*parameters).chain(pools.stmt_iter(*body)) {
                children(pools, s, out);
            }
        }
        S::Case {
            when_branches,
            otherwise,
            ..
        } => {
            for b in when_branches {
                for s in pools.stmt_iter(b.body) {
                    children(pools, s, out);
                }
            }
            if let Some(body) = otherwise {
                for s in pools.stmt_iter(*body) {
                    children(pools, s, out);
                }
            }
        }
        S::Label { body, .. } => children(pools, pools.stmt(*body), out),
        S::On {
            kind:
                OnKind::UiEvent {
                    action: OnAction::Block(body),
                    ..
                }
                | OnKind::DbEvent {
                    action: OnAction::Block(body),
                    ..
                },
        } => children(pools, pools.stmt(*body), out),
        S::Property(def) => {
            for s in def
                .get_body
                .iter()
                .chain(def.set_body.iter())
                .chain([&def.get_parameters, &def.set_parameters])
                .flat_map(|list| pools.stmt_iter(*list))
            {
                children(pools, s, out);
            }
        }
        _ => {}
    }
}
/// What each statement of the unit does to the fields: reads and `CREATE`
/// refill the buffer, other writes to the record make its fields Unknown.
fn field_effects(
    p: &Problem<'_>,
    fields: &fields::UnitFields,
    indexed: &FxHashMap<String, usize>,
    scopes: Option<&oxabl_scope::FileScopes>,
) -> FxHashMap<NodeId, Effects> {
    let Some(scopes) = scopes else {
        return FxHashMap::default();
    };
    let mut of_buffer: FxHashMap<BufferId, Vec<usize>> = FxHashMap::default();
    for v in &fields.vars {
        of_buffer.entry(v.buffer).or_default().push(indexed[&v.key]);
    }
    let mut out: FxHashMap<NodeId, Effects> = FxHashMap::default();
    for r in fields.reads.iter().map(|&i| &scopes.reads()[i]) {
        let Some(b) = r.buffer else {
            continue;
        };
        let Some(vars) = of_buffer.get(&b) else {
            continue;
        };
        let fx = out.entry(r.stmt).or_default();
        match r.kind {
            ReadKind::Find | ReadKind::Get => fx.refill.extend(vars),
            ReadKind::For => {
                fx.body_refill.extend(vars);
                fx.done_forget.extend(vars);
            }
            _ => {}
        }
    }
    let mut spans: Vec<(u32, u32, NodeId)> = p
        .statements
        .values()
        .map(|s| (s.span.start, s.span.end, s.id))
        .collect();
    spans.sort_by_key(|&(start, end, _)| (start, std::cmp::Reverse(end)));
    let refs: Vec<_> = fields
        .references
        .iter()
        .map(|&i| &scopes.references()[i])
        .collect();
    let positions: Vec<u32> = refs.iter().map(|r| r.at.start).collect();
    let owners = fields::owners(&spans, &positions);
    for (r, owner) in refs.iter().zip(owners) {
        let Some(id) = owner else {
            continue;
        };
        let fx = out.entry(id).or_default();
        if r.field {
            // `ASSIGN` and `=` are read by the statement transfer.
            let handled = p
                .statements
                .get(&id)
                .is_some_and(|s| matches!(s.kind, S::Assignment { .. } | S::Assign { .. }));
            if r.write.is_some()
                && !handled
                && let Some(&i) = p.field_spans.get(&(r.at.start, r.at.end))
            {
                fx.forget.push(i);
            }
            continue;
        }
        let Some(vars) = of_buffer.get(&r.buffer) else {
            continue;
        };
        match r.write {
            Some(UpdateKind::Create) => fx.refill.extend(vars),
            Some(UpdateKind::ExclusiveRead) if !r.passed && !r.opaque => {}
            Some(_) => fx.forget.extend(vars),
            None if r.passed || r.opaque => fx.forget.extend(vars),
            None => {}
        }
    }
    out
}

impl Problem<'_> {
    /// Whether some local of the unit can be `?` anywhere. A local gets `?`
    /// from its start value, from a `?` literal that a statement reads (the
    /// parser also makes one for an empty argument), or from another local
    /// that has it.
    fn may_hold_question(&self) -> bool {
        if self.variables.iter().any(|v| v.initial & QUESTION != 0) {
            return true;
        }
        let mut found = false;
        for s in self.statements.values() {
            for e in expressions(self.pools, s) {
                walk(self.pools, e, &mut |e| {
                    let kind = &self.pools.expr(e).kind;
                    found |= matches!(kind, E::Literal(Literal::Unknown(_)));
                });
            }
        }
        found
    }
    /// The condition `e` tests, as the atom that says it is true, and whether
    /// it may also be `?` (a logical local).
    fn atom(&self, e: ExprId) -> Option<(usize, bool)> {
        if let Some(i) = self.variable(e) {
            return Fact::flag(self.tracked, i).map(|a| (a, true));
        }
        let key = available_key(self.pools, e, self.available)?;
        let k = lookup(&self.buffers, &key)?;
        Some((Fact::buffer(self.tracked, self.counted.len(), k), false))
    }
    fn forget_buffers(&self, f: &mut Fact) {
        f.drop_atoms_from(Fact::buffer(self.tracked, self.counted.len(), 0));
    }
    fn variable(&self, e: ExprId) -> Option<usize> {
        let expr = self.pools.expr(e);
        if self.fields_only {
            if matches!(expr.kind, E::Identifier(_) | E::FieldAccess { .. }) {
                return self
                    .field_spans
                    .get(&(expr.span.start, expr.span.end))
                    .copied();
            }
            return None;
        }
        if let E::Identifier(i) = &expr.kind {
            self.local(i.name)
        } else {
            None
        }
    }
    /// The index of the local that the program's name `name` spells.
    fn local(&self, name: NameId) -> Option<usize> {
        self.names.get(&self.table.try_id_of(name)?).copied()
    }
    /// The index of the local that `name`, a spelling from the source, names.
    fn local_named(&self, name: &str) -> Option<usize> {
        self.names.get(&self.table.lookup(name)?).copied()
    }
    fn eval(&self, e: ExprId, f: &Fact) -> u8 {
        if f.dead() {
            return 0;
        }
        if loosen_not(self.pools, e).is_some() {
            return UNKNOWN;
        }
        let kind = &self.pools.expr(e).kind;
        match kind {
            E::Literal(Literal::Unknown(_)) => QUESTION,
            E::Literal(_) | E::New { .. } | E::CanFind { .. } => KNOWN,
            E::Identifier(_) | E::FieldAccess { .. } => self
                .variable(e)
                .map_or(UNKNOWN, |i| f.get(i).copied().unwrap_or(UNKNOWN)),
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b) => {
                // A zero divisor (V3, medium) is no source.
                if matches!(kind, E::Divide(..)) && self.number(*b) == Some(0) {
                    return UNKNOWN;
                }
                let (a, b) = (self.eval(*a, f), self.eval(*b, f));
                if a == QUESTION || b == QUESTION {
                    return QUESTION;
                }
                ((a | b) & (QUESTION | OPAQUE)) | ((a & b) & KNOWN)
            }
            E::Negate(a) => self.eval(*a, f),
            E::Equal(..) | E::NotEqual(..) => KNOWN,
            E::IfThenElse(c, a, b) => {
                if let E::Literal(Literal::Boolean(v)) = &self.pools.expr(*c).kind {
                    return self.eval(if v.value { *a } else { *b }, f);
                }
                if self.eval(*c, f) == QUESTION {
                    return self.eval(*b, f);
                }
                let mut yes = f.clone();
                let mut no = f.clone();
                self.narrow(*c, true, &mut yes);
                self.narrow(*c, false, &mut no);
                self.eval(*a, &yes) | self.eval(*b, &no)
            }
            E::FunctionCall { name, arguments } => match builtin(self.pools.ident(*name)) {
                Builtin::Absorbs => KNOWN,
                Builtin::Propagates => {
                    let (maybe, known) = self.pools.exprs(*arguments).iter().fold(
                        (0, KNOWN),
                        |(maybe, known), &a| {
                            let value = self.eval(a, f);
                            (maybe | (value & (QUESTION | OPAQUE)), known & value)
                        },
                    );
                    maybe | (known & KNOWN)
                }
                Builtin::Unknown => UNKNOWN,
            },
            _ => UNKNOWN,
        }
    }
    fn assign(&self, target: ExprId, value: ExprId, f: &mut Fact) {
        self.forget_calls(value, f);
        let value_expr = self.pools.expr(value);
        if self.when_values.contains(&value_expr.id) {
            // The pair may not run: the target keeps the old value or gets the new.
            if let Some(i) = self.variable(target) {
                f.forget(i, UNKNOWN);
            }
            return;
        }
        if let Some(i) = self.variable(target) {
            let result = self.eval(value, f);
            let required = self.required(value, f).unwrap_or_default();
            let preserves = self.propagates_variable(value, i);
            f.write(i, result, required, preserves);
            if let E::Literal(Literal::Boolean(v)) = &value_expr.kind
                && let Some(a) = Fact::flag(self.tracked, i)
            {
                f.assume(a + usize::from(!v.value));
            }
        }
    }
    /// Whether the condition of a choice in `e` reads variable `i`.
    fn chooses_on(&self, e: ExprId, i: usize) -> bool {
        let mut found = false;
        walk(self.pools, e, &mut |e| {
            if let E::IfThenElse(c, ..) = &self.pools.expr(e).kind {
                walk(self.pools, *c, &mut |c| {
                    found |= self.variable(c) == Some(i)
                });
            }
        });
        found
    }

    fn propagates_variable(&self, e: ExprId, i: usize) -> bool {
        if self.variable(e) == Some(i) {
            return true;
        }
        match &self.pools.expr(e).kind {
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b) => self.propagates_variable(*a, i) || self.propagates_variable(*b, i),
            E::Negate(a) => self.propagates_variable(*a, i),
            E::FunctionCall { name, arguments } if propagates(self.pools.ident(*name)) => self
                .pools
                .exprs(*arguments)
                .iter()
                .any(|&a| self.propagates_variable(a, i)),
            _ => false,
        }
    }
    fn required(&self, e: ExprId, f: &Fact) -> Option<Required> {
        if self.eval(e, f) & QUESTION == 0 {
            return None;
        }
        if let Some(i) = self.variable(e) {
            return f.requires.get(i).cloned();
        }
        let mut merged: Option<Required> = None;
        let mut add = |r: Option<Required>| {
            if let Some(r) = r {
                if let Some(m) = &mut merged {
                    m.intersect(&r);
                } else {
                    merged = Some(r);
                }
            }
        };
        match &self.pools.expr(e).kind {
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b) => {
                add(self.required(*a, f));
                add(self.required(*b, f));
            }
            E::Negate(a) => add(self.required(*a, f)),
            E::FunctionCall { name, arguments } if propagates(self.pools.ident(*name)) => {
                for &a in self.pools.exprs(*arguments) {
                    add(self.required(a, f));
                }
            }
            E::IfThenElse(c, a, b) => {
                let mut yes = f.clone();
                let mut no = f.clone();
                self.narrow(*c, true, &mut yes);
                self.narrow(*c, false, &mut no);
                add(self.required(*a, &yes));
                add(self.required(*b, &no));
            }
            _ => {}
        }
        Some(merged.unwrap_or_else(|| f.certain()))
    }
    fn number(&self, e: ExprId) -> Option<i64> {
        match &self.pools.expr(e).kind {
            E::Literal(Literal::Integer(v)) => Some(v.value),
            E::Literal(Literal::Decimal(v)) if v.value.is_zero() => Some(0),
            E::Identifier(_) => self.variable(e).and_then(|i| self.variables[i].constant),
            E::Negate(a) => self.number(*a)?.checked_neg(),
            _ => None,
        }
    }
    fn constant_condition_cmp(&self, cmp: Cmp) -> Option<bool> {
        let Cmp { op, a, b } = cmp;
        let (a, b) = match op {
            CmpOp::LessThan
            | CmpOp::LessThanOrEqual
            | CmpOp::GreaterThan
            | CmpOp::GreaterThanOrEqual
            | CmpOp::Equal
            | CmpOp::NotEqual => (self.number(a)?, self.number(b)?),
            CmpOp::Begins | CmpOp::Matches | CmpOp::Contains => return None,
        };
        Some(match op {
            CmpOp::LessThan => a < b,
            CmpOp::LessThanOrEqual => a <= b,
            CmpOp::GreaterThan => a > b,
            CmpOp::GreaterThanOrEqual => a >= b,
            CmpOp::Equal => a == b,
            _ => a != b,
        })
    }
    fn constant_condition(&self, e: ExprId) -> Option<bool> {
        self.constant_condition_cmp(Cmp::of(&self.pools.expr(e).kind)?)
    }
    fn prove_known(&self, e: ExprId, strong: bool, f: &mut Fact) {
        if f.dead() {
            return;
        }
        if self.eval(e, f) == QUESTION {
            f.fill(0);
            return;
        }
        if let Some(i) = self.variable(e) {
            f.known(i, strong);
            return;
        }
        match &self.pools.expr(e).kind {
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b) => {
                self.prove_known(*a, strong, f);
                self.prove_known(*b, strong, f);
            }
            E::Negate(a) => self.prove_known(*a, strong, f),
            E::FunctionCall { name, arguments } if propagates(self.pools.ident(*name)) => {
                for &a in self.pools.exprs(*arguments) {
                    self.prove_known(a, strong, f);
                }
            }
            _ => {}
        }
    }
    fn nullable_variable(&self, e: ExprId) -> Option<usize> {
        if let Some(i) = self.variable(e) {
            return Some(i);
        }
        if let E::FunctionCall { name, arguments } = &self.pools.expr(e).kind {
            let args = self.pools.exprs(*arguments);
            let n = self.pools.ident(*name);
            if args.len() == 1
                && (n.eq_ignore_ascii_case("NUM-ENTRIES") || n.eq_ignore_ascii_case("LENGTH"))
            {
                return self.nullable_variable(args[0]);
            }
        }
        None
    }
    fn required_question(&self, e: ExprId, f: &Fact, r: &Required) -> bool {
        if loosen_not(self.pools, e).is_some() {
            return false;
        }
        if let Some(i) = self.variable(e) {
            return f[i] == QUESTION || r.contains(i);
        }
        match &self.pools.expr(e).kind {
            E::Literal(Literal::Unknown(_)) => true,
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b) => {
                self.required_question(*a, f, r) || self.required_question(*b, f, r)
            }
            E::Negate(a) => self.required_question(*a, f, r),
            E::FunctionCall { name, arguments } if propagates(self.pools.ident(*name)) => self
                .pools
                .exprs(*arguments)
                .iter()
                .any(|&a| self.required_question(a, f, r)),
            _ => self.eval(e, f) == QUESTION,
        }
    }
    fn truth_cmp(&self, cmp: Cmp, f: &Fact, r: &Required) -> u8 {
        if let Some(value) = self.constant_condition_cmp(cmp) {
            return if value { 1 } else { 2 };
        }
        let Cmp { op, a, b } = cmp;
        match op {
            CmpOp::Equal | CmpOp::NotEqual => {
                let (aq, bq) = (
                    self.required_question(a, f, r),
                    self.required_question(b, f, r),
                );
                let result = if aq && bq {
                    Some(true)
                } else if (aq && self.eval(b, f) == KNOWN) || (bq && self.eval(a, f) == KNOWN) {
                    Some(false)
                } else {
                    None
                };
                result.map_or(3, |v| if v == (op == CmpOp::Equal) { 1 } else { 2 })
            }
            CmpOp::LessThan
            | CmpOp::LessThanOrEqual
            | CmpOp::GreaterThan
            | CmpOp::GreaterThanOrEqual
            | CmpOp::Begins
            | CmpOp::Matches => {
                if self.required_question(a, f, r) || self.required_question(b, f, r) {
                    4
                } else {
                    7
                }
            }
            CmpOp::Contains => 7,
        }
    }
    // Possible logical values: yes=1, no=2, ?=4. These only remove sources.
    fn truth(&self, e: ExprId, f: &Fact, r: &Required) -> u8 {
        if let Some(cmp) = loosen_not(self.pools, e) {
            let inner = self.truth_cmp(cmp, f, r);
            return ((inner & 1) << 1) | ((inner & 2) >> 1) | (inner & 4);
        }
        if let Some(value) = self.constant_condition(e) {
            return if value { 1 } else { 2 };
        }
        if let Some((a, flag)) = self.atom(e) {
            let held = |x: usize| r.contains(x) || f.held.contains(x);
            let known = if held(a) {
                1
            } else if held(a + 1) {
                6
            } else {
                7
            };
            if !flag {
                return known & 3;
            }
            let base = if self.required_question(e, f, r) {
                4
            } else {
                7
            };
            return known & base;
        }
        let kind = &self.pools.expr(e).kind;
        // `CONTAINS` is not a comparison here: it takes the default below.
        if let Some(cmp) = Cmp::of(kind).filter(|cmp| cmp.op != CmpOp::Contains) {
            return self.truth_cmp(cmp, f, r);
        }
        match kind {
            E::Literal(Literal::Boolean(v)) => {
                if v.value {
                    1
                } else {
                    2
                }
            }
            E::Literal(Literal::Unknown(_)) => 4,
            E::Not(a) => {
                let a = self.truth(*a, f, r);
                ((a & 1) << 1) | ((a & 2) >> 1) | (a & 4)
            }
            E::And(a, b) | E::Or(a, b) => {
                let (a, b) = (self.truth(*a, f, r), self.truth(*b, f, r));
                let mut out = 0;
                for x in [1, 2, 4] {
                    for y in [1, 2, 4] {
                        if a & x == 0 || b & y == 0 {
                            continue;
                        }
                        out |= if matches!(kind, E::And(..)) {
                            if x == 2 || y == 2 {
                                2
                            } else if x == 1 && y == 1 {
                                1
                            } else {
                                4
                            }
                        } else if x == 1 || y == 1 {
                            1
                        } else if x == 2 && y == 2 {
                            2
                        } else {
                            4
                        };
                    }
                }
                out
            }
            _ => {
                if self.required_question(e, f, r) {
                    4
                } else {
                    7
                }
            }
        }
    }
    fn filter_sources_by(
        &self,
        yes: bool,
        f: &mut Fact,
        eval_truth: impl Fn(&Fact, &Required) -> u8,
    ) {
        let wanted = if yes { 1 } else { 2 | 4 };
        if eval_truth(f, &Required::new()) & wanted == 0 {
            f.fill(0);
            return;
        }
        let cut: Vec<usize> = f
            .requires
            .iter()
            .filter(|(_, r)| eval_truth(f, r) & wanted == 0)
            .map(|(&i, _)| i)
            .collect();
        for i in cut {
            f.drop_source(i);
            if f.dead() {
                return;
            }
        }
    }
    fn filter_sources(&self, c: ExprId, yes: bool, f: &mut Fact) {
        self.filter_sources_by(yes, f, |f, r| self.truth(c, f, r));
    }
    fn narrow(&self, e: ExprId, yes: bool, f: &mut Fact) {
        self.narrow_with(e, yes, true, f);
    }
    fn narrow_cmp_body(&self, cmp: Cmp, yes: bool, strong: bool, f: &mut Fact) {
        let Cmp { op, a, b } = cmp;
        match op {
            op if yes && op.needs_known_operands() => {
                self.prove_known(a, strong, f);
                self.prove_known(b, strong, f);
            }
            CmpOp::Equal | CmpOp::NotEqual => {
                let equal = (op == CmpOp::Equal) == yes;
                let var = if matches!(self.pools.expr(a).kind, E::Literal(Literal::Unknown(_))) {
                    self.nullable_variable(b)
                } else if matches!(self.pools.expr(b).kind, E::Literal(Literal::Unknown(_))) {
                    self.nullable_variable(a)
                } else {
                    None
                };
                // A field equal to a known value is not `?`.
                if self.fields_only && var.is_none() && equal {
                    for (x, y) in [(a, b), (b, a)] {
                        if let Some(i) = self.nullable_variable(x)
                            && self.eval(y, f) == KNOWN
                        {
                            f.known(i, false);
                        }
                    }
                }
                if var.is_none()
                    && let (Some(a), Some(b)) =
                        (self.nullable_variable(a), self.nullable_variable(b))
                    && equal
                {
                    f.link(a, b);
                    if f[a] == KNOWN {
                        f.known(b, false);
                    } else if f[a] == QUESTION {
                        f.question(b, false);
                    }
                    if !f.dead() {
                        if f[b] == KNOWN {
                            f.known(a, false);
                        } else if f[b] == QUESTION {
                            f.question(a, false);
                        }
                    }
                }
                if let Some(i) = var {
                    if equal {
                        if f[i] & (QUESTION | OPAQUE) != 0 {
                            f.question(i, strong);
                        } else {
                            f.fill(0);
                        }
                    } else {
                        f.known(i, strong);
                    }
                }
            }
            _ => {}
        }
    }
    fn narrow_cmp(&self, cmp: Cmp, yes: bool, strong: bool, f: &mut Fact) {
        if f.dead() {
            return;
        }
        if self
            .constant_condition_cmp(cmp)
            .is_some_and(|value| value != yes)
        {
            f.fill(0);
            return;
        }
        self.filter_sources_by(yes, f, |f, r| self.truth_cmp(cmp, f, r));
        if f.dead() {
            return;
        }
        self.narrow_cmp_body(cmp, yes, strong, f);
        if f.dead() {
            f.fill(0);
        }
    }
    /// Narrow `f` by `e` being `yes`. A weak narrowing only removes values:
    /// it never turns an Unknown local into a known one or into a source.
    /// Narrowing that depends on the fact must be weak to stay monotone.
    fn narrow_with(&self, e: ExprId, yes: bool, strong: bool, f: &mut Fact) {
        if f.dead() {
            return;
        }
        if let Some(cmp) = loosen_not(self.pools, e) {
            self.filter_sources(e, yes, f);
            if f.dead() {
                return;
            }
            self.narrow_cmp(cmp, !yes, strong, f);
            return;
        }
        if self.constant_condition(e).is_some_and(|value| value != yes) {
            f.fill(0);
            return;
        }
        self.filter_sources(e, yes, f);
        if f.dead() {
            return;
        }
        if let Some((a, _)) = self.atom(e) {
            f.assume(if yes { a } else { a + 1 });
        }
        let kind = &self.pools.expr(e).kind;
        match kind {
            E::Literal(Literal::Boolean(v)) if v.value != yes => f.fill(0),
            E::Literal(Literal::Unknown(_)) if yes => f.fill(0),
            // `narrow_cmp_body` does nothing for `CONTAINS`.
            _ if let Some(cmp) = Cmp::of(kind) => self.narrow_cmp_body(cmp, yes, strong, f),
            E::Identifier(_) | E::FieldAccess { .. } if yes => {
                if let Some(i) = self.variable(e) {
                    if f[i] == QUESTION {
                        f.fill(0);
                    } else {
                        f.known(i, strong);
                    }
                }
            }
            E::And(a, b) if yes => {
                self.narrow_with(*a, true, strong, f);
                self.narrow_with(*b, true, strong, f);
            }
            E::Or(a, b) if !yes => {
                self.narrow_with(*a, false, strong, f);
                self.narrow_with(*b, false, strong, f);
            }
            // A false AND with one side true: the other is false (OR dually).
            E::And(a, b) | E::Or(a, b) => {
                let side = if yes { 2 } else { 1 };
                let a_decided = self.truth(*a, f, &Required::new()) == side;
                let b_decided = self.truth(*b, f, &Required::new()) == side;
                if a_decided {
                    self.narrow_with(*b, yes, false, f);
                }
                if b_decided {
                    self.narrow_with(*a, yes, false, f);
                }
            }
            E::Not(a) => self.narrow_with(*a, !yes, strong, f),
            _ => {}
        }
        if f.dead() {
            f.fill(0);
        }
    }
    fn condition(&self, s: &Statement) -> Option<ExprId> {
        match &s.kind {
            S::If { condition, .. } => Some(*condition),
            S::Do {
                while_condition, ..
            }
            | S::Repeat {
                while_condition, ..
            } => *while_condition,
            _ => None,
        }
    }
    fn forget_calls(&self, e: ExprId, f: &mut Fact) {
        if f.dead() {
            return;
        }
        match &self.pools.expr(e).kind {
            E::FunctionCall { name, arguments } => {
                let pure = builtin(self.pools.ident(*name)) != Builtin::Unknown;
                if !pure {
                    for &i in &self.call_writes {
                        f.forget(i, UNKNOWN);
                    }
                }
                for &a in self.pools.exprs(*arguments) {
                    self.forget_calls(a, f);
                    if !pure && let Some(i) = self.variable(a) {
                        f.forget(i, UNKNOWN);
                    }
                }
            }
            E::MethodCall {
                object, arguments, ..
            } => {
                self.forget_calls(*object, f);
                self.forget_unseen_call(*arguments, f);
            }
            E::New { arguments, .. } => self.forget_unseen_call(*arguments, f),
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b)
            | E::Equal(a, b)
            | E::NotEqual(a, b)
            | E::LessThan(a, b)
            | E::LessThanOrEqual(a, b)
            | E::GreaterThan(a, b)
            | E::GreaterThanOrEqual(a, b)
            | E::Begins(a, b)
            | E::Matches(a, b)
            | E::Contains(a, b)
            | E::And(a, b)
            | E::Or(a, b) => {
                self.forget_calls(*a, f);
                self.forget_calls(*b, f);
            }
            E::Negate(a)
            | E::Not(a)
            | E::MemberAccess { object: a, .. }
            | E::FieldAccess { qualifier: a, .. } => self.forget_calls(*a, f),
            E::IfThenElse(c, a, b) => {
                self.forget_calls(*c, f);
                self.forget_calls(*a, f);
                self.forget_calls(*b, f);
            }
            _ => {}
        }
    }
    /// A method or a constructor may write its arguments and the locals that other units write.
    fn forget_unseen_call(&self, arguments: ExprList, f: &mut Fact) {
        self.forget_call_writes(f);
        for &a in self.pools.exprs(arguments) {
            self.forget_calls(a, f);
            if let Some(i) = self.variable(a) {
                f.forget(i, UNKNOWN);
            }
        }
    }
    fn forget_call_writes(&self, f: &mut Fact) {
        for &i in &self.call_writes {
            f.forget(i, UNKNOWN);
        }
    }
    fn step(&self, s: &Statement, f: &mut Fact) {
        if f.dead() {
            return;
        }
        if !self.keeping_buffers.contains(&s.id) {
            self.forget_buffers(f);
        }
        if let Some(c) = self.condition(s) {
            self.forget_calls(c, f);
        }
        match &s.kind {
            S::Assignment { target, value } => self.assign(*target, *value, f),
            S::Assign { assignments } => {
                for a in self.pools.assigns(*assignments) {
                    self.assign(a.target, a.value, f);
                }
            }
            S::Do {
                loop_var: Some(name),
                ..
            } => {
                if let Some(i) = self.local(name.name) {
                    f.forget(i, UNKNOWN);
                }
            }
            S::Repeat { .. } => {
                if let Some(i) = self
                    .repeat_vars
                    .get(&s.id)
                    .and_then(|n| self.local_named(n))
                {
                    f.forget(i, UNKNOWN);
                }
            }
            S::Import { targets, .. } | S::Update { targets, .. } | S::Set { targets, .. } => {
                // Input runs the triggers of the frame.
                if !matches!(s.kind, S::Import { .. }) {
                    self.forget_call_writes(f);
                }
                for &target in self.pools.exprs(*targets) {
                    if let Some(i) = self.variable(target) {
                        f.forget(i, UNKNOWN);
                    }
                }
            }
            S::Close {
                status: Some(target),
                ..
            }
            | S::Operands {
                write: Some(target),
                ..
            } => {
                if let Some(i) = self.variable(*target) {
                    f.forget(i, UNKNOWN);
                }
            }
            S::CopyLob {
                target,
                target_file: false,
                ..
            } => {
                if let Some(i) = self.variable(*target) {
                    f.forget(i, UNKNOWN);
                }
            }
            // These run triggers, which may write the locals other units write.
            S::WaitFor { .. } | S::Apply { .. } | S::Enable { .. } | S::PromptFor { .. } => {
                self.forget_call_writes(f)
            }
            S::Publish { arguments, .. } => {
                self.forget_call_writes(f);
                for a in self.pools.run_args(*arguments) {
                    self.forget_calls(a.expression, f);
                    if a.direction != ParameterDirection::Input
                        && let Some(i) = self.variable(a.expression)
                    {
                        f.forget(i, UNKNOWN);
                    }
                }
            }
            S::Message {
                items, set_targets, ..
            } => {
                for &e in self.pools.exprs(*items) {
                    self.forget_calls(e, f);
                }
                for target in set_targets {
                    if let Some(i) = self.local(target.name) {
                        f.forget(i, UNKNOWN);
                    }
                }
            }
            // An unseen callee may change variables passed by reference.
            S::Run { arguments, .. } => {
                self.forget_call_writes(f);
                for a in self.pools.run_args(*arguments) {
                    self.forget_calls(a.expression, f);
                    if a.direction != ParameterDirection::Input
                        && let Some(i) = self.variable(a.expression)
                    {
                        f.forget(i, UNKNOWN);
                    }
                }
            }
            S::ExpressionStatement(e) => self.forget_calls(*e, f),
            S::Display { items, .. } => {
                for i in items {
                    self.forget_calls(i.expression, f);
                }
            }
            S::Put { items, .. } | S::Export { items, .. } => {
                for &e in self.pools.exprs(*items) {
                    self.forget_calls(e, f);
                }
            }
            _ => {}
        }
        self.field_effects(s, f);
    }
    /// What the statement does to the fields of the buffers it names: a
    /// refilled buffer may hold `?` again, and the criteria of a `FIND` hold
    /// of the record it found.
    fn field_effects(&self, s: &Statement, f: &mut Fact) {
        if !self.fields_only || f.dead() {
            return;
        }
        if let Some(fx) = self.effects.get(&s.id) {
            for &i in &fx.forget {
                f.forget(i, UNKNOWN);
            }
            for &i in &fx.refill {
                f.write(i, FIELD, Required::new(), false);
            }
        }
        if let S::Find {
            where_clause: Some(w),
            ..
        } = &s.kind
        {
            self.narrow(*w, true, f);
        }
    }
    fn use_var(
        &self,
        e: ExprId,
        f: &Fact,
        unit: UnitId,
        propagation: bool,
        out: &mut Vec<ValueUse>,
    ) {
        if f.dead() {
            return;
        }
        if let Some(i) = self.variable(e)
            && f[i] & QUESTION != 0
        {
            out.push(ValueUse {
                unit,
                at: self.pools.expr(e).span,
                name: self.variables[i].name.clone(),
                propagation,
                sources: None,
            });
        }
    }
    fn sinks(&self, e: ExprId, f: &Fact, unit: UnitId, stored: bool, out: &mut Vec<ValueUse>) {
        self.sinks_under(e, f, unit, stored, &[], out);
    }
    /// Narrow `f` by `c`, then again by the enclosing conditions: an outer
    /// `A AND B` known false decides `B` once an inner test proves `A`.
    fn narrow_under(&self, c: ExprId, yes: bool, outer: &[(ExprId, bool)], f: &mut Fact) {
        self.narrow(c, yes, f);
        for &(c, yes) in outer {
            self.narrow(c, yes, f);
        }
    }
    fn sinks_under(
        &self,
        e: ExprId,
        f: &Fact,
        unit: UnitId,
        stored: bool,
        outer: &[(ExprId, bool)],
        out: &mut Vec<ValueUse>,
    ) {
        if let Some(cmp) = loosen_not(self.pools, e) {
            if cmp.op.needs_known_operands() {
                self.operands(cmp.a, f, unit, false, out);
                self.operands(cmp.b, f, unit, false, out);
            }
            return;
        }
        let kind = &self.pools.expr(e).kind;
        match kind {
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b) => {
                if stored {
                    self.operands(*a, f, unit, true, out);
                    self.operands(*b, f, unit, true, out);
                }
                self.sinks_under(*a, f, unit, stored, outer, out);
                self.sinks_under(*b, f, unit, stored, outer, out);
            }
            E::Negate(a) => {
                if stored {
                    self.operands(*a, f, unit, true, out);
                }
                self.sinks_under(*a, f, unit, stored, outer, out);
            }
            _ if let Some(cmp) = Cmp::of(kind).filter(|cmp| cmp.op.needs_known_operands()) => {
                self.operands(cmp.a, f, unit, false, out);
                self.operands(cmp.b, f, unit, false, out);
            }
            E::And(a, b) | E::Or(a, b) => {
                let and = matches!(kind, E::And(..));
                let mut inner = outer.to_vec();
                for (side, other) in [(*a, *b), (*b, *a)] {
                    let mut narrowed = f.clone();
                    self.narrow_under(other, and, outer, &mut narrowed);
                    inner.push((other, and));
                    self.sinks_under(side, &narrowed, unit, false, &inner, out);
                    inner.pop();
                }
            }
            E::Not(a) => self.sinks_under(*a, f, unit, false, outer, out),
            E::IfThenElse(c, a, b) => {
                self.sinks_under(*c, f, unit, false, outer, out);
                let mut inner = outer.to_vec();
                for (branch, yes) in [(*a, true), (*b, false)] {
                    let mut narrowed = f.clone();
                    self.narrow_under(*c, yes, outer, &mut narrowed);
                    inner.push((*c, yes));
                    self.sinks_under(branch, &narrowed, unit, stored, &inner, out);
                    inner.pop();
                }
            }
            E::FunctionCall { name, arguments } if propagates(self.pools.ident(*name)) => {
                for &a in self.pools.exprs(*arguments) {
                    self.sinks_under(a, f, unit, stored, outer, out);
                }
            }
            _ => {}
        }
    }
    fn operands(&self, e: ExprId, f: &Fact, unit: UnitId, p: bool, out: &mut Vec<ValueUse>) {
        self.use_var(e, f, unit, p, out);
        match &self.pools.expr(e).kind {
            E::Add(a, b)
            | E::Minus(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b)
            | E::Modulo(a, b) => {
                self.operands(*a, f, unit, p, out);
                self.operands(*b, f, unit, p, out);
            }
            E::Negate(a) => self.operands(*a, f, unit, p, out),
            E::FunctionCall { name, arguments } if propagates(self.pools.ident(*name)) => {
                for &a in self.pools.exprs(*arguments) {
                    self.operands(a, f, unit, p, out);
                }
            }
            _ => {}
        }
    }
}
impl Analysis for Problem<'_> {
    type Fact = Fact;
    fn direction(&self) -> Direction {
        Direction::Forward
    }
    fn initial(&self, _: &Cfg) -> Fact {
        Fact::new(vec![0; self.variables.len()], self.tracked)
    }
    fn boundary(&self, _: &Cfg) -> Fact {
        Fact::new(
            self.variables.iter().map(|v| v.initial).collect(),
            self.tracked,
        )
    }
    fn join(&self, a: &mut Fact, b: &Fact) {
        a.join(b);
    }
    fn fact_cost(&self, f: &Fact) -> usize {
        f.cost()
    }
    /// Any live fact is Unknown in every local after a raise, with no source
    /// and no condition: see [`Problem::edge_step`].
    fn discards(&self, e: &Edge, f: &Fact) -> bool {
        matches!(e.kind, EdgeKind::Raise(_)) && !f.dead()
    }
    /// A dead fact stays dead over an edge, except where a loop header writes
    /// the fields of its buffers: see [`Problem::field_edge`].
    fn unreached(&self, c: &Cfg, e: &Edge, f: &Fact) -> bool {
        f.dead() && !(self.fields_only && c.node(e.from).kind == NodeKind::Head)
    }
    fn transfer(&self, c: &Cfg, n: NodeIx, f: &mut Fact) {
        if !matches!(c.node(n).kind, NodeKind::Stmt | NodeKind::Head) {
            return;
        }
        let span = c.node(n).span;
        let hidden = self.elided.partition_point(|&at| at < span.start);
        if c.node(n).opaque.is_some()
            || c.node(n).undoes.is_some()
            || self.elided.get(hidden).is_some_and(|&at| at < span.end)
        {
            if !f.dead() {
                f.fill(UNKNOWN);
            }
            return;
        }
        match c.node(n).stmt.and_then(|id| self.statements.get(&id)) {
            Some(s) => self.step(s, f),
            None => self.forget_buffers(f),
        }
    }
    fn transfer_edge(&self, c: &Cfg, n: NodeIx, e: &Edge, f: &mut Fact) {
        self.edge_step(c, n, e, f);
        if f.dead() {
            return;
        }
        // A counted loop whose body runs leaves only after an iteration: the
        // sources that only entering paths carry are gone at its exit.
        if let Some(&j) = self.counted.get(&n)
            && e.kind == EdgeKind::LoopDone
        {
            f.drop_marked(Fact::fresh(self.tracked, j));
        }
        if let Some(&j) = self.counted.get(&e.to) {
            let a = Fact::fresh(self.tracked, j);
            if matches!(
                e.kind,
                EdgeKind::LoopBack | EdgeKind::Next | EdgeKind::Retry
            ) {
                f.unmark_sources(a);
            } else {
                f.mark_sources(a);
            }
        }
    }
}

impl Problem<'_> {
    /// A `FOR` header fills its buffers on the way into its body, and the
    /// `WHERE` of a `FOR EACH` holds of the record it selects. Leaving the
    /// loop leaves no record.
    fn field_edge(&self, s: &Statement, kind: EdgeKind, f: &mut Fact) {
        let fx = self.effects.get(&s.id);
        match kind {
            EdgeKind::LoopBody | EdgeKind::Normal => {
                for &i in fx.iter().flat_map(|fx| &fx.body_refill) {
                    f.write(i, FIELD, Required::new(), false);
                }
                if let S::ForEach {
                    where_clause: Some(w),
                    ..
                } = &s.kind
                {
                    self.narrow(*w, true, f);
                }
            }
            EdgeKind::LoopDone => {
                for &i in fx.iter().flat_map(|fx| &fx.done_forget) {
                    f.forget(i, UNKNOWN);
                }
            }
            _ => {}
        }
    }
    /// `DO v = a TO b [BY k]` with constant bounds that run the body, and no
    /// `WHILE`.
    fn runs_body(&self, s: &Statement) -> bool {
        let S::Do {
            loop_var: Some(_),
            from: Some(from),
            to: Some(to),
            by,
            while_condition: None,
            ..
        } = &s.kind
        else {
            return false;
        };
        let (Some(from), Some(to)) = (self.number(*from), self.number(*to)) else {
            return false;
        };
        match by.map(|b| self.number(b)) {
            None => from <= to,
            Some(Some(k)) if k > 0 => from <= to,
            Some(Some(k)) if k < 0 => from >= to,
            _ => false,
        }
    }
    fn edge_step(&self, c: &Cfg, n: NodeIx, e: &Edge, f: &mut Fact) {
        if matches!(e.kind, EdgeKind::Raise(_)) {
            if !f.dead() {
                f.fill(UNKNOWN);
            }
            return;
        }
        self.transfer(c, n, f);
        if !matches!(c.node(n).kind, NodeKind::Stmt | NodeKind::Head) {
            return;
        }
        let span = c.node(n).span;
        let hidden = self.elided.partition_point(|&at| at < span.start);
        if c.node(n).opaque.is_some()
            || c.node(n).undoes.is_some()
            || self.elided.get(hidden).is_some_and(|&at| at < span.end)
        {
            if !f.dead() {
                f.fill(UNKNOWN);
            }
            return;
        }
        let Some(s) = c.node(n).stmt.and_then(|id| self.statements.get(&id)) else {
            return;
        };
        if self.fields_only && c.node(n).kind == NodeKind::Head {
            self.field_edge(s, e.kind, f);
            if f.dead() {
                return;
            }
        }
        // A `?` limit ends a counted loop at once (V6, V8); this only removes sources.
        if let (
            EdgeKind::LoopBody,
            S::Do {
                from, to: Some(to), ..
            },
        ) = (e.kind, &s.kind)
        {
            if let Some(from) = from {
                self.prove_known(*from, true, f);
            }
            self.prove_known(*to, true, f);
        }
        if let Some(cond) = self.condition(s) {
            match e.kind {
                EdgeKind::True | EdgeKind::LoopBody => self.narrow(cond, true, f),
                EdgeKind::False => self.narrow(cond, false, f),
                EdgeKind::LoopDone if !matches!(s.kind, S::Do { to: Some(_), .. }) => {
                    self.narrow(cond, false, f)
                }
                _ => {}
            }
        }
    }
}

impl Problem<'_> {
    /// The uses statement `s` makes, judged against the fact `f` before it.
    fn statement_uses(&self, s: &Statement, f: &Fact, unit: UnitId, out: &mut Vec<ValueUse>) {
        if let Some(c) = self.condition(s) {
            self.use_var(c, f, unit, false, out);
            self.sinks(c, f, unit, false, out);
        }
        match &s.kind {
            S::Assignment { value, .. } => self.sinks(*value, f, unit, true, out),
            S::Assign { assignments } => {
                let mut f = f.clone();
                for a in self.pools.assigns(*assignments) {
                    if !self.when_values.contains(&self.pools.expr(a.value).id) {
                        self.sinks(a.value, &f, unit, true, out);
                    }
                    self.assign(a.target, a.value, &mut f);
                }
            }
            S::Display {
                items,
                widget_options,
                ..
            } => {
                for &e in self.pools.exprs(*widget_options) {
                    self.sinks(e, f, unit, true, out);
                }
                for i in items {
                    match i.when_condition {
                        Some(w) if self.fields_only => {
                            let mut shown = f.clone();
                            self.narrow(w, true, &mut shown);
                            self.sinks(i.expression, &shown, unit, true, out);
                        }
                        _ => self.sinks(i.expression, f, unit, true, out),
                    }
                }
            }
            S::Message { items, .. } | S::Put { items, .. } | S::Export { items, .. } => {
                for &e in self.pools.exprs(*items) {
                    self.sinks(e, f, unit, true, out);
                }
            }
            _ => {}
        }
    }

    /// The variable a use reads.
    fn used_variable(&self, u: &ValueUse) -> Option<usize> {
        if self.fields_only {
            self.field_spans.get(&(u.at.start, u.at.end)).copied()
        } else {
            self.local_named(&u.name)
        }
    }

    /// Fill [`ValueUse::sources`] for the uses of `uses`, the uses of one
    /// unit, that [`first_uses`] selects; `nodes` gives the node of each.
    /// Returns the sort keys of the uses it searched for.
    fn add_sources(
        &self,
        cfg: &Cfg,
        solution: &Entries<Fact>,
        reachable: &BitSet,
        uses: &mut [ValueUse],
        nodes: &[NodeIx],
    ) -> Vec<UseKey> {
        // The selection of `FileNulls::first_values`, over the order the
        // uses end up in.
        let mut sorted: Vec<&ValueUse> = uses.iter().collect();
        sorted.sort_by_key(|u| use_key(u));
        let selected: FxHashSet<UseKey> = first_uses(sorted).map(use_key).collect();
        // One use can sit in several nodes (the copies of a `FINALLY` block).
        let mut order: Vec<(UseKey, usize, Vec<NodeIx>)> = Vec::new();
        for (u, &n) in uses.iter().zip(nodes) {
            let key = use_key(u);
            if !selected.contains(&key) {
                continue;
            }
            let Some(i) = self.used_variable(u) else {
                continue;
            };
            match order.iter_mut().find(|(k, ..)| *k == key) {
                Some((.., at)) if !at.contains(&n) => at.push(n),
                Some(_) => {}
                None => order.push((key, i, vec![n])),
            }
        }
        let mut walk = Walk {
            cfg,
            solution,
            reachable,
            after: vec![None; cfg.edges().len()],
            writes: vec![None; cfg.node_count()],
            seen: BitSet::new_empty(cfg.node_count()),
            touched: Vec::new(),
            budget: SEARCH_LIMIT,
        };
        let mut answers = FxHashMap::default();
        for (key, i, nodes) in &order {
            let mut all = Some(Vec::new());
            for &n in nodes {
                match (self.sources(&mut walk, n, *i, *key), &mut all) {
                    (Some(found), Some(all)) => all.extend(found),
                    _ => {
                        all = None;
                        break;
                    }
                }
            }
            if let Some(all) = &mut all {
                all.sort_by_key(|s| (s.at.start, s.at.end));
                all.dedup();
            }
            answers.insert(*key, all);
        }
        for u in uses.iter_mut() {
            if let Some(found) = answers.get(&use_key(u)) {
                u.sources = found.clone();
            }
        }
        order.into_iter().map(|(key, ..)| key).collect()
    }

    /// Where the `?` of variable `i` read at `at` before node `n` may come
    /// from: the writes before it in the same statement, and a backward walk
    /// over the edges that carry it, which stops at each step that gives it.
    /// `None` when the walk cannot account for the `?` or its budget is spent.
    fn sources(
        &self,
        walk: &mut Walk<'_>,
        n: NodeIx,
        i: usize,
        key: UseKey,
    ) -> Option<Vec<ValueSource>> {
        let at = Span {
            start: key.0,
            end: key.1,
        };
        let before = walk.solution.before(n);
        if before.dead() {
            return None;
        }
        let mut found = Vec::new();
        let node = walk.cfg.node(n);
        let s = node.stmt.and_then(|id| self.statements.get(&id))?;
        // A use in pair `k` of an `ASSIGN` reads what the pairs before it left.
        let pair = match &s.kind {
            S::Assign { assignments } => self.pools.assigns(*assignments).iter().position(|a| {
                let span = self.pools.expr(a.value).span;
                span.start <= at.start && at.end <= span.end
            }),
            _ => None,
        };
        if let Some(k) = pair {
            let writes = self.writes(walk, n)?;
            let earlier = writes.iter().filter(|w| w.pair.is_some_and(|p| p < k));
            if !carried(earlier, i, &mut found) {
                // An earlier pair replaced the value: it is the whole cause,
                // and a pair that gave no `?` explains nothing.
                return (!found.is_empty()).then_some(found);
            }
        }
        // The statement may make the value `?` itself, by a test it narrows
        // the use under: the use stays when the `?` from before is gone.
        let before = walk.solution.before(n);
        let mut probe = before.clone();
        if before[i] & QUESTION != 0 {
            walk.budget = walk
                .budget
                .checked_sub(before.cost() * self.width(walk.cfg, n))?;
            probe.drop_source(i);
        }
        let mut again = Vec::new();
        if !probe.dead() {
            self.statement_uses(s, &probe, walk.cfg.id(), &mut again);
        }
        if again.iter().any(|u| use_key(u) == key) && found.is_empty() {
            found.push(self.source_at(walk.cfg, n, Some(at))?);
        }
        if before[i] & QUESTION == 0 {
            return (!found.is_empty()).then_some(found);
        }
        for &t in &walk.touched {
            walk.seen.remove(t);
        }
        walk.touched.clear();
        walk.seen.insert(n.index());
        walk.touched.push(n.index());
        let mut stack = vec![n];
        while let Some(s) = stack.pop() {
            if s == walk.cfg.entry() && walk.solution.before(s)[i] & QUESTION != 0 {
                let v = &self.variables[i];
                if let Some(at) = v.declared {
                    found.push(ValueSource {
                        at,
                        kind: ValueSourceKind::Declaration,
                    });
                } else if let Some(at) = v.entry {
                    found.push(ValueSource {
                        at,
                        kind: ValueSourceKind::UnitStart,
                    });
                }
                // Otherwise the buffer holds no record when the unit starts:
                // a read raises an error, it does not give `?`.
            }
            let cfg = walk.cfg;
            for (index, e) in cfg.predecessors_indexed(s) {
                let from = e.from;
                let before = walk.solution.before(from);
                if !walk.reachable.contains(from.index()) || before.dead() {
                    continue;
                }
                walk.budget = walk.budget.checked_sub(1)?;
                if self.after(walk, index, e)?[i] & QUESTION == 0 {
                    continue;
                }
                let was = walk.solution.before(from)[i] & QUESTION != 0;
                let mut gives = Vec::new();
                self.writes(walk, from)?;
                let refills = self.head_refills(cfg, e);
                let writes = walk.writes[from.index()].as_deref().unwrap_or_default();
                walk.budget = walk.budget.checked_sub(writes.len() + refills.len())?;
                let written = writes.iter().chain(&refills).any(|w| w.var == i);
                let carries = if written {
                    carried(writes.iter().chain(&refills), i, &mut gives) && was
                } else {
                    was
                };
                // A test may also give `?` on this edge by itself, from a value
                // it did not know: the `?` stays when the one from before goes.
                let tested = !written
                    && (!was
                        || self.tests(cfg, from, i) && {
                            let before = walk.solution.before(from);
                            walk.budget = walk.budget.checked_sub(before.cost())?;
                            let mut probe = before.clone();
                            probe.drop_source(i);
                            !probe.dead() && {
                                self.transfer_edge(cfg, from, e, &mut probe);
                                !probe.dead() && probe[i] & QUESTION != 0
                            }
                        });
                if tested {
                    gives.push(self.source_at(cfg, from, None)?);
                }
                if gives.is_empty() && !carries {
                    // The model gives `?` here for a reason this walk does
                    // not see: no answer rather than a partial one.
                    return None;
                }
                found.extend(gives);
                if carries && walk.seen.insert(from.index()) {
                    walk.touched.push(from.index());
                    stack.push(from);
                }
            }
        }
        // A reported use has a cause: none found is no answer.
        (!found.is_empty()).then_some(found)
    }

    /// The values after edge `e`, computed once per unit. The transfer of a
    /// statement costs its fact once per pair it writes.
    fn after<'w>(&self, walk: &'w mut Walk<'_>, index: usize, e: &Edge) -> Option<&'w [u8]> {
        if walk.after[index].is_none() {
            let before = walk.solution.before(e.from);
            let cost = before.cost() * self.width(walk.cfg, e.from);
            walk.budget = walk.budget.checked_sub(cost)?;
            let mut f = before.clone();
            self.transfer_edge(walk.cfg, e.from, e, &mut f);
            if f.dead() {
                f.values.fill(0);
            }
            walk.after[index] = Some(f.values);
        }
        walk.after[index].as_deref()
    }

    /// Whether the condition of the statement at `n` names variable `i`: only
    /// such a test can make it `?`.
    fn tests(&self, cfg: &Cfg, n: NodeIx, i: usize) -> bool {
        let Some(c) = cfg
            .node(n)
            .stmt
            .and_then(|id| self.statements.get(&id))
            .and_then(|s| self.condition(s))
        else {
            return false;
        };
        let mut names = false;
        walk(self.pools, c, &mut |e| names |= self.variable(e) == Some(i));
        names
    }

    /// The number of `ASSIGN` pairs of the statement at `n`, at least 1: the
    /// fact-sized steps of its transfer.
    fn width(&self, cfg: &Cfg, n: NodeIx) -> usize {
        match cfg
            .node(n)
            .stmt
            .and_then(|id| self.statements.get(&id))
            .map(|s| &s.kind)
        {
            Some(S::Assign { assignments }) => assignments.len(),
            _ => 1,
        }
    }

    /// The refills of a `FOR` header on the way into its body along `e`,
    /// which come after the writes of its statement.
    fn head_refills(&self, cfg: &Cfg, e: &Edge) -> Vec<Write> {
        let node = cfg.node(e.from);
        if self.fields_only
            && node.kind == NodeKind::Head
            && matches!(e.kind, EdgeKind::LoopBody | EdgeKind::Normal)
            && let Some(s) = node.stmt.and_then(|id| self.statements.get(&id))
            && let Some(fx) = self.effects.get(&s.id)
        {
            return fx
                .body_refill
                .iter()
                .map(|&var| Write::refill(var, s.span))
                .collect();
        }
        Vec::new()
    }

    /// The writes of the statement at node `n`, computed once per unit by a
    /// replay of the statement over the fact before it.
    fn writes<'w>(&self, walk: &'w mut Walk<'_>, n: NodeIx) -> Option<&'w [Write]> {
        if walk.writes[n.index()].is_none() {
            let before = walk.solution.before(n);
            walk.budget = walk.budget.checked_sub(1)?;
            if self.replays(walk.cfg, n, before) {
                // `replay` evaluates each pair three times and assigns it once.
                let cost = 4 * before.cost() * self.width(walk.cfg, n);
                walk.budget = walk.budget.checked_sub(cost)?;
            }
            let writes = self.replay(walk.cfg, n, before);
            walk.writes[n.index()] = Some(writes);
        }
        walk.writes[n.index()].as_deref()
    }

    /// Whether [`Problem::replay`] does any work at `n`: a statement with an
    /// assignment, or with field effects in a field run.
    fn replays(&self, cfg: &Cfg, n: NodeIx, before: &Fact) -> bool {
        let node = cfg.node(n);
        if !matches!(node.kind, NodeKind::Stmt | NodeKind::Head) || before.dead() {
            return false;
        }
        let Some(s) = node.stmt.and_then(|id| self.statements.get(&id)) else {
            return false;
        };
        matches!(s.kind, S::Assignment { .. } | S::Assign { .. })
            || (self.fields_only && self.effects.contains_key(&s.id))
    }

    /// Replay the statement at `n` from `before`, as [`Problem::step`] runs it,
    /// and note what each assignment and record read does to its variable.
    fn replay(&self, cfg: &Cfg, n: NodeIx, before: &Fact) -> Vec<Write> {
        let node = cfg.node(n);
        let mut out = Vec::new();
        if !matches!(node.kind, NodeKind::Stmt | NodeKind::Head) || before.dead() {
            return out;
        }
        let Some(s) = node.stmt.and_then(|id| self.statements.get(&id)) else {
            return out;
        };
        let pairs: Vec<(ExprId, ExprId)> = match &s.kind {
            S::Assignment { target, value } => vec![(*target, *value)],
            S::Assign { assignments } => self
                .pools
                .assigns(*assignments)
                .iter()
                .map(|a| (a.target, a.value))
                .collect(),
            _ => Vec::new(),
        };
        let effects = self.effects.get(&s.id).filter(|_| self.fields_only);
        if pairs.is_empty() && effects.is_none() {
            return out;
        }
        let mut f = before.clone();
        if !self.keeping_buffers.contains(&s.id) {
            self.forget_buffers(&mut f);
        }
        for (k, (target, value)) in pairs.into_iter().enumerate() {
            self.forget_calls(value, &mut f);
            if let Some(var) = self.variable(target)
                && !f.dead()
            {
                let old = f.values[var];
                let value_expr = self.pools.expr(value);
                let (gives, keeps) = if self.when_values.contains(&value_expr.id) {
                    (false, false)
                } else {
                    // What the pair stores when the variable was known, and
                    // whether its `?` reaches the result: the result differs
                    // between a `?` and a value nothing is known about.
                    let mut stored = [0; 3];
                    for (slot, value_of_var) in stored.iter_mut().zip([KNOWN, QUESTION, UNKNOWN]) {
                        f.values[var] = value_of_var;
                        *slot = self.eval(value, &f);
                    }
                    f.values[var] = old;
                    // A choice that tests the variable can store another `?`
                    // only because the variable was `?`; the list would then
                    // miss this pair, so it keeps nothing.
                    (
                        stored[0] & QUESTION != 0,
                        old & QUESTION != 0
                            && stored[1] & QUESTION != 0
                            && stored[1] != stored[2]
                            && !self.chooses_on(value, var),
                    )
                };
                let target_span = self.pools.expr(target).span;
                out.push(Write {
                    var,
                    pair: Some(k),
                    at: Span {
                        start: target_span.start,
                        end: value_expr.span.end.max(target_span.end),
                    },
                    kind: ValueSourceKind::Assignment,
                    gives,
                    keeps,
                });
            }
            self.assign(target, value, &mut f);
        }
        if let Some(fx) = effects {
            for &var in &fx.forget {
                out.push(Write {
                    var,
                    pair: None,
                    at: s.span,
                    kind: ValueSourceKind::RecordRead,
                    gives: false,
                    keeps: false,
                });
            }
            out.extend(fx.refill.iter().map(|&var| Write::refill(var, s.span)));
        }
        out
    }

    /// The step at node `n` as a source: a test that left the value `?`, or
    /// the `WHEN` of the `DISPLAY` item that holds the use at `use_at`.
    /// `None` for any other statement: no source is named that the walk
    /// cannot vouch for.
    fn source_at(&self, cfg: &Cfg, n: NodeIx, use_at: Option<Span>) -> Option<ValueSource> {
        let node = cfg.node(n);
        let s = node.stmt.and_then(|id| self.statements.get(&id))?;
        let inside = |e: ExprId, at: Span| {
            let span = self.pools.expr(e).span;
            span.start <= at.start && at.end <= span.end
        };
        if let Some(c) = self.condition(s)
            && use_at.is_none_or(|at| inside(c, at))
        {
            return Some(ValueSource {
                at: self.pools.expr(c).span,
                kind: ValueSourceKind::Test,
            });
        }
        if let (S::Display { items, .. }, Some(at)) = (&s.kind, use_at) {
            let when = items
                .iter()
                .find(|i| inside(i.expression, at))?
                .when_condition?;
            return Some(ValueSource {
                at: self.pools.expr(when).span,
                kind: ValueSourceKind::Test,
            });
        }
        None
    }
}

/// Walk `writes` back from the last, for variable `i`: add each write that
/// gives `?` to `found`, and stop at the first that does not keep the `?`
/// before it. Whether the `?` from before `writes` survives them.
fn carried<'w>(
    writes: impl DoubleEndedIterator<Item = &'w Write>,
    i: usize,
    found: &mut Vec<ValueSource>,
) -> bool {
    for w in writes.rev().filter(|w| w.var == i) {
        if w.gives {
            found.push(ValueSource {
                at: w.at,
                kind: w.kind,
            });
        }
        if !w.keeps {
            return false;
        }
    }
    true
}

/// What one step does to one variable.
#[derive(Debug, Clone, Copy)]
struct Write {
    var: usize,
    /// The `ASSIGN` pair, from 0; `None` for a record read.
    pair: Option<usize>,
    at: Span,
    kind: ValueSourceKind,
    /// It may store `?` when the variable was known just before.
    gives: bool,
    /// The `?` the variable held just before may survive it.
    keeps: bool,
}

impl Write {
    /// A read of the record that holds field `var`: it may be `?` again.
    fn refill(var: usize, at: Span) -> Self {
        Write {
            var,
            pair: None,
            at,
            kind: ValueSourceKind::RecordRead,
            gives: true,
            keeps: false,
        }
    }
}

/// What the source walks over one unit share.
struct Walk<'s> {
    cfg: &'s Cfg,
    solution: &'s Entries<Fact>,
    reachable: &'s BitSet,
    /// The values after each edge, by its index, computed once.
    after: Vec<Option<Vec<u8>>>,
    /// The writes of each node's statement, computed once.
    writes: Vec<Option<Vec<Write>>>,
    /// The nodes one walk visited, cleared through `touched`.
    seen: BitSet,
    touched: Vec<usize>,
    /// The work left: one unit per edge visit and per write read, and for
    /// each statement replayed or transferred its fact once per pair.
    budget: usize,
}

/// The order of the uses, and their identity: span and kind.
pub(crate) type UseKey = (u32, u32, bool);

pub(crate) fn use_key(u: &ValueUse) -> UseKey {
    (u.at.start, u.at.end, u.propagation)
}

/// The first use per unit, variable and kind of `uses`, in [`use_key`]
/// order: the uses after it repeat the same source.
pub(crate) fn first_uses<'a>(
    uses: impl IntoIterator<Item = &'a ValueUse>,
) -> impl Iterator<Item = &'a ValueUse> {
    let mut seen = FxHashSet::default();
    uses.into_iter()
        .filter(move |u| seen.insert((u.unit, u.name.to_ascii_lowercase(), u.propagation)))
}

/// The values of the `ASSIGN` pairs of `all` that a `WHEN` follows. The parser
/// drops the condition, so it reads the tokens.
fn when_values(
    all: &[&Statement],
    pools: &AstPools,
    tokens: &[oxabl_lexer::Token],
) -> FxHashSet<NodeId> {
    let mut out = FxHashSet::default();
    for s in all {
        let S::Assign { assignments } = &s.kind else {
            continue;
        };
        let first = tokens.partition_point(|t| t.start < s.span.start);
        for t in tokens[first..]
            .iter()
            .take_while(|t| t.start < s.span.end)
            .filter(|t| t.kind == oxabl_lexer::Kind::When)
        {
            let pair = pools
                .assigns(*assignments)
                .iter()
                .filter(|a| pools.expr(a.value).span.end <= t.start)
                .max_by_key(|a| pools.expr(a.value).span.end);
            if let Some(a) = pair {
                out.insert(pools.expr(a.value).id);
            }
        }
    }
    out
}

/// The loop variable of each `REPEAT var = a TO b` among `all`, lowercase.
fn repeat_vars(
    all: &[&Statement],
    source: &str,
    tokens: &[oxabl_lexer::Token],
) -> FxHashMap<NodeId, String> {
    use oxabl_lexer::Kind;
    let mut out = FxHashMap::default();
    for s in all {
        if !matches!(s.kind, S::Repeat { .. }) {
            continue;
        }
        let first = tokens.partition_point(|t| t.start < s.span.start);
        if tokens.get(first).map(|t| t.kind) != Some(Kind::Repeat) {
            continue;
        }
        let header: Vec<_> = tokens[first + 1..]
            .iter()
            .filter(|t| t.kind != Kind::Comment)
            .take_while(|t| !matches!(t.kind, Kind::Colon | Kind::KwWhile | Kind::KwWhere))
            .collect();
        let mut depth = 0i32;
        for (i, t) in header.iter().enumerate() {
            match t.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth -= 1,
                Kind::Equals if depth == 0 && i > 0 => {
                    if header[i..].iter().any(|t| t.kind == Kind::To) {
                        let name = header[i - 1].slice(source);
                        out.insert(s.id, name.to_ascii_lowercase());
                    }
                    break;
                }
                _ => {}
            }
        }
    }
    out
}

pub(crate) fn analyze(
    input: FileInput<'_>,
    flow: &FileFlow,
    elided: &[u32],
    scopes: Option<&oxabl_scope::FileScopes>,
) -> (Vec<ValueUse>, Vec<UnitValues>) {
    let run = Run::Locals {
        scopes,
        uses_only: false,
    };
    analyze_inspect(input, flow, elided, run, &mut |_, _, _| {})
}

/// The uses that [`analyze`] finds, and the units whose solve ran out of its
/// budget. A unit where no local can hold `?` has no use and is not solved.
pub(crate) fn analyze_uses(
    input: FileInput<'_>,
    flow: &FileFlow,
    elided: &[u32],
    scopes: &oxabl_scope::FileScopes,
) -> (Vec<ValueUse>, Vec<UnitId>) {
    let run = Run::Locals {
        scopes: Some(scopes),
        uses_only: true,
    };
    let (uses, facts) = analyze_inspect(input, flow, elided, run, &mut |_, _, _| {});
    (uses, exhausted(&facts))
}

fn exhausted(facts: &[UnitValues]) -> Vec<UnitId> {
    facts
        .iter()
        .filter(|f| f.exhausted)
        .map(|f| f.unit)
        .collect()
}

/// The uses of database fields that may hold `?`, and the units whose solve
/// ran out of its budget.
pub(crate) fn analyze_fields(
    input: FileInput<'_>,
    flow: &FileFlow,
    elided: &[u32],
    sources: &FieldSources<'_>,
) -> (Vec<ValueUse>, Vec<UnitId>) {
    let run = Run::Fields(sources);
    let (uses, facts) = analyze_inspect(input, flow, elided, run, &mut |_, _, _| {});
    (uses, exhausted(&facts))
}

/// What a solve is over: the locals, with the scope analysis where the caller
/// has one, or the database fields.
#[derive(Clone, Copy)]
enum Run<'a> {
    Locals {
        scopes: Option<&'a oxabl_scope::FileScopes>,
        /// The caller reads no value facts: none are kept, and a unit that
        /// can have no use is not solved.
        uses_only: bool,
    },
    Fields(&'a FieldSources<'a>),
}

/// [`analyze`], showing each solved unit to `inspect`.
fn analyze_inspect(
    input: FileInput<'_>,
    flow: &FileFlow,
    elided: &[u32],
    run: Run<'_>,
    inspect: &mut dyn FnMut(&Cfg, &Problem<'_>, &Entries<Fact>),
) -> (Vec<ValueUse>, Vec<UnitValues>) {
    let FileInput {
        statements: program,
        pools,
        source,
        tokens,
    } = input;
    let (scopes, fields, uses_only) = match run {
        Run::Locals { scopes, uses_only } => (scopes, None, uses_only),
        Run::Fields(sources) => (Some(sources.scopes), Some(sources), false),
    };
    let unit_fields = fields.map(|input| fields::collect(source, input));
    let available = resolved_buffers(scopes);
    let mut all = Vec::new();
    for s in pools.stmt_iter(program) {
        children(pools, s, &mut all);
    }
    let repeat_vars = repeat_vars(&all, source, tokens);
    let when_values = if fields.is_some() {
        when_values(&all, pools, tokens)
    } else {
        FxHashSet::default()
    };
    // The locals are not read in a field run.
    let local_all: &[&Statement] = if fields.is_some() { &[] } else { &all };
    // The names of the locals are folded once for the program. A run over
    // fields looks no local up.
    let table = Arc::new(if fields.is_some() {
        FoldedNames::new()
    } else {
        FoldedNames::from_pool(&pools.names)
    });
    let mut written: FxHashSet<FoldedNameId> = FxHashSet::default();
    let mut write = |e: ExprId| {
        if let E::Identifier(i) = &pools.expr(e).kind
            && let Some(id) = table.try_id_of(i.name)
        {
            written.insert(id);
        }
    };
    for s in local_all {
        match &s.kind {
            S::Assignment { target, .. } => write(*target),
            S::Assign { assignments } => {
                for a in pools.assigns(*assignments) {
                    write(a.target);
                }
            }
            S::Import { targets, .. } | S::Update { targets, .. } | S::Set { targets, .. } => {
                for &t in pools.exprs(*targets) {
                    write(t);
                }
            }
            S::Close {
                status: Some(t), ..
            }
            | S::Operands { write: Some(t), .. } => write(*t),
            S::CopyLob {
                target,
                target_file: false,
                ..
            } => write(*target),
            S::Run { arguments, .. } | S::Publish { arguments, .. } => {
                for a in pools.run_args(*arguments) {
                    if a.direction != ParameterDirection::Input {
                        write(a.expression);
                    }
                }
            }
            _ => {}
        }
    }
    written.extend(repeat_vars.values().filter_map(|name| table.lookup(name)));
    for s in local_all {
        match &s.kind {
            S::Do {
                loop_var: Some(name),
                ..
            } => {
                written.extend(table.try_id_of(name.name));
            }
            S::Message { set_targets, .. } => {
                for name in set_targets {
                    written.extend(table.try_id_of(name.name));
                }
            }
            _ => {}
        }
    }
    let mut owners: FxHashMap<_, _> = if fields.is_some() {
        FxHashMap::default()
    } else {
        flow.units()
            .iter()
            .flat_map(|cfg| {
                cfg.nodes()
                    .filter_map(move |(_, n)| n.stmt.map(|id| (id, cfg.id())))
            })
            .collect()
    };
    for s in local_all {
        for cfg in flow.units_defined_by(s.id) {
            let parameters = match &s.kind {
                S::Method { parameters, .. } | S::Constructor { parameters, .. } => *parameters,
                S::Property(def) if cfg.unit().kind == oxabl_flow::UnitKind::PropertyGet => {
                    def.get_parameters
                }
                S::Property(def) => def.set_parameters,
                _ => StmtList::EMPTY,
            };
            for param in pools.stmt_iter(parameters) {
                owners.insert(param.id, cfg.id());
            }
        }
    }
    let declared: FxHashSet<_> = all
        .iter()
        .filter_map(|s| {
            let name = match &s.kind {
                S::VariableDeclaration { name, .. }
                | S::DefineParameter {
                    param_type: ParameterType::Variable { name, .. },
                    ..
                } => name,
                _ => return None,
            };
            Some((*owners.get(&s.id)?, table.try_id_of(name.name)?))
        })
        .collect();
    let mut nonlocal = FxHashSet::default();
    for s in local_all {
        let Some(&unit) = owners.get(&s.id) else {
            continue;
        };
        let mut record = |e: ExprId| {
            if let E::Identifier(i) = &pools.expr(e).kind
                && let Some(name) = table.try_id_of(i.name)
                && !declared.contains(&(unit, name))
            {
                nonlocal.insert(name);
            }
        };
        match &s.kind {
            S::Assignment { target, .. } => record(*target),
            S::Assign { assignments } => {
                for a in pools.assigns(*assignments) {
                    record(a.target);
                }
            }
            S::Import { targets, .. } | S::Update { targets, .. } | S::Set { targets, .. } => {
                for &t in pools.exprs(*targets) {
                    record(t);
                }
            }
            S::Close {
                status: Some(t), ..
            }
            | S::Operands { write: Some(t), .. } => record(*t),
            S::CopyLob {
                target,
                target_file: false,
                ..
            } => record(*target),
            S::Run { arguments, .. } | S::Publish { arguments, .. } => {
                for a in pools.run_args(*arguments) {
                    if a.direction != ParameterDirection::Input {
                        record(a.expression);
                    }
                }
            }
            _ => {}
        }
    }
    let mut out = Vec::new();
    let mut facts = Vec::new();
    let mut searched = FxHashSet::default();
    let by_id: FxHashMap<NodeId, &Statement> = all.iter().map(|s| (s.id, *s)).collect();
    let mut by_unit: FxHashMap<UnitId, Vec<&Statement>> = FxHashMap::default();
    for s in local_all {
        if let Some(&unit) = owners.get(&s.id) {
            by_unit.entry(unit).or_default().push(*s);
        }
    }
    for cfg in flow.units() {
        let own_fields = unit_fields.as_ref().map(|u| u.get(&cfg.id()));
        if own_fields.is_some_and(|u| u.is_none()) {
            continue;
        }
        let statements: FxHashMap<_, _> = cfg
            .nodes()
            .filter_map(|(_, n)| n.stmt)
            .filter_map(|id| Some((id, *by_id.get(&id)?)))
            .collect();
        let mut p = Problem {
            pools,
            statements,
            keeping_buffers: FxHashSet::default(),
            variables: Vec::new(),
            names: FxHashMap::default(),
            table: &table,
            elided,
            repeat_vars: &repeat_vars,
            call_writes: Vec::new(),
            buffers: FxHashMap::default(),
            available: &available,
            counted: FxHashMap::default(),
            tracked: 0,
            fields_only: fields.is_some(),
            field_spans: FxHashMap::default(),
            effects: FxHashMap::default(),
            when_values: &when_values,
        };
        let locals = if fields.is_some() {
            &[][..]
        } else {
            by_unit.get(&cfg.id()).map_or(&[][..], Vec::as_slice)
        };
        for v in own_fields.flatten().iter().flat_map(|u| &u.vars) {
            let entry = fields.and_then(|input| {
                let buffer = input.scopes.buffer(v.buffer);
                if buffer.is_external() {
                    buffer
                        .defined
                        .or((cfg.unit().kind != oxabl_flow::UnitKind::Main)
                            .then_some(cfg.unit().span))
                } else if buffer.owner != cfg.id() && cfg.unit().kind != oxabl_flow::UnitKind::Main
                {
                    Some(cfg.unit().span)
                } else {
                    None
                }
            });
            p.variables.push(Variable {
                name: v.name.clone(),
                key: v.key.clone(),
                folded: None,
                initial: FIELD,
                constant: None,
                declared: None,
                entry,
            });
        }
        for s in locals {
            let declaration = match &s.kind {
                S::VariableDeclaration {
                    name,
                    type_source,
                    initial_value,
                    is_shared,
                    is_new_shared,
                    is_new_global_shared,
                    extent,
                    ..
                } => {
                    let initial = if *is_shared
                        || *is_new_shared
                        || *is_new_global_shared
                        || extent.is_some()
                    {
                        UNKNOWN
                    } else {
                        initial_value.map_or_else(
                            || default_value(type_source),
                            |e| p.eval(e, &Fact::new(Vec::new(), 0)),
                        )
                    };
                    Some((name, initial))
                }
                S::DefineParameter {
                    param_type:
                        ParameterType::Variable {
                            name, type_source, ..
                        },
                    direction,
                } => Some((
                    name,
                    if *direction == ParameterDirection::Output {
                        default_value(type_source)
                    } else {
                        UNKNOWN
                    },
                )),
                _ => None,
            };
            if let Some((name, initial)) = declaration {
                let name_str = pools.ident(*name);
                let key = name_str.to_ascii_lowercase();
                let folded = table.try_id_of(name.name);
                if let Some(id) = folded {
                    p.names.insert(id, p.variables.len());
                }
                p.variables.push(Variable {
                    name: name_str.to_string(),
                    constant: if folded.is_some_and(|id| written.contains(&id)) {
                        None
                    } else {
                        match &s.kind {
                            S::VariableDeclaration {
                                type_source:
                                    TypeSource::Explicit(DataType::Integer | DataType::Int64),
                                initial_value,
                                ..
                            } if initial == KNOWN => match *initial_value {
                                Some(e) => p.number(e),
                                None => Some(0),
                            },
                            _ => None,
                        }
                    },
                    key,
                    folded,
                    initial,
                    declared: Some(s.span),
                    entry: None,
                });
            }
        }
        if p.variables.is_empty() || (uses_only && !p.may_hold_question()) {
            continue;
        }
        // Tested locals first: a source records which of them must be `?`.
        let spans = own_fields.flatten().map(|u| &u.spans);
        let tested = tested_names(pools, &table, p.statements.values().copied(), spans);
        let (mut first, rest): (Vec<_>, Vec<_>) = std::mem::take(&mut p.variables)
            .into_iter()
            .partition(|v| tested.contains(v));
        p.tracked = first.len().min(TRACKED_LIMIT);
        first.extend(rest);
        p.variables = first;
        if let Some(uf) = own_fields.flatten() {
            let indexed: FxHashMap<String, usize> = p
                .variables
                .iter()
                .enumerate()
                .map(|(i, v)| (v.key.clone(), i))
                .collect();
            p.field_spans = uf
                .spans
                .iter()
                .map(|(&span, key)| (span, indexed[key]))
                .collect();
            p.effects = field_effects(&p, uf, &indexed, fields.map(|i| i.scopes));
            p.call_writes = uf
                .vars
                .iter()
                .filter(|v| v.shared)
                .map(|v| indexed[&v.key])
                .collect();
        } else {
            p.names = p
                .variables
                .iter()
                .enumerate()
                .filter_map(|(i, v)| Some((v.folded?, i)))
                .collect();
        }
        let mut buffers = FxHashMap::default();
        for (&id, s) in &p.statements {
            if keeps_buffers(pools, s) {
                p.keeping_buffers.insert(id);
            }
            for e in expressions(pools, s) {
                walk(pools, e, &mut |e| {
                    if let Some(b) = available_key(pools, e, &available) {
                        let next = buffers.len();
                        buffers.entry(b.to_ascii_lowercase()).or_insert(next);
                    }
                });
            }
        }
        p.buffers = buffers;
        for (n, node) in cfg.nodes() {
            if node.kind == NodeKind::Head
                && let Some(s) = node.stmt.and_then(|id| p.statements.get(&id))
                && p.runs_body(s)
            {
                let next = p.counted.len();
                p.counted.insert(n, next);
            }
        }
        if fields.is_none() {
            p.call_writes = p
                .names
                .iter()
                .filter(|(name, _)| nonlocal.contains(*name))
                .map(|(_, &i)| i)
                .collect();
        }
        oxabl_common::test_tally::count("nulls.value_solve");
        let Ok(solution) = solve_before(
            cfg,
            &p,
            Limits {
                visits: default_budget(cfg),
                work: WORK_LIMIT,
            },
        ) else {
            facts.push(UnitValues {
                unit: cfg.id(),
                names: p.names,
                table: table.clone(),
                before: Vec::new(),
                exhausted: true,
            });
            continue;
        };
        inspect(cfg, &p, &solution);
        let reachable = cfg.reachable();
        let unit_uses = out.len();
        let mut use_nodes = Vec::new();
        for (n, node) in cfg.nodes() {
            if !reachable.contains(n.index())
                || !matches!(node.kind, NodeKind::Stmt | NodeKind::Head)
            {
                continue;
            }
            let Some(s) = node.stmt.and_then(|id| p.statements.get(&id)) else {
                continue;
            };
            let f = solution.before(n);
            if f.dead() {
                continue;
            }
            p.statement_uses(s, f, cfg.id(), &mut out);
            use_nodes.resize(out.len() - unit_uses, n);
        }
        searched.extend(p.add_sources(
            cfg,
            &solution,
            &reachable,
            &mut out[unit_uses..],
            &use_nodes,
        ));
        if fields.is_some() || uses_only {
            continue;
        }
        facts.push(UnitValues {
            unit: cfg.id(),
            names: p.names,
            table: table.clone(),
            before: cfg
                .nodes()
                .map(|(n, _)| solution.before(n).values.clone())
                .collect(),
            exhausted: false,
        });
    }
    out.sort_by_key(use_key);
    out.dedup_by_key(|u| use_key(u));
    debug_assert!(
        first_uses(&out).all(|u| searched.contains(&use_key(u))),
        "every use that `first_values` gives had its sources searched"
    );
    (out, facts)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn expression_transfer_is_monotone() {
        let states = [
            0,
            KNOWN,
            QUESTION,
            KNOWN | QUESTION,
            UNKNOWN,
            UNKNOWN | KNOWN,
            UNKNOWN | QUESTION,
            UNKNOWN | KNOWN | QUESTION,
        ];
        for source in [
            "a + b",
            "a - b",
            "a * b",
            "a / b",
            "a MODULO b",
            "-a",
            "LENGTH(a)",
            "INTEGER(a)",
            "STRING(a)",
            "IF a <> ? THEN a ELSE b",
            "IF a THEN b ELSE a",
            "a > b",
            "a AND b",
            "a = b",
        ] {
            let wrapped = format!("x = ({source}).");
            let tokens = oxabl_lexer::tokenize(&wrapped);
            let program = oxabl_parser::Parser::new(&tokens, &wrapped).parse_program();
            assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
            let expression = match &program.top_level().next().expect("a statement").kind {
                S::Assignment { value, .. } => *value,
                other => panic!("expected assignment for {source}, got {other:?}"),
            };
            let repeat_vars = FxHashMap::default();
            let when_values = FxHashSet::default();
            let available = FxHashMap::default();
            let mut table = FoldedNames::from_pool(&program.pools.names);
            let (a, b) = (table.intern("a"), table.intern("b"));
            let p = Problem {
                pools: &program.pools,
                statements: FxHashMap::default(),
                keeping_buffers: FxHashSet::default(),
                variables: vec![
                    Variable {
                        name: "a".into(),
                        key: "a".into(),
                        folded: Some(a),
                        initial: UNKNOWN,
                        constant: None,
                        declared: None,
                        entry: None,
                    },
                    Variable {
                        name: "b".into(),
                        key: "b".into(),
                        folded: Some(b),
                        initial: UNKNOWN,
                        constant: None,
                        declared: None,
                        entry: None,
                    },
                ],
                names: [(a, 0), (b, 1)].into_iter().collect(),
                table: &table,
                elided: &[],
                repeat_vars: &repeat_vars,
                call_writes: Vec::new(),
                buffers: FxHashMap::default(),
                available: &available,
                counted: FxHashMap::default(),
                tracked: 2,
                fields_only: false,
                field_spans: FxHashMap::default(),
                effects: FxHashMap::default(),
                when_values: &when_values,
            };
            for a in states {
                for b in states {
                    for c in states {
                        for d in states {
                            if a | c != c || b | d != d {
                                continue;
                            }
                            // A fact is unreachable in every local or in none.
                            if (a == 0) != (b == 0) || (c == 0) != (d == 0) {
                                continue;
                            }
                            let left = p.eval(expression, &Fact::new(vec![a, b], 2));
                            let right = p.eval(expression, &Fact::new(vec![c, d], 2));
                            assert_eq!(left | right, right, "{source}: [{a},{b}] <= [{c},{d}]");
                        }
                    }
                }
            }
        }
    }

    fn parse(source: &str) -> (Vec<oxabl_lexer::Token>, oxabl_parser::Program, FileFlow) {
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        let flow = oxabl_flow::build_file_tokens(
            program.statements,
            &program.pools,
            source,
            &tokens,
            &Default::default(),
        );
        (tokens, program, flow)
    }

    #[test]
    fn random_programs_reach_a_fixed_point() {
        let mut programs = crate::fuzz::Programs::new(0x5eed);
        for k in 0..300 {
            let source = programs.program();
            let (tokens, program, flow) = parse(&source);
            let input = FileInput::new(program.statements, &program.pools, &source, &tokens);
            let (_, facts) = analyze(input, &flow, &[], None);
            assert!(
                facts.iter().all(|f| !f.exhausted),
                "program {k} spent its budget:\n{source}"
            );
        }
    }

    /// The problem of one unit, counting the raise edges that the solver takes.
    struct Raises<'a, 'p> {
        problem: &'a Problem<'p>,
        taken: std::cell::Cell<usize>,
        visits: std::cell::Cell<usize>,
        /// The transfers of a fact of a node that no path has reached.
        dead: std::cell::Cell<usize>,
    }

    impl Analysis for Raises<'_, '_> {
        type Fact = Fact;
        fn direction(&self) -> Direction {
            self.problem.direction()
        }
        fn initial(&self, c: &Cfg) -> Fact {
            self.problem.initial(c)
        }
        fn boundary(&self, c: &Cfg) -> Fact {
            self.problem.boundary(c)
        }
        fn join(&self, a: &mut Fact, b: &Fact) {
            self.problem.join(a, b);
        }
        fn discards(&self, e: &Edge, f: &Fact) -> bool {
            self.problem.discards(e, f)
        }
        fn unreached(&self, c: &Cfg, e: &Edge, f: &Fact) -> bool {
            self.problem.unreached(c, e, f)
        }
        fn transfer(&self, c: &Cfg, n: NodeIx, f: &mut Fact) {
            self.problem.transfer(c, n, f);
        }
        fn transfer_edge(&self, c: &Cfg, n: NodeIx, e: &Edge, f: &mut Fact) {
            if matches!(e.kind, EdgeKind::Raise(_)) {
                self.taken.set(self.taken.get() + 1);
            }
            if f.dead() {
                self.dead.set(self.dead.get() + 1);
            }
            self.problem.transfer_edge(c, n, e, f);
        }
        fn fact_cost(&self, f: &Fact) -> usize {
            self.visits.set(self.visits.get() + 1);
            self.problem.fact_cost(f)
        }
    }

    #[test]
    fn a_visit_takes_one_raise_edge_however_many_lead_to_it() {
        let source = format!(
            "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nREPEAT:\n{}END.\nMESSAGE x.\n",
            "    x = INTEGER(\"1\").\n".repeat(20),
        );
        let (tokens, program, flow) = parse(&source);
        let input = FileInput::new(program.statements, &program.pools, &source, &tokens);
        let mut taken = Vec::new();
        analyze_inspect(
            input,
            &flow,
            &[],
            Run::Locals {
                scopes: None,
                uses_only: false,
            },
            &mut |cfg, p, _| {
                let counted = Raises {
                    problem: p,
                    taken: std::cell::Cell::new(0),
                    visits: std::cell::Cell::new(0),
                    dead: std::cell::Cell::new(0),
                };
                let limits = Limits {
                    visits: default_budget(cfg),
                    work: WORK_LIMIT,
                };
                solve_before(cfg, &counted, limits).expect("within the limits");
                let edges = cfg.edges().iter();
                let raise = edges.filter(|e| matches!(e.kind, EdgeKind::Raise(_)));
                assert!(raise.count() > 20, "a raise edge for each statement");
                taken.push((
                    counted.taken.get(),
                    counted.visits.get(),
                    counted.dead.get(),
                ));
            },
        );
        assert_eq!(taken.len(), 1);
        let (raises, visits, dead) = taken[0];
        assert!(raises <= visits, "{raises} raise edges in {visits} visits");
        // The loop header is visited before the end of the loop is reached.
        assert_eq!(dead, 0, "transfers of a fact that no path reaches");
    }

    #[test]
    fn a_run_for_the_uses_solves_only_units_where_a_local_can_be_unknown() {
        const KNOWN_INT: &str = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\n";
        const INPUT_INT: &str = "DEFINE INPUT PARAMETER i AS INTEGER NO-UNDO.\n";
        // The source, the number of its uses and the units that are solved.
        let cases = [
            // Nothing can be `?`.
            (format!("{KNOWN_INT}IF i > 1 THEN MESSAGE i + 1.\n"), 0, 0),
            // The start value of the type.
            (
                "DEFINE VARIABLE d AS DATE NO-UNDO.\nIF d > TODAY THEN MESSAGE 1.\n".into(),
                1,
                1,
            ),
            // A start value that says `?`.
            (
                "DEFINE VARIABLE i AS INTEGER NO-UNDO INITIAL ?.\nMESSAGE i + 1.\n".into(),
                1,
                1,
            ),
            // A literal in an assignment.
            (
                format!("{KNOWN_INT}i = ?.\nIF i > 1 THEN MESSAGE 1.\n"),
                1,
                1,
            ),
            // A literal in a test only.
            (format!("{INPUT_INT}IF i = ? THEN MESSAGE i + 1.\n"), 1, 1),
            // A literal in a choice inside an expression.
            (
                format!("{INPUT_INT}MESSAGE (IF i = ? THEN i + 1 ELSE 2).\n"),
                1,
                1,
            ),
            // One unit of two has a source.
            (
                format!(
                    "{KNOWN_INT}MESSAGE i + 1.\nPROCEDURE p:\n    DEFINE VARIABLE d AS DATE NO-UNDO.\n    MESSAGE d + 1.\nEND PROCEDURE.\n"
                ),
                1,
                1,
            ),
        ];
        for (k, (source, uses, solved)) in cases.iter().enumerate() {
            let (tokens, program, flow) = parse(source);
            let input = || FileInput::new(program.statements, &program.pools, source, &tokens);
            let all = analyze(input(), &flow, &[], None).0;
            let label = move || format!("nulls uses case {k}");
            let run = Run::Locals {
                scopes: None,
                uses_only: true,
            };
            let (found, facts) = oxabl_common::test_tally::within(label, || {
                analyze_inspect(input(), &flow, &[], run, &mut |_, _, _| {})
            });
            assert_eq!(found, all, "case {k}:\n{source}");
            assert_eq!(found.len(), *uses, "case {k}:\n{source}");
            assert!(facts.is_empty(), "case {k} keeps value facts");
            let counts = oxabl_common::test_tally::counts().expect("a test build");
            let solves: usize = counts
                .iter()
                .filter(|(l, event, _)| *l == label() && *event == "nulls.value_solve")
                .map(|(_, _, n)| n)
                .sum();
            assert_eq!(solves, *solved, "case {k}:\n{source}");
        }
    }

    #[test]
    fn a_statement_is_asked_once_whether_it_keeps_the_buffers() {
        let source = "DEFINE VARIABLE x AS INTEGER NO-UNDO.\nREPEAT:\n    x = INTEGER(\"1\").\n    IF x = 1 THEN x = ?.\nEND.\nMESSAGE x.\n";
        let (tokens, program, flow) = parse(source);
        let input = FileInput::new(program.statements, &program.pools, source, &tokens);
        let label = || "nulls buffers asked".to_string();
        let mut statements = 0;
        oxabl_common::test_tally::within(label, || {
            analyze_inspect(
                input,
                &flow,
                &[],
                Run::Locals {
                    scopes: None,
                    uses_only: false,
                },
                &mut |_, p, _| {
                    statements += p.statements.len();
                },
            );
        });
        let counts = oxabl_common::test_tally::counts().expect("a test build");
        let asked: usize = counts
            .iter()
            .filter(|(l, event, _)| *l == label() && *event == "nulls.keeps_buffers")
            .map(|(_, _, n)| n)
            .sum();
        assert_eq!(asked, statements);
    }

    #[test]
    fn statement_and_edge_transfers_are_monotone() {
        let mut programs = crate::fuzz::Programs::new(0x6d6f);
        for k in 0..100 {
            let source = programs.program();
            let (tokens, program, flow) = parse(&source);
            let input = FileInput::new(program.statements, &program.pools, &source, &tokens);
            analyze_inspect(
                input,
                &flow,
                &[],
                Run::Locals {
                    scopes: None,
                    uses_only: false,
                },
                &mut |cfg, p, solution| {
                    let mut pool: Vec<&Fact> = Vec::new();
                    for (n, _) in cfg.nodes() {
                        let f = solution.before(n);
                        if !f.dead() && !pool.contains(&f) && pool.len() < 6 {
                            pool.push(f);
                        }
                    }
                    for (n, node) in cfg.nodes() {
                        if !matches!(node.kind, NodeKind::Stmt | NodeKind::Head) {
                            continue;
                        }
                        for e in cfg.successors(n) {
                            for small in &pool {
                                for other in &pool {
                                    let mut large = (*small).clone();
                                    large.join(other);
                                    let (mut a, mut b) = ((*small).clone(), large.clone());
                                    p.transfer_edge(cfg, n, e, &mut a);
                                    p.transfer_edge(cfg, n, e, &mut b);
                                    assert!(
                                        a.leq(&b),
                                        "program {k}, node {} {:?} by {:?}:\n{small:?}\n<= {large:?}\ngives {a:?}\nnot <= {b:?}\n{source}",
                                        n.index(),
                                        cfg.node(n).kind,
                                        e.kind,
                                    );
                                }
                            }
                        }
                    }
                },
            );
        }
    }
}
