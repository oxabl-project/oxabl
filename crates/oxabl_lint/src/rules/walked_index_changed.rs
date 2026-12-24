//! `walked-index-changed` lint (DB012), group `strict.access`.
//!
//! Fires on a `FOR EACH` that assigns, in its own block, a field of the index
//! that it walks.
//!
//! # Why
//!
//! `FOR EACH` reads the records of an index one by one. A record whose key
//! changes moves to its new place in the index, and when that place is ahead of
//! the cursor the loop reads the record again. `tt.b = tt.b + 10` while the
//! loop walks an index on `b` moves every record ahead of the cursor each time,
//! and the loop does not end. OpenEdge 12.8.9 stopped none of these runs; they
//! were cut at 101 passes by a counter. The program shows no message.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD LineNum AS INTEGER
//!     FIELD Price AS DECIMAL
//!     INDEX LineNum IS PRIMARY UNIQUE LineNum
//!     INDEX Price Price.
//!
//! FOR EACH ttLine USE-INDEX Price:
//!     ttLine.Price = ttLine.Price + 10.
//! END.
//! ```
//!
//! Fixed: `REPEAT PRESELECT EACH` reads the list of records before the first
//! pass, so a change of the key does not reorder it.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttLine NO-UNDO
//!     FIELD LineNum AS INTEGER
//!     FIELD Price AS DECIMAL
//!     INDEX LineNum IS PRIMARY UNIQUE LineNum
//!     INDEX Price Price.
//!
//! REPEAT PRESELECT EACH ttLine USE-INDEX Price:
//!     FIND NEXT ttLine.
//!     ttLine.Price = ttLine.Price + 10.
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! One finding for each assignment of a field of the walked index. The index is
//! the one that `USE-INDEX` names or that the model of `oxabl_effects` gives
//! with no tie to break (`BY`, `BREAK BY` and a `WHERE` range choose it too).
//! These runs were made on OpenEdge 12.8.9 on a temp-table with the index `ib`
//! on `b` and three records with `b` = 1, 2 and 3; the passes are the count of
//! the loop body:
//!
//! | Statement in `FOR EACH tt USE-INDEX ib` | Passes |
//! | --- | --- |
//! | `tt.b = tt.b + 10` (also with `ASSIGN`, `+=`, `10 + tt.b`) | endless |
//! | `tt.b -= 10` | 3 |
//! | `tt.b *= 2` | endless |
//! | `tt.b = 100` | 6 |
//! | `tt.b = 2` | 4 |
//! | `tt.b = tt.b - 10` | 3 |
//! | `tt.b = -5` | 3 |
//! | `tt.b = tt.b + 10 + tt.c` | endless |
//! | `BY tt.b DESCENDING` with `tt.b = tt.b + 10` | 3 |
//! | `BY tt.c BY tt.a` (a sort) with `tt.c = tt.c + 10` | 3 |
//!
//! An assignment to a field that the walked index holds is reported when it
//! adds a positive number to the field (a record moves ahead), or sets a
//! constant and the body does something else (a record is read again at its new
//! key, and a second pass over it repeats the other statements). On a table of
//! three records, `FOR EACH tt USE-INDEX ixn: tt.n = 100.` read each record
//! twice (6 passes with a counter) and left the same table as `REPEAT
//! PRESELECT`, and so did `IF tt.n <> 100 THEN tt.n = 100.`; with `tt.m = tt.m
//! + 1` in the body every `m` was 2.
//!
//! In a `FOR EACH tt WHERE tt.g = "4" USE-INDEX ixn` the body `ASSIGN tt.g =
//! "5" tt.n = tt.n + 10` ran 3 passes, also as two statements in either order,
//! and with the walk of an index on `g`: the record no longer matches. Without
//! the change of `g` the loop ran past 50. A change of `g` under an `IF` that
//! never holds ran past 50 too.
//!
//! Not reported:
//!
//! - a field that the `WHERE` fixes by equality (`WHERE tt.b = 2` with
//!   `tt.b = 5` ran 1 pass, for the one record: it leaves the range), and a
//!   constant that the other terms of the `WHERE` put out of range (`WHERE
//!   tt.b < 50` with `tt.b = 100`: 3 passes);
//! - a loop that assigns a field the `WHERE` fixes by equality (or the field
//!   of an `OF` join) on every path from the reported assignment to the next
//!   pass: the record leaves the range. When only some paths assign it, the
//!   rule reports, as the loop can go round;
//! - a constant, when the body holds only `IF`, `CASE`, `DO` and assignments
//!   of constants to the walked buffer: the second pass writes the same
//!   values (a test that reads the assigned field can choose another branch the
//!   second time; the rule does not follow that);
//! - the empty string for a character field: it sorts before every other text,
//!   so the record moves behind the cursor (`tt.s = ""` over an index on
//!   `(g, s)` read each of four records once, one of them unknown; `tt.s = ?`
//!   read three of them twice);
//! - a value that the rule cannot tell moves ahead: another expression, a
//!   subtraction (`-=` too), a product, an unknown value, and a constant in front
//!   of a text field (`"0-" + tt.s` ran 3 passes, `"z" + tt.s` past 50: a prefix
//!   can sort on either side). The text form that moves ahead is `tt.s + "x"`;
//!   the number form is `10 + tt.b`;
//! - a loop that leaves on every path after the assignment, a `LEAVE` or a
//!   `RETURN` after it;
//! - an assignment of a field the walked index does not hold (`tt.a` while the
//!   index is on `b`), or of a field of another buffer;
//! - a walk that sorts (a `BY` that the index does not give), a descending
//!   walk, a `PRESELECT` and a `DO PRESELECT`;
//! - a search whose index the model cannot tell, or breaks a tie by name;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! A database table gave the same. With the indexes `ia` on `a` and `ib` on `b`
//! and the five records (a, b) = (1, 20), (2, 40), (3, 10), (4, 30), (1, 50),
//! `FOR EACH Rec EXCLUSIVE-LOCK USE-INDEX ib: Rec.b = Rec.b + 100.` ran past 60
//! passes, a walk of the index on `a` that assigns `b` ran 5, and `WHERE Rec.b
//! = 20` with `Rec.b = 25` ran 1.

use oxabl_ast::{
    AstPools, ExprId, Expression, ExpressionKind, Literal, NodeId, Statement, StatementKind,
    StmtList,
};
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_effects::{IndexChoice, TieBreak};
use oxabl_flow::{Cfg, EdgeKind, ForQualifier, NodeIx, NodeKind};
use oxabl_scope::{BufferId, FileScopes};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashSet;

use super::DB012;
use super::for_phrase::{ForRead, for_reads, undelivered};
use super::handle_support::warning;
use super::lock_support::not_judged;
use super::syntactic::{Visitor, file_span, walk_block, walk_expression};

/// Kebab-case rule name.
pub const NAME: &str = "walked-index-changed";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A FOR EACH that assigns a field of the index it walks, so a record can be read again";

/// Entry point: analyse the file, then [`check_shared`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check_shared(program, ctx, &crate::RunShared::default())
}

/// The findings, over the analyses one registry run shares.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    let scopes = shared.scopes(program, ctx);
    if not_judged(scopes, ctx) {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    let reads: Vec<ForRead> = for_reads(shared.effects(program, ctx), flow)
        .into_iter()
        .filter(|r| r.qualifier == ForQualifier::Each && r.phrases == 1 && walks_certainly(r))
        .collect();
    if reads.is_empty() {
        return Vec::new();
    }
    let wanted: FxHashSet<NodeId> = reads.iter().filter_map(|r| r.effect.stmt).collect();
    let mut loops = Loops {
        wanted: &wanted,
        found: Vec::new(),
    };
    walk_block(&mut loops, ctx.pools, program);
    let mut out = Vec::new();
    for read in &reads {
        let (Some(stmt), Some(buffer)) = (read.effect.stmt, read.effect.buffer) else {
            continue;
        };
        let Some(&(_, body, where_clause)) = loops.found.iter().find(|f| f.0 == stmt) else {
            continue;
        };
        let mut walk = Walk {
            ctx,
            scopes,
            read,
            buffer,
            conditions: where_clause.map(|w| conditions(ctx.pools, w)),
            assigned: Vec::new(),
            acts: false,
        };
        let mut assigns = Assigns {
            pools: ctx.pools,
            found: Vec::new(),
        };
        walk_block(&mut assigns, ctx.pools, body);
        walk.assigned = assigns
            .found
            .iter()
            .filter_map(|a| Some((a.stmt, walk.assigned_field(ctx.pools.expr(a.target))?)))
            .collect();
        let mut acts = Acts {
            walk: &walk,
            acts: false,
        };
        walk_block(&mut acts, ctx.pools, body);
        walk.acts = acts.acts;
        for assign in assigns.found {
            out.extend(walk.finding(&assign, flow.unit(read.effect.unit), stmt));
        }
    }
    out.sort_by_key(|d| d.span.span.start);
    out
}

/// Whether the loop walks the index of its choice, in index order, upward.
fn walks_certainly(read: &ForRead) -> bool {
    let choice = read.choice;
    !choice.parts.is_empty()
        && matches!(
            choice.tie,
            TieBreak::None | TieBreak::Range | TieBreak::Sort | TieBreak::Primary
        )
        && choice.reason != oxabl_effects::IndexReason::Contains
        && choice.parts.iter().all(|p| !p.descending)
        && undelivered(choice).is_none()
}

/// The `FOR EACH` statements that a rule wants, with their body and `WHERE`.
struct Loops<'a> {
    wanted: &'a FxHashSet<NodeId>,
    found: Vec<(NodeId, StmtList, Option<ExprId>)>,
}

impl Visitor for Loops<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        if let StatementKind::ForEach {
            body, where_clause, ..
        } = &stmt.kind
            && self.wanted.contains(&stmt.id)
        {
            self.found.push((stmt.id, *body, *where_clause));
        }
        true
    }
}

/// One assignment of a body: its statement, its target and its value.
struct Assignment {
    stmt: NodeId,
    target: ExprId,
    value: ExprId,
}

struct Assigns<'a> {
    pools: &'a AstPools,
    found: Vec<Assignment>,
}

impl Visitor for Assigns<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        match &stmt.kind {
            StatementKind::Assignment { target, value } => self.found.push(Assignment {
                stmt: stmt.id,
                target: *target,
                value: *value,
            }),
            StatementKind::Assign { assignments } => {
                for pair in self.pools.assigns(*assignments) {
                    self.found.push(Assignment {
                        stmt: stmt.id,
                        target: pair.target,
                        value: pair.value,
                    });
                }
            }
            _ => {}
        }
        true
    }
}

/// What a `WHERE` says of one field, by its top-level conjuncts.
#[derive(Default)]
struct Conditions {
    /// Comparisons of a field with an integer literal: the field folded, the
    /// operator, the bound.
    bounds: Vec<(String, Bound, i64)>,
    /// Folded fields that a term other than those mentions.
    opaque: Vec<String>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Bound {
    Less,
    LessOrEqual,
    Greater,
    GreaterOrEqual,
}

impl Bound {
    fn holds(self, value: i64, bound: i64) -> bool {
        match self {
            Bound::Less => value < bound,
            Bound::LessOrEqual => value <= bound,
            Bound::Greater => value > bound,
            Bound::GreaterOrEqual => value >= bound,
        }
    }

    /// The same comparison with its sides swapped.
    fn flipped(self) -> Bound {
        match self {
            Bound::Less => Bound::Greater,
            Bound::LessOrEqual => Bound::GreaterOrEqual,
            Bound::Greater => Bound::Less,
            Bound::GreaterOrEqual => Bound::LessOrEqual,
        }
    }
}

fn conditions(pools: &AstPools, where_clause: ExprId) -> Conditions {
    let mut out = Conditions::default();
    let mut stack = vec![where_clause];
    while let Some(id) = stack.pop() {
        let expr = pools.expr(id);
        let (l, r, bound) = match expr.kind {
            ExpressionKind::And(l, r) => {
                stack.extend([r, l]);
                continue;
            }
            ExpressionKind::LessThan(l, r) => (l, r, Bound::Less),
            ExpressionKind::LessThanOrEqual(l, r) => (l, r, Bound::LessOrEqual),
            ExpressionKind::GreaterThan(l, r) => (l, r, Bound::Greater),
            ExpressionKind::GreaterThanOrEqual(l, r) => (l, r, Bound::GreaterOrEqual),
            _ => {
                out.opaque.extend(fields_in(pools, id));
                continue;
            }
        };
        match (
            field_name(pools, l),
            integer(pools, r),
            field_name(pools, r),
            integer(pools, l),
        ) {
            (Some(field), Some(n), _, _) => out.bounds.push((field, bound, n)),
            (_, _, Some(field), Some(n)) => out.bounds.push((field, bound.flipped(), n)),
            _ => out.opaque.extend(fields_in(pools, id)),
        }
    }
    out
}

/// The folded names of the fields and variables an expression mentions.
fn fields_in(pools: &AstPools, id: ExprId) -> Vec<String> {
    struct Names<'a>(&'a AstPools, Vec<String>);
    impl Visitor for Names<'_> {
        fn expression(&mut self, expr: &Expression) {
            self.1.extend(field_name_of(self.0, expr));
        }
    }
    let mut names = Names(pools, Vec::new());
    walk_expression(&mut names, pools, id);
    names.1
}

/// The folded name of a field or variable, the last segment of a dotted name.
fn field_name_of(pools: &AstPools, expr: &Expression) -> Option<String> {
    match expr.kind {
        ExpressionKind::Identifier(name) | ExpressionKind::FieldAccess { field: name, .. } => {
            Some(pools.ident(name).to_ascii_lowercase())
        }
        _ => None,
    }
}

fn field_name(pools: &AstPools, id: ExprId) -> Option<String> {
    field_name_of(pools, pools.expr(id))
}

/// An integer literal, with its sign.
fn integer(pools: &AstPools, id: ExprId) -> Option<i64> {
    match pools.expr(id).kind {
        ExpressionKind::Literal(Literal::Integer(n)) => Some(n.value),
        ExpressionKind::Negate(inner) => integer(pools, inner).map(|n| -n),
        _ => None,
    }
}

/// What an assignment gives the field.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Value {
    /// A constant, with its value when it is an integer.
    Constant(Option<i64>),
    /// The field plus a positive number.
    Ahead,
}

/// Whether `id` is a literal above zero, or a non-empty string.
fn positive(pools: &AstPools, id: ExprId) -> bool {
    match pools.expr(id).kind {
        ExpressionKind::Literal(Literal::Integer(n)) => n.value > 0,
        ExpressionKind::Literal(Literal::Decimal(n)) => {
            n.value.is_sign_positive() && !n.value.is_zero()
        }
        ExpressionKind::Literal(Literal::String(s)) => !pools.names.get(s.value).is_empty(),
        _ => false,
    }
}

/// Whether `id` is a string literal.
fn is_text_literal(pools: &AstPools, id: ExprId) -> bool {
    matches!(
        pools.expr(id).kind,
        ExpressionKind::Literal(Literal::String(_))
    )
}

/// Read the value of an assignment to `field`.
fn value_of(pools: &AstPools, value: ExprId, field: &str) -> Option<Value> {
    let named = |id: ExprId| field_name(pools, id).is_some_and(|n| n == field);
    match pools.expr(value).kind {
        ExpressionKind::Literal(Literal::Boolean(_)) => None,
        // The empty string sorts before every other text: the record moves
        // behind the cursor, or stays.
        ExpressionKind::Literal(Literal::String(s)) if pools.names.get(s.value).is_empty() => None,
        ExpressionKind::Literal(_) => Some(Value::Constant(integer(pools, value))),
        ExpressionKind::Negate(inner) if integer(pools, inner).is_some() => {
            Some(Value::Constant(integer(pools, value)))
        }
        // `f + n` and `n + f` move the record ahead for a number or a date. Text
        // moves ahead only behind the field (`s + "x"`): `"0-" + s` sorts
        // before `s` and `"z" + s` after it, so the form with the constant
        // first is not read for text, which only a string constant shows.
        ExpressionKind::Add(l, r)
            if (named(l) && positive(pools, r))
                || (named(r) && positive(pools, l) && !is_text_literal(pools, l)) =>
        {
            Some(Value::Ahead)
        }
        ExpressionKind::Minus(l, r) if named(l) => match pools.expr(r).kind {
            ExpressionKind::Negate(inner) if positive(pools, inner) => Some(Value::Ahead),
            _ => None,
        },
        _ => None,
    }
}

/// What one loop reads: the file, the walk, and its `WHERE`.
struct Walk<'a> {
    ctx: &'a AnalysisContext<'a>,
    scopes: &'a FileScopes,
    read: &'a ForRead<'a>,
    buffer: BufferId,
    conditions: Option<Conditions>,
    /// The folded fields of the walked buffer that the body assigns anywhere,
    /// with the statement of each assignment.
    assigned: Vec<(NodeId, String)>,
    /// The body does more than assign constants to the walked buffer under
    /// `IF` and `DO`: a second pass over a record can do something else.
    acts: bool,
}

/// Whether a body has a statement that a second pass over one record does not
/// repeat to no effect.
struct Acts<'a> {
    walk: &'a Walk<'a>,
    acts: bool,
}

impl Visitor for Acts<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        let pools = self.walk.ctx.pools;
        let constant_to_buffer = |target: ExprId, value: ExprId| {
            is_constant(pools, value) && self.walk.assigned_field(pools.expr(target)).is_some()
        };
        let quiet = match &stmt.kind {
            StatementKind::If { .. }
            | StatementKind::Case { .. }
            | StatementKind::Do { .. }
            | StatementKind::Block(_) => true,
            StatementKind::Assignment { target, value } => {
                let assign = Assignment {
                    stmt: stmt.id,
                    target: *target,
                    value: *value,
                };
                compound_of(self.walk.ctx, &assign) == Compound::Plain
                    && constant_to_buffer(*target, *value)
            }
            StatementKind::Assign { assignments } => pools
                .assigns(*assignments)
                .iter()
                .all(|pair| constant_to_buffer(pair.target, pair.value)),
            _ => false,
        };
        self.acts |= !quiet;
        true
    }
}

/// The operator of an assignment: the parser stores `f += n`, `f -= n` and the
/// others as `f = n`, so the text between the target and the value says.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Compound {
    Plain,
    Add,
    Other,
}

fn compound_of(ctx: &AnalysisContext, assign: &Assignment) -> Compound {
    let (target, value) = (ctx.pools.expr(assign.target), ctx.pools.expr(assign.value));
    let between = ctx
        .source
        .get(target.span.end as usize..value.span.start as usize)
        .unwrap_or("");
    let operator: String = without_comments(between)
        .chars()
        .filter(|c| matches!(c, '+' | '-' | '*' | '/' | '='))
        .collect();
    match operator.as_str() {
        "=" => Compound::Plain,
        "+=" => Compound::Add,
        _ => Compound::Other,
    }
}

/// `text` without its block comments (which nest) and its line comments, so
/// that the `*` of `/* x */` is no operator.
fn without_comments(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut depth = 0u32;
    let mut chars = text.chars().peekable();
    while let Some(c) = chars.next() {
        match (c, chars.peek()) {
            ('/', Some('*')) => {
                chars.next();
                depth += 1;
            }
            ('*', Some('/')) if depth > 0 => {
                chars.next();
                depth -= 1;
            }
            ('/', Some('/')) if depth == 0 => {
                for rest in chars.by_ref() {
                    if rest == '\n' {
                        break;
                    }
                }
            }
            _ if depth == 0 => out.push(c),
            _ => {}
        }
    }
    out
}

/// A literal, or a minus sign in front of one.
fn is_constant(pools: &AstPools, id: ExprId) -> bool {
    match pools.expr(id).kind {
        ExpressionKind::Literal(_) => true,
        ExpressionKind::Negate(inner) => is_constant(pools, inner),
        _ => false,
    }
}

impl Walk<'_> {
    /// The finding for one assignment of the body, if it moves a record of the
    /// walk.
    fn finding(&self, assign: &Assignment, cfg: &Cfg, for_stmt: NodeId) -> Option<Diagnostic> {
        let pools = self.ctx.pools;
        let choice: &IndexChoice = self.read.choice;
        let target = pools.expr(assign.target);
        let field = self.assigned_field(target)?;
        if !choice.parts.iter().any(|p| p.field == field) || choice.fixes(&field) {
            return None;
        }
        let value = match compound_of(self.ctx, assign) {
            Compound::Plain => value_of(pools, assign.value, &field)?,
            // The parser keeps the operand of `+=` and drops the sign: `f += n`
            // is `f` plus a positive `n`.
            Compound::Add if positive(pools, assign.value) => Value::Ahead,
            Compound::Add | Compound::Other => return None,
        };
        // A constant gives the same value on the second pass: it matters only
        // when something else in the body acts again.
        if matches!(value, Value::Constant(_)) && !self.acts {
            return None;
        }
        if let Some(conditions) = &self.conditions {
            if conditions.opaque.contains(&field) {
                return None;
            }
            if let Value::Constant(constant) = value {
                let mut bounds = conditions.bounds.iter().filter(|b| b.0 == field);
                if !bounds.all(|&(_, bound, n)| constant.is_some_and(|c| bound.holds(c, n))) {
                    return None;
                }
            }
        }
        // An assignment of a field that the `WHERE` fixes by equality takes
        // the record out of the range: it is not read again. A pass that
        // reaches the reported assignment and the next pass without one is
        // needed.
        let leaving: Vec<NodeIx> = self
            .assigned
            .iter()
            .filter(|(_, f)| *f != field && choice.fixes(f))
            .flat_map(|(stmt, _)| cfg.nodes_of(*stmt).iter().copied())
            .collect();
        if !loops_again(cfg, assign.stmt, for_stmt, &|n| leaving.contains(&n)) {
            return None;
        }
        let written = super::handle_support::quote(self.ctx.source, target.span);
        let mut d = warning(
            self.ctx,
            DB012,
            format!(
                "`{written}` is part of the index `{}` that this `FOR EACH` walks: the record can \
                 move ahead of the cursor and be read again",
                choice.name
            ),
            format!(
                "Read the records first with `REPEAT PRESELECT EACH`, or walk an index that does \
                 not hold `{written}`."
            ),
            target.span,
        );
        d.labels.push(Label {
            span: file_span(self.ctx, self.read.effect.at),
            message: format!("walks the index `{}`", choice.name),
        });
        Some(d)
    }

    /// The folded field that `target` assigns, when it is a field of the
    /// buffer that the loop reads.
    fn assigned_field(&self, target: &Expression) -> Option<String> {
        let name = field_name_of(self.ctx.pools, target)?;
        let refs = self.scopes.references();
        let at = refs.partition_point(|r| r.at.start < target.span.start);
        refs[at..]
            .iter()
            .take_while(|r| r.at.start < target.span.end)
            .any(|r| r.field && r.at.end == target.span.end && r.buffer == self.buffer)
            .then_some(name)
    }
}

/// The nodes that normal control flow reaches from `starts` without entering an
/// `avoid` node. An error that the block undoes and retries reads the same
/// record again, so the edges of a condition and a retry do not count.
fn flow_from(cfg: &Cfg, starts: &[NodeIx], avoid: &dyn Fn(NodeIx) -> bool) -> Vec<bool> {
    let mut seen = vec![false; cfg.node_count()];
    let mut stack: Vec<NodeIx> = starts.to_vec();
    for n in &stack {
        seen[n.index()] = true;
    }
    while let Some(n) = stack.pop() {
        for edge in cfg.successors(n) {
            let flows = !matches!(
                edge.kind,
                EdgeKind::Raise(_) | EdgeKind::Catch | EdgeKind::Throw | EdgeKind::Retry
            );
            if flows && !avoid(edge.to) && !std::mem::replace(&mut seen[edge.to.index()], true) {
                stack.push(edge.to);
            }
        }
    }
    seen
}

/// Whether the loop can run its next pass after the statement `stmt` having
/// run in this one, on a path that enters no `avoid` node: the head reaches
/// the statement, and the statement reaches the head.
fn loops_again(cfg: &Cfg, stmt: NodeId, for_stmt: NodeId, avoid: &dyn Fn(NodeIx) -> bool) -> bool {
    let Some(head) = cfg
        .nodes_of(for_stmt)
        .iter()
        .copied()
        .find(|&n| cfg.node(n).kind == NodeKind::Head)
    else {
        return false;
    };
    let nodes = cfg.nodes_of(stmt);
    let from_head = flow_from(cfg, &[head], avoid);
    let entered: Vec<NodeIx> = nodes
        .iter()
        .copied()
        .filter(|n| from_head[n.index()] && !avoid(*n))
        .collect();
    !entered.is_empty() && flow_from(cfg, &entered, avoid)[head.index()]
}
