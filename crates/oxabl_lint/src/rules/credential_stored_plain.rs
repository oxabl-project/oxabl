//! `credential-stored-plain` lint (ABLSEC022), group `security`.
//!
//! Fires on a statement that stores a value in a `credential` field of the
//! database, where the source of the value is known and no digest or
//! encryption function made it.
//!
//! # Why
//!
//! Whoever reads the database, a dump or a backup then has the credential.
//!
//! ```toml
//! [workspace.schema.classes]
//! credential = ["Account.Password"]
//! ```
//!
//! # What is and is not reported
//!
//! The sources are a literal, a value from the screen (`UPDATE`, `SET`,
//! `INSERT`, `ASSIGN name.`, `INPUT [FRAME f] name`, `SCREEN-VALUE`), a parameter, and
//! another field: a database field with a class that is not `credential`, or a
//! field of a temp-table that the file fills with a known source. A part or another form of one of these that a built-in
//! function gives, a concatenation, and a local variable that holds one on
//! every path count too.
//!
//! Every other value is silent: what `ENCODE`, a digest, `ENCRYPT`, a routine
//! or a method returns, and a variable that the rule cannot follow. So are:
//!
//! - an empty value, `?` and zero;
//! - a database field with no class, which can hold a digest already;
//! - a source field that is a `credential` itself, or that the file fills
//!   with another value;
//! - a field of a temp-table that the file neither fills with a known source
//!   nor gets as a parameter, or one of a file with an include that did not
//!   arrive;
//! - a variable after text that did not arrive, and anything in a file whose
//!   parse recovered;
//! - a field with an `ASSIGN` schema trigger, which can change the value;
//! - a temp-table target: it stores nothing.

use std::borrow::Cow;
use std::cell::Cell;
use std::collections::BTreeMap;

use oxabl_ast::{
    AstPools, ExprId, ExpressionKind, HandleParamKind, Literal, NodeId, ParameterDirection,
    ParameterType, Span, Statement, StatementKind, StmtList,
};
use oxabl_common::{Diagnostic, FieldClass, Severity};
use oxabl_effects::{FieldAccess, FileEffects, RecordUseKind};
use oxabl_flow::{FileFlow, NodeIx, UnitId};
use oxabl_lexer::{Kind, Token};
use oxabl_schema::fold_atom;
use oxabl_scope::Table;
use oxabl_semantic::AnalysisContext;
use rustc_hash::{FxHashMap, FxHashSet};

use super::ABLSEC022;
use super::handle_support::warning;
use super::local_values::{Entries, Locals, NOTHING, Solved, SourceId};
use super::security_support::is_misread_record;
use super::sensitive_support::{Classified, bare, gives_on, label_of};
use super::syntactic::{Visitor, walk_block};
use crate::groups;
use crate::shared::RunShared;

pub const NAME: &str = "credential-stored-plain";
pub const GROUP: &str = groups::SECURITY;
pub const DESCRIPTION: &str = "A credential field stored with no digest or encryption";
pub const HELP: &str = "Store what a digest function such as `MESSAGE-DIGEST` returns, or what \
                        `ENCRYPT` returns when the program must read the value back.";
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;

// The sources. Where a value has two, the higher one is named.
const LITERAL: SourceId = 1;
const FIELD: SourceId = 2;
const PARAMETER: SourceId = 3;
const SCREEN: SourceId = 4;

/// What an expression gives.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Value {
    /// Nothing to protect: `""`, `?` or zero.
    Empty,
    Plain(SourceId),
    /// It may be protected, or the rule cannot tell.
    Unknown,
}

/// A value, and the variable that brought its source.
#[derive(Clone, Copy)]
struct Judged<'a> {
    value: Value,
    variable: Option<&'a str>,
}

impl<'a> Judged<'a> {
    const UNKNOWN: Self = Judged::of(Value::Unknown);

    const fn of(value: Value) -> Self {
        Judged {
            value,
            variable: None,
        }
    }

    /// A value made of both.
    fn join(self, other: Self) -> Self {
        match (self.value, other.value) {
            (Value::Unknown, _) | (_, Value::Empty) => self,
            (_, Value::Unknown) | (Value::Empty, _) => other,
            (Value::Plain(a), Value::Plain(b)) => {
                if b > a {
                    other
                } else {
                    self
                }
            }
        }
    }
}

/// A field, by its folded table and name.
type FieldKey = (String, String);

fn key_of(table: &Table, field: &str) -> FieldKey {
    // Two tables of one name in two databases are two keys.
    let name = match table {
        Table::Database {
            database: Some(_), ..
        } => table.qualified_name().unwrap_or_default(),
        _ => Cow::Borrowed(bare(table.name())),
    };
    (name.to_ascii_lowercase(), field.to_ascii_lowercase())
}

/// A statement that stores values.
struct Store {
    id: NodeId,
    span: Span,
    /// Target and value; none when the screen fills the fields.
    pairs: Vec<(ExprId, ExprId)>,
}

struct Stores<'a> {
    pools: &'a AstPools,
    found: Vec<Store>,
    /// The temp-tables that are input parameters, folded.
    parameters: FxHashSet<String>,
}

impl Visitor for Stores<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        let pools = self.pools;
        let pairs = |list| pools.assigns(list).iter().map(|a| (a.target, a.value));
        let pairs = match &stmt.kind {
            StatementKind::Assignment { target, value } => vec![(*target, *value)],
            StatementKind::Assign { assignments }
            | StatementKind::BufferCopy { assignments, .. } => pairs(*assignments).collect(),
            StatementKind::Update { .. } | StatementKind::Set { .. } => Vec::new(),
            StatementKind::DefineParameter {
                direction: ParameterDirection::Input | ParameterDirection::InputOutput,
                param_type:
                    ParameterType::Handle {
                        kind: HandleParamKind::Table,
                        name,
                        ..
                    },
            } => {
                let name = pools.name(name.name).to_ascii_lowercase();
                self.parameters.insert(name);
                return true;
            }
            _ => return true,
        };
        self.found.push(Store {
            id: stmt.id,
            span: stmt.span,
            pairs,
        });
        true
    }
}

/// What the file says about the fields it reads and writes.
struct Fields<'a> {
    /// The classes, through the temp-tables of the file.
    data: Classified<'a>,
    /// Each read of a field, by the end of its name: where the name starts,
    /// and the field.
    reads: BTreeMap<u32, (u32, Table, String)>,
    /// What the file gives each field that it writes.
    written: FxHashMap<FieldKey, Value>,
    /// The temp-tables whose records something else fills, folded.
    filled: FxHashSet<String>,
    /// An include did not arrive, so something else can fill any temp-table.
    incomplete: bool,
    parameters: FxHashSet<String>,
}

impl Fields<'_> {
    /// What a read of a field gives.
    fn source(&self, table: &Table, field: &str) -> Value {
        if self.data.of(table, field).contains(FieldClass::Credential) {
            return Value::Unknown;
        }
        let key = key_of(table, field);
        let written = self.written.get(&key).copied();
        if written == Some(Value::Unknown) {
            return Value::Unknown;
        }
        match table {
            // A field with no class may hold a digest, which nothing here says.
            Table::Database { .. } if self.data.of(table, field).is_empty() => Value::Unknown,
            Table::Database { .. } => Value::Plain(FIELD),
            Table::TempTable { .. } if self.incomplete || self.filled.contains(&key.0) => {
                Value::Unknown
            }
            Table::TempTable { .. } if self.parameters.contains(&key.0) => Value::Plain(PARAMETER),
            Table::TempTable { .. } if matches!(written, Some(Value::Plain(_))) => {
                Value::Plain(FIELD)
            }
            Table::TempTable { .. }
            | Table::Ambiguous { .. }
            | Table::NotKnown { .. }
            | Table::Unknown(_) => Value::Unknown,
        }
    }
}

struct Values<'a, 'c> {
    ctx: &'a AnalysisContext<'c>,
    tokens: &'a [Token],
}

impl<'c> Values<'_, 'c> {
    /// What `expr` gives, where `held` gives the source of a variable. With no
    /// `fields`, a read of a field is unknown.
    fn judge(
        &self,
        fields: Option<&Fields>,
        expr: ExprId,
        held: &dyn Fn(&str) -> SourceId,
    ) -> Judged<'c> {
        let pools: &'c AstPools = self.ctx.pools;
        let node = pools.expr(expr);
        let first = self.tokens.partition_point(|t| t.start < node.span.start);
        // The tree does not keep the `INPUT` of `INPUT [FRAME f] name`. It
        // is part of the name's node, and of each node that starts with it.
        let named = matches!(
            node.kind,
            ExpressionKind::Identifier(_)
                | ExpressionKind::FieldAccess { .. }
                | ExpressionKind::ArrayAccess { .. }
        );
        if named
            && self
                .tokens
                .get(first)
                .is_some_and(|t| t.kind == Kind::Input)
        {
            return Judged::of(Value::Plain(SCREEN));
        }
        let of = |expr| self.judge(fields, expr, held);
        match &node.kind {
            ExpressionKind::Literal(literal) => Judged::of(self.literal(literal)),
            ExpressionKind::Identifier(identifier) => match self.field_at(fields, node.span) {
                Some(value) => Judged::of(value),
                None => {
                    let name = pools.name(identifier.name);
                    match held(name) {
                        NOTHING => Judged::UNKNOWN,
                        source => Judged {
                            value: Value::Plain(source),
                            variable: Some(name),
                        },
                    }
                }
            },
            ExpressionKind::FieldAccess { .. } => self
                .field_at(fields, node.span)
                .map_or(Judged::UNKNOWN, Judged::of),
            ExpressionKind::MemberAccess { member, .. } => {
                let member = pools.name(member.name);
                if member.eq_ignore_ascii_case("SCREEN-VALUE")
                    || member.eq_ignore_ascii_case("INPUT-VALUE")
                {
                    Judged::of(Value::Plain(SCREEN))
                } else {
                    Judged::UNKNOWN
                }
            }
            ExpressionKind::ArrayAccess { array, .. } => of(*array),
            ExpressionKind::Add(a, b)
            | ExpressionKind::Minus(a, b)
            | ExpressionKind::Multiply(a, b)
            | ExpressionKind::Divide(a, b)
            | ExpressionKind::Modulo(a, b)
            | ExpressionKind::IfThenElse(_, a, b) => of(*a).join(of(*b)),
            ExpressionKind::Negate(a) => of(*a),
            ExpressionKind::FunctionCall { name, arguments } => {
                let name = pools.name(name.name);
                pools
                    .exprs(*arguments)
                    .iter()
                    .enumerate()
                    .filter(|&(at, _)| gives_on(name, at))
                    // In an argument of a built-in function, `INPUT` can only
                    // be the screen value, and the tree keeps it as a mode.
                    .map(|(_, &argument)| match pools.argument_mode(argument) {
                        Some(ParameterDirection::Input) => Judged::of(Value::Plain(SCREEN)),
                        _ => of(argument),
                    })
                    .reduce(Judged::join)
                    .unwrap_or(Judged::UNKNOWN)
            }
            _ => Judged::UNKNOWN,
        }
    }

    fn literal(&self, literal: &Literal) -> Value {
        let empty = match literal {
            Literal::String(s) => self.ctx.pools.name(s.value).trim().is_empty(),
            Literal::Integer(i) => {
                let value = i.value;
                value == 0
            }
            Literal::Decimal(d) => d.value.is_zero(),
            Literal::Boolean(_) | Literal::Date(_) | Literal::Unknown(_) => true,
        };
        if empty {
            Value::Empty
        } else {
            Value::Plain(LITERAL)
        }
    }

    /// What the field that `expr` reads gives, when it reads one.
    fn field_at(&self, fields: Option<&Fields>, expr: Span) -> Option<Value> {
        let fields = fields?;
        let (start, table, field) = fields.reads.get(&expr.end)?;
        (*start >= expr.start).then(|| fields.source(table, field))
    }
}

/// The flow facts of one file, solved for each routine when a statement of it
/// is judged.
struct Flows<'s, 'a, 'c> {
    flow: &'s FileFlow,
    locals: &'s Locals<'a, 'c>,
    value_of: &'s super::local_values::ValueOf<'s>,
    solved: FxHashMap<UnitId, Option<Solved<'s, 'a, 'c>>>,
}

impl Flows<'_, '_, '_> {
    /// What each variable holds before the statement, on every path to it.
    fn held(&mut self, statement: NodeId) -> impl Fn(&str) -> SourceId {
        let (cfg, nodes): (_, &[NodeIx]) = self
            .flow
            .find_stmt(statement)
            .map_or((None, &[][..]), |(cfg, nodes)| (Some(cfg), nodes));
        let locals = self.locals;
        let value_of = self.value_of;
        let facts = cfg.and_then(|cfg| {
            self.solved
                .entry(cfg.id())
                .or_insert_with(|| locals.solve(cfg, value_of))
                .as_ref()
        });
        move |name: &str| {
            facts.map_or(NOTHING, |f| {
                nodes
                    .iter()
                    .map(|&n| f.held(n, name))
                    .min()
                    .unwrap_or(NOTHING)
            })
        }
    }
}

/// The variable that `expr` names alone.
fn named(pools: &AstPools, expr: ExprId) -> Option<&str> {
    match &pools.expr(expr).kind {
        ExpressionKind::Identifier(i) => Some(pools.name(i.name)),
        _ => None,
    }
}

/// Judge each value that a pair of a statement stores. A variable that an
/// earlier pair of the statement assigns is unknown.
fn each_pair(
    values: &Values,
    fields: Option<&Fields>,
    flows: &mut Flows,
    store: &Store,
    mut found: impl FnMut(Span, Span, Judged),
) {
    if store.pairs.is_empty() {
        return;
    }
    let pools = values.ctx.pools;
    let held = flows.held(store.id);
    let assigned: Cell<usize> = Cell::new(0);
    let held = |name: &str| {
        let earlier = &store.pairs[..assigned.get()];
        let changed = earlier
            .iter()
            .any(|&(target, _)| named(pools, target).is_some_and(|t| t.eq_ignore_ascii_case(name)));
        if changed { NOTHING } else { held(name) }
    };
    for (at, &(target, value)) in store.pairs.iter().enumerate() {
        assigned.set(at);
        let judged = values.judge(fields, value, &held);
        found(pools.expr(target).span, pools.expr(value).span, judged);
    }
}

/// A field that a statement writes.
struct Written {
    table: Table,
    field: String,
    statement: u32,
}

/// The field writes of the file, by where the field name starts.
fn writes_of(effects: &FileEffects) -> BTreeMap<u32, Written> {
    effects
        .field_uses()
        .iter()
        .filter(|u| matches!(u.access, FieldAccess::Write(_)))
        .map(|u| {
            let written = Written {
                table: u.table.clone(),
                field: u.field.clone(),
                statement: u.statement.start,
            };
            (u.at.start, written)
        })
        .collect()
}

/// The reads, and the temp-tables that are filled as a whole.
fn fields_of<'a>(
    ctx: &AnalysisContext,
    data: Classified<'a>,
    effects: &FileEffects,
    tokens: &[Token],
    parameters: FxHashSet<String>,
) -> Fields<'a> {
    let reads = effects
        .field_uses()
        .iter()
        .filter(|u| u.access == FieldAccess::Read)
        .map(|u| (u.at.end, (u.at.start, u.table.clone(), u.field.clone())))
        .collect();
    let mut filled: FxHashSet<String> = effects
        .record_uses()
        .iter()
        .filter(|u| {
            matches!(
                u.kind,
                RecordUseKind::BufferCopyTarget
                    | RecordUseKind::RawTransferTarget
                    | RecordUseKind::Import
            )
        })
        .map(|u| key_of(&u.table, "").0)
        .collect();
    // A call that takes `OUTPUT TABLE t` fills it.
    for three in tokens.windows(3) {
        if matches!(three[0].kind, Kind::Output | Kind::InputOutput) && three[1].kind == Kind::Table
        {
            let name = ctx
                .source
                .get(three[2].start as usize..three[2].end as usize);
            filled.extend(name.map(str::to_ascii_lowercase));
        }
    }
    Fields {
        data,
        reads,
        written: FxHashMap::default(),
        filled,
        incomplete: !ctx.elided_includes.is_empty(),
        parameters,
    }
}

/// What the file gives each field that it writes, judged without the value
/// of any field.
fn written_values(
    values: &Values,
    flows: &mut Flows,
    stores: &[Store],
    writes: &BTreeMap<u32, Written>,
) -> FxHashMap<FieldKey, Value> {
    let mut out: FxHashMap<FieldKey, Value> = FxHashMap::default();
    let mut give = |write: &Written, value: Value| {
        let held = out
            .entry(key_of(&write.table, &write.field))
            .or_insert(Value::Empty);
        *held = Judged::of(*held).join(Judged::of(value)).value;
    };
    let mut judged_writes: FxHashSet<u32> = FxHashSet::default();
    for store in stores {
        each_pair(values, None, flows, store, |target, _, judged| {
            for (&at, write) in writes.range(target.start..target.end) {
                judged_writes.insert(at);
                give(write, judged.value);
            }
        });
    }
    // `UPDATE` and `SET` take what the screen has; another write is unknown.
    let screen: FxHashSet<u32> = stores
        .iter()
        .filter(|s| s.pairs.is_empty())
        .map(|s| s.span.start)
        .collect();
    for (at, write) in writes {
        if judged_writes.contains(at) {
            continue;
        }
        let value = if screen.contains(&write.statement) {
            Value::Plain(SCREEN)
        } else {
            Value::Unknown
        };
        give(write, value);
    }
    out
}

/// Whether the field stores a `credential` as the program gives it.
fn is_stored(ctx: &AnalysisContext, data: &Classified, table: &Table, field: &str) -> bool {
    let Table::Database { id, .. } = table else {
        return false;
    };
    if !data.of(table, field).contains(FieldClass::Credential) {
        return false;
    }
    let column = fold_atom(field);
    let triggers = ctx
        .schema
        .get_by_id(*id)
        .and_then(|t| t.fields.iter().find(|f| f.name == column))
        .and_then(|f| f.details.as_ref());
    !triggers.is_some_and(|d| {
        d.triggers
            .iter()
            .any(|t| t.event.eq_ignore_ascii_case("ASSIGN"))
    })
}

/// Run the check over one file.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    if ctx.lint_severities.field_classes().is_empty() || ctx.parse_recovered {
        return Vec::new();
    }
    let effects = shared.effects(program, ctx);
    let writes = writes_of(effects);
    let data = Classified::declared(program, ctx, shared.scopes(program, ctx));
    let inputs = effects
        .record_uses()
        .iter()
        .any(|u| u.kind == RecordUseKind::Input);
    let stores_a_credential = writes
        .values()
        .any(|w| is_stored(ctx, &data, &w.table, &w.field));
    if !stores_a_credential && !inputs {
        return Vec::new();
    }
    let mut stores = Stores {
        pools: ctx.pools,
        found: Vec::new(),
        parameters: FxHashSet::default(),
    };
    walk_block(&mut stores, ctx.pools, program);
    let tokens = shared.tokens(ctx);
    let values = Values { ctx, tokens };
    let data = Classified::declared(program, ctx, shared.scopes(program, ctx));
    let mut fields = fields_of(ctx, data, effects, tokens, stores.parameters);
    let flow = shared.flow(program, ctx);
    let entries = Entries {
        parameter: PARAMETER,
        screen: SCREEN,
    };
    let locals = Locals::new(program, ctx, flow, tokens, entries);
    let source = |judged: Judged| match judged.value {
        Value::Plain(source) => source,
        Value::Empty | Value::Unknown => NOTHING,
    };

    let without =
        |expr: ExprId, held: &dyn Fn(&str) -> SourceId| source(values.judge(None, expr, held));
    let mut flows = Flows {
        flow,
        locals: &locals,
        value_of: &without,
        solved: FxHashMap::default(),
    };
    fields.written = written_values(&values, &mut flows, &stores.found, &writes);

    let with = |expr: ExprId, held: &dyn Fn(&str) -> SourceId| {
        source(values.judge(Some(&fields), expr, held))
    };
    let mut flows = Flows {
        flow,
        locals: &locals,
        value_of: &with,
        solved: FxHashMap::default(),
    };
    let mut out = judged_stores(&values, &fields, &mut flows, &stores.found, &writes);
    out.extend(whole_records(ctx, effects, &fields.data));
    // A statement can name a field twice, alone or with its record.
    out.sort_by(|a, b| {
        (a.span.span.start, a.span.span.end, &a.message).cmp(&(
            b.span.span.start,
            b.span.span.end,
            &b.message,
        ))
    });
    out.dedup_by(|a, b| a.span == b.span && a.message == b.message);
    out
}

/// The statements that store a value with a known source in a credential.
fn judged_stores(
    values: &Values,
    fields: &Fields,
    flows: &mut Flows,
    stores: &[Store],
    writes: &BTreeMap<u32, Written>,
) -> Vec<Diagnostic> {
    let ctx = values.ctx;
    let stored = |write: &Written| is_stored(ctx, &fields.data, &write.table, &write.field);
    let mut out = Vec::new();
    for store in stores {
        each_pair(
            values,
            Some(fields),
            flows,
            store,
            |target, value, judged| {
                let Value::Plain(source) = judged.value else {
                    return;
                };
                for (_, write) in writes.range(target.start..target.end) {
                    if stored(write) {
                        let span = Span {
                            start: target.start,
                            end: value.end,
                        };
                        out.push(diagnostic(ctx, write, source, judged.variable, span));
                    }
                }
            },
        );
        if store.pairs.is_empty() {
            for write in writes.values() {
                if write.statement == store.span.start && stored(write) {
                    out.push(diagnostic(ctx, write, SCREEN, None, store.span));
                }
            }
        }
    }
    out
}

/// `UPDATE`, `SET`, `INSERT` and `ASSIGN` of a whole record that holds a
/// credential.
fn whole_records(
    ctx: &AnalysisContext,
    effects: &FileEffects,
    data: &Classified,
) -> Vec<Diagnostic> {
    let mut out = Vec::new();
    for used in effects.record_uses() {
        if used.kind != RecordUseKind::Input
            || !used.table.is_database()
            || is_misread_record(ctx, &used.table, used.at, used.statement)
        {
            continue;
        }
        for field in data.fields_of(&used.table, &used.fields) {
            if is_stored(ctx, data, &used.table, &field) {
                let write = Written {
                    table: used.table.clone(),
                    field,
                    statement: used.statement.start,
                };
                out.push(diagnostic(ctx, &write, SCREEN, None, used.statement));
            }
        }
    }
    out
}

fn diagnostic(
    ctx: &AnalysisContext,
    write: &Written,
    source: SourceId,
    variable: Option<&str>,
    span: Span,
) -> Diagnostic {
    let what = match source {
        LITERAL => "a literal",
        FIELD => "another field",
        PARAMETER => "a parameter",
        _ => "a value from the screen",
    };
    let what = variable.map_or_else(
        || what.to_string(),
        |v| format!("`{v}`, which holds {what},"),
    );
    let table = label_of(ctx.schema, &write.table);
    warning(
        ctx,
        ABLSEC022,
        format!(
            "The credential field `{table}.{}` gets {what} with no digest or \
             encryption function",
            write.field
        ),
        HELP.to_string(),
        span,
    )
}
