//! `sensitive-field-serialized` lint (ABLSEC021), group `security`.
//!
//! Fires on `WRITE-JSON`, `WRITE-XML` and `SERIALIZE-ROW` of a buffer, a
//! temp-table or a dataset that holds a classified field.
//!
//! # Why
//!
//! These methods write every field of a record. A field that is added to the
//! table later, or that the temp-table takes with `LIKE`, leaves with the rest.
//!
//! # What is and is not reported
//!
//! The object is named in the call (`BUFFER b:`, `TEMP-TABLE t:`, `DATASET
//! d:`), or is a handle variable that holds one of these on every path.
//!
//! Not reported:
//!
//! - a field that the temp-table hides (`SERIALIZE-HIDDEN`, or
//!   `XML-NODE-TYPE "HIDDEN"`), and a hidden temp-table, buffer or dataset;
//! - any call of a file that hides a field at run time, as the field is not
//!   known;
//! - any call of a file with an include that did not arrive, which can hide
//!   one, and of a file whose parse recovered;
//! - a handle that comes from elsewhere: a parameter, a `CREATE`, a property;
//! - which entry point returns the data: oxabl does not follow that yet.

use std::collections::{BTreeMap, BTreeSet};

use oxabl_ast::{
    BufferTarget, ExprId, Expression, ExpressionKind, NodeId, ParameterType, Span, Statement,
    StatementKind, StmtList, XmlSerializeOptions,
};
use oxabl_common::{Diagnostic, Severity};
use oxabl_effects::FieldList;
use oxabl_flow::NodeIx;
use oxabl_lexer::{Kind, Token};
use oxabl_schema::TableId;
use oxabl_scope::{FileScopes, Table};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashMap;

use super::ABLSEC021;
use super::handle_support::warning;
use super::local_values::{Entries, Locals, NOTHING, Solved, SourceId};
use super::sensitive_support::{Classified, LIKE_CHAIN_MAX, bare, define_once};
use super::syntactic::{Visitor, walk_block};
use crate::groups;
use crate::shared::RunShared;

pub const NAME: &str = "sensitive-field-serialized";
pub const GROUP: &str = groups::SECURITY;
pub const DESCRIPTION: &str = "A record with a classified field written as JSON or XML";
pub const HELP: &str = "Write a temp-table that leaves the field out, or mark the field \
                        `SERIALIZE-HIDDEN` in the temp-table.";
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;

/// `object:HANDLE:TABLE-HANDLE` and longer give the same data.
const HANDLE_CHAIN_MAX: u32 = 4;

#[derive(Clone, Copy, PartialEq, Eq)]
enum Object {
    Buffer,
    TempTable,
    Dataset,
}

impl Object {
    fn label(self) -> &'static str {
        match self {
            Object::Buffer => "buffer",
            Object::TempTable => "temp-table",
            Object::Dataset => "dataset",
        }
    }
}

#[derive(Default, PartialEq)]
struct TempDef {
    like: Option<String>,
    hidden_fields: Vec<String>,
    hidden: bool,
}

/// The table of a buffer, folded, and whether the buffer is hidden.
#[derive(PartialEq, Eq)]
struct BufferDef {
    table: String,
    hidden: bool,
}

#[derive(Default)]
struct Declared {
    /// `None` for a name with two different definitions, here and in `buffers`.
    temp_tables: FxHashMap<String, Option<TempDef>>,
    buffers: FxHashMap<String, Option<BufferDef>>,
    datasets: FxHashMap<String, (Vec<String>, bool)>,
}

/// One `WRITE-JSON`, `WRITE-XML` or `SERIALIZE-ROW`.
struct Call {
    statement: NodeId,
    span: Span,
    method: &'static str,
    object: ExprId,
}

struct Found<'a, 'c> {
    ctx: &'a AnalysisContext<'c>,
    scopes: &'a FileScopes,
    tokens: &'a [Token],
    declared: Declared,
    calls: Vec<Call>,
    /// Each `BUFFER x`, `TEMP-TABLE x` and `DATASET x`; a [`SourceId`] is its
    /// place here, from 1.
    named: Vec<(Object, String, Option<TableId>)>,
    /// The source of each of those names, by where the name starts.
    named_at: FxHashMap<u32, SourceId>,
    /// The statements around the expression that is walked.
    open: Vec<(Span, NodeId)>,
}

fn contains(outer: Span, inner: Span) -> bool {
    outer.start <= inner.start && inner.end <= outer.end
}

fn hidden(options: Option<&XmlSerializeOptions>) -> bool {
    options.is_some_and(|o| o.serialize_hidden)
}

impl Found<'_, '_> {
    fn folded(&self, id: oxabl_ast::NameId) -> String {
        let written = self.ctx.pools.name(id);
        bare(written).to_ascii_lowercase()
    }

    /// The target of a buffer. Two or more databases need its database.
    fn folded_target(&self, id: oxabl_ast::NameId) -> String {
        if self.ctx.schema.is_multi() {
            self.ctx.pools.name(id).to_ascii_lowercase()
        } else {
            self.folded(id)
        }
    }

    /// The database table of the buffer that the name at `at` means, where the
    /// schema has two or more databases: a default buffer may be bound.
    fn buffer_table(&self, at: u32) -> Option<TableId> {
        if !self.ctx.schema.is_multi() {
            return None;
        }
        let references = self.scopes.references();
        let first = references.partition_point(|r| r.at.start < at);
        let reference = references[first..]
            .iter()
            .take_while(|r| r.at.start == at)
            .find(|r| !r.field)?;
        match self.scopes.buffer(reference.buffer).table {
            Table::Database { id, .. } => Some(id),
            _ => None,
        }
    }

    fn tokens_in(&self, span: Span) -> &[Token] {
        let from = self.tokens.partition_point(|t| t.start < span.start);
        let to = self.tokens.partition_point(|t| t.start < span.end);
        &self.tokens[from..to.max(from)]
    }

    /// Whether the definition of a temp-table field hides it. The tree does
    /// not keep the options after the field, so this reads the tokens up to
    /// the next field or index of the statement.
    fn hides_field(&self, field: Span, statement: Span) -> bool {
        let tokens = self.tokens_in(Span {
            start: field.start,
            end: statement.end,
        });
        let next = tokens
            .iter()
            .skip(1)
            .position(|t| matches!(t.kind, Kind::Field | Kind::Index));
        let tokens = next.map_or(tokens, |at| &tokens[..=at]);
        let hidden_node = |pair: &[Token]| {
            let value = self
                .ctx
                .source
                .get(pair[1].start as usize..pair[1].end as usize);
            pair[0].kind == Kind::XmlNodeType
                && value.is_some_and(|v| v.to_ascii_lowercase().contains("hidden"))
        };
        tokens.iter().any(|t| t.kind == Kind::SerializeHidden) || tokens.windows(2).any(hidden_node)
    }

    fn define(&mut self, stmt: &Statement) {
        match &stmt.kind {
            StatementKind::DefineTempTable(def) => {
                let table = TempDef {
                    like: def.like_table.as_ref().map(|t| self.folded(t.name)),
                    hidden_fields: def
                        .fields
                        .iter()
                        .filter(|f| self.hides_field(f.span, stmt.span))
                        .map(|f| self.folded(f.name.name))
                        .collect(),
                    hidden: hidden(def.xml_options.as_deref()),
                };
                let name = self.folded(def.name.name);
                define_once(&mut self.declared.temp_tables, name, table);
            }
            StatementKind::DefineBuffer {
                name,
                target,
                xml_options,
                ..
            } => {
                let (BufferTarget::Table(table) | BufferTarget::TempTable(table)) = target;
                let buffer = BufferDef {
                    table: self.folded_target(table.name),
                    hidden: hidden(xml_options.as_deref()),
                };
                let name = self.folded(name.name);
                define_once(&mut self.declared.buffers, name, buffer);
            }
            StatementKind::DefineParameter {
                param_type: ParameterType::Buffer { name, target },
                ..
            } => {
                let buffer = BufferDef {
                    table: self.folded_target(target.name),
                    hidden: false,
                };
                let name = self.folded(name.name);
                define_once(&mut self.declared.buffers, name, buffer);
            }
            StatementKind::DefineDataset(def) => {
                let buffers = def.buffers.iter().map(|b| self.folded(b.name)).collect();
                let dataset = (buffers, hidden(def.xml_options.as_deref()));
                let name = self.folded(def.name.name);
                self.declared.datasets.insert(name, dataset);
            }
            _ => {}
        }
    }

    /// Remember a name that follows `BUFFER`, `TEMP-TABLE` or `DATASET`.
    fn name_object(&mut self, expr: &Expression) {
        let ExpressionKind::Identifier(identifier) = &expr.kind else {
            return;
        };
        let at = self
            .tokens
            .partition_point(|t| t.start < identifier.span.start);
        let object = match at.checked_sub(1).map(|i| self.tokens[i].kind) {
            Some(Kind::Buffer) => Object::Buffer,
            Some(Kind::TempTable) => Object::TempTable,
            Some(Kind::Dataset) => Object::Dataset,
            _ => return,
        };
        let name = self.ctx.pools.name(identifier.name).to_string();
        let table = self.buffer_table(identifier.span.start);
        self.named.push((object, name, table));
        if let Ok(id) = SourceId::try_from(self.named.len()) {
            self.named_at.insert(identifier.span.start, id);
        }
    }
}

impl Visitor for Found<'_, '_> {
    fn statement(&mut self, stmt: &Statement) -> bool {
        while self
            .open
            .last()
            .is_some_and(|(s, _)| !contains(*s, stmt.span))
        {
            self.open.pop();
        }
        self.open.push((stmt.span, stmt.id));
        self.define(stmt);
        true
    }

    fn expression(&mut self, expr: &Expression) {
        self.name_object(expr);
        let ExpressionKind::MethodCall { object, method, .. } = &expr.kind else {
            return;
        };
        let written = self.ctx.pools.name(method.name);
        let Some(method) = ["WRITE-JSON", "WRITE-XML", "SERIALIZE-ROW"]
            .into_iter()
            .find(|m| m.eq_ignore_ascii_case(written))
        else {
            return;
        };
        while self
            .open
            .last()
            .is_some_and(|(s, _)| !contains(*s, expr.span))
        {
            self.open.pop();
        }
        if let Some(&(span, statement)) = self.open.last() {
            self.calls.push(Call {
                statement,
                span,
                method,
                object: *object,
            });
        }
    }
}

/// The expression under the members that give another handle of the same data.
fn handle_owner(ctx: &AnalysisContext, mut expr: ExprId) -> ExprId {
    for _ in 0..HANDLE_CHAIN_MAX {
        let ExpressionKind::MemberAccess { object, member } = &ctx.pools.expr(expr).kind else {
            break;
        };
        let member = ctx.pools.name(member.name);
        let same = ["HANDLE", "DEFAULT-BUFFER-HANDLE", "TABLE-HANDLE"]
            .iter()
            .any(|m| m.eq_ignore_ascii_case(member));
        if !same {
            break;
        }
        expr = *object;
    }
    expr
}

/// The source that a handle expression gives, and the variable that brought it.
fn source_of(
    ctx: &AnalysisContext,
    named_at: &FxHashMap<u32, SourceId>,
    expr: ExprId,
    held: &dyn Fn(&str) -> SourceId,
) -> (SourceId, Option<String>) {
    let node = ctx.pools.expr(handle_owner(ctx, expr));
    let ExpressionKind::Identifier(identifier) = &node.kind else {
        return (NOTHING, None);
    };
    if let Some(&id) = named_at.get(&identifier.span.start) {
        return (id, None);
    }
    let name = ctx.pools.name(identifier.name);
    (held(name), Some(name.to_string()))
}

impl Declared {
    /// The fields that the temp-table `name` and those it is `LIKE` hide, or
    /// `None` when one of them is hidden as a whole or has two definitions.
    fn hidden_fields(&self, name: &str) -> Option<BTreeSet<&str>> {
        let mut out = BTreeSet::new();
        let mut name = name;
        for _ in 0..LIKE_CHAIN_MAX {
            let Some(table) = self.temp_tables.get(name) else {
                break;
            };
            let table = table.as_ref()?;
            if table.hidden {
                return None;
            }
            out.extend(table.hidden_fields.iter().map(String::as_str));
            let Some(like) = &table.like else {
                break;
            };
            name = like;
        }
        Some(out)
    }

    /// The classified fields that are written for the table `name`.
    fn of_table(&self, data: &mut Classified, name: &str, out: &mut BTreeSet<SourceId>) {
        let Some(hidden) = self.hidden_fields(name) else {
            return;
        };
        let ids = if self.temp_tables.contains_key(name) {
            let table = Table::TempTable {
                name: name.to_string(),
                no_undo: false,
            };
            data.of_record(&table, &FieldList::All)
        } else {
            data.of_named_record(name)
        };
        for id in ids {
            let written = &data.field(id).name;
            let field = written
                .rsplit_once('.')
                .map_or(written.as_str(), |(_, f)| f);
            if !hidden.contains(field.to_ascii_lowercase().as_str()) {
                out.insert(id);
            }
        }
    }

    fn of_buffer(
        &self,
        data: &mut Classified,
        name: &str,
        bound: Option<TableId>,
        out: &mut BTreeSet<SourceId>,
    ) {
        match self.buffers.get(name) {
            Some(Some(buffer)) if !buffer.hidden => self.of_table(data, &buffer.table, out),
            Some(_) => {}
            // The default buffer of a table.
            None => match bound {
                Some(id) => out.extend(data.of_table_record(id)),
                None => self.of_table(data, name, out),
            },
        }
    }

    /// The classified fields that a call on `name` writes.
    fn written(
        &self,
        data: &mut Classified,
        (object, name, bound): &(Object, String, Option<TableId>),
    ) -> BTreeSet<SourceId> {
        let name = name.to_ascii_lowercase();
        let mut out = BTreeSet::new();
        match object {
            Object::Buffer => self.of_buffer(data, &name, *bound, &mut out),
            Object::TempTable if self.temp_tables.contains_key(&name) => {
                self.of_table(data, &name, &mut out);
            }
            Object::TempTable => {}
            Object::Dataset => {
                if let Some((buffers, false)) = self.datasets.get(&name) {
                    for buffer in buffers {
                        self.of_buffer(data, buffer, None, &mut out);
                    }
                }
            }
        }
        out
    }
}

/// Whether the file hides a field through a handle.
fn hides_at_run_time(tokens: &[Token]) -> bool {
    tokens.windows(2).any(|pair| {
        pair[0].kind == Kind::Colon
            && matches!(pair[1].kind, Kind::SerializeHidden | Kind::XmlNodeType)
    })
}

/// Run the check over one file.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    // An include that did not arrive can hide a field through a handle.
    if ctx.lint_severities.field_classes().is_empty()
        || ctx.parse_recovered
        || !ctx.elided_includes.is_empty()
    {
        return Vec::new();
    }
    let tokens = shared.tokens(ctx);
    let scopes = shared.scopes(program, ctx);
    let mut found = Found {
        ctx,
        scopes,
        tokens,
        declared: Declared::default(),
        calls: Vec::new(),
        named: Vec::new(),
        named_at: FxHashMap::default(),
        open: Vec::new(),
    };
    walk_block(&mut found, ctx.pools, program);
    if found.calls.is_empty() || found.named.is_empty() || hides_at_run_time(tokens) {
        return Vec::new();
    }
    let mut data = Classified::declared(program, ctx, scopes);
    let flow = shared.flow(program, ctx);
    let locals = Locals::new(program, ctx, flow, tokens, Entries::default());
    // A handle of data with no classified field gives nothing, so that a join
    // with such a path holds nothing.
    let fields: Vec<BTreeSet<SourceId>> = found
        .named
        .iter()
        .map(|named| found.declared.written(&mut data, named))
        .collect();
    let at = |id: SourceId| (id as usize).checked_sub(1);
    let value_of = |expr: ExprId, held: &dyn Fn(&str) -> SourceId| {
        let id = source_of(ctx, &found.named_at, expr, held).0;
        let classified = at(id).and_then(|i| fields.get(i));
        classified.map_or(NOTHING, |f| if f.is_empty() { NOTHING } else { id })
    };
    let mut solved = FxHashMap::default();
    let mut out = Vec::new();
    for call in &found.calls {
        let (unit, nodes) = flow
            .find_stmt(call.statement)
            .map_or((None, &[][..]), |(cfg, nodes)| (Some(cfg), nodes));
        let held = |name: &str| {
            let facts = unit.and_then(|cfg| {
                solved
                    .entry(cfg.id())
                    .or_insert_with(|| locals.solve(cfg, &value_of))
                    .as_ref()
            });
            facts.map_or(NOTHING, |f| held_at(f, nodes, name))
        };
        let held = std::cell::RefCell::new(held);
        let (id, variable) = source_of(ctx, &found.named_at, call.object, &|name| {
            held.borrow_mut()(name)
        });
        let Some((i, (object, name, _))) = at(id).and_then(|i| Some((i, found.named.get(i)?)))
        else {
            continue;
        };
        if !fields[i].is_empty() {
            let holder = variable.map_or_else(
                || format!("{} `{name}`", object.label()),
                |v| format!("{} `{name}`, held by `{v}`,", object.label()),
            );
            out.push(diagnostic(ctx, &data, call, &holder, &fields[i]));
        }
    }
    out
}

/// What the variable `name` holds at every node of one statement.
fn held_at(facts: &Solved, nodes: &[NodeIx], name: &str) -> SourceId {
    nodes
        .iter()
        .map(|&n| facts.held(n, name))
        .min()
        .unwrap_or(NOTHING)
}

fn diagnostic(
    ctx: &AnalysisContext,
    data: &Classified,
    call: &Call,
    holder: &str,
    ids: &BTreeSet<SourceId>,
) -> Diagnostic {
    let fields: BTreeMap<&str, String> = ids
        .iter()
        .map(|&id| {
            let field = data.field(id);
            let text = format!("`{}` ({})", field.name, field.classes.names());
            (field.name.as_str(), text)
        })
        .collect();
    let noun = if fields.len() == 1 { "field" } else { "fields" };
    let listed: Vec<String> = fields.into_values().collect();
    warning(
        ctx,
        ABLSEC021,
        format!(
            "`{}` writes {holder} with the classified {noun} {}",
            call.method,
            listed.join(", ")
        ),
        HELP.to_string(),
        call.span,
    )
}
