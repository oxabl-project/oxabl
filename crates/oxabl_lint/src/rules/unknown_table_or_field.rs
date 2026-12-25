//! `unknown-table-or-field` lint (LINT0003).
//!
//! Fires on field-access references whose resolution is
//! [`Resolution::Unresolved { reason: NoSchema | NotInScope }`] *and* the
//! context has `schema_loaded == true`. When schema is absent, this rule
//! emits zero diagnostics — matching the R7 "schema is first-class but
//! optional" decision.
//!
//! The rule became live with schema-backed resolution: the resolve pass
//! validates fields against the loaded schema (buffer → `table_id` →
//! `Table::get_field`), emitting `Resolved` for real fields and
//! `NotInScope` for absent ones — so a `bCust.NoSuchField` or
//! `Ghost.Field` under a loaded schema now fires here. Fields the
//! resolver cannot check (temp-table buffers, and the cross-file
//! `External` / `AbsentFromWorkspace` / `PresentButUnusable` / `Unknowable` resolutions) stay
//! silent by design — the match above is positive on the two reported
//! reasons, so a new reason is skip-listed without an edit here.
//!
//! A table that is only named in a record phrase (`FOR EACH`, `FIND`,
//! `DEFINE BUFFER ... FOR`) is not checked: the resolver binds an unknown name
//! there to a buffer without a schema table, because the name may be a
//! temp-table or buffer the file cannot see (an include, a superclass). An
//! unknown qualifier on a field reference is `undefined-symbol`'s.
//!
//! An entry of a `DISPLAY ... EXCEPT` list is a field of the displayed record
//! (OpenEdge refuses an entry that is not, error 442). `EXCEPT` takes exactly
//! one record, so the entries are judged only when the statement has one item
//! and the resolve pass found that record. A bare entry that is no field of it
//! is reported. A qualified entry must name that record: it is reported when it
//! names no field of it, and when its qualifier is another table, a temp-table
//! or an unknown name (error 201, "Unknown Field or Variable name"). A
//! statement with several items stays silent: the compiler refuses it with
//! error 1496, and oxabl does not report that error. `LINT0001` reads the items
//! and never the entries, so an unknown qualifier of an entry is this rule's
//! alone, as the unknown field it makes.
//!
//! The operand of `NEXT-VALUE` / `CURRENT-VALUE` (and the dynamic forms with a
//! string literal) resolves against the schema's sequences the same way: a name
//! the loaded schema does not declare is reported as an unknown sequence.
//!
//! A finding names the field or sequence that is clearly near the written one
//! (`docs/design/finding-hints.md`).

use oxabl_ast::{
    ExprId, ExprList, ExpressionKind, OnAction, OnKind, Span, Statement, StatementKind, StmtList,
    StreamOperation,
};
use oxabl_common::{Diagnostic, FileSpan};
use oxabl_schema::TableId;
use oxabl_semantic::{AnalysisContext, Resolution, Semantic, UnresolvedReason, sequence_operand};

use super::LINT0003;
use super::spelling::{Speller, suggest};

/// The names that a finding can mean.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Names {
    Fields(TableId),
    Sequences,
}

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    if !ctx.schema_loaded {
        return Vec::new();
    }
    let mut v = Visitor {
        sem,
        ctx,
        diags: Vec::new(),
        speller: Speller::default(),
        except_record: None,
    };
    // Each finding is at a name that the resolve pass left unresolved for such
    // a reason, so a file without one is not walked.
    let unknown =
        |r: &Resolution| matches!(r, Resolution::Unresolved { reason, .. } if is_unknown(*reason));
    if sem.references.iter().any(|(_, r)| unknown(r)) {
        v.walk_block(program);
    }
    v.diags
}

/// Whether a field that is unresolved for `reason` is unknown. An unknown
/// sequence or `EXCEPT` entry is one of these too.
fn is_unknown(reason: UnresolvedReason) -> bool {
    matches!(
        reason,
        UnresolvedReason::NoSchema | UnresolvedReason::NotInScope
    )
}

struct Visitor<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
    speller: Speller<Names>,
    /// Set in an `EXCEPT` list: the fields of the displayed record. A hint
    /// there names no field of another record.
    except_record: Option<Option<Names>>,
}

impl Visitor<'_> {
    /// Report the unknown `name` at `span`, with a hint from `names`. `phrase`
    /// is the source that a fix of the name changes.
    fn report(
        &mut self,
        message: String,
        name: &str,
        span: Span,
        phrase: Span,
        names: Option<Names>,
    ) {
        let at = |span| FileSpan {
            file: self.ctx.file_id,
            span,
        };
        let diagnostic = Diagnostic::error(LINT0003, message, at(span));
        let Some(names) = names else {
            self.diags.push(diagnostic);
            return;
        };
        let schema = self.ctx.schema;
        let near = self.speller.near(names, name, 0, || {
            let (fields, sequences) = match names {
                Names::Fields(table) => (schema.get_by_id(table), None),
                Names::Sequences => (None, Some(schema.sequences())),
            };
            fields
                .into_iter()
                .flat_map(|table| table.fields.iter().map(|f| f.display_name.as_str()))
                .chain(
                    sequences
                        .into_iter()
                        .flatten()
                        .map(|s| s.display_name.as_str()),
                )
                .map(|name| (name, 0))
        });
        self.diags
            .push(suggest(diagnostic, near, at(span), at(phrase)));
    }

    /// The fields that a field after `qualifier` can be.
    fn fields_of(&self, qualifier: ExprId) -> Option<Names> {
        let qualifier = self.ctx.pools.expr(qualifier);
        let Some(Resolution::Resolved(record)) = self.sem.references.get(qualifier.id) else {
            return None;
        };
        let names = self.sem.symbols.get(*record).table_id.map(Names::Fields)?;
        self.except_record
            .is_none_or(|record| record == Some(names))
            .then_some(names)
    }

    fn walk_block(&mut self, stmts: StmtList) {
        let pools = self.ctx.pools;
        for stmt in pools.stmt_iter(stmts) {
            self.walk_statement(stmt);
        }
    }

    fn walk_statement(&mut self, stmt: &Statement) {
        match &stmt.kind {
            StatementKind::VariableDeclaration {
                initial_value: Some(e),
                ..
            } => {
                self.walk_expression(*e);
            }
            StatementKind::DefineTempTable(def) => {
                for f in &def.fields {
                    if let Some(init) = &f.initial_value {
                        self.walk_exprs(*init);
                    }
                }
            }
            StatementKind::Procedure { body, .. }
            | StatementKind::Function { body, .. }
            | StatementKind::Class { body, .. }
            | StatementKind::Interface { body, .. }
            | StatementKind::Destructor { body }
            | StatementKind::Finally { body } => self.walk_block(*body),
            StatementKind::Method {
                parameters, body, ..
            }
            | StatementKind::Constructor {
                parameters, body, ..
            } => {
                self.walk_block(*parameters);
                self.walk_block(*body);
            }
            StatementKind::Catch { body, .. } => self.walk_block(*body),
            StatementKind::DefineEvent { parameters, .. } => self.walk_block(*parameters),
            StatementKind::Property(def) => {
                if let Some(b) = &def.get_body {
                    self.walk_block(*b);
                }
                if let Some(b) = &def.set_body {
                    self.walk_block(*b);
                }
            }
            StatementKind::Do {
                from,
                to,
                by,
                while_condition,
                on_actions,
                body,
                ..
            } => {
                for e in [from, to, by, while_condition].into_iter().flatten() {
                    self.walk_expression(*e);
                }
                self.walk_exprs(*on_actions);
                self.walk_block(*body);
            }
            StatementKind::Repeat {
                while_condition,
                on_actions,
                body,
                ..
            } => {
                self.walk_opt_expr(*while_condition);
                self.walk_exprs(*on_actions);
                self.walk_block(*body);
            }
            StatementKind::ForEach {
                where_clause,
                on_actions,
                body,
                ..
            } => {
                self.walk_opt_expr(*where_clause);
                self.walk_exprs(*on_actions);
                self.walk_block(*body);
            }
            StatementKind::OpenQuery {
                records,
                by,
                max_rows,
                ..
            } => {
                for record in self.ctx.pools.stmts.query_records(*records) {
                    self.walk_opt_expr(record.where_clause);
                }
                self.walk_exprs(*by);
                self.walk_opt_expr(*max_rows);
            }
            StatementKind::Find {
                key_value,
                where_clause,
                ..
            } => {
                self.walk_opt_expr(*key_value);
                self.walk_opt_expr(*where_clause);
            }
            StatementKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                self.walk_expression(*condition);
                self.walk_statement(self.ctx.pools.stmt(*then_branch));
                if let Some(eb) = else_branch {
                    self.walk_statement(self.ctx.pools.stmt(*eb));
                }
            }
            StatementKind::Case {
                expression,
                when_branches,
                otherwise,
            } => {
                self.walk_expression(*expression);
                for wb in when_branches {
                    self.walk_exprs(wb.values);
                    self.walk_block(wb.body);
                }
                if let Some(o) = otherwise {
                    self.walk_block(*o);
                }
            }
            StatementKind::Block(body) | StatementKind::VariableDeclarationList(body) => {
                self.walk_block(*body)
            }
            StatementKind::Label { body, .. } => self.walk_statement(self.ctx.pools.stmt(*body)),
            StatementKind::On {
                kind:
                    OnKind::UiEvent {
                        action: OnAction::Block(body),
                        ..
                    }
                    | OnKind::DbEvent {
                        action: OnAction::Block(body),
                        ..
                    },
            } => self.walk_statement(self.ctx.pools.stmt(*body)),
            StatementKind::PreprocIf(pif) => {
                self.walk_expression(pif.condition);
                self.walk_block(pif.then_branch);
                for (c, br) in &pif.elseif_branches {
                    self.walk_expression(*c);
                    self.walk_block(*br);
                }
                if let Some(eb) = &pif.else_branch {
                    self.walk_block(*eb);
                }
            }
            StatementKind::PreprocMessage { expression } => self.walk_expression(*expression),
            StatementKind::Assignment { target, value } => {
                self.walk_expression(*target);
                self.walk_expression(*value);
            }
            StatementKind::Assign { assignments } => {
                for p in self.ctx.pools.assigns(*assignments) {
                    self.walk_expression(p.target);
                    self.walk_expression(p.value);
                }
            }
            StatementKind::ExpressionStatement(e) => self.walk_expression(*e),
            StatementKind::Return(Some(e)) => self.walk_expression(*e),
            StatementKind::Throw(e) => self.walk_expression(*e),
            StatementKind::Display {
                items,
                except,
                widget_options,
                ..
            } => {
                for &option in self.ctx.pools.exprs(*widget_options) {
                    self.walk_expression(option);
                }
                for item in items {
                    self.walk_expression(item.expression);
                    if let Some(w) = &item.when_condition {
                        self.walk_expression(*w);
                    }
                }
                debug_assert!(self.except_record.is_none());
                self.except_record = Some(
                    items
                        .first()
                        .and_then(|item| self.fields_of(item.expression)),
                );
                for &entry in self.ctx.pools.exprs(*except) {
                    self.walk_except_entry(entry);
                }
                self.except_record = None;
            }
            StatementKind::Message { items, .. }
            | StatementKind::Put { items, .. }
            | StatementKind::Form { items, .. }
            | StatementKind::Enable { items }
            | StatementKind::WaitFor { widgets: items }
            | StatementKind::Disable { items }
            | StatementKind::Hide { items, .. }
            | StatementKind::View { items, .. } => {
                self.walk_exprs(*items);
            }
            StatementKind::Export {
                delimiter, items, ..
            }
            | StatementKind::Import {
                delimiter,
                targets: items,
                ..
            } => {
                self.walk_opt_expr(*delimiter);
                self.walk_exprs(*items);
            }
            StatementKind::Update {
                targets, options, ..
            }
            | StatementKind::Set {
                targets, options, ..
            }
            | StatementKind::PromptFor {
                targets, options, ..
            } => {
                self.walk_exprs(*targets);
                self.walk_exprs(*options);
            }
            StatementKind::Pause {
                duration: a,
                message: b,
            }
            | StatementKind::Apply {
                event: a,
                target: b,
            } => {
                for e in a.iter().chain(b) {
                    self.walk_expression(*e);
                }
            }
            StatementKind::Down { lines, .. } | StatementKind::Up { lines, .. } => {
                self.walk_opt_expr(*lines);
            }
            StatementKind::Get { query, .. } => self.walk_expression(*query),
            StatementKind::CopyLob {
                source,
                target,
                options,
                ..
            } => {
                self.walk_expression(*source);
                self.walk_expression(*target);
                self.walk_exprs(*options);
            }
            StatementKind::Operands { reads, write, .. } => {
                self.walk_exprs(*reads);
                if let Some(target) = write {
                    self.walk_expression(*target);
                }
            }
            StatementKind::Color { items, .. } => {
                self.walk_exprs(*items);
            }
            StatementKind::Accumulate { expression, breaks } => {
                self.walk_expression(*expression);
                self.walk_exprs(*breaks);
            }
            StatementKind::Reposition {
                query, operands, ..
            } => {
                self.walk_expression(*query);
                self.walk_exprs(*operands);
            }
            StatementKind::Close {
                target,
                status,
                handle,
                ..
            } => {
                for e in std::iter::once(target).chain(status).chain(handle) {
                    self.walk_expression(*e);
                }
            }
            StatementKind::Run {
                arguments, target, ..
            } => {
                if let oxabl_ast::RunTarget::Dynamic(e) = target {
                    self.walk_expression(*e);
                }
                for arg in self.ctx.pools.run_args(*arguments) {
                    self.walk_expression(arg.expression);
                }
            }
            StatementKind::Publish {
                event_name,
                arguments,
                ..
            } => {
                self.walk_expression(*event_name);
                for arg in self.ctx.pools.run_args(*arguments) {
                    self.walk_expression(arg.expression);
                }
            }
            StatementKind::Subscribe { event_name, .. } => self.walk_expression(*event_name),
            StatementKind::StreamIo { operation, .. } => match operation {
                StreamOperation::From(target)
                | StreamOperation::To { target, .. }
                | StreamOperation::Through(target) => {
                    self.walk_opt_expr(target.expression());
                }
                StreamOperation::Close => {}
            },
            StatementKind::BufferCopy { assignments, .. } => {
                for p in self.ctx.pools.assigns(*assignments) {
                    self.walk_expression(p.target);
                    self.walk_expression(p.value);
                }
            }
            _ => {}
        }
    }

    fn walk_exprs(&mut self, list: ExprList) {
        let pools = self.ctx.pools;
        for &e in pools.exprs(list) {
            self.walk_expression(e);
        }
    }

    fn walk_opt_expr(&mut self, e: Option<ExprId>) {
        if let Some(e) = e {
            self.walk_expression(e);
        }
    }

    /// One entry of a `DISPLAY ... EXCEPT` list: a field of the displayed
    /// record, bare or qualified, with or without a subscript. The semantic
    /// pass records an answer only for a statement with one resolved record, so
    /// an entry with no answer is silent.
    fn walk_except_entry(&mut self, entry: ExprId) {
        let pools = self.ctx.pools;
        let mut inner = entry;
        while let ExpressionKind::ArrayAccess { array, index } = pools.expr(inner).kind {
            self.walk_expression(index);
            inner = array;
        }
        let expr = pools.expr(inner);
        let ExpressionKind::Identifier(name) = &expr.kind else {
            self.walk_expression(inner);
            return;
        };
        if matches!(
            self.sem.references.get(expr.id),
            Some(Resolution::Unresolved {
                reason: UnresolvedReason::NotInScope,
                ..
            })
        ) {
            let written = pools.ident(*name);
            let message = format!("unknown field `{written}`");
            let names = self.except_record.flatten();
            self.report(message, written, name.span, expr.span, names);
        }
    }

    fn walk_expression(&mut self, id: ExprId) {
        oxabl_common::test_tally::count("lint.expression_walked");
        let pools = self.ctx.pools;
        let expr = pools.expr(id);
        // Target is *field access*: the composite Expression's id carries the
        // field's resolution (NoSchema in v1 when schema isn't loaded;
        // NotInScope when schema is loaded but the field isn't found).
        if let ExpressionKind::FieldAccess { qualifier, field } = &expr.kind {
            // Walk children first (nested FieldAccess / complex qualifier).
            self.walk_expression(*qualifier);

            if let Some(Resolution::Unresolved { reason, .. }) = self.sem.references.get(expr.id)
                && is_unknown(*reason)
            {
                let names = self.fields_of(*qualifier);
                let written = pools.ident(*field);
                let message = format!("unknown field `{written}`");
                self.report(message, written, field.span, expr.span, names);
            }
            return;
        }
        // Descend for other expression kinds.
        match &expr.kind {
            ExpressionKind::Add(l, r)
            | ExpressionKind::Minus(l, r)
            | ExpressionKind::Multiply(l, r)
            | ExpressionKind::Divide(l, r)
            | ExpressionKind::Modulo(l, r)
            | ExpressionKind::Equal(l, r)
            | ExpressionKind::NotEqual(l, r)
            | ExpressionKind::LessThan(l, r)
            | ExpressionKind::LessThanOrEqual(l, r)
            | ExpressionKind::GreaterThan(l, r)
            | ExpressionKind::GreaterThanOrEqual(l, r)
            | ExpressionKind::And(l, r)
            | ExpressionKind::Or(l, r)
            | ExpressionKind::Begins(l, r)
            | ExpressionKind::Matches(l, r)
            | ExpressionKind::Contains(l, r) => {
                self.walk_expression(*l);
                self.walk_expression(*r);
            }
            ExpressionKind::Negate(e) | ExpressionKind::Not(e) => self.walk_expression(*e),
            ExpressionKind::IfThenElse(c, t, f) => {
                self.walk_expression(*c);
                self.walk_expression(*t);
                self.walk_expression(*f);
            }
            ExpressionKind::FunctionCall { name, arguments } => {
                if let Some(op) = sequence_operand(name, *arguments, pools)
                    && matches!(
                        self.sem.references.get(op.expr.id),
                        Some(Resolution::Unresolved {
                            reason: UnresolvedReason::NotInScope,
                            ..
                        })
                    )
                {
                    let message = format!("unknown sequence `{}`", op.name);
                    self.report(message, op.name, op.span, expr.span, Some(Names::Sequences));
                }
                if sequence_operand(name, *arguments, pools).is_some_and(|op| op.is_static) {
                    return;
                }
                self.walk_exprs(*arguments);
            }
            ExpressionKind::MethodCall {
                object, arguments, ..
            } => {
                self.walk_expression(*object);
                self.walk_exprs(*arguments);
            }
            ExpressionKind::MemberAccess { object, .. } => self.walk_expression(*object),
            ExpressionKind::ArrayAccess { array, index } => {
                self.walk_expression(*array);
                self.walk_expression(*index);
            }
            ExpressionKind::New { arguments, .. } => {
                self.walk_exprs(*arguments);
            }
            ExpressionKind::CanFind { where_clause, .. } => {
                self.walk_opt_expr(*where_clause);
            }
            ExpressionKind::PreprocIf(id) => {
                let pif = self.ctx.pools.preproc_if(*id);
                self.walk_expression(pif.condition);
                self.walk_expression(pif.then_branch);
                for (c, br) in &pif.elseif_branches {
                    self.walk_expression(*c);
                    self.walk_expression(*br);
                }
                if let Some(eb) = &pif.else_branch {
                    self.walk_expression(*eb);
                }
            }
            ExpressionKind::Identifier(_)
            | ExpressionKind::Literal(_)
            | ExpressionKind::IncludeReference { .. }
            | ExpressionKind::IncludeArgReference { .. }
            | ExpressionKind::PreprocReference(_)
            | ExpressionKind::FieldAccess { .. } => {}
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::test_ast;
    use oxabl_ast::{
        BufferTarget, DataType, Expression, ExpressionKind, Identifier, NodeId, Span, Statement,
        StatementKind, TempTableDef, TypeSource,
    };
    use oxabl_schema::Schema;
    use oxabl_semantic::analyze_file;
    use std::sync::atomic::{AtomicU32, Ordering};

    fn next_nid() -> NodeId {
        static C: AtomicU32 = AtomicU32::new(1);
        NodeId::from_u32(C.fetch_add(1, Ordering::Relaxed))
    }
    fn id(n: &str) -> Identifier {
        Identifier {
            span: Span {
                start: 0,
                end: n.len() as u32,
            },
            name: test_ast::name(n),
        }
    }
    fn stmt_n(k: StatementKind) -> Statement {
        Statement::with_id(next_nid(), oxabl_ast::Span::DUMMY, k)
    }
    fn expr_n(k: ExpressionKind) -> Expression {
        Expression::with_id(next_nid(), oxabl_ast::Span::DUMMY, k)
    }
    fn id_expr(n: &str) -> Expression {
        expr_n(ExpressionKind::Identifier(id(n)))
    }

    fn lint_with(stmts: Vec<Statement>, schema_loaded: bool) -> Vec<Diagnostic> {
        let schema = Schema::empty();
        let stmts = test_ast::stmts(&stmts);
        test_ast::with_ctx("", &schema, |ctx| {
            ctx.schema_loaded = schema_loaded;
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        })
    }

    use oxabl_schema::test_support::customer_schema as test_schema;

    fn lint_with_schema(stmts: Vec<Statement>, schema: &Schema) -> Vec<Diagnostic> {
        let stmts = test_ast::stmts(&stmts);
        test_ast::with_ctx("", schema, |ctx| {
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        })
    }

    /// `DEFINE BUFFER bCust FOR Customer.` + `bCust.<field>`.
    fn buffer_customer_stmts(field_name: &str) -> Vec<Statement> {
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("bCust")),
            field: id(field_name),
        });
        vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(test_ast::expr(fa))),
        ]
    }

    #[test]
    fn skip_list_no_fire_when_schema_not_loaded() {
        // `Customer.CustNum` with no schema → rule emits nothing.
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("Customer")),
            field: id("CustNum"),
        });
        let diags = lint_with(
            vec![stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
                fa,
            )))],
            false,
        );
        assert!(diags.is_empty());
    }

    #[test]
    fn no_fire_when_qualifier_resolves_to_buffer_under_schema() {
        // DEFINE BUFFER bCust FOR Customer. + bCust.CustNum with the loaded
        // flag forced on an EMPTY schema → the buffer has no schema link,
        // the field keeps the legacy External resolution, LINT0003 stays
        // silent (unverifiable fields are not flagged).
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("bCust")),
            field: id("CustNum"),
        });
        let diags = lint_with(
            vec![
                stmt_n(StatementKind::DefineBuffer {
                    access: None,
                    is_static: false,
                    name: id("bCust"),
                    target: BufferTarget::Table(id("Customer")),
                    preselect: false,
                    label: None,
                    xml_options: None,
                    is_new_shared: false,
                    is_shared: false,
                    is_new_global_shared: false,
                }),
                stmt_n(StatementKind::ExpressionStatement(test_ast::expr(fa))),
            ],
            true,
        );
        assert!(diags.is_empty());
    }

    #[test]
    fn fires_on_unknown_field_when_schema_loaded() {
        let schema = test_schema();
        let diags = lint_with_schema(buffer_customer_stmts("BadField"), &schema);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, LINT0003);
        assert!(diags[0].message.contains("BadField"));
    }

    #[test]
    fn no_fire_on_valid_field_when_schema_loaded() {
        let schema = test_schema();
        let diags = lint_with_schema(buffer_customer_stmts("CustNum"), &schema);
        assert!(diags.is_empty());
    }

    #[test]
    fn no_fire_on_temp_table_field() {
        // Temp-table fields resolve locally; the qualifier has no schema
        // link, so LINT0003 stays silent even under a loaded schema.
        let schema = test_schema();
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("tt")),
            field: id("f"),
        });
        let diags = lint_with_schema(
            vec![
                stmt_n(StatementKind::DefineTempTable(Box::new(TempTableDef {
                    access: None,
                    is_static: false,
                    name: id("tt"),
                    no_undo: false,
                    like_table: None,
                    validate: false,
                    use_indexes: vec![],
                    fields: vec![oxabl_ast::TempTableField {
                        name: id("f"),
                        type_source: TypeSource::Explicit(DataType::Integer),
                        validate: false,
                        initial_value: None,
                        extent: None,
                        span: Span::DUMMY,
                    }],
                    indexes: vec![],
                    xml_options: None,
                    is_new_shared: false,
                    is_shared: false,
                    is_new_global_shared: false,
                }))),
                stmt_n(StatementKind::ExpressionStatement(test_ast::expr(fa))),
            ],
            &schema,
        );
        assert!(diags.is_empty());
    }

    #[test]
    fn no_fire_on_bare_valid_qualifier_field() {
        // The CRITICAL fix, viewed from the lint side: `Customer.Name` with
        // NO `DEFINE BUFFER`, schema loaded → qualifier binds a synthesized
        // default buffer, field resolves — no LINT0003.
        let schema = test_schema();
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("Customer")),
            field: id("Name"),
        });
        let diags = lint_with_schema(
            vec![stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
                fa,
            )))],
            &schema,
        );
        assert!(diags.is_empty());
    }

    #[test]
    fn fires_on_bare_unknown_table_field() {
        // `Ghost.Field`, schema loaded, no buffer → qualifier is not a
        // schema table (stays NotInScope), field is NotInScope → fires.
        let schema = test_schema();
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("Ghost")),
            field: id("Field"),
        });
        let diags = lint_with_schema(
            vec![stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
                fa,
            )))],
            &schema,
        );
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, LINT0003);
    }

    #[test]
    fn fires_on_unknown_qualifier_when_schema_loaded() {
        // `Ghost.Field` with schema loaded — qualifier is NotInScope, field
        // surfaces as NotInScope → LINT0003 emits.
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("Ghost")),
            field: id("Field"),
        });
        let diags = lint_with(
            vec![stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
                fa,
            )))],
            true,
        );
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, LINT0003);
    }

    #[test]
    fn no_fire_on_non_field_expressions() {
        use oxabl_ast::{IntegerLiteral, Literal};
        let lit = expr_n(ExpressionKind::Literal(Literal::Integer(IntegerLiteral {
            span: Span { start: 0, end: 1 },
            value: 42,
        })));
        let diags = lint_with(
            vec![stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
                lit,
            )))],
            true,
        );
        assert!(diags.is_empty());
    }

    #[test]
    fn no_fire_on_local_variable_reference() {
        let u = id_expr("x");
        let diags = lint_with(
            vec![
                stmt_n(StatementKind::VariableDeclaration {
                    access: None,
                    is_static: false,
                    name: id("x"),
                    type_source: TypeSource::Explicit(DataType::Integer),
                    initial_value: None,
                    no_undo: false,
                    extent: None,
                    is_new_shared: false,
                    is_shared: false,
                    is_new_global_shared: false,
                }),
                stmt_n(StatementKind::ExpressionStatement(test_ast::expr(u))),
            ],
            true,
        );
        assert!(diags.is_empty());
    }
}
