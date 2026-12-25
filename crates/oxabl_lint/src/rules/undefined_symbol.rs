//! `undefined-symbol` lint (LINT0001).
//!
//! Fires on a reference the resolver could not resolve for one of **two**
//! reasons, in a user-written namespace (Values / Procedures / Functions /
//! Streams / Frames / Events / Types):
//!
//! * `NotInScope` — nothing in this file declares the name.
//! * `AbsentFromWorkspace` — an index was attached, it searched every configured
//!   path, and no file supplies the name. ABL cannot reference a symbol or
//!   procedure whose code is not on the PROPATH, so this is genuinely undefined
//!   rather than merely unseen. The diagnostic carries a help line naming the
//!   search-path configuration, because a misconfigured project is the other way
//!   to arrive here and that line is its whole remediation story.
//!
//! Silent for the other three: `NoSchema` (schema-absent), `External` ("we did
//! not look" — no index attached, or an index with nowhere to search), and
//! `Unknowable` (a runtime-computed target no indexing would resolve).
//! `PresentButUnusable` is silent too, and that one is load-bearing rather than
//! conservative: the name exists, so "undefined symbol" would be false.
//!
//! A `NEW Name()` of the second kind, with a simple name, gets a deferred
//! `USING` fix: the class may be one of a package that the file does not
//! import. The pipeline makes its edit from the classes it can list, or drops
//! it (`docs/design/quick-fixes.md`, "Add a `USING`").
//!
//! The match below is **exhaustive and wildcard-free**, deliberately. It used to
//! match positively on the single reason it reported, which made a new reason
//! silent without an edit here — convenient, and exactly backwards: whether a
//! rule reports a situation is a decision that belongs in the rule.

use oxabl_ast::{
    ExprId, ExprList, ExpressionKind, NameId, NodeId, OnAction, OnKind, Span, Statement,
    StatementKind, StmtList, StreamOperation, SubscribeTarget,
};
use oxabl_common::{Deferred, Diagnostic, FileSpan, Fix, FixCondition};
use oxabl_semantic::{
    AnalysisContext, Resolution, Semantic, UnresolvedReason, sequence_operand, type_operand,
};

use super::LINT0001;
use super::undefined_names::{Unresolved, UseSite, add_hints};

/// Entry point for the rule — returns every `undefined-symbol` diagnostic
/// produced by walking `program` against the resolved [`Semantic`].
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut v = Visitor {
        sem,
        ctx,
        diags: Vec::new(),
        unresolved: Vec::new(),
        routines: Vec::new(),
        statement: Span::DUMMY,
    };
    // Only a name that the resolve pass left unresolved for a reported reason
    // gives a finding in the walk, so a file without one is not walked.
    let reported = |r: &Resolution| matches!(r, Resolution::Unresolved { reason, .. } if workspace_miss(*reason).is_some());
    if sem.references.iter().any(|(_, r)| reported(r)) {
        v.walk_block(program);
    }
    v.check_unresolved_types();
    add_hints(&mut v.diags, &v.unresolved, &v.routines, sem, ctx);
    v.diags
}

/// Whether a name that is unresolved for `reason` is reported, and if it is,
/// whether a search of the workspace missed it.
fn workspace_miss(reason: UnresolvedReason) -> Option<bool> {
    match reason {
        UnresolvedReason::NotInScope => Some(false),
        UnresolvedReason::AbsentFromWorkspace => Some(true),
        // Each silent for its own reason — see the module docs. Named rather
        // than matched with a wildcard so a sixth reason has to be decided
        // about here, in the rule that would have to judge it.
        UnresolvedReason::External
        | UnresolvedReason::NoSchema
        | UnresolvedReason::PresentButUnusable
        | UnresolvedReason::Unknowable => None,
    }
}

struct Visitor<'a> {
    sem: &'a Semantic,
    ctx: &'a AnalysisContext<'a>,
    diags: Vec<Diagnostic>,
    /// The findings that can get a hint.
    unresolved: Vec<Unresolved>,
    routines: Vec<(NodeId, NameId)>,
    /// The statement that the walk is in.
    statement: Span,
}

impl Visitor<'_> {
    fn walk_block(&mut self, stmts: StmtList) {
        let pools = self.ctx.pools;
        for stmt in pools.stmt_iter(stmts) {
            self.walk_statement(stmt);
        }
    }

    fn walk_statement(&mut self, stmt: &Statement) {
        let outer = std::mem::replace(&mut self.statement, stmt.span);
        self.walk_statement_kind(stmt);
        self.statement = outer;
    }

    fn walk_statement_kind(&mut self, stmt: &Statement) {
        match &stmt.kind {
            // ---- Declarations with initializer expressions --------------
            StatementKind::VariableDeclaration { initial_value, .. } => {
                self.walk_opt_expr(*initial_value);
            }
            StatementKind::DefineTempTable(def) => {
                for f in &def.fields {
                    if let Some(init) = &f.initial_value {
                        self.walk_exprs(*init);
                    }
                }
            }
            StatementKind::DefineEvent { parameters, .. } => {
                self.walk_block(*parameters);
            }
            StatementKind::Property(def) => {
                if let Some(b) = &def.get_body {
                    self.walk_block(*b);
                }
                if let Some(b) = &def.set_body {
                    self.walk_block(*b);
                }
            }

            // ---- Scope-opening declarations -----------------------------
            StatementKind::Procedure { name, body, .. }
            | StatementKind::Function { name, body, .. } => {
                self.routines.push((stmt.id, name.name));
                self.walk_block(*body);
            }
            StatementKind::Class { body, .. }
            | StatementKind::Interface { body, .. }
            | StatementKind::Destructor { body }
            | StatementKind::Finally { body } => self.walk_block(*body),
            StatementKind::Method {
                name,
                parameters,
                body,
                ..
            } => {
                self.routines.push((stmt.id, name.name));
                self.walk_block(*parameters);
                self.walk_block(*body);
            }
            StatementKind::Constructor {
                parameters, body, ..
            } => {
                self.walk_block(*parameters);
                self.walk_block(*body);
            }
            StatementKind::Catch { body, .. } => self.walk_block(*body),

            // ---- Control flow -------------------------------------------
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
            StatementKind::Block(body) | StatementKind::VariableDeclarationList(body) => self.walk_block(*body),
            StatementKind::Label { body, .. } => self.walk_statement(self.ctx.pools.stmt(*body)),

            // ---- Trigger / preprocessor ---------------------------------
            StatementKind::On { kind } => match kind {
                OnKind::UiEvent { action, .. } | OnKind::DbEvent { action, .. } => match action {
                    OnAction::Block(body) => self.walk_statement(self.ctx.pools.stmt(*body)),
                    OnAction::PersistentRun { procedure, in_handle, arguments } => {
                        self.walk_opt_expr(procedure.expression());
                        self.walk_opt_expr(*in_handle);
                        self.walk_exprs(*arguments);
                    }
                    OnAction::Revert => {}
                },
                OnKind::KeyRemap { .. } => {}
            },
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

            // ---- Assignment / expression --------------------------------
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
            StatementKind::Return(opt) => {
                self.walk_opt_expr(*opt);
            }
            StatementKind::Throw(e) => self.walk_expression(*e),

            // ---- Output forms -------------------------------------------
            // The `EXCEPT` entries are fields of the displayed record, judged
            // by LINT0003 alone.
            StatementKind::Display {
                items,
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
            } => {
                for e in a.iter().chain(b) {
                    self.walk_expression(*e);
                }
            }
            StatementKind::Down { lines, .. } | StatementKind::Up { lines, .. } => {
                self.walk_opt_expr(*lines);
            }
            // An import of a class no configured path supplies. Its own id and
            // `name_span` are what let the diagnostic underline the imported name
            // rather than the whole statement.
            StatementKind::Using {
                id,
                type_name,
                name_span,
                ..
            } => {
                self.report(*id, type_name, *name_span, ClassSite::Using);
            }
            // The operand is a real expression now, so an undeclared handle in it is
            // an undefined symbol like any other — the reference this form used to
            // pass over.
            StatementKind::DeleteObject {
                target,
                extra_targets,
                ..
            } => {
                self.walk_expression(*target);
                self.walk_exprs(*extra_targets);
            }
            StatementKind::ReleaseObject { target, .. } => self.walk_expression(*target),
            StatementKind::CreateWidgetPool { name, .. }
            | StatementKind::DeleteWidgetPool { name, .. } => {
                self.walk_opt_expr(*name);
            }
            // A bare name may be a static query, which is not a symbol.
            StatementKind::Get { query, .. } => {
                if !matches!(self.ctx.pools.expr(*query).kind, ExpressionKind::Identifier(_)) {
                    self.walk_expression(*query);
                }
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
            StatementKind::Accumulate { expression, breaks } => {
                self.walk_expression(*expression);
                self.walk_exprs(*breaks);
            }
            // A bare name may be a static query, which is not a symbol.
            StatementKind::Reposition {
                query, operands, ..
            } => {
                if !matches!(self.ctx.pools.expr(*query).kind, ExpressionKind::Identifier(_)) {
                    self.walk_expression(*query);
                }
                self.walk_exprs(*operands);
            }
            // The target may be a static query or stored procedure name.
            StatementKind::Close {
                target,
                status,
                handle,
                ..
            } => {
                if !matches!(self.ctx.pools.expr(*target).kind, ExpressionKind::Identifier(_)) {
                    self.walk_expression(*target);
                }
                self.walk_opt_expr(*status);
                self.walk_opt_expr(*handle);
            }
            // A bare name may be a static widget or frame, which is not a symbol.
            StatementKind::Apply { event, target } => {
                for e in event.iter().chain(target) {
                    if !matches!(self.ctx.pools.expr(*e).kind, ExpressionKind::Identifier(_)) {
                        self.walk_expression(*e);
                    }
                }
            }
            StatementKind::Run {
                target,
                arguments,
                in_handle,
                persistent_handle,
                async_handle,
                event_procedure,
                ..
            } => {
                match target {
                    oxabl_ast::RunTarget::Dynamic(e) => self.walk_expression(*e),
                    // A literal target carries its own id and its own span for
                    // exactly this: a target no configured path supplies is
                    // reported on the name rather than on the whole statement.
                    // `Dynamic` gets no id because it names nothing statically,
                    // and the resolver files it `Unknowable`.
                    oxabl_ast::RunTarget::Literal { id, name, name_span } => {
                        // A miss here names a file, which gets no hint.
                        let name = self.ctx.pools.name(*name);
                        self.report(*id, name, *name_span, ClassSite::None);
                    }
                }
                for arg in self.ctx.pools.run_args(*arguments) {
                    self.walk_expression(arg.expression);
                }
                for e in [in_handle, persistent_handle, async_handle, event_procedure]
                    .into_iter()
                    .flatten()
                {
                    self.walk_expression(*e);
                }
            }
            StatementKind::Publish {
                event_name,
                from_handle,
                arguments,
            } => {
                self.walk_expression(*event_name);
                self.walk_opt_expr(*from_handle);
                for arg in self.ctx.pools.run_args(*arguments) {
                    self.walk_expression(arg.expression);
                }
            }
            StatementKind::Subscribe {
                subscriber,
                event_name,
                target,
                ..
            } => {
                self.walk_opt_expr(*subscriber);
                self.walk_expression(*event_name);
                if let SubscribeTarget::InHandle(h) = target {
                    self.walk_expression(*h);
                }
            }
            StatementKind::Unsubscribe {
                subscriber,
                event_name,
                in_handle,
            } => {
                self.walk_opt_expr(*subscriber);
                self.walk_opt_expr(*event_name);
                self.walk_opt_expr(*in_handle);
            }
            StatementKind::BufferCopy { assignments, .. } => {
                for p in self.ctx.pools.assigns(*assignments) {
                    self.walk_expression(p.target);
                    self.walk_expression(p.value);
                }
            }
            StatementKind::StreamIo { operation, .. } => match operation {
                StreamOperation::From(target)
                | StreamOperation::To { target, .. }
                | StreamOperation::Through(target) => {
                    self.walk_opt_expr(target.expression());
                }
                StreamOperation::Close => {}
            },
            StatementKind::Create { target, .. } => {
                if let oxabl_ast::CreateTarget::Handle(create) = target {
                    let oxabl_ast::CreateHandle {
                        handle,
                        widget_pool,
                        class,
                        assignments,
                        triggers,
                        connect,
                        for_table,
                        ..
                    } = &**create;
                    self.walk_expression(*handle);
                    // A bare name may be a table, which is not a symbol.
                    if let Some(t) = for_table
                        && !matches!(self.ctx.pools.expr(*t).kind, ExpressionKind::Identifier(_))
                    {
                        self.walk_expression(*t);
                    }
                    self.walk_opt_expr(*widget_pool);
                    self.walk_opt_expr(*class);
                    self.walk_opt_expr(connect.as_ref().and_then(|c| c.file));
                    for a in assignments {
                        self.walk_expression(a.value);
                    }
                    for t in triggers {
                        match &t.action {
                            OnAction::Block(body) => self.walk_statement(self.ctx.pools.stmt(*body)),
                            OnAction::PersistentRun { procedure, in_handle, arguments } => {
                                self.walk_opt_expr(procedure.expression());
                                self.walk_opt_expr(*in_handle);
                                self.walk_exprs(*arguments);
                            }
                            OnAction::Revert => {}
                        }
                    }
                }
            }

            // Nothing to walk in these.
            StatementKind::DefineParameter { .. }
            | StatementKind::DefineBuffer { .. }
            | StatementKind::DefineDataset { .. }
            | StatementKind::DefineDataSource { .. }
            | StatementKind::DefineStream { .. }
            | StatementKind::DefineFrame { .. }
            | StatementKind::DefineWidget { .. }
            | StatementKind::PreprocDefine { .. }
            | StatementKind::PreprocUndefine { .. }
            | StatementKind::TriggerProcedure { .. }
            | StatementKind::Delete { .. }
            | StatementKind::Release { .. }
            | StatementKind::Validate { .. }
            | StatementKind::BufferCompare { .. }
            | StatementKind::Leave(_)
            | StatementKind::Next(_)
            | StatementKind::IncludeReference { .. }
            | StatementKind::IncludeArgReference { .. }
            | StatementKind::Empty
            // A frame name is not a symbol.
            | StatementKind::Clear { .. }
            // Annotation names and attributes are metadata, not symbols.
            | StatementKind::Annotation(_)
            // Recognized-but-unmodelled. Harvested names are resolved
            // best-effort by the resolve pass and never recorded as
            // references, so this rule must stay silent about them —
            // reporting them would resurrect the false-positive flood the
            // lexical harvest exists to avoid.
            | StatementKind::Skipped { .. } => {}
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

    fn walk_expression(&mut self, id: ExprId) {
        oxabl_common::test_tally::count("lint.expression_walked");
        let pools = self.ctx.pools;
        let expr = pools.expr(id);
        match &expr.kind {
            ExpressionKind::Identifier(id) => {
                self.check(expr.id, pools.ident(*id), id.span, UseSite::Value);
            }
            ExpressionKind::FunctionCall { name, arguments } => {
                self.check(expr.id, pools.ident(*name), name.span, UseSite::Function);
                // A sequence name is not a symbol; an unknown one is LINT0003's.
                if sequence_operand(name, *arguments, pools).is_some_and(|op| op.is_static) {
                    return;
                }
                // A call that reached a function of the file passes values only.
                let type_name = match self.sem.references.get(expr.id) {
                    Some(Resolution::Resolved(_)) => None,
                    _ => type_operand(name, *arguments, pools),
                };
                for &argument in pools.exprs(*arguments) {
                    match &type_name {
                        Some((operand, raw)) if operand.id == pools.expr(argument).id => {
                            self.check_class(operand.id, raw, operand.span);
                        }
                        _ => self.walk_expression(argument),
                    }
                }
            }
            ExpressionKind::New {
                class_name,
                arguments,
                ..
            } => {
                // The `New` expression's own id carries the class name's
                // resolution. The span is the whole `NEW Foo(...)` expression
                // because `class_name` is a bare `String` with no span of its
                // own — the same gap that keeps the `AS CLASS` declaration
                // spelling out of this rule, except here there is at least an
                // enclosing node to underline.
                self.check_class(expr.id, pools.name(*class_name), expr.span);
                self.walk_exprs(*arguments);
            }
            ExpressionKind::CanFind {
                buffer,
                where_clause,
                ..
            } => {
                self.check(expr.id, pools.ident(*buffer), buffer.span, UseSite::Record);
                self.walk_opt_expr(*where_clause);
            }
            ExpressionKind::FieldAccess { qualifier, .. } => {
                // Field mismatches are LINT0003's responsibility; only flag
                // the qualifier (bare identifier) here if it's NotInScope.
                // The FieldAccess Expression's own id is NoSchema/NotInScope
                // on miss — *that* is LINT0003's to emit.
                let record = pools.expr(*qualifier);
                match &record.kind {
                    ExpressionKind::Identifier(id) => {
                        self.check(record.id, pools.ident(*id), id.span, UseSite::Record);
                    }
                    _ => self.walk_expression(*qualifier),
                }
            }
            ExpressionKind::MemberAccess { object, .. } => self.walk_expression(*object),
            ExpressionKind::MethodCall {
                object, arguments, ..
            } => {
                self.walk_expression(*object);
                self.walk_exprs(*arguments);
            }
            ExpressionKind::ArrayAccess { array, index } => {
                self.walk_expression(*array);
                self.walk_expression(*index);
            }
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
            ExpressionKind::Literal(_)
            | ExpressionKind::IncludeReference { .. }
            | ExpressionKind::IncludeArgReference { .. }
            | ExpressionKind::PreprocReference(_) => {}
        }
    }

    fn check(&mut self, expr_id: NodeId, name: &str, span: Span, site: UseSite) {
        let found = self.diags.len();
        self.report(expr_id, name, span, ClassSite::None);
        // A declaration can be missing from an include file that is checked
        // alone, or from a file that was not read whole.
        let whole = !self.ctx.source_context.is_include_fragment()
            && !self.ctx.parse_recovered
            && self.ctx.elided_includes.is_empty();
        if whole && self.diags.len() > found {
            self.unresolved.push(Unresolved {
                diagnostic: found,
                name: name.into(),
                span,
                statement: self.statement,
                site,
            });
        }
    }

    /// [`check`](Self::check) for the class of a `NEW`, or the type that a
    /// `CAST`, `TYPE-OF` or `GET-CLASS` names. A class that no file of
    /// the search paths declares, written by its simple name, may be a class of
    /// a package that the file does not import: the finding then gets a
    /// `USING` fix, which the pipeline fills from the classes it can list.
    fn check_class(&mut self, expr_id: oxabl_ast::NodeId, name: &str, span: oxabl_ast::Span) {
        self.report(expr_id, name, span, ClassSite::TypeUse);
    }

    /// Report unresolved class names in declared types (`DEFINE ... AS <name>`,
    /// `VAR <name>`, `RETURNS <name>`, `METHOD ... <name>`, `CATCH ... AS
    /// <name>`, generic type arguments) and in the `INHERITS` and `IMPLEMENTS`
    /// of a header.
    fn check_unresolved_types(&mut self) {
        for entry in self.sem.symbols.unresolved_types() {
            if entry.reason != UnresolvedReason::AbsentFromWorkspace {
                continue;
            }
            self.push_workspace_class_miss(&entry.name, entry.span, !entry.name.contains('.'));
        }
    }

    fn report(
        &mut self,
        expr_id: oxabl_ast::NodeId,
        name: &str,
        span: oxabl_ast::Span,
        class_site: ClassSite,
    ) {
        let Some(Resolution::Unresolved { reason, .. }) = self.sem.references.get(expr_id) else {
            return;
        };
        let Some(workspace_miss) = workspace_miss(*reason) else {
            return;
        };
        if workspace_miss && class_site != ClassSite::None {
            let add_using = class_site == ClassSite::TypeUse && !name.contains('.');
            self.push_workspace_class_miss(name, span, add_using);
            return;
        }
        let span = FileSpan {
            file: self.ctx.file_id,
            span,
        };
        let diag = if workspace_miss {
            workspace_miss_diagnostic(name, span)
        } else {
            Diagnostic::error(LINT0001, format!("undefined symbol `{name}`"), span)
        };
        self.diags.push(diag);
    }

    fn push_workspace_class_miss(&mut self, name: &str, span: oxabl_ast::Span, add_using: bool) {
        let span = FileSpan {
            file: self.ctx.file_id,
            span,
        };
        let diag = workspace_miss_diagnostic(name, span).requiring_complete_class_listing();
        let diag = if add_using {
            diag.with_fix(
                Fix::deferred(
                    format!("Add `USING` for `{name}`"),
                    Deferred::AddUsing {
                        name: name.to_string(),
                    },
                    true,
                )
                .with_condition(FixCondition::WholeExpansion),
            )
        } else {
            diag
        };
        self.diags.push(diag);
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ClassSite {
    None,
    Using,
    TypeUse,
}

fn workspace_miss_diagnostic(name: &str, span: FileSpan) -> Diagnostic {
    Diagnostic::error(
        LINT0001,
        format!("undefined symbol `{name}`: no file on the configured search paths declares it"),
        span,
    )
    .with_help(
        "check `[workspace.sources].include_paths` in `oxabl.toml`, or pass the \
         directory with `-I`; oxabl only searches the paths it is given"
            .to_string(),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::test_ast;
    use oxabl_ast::{
        DataType, Expression, ExpressionKind, Identifier, IntegerLiteral, Literal, NodeId, Span,
        Statement, StatementKind, TypeSource,
    };
    use oxabl_common::Severity;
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
    fn int_lit(v: i64) -> Expression {
        expr_n(ExpressionKind::Literal(Literal::Integer(IntegerLiteral {
            span: Span { start: 0, end: 1 },
            value: v,
        })))
    }
    fn id_expr(n: &str) -> Expression {
        expr_n(ExpressionKind::Identifier(id(n)))
    }
    fn var_decl(n: &str, ty: DataType) -> Statement {
        stmt_n(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id(n),
            type_source: TypeSource::Explicit(ty),
            initial_value: None,
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })
    }
    fn analyze_and_lint(stmts: Vec<Statement>) -> Vec<Diagnostic> {
        let schema = Schema::empty();
        let stmts = test_ast::stmts(&stmts);
        test_ast::with_ctx("", &schema, |ctx| {
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        })
    }

    #[test]
    fn fires_on_undefined_bare_identifier() {
        let u = id_expr("ghost");
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(u),
        ))]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, LINT0001);
        assert_eq!(diags[0].severity, Severity::Error);
        assert!(diags[0].message.contains("ghost"));
    }

    #[test]
    fn does_not_fire_on_resolved_identifier() {
        let u = id_expr("x");
        let diags = analyze_and_lint(vec![
            var_decl("x", DataType::Integer),
            stmt_n(StatementKind::ExpressionStatement(test_ast::expr(u))),
        ]);
        assert!(diags.is_empty());
    }

    #[test]
    fn fires_on_undefined_function_call() {
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("nope"),
            arguments: oxabl_ast::ExprList::EMPTY,
        });
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(call),
        ))]);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("nope"));
    }

    #[test]
    fn skip_list_new_class_is_external_not_undefined() {
        // `NEW Bar()` without a local `Bar` resolves to External (USING-
        // imported) — LINT0001 skips External.
        let new_e = expr_n(ExpressionKind::New {
            type_arguments: None,
            class_name: test_ast::name("Bar"),
            arguments: oxabl_ast::ExprList::EMPTY,
        });
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(new_e),
        ))]);
        assert!(diags.is_empty());
    }

    #[test]
    fn skip_list_no_schema_field_is_skipped() {
        // `Customer.CustNum` with no schema loaded → NoSchema, which
        // LINT0001 skips (LINT0003 would own that case).
        let q = id_expr("Customer");
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(q),
            field: id("CustNum"),
        });
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(fa),
        ))]);
        assert!(diags.is_empty());
    }

    #[test]
    fn argument_inside_known_call_is_checked() {
        let arg = id_expr("ghost_arg");
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("calc"),
            arguments: test_ast::list(&[test_ast::expr(arg)]),
        });
        let diags = analyze_and_lint(vec![
            stmt_n(StatementKind::Function {
                prototype_parameters: StmtList::EMPTY,
                name: id("calc"),
                return_type: DataType::Integer,
                body: StmtList::EMPTY,
            }),
            stmt_n(StatementKind::ExpressionStatement(test_ast::expr(call))),
        ]);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("ghost_arg"));
    }

    #[test]
    fn arithmetic_with_undefined_operand_fires() {
        let ghost = id_expr("ghost");
        let sum = expr_n(ExpressionKind::Add(
            test_ast::expr(ghost),
            test_ast::expr(int_lit(1)),
        ));
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(sum),
        ))]);
        assert_eq!(diags.len(), 1);
    }

    #[test]
    fn inside_procedure_sees_file_scope() {
        let body_use = id_expr("outer");
        let proc = stmt_n(StatementKind::Procedure {
            name: id("p"),
            body: test_ast::stmts(&[stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
                body_use,
            )))]),
            is_prototype: false,
            is_external: false,
        });
        let diags = analyze_and_lint(vec![var_decl("outer", DataType::Integer), proc]);
        assert!(diags.is_empty());
    }

    #[test]
    fn inside_method_fires_on_undefined_body_ident() {
        use oxabl_ast::AccessModifier;
        let body_use = id_expr("ghost");
        let method = stmt_n(StatementKind::Method {
            extent: None,
            access: AccessModifier::Public,
            is_static: false,
            is_abstract: false,
            is_override: false,
            is_final: false,
            return_type: None,
            name: id("m"),
            parameters: StmtList::EMPTY,
            body: test_ast::stmts(&[stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
                body_use,
            )))]),
        });
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: test_ast::stmts(&[method]),
        })]);
        assert_eq!(diags.len(), 1);
    }

    #[test]
    fn builtin_session_does_not_fire() {
        let u = id_expr("session");
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(u),
        ))]);
        assert!(diags.is_empty());
    }

    #[test]
    fn builtin_function_calls_do_not_fire() {
        // The dominant #58 false positives: calls to built-in ABL functions
        // that are not declared locally. These now resolve via the built-in
        // registry (recorded as External) instead of NotInScope.
        for name in [
            "length",
            "entry",
            "substring",
            "trim",
            "round",
            "num-entries",
        ] {
            let call = expr_n(ExpressionKind::FunctionCall {
                name: id(name),
                arguments: test_ast::list(&[test_ast::expr(int_lit(1))]),
            });
            let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
                test_ast::expr(call),
            ))]);
            assert!(
                diags.is_empty(),
                "built-in `{name}` should not fire LINT0001, got {diags:?}"
            );
        }
    }

    #[test]
    fn builtin_function_matching_is_case_insensitive() {
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("SUBSTRING"),
            arguments: test_ast::list(&[test_ast::expr(int_lit(1))]),
        });
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(call),
        ))]);
        assert!(
            diags.is_empty(),
            "SUBSTRING (upper) should not fire, got {diags:?}"
        );
    }

    #[test]
    fn non_builtin_function_still_fires() {
        // A name that is not a built-in and not declared locally must still be
        // reported — the registry must not blanket-suppress unknown calls.
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("frobnicate"),
            arguments: oxabl_ast::ExprList::EMPTY,
        });
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(call),
        ))]);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("frobnicate"));
    }

    #[test]
    fn builtin_abbreviation_calls_do_not_fire() {
        // Reserved-keyword built-ins may be called by any prefix down to the
        // documented minimum abbreviation (e.g. `AVAIL(customer)`).
        for name in [
            "avail",
            "ambig",
            "dbrest",
            "dbvers",
            "gateway",
            "is-attr",
            "keyfunc",
            "line-count",
            "num-ali",
            "page-num",
            "proc-ha",
            "proc-st",
            "provers",
            "setuser",
            "term",
            // Data type conversion functions are reserved keywords too.
            "dec",
            "int",
            "log",
        ] {
            let call = expr_n(ExpressionKind::FunctionCall {
                name: id(name),
                arguments: test_ast::list(&[test_ast::expr(int_lit(1))]),
            });
            let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
                test_ast::expr(call),
            ))]);
            assert!(
                diags.is_empty(),
                "abbreviated built-in `{name}` should not fire LINT0001, got {diags:?}"
            );
        }
        // Folding still applies to abbreviated forms.
        for name in ["AVAIL", "Avail"] {
            let call = expr_n(ExpressionKind::FunctionCall {
                name: id(name),
                arguments: test_ast::list(&[test_ast::expr(int_lit(1))]),
            });
            let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
                test_ast::expr(call),
            ))]);
            assert!(
                diags.is_empty(),
                "mixed-case abbreviation `{name}` should not fire, got {diags:?}"
            );
        }
    }

    #[test]
    fn non_abbreviable_builtin_truncation_still_fires() {
        // `LENGTH` is a built-in but NOT a reserved keyword, so ABL does not
        // permit abbreviating it — a truncation like `LENGT` is simply an
        // undefined symbol and must keep firing.
        let call = expr_n(ExpressionKind::FunctionCall {
            name: id("LENGT"),
            arguments: test_ast::list(&[test_ast::expr(int_lit(1))]),
        });
        let diags = analyze_and_lint(vec![stmt_n(StatementKind::ExpressionStatement(
            test_ast::expr(call),
        ))]);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("LENGT"));
    }

    // ---- Schema-backed resolution regressions ----------------------------

    use oxabl_schema::test_support::customer_schema as test_schema;

    #[test]
    fn synthetic_field_symbols_not_reported() {
        // A schema-validated field access resolves to a synthesized `Field`
        // symbol; neither the field nor the qualifier may ever surface as
        // undefined-symbol.
        let schema = test_schema();
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("bCust")),
            field: id("CustNum"),
        });
        let stmts = vec![
            stmt_n(StatementKind::DefineBuffer {
                access: None,
                is_static: false,
                name: id("bCust"),
                target: oxabl_ast::BufferTarget::Table(id("Customer")),
                preselect: false,
                label: None,
                xml_options: None,
                is_new_shared: false,
                is_shared: false,
                is_new_global_shared: false,
            }),
            stmt_n(StatementKind::ExpressionStatement(test_ast::expr(fa))),
        ];
        let stmts = test_ast::stmts(&stmts);
        let diags = test_ast::with_ctx("", &schema, |ctx| {
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        });
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }

    #[test]
    fn bare_table_name_not_reported_with_schema() {
        // `Customer.Name` with NO `DEFINE BUFFER`, schema loaded — the
        // qualifier binds a synthesized default buffer; no LINT0001 on
        // `Customer` (the headline double-FP fix, lint side).
        let schema = test_schema();
        let fa = expr_n(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(id_expr("Customer")),
            field: id("Name"),
        });
        let stmts = vec![stmt_n(StatementKind::ExpressionStatement(test_ast::expr(
            fa,
        )))];
        let stmts = test_ast::stmts(&stmts);
        let diags = test_ast::with_ctx("", &schema, |ctx| {
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        });
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }
}
