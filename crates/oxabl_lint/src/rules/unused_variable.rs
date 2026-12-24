//! `unused-variable` lint (LINT0002).
//!
//! Fires on variables and parameters that are never *referenced at all* —
//! `read_count == 0` and `write_count == 0`. A symbol that is written and never
//! read is a dead store rather than a stray declaration, and belongs to
//! `assigned-but-never-read` (LINT0006), which reports it at the assignment
//! instead of at the `DEFINE`. The two rules divide one population, so a given
//! symbol yields exactly one diagnostic.
//!
//! Skip-list (shared with LINT0006 via
//! `unused_symbol_shared`, captured as tests below):
//! - `OUTPUT` and `INPUT-OUTPUT` parameters (writing is the contract).
//! - Parameters in `INTERFACE` method declarations (interfaces have no bodies).
//! - Parameters in `ABSTRACT` methods (body never runs).
//! - `SHARED` / `NEW SHARED` / `NEW GLOBAL SHARED` variables (cross-file
//!   readers not visible in v1).
//! - Variables passed as a write-back (`OUTPUT` / `INPUT-OUTPUT` / `RETURN`)
//!   argument to a `RUN` — the callee writes into them, so they are used even
//!   when the call site never reads the result back.
//! - A name that an `&IF` branch the preprocessor did not take holds. Another
//!   compile of the file can take the branch: a class or program that another
//!   unit includes with a name defined, or a branch on `OPSYS`. The collector
//!   drops the finding (`Diagnostic::unless_skipped_text_holds`).
//!
//! # Fix
//!
//! A variable gets the fix ``Remove unused variable `name` ``, which deletes the
//! lines of its declaration. It is offered only when the declaration is a
//! statement of its own (`DEFINE VARIABLE`, or a `VAR` statement with one name
//! and no initial value), alone on its lines, and nothing else can read the
//! variable: it is local or `PRIVATE` (a `PUBLIC`, `PROTECTED` or package member
//! can be read by another class), it is outside any `&IF` branch, no branch that
//! was not taken names it, and the expansion lost no text. A parameter, a
//! `VAR` with several names, and a statement that shares a line with a comment
//! or another statement get none.
//!
//! # Unmodelled statements
//!
//! Statement forms the parser recognizes but does not model — `PUT`, `EXPORT`,
//! `UPDATE`, `SET`, `GET-KEY-VALUE`, `IMPORT`, `ENABLE`, `HIDE` and friends —
//! credit no reads. A variable whose only read
//! lives in one of them used to be falsely reported here. The parser now emits
//! `StatementKind::Skipped` carrying the identifiers it passed over, the resolve
//! pass best-effort-resolves them into
//! `SymbolFlags::TOUCHED_BY_UNMODELLED_STATEMENT`, and this rule declines to
//! fire for a symbol so marked.
//!
//! The skipped tail of a modelled statement is marked the same way. One gap
//! remains: keyword collisions — the harvest keeps unreserved option keywords as
//! candidate names, so a variable named after one may be exempted when it should
//! not be. The suppression is also per-symbol and file-wide rather than
//! per-site. `assigned-but-never-read` (LINT0006) carries the full note; it is a
//! property of the semantic model rather than of either rule, and #136 drains it
//! by head-parsing the forms.
//!
//! Redirect (not a skip):
//! - A `TABLE FOR` / `DATASET FOR` parameter (`SymbolFlags::PARAM_TABLE_LIKE`)
//!   names a temp-table or dataset, so references to the name land on that
//!   declaration and this symbol's own `read_count` is permanently zero. The
//!   rule asks the backing declaration whether it was read instead of
//!   exempting the parameter, which keeps the true positive: a table parameter
//!   whose table is genuinely never touched still warns.

use oxabl_ast::{AccessModifier, Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Edit, Fix, FixCondition};
use oxabl_semantic::{
    AnalysisContext, NamespaceId, ScopeId, ScopeTree, Semantic, SymbolId, SymbolKind,
};
use rustc_hash::{FxHashMap, FxHashSet};

use super::LINT0002;
use super::syntactic::{Visitor, file_span, walk_block};
use super::unused_symbol_shared::{
    declaration_span, display_name, is_candidate, is_skipped, is_table_like_param,
};

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut diags = Vec::new();
    // The declaring statements, found on the first finding that may have a fix.
    let mut declarations: Option<Declarations> = None;
    // Built on first use and reused across candidates: answering the redirect
    // needs every `Buffers` binding of a name, and rescanning the symbol table
    // once per table-shaped parameter would be quadratic on a file that passes
    // several tables around. A file with no such parameter never builds it.
    let mut buffers_by_name = None;
    for (sid, sym) in sem.symbols.file_symbols() {
        if !is_candidate(sym) {
            continue;
        }
        // A table-shaped parameter's own `read_count` is meaningless — every
        // reference to the name resolves to the backing `DEFINE TEMP-TABLE`,
        // never here — so redirect the question rather than skip the symbol.
        // Skipping would discard the genuine finding this keeps (R3).
        let was_read = if is_table_like_param(sym) {
            // Grouped by name atom; keyed inline so the atom type stays an
            // inference detail rather than a dependency of this crate.
            let index = buffers_by_name.get_or_insert_with(|| {
                let mut index: FxHashMap<_, Vec<(SymbolId, ScopeId, u32)>> = FxHashMap::default();
                for (other_id, other) in sem.symbols.file_symbols() {
                    if other.namespace == NamespaceId::Buffers {
                        index.entry(other.name.clone()).or_default().push((
                            other_id,
                            other.declared_in,
                            other.read_count,
                        ));
                    }
                }
                index
            });
            let same_name = index.get(&sym.name).map_or(&[][..], Vec::as_slice);
            match backing_read_count(sid, sym.declared_in, &sem.scope_tree, same_name) {
                // Backing declaration not visible — typically declared in an
                // include we could not resolve. An unprovable claim is not a
                // diagnostic, so stay silent instead of guessing.
                None => continue,
                Some(reads) => reads > 0,
            }
        } else {
            sym.read_count > 0
        };
        if was_read {
            continue;
        }
        // Written but never read is a *dead store*, not a stray declaration:
        // a different finding, wanting a different span. It belongs to
        // `assigned-but-never-read` (LINT0006), which reports at the
        // assignment. Narrowing here is what keeps one symbol to exactly one
        // diagnostic instead of two.
        if sym.write_count > 0 {
            continue;
        }
        // The remaining exemptions still apply to a table-shaped parameter, so
        // e.g. an `OUTPUT ... TABLE FOR` parameter stays silent exactly as it
        // does today; the redirect above replaces only the read-count test.
        if is_skipped(sid, sym, &sem.scope_tree, &sem.symbols) {
            continue;
        }
        // Display name = slice the original casing from the source; if the
        // span maps outside the buffer (e.g. synthetic tests) fall back to
        // the case-folded atom.
        let name = display_name(sym, ctx.source);
        let span = declaration_span(ctx, sym);
        let label = match sym.kind {
            SymbolKind::Variable => "variable",
            SymbolKind::Parameter => "parameter",
            _ => "symbol",
        };
        let mut diagnostic =
            Diagnostic::warning(LINT0002, format!("unused {label} `{name}`"), span)
                .unless_skipped_text_holds(name.clone());
        if sym.kind == SymbolKind::Variable {
            let found = declarations.get_or_insert_with(|| Declarations::find(program, ctx));
            if let Some(fix) = found.removal(ctx, sym.name_span.start, &name) {
                diagnostic = diagnostic.with_fix(fix);
            }
        }
        diags.push(diagnostic);
    }
    diags
}

/// The declarations of the file that can be removed whole, by the start of the
/// declared name.
struct Declarations {
    removable: FxHashMap<u32, Span>,
}

impl Declarations {
    fn find(program: StmtList, ctx: &AnalysisContext) -> Self {
        let mut finder = Finder {
            ctx,
            removable: FxHashMap::default(),
            listed: FxHashSet::default(),
        };
        walk_block(&mut finder, ctx.pools, program);
        Declarations {
            removable: finder.removable,
        }
    }

    /// The fix for the variable whose name starts at `name_start`, when its
    /// declaration is removable and sits alone on its lines.
    fn removal(&self, ctx: &AnalysisContext, name_start: u32, name: &str) -> Option<Fix> {
        let statement = *self.removable.get(&name_start)?;
        // The collector never keeps a fix in an include: no work for it.
        if ctx.in_include(statement) {
            return None;
        }
        let (start, end) = whole_lines(ctx.source, statement)?;
        let range = Span {
            start: u32::try_from(start).ok()?,
            end: u32::try_from(end).ok()?,
        };
        Some(
            Fix::new(
                format!("Remove unused variable `{name}`"),
                Edit {
                    span: file_span(ctx, range),
                    new_text: String::new(),
                    statement: file_span(ctx, statement),
                },
                true,
            )
            .with_condition(FixCondition::OutsideConditionalBranch)
            .with_condition(FixCondition::NotInSkippedText(name.to_string()))
            .with_condition(FixCondition::WholeExpansion),
        )
    }
}

/// Collects the variable declarations that nothing but the file can read and
/// that are one statement for one name.
struct Finder<'a> {
    ctx: &'a AnalysisContext<'a>,
    removable: FxHashMap<u32, Span>,
    /// The start of each declaration inside a `VAR` statement with a list of
    /// names: removing one would leave the others without their type.
    listed: FxHashSet<u32>,
}

impl Visitor for Finder<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        match &stmt.kind {
            StatementKind::VariableDeclarationList(list) => {
                for child in self.ctx.pools.stmt_iter(*list) {
                    self.listed.insert(child.span.start);
                }
            }
            StatementKind::VariableDeclaration {
                name,
                initial_value,
                access,
                is_new_shared,
                is_shared,
                is_new_global_shared,
                ..
            } if !self.listed.contains(&stmt.span.start)
                && matches!(access, None | Some(AccessModifier::Private))
                && !(*is_new_shared || *is_shared || *is_new_global_shared)
                // `DEFINE VARIABLE` takes constants only. A `VAR` initial value
                // can be a call, which the removal would drop. The statement is
                // read only when it has an initial value: no lexing for the
                // many that have none.
                && (initial_value.is_none() || self.starts_with_define(stmt.span)) =>
            {
                self.removable.insert(name.span.start, stmt.span);
            }
            _ => {}
        }
        true
    }
}

impl Finder<'_> {
    /// Whether the statement starts with `DEFINE` or an abbreviation of it
    /// (`DEF`, `DEFI`, ...), and not with `VAR`.
    fn starts_with_define(&self, span: Span) -> bool {
        let text = self
            .ctx
            .source
            .get(span.start as usize..span.end as usize)
            .unwrap_or("");
        let word = text
            .split(|c: char| !c.is_ascii_alphabetic())
            .next()
            .unwrap_or("");
        word.len() >= 3
            && "DEFINE".len() >= word.len()
            && "DEFINE"[..word.len()].eq_ignore_ascii_case(word)
    }
}

/// The byte range of the lines that hold `statement`, with the line break at
/// their end, or `None` when anything else stands on them: text before the
/// statement on its first line, or after its period on its last.
fn whole_lines(source: &str, statement: Span) -> Option<(usize, usize)> {
    let (start, end) = (statement.start as usize, statement.end as usize);
    let blank = |bytes: &[u8]| bytes.iter().all(|b| matches!(b, b' ' | b'\t'));
    let line_start = source.get(..start)?.rfind('\n').map_or(0, |at| at + 1);
    if !blank(source.get(line_start..start)?.as_bytes()) {
        return None;
    }
    let rest = source.get(end..)?;
    let blanks = rest
        .bytes()
        .take_while(|b| matches!(b, b' ' | b'\t'))
        .count();
    let after = &rest[blanks..];
    let line_end = if after.is_empty() {
        source.len()
    } else if after.starts_with("\r\n") {
        end + blanks + 2
    } else if after.starts_with('\n') {
        end + blanks + 1
    } else {
        return None;
    };
    Some((line_start, line_end))
}

/// Total reads credited to the table a table-shaped parameter names.
///
/// `TABLE FOR tt` puts a `Parameter` in `NamespaceId::Values` while every
/// reference to `tt` resolves through `NamespaceId::Buffers` instead. But those
/// references do not all land on one symbol, so a single scope-walking lookup is
/// not enough:
///
/// - `tt.field` and `BUFFER-COPY tt TO x` credit the `DEFINE TEMP-TABLE` symbol,
///   which sits in an *ancestor* scope of the parameter (file scope, typically).
/// - `FOR EACH tt:` and `FIND FIRST tt` declare a fresh implicit buffer symbol
///   in the block scope they open and credit *that*, leaving the temp-table's own
///   `read_count` at zero. Those scopes are *descendants* of the parameter's, so
///   an upward-only walk cannot see them — and `FOR EACH` is the single most
///   idiomatic thing to do with a table parameter.
///
/// So gather every `Buffers` binding of the name that the routine could be
/// talking about — one in an ancestor-or-self scope (the declaration) or in a
/// descendant scope (an implicit buffer opened inside the routine) — and sum
/// their reads.
///
/// Returns `None` when no such binding exists at all, which the caller treats as
/// "stay silent": the backing table is not visible, typically because it is
/// declared in an include we could not resolve, and an unprovable claim is not a
/// diagnostic. `DATASET FOR` lands there too, since `DEFINE DATASET` declares
/// into `Values` rather than `Buffers`.
///
/// Collapses into a def-use query once CFG def-use records land (#126).
///
/// `same_name` is the caller's pre-grouped `(symbol, declaring scope, reads)`
/// list of every `Buffers` binding sharing this parameter's name.
fn backing_read_count(
    sid: SymbolId,
    param_scope: ScopeId,
    tree: &ScopeTree,
    same_name: &[(SymbolId, ScopeId, u32)],
) -> Option<u32> {
    let mut found = false;
    let mut reads: u32 = 0;
    for &(other_id, other_scope, other_reads) in same_name {
        // Never answer with the parameter's own meaningless count.
        if other_id == sid {
            continue;
        }
        let visible_to_routine = tree.ancestors(param_scope).any(|s| s == other_scope);
        let opened_inside_routine = tree.ancestors(other_scope).any(|s| s == param_scope);
        if !visible_to_routine && !opened_inside_routine {
            continue;
        }
        found = true;
        reads = reads.saturating_add(other_reads);
    }
    found.then_some(reads)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::rules::test_ast;
    use oxabl_ast::{
        AccessModifier, DataType, DatasetDef, Identifier, ParameterDirection, ParameterType, Span,
        Statement, StatementKind, StmtList, TempTableDef, TypeSource,
    };
    use oxabl_schema::Schema;
    use oxabl_semantic::analyze_file;

    fn id(n: &str) -> Identifier {
        Identifier {
            span: Span {
                start: 0,
                end: n.len() as u32,
            },
            name: test_ast::name(n),
        }
    }
    fn stmt(k: StatementKind) -> Statement {
        Statement::new(k)
    }
    fn var_decl(n: &str, ty: DataType) -> Statement {
        stmt(StatementKind::VariableDeclaration {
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
    fn param(n: &str, dir: ParameterDirection) -> Statement {
        stmt(StatementKind::DefineParameter {
            direction: dir,
            param_type: ParameterType::Variable {
                name: id(n),
                type_source: TypeSource::Explicit(DataType::Integer),
                no_undo: false,
                extent: None,
            },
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
    fn fires_on_unused_variable() {
        let diags = analyze_and_lint(vec![var_decl("x", DataType::Integer)]);
        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].code.0, LINT0002);
        assert!(diags[0].message.contains("unused variable"));
    }

    #[test]
    fn does_not_fire_on_unused_shared_variable() {
        // A SHARED variable's readers may live in another file, so an unused
        // one within this file must not be flagged. Guards the within-file
        // SHARED flag → LINT0002 exemption.
        let shared = stmt(StatementKind::VariableDeclaration {
            access: None,
            is_static: false,
            name: id("gShared"),
            type_source: TypeSource::Explicit(DataType::Integer),
            initial_value: None,
            no_undo: false,
            extent: None,
            is_new_shared: false,
            is_shared: true,
            is_new_global_shared: false,
        });
        let diags = analyze_and_lint(vec![shared]);
        assert!(
            diags.is_empty(),
            "unused SHARED variable must be skipped: {diags:?}"
        );
    }

    #[test]
    fn does_not_fire_on_used_variable() {
        let u = oxabl_ast::Expression::new(oxabl_ast::ExpressionKind::Identifier(id("x")));
        let diags = analyze_and_lint(vec![
            var_decl("x", DataType::Integer),
            stmt(StatementKind::ExpressionStatement(test_ast::expr(u))),
        ]);
        assert!(diags.is_empty());
    }

    #[test]
    fn skip_list_output_parameter() {
        let stmts = vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("f"),
            return_type: DataType::Integer,
            body: test_ast::stmts(&[param("out", ParameterDirection::Output)]),
        })];
        let diags = analyze_and_lint(stmts);
        assert!(
            diags.is_empty(),
            "OUTPUT parameter must be skipped: {diags:?}"
        );
    }

    #[test]
    fn skip_list_input_output_parameter() {
        let stmts = vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("f"),
            return_type: DataType::Integer,
            body: test_ast::stmts(&[param("io", ParameterDirection::InputOutput)]),
        })];
        let diags = analyze_and_lint(stmts);
        assert!(diags.is_empty());
    }

    #[test]
    fn fires_on_unused_input_parameter() {
        // True positive: a read-free INPUT parameter is a genuine smell.
        let stmts = vec![stmt(StatementKind::Function {
            prototype_parameters: StmtList::EMPTY,
            name: id("f"),
            return_type: DataType::Integer,
            body: test_ast::stmts(&[param("in_", ParameterDirection::Input)]),
        })];
        let diags = analyze_and_lint(stmts);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("parameter"));
    }

    #[test]
    fn skip_list_interface_method_parameters() {
        let stmts = vec![stmt(StatementKind::Interface {
            type_parameters: None,
            supertype_arguments: None,
            name: id("I"),
            inherits: vec![],
            body: test_ast::stmts(&[stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: false,
                is_override: false,
                is_final: false,
                return_type: None,
                name: id("m"),
                parameters: test_ast::stmts(&[param("p", ParameterDirection::Input)]),
                body: StmtList::EMPTY,
            })]),
        })];
        let diags = analyze_and_lint(stmts);
        assert!(
            diags.is_empty(),
            "interface params must be skipped: {diags:?}"
        );
    }

    #[test]
    fn skip_list_abstract_method_parameters() {
        let stmts = vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("A"),
            inherits: None,
            implements: vec![],
            is_abstract: true,
            is_final: false,
            use_widget_pool: false,
            body: test_ast::stmts(&[stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: true,
                is_override: false,
                is_final: false,
                return_type: None,
                name: id("m"),
                parameters: test_ast::stmts(&[param("p", ParameterDirection::Input)]),
                body: StmtList::EMPTY,
            })]),
        })];
        let diags = analyze_and_lint(stmts);
        assert!(diags.is_empty());
    }

    #[test]
    fn skip_list_interface_method_parameter_is_not_duplicate_of_abstract() {
        // Interface and Abstract are independent skip-list entries; both
        // fixtures must stay green under the rule.
        let stmts_iface = vec![stmt(StatementKind::Interface {
            type_parameters: None,
            supertype_arguments: None,
            name: id("I"),
            inherits: vec![],
            body: test_ast::stmts(&[stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: false,
                is_override: false,
                is_final: false,
                return_type: None,
                name: id("m"),
                parameters: test_ast::stmts(&[param("x", ParameterDirection::Input)]),
                body: StmtList::EMPTY,
            })]),
        })];
        assert!(analyze_and_lint(stmts_iface).is_empty());
    }

    #[test]
    fn no_diagnostic_for_used_parameter_in_concrete_method() {
        use oxabl_ast::{Expression, ExpressionKind};
        let use_p = Expression::new(ExpressionKind::Identifier(id("p")));
        let stmts = vec![stmt(StatementKind::Class {
            type_parameters: None,
            supertype_arguments: None,
            name: id("C"),
            inherits: None,
            implements: vec![],
            is_abstract: false,
            is_final: false,
            use_widget_pool: false,
            body: test_ast::stmts(&[stmt(StatementKind::Method {
                extent: None,
                access: AccessModifier::Public,
                is_static: false,
                is_abstract: false,
                is_override: false,
                is_final: false,
                return_type: None,
                name: id("m"),
                parameters: test_ast::stmts(&[param("p", ParameterDirection::Input)]),
                body: test_ast::stmts(&[stmt(StatementKind::ExpressionStatement(test_ast::expr(
                    use_p,
                )))]),
            })]),
        })];
        assert!(analyze_and_lint(stmts).is_empty());
    }

    #[test]
    fn assigned_never_read_is_narrowed_away_to_lint0006() {
        // Deliberate contract change, not a regression: an assigned-never-read
        // variable used to warn here. It is a *dead store* — something computed
        // a value nothing consumes — and that finding belongs at the assignment,
        // so `assigned-but-never-read` (LINT0006) owns it now and this rule
        // narrows to "declared and never referenced at all". Paired with
        // `fires_at_the_write_site_for_a_dead_store` in
        // `assigned_but_never_read.rs`; one symbol must yield exactly one
        // diagnostic, never two.
        use oxabl_ast::{Expression, ExpressionKind, IntegerLiteral, Literal};
        let stmts = vec![
            var_decl("x", DataType::Integer),
            stmt(StatementKind::Assignment {
                target: test_ast::expr(Expression::new(ExpressionKind::Identifier(id("x")))),
                value: test_ast::expr(Expression::new(ExpressionKind::Literal(Literal::Integer(
                    IntegerLiteral {
                        span: Span { start: 0, end: 1 },
                        value: 1,
                    },
                )))),
            }),
        ];
        let diags = analyze_and_lint(stmts);
        assert!(
            diags.is_empty(),
            "written-then-unread is LINT0006's finding, not LINT0002's: {diags:?}"
        );
    }

    #[test]
    fn no_diagnostic_for_variable_used_as_do_loop_counter() {
        // `DEF VAR i` then `DO i = 1 TO 10:` — the counter is a use of `i`,
        // so LINT0002 must not fire (regression for #83, where the counter was
        // shadowed and both the def and the `DO i =` site were flagged).
        use oxabl_ast::{Expression, ExpressionKind, IntegerLiteral, Literal};
        let int_lit = |v: i64, end: u32| {
            Expression::new(ExpressionKind::Literal(Literal::Integer(IntegerLiteral {
                span: Span { start: 0, end },
                value: v,
            })))
        };
        let stmts = vec![
            var_decl("i", DataType::Integer),
            stmt(StatementKind::Do {
                loop_var: Some(id("i")),
                from: Some(test_ast::expr(int_lit(1, 1))),
                to: Some(test_ast::expr(int_lit(10, 2))),
                by: None,
                while_condition: None,
                transaction: false,
                on_actions: oxabl_ast::ExprList::EMPTY,
                records: Default::default(),
                body: StmtList::EMPTY,
            }),
        ];
        let diags = analyze_and_lint(stmts);
        assert!(
            diags.is_empty(),
            "DO-loop counter must not be flagged unused: {diags:?}"
        );
    }

    /// `DEFINE VARIABLE x` then `RUN proc (<dir> x).`
    ///
    /// The argument expression needs a real `NodeId`: the resolve pass keys
    /// its `references` side table by node id and silently drops
    /// `NodeId::DUMMY`, so a `Expression::new` argument would never carry the
    /// resolution `PASSED_AS_OUTPUT_ARG` is derived from.
    fn var_plus_run_arg(dir: ParameterDirection) -> Vec<Statement> {
        use oxabl_ast::{Expression, ExpressionKind, NodeId, RunArgument, RunTarget};
        use std::sync::atomic::{AtomicU32, Ordering};
        static COUNTER: AtomicU32 = AtomicU32::new(1);
        let nid = NodeId::from_u32(COUNTER.fetch_add(1, Ordering::Relaxed));
        vec![
            var_decl("x", DataType::Integer),
            stmt(StatementKind::Run {
                target: RunTarget::literal(test_ast::name("proc")),
                arguments: test_ast::run_args(&[RunArgument {
                    direction: dir,
                    expression: test_ast::expr(Expression::with_id(
                        nid,
                        Span { start: 0, end: 1 },
                        ExpressionKind::Identifier(id("x")),
                    )),
                }]),
                in_handle: None,
                persistent: false,
                persistent_handle: None,
                asynchronous: false,
                async_handle: None,
                event_procedure: None,
                no_error: false,
            }),
        ]
    }

    #[test]
    fn no_diagnostic_for_variable_passed_as_output_argument() {
        // The fix: a callee's required out-param that this call site never
        // reads back is still a use of the variable.
        let diags = analyze_and_lint(var_plus_run_arg(ParameterDirection::Output));
        assert!(
            diags.is_empty(),
            "OUTPUT-argument-only variable must be skipped: {diags:?}"
        );
    }

    #[test]
    fn no_diagnostic_for_variable_passed_as_input_output_argument() {
        let diags = analyze_and_lint(var_plus_run_arg(ParameterDirection::InputOutput));
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }

    #[test]
    fn no_diagnostic_for_variable_passed_as_input_argument() {
        // Already spared via `read_count`; pinned so the INPUT path can't
        // regress into a false positive if the flag ever moves.
        let diags = analyze_and_lint(var_plus_run_arg(ParameterDirection::Input));
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }

    #[test]
    fn no_double_handling_when_output_argument_is_also_read() {
        // Belt-and-braces: two independent skip paths (`read_count > 0` and
        // the flag) apply to the same symbol. This can't isolate either one —
        // it only pins that their overlap still yields a single, empty result
        // rather than a double-emit.
        use oxabl_ast::{Expression, ExpressionKind};
        let mut stmts = var_plus_run_arg(ParameterDirection::Output);
        stmts.push(stmt(StatementKind::ExpressionStatement(test_ast::expr(
            Expression::new(ExpressionKind::Identifier(id("x"))),
        ))));
        let diags = analyze_and_lint(stmts);
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }

    #[test]
    fn unused_variable_alongside_output_argument_still_warns() {
        // Discrimination: the skip is per-symbol, not per-file.
        let mut stmts = var_plus_run_arg(ParameterDirection::Output);
        stmts.insert(1, var_decl("spare", DataType::Integer));
        let diags = analyze_and_lint(stmts);
        assert_eq!(diags.len(), 1, "expected one diagnostic: {diags:?}");
        assert!(diags[0].message.contains("spare"), "{diags:?}");
    }

    // =======================================================================
    // Table- and dataset-shaped parameters (`PARAM_TABLE_LIKE` redirect)
    // =======================================================================

    fn temp_table(n: &str) -> Statement {
        stmt(StatementKind::DefineTempTable(Box::new(TempTableDef {
            access: None,
            is_static: false,
            name: id(n),
            no_undo: false,
            like_table: None,
            validate: false,
            use_indexes: vec![],
            fields: vec![],
            indexes: vec![],
            xml_options: None,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        })))
    }

    /// `DEFINE INPUT PARAMETER TABLE FOR n.` (or the other handle-ish forms).
    fn handle_param(n: &str, kind: oxabl_ast::HandleParamKind) -> Statement {
        stmt(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Handle {
                kind,
                name: id(n),
                passing: Default::default(),
            },
        })
    }

    /// `FIND FIRST n.` — a read of the buffer/temp-table `n`.
    fn find_stmt(n: &str) -> Statement {
        stmt(StatementKind::Find {
            find_type: oxabl_ast::FindType::First,
            buffer: id(n),
            of: None,
            key_value: None,
            where_clause: None,
            lock_type: oxabl_ast::LockType::NoLock,
            no_error: false,
        })
    }

    #[test]
    fn no_diagnostic_for_table_parameter_whose_table_is_used() {
        // The false positive: `tt`'s reads land on the DEFINE TEMP-TABLE, so
        // the parameter's own read_count stays 0 forever.
        let diags = analyze_and_lint(vec![
            temp_table("tt"),
            handle_param("tt", oxabl_ast::HandleParamKind::Table),
            find_stmt("tt"),
        ]);
        assert!(
            diags.is_empty(),
            "used TABLE FOR parameter must not warn: {diags:?}"
        );
    }

    #[test]
    fn no_diagnostic_for_table_parameter_used_only_as_field_qualifier() {
        // Pins the mechanism the redirect leans on: `resolve_field_access`
        // credits the qualifier as a Read unconditionally. If that ever stops,
        // this rule starts false-positiving again and this test is the alarm.
        use oxabl_ast::{Expression, ExpressionKind};
        let fa = Expression::new(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(Expression::new(ExpressionKind::Identifier(id("tt")))),
            field: id("f"),
        });
        let diags = analyze_and_lint(vec![
            temp_table("tt"),
            handle_param("tt", oxabl_ast::HandleParamKind::Table),
            stmt(StatementKind::ExpressionStatement(test_ast::expr(fa))),
        ]);
        assert!(
            diags.is_empty(),
            "field-qualifier-only reference must silence the parameter: {diags:?}"
        );
    }

    #[test]
    fn no_diagnostic_for_dataset_parameter() {
        // `DEFINE DATASET` declares into Values, not Buffers, so the lookup
        // misses and a dataset parameter takes the silent path.
        let ds = stmt(StatementKind::DefineDataset(Box::new(DatasetDef {
            name: id("ds"),
            access: None,
            is_static: false,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
            serializable: false,
            non_serializable: false,
            xml_options: None,
            reference_only: false,
            buffers: vec![id("tt")],
            data_relations: vec![],
            parent_id_relations: vec![],
        })));
        let diags = analyze_and_lint(vec![
            temp_table("tt"),
            ds,
            handle_param("ds", oxabl_ast::HandleParamKind::Dataset),
        ]);
        assert!(
            diags.iter().all(|d| !d.message.contains("ds")),
            "DATASET FOR parameter must not warn: {diags:?}"
        );
    }

    #[test]
    fn dataset_parameter_stays_silent_even_when_its_dataset_is_unused() {
        // Deliberate asymmetry with `TABLE FOR`, pinned so it reads as a choice
        // rather than an accident: `DEFINE DATASET` declares into `Values`, not
        // `Buffers`, so the redirect's lookup always misses for a dataset and
        // the rule always takes the silent path. A dataset parameter therefore
        // never warns, where an unused `TABLE FOR` parameter still does. Silence
        // is the safe direction; recovering the dataset true positive needs the
        // dataset modelling this change deliberately does not touch.
        let ds = stmt(StatementKind::DefineDataset(Box::new(DatasetDef {
            name: id("ds"),
            access: None,
            is_static: false,
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
            serializable: false,
            non_serializable: false,
            xml_options: None,
            reference_only: false,
            buffers: vec![id("tt")],
            data_relations: vec![],
            parent_id_relations: vec![],
        })));
        let diags = analyze_and_lint(vec![
            temp_table("tt"),
            ds,
            handle_param("ds", oxabl_ast::HandleParamKind::Dataset),
        ]);
        assert!(
            diags.iter().all(|d| !d.message.contains("ds")),
            "dataset parameter must stay silent even when unused: {diags:?}"
        );
    }

    #[test]
    fn fires_on_table_parameter_whose_table_is_never_referenced() {
        // The preserved true positive (R3): the redirect points the question at
        // the right symbol, it does not blanket-exempt table parameters.
        let diags = analyze_and_lint(vec![
            temp_table("tt"),
            handle_param("tt", oxabl_ast::HandleParamKind::Table),
        ]);
        assert_eq!(diags.len(), 1, "expected one diagnostic: {diags:?}");
        assert_eq!(diags[0].code.0, LINT0002);
        assert!(diags[0].message.contains("tt"), "{diags:?}");
    }

    #[test]
    fn no_diagnostic_when_backing_table_is_not_discoverable() {
        // No DEFINE TEMP-TABLE in sight — typically declared in an include we
        // could not resolve. Stay silent rather than guess, and do not panic.
        let diags = analyze_and_lint(vec![handle_param("tt", oxabl_ast::HandleParamKind::Table)]);
        assert!(
            diags.is_empty(),
            "undiscoverable backing table must stay silent: {diags:?}"
        );
    }

    #[test]
    fn fires_on_unused_table_handle_parameter() {
        // Discrimination: `TABLE-HANDLE` names a real handle value whose reads
        // land on the parameter, so it keeps its own read_count and still
        // warns. Proves the redirect did not widen into the handle forms.
        let diags = analyze_and_lint(vec![
            temp_table("tt"),
            handle_param("h", oxabl_ast::HandleParamKind::TableHandle),
            find_stmt("tt"),
        ]);
        assert_eq!(diags.len(), 1, "expected one diagnostic: {diags:?}");
        assert!(diags[0].message.contains('h'), "{diags:?}");
    }

    #[test]
    fn unused_variable_alongside_used_table_parameter_still_warns() {
        // Discrimination: the redirect is per-symbol, not per-file.
        let diags = analyze_and_lint(vec![
            temp_table("tt"),
            handle_param("tt", oxabl_ast::HandleParamKind::Table),
            find_stmt("tt"),
            var_decl("spare", DataType::Integer),
        ]);
        assert_eq!(diags.len(), 1, "expected one diagnostic: {diags:?}");
        assert!(diags[0].message.contains("spare"), "{diags:?}");
    }

    #[test]
    fn no_diagnostic_on_procedure_declaration() {
        // Procedure symbols aren't candidates (SymbolKind::Procedure, not
        // Variable/Parameter).
        let diags = analyze_and_lint(vec![stmt(StatementKind::Procedure {
            name: id("p"),
            body: StmtList::EMPTY,
            is_prototype: false,
            is_external: false,
        })]);
        assert!(diags.is_empty());
    }

    #[test]
    fn synthetic_schema_symbols_not_reported() {
        // Schema-backed resolution synthesizes symbols the resolve pass
        // never counts as read: `Customer.Name` under a loaded schema mints
        // a default-buffer symbol and a `Field` symbol whose read_count
        // stays 0. Pin that the rule's Variable/Parameter kind filter keeps
        // both out — if the filter ever widens to Buffer/Field, this is the
        // regression that catches it.
        use oxabl_ast::{Expression, ExpressionKind};
        use oxabl_schema::test_support::customer_schema;

        let fa = Expression::new(ExpressionKind::FieldAccess {
            qualifier: test_ast::expr(Expression::new(ExpressionKind::Identifier(id("Customer")))),
            field: id("Name"),
        });
        let stmts = vec![stmt(StatementKind::ExpressionStatement(test_ast::expr(fa)))];
        let schema = customer_schema();
        let stmts = test_ast::stmts(&stmts);
        let diags = test_ast::with_ctx("", &schema, |ctx| {
            let sem = analyze_file(stmts, ctx);
            run(stmts, &sem, ctx)
        });
        assert!(diags.is_empty(), "unexpected diags: {diags:?}");
    }
}
