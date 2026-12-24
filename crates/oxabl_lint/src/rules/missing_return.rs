//! `missing-return` lint (NL005), group `strict.nulls`.
//!
//! Fires on a method, user function or computed property getter with a return
//! type whose body can reach its end without a `RETURN`, and on a `RETURN`
//! with no value in such a routine. On that path the routine returns the
//! unknown value `?`.
//!
//! # Why
//!
//! The compiler accepts a typed routine that falls off its end, with no
//! warning. A caller that reads the result then gets `?`, and a test such as
//! `IF NOT hasLines(n)` skips both branches. A `RETURN.` with no value in a
//! typed method or function compiles with warning 2750 and returns `?` too. A
//! computed `GET` that falls off its end compiles with no warning, as a method
//! does.
//!
//! ```abl
//! CLASS Flow:
//!     METHOD PUBLIC LOGICAL hasLines(INPUT piOrder AS INTEGER):
//!         IF piOrder = 0 THEN
//!             RETURN FALSE.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! Fixed — every path returns:
//!
//! ```abl
//! CLASS Flow:
//!     METHOD PUBLIC LOGICAL hasLines(INPUT piOrder AS INTEGER):
//!         IF piOrder = 0 THEN
//!             RETURN FALSE.
//!         RETURN TRUE.
//!     END METHOD.
//! END CLASS.
//! ```
//!
//! # What is and is not reported
//!
//! Two kinds of finding, with the same code:
//!
//! - A path that falls off the end of the routine: one diagnostic per routine,
//!   on its `END METHOD`, `END FUNCTION` or `END GET`. A path that leaves with
//!   `RETURN value`, `RETURN ERROR`, `RETURN NO-APPLY`, `UNDO, RETURN`,
//!   `UNDO, THROW`, `THROW`, `STOP` or `QUIT` does not reach the end, and
//!   neither does a loop that nothing leaves. An error counts as a path to the
//!   end only when the author handled it: a `CATCH` block that falls through,
//!   or an `ON ERROR UNDO, LEAVE` phrase. The routine then returns `?` after
//!   the error was handled. The default error handling of a block is not
//!   followed.
//! - A `RETURN.` with no value: one diagnostic on each such statement. Only a
//!   plain `RETURN.` counts. `RETURN ERROR`, `RETURN NO-APPLY` and
//!   `UNDO, RETURN` are other statements.
//!
//! Not reported:
//!
//! - a `VOID` method, a constructor, a destructor and a `SET` accessor;
//! - an `ABSTRACT` method, a `FORWARD` or `IN` function and an automatic
//!   property accessor: they have no body;
//! - a recovered parse, which no finding of the rule is made for;
//! - a routine whose flow the analysis does not know exactly: an include that
//!   was not expanded, a `{&name}` that expanded to nothing inside it, a
//!   statement the control-flow graph cannot place, or an `&IF` that the
//!   preprocessor did not decide. Such a routine gets no fall-off finding. A
//!   `RETURN.` in it is still reported, because the statement is plain text;
//! - a `DO WHILE TRUE` loop, which only `RETURN`, `LEAVE` and a handled error
//!   leave.

use oxabl_ast::{AstPools, DataType, NodeId, Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_flow::{Cfg, Edge, EdgeKind, ExitKind, NodeIx, NodeKind, OpaqueReason, Origin, UnitKind};
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::AnalysisContext;

use super::NL005;
use super::syntactic::{Visitor, file_span, walk_block};
use crate::RunShared;

/// Kebab-case rule name.
pub const NAME: &str = "missing-return";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.nulls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A method or function with a return type that can end, or RETURN, without a value";

/// A routine with a return type, as the AST gives it.
struct Candidate {
    stmt: NodeId,
    body: StmtList,
    kind: UnitKind,
    name: String,
    /// The return type as a message names it.
    ty: String,
    /// The text that holds the routine's closing `END`.
    extent: Span,
    /// The place to report when the closing `END` cannot be found.
    fallback: Span,
}

/// Entry point: collect the routines, then [`check`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check(program, ctx, &RunShared::default())
}

/// The findings over a file.
pub fn check(program: StmtList, ctx: &AnalysisContext, shared: &RunShared) -> Vec<Diagnostic> {
    if ctx.parse_recovered {
        return Vec::new();
    }
    let mut found = Candidates {
        pools: ctx.pools,
        list: Vec::new(),
    };
    walk_block(&mut found, ctx.pools, program);
    if found.list.is_empty() {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    let tokens = shared.tokens(ctx);
    let mut diags = Vec::new();
    for c in &found.list {
        // The end of the text closed this routine, so its shape is not known.
        if ctx.unclosed_blocks.contains(&c.stmt) {
            continue;
        }
        diags.extend(bare_returns(ctx, tokens, c));
        for cfg in flow
            .units_defined_by(c.stmt)
            .filter(|u| u.unit().kind == c.kind)
        {
            if is_known(cfg, ctx) && falls_off(cfg, ctx.source) {
                diags.push(finding(ctx, tokens, c));
            }
        }
    }
    diags
}

struct Candidates<'a> {
    pools: &'a AstPools,
    list: Vec<Candidate>,
}

impl Visitor for Candidates<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        match &stmt.kind {
            StatementKind::Method {
                is_abstract: false,
                return_type: Some(ty),
                extent,
                name,
                body,
                ..
            } => {
                let mut ty = type_name(ty);
                if extent.is_some() {
                    ty.push_str(" EXTENT");
                }
                self.list.push(Candidate {
                    stmt: stmt.id,
                    body: *body,
                    kind: UnitKind::Method,
                    name: self.pools.ident(*name).to_string(),
                    ty,
                    extent: stmt.span,
                    fallback: name.span,
                });
            }
            StatementKind::Function {
                name,
                return_type,
                body,
                ..
            } => self.list.push(Candidate {
                stmt: stmt.id,
                body: *body,
                kind: UnitKind::Function,
                name: self.pools.ident(*name).to_string(),
                ty: type_name(return_type),
                extent: stmt.span,
                fallback: name.span,
            }),
            StatementKind::Property(def) => {
                if let (Some(body), Some(span)) = (def.get_body, def.get_span) {
                    let mut ty = type_name(&def.data_type);
                    if def.extent.is_some() {
                        ty.push_str(" EXTENT");
                    }
                    self.list.push(Candidate {
                        stmt: stmt.id,
                        body,
                        kind: UnitKind::PropertyGet,
                        name: self.pools.ident(def.name).to_string(),
                        ty,
                        extent: span,
                        fallback: span,
                    });
                }
            }
            _ => {}
        }
        true
    }
}

/// The statements `RETURN.` of a routine's own body: no value, no `ERROR`, no
/// `NO-APPLY`, no `UNDO`. The compiler warns about each (2750) and the routine
/// returns `?`.
struct BareReturns<'a> {
    tokens: &'a [Token],
    spans: Vec<Span>,
}

impl Visitor for BareReturns<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        match &stmt.kind {
            StatementKind::Return(None) if is_plain_return(self.tokens, stmt.span) => {
                self.spans.push(stmt.span);
                true
            }
            // A trigger block returns for itself.
            StatementKind::On { .. } => false,
            _ => true,
        }
    }
}

/// Whether the tokens of the statement at `span` are `RETURN` and the period.
fn is_plain_return(tokens: &[Token], span: Span) -> bool {
    let from = tokens.partition_point(|t| t.start < span.start);
    let mut own = tokens[from..].iter().take_while(|t| t.start < span.end);
    matches!(
        (own.next(), own.next(), own.next()),
        (Some(r), Some(p), None) if r.kind == Kind::KwReturn && p.kind == Kind::Period
    )
}

fn bare_returns(ctx: &AnalysisContext, tokens: &[Token], c: &Candidate) -> Vec<Diagnostic> {
    let mut found = BareReturns {
        tokens,
        spans: Vec::new(),
    };
    walk_block(&mut found, ctx.pools, c.body);
    let what = what(c);
    found
        .spans
        .into_iter()
        .map(|at| {
            let message = format!(
                "{what} returns {}, but this RETURN has no value and returns ?",
                c.ty
            );
            Diagnostic::warning(NL005, message, file_span(ctx, at))
                .with_help("Give `RETURN` a value.".to_string())
        })
        .collect()
}

fn what(c: &Candidate) -> String {
    match c.kind {
        UnitKind::PropertyGet => format!("The getter of `{}`", c.name),
        _ => format!("`{}`", c.name),
    }
}

fn type_name(ty: &DataType) -> String {
    match ty {
        DataType::Integer => "INTEGER".to_string(),
        DataType::Int64 => "INT64".to_string(),
        DataType::Decimal => "DECIMAL".to_string(),
        DataType::Character => "CHARACTER".to_string(),
        DataType::Logical => "LOGICAL".to_string(),
        DataType::Date => "DATE".to_string(),
        DataType::DateTime => "DATETIME".to_string(),
        DataType::DateTimeTz => "DATETIME-TZ".to_string(),
        DataType::Handle => "HANDLE".to_string(),
        DataType::Rowid => "ROWID".to_string(),
        DataType::Recid => "RECID".to_string(),
        DataType::Raw => "RAW".to_string(),
        DataType::Memptr => "MEMPTR".to_string(),
        DataType::Longchar => "LONGCHAR".to_string(),
        DataType::Clob => "CLOB".to_string(),
        DataType::Blob => "BLOB".to_string(),
        DataType::Com => "COM-HANDLE".to_string(),
        DataType::Class(name) => name.clone(),
        DataType::Generic(generic) => generic.class.clone(),
        DataType::PreprocIf(_) => "its declared type".to_string(),
    }
}

/// Whether the graph of the unit is exact enough to say that no path falls
/// off its end.
fn is_known(cfg: &Cfg, ctx: &AnalysisContext) -> bool {
    let span = cfg.unit().span;
    let elided = |offsets: &[u32]| offsets.iter().any(|&o| span.start <= o && o < span.end);
    if elided(ctx.elided) || elided(ctx.elided_includes) {
        return false;
    }
    let blind = cfg
        .opaque_nodes()
        .any(|(_, reason)| reason != OpaqueReason::SkippedStatement);
    let preproc = cfg.edges().iter().any(|e| e.kind == EdgeKind::Preproc);
    !blind && !preproc
}

/// Whether a path from the entry reaches the end of the unit by falling
/// through.
///
/// A raised condition counts only when the author handled it: a `CATCH` block
/// or an `ON ... UNDO, LEAVE` phrase. The default handling of a block (an
/// error undoes it, and the retry is turned into a leave) is not followed,
/// because the model of that default is not checked against a compiler.
fn falls_off(cfg: &Cfg, source: &str) -> bool {
    let Some(exit) = cfg.exit(ExitKind::Return) else {
        return false;
    };
    let mut seen = vec![false; cfg.node_count()];
    let mut stack = vec![cfg.entry()];
    seen[cfg.entry().index()] = true;
    while let Some(n) = stack.pop() {
        for e in cfg.successors(n) {
            if e.kind != EdgeKind::Catch && handled_by_default(cfg, n) {
                continue;
            }
            if e.to == exit && e.kind == EdgeKind::Normal {
                return true;
            }
            if endless(cfg, source, e) {
                continue;
            }
            if !seen[e.to.index()] {
                seen[e.to.index()] = true;
                stack.push(e.to);
            }
        }
    }
    false
}

/// Whether `n` is the handler of a condition that its block handles only by
/// default, with no `ON` phrase.
fn handled_by_default(cfg: &Cfg, n: NodeIx) -> bool {
    let node = cfg.node(n);
    let NodeKind::Handler(condition) = node.kind else {
        return false;
    };
    cfg.block(node.block)
        .handling(condition)
        .is_none_or(|h| h.origin == Origin::Default)
}

/// Whether `edge` is the exit of a loop whose condition is a constant true.
fn endless(cfg: &Cfg, source: &str, edge: &Edge) -> bool {
    if edge.kind != EdgeKind::LoopDone {
        return false;
    }
    let head = cfg.node(edge.from);
    head.kind == NodeKind::Head
        && source
            .get(head.span.start as usize..head.span.end as usize)
            .is_some_and(has_constant_while)
}

fn has_constant_while(header: &str) -> bool {
    let lower = header.to_ascii_lowercase();
    let Some(at) = lower.find("while") else {
        return false;
    };
    let rest = lower[at + "while".len()..].trim_start();
    let rest = rest.trim_start_matches('(').trim_start();
    ["true", "yes"].iter().any(|w| {
        rest.strip_prefix(w).is_some_and(|after| {
            let after = after.trim_start_matches(')').trim_start();
            after.is_empty() || after.starts_with(':') || after.starts_with("transaction")
        })
    })
}

fn finding(ctx: &AnalysisContext, tokens: &[Token], c: &Candidate) -> Diagnostic {
    let at = closing_end(tokens, c.extent).unwrap_or(c.fallback);
    let what = what(c);
    let message = format!(
        "{what} returns {}, but a path reaches the end without RETURN and returns ?",
        c.ty
    );
    let help = "End every path with `RETURN value`. A caller that reads the result gets `?` \
                where the path ends.";
    Diagnostic::warning(NL005, message, file_span(ctx, at)).with_help(help.to_string())
}

/// The `END` of a routine with the word after it (`END METHOD`), from the
/// tokens inside `extent`, which ends with the period of the `END`.
fn closing_end(tokens: &[Token], extent: Span) -> Option<Span> {
    let upto = tokens.partition_point(|t| t.end <= extent.end);
    let mut it = tokens[..upto]
        .iter()
        .rev()
        .take_while(|t| t.start >= extent.start);
    let mut last = it.next()?;
    if last.kind == Kind::Period {
        last = it.next()?;
    }
    if last.kind == Kind::End {
        return Some(Span {
            start: last.start,
            end: last.end,
        });
    }
    let end = it.next()?;
    (end.kind == Kind::End && matches!(last.kind, Kind::Method | Kind::Function | Kind::Get))
        .then_some(Span {
            start: end.start,
            end: last.end,
        })
}
