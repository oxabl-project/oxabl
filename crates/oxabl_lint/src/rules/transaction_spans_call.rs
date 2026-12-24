//! `transaction-spans-call` lint (TX004), group `strict.transactions`.
//!
//! Fires on a `RUN` inside a transaction block whose callee is not in the
//! file: an external procedure, a procedure run in another procedure's handle
//! (`RUN p IN h`), or a target named at run time (`RUN VALUE(...)`).
//!
//! # Why
//!
//! A called procedure runs inside the caller's transaction: its updates join
//! it and are undone with it, its own transaction blocks are only
//! sub-transactions, and the transaction holds its locks until the call
//! returns. When the callee is not in the file, nothing here shows whether it
//! updates the database, waits for the user or takes a long time.
//!
//! ```abl
//! DO TRANSACTION:
//!     FIND FIRST Customer EXCLUSIVE-LOCK.
//!     Customer.Balance = 0.
//!     RUN notify.p (Customer.CustNum).
//! END.
//! ```
//!
//! Fixed:
//!
//! ```abl
//! DEFINE VARIABLE iCust AS INTEGER NO-UNDO.
//! DO FOR Customer TRANSACTION:
//!     FIND FIRST Customer EXCLUSIVE-LOCK.
//!     Customer.Balance = 0.
//!     iCust = Customer.CustNum.
//! END.
//! RUN notify.p (iCust).
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic per `RUN`, naming the outermost transaction block around it
//! in its routine (the transaction blocks `transaction-spans-ui`, TX003,
//! counts).
//!
//! The shared pipeline supplies cross-file callee summaries. A complete
//! transitive summary with no create, update or delete suppresses the finding.
//! Missing and partial summaries remain Unknown. Calls with known writes keep
//! the finding. The direct `run` and `check` entry points have no provider and
//! retain the conservative file-only result.
//!
//! Not reported:
//!
//! - a callee with a complete transitive summary and no database writes;
//!
//! - a `RUN` of an internal procedure the file defines with a body (also with
//!   `IN THIS-PROCEDURE`): its statements are in the file, and the other
//!   transaction rules read them;
//! - a `RUN` of a procedure the file declares `EXTERNAL` (a shared library),
//!   which cannot update the database;
//! - in an include checked alone, a `RUN` of a name with no path or
//!   extension, which may be an internal procedure of the includer;
//! - `RUN ... ASYNCHRONOUS` and `RUN ... ON SERVER h`: the callee runs in
//!   another session, outside the transaction (`ON [SERVER] SESSION` is the
//!   local session, and is reported);
//! - a block that is a transaction block only by an inferred rule, only
//!   because of a temp-table update, or only when no schema is loaded;
//! - in an include checked alone, its main block;
//! - a table that a base class the index cannot read may shadow with a
//!   temp-table or buffer of the same name;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! # Include files
//!
//! A finding in an include is reported in the include when the include alone
//! shows it, else at the `{...}` site in the including file.

use oxabl_ast::{AstPools, NameId, RunTarget, Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lexer::{Kind, Lexer};
use oxabl_scope::FileScopes;
use oxabl_semantic::AnalysisContext;

use super::TX004;
use super::handle_support::{quote, warning};
use super::lock_support::{describe_block, enclosing_transaction, locate, not_judged};
use super::statement_index::StatementIndex;
use super::syntactic::{leading_tokens, source_of};

/// Kebab-case rule name.
pub const NAME: &str = "transaction-spans-call";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.transactions";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A RUN inside a transaction whose callee is not in the file, so its effects are unknown";

/// Entry point: analyse the file, then [`check`].
pub fn run(
    program: StmtList,
    _sem: &oxabl_semantic::Semantic,
    ctx: &AnalysisContext,
) -> Vec<Diagnostic> {
    check(&crate::shared::analyze_scopes(program, ctx), program, ctx)
}

/// Shared entry point with optional cross-file callee summaries.
pub fn check_shared(
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    judge(shared.scopes(program, ctx), program, ctx, shared)
        .into_iter()
        .filter(|d| {
            !shared
                .callee_summary(d.span.span.start)
                .is_some_and(|s| s.known_no_writes())
        })
        .collect()
}

/// What a `RUN` calls, when its statements are not in the file.
enum Callee {
    /// `RUN VALUE(...)`.
    Dynamic,
    /// `RUN p IN h`.
    InHandle(NameId),
    /// A literal target the file does not define.
    Outside(NameId),
}

/// The findings over an analysed file.
pub fn check(scopes: &FileScopes, program: StmtList, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    judge(scopes, program, ctx, &crate::RunShared::default())
}

fn judge(
    scopes: &FileScopes,
    program: StmtList,
    ctx: &AnalysisContext,
    shared: &crate::RunShared,
) -> Vec<Diagnostic> {
    if not_judged(scopes, ctx) {
        return Vec::new();
    }
    let fragment = ctx.source_context.is_include_fragment();
    let mut diags = Vec::new();
    for (span, callee) in opaque_runs(shared.statement_lists(program, ctx), ctx.pools, ctx.source) {
        // In an include checked alone, a bare name may be an internal
        // procedure of the includer.
        if fragment
            && matches!(&callee, Callee::Outside(name) if !ctx.pools.name(*name).contains(['.', '/', '\\']))
        {
            continue;
        }
        let Some((unit, block)) = locate(scopes, span.start) else {
            continue;
        };
        let Some(tx) = enclosing_transaction(scopes, unit, block, fragment) else {
            continue;
        };
        // Lexes the statement, so it is asked only inside a transaction.
        if on_server(ctx.source, span) {
            continue;
        }
        let what = match callee {
            Callee::Dynamic => "a procedure named at run time".to_string(),
            Callee::InHandle(name) => {
                let name = ctx.pools.name(name);
                format!("`{name}` in another running procedure, which this file does not show")
            }
            Callee::Outside(name) => {
                format!("`{}`, which is not in this file", ctx.pools.name(name))
            }
        };
        diags.push(warning(
            ctx,
            TX004,
            format!(
                "`{}` runs {what} inside the transaction of {}: what it updates, and how long it \
                 takes, is not known here",
                quote(ctx.source, span),
                describe_block(ctx.source, unit, tx),
            ),
            "Run it before or after the transaction, or check that it neither waits for the user \
             nor takes long: its updates join the transaction, and the transaction's locks are \
             held until it returns."
                .to_string(),
            span,
        ));
    }
    diags
}

/// Every `RUN` whose callee is not in the file, in source order. One with an
/// `ON SERVER` phrase, which runs in another session, is among them.
fn opaque_runs(statements: &StatementIndex, pools: &AstPools, source: &str) -> Vec<(Span, Callee)> {
    struct Runs<'a> {
        pools: &'a AstPools,
        source: &'a str,
        runs: Vec<(Span, Callee)>,
    }
    impl Runs<'_> {
        fn statement(&mut self, stmt: &Statement) {
            let StatementKind::Run {
                target,
                in_handle,
                asynchronous,
                ..
            } = &stmt.kind
            else {
                return;
            };
            if *asynchronous {
                return;
            }
            let this_procedure = in_handle.is_some_and(|h| {
                leading_tokens(self.source, self.pools.expr(h).span, 2)
                    .iter()
                    .map(|(t, _)| t.kind)
                    .eq([Kind::ThisProcedure])
            });
            let callee = match (target, in_handle) {
                (RunTarget::Dynamic(_), _) => Callee::Dynamic,
                (RunTarget::Literal { name, .. }, Some(_)) if !this_procedure => {
                    Callee::InHandle(*name)
                }
                (RunTarget::Literal { name, .. }, _) => Callee::Outside(*name),
            };
            self.runs.push((stmt.span, callee));
        }
    }
    let mut v = Runs {
        pools,
        source,
        runs: Vec::new(),
    };
    for stmt in statements.all(pools) {
        v.statement(stmt);
    }
    let internal = internal_procedures(statements, pools);
    let mut runs: Vec<(Span, Callee)> = v
        .runs
        .into_iter()
        .filter(|(_, c)| match c {
            Callee::Outside(name) => {
                let name = pools.name(*name);
                !internal.iter().any(|p| p.eq_ignore_ascii_case(name))
            }
            _ => true,
        })
        .collect();
    runs.sort_by_key(|(s, _)| s.start);
    runs
}

/// The internal procedures the file defines with a body, or as an entry
/// point of a shared library.
fn internal_procedures(statements: &StatementIndex, pools: &AstPools) -> Vec<String> {
    struct Procs<'a>(&'a AstPools, Vec<String>);
    impl Procs<'_> {
        fn statement(&mut self, stmt: &Statement) {
            if let StatementKind::Procedure {
                name,
                is_prototype,
                is_external,
                ..
            } = &stmt.kind
                && (!is_prototype || *is_external)
            {
                self.1.push(self.0.ident(*name).to_string());
            }
        }
    }
    let mut v = Procs(pools, Vec::new());
    for stmt in statements.all(pools) {
        v.statement(stmt);
    }
    v.1
}

/// Whether the `RUN` has an `ON [SERVER] h` phrase: the callee runs in
/// another session. `ON [SERVER] SESSION` names the local session.
fn on_server(source: &str, span: Span) -> bool {
    let text = source_of(source, span).unwrap_or("");
    let mut depth = 0u32;
    let mut tokens = Lexer::new(text)
        .take_while(|t| t.kind != Kind::Eof)
        .filter(|t| t.kind != Kind::Comment);
    while let Some(t) = tokens.next() {
        match t.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth = depth.saturating_sub(1),
            Kind::On if depth == 0 => {
                let mut next = tokens.next().map(|t| t.kind);
                if next == Some(Kind::Server) {
                    next = tokens.next().map(|t| t.kind);
                }
                let after = tokens.next().map(|t| t.kind);
                return next != Some(Kind::Session) || after == Some(Kind::Colon);
            }
            _ => {}
        }
    }
    false
}
