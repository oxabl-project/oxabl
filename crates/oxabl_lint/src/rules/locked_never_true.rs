//! `locked-never-true` lint (LK004), group `strict.locks`.
//!
//! Fires on a `LOCKED b` test where, on every path, the statement that last
//! found `b` is a `FIND` that takes a lock and has no `NO-WAIT`.
//!
//! # Why
//!
//! `LOCKED` is true only after a `FIND ... NO-WAIT` or `GET ... NO-WAIT` that
//! another session's lock stopped. Without `NO-WAIT` the `FIND` waits for the
//! lock, so the branch that was meant to answer "try again" never runs, and the
//! user waits for the lock instead.
//!
//! ```abl
//! DO TRANSACTION:
//!     FIND Customer WHERE Customer.CustNum = 1 EXCLUSIVE-LOCK NO-ERROR.
//!     IF LOCKED Customer THEN MESSAGE "Try again".
//! END.
//! ```
//!
//! Fixed:
//!
//! ```abl
//! DO TRANSACTION:
//!     FIND Customer WHERE Customer.CustNum = 1 EXCLUSIVE-LOCK NO-ERROR NO-WAIT.
//!     IF LOCKED Customer THEN MESSAGE "Try again".
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! One diagnostic per `LOCKED` test, on the flow graph of its routine.
//!
//! Not reported:
//!
//! - a test that some path reaches with no `FIND` of the buffer in the routine,
//!   or after a `NO-WAIT` search, a `NO-LOCK` read, a `GET`, a `FOR` phrase or
//!   a `FIND` that raised;
//! - a buffer that is passed to a call, named by a statement the model does not
//!   know or reached through its handle, anywhere in the file;
//! - a buffer that another routine of the file searches with `NO-WAIT`;
//! - a `SHARED` buffer, a buffer parameter and a trigger buffer, which other
//!   code positions;
//! - a temp-table, or a table the loaded schema does not have (with no schema,
//!   nothing is reported);
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! # Include files
//!
//! A finding in an include is reported in the include when the include alone
//! shows it, else at the `{...}` site in the including file.

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_flow::{
    Cfg, Edge, EdgeKind, FileFlow, NodeIx, NodeKind,
    dataflow::{Analysis, Direction, solve_within},
};
use oxabl_lexer::{Kind, Token};
use oxabl_scope::{BufferKind, FileScopes, Lock, LockMode, ReadKind, RecordRead, Reference, Table};
use oxabl_semantic::AnalysisContext;
use rustc_hash::FxHashMap;

use super::LK004;
use super::handle_support::{quote, warning};
use super::lock_support::{buffer_label, no_wait, not_judged};
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "locked-never-true";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.locks";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A LOCKED test after a FIND without NO-WAIT, which waits and so is never locked";

/// The fact bit for "something else may have searched the buffer last". The
/// other bits are the waiting finds, one each.
const OTHER: u64 = 1;
/// Waiting finds of one buffer in one routine that the fact can name.
const MAX_FINDS: usize = 63;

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
    let tests = locked_tests(shared.tokens(ctx));
    if tests.is_empty() {
        return Vec::new();
    }
    let scopes = shared.scopes(program, ctx);
    if not_judged(scopes, ctx) {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    let refs = scopes.references();
    let mut diags = Vec::new();
    for test in tests {
        let at = refs.partition_point(|r| r.at.start < test.name);
        let Some(reference) = refs.get(at).filter(|r| r.at.start == test.name) else {
            continue;
        };
        let Some(stmt) = reference.stmt else { continue };
        if !judged(scopes, shared.tokens(ctx), reference) {
            continue;
        }
        let cfg = flow.unit(reference.unit);
        let Some(finds) = Finds::of(scopes, ctx, flow, reference) else {
            continue;
        };
        let Ok(solution) = solve_within(cfg, &finds, oxabl_flow::dataflow::default_budget(cfg))
        else {
            continue;
        };
        let mut last = 0;
        for &node in cfg.nodes_of(stmt) {
            if matches!(cfg.node(node).kind, NodeKind::Stmt | NodeKind::Head) {
                last |= *solution.before(node);
            }
        }
        if last == 0 || last & OTHER != 0 {
            continue;
        }
        diags.push(finding(ctx, &test, reference.at, &finds, last));
    }
    diags
}

/// `last` has one bit for each search of `finds` that can have run before `test`.
fn finding(ctx: &AnalysisContext, test: &Test, at: Span, finds: &Finds, last: u64) -> Diagnostic {
    let which = last.trailing_zeros() as usize - 1;
    let find = finds.spans[which];
    let more = match last.count_ones() {
        1 => String::new(),
        2 => " (or 1 other)".to_string(),
        n => format!(" (or one of {} others)", n - 1),
    };
    let name = &finds.name;
    let span = Span {
        start: test.keyword,
        end: at.end,
    };
    let mut d = warning(
        ctx,
        LK004,
        format!(
            "`LOCKED {}` is always false here: `{}`{more} has no NO-WAIT, so it waits for \
             the lock",
            quote(ctx.source, at),
            quote(ctx.source, find).trim_end(),
        ),
        format!(
            "Add `NO-WAIT` to the `FIND` of `{name}` if the branch is wanted, or remove the \
             branch."
        ),
        span,
    );
    d.labels.push(Label {
        span: file_span(ctx, find),
        message: "this `FIND` waits for the lock".to_string(),
    });
    d
}

/// One `LOCKED b` in the source.
struct Test {
    keyword: u32,
    /// Where the buffer name starts.
    name: u32,
}

/// Every `LOCKED b` and `LOCKED(b)`, but not the `:LOCKED` of a handle.
fn locked_tests(tokens: &[Token]) -> Vec<Test> {
    let mut tests = Vec::new();
    let mut words = tokens
        .iter()
        .take_while(|t| t.kind != Kind::Eof)
        .filter(|t| t.kind != Kind::Comment)
        .peekable();
    let mut previous = None;
    while let Some(token) = words.next() {
        if token.kind == Kind::Locked && previous != Some(Kind::Colon) {
            words.next_if(|t| t.kind == Kind::LeftParen);
            if let Some(name) = words.peek() {
                tests.push(Test {
                    keyword: token.start,
                    name: name.start,
                });
            }
        }
        previous = Some(token.kind);
    }
    tests
}

/// Whether only the reads of this file decide what `LOCKED` answers for the
/// buffer of `test`.
fn judged(scopes: &FileScopes, tokens: &[Token], test: &Reference) -> bool {
    // `BUFFER b` hands the buffer to a call, and `BUFFER b:HANDLE` to anything.
    let after_buffer = |r: &Reference| {
        let at = tokens.partition_point(|t| t.start < r.at.start);
        let previous = tokens[..at].iter().rev().find(|t| t.kind != Kind::Comment);
        previous.is_some_and(|t| t.kind == Kind::Buffer)
    };
    let buffer = scopes.buffer(test.buffer);
    matches!(buffer.kind, BufferKind::Default | BufferKind::Defined)
        && matches!(buffer.table, Table::Database { .. })
        && !buffer.unread
        && !scopes
            .references()
            .iter()
            .any(|r| r.buffer == test.buffer && (r.opaque || after_buffer(r)))
}

/// The dataflow problem: which search of one buffer may have run last.
struct Finds {
    /// The bits each node that searches the buffer leaves.
    nodes: FxHashMap<NodeIx, u64>,
    /// The waiting finds, in the order of their bits.
    spans: Vec<Span>,
    name: String,
}

impl Finds {
    /// `None` when the routine has no waiting find of the buffer, has too many,
    /// or another routine searches it with `NO-WAIT`.
    fn of(
        scopes: &FileScopes,
        ctx: &AnalysisContext,
        flow: &FileFlow,
        test: &Reference,
    ) -> Option<Finds> {
        let mut finds = Finds {
            nodes: FxHashMap::default(),
            spans: Vec::new(),
            name: buffer_label(scopes.buffer(test.buffer)).into_owned(),
        };
        for read in scopes.reads() {
            if read.buffer != Some(test.buffer) {
                continue;
            }
            let cfg = flow.unit(read.unit);
            let nodes = cfg.nodes_of(read.stmt);
            if read.unit != test.unit {
                if nodes.iter().any(|&n| no_wait(ctx.source, cfg.node(n).span)) {
                    return None;
                }
                continue;
            }
            for &node in nodes {
                let span = cfg.node(node).span;
                let bits = if waits(read) && !no_wait(ctx.source, span) {
                    if finds.spans.len() == MAX_FINDS {
                        return None;
                    }
                    finds.spans.push(span);
                    1 << finds.spans.len()
                } else {
                    OTHER
                };
                *finds.nodes.entry(node).or_default() |= bits;
            }
        }
        (!finds.spans.is_empty()).then_some(finds)
    }
}

/// Whether the read is a `FIND` that takes a lock.
fn waits(read: &RecordRead) -> bool {
    read.kind == ReadKind::Find
        && matches!(
            read.lock,
            Lock::Default | Lock::Explicit(LockMode::ShareLock | LockMode::ExclusiveLock)
        )
}

impl Analysis for Finds {
    type Fact = u64;

    fn direction(&self) -> Direction {
        Direction::Forward
    }

    fn initial(&self, _cfg: &Cfg) -> u64 {
        0
    }

    fn boundary(&self, _cfg: &Cfg) -> u64 {
        OTHER
    }

    fn join(&self, acc: &mut u64, other: &u64) {
        *acc |= *other;
    }

    fn transfer(&self, _cfg: &Cfg, node: NodeIx, fact: &mut u64) {
        if let Some(&bits) = self.nodes.get(&node) {
            *fact = bits;
        }
    }

    /// A search that raised (a lock wait that ended) leaves no known answer.
    fn transfer_edge(&self, cfg: &Cfg, node: NodeIx, edge: &Edge, fact: &mut u64) {
        if matches!(edge.kind, EdgeKind::Raise(_)) && self.nodes.contains_key(&node) {
            *fact = OTHER;
        } else {
            self.transfer(cfg, node, fact);
        }
    }
}
