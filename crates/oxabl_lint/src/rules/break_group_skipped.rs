//! `break-group-skipped` lint (DB007), group `strict.access`.
//!
//! Fires on a `FIRST-OF` or `LAST-OF` test in a `FOR ... BREAK BY` loop that a
//! condition on the row can skip.
//!
//! # Why
//!
//! `FIRST-OF` is true on one row of a break group and `LAST-OF` on another. A
//! `NEXT`, or an `IF` around the test, that depends on the row can pass over
//! exactly that row, and then the work of the group never runs.
//!
//! ```abl
//! FOR EACH Line NO-LOCK BREAK BY Line.ItemNum:
//!     IF Line.Qty = 0 THEN NEXT.
//!     IF FIRST-OF(Line.ItemNum) THEN iItems = iItems + 1.
//! END.
//! ```
//!
//! Fixed: filter the rows in the query, so that the groups are made of the rows
//! that are left.
//!
//! ```abl
//! FOR EACH Line NO-LOCK WHERE Line.Qty <> 0 BREAK BY Line.ItemNum:
//!     IF FIRST-OF(Line.ItemNum) THEN iItems = iItems + 1.
//! END.
//! ```
//!
//! # What is and is not reported
//!
//! The condition is an `IF` or a `CASE` that reads a field of the loop's row,
//! the buffer of the last `EACH` phrase, and one way out of it reaches the end
//! of the iteration without the test while another reaches the test.
//!
//! Not reported:
//!
//! - a condition on a break field, up to the tested one: it holds for the whole
//!   group;
//! - a condition that itself calls `FIRST-OF`, `LAST-OF`, `FIRST` or `LAST`;
//! - a condition on a variable, on another record, or on anything else that is
//!   not a field of the row;
//! - a path that evaluates the same test on the way, such as a skip branch that
//!   handles `LAST-OF` before its `NEXT`;
//! - `LEAVE`, `RETURN` and a raised error, which end the loop and not only the
//!   row;
//! - a file the scope analysis cannot judge: a recovered parse, an unexpanded
//!   include, or a file past its work budget.
//!
//! # Include files
//!
//! A finding in an include is reported in the include when the include alone
//! shows it, else at the `{...}` site in the including file.

use oxabl_ast::{Span, StmtList};
use oxabl_common::{Diagnostic, Label, Severity};
use oxabl_flow::{BlockId, Cfg, EdgeKind, NodeIx, NodeKind, UnitId};
use oxabl_lexer::{Kind, Token};
use oxabl_scope::{BufferId, FileScopes, ReadKind, Reference};
use oxabl_semantic::AnalysisContext;

use super::DB007;
use super::handle_support::{quote, warning};
use super::lock_support::not_judged;
use super::syntactic::file_span;

/// Kebab-case rule name.
pub const NAME: &str = "break-group-skipped";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.access";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A FIRST-OF or LAST-OF test that a condition on the row can skip, losing its break group";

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
    let calls = break_calls(ctx.source, shared.tokens(ctx));
    if calls.is_empty() {
        return Vec::new();
    }
    let scopes = shared.scopes(program, ctx);
    if not_judged(scopes, ctx) {
        return Vec::new();
    }
    let flow = shared.flow(program, ctx);
    let refs = scopes.references();
    let file = File {
        ctx,
        scopes,
        tokens: shared.tokens(ctx),
    };

    let mut tests: Vec<Test> = Vec::new();
    for call in calls {
        let at = refs.partition_point(|r| r.at.start < call.argument);
        let Some(reference) = refs.get(at).filter(|r| r.at.start == call.argument) else {
            continue;
        };
        let cfg = flow.unit(reference.unit);
        if let Some(test) = Test::of(&file, cfg, reference, call) {
            tests.push(test);
        }
    }

    let mut diags = Vec::new();
    for test in &tests {
        let cfg = flow.unit(test.unit);
        let same: Vec<NodeIx> = tests
            .iter()
            .filter(|t| t.same_group(test))
            .map(|t| t.node)
            .collect();
        let Some(skip) = Skip::find(&file, cfg, test, &same) else {
            continue;
        };
        diags.push(finding(ctx, cfg, test, &skip));
    }
    diags
}

fn finding(ctx: &AnalysisContext, cfg: &Cfg, test: &Test, skip: &Skip) -> Diagnostic {
    let call = quote(ctx.source, test.call);
    let row = if test.kind == Kind::FirstOf {
        "first"
    } else {
        "last"
    };
    let line = |at: u32| {
        1 + ctx.source.as_bytes()[..at as usize]
            .iter()
            .filter(|&&b| b == b'\n')
            .count()
    };
    let (cause, span, label) = match skip.next {
        Some(next) => {
            let span = cfg.node(next).span;
            (
                format!("the `NEXT` at line {}", line(span.start)),
                span,
                "this `NEXT` skips the row",
            )
        }
        None => {
            let span = cfg.node(skip.branch).span;
            (
                format!("the condition at line {}", line(span.start)),
                span,
                "this condition can pass over the test",
            )
        }
    };
    let mut d = warning(
        ctx,
        DB007,
        format!(
            "{cause} can skip the {row} row of a group, so this group is then never seen as \
             `{call}`"
        ),
        format!(
            "Filter the rows in the `WHERE` of the loop, or test `{call}` before the row can be \
             skipped."
        ),
        test.call,
    );
    d.labels.push(Label {
        span: file_span(ctx, span),
        message: label.to_string(),
    });
    d
}

/// One `FIRST-OF(f)` or `LAST-OF(f)` in the source.
struct Call {
    kind: Kind,
    /// Where the argument starts.
    argument: u32,
    /// The whole call.
    span: Span,
    /// The field's name, without its qualifiers, lowercased.
    field: String,
}

fn break_calls(source: &str, tokens: &[Token]) -> Vec<Call> {
    let mut calls = Vec::new();
    let mut words = tokens
        .iter()
        .take_while(|t| t.kind != Kind::Eof)
        .filter(|t| t.kind != Kind::Comment);
    while let Some(token) = words.next() {
        if !matches!(token.kind, Kind::FirstOf | Kind::LastOf) {
            continue;
        }
        let mut rest = words.clone();
        if rest.next().is_none_or(|t| t.kind != Kind::LeftParen) {
            continue;
        }
        let Some(argument) = rest.next() else {
            continue;
        };
        let Some(close) = rest.find(|t| t.kind == Kind::RightParen) else {
            continue;
        };
        let text = &source[argument.start as usize..close.start as usize];
        calls.push(Call {
            kind: token.kind,
            argument: argument.start,
            span: Span {
                start: token.start,
                end: close.end,
            },
            field: last_name(text.trim()),
        });
    }
    calls
}

fn last_name(text: &str) -> String {
    text.rsplit('.').next().unwrap_or(text).to_ascii_lowercase()
}

struct File<'a> {
    ctx: &'a AnalysisContext<'a>,
    scopes: &'a FileScopes,
    tokens: &'a [Token],
}

/// A break test inside the loop whose groups it asks about.
struct Test {
    kind: Kind,
    field: String,
    call: Span,
    unit: UnitId,
    node: NodeIx,
    loop_block: BlockId,
    /// The buffer whose record changes from row to row.
    row: BufferId,
    /// The names in the `BY` items up to the tested one, lowercased.
    group: Vec<String>,
}

impl Test {
    /// `None` when no enclosing `FOR` breaks by the tested field.
    fn of(file: &File<'_>, cfg: &Cfg, reference: &Reference, call: Call) -> Option<Test> {
        let node = *cfg
            .nodes_of(reference.stmt?)
            .iter()
            .find(|&&n| matches!(cfg.node(n).kind, NodeKind::Stmt | NodeKind::Head))?;
        let mut block = Some(cfg.node(node).block);
        while let Some(id) = block {
            let stmt = cfg.block(id).stmt;
            let head = cfg
                .nodes_of(stmt)
                .iter()
                .copied()
                .find(|&n| cfg.node(n).kind == NodeKind::Head);
            if let Some(head) = head
                && let Some(group) = break_group(
                    file.ctx.source,
                    file.tokens,
                    cfg.node(head).span,
                    &call.field,
                )
            {
                // The row is that of the last `EACH` phrase: a `FIRST` or `LAST`
                // join follows from the rows before it.
                let row = file
                    .scopes
                    .reads()
                    .iter()
                    .filter(|r| r.stmt == stmt && r.kind == ReadKind::For)
                    .filter(|r| follows(file.tokens, r.at.start, Kind::Each))
                    .filter_map(|r| r.buffer)
                    .next_back()
                    .filter(|&b| !file.scopes.buffer(b).unread)?;
                return Some(Test {
                    kind: call.kind,
                    field: call.field,
                    call: call.span,
                    unit: reference.unit,
                    node,
                    loop_block: id,
                    row,
                    group,
                });
            }
            block = cfg.block(id).parent;
        }
        None
    }

    fn same_group(&self, other: &Test) -> bool {
        self.unit == other.unit && self.kind == other.kind && self.field == other.field
    }
}

/// Whether the token before the one at `at` is `kind`.
fn follows(tokens: &[Token], at: u32, kind: Kind) -> bool {
    let index = tokens.partition_point(|t| t.start < at);
    tokens[..index]
        .iter()
        .rev()
        .find(|t| t.kind != Kind::Comment)
        .is_some_and(|t| t.kind == kind)
}

/// The names in the `BY` items of the loop header at `header`, up to and
/// including the one that is `field`; `None` without a `BREAK BY` of it.
fn break_group(source: &str, tokens: &[Token], header: Span, field: &str) -> Option<Vec<String>> {
    let first = tokens.partition_point(|t| t.start < header.start);
    let mut words = tokens[first..]
        .iter()
        .take_while(|t| t.start < header.end && t.kind != Kind::Eof)
        .filter(|t| t.kind != Kind::Comment)
        .skip_while(|t| t.kind != Kind::KwBreak)
        .skip(1)
        .peekable();
    words.next_if(|t| t.kind == Kind::By)?;
    let mut group = Vec::new();
    let mut item: Option<Span> = None;
    loop {
        let token = words.next();
        let ends = token
            .is_none_or(|t| matches!(t.kind, Kind::By | Kind::Colon | Kind::KwWhile | Kind::On));
        if !ends {
            let t = token?;
            item = Some(Span {
                start: item.map_or(t.start, |s| s.start),
                end: t.end,
            });
            continue;
        }
        let text = &source[item?.start as usize..item?.end as usize];
        let item_words: Vec<&str> = text
            .split(|c: char| !(c.is_alphanumeric() || "-_#$%&.".contains(c)))
            .map(|w| w.trim_matches('.'))
            .filter(|w| !w.is_empty() && !w.eq_ignore_ascii_case("descending"))
            .collect();
        group.extend(item_words.iter().map(|w| last_name(w)));
        if item_words.iter().any(|w| last_name(w) == field) {
            return Some(group);
        }
        if token.is_none_or(|t| t.kind != Kind::By) {
            return None;
        }
        item = None;
    }
}

/// The condition that can skip a test.
struct Skip {
    branch: NodeIx,
    /// The `NEXT` on the way that skips it, if that is how.
    next: Option<NodeIx>,
}

impl Skip {
    /// The first condition on the row, in source order, that decides whether an
    /// iteration reaches `test`. `same` holds every site of the same test.
    fn find(file: &File<'_>, cfg: &Cfg, test: &Test, same: &[NodeIx]) -> Option<Skip> {
        let graph = Iteration { cfg, test };
        let ends: Vec<NodeIx> = cfg
            .nodes()
            .map(|(ix, _)| ix)
            .filter(|&ix| graph.is_end(ix))
            .collect();
        let skips = graph.reaching(&ends, same);
        let tests = graph.reaching(&[test.node], &[]);
        let any_test = graph.reaching(same, &[]);

        for (ix, node) in cfg.nodes() {
            if node.kind != NodeKind::Stmt || !cfg.node_in_block(ix, test.loop_block) {
                continue;
            }
            let ways: Vec<NodeIx> = cfg
                .successors(ix)
                .filter(|e| {
                    matches!(
                        e.kind,
                        EdgeKind::True | EdgeKind::False | EdgeKind::When(_) | EdgeKind::Otherwise
                    )
                })
                .map(|e| e.to)
                .collect();
            let skipping = ways.iter().copied().find(|&a| {
                ways.iter().any(|&b| {
                    tests[b.index()]
                        && skips[a.index()]
                        && (!skips[b.index()] || !any_test[a.index()])
                })
            });
            let Some(skipping) = skipping else {
                continue;
            };
            if !reads_row(file, node.span, test) {
                continue;
            }
            return Some(Skip {
                branch: ix,
                next: graph.next_from(skipping, &skips),
            });
        }
        None
    }
}

/// One iteration of the loop of a test, without the jumps a raised condition
/// takes.
struct Iteration<'a> {
    cfg: &'a Cfg,
    test: &'a Test,
}

impl Iteration<'_> {
    /// Whether `n` ends one iteration of the loop: a `NEXT` arrives here.
    fn is_end(&self, n: NodeIx) -> bool {
        let node = self.cfg.node(n);
        node.kind == NodeKind::End && node.block == self.test.loop_block
    }

    fn runs(&self, kind: EdgeKind, from: NodeIx) -> bool {
        match kind {
            EdgeKind::Raise(_) => false,
            EdgeKind::LoopBack => !self.is_end(from),
            _ => true,
        }
    }

    /// The nodes of the loop from which one of `targets` is reached without
    /// passing one of `avoid`, indexed by node.
    fn reaching(&self, targets: &[NodeIx], avoid: &[NodeIx]) -> Vec<bool> {
        let mut seen = vec![false; self.cfg.node_count()];
        let mut work: Vec<NodeIx> = Vec::new();
        for &t in targets {
            if !avoid.contains(&t) && !seen[t.index()] {
                seen[t.index()] = true;
                work.push(t);
            }
        }
        // Each node enters the list once.
        while let Some(n) = work.pop() {
            for edge in self.cfg.predecessors(n) {
                let from = edge.from;
                if seen[from.index()]
                    || avoid.contains(&from)
                    || !self.runs(edge.kind, from)
                    || !self.cfg.node_in_block(from, self.test.loop_block)
                {
                    continue;
                }
                seen[from.index()] = true;
                work.push(from);
            }
        }
        seen
    }

    /// The `NEXT` of this loop that a skipping path from `start` takes first.
    fn next_from(&self, start: NodeIx, skips: &[bool]) -> Option<NodeIx> {
        let mut seen = vec![false; self.cfg.node_count()];
        let mut work = vec![start];
        while let Some(n) = work.pop() {
            if std::mem::replace(&mut seen[n.index()], true) {
                continue;
            }
            for edge in self.cfg.successors(n) {
                if edge.kind == EdgeKind::Next && self.is_end(edge.to) {
                    return Some(n);
                }
                if self.runs(edge.kind, n) && skips[edge.to.index()] {
                    work.push(edge.to);
                }
            }
        }
        None
    }
}

/// Whether the condition at `span` reads a field of the row that is not the
/// same for the whole group, and asks no break question itself.
fn reads_row(file: &File<'_>, span: Span, test: &Test) -> bool {
    let File {
        ctx,
        scopes,
        tokens,
    } = *file;
    let first = tokens.partition_point(|t| t.start < span.start);
    let mut words = tokens[first..]
        .iter()
        .take_while(|t| t.start < span.end && t.kind != Kind::Eof)
        .filter(|t| t.kind != Kind::Comment)
        .peekable();
    while let Some(token) = words.next() {
        match token.kind {
            Kind::FirstOf | Kind::LastOf => return false,
            Kind::First | Kind::Last if words.peek().is_some_and(|t| t.kind == Kind::LeftParen) => {
                return false;
            }
            _ => {}
        }
    }
    let refs = scopes.references();
    let first = refs.partition_point(|r| r.at.start < span.start);
    refs[first..]
        .iter()
        .take_while(|r| r.at.start < span.end)
        .any(|r| {
            r.field
                && r.buffer == test.row
                && ctx
                    .source
                    .get(r.at.start as usize..r.at.end as usize)
                    .is_some_and(|text| !test.group.contains(&last_name(text)))
        })
}
