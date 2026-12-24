//! `import-dynamic-extent` lint (PF009), group `strict.pitfalls`.
//!
//! Fires on `IMPORT` of a whole variable, parameter or property that is
//! declared with `EXTENT` and no number.
//!
//! # Why
//!
//! `IMPORT` of an array with a fixed extent reads one value for each element.
//! With a dynamic extent, every element gets the first value and no message is
//! written. On OpenEdge 12.8.9 the line `A B C` read into `v` after
//! `EXTENT(v) = 3` gives `A A A`; a variable with `EXTENT 3` gets `A B C`.
//!
//! ```abl
//! DEFINE VARIABLE cValue AS CHARACTER NO-UNDO EXTENT.
//! DEFINE STREAM sIn.
//! EXTENT(cValue) = 3.
//! INPUT STREAM sIn FROM "values.txt".
//! IMPORT STREAM sIn DELIMITER " " cValue.
//! INPUT STREAM sIn CLOSE.
//! ```
//!
//! Fixed: a fixed extent.
//!
//! ```abl
//! DEFINE VARIABLE cValue AS CHARACTER NO-UNDO EXTENT 3.
//! DEFINE STREAM sIn.
//! INPUT STREAM sIn FROM "values.txt".
//! IMPORT STREAM sIn DELIMITER " " cValue.
//! INPUT STREAM sIn CLOSE.
//! ```
//!
//! # What is and is not reported
//!
//! A file with no `IMPORT` of a whole name costs one pass over its statements.
//! The declaration of a name is read only when an `IMPORT` resolves to it.
//!
//! The finding is on the name in the `IMPORT`, with or without `STREAM` and
//! `DELIMITER`, when the name stands for a variable, a parameter or a property
//! with a dynamic extent.
//!
//! Not reported: an array with a fixed extent, one element (`v[1]`), a name of
//! a scalar, an `IMPORT UNFORMATTED`, and a name whose type oxabl does not
//! know. `SET` and `UPDATE` of a whole dynamic array do not compile, and
//! `EXPORT` of an array is refused, so only `IMPORT` is a case.

use oxabl_ast::{
    ExpressionKind, NodeId, ParameterExtent, ParameterType, Span, Statement, StatementKind,
    StmtList,
};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lexer::Kind;
use oxabl_semantic::{AnalysisContext, Resolution, Semantic};
use rustc_hash::FxHashSet;

use crate::RunShared;

use super::PF009;
use super::pitfall_support::tokens_to;
use super::syntactic::{file_span, source_of};

/// Kebab-case rule name.
pub const NAME: &str = "import-dynamic-extent";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
/// One-line description for listings.
pub const DESCRIPTION: &str = "IMPORT of a whole array declared with EXTENT and no number, which gives every element the first value";

/// Entry point.
///
/// A file with no `IMPORT` of a whole name costs one pass over its statements.
/// The declarations are read only for the names that an `IMPORT` resolves to.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    check(program, sem, ctx, &RunShared::default())
}

/// [`run`] over what a registry run shares.
pub(crate) fn check(
    program: StmtList,
    sem: &Semantic,
    ctx: &AnalysisContext,
    shared: &RunShared,
) -> Vec<Diagnostic> {
    let mut imports = Imports {
        ctx,
        imported: Vec::new(),
    };
    for stmt in shared.statement_lists(program, ctx).all(ctx.pools) {
        imports.statement(stmt);
    }
    if imports.imported.is_empty() {
        return Vec::new();
    }
    // The declaration of each name that is imported as a whole.
    let mut declared: Vec<(NodeId, Span)> = Vec::new();
    for &(id, span) in &imports.imported {
        if let Some(Resolution::Resolved(symbol)) = sem.references.get(id) {
            declared.push((sem.symbols.get(*symbol).declaration, span));
        }
    }
    if declared.is_empty() {
        return Vec::new();
    }
    let mut declarations = Declarations {
        ctx,
        wanted: declared.iter().map(|d| d.0).collect(),
        dynamic: FxHashSet::default(),
    };
    for stmt in shared.statement_lists(program, ctx).all(ctx.pools) {
        declarations.statement(stmt);
    }
    let mut diags = Vec::new();
    for (declaration, span) in declared {
        if !declarations.dynamic.contains(&declaration) {
            continue;
        }
        diags.push(
            Diagnostic::error(
                PF009,
                "IMPORT of an array with no fixed extent gives every element the first value"
                    .to_string(),
                file_span(ctx, span),
            )
            .with_help(
                "Declare the variable with a fixed extent, or import the elements one by one \
                 (`IMPORT v[1] v[2]`)."
                    .to_string(),
            ),
        );
    }
    diags.sort_by_key(|d| d.span.span.start);
    diags
}

/// The names that an `IMPORT` reads into as a whole, with their spans.
struct Imports<'a> {
    ctx: &'a AnalysisContext<'a>,
    imported: Vec<(NodeId, Span)>,
}

impl Imports<'_> {
    fn statement(&mut self, stmt: &Statement) {
        let ctx = self.ctx;
        let pools = ctx.pools;
        if let StatementKind::Import { targets, .. } = &stmt.kind
            && !source_of(ctx.source, stmt.span).is_some_and(holds_unformatted)
        {
            for &target in pools.exprs(*targets) {
                let target = pools.expr(target);
                if matches!(target.kind, ExpressionKind::Identifier(_)) {
                    self.imported.push((target.id, target.span));
                }
            }
        }
    }
}

/// The declarations among `wanted` that have `EXTENT` and no number.
struct Declarations<'a> {
    ctx: &'a AnalysisContext<'a>,
    wanted: FxHashSet<NodeId>,
    dynamic: FxHashSet<NodeId>,
}

impl Declarations<'_> {
    fn statement(&mut self, stmt: &Statement) {
        if !self.wanted.contains(&stmt.id) {
            return;
        }
        let ctx = self.ctx;
        let dynamic = match &stmt.kind {
            StatementKind::DefineParameter {
                param_type:
                    ParameterType::Variable {
                        extent: Some(ParameterExtent::Indeterminate),
                        ..
                    },
                ..
            } => true,
            // The parser gives a variable or a property with a bare `EXTENT` the
            // extent of a scalar, so the declaration is read from its tokens.
            StatementKind::VariableDeclaration { .. } => {
                declares_bare_extent(ctx, stmt.span, false)
            }
            // The span of a property ends before its `EXTENT`.
            StatementKind::Property(_) => declares_bare_extent(ctx, stmt.span, true),
            _ => false,
        };
        if dynamic {
            self.dynamic.insert(stmt.id);
        }
    }
}

/// Whether the declaration at `span` has `EXTENT` with no number after it. The
/// span of a property ends before its `EXTENT`, so the tokens are read up to
/// the accessor (`GET`, `SET`) or the period that ends the statement.
fn declares_bare_extent(ctx: &AnalysisContext, span: Span, property: bool) -> bool {
    const WINDOW: u32 = 400;
    let Some(text) = source_of(ctx.source, span) else {
        return false;
    };
    let holds_extent = |text: &str| {
        text.as_bytes()
            .windows(6)
            .any(|w| w.eq_ignore_ascii_case(b"extent"))
    };
    // The `EXTENT` of a property can follow its span.
    let tail_len = if property { WINDOW } else { 0 };
    if !holds_extent(text) && !(property && holds_extent(tail_of(ctx.source, span, WINDOW))) {
        return false;
    }
    let tokens = tokens_to(ctx, span.start, span.end.saturating_add(tail_len));
    let header: Vec<_> = tokens
        .iter()
        .take_while(|t| !matches!(t.kind, Kind::Period | Kind::Get | Kind::Set))
        .collect();
    header.iter().enumerate().any(|(at, token)| {
        token.kind == Kind::Extent
            && !header.get(at + 1).is_some_and(|next| {
                matches!(
                    next.kind,
                    Kind::IntegerLiteral | Kind::Preprop | Kind::IncludeArgReference
                )
            })
    })
}

/// The up to `len` bytes of the source after `span`, cut at a character.
fn tail_of(source: &str, span: Span, len: u32) -> &str {
    let from = span.end as usize;
    let mut to = (span.end.saturating_add(len) as usize).min(source.len());
    while !source.is_char_boundary(to) {
        to -= 1;
    }
    source.get(from..to).unwrap_or("")
}

/// Whether `text` holds the word `UNFORMATTED`, in any letter case.
fn holds_unformatted(text: &str) -> bool {
    text.as_bytes()
        .windows(11)
        .any(|w| w.eq_ignore_ascii_case(b"unformatted"))
}
