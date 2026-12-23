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

use super::PF009;
use super::pitfall_support::tokens_in;
use super::syntactic::{Visitor, file_span, source_of, walk_block};

/// Kebab-case rule name.
pub const NAME: &str = "import-dynamic-extent";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
/// One-line description for listings.
pub const DESCRIPTION: &str = "IMPORT of a whole array declared with EXTENT and no number, which gives every element the first value";

/// Entry point.
pub fn run(program: StmtList, sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    let mut walker = Walker {
        ctx,
        dynamic: Vec::new(),
        imported: Vec::new(),
    };
    walk_block(&mut walker, ctx.pools, program);
    // A name can be used in a routine that comes before its declaration, so the
    // imports are judged after the walk.
    let mut diags = Vec::new();
    for (id, span) in walker.imported {
        let Some(Resolution::Resolved(symbol)) = sem.references.get(id) else {
            continue;
        };
        if !walker
            .dynamic
            .contains(&sem.symbols.get(*symbol).declaration)
        {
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

struct Walker<'a> {
    ctx: &'a AnalysisContext<'a>,
    /// The declarations of a variable, a parameter or a property with `EXTENT`
    /// and no number.
    dynamic: Vec<NodeId>,
    /// The names that an `IMPORT` reads into as a whole, with their spans.
    imported: Vec<(NodeId, Span)>,
}

impl Visitor for Walker<'_> {
    fn statement(&mut self, stmt: &Statement) -> bool {
        let ctx = self.ctx;
        let pools = ctx.pools;
        match &stmt.kind {
            StatementKind::DefineParameter {
                param_type:
                    ParameterType::Variable {
                        extent: Some(ParameterExtent::Indeterminate),
                        ..
                    },
                ..
            } => self.dynamic.push(stmt.id),
            // The parser gives a variable or a property with a bare `EXTENT` the
            // extent of a scalar, so the declaration is read from its tokens.
            StatementKind::VariableDeclaration { .. } | StatementKind::Property(_)
                if declares_bare_extent(ctx, stmt.span) =>
            {
                self.dynamic.push(stmt.id);
            }
            StatementKind::Import { targets, .. }
                if !source_of(ctx.source, stmt.span).is_some_and(holds_unformatted) =>
            {
                for &target in pools.exprs(*targets) {
                    let target = pools.expr(target);
                    if matches!(target.kind, ExpressionKind::Identifier(_)) {
                        self.imported.push((target.id, target.span));
                    }
                }
            }
            _ => {}
        }
        true
    }
}

/// Whether the declaration at `span` has `EXTENT` with no number after it. The
/// span of a property ends before its `EXTENT`, so the tokens are read up to
/// the accessor (`GET`, `SET`) or the period that ends the statement.
fn declares_bare_extent(ctx: &AnalysisContext, span: Span) -> bool {
    const WINDOW: u32 = 400;
    let Some(text) = source_of(ctx.source, span) else {
        return false;
    };
    if !text
        .as_bytes()
        .windows(6)
        .any(|w| w.eq_ignore_ascii_case(b"extent"))
    {
        // A property: its `EXTENT` can follow the span.
        let tail = ctx.source.get(span.end as usize..).unwrap_or("");
        let tail = &tail.as_bytes()[..tail.len().min(WINDOW as usize)];
        if !tail.windows(6).any(|w| w.eq_ignore_ascii_case(b"extent")) {
            return false;
        }
    }
    let mut end = (span.end.saturating_add(WINDOW) as usize).min(ctx.source.len());
    while !ctx.source.is_char_boundary(end) {
        end -= 1;
    }
    let tokens = tokens_in(
        ctx,
        Span {
            start: span.start,
            end: end as u32,
        },
    );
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

/// Whether `text` holds the word `UNFORMATTED`, in any letter case.
fn holds_unformatted(text: &str) -> bool {
    text.as_bytes()
        .windows(11)
        .any(|w| w.eq_ignore_ascii_case(b"unformatted"))
}
