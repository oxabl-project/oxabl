//! `assign-when-order` lint (PF001), group `strict.pitfalls`.
//!
//! Fires on a `WHEN` of an `ASSIGN` that reads a variable or field which an
//! earlier pair of the same statement assigns.
//!
//! # Why
//!
//! `ASSIGN` evaluates every `WHEN` condition before it makes the first
//! assignment. The condition sees the old value, while a value expression of a
//! later pair sees the new one. On OpenEdge 12.8.9 the statement
//! `ASSIGN i = 5 j = 7 WHEN i = 5.` leaves `j` at 0 when `i` was 0, and
//! `ASSIGN i = 9 k = i + 1.` gives `k` the value 10.
//!
//! ```abl
//! DEFINE VARIABLE i AS INTEGER NO-UNDO.
//! DEFINE VARIABLE j AS INTEGER NO-UNDO.
//! ASSIGN i = 5
//!        j = 7 WHEN i = 5.
//! ```
//!
//! Fixed: the dependent assignment is a statement of its own, which runs after
//! the first one.
//!
//! ```abl
//! DEFINE VARIABLE i AS INTEGER NO-UNDO.
//! DEFINE VARIABLE j AS INTEGER NO-UNDO.
//! i = 5.
//! IF i = 5 THEN j = 7.
//! ```
//!
//! # What is and is not reported
//!
//! The finding is on the read in the `WHEN` condition, with a label on the
//! earlier pair that assigns the same thing. A read matches a target when both
//! are written the same way, whatever the letter case:
//!
//! - a variable (`i`);
//! - a field with its buffer (`tt.a`);
//! - an element of an array with a constant subscript (`x[1]`);
//! - a property or attribute of a named object (`o:Prop`, `fi:SCREEN-VALUE`);
//! - the colon form of a handle or an object (`h:SCREEN-VALUE` for a HANDLE
//!   variable `h` that the statement assigns) as a read of that variable.
//!
//! `i:SCREEN-VALUE` of an INTEGER `i` reads a widget, not the value that the
//! statement sets, so it is no read of `i`. A target whose type the model does
//! not know is not judged for it. A comment in the condition is not a word of it.
//!
//! Not reported: a read of another subscript, of a whole array, of a name that
//! is the member of something else (`o:i`), of a call (`i(1)`), or of a field
//! that the `WHEN` writes without its buffer; a name that stands for a record
//! (`AVAILABLE t`, `ROWID(t)`, `CAN-FIND(FIRST t)`, `t.f`), as a variable can
//! have the name of a table; the `WHEN` of the same pair as
//! the assignment, which reads the value from before the statement as the
//! author means it; a statement that text of the preprocessor may change.

use oxabl_ast::{Expression, ExpressionKind, Literal, Span, Statement, StatementKind, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lexer::{Kind, Token};
use oxabl_semantic::{AnalysisContext, Semantic};

use crate::RunShared;

use super::PF001;
use super::pitfall_support::{may_differ, tokens_in};
use super::syntactic::{file_span, source_of};

/// Kebab-case rule name.
pub const NAME: &str = "assign-when-order";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str =
    "A WHEN of an ASSIGN that reads a value which an earlier pair of the same ASSIGN sets";

/// Entry point.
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
    let mut walker = Walker {
        ctx,
        sem,
        diags: Vec::new(),
    };
    for stmt in shared.statement_lists(program, ctx).assigns(ctx.pools) {
        walker.statement(stmt);
    }
    walker.diags
}

struct Walker<'a> {
    ctx: &'a AnalysisContext<'a>,
    sem: &'a Semantic,
    diags: Vec<Diagnostic>,
}

impl Walker<'_> {
    fn statement(&mut self, stmt: &Statement) {
        if let StatementKind::Assign { assignments } = &stmt.kind {
            self.assign(stmt.span, *assignments);
        }
    }
}

impl Walker<'_> {
    fn assign(&mut self, span: Span, assignments: oxabl_ast::AssignList) {
        let ctx = self.ctx;
        let pairs = ctx.pools.assigns(assignments);
        let Some(text) = source_of(ctx.source, span) else {
            return;
        };
        if pairs.len() < 2 || !holds_when(text) {
            return;
        }
        let tokens = tokens_in(ctx, span);
        if !tokens.iter().any(|t| t.kind == Kind::When) || may_differ(ctx, span) {
            return;
        }
        let spans: Vec<(Span, Span)> = pairs
            .iter()
            .map(|p| (ctx.pools.expr(p.target).span, ctx.pools.expr(p.value).span))
            .collect();
        for (at, when) in tokens
            .iter()
            .enumerate()
            .filter(|(_, t)| t.kind == Kind::When)
        {
            // The pair that the `WHEN` follows, and the text of its condition.
            let Some(owner) = spans.iter().rposition(|(_, value)| value.end <= when.start) else {
                continue;
            };
            let limit = spans
                .get(owner + 1)
                .map_or(span.end, |(target, _)| target.start);
            let condition: Vec<&Token> = tokens[at + 1..]
                .iter()
                .take_while(|t| {
                    // The period of a field name does not end the statement.
                    t.end <= limit
                        && t.kind != Kind::NoError
                        && !(t.kind == Kind::Period && t.end >= span.end)
                })
                .collect();
            for earlier in 0..owner {
                let target = pairs[earlier].target;
                let Some(key) = self.key_of(ctx.pools.expr(target)) else {
                    continue;
                };
                let handle = self.is_handle_or_object(target);
                if let Some(read) = self.find_read(&condition, &key, handle) {
                    self.diags.push(self.finding(read, spans[earlier].0, &key));
                }
            }
        }
    }

    /// The tokens that name what a pair assigns, when the rule can tell it
    /// from a read: a variable, a field with its buffer, an array element with
    /// a constant subscript, or a member of a name.
    fn key_of(&self, target: &Expression) -> Option<Vec<Token>> {
        let pools = self.ctx.pools;
        let simple =
            |e: oxabl_ast::ExprId| matches!(pools.expr(e).kind, ExpressionKind::Identifier(_));
        let named = match &target.kind {
            ExpressionKind::Identifier(_) | ExpressionKind::FieldAccess { .. } => true,
            ExpressionKind::MemberAccess { object, .. } => simple(*object),
            ExpressionKind::ArrayAccess { array, index } => {
                simple(*array)
                    && matches!(
                        pools.expr(*index).kind,
                        ExpressionKind::Literal(Literal::Integer(_))
                    )
            }
            _ => false,
        };
        named.then(|| tokens_in(self.ctx, target.span))
    }

    /// Whether the target of a pair is a handle or an object: `t:ATTRIBUTE` is
    /// then a read of `t`. For any other type it is not (`i:SCREEN-VALUE` of an
    /// integer reads a widget), and a type that is not known is not judged.
    fn is_handle_or_object(&self, target: oxabl_ast::ExprId) -> bool {
        use oxabl_semantic::{PrimitiveTy, ResolvedType};
        let id = self.ctx.pools.expr(target).id;
        matches!(
            self.sem.types.get(id),
            Some(
                ResolvedType::Class(_)
                    | ResolvedType::Primitive(PrimitiveTy::Handle | PrimitiveTy::ComHandle)
            )
        )
    }

    /// The tokens of the first read of `key` in `condition`. `handle` tells
    /// whether what the key names is a handle or an object.
    fn find_read(&self, condition: &[&Token], key: &[Token], handle: bool) -> Option<Span> {
        let source = self.ctx.source;
        let spelled = |t: &Token| t.slice(source).to_ascii_lowercase();
        let wanted: Vec<String> = key.iter().map(spelled).collect();
        if wanted.is_empty() {
            return None;
        }
        (0..condition.len().saturating_sub(wanted.len() - 1)).find_map(|from| {
            let run = &condition[from..from + wanted.len()];
            let same = run.iter().zip(&wanted).all(|(t, w)| spelled(t) == *w);
            let joined_to_before = from > 0
                && matches!(
                    condition[from - 1].kind,
                    Kind::Period | Kind::Colon | Kind::DoubleColon
                )
                && condition[from - 1].end == run[0].start;
            let after = condition.get(from + wanted.len());
            // `i(1)` calls and `i[1]` indexes a different thing than `i`, but
            // `x[1]` is a whole key, whose `[` is already matched.
            let continued = after.is_some_and(|t| {
                // `t.f` is a field of the buffer `t`.
                let attribute = t.kind == Kind::Colon && !handle;
                (attribute
                    || matches!(
                        t.kind,
                        Kind::LeftParen | Kind::LeftBracket | Kind::Period | Kind::DoubleColon
                    ))
                    && t.start == run[wanted.len() - 1].end
            });
            let value =
                same && !joined_to_before && !continued && !names_a_record(&condition[..from]);
            value.then(|| Span {
                start: run[0].start,
                end: run[wanted.len() - 1].end,
            })
        })
    }

    fn finding(&self, read: Span, assigned: Span, key: &[Token]) -> Diagnostic {
        let ctx = self.ctx;
        let name = key_text(ctx.source, key);
        Diagnostic::warning(
            PF001,
            format!("this WHEN reads the old value of `{name}`: ASSIGN evaluates every WHEN before it assigns"),
            file_span(ctx, read),
        )
        .with_label(file_span(ctx, assigned), "assigned here".to_string())
        .with_help("Write the dependent assignment as a separate statement after this one.".to_string())
    }
}

/// Whether the name after `before` stands for a record, not for a value:
/// `AVAILABLE t`, `ROWID(t)`, `CAN-FIND(FIRST t)`, `BUFFER t`. `FIRST-OF(t.f)`
/// asks for the break of a group.
fn names_a_record(before: &[&Token]) -> bool {
    let word = match before {
        [.., word, paren] if paren.kind == Kind::LeftParen => word,
        [.., word] => word,
        [] => return false,
    };
    matches!(
        word.kind,
        Kind::Available
            | Kind::Ambiguous
            | Kind::Locked
            | Kind::New
            | Kind::Rowid
            | Kind::Recid
            | Kind::Buffer
            | Kind::TempTable
            | Kind::CanFind
            | Kind::First
            | Kind::Last
            | Kind::Next
            | Kind::Prev
            | Kind::FirstOf
            | Kind::LastOf
    )
}

/// The text of a key: its tokens as written, with no space between them.
fn key_text(source: &str, key: &[Token]) -> String {
    match (key.first(), key.last()) {
        (Some(first), Some(last)) => source[first.start as usize..last.end as usize].to_string(),
        _ => String::new(),
    }
}

/// Whether `text` holds the word `when`, in any letter case.
fn holds_when(text: &str) -> bool {
    text.as_bytes()
        .windows(4)
        .any(|w| w.eq_ignore_ascii_case(b"when"))
}
