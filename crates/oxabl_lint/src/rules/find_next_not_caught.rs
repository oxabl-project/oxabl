//! `find-next-not-caught` lint (PF008), group `strict.pitfalls`.
//!
//! Fires on `FIND NEXT` or `FIND PREV` with no `NO-ERROR`, in a routine with a
//! `CATCH`, when no loop of the routine handles the end of the records.
//!
//! # Why
//!
//! `FIND NEXT` past the last record raises ENDKEY, not ERROR, so a `CATCH`
//! never sees it. On OpenEdge 12.8.9 the routine ends with no sign: neither the
//! `CATCH` nor any statement after the block runs, and the caller goes on.
//! `FIND FIRST` and a `FIND` by key raise ERROR in the same place, and the
//! `CATCH` runs. `ON ENDKEY UNDO, THROW` is refused (error 14131).
//!
//! ```abl
//! DEFINE TEMP-TABLE ttItem NO-UNDO FIELD k AS INTEGER.
//! PROCEDURE nextItem:
//!     DO ON ERROR UNDO, THROW:
//!         FIND NEXT ttItem.
//!         CATCH eErr AS Progress.Lang.Error:
//!             MESSAGE eErr:GetMessage(1).
//!         END CATCH.
//!     END.
//!     MESSAGE "after the block".
//! END PROCEDURE.
//! ```
//!
//! Fixed: `NO-ERROR`, and a test of the record.
//!
//! ```abl
//! DEFINE TEMP-TABLE ttItem NO-UNDO FIELD k AS INTEGER.
//! PROCEDURE nextItem:
//!     DO ON ERROR UNDO, THROW:
//!         FIND NEXT ttItem NO-ERROR.
//!         IF NOT AVAILABLE ttItem THEN MESSAGE "no more records".
//!         CATCH eErr AS Progress.Lang.Error:
//!             MESSAGE eErr:GetMessage(1).
//!         END CATCH.
//!     END.
//!     MESSAGE "after the block".
//! END PROCEDURE.
//! ```
//!
//! # What is and is not reported
//!
//! The finding is on the statement, with a label on the nearest `CATCH` of the
//! routine. It holds when the block that ENDKEY goes to is a plain `DO`, a
//! `DO TRANSACTION`, a counted or `WHILE` `DO`, or the routine or the main
//! block itself: OpenEdge ended the routine silently for each.
//!
//! Not reported: a `FIND` with `NO-ERROR`, `FIND FIRST`, `FIND LAST`,
//! `FIND CURRENT` and a `FIND` by key; a `FIND` inside a `REPEAT` or a
//! `FOR EACH` of the routine, where the end of the records ends the loop, the
//! usual idiom; a `FIND` that an `ON ENDKEY` phrase of a block around it
//! covers; a routine with no `CATCH`; a `FIND` in a `CATCH` or `FINALLY`; a
//! `FIND` in the body of an `ON` trigger, which runs later as a block of its own
//! and which the `CATCH` of the routine around it does not see. A `FIND NEXT`
//! in a trigger with a `DO` block and a `CATCH` of its own is judged by them.

use oxabl_ast::{FindType, OnAction, OnKind, Span, Statement, StatementKind, StmtId, StmtList};
use oxabl_common::{Diagnostic, Severity};
use oxabl_lexer::Kind;
use oxabl_semantic::{AnalysisContext, Semantic};

use super::PF008;
use super::pitfall_support::{holds_word, may_differ, tokens_to, without_period};
use super::syntactic::{Visitor, file_span, walk_block, walk_statement};

/// Kebab-case rule name.
pub const NAME: &str = "find-next-not-caught";
/// Rule group, enabled together with its siblings.
pub const GROUP: &str = "strict.pitfalls";
/// Severity when the config does not set one.
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
/// One-line description for listings.
pub const DESCRIPTION: &str = "FIND NEXT or FIND PREV with no NO-ERROR in a routine with a CATCH, which raises ENDKEY that no CATCH sees";

/// Entry point.
///
/// A file that lacks a `CATCH`, a `FIND` or a `NEXT` or `PREV` costs three scans
/// of the text. Otherwise one walk, in which a block costs a push of two words;
/// its header and its `CATCH` are read only for a `FIND` that could be reported.
pub fn run(program: StmtList, _sem: &Semantic, ctx: &AnalysisContext) -> Vec<Diagnostic> {
    if ctx.parse_recovered
        || !holds_word(ctx.source, "catch")
        || !holds_word(ctx.source, "find")
        || !(holds_word(ctx.source, "next") || holds_word(ctx.source, "prev"))
    {
        return Vec::new();
    }
    let mut walker = Walker {
        ctx,
        main: program,
        in_routine: false,
        frames: Vec::new(),
        diags: Vec::new(),
    };
    walk_block(&mut walker, ctx.pools, program);
    walker.diags
}

/// A block that an ENDKEY can reach, from the inside out.
struct Frame {
    /// `REPEAT` and `FOR EACH`: the end of the records ends the loop.
    loop_block: bool,
    /// The statement of the block; `None` for a routine, whose header is no
    /// phrase.
    header: Option<Span>,
    body: StmtList,
}

struct Walker<'a> {
    ctx: &'a AnalysisContext<'a>,
    /// The statements of the main block.
    main: StmtList,
    /// The walk is inside a routine, which no block outside it reaches.
    in_routine: bool,
    /// The blocks around the statement, up to the routine or the main block.
    frames: Vec<Frame>,
    diags: Vec<Diagnostic>,
}

impl Visitor for Walker<'_> {
    const EXPRESSIONS: bool = false;

    fn statement(&mut self, stmt: &Statement) -> bool {
        match &stmt.kind {
            StatementKind::Do { body, .. } => self.within(Frame {
                loop_block: false,
                header: Some(stmt.span),
                body: *body,
            }),
            StatementKind::Repeat { body, .. } | StatementKind::ForEach { body, .. } => self
                .within(Frame {
                    loop_block: true,
                    header: Some(stmt.span),
                    body: *body,
                }),
            StatementKind::Procedure { body, .. }
            | StatementKind::Function { body, .. }
            | StatementKind::Method { body, .. }
            | StatementKind::Constructor { body, .. }
            | StatementKind::Destructor { body } => self.routine(Frame {
                loop_block: false,
                header: None,
                body: *body,
            }),
            // A trigger runs later, as a block of its own: the `CATCH` of the
            // routine around it has nothing to do with it.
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
            } => self.trigger(*body),
            // An ENDKEY in a handler is not the case of the rule.
            StatementKind::Catch { .. } | StatementKind::Finally { .. } => false,
            StatementKind::Find {
                find_type: FindType::Next | FindType::Prev,
                no_error: false,
                ..
            } => {
                self.find(stmt);
                true
            }
            _ => true,
        }
    }
}

impl Walker<'_> {
    /// Walk the body of `frame` inside a block.
    fn within(&mut self, frame: Frame) -> bool {
        let body = frame.body;
        self.frames.push(frame);
        walk_block(self, self.ctx.pools, body);
        self.frames.pop();
        false
    }

    /// Walk the body of a routine, which no block around it reaches.
    fn routine(&mut self, frame: Frame) -> bool {
        let body = frame.body;
        let outer = std::mem::replace(&mut self.frames, vec![frame]);
        let outer_routine = std::mem::replace(&mut self.in_routine, true);
        walk_block(self, self.ctx.pools, body);
        self.frames = outer;
        self.in_routine = outer_routine;
        false
    }

    /// Walk the body of a trigger, which no block and no routine around it
    /// reaches. Its own blocks and their `CATCH`es count.
    fn trigger(&mut self, body: StmtId) -> bool {
        let pools = self.ctx.pools;
        let outer = std::mem::take(&mut self.frames);
        let outer_routine = std::mem::replace(&mut self.in_routine, true);
        walk_statement(self, pools, pools.stmt(body));
        self.frames = outer;
        self.in_routine = outer_routine;
        false
    }

    /// The `CATCH` statement among the statements of `body`.
    fn catch_of(&self, body: StmtList) -> Option<Span> {
        self.ctx
            .pools
            .stmt_iter(body)
            .find(|s| matches!(s.kind, StatementKind::Catch { .. }))
            .map(|s| s.span)
    }

    fn find(&mut self, stmt: &Statement) {
        let ctx = self.ctx;
        let mut catch = None;
        for frame in self.frames.iter().rev() {
            if frame.loop_block
                || frame
                    .header
                    .is_some_and(|header| has_endkey_phrase(ctx, header))
            {
                return;
            }
            catch = catch.or_else(|| self.catch_of(frame.body));
        }
        if !self.in_routine {
            catch = catch.or_else(|| self.catch_of(self.main));
        }
        let Some(catch) = catch else {
            return;
        };
        if may_differ(ctx, stmt.span) {
            return;
        }
        let shown = without_period(ctx, stmt.span);
        let keyword = Span {
            start: catch.start,
            end: catch.start + 5,
        };
        self.diags.push(
            Diagnostic::warning(
                PF008,
                "at the end of the records this FIND raises ENDKEY, which no CATCH sees: the routine ends silently"
                    .to_string(),
                file_span(ctx, shown),
            )
            .with_label(
                file_span(ctx, keyword),
                "this CATCH takes errors, not ENDKEY".to_string(),
            )
            .with_help(
                "Write NO-ERROR and test AVAILABLE. OpenEdge refuses `ON ENDKEY UNDO, THROW` \
                 (error 14131)."
                    .to_string(),
            ),
        );
    }
}

/// Whether the header of the block at `span` has an `ON ENDKEY` phrase, or cannot
/// be read: the header ends at the first colon that a space or the end follows.
fn has_endkey_phrase(ctx: &AnalysisContext, span: Span) -> bool {
    let tokens = tokens_to(
        ctx,
        span.start,
        span.end.min(span.start.saturating_add(400)),
    );
    let mut depth = 0u32;
    for (at, token) in tokens.iter().enumerate() {
        match token.kind {
            Kind::LeftParen => depth += 1,
            Kind::RightParen => depth = depth.saturating_sub(1),
            Kind::Colon if depth == 0 => {
                let spaced = tokens.get(at + 1).is_none_or(|next| next.start > token.end);
                if spaced {
                    return false;
                }
            }
            Kind::On => {
                if let Some(next) = tokens.get(at + 1) {
                    let word = next.slice(ctx.source);
                    if next.kind == Kind::Endkey
                        || word.eq_ignore_ascii_case("endkey")
                        || word.eq_ignore_ascii_case("end-key")
                    {
                        return true;
                    }
                }
            }
            _ => {}
        }
    }
    // No colon in the text read: the header is not known.
    true
}
