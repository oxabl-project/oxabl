//! One analysed file, and the map between its text and the expanded text.

use std::collections::HashMap;
use std::ops::Range;

use oxabl_analyze::ExpandedFile;
use oxabl_ast::{ExprId, OnAction, OnKind, Span, StatementKind, StmtId, StmtList};
use oxabl_lexer::{Kind, Token};
use oxabl_parser::Program;
use oxabl_semantic::{Resolution, Semantic, SymbolId};

use super::{Stop, refused};
use crate::{LintPipeline, LintResult, RangeEdit};

/// What the analysis of one file made.
pub(super) struct Analysed<'u> {
    pub expanded: &'u ExpandedFile,
    /// The tokens of the expanded text.
    pub tokens: &'u [Token],
    pub program: &'u Program,
    pub semantic: &'u Semantic,
    pub result: &'u LintResult,
}

pub(super) struct Unit<'u> {
    pub run: &'u LintPipeline<'u>,
    pub source: &'u str,
    pub expanded: &'u ExpandedFile,
    /// The tokens of the expanded text.
    pub tokens: &'u [Token],
    /// The tokens of the source.
    pub raw: Vec<Token>,
    pub program: &'u Program,
    pub semantic: &'u Semantic,
    result: &'u LintResult,
    /// The block that holds each statement that a block holds directly, and the
    /// place of the statement in it.
    blocks: HashMap<StmtId, (StmtList, usize)>,
    /// Each statement of the tree.
    pub statements: Vec<StmtId>,
}

impl<'u> Unit<'u> {
    pub fn new(run: &'u LintPipeline<'u>, source: &'u str, analysed: Analysed<'u>) -> Self {
        let Analysed {
            expanded,
            tokens,
            program,
            semantic,
            result,
        } = analysed;
        let mut unit = Unit {
            run,
            source,
            expanded,
            tokens,
            raw: oxabl_lexer::tokenize(source),
            program,
            semantic,
            result,
            blocks: HashMap::new(),
            statements: Vec::new(),
        };
        unit.walk();
        unit
    }

    fn walk(&mut self) {
        let pools = &self.program.pools;
        let mut lists = vec![(self.program.statements, true)];
        let mut singles = Vec::new();
        loop {
            if let Some(id) = singles.pop() {
                self.statements.push(id);
                children(&pools.stmt(id).kind, &mut lists, &mut singles);
                continue;
            }
            let Some((list, block)) = lists.pop() else {
                break;
            };
            for (at, &id) in pools.stmts(list).iter().enumerate() {
                if block {
                    self.blocks.insert(id, (list, at));
                }
                singles.push(id);
            }
        }
    }

    /// The block of `stmt` and its place there. `None` for the single statement
    /// of a `THEN`, an `ELSE` or a `WHEN`, and for a member of a class.
    pub fn block(&self, stmt: StmtId) -> Option<(StmtList, usize)> {
        self.blocks.get(&stmt).copied()
    }

    pub fn span(&self, stmt: StmtId) -> Span {
        self.program.pools.stmt(stmt).span
    }

    pub fn expr_span(&self, expr: ExprId) -> Span {
        self.program.pools.expr(expr).span
    }

    /// The smallest statement that holds `span`.
    pub fn statement_at(&self, span: Span) -> Option<StmtId> {
        self.statements
            .iter()
            .copied()
            .filter(|&id| {
                let held = self.span(id);
                held.start <= span.start && span.end <= held.end && held.start < held.end
            })
            .min_by_key(|&id| self.span(id).end - self.span(id).start)
    }

    /// Each expression of the tree.
    pub fn expressions(&self) -> impl Iterator<Item = ExprId> + use<> {
        self.program.pools.exprs.ids()
    }

    /// Each expression written inside the span of `stmt`.
    pub fn expressions_of(&self, stmt: StmtId) -> impl Iterator<Item = ExprId> + '_ {
        let held = self.span(stmt);
        self.expressions().filter(move |&expr| {
            let span = self.expr_span(expr);
            held.start <= span.start && span.end <= held.end && span.start < span.end
        })
    }

    /// The symbol that the expression `expr` resolves to.
    pub fn symbol_of(&self, expr: ExprId) -> Option<SymbolId> {
        let id = self.program.pools.expr(expr).id;
        match self.semantic.references.get(id) {
            Some(Resolution::Resolved(symbol)) => Some(*symbol),
            _ => None,
        }
    }

    /// The source bytes of the expanded `span`: `None` when an include or the
    /// preprocessor wrote a part of it.
    pub fn to_source(&self, span: Span) -> Option<Range<usize>> {
        if span.start >= span.end || self.expanded.is_substituted(span) {
            return None;
        }
        let root = self.expanded.root_file();
        let (first, start) = self.expanded.resolve_offset(span.start)?;
        let (last, end) = self.expanded.resolve_offset(span.end - 1)?;
        let range = start as usize..end as usize + 1;
        let same = first == root
            && last == root
            && self.source.get(range.clone())
                == self
                    .expanded
                    .text
                    .get(span.start as usize..span.end as usize);
        same.then_some(range)
    }

    /// The expanded offset of the source byte `at`.
    pub fn to_expanded(&self, at: usize) -> Option<u32> {
        let at = u32::try_from(at).ok()?;
        self.expanded.expanded_offset(self.expanded.root_file(), at)
    }

    /// The source bytes of a statement that an edit reads or changes.
    pub fn editable(&self, stmt: StmtId) -> Result<Range<usize>, Stop> {
        let range = self.to_source(self.span(stmt)).ok_or_else(|| {
            refused("the statement holds text of an include or of the preprocessor")
        })?;
        let mut depth = 0i32;
        let before = self
            .raw
            .iter()
            .take_while(|t| (t.start as usize) < range.start);
        for token in before {
            match token.kind {
                Kind::PreprocIf => depth += 1,
                Kind::PreprocEndif => depth -= 1,
                _ => {}
            }
        }
        if depth > 0 {
            return Err(refused("the statement is inside `&IF`"));
        }
        Ok(range)
    }

    /// Whether the expanded `span` holds a token of one of `kinds`.
    pub fn holds_token(&self, span: Span, kinds: &[Kind]) -> bool {
        self.tokens_in(span).iter().any(|t| kinds.contains(&t.kind))
    }

    /// The tokens of the expanded text that start in `span`.
    pub fn tokens_in(&self, span: Span) -> &[Token] {
        let from = self.tokens.partition_point(|t| t.start < span.start);
        let to = self.tokens.partition_point(|t| t.start < span.end);
        &self.tokens[from..to.max(from)]
    }

    /// Whether the file says that an error leaves the block. Without it, the
    /// program can go on with the next statement after an error.
    pub fn errors_leave(&self) -> bool {
        let words: Vec<&str> = self
            .tokens
            .iter()
            .filter(|t| t.kind != Kind::Comment)
            .map(|t| &self.expanded.text[t.start as usize..t.end as usize])
            .collect();
        words.windows(6).any(|w| {
            let directive = w[0].eq_ignore_ascii_case("routine-level")
                || (w[0].len() >= 9 && "block-level".starts_with(&w[0].to_ascii_lowercase()));
            directive
                && w[1].eq_ignore_ascii_case("on")
                && w[2].eq_ignore_ascii_case("error")
                && w[3].eq_ignore_ascii_case("undo")
                && w[4] == ","
                && w[5].eq_ignore_ascii_case("throw")
        })
    }

    /// The file and the whole program are ones that a refactoring can read.
    pub fn whole(&self) -> Result<(), Stop> {
        if !self.program.errors.is_empty() || self.result.diagnostics().parse_recovered {
            return Err(refused("the file has a parse error"));
        }
        if self.expanded.lost_include_text() || !self.expanded.unresolved_includes().is_empty() {
            return Err(refused("an include of the file cannot be read"));
        }
        Ok(())
    }

    /// `edits`, unless the edited text has a finding that the source has not.
    pub fn checked(&self, edits: Vec<RangeEdit>) -> Result<Vec<RangeEdit>, Stop> {
        let mut text = self.source.to_string();
        for edit in edits.iter().rev() {
            text.replace_range(edit.start..edit.end, &edit.new_text);
        }
        let mut old: HashMap<(String, String), usize> = HashMap::new();
        for found in self.result.all() {
            *old.entry(key(&found.diagnostic)).or_default() += 1;
        }
        let edited = self.run.run(&text);
        for found in edited.all() {
            match old.get_mut(&key(&found.diagnostic)) {
                Some(count) if *count > 0 => *count -= 1,
                _ => {
                    return Err(refused(format!(
                        "the edited file has a new finding: {}",
                        found.diagnostic.message
                    )));
                }
            }
        }
        Ok(edits)
    }
}

fn key(diagnostic: &oxabl_common::Diagnostic) -> (String, String) {
    (format!("{:?}", diagnostic.code), diagnostic.message.clone())
}

/// The statement lists and single statements below a statement. A list is
/// marked when it is a block, which can take one statement more.
fn children(kind: &StatementKind, lists: &mut Vec<(StmtList, bool)>, singles: &mut Vec<StmtId>) {
    use StatementKind as S;
    match kind {
        S::Block(body)
        | S::Do { body, .. }
        | S::Repeat { body, .. }
        | S::ForEach { body, .. }
        | S::Procedure { body, .. }
        | S::Function { body, .. }
        | S::Method { body, .. }
        | S::Constructor { body, .. }
        | S::Destructor { body }
        | S::Catch { body, .. }
        | S::Finally { body } => lists.push((*body, true)),
        S::Class { body, .. } | S::Interface { body, .. } => lists.push((*body, false)),
        S::If {
            then_branch,
            else_branch,
            ..
        } => {
            singles.push(*then_branch);
            singles.extend(*else_branch);
        }
        S::Case {
            when_branches,
            otherwise,
            ..
        } => {
            lists.extend(when_branches.iter().map(|when| (when.body, false)));
            lists.extend(otherwise.iter().map(|&body| (body, false)));
        }
        S::Label { body, .. } => singles.push(*body),
        S::On {
            kind: OnKind::UiEvent { action, .. } | OnKind::DbEvent { action, .. },
        } => {
            if let OnAction::Block(body) = action {
                singles.push(*body);
            }
        }
        _ => {}
    }
}
