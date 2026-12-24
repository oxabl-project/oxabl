//! Recursive-descent parser for ABL source code.
//!
//! The parser walks a token slice using a cursor. Expression parsing uses
//! precedence climbing (see [`expressions`]). Statement dispatch uses
//! keyword-based if/else chains (see [`statements`]).
//!
//! Will panic if `peek` or `advance` are called when the cursor is past the
//! end of the token slice. Callers must check [`Parser::at_end`] first.

pub(crate) mod expressions;
mod shared;
pub(crate) mod statements;
#[cfg(test)]
mod tests;

use shared::{Level, Sharing};
pub use shared::{StatementCache, StatementCacheLimits};

use oxabl_ast::{
    AccessModifier, AssignList, AssignPair, AstPools, Comment, CommentKind, DataType, ExprId,
    ExprList, ExprPool, Expression, ExpressionKind, GenericClass, HandleParamKind,
    HandlePassingOptions, Identifier, Lead, NameId, NameInterner, NodeId, NodeIdAllocator,
    ParameterDirection, ParameterExtent, ParameterType, RunArgList, RunArgument, SkippedTail, Span,
    Statement, StatementKind, StmtId, StmtList, StmtPool, TypeArgument, TypeArguments, TypeSource,
};
use oxabl_lexer::{Kind, Token, is_callable_kind};
use smallvec::SmallVec;
use std::collections::HashMap;

/// An error encountered during parsing, with a human-readable message and source [`Span`].
#[cfg_attr(feature = "serde", derive(serde::Serialize))]
#[derive(Debug, Clone)]
pub struct ParseError {
    pub message: String,
    pub span: Span,
}

impl ParseError {
    /// Convert this error into a [`Diagnostic`](oxabl_common::Diagnostic) for
    /// a given file. The caller supplies the [`FileId`](oxabl_common::FileId)
    /// because `ParseError` is file-agnostic.
    pub fn into_diagnostic(self, file: oxabl_common::FileId) -> oxabl_common::Diagnostic {
        oxabl_common::Diagnostic::error(
            "PARSE001",
            self.message,
            oxabl_common::FileSpan {
                file,
                span: self.span,
            },
        )
    }
}

impl std::fmt::Display for ParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for ParseError {}

/// Fallback conversion using [`FileId::UNKNOWN`](oxabl_common::FileId::UNKNOWN).
/// Prefer [`ParseError::into_diagnostic`] when the file id is known.
impl From<ParseError> for oxabl_common::Diagnostic {
    fn from(err: ParseError) -> Self {
        err.into_diagnostic(oxabl_common::FileId::UNKNOWN)
    }
}

/// Convert a token's `[start, end)` byte offsets into a [`Span`].
#[inline]
/// Sort `ranges` by start and make one range of those that overlap.
fn merge_overlapping(mut ranges: Vec<Span>) -> Vec<Span> {
    ranges.sort_unstable_by_key(|range| (range.start, range.end));
    ranges.dedup_by(|next, kept| {
        let overlaps = next.start < kept.end;
        if overlaps {
            kept.end = kept.end.max(next.end);
        }
        overlaps
    });
    ranges
}

/// The word of `kind` that tells the form of a statement the parser skips.
fn lead_of(kind: Kind) -> Lead {
    match kind {
        Kind::Define => Lead::Define,
        Kind::Query => Lead::Query,
        Kind::Open => Lead::Open,
        Kind::Insert => Lead::Insert,
        Kind::Into => Lead::Into,
        Kind::Delete => Lead::Delete,
        Kind::From => Lead::From,
        Kind::Update => Lead::Update,
        Kind::RawTransfer => Lead::RawTransfer,
        Kind::Select => Lead::Select,
        Kind::Underline => Lead::Underline,
        Kind::Choose => Lead::Choose,
        _ => Lead::Other,
    }
}

pub(crate) fn tok_span(token: &Token) -> Span {
    Span {
        start: token.start,
        end: token.end,
    }
}

/// The ids of a parameter list while it is built. Not the scratch stack: a `?`
/// in the loop must not leave ids on it.
pub(crate) type ParamIds = SmallVec<[StmtId; 8]>;

/// Alias for parser results.
pub type ParseResult<T> = Result<T, ParseError>;

/// Debug-only invariant check (R1.3, ast-invariants.md §1): sibling statement
/// spans must be in source order and non-overlapping.
///
/// Zero-width synthetic/recovery nodes (`start == end`, R1.4) are permitted to
/// abut a neighbour — the `<=` comparison already allows it. Compiled out in
/// release builds; the whole workspace test suite runs in debug, exercising it.
#[inline]
#[cfg_attr(not(debug_assertions), allow(unused_variables))]
pub(crate) fn debug_assert_stmt_sibling_order(stmts: &StmtPool, ids: &[StmtId]) {
    #[cfg(debug_assertions)]
    for pair in ids.windows(2) {
        let a = stmts.get(pair[0]).span;
        let b = stmts.get(pair[1]).span;
        debug_assert!(
            a.end <= b.start,
            "sibling statement spans out of source order: {a:?} then {b:?}",
        );
    }
}

/// Debug-only invariant check (R1.3): sibling expression spans (e.g. argument
/// lists) must be in source order and non-overlapping. See
/// [`debug_assert_stmt_sibling_order`] for the tolerance/gating contract.
#[inline]
#[cfg_attr(not(debug_assertions), allow(unused_variables))]
pub(crate) fn debug_assert_expr_sibling_order(exprs: &ExprPool, ids: &[ExprId]) {
    #[cfg(debug_assertions)]
    for pair in ids.windows(2) {
        let a = exprs.get(pair[0]).span;
        let b = exprs.get(pair[1]).span;
        debug_assert!(
            a.end <= b.start,
            "sibling expression spans out of source order: {a:?} then {b:?}",
        );
    }
}

/// The result of parsing an ABL source file.
///
/// Contains all successfully parsed statements, their backing [`AstPools`], and
/// any errors encountered. When error recovery is active, the parser continues
/// past errors, so a `Program` may contain both statements and errors.
#[derive(Debug)]
pub struct Program {
    /// The top-level statements, in source order. Every statement of the
    /// file, nested ones too, is a node of `pools.stmts`; read the list with
    /// [`Program::stmts`] or [`Program::top_level`].
    pub statements: StmtList,
    /// Owned pools backing every [`NameId`], [`ExprId`] and [`StmtId`] in the
    /// tree.
    pub pools: AstPools,
    /// Errors encountered during parsing.
    pub errors: Vec<ParseError>,
    /// Every comment recognized by the lexer, in source order, hung off the
    /// root as advisory fidelity data for the future formatter. Empty for files
    /// with no comments. Never read by semantic/lint/analyze passes. See
    /// `docs/design/ast-invariants.md` §13.
    pub comments: Vec<Comment>,
    /// The block statements that the end of the text closed: their `END` is
    /// missing. Their body runs to the end of the text.
    pub unclosed_blocks: Vec<NodeId>,
    /// The ranges of expressions and phrases that the parser read and kept in
    /// no node, sorted by start, with no overlap. A range on a statement that
    /// the parser then discarded is here too.
    pub dropped_ranges: Vec<Span>,
    /// Each definition with a `TRIGGERS:` phrase, from the definition's first
    /// byte to the end of the phrase. The `ON` entries are statements of the
    /// enclosing block, but their lines belong to the definition.
    pub trigger_phrases: Vec<Span>,
}

/// The result of parsing one ABL expression from a text.
///
/// A `.df` validation expression is one expression. [`root`](Self::root) is
/// that expression when the parser reached one, and
/// [`errors`](Self::errors) holds the parse errors, including the error for a
/// token that follows the expression.
#[derive(Debug)]
pub struct ExpressionUnit {
    /// The parsed expression, or `None` when the parser could not read one.
    pub root: Option<ExprId>,
    /// The pools that back `root`.
    pub pools: AstPools,
    /// Recovered parse errors.
    pub errors: Vec<ParseError>,
}

impl Program {
    /// Resolve an interned [`NameId`] to its authored text.
    #[inline]
    pub fn name(&self, id: NameId) -> &str {
        self.pools.name(id)
    }

    /// Resolve an [`Identifier`]'s interned name to its authored text.
    #[inline]
    pub fn ident(&self, ident: Identifier) -> &str {
        self.pools.ident(ident)
    }

    /// Resolve an [`ExprId`] to its [`Expression`] node.
    #[inline]
    pub fn expr(&self, id: ExprId) -> &Expression {
        self.pools.expr(id)
    }

    /// Resolve an [`ExprList`] to its slice of [`ExprId`] handles.
    #[inline]
    pub fn exprs(&self, list: ExprList) -> &[ExprId] {
        self.pools.exprs(list)
    }

    /// Resolve a [`StmtId`] to its [`Statement`] node.
    #[inline]
    pub fn stmt(&self, id: StmtId) -> &Statement {
        self.pools.stmt(id)
    }

    /// Resolve a [`StmtList`] to its slice of [`StmtId`] handles.
    #[inline]
    pub fn stmts(&self, list: StmtList) -> &[StmtId] {
        self.pools.stmts(list)
    }

    /// The statements of `list`, in source order.
    #[inline]
    pub fn stmt_iter(&self, list: StmtList) -> impl ExactSizeIterator<Item = &Statement> + '_ {
        self.pools.stmt_iter(list)
    }

    /// Resolve an [`AssignList`] to its slice of [`AssignPair`]s.
    #[inline]
    pub fn assigns(&self, list: AssignList) -> &[AssignPair] {
        self.pools.assigns(list)
    }

    /// Resolve a [`RunArgList`] to its slice of [`RunArgument`]s.
    #[inline]
    pub fn run_args(&self, list: RunArgList) -> &[RunArgument] {
        self.pools.run_args(list)
    }

    /// The top-level statements, in source order.
    #[inline]
    pub fn top_level(&self) -> impl ExactSizeIterator<Item = &Statement> + '_ {
        self.pools.stmt_iter(self.statements)
    }

    /// Returns true if parsing completed without errors.
    pub fn is_ok(&self) -> bool {
        self.errors.is_empty()
    }

    /// Returns the first [`ParseError`] recovered during parsing, or `None` if
    /// the parse was clean. Consumers that only care whether parsing succeeded
    /// (the fail-fast shape of [`Parser::parse_statements`]) can read this
    /// instead of iterating `errors`; error recovery still preserves the first
    /// error at `errors[0]`.
    pub fn first_error(&self) -> Option<&ParseError> {
        self.errors.first()
    }

    /// Convert this program into a `Result`, yielding `Ok(self)` when the parse
    /// was clean and `Err(errors)` otherwise. Sugar for consumers that prefer
    /// `Result`-style flow over inspecting the embedded `errors` vector.
    pub fn into_result(self) -> Result<Program, Vec<ParseError>> {
        if self.errors.is_empty() {
            Ok(self)
        } else {
            Err(self.errors)
        }
    }

    /// Map every recovered [`ParseError`] to a [`Diagnostic`](oxabl_common::Diagnostic)
    /// for the given file, using the existing [`ParseError::into_diagnostic`]
    /// conversion. Consumers no longer need to map `errors` by hand.
    pub fn into_diagnostics(self, file: oxabl_common::FileId) -> Vec<oxabl_common::Diagnostic> {
        self.errors
            .into_iter()
            .map(|e| e.into_diagnostic(file))
            .collect()
    }
}

/// The `Eof` token that ends the input. A slice need not end in one, so the
/// parser makes it then, after the last token.
fn end_token(tokens: &[Token]) -> Token {
    match tokens.last() {
        Some(last) if last.kind == Kind::Eof => *last,
        last => {
            let at = last.map_or(0, |token| token.end);
            Token {
                kind: Kind::Eof,
                start: at,
                end: at,
            }
        }
    }
}

/// A recursive-descent parser for ABL source code.
///
/// Holds a borrowed token slice and the original source string, advancing a
/// cursor as it recognizes language constructs.
#[derive(Debug)]
pub struct Parser<'a> {
    tokens: &'a [Token],
    source: &'a str,
    /// Index of the token at the cursor. Write it only through
    /// [`seek`](Self::seek) and [`advance`](Self::advance), which keep `cur`
    /// equal to the token it names.
    current: usize,
    /// A copy of [`token_at(current)`](Self::token_at). Every check reads the
    /// token at the cursor, so it is kept beside the parser's other fields and
    /// not looked up, clamped and bounds-checked again for each read.
    cur: Token,
    /// The `Eof` token that every read past `tokens` gives.
    end: Token,
    /// True iff the remaining token stream (after the initial skip) contains at
    /// least one Comment token.  When false, `advance()` skips its comment
    /// loop entirely, eliminating the per-advance overhead in
    /// files that only have leading comments (e.g. the expression benchmark).
    has_comments: bool,
    /// Index of the first `Kind::Comment` token in `tokens`, or `None` when the
    /// token slice contains no comments at all (`collect_comments` skips its
    /// scan in O(1)).
    first_comment: Option<usize>,
    /// Exclusive end index of leading comments skipped by [`Parser::new`].
    /// When `has_comments` is `false`, no comments exist at or after this
    /// index, so `collect_comments` stops here instead of scanning the file.
    leading_comments_end: usize,
    /// Whether the text the tokens cover holds a backslash. When it does not,
    /// no name has a UNIX backslash escape, and
    /// [`intern_ident`](Self::intern_ident) interns the source text as it is
    /// without scanning each name for one.
    has_backslash: bool,
    /// Whether [`parse_program_between`](Self::parse_program_between) builds
    /// [`Program::comments`]. Defaults to `true`; non-formatter callers disable
    /// it via [`Parser::without_comments`].
    collect_comments: bool,
    /// Monotonic allocator for node ids assigned to parser-produced
    /// [`Statement`]s. See `docs/design/ast-invariants.md` §NodeId invariants.
    node_ids: NodeIdAllocator,
    /// Deduplicating per-parse string interner for identifiers and literal text.
    names: NameInterner,
    /// Flat expression and expression-list arena moved into [`Program::pools`].
    exprs: ExprPool,
    /// Flat statement and statement-list arena moved into [`Program::pools`].
    stmts: StmtPool,
    /// The ids of the statements of the blocks open at the cursor, innermost
    /// last. A block takes the ids above its base when it ends
    /// ([`finish_stmts`](Self::finish_stmts)), so a block body never owns a
    /// `Vec` of its own.
    scratch: Vec<StmtId>,
    /// Accumulated parse errors recovered from anywhere in the parse — both the
    /// top-level [`parse_program`](Self::parse_program) loop and the per-statement
    /// recovery inside block bodies (see
    /// [`parse_block_statement_recovering`](Self::parse_block_statement_recovering)).
    /// Drained by `parse_program` into [`Program::errors`]. Capped at
    /// [`MAX_ERRORS`](Self::MAX_ERRORS) to bound memory on pathological input.
    errors: Vec<ParseError>,
    /// Token index of the first token of the statement currently being parsed,
    /// maintained by the [`parse_statement`](Self::parse_statement) funnel
    /// (saved and restored around nested statements).
    ///
    /// Exists so [`skipped_stmt`](Self::skipped_stmt) can take its harvest range
    /// from the statement's *first* token no matter where the skip started.
    /// Dispatch sites disagree about whether they `advance()` past their own
    /// keyword before skipping — `PUT` and `UPDATE` do not, `EXPORT` and
    /// `COMPILE` do — so anchoring on the statement start is what lets one
    /// uniform "drop index 0" rule strip the dispatch keyword in both shapes.
    stmt_start_token: usize,
    /// Set when a definition stops after `TRIGGERS:`. The statement loop that
    /// stores the definition then reads the phrase.
    trigger_phrase_open: bool,
    /// The token kinds of the method names declared in this token stream, built
    /// on first use by [`declares_method_named`](Self::declares_method_named).
    method_name_kinds: Option<Vec<Kind>>,
    /// Statement and expression levels open at the cursor; see
    /// [`MAX_NESTING`](Self::MAX_NESTING).
    nesting: u32,
    /// Operators in the left-deep chains open at the cursor; see
    /// [`MAX_CHAIN`](Self::MAX_CHAIN).
    chain: u32,
    /// Whether a nesting or chain limit error is recorded: one per file is
    /// enough, and the rest of a deep nest would fill
    /// [`MAX_ERRORS`](Self::MAX_ERRORS).
    too_deep_recorded: bool,
    /// The first nesting or chain limit error the parse met. A rewind can drop
    /// the error it recorded, so [`parse_program`](Self::parse_program) reports
    /// this one when no limit error is left.
    limit_error: Option<ParseError>,
    /// Whether the cursor is in the body of an INTERFACE, where a METHOD
    /// signature ends at its period and has no body.
    in_interface: bool,
    /// Token ranges read and dropped since the last statement was built; the
    /// next [`stmt`](Self::stmt) takes them into its [`SkippedTail`].
    dropped: Vec<(usize, usize)>,
    /// Every range of `dropped` of the file, for [`Program::dropped_ranges`].
    dropped_ranges: Vec<Span>,
    /// Token indexes after a `CREATE` whose parse failed and was skipped, with
    /// the error of the failure. A failed CREATE is parsed again when a block
    /// around it rewinds, and its trigger blocks hold the CREATEs after it, so
    /// without this the work doubled with each nested CREATE.
    failed_creates: HashMap<usize, ParseError>,
    /// Blocks whose `END` the end of the text replaced, not yet given to the
    /// statement that owns them. The next statements built at the end of the
    /// text take them, innermost first.
    unclosed_pending: u32,
    /// See [`Program::unclosed_blocks`].
    unclosed_blocks: Vec<NodeId>,
    /// See [`Program::trigger_phrases`].
    trigger_phrases: Vec<Span>,
    /// Token index one past the last `END` that closed a `CASE` block. A
    /// block parsed again after a rewind meets the same `END`, so a count
    /// keyed on the index never counts it twice.
    case_end_limit: usize,
    /// How many `END` tokens closed a `CASE` block.
    case_ends: u32,
    /// How many `END` tokens the text holds, counted on the first need.
    end_tokens: Option<u32>,
    /// The deepest [`nesting`](Self::nesting) reached, which a pasted run
    /// takes into account.
    deepest: u32,
    /// Where the next region of [`with_shared_regions`](Self::with_shared_regions)
    /// starts, `u32::MAX` when none is left.
    next_region: u32,
    sharing: Option<Box<Sharing<'a>>>,
}

/// Whether each kind can stand as an identifier, by `kind as usize`: one load
/// in place of the chain of `matches!` of [`Parser::identifier_kind`], which
/// the parser asks about for most tokens.
static IDENTIFIER_KINDS: [bool; Kind::COUNT] = {
    let mut table = [false; Kind::COUNT];
    let mut index = 0;
    while index < Kind::COUNT {
        table[index] = Parser::identifier_kind(Kind::ALL[index]);
        index += 1;
    }
    table
};

/// Whether the text that `tokens` cover may hold a backslash. One scan of the
/// covered text, not of the whole source, so the parse of a slice of the tokens
/// of a file reads only its own text. A range outside the source answers yes.
fn covers_backslash(tokens: &[Token], source: &str) -> bool {
    match (tokens.first(), tokens.last()) {
        (Some(first), Some(last)) => source
            .as_bytes()
            .get(first.start as usize..last.end as usize)
            .is_none_or(|text| memchr::memchr(b'\\', text).is_some()),
        _ => true,
    }
}

/// Where the text of `tokens` starts, past the leading comments, and where the
/// first comment after that is. With none, `advance()` skips its comment loop
/// and `collect_comments()` returns at once.
fn comment_places(tokens: &[Token]) -> (usize, Option<usize>) {
    let is_comment = |token: &Token| token.kind == Kind::Comment;
    let start = tokens.iter().position(|token| !is_comment(token));
    let start = start.unwrap_or(tokens.len());
    let first_after = tokens[start..].iter().position(is_comment);
    (start, first_after.map(|offset| start + offset))
}

impl<'a> Parser<'a> {
    pub fn new(tokens: &'a [Token], source: &'a str) -> Self {
        assert!(
            source.len() <= u32::MAX as usize,
            "source length {} exceeds u32::MAX Span limit",
            source.len()
        );
        let (current, first_body_comment) = comment_places(tokens);
        let leading_comments_end = current;
        let has_comments = first_body_comment.is_some();
        let first_comment = if current > 0 {
            Some(0)
        } else {
            first_body_comment
        };
        // Pre-size the expression and name pools proportionally to token count
        // to avoid geometric reallocs on medium/large files while keeping small
        // snippet parses tiny. A file of dense expressions holds one node for
        // every 2.5 tokens, so `tok_count / 2` keeps the node vector from
        // growing: a growth copies the whole pool unless the allocator can
        // extend it in place, which depends on the layout of the heap.
        let tok_count = tokens.len();
        let expr_cap = if tok_count >= 64 { tok_count / 2 } else { 0 };
        let list_cap = if tok_count >= 64 { tok_count / 8 } else { 0 };
        let name_cap = if tok_count >= 64 { tok_count / 12 } else { 0 };
        // A statement node is 112 bytes. One node for every 10 tokens fits a
        // file of 11.5 tokens for each statement (`resources/lsp_bench.p`)
        // with 13% unused. A file of denser code grows the vector once or twice
        // (7 to 8 tokens for each statement in the small fixtures; 2 to 4 in
        // synthetic lines of one short statement). Smaller divisors were
        // measured: they cut the growth of the dense files but add 7% (8) to
        // 12% (7) to the bytes of `lsp_bench.p`. A larger divisor (14) is worse:
        // that file then needs one growth and takes 34% more bytes. Each
        // statement sits in one list, so the list buffer takes the same
        // count.
        let stmt_cap = if tok_count >= 64 { tok_count / 10 } else { 0 };
        // The name text is sized from the text the tokens cover, not from the
        // whole source: a caller can parse a slice of the tokens of a file.
        let covered = match (tokens.first(), tokens.last()) {
            (Some(first), Some(last)) => last.start.saturating_sub(first.start) as usize,
            _ => 0,
        };
        let byte_cap = if tok_count >= 64 { covered / 12 } else { 0 };
        let has_backslash = covers_backslash(tokens, source);
        let end = end_token(tokens);
        Parser {
            tokens,
            source,
            current,
            cur: *tokens.get(current).unwrap_or(&end),
            end,
            has_comments,
            first_comment,
            leading_comments_end,
            has_backslash,
            collect_comments: true,
            node_ids: NodeIdAllocator::new(),
            names: NameInterner::with_capacity(name_cap, byte_cap),
            exprs: ExprPool::with_capacity(expr_cap, list_cap),
            stmts: StmtPool::with_capacity(stmt_cap, stmt_cap),
            scratch: Vec::new(),
            errors: Vec::new(),
            stmt_start_token: current,
            trigger_phrase_open: false,
            method_name_kinds: None,
            nesting: 0,
            chain: 0,
            too_deep_recorded: false,
            limit_error: None,
            in_interface: false,
            dropped: Vec::new(),
            dropped_ranges: Vec::new(),
            failed_creates: HashMap::new(),
            unclosed_pending: 0,
            unclosed_blocks: Vec::new(),
            trigger_phrases: Vec::new(),
            case_end_limit: 0,
            case_ends: 0,
            end_tokens: None,
            deepest: 0,
            next_region: u32::MAX,
            sharing: None,
        }
    }

    /// The deepest nest of statements and expressions the parser follows. A
    /// deeper nest is a parse error, so the tree has a known depth and no
    /// recursive pass over it can overflow its stack (see
    /// [`oxabl_common::stack`]).
    pub const MAX_NESTING: u32 = 256;

    /// Run `parse` one nesting level deeper, or fail when that passes
    /// [`MAX_NESTING`](Self::MAX_NESTING).
    #[inline(always)]
    pub(crate) fn nested<T>(
        &mut self,
        parse: impl FnOnce(&mut Self) -> ParseResult<T>,
    ) -> ParseResult<T> {
        if self.nesting >= Self::MAX_NESTING {
            return Err(self.too_deep());
        }
        self.nesting += 1;
        self.deepest = self.deepest.max(self.nesting);
        let result = parse(self);
        self.nesting -= 1;
        result
    }

    /// The most operators the left-deep chains along one path of the tree may
    /// hold (`a + b + c`, `a:b:c`). The parser builds a chain in a loop, but
    /// every operator is one more level for the passes over the tree, so a
    /// chain counts against the stack too. A level of nesting costs much more
    /// stack than an operator, hence the larger limit; real code stays far
    /// below it.
    pub const MAX_CHAIN: u32 = 4096;

    /// Count one more operator of a left-deep chain, or fail when that passes
    /// [`MAX_CHAIN`](Self::MAX_CHAIN). `links` counts the chain's own
    /// operators for [`unlink`](Self::unlink); a chain that an error abandons
    /// stays counted until the next statement resets the count.
    #[inline(always)]
    pub(crate) fn link(&mut self, links: &mut u32) -> ParseResult<()> {
        if self.chain >= Self::MAX_CHAIN {
            return Err(self.too_long());
        }
        self.chain += 1;
        *links += 1;
        Ok(())
    }

    /// Close a chain counted with [`link`](Self::link). A chain with no
    /// operator touches no memory here.
    #[inline(always)]
    pub(crate) fn unlink(&mut self, links: u32) {
        if links != 0 {
            self.chain -= links;
        }
    }

    #[cold]
    #[inline(never)]
    fn too_long(&mut self) -> ParseError {
        let err = ParseError {
            message: format!(
                "{}{} operators; oxabl does not parse this statement",
                Self::TOO_LONG,
                Self::MAX_CHAIN
            ),
            span: self.current_span(),
        };
        self.limit_error.get_or_insert_with(|| err.clone());
        err
    }

    const TOO_DEEP: &'static str = "Nesting is deeper than ";
    const TOO_LONG: &'static str = "An operator chain is longer than ";

    #[cold]
    #[inline(never)]
    fn too_deep(&mut self) -> ParseError {
        let err = ParseError {
            message: format!(
                "{}{} levels; oxabl does not parse this statement",
                Self::TOO_DEEP,
                Self::MAX_NESTING
            ),
            span: self.current_span(),
        };
        self.limit_error.get_or_insert_with(|| err.clone());
        err
    }

    /// Allocate a fresh [`NodeId`](oxabl_ast::NodeId), wrap a
    /// [`StatementKind`] in a [`Statement`] and store it in the
    /// [`StmtPool`]. Every parser-produced statement goes through this helper.
    #[inline]
    pub(crate) fn stmt(&mut self, kind: StatementKind) -> StmtId {
        // The span defaults to DUMMY here; the `parse_statement` funnel
        // overwrites it with the real full-extent span (KTD2).
        let mut stmt = Statement::with_id(self.node_ids.alloc(), Span::DUMMY, kind);
        if self.unclosed_pending > 0 && self.at_end() {
            self.unclosed_pending -= 1;
            self.unclosed_blocks.push(stmt.id);
        }
        if !self.dropped.is_empty() {
            stmt.skipped_tail = Some(Box::new(SkippedTail {
                names: Vec::new(),
                span: Span::DUMMY,
                dropped: self.take_dropped(),
            }));
        }
        self.stmts.push(stmt)
    }

    /// Where the next block body starts in the scratch stack. Pass it to
    /// [`finish_stmts`](Self::finish_stmts) when the block ends. Nothing that
    /// can fail with `?` may sit between the two calls.
    #[inline]
    pub(crate) fn stmt_base(&self) -> usize {
        self.scratch.len()
    }

    /// Move the statements the scratch stack holds above `base` into the
    /// [`StmtPool`] as one list and drop them from the stack.
    #[inline]
    pub(crate) fn finish_stmts(&mut self, base: usize) -> StmtList {
        debug_assert!(base <= self.scratch.len(), "a block body lost its base");
        debug_assert_stmt_sibling_order(&self.stmts, &self.scratch[base..]);
        let list = self.stmts.push_list(&self.scratch[base..]);
        self.scratch.truncate(base);
        list
    }

    /// Store `ids` in the [`StmtPool`] as one list. For a short list that a
    /// caller built on its own, such as a parameter list.
    #[inline]
    pub(crate) fn push_stmt_list(&mut self, ids: &[StmtId]) -> StmtList {
        debug_assert_stmt_sibling_order(&self.stmts, ids);
        self.stmts.push_list(ids)
    }

    /// Mutable access to a statement the parser stored (to stamp its span).
    #[inline]
    pub(crate) fn stmt_mut(&mut self, id: StmtId) -> &mut Statement {
        self.stmts.get_mut(id)
    }

    /// Resolve a [`StmtId`] to its [`Statement`] node.
    #[inline]
    pub fn stmt_node(&self, id: StmtId) -> &Statement {
        self.stmts.get(id)
    }

    /// Resolve a [`StmtList`] to its slice of [`StmtId`] handles.
    #[inline]
    pub fn stmt_list(&self, list: StmtList) -> &[StmtId] {
        self.stmts.list(list)
    }

    /// Resolve an [`AssignList`] to its slice of [`AssignPair`]s.
    #[inline]
    pub fn assign_list(&self, list: AssignList) -> &[AssignPair] {
        self.stmts.assigns(list)
    }

    /// Resolve a [`RunArgList`] to its slice of [`RunArgument`]s.
    #[inline]
    pub fn run_arg_list(&self, list: RunArgList) -> &[RunArgument] {
        self.stmts.run_args(list)
    }

    /// Record the tokens from `lo` to the cursor as read and dropped.
    #[inline(never)]
    pub(crate) fn note_dropped(&mut self, lo: usize) {
        let hi = self.current;
        if hi <= lo {
            return;
        }
        if let Some(range) = self.token_span(lo, hi) {
            self.dropped_ranges.push(range);
        }
        // A skipped clause can hold expressions that were dropped one by one,
        // so the new range can begin before the ranges it overlaps.
        let (mut lo, mut hi) = (lo, hi);
        while let Some(&(last_lo, last_hi)) = self.dropped.last()
            && last_hi >= lo
        {
            lo = lo.min(last_lo);
            hi = hi.max(last_hi);
            self.dropped.pop();
        }
        self.dropped.push((lo, hi));
    }

    /// [`parse_expression`](Self::parse_expression) for an expression the
    /// statement does not keep.
    pub(crate) fn parse_expression_dropped(&mut self) {
        let lo = self.current;
        self.parse_expression().ok();
        self.note_dropped(lo);
    }

    fn take_dropped(&mut self) -> Vec<Span> {
        let ranges = std::mem::take(&mut self.dropped);
        ranges
            .into_iter()
            .filter_map(|(lo, hi)| self.token_span(lo, hi))
            .collect()
    }

    /// The bytes from the start of token `lo` to the end of token `hi - 1`.
    fn token_span(&self, lo: usize, hi: usize) -> Option<Span> {
        let first = self.tokens.get(lo)?;
        let last = self.tokens.get(hi.min(self.tokens.len()).checked_sub(1)?)?;
        Some(Span {
            start: first.start,
            end: last.end,
        })
    }

    /// Allocate a fresh [`NodeId`](oxabl_ast::NodeId) for a node that is not a
    /// [`Statement`] or [`Expression`] wrapper.
    ///
    /// The only such nodes are the two cross-file targets named as bare strings
    /// — `StatementKind::Using` and `RunTarget::Literal` — which need identity
    /// because workspace resolution records them in the `NodeId`-keyed
    /// `references` side table (`docs/design/ast-invariants.md` §2).
    #[inline]
    pub(crate) fn node_id(&mut self) -> NodeId {
        self.node_ids.alloc()
    }

    /// Intern `text` case-sensitively in the parser's [`NameInterner`].
    #[inline]
    pub(crate) fn intern(&mut self, text: &str) -> NameId {
        self.names.intern(text)
    }

    /// Return the source substring covering `[start, end)`.
    #[inline]
    pub(crate) fn slice(&self, start: u32, end: u32) -> &'a str {
        &self.source[start as usize..end as usize]
    }

    /// Intern an identifier spanning `start..end`, stripping UNIX backslash
    /// escapes without allocating a temporary `String` in the common case.
    #[inline]
    pub(crate) fn intern_ident(&mut self, start: u32, end: u32) -> NameId {
        let authored = self.slice(start, end);
        if !self.has_backslash {
            return self.names.intern(authored);
        }
        match oxabl_lexer::normalize_identifier(authored) {
            std::borrow::Cow::Borrowed(s) => self.names.intern(s),
            std::borrow::Cow::Owned(s) => self.names.intern(&s),
        }
    }

    /// Resolve an interned [`NameId`] while inspecting parsed nodes.
    #[inline]
    pub fn name(&self, id: NameId) -> &str {
        self.names.get(id)
    }

    /// Resolve an [`Identifier`]'s interned name while inspecting parsed nodes.
    #[inline]
    pub fn ident(&self, ident: Identifier) -> &str {
        self.names.get(ident.name)
    }

    /// Resolve an [`ExprId`] to its [`Expression`] node.
    #[inline]
    pub fn expr_node(&self, id: ExprId) -> &Expression {
        self.exprs.get(id)
    }

    /// Resolve an [`ExprList`] to its slice of [`ExprId`] handles.
    #[inline]
    pub fn expr_list(&self, list: ExprList) -> &[ExprId] {
        self.exprs.list(list)
    }

    /// Allocate a fresh [`NodeId`](oxabl_ast::NodeId) and store an
    /// [`ExpressionKind`] in the flat [`ExprPool`]. Every parser-produced
    /// expression goes through this helper.
    #[inline]
    pub(crate) fn expr(&mut self, kind: ExpressionKind) -> ExprId {
        // The span defaults to DUMMY here; the precedence-level funnels in
        // `expressions.rs` overwrite it with the real full-extent span (KTD2).
        let node = Expression::with_id(self.node_ids.alloc(), Span::DUMMY, kind);
        self.exprs.push(node)
    }

    /// Allocate a fresh [`NodeId`](oxabl_ast::NodeId) and store an
    /// [`ExpressionKind`] with an explicit full-extent span `lo..hi` (KTD2/U3).
    ///
    /// `hi` is clamped to at least `lo` so a node can never carry an inverted
    /// span; a genuinely token-less node collapses to zero-width at `lo`.
    #[inline]
    pub(crate) fn spanned_expr(&mut self, lo: u32, hi: u32, kind: ExpressionKind) -> ExprId {
        let node = Expression::with_id(
            self.node_ids.alloc(),
            Span {
                start: lo,
                end: hi.max(lo),
            },
            kind,
        );
        self.exprs.push(node)
    }

    /// Store a slice of sibling expressions contiguously in the [`ExprPool`].
    #[inline]
    pub(crate) fn push_expr_list(&mut self, items: &[ExprId]) -> ExprList {
        debug_assert_expr_sibling_order(&self.exprs, items);
        self.exprs.push_list(items)
    }

    /// Parse the entire token stream into a [`Program`] with error recovery.
    ///
    /// Unlike [`parse_statements`], this method does not bail on the first error.
    /// Instead, it records the error, skips to the next statement boundary via
    /// [`synchronize`], and continues parsing.
    /// Maximum number of errors before the parser bails out.
    /// Prevents infinite loops when error recovery cannot make progress.
    const MAX_ERRORS: usize = 50;

    /// Lower threshold above which the top-level statement list scales from
    /// token count rather than counting periods directly.
    const PRESIZED_STATEMENTS: usize = 64;

    /// Upper bound on the initial capacity of the top-level statement list.
    const MAX_PRESIZED_STATEMENTS: usize = 16_384;

    /// Skip collecting [`Program::comments`].
    ///
    /// Semantic analysis, linting, indexing, and navigation never read the
    /// comment table, so skipping the final token-slice scan avoids a full
    /// sweep over the token vector.
    #[must_use]
    pub fn without_comments(mut self) -> Self {
        self.collect_comments = false;
        self
    }

    /// Estimate initial capacity for the top-level statement list without
    /// scanning large token slices.
    fn estimate_statements(&self) -> usize {
        let start = self.current.min(self.tokens.len());
        let remaining = &self.tokens[start..];
        if remaining.len() < Self::PRESIZED_STATEMENTS {
            return remaining.iter().filter(|t| t.kind == Kind::Period).count();
        }
        let header = &remaining[..remaining.len().min(32)];
        if header
            .iter()
            .any(|t| matches!(t.kind, Kind::Class | Kind::Interface | Kind::KwEnum))
        {
            return 16;
        }
        (remaining.len() / 80).clamp(Self::PRESIZED_STATEMENTS, Self::MAX_PRESIZED_STATEMENTS)
    }

    pub fn parse_program(&mut self) -> Program {
        self.parse_program_between(|| {})
    }

    /// Parse one expression and stop at the end of the text. A token after the
    /// expression is a parse error, so a caller that reads one expression from
    /// a text never accepts a second one.
    pub fn parse_expression_unit(&mut self) -> ExpressionUnit {
        let root = match self.parse_expression() {
            Ok(root) => {
                if !self.at_end() {
                    let err = ParseError {
                        message: "expected the end of the expression".to_string(),
                        span: self.current_span(),
                    };
                    self.record_error(err);
                }
                Some(root)
            }
            Err(err) => {
                self.record_error(err);
                None
            }
        };
        if let Some(err) = self.limit_error.take()
            && !self.errors.iter().any(Self::is_limit_error)
        {
            self.errors.push(err);
        }
        self.debug_assert_expression_spans();
        let pools = AstPools {
            names: std::mem::take(&mut self.names).finish(),
            exprs: std::mem::take(&mut self.exprs),
            stmts: std::mem::take(&mut self.stmts),
        };
        ExpressionUnit {
            root,
            pools,
            errors: std::mem::take(&mut self.errors),
        }
    }

    /// [`parse_program`](Self::parse_program), calling `between` before each
    /// top-level statement. A caller that may stop waiting for the answer
    /// unwinds from it, as the analysis of a large file does when its buffer is
    /// edited.
    pub fn parse_program_between(&mut self, between: impl FnMut()) -> Program {
        #[cfg(feature = "test-counters")]
        crate::count_parse(self.tokens);
        let program = self.read_program(between);
        #[cfg(debug_assertions)]
        if self.has_pasted() {
            self.assert_full_parse(&program);
        }
        program
    }

    /// The parse of [`parse_program_between`](Self::parse_program_between).
    fn read_program(&mut self, mut between: impl FnMut()) -> Program {
        let top_base = self.stmt_base();
        let mut kept = top_base;
        self.scratch.reserve(self.estimate_statements());

        while !self.at_end() {
            if self.errors.len() >= Self::MAX_ERRORS {
                break;
            }
            between();
            if self.at_region() && self.share_run(&mut Level::Top(&mut between)) {
                kept = self.scratch.len();
                continue;
            }
            let parsed = self.parse_top_statement();
            // Outside the match: a call inside the `Ok` arm costs a copy of
            // every statement.
            if parsed {
                self.skip_stray_comma();
                if self.trigger_phrase_open {
                    self.parse_trigger_phrase();
                }
            }
            kept = self.scratch.len();
        }

        if let Some(err) = self.limit_error.take()
            && !self.errors.iter().any(Self::is_limit_error)
        {
            self.errors.push(err);
        }
        // Drain the accumulator: it holds both top-level errors recorded above
        // and any per-statement errors recovered inside block bodies during the
        // parse_statement calls. This preserves the aggregate error-reporting
        // contract even though block bodies now recover instead of bubbling.
        debug_assert_eq!(self.scratch.len(), kept, "a block left ids on the stack");
        let statements = self.finish_stmts(top_base);
        self.check_unclosed_cases();
        self.debug_assert_expression_spans();
        let comments = self.collect_comments();
        let pools = AstPools {
            names: std::mem::take(&mut self.names).finish(),
            exprs: std::mem::take(&mut self.exprs),
            stmts: std::mem::take(&mut self.stmts),
        };
        Program {
            statements,
            pools,
            errors: std::mem::take(&mut self.errors),
            comments,
            unclosed_blocks: std::mem::take(&mut self.unclosed_blocks),
            dropped_ranges: merge_overlapping(std::mem::take(&mut self.dropped_ranges)),
            trigger_phrases: std::mem::take(&mut self.trigger_phrases),
        }
    }

    /// One statement of the program; true when it parsed. On error the error is
    /// recorded and the cursor is synchronized to the next statement.
    #[inline(always)]
    fn parse_top_statement(&mut self) -> bool {
        let pos_before = self.current;
        let kept = self.scratch.len();
        match self.parse_statement() {
            Ok(stmt) => {
                self.scratch.push(stmt);
                true
            }
            Err(err) => {
                debug_assert_eq!(self.scratch.len(), kept, "a failed statement left ids");
                self.scratch.truncate(kept);
                self.record_error(err);
                if self.errors.len() < Self::MAX_ERRORS {
                    self.synchronize();
                    // If neither parse_statement nor synchronize advanced the
                    // cursor, we are stuck on a token that can_start_statement
                    // recognises but parse_statement cannot handle (e.g. END).
                    // Force progress to avoid an infinite loop.
                    if self.current == pos_before {
                        self.advance();
                    }
                }
                false
            }
        }
    }

    /// Every expression the parser built carries the span of its text. A node
    /// made with [`expr`](Self::expr) outside the funnels that stamp a span
    /// keeps `Span::DUMMY`, and every feature that finds a use by span then
    /// puts it at byte 0. This catches a new site in any test or fuzz target
    /// built with debug assertions.
    fn debug_assert_expression_spans(&self) {
        debug_assert!(
            self.exprs.iter().all(|e| e.span != Span::DUMMY),
            "an expression has no span: {:?}",
            self.exprs.iter().find(|e| e.span == Span::DUMMY)
        );
    }

    /// Collect every `Kind::Comment` token into a sorted, classified comment
    /// table (KTD1). This is one independent linear pass over the token slice
    /// from `first_comment` — decoupled from the cursor and the `skip_comments`
    /// fast-path, so no skip site can leak a dropped comment (origin R3.4). It
    /// does **not** gate on `has_comments` (KTD2): that flag is `false` for a
    /// file whose only comments are leading, so gating on it would lose them
    /// (`first_comment` covers the leading ones, bounded by
    /// `leading_comments_end`). The token stream is already source-ordered, so
    /// the result is sorted by `span.start` with no explicit sort, and the
    /// `Vec` allocates only when comments exist.
    fn collect_comments(&self) -> Vec<Comment> {
        if !self.collect_comments {
            return Vec::new();
        }
        let Some(start_idx) = self.first_comment else {
            return Vec::new();
        };
        let scan_end = if self.has_comments {
            self.tokens.len()
        } else {
            self.leading_comments_end
        };
        let mut comments = Vec::new();
        for token in &self.tokens[start_idx..scan_end] {
            if token.kind != Kind::Comment {
                continue;
            }
            if let Some(kind) = self.classify_comment(token.start) {
                comments.push(Comment {
                    span: tok_span(token),
                    kind,
                });
            }
        }
        comments
    }

    /// Classify a `Kind::Comment` token by its leading source byte (KTD3):
    /// `//` → [`CommentKind::Line`], `/*` → [`CommentKind::Block`], and an
    /// AppBuilder `&`-directive line → [`CommentKind::Line`]. Any other leading
    /// byte is excluded and `debug_assert!`-tripped: no current lexer route
    /// produces one, so hitting it means a lexer change added a `Comment` shape
    /// the classifier must be taught rather than silently dropping a comment.
    /// The `{` arm is defensive only — include/preprocessor references never lex
    /// to `Kind::Comment` today (KTD3) — so it is excluded without tripping the
    /// assert.
    fn classify_comment(&self, start: u32) -> Option<CommentKind> {
        let bytes = self.source.as_bytes();
        // The lexer keeps a stray `~` in the token that follows it (`~&x`, `~ //x`),
        // with the blanks after it, so a comment can lead with tildes and blanks:
        // classify it by what comes after them.
        let start = start as usize;
        let start = start
            + match bytes.get(start) {
                Some(b'~') => bytes[start..]
                    .iter()
                    .take_while(|&&b| b == b'~' || b.is_ascii_whitespace())
                    .count(),
                _ => 0,
            };
        match bytes.get(start) {
            Some(b'/') => match bytes.get(start + 1) {
                Some(b'*') => Some(CommentKind::Block),
                // `//` line comment; also the defensive fall-through for any
                // lone `/`-led comment, which no lexer route emits.
                _ => Some(CommentKind::Line),
            },
            Some(b'&') => Some(CommentKind::Line),
            // Defensive: no current lexer route emits a `{`-led `Kind::Comment`
            // (include/preprocessor refs are AST nodes). Excluded, no assert.
            Some(b'{') => None,
            _ => {
                debug_assert!(
                    false,
                    "Kind::Comment token at byte {start} has unexpected leading byte {:?}; \
                     a lexer change added a comment shape the classifier must be taught",
                    bytes.get(start).map(|b| *b as char),
                );
                None
            }
        }
    }

    fn is_limit_error(err: &ParseError) -> bool {
        err.message.starts_with(Self::TOO_DEEP) || err.message.starts_with(Self::TOO_LONG)
    }

    /// Record a recovered parse error in the accumulator, capping the total at
    /// [`MAX_ERRORS`](Self::MAX_ERRORS) so pathological input cannot grow the
    /// vector without bound. Errors past the cap are dropped (the parse still
    /// terminates because recovery always makes forward progress).
    fn record_error(&mut self, err: ParseError) {
        if Self::is_limit_error(&err) {
            if self.too_deep_recorded {
                return;
            }
            self.too_deep_recorded = true;
        }
        if self.errors.len() < Self::MAX_ERRORS {
            self.errors.push(err);
        }
    }

    /// Parse one statement inside a block body with per-statement error
    /// recovery, mirroring the top-level [`parse_program`](Self::parse_program)
    /// loop. On success the statement id is pushed on the scratch stack (the
    /// open block takes it with [`finish_stmts`](Self::finish_stmts)). On error the error
    /// is recorded and the cursor is synchronized to the next statement
    /// boundary.
    ///
    /// Recovery is bounded to the enclosing block: [`synchronize`](Self::synchronize)
    /// stops at any statement-starting keyword, and `END` is one of them
    /// (see [`can_start_statement`](statements::can_start_statement)), so it
    /// never consumes the block's own `END`/`END CASE`/… terminator nor
    /// overruns into a parent block — nesting stays intact.
    ///
    /// Always makes forward progress unless already at EOF, so every caller
    /// must also bound its loop with `!self.at_end()` to terminate on an
    /// unterminated block.
    fn parse_block_statement_recovering(&mut self) {
        if self.at_region() && self.share_run(&mut Level::Block) {
            return;
        }
        if self.parse_block_statement() {
            self.skip_stray_comma();
            if self.trigger_phrase_open {
                self.parse_trigger_phrase();
            }
        }
    }

    /// The `TRIGGERS:` phrase of a definition. Each `ON` entry is a statement
    /// of the block that holds the definition, and `END [TRIGGERS]` closes the
    /// phrase and not that block. The rest of the definition can hold another
    /// phrase (a `MENU-ITEM` of a menu), so this loops: it does not recurse.
    #[cold]
    #[inline(never)]
    fn parse_trigger_phrase(&mut self) {
        let definition = self.scratch.last().copied();
        let start = definition.map(|id| self.stmts.get_mut(id).span.start);
        while std::mem::take(&mut self.trigger_phrase_open) {
            while self.check(Kind::On) && !self.trigger_phrase_open {
                if self.parse_block_statement() {
                    self.skip_stray_comma();
                }
            }
            if self.trigger_phrase_open || !self.check(Kind::End) {
                continue;
            }
            self.stmt_start_token = self.current;
            self.advance(); // consume END
            if self.check(Kind::Triggers) {
                self.advance();
            }
            if self.check(Kind::Period) {
                self.advance();
                continue;
            }
            let lo = self.peek().start;
            let (_, hi) = self.skip_definition_tail();
            let rest = self.skipped_stmt(hi);
            let hi = self.prev_end().max(lo);
            self.stmt_mut(rest).span = Span { start: lo, end: hi };
            self.scratch.push(rest);
        }
        if let Some(start) = start {
            let end = self.prev_end().max(start);
            self.trigger_phrases.push(Span { start, end });
        }
    }

    /// [`skip_to_statement_end`](Self::skip_to_statement_end) for the tail of a
    /// widget or variable definition, which also stops after `TRIGGERS:` and
    /// leaves the phrase for [`parse_trigger_phrase`](Self::parse_trigger_phrase).
    #[must_use = "a dispatch site that skips a statement must harvest its identifiers"]
    pub(crate) fn skip_definition_tail(&mut self) -> (usize, usize) {
        let start = self.current;
        while !self.at_end() {
            if self.check(Kind::Triggers) && self.check_at(1, Kind::Colon) {
                self.advance(); // consume TRIGGERS
                self.advance(); // consume ':'
                self.trigger_phrase_open = true;
                break;
            }
            if self.check(Kind::Period) && !self.period_is_field_access() {
                self.advance(); // consume the terminating period
                break;
            }
            self.advance();
        }
        self.skip_range(start)
    }

    /// One statement of a block body, recovering as above; true when it parsed.
    #[inline(never)]
    fn parse_block_statement(&mut self) -> bool {
        let pos_before = self.current;
        let kept = self.scratch.len();
        // One nesting level for each statement of a block body.
        let parsed = if self.nesting >= Self::MAX_NESTING {
            Err(self.too_deep())
        } else {
            self.nesting += 1;
            self.deepest = self.deepest.max(self.nesting);
            let parsed = self.parse_statement();
            self.nesting -= 1;
            parsed
        };
        match parsed {
            Ok(stmt) => {
                // The R1.3 sibling-order check runs in `finish_stmts` over the
                // ids above the base of this block. A check here would compare
                // the first statement of an inner block with a statement of the
                // outer block, which shares the scratch stack.
                self.scratch.push(stmt);
                true
            }
            Err(err) => {
                debug_assert_eq!(self.scratch.len(), kept, "a failed statement left ids");
                self.scratch.truncate(kept);
                self.record_error(err);
                self.synchronize();
                // Force progress if neither parse_statement nor synchronize
                // advanced (e.g. stuck on a keyword synchronize stops at but
                // parse_statement rejects), but never step past EOF.
                if self.current == pos_before && !self.at_end() {
                    self.advance();
                }
                false
            }
        }
    }

    /// Close a block body that terminates with `END`. If `END` is present it is
    /// consumed and the terminating period is expected (a missing period is
    /// recorded, not returned). If `END` is absent — an unterminated block at
    /// EOF — the missing-`END` error is recorded rather than returned, so the
    /// enclosing block statement survives with the statements parsed so far.
    ///
    /// `trailing` names the optional keyword ABL allows between `END` and the
    /// period for this block kind (`END CASE`, `END FUNCTION`, …); pass `None`
    /// for a bare `END .` (DO/FOR/REPEAT). Blocks that accept more than one
    /// trailing keyword handle their terminator inline instead.
    fn recover_block_end(&mut self, trailing: Option<Kind>, end_msg: &str, period_msg: &str) {
        if self.check(Kind::End) {
            if trailing == Some(Kind::Case) {
                self.note_case_end();
            }
            self.advance();
            if let Some(kw) = trailing
                && self.check(kw)
            {
                self.advance();
            }
            if let Err(err) = self.expect_period(period_msg) {
                self.record_error(err);
            }
        } else {
            // A `CASE` that the end of the text closes is judged after the parse:
            // it needs no count of `END` tokens, but no other block may enclose it.
            let is_case = trailing == Some(Kind::Case);
            if !(self.at_end() && is_case) && !self.text_end_closes_blocks() {
                self.record_error(ParseError {
                    message: end_msg.to_string(),
                    span: self.current_span(),
                });
            }
            self.note_unclosed();
        }
    }

    /// The compiler gives error 3585 for a `CASE` that the end of the text closes
    /// when a block other than a `CASE` encloses it (`DO: CASE x: WHEN 1 THEN ...`).
    /// A `CASE` that no such block encloses is no error, whatever other `END`
    /// the text holds.
    fn check_unclosed_cases(&mut self) {
        if self.unclosed_blocks.is_empty() {
            return;
        }
        // The kind and span of each unclosed block, innermost first.
        let mut blocks: Vec<Option<(bool, Span)>> = vec![None; self.unclosed_blocks.len()];
        for stmt in self.stmts.nodes() {
            if let Some(at) = self.unclosed_blocks.iter().position(|id| *id == stmt.id) {
                blocks[at] = Some((matches!(stmt.kind, StatementKind::Case { .. }), stmt.span));
            }
        }
        let mut enclosed = false;
        for (is_case, span) in blocks.into_iter().rev().flatten() {
            if !is_case {
                enclosed = true;
            } else if enclosed {
                self.record_error(ParseError {
                    message: "Expected END of CASE before the end of the text".to_string(),
                    span,
                });
            }
        }
    }

    /// Whether the end of the text closes the open blocks with no error.
    ///
    /// The compiler accepts a text that ends inside a `DO`, `FOR`, `REPEAT`,
    /// `PROCEDURE` or `FUNCTION` block when no `END` other than the one of a
    /// `CASE` closed anything: legacy programs end their one block with the
    /// file. A text where any other `END` appears must close every block, or
    /// the compiler reports error 246. A `CASE` follows another rule: see
    /// [`check_unclosed_cases`](Self::check_unclosed_cases).
    pub(crate) fn text_end_closes_blocks(&mut self) -> bool {
        if !self.at_end() {
            return false;
        }
        let total = match self.end_tokens {
            Some(total) => total,
            None => {
                let counted = self.tokens.iter().filter(|t| t.kind == Kind::End).count();
                let counted = u32::try_from(counted).unwrap_or(u32::MAX);
                self.end_tokens = Some(counted);
                counted
            }
        };
        total <= self.case_ends
    }

    /// Record that the `END` at the cursor closes a `CASE` block.
    fn note_case_end(&mut self) {
        if self.current >= self.case_end_limit {
            self.case_end_limit = self.current + 1;
            self.case_ends += 1;
        }
    }

    /// Record that the end of the text closed the block being parsed. The
    /// block's statement, built next, takes the mark.
    pub(crate) fn note_unclosed(&mut self) {
        if self.at_end() {
            self.unclosed_pending += 1;
        }
    }

    /// Skip tokens until we reach a statement boundary.
    ///
    /// A statement boundary is either:
    /// - A `.` (period) — ABL's statement terminator. Consumed.
    /// - A statement-starting keyword — not consumed, left for the next
    ///   `parse_statement` call.
    fn synchronize(&mut self) {
        while !self.at_end() {
            if self.check(Kind::Period) {
                self.advance(); // consume the period
                return;
            }
            if statements::can_start_statement(self.peek().kind) {
                return; // don't consume — it starts the next statement
            }
            self.advance();
        }
    }

    /// Skip tokens unconditionally until a period is consumed.
    /// Unlike `synchronize`, this does NOT stop at statement-starting keywords —
    /// use this when skipping the body of a known statement that may contain
    /// keyword tokens like FOR, DO, etc. as part of its own syntax.
    ///
    /// Returns the half-open token range `[start, end)` it consumed. See
    /// [`skipped_stmt`](Self::skipped_stmt) for why the range is `#[must_use]`.
    #[must_use = "a dispatch site that skips a statement must harvest its identifiers — \
                  see Parser::skipped_stmt; a caller that keeps a real statement node \
                  discards the range with `let _ =`"]
    pub(crate) fn skip_to_period(&mut self) -> (usize, usize) {
        let start = self.current;
        while !self.at_end() {
            if self.check(Kind::Period) {
                self.advance(); // consume the period
                return self.skip_range(start);
            }
            self.advance();
        }
        self.skip_range(start)
    }

    /// Like skip_to_period but treats `.identifier` on the same line as field access,
    /// only stopping at a period that terminates a statement (not followed by an identifier).
    ///
    /// Returns the half-open token range `[start, end)` it consumed. See
    /// [`skipped_stmt`](Self::skipped_stmt) for why the range is `#[must_use]`.
    #[must_use = "a dispatch site that skips a statement must harvest its identifiers — \
                  see Parser::skipped_stmt; a caller that keeps a real statement node \
                  discards the range with `let _ =`"]
    pub(crate) fn skip_to_statement_end(&mut self) -> (usize, usize) {
        let start = self.current;
        while !self.at_end() {
            if self.check(Kind::Period) && !self.period_is_field_access() {
                self.advance(); // consume the terminating period
                return self.skip_range(start);
            }
            self.advance();
        }
        self.skip_range(start)
    }

    /// Like skip_to_statement_end, but also handles EDITING: ... END. sub-blocks
    /// that appear inside UPDATE/SET/PROMPT-FOR statements.  When EDITING: is
    /// encountered, the body is parsed as a full block (statements until END.)
    /// so that periods inside the editing block are not mistaken for the
    /// statement terminator.
    ///
    /// Returns the half-open token range `[start, end)` it consumed. See
    /// [`skipped_stmt`](Self::skipped_stmt) for why the range is `#[must_use]`.
    /// The `EDITING:` body is fully parsed and then thrown away, but
    /// `parse_block_body` advances the cursor past it, so the returned range
    /// still covers those tokens and the lexical harvest reaches them.
    #[must_use = "a dispatch site that skips a statement must harvest its identifiers — \
                  see Parser::skipped_stmt; a caller that keeps a real statement node \
                  discards the range with `let _ =`"]
    pub(crate) fn skip_to_statement_end_editing_aware(&mut self) -> (usize, usize) {
        let start = self.current;
        while !self.at_end() {
            // Detect EDITING: — parse the editing block body.
            if self.check(Kind::Editing) && self.check_at(1, Kind::Colon) {
                self.advance(); // consume EDITING
                self.advance(); // consume ':'
                // The editing body recurses through `parse_statement`, which
                // overwrites the enclosing statement's harvest anchor. The save
                // and restore live here — on a cold path, as for a failed CREATE
                // `TRIGGERS:` block — rather than in the funnel, which every
                // statement pays for.
                let outer_anchor = self.stmt_start_token;
                // Errors inside an EDITING block are recorded via `self.errors`;
                // the body statements are intentionally discarded by this skip path.
                drop(self.parse_block_body());
                self.stmt_start_token = outer_anchor;
                return self.skip_range(start);
            }
            // Normal statement-end detection.
            if self.check(Kind::Period) && !self.period_is_field_access() {
                self.advance(); // consume the terminating period
                return self.skip_range(start);
            }
            self.advance();
        }
        self.skip_range(start)
    }

    /// Like skip_to_statement_end, but also skips over TRIGGERS: ... END TRIGGERS. blocks
    /// that appear as part of a CREATE widget ASSIGN ... construct.  Without this, the
    /// first statement-terminating period *inside* the trigger sub-block would be mistaken
    /// for the end of the CREATE statement, leaving block nesting misaligned.
    ///
    /// Returns the half-open token range `[start, end)` it consumed. See
    /// [`skipped_stmt`](Self::skipped_stmt) for why the range is `#[must_use]`.
    #[must_use = "a dispatch site that skips a statement must harvest its identifiers — \
                  see Parser::skipped_stmt; a caller that keeps a real statement node \
                  discards the range with `let _ =`"]
    pub(crate) fn skip_to_statement_end_triggers_aware(&mut self) -> (usize, usize) {
        let start = self.current;
        while !self.at_end() {
            // Detect TRIGGERS: — enter trigger-block skip mode.
            // TRIGGERS lexes as Kind::Triggers (dedicated keyword kind, NOT Kind::Identifier).
            if self.check(Kind::Triggers) {
                self.advance(); // consume TRIGGERS
                if self.check(Kind::Colon) {
                    self.advance(); // consume ':'
                }
                // Skip the entire TRIGGERS body until END TRIGGERS.
                while !self.at_end() {
                    if self.check(Kind::End) {
                        // Check for END TRIGGERS. — use raw index arithmetic to look ahead
                        // without consuming, skipping comment tokens in the way.
                        let next_is_triggers = {
                            let mut i = self.current + 1;
                            loop {
                                match self.tokens.get(i) {
                                    Some(t) if t.kind == Kind::Comment => i += 1,
                                    Some(t) => break t.kind == Kind::Triggers,
                                    None => break false,
                                }
                            }
                        };
                        if next_is_triggers {
                            self.advance(); // consume END
                            self.advance(); // consume TRIGGERS
                            if self.check(Kind::Period) {
                                self.advance(); // consume '.'
                            }
                            return self.skip_range(start);
                        }
                    }
                    self.advance();
                }
                return self.skip_range(start);
            }
            // Normal statement-end detection.
            if self.check(Kind::Period) && !self.period_is_field_access() {
                self.advance(); // consume the terminating period
                return self.skip_range(start);
            }
            self.advance();
        }
        self.skip_range(start)
    }

    /// Whether the period at the cursor joins a field access (`table.field`)
    /// rather than ending the statement. A qualifier's period is byte-adjacent to
    /// the name after it; a period followed by whitespace ends the statement, so
    /// `DISPLAY x WITH FRAME f. y = 1.` is two statements.
    fn period_is_field_access(&self) -> bool {
        let period_end = self.token_at(self.current).end;
        self.tokens
            .get(self.current + 1)
            .is_some_and(|t| t.start == period_end && Self::can_be_identifier(t.kind))
    }

    /// Whether a word touches the period at the cursor, so that it is the next part of a
    /// dotted class name.
    fn word_touches_period(&self) -> bool {
        let period_end = self.token_at(self.current).end;
        self.tokens
            .get(self.current + 1)
            .is_some_and(|t| t.start == period_end && self.is_class_word(t))
    }

    /// The half-open token range a skip helper consumed, `[start, self.current)`.
    ///
    /// The `debug_assert!` is the skip-loop hazard guard from
    /// `docs/solutions/logic-errors/recursive-descent-skip-to-sync-infinite-loop.md`:
    /// a helper that returned without advancing would produce an empty range
    /// here, and the same non-advancing path is the one that hangs the parser.
    #[inline]
    fn skip_range(&self, start: usize) -> (usize, usize) {
        debug_assert!(
            self.current >= start,
            "a skip helper must never move the cursor backwards"
        );
        (start, self.current)
    }

    /// Build a [`StatementKind::Skipped`] node for a recognized-but-unmodelled
    /// statement form, harvesting candidate identifiers out of the tokens the
    /// skip helper passed over.
    ///
    /// `hi` is the exclusive end of the range the helper returned; the range
    /// *start* is deliberately not the helper's — it is
    /// [`stmt_start_token`](Self::stmt_start_token), the statement's own first
    /// token, so that dropping index 0 strips the dispatch keyword whether or not
    /// the dispatch site consumed it before skipping.
    ///
    /// The skip helpers return their range as `#[must_use]` so that adding a new
    /// unmodelled form the old way — skip, then `StatementKind::Empty` — is a
    /// clippy failure under CI's `-D warnings` rather than a silently
    /// reintroduced false-positive class.
    ///
    /// `#[inline(never)]`: there are ~29 call sites inside `parse_statement_inner`,
    /// already the parser's largest function. Inlining a `Vec`-building loop at
    /// every one of them bloats the dispatch chain that *every* statement walks,
    /// which measured as a broad regression on fixtures containing no unmodelled
    /// forms at all. Out-of-lining costs one call on a cold path.
    #[inline(never)]
    pub(crate) fn skipped_stmt(&mut self, hi: usize) -> StmtId {
        let names = self.harvest_skipped_names(self.stmt_start_token, hi);
        self.stmt(StatementKind::Skipped {
            names,
            may_reference_tables: false,
            lead: self.statement_leads(),
        })
    }

    /// The first two words of the statement that is being read.
    fn statement_leads(&self) -> [Lead; 2] {
        let from = self.stmt_start_token.min(self.tokens.len());
        let mut words = self.tokens[from..]
            .iter()
            .filter(|token| token.kind != Kind::Comment)
            .map(|token| lead_of(token.kind));
        let first = words.next().unwrap_or_default();
        let second = words.next().unwrap_or_default();
        [first, second]
    }

    /// [`skipped_stmt`](Self::skipped_stmt) for a form whose operands are **not
    /// symbols**: the node carries an empty name list.
    ///
    /// `COMPILE some/path.p SAVE.` is the case. Its operand is a *file path* and
    /// its trailing words are grammar keywords, so no identifier in the statement
    /// is a reference to anything — the harvest credited nothing true, while
    /// actively suppressing real variables whose names collided with a path
    /// segment or with `SAVE`. Measured over a large real-world codebase, that
    /// made `COMPILE` one of the two forms that dominate the unmodelled-statement
    /// suppression, and the worst of them: it is the one whose suppression is
    /// *entirely* spurious.
    ///
    /// A separate entry point rather than an `Option`-ised name list on
    /// [`skipped_stmt`](Self::skipped_stmt), mirroring how
    /// [`skipped_table_stmt`](Self::skipped_table_stmt) was added: the shape is
    /// the exception, and a defaulted constructor keeps every existing call site
    /// correct by construction. The statement still emits `Skipped`, not an
    /// error-recovery `Empty` — the form *was* recognized, which is a different
    /// fact from a parse failure and one the span still records.
    #[must_use]
    pub(crate) fn skipped_stmt_no_names(&mut self) -> StmtId {
        self.stmt(StatementKind::Skipped {
            names: Vec::new(),
            may_reference_tables: false,
            lead: self.statement_leads(),
        })
    }

    /// [`skipped_stmt`](Self::skipped_stmt) for a form whose operands are file
    /// paths or literals (`OS-DELETE`, `OS-COPY`, ...): the only symbols in it are
    /// those inside a `VALUE( ... )` operand, so only those are harvested.
    #[inline(never)]
    pub(crate) fn skipped_stmt_value_operands(&mut self, hi: usize) -> StmtId {
        let mut names = Vec::new();
        let hi = hi.min(self.tokens.len());
        let mut i = self.stmt_start_token + 1;
        while i + 1 < hi {
            if self.tokens[i].kind == Kind::Value && self.tokens[i + 1].kind == Kind::LeftParen {
                let open = i + 1;
                let mut depth = 0usize;
                let mut close = open;
                while close < hi {
                    match self.tokens[close].kind {
                        Kind::LeftParen => depth += 1,
                        Kind::RightParen => {
                            depth -= 1;
                            if depth == 0 {
                                break;
                            }
                        }
                        _ => {}
                    }
                    close += 1;
                }
                names.extend(self.harvest_skipped_names(open, close));
                i = close;
            }
            i += 1;
        }
        self.stmt(StatementKind::Skipped {
            names,
            may_reference_tables: false,
            lead: self.statement_leads(),
        })
    }

    /// [`skipped_stmt`](Self::skipped_stmt) for a form whose grammar names a
    /// table or temp-table: `DEFINE QUERY` and `OPEN QUERY` (#130).
    ///
    /// Identical harvest, `may_reference_tables: true`. The marker is what earns
    /// the harvest a second, buffer/table-namespace lookup in the semantic pass;
    /// without it a temp-table used only by a query looks untouched. These forms
    /// are unmodelled, so every harvested token is a table candidate, including
    /// the query's own name — the resolve-side lookup is silent on a miss, so an
    /// over-inclusive candidate costs nothing.
    ///
    /// Deliberately a separate entry point rather than a boolean parameter on
    /// `skipped_stmt`: the marked forms number three against roughly thirty
    /// unmarked ones, and a defaulted-`false` constructor keeps every existing
    /// call site correct by construction.
    #[inline(never)]
    pub(crate) fn skipped_table_stmt(&mut self, hi: usize) -> StmtId {
        let names = self.harvest_skipped_names(self.stmt_start_token, hi);
        self.stmt(StatementKind::Skipped {
            names,
            may_reference_tables: true,
            lead: self.statement_leads(),
        })
    }

    /// A marked [`StatementKind::Skipped`] node carrying names the parser
    /// identified *exactly*, rather than by lexical harvest.
    ///
    /// `EMPTY TEMP-TABLE tt` is the one #130 form whose grammar the parser walks
    /// token by token, so it knows precisely which identifier is the table and
    /// must not sweep in `NO-ERROR` or the `TEMP-TABLE` keyword alongside it.
    pub(crate) fn skipped_table_stmt_with(&mut self, names: Vec<Identifier>) -> StmtId {
        self.stmt(StatementKind::Skipped {
            names,
            may_reference_tables: true,
            lead: self.statement_leads(),
        })
    }

    /// Harvest the identifiers of a tail a skip helper discarded on a statement
    /// that stays modelled, for [`Statement::skipped_tail`].
    ///
    /// Same lexical filter as [`skipped_stmt`](Self::skipped_stmt), but over the
    /// range the helper returned rather than from the statement's first token:
    /// the tail starts after tokens the caller already modelled, so none of its
    /// tokens is a dispatch keyword to drop. `None` when the filter keeps
    /// nothing and the tail holds no dynamic-call keyword, which is the common
    /// case, so the node stays allocation-free.
    #[inline(never)]
    pub(crate) fn skipped_tail(&mut self, (lo, hi): (usize, usize)) -> Option<Box<SkippedTail>> {
        // `harvest_skipped_names` drops the token at its `lo`; a tail is always
        // preceded by at least the statement's own first token, so `lo - 1` is
        // in range.
        let names = self.harvest_skipped_names(lo.saturating_sub(1), hi);
        let tokens = self.tokens.get(lo..hi).unwrap_or_default();
        let dynamic = || {
            tokens.iter().any(|t| {
                matches!(
                    t.kind,
                    Kind::DynamicFunction | Kind::DynamicInvoke | Kind::DynamicNew
                )
            })
        };
        let span = self.token_span(lo, hi)?;
        (!names.is_empty() || dynamic()).then(|| {
            Box::new(SkippedTail {
                names,
                span,
                dropped: Vec::new(),
            })
        })
    }

    /// [`skip_to_statement_end`](Self::skip_to_statement_end), harvesting the
    /// skipped tokens for [`Statement::skipped_tail`].
    pub(crate) fn skip_tail_to_statement_end(&mut self) -> Option<Box<SkippedTail>> {
        let range = self.skip_to_statement_end();
        self.skipped_tail(range)
    }

    /// [`stmt`](Self::stmt) carrying the tail [`skipped_tail`](Self::skipped_tail)
    /// harvested.
    pub(crate) fn stmt_with_tail(
        &mut self,
        kind: StatementKind,
        tail: Option<Box<SkippedTail>>,
    ) -> StmtId {
        let id = self.stmt(kind);
        let stmt = self.stmts.get_mut(id);
        match (stmt.skipped_tail.as_deref_mut(), tail) {
            (Some(dropped), Some(mut tail)) => {
                tail.dropped = std::mem::take(&mut dropped.dropped);
                stmt.skipped_tail = Some(tail);
            }
            (_, tail @ Some(_)) => stmt.skipped_tail = tail,
            _ => {}
        }
        id
    }

    /// Filter the tokens in `[lo, hi)` down to the names worth offering the
    /// semantic pass (KTD5).
    ///
    /// Three rules, in order:
    ///
    /// 1. **Drop index `lo`** — always the keyword that selected the dispatch
    ///    arm. Without this, `PUT v-total.` would harvest `put`.
    /// 2. **Keep only `can_be_identifier` kinds** — deliberately the same broad
    ///    classifier the skip helpers use for their period-vs-field-access test.
    ///    It admits unreserved option keywords (`VALUE`, `FORMAT`, `LABEL`,
    ///    `FRAME`, …) as candidate names. That is accepted, not accidental: ABL
    ///    lexes a user's variable named `value` as `Kind::Value` everywhere, so
    ///    inside a statement whose grammar we do not model the two are genuinely
    ///    indistinguishable. The resolve pass's non-diagnostic lookup is the real
    ///    filter — a harvested keyword suppresses nothing unless a same-named
    ///    variable is actually in scope.
    /// 3. **Drop tokens byte-adjacent to a preceding `.`, `:`, `::` or `/`** —
    ///    adjacency, not mere precedence, mirroring `consume_widget_name`'s
    ///    `next.start != name_end` test. That reduces `table.field` to `table`,
    ///    `obj:attr` to `obj`, `hbuf::field` to `hbuf`, and `/usr/tmp/log.txt`
    ///    to nothing, while keeping
    ///    spaced division operands (`PUT v-total / v-count.`) and the
    ///    statement-leading names inside an `EDITING:` block, which follow a
    ///    terminating period and a space.
    ///
    /// Allocates nothing when the filter keeps nothing, which is the common case
    /// for `PAUSE 1.`-shaped forms.
    #[inline(never)]
    fn harvest_skipped_names(&mut self, lo: usize, hi: usize) -> Vec<Identifier> {
        let mut names: Vec<Identifier> = Vec::new();
        let hi = hi.min(self.tokens.len());
        for i in (lo + 1)..hi {
            let tok = &self.tokens[i];
            if !Self::can_be_identifier(tok.kind) {
                continue;
            }
            let prev = &self.tokens[i - 1];
            if matches!(
                prev.kind,
                Kind::Period | Kind::Colon | Kind::DoubleColon | Kind::Slash
            ) && prev.end == tok.start
            {
                continue;
            }
            let span = tok_span(tok);
            let name = self.names.intern(tok.slice(self.source));
            names.push(Identifier { name, span });
        }
        names
    }

    /// Consume a widget/frame/browse name token.
    ///
    /// A name may be a compound preprop+identifier token pair written adjacent
    /// in source (e.g. `{&tablename}f-builder`).  The original token stream has
    /// these as separate tokens (Preprop then Identifier) with adjacent byte
    /// ranges.  This helper consumes the first part unconditionally, then
    /// continues consuming adjacent parts of the same kind.
    pub(crate) fn consume_widget_name(&mut self) {
        let lo = self.current;
        self.skip_widget_name();
        // The tree holds no widget name here.
        self.note_dropped(lo);
    }

    /// Whether `IN FRAME f`, `IN BROWSE b`, `IN MENU m` or `IN SUB-MENU s` stands
    /// at the cursor. `RUN p IN menu.` names a handle, so a menu needs its name.
    pub(crate) fn at_in_widget_phrase(&self) -> bool {
        if !self.check(Kind::KwIn) {
            return false;
        }
        match self.peek_at(1).kind {
            Kind::Frame | Kind::Browse => true,
            Kind::Menu | Kind::SubMenu => Self::can_be_identifier(self.peek_at(2).kind),
            _ => false,
        }
    }

    /// [`consume_widget_name`](Self::consume_widget_name) without the note
    /// that the words were dropped.
    pub(crate) fn skip_widget_name(&mut self) {
        if self.at_end() {
            return;
        }
        let mut name_end = self.advance().end;
        loop {
            if self.at_end() {
                break;
            }
            let next = self.token_at(self.current);
            if next.start != name_end {
                break;
            }
            if Self::can_be_identifier(next.kind)
                || matches!(next.kind, Kind::Preprop | Kind::IncludeArgReference)
            {
                name_end = self.advance().end;
            } else {
                break;
            }
        }
    }

    /// The token at `index`, or the EOF token when `index` is past the slice,
    /// so no lookahead near the end of a file can index out of bounds.
    #[inline(always)]
    fn token_at(&self, index: usize) -> &Token {
        self.tokens.get(index).unwrap_or(&self.end)
    }

    #[inline(always)]
    pub fn peek(&self) -> &Token {
        debug_assert_eq!(self.cur, *self.token_at(self.current));
        &self.cur
    }

    /// Put the cursor at token `index`, as a rewind does.
    #[inline]
    fn seek(&mut self, index: usize) {
        self.current = index;
        self.cur = *self.token_at(index);
    }

    /// Step past the token at the cursor and the comments after it, and give
    /// that token.
    pub fn advance(&mut self) -> Token {
        let token = self.cur;
        // The cursor stops one past the slice, where every read is `Eof`.
        let mut index = (self.current + 1).min(self.tokens.len());
        let mut next = *self.token_at(index);
        if self.has_comments {
            while next.kind == Kind::Comment {
                index += 1;
                next = *self.token_at(index);
            }
        }
        self.current = index;
        self.cur = next;
        token
    }

    #[inline(always)]
    pub fn check(&self, kind: Kind) -> bool {
        self.peek().kind == kind
    }

    /// Check if the token at `current + offset` has the given kind.
    #[inline]
    fn check_at(&self, offset: usize, kind: Kind) -> bool {
        self.peek_at(offset).kind == kind
    }

    /// Peek at the token `offset` positions ahead of current, or the EOF token.
    /// Comment tokens do not count, so `OUTPUT /* c */ CLOSE` reads as `OUTPUT CLOSE`.
    fn peek_at(&self, offset: usize) -> &Token {
        if self.has_comments && offset > 0 {
            return self.peek_nth_non_comment(offset + 1);
        }
        self.token_at(self.current + offset)
    }

    /// Peek at the nth non-comment token from current (1-based: n=1 is the current token).
    /// Used when the token stream may contain comment tokens between meaningful tokens.
    fn peek_nth_non_comment(&self, n: usize) -> &Token {
        let mut count = 0;
        let mut i = self.current;
        loop {
            let t = self.token_at(i);
            if t.kind != Kind::Comment {
                count += 1;
                if count == n {
                    return t;
                }
            }
            if t.kind == Kind::Eof {
                return t; // guard against running off the end
            }
            i += 1;
        }
    }

    /// Whether the label colon at the 2nd non-comment token ahead is followed by
    /// a block keyword that opens a labelled block (`lbl: DO:`).
    ///
    /// A block keyword written directly against the colon and used like a member
    /// (`o:Do(a)`, `o:For = 1`, `o:Repeat.`) is a member name, not a label.
    fn block_keyword_follows_label_colon(&self) -> bool {
        let colon = self.peek_nth_non_comment(2);
        let keyword = self.peek_nth_non_comment(3);
        matches!(keyword.kind, Kind::Do | Kind::Repeat | Kind::KwFor)
            && !(keyword.start == colon.end
                && matches!(
                    self.peek_nth_non_comment(4).kind,
                    Kind::LeftParen | Kind::Period | Kind::Equals
                ))
    }

    pub fn at_end(&self) -> bool {
        self.check(Kind::Eof)
    }

    /// Checks for a specific kind
    /// If not found, throws a ParseError with a message and span
    /// If available, advances the cursor
    #[inline]
    fn expect_kind(&mut self, kind: Kind, msg: &str) -> ParseResult<()> {
        if !self.check(kind) {
            return Err(self.error_here(msg));
        }
        self.advance();
        Ok(())
    }

    /// True at a `:` that white space or the end of the text follows. It
    /// ends a statement or a block header and reads no attribute or method.
    fn colon_terminates(&self) -> bool {
        let colon = self.peek();
        colon.kind == Kind::Colon
            && self
                .source
                .as_bytes()
                .get(colon.end as usize)
                .is_none_or(u8::is_ascii_whitespace)
    }

    /// Consume the `:` that opens the body of a `DO` or `FOR` block. `head`
    /// is the `DO` keyword or the record name: a colon that touches both `head`
    /// and a word reads that word as an attribute to the compiler. The body is
    /// still parsed, so the form gives one error.
    fn expect_block_colon(&mut self, head: Span, msg: &str) -> ParseResult<()> {
        let colon = *self.peek();
        self.expect_kind(Kind::Colon, msg)?;
        let word = *self.peek();
        if colon.start == head.end
            && word.start == colon.end
            && word
                .slice(self.source)
                .starts_with(|c: char| c.is_alphabetic())
        {
            let partial = self.slice(head.start, word.end);
            let message = format!("Unable to understand after -- \"{partial}\". (247)");
            let span = tok_span(&colon);
            self.record_error(ParseError { message, span });
        }
        Ok(())
    }

    /// Consume a period statement terminator, or silently accept EoF.
    /// ABL allows the final statement in a file to omit the trailing `.`.
    #[inline]
    fn expect_period(&mut self, msg: &str) -> ParseResult<()> {
        if self.check(Kind::Period) {
            self.advance();
            return Ok(());
        }
        if self.at_end() {
            return Ok(());
        }
        Err(self.error_here(msg))
    }

    /// The error `msg` at the current token. Out of line, so that the checks
    /// that call it stay small enough to inline: they pass far more often
    /// than they fail.
    #[cold]
    #[inline(never)]
    fn error_here(&self, msg: &str) -> ParseError {
        // Whatever was expected here, the compiler stops at such a colon.
        let msg = if self.colon_terminates() {
            "Colon followed by white space terminates a statement. (199)"
        } else {
            msg
        };
        ParseError {
            message: msg.to_string(),
            span: self.current_span(),
        }
    }

    /// Consumes a string literal that may carry an ABL translation suffix (`:U`, `:T`, etc.).
    /// After parsing `FORMAT "x(125)":U`, the `"x(125)"` is a `StringLiteral` followed by
    /// `Colon` + `Identifier`. Call this after consuming the FORMAT/LABEL keyword.
    fn skip_format_value(&mut self) {
        if self.check(Kind::StringLiteral) {
            self.advance();
            // Consume optional :U / :T / :6 etc. translation suffix
            if self.check(Kind::Colon) && Self::can_be_identifier(self.peek_at(1).kind) {
                self.advance(); // colon
                self.advance(); // suffix identifier
            }
        } else if self.check(Kind::DateLiteral) {
            // FORMAT 99/99/9999 — the lexer reads the date mask as one date constant
            self.advance();
        } else if self.check(Kind::IntegerLiteral) || self.check(Kind::DecimalLiteral) {
            // FORMAT 9999 or FORMAT 99.99 — numeric format masks
            self.advance();
            // Consume trailing `/` parts. The lexer reads the last three runs of
            // a mask with four or more (`9/99/99/99`) as one date constant.
            while self.check(Kind::Slash) {
                if matches!(
                    self.peek_at(1).kind,
                    Kind::IntegerLiteral | Kind::DecimalLiteral | Kind::DateLiteral
                ) {
                    self.advance(); // consume '/'
                    self.advance(); // consume the number
                } else {
                    break;
                }
            }
        } else if self.check(Kind::Preprop) || self.check(Kind::IncludeArgReference) {
            // FORMAT {&variable} — preprocessor reference used as format string
            self.advance();
        }
    }

    /// Returns true if the given Kind can appear as an identifier.
    ///
    /// ABL is very permissive about using keywords as identifiers. This includes
    /// all callable kinds (functions) plus many statement/option keywords like
    /// BUFFER, TEMP-TABLE, PRIMARY, INITIAL, EXTENT, etc.
    #[inline(always)]
    fn can_be_identifier(kind: Kind) -> bool {
        IDENTIFIER_KINDS[kind as usize]
    }

    /// The rule that [`IDENTIFIER_KINDS`] holds for each kind.
    const fn identifier_kind(kind: Kind) -> bool {
        is_callable_kind(kind)
            || Self::is_general_ident_keyword(kind)
            || Self::is_accepted_name_keyword(kind)
            || Self::is_value_keyword(kind)
            || Self::is_oo_or_type_ident_keyword(kind)
            || Self::is_dataset_or_event_ident_keyword(kind)
            || Self::is_system_handle_ident_keyword(kind)
            || Self::is_method_ident_keyword(kind)
            || Self::is_widget_or_ui_ident_keyword(kind)
    }

    const fn is_general_ident_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Buffer
                | Kind::TempTable
                | Kind::Initial
                | Kind::Extent
                | Kind::Primary
                | Kind::Validate
                | Kind::BeforeTable
                | Kind::WordIndex
                | Kind::Preselect
                | Kind::Format
                | Kind::Label
                | Kind::ColumnLabel
                | Kind::Ascending
                | Kind::Descending
                | Kind::Shared
                | Kind::Global
                // Statement keywords (unreserved, may appear as identifiers)
                | Kind::Variable
                | Kind::Function
                | Kind::Catch
                | Kind::Finally
                | Kind::Stop
                | Kind::Run
                | Kind::Display
                | Kind::Message
                | Kind::Assign
                | Kind::Find
                | Kind::Procedure
                // RETURNS is unreserved; used as field/variable name (e.g. field returns as log)
                | Kind::Returns
                // DB-operation keywords used as OO method names (e.g. model:create(), obj:delete())
                | Kind::Create
                | Kind::Delete
                | Kind::Release
                // Statement keywords that may also appear as identifiers/names
                | Kind::Empty
                | Kind::Form
                | Kind::Put
                | Kind::CopyLob
                | Kind::RawTransfer
                | Kind::OsDir
                | Kind::Update
                // Preprocessor references used as identifiers (e.g. {&table-name}, {&buffer})
                | Kind::Preprop
                | Kind::IncludeReference
                | Kind::IncludeArgReference
                // Unreserved keywords commonly used as variable/field names
                | Kind::Transaction
                | Kind::External
                // SQL keywords that can appear as identifier names (e.g. variable select)
                | Kind::Select
                | Kind::Insert
                | Kind::Field
                // DATABASE appears in qualified class names like Progress.Database.TempTableInfo
                | Kind::Database
                // FILL is a Dataset method name (e.g. Dataset.Fill, Run Dataset.Fill)
                | Kind::Fill
                // COMPILE appears as an ordinary identifier in variable names (e.g. "comp" is a
                // valid variable name even though "comp" is the min abbreviation of COMPILE)
                | Kind::Compile
                | Kind::SystemHelp
                // ENUM is a reserved keyword but appears as a field name in DEFINE TEMP-TABLE (field enum as int)
                | Kind::KwEnum
        )
    }

    /// Keywords that mean something in a statement and that the compiler also
    /// takes as a name (`resources/abl_compiler_names.txt`).
    const fn is_accepted_name_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Append
                | Kind::BlockLevel
                | Kind::ByReference
                | Kind::Contains
                | Kind::CurrentDate
                | Kind::DisableAutoZap
                | Kind::Eq
                | Kind::Ge
                | Kind::Gt
                | Kind::Le
                | Kind::Lt
                | Kind::Matches
                | Kind::Modulo
                | Kind::Ne
                | Kind::NoApply
                | Kind::NoAttrList
                | Kind::NoFocus
                | Kind::Prev
                | Kind::RoutineLevel
                | Kind::SkipDeletedRecord
                | Kind::TableNumber
                | Kind::ThreadSafe
                | Kind::Through
                | Kind::Thru
                | Kind::Throw
                | Kind::ValueChanged
        )
    }

    /// Keywords that are a value with no argument list: the option constants
    /// of a method, `CURSOR` and the handles.
    const fn is_value_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::ActiveForm
                | Kind::Cursor
                | Kind::FindCaseSensitive
                | Kind::FindGlobal
                | Kind::FindNextOccurrence
                | Kind::FindPrevOccurrence
                | Kind::FindSelect
                | Kind::FindWrapAround
                | Kind::FrameCol
                | Kind::FrameRow
                | Kind::FunctionCallType
                | Kind::GetAttrCallType
                | Kind::Mouse
                | Kind::ProcedureCallType
                | Kind::Promsgs
                | Kind::ReadAvailable
                | Kind::ReadExactNum
                | Kind::SaxComplete
                | Kind::SaxParserError
                | Kind::SaxRunning
                | Kind::SaxUninitialized
                | Kind::SaxWriteBegin
                | Kind::SaxWriteComplete
                | Kind::SaxWriteContent
                | Kind::SaxWriteElement
                | Kind::SaxWriteError
                | Kind::SaxWriteIdle
                | Kind::SaxWriteTag
                | Kind::SearchSelf
                | Kind::SearchTarget
                | Kind::SetAttrCallType
                | Kind::TextCursor
        )
    }

    const fn is_oo_or_type_ident_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            // OO-ABL keywords (all unreserved except SET which is already handled)
            Kind::Class
                | Kind::Interface
                | Kind::Inherits
                | Kind::Implements
                | Kind::Method
                | Kind::Constructor
                | Kind::Destructor
                | Kind::Property
                | Kind::Public
                | Kind::Private
                | Kind::Protected
                | Kind::PackagePrivate
                | Kind::PackageProtected
                | Kind::Ordinal
                | Kind::Cdecl
                | Kind::Pascal
                | Kind::Stdcall
                | Kind::Abstract
                | Kind::Final
                | Kind::Override
                | Kind::KwStatic
                | Kind::Void
                | Kind::Get
                // Data type keywords (unreserved)
                | Kind::Integer
                | Kind::Int64
                | Kind::Decimal
                | Kind::Character
                | Kind::Logical
                | Kind::Date
                | Kind::Datetime
                | Kind::DatetimeTz
                | Kind::Handle
                | Kind::Rowid
                | Kind::Recid
                | Kind::Raw
                | Kind::Memptr
                | Kind::Longchar
                | Kind::Clob
                | Kind::Blob
                | Kind::ComHandle
        )
    }

    const fn is_dataset_or_event_ident_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            // Dataset / data-source keywords (unreserved)
            Kind::Dataset
                | Kind::DatasetHandle
                | Kind::DataRelation
                | Kind::DataSource
                | Kind::NamespaceUri
                | Kind::NamespacePrefix
                | Kind::XmlNodeName
                | Kind::XmlNodeType
                | Kind::SerializeName
                | Kind::SerializeHidden
                | Kind::Serializable
                | Kind::NonSerializable
                | Kind::ReferenceOnly
                | Kind::RelationFields
                | Kind::Nested
                | Kind::ForeignKeyHidden
                | Kind::NotActive
                | Kind::Recursive
                | Kind::ParentIdRelation
                | Kind::ParentIdField
                | Kind::ParentFieldsBefore
                | Kind::ParentFieldsAfter
                | Kind::WidgetPool
                | Kind::UseWidgetPool
                | Kind::TableHandle
                | Kind::Bind
                | Kind::ByValue
                | Kind::Query
                | Kind::Reposition
                | Kind::RepositionToRow
                | Kind::RepositionBackward
                // Event system keywords (unreserved)
                | Kind::Publish
                | Kind::Subscribe
                | Kind::Unsubscribe
                | Kind::Anywhere
                | Kind::Event
                | Kind::Signature
                | Kind::RunProcedure
                // ON trigger keywords (unreserved)
                | Kind::Trigger
                | Kind::Triggers
                | Kind::Persistent
                | Kind::Revert
                | Kind::Choose
                | Kind::Endkey
                | Kind::Browse
                // BREAK BY group functions (callable, take a field argument)
                | Kind::FirstOf
                | Kind::LastOf
        )
    }

    const fn is_system_handle_ident_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            // System handles and built-in functions used in expression position
            // FRAME-NAME is a system variable returning the current frame's name
            Kind::FrameName
                | Kind::ThisProcedure
                | Kind::KwSelf
                | Kind::ThisObject
                | Kind::FileInfo
                | Kind::CanDo
                | Kind::Entry
                | Kind::NumEntries
                | Kind::Index
                | Kind::Yes
                | Kind::Session
                | Kind::ErrorStatus
                | Kind::Value
                | Kind::Locked
                | Kind::NoLock
                | Kind::Parameter
                | Kind::Table
                // System handle keywords (property access via ':')
                | Kind::SecurityPolicy
                | Kind::Propath
                // System handles usable in expression position (#58 seed set)
                | Kind::AuditControl
                | Kind::AuditPolicy
                | Kind::DefaultWindow
                | Kind::Clipboard
                | Kind::Compiler
                | Kind::Debugger
                | Kind::Profiler
                | Kind::LogManager
                | Kind::RcodeInformation
                | Kind::CodebaseLocator
                // CURRENT-LANGUAGE is a system variable used in expression context
                | Kind::CurrentLanguage
                // CURRENT-WINDOW is a system handle used as RHS in assignments (e.g. {&WINDOW-NAME} = CURRENT-WINDOW.)
                | Kind::CurrentWindow
                // FRAME-VALUE is an ABL built-in used in expression context (e.g. frame-value = "")
                | Kind::FrameValue
                // DBNAME is an ABL built-in function (returns the connected database name)
                | Kind::Dbname
                // TERMINAL is a system handle/variable (e.g. OUTPUT TO TERMINAL, v = terminal)
                | Kind::Terminal
                // GO-PENDING is a system variable (logical, true if GO key triggered)
                | Kind::GoPending
                // SCREEN-LINES is an ABL system variable (number of screen rows)
                | Kind::ScreenLines
        )
    }

    const fn is_method_ident_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            // Handle attribute/method names (used after ':' in postfix access)
            Kind::Available
                | Kind::QueryOffEnd
                // Iterator method names (e.g. iter:Next(), list:ListIterator())
                | Kind::Next
                // Lock/query option keywords passed as method arguments (e.g. GET-FIRST(NO-LOCK,NO-WAIT))
                | Kind::NoWait
                | Kind::ShareLock
                | Kind::ExclusiveLock
                // Object method names that are also reserved keywords
                // (e.g. dataset:clear(), query:query-close(), table:buffer-copy())
                | Kind::Clear
                | Kind::QueryClose
                | Kind::RepositionToRowid
                | Kind::RepositionForward
                | Kind::BufferCopy
                | Kind::BufferCompare
                | Kind::GetBufferHandle
                | Kind::Disconnect
                // JSON/socket/IO method names used as object methods
                | Kind::Add
                | Kind::Write
                | Kind::Save
                | Kind::Open
                | Kind::Close
                | Kind::Set
                // ABL dynamic invocation built-ins (usable in expression position)
                | Kind::DynamicEnum
                | Kind::DynamicInvoke
                // Memory manipulation functions (usable in assignment LHS / expression position)
                | Kind::PutByte
                | Kind::GetByte
                | Kind::GetCodepage
                | Kind::GetCodepages
                // Handle attribute names (e.g. builder:Library)
                | Kind::Library
                // CONNECT is a statement keyword but also used as an OO method name (e.g. hwsdl:CONNECT(...))
                | Kind::Connect
                // KEYS is a buffer/table attribute used as method name (e.g. b-table:keys)
                | Kind::Keys
                // AMBIGUOUS is a buffer attribute (e.g. hdbSource:Ambiguous)
                | Kind::Ambiguous
                // SEEK is an ABL built-in function (returns current stream position)
                | Kind::Seek
                // OVERLAY is an ABL built-in that can appear as lvalue in ASSIGN (e.g. OVERLAY(s,1,3) = "abc")
                | Kind::Overlay
                // READ-EXACT-NUM is a socket read mode constant
                | Kind::ReadExactNum
                // BIG-ENDIAN / LITTLE-ENDIAN / HOST-BYTE-ORDER are byte-order constants
                | Kind::BigEndian
                | Kind::LittleEndian
                | Kind::HostByteOrder
                // XREF / XREF-XML are COMPILE statement options used as member names (e.g. compile.xref)
                | Kind::Xref
                | Kind::XrefXml
        )
    }

    const fn is_widget_or_ui_ident_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            // Frame/widget attribute names (e.g. frame hdr:page-top = false.)
            Kind::PageTop
                | Kind::Blank
                // Frame handle attributes used as identifier names (e.g. frame-file, frame-field)
                | Kind::FrameFile
                | Kind::FrameField
                | Kind::FrameIndex
                // Aggregate phrase words and COPY-LOB's FILE (unreserved)
                | Kind::File
                | Kind::Total
                | Kind::Count
                | Kind::Average
                | Kind::Maximum
                | Kind::Minimum
                | Kind::SubTotal
                | Kind::SubCount
                | Kind::SubAverage
                | Kind::SubMaximum
                | Kind::SubMinimum
                // The PRINTER target of OUTPUT TO (unreserved)
                | Kind::Printer
                // Dynamic-object and widget type keywords of CREATE (unreserved)
                | Kind::Object
                | Kind::Widget
                | Kind::BufferName
                | Kind::XDocument
                | Kind::XNoderef
                | Kind::SaxReader
                | Kind::SaxWriter
                | Kind::SaxAttributes
                | Kind::Socket
                | Kind::ServerSocket
                | Kind::Server
                | Kind::SoapHeader
                | Kind::SoapHeaderEntryref
                | Kind::ClientPrincipal
                | Kind::Button
                | Kind::ComboBox
                | Kind::ControlFrame
                | Kind::DialogBox
                | Kind::Editor
                | Kind::FillIn
                | Kind::Image
                | Kind::Menu
                | Kind::MenuItem
                | Kind::RadioSet
                | Kind::SelectionList
                | Kind::Slider
                | Kind::SubMenu
                | Kind::ToggleBox
                // Widget/data keywords commonly used as class/type name components
                | Kind::Text
                | Kind::Rectangle
                | Kind::Size
                // Format-phrase item options (unreserved; stay valid names)
                | Kind::SizeChars
                | Kind::SizePixels
                | Kind::Row
                | Kind::Column
                | Kind::Bgcolor
                | Kind::Fgcolor
                | Kind::NoTabStop
                // UI/display keywords used as procedure/method names or frame attribute names
                | Kind::Header
                // Frame and Browse can appear as attribute names after ':' (e.g. frame1:frame)
                // and are also used as qualifier keywords in expression position
                | Kind::Frame
                // LAST-EVENT is a system handle used as an object (e.g. last-event:label)
                | Kind::LastEvent
                // Handle attribute names used as member names after ':' (e.g. htable:BUFFER-FIELD(j):HELP)
                | Kind::Help
                // TITLE is a widget attribute name (e.g. h-browse:title)
                | Kind::Title
                // ACTIVE-WINDOW is a system handle used as widget name in ON triggers (e.g. ON HELP OF ACTIVE-WINDOW)
                | Kind::ActiveWindow
                // FOCUS is a system handle for the currently focused widget (used in expression context)
                | Kind::Focus
                // WINDOW is a system object attribute name (e.g. lframes:window)
                | Kind::Window
                // Widget attribute names that are also ABL keywords (e.g. widget:font, widget:skip)
                | Kind::Font
                | Kind::Skip
        )
    }

    /// Returns true if the given Kind is valid as the member/method name
    /// following a postfix `:` (e.g. `obj:foo()`, `list:Current`,
    /// `list:Contains(x)`).
    ///
    /// This extends `can_be_identifier` with reserved keywords that ABL class
    /// libraries legitimately use as method/property names. The list is
    /// deliberately targeted (not every keyword) — block-delimiter contexts
    /// like `CASE x: WHEN ...` must still break out of the postfix loop, so
    /// we cannot accept `WHEN`, `END`, `OTHERWISE`, etc. here.
    fn can_be_member_name(kind: Kind) -> bool {
        Self::can_be_identifier(kind)
            || matches!(
                kind,
                Kind::Begins | Kind::Contains | Kind::Matches | Kind::Current | Kind::Null
            )
    }

    /// Whether the token at `index` can name a member after a `:` or `::` that
    /// ended at `colon_end`.
    ///
    /// A colon followed by whitespace ends a block header (`CASE x: WHEN ...`),
    /// so only the targeted `can_be_member_name` kinds may follow one with a gap.
    /// A word written directly against the colon is a member name whatever
    /// keyword it spells (`o:Fetch(a)`, `JsonDataType:NULL`), as long as what
    /// comes after it can follow a member: `CASE x:WHEN 1` still ends the header.
    fn is_member_name(&self, index: usize, colon_end: u32) -> bool {
        let token = self.token_at(index);
        Self::can_be_member_name(token.kind)
            || (token.start == colon_end
                && token
                    .slice(self.source)
                    .bytes()
                    .next()
                    .is_some_and(|b| b.is_ascii_alphabetic() || b == b'_')
                && Self::can_follow_member(self.next_non_comment_after(index).kind))
    }

    /// Whether a token of `kind` can come directly after a member access or a
    /// method call in an expression or a statement.
    fn can_follow_member(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::LeftParen
                | Kind::RightParen
                | Kind::Colon
                | Kind::DoubleColon
                | Kind::Equals
                | Kind::PlusEquals
                | Kind::MinusEquals
                | Kind::StarEquals
                | Kind::SlashEquals
                | Kind::Period
                | Kind::Comma
                | Kind::LeftBracket
                | Kind::RightBracket
                | Kind::Plus
                | Kind::Minus
                | Kind::Star
                | Kind::Slash
                | Kind::At
                | Kind::LessThan
                | Kind::GreaterThan
                | Kind::LessThanOrEqual
                | Kind::GreaterThanOrEqual
                | Kind::NotEqual
                | Kind::Eq
                | Kind::Ne
                | Kind::Lt
                | Kind::Le
                | Kind::Gt
                | Kind::Ge
                | Kind::Begins
                | Kind::Matches
                | Kind::Contains
                | Kind::Modulo
                | Kind::And
                | Kind::Or
                | Kind::Then
                | Kind::KwElse
                | Kind::Format
                | Kind::Label
                | Kind::ColumnLabel
                | Kind::NoError
                | Kind::ViewAs
                | Kind::With
                | Kind::KwIn
                | Kind::To
                | Kind::By
                | Kind::Descending
                | Kind::KwAs
                | Kind::Of
                | Kind::Eof
        )
    }

    /// The first non-comment token after `index`, or the EOF token.
    fn next_non_comment_after(&self, index: usize) -> &Token {
        let mut i = index + 1;
        while self.token_at(i).kind == Kind::Comment {
            i += 1;
        }
        self.token_at(i)
    }

    /// Returns true if the given Kind is "word-like" — an identifier, keyword, or
    /// similar token that can appear as a component in a procedure file path.
    /// This is deliberately broader than `can_be_identifier`: it includes reserved
    /// keywords like DO, IF, FOR etc., which are valid directory or file name parts.
    fn is_word_kind(kind: Kind) -> bool {
        !matches!(
            kind,
            Kind::Slash
                | Kind::Star
                | Kind::Add
                | Kind::Minus
                | Kind::Equals
                | Kind::Period
                | Kind::Comma
                | Kind::LeftParen
                | Kind::RightParen
                | Kind::LeftBracket
                | Kind::RightBracket
                | Kind::Colon
                | Kind::IntegerLiteral
                | Kind::DecimalLiteral
                | Kind::DateLiteral
                | Kind::StringLiteral
                | Kind::KwTrue
                | Kind::KwFalse
                | Kind::Question
                | Kind::Eof
                | Kind::Invalid
                // Comments are never "word-like" — parse_class_qualified_name() uses
                // raw next_idx arithmetic (bypassing skip_comments) and must not
                // treat a trailing comment as a continuation of the class name.
                | Kind::Comment
        )
    }

    /// Whether `token` is a word as written that can name a class. A `{...}`
    /// reference is none: it can stand for a primitive type or for nothing.
    fn is_written_class_word(&self, token: &Token) -> bool {
        self.is_class_word(token) && self.source.as_bytes().get(token.start as usize) != Some(&b'{')
    }

    /// Whether `token` can stand in a class name. Some words lex as
    /// punctuation or as a literal (`add`, `colon`, `true`).
    fn is_class_word(&self, token: &Token) -> bool {
        token.kind == Kind::Identifier
            || self
                .source
                .as_bytes()
                .get(token.start as usize)
                .is_some_and(u8::is_ascii_alphabetic)
            || (Self::is_word_kind(token.kind) && token.kind != Kind::LessThan)
    }

    /// Returns true if the given Kind is a data type keyword.
    fn is_data_type_kind(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Integer
                | Kind::Int64
                | Kind::Decimal
                | Kind::Character
                | Kind::Logical
                | Kind::Date
                | Kind::Datetime
                | Kind::DatetimeTz
                | Kind::Handle
                | Kind::Rowid
                | Kind::Recid
                | Kind::Raw
                | Kind::Memptr
                | Kind::Longchar
                | Kind::Clob
                | Kind::Blob
                | Kind::ComHandle
        )
    }

    /// Parses a potentially dot-qualified identifier like `Customer.CustNum` or `db.table.field`.
    ///
    /// Used for LIKE references where the source is a qualified field name.
    /// Returns a single Identifier whose name contains dots (e.g., "Customer.CustNum").
    fn parse_qualified_identifier(&mut self) -> ParseResult<Identifier> {
        let first = self.parse_identifier()?;
        let start = first.span.start;
        let mut end = first.span.end;
        let mut joined: Option<String> = None;

        while self.check(Kind::Period) && self.period_is_field_access() {
            self.advance(); // consume '.'
            let next = self.advance();
            let buf = joined.get_or_insert_with(|| self.names.get(first.name).to_owned());
            buf.push('.');
            buf.push_str(&self.identifier_source(next.start, next.end));
            end = next.end;
        }

        let name = match joined {
            Some(buf) => self.intern(&buf),
            None => first.name,
        };
        Ok(Identifier {
            span: Span { start, end },
            name,
        })
    }

    /// A class name written as a string (`"ap.Base"`, `'ap.Base':U`), which
    /// the compiler accepts where a type is expected. The name is the text
    /// between the quotes, and the span covers that text.
    fn parse_quoted_class_name(&mut self) -> Option<Identifier> {
        let token = self.peek();
        if token.kind != Kind::StringLiteral {
            return None;
        }
        let span = quoted_name_span(self.source, token.start, token.end)?;
        self.advance();
        let name = self.intern(&self.source[span.start as usize..span.end as usize]);
        Some(Identifier { span, name })
    }

    /// Parses a dot-qualified class name where namespace components may be reserved keywords.
    ///
    /// ABL class files live in directories whose names often match reserved keywords
    /// (e.g. the `do/` module produces class names like `do.widgetobj`).
    /// Unlike `parse_qualified_identifier()`, this accepts any word-like token as the
    /// first component (via `is_word_kind()`), not just `can_be_identifier()` tokens.
    fn parse_class_qualified_name(&mut self) -> ParseResult<Identifier> {
        if let Some(name) = self.parse_quoted_class_name() {
            return Ok(name);
        }
        if !self.is_class_word(self.peek()) {
            return Err(ParseError {
                message: "Expected class name".to_string(),
                span: self.current_span(),
            });
        }
        let start_tok = self.advance();
        let start = start_tok.start;
        let mut end = start_tok.end;
        let first_name = self.intern_ident(start_tok.start, start_tok.end);
        let mut joined: Option<String> = None;

        while self.check(Kind::Period) && self.word_touches_period() {
            self.advance(); // consume '.'
            let next = self.advance();
            let buf = joined.get_or_insert_with(|| self.names.get(first_name).to_owned());
            buf.push('.');
            buf.push_str(&self.identifier_source(next.start, next.end));
            end = next.end;
        }

        let name = match joined {
            Some(buf) => self.intern(&buf),
            None => first_name,
        };
        Ok(Identifier {
            span: Span { start, end },
            name,
        })
    }

    /// Parses an Identifier, handling compound preprop names like:
    /// - `{&prefix}suffix`  (preprop directly followed by identifier)
    /// - `prefix{&suffix}`  (identifier directly followed by preprop)
    /// - `{&a}b{&c}`        (multi-part chains via direct adjacency)
    ///
    /// Requires no whitespace between parts to avoid consuming operators.
    fn parse_identifier(&mut self) -> ParseResult<Identifier> {
        let start_ok = Self::can_be_identifier(self.peek().kind);
        self.parse_name(start_ok)
    }

    /// A name that declares a method or procedure. Reserved keywords are valid
    /// here (`METHOD View(...)`, `PROCEDURE check:`), and so is `Add`, which is
    /// an identifier kind but not word-like. Procedure names may also start
    /// with a digit (`PROCEDURE 128_set_width:`).
    fn parse_declared_name(&mut self, digit_first: bool) -> ParseResult<Identifier> {
        let kind = self.peek().kind;
        let start_ok = Self::is_word_kind(kind)
            || Self::can_be_identifier(kind)
            || (digit_first && self.digit_first_name_ahead());
        self.parse_name(start_ok)
    }

    /// A stream name: an identifier, or a digit-first name (`2dstream`).
    fn parse_stream_name(&mut self) -> ParseResult<Identifier> {
        let start_ok = Self::can_be_identifier(self.peek().kind) || self.digit_first_name_ahead();
        self.parse_name(start_ok)
    }

    /// An integer directly followed by a name part, as the lexer splits
    /// `2dstream` into `2` and `dstream`. A bare number is not a name.
    fn digit_first_name_ahead(&self) -> bool {
        let first = self.peek();
        let next = self.peek_at(1);
        first.kind == Kind::IntegerLiteral
            && next.start == first.end
            && Self::can_be_identifier(next.kind)
    }

    fn parse_name(&mut self, start_ok: bool) -> ParseResult<Identifier> {
        if !start_ok {
            return Err(ParseError {
                message: "Expected identifier".to_string(),
                span: self.current_span(),
            });
        }
        let token = self.advance();
        let start = token.start;
        let mut end = token.end;

        // Extend with directly-adjacent Preprop or identifier parts.
        // Also handle adjacent Minus tokens so that compound names like
        // `b-{&preproc}-suffix` (where the lexer splits on `{`) are
        // consumed as a single identifier.
        loop {
            let next = self.token_at(self.current);
            if next.start != end {
                break;
            }
            if next.kind == Kind::Preprop
                || next.kind == Kind::IncludeArgReference
                || Self::can_be_identifier(next.kind)
            {
                end = self.advance().end;
            } else if next.kind == Kind::Minus {
                // Adjacent hyphen: part of a compound name like b-{&preproc}-suffix.
                // Only consume the '-' if a word-like token follows directly, so that
                // arithmetic like `{&x} - value` (spaced) is unaffected.
                // Use is_word_kind() for the suffix so keyword-named parts (e.g.
                // `-control`, `-table`) are accepted as name components.
                let minus_end = next.end;
                let after_idx = self.current + 1;
                let after_ok = self
                    .tokens
                    .get(after_idx)
                    .is_some_and(|a| a.start == minus_end && Self::is_word_kind(a.kind));
                if after_ok {
                    self.advance(); // consume '-'
                    end = self.advance().end; // consume word
                } else {
                    break;
                }
            } else {
                break;
            }
        }

        Ok(Identifier {
            span: Span { start, end },
            name: self.intern_ident(start, end),
        })
    }

    /// ABL on UNIX accepts backslash as an alternative escape character. The
    /// token span stays on the authored bytes, while semantic identity uses the
    /// spelling the compiler sees after escape removal.
    fn identifier_source(&self, start: u32, end: u32) -> String {
        oxabl_lexer::normalize_identifier(self.slice(start, end)).into_owned()
    }

    fn current_span(&self) -> Span {
        tok_span(self.peek())
    }

    /// Byte end offset of the most recently consumed non-comment token (KTD3).
    ///
    /// Used to compute span `hi`. `advance()` skips trailing comments, so
    /// `self.current - 1` may point at a comment token between statements;
    /// this scans backward past any such comments so a statement/expression
    /// span never absorbs a trailing comment. Returns `0` if nothing has been
    /// consumed (only reachable before any dispatch token).
    fn prev_end(&self) -> u32 {
        let mut i = self.current.min(self.tokens.len());
        while i > 0 {
            i -= 1;
            if self.tokens[i].kind != Kind::Comment {
                return self.tokens[i].end;
            }
        }
        0
    }

    /// Kind of the last consumed token that is not a comment.
    fn prev_token_kind(&self) -> Option<Kind> {
        self.tokens[..self.current.min(self.tokens.len())]
            .iter()
            .rev()
            .map(|t| t.kind)
            .find(|k| *k != Kind::Comment)
    }

    /// Parse an optional access modifier (PUBLIC, PRIVATE, PROTECTED, PACKAGE-PRIVATE).
    /// Returns None if the current token is not an access modifier.
    fn parse_access_modifier(&mut self) -> Option<AccessModifier> {
        match self.peek().kind {
            Kind::Public => {
                self.advance();
                Some(AccessModifier::Public)
            }
            Kind::Private => {
                self.advance();
                Some(AccessModifier::Private)
            }
            Kind::Protected => {
                self.advance();
                Some(AccessModifier::Protected)
            }
            Kind::PackagePrivate => {
                self.advance();
                Some(AccessModifier::PackagePrivate)
            }
            Kind::PackageProtected => {
                self.advance();
                Some(AccessModifier::PackageProtected)
            }
            _ => None,
        }
    }

    /// A parameter statement that spans from `start` to the last consumed token.
    fn param_stmt(&mut self, start: u32, kind: StatementKind) -> StmtId {
        let id = self.stmt(kind);
        let end = self.prev_end();
        self.stmts.get_mut(id).span = Span { start, end };
        id
    }

    /// Parse a parenthesized parameter list for METHOD/CONSTRUCTOR/FUNCTION.
    ///
    /// `(INPUT x AS INTEGER, OUTPUT y AS CHARACTER)`
    ///
    /// Each parameter becomes a `DefineParameter` statement that spans the
    /// parameter, from its direction to its last token.
    fn parse_parenthesized_params(&mut self) -> ParseResult<StmtList> {
        let params = self.parse_parenthesized_param_ids()?;
        Ok(self.push_stmt_list(&params))
    }

    /// [`parse_parenthesized_params`](Self::parse_parenthesized_params), leaving
    /// the ids with the caller, who may put them in a larger list.
    fn parse_parenthesized_param_ids(&mut self) -> ParseResult<ParamIds> {
        self.expect_kind(Kind::LeftParen, "Expected '(' for parameter list")?;
        // A local list, not the scratch stack: a `?` below must not leave ids on it.
        let mut params = ParamIds::new();

        if !self.check(Kind::RightParen) {
            loop {
                if let Some(stmt) = self.parse_one_parenthesized_param(params.len())? {
                    params.push(stmt);
                }
                if !self.check(Kind::Comma) {
                    break;
                }
                // consume comma
                self.advance();
            }
        }

        self.expect_kind(Kind::RightParen, "Expected ')'")?;
        Ok(params)
    }

    fn parse_one_parenthesized_param(&mut self, index: usize) -> ParseResult<Option<StmtId>> {
        // Include file references (e.g. {inc/func-defs.i}) expand to
        // a set of parameters at preprocessing time — skip them as a unit.
        if self.check(Kind::IncludeReference) {
            self.advance();
            return Ok(None);
        }

        let param_start = self.current_span().start;
        let direction = self.parse_param_direction();

        // Include reference after direction keyword (e.g. INPUT {inc/func-defs.i})
        // expands to one or more parameters at preprocessing time — skip as a unit.
        if self.check(Kind::IncludeReference) {
            self.advance();
            return Ok(None);
        }

        let param_type = match self.peek().kind {
            // TABLE [FOR] <name> [APPEND] [BIND] [BY-VALUE] [BY-REFERENCE]
            Kind::Table => self.parse_handle_param_type(HandleParamKind::Table, true)?,
            // DATASET <name> [APPEND] [BIND] [BY-VALUE] — dataset parameter (no AS/LIKE)
            Kind::Dataset => self.parse_handle_param_type(HandleParamKind::Dataset, false)?,
            // DATASET-HANDLE <name> [APPEND] [BIND] [BY-VALUE] — dataset handle parameter (no AS/LIKE)
            Kind::DatasetHandle => {
                self.parse_handle_param_type(HandleParamKind::DatasetHandle, false)?
            }
            // TABLE-HANDLE <name> [APPEND] [BIND] [BY-VALUE] — table handle parameter (no AS/LIKE)
            Kind::TableHandle => {
                self.parse_handle_param_type(HandleParamKind::TableHandle, false)?
            }
            // BUFFER <buf-name> FOR <table-name> — buffer parameter (no AS/LIKE)
            Kind::Buffer => self.parse_buffer_param_type()?,
            _ if self.looks_like_type_only_param() => self.parse_type_only_param_type(index)?,
            _ => self.parse_named_var_param_type()?,
        };
        Ok(Some(self.param_stmt(
            param_start,
            StatementKind::DefineParameter {
                direction,
                param_type,
            },
        )))
    }

    fn parse_param_direction(&mut self) -> ParameterDirection {
        match self.peek().kind {
            Kind::Output => {
                self.advance();
                ParameterDirection::Output
            }
            Kind::InputOutput => {
                self.advance();
                ParameterDirection::InputOutput
            }
            Kind::Input => {
                self.advance();
                ParameterDirection::Input
            }
            _ => ParameterDirection::Input,
        }
    }

    fn parse_handle_param_type(
        &mut self,
        kind: HandleParamKind,
        allow_for: bool,
    ) -> ParseResult<ParameterType> {
        self.advance(); // consume TABLE / DATASET / DATASET-HANDLE / TABLE-HANDLE
        // Optional FOR keyword: TABLE FOR ttablename passes by reference
        if allow_for && self.check(Kind::KwFor) {
            self.advance();
        }
        let name = self.parse_identifier()?;
        // Consume optional passing modifiers
        while matches!(
            self.peek().kind,
            Kind::Append | Kind::Bind | Kind::ByValue | Kind::ByReference
        ) {
            self.advance();
        }
        Ok(ParameterType::Handle {
            kind,
            name,
            passing: HandlePassingOptions::default(),
        })
    }

    fn parse_buffer_param_type(&mut self) -> ParseResult<ParameterType> {
        self.advance(); // consume BUFFER
        // buffer name
        let name = self.parse_identifier()?;
        let mut target = name;
        if self.check(Kind::KwFor) {
            self.advance(); // consume FOR
            // FOR TEMP-TABLE tt is the explicit spelling of FOR tt.
            if self.check(Kind::TempTable) {
                self.advance();
            }
            if let Ok(table) = self.parse_qualified_identifier() {
                target = table;
            }
        }
        Ok(ParameterType::Buffer { name, target })
    }

    fn parse_type_only_param_type(&mut self, index: usize) -> ParseResult<ParameterType> {
        // Type-only (unnamed) parameter — legal in FUNCTION prototypes:
        //   (INPUT CHARACTER) FORWARD.
        //   (CHARACTER, INTEGER) IN SUPER.
        //   (INPUT CLASS Progress.Lang.Object) FORWARD.
        // Named form keeps requiring AS/LIKE: (INPUT x AS CHARACTER).
        let type_start = self.current_span().start;
        let data_type = self.parse_data_type()?;
        let extent = self.parse_extent_clause();
        let no_undo = self.consume_if(Kind::NoUndo);
        // Synthetic name keeps the AST well-formed; prototypes discard
        // these statements, and named definitions never use this arm.
        let name = Identifier {
            name: self.intern(&format!("${index}")),
            span: Span {
                start: type_start,
                end: self.prev_end(),
            },
        };
        Ok(ParameterType::Variable {
            name,
            type_source: TypeSource::Explicit(data_type),
            no_undo,
            extent,
        })
    }

    fn parse_named_var_param_type(&mut self) -> ParseResult<ParameterType> {
        let name = self.parse_identifier()?;
        let (type_source, mut extent) = self.parse_type_source_with_extent()?;
        if matches!(type_source, TypeSource::Like { .. }) {
            extent = self.parse_extent_clause();
        }
        let no_undo = self.consume_if(Kind::NoUndo);
        Ok(ParameterType::Variable {
            name,
            type_source,
            no_undo,
            extent,
        })
    }

    fn consume_if(&mut self, kind: Kind) -> bool {
        if self.check(kind) {
            self.advance();
            true
        } else {
            false
        }
    }

    /// True when the next tokens are a type-only (unnamed) parameter rather than
    /// `name AS/LIKE type`. Used for FUNCTION prototype signatures where ABL
    /// permits omitting the parameter name (#68 PARSE001 follow-up).
    fn looks_like_type_only_param(&self) -> bool {
        let k = self.peek().kind;
        // CLASS Foo / Progress.Lang… always introduce a type, never a param name.
        if matches!(k, Kind::Class | Kind::Progress) {
            return true;
        }
        // Primitive type keywords and bare identifiers: type-only unless the
        // next token is AS/LIKE (then the current token is the parameter name).
        // A following `.` is a class path (`forms.sample`) — also type-only.
        if Self::is_primitive_data_type_kind(k) || Self::can_be_identifier(k) {
            let next = self.peek_nth_non_comment(2);
            if next.kind == Kind::Period {
                return true;
            }
            if next.kind == Kind::KwAs || next.kind == Kind::Like {
                return false;
            }
            return true;
        }
        // Any other word before the end of a parameter is a class.
        !matches!(k, Kind::KwAs | Kind::Like)
            && self.is_written_class_word(self.peek())
            && matches!(
                self.peek_nth_non_comment(2).kind,
                Kind::Comma | Kind::RightParen
            )
    }

    /// Built-in data type keyword kinds recognized by [`Self::parse_data_type`].
    fn is_primitive_data_type_kind(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Integer
                | Kind::Int64
                | Kind::Decimal
                | Kind::Character
                | Kind::Logical
                | Kind::Date
                | Kind::Datetime
                | Kind::DatetimeTz
                | Kind::Handle
                | Kind::Rowid
                | Kind::Recid
                | Kind::Raw
                | Kind::Memptr
                | Kind::Longchar
                | Kind::Clob
                | Kind::Blob
                | Kind::ComHandle
                | Kind::KwIn // "in" abbreviates integer
        )
    }

    /// Parse `AS type | LIKE field` for DEFINE VARIABLE and DEFINE PARAMETER contexts.
    /// Consumes the `AS` or `LIKE` keyword and the following type/identifier.
    fn parse_type_source(&mut self) -> ParseResult<TypeSource> {
        self.parse_type_source_with_extent()
            .map(|(source, _)| source)
    }

    /// Like [`Self::parse_type_source`], also returning the `EXTENT` clause
    /// that follows an `AS` type.
    fn parse_type_source_with_extent(
        &mut self,
    ) -> ParseResult<(TypeSource, Option<ParameterExtent>)> {
        if self.check(Kind::Like) {
            self.advance(); // consume LIKE
            let source = self.parse_qualified_identifier()?;
            // Consume optional array subscript: LIKE table.field[n]
            if self.check(Kind::LeftBracket) {
                self.advance(); // consume '['
                self.parse_expression_dropped();
                if self.check(Kind::RightBracket) {
                    self.advance();
                }
            }
            Ok((TypeSource::Like { source }, None))
        } else {
            self.expect_kind(Kind::KwAs, "Expected AS or LIKE")?;
            let data_type = self.parse_data_type()?;
            let extent = self.parse_extent_clause();
            Ok((TypeSource::Explicit(data_type), extent))
        }
    }

    /// Consume an optional `EXTENT [n]` clause (`AS CHAR EXTENT 2`,
    /// `AS HANDLE EXTENT {&N}`).
    fn parse_extent_clause(&mut self) -> Option<ParameterExtent> {
        if !self.check(Kind::Extent) {
            return None;
        }
        self.advance();
        let tok = *self.peek();
        let span = tok_span(&tok);
        match tok.kind {
            Kind::IntegerLiteral => {
                self.advance();
                Some(
                    tok.slice(self.source)
                        .parse::<u32>()
                        .map_or(ParameterExtent::Unresolved(span), ParameterExtent::Fixed),
                )
            }
            Kind::Preprop | Kind::IncludeArgReference => {
                self.advance();
                Some(ParameterExtent::Unresolved(span))
            }
            _ => Some(ParameterExtent::Indeterminate),
        }
    }

    /// If the current token is `<`, consume tokens through the matching `>`,
    /// balancing nested `<...>` pairs, and return the class names written
    /// between them. Used after class-name parsing in data type position so
    /// generic class types like `List<String>` or `Map<String, List<Integer>>`
    /// parse. A built-in type argument such as `INT64` names no class and is
    /// skipped.
    ///
    /// An unclosed `<` stops at a statement terminator or an unbalanced `)`,
    /// records a parse error there and yields no type arguments.
    fn parse_generic_type_args(&mut self) -> TypeArguments {
        self.parse_generic_type_args_inner()
            .unwrap_or_else(|| TypeArguments(Vec::new()))
    }

    /// `None` when the `<` never closes; the error is already recorded.
    fn parse_generic_type_args_inner(&mut self) -> Option<TypeArguments> {
        let mut args = Vec::new();
        if !self.check(Kind::LessThan) {
            return Some(TypeArguments(args));
        }
        self.advance(); // consume `<`
        loop {
            if self.at_end() || self.at_generic_stop() {
                self.record_error(ParseError {
                    message: "Unclosed '<' in generic type arguments".to_string(),
                    span: self.current_span(),
                });
                return None;
            }
            match self.peek().kind {
                Kind::GreaterThan => {
                    self.advance();
                    return Some(TypeArguments(args));
                }
                Kind::LessThan => {
                    // A `<` with no name before it: balance it and drop it.
                    self.nested_generic_type_args()?;
                }
                kind if self.starts_type_argument(kind) => {
                    if let Ok(name) = self.parse_class_qualified_name() {
                        let arguments = self.nested_generic_type_args()?;
                        args.push(TypeArgument { name, arguments });
                    }
                }
                _ => {
                    self.advance();
                }
            }
        }
    }

    /// [`parse_generic_type_args_inner`](Self::parse_generic_type_args_inner)
    /// one nesting level deeper; `None` with the error recorded past
    /// [`MAX_NESTING`](Self::MAX_NESTING).
    fn nested_generic_type_args(&mut self) -> Option<TypeArguments> {
        match self.nested(|parser| Ok(parser.parse_generic_type_args_inner())) {
            Ok(arguments) => arguments,
            Err(err) => {
                self.record_error(err);
                None
            }
        }
    }

    /// Whether the cursor is on a statement terminator (`.` or `:` followed by
    /// whitespace or the end of input) or a `)`, neither of which can occur
    /// inside type arguments.
    fn at_generic_stop(&self) -> bool {
        let token = self.peek();
        match token.kind {
            Kind::RightParen => true,
            Kind::Period | Kind::Colon => self
                .tokens
                .get(self.current + 1)
                .is_none_or(|next| next.start > token.end),
            _ => false,
        }
    }

    /// Whether the token of `kind` at the cursor starts a class name in a type
    /// argument list. `CLASS` before a name is not part of it.
    fn starts_type_argument(&self, kind: Kind) -> bool {
        let qualified = || self.peek_at(1).kind == Kind::Period;
        match kind {
            Kind::LessThan | Kind::GreaterThan => false,
            Kind::Class => qualified(),
            _ if Self::is_data_type_kind(kind) => false,
            _ => self.is_class_word(self.peek()),
        }
    }

    /// Whether a `METHOD` declaration anywhere in the token stream names a word
    /// of this `kind`. A statement keyword used as a method name keeps its keyword
    /// kind, so the declared name is matched by kind, not by spelling.
    fn declares_method_named(&mut self, kind: Kind) -> bool {
        let declared = self.method_name_kinds().contains(&kind);
        self.note_method_word(kind, declared);
        declared
    }

    /// The token kinds of the method names that the token stream declares.
    fn method_name_kinds(&mut self) -> &[Kind] {
        let tokens = self.tokens;
        self.method_name_kinds.get_or_insert_with(|| {
            let mut kinds = Vec::new();
            let methods = tokens.iter().enumerate();
            for (i, _) in methods.filter(|(_, token)| token.kind == Kind::Method) {
                // `END METHOD` declares nothing.
                if i > 0 && tokens[i - 1].kind == Kind::End {
                    continue;
                }
                // The name is the word before the parameter list; a member
                // access `o:Method(` has the paren straight after the keyword.
                let name = tokens[i + 1..]
                    .iter()
                    .take_while(|t| !matches!(t.kind, Kind::Colon | Kind::Eof))
                    .position(|t| t.kind == Kind::LeftParen);
                if let Some(offset) = name.filter(|&o| o > 0) {
                    kinds.push(tokens[i + offset].kind);
                }
            }
            kinds
        })
    }

    /// The type of a class name, generic when it carries type arguments.
    fn class_data_type(class: String, arguments: TypeArguments) -> DataType {
        if arguments.0.is_empty() {
            DataType::Class(class)
        } else {
            DataType::Generic(Box::new(GenericClass { class, arguments }))
        }
    }

    /// The data type spelled by the word `offset` tokens ahead when it is a
    /// shorter spelling than the lexer's keyword table gives (`AS i`, `AS c`,
    /// `AS de`). A word followed by a qualifier (`c.Foo`) or a glued
    /// preprocessor name is a class name, not a type.
    fn short_data_type_at(&self, offset: usize) -> Option<DataType> {
        let token = self.peek_at(offset);
        if !Self::is_word_kind(token.kind) {
            return None;
        }
        let data_type = short_data_type(token.slice(self.source))?;
        let next = self.peek_at(offset + 1);
        match next.kind {
            Kind::Preprop if next.start == token.end => None,
            Kind::Period => {
                // Same rule as `parse_class_qualified_name`.
                let word = self.peek_at(offset + 2);
                let qualified = Self::is_word_kind(word.kind) && word.start == next.end;
                (!qualified).then_some(data_type)
            }
            _ => Some(data_type),
        }
    }

    /// A token the keyword table already reads as a data type.
    fn is_data_type_keyword(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Integer
                | Kind::Int64
                | Kind::Decimal
                | Kind::Character
                | Kind::Logical
                | Kind::Date
                | Kind::Datetime
                | Kind::DatetimeTz
                | Kind::Handle
                | Kind::Rowid
                | Kind::Recid
                | Kind::Raw
                | Kind::Memptr
                | Kind::Longchar
                | Kind::Clob
                | Kind::Blob
                | Kind::ComHandle
                | Kind::KwIn
        )
    }

    fn primitive_data_type(kind: Kind) -> Option<DataType> {
        Some(match kind {
            // ABL allows "in" as abbreviation for "integer" (e.g. "def var x as in no-undo")
            Kind::Integer | Kind::KwIn => DataType::Integer,
            Kind::Int64 => DataType::Int64,
            Kind::Decimal => DataType::Decimal,
            Kind::Character => DataType::Character,
            Kind::Logical => DataType::Logical,
            Kind::Date => DataType::Date,
            Kind::Datetime => DataType::DateTime,
            Kind::DatetimeTz => DataType::DateTimeTz,
            Kind::Handle => DataType::Handle,
            Kind::Rowid => DataType::Rowid,
            Kind::Recid => DataType::Recid,
            Kind::Raw => DataType::Raw,
            Kind::Memptr => DataType::Memptr,
            Kind::Longchar => DataType::Longchar,
            Kind::Clob => DataType::Clob,
            Kind::Blob => DataType::Blob,
            Kind::ComHandle => DataType::Com,
            _ => return None,
        })
    }

    /// Whether `kind` starts an option that can follow the type of a declaration.
    fn is_type_option_kind(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::NoUndo
                | Kind::Initial
                | Kind::Extent
                | Kind::Decimals
                | Kind::CaseSensitive
                | Kind::Not
                | Kind::Format
                | Kind::Form
                | Kind::Label
                | Kind::ColumnLabel
                | Kind::Help
                | Kind::ViewAs
                | Kind::Size
                | Kind::Triggers
                | Kind::Bgcolor
                | Kind::Fgcolor
                | Kind::Font
                | Kind::With
                | Kind::Serializable
                | Kind::NonSerializable
                | Kind::SerializeName
                | Kind::SerializeHidden
                | Kind::NamespaceUri
                | Kind::NamespacePrefix
                | Kind::XmlNodeName
                | Kind::XmlNodeType
                | Kind::Append
                | Kind::Bind
                | Kind::ByValue
                | Kind::ByReference
                | Kind::Get
                | Kind::Set
                | Kind::Public
                | Kind::Private
                | Kind::Protected
                | Kind::PackagePrivate
                | Kind::PackageProtected
                | Kind::Field
                | Kind::Index
                | Kind::Validate
        )
    }

    /// Whether the keyword at the cursor names a class: a word that names no
    /// primitive type does when the token after it can follow a type, so that a
    /// missing type before the next statement stays an error. A word before a
    /// period is a class before this question is asked.
    fn keyword_names_class(&self, place: TypePlace) -> bool {
        let token = self.peek();
        // `VOID` is no class: the compiler refuses it.
        if token.kind == Kind::Void || !self.is_written_class_word(token) {
            return false;
        }
        let next = self.peek_at(1);
        match next.kind {
            Kind::Comma
            | Kind::RightParen
            | Kind::LeftBracket
            | Kind::LessThan
            | Kind::Preprop
            | Kind::PreprocIf
            | Kind::IncludeReference
            | Kind::IncludeArgReference => true,
            Kind::LeftParen | Kind::Colon | Kind::KwIn | Kind::Map => place == TypePlace::Returned,
            // `AS NO-UNDO GET.` is a property whose type is not typed yet.
            Kind::Get
            | Kind::Set
            | Kind::Public
            | Kind::Private
            | Kind::Protected
            | Kind::PackagePrivate
            | Kind::PackageProtected => token.kind != Kind::NoUndo,
            kind if Self::is_type_option_kind(kind) => true,
            _ => match place {
                TypePlace::Declared => false,
                TypePlace::Returned => next.slice(self.source).eq_ignore_ascii_case("forward"),
                // The name of the variable or method, then what follows a name.
                TypePlace::BeforeName => {
                    self.is_class_word(next)
                        && matches!(
                            self.peek_at(2).kind,
                            Kind::LeftParen | Kind::Period | Kind::Comma | Kind::Equals | Kind::Eof
                        )
                }
            },
        }
    }

    /// Whether the word at the cursor, its `.` and the next word are one name.
    fn dot_joins_the_next_word(&self) -> bool {
        let (word, dot, next) = (self.peek(), self.peek_at(1), self.peek_at(2));
        dot.kind == Kind::Period
            && dot.start == word.end
            && next.start == dot.end
            && self.is_class_word(next)
    }

    /// The compiler refuses `void` as the class after `NEW` or `CLASS`.
    fn refuse_void_class(&mut self, span: Span) {
        if self
            .slice(span.start, span.end)
            .eq_ignore_ascii_case("void")
        {
            self.record_error(ParseError {
                message: "void is not a valid name for a class.".to_string(),
                span,
            });
        }
    }

    fn parse_class_or_generic_type(&mut self) -> ParseResult<DataType> {
        let class_name = self.parse_class_qualified_name()?;
        let arguments = self.parse_generic_type_args();
        let owned = self.names.get(class_name.name).to_owned();
        self.refuse_void_class(class_name.span);
        Ok(Self::class_data_type(owned, arguments))
    }

    fn parse_data_type(&mut self) -> ParseResult<DataType> {
        self.parse_data_type_at(TypePlace::Declared)
    }

    fn parse_data_type_at(&mut self, place: TypePlace) -> ParseResult<DataType> {
        let token = self.peek();
        if !Self::is_data_type_keyword(token.kind)
            && let Some(data_type) = self.short_data_type_at(0)
        {
            self.advance();
            return Ok(data_type);
        }
        if let Some(data_type) = Self::primitive_data_type(token.kind) {
            self.advance();
            return Ok(data_type);
        }
        match token.kind {
            // `AS "INTEGER"` is the primitive type; `AS CLASS "INTEGER"` is not.
            Kind::StringLiteral => match self.parse_quoted_class_name() {
                Some(name) => {
                    let spelled = self.names.get(name.name);
                    Ok(quoted_primitive_type(spelled)
                        .unwrap_or_else(|| DataType::Class(spelled.to_owned())))
                }
                None => Err(ParseError {
                    message: "Unknown data type: empty name".to_string(),
                    span: self.current_span(),
                }),
            },
            // `class.leaf` is a name, not the word before one.
            Kind::Class if !self.dot_joins_the_next_word() => {
                // consume CLASS
                self.advance();
                self.parse_class_or_generic_type()
            }
            // Dotted names like `forms.sample_form` are class references, and
            // `Progress.*` holds the built-in classes.
            Kind::Identifier | Kind::Progress => self.parse_class_or_generic_type(),
            Kind::PreprocIf => {
                // consume &IF
                self.advance();
                let preproc = self.parse_preproc_if(1, &Self::parse_data_type)?;
                if preproc.else_branch.is_none() {
                    return Err(ParseError {
                        message: "Data type-level &IF requires &ELSE branch".to_string(),
                        span: self.current_span(),
                    });
                }
                Ok(DataType::PreprocIf(Box::new(preproc)))
            }
            // Any other word: a class of that name. A word before a period
            // is one even when it could start an option.
            _ if (self.is_class_word(token) && self.peek_at(1).kind == Kind::Period)
                || self.keyword_names_class(place) =>
            {
                self.parse_class_or_generic_type()
            }
            Kind::Void => Err(ParseError {
                message: if place == TypePlace::Returned {
                    "User defined functions must return a non-void data-type.".to_string()
                } else {
                    "Invalid datatype specified: void. Specify a datatype such as 'character' \
                     or the name of a class."
                        .to_string()
                },
                span: tok_span(token),
            }),
            _ => Err(ParseError {
                message: format!("Unknown data type: {}", token.slice(self.source)),
                span: tok_span(token),
            }),
        }
    }
}

/// Where a type stands, which decides what can follow a keyword class name.
#[derive(Clone, Copy, PartialEq, Eq)]
enum TypePlace {
    /// After `AS`, and in an unnamed parameter.
    Declared,
    /// The return type of a `FUNCTION`.
    Returned,
    /// Before the name of a `VAR` variable or of a `METHOD`.
    BeforeName,
}

/// The text between the quotes of the string literal at `start..end`, or
/// `None` when there is none. Attributes such as `:U` follow the closing quote.
fn quoted_name_span(source: &str, start: u32, end: u32) -> Option<Span> {
    let literal = source.get(start as usize..end as usize)?;
    let quote = literal.chars().next().filter(|c| matches!(c, '"' | '\''))?;
    let close = u32::try_from(literal.rfind(quote)?).ok()?;
    (close > 1).then(|| Span {
        start: start + 1,
        end: start + close,
    })
}

/// The primitive type that a quoted type name spells.
fn quoted_primitive_type(text: &str) -> Option<DataType> {
    if text.eq_ignore_ascii_case("blob") {
        return Some(DataType::Blob);
    }
    if text.eq_ignore_ascii_case("clob") {
        return Some(DataType::Clob);
    }
    short_data_type(text)
}

/// Data type spellings with the shortest prefix the compiler accepts, in the
/// compiler's order for ties (`i`..`int` is INTEGER, not INT64; `l`, `lo` are
/// LOGICAL, not LONGCHAR). The lexer's keyword table must stay as it is: `i`, `c`
/// and `l` are common variable names, so these apply only where a type is expected.
const SHORT_DATA_TYPES: &[(&str, usize, DataType)] = &[
    ("CHARACTER", 1, DataType::Character),
    ("INTEGER", 1, DataType::Integer),
    ("INT64", 5, DataType::Int64),
    ("LOGICAL", 1, DataType::Logical),
    ("LONGCHAR", 6, DataType::Longchar),
    ("DECIMAL", 2, DataType::Decimal),
    ("DATE", 2, DataType::Date),
    ("DATETIME", 8, DataType::DateTime),
    ("DATETIME-TZ", 11, DataType::DateTimeTz),
    ("HANDLE", 6, DataType::Handle),
    ("WIDGET-HANDLE", 4, DataType::Handle),
    ("COM-HANDLE", 10, DataType::Com),
    ("RAW", 2, DataType::Raw),
    ("RECID", 2, DataType::Recid),
    ("ROWID", 3, DataType::Rowid),
    ("MEMPTR", 1, DataType::Memptr),
];

fn short_data_type(text: &str) -> Option<DataType> {
    // Most words in a type position are class names: reject them on the first letter.
    let first = text.as_bytes().first()?.to_ascii_uppercase();
    if !matches!(first, b'C' | b'I' | b'L' | b'D' | b'H' | b'W' | b'R' | b'M') {
        return None;
    }
    SHORT_DATA_TYPES
        .iter()
        .filter(|(name, _, _)| name.as_bytes()[0] == first)
        .find(|(name, min, _)| {
            (*min..=name.len()).contains(&text.len())
                && name[..text.len()].eq_ignore_ascii_case(text)
        })
        .map(|(_, _, data_type)| data_type.clone())
}

#[cfg(all(test, feature = "serde"))]
mod serde_tests {
    use crate::Parser;
    use oxabl_lexer::tokenize;

    #[test]
    fn parse_error_serializes_under_feature() {
        let src = "DEFINE VARIABLE .";
        let tokens = tokenize(src);
        let program = Parser::new(&tokens, src).parse_program();
        let err = program.first_error().expect("expected a parse error");
        let v = serde_json::to_value(err).unwrap();
        assert!(v["message"].is_string());
        assert!(v["span"]["start"].is_number());
        assert!(v["span"]["end"].is_number());
    }
}
