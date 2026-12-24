//! Statement parsing for the Oxabl parser.
//!
//! Handles DEFINE VARIABLE, VAR, ASSIGN, assignments, DO blocks (with counting loops),
//! IF/THEN/ELSE, REPEAT, FOR EACH, FIND, CASE, PROCEDURE, FUNCTION, RUN, DISPLAY,
//! MESSAGE, CLASS, INTERFACE, METHOD, PROPERTY, CONSTRUCTOR, DESTRUCTOR, USING,
//! PUBLISH, SUBSCRIBE, UNSUBSCRIBE, DEFINE EVENT,
//! LEAVE, NEXT, and RETURN statements.

use oxabl_ast::{
    AccessModifier, Annotation, AnnotationAttribute, AnnotationValue, AssignList, AssignPair,
    BufferTarget, CloseKind, CreateAssignment, CreateConnect, CreateHandle, CreateTarget,
    CreateTargetKind, DataRelation, DataSourceBuffer, DataSourceKeys, DatasetDef, DbTriggerEvent,
    DeleteObjectKind, DisplayItem, ExprId, ExprList, ExpressionKind, FileName, FindType,
    FrameField, HandleParamKind, HandlePassingOptions, HeaderRecord, HeaderStrength, Identifier,
    IndexField, JoinRecord, Literal, LockType, NameId, OnAction, OnEventClause, OnKind,
    ParameterDirection, ParameterExtent, ParameterType, ParentIdRelation, PersistentRunTarget,
    PreprocIf, PropertyDef, QueryRecord, RunArgList, RunArgument, RunTarget, SkippedTail,
    SortDirection, Span, StatementKind, StmtId, StmtList, StreamDirection, StreamOperation,
    StreamTarget, StringLiteral, SubscribeTarget, TempTableDef, TempTableField, TempTableIndex,
    TriggerAssignParam, TriggerProcedureDef, TriggerReferencing, TypeArgsId, TypeArgument,
    TypeArguments, TypeSource, UseIndex, UsingSource, WhenBranch, WidgetQualifier, WidgetRef,
    WidgetTrigger, XmlSerializeOptions,
};
use oxabl_lexer::{Kind, Token, is_callable_kind};
use smallvec::SmallVec;

use super::{ParamIds, ParseError, ParseResult, Parser, Program, TypePlace, tok_span};

/// Returns true if the given Kind can start a new top-level statement.
///
/// Used for error recovery: if we encounter a statement-starting keyword while
/// parsing inside a DEFINE TEMP-TABLE body, it likely means a period was missed.
pub(crate) fn can_start_statement(kind: Kind) -> bool {
    matches!(
        kind,
        Kind::Define
            | Kind::Do
            | Kind::KwIf
            | Kind::Repeat
            | Kind::KwFor
            | Kind::Find
            | Kind::Case
            | Kind::Procedure
            | Kind::Run
            | Kind::Display
            | Kind::Message
            | Kind::KwReturn
            | Kind::Leave
            | Kind::Next
            | Kind::End
            | Kind::Variable
            | Kind::Function
            | Kind::Class
            | Kind::Interface
            | Kind::Using
            | Kind::Method
            | Kind::Constructor
            | Kind::Destructor
            | Kind::Create
            | Kind::Delete
            | Kind::Release
            | Kind::Validate
            | Kind::BufferCopy
            | Kind::BufferCompare
            | Kind::PreprocIf
            | Kind::PreprocScopedDefine
            | Kind::PreprocGlobalDefine
            | Kind::PreprocUndefine
            | Kind::PreprocMessage
            | Kind::Input
            | Kind::Output
            | Kind::InputOutput
            | Kind::Publish
            | Kind::Subscribe
            | Kind::Unsubscribe
            | Kind::On
            | Kind::Trigger
            | Kind::Export
            | Kind::Dos
            | Kind::Unix
            | Kind::BlockLevel
            | Kind::RoutineLevel
            | Kind::Throw
            | Kind::Select
            | Kind::Insert
    )
}

/// The pairs of an `ASSIGN` while they are collected, before they move into
/// the pool as one list. Sixteen pairs stay on the stack.
type PairScratch = SmallVec<[AssignPair; 16]>;

/// The arguments of a `RUN` or `PUBLISH` while they are collected, before they
/// move into the pool as one list. Eight arguments stay on the stack.
type ArgScratch = SmallVec<[RunArgument; 8]>;

/// The pairs of an `ASSIGN`, and the tail a missing `=` made the parser skip.
type AssignPairs = (AssignList, Option<Box<SkippedTail>>);

/// The statement a record phrase belongs to.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Header {
    ForEach,
    OpenQuery,
}

/// Whether a record phrase may still take `TABLE-SCAN`. The compiler takes the
/// word once, on a phrase of `EACH` only, and not in `OPEN QUERY`.
#[derive(Clone, Copy, PartialEq, Eq)]
enum TableScan {
    Open,
    /// Taken already, or a phrase that takes none: the word stays a name.
    Closed,
}

impl TableScan {
    fn of_qualifier(kind: Kind) -> Self {
        if kind == Kind::Each {
            Self::Open
        } else {
            Self::Closed
        }
    }
}

/// What follows the table name of a record phrase.
struct RecordClauses {
    of_relation: Option<Identifier>,
    where_clause: Option<ExprId>,
    lock: Option<LockType>,
}

/// An `OPEN QUERY` that parsed up to its period.
struct OpenQueryHead {
    query: Identifier,
    records: SmallVec<[QueryRecord; 4]>,
    by: SmallVec<[ExprId; 8]>,
    max_rows: Option<ExprId>,
    /// The token range of the `QUERY-TUNING` group.
    tuning: Option<(usize, usize)>,
}

/// The `var = from TO to [BY by]` part of a `DO` header.
struct DoCountingLoop {
    var: Identifier,
    from: ExprId,
    to: ExprId,
    by: Option<ExprId>,
}

/// What the options of a `DO` header give, read in any order.
#[derive(Default)]
struct DoHeader {
    loop_var: Option<Identifier>,
    from: Option<ExprId>,
    to: Option<ExprId>,
    by: Option<ExprId>,
    while_condition: Option<ExprId>,
    transaction: bool,
    on_actions: SmallVec<[ExprId; 8]>,
    records: HeaderRecords,
}

/// The records of one `DO` or `REPEAT` header. Few headers name more than two.
type HeaderRecords = SmallVec<[HeaderRecord; 2]>;

impl DoHeader {
    fn take_counting(&mut self, counting: DoCountingLoop) {
        self.loop_var = Some(counting.var);
        self.from = Some(counting.from);
        self.to = Some(counting.to);
        self.by = counting.by;
    }
}

/// Access, static, abstract, and `SHARED` modifiers parsed after `DEFINE`.
#[derive(Clone, Copy)]
struct DefineModifiers {
    access: Option<AccessModifier>,
    is_static: bool,
    is_abstract: bool,
    is_override: bool,
    is_new_shared: bool,
    is_shared: bool,
    is_new_global_shared: bool,
}

/// One `name [= value]` of a VAR statement.
struct VarDeclarator {
    name: Identifier,
    initial_value: Option<ExprId>,
    span: Span,
    /// The names of an array initializer.
    tail: Option<Box<SkippedTail>>,
}

/// What the declarators of one `VAR` statement share.
#[derive(Clone)]
struct VarShape {
    type_source: TypeSource,
    extent: Option<u32>,
    access: Option<AccessModifier>,
    is_static: bool,
}

/// Serialization flags parsed before `DEFINE DATASET`.
#[derive(Clone, Copy)]
struct DatasetSerialFlags {
    serializable: bool,
    non_serializable: bool,
}

/// Optional modifiers parsed on a `RUN` statement.
struct RunModifiers {
    in_handle: Option<ExprId>,
    persistent: bool,
    persistent_handle: Option<ExprId>,
    asynchronous: bool,
    async_handle: Option<ExprId>,
    event_procedure: Option<ExprId>,
}

/// Access and qualifier flags parsed on a `METHOD` declaration.
#[derive(Clone, Copy)]
struct MethodModifiers {
    access: AccessModifier,
    is_static: bool,
    is_abstract: bool,
    is_override: bool,
    is_final: bool,
}

/// Parsed `GET` or `SET` accessor of a `DEFINE PROPERTY` declaration.
struct PropertyAccessor {
    body: Option<StmtList>,
    parameters: StmtList,
    span: Option<Span>,
}

impl PropertyAccessor {
    const ABSENT: Self = Self {
        body: None,
        parameters: StmtList::EMPTY,
        span: None,
    };
}

/// The operands of a [`StatementKind::Operands`] statement.
#[derive(Default)]
struct OperandsHead {
    stream_name: Option<Identifier>,
    reads: SmallVec<[ExprId; 4]>,
    write: Option<ExprId>,
}

impl Parser<'_> {
    /// Parse one statement and stamp its full-extent span (`lo..prev_end`,
    /// including the trailing `.`/`:`) onto the returned wrapper.
    ///
    /// This is a thin funnel over `parse_statement_inner`
    /// (KTD2): `lo` is captured from the first token before dispatch, and `hi`
    /// is the end of the last non-comment token consumed. Because statement
    /// bodies are parsed by recursive `parse_statement` calls, every statement —
    /// nested or top-level — is stamped at its own dispatch. Genuinely
    /// token-less synthetic nodes (nothing consumed) collapse to a zero-width
    /// span at `lo` (R1.4).
    // Forced: left to the inliner, it lands in another codegen unit after
    // unrelated edits and every statement returned is copied once more.
    #[inline(always)]
    pub fn parse_statement(&mut self) -> ParseResult<StmtId> {
        let lo = self.peek().start;
        // Anchor the unmodelled-form harvest range on this statement's first
        // token. A bare store, deliberately: this is the parser's hottest
        // funnel, and save/restore around the call measured ~1.5% on the
        // existing fixtures. Correctness does not need it — between this store
        // and the matching `skipped_stmt` read, the paths that recurse into
        // `parse_statement` put the anchor back themselves: the `EDITING:` body
        // (`skip_to_statement_end_editing_aware`) and a failed CREATE
        // `TRIGGERS:` block (`recover_create_as_skipped`).
        self.stmt_start_token = self.current;
        // No statement is inside an expression, so no chain is open here; a
        // chain left open by an error is closed.
        self.chain = 0;
        let id = self.parse_statement_inner()?;
        let hi = self.prev_end().max(lo);
        self.stmt_mut(id).span = Span { start: lo, end: hi };
        Ok(id)
    }

    /// The compiler tolerates one stray comma right after a statement's
    /// terminating period (`RUN a.p.,`); it belongs to no statement. Called
    /// by the statement loops once the statement is stored.
    #[inline]
    pub(crate) fn skip_stray_comma(&mut self) {
        if self.check(Kind::Comma) {
            self.skip_comma_after_period();
        }
    }

    #[cold]
    #[inline(never)]
    fn skip_comma_after_period(&mut self) {
        if self.prev_token_kind() == Some(Kind::Period) {
            self.advance();
        }
    }

    /// Whether the statement at the cursor is `word(...)` with the paren directly
    /// against a keyword, ending the statement, where the file declares a method
    /// named `word`. The parser has no scope information, so the declaration
    /// check is the narrowest signal that the word is a method and not the
    /// statement.
    fn is_receiverless_method_call(&mut self) -> bool {
        let tok = self.peek();
        let (kind, end) = (tok.kind, tok.end);
        if kind == Kind::Identifier || !self.check_at(1, Kind::LeftParen) {
            return false;
        }
        if self.peek_at(1).start != end
            || !Self::can_be_identifier(kind)
            || !self.declares_method_named(kind)
        {
            return false;
        }
        let mut depth = 0usize;
        let mut tokens = self.tokens[self.current + 1..]
            .iter()
            .filter(|t| t.kind != Kind::Comment);
        for t in tokens.by_ref() {
            match t.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => {
                    depth -= 1;
                    if depth == 0 {
                        break;
                    }
                }
                Kind::Eof => return false,
                _ => {}
            }
        }
        let after = tokens.next().map(|t| t.kind);
        let next = if after == Some(Kind::NoError) {
            tokens.next().map(|t| t.kind)
        } else {
            after
        };
        next == Some(Kind::Period)
    }

    /// Whether the statement at the cursor starts with a keyword that the compiler
    /// also accepts as a variable name, and an `=` or `[` follows it. No statement
    /// of that keyword has such a form, so the word is the target of an assignment.
    /// A reserved word is no name: the compiler refuses `display = 1.` (error 329).
    fn keyword_names_assignment_target(&self) -> bool {
        let kind = self.peek().kind;
        kind != Kind::Identifier
            && matches!(self.peek_at(1).kind, Kind::Equals | Kind::LeftBracket)
            && Self::can_be_identifier(kind)
            && !oxabl_lexer::is_reserved_keyword(self.peek().slice(self.source))
    }

    /// Whether a keyword starts an assignment or a static access, not its own
    /// statement. Most statements stop at the kind of the next token.
    fn keyword_starts_expression(&self) -> bool {
        if self.peek().kind == Kind::Identifier {
            return false;
        }
        match self.peek_at(1).kind {
            Kind::Equals | Kind::LeftBracket => self.keyword_names_assignment_target(),
            Kind::Colon => self.statement_starts_with_static_access(),
            _ => false,
        }
    }

    /// A class named like a statement keyword, before a static member:
    /// `Method:Of().`. The head of a block keeps its `:`, so that a colon
    /// against the body still reads as one error.
    fn statement_starts_with_static_access(&self) -> bool {
        self.is_static_access_ahead()
            && !matches!(
                self.peek().kind,
                Kind::Do
                    | Kind::KwFor
                    | Kind::Repeat
                    | Kind::Case
                    | Kind::Catch
                    | Kind::Finally
                    | Kind::End
            )
    }

    fn parse_statement_inner(&mut self) -> ParseResult<StmtId> {
        // Skip empty statements
        if self.check(Kind::Period) {
            self.advance();
            return Ok(self.stmt(StatementKind::Empty));
        }
        // `@` opens an annotation; the field-format `@` only occurs mid-statement.
        if self.check(Kind::At) {
            return self.parse_annotation();
        }
        // A statement keyword directly followed by `(` is a call to a method of that
        // name when the file declares one.
        if self.is_receiverless_method_call() {
            return self.parse_expression_statement();
        }
        // An unreserved statement keyword that names a variable: `empty = true.`
        if self.keyword_starts_expression() {
            return self.parse_expression_statement();
        }
        // CATCH / FINALLY blocks — must be checked before the block-label heuristic because
        // FINALLY and CATCH are in can_be_identifier(), and `FINALLY: FOR EACH ...` would
        // otherwise be mis-parsed as a labeled FOR EACH block.
        if self.check(Kind::Catch) {
            return self.parse_catch_block();
        }
        if self.check(Kind::Finally) {
            return self.parse_finally_block();
        }
        // Implicit widget method call: :method-name(args) [IN FRAME frame-name].
        // A bare colon at position 0 indicates a method call on the currently focused
        // widget (set by a prior CHOOSE or selection-list interaction).
        if self.check(Kind::Colon) {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        }
        if let Some(labeled) = self.try_parse_block_label()? {
            return Ok(labeled);
        }
        if let Some(res) = self.dispatch_control_and_db_statement() {
            return res;
        }
        if let Some(res) = self.dispatch_io_and_ui_statement() {
            return res;
        }
        if let Some(res) = self.dispatch_skipped_statement() {
            return res;
        }
        if let Some(res) = self.dispatch_decl_and_preproc_statement() {
            return res;
        }
        self.parse_expression_statement()
    }

    /// Block label (`LABEL: DO: ...`) or numeric-prefixed label (`1TO99: DO: ...`).
    fn try_parse_block_label(&mut self) -> ParseResult<Option<StmtId>> {
        // Block label: `LABEL: DO: ...` or `LABEL: REPEAT: ...`
        // An identifier (or identifier-like keyword) followed by a colon where
        // the token after the colon is a block-starting keyword.
        // Check the colon first: it fails for the vast majority of statements
        // (e.g. `ASSIGN x = ...` where position +1 is the variable name, not
        // a colon), avoiding the more expensive `can_be_identifier` call.
        if self.check_at(1, Kind::Colon)
            && Self::can_be_identifier(self.peek().kind)
            && self.block_keyword_follows_label_colon()
        {
            let token = self.advance();
            let name = token.slice(self.source).to_string();
            self.advance(); // consume ':'
            let body = self.nested(Self::parse_statement)?;
            return Ok(Some(self.stmt(StatementKind::Label { name, body })));
        }
        // Numeric-prefixed block label: `1TO99-MILLIONS: DO:` — ABL allows labels that
        // start with a digit.  The lexer splits this into IntegerLiteral + Identifier + Colon.
        // Detect and discard the label so the inner block statement parses normally.
        if self.check(Kind::IntegerLiteral)
            && Self::can_be_identifier(self.peek_at(1).kind)
            && self.check_at(2, Kind::Colon)
            && matches!(
                self.peek_nth_non_comment(4).kind,
                Kind::Do | Kind::Repeat | Kind::KwFor
            )
        {
            let num_tok = self.advance();
            let ident_tok = self.advance();
            let name = format!(
                "{}{}",
                num_tok.slice(self.source),
                ident_tok.slice(self.source)
            );
            self.advance(); // consume ':'
            let body = self.nested(Self::parse_statement)?;
            return Ok(Some(self.stmt(StatementKind::Label { name, body })));
        }
        Ok(None)
    }

    /// Dispatch control-flow, event, procedure, assignment, and database statements.
    fn dispatch_control_and_db_statement(&mut self) -> Option<ParseResult<StmtId>> {
        match self.peek().kind {
            // DO blocks
            Kind::Do => Some(self.parse_do_statement()),
            // IF statement
            Kind::KwIf => Some(self.parse_if_statement()),
            // Repeat block
            Kind::Repeat => Some(self.parse_repeat_statement()),
            // LEAVE [label].
            Kind::Leave => Some(self.parse_leave_or_next_statement(true)),
            // NEXT [label].
            Kind::Next => Some(self.parse_leave_or_next_statement(false)),
            // QUIT — exits the entire program; no label.
            Kind::Quit => Some(self.parse_quit_statement()),
            // STOP — raises the STOP condition; no operands. Unreserved, so a variable
            // named `stop` still falls through to the expression path.
            Kind::Stop if self.check_at(1, Kind::Period) => {
                self.advance();
                self.advance();
                Some(Ok(self.stmt(StatementKind::Empty)))
            }
            // Bare END [qualifier]. — an orphaned block terminator appearing at the top-level
            // parse loop. This most commonly occurs when a preprocessor-defined method/procedure
            // body (e.g. `{&methodType} name {&returnType} (...):`) is incorrectly skipped as a
            // preprop expression statement, leaving the closing END visible at the top level.
            // Silently consume END [PROCEDURE|FUNCTION|METHOD|CLASS|INTERFACE|CONSTRUCTOR|DESTRUCTOR]
            // followed by an optional period.
            Kind::End => Some(self.parse_orphaned_end_statement()),
            // UNDO [label] [, LEAVE/RETRY/NEXT/RETURN [label]].
            Kind::Undo => Some(self.parse_undo_statement()),
            // Return
            Kind::KwReturn => Some(self.parse_return_statement()),
            // FOR EACH
            Kind::KwFor => Some(self.parse_for_each()),
            // FIND statement
            Kind::Find => Some(self.parse_find_statement()),
            // CASE statement
            Kind::Case => Some(self.parse_case_statement()),
            // RUN statement
            Kind::Run => Some(self.parse_run_statement()),
            // Event system statements
            Kind::Publish => Some(self.parse_publish_statement()),
            Kind::Subscribe => Some(self.parse_subscribe_statement()),
            Kind::Unsubscribe => Some(self.parse_unsubscribe_statement()),
            // ON triggers
            // NOTE: ON in block headers (DO ON ERROR UNDO) is consumed inside
            // parse_do_statement/parse_for_each/parse_repeat_statement.
            // Any ON reaching here is always a trigger statement.
            Kind::On => Some(self.parse_on_statement()),
            // TRIGGER PROCEDURE
            Kind::Trigger => Some(self.parse_trigger_procedure()),
            // PROCEDURE statement
            Kind::Procedure => Some(self.parse_procedure()),
            Kind::Throw => Some(self.parse_throw_statement()),
            // ASSIGN statement
            Kind::Assign => Some(self.parse_assign_statement()),
            // Database manipulation statements
            Kind::Create => Some(self.parse_create_statement()),
            Kind::Delete => Some(self.parse_delete_statement()),
            Kind::Release => Some(self.parse_release_statement()),
            Kind::Validate => Some(self.parse_validate_statement()),
            Kind::BufferCopy => Some(self.parse_buffer_copy()),
            Kind::BufferCompare => Some(self.parse_buffer_compare()),
            _ => None,
        }
    }

    /// Dispatch modelled I/O, stream, and UI statements.
    fn dispatch_io_and_ui_statement(&mut self) -> Option<ParseResult<StmtId>> {
        match self.peek().kind {
            // DISPLAY statement
            Kind::Display => Some(self.parse_display_statement()),
            // MESSAGE statement
            Kind::Message => Some(self.parse_message_statement()),
            // EXPORT / IMPORT — head-parsed; options stay a skipped tail.
            Kind::Export | Kind::Import => Some(self.parse_export_import_statement()),
            // Stream I/O statements: INPUT/OUTPUT/INPUT-OUTPUT
            // Disambiguate from parameter direction or function call via lookahead
            Kind::Input | Kind::Output | Kind::InputOutput => self.try_dispatch_stream_io(),
            // EMPTY TEMP-TABLE tt-name [NO-ERROR].
            //
            // Still unmodelled, but the table name is preserved as the statement's
            // single table candidate (#130). This is the one #130 form whose grammar
            // the parser walks token by token, so it names the table exactly instead
            // of harvesting the statement lexically — `NO-ERROR` and the `TEMP-TABLE`
            // keyword are roles it already knows, not candidates.
            Kind::Empty => Some(self.parse_empty_temp_table()),
            // COPY-LOB: complex LOB manipulation statement — skip to next statement period.
            // Uses skip_to_statement_end() (not skip_to_period()) to avoid stopping at
            // '.' field-access separators inside expressions like doc_data.body_text.
            Kind::CopyLob => Some(self.parse_copy_lob_statement()),
            // PUT [STREAM s] [UNFORMATTED] expr ... — head-parsed; options stay a skipped tail.
            Kind::Put => Some(self.parse_put_statement()),
            // FORM ... — head-parsed; the frame phrase stays a skipped tail.
            Kind::Form => Some(self.parse_form_statement()),
            // VIEW / HIDE / ENABLE / DISABLE — head-parsed widget lists; frames and
            // options stay a skipped tail. DISABLE TRIGGERS is a different statement.
            Kind::View | Kind::Hide | Kind::Enable => Some(self.parse_widget_list_statement()),
            Kind::Disable if self.peek_nth_non_comment(2).kind != Kind::Triggers => {
                Some(self.parse_widget_list_statement())
            }
            // UPDATE / SET — head-parsed; the frame phrase and EDITING block stay a
            // skipped tail.
            Kind::Update | Kind::Set => Some(self.parse_update_set_statement()),
            // PROMPT-FOR — head-parsed; the frame phrase and EDITING block stay a
            // skipped tail.
            Kind::PromptFor => Some(self.parse_prompt_for_statement()),
            // PAUSE / BELL / IMPORT / OS-DELETE / OS-DIR / OS-CREATE-DIR / OS-COMMAND / OS-COPY /
            // OPEN QUERY q FOR EACH tt ... — split out of the bulk arm below so that
            // only the query shape is marked as a table candidate (#130). The bulk arm
            // matches a bare OPEN, and marking every shape routed through it would
            // widen table lookup past the three forms this issue owns.
            // `peek_nth_non_comment(2)` rather than a raw offset: a comment between
            // OPEN and QUERY is legal ABL, and missing the marker there would put the
            // false positive this issue removes straight back.
            Kind::Open => Some(self.parse_open_statement()),
            // WAIT-FOR events OF widgets [OR ...] — head-parsed; options stay a skipped tail.
            Kind::WaitFor => Some(self.parse_wait_for_statement()),
            // `WAIT` is the one shorter spelling that the compiler takes, and it is
            // also a name: a second word or a string must follow.
            Kind::Identifier
                if self.peek_text_eq_ignore_ascii_case("WAIT")
                    && (self.peek_at(1).kind == Kind::StringLiteral
                        || Self::can_be_identifier(self.peek_at(1).kind)) =>
            {
                Some(self.parse_wait_for_statement())
            }
            // APPLY event [TO widget] — head-parsed; options stay a skipped tail.
            Kind::Apply => Some(self.parse_apply_statement()),
            // PAUSE / DOWN / UP — head-parsed; options stay a skipped tail.
            Kind::Pause => Some(self.parse_pause_statement()),
            Kind::Down | Kind::Up => Some(self.parse_down_up_statement()),
            // CLEAR / COLOR / GET / CLOSE / ACCUMULATE — head-parsed. One test here
            // keeps the dispatch cost of every other statement down.
            Kind::Clear
            | Kind::Color
            | Kind::Get
            | Kind::Close
            | Kind::Accumulate
            | Kind::Accum => Some(self.parse_clear_color_get_close_accumulate()),
            // REPOSITION query-name TO ... — head-parsed; the operands are modelled.
            Kind::Reposition if Self::can_be_identifier(self.peek_at(1).kind) => {
                Some(self.parse_reposition_statement())
            }
            _ => None,
        }
    }

    /// Dispatch OS, system, embedded-SQL, and unmodelled skipped statements.
    fn dispatch_skipped_statement(&mut self) -> Option<ParseResult<StmtId>> {
        match self.peek().kind {
            // COMPILE VALUE(path) [OPTIONS ...] [SAVE] [NO-ERROR]. — compile an ABL program.
            //
            // Skipped with **no** harvested names: the operand is a file path and the
            // trailing words are grammar keywords, so nothing in the statement is a
            // symbol reference. Harvesting them suppressed the count-gated rules for
            // any real variable whose name happened to collide — `save`, or a path
            // segment. The return value is still consumed, so the `#[must_use]`
            // discipline on the skip helpers is intact.
            Kind::Compile => Some(self.parse_compile_statement()),
            // SYSTEM-DIALOG PRINTER-SETUP [UPDATE var]. — OS print-setup dialog.
            Kind::SystemDialog => {
                self.advance();
                let (_, hi) = self.skip_to_period();
                Some(Ok(self.skipped_stmt(hi)))
            }
            // SYSTEM-HELP file [WINDOW-NAME name] topic-phrase. Its operands are
            // harvested.
            Kind::SystemHelp => {
                self.advance();
                let (_, hi) = self.skip_to_statement_end();
                Some(Ok(self.skipped_stmt(hi)))
            }
            // PAGE / DISABLE / ENABLE / ACCUMULATE / DOWN / OPEN / APPLY / STATUS /
            // CLEAR / HIDE — skip to end.
            // Uses skip_to_statement_end() (not skip_to_period()) so that field-access dots
            // like 'order.company' in WHERE clauses are not mistaken for statement terminators.
            // DOS, UNIX, OS-*, CONNECT, DISCONNECT, PROCESS EVENTS, BELL and the
            // BLOCK-LEVEL / ROUTINE-LEVEL directives have path or literal operands, not
            // symbols. The skip is aware of the periods in `VALUE(db.field)`.
            Kind::Bell
            | Kind::Dos
            | Kind::Unix
            | Kind::Connect
            | Kind::Disconnect
            | Kind::Process
            | Kind::BlockLevel
            | Kind::RoutineLevel
            | Kind::OsDelete
            | Kind::OsCreateDir
            | Kind::OsCommand
            | Kind::OsCopy
            | Kind::OsRename
            | Kind::OsAppend => {
                let (_, hi) = self.skip_to_statement_end();
                Some(Ok(self.skipped_stmt_value_operands(hi)))
            }
            // RAW-TRANSFER [BUFFER|FIELD] source TO [BUFFER|FIELD] target [NO-ERROR].
            // UNDERLINE [STREAM s] field ... [frame-phrase].
            // Unmodelled; their record and field operands are harvested.
            Kind::RawTransfer | Kind::Underline if !self.check_at(1, Kind::Equals) => {
                let (_, hi) = self.skip_to_statement_end();
                Some(Ok(self.skipped_stmt(hi)))
            }
            // CHOOSE {ROW | FIELD} field ... — a UI statement that waits for the
            // user. CHOOSE is also a name: only a word after it makes the statement.
            Kind::Choose
                if matches!(
                    self.peek_nth_non_comment(2).kind,
                    Kind::Field | Kind::Row | Kind::Identifier
                ) =>
            {
                let (_, hi) = self.skip_to_statement_end();
                Some(Ok(self.skipped_stmt(hi)))
            }
            // CALL routine [argument] ... — Host Language Call; a name must follow, so
            // a variable called `call` still reads as an assignment target.
            Kind::Call if Self::is_word_kind(self.peek_at(1).kind) => {
                let (_, hi) = self.skip_to_statement_end();
                Some(Ok(self.skipped_stmt(hi)))
            }
            Kind::Seek
            | Kind::Page
            | Kind::Status
            | Kind::Readkey
            | Kind::GetKeyValue
            | Kind::PutKeyValue
                if !self.check_at(1, Kind::Equals) =>
            {
                Some(Ok(self.parse_operands_statement()))
            }
            Kind::Disable
            | Kind::OsDir
            // FORMAT/FORM expr. — standalone field display-format spec (e.g. after DEFINE PARAMETER).
            | Kind::Format
            // NEXT-PROMPT field [WITH FRAME name]. — legacy UI cursor hint.
            | Kind::NextPrompt
            // Embedded SQL: SELECT ... FROM ... / INSERT INTO ... — embedded SQL in ABL.
            | Kind::Select
            | Kind::Insert => {
                let (_, hi) = self.skip_to_statement_end();
                Some(Ok(self.skipped_stmt(hi)))
            }
            _ => None,
        }
    }

    /// Dispatch preprocessor, OO-ABL, definition, include, and identifier-keyword statements.
    fn dispatch_decl_and_preproc_statement(&mut self) -> Option<ParseResult<StmtId>> {
        match self.peek().kind {
            // Preprocessor statements
            Kind::PreprocIf => Some(self.parse_preproc_if_statement()),
            Kind::PreprocScopedDefine | Kind::PreprocGlobalDefine => {
                Some(self.parse_preproc_define())
            }
            Kind::PreprocUndefine => Some(self.parse_preproc_undefine()),
            Kind::PreprocMessage => Some(self.parse_preproc_message()),
            // Stray preprocessor block-boundary tokens left after preprocessing
            // (e.g. &ENDIF at the end of a file wrapped in &IF DEFINED(...) &THEN).
            // Consume silently — they have no semantic meaning to the parser.
            Kind::PreprocEndif | Kind::PreprocElse | Kind::PreprocElseif => {
                self.advance();
                Some(Ok(self.stmt(StatementKind::Empty)))
            }
            // OO-ABL statements
            Kind::Class => Some(self.parse_class()),
            Kind::Interface => Some(self.parse_interface()),
            Kind::Using => Some(self.parse_using()),
            Kind::Method => Some(self.parse_method()),
            Kind::Constructor => Some(self.parse_constructor()),
            Kind::Destructor => Some(self.parse_destructor()),
            // ENUM class-name: DEFINE ENUM ... END ENUM. — ABL enumeration type
            Kind::KwEnum => Some(self.parse_enum_statement()),
            // Check for traditional define statement
            // def var name as type [no-undo] [initial value] [extent n].
            Kind::Define => Some(self.parse_define_statement()),
            // VAR statement: positive lookahead for data type keyword or class name (Identifier); LIKE is taken so that it is refused
            Kind::Variable if self.starts_var_statement() => Some(self.parse_var_statement()),
            // FUNCTION definition: negative lookahead (not an assignment)
            Kind::Function if !self.check_at(1, Kind::Equals) => Some(self.parse_function()),
            // Include file references: {file.i}, {file.i args}
            Kind::IncludeReference => Some(self.parse_include_reference_statement()),
            // Include positional argument references: {0}, {1}, {2}
            // But if followed by ':' (member access) or '=' (assignment), fall through to
            // expression/assignment parsing so that e.g. `{5}:font = 8.` is handled correctly.
            Kind::IncludeArgReference
                if !matches!(self.peek_at(1).kind, Kind::Colon | Kind::Equals) =>
            {
                Some(self.parse_include_arg_reference_statement())
            }
            Kind::Identifier => self.try_dispatch_identifier_statement(),
            _ => None,
        }
    }

    /// `LEAVE [label].` or `NEXT [label].`.
    fn parse_leave_or_next_statement(&mut self, is_leave: bool) -> ParseResult<StmtId> {
        self.advance();
        let label = if Self::can_be_identifier(self.peek().kind) {
            let token = self.advance();
            Some(token.slice(self.source).to_string())
        } else {
            None
        };
        if is_leave {
            self.expect_period("Expected '.' to come after LEAVE")?;
            Ok(self.stmt(StatementKind::Leave(label)))
        } else {
            self.expect_period("Expected '.' to come after NEXT")?;
            Ok(self.stmt(StatementKind::Next(label)))
        }
    }

    /// `QUIT.` — exits the entire program.
    fn parse_quit_statement(&mut self) -> ParseResult<StmtId> {
        self.advance();
        self.expect_period("Expected '.' after QUIT")?;
        Ok(self.stmt(StatementKind::Empty))
    }

    /// Bare `END [qualifier].` — an orphaned block terminator at the top-level loop.
    fn parse_orphaned_end_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume END
        if matches!(
            self.peek().kind,
            Kind::Procedure
                | Kind::Function
                | Kind::Method
                | Kind::Class
                | Kind::Interface
                | Kind::Constructor
                | Kind::Destructor
                | Kind::Trigger
        ) {
            self.advance(); // consume qualifier
        }
        if self.check(Kind::Period) {
            self.advance(); // consume '.'
        }
        Ok(self.stmt(StatementKind::Empty))
    }

    /// `UNDO [label] [, LEAVE/RETRY/NEXT/RETURN/THROW ...].`.
    fn parse_undo_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume UNDO
        // consume optional block label
        if Self::can_be_identifier(self.peek().kind)
            && !self.check(Kind::Comma)
            && !self.check(Kind::Period)
        {
            self.advance();
        }
        // consume optional action
        let mut kind = StatementKind::Empty;
        if self.check(Kind::Comma) {
            self.advance();
            if self.check(Kind::KwReturn) {
                self.advance();
                // UNDO, RETURN NO-APPLY. has no value; the flow builder reads it
                // from the tokens.
                if self.check(Kind::NoApply) {
                    self.advance();
                }
                // RETURN may have a value expression (e.g. UNDO, RETURN false.)
                let is_error = self.eat_error_modifier();
                kind = match (is_error, self.parse_optional_value()) {
                    (true, Some(value)) => StatementKind::Throw(value),
                    (false, Some(value)) => StatementKind::Return(Some(value)),
                    (_, None) => StatementKind::Empty,
                };
            } else if matches!(self.peek().kind, Kind::Leave | Kind::Retry | Kind::Next) {
                self.advance();
                // consume optional label
                if Self::can_be_identifier(self.peek().kind) && !self.check(Kind::Period) {
                    self.advance();
                }
            } else if self.check(Kind::Throw) {
                self.advance();
                // the thrown expression (e.g. NEW Progress.Lang.AppError(...))
                if let Some(value) = self.parse_optional_value() {
                    kind = StatementKind::Throw(value);
                }
            }
        }
        self.expect_period("Expected '.' after UNDO statement")?;
        Ok(self.stmt(kind))
    }

    /// `THROW expr.` — raise an exception.
    fn parse_throw_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume THROW
        let value = self.parse_optional_value();
        self.expect_period("Expected '.' after THROW")?;
        Ok(self.stmt(value.map_or(StatementKind::Empty, StatementKind::Throw)))
    }

    /// `COMPILE VALUE(path) [OPTIONS ...] [SAVE] [NO-ERROR].`.
    ///
    /// Skipped with no harvested names so path segments and grammar keywords do not
    /// suppress count-gated rules for variables with matching names.
    fn parse_compile_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume COMPILE
        let (_lo, _hi) = self.skip_to_statement_end();
        Ok(self.skipped_stmt_no_names())
    }

    /// Disambiguate `INPUT` / `OUTPUT` / `INPUT-OUTPUT` stream I/O via lookahead.
    fn try_dispatch_stream_io(&mut self) -> Option<ParseResult<StmtId>> {
        let next = self.peek_at(1).kind;
        match self.peek().kind {
            Kind::Input
                if matches!(
                    next,
                    Kind::From | Kind::Through | Kind::Thru | Kind::Close | Kind::Stream
                ) =>
            {
                Some(self.parse_stream_io(StreamDirection::Input))
            }
            Kind::Output
                if matches!(
                    next,
                    Kind::To
                        | Kind::Through
                        | Kind::Thru
                        | Kind::Close
                        | Kind::Stream
                        // Preprocessor reference used as stream name: OUTPUT {&stream} TO ...
                        | Kind::Preprop
                ) =>
            {
                Some(self.parse_stream_io(StreamDirection::Output))
            }
            Kind::InputOutput
                if matches!(
                    next,
                    Kind::Through | Kind::Thru | Kind::Close | Kind::Stream
                ) =>
            {
                Some(self.parse_stream_io(StreamDirection::InputOutput))
            }
            _ => None,
        }
    }

    /// `EMPTY [TEMP-TABLE] tt-name [NO-ERROR].`, preserving the table name (#130).
    fn parse_empty_temp_table(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume EMPTY
        // Optionally consume TEMP-TABLE or the table name directly
        if self.check(Kind::TempTable) {
            self.advance();
        }
        // Consume the table name
        let mut names = Vec::new();
        if Self::can_be_identifier(self.peek().kind) {
            let tok = self.advance();
            names.push(Identifier {
                name: self.names.intern(tok.slice(self.source)),
                span: tok_span(&tok),
            });
        }
        // Optional NO-ERROR
        if self.check(Kind::NoError) {
            self.advance();
        }
        self.expect_period("Expected '.' after EMPTY TEMP-TABLE")?;
        Ok(self.skipped_table_stmt_with(names))
    }

    /// `OPEN QUERY q ...` or bare `OPEN ...`. A query whose text does not parse up to
    /// its period stays skipped, marked as a table candidate.
    fn parse_open_statement(&mut self) -> ParseResult<StmtId> {
        let is_query = self.peek_nth_non_comment(2).kind == Kind::Query;
        let start = self.current;
        let (lo, hi) = self.skip_to_statement_end();
        if !is_query {
            return Ok(self.skipped_stmt(hi));
        }
        self.check_open_query_locks((lo, hi))?;
        // The head is read a second time, and only counts when it ends where the skip
        // did: the statement boundary never moves.
        let end = self.current;
        let (errors, dropped) = (self.errors.len(), self.dropped.len());
        self.seek(start);
        if let Some(head) = self.parse_open_query_head()
            && self.current == end
            && self.errors.len() == errors
        {
            return Ok(self.open_query_stmt(head));
        }
        self.errors.truncate(errors);
        self.dropped.truncate(dropped);
        self.seek(end);
        Ok(self.skipped_table_stmt(hi))
    }

    /// From `OPEN` to the period. `None` for text that is not this grammar.
    #[inline(never)]
    fn parse_open_query_head(&mut self) -> Option<OpenQueryHead> {
        self.advance(); // consume OPEN
        self.advance(); // consume QUERY
        let query = self.parse_identifier().ok()?;
        if !self.check(Kind::KwFor) && !self.check(Kind::Preselect) {
            return None;
        }
        self.advance();

        let mut records = SmallVec::<[QueryRecord; 4]>::new();
        loop {
            let qualifier = self.peek().kind;
            let joined = !records.is_empty() && matches!(qualifier, Kind::First | Kind::Last);
            if qualifier != Kind::Each && !joined {
                return None;
            }
            let phrase_start = self.current;
            self.advance();
            let name = self.parse_record_name().ok()?;
            let clauses = self
                .parse_record_clauses(Header::OpenQuery, TableScan::Closed)
                .ok()?;
            records.push(QueryRecord {
                name,
                of: clauses.of_relation,
                where_clause: clauses.where_clause,
                phrase: self.token_span(phrase_start, self.current)?,
            });
            if !self.check(Kind::Comma) {
                break;
            }
            self.advance();
        }

        let mut head = OpenQueryHead {
            query,
            records,
            by: SmallVec::new(),
            max_rows: None,
            tuning: None,
        };
        self.parse_open_query_options(&mut head)?;
        self.expect_period("Expected '.' after OPEN QUERY").ok()?;
        Some(head)
    }

    /// The options after the record phrases, up to the period.
    fn parse_open_query_options(&mut self, head: &mut OpenQueryHead) -> Option<()> {
        while !self.check(Kind::Period) {
            match self.peek().kind {
                // Text the file does not show, such as a sort phrase.
                Kind::Preprop | Kind::IncludeReference | Kind::IncludeArgReference => {
                    self.advance();
                }
                Kind::KwBreak | Kind::Descending | Kind::Ascending => {
                    self.advance();
                }
                Kind::By => {
                    self.advance();
                    if !self.at_collate() {
                        head.by.push(self.parse_expression().ok()?);
                    }
                }
                Kind::QueryTuning if head.tuning.is_none() => {
                    self.advance();
                    head.tuning = Some(self.skip_parenthesized()?);
                }
                _ if self.at_collate() => self.parse_collate(&mut head.by)?,
                _ if self.peek_text_eq_ignore_ascii_case("INDEXED-REPOSITION") => {
                    self.advance();
                }
                _ if head.max_rows.is_none() && self.peek_text_eq_ignore_ascii_case("MAX-ROWS") => {
                    self.advance();
                    head.max_rows = Some(self.parse_expression().ok()?);
                }
                _ => return None,
            }
        }
        Some(())
    }

    fn at_collate(&self) -> bool {
        self.peek_text_eq_ignore_ascii_case("COLLATE")
            && self.peek_nth_non_comment(2).kind == Kind::LeftParen
    }

    /// `COLLATE ( string, strength [, collation] )`: its arguments are the sort
    /// expressions. It is a phrase of the statement, not a function.
    fn parse_collate(&mut self, by: &mut SmallVec<[ExprId; 8]>) -> Option<()> {
        self.advance(); // consume COLLATE
        self.advance(); // consume '('
        loop {
            by.push(self.parse_expression().ok()?);
            if !self.check(Kind::Comma) {
                break;
            }
            self.advance();
        }
        self.expect_kind(Kind::RightParen, "Expected ')' after COLLATE")
            .ok()?;
        Some(())
    }

    /// A balanced `( ... )` group. Gives its token range.
    fn skip_parenthesized(&mut self) -> Option<(usize, usize)> {
        if !self.check(Kind::LeftParen) {
            return None;
        }
        let lo = self.current;
        let mut depth = 0usize;
        while !self.at_end() {
            match self.peek().kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth -= 1,
                _ => {}
            }
            self.advance();
            if depth == 0 {
                return Some((lo, self.current));
            }
        }
        None
    }

    fn open_query_stmt(&mut self, head: OpenQueryHead) -> StmtId {
        // A name in `QUERY-TUNING` is not modelled, so it is credited.
        let tail = head.tuning.and_then(|range| self.skipped_tail(range));
        let records = self.stmts.push_query_records(&head.records);
        let by = self.push_expr_list(&head.by);
        self.stmt_with_tail(
            StatementKind::OpenQuery {
                query: head.query,
                records,
                by,
                max_rows: head.max_rows,
            },
            tail,
        )
    }

    /// `ENUM class-name: DEFINE ENUM ... END ENUM.` — skipped to `END [ENUM].`.
    fn parse_enum_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume ENUM
        // The name is read whole: an enum called `end` is not the end of its body.
        let unnamed = self.check(Kind::End) && self.check_at(1, Kind::KwEnum);
        if !unnamed && self.is_class_word(self.peek()) {
            self.parse_class_qualified_name()?;
        }
        self.synchronize();
        // Skip until `END [ENUM].`; the lexer makes `END ENUM` as two tokens.
        while !self.at_end() {
            if self.check(Kind::End) {
                self.advance();
                if self.check(Kind::KwEnum) {
                    self.advance();
                }
                self.expect_period("Expected '.' after END ENUM")?;
                break;
            }
            self.advance();
        }
        Ok(self.stmt(StatementKind::Empty))
    }

    /// Positive lookahead for `VAR [modifiers] type name ...` declarations.
    /// `LIKE` counts as a start so that `parse_var_statement` refuses it, rather
    /// than the text parsing as something else.
    fn starts_var_statement(&self) -> bool {
        // Step over the access mode, STATIC and the serialization word, so
        // that `VAR = 1.` stays an assignment to a variable named `var`.
        let mut at = 1;
        while at <= Self::VAR_MODIFIERS_MAX && Self::is_var_modifier_kind(self.peek_at(at).kind) {
            at += 1;
        }
        Self::is_data_type_kind(self.peek_at(at).kind)
            || self.short_data_type_at(at).is_some()
            || self.check_at(at, Kind::Like)
            || self.peek_at(at).kind == Kind::Identifier
            || (self.check_at(at, Kind::Progress) && self.check_at(at + 1, Kind::Period))
            || (self.check_at(at, Kind::Class) && self.is_class_word(self.peek_at(at + 1)))
            // A keyword class name: `VAR Method m.`, `VAR Method[] m.`
            || (self.is_class_word(self.peek_at(at)) && self.check_at(at + 1, Kind::LeftBracket))
            || (self.is_class_word(self.peek_at(at))
                && Self::can_be_identifier(self.peek_at(at + 1).kind)
                && matches!(
                    self.peek_at(at + 2).kind,
                    Kind::Period | Kind::Comma | Kind::Equals | Kind::Eof
                ))
    }

    /// The most modifiers a `VAR` statement can hold: one for each group.
    const VAR_MODIFIERS_MAX: usize = 3;

    fn is_var_modifier_kind(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Public
                | Kind::Private
                | Kind::Protected
                | Kind::PackagePrivate
                | Kind::PackageProtected
                | Kind::KwStatic
                | Kind::Serializable
                | Kind::NonSerializable
        )
    }

    /// Parse the modifiers after `VAR`: an access mode, `STATIC` and
    /// `SERIALIZABLE` or `NON-SERIALIZABLE`, in any order, each group at most
    /// once. The serialization word is not kept, as for `DEFINE VARIABLE`.
    fn parse_var_modifiers(&mut self) -> ParseResult<(Option<AccessModifier>, bool)> {
        let mut access = None;
        let mut is_static = false;
        let mut serial = false;
        while Self::is_var_modifier_kind(self.peek().kind) {
            let kind = self.peek().kind;
            let seen = match kind {
                Kind::KwStatic => std::mem::replace(&mut is_static, true),
                Kind::Serializable | Kind::NonSerializable => std::mem::replace(&mut serial, true),
                _ => access.is_some(),
            };
            if seen {
                return Err(ParseError {
                    message: "VAR modifier conflicts with a previous modifier".to_string(),
                    span: self.current_span(),
                });
            }
            if matches!(
                kind,
                Kind::KwStatic | Kind::Serializable | Kind::NonSerializable
            ) {
                self.advance();
            } else {
                access = self.parse_access_modifier();
            }
        }
        Ok((access, is_static))
    }

    /// Parse the optional `[n]` or `[]` after the type of a `VAR` statement.
    /// `0` is a dynamic extent, as is a size the parser cannot read.
    fn parse_var_extent(&mut self) -> ParseResult<Option<u32>> {
        if !self.check(Kind::LeftBracket) {
            return Ok(None);
        }
        self.advance(); // consume [
        let extent = if self.check(Kind::IntegerLiteral) {
            let tok = self.advance();
            tok.slice(self.source).parse::<u32>().unwrap_or(0)
        } else {
            if !self.check(Kind::RightBracket) {
                self.parse_expression_dropped();
            }
            0
        };
        self.expect_kind(Kind::RightBracket, "Expected ']' after the extent")?;
        Ok(Some(extent))
    }

    /// Statement keywords that lex as `Kind::Identifier`: the operating system
    /// commands `VMS`, `BTOS`, `CTOS`, `OS2` and `OS400`, and `LOAD`, `UNLOAD`
    /// and `USE`.
    fn try_dispatch_identifier_statement(&mut self) -> Option<ParseResult<StmtId>> {
        // LOAD "key" [BASE-KEY "root"]. / UNLOAD "key". / USE "key". — Windows registry access.
        // These are not dedicated lexer kinds; detect by identifier name.
        let tok = self.peek();
        let text = tok.slice(self.source);
        if ["vms", "btos", "ctos", "os2", "os400"]
            .iter()
            .any(|command| text.eq_ignore_ascii_case(command))
        {
            self.advance();
            let (_, hi) = self.skip_to_statement_end();
            return Some(Ok(self.skipped_stmt_value_operands(hi)));
        }
        if text.eq_ignore_ascii_case("load")
            || text.eq_ignore_ascii_case("unload")
            || text.eq_ignore_ascii_case("use")
        {
            let (_, hi) = self.skip_to_period();
            return Some(Ok(self.skipped_stmt(hi)));
        }
        None
    }

    /// Consume an optional `IN FRAME/BROWSE name` qualifier.
    fn skip_in_frame_or_browse(&mut self) {
        // Consume optional "IN FRAME/BROWSE framename" qualifier between target and '='
        // e.g. widget:attribute IN FRAME ftab1 = value NO-ERROR.
        // e.g. field:screen-value IN BROWSE bname = value.
        if self.at_in_widget_phrase() {
            self.advance(); // consume IN
            self.advance(); // consume the widget type
            self.consume_widget_name();
        }
    }

    /// An assignment, or an expression evaluated for its effect (a call).
    fn parse_expression_statement(&mut self) -> ParseResult<StmtId> {
        // Parse left-hand assignment, stop before comparison operators
        let left = self.parse_additive()?;
        self.skip_in_frame_or_browse();

        // Compound assignment operators: +=, -=, *=, /=
        if matches!(
            self.peek().kind,
            Kind::PlusEquals | Kind::MinusEquals | Kind::StarEquals | Kind::SlashEquals
        ) {
            self.advance();
            let value = self.parse_expression()?;
            self.parse_no_error();
            self.expect_period("Expected '.' to end statement")?;
            return Ok(self.stmt(StatementKind::Assignment {
                target: left,
                value,
            }));
        }

        if self.check(Kind::Equals) {
            self.advance();
            let value = self.parse_assignment_value()?;
            // Consume optional IN FRAME/BROWSE qualifier on the value side
            // e.g. handle = widget:attr IN FRAME fname.
            self.skip_in_frame_or_browse();
            // ADM2 xp-property path: consecutive accessor assignments without a
            // leading ASSIGN keyword (gated off when xp-assign is defined).
            //   ghProp:BUFFER-FIELD('a':U):BUFFER-VALUE = 'x':U
            //   ghProp:BUFFER-FIELD('b':U):BUFFER-VALUE = 'y':U.
            // Collect multi-pair into Assign; single pair stays Assignment.
            if self.looks_like_bare_assign_pair_ahead() {
                return self.parse_bare_multi_assign(left, value);
            }
            // Consume optional NO-ERROR trailing clause (e.g. x = func() NO-ERROR.)
            self.parse_no_error();
            self.expect_period("Expected '.' to end statement")?;
            return Ok(self.stmt(StatementKind::Assignment {
                target: left,
                value,
            }));
        }

        // not an assignment, continue parsing as full expression
        let expr = self.finish_expression(left)?;
        self.finish_expression_statement(expr)
    }

    /// ADM2 bare multi-pair assignment without a leading `ASSIGN` keyword.
    fn parse_bare_multi_assign(
        &mut self,
        first_target: ExprId,
        first_value: ExprId,
    ) -> ParseResult<StmtId> {
        let mut assignments = PairScratch::new();
        assignments.push(AssignPair {
            target: first_target,
            value: first_value,
        });
        while self.looks_like_bare_assign_pair_ahead() {
            let target = self.parse_additive()?;
            self.skip_in_frame_or_browse();
            if !self.check(Kind::Equals) {
                // Lookahead said `=` was ahead; if tokens moved under us,
                // stop collecting rather than erroring mid-statement.
                break;
            }
            self.advance(); // '='
            let pair_value = self.parse_assignment_value()?;
            self.skip_in_frame_or_browse();
            if self.check(Kind::When) {
                self.advance();
                self.parse_expression_dropped();
            }
            assignments.push(AssignPair {
                target,
                value: pair_value,
            });
        }
        self.parse_no_error();
        self.expect_period("Expected '.' to end statement")?;
        let assignments = self.stmts.push_assigns(&assignments);
        Ok(self.stmt(StatementKind::Assign { assignments }))
    }

    /// Terminate an expression statement, handling trailing `NO-ERROR` and implicit
    /// output / preprocessor-macro continuations.
    fn finish_expression_statement(&mut self, expr: ExprId) -> ParseResult<StmtId> {
        // Consume optional NO-ERROR trailing clause (e.g. handle:method() NO-ERROR.)
        self.parse_no_error();
        // Fast path: statement ends with period (vast majority of cases).
        if self.check(Kind::Period) {
            self.advance();
            return Ok(self.stmt(StatementKind::ExpressionStatement(expr)));
        }

        // Unified continuation logic for implicit output / preprop macro invocations.
        //
        // ABL allows implicit output via juxtaposed expressions — multiple string
        // literals, field references, function calls, and format keywords (skip,
        // space, format, etc.) placed side-by-side with no commas.  This is the
        // dominant pattern in web-facing ABL files (WebSpeed's {&OUT} macro, bare
        // string output, function calls like get-copy() followed by display items).
        //
        // Also handles preprop macros with trailing arguments:
        //   {&out} "<h1>" smessage "</h1>".
        //
        // When a standalone preprop macro like {&leave-logic} expands to a complete
        // statement at compile time (including its own period), the next token will
        // be a statement boundary — we return without consuming.
        //
        // Safety: relies on the negative guard (can_start_statement) to prevent
        // absorbing new statements as continuation tokens.
        if !self.at_end() {
            let next = self.peek().kind;
            // Negative guard: if the next token starts a new statement, don't absorb it.
            let next_is_new_statement = can_start_statement(next)
                || matches!(
                    next,
                    Kind::PreprocIf
                        | Kind::PreprocElse
                        | Kind::PreprocElseif
                        | Kind::PreprocEndif
                        | Kind::PreprocScopedDefine
                        | Kind::PreprocGlobalDefine
                        | Kind::PreprocUndefine
                        | Kind::KwReturn
                        | Kind::End
                        | Kind::KwElse
                        | Kind::Leave
                        | Kind::Next
                );
            let next_is_block_label = Self::can_be_identifier(next)
                && self.check_at(1, Kind::Colon)
                && self.block_keyword_follows_label_colon();

            if !next_is_new_statement && !next_is_block_label {
                let tail = self.skip_tail_to_statement_end();
                return Ok(self.stmt_with_tail(StatementKind::ExpressionStatement(expr), tail));
            }
            // Next token is a new statement — treat current expression as
            // already-terminated (preprop macro expanded its own period).
            return Ok(self.stmt(StatementKind::ExpressionStatement(expr)));
        }

        self.expect_period("Expected '.' to end statement")?;
        Ok(self.stmt(StatementKind::ExpressionStatement(expr)))
    }

    // parse define variable as type [no-undo] [initial]
    fn parse_define_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume DEFINE

        // Skip optional preprocessor/include-arg references that may appear as modifiers
        // e.g., `DEF {&ns} VAR` or `DEF {1} SHARED TEMP-TABLE`
        while self.check(Kind::Preprop) || self.check(Kind::IncludeArgReference) {
            self.advance();
        }

        // parse INPUT/OUTPUT/RETURN parameters
        if matches!(
            self.peek().kind,
            Kind::Input | Kind::Output | Kind::InputOutput | Kind::KwReturn
        ) {
            return self.parse_define_parameter();
        }
        // DEFINE PARAMETER BUFFER b FOR [TEMP-TABLE] tt.
        //
        // Buffer parameters carry no direction in ABL — the buffer binds to the
        // caller's, so INPUT/OUTPUT would be meaningless — which is why this
        // spelling never reaches the direction-led dispatch above. Recorded as
        // `Input`, matching what the `DEFINE INPUT PARAMETER BUFFER` path
        // already produces; nothing downstream distinguishes them.
        if self.check(Kind::Parameter) && self.peek_at(1).kind == Kind::Buffer {
            return self.parse_define_buffer_parameter();
        }

        let modifiers = self.parse_define_modifiers();
        if self.check(Kind::Property) {
            let access = modifiers.access.unwrap_or(AccessModifier::Public);
            return self.parse_define_property(access, modifiers);
        }
        // DEFINE EVENT
        if self.check(Kind::Event) {
            return self.parse_define_event(modifiers);
        }

        // Parse SERIALIZABLE / NON-SERIALIZABLE (dataset-specific, before DATASET keyword)
        let serializable = self.check(Kind::Serializable) && {
            self.advance();
            true
        };
        let non_serializable = !serializable && self.check(Kind::NonSerializable) && {
            self.advance();
            true
        };
        // DEFINE DATASET
        if self.check(Kind::Dataset) {
            let serial = DatasetSerialFlags {
                serializable,
                non_serializable,
            };
            return self.parse_define_dataset(modifiers, serial);
        }
        // DEFINE DATA-SOURCE
        if self.check(Kind::DataSource) {
            return self.parse_define_data_source(modifiers.access, modifiers.is_static);
        }
        // Any other member keeps its access modifier and STATIC.
        // DEFINE TEMP-TABLE
        // DEFINE WORKFILE / WORK-TABLE — legacy synonyms for DEFINE TEMP-TABLE.
        if matches!(
            self.peek().kind,
            Kind::TempTable | Kind::Workfile | Kind::WorkTable
        ) {
            return self.parse_define_temp_table(modifiers);
        }
        // DEFINE BUFFER
        if self.check(Kind::Buffer) {
            return self.parse_define_buffer(modifiers);
        }
        // DEFINE STREAM
        if self.check(Kind::Stream) {
            return self.parse_define_stream();
        }
        // DEFINE FRAME
        if self.check(Kind::Frame) {
            return self.parse_define_frame();
        }
        // DEFINE QUERY — skip to statement end (may contain table.field references).
        // Marked as a table candidate (#130): the FOR clause names the temp-tables
        // or tables the query is defined over, and a table used only here would
        // otherwise look unread.
        if self.check(Kind::Query) {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_table_stmt(hi));
        }
        // UI widget definitions — DEFINE BROWSE, RECTANGLE, BUTTON, IMAGE, MENU, SUB-MENU
        // etc. that are not separately handled. The widget name is declared; the
        // rest of the statement is a skipped tail.
        if self.check(Kind::Identifier) || Self::is_widget_type_kind(self.peek().kind) {
            return self.parse_define_widget();
        }
        self.parse_define_variable(modifiers)
    }

    /// `DEFINE PARAMETER BUFFER b FOR [TEMP-TABLE] tt.`.
    fn parse_define_buffer_parameter(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume PARAMETER
        self.advance(); // consume BUFFER
        let name = self.parse_identifier()?;
        self.expect_kind(Kind::KwFor, "Expected FOR after buffer parameter name")?;
        // FOR TEMP-TABLE tt is the explicit spelling of FOR tt.
        if self.check(Kind::TempTable) {
            self.advance();
        }
        let target = self.parse_record_name()?;
        self.expect_period("Expected '.' after parameter definition")?;
        Ok(self.stmt(StatementKind::DefineParameter {
            direction: ParameterDirection::Input,
            param_type: ParameterType::Buffer { name, target },
        }))
    }

    /// Consume `OVERRIDE` when it precedes a member modifier, `PROPERTY` or `EVENT`,
    /// and say whether it did.
    fn parse_define_override(&mut self) -> bool {
        let found = self.check(Kind::Override)
            && matches!(
                self.peek_at(1).kind,
                Kind::Property
                    | Kind::Event
                    | Kind::Public
                    | Kind::Private
                    | Kind::Protected
                    | Kind::PackagePrivate
                    | Kind::PackageProtected
                    | Kind::Abstract
            );
        if found {
            self.advance();
        }
        found
    }

    /// Parse optional `[NEW [GLOBAL]] SHARED`, access, `STATIC`, `ABSTRACT`, and `OVERRIDE`.
    fn parse_define_modifiers(&mut self) -> DefineModifiers {
        // Parse optional NEW [GLOBAL] SHARED / SHARED. These three modes are
        // mutually exclusive by construction (see ast-invariants.md §12): the
        // GLOBAL form sets `is_new_global_shared`, plain NEW sets
        // `is_new_shared`, and the SHARED-only consumer form sets `is_shared`.
        let mut is_new_shared = false;
        let mut is_new_global_shared = false;
        if self.check(Kind::New) && matches!(self.peek_at(1).kind, Kind::Shared | Kind::Global) {
            self.advance(); // consume NEW
            if self.check(Kind::Global) {
                self.advance();
                is_new_global_shared = true;
            } else {
                is_new_shared = true;
            }
            if self.check(Kind::Shared) {
                self.advance();
            }
        }
        let is_shared = if !is_new_shared && !is_new_global_shared && self.check(Kind::Shared) {
            self.advance();
            true
        } else {
            false
        };

        // OVERRIDE restates an inherited property or event and may sit on either
        // side of the access modifier or of ABSTRACT; only an event records it.
        let mut is_override = self.parse_define_override();
        // OO-ABL: DEFINE [access] [STATIC] PROPERTY/DATASET/DATA-SOURCE ...
        // Check for access modifier before PROPERTY/VARIABLE/TEMP-TABLE
        let access = self.parse_access_modifier();
        is_override |= self.parse_define_override();

        // Check for STATIC after access modifier (or before it — both orders valid)
        let is_static = if self.check(Kind::KwStatic) {
            self.advance();
            true
        } else {
            false
        };
        // If STATIC came before access modifier, check for access modifier again
        let access = if access.is_none() {
            self.parse_access_modifier().or(access)
        } else {
            access
        };
        // Check for ABSTRACT (used by DEFINE EVENT)
        let is_abstract = if self.check(Kind::Abstract) {
            self.advance();
            true
        } else {
            false
        };
        is_override |= self.parse_define_override();

        // Skip preprocessor/include-arg references that expand to modifiers at
        // compile time (e.g. `DEF SHARED {2} {3} TEMP-TABLE`).  The first skip
        // loop above handles refs before SHARED; this one handles refs between
        // SHARED/access/STATIC and the keyword (VARIABLE, TEMP-TABLE, etc.).
        while self.check(Kind::Preprop) || self.check(Kind::IncludeArgReference) {
            self.advance();
        }

        DefineModifiers {
            access,
            is_static,
            is_abstract,
            is_override,
            is_new_shared,
            is_shared,
            is_new_global_shared,
        }
    }

    /// UI widget definitions (`DEFINE BUTTON/BROWSE/... name ...`).
    fn parse_define_widget(&mut self) -> ParseResult<StmtId> {
        if Self::can_be_identifier(self.peek_nth_non_comment(2).kind) {
            self.advance(); // consume the widget type
            let name = self.parse_identifier()?;
            let range = self.skip_definition_tail();
            let tail = self.skipped_tail(range);
            return Ok(self.stmt_with_tail(StatementKind::DefineWidget { name }, tail));
        }
        let (_, hi) = self.skip_definition_tail();
        Ok(self.skipped_stmt(hi))
    }

    /// `DEFINE [modifiers] VARIABLE name AS type | LIKE field [options].`.
    fn parse_define_variable(&mut self, modifiers: DefineModifiers) -> ParseResult<StmtId> {
        // DEFINE VARIABLE / DEFINE VAR
        if self.check(Kind::Variable) {
            self.advance(); // consume VARIABLE or VAR
        } else {
            return Err(ParseError {
                message: "Expected VARIABLE, VAR, TEMP-TABLE, BUFFER, STREAM, FRAME, \
                          DATASET, DATA-SOURCE, or EVENT after DEFINE"
                    .to_string(),
                span: tok_span(self.peek()),
            });
        }

        // Name (use parse_identifier so compound preprop names like {&pre}inc_whse-time work)
        let name = self.parse_identifier().map_err(|_| ParseError {
            message: "Expected variable name after DEFINE VARIABLE".to_string(),
            span: self.current_span(),
        })?;

        // Consume optional INIT/INITIAL value appearing before AS/LIKE (some legacy code style)
        if self.check(Kind::Initial) {
            self.advance();
            if !matches!(
                self.peek().kind,
                Kind::KwAs | Kind::Like | Kind::NoUndo | Kind::Period
            ) {
                self.parse_expression_dropped();
            }
        }

        // parse optional no-undo, initial, and extent
        let mut no_undo = false;
        // Some coding styles write NO-UNDO before AS/LIKE; consume it here so
        // parse_type_source() sees the type-source keyword next.
        if self.check(Kind::NoUndo) {
            self.advance();
            no_undo = true;
        }

        // parse type source (AS type | LIKE field), with an `EXTENT` right
        // after the type. `0` is a dynamic extent, as is a size the parser
        // cannot read.
        let (type_source, type_extent) = self.parse_type_source_with_extent()?;
        let mut extent = type_extent.map(|e| match e {
            oxabl_ast::ParameterExtent::Fixed(n) => n,
            oxabl_ast::ParameterExtent::Indeterminate
            | oxabl_ast::ParameterExtent::Unresolved(_) => 0,
        });
        let mut initial_value = None;
        let tail =
            self.parse_define_variable_options(&mut no_undo, &mut initial_value, &mut extent)?;

        if tail.is_none() {
            self.expect_period("Expected '.' to end statement")?;
        }
        Ok(self.stmt_with_tail(
            StatementKind::VariableDeclaration {
                name,
                type_source,
                initial_value,
                no_undo,
                extent,
                access: modifiers.access,
                is_static: modifiers.is_static,
                is_new_shared: modifiers.is_new_shared,
                is_shared: modifiers.is_shared,
                is_new_global_shared: modifiers.is_new_global_shared,
            },
            tail,
        ))
    }

    /// Trailing options of `DEFINE VARIABLE`. Returns `Some(tail)` when `VIEW-AS` or
    /// `SIZE` consumes the rest of the statement through its terminating period.
    fn parse_define_variable_options(
        &mut self,
        no_undo: &mut bool,
        initial_value: &mut Option<ExprId>,
        extent: &mut Option<u32>,
    ) -> ParseResult<Option<Box<SkippedTail>>> {
        loop {
            match self.peek().kind {
                Kind::NoUndo => {
                    self.advance();
                    *no_undo = true;
                }
                Kind::Initial => {
                    self.advance();
                    // Array initial syntax: INITIAL [val1, val2, ...]
                    if self.check(Kind::LeftBracket) {
                        self.skip_bracketed_initial();
                    } else {
                        *initial_value = Some(self.parse_expression()?);
                    }
                }
                Kind::Extent => {
                    self.advance();
                    // Extent can be followed by number, preprocessor reference, or nothing (dynamic)
                    if self.check(Kind::IntegerLiteral) {
                        let ext_token = self.advance();
                        *extent = Some(ext_token.slice(self.source).parse::<u32>().unwrap_or(0));
                    } else if self.check(Kind::Preprop) || self.check(Kind::IncludeArgReference) {
                        // e.g. EXTENT {&DEPTH_MAX} — treat as dynamic extent
                        self.advance();
                        *extent = Some(0);
                    }
                }
                Kind::Decimals => {
                    self.advance();
                    // Consume optional integer argument
                    if self.check(Kind::IntegerLiteral) {
                        self.advance();
                    }
                }
                Kind::CaseSensitive => {
                    self.advance();
                }
                Kind::Format | Kind::Form | Kind::Label | Kind::ColumnLabel | Kind::Help => {
                    self.advance();
                    self.skip_format_value();
                }
                // UI display options (VIEW-AS, SIZE) — when we hit VIEW-AS or SIZE, the
                // remaining variable options are entirely UI-related.  Skip to the statement
                // end using the field-access-aware helper so that dots inside numeric
                // size specs (e.g. 24.4 or .62) are not mistaken for the terminator.
                Kind::ViewAs | Kind::Size | Kind::Triggers => {
                    // AppBuilder-style declarations put NO-UNDO after the UI options.
                    let (lo, hi) = self.skip_definition_tail();
                    *no_undo |= self
                        .tokens
                        .get(lo..hi)
                        .is_some_and(|tokens| tokens.iter().any(|t| t.kind == Kind::NoUndo));
                    return Ok(self.skipped_tail((lo, hi)));
                }
                _ => {
                    if !self.parse_variable_widget_option()? {
                        return Ok(None);
                    }
                }
            }
        }
    }

    /// Read one option of `DEFINE VARIABLE` that only its widget uses. Returns
    /// whether it read one.
    fn parse_variable_widget_option(&mut self) -> ParseResult<bool> {
        let start = self.current;
        if self.at_widget_option_with_operand() {
            self.advance();
            self.parse_expression()?;
        } else if self.peek_text_eq_ignore_ascii_case("DROP-TARGET") {
            self.advance();
        } else if self.check(Kind::Not) && self.check_at(1, Kind::CaseSensitive) {
            self.advance();
            self.advance();
        } else {
            return Ok(false);
        }
        self.note_dropped(start);
        Ok(true)
    }

    /// Whether the current word is a widget option that takes one expression.
    fn at_widget_option_with_operand(&self) -> bool {
        // Each option with its shortest abbreviation.
        const WITH_OPERAND: [(&str, usize); 7] = [
            ("BGCOLOR", 3),
            ("FGCOLOR", 3),
            ("DCOLOR", 6),
            ("PFCOLOR", 3),
            ("FONT", 4),
            ("MOUSE-POINTER", 7),
            ("CONTEXT-HELP-ID", 15),
        ];
        WITH_OPERAND
            .iter()
            .any(|&(full, shortest)| self.peek_abbreviates(full, shortest))
    }

    /// Whether an operand follows the option word at the cursor. Without one
    /// the word is the name of the next item, as for a variable `fgc`.
    fn has_option_operand(&self) -> bool {
        !matches!(
            self.peek_at(1).kind,
            Kind::Period
                | Kind::With
                | Kind::Except
                | Kind::NoError
                | Kind::Format
                | Kind::Label
                | Kind::ColumnLabel
                | Kind::When
                | Kind::At
                | Kind::ViewAs
                | Kind::Skip
                | Kind::Space
                | Kind::NoLabels
                | Kind::LeftBracket
                | Kind::Eof
        )
    }

    /// Whether the current word is `full`, or its start with `shortest` letters
    /// or more.
    fn peek_abbreviates(&self, full: &str, shortest: usize) -> bool {
        let word = self.peek().slice(self.source);
        word.len() >= shortest
            && full
                .get(..word.len())
                .is_some_and(|start| start.eq_ignore_ascii_case(word))
    }

    /// Consume a bracketed array `INITIAL [...]` clause. Returns the range of
    /// its tokens.
    fn skip_bracketed_initial(&mut self) -> (usize, usize) {
        let lo = self.current;
        self.advance(); // consume [
        let mut depth = 1usize;
        while depth > 0 && !self.at_end() {
            if self.check(Kind::LeftBracket) {
                depth += 1;
            } else if self.check(Kind::RightBracket) {
                depth -= 1;
            }
            if depth > 0 {
                self.advance();
            }
        }
        if self.check(Kind::RightBracket) {
            self.advance(); // consume ]
        }
        (lo, self.current)
    }

    /// Parse: VAR type name [= value] [, name [= value]]....
    fn parse_var_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume VAR
        let (access, is_static) = self.parse_var_modifiers()?;

        // VAR has no AS keyword and no LIKE: the type comes positionally after VAR.
        if self.check(Kind::Like) {
            return Err(ParseError {
                message: "VAR takes a data type, not LIKE".to_string(),
                span: self.current_span(),
            });
        }
        let type_source = TypeSource::Explicit(self.parse_data_type_at(TypePlace::BeforeName)?);
        let extent = self.parse_var_extent()?;
        let shape = VarShape {
            type_source,
            extent,
            access,
            is_static,
        };

        // A single name, the common case, needs no list and no type clone.
        let first = self.parse_var_declarator()?;
        if !self.check(Kind::Comma) {
            let stmt = self.var_declaration(first, shape);
            self.expect_period("Expected '.' to end statement")?;
            return Ok(stmt);
        }

        // A local list, not the scratch stack: a `?` below must not leave ids on it.
        let mut declarations: SmallVec<[StmtId; 8]> = SmallVec::new();
        declarations.push(self.var_declaration(first, shape.clone()));
        while self.check(Kind::Comma) {
            self.advance(); // consume ,
            let next = self.parse_var_declarator()?;
            declarations.push(self.var_declaration(next, shape.clone()));
        }

        self.expect_period("Expected '.' to end statement")?;

        let declarations = self.push_stmt_list(&declarations);
        Ok(self.stmt(StatementKind::VariableDeclarationList(declarations)))
    }

    /// Parse one `name [= value]` of a VAR statement.
    fn parse_var_declarator(&mut self) -> ParseResult<VarDeclarator> {
        if !Self::can_be_identifier(self.peek().kind) {
            return Err(ParseError {
                message: "Expected variable name".to_string(),
                span: self.current_span(),
            });
        }
        let name_token = self.advance();
        let name = Identifier {
            span: tok_span(&name_token),
            name: self.names.intern(name_token.slice(self.source)),
        };

        let mut tail = None;
        let initial_value = if self.check(Kind::Equals) {
            self.advance();
            // `= [a, b]` for an array: the elements are expressions that the
            // tree does not hold, so their names go to the skipped tail.
            if self.check(Kind::LeftBracket) {
                let range = self.skip_bracketed_initial();
                tail = self.skipped_tail(range);
                None
            } else {
                Some(self.parse_expression()?)
            }
        } else {
            None
        };

        let span = Span {
            start: name_token.start,
            end: self.prev_end(),
        };
        Ok(VarDeclarator {
            name,
            initial_value,
            span,
            tail,
        })
    }

    /// The `VariableDeclaration` of one VAR declarator.
    fn var_declaration(
        &mut self,
        VarDeclarator {
            name,
            initial_value,
            span,
            tail,
        }: VarDeclarator,
        shape: VarShape,
    ) -> StmtId {
        let kind = StatementKind::VariableDeclaration {
            name,
            type_source: shape.type_source,
            initial_value,
            no_undo: true, // VAR implies NO-UNDO
            extent: shape.extent,
            access: shape.access,
            is_static: shape.is_static,
            // VAR has no SHARED syntax.
            is_new_shared: false,
            is_shared: false,
            is_new_global_shared: false,
        };
        let id = self.stmt_with_tail(kind, tail);
        self.stmt_mut(id).span = span;
        id
    }

    fn parse_define_parameter(&mut self) -> ParseResult<StmtId> {
        // Parse direction (INPUT, OUTPUT, INPUT-OUTPUT, or RETURN)
        let direction = match self.peek().kind {
            Kind::Input => {
                self.advance();
                ParameterDirection::Input
            }
            Kind::Output => {
                self.advance();
                ParameterDirection::Output
            }
            Kind::InputOutput => {
                self.advance();
                ParameterDirection::InputOutput
            }
            Kind::KwReturn => {
                self.advance();
                ParameterDirection::Return
            }
            _ => unreachable!("parse_define_parameter called without INPUT/OUTPUT/RETURN token"),
        };

        // Expect PARAMETER keyword
        self.expect_kind(Kind::Parameter, "Expected PARAMETER after INPUT/OUTPUT")?;

        // Dispatch on parameter type
        let param_type = match self.peek().kind {
            // TABLE FOR tt-name [APPEND] [BIND] [BY-VALUE]
            Kind::Table => self.parse_define_handle_parameter(HandleParamKind::Table, true)?,
            // TABLE-HANDLE handle [APPEND] [BIND] [BY-VALUE]
            Kind::TableHandle => {
                self.parse_define_handle_parameter(HandleParamKind::TableHandle, false)?
            }
            // DATASET FOR ds-name [APPEND] [BIND] [BY-VALUE]
            Kind::Dataset => self.parse_define_handle_parameter(HandleParamKind::Dataset, true)?,
            // DATASET-HANDLE handle [APPEND] [BIND] [BY-VALUE]
            Kind::DatasetHandle => {
                self.parse_define_handle_parameter(HandleParamKind::DatasetHandle, false)?
            }
            // BUFFER buf FOR table. `buffer AS INTEGER` names a parameter.
            Kind::Buffer if !matches!(self.peek_at(1).kind, Kind::KwAs | Kind::Like) => {
                self.advance();
                let name = self.parse_identifier()?;
                self.expect_kind(Kind::KwFor, "Expected FOR after buffer name")?;
                if self.check(Kind::TempTable) {
                    self.advance();
                }
                let target = self.parse_record_name()?;
                ParameterType::Buffer { name, target }
            }
            // Standard: name [INIT value] [NO-UNDO] AS type [NO-UNDO] or LIKE field [NO-UNDO]
            _ => self.parse_define_variable_parameter()?,
        };

        self.expect_period("Expected '.' after parameter definition")?;

        Ok(self.stmt(StatementKind::DefineParameter {
            direction,
            param_type,
        }))
    }

    /// `TABLE FOR tt`, `TABLE-HANDLE h`, `DATASET FOR ds`, or `DATASET-HANDLE h` parameter.
    fn parse_define_handle_parameter(
        &mut self,
        kind: HandleParamKind,
        expect_for: bool,
    ) -> ParseResult<ParameterType> {
        self.advance();
        if expect_for {
            let msg = match kind {
                HandleParamKind::Table => "Expected FOR after TABLE",
                _ => "Expected FOR after DATASET",
            };
            self.expect_kind(Kind::KwFor, msg)?;
        }
        let name = self.parse_identifier()?;
        let passing = self.parse_handle_passing_options();
        Ok(ParameterType::Handle {
            kind,
            name,
            passing,
        })
    }

    /// Standard variable parameter: `name [INIT v] [NO-UNDO] AS type | LIKE field [opts]`.
    fn parse_define_variable_parameter(&mut self) -> ParseResult<ParameterType> {
        let name = self.parse_identifier()?;
        // Consume optional INIT value before AS/LIKE (some code specifies INIT first)
        if self.check(Kind::Initial) {
            self.advance();
            self.parse_expression_dropped();
        }
        // NO-UNDO may appear before AS/LIKE (e.g. DEF INPUT PARAM p NO-UNDO LIKE t.f)
        let mut no_undo = self.check(Kind::NoUndo);
        if no_undo {
            self.advance();
        }
        let (type_source, mut extent) = self.parse_type_source_with_extent()?;
        loop {
            match self.peek().kind {
                Kind::NoUndo => {
                    self.advance();
                    no_undo = true;
                }
                Kind::Decimals => {
                    self.advance();
                    // Consume optional integer argument
                    if self.check(Kind::IntegerLiteral) {
                        self.advance();
                    }
                }
                Kind::Format | Kind::Form | Kind::Label | Kind::ColumnLabel | Kind::Help => {
                    self.advance();
                    self.skip_format_value();
                }
                Kind::Initial => {
                    self.advance();
                    // Consume the initial value expression
                    self.parse_expression_dropped();
                }
                Kind::Extent => extent = self.parse_extent_clause(),
                Kind::CaseSensitive | Kind::FindCaseSensitive => {
                    self.advance();
                }
                _ => break,
            }
        }
        Ok(ParameterType::Variable {
            name,
            type_source,
            no_undo,
            extent,
        })
    }

    fn parse_handle_passing_options(&mut self) -> HandlePassingOptions {
        let mut opts = HandlePassingOptions::default();
        loop {
            match self.peek().kind {
                Kind::Append => {
                    self.advance();
                    opts.append = true;
                }
                Kind::Bind => {
                    self.advance();
                    opts.bind = true;
                }
                Kind::ByValue => {
                    self.advance();
                    opts.by_value = true;
                }
                _ => break,
            }
        }
        opts
    }

    /// Parse XML and serialization options shared by TEMP-TABLE, BUFFER, and DATASET.
    /// Consumes NAMESPACE-URI, NAMESPACE-PREFIX, XML-NODE-NAME, XML-NODE-TYPE,
    /// SERIALIZE-NAME (all take a string literal or identifier value),
    /// and SERIALIZE-HIDDEN (flag, no value).
    ///
    /// Gives `None` when no option took effect, so the default value has one
    /// representation and a definition with no options allocates nothing.
    fn parse_xml_serialize_options(&mut self) -> Option<Box<XmlSerializeOptions>> {
        let mut opts = XmlSerializeOptions::default();
        loop {
            match self.peek().kind {
                Kind::NamespaceUri => {
                    self.advance();
                    if let Ok(id) = self.parse_string_as_identifier() {
                        opts.namespace_uri = Some(id);
                    }
                }
                Kind::NamespacePrefix => {
                    self.advance();
                    if let Ok(id) = self.parse_string_as_identifier() {
                        opts.namespace_prefix = Some(id);
                    }
                }
                Kind::XmlNodeName => {
                    self.advance();
                    if let Ok(id) = self.parse_string_as_identifier() {
                        opts.xml_node_name = Some(id);
                    }
                }
                Kind::XmlNodeType => {
                    self.advance();
                    if let Ok(id) = self.parse_string_as_identifier() {
                        opts.xml_node_type = Some(id);
                    }
                }
                Kind::SerializeName => {
                    self.advance();
                    if let Ok(id) = self.parse_string_as_identifier() {
                        opts.serialize_name = Some(id);
                    }
                }
                Kind::SerializeHidden => {
                    self.advance();
                    opts.serialize_hidden = true;
                }
                _ => break,
            }
        }
        (opts != XmlSerializeOptions::default()).then(|| Box::new(opts))
    }

    /// Parse a string literal as an Identifier (for XML/serialize option values).
    fn parse_string_as_identifier(&mut self) -> ParseResult<Identifier> {
        if self.check(Kind::StringLiteral) {
            let token = self.advance();
            let raw = token.slice(self.source);
            // Strip quotes from string literal
            let text = if raw.len() >= 2 {
                &raw[1..raw.len() - 1]
            } else {
                raw
            };
            let name = self.names.intern(text);
            Ok(Identifier {
                span: tok_span(&token),
                name,
            })
        } else {
            // Try as regular identifier
            self.parse_identifier()
        }
    }

    // Parse DEFINE TEMP-TABLE
    fn parse_define_temp_table(&mut self, modifiers: DefineModifiers) -> ParseResult<StmtId> {
        // A workfile is never undo-able, so it counts as NO-UNDO.
        let is_workfile = self.check(Kind::Workfile) || self.check(Kind::WorkTable);
        self.advance(); // consume TEMP-TABLE, WORKFILE or WORK-TABLE

        let name = self.parse_identifier()?;
        // Optional NO-UNDO
        let no_undo = if self.check(Kind::NoUndo) {
            self.advance();
            true
        } else {
            is_workfile
        };
        // Parse XML/serialize options (NAMESPACE-URI, SERIALIZE-NAME, etc.)
        let xml_options = self.parse_xml_serialize_options();
        // It stands before `LIKE`; unread, the clause after it is dropped too.
        if self.check(Kind::ReferenceOnly) {
            self.advance();
        }
        let (like_table, validate, use_indexes) = self.parse_temp_table_like_clause()?;

        let mut fields = Vec::new();
        let mut indexes = Vec::new();
        // Parse FIELD and INDEX definitions until period
        while !self.check(Kind::Period) && !self.at_end() {
            if self.check(Kind::Field) {
                fields.push(self.parse_temp_table_field()?);
            } else if self.check(Kind::Index) {
                indexes.push(self.parse_temp_table_index()?);
            } else if can_start_statement(self.peek().kind) {
                // A statement-starting keyword means we likely missed a period
                return Err(ParseError {
                    message: "Expected '.' to end DEFINE TEMP-TABLE (found statement keyword)"
                        .to_string(),
                    span: tok_span(self.peek()),
                });
            } else {
                // Skip unknown tokens in temp-table definition (forward-compatibility)
                let lo = self.current;
                self.advance();
                self.note_dropped(lo);
            }
        }

        self.expect_period("Expected '.' after DEFINE TEMP-TABLE")?;

        Ok(
            self.stmt(StatementKind::DefineTempTable(Box::new(TempTableDef {
                name,
                no_undo,
                like_table,
                validate,
                access: modifiers.access,
                is_static: modifiers.is_static,
                use_indexes,
                fields,
                indexes,
                xml_options,
                is_new_shared: modifiers.is_new_shared,
                is_shared: modifiers.is_shared,
                is_new_global_shared: modifiers.is_new_global_shared,
            }))),
        )
    }

    /// Optional `LIKE [SEQUENTIAL] table [VALIDATE] [USE-INDEX idx [AS PRIMARY]]...`.
    fn parse_temp_table_like_clause(
        &mut self,
    ) -> ParseResult<(Option<Identifier>, bool, Vec<UseIndex>)> {
        // Optional LIKE / LIKE-SEQUENTIAL clause
        if !self.check(Kind::Like) && !self.check(Kind::LikeSequential) {
            return Ok((None, false, Vec::new()));
        }
        self.advance(); // consume LIKE or LIKE-SEQUENTIAL
        let like_table = Some(self.parse_record_name()?);
        // Optional VALIDATE
        let validate = if self.check(Kind::Validate) {
            self.advance();
            true
        } else {
            false
        };
        let mut use_indexes = Vec::new();
        // Optional USE-INDEX clauses
        while self.check(Kind::UseIndex) {
            self.advance(); // consume USE-INDEX
            let idx_name = self.parse_identifier()?;
            let as_primary = if self.check(Kind::KwAs) {
                self.advance();
                self.expect_kind(Kind::Primary, "Expected PRIMARY after AS in USE-INDEX")?;
                true
            } else {
                false
            };
            use_indexes.push(UseIndex {
                name: idx_name,
                as_primary,
            });
        }
        Ok((like_table, validate, use_indexes))
    }

    /// Parse one `FIELD name ...` clause inside `DEFINE TEMP-TABLE`.
    fn parse_temp_table_field(&mut self) -> ParseResult<TempTableField> {
        let field_start = self.current_span().start;
        self.advance(); // consume FIELD
        let field_name = self.parse_identifier()?;

        // Optional EXTENT before AS/LIKE (ABL allows: field name EXTENT n LIKE ...)
        let mut pre_extent: Option<u32> = None;
        if self.check(Kind::Extent) {
            self.advance();
            if self.check(Kind::IntegerLiteral) {
                let ext_token = self.advance();
                pre_extent = ext_token.slice(self.source).parse::<u32>().ok().or(Some(0));
            }
        }

        // Parse type source: AS type or LIKE field [VALIDATE]
        let (type_source, validate) = if self.check(Kind::Like) {
            self.advance();
            let source = self.parse_qualified_identifier()?;
            let field_validate = if self.check(Kind::Validate) {
                self.advance();
                true
            } else {
                false
            };
            (TypeSource::Like { source }, field_validate)
        } else {
            self.expect_kind(Kind::KwAs, "Expected AS or LIKE after field name")?;
            (TypeSource::Explicit(self.parse_data_type()?), false)
        };

        let (initial_value, extent) = self.parse_temp_table_field_options(pre_extent)?;
        Ok(TempTableField {
            name: field_name,
            type_source,
            validate,
            initial_value,
            extent,
            span: Span {
                start: field_start,
                end: self.prev_end(),
            },
        })
    }

    /// Trailing options of a `DEFINE TEMP-TABLE` `FIELD` clause.
    fn parse_temp_table_field_options(
        &mut self,
        mut extent: Option<u32>,
    ) -> ParseResult<(Option<ExprList>, Option<u32>)> {
        // Parse optional field options
        let mut initial_value = None;
        loop {
            match self.peek().kind {
                Kind::Initial => {
                    self.advance();
                    // Handle array initial syntax: INITIAL [val1, val2, ...]
                    if self.check(Kind::LeftBracket) {
                        self.advance(); // consume [
                        let mut values: SmallVec<[ExprId; 8]> = SmallVec::new();
                        if !self.check(Kind::RightBracket) {
                            values.push(self.parse_expression()?);
                            while self.check(Kind::Comma) {
                                self.advance();
                                values.push(self.parse_expression()?);
                            }
                        }
                        self.expect_kind(Kind::RightBracket, "Expected ']' after initial values")?;
                        initial_value = Some(self.push_expr_list(&values));
                    } else {
                        // Scalar initial value
                        let value = self.parse_expression()?;
                        initial_value = Some(self.push_expr_list(&[value]));
                    }
                }
                Kind::Extent => {
                    self.advance();
                    if self.check(Kind::IntegerLiteral) {
                        let ext_token = self.advance();
                        extent = Some(ext_token.slice(self.source).parse::<u32>().unwrap_or(0));
                    }
                }
                Kind::Decimals => {
                    self.advance();
                    // Consume optional integer argument
                    if self.check(Kind::IntegerLiteral) {
                        self.advance();
                    }
                }
                // Skip known field options we don't store in the AST
                Kind::Format | Kind::Form | Kind::Label | Kind::ColumnLabel => {
                    self.advance();
                    // Skip the value (usually a string literal)
                    if self.check(Kind::StringLiteral) {
                        self.advance();
                    }
                }
                _ => break,
            }
        }
        Ok((initial_value, extent))
    }

    /// Parse one `INDEX name ...` clause inside `DEFINE TEMP-TABLE`.
    fn parse_temp_table_index(&mut self) -> ParseResult<TempTableIndex> {
        self.advance(); // consume INDEX
        let index_name = self.parse_identifier()?;

        let mut is_primary = false;
        let mut is_unique = false;
        let mut is_word_index = false;
        // Optional IS or AS prefix (both valid, or neither)
        if self.check(Kind::Is) || self.check(Kind::KwAs) {
            self.advance();
        }
        // Parse flags in any order: PRIMARY, UNIQUE, WORD-INDEX.
        // IS and AS may appear between flags (e.g. "AS UNIQUE IS PRIMARY").
        loop {
            match self.peek().kind {
                Kind::Primary => {
                    self.advance();
                    is_primary = true;
                }
                Kind::Unique => {
                    self.advance();
                    is_unique = true;
                }
                Kind::WordIndex => {
                    self.advance();
                    is_word_index = true;
                }
                // IS/AS can precede each flag: "AS UNIQUE IS PRIMARY"
                Kind::Is | Kind::KwAs => {
                    self.advance();
                }
                _ => break,
            }
        }

        // Parse index fields with optional ASC/DESC direction
        let mut index_fields = Vec::new();
        while Self::can_be_identifier(self.peek().kind)
            && !self.check(Kind::Field)
            && !self.check(Kind::Index)
            && !self.check(Kind::Period)
        {
            let field_name = self.parse_identifier()?;
            let direction = match self.peek().kind {
                Kind::Ascending => {
                    self.advance();
                    Some(SortDirection::Ascending)
                }
                Kind::Descending => {
                    self.advance();
                    Some(SortDirection::Descending)
                }
                _ => None,
            };
            index_fields.push(IndexField {
                name: field_name,
                direction,
            });
        }

        Ok(TempTableIndex {
            name: index_name,
            is_primary,
            is_unique,
            is_word_index,
            fields: index_fields,
        })
    }

    // Parse DEFINE BUFFER name FOR [TEMP-TABLE] table [PRESELECT] [LABEL "str"].
    fn parse_define_buffer(&mut self, modifiers: DefineModifiers) -> ParseResult<StmtId> {
        self.advance(); // consume BUFFER

        let mut name = self.parse_identifier()?;
        // Handle compound names like b-{&preproc} where identifier prefix ends with hyphen
        // and a preprocessor reference follows adjacently (e.g. b-{&line-buffer}).
        if self.check(Kind::Preprop) && self.peek().start == name.span.end {
            let pp = self.advance();
            name.span.end = pp.end;
            let combined = format!("{}{}", self.names.get(name.name), pp.slice(self.source));
            name.name = self.names.intern(&combined);
        }
        self.expect_kind(Kind::KwFor, "Expected FOR after buffer name")?;

        // Check for FOR TEMP-TABLE vs FOR [preproc] table
        let target = if self.check(Kind::TempTable) {
            self.advance();
            self.parse_identifier().map(BufferTarget::TempTable)?
        } else if self.check(Kind::Preprop) {
            let pp = self.advance();
            BufferTarget::Table(Identifier {
                span: tok_span(&pp),
                name: self.names.intern(pp.slice(self.source)),
            })
        } else {
            self.parse_record_name().map(BufferTarget::Table)?
        };

        // Parse XML/serialize options (NAMESPACE-URI, SERIALIZE-NAME, etc.)
        let xml_options = self.parse_xml_serialize_options();

        // Parse optional modifiers
        let mut preselect = false;
        let mut label = None;

        while !self.check(Kind::Period) && !self.at_end() {
            match self.peek().kind {
                Kind::Preselect => {
                    self.advance();
                    preselect = true;
                }
                Kind::Label => {
                    self.advance();
                    if self.check(Kind::StringLiteral) {
                        let token = self.advance();
                        // Strip quotes from string literal
                        let raw = token.slice(self.source);
                        label = Some(raw[1..raw.len() - 1].to_string());
                    }
                }
                _ => {
                    // Skip remaining unknown tokens for forward-compatibility
                    self.advance();
                    if self.check(Kind::StringLiteral) {
                        self.advance();
                    }
                }
            }
        }

        self.expect_period("Expected '.' after DEFINE BUFFER")?;

        Ok(self.stmt(StatementKind::DefineBuffer {
            name,
            target,
            preselect,
            label: label.map(String::into_boxed_str),
            access: modifiers.access,
            is_static: modifiers.is_static,
            xml_options,
            is_new_shared: modifiers.is_new_shared,
            is_shared: modifiers.is_shared,
            is_new_global_shared: modifiers.is_new_global_shared,
        }))
    }

    // Parse DEFINE DATASET statement.
    fn parse_define_dataset(
        &mut self,
        modifiers: DefineModifiers,
        serial: DatasetSerialFlags,
    ) -> ParseResult<StmtId> {
        self.advance(); // consume DATASET

        let name = self.parse_identifier()?;
        // Parse XML/serialize options
        let xml_options = self.parse_xml_serialize_options();

        // Optional REFERENCE-ONLY
        let reference_only = if self.check(Kind::ReferenceOnly) {
            self.advance();
            true
        } else {
            false
        };

        // Expect FOR followed by comma-separated buffer names
        self.expect_kind(Kind::KwFor, "Expected FOR after dataset name")?;
        let mut buffers = vec![self.parse_identifier()?];
        while self.check(Kind::Comma) {
            self.advance();
            buffers.push(self.parse_identifier()?);
        }

        // Parse DATA-RELATION and PARENT-ID-RELATION clauses
        let mut data_relations = Vec::new();
        let mut parent_id_relations = Vec::new();

        while !self.check(Kind::Period) && !self.at_end() {
            if self.check(Kind::DataRelation) {
                data_relations.push(self.parse_data_relation()?);
            } else if self.check(Kind::ParentIdRelation) {
                parent_id_relations.push(self.parse_parent_id_relation()?);
            } else if can_start_statement(self.peek().kind) {
                return Err(ParseError {
                    message: "Expected '.' to end DEFINE DATASET (found statement keyword)"
                        .to_string(),
                    span: tok_span(self.peek()),
                });
            } else {
                // Skip unknown tokens for forward-compatibility
                let lo = self.current;
                self.advance();
                self.note_dropped(lo);
            }
        }

        self.expect_period("Expected '.' after DEFINE DATASET")?;

        Ok(self.stmt(StatementKind::DefineDataset(Box::new(DatasetDef {
            name,
            access: modifiers.access,
            is_static: modifiers.is_static,
            is_new_shared: modifiers.is_new_shared,
            is_shared: modifiers.is_shared,
            is_new_global_shared: modifiers.is_new_global_shared,
            serializable: serial.serializable,
            non_serializable: serial.non_serializable,
            xml_options,
            reference_only,
            buffers,
            data_relations,
            parent_id_relations,
        }))))
    }

    // Parse a DATA-RELATION clause.
    fn parse_data_relation(&mut self) -> ParseResult<DataRelation> {
        self.advance(); // consume DATA-RELATION

        // Optional relation name (if next token is not FOR)
        let name = if !self.check(Kind::KwFor) && Self::can_be_identifier(self.peek().kind) {
            Some(self.parse_identifier()?)
        } else {
            None
        };

        // FOR parent, child
        self.expect_kind(Kind::KwFor, "Expected FOR in DATA-RELATION")?;
        let parent_buffer = self.parse_identifier()?;
        self.expect_kind(Kind::Comma, "Expected ',' between parent and child buffers")?;
        let child_buffer = self.parse_identifier()?;

        // Flags (REPOSITION, NESTED, etc.) and RELATION-FIELDS may appear in any order.
        // Parse them all in a unified loop.
        let mut reposition = false;
        let mut nested = false;
        let mut foreign_key_hidden = false;
        let mut not_active = false;
        let mut recursive = false;
        let mut relation_fields: Vec<(Identifier, Identifier)> = Vec::new();

        loop {
            let tok = self.peek();
            let is_relation_field = self.check(Kind::RelationFields)
                || (self.check(Kind::Identifier)
                    && tok
                        .slice(self.source)
                        .eq_ignore_ascii_case("relation-field"));
            if is_relation_field {
                self.parse_relation_fields(&mut relation_fields)?;
                continue;
            }
            match self.peek().kind {
                Kind::Reposition => {
                    self.advance();
                    reposition = true;
                }
                Kind::Nested => {
                    self.advance();
                    nested = true;
                    // FOREIGN-KEY-HIDDEN can only follow NESTED
                    if self.check(Kind::ForeignKeyHidden) {
                        self.advance();
                        foreign_key_hidden = true;
                    }
                }
                Kind::NotActive => {
                    self.advance();
                    not_active = true;
                }
                Kind::Recursive => {
                    self.advance();
                    recursive = true;
                }
                _ => break,
            }
        }

        Ok(DataRelation {
            name,
            parent_buffer,
            child_buffer,
            relation_fields,
            reposition,
            nested,
            foreign_key_hidden,
            not_active,
            recursive,
        })
    }

    /// `RELATION-FIELDS (parent-field, child-field, ...)` inside `DATA-RELATION`.
    fn parse_relation_fields(
        &mut self,
        out: &mut Vec<(Identifier, Identifier)>,
    ) -> ParseResult<()> {
        self.advance(); // consume RELATION-FIELDS
        self.expect_kind(Kind::LeftParen, "Expected '(' after RELATION-FIELDS")?;
        loop {
            let parent_field = self.parse_identifier()?;
            // Optional table.field qualifier (e.g. ttMethod.id)
            if self.check(Kind::Period) && self.is_field_access_ahead() {
                self.advance();
                self.advance();
            }
            self.expect_kind(Kind::Comma, "Expected ',' between field pair")?;
            let child_field = self.parse_identifier()?;
            // Optional table.field qualifier
            if self.check(Kind::Period) && self.is_field_access_ahead() {
                self.advance();
                self.advance();
            }
            out.push((parent_field, child_field));
            if !self.check(Kind::Comma) {
                break;
            }
            self.advance();
        }
        self.expect_kind(Kind::RightParen, "Expected ')' after RELATION-FIELDS")?;
        Ok(())
    }

    // Parse a PARENT-ID-RELATION clause.
    fn parse_parent_id_relation(&mut self) -> ParseResult<ParentIdRelation> {
        self.advance(); // consume PARENT-ID-RELATION

        // Optional relation name
        let name = if !self.check(Kind::KwFor) && Self::can_be_identifier(self.peek().kind) {
            Some(self.parse_identifier()?)
        } else {
            None
        };

        // FOR parent, child
        self.expect_kind(Kind::KwFor, "Expected FOR in PARENT-ID-RELATION")?;
        let parent_buffer = self.parse_identifier()?;
        self.expect_kind(Kind::Comma, "Expected ',' between parent and child buffers")?;
        let child_buffer = self.parse_identifier()?;

        // PARENT-ID-FIELD id-field
        self.expect_kind(
            Kind::ParentIdField,
            "Expected PARENT-ID-FIELD in PARENT-ID-RELATION",
        )?;
        let id_field = self.parse_identifier()?;

        // Optional PARENT-FIELDS-BEFORE
        let parent_fields_before = if self.check(Kind::ParentFieldsBefore) {
            self.advance();
            self.parse_paren_identifier_list()?
        } else {
            Vec::new()
        };

        // Optional PARENT-FIELDS-AFTER
        let parent_fields_after = if self.check(Kind::ParentFieldsAfter) {
            self.advance();
            self.parse_paren_identifier_list()?
        } else {
            Vec::new()
        };

        Ok(ParentIdRelation {
            name,
            parent_buffer,
            child_buffer,
            id_field,
            parent_fields_before,
            parent_fields_after,
        })
    }

    /// Parse a parenthesized comma-separated list of identifiers: (id1, id2, ...)
    fn parse_paren_identifier_list(&mut self) -> ParseResult<Vec<Identifier>> {
        self.expect_kind(Kind::LeftParen, "Expected '('")?;
        let mut ids = vec![self.parse_identifier()?];
        while self.check(Kind::Comma) {
            self.advance();
            ids.push(self.parse_identifier()?);
        }
        self.expect_kind(Kind::RightParen, "Expected ')'")?;
        Ok(ids)
    }

    // Parse DEFINE DATA-SOURCE statement.
    fn parse_define_data_source(
        &mut self,
        access: Option<AccessModifier>,
        is_static: bool,
    ) -> ParseResult<StmtId> {
        self.advance(); // consume DATA-SOURCE

        let name = self.parse_identifier()?;

        // Expect FOR
        self.expect_kind(Kind::KwFor, "Expected FOR after data-source name")?;

        // Optional QUERY query-name
        let query = if self.check(Kind::Query) {
            self.advance();
            Some(self.parse_identifier()?)
        } else {
            None
        };

        // Parse comma-separated source buffer phrases (optional — may be absent when
        // only a QUERY is specified: DEFINE DATA-SOURCE src FOR QUERY qry.)
        let mut source_buffers = Vec::new();
        while !self.check(Kind::Period)
            && !self.at_end()
            && Self::can_be_identifier(self.peek().kind)
        {
            let buf_name = self.parse_record_name()?;

            // Optional KEYS clause
            let keys = if self.check(Kind::Keys) {
                self.advance();
                self.expect_kind(Kind::LeftParen, "Expected '(' after KEYS")?;

                if self.check(Kind::Rowid) {
                    self.advance();
                    self.expect_kind(Kind::RightParen, "Expected ')' after ROWID")?;
                    Some(DataSourceKeys::Rowid)
                } else {
                    let mut fields = vec![self.parse_identifier()?];
                    while self.check(Kind::Comma) {
                        self.advance();
                        fields.push(self.parse_identifier()?);
                    }
                    self.expect_kind(Kind::RightParen, "Expected ')' after KEYS fields")?;
                    Some(DataSourceKeys::Fields(fields))
                }
            } else {
                None
            };

            source_buffers.push(DataSourceBuffer {
                name: buf_name,
                keys,
            });

            if !self.check(Kind::Comma) {
                break;
            }
            self.advance(); // consume comma
        }

        self.expect_period("Expected '.' after DEFINE DATA-SOURCE")?;

        Ok(self.stmt(StatementKind::DefineDataSource {
            name,
            access,
            is_static,
            query,
            source_buffers,
        }))
    }

    /// Continue parsing an expression after additive level has been parsed
    fn finish_expression(&mut self, left: ExprId) -> ParseResult<ExprId> {
        // Handle comparison operators (except = which we already checked)
        let expr = if self.is_non_equals_comparison_operator() {
            let op_kind = self.advance().kind;
            let right = self.parse_additive()?;
            self.make_comparison(left, op_kind, right)
        } else {
            left
        };

        // Handle AND
        let mut expr = expr;
        while self.check(Kind::And) {
            let lo = self.exprs.get(expr).span.start;
            self.advance();
            let right = self.parse_comparison()?;
            let hi = self.prev_end();
            expr = self.spanned_expr(lo, hi, ExpressionKind::And(expr, right));
        }

        // Handle OR
        while self.check(Kind::Or) {
            let lo = self.exprs.get(expr).span.start;
            self.advance();
            let right = self.parse_and()?;
            let hi = self.prev_end();
            expr = self.spanned_expr(lo, hi, ExpressionKind::Or(expr, right));
        }

        Ok(expr)
    }

    fn is_non_equals_comparison_operator(&self) -> bool {
        matches!(
            self.peek().kind,
            Kind::Eq
                | Kind::NotEqual
                | Kind::LessThan
                | Kind::LessThanOrEqual
                | Kind::GreaterThan
                | Kind::GreaterThanOrEqual
                | Kind::Ne
                | Kind::Lt
                | Kind::Le
                | Kind::Gt
                | Kind::Ge
                | Kind::Begins
                | Kind::Matches
                | Kind::Contains
        )
    }

    fn make_comparison(&mut self, left: ExprId, op: Kind, right: ExprId) -> ExprId {
        let lo = self.exprs.get(left).span.start;
        let kind = match op {
            Kind::Eq => ExpressionKind::Equal(left, right),
            Kind::NotEqual | Kind::Ne => ExpressionKind::NotEqual(left, right),
            Kind::LessThan | Kind::Lt => ExpressionKind::LessThan(left, right),
            Kind::LessThanOrEqual | Kind::Le => ExpressionKind::LessThanOrEqual(left, right),
            Kind::GreaterThan | Kind::Gt => ExpressionKind::GreaterThan(left, right),
            Kind::GreaterThanOrEqual | Kind::Ge => ExpressionKind::GreaterThanOrEqual(left, right),
            Kind::Begins => ExpressionKind::Begins(left, right),
            Kind::Matches => ExpressionKind::Matches(left, right),
            Kind::Contains => ExpressionKind::Contains(left, right),
            _ => unreachable!(),
        };
        let hi = self.prev_end();
        self.spanned_expr(lo, hi, kind)
    }

    /// Parse the whole token stream, returning the statements on a clean parse
    /// or the first error otherwise (fail-fast shape).
    ///
    /// Prefer the top-level `oxabl::parse` convenience for new code: it returns
    /// a [`Program`](crate::Program) with full error recovery, and
    /// [`Program::first_error`](crate::Program::first_error) recovers this
    /// method's fail-fast view without discarding the rest of the parse. This
    /// method is retained for the rare caller that genuinely wants a
    /// `Result`-shaped first-error-only entry point.
    ///
    /// This is the non-`Program` entry point used by the `analyze` CLI path. It
    /// now shares [`parse_program`](Self::parse_program)'s per-statement error
    /// recovery: block bodies no longer bubble the first in-body error out of
    /// the whole file. To preserve this method's original observable contract
    /// (report the first parse error, treat the file as failed), it surfaces the
    /// first accumulated error as `Err`; nothing that previously reported an
    /// error becomes silent. On a clean parse it returns the whole program,
    /// because its statements are read through the program's pools.
    pub fn parse_statements(&mut self) -> ParseResult<Program> {
        let mut program = self.parse_program();
        if program.errors.is_empty() {
            Ok(program)
        } else {
            Err(program.errors.swap_remove(0))
        }
    }

    fn parse_do_statement(&mut self) -> ParseResult<StmtId> {
        let keyword = self.advance(); // Consume DO

        let mut header = DoHeader::default();

        // `DO [FOR b1, b2] [TRANSACTION]`, in either order: strongly scoped
        // buffers and the TRANSACTION keyword.
        loop {
            if self.check(Kind::Transaction) {
                self.advance();
                header.transaction = true;
            } else if self.check(Kind::KwFor) {
                self.skip_strong_scope_buffers(&mut header.records);
            } else {
                break;
            }
        }

        self.skip_stop_after();

        if let Some(counting) = self.parse_do_counting_loop()? {
            header.take_counting(counting);
        }

        self.parse_do_options(&mut header)?;

        // The options may follow the clause too: DO PRESELECT EACH t WHILE ok:
        while self.check(Kind::Preselect) {
            let mut sorted = self.skip_preselect_clause(&mut header.records)?;
            loop {
                let before = self.current;
                self.parse_do_options(&mut header)?;
                // The compiler takes one sort group for the whole clause.
                if !sorted {
                    sorted = self.skip_preselect_sort();
                }
                if self.current == before {
                    break;
                }
            }
        }

        self.skip_with_clause_until_block_open();

        // Accept either ':' or '.' to open the DO body (legacy ABL uses '.')
        if self.check(Kind::Period) {
            self.advance(); // consume '.' as body-start
        } else {
            self.expect_block_colon(tok_span(&keyword), "Expected ':' after DO")?;
        }

        let body = self.parse_block_body()?;
        let on_actions = self.push_expr_list(&header.on_actions);
        let records = self.stmts.push_header_records(&header.records);

        Ok(self.stmt(StatementKind::Do {
            loop_var: header.loop_var,
            from: header.from,
            to: header.to,
            by: header.by,
            while_condition: header.while_condition,
            transaction: header.transaction,
            on_actions,
            records,
            body,
        }))
    }

    /// The WHILE, TRANSACTION and ON phrases of a `DO` header, in any order:
    /// `DO ON ERROR UNDO, LEAVE TRANSACTION WHILE i < 3:`.
    /// The counting loop may also follow WHILE: `DO WHILE more i = 1 TO 10:`.
    fn parse_do_options(&mut self, header: &mut DoHeader) -> ParseResult<()> {
        loop {
            let before = self.current;
            if header.while_condition.is_none() && self.check(Kind::KwWhile) {
                self.advance();
                header.while_condition = Some(self.parse_expression()?);
                if header.loop_var.is_none()
                    && let Some(counting) = self.parse_do_counting_loop()?
                {
                    header.take_counting(counting);
                }
            }
            if self.check(Kind::Transaction) {
                self.advance();
                header.transaction = true;
            }
            header.on_actions.extend(self.parse_block_on_phrases());
            if self.current == before {
                return Ok(());
            }
        }
    }

    /// Consume an optional `STOP-AFTER expr` clause on a `DO` or `REPEAT` header.
    fn skip_stop_after(&mut self) {
        // STOP-AFTER expr: — consume STOP-AFTER and its duration argument
        // STOP-AFTER is an identifier token (not a reserved keyword)
        if self.check(Kind::Identifier) {
            let tok = *self.peek();
            if tok.slice(self.source).eq_ignore_ascii_case("stop-after") {
                self.advance();
                // Consume the duration expression (may be integer literal or identifier)
                if !self.check(Kind::Colon) && !self.at_end() {
                    self.parse_expression_dropped();
                }
            }
        }
    }

    /// Skip an optional `WITH ...` frame phrase before a `:` or `.` block opener.
    fn skip_with_clause_until_block_open(&mut self) {
        // Optional WITH clause before block opener (e.g. WITH FRAME name, WITH WIDTH 255 NO-BOX).
        // The WITH clause can contain many frame options; consume everything until the
        // ':' or '.' that opens the block body.
        if self.check(Kind::With) {
            let lo = self.current;
            self.advance(); // consume WITH
            while !self.at_end() && !self.check(Kind::Colon) && !self.check(Kind::Period) {
                self.advance();
            }
            self.note_dropped(lo);
        }
    }

    /// Parse `var = expr TO expr [BY expr] [IN FRAME f]` of a `DO` header, if
    /// one starts here. The variable may start with a preprocessor reference:
    /// `DO {&tablename}i = 1 TO n`. Leaves the position unchanged when the
    /// tokens are not a counting loop.
    fn parse_do_counting_loop(&mut self) -> ParseResult<Option<DoCountingLoop>> {
        if !(Self::can_be_identifier(self.peek().kind)
            || matches!(self.peek().kind, Kind::Preprop | Kind::IncludeArgReference))
        {
            return Ok(None);
        }
        // peek ahead to see if this is 'var = start to end'
        let saved_pos = self.current;
        let potential_var = self.advance();
        let var_start = potential_var.start;
        let mut var_end = potential_var.end;

        // Consume any directly-adjacent preprop/identifier parts (e.g. i-j-{&sale-type})
        loop {
            let next = self.token_at(self.current);
            if next.start != var_end {
                break;
            }
            if matches!(next.kind, Kind::Preprop | Kind::IncludeArgReference)
                || Self::can_be_identifier(next.kind)
            {
                var_end = self.advance().end;
            } else {
                break;
            }
        }

        if !self.check(Kind::Equals) {
            // not a counting loop
            self.seek(saved_pos);
            return Ok(None);
        }

        let var_name = Identifier {
            span: Span {
                start: var_start,
                end: var_end,
            },
            name: self.names.intern(self.slice(var_start, var_end)),
        };

        self.advance(); // consume =
        let from = self.parse_expression()?;

        // Expect TO, because we have a var and consumed =
        self.expect_kind(Kind::To, "Expected TO in DO loop")?;
        let to = self.parse_expression()?;

        // Optional BY
        let mut by = None;
        if self.check(Kind::By) {
            self.advance();
            by = Some(self.parse_expression()?);
        }

        // Optional IN FRAME <name> after counting loop: DO i = 1 TO n IN FRAME f:
        if self.check(Kind::KwIn) && self.check_at(1, Kind::Frame) {
            self.advance(); // consume IN
            self.advance(); // consume FRAME
            // frame name may be a compound preprop+identifier: {&tablename}f-builder
            if Self::can_be_identifier(self.peek().kind)
                || matches!(self.peek().kind, Kind::Preprop | Kind::IncludeArgReference)
            {
                self.consume_widget_name();
            }
        }

        Ok(Some(DoCountingLoop {
            var: var_name,
            from,
            to,
            by,
        }))
    }

    /// Consume `var = expr TO expr [BY expr]` of a `REPEAT` header, if one
    /// starts here. The variable may be a compound preprocessor+identifier
    /// name (e.g. `{&tablename}i`). Returns whether it consumed one; leaves
    /// the position unchanged when the tokens are not a counting loop.
    fn skip_repeat_counting_loop(&mut self) -> bool {
        if !(Self::can_be_identifier(self.peek().kind)
            || matches!(self.peek().kind, Kind::Preprop | Kind::IncludeArgReference))
        {
            return false;
        }
        let saved_pos = self.current;
        let mut var_end = self.advance().end;
        // Consume any directly-adjacent compound name parts.
        loop {
            let next = self.token_at(self.current);
            if next.start != var_end {
                break;
            }
            if matches!(next.kind, Kind::Preprop | Kind::IncludeArgReference)
                || Self::can_be_identifier(next.kind)
            {
                var_end = self.advance().end;
            } else {
                break;
            }
        }
        if self.check(Kind::Equals) {
            self.advance(); // consume =
            self.parse_expression_dropped(); // from value
            if self.check(Kind::To) {
                self.advance(); // consume TO
                self.parse_expression_dropped(); // to value
                if self.check(Kind::By) {
                    self.advance(); // consume BY
                    self.parse_expression_dropped(); // by value
                }
                // The tree holds no counter for REPEAT, so its name is dropped.
                self.note_dropped(saved_pos);
                return true;
            }
        }
        self.seek(saved_pos); // not a counting loop; backtrack
        false
    }

    fn parse_if_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // Consumes IF

        // If "condition" THEN
        let condition = self.parse_expression()?;

        // Expect THEN (or &THEN when IF appears inside a preprocessor &ELSEIF condition)
        if self.check(Kind::PreprocThen) {
            self.advance();
        } else {
            self.expect_kind(Kind::Then, "Expected THEN after IF condition")?;
        }

        // parse then branch, may be a DO block or single statement.
        //
        // A DO-block branch is parsed by calling `parse_do_statement` directly,
        // which bypasses the `parse_statement` funnel that normally stamps a
        // statement's real full-extent span — so without the explicit stamp
        // below it would keep `Span::DUMMY` (0..0). A zero span makes every
        // span-consuming pass (the formatter's line map, semantic ranges) treat
        // the branch as living at byte 0 / line 0, which mis-indents unrelated
        // leading content. Stamp `lo..prev_end` here, mirroring the funnel. The
        // `parse_statement` arm already carries a correct span; re-stamping it
        // with the identical `lo`/`hi` is a harmless no-op.
        let then_lo = self.peek().start;
        let then_branch = if self.check(Kind::Do) {
            self.parse_do_statement()?
        } else if self.check(Kind::End) {
            // Empty THEN branch: END belongs to the enclosing block, as for ELSE below.
            self.stmt(StatementKind::Empty)
        } else {
            let stmt = self.nested(Self::parse_statement)?;
            // A stray comma may stand between the branch and ELSE.
            self.skip_stray_comma();
            stmt
        };
        let then_end = self.prev_end().max(then_lo);
        self.stmt_mut(then_branch).span = Span {
            start: then_lo,
            end: then_end,
        };

        // Skip any stray bare periods between THEN-branch and ELSE (e.g. double-period `..`
        // from field-access syntax like `hbuffer::table_name..`).
        while self.check(Kind::Period) {
            self.advance();
        }

        // Legacy ABL sometimes embeds an *undefined* preprocessor placeholder
        // (e.g. `{&misc-keys}`) between `End.` and `Else`, used as an
        // extensibility hook for additional `Else If` branches. In
        // unpreprocessed source such a reference lexes as a `Preprop`
        // token, which would otherwise be parsed as a standalone statement
        // and leave the trailing `Else` orphaned. (Under `--preprocess` the
        // preprocessor expands undefined refs to empty, so this never
        // arises there.) If the next meaningful
        // token after one or more `Preprop` references is `Else`, consume
        // those placeholders so the ELSE binds correctly.
        if self.check(Kind::Preprop) {
            let saved = self.current;
            while self.check(Kind::Preprop) {
                self.advance();
                while self.check(Kind::Period) {
                    self.advance();
                }
            }
            if !self.check(Kind::KwElse) {
                // Not an IF placeholder — restore position and let the outer
                // parser handle the Preprop as its own statement.
                self.seek(saved);
            }
        }

        // optional ELSE
        let else_branch = if self.check(Kind::KwElse) {
            self.advance();
            // Same span-stamping rationale as the THEN branch above: the DO and
            // ELSE-IF arms bypass the `parse_statement` funnel, so stamp their
            // real span here to avoid a `Span::DUMMY` (0..0) branch.
            let else_lo = self.peek().start;
            let else_stmt = if self.check(Kind::Do) {
                self.parse_do_statement()?
            } else if self.check(Kind::KwIf) {
                self.nested(Self::parse_if_statement)?
            } else if self.check(Kind::End) {
                // Empty ELSE branch: END belongs to the enclosing DO/FOR/REPEAT block.
                // Don't consume it — the outer block parser handles it.
                self.stmt(StatementKind::Empty)
            } else {
                self.nested(Self::parse_statement)?
            };
            let else_end = self.prev_end().max(else_lo);
            self.stmt_mut(else_stmt).span = Span {
                start: else_lo,
                end: else_end,
            };
            Some(else_stmt)
        } else {
            None
        };

        Ok(self.stmt(StatementKind::If {
            condition,
            then_branch,
            else_branch,
        }))
    }

    fn parse_repeat_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume REPEAT

        // `REPEAT FOR b1, b2 [TRANSACTION]`: strongly scoped buffers.
        let mut records = HeaderRecords::new();
        loop {
            if self.check(Kind::KwFor) {
                self.skip_strong_scope_buffers(&mut records);
            } else if self.check(Kind::Transaction) && self.check_at(1, Kind::KwFor) {
                self.advance();
            } else {
                break;
            }
        }

        // Optional block label before the colon (LABEL: REPEAT)
        // Already handled at statement dispatch level; nothing extra needed here.
        // Optional counting loop: REPEAT var = expr TO expr [BY expr]
        let counted = self.skip_repeat_counting_loop();
        // Optional WHILE, which the counting loop may also follow
        let while_condition = if self.check(Kind::KwWhile) {
            self.advance();
            let condition = self.parse_expression()?;
            if !counted {
                self.skip_repeat_counting_loop();
            }
            Some(condition)
        } else {
            None
        };

        let mut on_actions = self.parse_block_on_phrases();
        // Optional TRANSACTION keyword (e.g. REPEAT TRANSACTION:), which the ON
        // phrases may also follow.
        if self.check(Kind::Transaction) {
            self.advance();
            on_actions.extend(self.parse_block_on_phrases());
        }
        self.skip_stop_after();
        on_actions.extend(self.parse_block_on_phrases());

        // Optional PRESELECT EACH/FIRST/LAST table [lock] [WHERE cond] [lock]
        // Multiple tables may be comma-joined: PRESELECT EACH t1 NO-LOCK, EACH t2 NO-LOCK
        // WHILE and the other options may follow it: REPEAT PRESELECT EACH t WHILE ok:
        let mut while_condition = while_condition;
        while self.check(Kind::Preselect) {
            let mut sorted = self.skip_preselect_clause(&mut records)?;
            loop {
                let before = self.current;
                if while_condition.is_none() && self.check(Kind::KwWhile) {
                    self.advance();
                    while_condition = Some(self.parse_expression()?);
                }
                on_actions.extend(self.parse_block_on_phrases());
                if self.check(Kind::Transaction) {
                    self.advance();
                }
                // The compiler takes one sort group for the whole clause.
                if !sorted {
                    sorted = self.skip_preselect_sort();
                }
                if self.current == before {
                    break;
                }
            }
        }

        // Expect colon (or period for legacy code)
        if self.check(Kind::Period) {
            self.advance();
        } else {
            self.expect_kind(Kind::Colon, "Expected ':' after REPEAT")?;
        }

        let body = self.parse_block_body()?;
        let on_actions = self.push_expr_list(&on_actions);
        let records = self.stmts.push_header_records(&records);

        Ok(self.stmt(StatementKind::Repeat {
            while_condition,
            on_actions,
            records,
            body,
        }))
    }

    /// Skip one `PRESELECT EACH/FIRST/LAST ... [BREAK BY ...]` clause on a `DO` or `REPEAT` header.
    /// Returns whether it took the sort group, which the clause has once.
    fn skip_preselect_clause(&mut self, records: &mut HeaderRecords) -> ParseResult<bool> {
        let preselect_start = self.current;
        self.advance(); // consume PRESELECT
        // Inner loop: handle comma-joined table entries
        loop {
            let phrase_start = self.current;
            // optional qualifier (EACH/FIRST/LAST)
            let mut scan = TableScan::of_qualifier(self.peek().kind);
            if matches!(self.peek().kind, Kind::Each | Kind::First | Kind::Last) {
                self.advance();
            }
            // table/buffer name
            let name = self.skip_record_name()?;
            // optional OF parent-table (buffer join: EACH child OF parent)
            self.skip_of_phrase()?;
            // the record phrase options may come before and after WHERE
            let mut lock = None;
            self.parse_record_options(&mut lock, &mut scan)?;
            if self.check(Kind::KwWhere) {
                self.advance();
                self.parse_expression_dropped();
            }
            self.parse_record_options(&mut lock, &mut scan)?;
            if let (Some(name), Some(phrase)) = (name, self.token_span(phrase_start, self.current))
            {
                records.push(HeaderRecord {
                    name,
                    strength: HeaderStrength::Preselect,
                    phrase,
                });
            }
            // Comma-joined next table entry (EACH/FIRST/LAST follows the comma)?
            if self.check(Kind::Comma)
                && matches!(self.peek_at(1).kind, Kind::Each | Kind::First | Kind::Last)
            {
                self.advance();
                continue;
            }
            break;
        }
        // optional BREAK BY / BY field [BY field ...] — applies to the whole PRESELECT
        let sorted = self.skip_preselect_sort();
        self.note_dropped(preselect_start);
        Ok(sorted)
    }

    /// Skip the sort group `[BREAK] BY field [DESCENDING] [BY ...]` of a
    /// `PRESELECT` clause, which the compiler takes once, before or after the
    /// `WHILE` of the header. A second group is an error, as the compiler's
    /// error 277. Returns whether it took a group.
    fn skip_preselect_sort(&mut self) -> bool {
        let sort_start = self.current;
        if self.check(Kind::KwBreak) {
            self.advance();
        }
        while self.check(Kind::By) {
            self.advance();
            if Self::can_be_identifier(self.peek().kind) {
                self.parse_expression_dropped();
            }
            if self.check(Kind::Descending) || self.check(Kind::Ascending) {
                self.advance();
            }
        }
        self.note_dropped(sort_start);
        self.current != sort_start
    }

    /// Consume the `ERROR` modifier of `RETURN ERROR`; it lexes as an identifier.
    fn eat_error_modifier(&mut self) -> bool {
        let tok = self.peek();
        let is_error = Self::can_be_identifier(tok.kind)
            && tok.slice(self.source).eq_ignore_ascii_case("error");
        if is_error {
            self.advance();
        }
        is_error
    }

    /// Parse the expression after RETURN/THROW unless the statement ends first.
    fn parse_optional_value(&mut self) -> Option<ExprId> {
        if self.check(Kind::Period) || self.at_end() {
            return None;
        }
        self.parse_expression().ok()
    }

    /// Parse the `ON {ERROR|ENDKEY|STOP|QUIT} [UNDO [label]] [, action]` phrases of a
    /// block header. Returns the expression of each `RETURN`/`THROW` action; the
    /// flow builder reads the rest of the phrase from the tokens.
    fn parse_block_on_phrases(&mut self) -> SmallVec<[ExprId; 8]> {
        let mut actions: SmallVec<[ExprId; 8]> = SmallVec::new();
        while self.check(Kind::On) {
            self.advance(); // consume ON
            // the condition (ERROR, ENDKEY, STOP, QUIT: keyword or identifier)
            if !self.at_end() && !self.check(Kind::Colon) && !self.check(Kind::Comma) {
                self.advance();
            }
            if self.check(Kind::Undo) {
                self.advance();
                // optional block label: UNDO TRANS-BLOCK, ...
                if Self::can_be_identifier(self.peek().kind)
                    && !self.check(Kind::Colon)
                    && !self.check(Kind::Comma)
                {
                    self.advance();
                }
            }
            if !self.check(Kind::Comma) {
                continue;
            }
            self.advance(); // consume ','
            match self.peek().kind {
                Kind::Leave | Kind::Retry | Kind::Next => {
                    self.advance();
                    if Self::can_be_identifier(self.peek().kind)
                        && !matches!(self.peek().kind, Kind::Colon | Kind::Transaction)
                    {
                        self.advance();
                    }
                }
                Kind::KwReturn => {
                    self.advance();
                    if !self.eat_error_modifier() && self.check(Kind::NoApply) {
                        self.advance();
                    }
                    actions.extend(self.parse_on_action_value());
                }
                Kind::Throw => {
                    self.advance();
                    actions.extend(self.parse_on_action_value());
                }
                _ => {}
            }
        }
        actions
    }

    /// The value of an `ON` phrase `RETURN`/`THROW` action, absent when the phrase
    /// or the header ends first.
    fn parse_on_action_value(&mut self) -> Option<ExprId> {
        if self.at_end()
            || matches!(
                self.peek().kind,
                Kind::Colon | Kind::Period | Kind::On | Kind::With | Kind::Transaction
            )
        {
            return None;
        }
        self.parse_expression().ok()
    }

    fn parse_return_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume RETURN

        // RETURN ERROR [expr]. — ABL error-throw syntax; ERROR is an identifier modifier.
        // A value that parses cleanly is a throw; anything else is skipped to the period.
        if self.eat_error_modifier() {
            let after_modifier = self.current;
            if let Some(value) = self.parse_optional_value() {
                if self.check(Kind::NoError) {
                    self.advance();
                }
                if self.check(Kind::Period) {
                    self.advance();
                    return Ok(self.stmt(StatementKind::Throw(value)));
                }
                self.seek(after_modifier);
            }
            let tail = self.skip_tail_to_statement_end();
            return Ok(self.stmt_with_tail(StatementKind::Return(None), tail));
        }

        // RETURN NO-APPLY. — standard UI-trigger return keyword. Consumed as a
        // keyword return with no value expression so it is not walked as an
        // undefined identifier (#58 second-pass residual).
        if self.check(Kind::NoApply) {
            self.advance();
            if self.check(Kind::NoError) {
                self.advance();
            }
            self.expect_period("Expected a '.' after RETURN NO-APPLY")?;
            return Ok(self.stmt(StatementKind::Return(None)));
        }

        // Check if there's a return value (not just a period)
        let value = if !self.check(Kind::Period) {
            Some(self.parse_expression()?)
        } else {
            None
        };

        // Consume optional NO-ERROR (e.g. RETURN value NO-ERROR.)
        if self.check(Kind::NoError) {
            self.advance();
        }
        self.expect_period("Expected a '.' after RETURN")?;
        Ok(self.stmt(StatementKind::Return(value)))
    }

    fn parse_for_each(&mut self) -> ParseResult<StmtId> {
        self.advance(); // Consume FOR
        // FOR EACH / FOR FIRST / FOR LAST / FOR NEXT / FOR PREV are all valid.
        // Qualifier may also be omitted: FOR table WHERE ... is valid ABL.
        let scan = TableScan::of_qualifier(self.peek().kind);
        if matches!(
            self.peek().kind,
            Kind::Each | Kind::First | Kind::Last | Kind::Next | Kind::Prev
        ) {
            self.advance();
        }

        // Parse buffer name — may be a preprocessor reference {&find-orders}, a positional
        // include argument {1}, a compound name like {&web}order-line (preprop + adjacent
        // identifier), or a database-qualified name like dictdb._field (db.table dotted form).
        // parse_qualified_identifier → parse_identifier handles all of these: bare identifiers,
        // preprop refs, adjacent preprop+identifier compounds, and hyphenated names.
        let buffer = self.parse_qualified_identifier()?;
        let RecordClauses {
            of_relation,
            where_clause,
            lock,
        } = self.parse_record_clauses(Header::ForEach, scan)?;
        let lock_type = lock.unwrap_or(LockType::ShareLock);

        // Everything from here to the block opener is skipped or parsed and
        // dropped: the joined tables and the BY, WHILE and WITH clauses.
        let header_tail_start = self.current;
        let joins = self.skip_for_each_joins()?;
        let mut on_actions: SmallVec<[ExprId; 8]> = SmallVec::new();
        self.parse_for_each_trailing_clauses(&mut on_actions);
        self.consume_for_each_opener(buffer.span)?;

        let tail = self.skipped_tail((header_tail_start, self.current));
        let body = self.parse_block_body()?;
        let on_actions = self.push_expr_list(&on_actions);
        let joins = self.stmts.push_join_records(&joins);

        Ok(self.stmt_with_tail(
            StatementKind::ForEach {
                buffer,
                of_relation,
                where_clause,
                lock_type,
                on_actions,
                joins,
                body,
            },
            tail,
        ))
    }

    /// The part of a record phrase after its table name, for the first table of
    /// `FOR EACH` and for each table of `OPEN QUERY`.
    fn parse_record_clauses(
        &mut self,
        header: Header,
        mut scan: TableScan,
    ) -> ParseResult<RecordClauses> {
        let query = header == Header::OpenQuery;
        // optional FIELDS / EXCEPT phrase
        self.skip_fields_phrase();
        if query {
            self.skip_outer_join();
        }

        // optional OF clause
        let of_relation = if self.check(Kind::Of) {
            self.advance();
            Some(self.parse_record_name()?)
        } else {
            None
        };
        self.skip_fields_phrase();

        // The lock, USE-INDEX and NO-PREFETCH may come before or after WHERE, in any order.
        let mut lock = None;
        if query {
            self.skip_outer_join();
        }
        let used_index_early = self.parse_record_options(&mut lock, &mut scan)?;
        if query {
            self.skip_outer_join();
        }

        // A query takes no implicit `WHERE`: its own option words would be one.
        let where_clause = self.parse_for_each_where(used_index_early || query)?;

        if query {
            self.skip_outer_join();
        }
        self.parse_record_options(&mut lock, &mut scan)?;
        if query {
            self.skip_outer_join();
            self.parse_record_options(&mut lock, &mut scan)?;
        }
        // Optional NO-WAIT on the table
        if self.check(Kind::NoWait) {
            self.advance();
        }
        Ok(RecordClauses {
            of_relation,
            where_clause,
            lock,
        })
    }

    /// `[LEFT] OUTER-JOIN` of a query's record phrase.
    fn skip_outer_join(&mut self) {
        if self.peek_text_eq_ignore_ascii_case("LEFT")
            && self
                .peek_nth_non_comment(2)
                .slice(self.source)
                .eq_ignore_ascii_case("OUTER-JOIN")
        {
            self.advance();
        }
        if self.peek_text_eq_ignore_ascii_case("OUTER-JOIN") {
            self.advance();
        }
    }

    /// Skip zero or more `USE-INDEX [name]` clauses.
    fn skip_use_index_clauses(&mut self) {
        while self.check(Kind::UseIndex) {
            self.advance();
            // Use parse_identifier() so compound names like {&preproc}-key-name are handled
            self.parse_identifier().ok();
        }
    }

    /// `USING [FRAME name] field [AND [FRAME name] field]...`: the values of the
    /// index fields come from the screen. No pass reads the fields.
    fn skip_using_phrase(&mut self) -> ParseResult<()> {
        let start = self.current;
        self.advance(); // USING
        loop {
            if self.check(Kind::Frame) {
                self.advance();
                self.parse_identifier()?;
            }
            self.parse_qualified_identifier()?;
            if !self.check(Kind::And) {
                break;
            }
            self.advance();
        }
        self.note_dropped(start);
        Ok(())
    }

    /// The record phrase options that stand in any order: the lock, `USE-INDEX <name>`,
    /// `USING`, `NO-PREFETCH` and `TABLE-SCAN`. A second lock is an error. Returns whether it read
    /// a `USE-INDEX`.
    fn parse_record_options(
        &mut self,
        lock: &mut Option<LockType>,
        scan: &mut TableScan,
    ) -> ParseResult<bool> {
        let mut use_index = false;
        loop {
            if self.parse_record_lock(lock)? {
                continue;
            }
            match self.peek().kind {
                Kind::NoPrefetch => {
                    self.advance();
                }
                Kind::UseIndex => {
                    use_index = true;
                    self.skip_use_index_clauses();
                }
                Kind::Using => self.skip_using_phrase()?,
                // Not a keyword of the lexer, as `OUTER-JOIN` is not.
                _ if *scan == TableScan::Open
                    && self.peek_text_eq_ignore_ascii_case("TABLE-SCAN") =>
                {
                    self.advance();
                    *scan = TableScan::Closed;
                }
                _ => return Ok(use_index),
            }
        }
    }

    /// Read one lock phrase of a record phrase into `lock`. A phrase takes one lock, so a
    /// second one, the same or another, is an error. A preprocessor reference stands for text
    /// the parser cannot see: it is read and does not count. Returns whether it read a token.
    pub(crate) fn parse_record_lock(&mut self, lock: &mut Option<LockType>) -> ParseResult<bool> {
        let read = match self.peek().kind {
            Kind::NoLock => LockType::NoLock,
            Kind::ShareLock => LockType::ShareLock,
            Kind::ExclusiveLock => LockType::ExclusiveLock,
            Kind::Preprop => {
                self.advance();
                return Ok(true);
            }
            _ => return Ok(false),
        };
        if lock.is_some() {
            return Err(self.second_lock_error());
        }
        let token = &self.tokens[self.current];
        self.check_lock_spelling(token);
        self.advance();
        *lock = Some(read);
        Ok(true)
    }

    /// The lexer also makes a lock out of two words (`NO LOCK`), which the
    /// compiler refuses (error 247).
    #[inline]
    fn check_lock_spelling(&mut self, token: &Token) {
        // Where the second word of the two would start.
        let separator = match token.kind {
            Kind::NoLock => "no".len(),
            Kind::ShareLock => "share".len(),
            _ => "exclusive".len(),
        };
        let length = (token.end - token.start) as usize;
        let bytes = self.source.as_bytes();
        if length > separator && matches!(bytes[token.start as usize + separator], b' ' | b'\t') {
            self.report_lock_spelling(token);
        }
    }

    #[cold]
    fn report_lock_spelling(&mut self, token: &Token) {
        let words: Vec<&str> = token.slice(self.source).split_ascii_whitespace().collect();
        let error = ParseError {
            message: format!("Write the lock as one keyword: {}", words.join("-")),
            span: tok_span(token),
        };
        self.errors.push(error);
    }

    pub(crate) fn second_lock_error(&self) -> ParseError {
        ParseError {
            message: "A record phrase takes one lock: this lock conflicts with a previous one"
                .to_string(),
            span: self.current_span(),
        }
    }

    /// Read the tokens of an `OPEN QUERY`, modelled or not, and refuse a second lock in
    /// a record phrase. A phrase ends at a comma outside
    /// parentheses; the phrases of a `CAN-FIND` in a `WHERE` sit inside them.
    fn check_open_query_locks(&mut self, (lo, hi): (usize, usize)) -> ParseResult<()> {
        let mut depth = 0u32;
        let mut locked = false;
        let tokens = self.tokens;
        for token in &tokens[lo..hi] {
            match token.kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth = depth.saturating_sub(1),
                Kind::Comma if depth == 0 => locked = false,
                Kind::NoLock | Kind::ShareLock | Kind::ExclusiveLock if depth == 0 => {
                    if locked {
                        return Err(ParseError {
                            message: self.second_lock_error().message,
                            span: tok_span(token),
                        });
                    }
                    locked = true;
                    self.check_lock_spelling(token);
                }
                _ => {}
            }
        }
        Ok(())
    }

    /// Optional explicit or implicit `WHERE` clause on `FOR EACH`.
    fn parse_for_each_where(&mut self, used_index_early: bool) -> ParseResult<Option<ExprId>> {
        // optional WHERE clause — skip if WHERE is immediately followed by ':' / '.' / sort clause
        if self.check(Kind::KwWhere) {
            self.advance();
            if matches!(
                self.peek().kind,
                Kind::Colon | Kind::Period | Kind::KwBreak | Kind::By
            ) {
                return Ok(None);
            }
            return Ok(Some(self.parse_expression()?));
        }
        let implicit_where = !matches!(
            self.peek().kind,
            Kind::Colon
                | Kind::Period
                | Kind::Comma
                | Kind::NoLock
                | Kind::ShareLock
                | Kind::ExclusiveLock
                | Kind::UseIndex
                | Kind::KwBreak
                | Kind::By
                | Kind::KwWhile
                | Kind::NoWait
                | Kind::Transaction
        ) && !self.at_end()
            && !used_index_early
            && Self::can_be_identifier(self.peek().kind);
        if implicit_where {
            // Implicit WHERE: table name came from a preprocessor macro that included WHERE.
            // The expression parser stops naturally at lock types and clause keywords.
            Ok(self.parse_expression().ok())
        } else {
            Ok(None)
        }
    }

    /// Skip comma-joined table phrases of `FOR EACH t1 ..., EACH t2 ...`.
    fn skip_for_each_joins(&mut self) -> ParseResult<SmallVec<[JoinRecord; 4]>> {
        let mut joins = SmallVec::new();
        // ABL JOIN: FOR EACH t1 ..., FIRST/EACH/LAST t2 WHERE ... [, ...]
        // Consume additional joined table phrases separated by commas.
        while self.check(Kind::Comma) {
            self.advance(); // consume ','
            let phrase_start = self.current;
            // Optional qualifier (EACH, FIRST, LAST, NEXT, PREV) for joined table
            let mut scan = TableScan::of_qualifier(self.peek().kind);
            if matches!(
                self.peek().kind,
                Kind::Each | Kind::First | Kind::Last | Kind::Next | Kind::Prev
            ) {
                self.advance();
            }
            // table/buffer name
            let name = self.skip_record_name()?;
            self.skip_fields_phrase();
            // optional OF clause (may appear before or after lock type)
            self.skip_of_phrase()?;
            // each joined table has a record phrase of its own, with one lock
            let mut lock = None;
            self.parse_record_options(&mut lock, &mut scan)?;
            // optional OF clause after lock type (ABL allows: table NO-LOCK OF related)
            self.skip_of_phrase()?;
            // optional WHERE clause
            if self.check(Kind::KwWhere) {
                self.advance();
                self.parse_expression_dropped();
            }
            self.parse_record_options(&mut lock, &mut scan)?;
            if self.check(Kind::NoWait) {
                self.advance();
            }
            if let (Some(name), Some(phrase)) = (name, self.token_span(phrase_start, self.current))
            {
                joins.push(JoinRecord { name, phrase });
            }
        }
        Ok(joins)
    }

    /// Consume `BREAK`/`GROUP`, `BY`, `WHILE`, `TRANSACTION`, `ON`, and `WITH` on `FOR EACH`.
    fn parse_for_each_trailing_clauses(&mut self, on_actions: &mut SmallVec<[ExprId; 8]>) {
        // Handle optional BREAK, GROUP, BY, TRANSACTION, WHILE and ON clauses in any order.
        // ABL allows these interleaved, e.g. TRANSACTION BY field: or BY field TRANSACTION:
        // GROUP BY is a less common sort grouping clause that behaves like BREAK BY.
        loop {
            if self.check(Kind::KwBreak) || self.check(Kind::Group) {
                self.advance();
            } else if self.check(Kind::By) {
                self.advance();
                // consume the sort field expression (stops at ':' or '.')
                if !self.check(Kind::Colon) && !self.check(Kind::Period) {
                    self.parse_expression_dropped();
                }
                // Optional DESCENDING / ASCENDING
                if self.check(Kind::Descending) || self.check(Kind::Ascending) {
                    self.advance();
                }
            } else if self.check(Kind::KwWhile) {
                self.advance();
                self.parse_expression_dropped();
            } else if self.check(Kind::Transaction) {
                self.advance();
            } else if self.check(Kind::On) {
                on_actions.extend(self.parse_block_on_phrases());
            } else {
                break;
            }
        }
        // Optional WITH clause before block opener (e.g. WITH FRAME name, WITH WIDTH 255 NO-BOX).
        // The WITH clause can contain many frame options; consume everything until the
        // ':' or '.' that opens the block body.
        self.skip_with_clause_until_block_open();
    }

    /// Consume the `:` or `.` opening a `FOR EACH` body (skipping unexpanded preproc tokens).
    fn consume_for_each_opener(&mut self, record: Span) -> ParseResult<()> {
        // ABL accepts either ':' or '.' to start the FOR EACH body.
        // Some code uses 'FOR EACH table WHERE cond NO-LOCK.' with a period.
        // Also handle cases where a preprocessor reference expands to include the WHERE clause —
        // in unexpanded source, unrecognized tokens may appear before ':'; skip them.
        // Skip unrecognized tokens (e.g. condition from {&preproc} expansion) until ':' or '.'
        while !self.at_end() && !self.check(Kind::Colon) && !self.check(Kind::Period) {
            self.advance();
        }
        if self.check(Kind::Period) {
            self.advance();
            Ok(())
        } else {
            self.expect_block_colon(record, "Expected ':' after FOR EACH")?;
            Ok(())
        }
    }

    // parse find statements
    fn parse_find_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // Consume FIND

        // parse optional find type
        let find_type = self.parse_find_type();

        // parse buffer/table name — may be database-qualified (dictdb._file) or a compound
        // like b-{&preproc} (identifier + adjacent Preprop).
        // Use parse_qualified_identifier to handle db.table dotted forms on the same line.
        let mut buffer = self.parse_qualified_identifier()?;
        if self.check(Kind::Preprop) && self.peek().start == buffer.span.end {
            let pp = self.advance();
            buffer.span.end = pp.end;
            let combined = format!("{}{}", self.names.get(buffer.name), pp.slice(self.source));
            buffer.name = self.names.intern(&combined);
        }

        // Optional OF clause: FIND customer OF order — shorthand for related-record find
        let mut of = self.parse_of_phrase()?;

        // parse optional key-value (FIND customer <key> syntax,
        // equivalent to find customer where customer.primary-index field eq 1)
        // Key value is present if next token is NOT a clause keyword, lock type, or terminator.
        let key_value = if !self.is_find_clause_start() {
            Some(self.parse_expression()?)
        } else {
            None
        };

        // In ABL, lock type may appear before or after the WHERE clause.
        // Parse an optional leading lock type, then WHERE, then trailing lock type.
        let mut lock = None;
        self.parse_find_options(&mut lock, &mut of)?;

        // parse optional where clause
        let where_clause = if self.check(Kind::KwWhere) {
            self.advance();
            Some(self.parse_expression()?)
        } else {
            None
        };

        // the options may also follow WHERE
        self.parse_find_options(&mut lock, &mut of)?;
        let lock_type = lock.unwrap_or(LockType::ShareLock);

        // parse optional NO-WAIT (can appear before or after NO-ERROR)
        if self.check(Kind::NoWait) {
            self.advance();
        }
        // parse optional no error
        let no_error = self.parse_no_error();
        // parse optional NO-WAIT after NO-ERROR
        if self.check(Kind::NoWait) {
            self.advance();
        }

        self.expect_period("Expected '.' after FIND statement")?;

        Ok(self.stmt(StatementKind::Find {
            find_type,
            buffer,
            of,
            key_value,
            where_clause,
            lock_type,
            no_error,
        }))
    }

    /// The record options of `FIND`, among which `OF table` may also stand.
    fn parse_find_options(
        &mut self,
        lock: &mut Option<LockType>,
        of: &mut Option<Identifier>,
    ) -> ParseResult<()> {
        let mut scan = TableScan::Closed;
        self.parse_record_options(lock, &mut scan)?;
        if of.is_none() && self.check(Kind::Of) {
            *of = self.parse_of_phrase()?;
            self.parse_record_options(lock, &mut scan)?;
        }
        Ok(())
    }

    /// Optional `FIRST | LAST | NEXT | PREV | CURRENT` modifier of `FIND`.
    fn parse_find_type(&mut self) -> FindType {
        match self.peek().kind {
            Kind::First => {
                self.advance();
                FindType::First
            }
            Kind::Last => {
                self.advance();
                FindType::Last
            }
            Kind::Next => {
                self.advance();
                FindType::Next
            }
            Kind::Prev => {
                self.advance();
                FindType::Prev
            }
            Kind::Current => {
                self.advance();
                FindType::Current
            }
            _ => FindType::Unique,
        }
    }

    // Parse Case statement and when clauses
    fn parse_case_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume CASE
        let expression = self.parse_expression()?;
        // ABL requires ':' as block opener; some code uses '.' — accept either
        if self.check(Kind::Period) {
            self.advance();
        } else {
            self.expect_kind(Kind::Colon, "Expected a ':' after CASE expression")?;
        }

        let mut when_branches = Vec::new();
        while self.check(Kind::When) {
            self.advance();
            let values = self.parse_case_when_values()?;
            self.expect_kind(Kind::Then, "Expected THEN after WHEN value")?;
            let empty_before_end = self.check(Kind::End);

            // parse statements until next WHEN, OTHERWISE, or END
            let base = self.stmt_base();
            while !self.check(Kind::When)
                && !self.check(Kind::Otherwise)
                && !self.check(Kind::End)
                && !self.at_end()
            {
                self.parse_block_statement_recovering();
            }
            let body = self.finish_stmts(base);
            if body.is_empty() && matches!(self.peek().kind, Kind::Otherwise | Kind::When) {
                self.record_error(ParseError {
                    message: "Expected a statement after THEN".to_string(),
                    span: self.current_span(),
                });
            }

            when_branches.push(WhenBranch { values, body });
            if empty_before_end {
                // An empty last branch ends the CASE; END belongs to the enclosing block.
                return Ok(self.stmt(StatementKind::Case {
                    expression,
                    when_branches,
                    otherwise: None,
                }));
            }
        }

        let otherwise = if self.check(Kind::Otherwise) {
            self.advance();
            let empty_before_end = self.check(Kind::End);
            let base = self.stmt_base();
            while !self.check(Kind::End) && !self.at_end() {
                self.parse_block_statement_recovering();
            }
            let body = self.finish_stmts(base);
            if empty_before_end {
                // As for an empty WHEN branch, END belongs to the enclosing block.
                return Ok(self.stmt(StatementKind::Case {
                    expression,
                    when_branches,
                    otherwise: Some(body),
                }));
            }
            Some(body)
        } else {
            None
        };

        self.recover_block_end(
            Some(Kind::Case),
            "Expected END",
            "Expected '.' after END CASE",
        );
        Ok(self.stmt(StatementKind::Case {
            expression,
            when_branches,
            otherwise,
        }))
    }

    /// Values after `WHEN` in a `CASE` branch (handles both `OR WHEN` and logical `OR`).
    fn parse_case_when_values(&mut self) -> ParseResult<ExprList> {
        // Parse the WHEN condition expression.
        // Use parse_expression() to allow logical OR within the condition
        // (e.g. WHEN expr1 OR expr2 THEN).
        // When OR is followed immediately by WHEN (WHEN "a" OR WHEN "b"),
        // treat it as a multi-value pattern instead.
        let mut values: SmallVec<[ExprId; 8]> = SmallVec::new();
        values.push(self.parse_and()?);
        // handle WHEN "a" OR WHEN "b" syntax:
        // only treat OR as a WHEN-separator when the next non-comment token after OR is WHEN
        while self.check(Kind::Or) && self.peek_nth_non_comment(2).kind == Kind::When {
            self.advance(); // consume OR
            // skip any inline comments between OR and WHEN
            while self.check(Kind::Comment) {
                self.advance();
            }
            self.advance(); // consume WHEN
            values.push(self.parse_and()?);
        }
        // If OR remains (logical OR within the WHEN expression), consume the rest
        // of the condition to avoid leaving it unconsumed before THEN
        while self.check(Kind::Or) {
            self.advance(); // consume OR
            let rhs = self.parse_and()?;
            if let Some(&prev) = values.last() {
                let lo = self.exprs.get(prev).span.start;
                let hi = self.prev_end();
                let combined = self.spanned_expr(lo, hi, ExpressionKind::Or(prev, rhs));
                // Combine into a logical OR expression using the AST Or variant
                if let Some(last) = values.last_mut() {
                    *last = combined;
                }
            }
        }
        Ok(self.push_expr_list(&values))
    }

    fn parse_procedure(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume PROCEDURE

        let name = self.parse_procedure_declared_name()?;

        let mut is_prototype = false;
        let mut is_external = false;
        // Skip optional EXTERNAL "dll-name" clause. Its options may come in any order:
        // CDECL | PASCAL | STDCALL, ORDINAL n, PERSISTENT, THREAD-SAFE
        // e.g. PROCEDURE foo EXTERNAL "mylib.dll" CDECL ORDINAL 5:
        // The DLL name may also be a preprocessor reference: EXTERNAL {&DLL_NAME}
        if self.check(Kind::External) {
            is_prototype = true;
            is_external = true;
            self.skip_procedure_external_clause();
        }

        // Skip optional access modifier: PROCEDURE name PRIVATE: (or PUBLIC/PROTECTED)
        if matches!(
            self.peek().kind,
            Kind::Private | Kind::Public | Kind::Protected
        ) {
            self.advance();
        }

        // Optional super-procedure / external-procedure reference:
        //   PROCEDURE name IN SUPER:
        //   PROCEDURE name IN THIS-PROCEDURE:
        //   PROCEDURE name IN hProc.
        //   PROCEDURE name IN {&HANDLE}:
        // Target is elided from the AST (same as EXTERNAL) — name + body remain.
        // ADM2 prototype includes (smrtprto.i, qryprto.i, …) rely on this form (#65).
        if self.check(Kind::KwIn) {
            is_prototype = true;
            if self.consume_procedure_in_clause()? {
                return Ok(self.stmt(StatementKind::Procedure {
                    name,
                    body: StmtList::EMPTY,
                    is_prototype,
                    is_external,
                }));
            }
        }

        // Accept both ':' and '.' as the body opener (legacy ABL uses '.')
        if self.check(Kind::Colon) || self.check(Kind::Period) {
            self.advance();
        } else {
            return Err(ParseError {
                message: "Expected ':' after procedure name".to_string(),
                span: self.current_span(),
            });
        }

        // parse body until END
        let base = self.stmt_base();
        while !self.check(Kind::End) && !self.at_end() {
            self.parse_block_statement_recovering();
        }
        let body = self.finish_stmts(base);

        // Recover a missing END rather than discarding the whole PROCEDURE.
        if self.check(Kind::End) {
            self.advance();
            // END PROCEDURE or just END. both are valid.
            if self.check(Kind::Procedure) {
                self.advance();
            }
            // Period is required but may be missing in legacy code — optional.
            if self.check(Kind::Period) {
                self.advance();
            }
        } else {
            if !self.text_end_closes_blocks() {
                self.record_error(ParseError {
                    message: "Expected END at end of PROCEDURE body".to_string(),
                    span: self.current_span(),
                });
            }
            self.note_unclosed();
        }

        Ok(self.stmt(StatementKind::Procedure {
            name,
            body,
            is_prototype,
            is_external,
        }))
    }

    /// Procedure name in a `PROCEDURE` header, including quoted, dotted version, and
    /// `Dataset.Fill`-style suffixed names.
    fn parse_procedure_declared_name(&mut self) -> ParseResult<Identifier> {
        // Procedure names can be quoted strings: PROCEDURE "checkout":
        let mut name = if self.check(Kind::StringLiteral) {
            let tok = self.advance();
            Identifier {
                span: tok_span(&tok),
                name: self.names.intern(tok.slice(self.source).trim_matches('"')),
            }
        } else {
            self.parse_declared_name(true)?
        };

        // Dotted version-number procedure names: e.g. config_18.4.2_extra lexes as
        // Identifier("config_18") + DecimalLiteral(".4") + DecimalLiteral(".2") + Identifier("_extra").
        // The name is the source text through the last of these tokens.
        let mut dotted = false;
        // Every token must touch the one before it, so the name holds no
        // whitespace or comment.
        while self.check(Kind::DecimalLiteral) && self.peek().start == self.prev_end() {
            self.advance();
            dotted = true;
            // An underscore/alpha-led segment directly following (e.g. "_data") is a separate Identifier.
            if self.check(Kind::Identifier) && self.peek().start == self.prev_end() {
                self.advance();
            }
        }
        if dotted {
            let end = self.prev_end();
            name.name = self
                .names
                .intern(&self.source[name.span.start as usize..end as usize]);
            name.span.end = end;
        }

        // Dotted suffixes, as in `Dataset.Fill` and in the `frame.control.event` of an OCX
        // event. Only a word that touches the period is a part, so that a period which
        // opens the body is left.
        while self.check(Kind::Period) && self.period_is_field_access() {
            self.advance(); // consume '.'
            let seg = self.advance();
            let suffix = seg.slice(self.source);
            let combined = format!("{}.{}", self.names.get(name.name), suffix);
            name.name = self.names.intern(&combined);
            name.span.end = seg.end;
        }
        Ok(name)
    }

    /// Skip `EXTERNAL "dll-name" [CDECL|PASCAL|STDCALL|PERSISTENT|THREAD-SAFE|ORDINAL n]...`.
    fn skip_procedure_external_clause(&mut self) {
        self.advance(); // consume EXTERNAL
        // DLL name: string literal or preprocessor/include reference
        if self.check(Kind::StringLiteral)
            || self.check(Kind::Preprop)
            || self.check(Kind::IncludeReference)
        {
            self.advance();
        }
        loop {
            match self.peek().kind {
                Kind::Cdecl
                | Kind::Pascal
                | Kind::Stdcall
                | Kind::Persistent
                | Kind::ThreadSafe => {
                    self.advance();
                }
                Kind::Ordinal => {
                    self.advance();
                    if matches!(
                        self.peek().kind,
                        Kind::IntegerLiteral | Kind::Preprop | Kind::IncludeArgReference
                    ) {
                        self.advance();
                    }
                }
                _ => break,
            }
        }
    }

    /// Consume `IN SUPER|THIS-PROCEDURE|handle`. Returns `true` when terminated by `.`
    /// (body-less prototype).
    fn consume_procedure_in_clause(&mut self) -> ParseResult<bool> {
        self.advance(); // consume IN
        if self.check(Kind::ThisProcedure)
            || self.check(Kind::StringLiteral)
            || self.check(Kind::Preprop)
            || self.check(Kind::IncludeReference)
            || self.check(Kind::Identifier)
            || Self::can_be_identifier(self.peek().kind)
        {
            self.advance();
        } else {
            return Err(ParseError {
                message: "Expected SUPER, THIS-PROCEDURE, or handle after IN".to_string(),
                span: self.current_span(),
            });
        }
        // Period-only form is a header/prototype with no body — do not treat
        // '.' as a legacy body opener (that would swallow following statements
        // until END). Colon form continues to body-until-END below.
        if self.check(Kind::Period) {
            self.advance();
            return Ok(true);
        }
        Ok(false)
    }

    // parse RUN statements
    fn parse_run_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume RUN

        let target = self.parse_run_target()?;
        // parse optional arguments
        let mut arguments = if self.check(Kind::LeftParen) {
            self.parse_run_stmt_arguments(true)?
        } else {
            RunArgList::EMPTY
        };

        let mut mods = self.parse_run_modifiers()?;

        // parse optional argument list that appears after modifiers
        // (ABL allows: RUN proc IN handle (args). as well as RUN proc (args) IN handle.)
        if arguments.is_empty() && self.check(Kind::LeftParen) {
            arguments = self.parse_run_stmt_arguments(false)?;
        }

        self.skip_run_trailing_modifiers(&mut mods.persistent);
        // parse optional NO-ERROR
        let no_error = self.parse_no_error();

        // Skip any trailing content before the period (e.g. lock-code.lock-rule or extra ')')
        // and consume the terminating period.
        let mut tail = None;
        if !self.check(Kind::Period) && !self.at_end() {
            tail = self.skip_tail_to_statement_end();
        } else {
            self.expect_period("Expected '.' after RUN statement")?;
        }

        Ok(self.stmt_with_tail(
            StatementKind::Run {
                target,
                arguments,
                in_handle: mods.in_handle,
                persistent: mods.persistent,
                persistent_handle: mods.persistent_handle,
                asynchronous: mods.asynchronous,
                async_handle: mods.async_handle,
                event_procedure: mods.event_procedure,
                no_error,
            },
            tail,
        ))
    }

    /// Target of a `RUN` statement: `VALUE(expr)`, string literal, or bare procedure path.
    fn parse_run_target(&mut self) -> ParseResult<RunTarget> {
        // Parse target: VALUE(expr), string literal, or procedure name
        if self.check(Kind::Value) {
            self.advance();
            self.expect_kind(Kind::LeftParen, "Expected '(' after VALUE")?;
            let expr = self.parse_expression()?;
            self.expect_kind(Kind::RightParen, "Expected ')' after VALUE expression")?;
            return Ok(RunTarget::Dynamic(expr));
        }
        if self.check(Kind::StringLiteral) {
            // String literal target: RUN "my-proc.p".
            let token = self.advance();
            // Take the name from the lexer's parsed payload rather than
            // re-slicing between the quotes: an ABL literal may carry a
            // translation/width suffix (`RUN "my-proc.p":U.`), whose bytes fall
            // inside the token extent, so a raw slice would yield `my-proc.p":`.
            let text = match token.text(self.source) {
                Some(text) => text,
                None => self.slice(token.start + 1, token.end - 1),
            };
            let name = self.names.intern(text);
            // The span keeps the quotes (and any suffix) the name drops, so a
            // diagnostic underlines the literal exactly as it was written.
            return Ok(RunTarget::Literal {
                id: self.node_id(),
                name,
                name_span: tok_span(&token),
            });
        }
        // Procedure name (may contain hyphens, dots for .p/.w/.r/.i/.cls files)
        let (name, name_span) = self.parse_procedure_name()?;
        Ok(RunTarget::Literal {
            id: self.node_id(),
            name,
            name_span,
        })
    }

    /// Parenthesized argument list of a `RUN` statement.
    fn parse_run_stmt_arguments(&mut self, allow_in_frame: bool) -> ParseResult<RunArgList> {
        self.advance(); // consume '('
        let mut args = ArgScratch::new();
        if !self.check(Kind::RightParen) {
            loop {
                let direction = match self.peek().kind {
                    Kind::Input => {
                        self.advance();
                        self.skip_screen_frame();
                        ParameterDirection::Input
                    }
                    Kind::Output => {
                        self.advance();
                        ParameterDirection::Output
                    }
                    Kind::InputOutput => {
                        self.advance();
                        ParameterDirection::InputOutput
                    }
                    _ => ParameterDirection::Input,
                };
                // Skip optional TABLE/TABLE-HANDLE/DATASET/DATASET-HANDLE keyword
                if matches!(
                    self.peek().kind,
                    Kind::Table | Kind::TableHandle | Kind::Dataset | Kind::DatasetHandle
                ) {
                    self.advance();
                }

                let expression = self.parse_expression()?;
                // Consume optional IN FRAME/BROWSE qualifier (e.g. field:handle IN FRAME f)
                if allow_in_frame {
                    self.skip_in_frame_or_browse();
                }
                let last_was_include = matches!(
                    self.exprs.get(expression).kind,
                    ExpressionKind::IncludeReference { .. }
                );
                args.push(RunArgument {
                    direction,
                    expression,
                });
                // Consume optional passing modifiers (BIND, BY-VALUE, BY-REFERENCE, APPEND)
                while matches!(
                    self.peek().kind,
                    Kind::Bind | Kind::ByValue | Kind::ByReference | Kind::Append
                ) {
                    self.advance();
                }

                if self.check(Kind::Comma) {
                    self.advance();
                } else if last_was_include && !self.check(Kind::RightParen) {
                    // An include reference (e.g. {inc/list-out.i &COMMA}) expands to an
                    // argument plus a trailing comma — allow any next token to follow.
                } else if matches!(
                    self.peek().kind,
                    Kind::Input | Kind::Output | Kind::InputOutput | Kind::IncludeReference
                ) {
                    // A bare direction keyword or include ref may follow without a comma.
                } else {
                    break;
                }
            }
        }
        self.expect_kind(Kind::RightParen, "Expected ')' after RUN arguments")?;
        Ok(self.stmts.push_run_args(&args))
    }

    /// Optional `IN`, `ON [SERVER]`, `PERSISTENT [SET]`, `ASYNCHRONOUS [...]`, `SET` on `RUN`.
    fn parse_run_modifiers(&mut self) -> ParseResult<RunModifiers> {
        // Parse optional modifiers in a flexible loop — ABL allows these in varying orders:
        // IN handle, ON [SERVER] name, PERSISTENT [SET handle], ASYNCHRONOUS [...], SET handle
        let mut mods = RunModifiers {
            in_handle: None,
            persistent: false,
            persistent_handle: None,
            asynchronous: false,
            async_handle: None,
            event_procedure: None,
        };
        loop {
            if self.check(Kind::KwIn) {
                self.advance();
                mods.in_handle = Some(self.parse_run_in_handle()?);
            } else if self.check(Kind::On) && Self::can_be_identifier(self.peek_at(1).kind) {
                // ON SERVER name — or ON handle (AppServer targeting)
                self.skip_run_on_server();
            } else if self.check(Kind::Persistent) {
                self.advance();
                mods.persistent = true;
                if self.check(Kind::Set) {
                    self.advance();
                    let ident = self.parse_identifier()?;
                    let sp = ident.span;
                    mods.persistent_handle = Some(self.spanned_expr(
                        sp.start,
                        sp.end,
                        ExpressionKind::Identifier(ident),
                    ));
                }
            } else if self.check(Kind::Asynchronous) {
                self.advance();
                mods.asynchronous = true;
                if self.check(Kind::Set) {
                    self.advance();
                    mods.async_handle = Some(self.parse_expression()?);
                }
                if self.check(Kind::EventProcedure) {
                    self.advance();
                    mods.event_procedure = Some(self.parse_expression()?);
                }
            } else if self.check(Kind::Set) {
                // Standalone SET handle (e.g. RUN VALUE(...) SET hHandle ...)
                self.skip_run_set_handle();
            } else {
                break;
            }
        }
        Ok(mods)
    }

    /// Skip `ON [SERVER] handle` of a `RUN`, which the tree does not hold.
    fn skip_run_on_server(&mut self) {
        let lo = self.current;
        self.advance(); // consume ON
        let next_is_server = self.check(Kind::Server);
        self.advance();
        if next_is_server && Self::can_be_identifier(self.peek().kind) {
            self.advance();
        }
        self.note_dropped(lo);
    }

    /// Skip `SET handle` of a `RUN` where the tree does not hold the handle.
    fn skip_run_set_handle(&mut self) {
        let lo = self.current;
        self.advance(); // consume SET
        if Self::can_be_identifier(self.peek().kind) {
            self.advance();
        }
        self.note_dropped(lo);
    }

    /// Skip `ON [SERVER]`, `SET`, and `PERSISTENT [SET]` appearing after the `RUN` arg list.
    fn skip_run_trailing_modifiers(&mut self, persistent: &mut bool) {
        // Handle any remaining modifiers after the arg list
        loop {
            if self.check(Kind::On) && Self::can_be_identifier(self.peek_at(1).kind) {
                self.skip_run_on_server();
            } else if self.check(Kind::Set) {
                self.skip_run_set_handle();
            } else if self.check(Kind::Persistent) {
                self.advance();
                *persistent = true;
                if self.check(Kind::Set) {
                    self.skip_run_set_handle();
                }
            } else {
                break;
            }
        }
    }

    /// Parse a handle expression for `RUN ... IN <handle>`.
    /// Restricted: parses identifier + optional colon-member/array postfix,
    /// but NEVER treats a following `(` as a function call.
    /// The `(` belongs to the RUN argument list.
    fn parse_run_in_handle(&mut self) -> ParseResult<ExprId> {
        let identifier = self.parse_identifier()?;
        let lo = identifier.span.start;
        let mut expr = self.spanned_expr(
            lo,
            identifier.span.end,
            ExpressionKind::Identifier(identifier),
        );

        loop {
            if self.check(Kind::Colon) {
                let colon_end = self.token_at(self.current).end;
                let next_is_member = self.tokens.get(self.current + 1).is_some_and(|t| {
                    Self::can_be_identifier(t.kind)
                        && !self.slice(colon_end, t.start).contains('\n')
                });
                if next_is_member {
                    self.advance(); // consume ':'
                    let member = self.parse_identifier()?;
                    let hi = self.prev_end();
                    expr = self.spanned_expr(
                        lo,
                        hi,
                        ExpressionKind::MemberAccess {
                            object: expr,
                            member,
                        },
                    );
                } else {
                    break;
                }
            } else if self.check(Kind::LeftBracket) {
                self.advance(); // consume '['
                let index = self.parse_expression()?;
                self.expect_kind(Kind::RightBracket, "Expected ']' after array index")?;
                let hi = self.prev_end();
                expr =
                    self.spanned_expr(lo, hi, ExpressionKind::ArrayAccess { array: expr, index });
            } else {
                break;
            }
        }

        Ok(expr)
    }

    /// `[STREAM s]` at the head of a stream statement. `Err(())` when the stream
    /// is not a plain name (`STREAM-HANDLE h`), with the cursor left on it: the
    /// caller then keeps the rest as the skipped tail.
    fn parse_stream_head(&mut self) -> Result<Option<Identifier>, ()> {
        if self.check(Kind::StreamHandle) {
            return Err(());
        }
        if !self.check(Kind::Stream) {
            return Ok(None);
        }
        let mark = self.current;
        self.advance();
        match self.parse_stream_name() {
            Ok(name) => Ok(Some(name)),
            Err(_) => {
                self.seek(mark);
                Err(())
            }
        }
    }

    /// `GET-KEY-VALUE`, `PUT-KEY-VALUE`, `STATUS`, `SEEK`, `PAGE` or `READKEY`.
    /// A head that does not parse leaves the statement skipped.
    fn parse_operands_statement(&mut self) -> StmtId {
        let resume = (self.current, self.errors.len());
        let keyword = self.advance().kind;
        let Some(head) = self.parse_operands_head(keyword) else {
            self.errors.truncate(resume.1);
            self.seek(resume.0 + 1);
            let (_, hi) = self.skip_to_statement_end();
            return self.skipped_stmt(hi);
        };
        let tail = self.skip_tail_to_statement_end();
        let reads = self.push_expr_list(&head.reads);
        self.stmt_with_tail(
            StatementKind::Operands {
                stream_name: head.stream_name,
                reads,
                write: head.write,
            },
            tail,
        )
    }

    /// The operands after `keyword`, up to the end of the statement, `NO-ERROR`
    /// or `IN WINDOW`. `None` for a form that is not one of these grammars.
    fn parse_operands_head(&mut self, keyword: Kind) -> Option<OperandsHead> {
        let mut head = OperandsHead::default();
        match keyword {
            Kind::GetKeyValue => {
                self.parse_key_value_names(&mut head)?;
                let target = self.parse_head_item(|_| false)?;
                if !matches!(
                    self.exprs.get(target).kind,
                    ExpressionKind::Identifier(_)
                        | ExpressionKind::FieldAccess { .. }
                        | ExpressionKind::ArrayAccess { .. }
                ) {
                    return None;
                }
                head.write = Some(target);
            }
            Kind::PutKeyValue => {
                if self.check(Kind::Color) || self.check(Kind::Font) {
                    self.advance();
                    if self.check(Kind::All) {
                        self.advance();
                    } else {
                        head.reads.push(self.parse_head_item(|_| false)?);
                    }
                } else {
                    self.parse_key_value_names(&mut head)?;
                    head.reads.push(self.parse_head_item(|_| false)?);
                }
            }
            Kind::Status => {
                if !matches!(self.peek().kind, Kind::Default | Kind::Input) {
                    return None;
                }
                let input = self.advance().kind == Kind::Input;
                if input && self.check(Kind::Off) {
                    self.advance();
                } else if !self.check(Kind::KwIn) && !self.check(Kind::Period) {
                    head.reads.push(self.parse_head_item(|_| false)?);
                }
            }
            Kind::Seek => {
                if matches!(self.peek().kind, Kind::Input | Kind::Output) {
                    self.advance();
                } else {
                    self.parse_operands_stream(&mut head)?;
                }
                if !self.check(Kind::To) {
                    return None;
                }
                self.advance();
                if self.check(Kind::End) {
                    self.advance();
                } else {
                    head.reads.push(self.parse_head_item(|_| false)?);
                }
            }
            Kind::Page | Kind::Readkey => {
                if matches!(self.peek().kind, Kind::Stream | Kind::StreamHandle) {
                    self.parse_operands_stream(&mut head)?;
                }
                if keyword == Kind::Readkey && self.check(Kind::Pause) {
                    self.advance();
                    head.reads.push(self.parse_head_item(|_| false)?);
                }
            }
            _ => return None,
        }
        let ends = matches!(self.peek().kind, Kind::Period | Kind::NoError)
            || self.at_end()
            || (keyword == Kind::Status && self.check(Kind::KwIn));
        ends.then_some(head)
    }

    /// `SECTION name KEY {name | DEFAULT} VALUE`.
    fn parse_key_value_names(&mut self, head: &mut OperandsHead) -> Option<()> {
        if !self.peek_text_eq_ignore_ascii_case("section") {
            return None;
        }
        self.advance();
        head.reads.push(self.parse_head_item(|_| false)?);
        if !self.peek_text_eq_ignore_ascii_case("key") {
            return None;
        }
        self.advance();
        if self.check(Kind::Default) {
            self.advance();
        } else {
            head.reads.push(self.parse_head_item(|k| k == Kind::Value)?);
        }
        if !self.check(Kind::Value) {
            return None;
        }
        self.advance();
        Some(())
    }

    /// `STREAM name` or `STREAM-HANDLE handle`.
    fn parse_operands_stream(&mut self, head: &mut OperandsHead) -> Option<()> {
        if self.check(Kind::StreamHandle) {
            self.advance();
            head.reads.push(self.parse_head_item(|_| false)?);
            return Some(());
        }
        head.stream_name = self.parse_stream_head().ok()?;
        head.stream_name.is_some().then_some(())
    }

    /// One expression of a head-parsed item list, unless the cursor is at the
    /// statement end or at a token `stop` accepts. An expression that does not
    /// parse yields `None` with the cursor left before it.
    fn parse_head_item(&mut self, stop: impl Fn(Kind) -> bool) -> Option<ExprId> {
        if self.check(Kind::Period) || self.at_end() || stop(self.peek().kind) {
            return None;
        }
        let mark = self.current;
        match self.parse_expression() {
            Ok(e) if self.current > mark => Some(e),
            _ => {
                self.seek(mark);
                None
            }
        }
    }

    /// `EXPORT [STREAM s] [DELIMITER c] item ...` and
    /// `IMPORT [STREAM s] [DELIMITER c | UNFORMATTED] {target | ^} ...`. Items are
    /// parsed up to `EXCEPT`, `NO-LOBS` or `NO-ERROR`; the rest is the skipped tail.
    fn parse_export_import_statement(&mut self) -> ParseResult<StmtId> {
        let import = self.check(Kind::Import);
        self.advance(); // consume EXPORT / IMPORT

        let mut stream_name = None;
        let mut delimiter = None;
        let mut items: SmallVec<[ExprId; 8]> = SmallVec::new();
        if let Ok(stream) = self.parse_stream_head() {
            stream_name = stream;
            if self.check(Kind::Delimiter) {
                self.advance();
                let mark = self.current;
                match self.parse_expression() {
                    Ok(e) => delimiter = Some(e),
                    Err(_) => self.seek(mark),
                }
            } else if import && self.check(Kind::Unformatted) {
                self.advance();
            }
            if delimiter.is_some() || !self.check(Kind::Delimiter) {
                let stop = |k: Kind| matches!(k, Kind::Except | Kind::NoLobs | Kind::NoError);
                if import {
                    loop {
                        if self.check(Kind::Caret) {
                            self.advance();
                            continue;
                        }
                        let mark = self.current;
                        let Some(target) = self.parse_head_item(stop) else {
                            break;
                        };
                        if !matches!(
                            self.exprs.get(target).kind,
                            ExpressionKind::Identifier(_)
                                | ExpressionKind::FieldAccess { .. }
                                | ExpressionKind::ArrayAccess { .. }
                        ) {
                            self.seek(mark);
                            break;
                        }
                        items.push(target);
                    }
                } else {
                    while let Some(item) = self.parse_head_item(stop) {
                        items.push(item);
                    }
                }
            }
        }

        let tail = self.skip_tail_to_statement_end();
        let items = self.push_expr_list(&items);
        let kind = if import {
            StatementKind::Import {
                stream_name,
                delimiter,
                targets: items,
            }
        } else {
            StatementKind::Export {
                stream_name,
                delimiter,
                items,
            }
        };
        Ok(self.stmt_with_tail(kind, tail))
    }

    /// `PAUSE [n] [BEFORE-HIDE] [MESSAGE msg | NO-MESSAGE] [IN WINDOW h]`.
    fn parse_pause_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume PAUSE
        let options = |k: Kind| {
            matches!(
                k,
                Kind::BeforeHide | Kind::Message | Kind::NoMessage | Kind::KwIn
            )
        };
        let duration = self.parse_head_item(options);
        let mut message = None;
        loop {
            if self.check(Kind::BeforeHide) || self.check(Kind::NoMessage) {
                self.advance();
            } else if self.check(Kind::Message) && message.is_none() {
                self.advance();
                message = self.parse_head_item(options);
            } else {
                break;
            }
        }
        let tail = self.skip_tail_to_statement_end();
        Ok(self.stmt_with_tail(StatementKind::Pause { duration, message }, tail))
    }

    /// `FORM [item ...] [{HEADER | BACKGROUND} item ...] [EXCEPT ...] [frame-phrase]`.
    fn parse_form_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume FORM
        let mut fields = Vec::new();
        let (items, _) = self.parse_frame_items(false, Some(&mut fields));
        let tail = self.skip_tail_to_statement_end();
        Ok(self.stmt_with_tail(StatementKind::Form { items, fields }, tail))
    }

    /// `WAIT-FOR event-list OF widget-list [OR event-list OF widget-list]...`.
    /// Event names are not symbols and are dropped; `FRAME f`, `FOCUS`, `PAUSE`
    /// and a form without `OF` (`WAIT-FOR obj:ShowDialog()`) stay in the skipped tail.
    fn parse_wait_for_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume WAIT-FOR
        let mut widgets: SmallVec<[ExprId; 8]> = SmallVec::new();
        'lists: loop {
            let events = self.current;
            while !self.check(Kind::Of) {
                if self.at_end() || self.check(Kind::Period) || self.check(Kind::LeftParen) {
                    self.seek(events);
                    break 'lists;
                }
                self.advance();
            }
            self.advance(); // consume OF
            loop {
                if matches!(self.peek().kind, Kind::Frame | Kind::Browse | Kind::Period) {
                    break 'lists;
                }
                let mark = self.current;
                match self.parse_comparison() {
                    Ok(e) if self.current > mark => widgets.push(e),
                    _ => {
                        self.seek(mark);
                        break 'lists;
                    }
                }
                if !self.check(Kind::Comma) {
                    break;
                }
                self.advance();
            }
            if !self.check(Kind::Or) {
                break;
            }
            self.advance();
        }
        let tail = self.skip_tail_to_statement_end();
        let widgets = self.push_expr_list(&widgets);
        Ok(self.stmt_with_tail(StatementKind::WaitFor { widgets }, tail))
    }

    /// `APPLY event [TO widget]`. A target that is not an expression (`FRAME f`,
    /// `BROWSE b`) stays in the skipped tail.
    fn parse_apply_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume APPLY
        let event = self.parse_head_item(|k| k == Kind::To);
        let mut target = None;
        if event.is_some() && self.check(Kind::To) {
            let to = self.current;
            self.advance();
            target = self.parse_head_item(|k| matches!(k, Kind::Frame | Kind::Browse));
            if target.is_none() {
                self.seek(to);
            }
        }
        let tail = self.skip_tail_to_statement_end();
        Ok(self.stmt_with_tail(StatementKind::Apply { event, target }, tail))
    }

    /// `ENABLE` / `DISABLE` `[UNLESS-HIDDEN] {ALL | widget [format-phrase] ...}
    /// [frame-phrase]` and `HIDE` / `VIEW` `[STREAM s] [widget ...]`. `ALL`,
    /// `FRAME f`, `MESSAGE`, `IN FRAME f` and `IN WINDOW w` end the list.
    fn parse_widget_list_statement(&mut self) -> ParseResult<StmtId> {
        let verb = self.peek().kind;
        self.advance(); // consume the verb
        let mut stream_name = None;
        let mut items = ExprList::EMPTY;
        let head = if matches!(verb, Kind::Hide | Kind::View) {
            self.parse_stream_head().map(|s| stream_name = s)
        } else {
            if self.check(Kind::UnlessHidden) {
                self.advance();
            }
            Ok(())
        };
        if head.is_ok() {
            items = self.parse_frame_items(false, None).0;
        }
        let tail = self.skip_tail_to_statement_end();
        let kind = match verb {
            Kind::Hide => StatementKind::Hide { stream_name, items },
            Kind::View => StatementKind::View { stream_name, items },
            Kind::Enable => StatementKind::Enable { items },
            _ => StatementKind::Disable { items },
        };
        Ok(self.stmt_with_tail(kind, tail))
    }

    /// `UPDATE` / `SET` `[UNLESS-HIDDEN] {field [format-phrase] | name AS type |
    /// name LIKE field | ^ | constant}... [frame-phrase] [EDITING: ... END]`.
    /// The editing block is part of the skipped tail.
    fn parse_update_set_statement(&mut self) -> ParseResult<StmtId> {
        let update = self.check(Kind::Update);
        self.advance(); // consume UPDATE / SET
        if self.check(Kind::UnlessHidden) {
            self.advance();
        }
        let mut fields = Vec::new();
        let (targets, options) = self.parse_frame_items(true, Some(&mut fields));
        let range = self.skip_to_statement_end_editing_aware();
        let tail = self.skipped_tail(range);
        let kind = if update {
            StatementKind::Update {
                targets,
                options,
                fields,
            }
        } else {
            StatementKind::Set {
                targets,
                options,
                fields,
            }
        };
        Ok(self.stmt_with_tail(kind, tail))
    }

    /// `CLOSE QUERY query` and `CLOSE STORED-PROCEDURE proc [field = PROC-STATUS]
    /// [WHERE PROC-HANDLE = field]`. A target that is not an expression leaves
    /// the statement skipped.
    fn parse_close_statement(&mut self, stored: bool) -> ParseResult<StmtId> {
        self.advance(); // consume CLOSE
        self.advance(); // consume QUERY / STORED-PROCEDURE
        let Some(target) = self.parse_head_item(|k| k == Kind::KwWhere) else {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        };
        let mut status = None;
        let mut handle = None;
        if stored {
            if Self::can_be_identifier(self.peek().kind)
                && self.check_at(1, Kind::Equals)
                && self.check_at(2, Kind::ProcStatus)
            {
                let mark = self.current;
                match self.parse_postfix() {
                    Ok(e) if self.check(Kind::Equals) => {
                        status = Some(e);
                        self.advance(); // =
                        self.advance(); // PROC-STATUS
                    }
                    _ => self.seek(mark),
                }
            }
            if self.check(Kind::KwWhere)
                && self.check_at(1, Kind::ProcHandle)
                && self.check_at(2, Kind::Equals)
            {
                let mark = self.current;
                self.advance();
                self.advance();
                self.advance();
                handle = self.parse_head_item(|_| false);
                if handle.is_none() {
                    self.seek(mark);
                }
            }
        }
        let tail = self.skip_tail_to_statement_end();
        let kind = if stored {
            CloseKind::StoredProcedure
        } else {
            CloseKind::Query
        };
        Ok(self.stmt_with_tail(
            StatementKind::Close {
                kind,
                target,
                status,
                handle,
            },
            tail,
        ))
    }

    /// `REPOSITION query {TO ROW n | TO ROWID r[, r]... | TO RECID n | ROW n |
    /// FORWARD n | BACKWARD n} [NO-ERROR]`. A query that is not an expression
    /// leaves the statement skipped.
    fn parse_reposition_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume REPOSITION
        let Some(query) = self.parse_head_item(|k| matches!(k, Kind::To | Kind::Row)) else {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        };
        let mut operands: SmallVec<[ExprId; 8]> = SmallVec::new();
        loop {
            let keyword = self.peek();
            let direction = keyword.kind == Kind::Identifier
                && ["forward", "backward"]
                    .iter()
                    .any(|w| keyword.slice(self.source).eq_ignore_ascii_case(w));
            if matches!(
                keyword.kind,
                Kind::To | Kind::Row | Kind::Rowid | Kind::Recid
            ) || direction
            {
                self.advance();
            } else {
                break;
            }
        }
        while let Some(e) = self.parse_head_item(|k| k == Kind::NoError) {
            operands.push(e);
            if !self.check(Kind::Comma) {
                break;
            }
            self.advance();
        }
        let no_error = self.check(Kind::NoError);
        if no_error {
            self.advance();
        }
        let tail = self.skip_tail_to_statement_end();
        let operands = self.push_expr_list(&operands);
        Ok(self.stmt_with_tail(
            StatementKind::Reposition {
                query,
                operands,
                no_error,
            },
            tail,
        ))
    }

    /// `CLEAR [FRAME f] [ALL] [NO-PAUSE]`. A frame name that does not parse stays
    /// in the skipped tail.
    fn parse_clear_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume CLEAR
        let mut frame = None;
        if self.check(Kind::Frame) {
            let mark = self.current;
            self.advance();
            match self.parse_identifier() {
                Ok(name) => frame = Some(name),
                Err(_) => self.seek(mark),
            }
        }
        let tail = self.skip_tail_to_statement_end();
        Ok(self.stmt_with_tail(StatementKind::Clear { frame }, tail))
    }

    /// The token count of an aggregate phrase at the cursor:
    /// `( aggregate [LABEL string] ... [BY break-group] ... )`.
    pub(super) fn aggregate_phrase_len(&self) -> Option<usize> {
        if !self.check(Kind::LeftParen) || !Self::is_aggregate_kind(self.peek_at(1).kind) {
            return None;
        }
        let mut length = 1;
        while Self::is_aggregate_kind(self.peek_at(length).kind) {
            length += 1;
            if self.peek_at(length).kind == Kind::Label
                && self.peek_at(length + 1).kind == Kind::StringLiteral
            {
                length += 2;
            }
        }
        while self.peek_at(length).kind == Kind::By
            && Self::can_be_identifier(self.peek_at(length + 1).kind)
        {
            length += 2;
            while self.peek_at(length).kind == Kind::Period
                && Self::can_be_identifier(self.peek_at(length + 1).kind)
            {
                length += 2;
            }
        }
        (self.peek_at(length).kind == Kind::RightParen).then_some(length + 1)
    }

    /// Whether `kind` is an `ACCUMULATE` aggregate keyword.
    fn is_aggregate_kind(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Average
                | Kind::Count
                | Kind::Maximum
                | Kind::Minimum
                | Kind::Total
                | Kind::SubAverage
                | Kind::SubCount
                | Kind::SubMaximum
                | Kind::SubMinimum
                | Kind::SubTotal
        )
    }

    /// Find the `(` opening the aggregate options of an `ACCUMULATE` statement.
    fn find_accumulate_open_paren(&self, start: usize) -> Option<usize> {
        let mut depth = 0usize;
        let mut i = start;
        while let Some(t) = self.tokens.get(i) {
            match t.kind {
                Kind::Eof => break,
                // A period joins a qualified name when a name follows it directly.
                Kind::Period
                    if !self
                        .tokens
                        .get(i + 1)
                        .is_some_and(|n| n.start == t.end && Self::can_be_identifier(n.kind)) =>
                {
                    break;
                }
                Kind::LeftParen => {
                    if depth == 0
                        && self
                            .tokens
                            .get(i + 1)
                            .is_some_and(|n| Self::is_aggregate_kind(n.kind))
                    {
                        return Some(i);
                    }
                    depth += 1;
                }
                Kind::RightParen => depth = depth.saturating_sub(1),
                _ => {}
            }
            i += 1;
        }
        None
    }

    /// `ACCUMULATE expression (aggregate-option... [BY break-group]...)`. The
    /// expression must be one name, or end right before the parenthesis: a name
    /// followed by `(` would otherwise read as a call. Any other shape leaves the
    /// statement skipped.
    fn parse_accumulate_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume ACCUMULATE
        let start = self.current;
        let open = self.find_accumulate_open_paren(start);
        let expression = open.and_then(|open| {
            // A lone name directly before `(` would read as a call.
            if open == start + 1 && Self::can_be_identifier(self.peek().kind) {
                let id = self.parse_identifier().ok()?;
                // This path skips the expression funnels that set a span.
                let (lo, hi) = (id.span.start, id.span.end);
                return Some(self.spanned_expr(lo, hi, ExpressionKind::Identifier(id)));
            }
            match self.parse_expression() {
                Ok(e) if self.current == open => Some(e),
                _ => {
                    self.seek(start);
                    None
                }
            }
        });
        let Some(expression) = expression else {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        };
        let mut breaks: SmallVec<[ExprId; 8]> = SmallVec::new();
        self.advance(); // consume (
        loop {
            if Self::is_aggregate_kind(self.peek().kind) {
                self.advance();
            } else if self.check(Kind::By) {
                self.advance();
                match self.parse_head_item(|k| k == Kind::RightParen) {
                    Some(e) => breaks.push(e),
                    None => break,
                }
            } else {
                break;
            }
        }
        if self.check(Kind::RightParen) {
            self.advance();
        }
        let tail = self.skip_tail_to_statement_end();
        let breaks = self.push_expr_list(&breaks);
        Ok(self.stmt_with_tail(StatementKind::Accumulate { expression, breaks }, tail))
    }

    /// `COLOR [STREAM s] {DISPLAY | PROMPT} {color | VALUE(expr)} [PROMPT
    /// {color | VALUE(expr)}] [field]... [frame-phrase]`. A color is `NORMAL`,
    /// `INPUT`, `MESSAGES`, a string or `fg[/bg]`; its words are dropped. A
    /// phrase whose color does not parse leaves the statement skipped. The list
    /// of fields ends at the first token that is not a name.
    fn parse_color_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume COLOR
        let Ok(stream_name) = self.parse_stream_head() else {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        };
        let usage = |p: &Self| matches!(p.peek().kind, Kind::Display | Kind::PromptFor);
        if !usage(self) {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        }
        let mut items: SmallVec<[ExprId; 8]> = SmallVec::new();
        while usage(self) {
            self.advance(); // consume DISPLAY / PROMPT
            let color = if self.check(Kind::Value) && self.check_at(1, Kind::LeftParen) {
                self.parse_head_item(|_| false).map(|e| items.push(e))
            } else if Self::can_be_identifier(self.peek().kind)
                || self.check(Kind::StringLiteral)
                || self.check(Kind::Input)
            {
                self.advance(); // the color, or its foreground
                while self.check(Kind::Slash) && Self::can_be_identifier(self.peek_at(1).kind) {
                    self.advance();
                    self.advance();
                }
                Some(())
            } else {
                None
            };
            if color.is_none() {
                let (_, hi) = self.skip_to_statement_end();
                return Ok(self.skipped_stmt(hi));
            }
        }
        while Self::can_be_identifier(self.peek().kind) && !self.check(Kind::With) {
            let mark = self.current;
            match self.parse_head_item(|k| k == Kind::With) {
                Some(e)
                    if matches!(
                        self.exprs.get(e).kind,
                        ExpressionKind::Identifier(_)
                            | ExpressionKind::FieldAccess { .. }
                            | ExpressionKind::ArrayAccess { .. }
                    ) =>
                {
                    items.push(e)
                }
                _ => {
                    self.seek(mark);
                    break;
                }
            }
        }
        let tail = self.skip_tail_to_statement_end();
        let items = self.push_expr_list(&items);
        Ok(self.stmt_with_tail(StatementKind::Color { stream_name, items }, tail))
    }

    /// Whether the current token's source text matches `text` ASCII case-insensitively.
    fn peek_text_eq_ignore_ascii_case(&self, text: &str) -> bool {
        let t = self.peek();
        t.slice(self.source).eq_ignore_ascii_case(text)
    }

    /// `COPY-LOB [FROM] [FILE | OBJECT] source [STARTING AT n] [FOR n] TO
    /// [FILE | OBJECT] target [OVERLAY AT n [TRIM] | APPEND]
    /// [NO-CONVERT | CONVERT [TARGET CODEPAGE cp] [SOURCE CODEPAGE cp]]
    /// [NO-ERROR]`. A source or target that does not parse leaves the statement
    /// skipped.
    fn parse_copy_lob_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume COPY-LOB
        if self.check(Kind::From) {
            self.advance();
        }
        let source_file = self.check(Kind::File);
        if source_file || self.check(Kind::Object) {
            self.advance();
        }
        let mut options: SmallVec<[ExprId; 8]> = SmallVec::new();
        let mut head = self.parse_head_item(|k| matches!(k, Kind::To | Kind::KwFor));
        self.parse_copy_lob_source_options(&mut head, &mut options);

        let (Some(source), true) = (head, self.check(Kind::To)) else {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        };
        self.advance(); // consume TO
        let target_file = self.check(Kind::File);
        if target_file || self.check(Kind::Object) {
            self.advance();
        }
        let target_stop = |k: Kind| matches!(k, Kind::Overlay | Kind::Append | Kind::NoError);
        let Some(target) = self.parse_head_item(target_stop) else {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        };
        let no_error = self.parse_copy_lob_target_options(&mut options);
        let tail = self.skip_tail_to_statement_end();
        let options = self.push_expr_list(&options);
        Ok(self.stmt_with_tail(
            StatementKind::CopyLob {
                source,
                source_file,
                target,
                target_file,
                options,
                no_error,
            },
            tail,
        ))
    }

    /// `STARTING AT n` and `FOR n` clauses before `TO` in `COPY-LOB`.
    fn parse_copy_lob_source_options(
        &mut self,
        head: &mut Option<ExprId>,
        options: &mut SmallVec<[ExprId; 8]>,
    ) {
        let source_stop = |k: Kind| matches!(k, Kind::To | Kind::KwFor);
        // `STARTING AT n` and `FOR n`.
        loop {
            if head.is_some()
                && self.peek_text_eq_ignore_ascii_case("starting")
                && self.check_at(1, Kind::At)
            {
                self.advance();
                self.advance();
            } else if head.is_some() && self.check(Kind::KwFor) {
                self.advance();
            } else {
                break;
            }
            match self.parse_head_item(source_stop) {
                Some(e) => options.push(e),
                None => {
                    *head = None;
                    break;
                }
            }
        }
    }

    /// `OVERLAY AT n [TRIM]`, `APPEND`, `CONVERT`, `NO-CONVERT`, `NO-ERROR` in `COPY-LOB`.
    fn parse_copy_lob_target_options(&mut self, options: &mut SmallVec<[ExprId; 8]>) -> bool {
        let mut no_error = false;
        loop {
            if self.check(Kind::Overlay) && self.check_at(1, Kind::At) {
                self.advance();
                self.advance();
                match self.parse_head_item(|k| k == Kind::Trim) {
                    Some(e) => options.push(e),
                    None => break,
                }
                if self.check(Kind::Trim) {
                    self.advance();
                }
            } else if self.check(Kind::Append) || self.peek_text_eq_ignore_ascii_case("no-convert")
            {
                self.advance();
            } else if self.peek_text_eq_ignore_ascii_case("convert") {
                self.advance();
                // `TARGET CODEPAGE cp` and `SOURCE CODEPAGE cp`, in either order.
                while (self.peek_text_eq_ignore_ascii_case("target")
                    || self.peek_text_eq_ignore_ascii_case("source"))
                    && self.peek_nth_non_comment(2).kind != Kind::Period
                {
                    self.advance();
                    if self.peek_text_eq_ignore_ascii_case("codepage") {
                        self.advance();
                    }
                    match self.parse_head_item(|_| false) {
                        Some(e) => options.push(e),
                        None => break,
                    }
                }
            } else if self.check(Kind::NoError) {
                no_error = true;
                self.advance();
            } else {
                break;
            }
        }
        no_error
    }

    /// The statements that start with `CLEAR`, `COLOR`, `GET`, `CLOSE` or
    /// `ACCUMULATE`. A spelling that is none of the head-parsed forms (`GET` of a
    /// property, `CLOSE DATASET`, `COLOR v`) is skipped.
    #[inline(never)]
    fn parse_clear_color_get_close_accumulate(&mut self) -> ParseResult<StmtId> {
        let next = self.peek_at(1);
        match self.peek().kind {
            Kind::Clear
                if matches!(
                    next.kind,
                    Kind::Frame | Kind::All | Kind::NoPause | Kind::Period
                ) =>
            {
                return self.parse_clear_statement();
            }
            Kind::Color => {
                if matches!(next.kind, Kind::Display | Kind::PromptFor | Kind::Stream) {
                    return self.parse_color_statement();
                }
            }
            Kind::Get
                if matches!(
                    next.kind,
                    Kind::First | Kind::Next | Kind::Prev | Kind::Last | Kind::Current
                ) =>
            {
                return self.parse_get_statement();
            }
            Kind::Close => {
                let stored = next.kind == Kind::Identifier
                    && next
                        .slice(self.source)
                        .get(..11)
                        .is_some_and(|w| w.eq_ignore_ascii_case("stored-proc"));
                if next.kind == Kind::Query || stored {
                    return self.parse_close_statement(stored);
                }
            }
            Kind::Accumulate | Kind::Accum => return self.parse_accumulate_statement(),
            _ => {}
        }
        let (_, hi) = self.skip_to_statement_end();
        Ok(self.skipped_stmt(hi))
    }

    /// `GET {FIRST | NEXT | PREV | LAST | CURRENT} query [lock] [NO-WAIT]`, and nothing
    /// else. A query that is not an expression leaves the statement skipped.
    fn parse_get_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume GET
        let get_type = match self.advance().kind {
            Kind::First => FindType::First,
            Kind::Next => FindType::Next,
            Kind::Prev => FindType::Prev,
            Kind::Last => FindType::Last,
            _ => FindType::Current,
        };
        let lock_start = |k: Kind| {
            matches!(
                k,
                Kind::NoLock | Kind::ShareLock | Kind::ExclusiveLock | Kind::NoWait
            )
        };
        let Some(query) = self.parse_head_item(lock_start) else {
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        };
        let mut lock = None;
        let mut no_wait = false;
        loop {
            if self.parse_record_lock(&mut lock)? {
                continue;
            }
            if !self.check(Kind::NoWait) {
                break;
            }
            if no_wait {
                return Err(ParseError {
                    message: "NO-WAIT conflicts with a previous NO-WAIT".to_string(),
                    span: self.current_span(),
                });
            }
            no_wait = true;
            self.advance();
        }
        self.expect_period("Unable to understand after the options of GET")?;
        Ok(self.stmt(StatementKind::Get {
            get_type,
            query,
            lock,
            no_wait,
        }))
    }

    /// `PROMPT-FOR [STREAM s] [UNLESS-HIDDEN] {field [format-phrase] | name AS type |
    /// name LIKE field | constant}... [frame-phrase] [EDITING: ... END]`. The
    /// editing block is part of the skipped tail.
    fn parse_prompt_for_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume PROMPT-FOR
        let mut stream_name = None;
        let mut targets = ExprList::EMPTY;
        let mut options = ExprList::EMPTY;
        let mut fields = Vec::new();
        if let Ok(stream) = self.parse_stream_head() {
            stream_name = stream;
            if self.check(Kind::UnlessHidden) {
                self.advance();
            }
            (targets, options) = self.parse_frame_items(true, Some(&mut fields));
        }
        let range = self.skip_to_statement_end_editing_aware();
        let tail = self.skipped_tail(range);
        Ok(self.stmt_with_tail(
            StatementKind::PromptFor {
                stream_name,
                targets,
                options,
                fields,
            },
            tail,
        ))
    }

    /// The items of a FORM, UPDATE or SET list, each with its format options.
    /// The list ends at the first token that does not start an item. With
    /// `targets`, only fields, variables and records are items (constants and
    /// `^` are passed over) and the expressions of the format options are the
    /// second result; without, they are items too. A `name AS type` /
    /// `name LIKE field` item goes to `fields`, or ends the list when there is
    /// none.
    fn parse_frame_items(
        &mut self,
        targets: bool,
        mut fields: Option<&mut Vec<FrameField>>,
    ) -> (ExprList, ExprList) {
        let mut items: SmallVec<[ExprId; 8]> = SmallVec::new();
        let mut options: SmallVec<[ExprId; 8]> = SmallVec::new();
        loop {
            if !targets && (self.check(Kind::Header) || self.check(Kind::Background)) {
                self.advance();
                continue;
            }
            if targets && self.check(Kind::Caret) {
                self.advance();
                continue;
            }
            if self.check(Kind::Skip) || self.check(Kind::Space) {
                let dest = if targets { &mut options } else { &mut items };
                if !self.parse_frame_skip_or_space(dest) {
                    break;
                }
                continue;
            }
            if !self.parse_frame_item_head(targets, fields.as_deref_mut(), &mut items) {
                break;
            }
            let dest = if targets { &mut options } else { &mut items };
            if !self.parse_frame_item_options(dest) {
                break;
            }
        }
        let items = self.push_expr_list(&items);
        let options = self.push_expr_list(&options);
        (items, options)
    }

    /// Parse `SKIP [(expr) | n]` or `SPACE [(expr) | n]` in a frame item list.
    /// Returns `false` if a parenthesized expression fails to parse (restoring the cursor).
    fn parse_frame_skip_or_space(&mut self, dest: &mut SmallVec<[ExprId; 8]>) -> bool {
        let mark = self.current;
        self.advance();
        if self.check(Kind::LeftParen) {
            match self.parse_head_item(|_| false) {
                Some(e) if matches!(self.exprs.get(e).kind, ExpressionKind::Literal(_)) => {}
                Some(e) => dest.push(e),
                None => {
                    self.seek(mark);
                    return false;
                }
            }
        } else if self.check(Kind::IntegerLiteral) {
            self.advance();
        }
        true
    }

    /// Parse one item expression (or `name AS type` / `name LIKE field` declaration)
    /// of a frame item list. Returns `false` when no item starts here.
    fn parse_frame_item_head(
        &mut self,
        targets: bool,
        fields: Option<&mut Vec<FrameField>>,
        items: &mut SmallVec<[ExprId; 8]>,
    ) -> bool {
        if !self.starts_form_item() {
            return false;
        }
        let mark = self.current;
        let Some(item) = self.parse_head_item(|_| false) else {
            return false;
        };
        // `name AS type` and `name LIKE field` declare a frame-only variable.
        if self.check(Kind::KwAs) || self.check(Kind::Like) {
            let (Some(fields), ExpressionKind::Identifier(name)) =
                (fields, &self.exprs.get(item).kind)
            else {
                self.seek(mark);
                return false;
            };
            let name = *name;
            let Ok(type_source) = self.parse_type_source() else {
                self.seek(mark);
                return false;
            };
            fields.push(FrameField { name, type_source });
            return true;
        }
        match self.exprs.get(item).kind {
            ExpressionKind::Literal(_) if targets => true,
            ExpressionKind::Identifier(_)
            | ExpressionKind::FieldAccess { .. }
            | ExpressionKind::ArrayAccess { .. } => {
                items.push(item);
                true
            }
            _ if targets => {
                self.seek(mark);
                false
            }
            _ => {
                items.push(item);
                true
            }
        }
    }

    /// Parse trailing format-phrase options after a frame item. Returns `false` if an
    /// option fails to parse (ending the outer frame item list).
    fn parse_frame_item_options(&mut self, dest: &mut SmallVec<[ExprId; 8]>) -> bool {
        loop {
            match self.peek().kind {
                Kind::Format | Kind::Form | Kind::Label | Kind::ColumnLabel | Kind::Help => {
                    let option = self.current;
                    self.advance();
                    if self.starts_format_literal() {
                        self.skip_format_value();
                    } else if let Some(e) = self.parse_head_item(|_| false) {
                        // A non-literal FORMAT/LABEL value is an expression
                        // (`LABEL v-name`); keep it as an option.
                        dest.push(e);
                    } else {
                        self.seek(option);
                        return false;
                    }
                }
                Kind::ViewAs => {
                    // `VIEW-AS <widget-type>`, whose own options such as
                    // `SIZE n BY n` the loop takes on the next pass.
                    let option = self.current;
                    self.advance();
                    if !Self::is_widget_type_kind(self.peek().kind) {
                        self.seek(option);
                        return false;
                    }
                    self.advance();
                }
                Kind::Size | Kind::SizeChars | Kind::SizePixels => {
                    if !self.parse_frame_size_option() {
                        return false;
                    }
                }
                Kind::At => {
                    if !self.parse_frame_at_option(dest) {
                        return false;
                    }
                }
                Kind::Validate | Kind::When => {
                    let option = self.current;
                    if !self.parse_condition_option(dest) {
                        self.seek(option);
                        return false;
                    }
                }
                Kind::To | Kind::Colon
                    if matches!(
                        self.peek_nth_non_comment(2).kind,
                        Kind::IntegerLiteral | Kind::DecimalLiteral
                    ) =>
                {
                    self.advance();
                    self.advance();
                }
                Kind::Bgcolor | Kind::Fgcolor | Kind::Font => {
                    let option = self.current;
                    self.advance();
                    if !self.consume_number() {
                        self.seek(option);
                        return false;
                    }
                }
                Kind::NoLabels
                | Kind::NoAttrSpace
                | Kind::AutoReturn
                | Kind::Deblank
                | Kind::Blank
                | Kind::NoTabStop => {
                    self.advance();
                }
                _ => return true,
            }
        }
    }

    /// `SIZE[CHARS|PIXELS] n BY m` option inside a format phrase.
    fn parse_frame_size_option(&mut self) -> bool {
        let option = self.current;
        self.advance();
        if !self.consume_number() || !self.check(Kind::By) {
            self.seek(option);
            return false;
        }
        self.advance(); // BY
        if !self.consume_number() {
            self.seek(option);
            return false;
        }
        true
    }

    /// `AT [ROW n] [COLUMN n]` or `AT expr` option inside a format phrase.
    fn parse_frame_at_option(&mut self, dest: &mut SmallVec<[ExprId; 8]>) -> bool {
        let next = self.peek_nth_non_comment(2).kind;
        if matches!(next, Kind::Row | Kind::Column) {
            // `AT [ROW n] [COLUMN n]`.
            let option = self.current;
            self.advance();
            if !self.consume_at_offset() {
                self.seek(option);
                return false;
            }
            return true;
        }
        if next == Kind::Identifier {
            // `AT X x Y y` and `AT v-col` are not modelled.
            return false;
        }
        // `AT n` or `AT <expression>`: a non-literal
        // expression is kept as an option.
        let at = self.current;
        self.advance();
        match self.parse_head_item(|_| false) {
            Some(e) if matches!(self.exprs.get(e).kind, ExpressionKind::Literal(_)) => true,
            Some(e) => {
                dest.push(e);
                true
            }
            None => {
                self.seek(at);
                false
            }
        }
    }

    /// `VALIDATE(condition, message)` or `WHEN condition` of a format phrase,
    /// with the cursor on the keyword. Pushes the non-literal expressions to
    /// `out`; returns false, with the cursor unspecified, when they do not parse.
    fn parse_condition_option(&mut self, out: &mut SmallVec<[ExprId; 8]>) -> bool {
        let validate = self.check(Kind::Validate);
        self.advance(); // consume VALIDATE / WHEN
        if validate {
            if !self.check(Kind::LeftParen) {
                return false;
            }
            self.advance();
        }
        loop {
            match self.parse_head_item(|_| false) {
                Some(e) if matches!(self.exprs.get(e).kind, ExpressionKind::Literal(_)) => {}
                Some(e) => out.push(e),
                None => return false,
            }
            if !(validate && self.check(Kind::Comma)) {
                break;
            }
            self.advance();
        }
        if validate {
            if !self.check(Kind::RightParen) {
                return false;
            }
            self.advance();
        }
        true
    }

    /// Whether the cursor starts a FORM item. A name followed by a number is an
    /// option the lexer does not classify (`QTY 3`, `MOUSE-POINTER 2`), not an
    /// item.
    fn starts_form_item(&self) -> bool {
        match self.peek().kind {
            Kind::StringLiteral
            | Kind::IntegerLiteral
            | Kind::DecimalLiteral
            | Kind::DateLiteral
            | Kind::Question
            | Kind::LeftParen
            | Kind::Minus => true,
            k if is_callable_kind(k) => !matches!(
                self.peek_nth_non_comment(2).kind,
                Kind::IntegerLiteral | Kind::DecimalLiteral
            ),
            _ => false,
        }
    }

    /// Whether the cursor starts a literal format value that
    /// [`Self::skip_format_value`] consumes. Any other value is a non-literal
    /// expression (`LABEL v-name`).
    fn starts_format_literal(&self) -> bool {
        matches!(
            self.peek().kind,
            Kind::StringLiteral
                | Kind::IntegerLiteral
                | Kind::DecimalLiteral
                | Kind::DateLiteral
                | Kind::Preprop
                | Kind::IncludeArgReference
        )
    }

    /// Consume an integer or decimal literal. These are the operands of the
    /// format-phrase size, position and colour options.
    fn consume_number(&mut self) -> bool {
        if matches!(
            self.peek().kind,
            Kind::IntegerLiteral | Kind::DecimalLiteral
        ) {
            self.advance();
            true
        } else {
            false
        }
    }

    /// The `[ROW n] [COLUMN n]` operands of an AT phrase, with the cursor on the
    /// first keyword. Requires at least one numeric operand; returns false, with
    /// the cursor unspecified, when a keyword has none.
    fn consume_at_offset(&mut self) -> bool {
        let mut found = false;
        if self.check(Kind::Row) {
            self.advance();
            if !self.consume_number() {
                return false;
            }
            found = true;
        }
        if self.check(Kind::Column) {
            self.advance();
            if !self.consume_number() {
                return false;
            }
            found = true;
        }
        found
    }

    /// `DOWN [STREAM s] [n] [frame-phrase]`, and the same for `UP`. The stream
    /// may also follow the line count.
    fn parse_down_up_statement(&mut self) -> ParseResult<StmtId> {
        let up = self.check(Kind::Up);
        self.advance(); // consume DOWN / UP
        let mut stream_name = None;
        let mut lines = None;
        if let Ok(stream) = self.parse_stream_head() {
            stream_name = stream;
            lines = self.parse_head_item(|k| {
                matches!(
                    k,
                    Kind::With | Kind::Frame | Kind::Stream | Kind::StreamHandle
                )
            });
            if stream_name.is_none()
                && let Ok(stream) = self.parse_stream_head()
            {
                stream_name = stream;
            }
        }
        let tail = self.skip_tail_to_statement_end();
        let kind = if up {
            StatementKind::Up { stream_name, lines }
        } else {
            StatementKind::Down { stream_name, lines }
        };
        Ok(self.stmt_with_tail(kind, tail))
    }

    // Parse DISPLAY statement
    /// `PUT [STREAM s | STREAM-HANDLE h] [UNFORMATTED] item ...`. Items are parsed
    /// until the first token that is not a value; the rest becomes the skipped tail.
    fn parse_put_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume PUT

        // A stream that is not a plain name leaves the whole statement to the
        // skipped tail.
        let stream_mark = self.current;
        let stream_name = if self.check(Kind::Stream) {
            self.advance();
            match self.parse_stream_name() {
                Ok(name) => Some(name),
                Err(_) => {
                    self.seek(stream_mark);
                    let tail = self.skip_tail_to_statement_end();
                    let kind = StatementKind::Put {
                        stream_name: None,
                        items: ExprList::EMPTY,
                    };
                    return Ok(self.stmt_with_tail(kind, tail));
                }
            }
        } else {
            None
        };
        if self.check(Kind::Unformatted) {
            self.advance();
        }

        let mut items: SmallVec<[ExprId; 8]> = SmallVec::new();
        while !self.check(Kind::Period) && !self.at_end() {
            if self.check(Kind::Skip) || self.check(Kind::Space) {
                self.advance();
                if self.check(Kind::LeftParen) {
                    let mark = self.current;
                    match self.parse_expression() {
                        Ok(e) => items.push(e),
                        Err(_) => {
                            self.seek(mark);
                            break;
                        }
                    }
                } else if self.check(Kind::IntegerLiteral) {
                    self.advance();
                }
                continue;
            }
            if matches!(
                self.peek().kind,
                Kind::At
                    | Kind::To
                    | Kind::Format
                    | Kind::Form
                    | Kind::Control
                    | Kind::Null
                    | Kind::Screen
                    | Kind::Cursor
                    | Kind::Stream
                    | Kind::StreamHandle
                    | Kind::Unformatted
            ) {
                break;
            }
            let mark = self.current;
            match self.parse_expression() {
                Ok(e) if self.current > mark => items.push(e),
                _ => {
                    self.seek(mark);
                    break;
                }
            }
        }

        let tail = self.skip_tail_to_statement_end();
        let items = self.push_expr_list(&items);
        Ok(self.stmt_with_tail(StatementKind::Put { stream_name, items }, tail))
    }

    fn parse_display_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume DISPLAY

        // Optional STREAM clause: DISPLAY STREAM stream-name ... A
        // STREAM-HANDLE names no stream: its expression is dropped, and its
        // names stay uses of the variables they read.
        let mut head = None;
        let stream_name = if self.check(Kind::Stream) {
            self.advance();
            Some(self.parse_stream_name()?)
        } else {
            if self.check(Kind::StreamHandle) {
                self.advance();
                head = self.parse_dropped_with_names();
            }
            None
        };
        if self.check(Kind::UnlessHidden) {
            self.advance();
        }

        let mut widget_options = SmallVec::new();
        let items = self.parse_display_items(&mut widget_options)?;
        let widget_options = self.push_expr_list(&widget_options);

        let mut except = Vec::new();
        // Parse optional EXCEPT clause
        if self.check(Kind::Except) {
            self.advance();
            while !self.at_display_clause() && !self.check(Kind::Period) && !self.at_end() {
                except.push(self.parse_except_field()?);
            }
        }

        let except = self.push_expr_list(&except);

        let mut frame = None;
        // Parse optional FRAME clause (may appear without WITH), the window
        // and NO-ERROR: the tail of the statement.
        if self.at_display_clause() {
            if self.check(Kind::KwIn) {
                self.advance();
                self.advance(); // WINDOW
                let window = self.parse_dropped_with_names();
                head = join_tails(head, window);
            }
            // Parse optional WITH FRAME clause
            if self.check(Kind::With) {
                self.advance();
            }
            if self.check(Kind::Frame) {
                self.advance();
                frame = Some(self.parse_identifier()?);
            }
            // Use skip_to_statement_end() to avoid stopping at field-access dots
            // inside expressions (e.g. title "..." + table.field + "...").
            // Skip all WITH options to statement end (handles field-access dots in
            // expressions like `title "prefix" + table.field + "suffix"`).
            let tail = join_tails(head, self.skip_tail_to_statement_end());
            return Ok(self.stmt_with_tail(
                StatementKind::Display {
                    stream_name,
                    items,
                    except,
                    frame,
                    widget_options,
                },
                tail,
            ));
        }

        self.expect_period("Expected '.' after DISPLAY statement")?;

        Ok(self.stmt_with_tail(
            StatementKind::Display {
                stream_name,
                items,
                except,
                frame,
                widget_options,
            },
            head,
        ))
    }

    /// An expression the statement does not keep, with the names in it as the
    /// harvested names of a skipped tail: a variable it reads is still read.
    fn parse_dropped_with_names(&mut self) -> Option<Box<SkippedTail>> {
        let lo = self.current;
        self.parse_expression_dropped();
        let hi = self.current;
        self.skipped_tail((lo, hi))
    }

    /// Whether the next token opens a clause that follows the items and the
    /// `EXCEPT` list of a `DISPLAY`: `WITH`, `FRAME`, `IN WINDOW` or `NO-ERROR`.
    /// A bare `IN` is not one, because `field IN FRAME f` is part of an item.
    /// The `IN WINDOW` check is defensive: `parse_expression` takes a bare `IN`
    /// of an item (`field IN FRAME f`) before the loops ask, and no valid input
    /// is known that the `WINDOW` check alone decides.
    fn at_display_clause(&self) -> bool {
        matches!(self.peek().kind, Kind::With | Kind::Frame | Kind::NoError)
            || (self.check(Kind::KwIn) && self.check_at(1, Kind::Window))
    }

    /// One entry of an `EXCEPT` field list: `field`, `table.field` or either with
    /// a subscript (`table.field[2]`).
    fn parse_except_field(&mut self) -> ParseResult<ExprId> {
        let name = self.parse_identifier()?;
        let mut field = self.spanned_expr(
            name.span.start,
            name.span.end,
            ExpressionKind::Identifier(name),
        );
        while self.is_field_access_ahead() {
            field = self.parse_field_access(field)?;
        }
        if self.check(Kind::LeftBracket) {
            let lo = self.exprs.get(field).span.start;
            self.advance(); // consume '['
            let index = self.parse_expression()?;
            self.expect_kind(
                Kind::RightBracket,
                "Expected ']' after field subscript in EXCEPT list",
            )?;
            let hi = self.prev_end();
            field = self.spanned_expr(
                lo,
                hi,
                ExpressionKind::ArrayAccess {
                    array: field,
                    index,
                },
            );
        }
        Ok(field)
    }

    /// Parse display items until `WITH`, `EXCEPT`, `FRAME`, or `.`.
    fn parse_display_items(
        &mut self,
        widget_options: &mut SmallVec<[ExprId; 4]>,
    ) -> ParseResult<Vec<DisplayItem>> {
        let mut items = Vec::new();
        while !self.check(Kind::Except)
            && !self.at_display_clause()
            && !self.check(Kind::Period)
            && !self.at_end()
        {
            // Standalone SKIP [n] or SPACE [n] directives between display items
            if self.check(Kind::Skip) || self.check(Kind::Space) {
                self.advance();
                if self.check(Kind::IntegerLiteral) {
                    self.advance();
                }
                continue;
            }
            // NO-ATTR-SPACE — display-level option that may appear anywhere in the item list
            if self.check(Kind::NoAttrSpace) {
                self.advance();
                continue;
            }
            // WHEN condition item — condition preceding the display item (pre-WHEN form)
            // Also handles WHEN cond WITH/FRAME/. where there is no following display item.
            if self.check(Kind::When) {
                self.advance();
                self.parse_expression_dropped();
                // If we're now at a statement terminator, the WHEN was trailing; restart loop
                // so the outer while condition can exit cleanly.
                if self.check(Kind::Except)
                    || self.at_display_clause()
                    || self.check(Kind::Period)
                    || self.at_end()
                {
                    continue;
                }
            }
            let expression = self.parse_expression()?;
            let when_condition = self.parse_display_item_options(widget_options)?;
            items.push(DisplayItem {
                expression,
                when_condition,
            });
        }
        Ok(items)
    }

    /// Consume per-item display options (`FORMAT`, `WHEN`, `AT`, `VIEW-AS`, etc.).
    fn parse_display_item_options(
        &mut self,
        widget_options: &mut SmallVec<[ExprId; 4]>,
    ) -> ParseResult<Option<ExprId>> {
        // Skip per-item display options (FORMAT, WHEN, AT, VIEW-AS, etc.)
        // These can appear in any order after the item expression.
        let mut when_condition = None;
        loop {
            if let Some(length) = self.aggregate_phrase_len() {
                // No pass reads the break group of the phrase.
                let phrase_start = self.current;
                for _ in 0..length {
                    self.advance();
                }
                self.note_dropped(phrase_start);
            } else if self.check(Kind::Format)
                || self.check(Kind::Form)
                || self.check(Kind::ColumnLabel)
                || self.check(Kind::Label)
            {
                self.advance();
                self.skip_format_value();
            } else if self.check(Kind::When) {
                // Post-item WHEN condition (can appear after FORMAT or AT options)
                self.advance();
                when_condition = Some(self.parse_expression()?);
            } else if self.check(Kind::At) {
                // AT column-number or @ column-reference
                self.advance();
                if !self.check(Kind::Period) && !self.check(Kind::With) {
                    self.parse_expression_dropped();
                }
            } else if self.check(Kind::ViewAs) {
                // VIEW-AS widget-type [SIZE[CHARS] n BY m] — consume widget descriptor
                self.advance();
                // Consume widget type (text, editor, fill-in, etc.)
                // TEXT is a keyword but valid as widget type here.
                if Self::can_be_identifier(self.peek().kind) || self.check(Kind::Text) {
                    self.advance();
                }
                // Consume optional SIZE [SIZE-CHARS / CHARS] n BY m
                while matches!(
                    self.peek().kind,
                    Kind::IntegerLiteral | Kind::DecimalLiteral | Kind::By
                ) || (Self::can_be_identifier(self.peek().kind)
                    && !matches!(
                        self.peek().kind,
                        Kind::When
                            | Kind::At
                            | Kind::Period
                            | Kind::With
                            | Kind::Format
                            | Kind::Label
                            | Kind::ColumnLabel
                    )
                    && !self.at_widget_option_with_operand())
                {
                    self.advance();
                }
            } else if self.check(Kind::NoLabels) || self.check(Kind::NoAttrSpace) {
                self.advance();
            } else if self.check(Kind::Skip) || self.check(Kind::Space) {
                // SKIP [n] or SPACE [n]
                self.advance();
                if self.check(Kind::IntegerLiteral) {
                    self.advance();
                }
            } else if self.check(Kind::Colon) || self.check(Kind::To) {
                // COLON n — column position specifier
                // TO n — ending column specifier
                self.advance();
                if self.check(Kind::IntegerLiteral) || self.check(Kind::DecimalLiteral) {
                    self.advance();
                }
            } else if self.at_widget_option_with_operand() && self.has_option_operand() {
                self.advance();
                widget_options.push(self.parse_expression()?);
            } else {
                break;
            }
        }
        Ok(when_condition)
    }

    // Parse MESSAGE statement
    fn parse_message_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume MESSAGE

        let mut items: SmallVec<[ExprId; 8]> = SmallVec::new();
        // Parse message items until VIEW-AS, SET, UPDATE, or period
        while !self.check(Kind::ViewAs)
            && !self.check(Kind::Set)
            && !self.check(Kind::Update)
            && !self.check(Kind::Period)
            && !self.at_in_window()
            && !self.at_end()
        {
            // Recognize SKIP / SKIP(n) as formatting directives — don't treat as identifiers
            if self.check(Kind::Skip) {
                self.advance();
                // SKIP(n) — consume the parenthesized integer
                if self.check(Kind::LeftParen) {
                    self.advance();
                    if self.check(Kind::IntegerLiteral) {
                        self.advance();
                    }
                    if self.check(Kind::RightParen) {
                        self.advance();
                    }
                }
                continue;
            }
            items.push(self.parse_expression()?);
        }

        // Of VIEW-AS ALERT-BOX only the TITLE expression is read.
        if self.check(Kind::ViewAs) {
            self.advance();
            while !self.check(Kind::Set)
                && !self.check(Kind::Update)
                && !self.check(Kind::Period)
                && !self.at_in_window()
                && !self.at_end()
            {
                if self.check(Kind::Title) {
                    self.advance();
                    items.push(self.parse_expression()?);
                } else {
                    self.advance();
                }
            }
        }

        let mut set_targets = Vec::new();
        let mut fields = Vec::new();
        // Parse optional SET or UPDATE variable list
        if self.check(Kind::Set) || self.check(Kind::Update) {
            self.parse_message_set_or_update(&mut set_targets, &mut fields)?;
        }
        if self.at_in_window() {
            self.advance();
            self.advance();
            items.push(self.parse_expression()?);
        }

        self.expect_period("Expected '.' after MESSAGE statement")?;

        let items = self.push_expr_list(&items);
        Ok(self.stmt(StatementKind::Message {
            items,
            set_targets,
            fields,
        }))
    }

    fn at_in_window(&self) -> bool {
        self.check(Kind::KwIn) && self.peek_at(1).kind == Kind::Window
    }

    /// `SET` / `UPDATE` target list at the end of a `MESSAGE` statement.
    fn parse_message_set_or_update(
        &mut self,
        set_targets: &mut Vec<Identifier>,
        fields: &mut Vec<FrameField>,
    ) -> ParseResult<()> {
        self.advance(); // consume SET or UPDATE
        // Parse variable names until period or another clause
        while !self.check(Kind::Period) && !self.at_end() {
            // Skip FORMAT "string" if present after a variable
            if self.check(Kind::Format) || self.check(Kind::Form) {
                self.advance();
                if self.check(Kind::StringLiteral) {
                    self.advance();
                }
                continue;
            }
            // Skip field modifiers: AUTO-RETURN, NO-ECHO, etc.
            if self.check(Kind::AutoReturn) {
                self.advance();
                continue;
            }
            // A stray AS with no name before it: skip it and its type.
            if self.check(Kind::KwAs) {
                self.advance();
                self.parse_data_type().ok();
                continue;
            }
            if !Self::can_be_identifier(self.peek().kind) {
                break;
            }
            let name = self.parse_identifier()?;
            let after_name = self.current;
            // `name AS type` / `name LIKE field` declares the field.
            if self.check(Kind::KwAs) || self.check(Kind::Like) {
                match self.parse_type_source() {
                    Ok(type_source) => fields.push(FrameField { name, type_source }),
                    Err(_) => {
                        self.seek(after_name);
                        set_targets.push(name);
                    }
                }
            } else {
                set_targets.push(name);
            }
        }
        Ok(())
    }

    // Parse ASSIGN statement: ASSIGN target = value [target = value ...].
    fn parse_assign_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume ASSIGN
        // ASSIGN FRAME framename [field...] -- frame-field assignment form (no = pairs)
        // skip_to_period() already consumes the terminating period
        if self.check(Kind::Frame) {
            let range = self.skip_to_period();
            let tail = self.skipped_tail(range);
            return Ok(self.stmt_with_tail(
                StatementKind::Assign {
                    assignments: AssignList::EMPTY,
                },
                tail,
            ));
        }
        let (assignments, tail) = self.parse_assign_pairs()?;
        // Optional NO-ERROR after ASSIGN
        if self.check(Kind::NoError) {
            self.advance();
        }
        // parse_assign_pairs() may have consumed the period via skip_to_statement_end()
        // when '=' was missing; only consume it here if it's still present.
        if self.check(Kind::Period) {
            self.advance();
        }
        Ok(self.stmt_with_tail(StatementKind::Assign { assignments }, tail))
    }

    /// Parse one or more `target = value` pairs for ASSIGN and BUFFER-COPY ASSIGN clauses.
    /// Stops at period, NO-ERROR, or end of input.
    ///
    /// The tail is what a missing `=` made it skip, if anything; the caller
    /// attaches it to its statement.
    fn parse_assign_pairs(&mut self) -> ParseResult<AssignPairs> {
        let mut assignments = PairScratch::new();
        let mut tail = None;
        while !self.check(Kind::Period) && !self.check(Kind::NoError) && !self.at_end() {
            let pair_start = self.current;
            let target = self.parse_additive()?;
            // Optional IN FRAME/BROWSE before '=': widget:attr IN FRAME f = value
            if self.at_in_widget_phrase() {
                self.advance(); // consume IN
                self.advance(); // consume the widget type
                self.consume_widget_name();
            }
            // If '=' is missing, the target expression consumed more than just the LHS
            // (e.g. MENU widget-name:HANDLE where MENU is an identifier prefix).
            // Skip to statement end and return accumulated pairs rather than erroring.
            // The dropped target is part of the tail.
            if !self.check(Kind::Equals) {
                let (_, hi) = self.skip_to_statement_end();
                tail = self.skipped_tail((pair_start, hi));
                break;
            }
            self.advance(); // consume '='
            // Handle "ASSIGN x = ." — assignment with no value, period terminates.
            // This pattern appears in old character-UI code where the value is set
            // by a prior CHOOSE/UPDATE widget interaction.
            if self.check(Kind::Period) {
                let offset = self.peek().start;
                let span = Span {
                    start: offset,
                    end: offset,
                };
                assignments.push(AssignPair {
                    target,
                    value: self.spanned_expr(
                        span.start,
                        span.end,
                        ExpressionKind::Literal(oxabl_ast::Literal::Unknown(
                            oxabl_ast::UnknownLiteral { span },
                        )),
                    ),
                });
                continue;
            }
            let value = self.parse_assignment_value()?;
            // Optional IN FRAME framename clause (specifies frame context for widget assignment)
            if self.check(Kind::KwIn) && self.peek_at(1).kind == Kind::Frame {
                self.advance(); // consume IN
                self.advance(); // consume FRAME
                self.consume_widget_name();
            }
            // Optional WHEN condition: field = expr WHEN condition
            if self.check(Kind::When) {
                self.advance(); // consume WHEN
                self.parse_expression_dropped(); // consume condition
            }
            assignments.push(AssignPair { target, value });
        }
        Ok((self.stmts.push_assigns(&assignments), tail))
    }

    /// Parse the RHS of `target = value` for ASSIGN and bare assignment.
    ///
    /// Fast path: non-IF values go through `parse_or` (same as historical ASSIGN).
    ///
    /// ADM2 xp-property / include-arg character lists expand to unquoted
    /// comma-separated identifiers after Progress-like quote stripping:
    /// `BUFFER-VALUE = dataAvailable,confirmContinue,isUpdatePending`.
    /// When the value starts with `ident ',' ident`, fold the list into one
    /// string literal covering the full source span. This only fires on token
    /// sequences that are parse errors without the fold.
    fn parse_assignment_value(&mut self) -> ParseResult<ExprId> {
        if self.check(Kind::KwIf) {
            return self.parse_expression();
        }
        if self.looks_like_unquoted_comma_ident_list() {
            return Ok(self.parse_unquoted_comma_ident_list());
        }
        self.parse_or()
    }

    /// `ident ',' ident …` at the current cursor (no `=` after the post-comma ident).
    fn looks_like_unquoted_comma_ident_list(&self) -> bool {
        if !Self::can_be_identifier(self.peek().kind) {
            return false;
        }
        if !self.check_at(1, Kind::Comma) {
            return false;
        }
        self.can_continue_comma_list_at(2)
    }

    /// Whether the token at `ident_offset` can extend an unquoted comma-ident list.
    ///
    /// Excludes `NO-ERROR` / `WHEN` / `IN`, and refuses `ident =` (next ASSIGN pair).
    fn can_continue_comma_list_at(&self, ident_offset: usize) -> bool {
        let ident_kind = self.peek_at(ident_offset).kind;
        if matches!(
            ident_kind,
            Kind::NoError
                | Kind::When
                | Kind::KwIn
                | Kind::Period
                | Kind::Eof
                | Kind::Comma
                | Kind::Equals
        ) {
            return false;
        }
        if !Self::can_be_identifier(ident_kind) {
            return false;
        }
        // Do not swallow `, name =` as a list continuation.
        if self.peek_at(ident_offset + 1).kind == Kind::Equals {
            return false;
        }
        true
    }

    /// Consume `ident (',' ident)+` and emit a synthetic character string literal.
    fn parse_unquoted_comma_ident_list(&mut self) -> ExprId {
        let start = self.peek().start;
        self.advance(); // first identifier
        while self.check(Kind::Comma) && self.can_continue_comma_list_at(1) {
            self.advance(); // ','
            self.advance(); // identifier
        }
        let end = self.token_at(self.current - 1).end;
        let value = self
            .names
            .intern(&self.source[start as usize..end as usize]);
        self.spanned_expr(
            start,
            end,
            ExpressionKind::Literal(Literal::String(StringLiteral {
                span: Span { start, end },
                value,
            })),
        )
    }

    /// Non-allocating lookahead: does the upcoming token stream look like another
    /// `target = value` pair for bare multi-assign (no leading ASSIGN keyword)?
    ///
    /// Must not parse or allocate NodeIds (ast-invariants.md §2 — dense contiguous
    /// allocator; no speculative parse + rollback).
    fn looks_like_bare_assign_pair_ahead(&self) -> bool {
        if self.at_end() || self.check(Kind::Period) || self.check(Kind::NoError) {
            return false;
        }
        let next = self.peek().kind;
        // Negative guard: next token starts a new statement / block closer.
        if can_start_statement(next)
            || matches!(
                next,
                Kind::PreprocIf
                    | Kind::PreprocElse
                    | Kind::PreprocElseif
                    | Kind::PreprocEndif
                    | Kind::PreprocScopedDefine
                    | Kind::PreprocGlobalDefine
                    | Kind::PreprocUndefine
                    | Kind::KwReturn
                    | Kind::End
                    | Kind::KwElse
                    | Kind::Leave
                    | Kind::Next
            )
        {
            return false;
        }
        // Assignment targets start with an identifier-like token (variable, handle,
        // or keyword-as-ident). Reject punctuation / literals as pair starts.
        if !Self::can_be_identifier(next) {
            return false;
        }

        // Scan forward for `=` at paren/bracket depth 0 before period / EOF.
        // Bound the scan so a runaway stream cannot quadratic-scan forever;
        // chained `h:BUFFER-FIELD(...):BUFFER-VALUE` is well under 64 tokens.
        let mut depth: i32 = 0;
        for i in 0..64 {
            if self.current + i >= self.tokens.len() {
                break;
            }
            let k = self.peek_at(i).kind;
            match k {
                Kind::LeftParen | Kind::LeftBracket => depth += 1,
                Kind::RightParen | Kind::RightBracket => {
                    depth = depth.saturating_sub(1);
                }
                Kind::Equals if depth == 0 => {
                    // Need at least one target token before `=`.
                    return i > 0;
                }
                Kind::Period | Kind::Eof if depth == 0 => return false,
                _ => {}
            }
        }
        false
    }

    // Parse FUNCTION definition
    // FUNCTION name RETURNS type [(params)]:
    //   body
    // END [FUNCTION].
    fn parse_function(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume FUNCTION (identifier)
        // Parse function name
        let name = self.parse_identifier()?;

        // RETURNS / RETURN is optional in ABL function declarations
        if self.check(Kind::Returns) || self.check(Kind::KwReturn) {
            self.advance();
        }
        // Parse return type
        let return_type = self.parse_data_type_at(TypePlace::Returned)?;
        // Consume optional EXTENT [n] on the return type (e.g. "CHARACTER EXTENT 5")
        if self.check(Kind::Extent) {
            self.advance();
            if self.check(Kind::IntegerLiteral) {
                self.advance();
            }
        }
        // Optional access modifier between return type and parameter list
        // (e.g., `function name char private (input p as char):`)
        if matches!(
            self.peek().kind,
            Kind::Public
                | Kind::Private
                | Kind::Protected
                | Kind::PackagePrivate
                | Kind::PackageProtected
                | Kind::KwStatic
        ) {
            self.advance();
        }

        // Optional parameter list in parentheses. Signature params become
        // DefineParameter statements prepended onto the function body so the
        // semantic declare pass binds them into ScopeKind::Function (#68).
        // Prototypes (FORWARD / IN … / MAP TO …) keep them apart from the body,
        // which stays empty, so prototype-only symbols do not collide with a
        // later definition.
        let signature_params = if self.check(Kind::LeftParen) {
            self.parse_parenthesized_param_ids()?
        } else {
            ParamIds::new()
        };

        if let Some(tail) = self.try_parse_function_prototype_tail()? {
            let prototype_parameters = self.push_stmt_list(&signature_params);
            return Ok(self.stmt_with_tail(
                StatementKind::Function {
                    name,
                    return_type,
                    body: StmtList::EMPTY,
                    prototype_parameters,
                },
                tail,
            ));
        }

        // Accept either ':' or '.' to open the function body (legacy ABL uses '.')
        if self.check(Kind::Colon) || self.check(Kind::Period) {
            self.advance();
        } else {
            return Err(ParseError {
                message: "Expected ':' after FUNCTION header".to_string(),
                span: self.current_span(),
            });
        }

        // Parse body until END; prepend signature params so they bind in-scope.
        let base = self.stmt_base();
        self.scratch.extend_from_slice(&signature_params);
        while !self.check(Kind::End) && !self.at_end() {
            self.parse_block_statement_recovering();
        }

        self.recover_block_end(
            Some(Kind::Function),
            "Expected END at end of FUNCTION body",
            "Expected '.' after END FUNCTION",
        );
        let body = self.finish_stmts(base);

        Ok(self.stmt(StatementKind::Function {
            name,
            return_type,
            body,
            prototype_parameters: StmtList::EMPTY,
        }))
    }

    /// Parse `FORWARD.`, `IN super|handle.`, or `MAP TO ... .` on a `FUNCTION` header.
    /// Returns `Ok(Some(tail))` when the function is a body-less prototype.
    fn try_parse_function_prototype_tail(
        &mut self,
    ) -> ParseResult<Option<Option<Box<SkippedTail>>>> {
        // FORWARD declaration: FUNCTION name [RETURNS] type [(params)] FORWARD.
        // FORWARD is an identifier token (not a reserved keyword).
        let is_forward =
            self.check(Kind::Identifier) && self.peek_text_eq_ignore_ascii_case("forward");
        if is_forward {
            self.advance();
            // FORWARD declarations may end with '.' or ':' (legacy ABL uses ':')
            if self.check(Kind::Period) || self.check(Kind::Colon) {
                self.advance();
            } else {
                return Err(ParseError {
                    message: "Expected '.' after FUNCTION FORWARD".to_string(),
                    span: self.current_span(),
                });
            }
            return Ok(Some(None));
        }
        // IN super|this-procedure|handle — external function reference (forward declaration)
        // e.g. "function name returns type (params) in super."
        if self.check(Kind::KwIn) {
            let tail = self.skip_tail_to_statement_end();
            return Ok(Some(tail));
        }
        // MAP TO name IN handle — external function mapping (class context)
        if self.check(Kind::Map) {
            while !self.check(Kind::Period) && !self.at_end() {
                self.advance();
            }
            self.expect_period("Expected '.' after MAP TO")?;
            return Ok(Some(None));
        }
        Ok(None)
    }

    // Parse the block body for code blocks like DO, consume till END.
    // Also handles CATCH and FINALLY blocks that appear before END.
    pub(crate) fn parse_block_body(&mut self) -> ParseResult<StmtList> {
        let base = self.stmt_base();

        loop {
            if self.at_end() {
                break;
            }
            // END is the block terminator — but END TRIGGERS. is a nested trigger
            // block terminator (from CREATE widget ASSIGN ... TRIGGERS:...END TRIGGERS.)
            // that can appear *inside* a DO/FOR/REPEAT body. Consume it and continue
            // so that the outer block's own END. is handled correctly.
            // TRIGGERS lexes as Kind::Triggers (dedicated keyword, not Kind::Identifier).
            if self.check(Kind::End) {
                // Look ahead past any comment tokens to find the real next token.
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
                    continue;
                }
                break; // This END closes the current block.
            }
            self.parse_block_statement_recovering();
        }

        // Consume the END (or record its absence at EOF) — either way the block
        // survives with the statements parsed so far. See recover_block_end.
        self.recover_block_end(
            None,
            "Expected END to close block",
            "Expected '.' to end statement",
        );

        Ok(self.finish_stmts(base))
    }

    // Parse CATCH e AS ClassName:
    //   body
    // END CATCH.
    fn parse_catch_block(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume CATCH

        let error_var = self.parse_identifier()?;
        self.expect_kind(Kind::KwAs, "Expected AS after CATCH variable")?;

        // Skip optional CLASS keyword: CATCH e AS CLASS SysError:
        if self.check(Kind::Class) {
            self.advance();
        }

        // Parse error class type (e.g., Progress.Lang.Error)
        // This may be a dotted name
        let start = self.peek().start;
        self.advance(); // consume first part
        while self.check(Kind::Period) {
            // Check if next is an identifier (part of class name) vs statement terminator
            if Self::can_be_identifier(self.peek_at(1).kind) || self.word_touches_period() {
                self.advance(); // consume dot
                self.advance(); // consume next part
            } else {
                break;
            }
        }
        let end = self.token_at(self.current - 1).end;
        let error_type = self.slice(start, end).to_string();

        self.expect_kind(Kind::Colon, "Expected ':' after CATCH type")?;

        // Parse body until END
        let base = self.stmt_base();
        while !self.check(Kind::End) && !self.at_end() {
            self.parse_block_statement_recovering();
        }

        self.recover_block_end(
            Some(Kind::Catch),
            "Expected END to close CATCH",
            "Expected '.' after END CATCH",
        );
        let body = self.finish_stmts(base);

        Ok(self.stmt(StatementKind::Catch {
            error_var,
            error_type,
            body,
        }))
    }

    // Parse FINALLY:
    //   body
    // END FINALLY.
    fn parse_finally_block(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume FINALLY
        self.expect_kind(Kind::Colon, "Expected ':' after FINALLY")?;

        let base = self.stmt_base();
        while !self.check(Kind::End) && !self.at_end() {
            self.parse_block_statement_recovering();
        }

        self.recover_block_end(
            Some(Kind::Finally),
            "Expected END to close FINALLY",
            "Expected '.' after END FINALLY",
        );
        let body = self.finish_stmts(base);

        Ok(self.stmt(StatementKind::Finally { body }))
    }

    /// Skip an optional `FIELDS [(field ...)]` or `EXCEPT [(field ...)]` field
    /// list of a record phrase. The field names are not modelled.
    fn skip_fields_phrase(&mut self) {
        if !self.check(Kind::Fields) && !self.check(Kind::Except) {
            return;
        }
        let lo = self.current;
        self.advance(); // consume FIELDS / EXCEPT
        if !self.check(Kind::LeftParen) {
            self.note_dropped(lo);
            return;
        }
        let mut depth = 0usize;
        while !self.at_end() {
            match self.peek().kind {
                Kind::LeftParen => depth += 1,
                Kind::RightParen => depth -= 1,
                _ => {}
            }
            self.advance();
            if depth == 0 {
                break;
            }
        }
        self.note_dropped(lo);
    }

    /// Parse a RUN target name, returning it alongside its own byte extent.
    ///
    /// ABL procedure names can contain hyphens (e.g., `calculate-total`) and may have
    /// file extensions (e.g., `my-proc.p`). The name ends at the first whitespace or
    /// comment, so a period followed by whitespace is the statement terminator.
    fn parse_procedure_name(&mut self) -> ParseResult<(NameId, Span)> {
        let (valid, numeric_start) = self.can_start_procedure_name();
        if !valid {
            return Err(ParseError {
                message: "Expected procedure name after RUN".to_string(),
                span: tok_span(self.peek()),
            });
        }

        let start = self.peek().start;
        // Leading `./`, `../` and `./../` components.
        while matches!(self.peek().kind, Kind::Period | Kind::Slash)
            && matches!(self.peek_at(1).kind, Kind::Period | Kind::Slash)
            && self.procedure_name_touches(1)
        {
            self.advance();
        }
        if self.check(Kind::Slash) {
            // Absolute path (or the `/` after leading dots): consume the `/` and
            // the first path segment.
            self.advance();
            if self.at_segment_start() && self.procedure_name_touches(0) {
                self.advance();
            }
        } else if self.check(Kind::Period) {
            // `.\x.p`: the lexer folds the backslash into the identifier.
            self.advance();
            self.advance();
        } else {
            self.advance();
        }
        self.consume_touching_words();
        self.consume_procedure_name_tail();

        let end = self.prev_end();
        let span = Span { start, end };
        // A bare number is no program name.
        if numeric_start && self.slice(start, end).bytes().all(|b| b.is_ascii_digit()) {
            return Err(ParseError {
                message: "Expected procedure name after RUN".to_string(),
                span,
            });
        }
        let name = self.names.intern(self.slice(start, end));
        Ok((name, span))
    }

    /// Whether the current token can start a `RUN` procedure path, and whether it is numeric.
    fn can_start_procedure_name(&self) -> (bool, bool) {
        // Procedure names are file paths and can start with any word-like token,
        // including reserved keywords (e.g., `do/limit.p`, `for/something.p`),
        // a digit (`3rd/x.p`), a `/` (`RUN /opt/app/batch.p`) or `./` / `../`.
        let first = self.peek().kind;
        let leading_dot = first == Kind::Period
            && matches!(self.peek_at(1).kind, Kind::Period | Kind::Slash)
            && self.peek_at(1).start == self.peek().end;
        let backslash_after_dot = first == Kind::Period
            && self.peek_at(1).kind == Kind::Identifier
            && self.peek_at(1).start == self.peek().end
            && self.source[self.peek_at(1).start as usize..].starts_with('\\');
        let numeric_start = matches!(
            first,
            Kind::IntegerLiteral | Kind::DecimalLiteral | Kind::DateLiteral
        );
        let valid = Self::is_word_kind(first)
            || first == Kind::Slash
            || leading_dot
            || backslash_after_dot
            || numeric_start;
        (valid, numeric_start)
    }

    /// Whether token at `offset` directly touches the token before it (no gap or comment).
    fn procedure_name_touches(&self, offset: usize) -> bool {
        // A name never holds whitespace or a comment, so every later token
        // must touch the one before it. The check stops the target at
        // `PERSISTENT`, `ON`, `(`, a comment or the next statement.
        let tok = self.peek_at(offset);
        let before = if offset == 0 {
            self.prev_end()
        } else {
            self.peek_at(offset - 1).end
        };
        tok.start == before
    }

    /// Consume `/component` and `.ext` continuations touching the current `RUN` path.
    fn consume_procedure_name_tail(&mut self) {
        // Further path components (`orders/calc_total.p`, `a.b/c.p`) and dotted
        // extensions or method names (`my-proc.p`, `Dataset.Fill`, `a/b.c.p`). A
        // component may start with a digit (`rpt/170summary.p`), which lexes as
        // an IntegerLiteral followed by an Identifier.
        //
        // The period and the word after it must both touch their neighbours: a
        // statement-terminating period is followed by whitespace, and `RUN` is
        // usable as an identifier, so `RUN write-header. RUN build-list.` must
        // not fold the next statement into the target. Block-terminating keywords
        // like END, WHEN, THEN are excluded even when adjacent.
        loop {
            if self.check(Kind::Slash)
                && self.procedure_name_touches(0)
                && self.procedure_name_touches(1)
                && self.at_segment_start_at(1)
            {
                self.advance(); // consume '/'
                self.advance(); // consume next path component
                self.consume_touching_words();
            } else if self.check(Kind::Period)
                && self.procedure_name_touches(0)
                && self.procedure_name_touches(1)
                && (self.check_at(1, Kind::Identifier)
                    || Self::can_be_identifier(self.peek_at(1).kind)
                    || self.check_at(1, Kind::IntegerLiteral))
            {
                self.advance(); // consume the period
                self.advance(); // consume the extension or method name
                self.consume_touching_words();
            } else {
                break;
            }
        }
    }

    /// Whether the token `offset` ahead can start a `RUN` path component.
    fn at_segment_start_at(&self, offset: usize) -> bool {
        let kind = self.peek_at(offset).kind;
        Self::is_word_kind(kind)
            || matches!(
                kind,
                Kind::IntegerLiteral | Kind::DecimalLiteral | Kind::DateLiteral
            )
    }

    fn at_segment_start(&self) -> bool {
        self.at_segment_start_at(0)
    }

    /// Consume word tokens that touch the previous one: the rest of a component
    /// the lexer split in two, like `170summary`.
    fn consume_touching_words(&mut self) {
        while Self::is_word_kind(self.peek().kind) && self.peek().start == self.prev_end() {
            self.advance();
        }
    }

    /// Check if the current token is the start of a find clause (WHERE, lock, no-error, terminator)
    fn is_find_clause_start(&self) -> bool {
        matches!(
            self.peek().kind,
            Kind::KwWhere
                | Kind::NoLock
                | Kind::ShareLock
                | Kind::ExclusiveLock
                | Kind::NoError
                | Kind::NoWait
                | Kind::UseIndex
                | Kind::NoPrefetch
                | Kind::Using
                | Kind::Period
        )
    }

    /// Parse an include file reference as a statement: {file.i} or {file.i args}
    fn parse_include_reference_statement(&mut self) -> ParseResult<StmtId> {
        let token = self.advance();
        let text = match token.text(self.source) {
            Some(text) => text,
            None => self.slice(token.start + 1, token.end - 1).trim(),
        };
        let path_and_args = self.names.intern(text);
        let span = tok_span(&token);

        // Include references don't require a period terminator since they are
        // preprocessor constructs that expand to arbitrary code. But consume
        // a period if present (common in ABL: `{file.i}.`)
        if self.check(Kind::Period) {
            self.advance();
        }

        Ok(self.stmt(StatementKind::IncludeReference {
            path_and_args,
            span,
        }))
    }

    /// Parse an include positional argument reference as a statement: {0}, {1}, {2}
    fn parse_include_arg_reference_statement(&mut self) -> ParseResult<StmtId> {
        let token = self.advance();
        let span = tok_span(&token);
        let Some(index) = token.include_arg_index(self.source) else {
            return Err(ParseError {
                message: "Expected integer index in include argument reference".to_string(),
                span,
            });
        };

        if self.check(Kind::Period) {
            self.advance();
        }

        Ok(self.stmt(StatementKind::IncludeArgReference { index, span }))
    }

    // ===================== OO-ABL parsing =====================

    /// Parse a CLASS definition.
    ///
    /// ```text
    /// `CLASS [ABSTRACT] [FINAL] dotted-name [INHERITS name] [IMPLEMENTS name, ...]`
    /// `    [USE-WIDGET-POOL] [ABSTRACT] [FINAL] [SERIALIZABLE]:`
    ///     body
    /// END CLASS.
    /// ```
    fn parse_class_modifiers(&mut self, is_abstract: &mut bool, is_final: &mut bool) {
        loop {
            if self.check(Kind::Abstract) {
                self.advance();
                *is_abstract = true;
            } else if self.check(Kind::Final) {
                self.advance();
                *is_final = true;
            } else {
                break;
            }
        }
    }

    /// Reads the `<...>` after a supertype name in a CLASS or INTERFACE header
    /// into `arguments`. The header keeps the bare name of the supertype, and
    /// the arguments go to the model on their own.
    fn read_supertype_arguments(&mut self, arguments: &mut Vec<TypeArgument>) {
        if self.check(Kind::LessThan) {
            arguments.extend(self.parse_generic_type_args().0);
        }
    }

    /// The stored form of the arguments that the supertypes of a header wrote.
    fn store_header_arguments(&mut self, arguments: Vec<TypeArgument>) -> Option<TypeArgsId> {
        (!arguments.is_empty()).then(|| self.exprs.push_type_args(TypeArguments(arguments)))
    }

    /// Reads the declaration `<T AS Progress.Lang.Object, U>` after the name of
    /// a CLASS or INTERFACE and keeps the parameter names, each with the class
    /// names of its constraint. OpenEdge 12.8.9 refuses a user-defined generic
    /// declaration, so this is a reading of how the type arguments are
    /// written: a word that opens the list or follows a top-level comma
    /// declares a parameter, and the class names after its `AS` constrain it.
    fn parse_header_type_parameters(&mut self) -> Option<TypeArgsId> {
        if !self.check(Kind::LessThan) {
            return None;
        }
        self.advance(); // consume `<`
        let mut parameters: Vec<TypeArgument> = Vec::new();
        let mut expect_name = true;
        // Each pass moves at least one token or ends the loop.
        loop {
            if self.at_end() || self.at_generic_stop() {
                self.type_parameter_error("Unclosed '<' in type parameters");
                break;
            }
            let kind = self.peek().kind;
            match kind {
                Kind::GreaterThan | Kind::Comma => {
                    if expect_name {
                        self.type_parameter_error("Expected a type parameter name");
                    }
                    self.advance();
                    expect_name = true;
                    if kind == Kind::GreaterThan {
                        break;
                    }
                }
                _ if expect_name && Self::is_word_kind(kind) => {
                    parameters.push(self.type_parameter());
                    expect_name = false;
                }
                Kind::KwAs if !expect_name => {
                    self.advance();
                    let next = self.peek().kind;
                    if !(self.starts_type_argument(next) || Self::is_data_type_kind(next)) {
                        self.type_parameter_error("Expected a type after AS in type parameters");
                    }
                }
                _ if !expect_name && self.starts_type_argument(kind) => {
                    // A class of the constraint: `T AS pkg.Item<Other>`.
                    self.constraint_class(&mut parameters);
                }
                Kind::Period => {
                    // A period that no name took: `T AS a.>`.
                    self.type_parameter_error("Unexpected '.' in type parameters");
                    self.advance();
                }
                _ => {
                    self.advance();
                }
            }
        }
        self.store_header_arguments(parameters)
    }

    /// Record an error at the current token of a type parameter list.
    fn type_parameter_error(&mut self, message: &str) {
        self.record_error(ParseError {
            message: message.to_string(),
            span: self.current_span(),
        });
    }

    /// The type parameter that the current word declares, with its token read.
    fn type_parameter(&mut self) -> TypeArgument {
        let token = self.advance();
        TypeArgument {
            name: Identifier {
                span: Span {
                    start: token.start,
                    end: token.end,
                },
                name: self.intern_ident(token.start, token.end),
            },
            arguments: TypeArguments::default(),
        }
    }

    /// Read the class of a constraint into the last of `parameters`. A word-like
    /// token always reads as a name; the loop moves on all the same.
    fn constraint_class(&mut self, parameters: &mut [TypeArgument]) {
        match self.parse_class_qualified_name() {
            Ok(name) => {
                let arguments = self.parse_generic_type_args();
                if let Some(parameter) = parameters.last_mut() {
                    parameter.arguments.0.push(TypeArgument { name, arguments });
                }
            }
            Err(_) => {
                self.advance();
            }
        }
    }

    /// `ABSTRACT` and `FINAL` before the name of a class, as (abstract, final).
    /// One of them is a modifier only when a name follows it: `CLASS Final:`
    /// declares a class called `Final`.
    fn parse_modifiers_before_class_name(&mut self) -> (bool, bool) {
        let (mut is_abstract, mut is_final) = (false, false);
        while matches!(self.peek().kind, Kind::Abstract | Kind::Final)
            && self.is_class_word(self.peek_at(1))
        {
            is_abstract |= self.check(Kind::Abstract);
            is_final |= self.check(Kind::Final);
            self.advance();
        }
        (is_abstract, is_final)
    }

    fn parse_class(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume CLASS

        let (mut is_abstract, mut is_final) = self.parse_modifiers_before_class_name();

        // Parse class name (dotted). Use parse_class_qualified_name() so that reserved
        // keywords used as namespace prefixes (e.g. `do.widgetobj`) are accepted.
        let name = self.parse_class_qualified_name()?;
        let type_parameters = self.parse_header_type_parameters();

        // The options may follow any clause; ABL documents them after INHERITS/IMPLEMENTS
        let mut use_widget_pool = false;
        let mut inherits = None;
        let mut implements = Vec::new();
        let mut supertype_arguments = Vec::new();
        loop {
            self.parse_class_modifiers(&mut is_abstract, &mut is_final);
            if self.check(Kind::Inherits) && inherits.is_none() {
                self.advance();
                inherits = Some(self.parse_class_qualified_name()?);
                self.read_supertype_arguments(&mut supertype_arguments);
            } else if self.check(Kind::Implements) && implements.is_empty() {
                self.advance();
                implements.push(self.parse_class_qualified_name()?);
                self.read_supertype_arguments(&mut supertype_arguments);
                while self.check(Kind::Comma) {
                    self.advance();
                    implements.push(self.parse_class_qualified_name()?);
                    self.read_supertype_arguments(&mut supertype_arguments);
                }
            } else if self.check(Kind::UseWidgetPool) {
                use_widget_pool = true;
                self.advance();
            } else if self.check(Kind::Serializable) {
                self.advance(); // not modelled on the AST
            } else {
                break;
            }
        }

        // Expect colon to start body
        self.expect_kind(Kind::Colon, "Expected ':' after CLASS header")?;

        // Parse body until END CLASS
        let base = self.stmt_base();
        let mut closed = false;
        while !self.at_end() {
            if self.check(Kind::End) {
                self.advance(); // consume END
                // Optional CLASS keyword after END
                if self.check(Kind::Class) {
                    self.advance();
                }
                // Consume the trailing period if present; some files omit it (e.g. "END CLASS /* comment */")
                if self.check(Kind::Period) {
                    self.advance();
                }
                closed = true;
                break;
            }
            self.parse_block_statement_recovering();
        }
        let body = self.finish_stmts(base);
        if !closed {
            self.note_unclosed();
        }

        let supertype_arguments = self.store_header_arguments(supertype_arguments);
        Ok(self.stmt(StatementKind::Class {
            name,
            inherits,
            implements,
            is_abstract,
            is_final,
            use_widget_pool,
            type_parameters,
            supertype_arguments,
            body,
        }))
    }

    /// Parse an INTERFACE definition.
    ///
    /// ```text
    /// INTERFACE name [INHERITS name, ...]:
    ///     body (method signatures, property signatures)
    /// END INTERFACE.
    /// ```
    fn parse_interface(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume INTERFACE

        let name = self.parse_class_qualified_name()?;
        let type_parameters = self.parse_header_type_parameters();

        // Parse optional INHERITS (can inherit multiple interfaces)
        let mut inherits = Vec::new();
        let mut supertype_arguments = Vec::new();
        if self.check(Kind::Inherits) {
            self.advance();
            inherits.push(self.parse_class_qualified_name()?);
            self.read_supertype_arguments(&mut supertype_arguments);
            while self.check(Kind::Comma) {
                self.advance();
                inherits.push(self.parse_class_qualified_name()?);
                self.read_supertype_arguments(&mut supertype_arguments);
            }
        }

        self.expect_kind(Kind::Colon, "Expected ':' after INTERFACE header")?;

        // Parse body until END INTERFACE
        let outer_in_interface = std::mem::replace(&mut self.in_interface, true);
        let base = self.stmt_base();
        let mut closed = false;
        while !self.at_end() {
            if self.check(Kind::End) {
                self.advance(); // consume END
                if self.check(Kind::Interface) {
                    self.advance();
                }
                if let Err(err) = self.expect_period("Expected '.' after END INTERFACE") {
                    self.record_error(err);
                }
                closed = true;
                break;
            }
            self.parse_block_statement_recovering();
        }
        let body = self.finish_stmts(base);
        if !closed {
            self.note_unclosed();
        }
        self.in_interface = outer_in_interface;

        let supertype_arguments = self.store_header_arguments(supertype_arguments);
        Ok(self.stmt(StatementKind::Interface {
            name,
            inherits,
            type_parameters,
            supertype_arguments,
            body,
        }))
    }

    /// Parse statements until `END [qualifier].`, recording unclosed blocks and missing periods.
    fn parse_end_delimited_body(&mut self, qualifier: Kind, period_msg: &str) -> StmtList {
        let base = self.stmt_base();
        let mut closed = false;
        while !self.at_end() {
            if self.check(Kind::End) {
                self.advance(); // consume END
                if self.check(qualifier) {
                    self.advance();
                }
                if let Err(err) = self.expect_period(period_msg) {
                    self.record_error(err);
                }
                closed = true;
                break;
            }
            self.parse_block_statement_recovering();
        }
        let body = self.finish_stmts(base);
        if !closed {
            self.note_unclosed();
        }
        body
    }

    /// Parse access and qualifier flags on a `METHOD` declaration.
    fn parse_method_modifiers(&mut self) -> MethodModifiers {
        let access = self
            .parse_access_modifier()
            .unwrap_or(AccessModifier::Public);
        // Parse optional STATIC, ABSTRACT, OVERRIDE, FINAL flags and access modifiers (in any order).
        // ABL allows: METHOD OVERRIDE PROTECTED INTEGER name(...) as well as
        //             METHOD PUBLIC STATIC VOID name(...)
        let mut is_static = false;
        let mut is_abstract = false;
        let mut is_override = false;
        let mut is_final = false;
        loop {
            if self.check(Kind::KwStatic) {
                self.advance();
                is_static = true;
            } else if self.check(Kind::Abstract) {
                self.advance();
                is_abstract = true;
            } else if self.check(Kind::Override) {
                self.advance();
                is_override = true;
            } else if self.check(Kind::Final) {
                self.advance();
                is_final = true;
            } else if matches!(
                self.peek().kind,
                Kind::Public
                    | Kind::Private
                    | Kind::Protected
                    | Kind::PackagePrivate
                    | Kind::PackageProtected
                    | Kind::Preprop
                    | Kind::IncludeArgReference
            ) {
                // Re-parse access modifier that appears after qualifier flags
                // (e.g. "METHOD OVERRIDE PROTECTED")
                // Preprocessor reference standing in for an access modifier —
                // e.g. `METHOD {&method-access-type} JsonObject foo(...):`
                // where `{&method-access-type}` resolves to PUBLIC or PRIVATE.
                // We don't know the value at parse time; `access` stays at its
                // default (Public).
                self.advance();
            } else {
                break;
            }
        }
        MethodModifiers {
            access,
            is_static,
            is_abstract,
            is_override,
            is_final,
        }
    }

    /// Parse a METHOD definition.
    ///
    /// ```text
    /// `METHOD [access] [STATIC] [ABSTRACT] [OVERRIDE] [FINAL] (VOID | return-type) name (params):`
    ///     body
    /// END METHOD.
    /// ```
    fn parse_method(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume METHOD
        let mods = self.parse_method_modifiers();

        // Parse return type: VOID or a data type
        let return_type = if self.check(Kind::Void) {
            self.advance();
            None
        } else {
            Some(self.parse_data_type_at(TypePlace::BeforeName)?)
        };
        let extent = if return_type.is_some() {
            self.parse_extent_clause()
        } else {
            None
        };
        // Parse method name
        let name = self.parse_declared_name(false)?;
        // Parse parameter list
        let parameters = self.parse_parenthesized_params()?;

        // FORWARD declaration: METHOD … FORWARD. — declares the method with
        // no body (class-header forward declaration). FORWARD is an identifier
        // token, not a reserved keyword.
        let is_forward =
            self.check(Kind::Identifier) && self.peek_text_eq_ignore_ascii_case("forward");
        // Abstract methods have no body — just a period
        let body = if mods.is_abstract {
            self.expect_period("Expected '.' after abstract method signature")?;
            StmtList::EMPTY
        } else if is_forward {
            self.advance();
            self.expect_period("Expected '.' after METHOD FORWARD")?;
            StmtList::EMPTY
        } else if self.in_interface && self.check(Kind::Period) {
            // In an interface a signature ends at its period and has no body.
            self.advance();
            StmtList::EMPTY
        } else {
            // Non-abstract: expect ':' or '.' to open the body (legacy ABL uses '.')
            if self.check(Kind::Colon) || self.check(Kind::Period) {
                self.advance();
            } else {
                return Err(ParseError {
                    message: "Expected ':' after METHOD header".to_string(),
                    span: self.current_span(),
                });
            }
            self.parse_end_delimited_body(Kind::Method, "Expected '.' after END METHOD")
        };

        Ok(self.stmt(StatementKind::Method {
            access: mods.access,
            is_static: mods.is_static,
            is_abstract: mods.is_abstract,
            is_override: mods.is_override,
            is_final: mods.is_final,
            return_type,
            extent,
            name,
            parameters,
            body,
        }))
    }

    /// Parse a DEFINE PROPERTY statement.
    ///
    /// Called after `DEFINE [access] [STATIC] PROPERTY` has been partially consumed.
    /// The access modifier and static flag are passed in.
    ///
    /// ```text
    /// `DEFINE [access] [STATIC] PROPERTY name AS type [NO-UNDO]`
    ///     GET.                    -- auto-getter
    ///     GET: body END GET.      -- computed getter
    ///     SET.                    -- auto-setter
    ///     SET: body END SET.      -- computed setter
    /// ```
    fn parse_define_property(
        &mut self,
        access: AccessModifier,
        modifiers: DefineModifiers,
    ) -> ParseResult<StmtId> {
        self.advance(); // consume PROPERTY
        let DefineModifiers {
            is_static,
            is_abstract,
            ..
        } = modifiers;

        let name = self.parse_identifier()?;
        self.expect_kind(Kind::KwAs, "Expected AS after property name")?;
        let data_type = self.parse_data_type()?;
        let (extent, no_undo) = self.parse_property_options();
        let getter = self.parse_property_getter()?;
        let setter = self.parse_property_setter()?;

        Ok(self.stmt(StatementKind::Property(Box::new(PropertyDef {
            access,
            is_static,
            is_abstract,
            name,
            data_type,
            extent,
            no_undo,
            get_body: getter.body,
            set_body: setter.body,
            get_parameters: getter.parameters,
            set_parameters: setter.parameters,
            get_span: getter.span,
            set_span: setter.span,
        }))))
    }

    /// Consume the `EXTENT`, `NO-UNDO`, `INITIAL` and `SERIALIZE-NAME` options of
    /// `DEFINE PROPERTY`, which the compiler accepts in any order.
    fn parse_property_options(&mut self) -> (Option<ParameterExtent>, bool) {
        let mut extent = None;
        let mut no_undo = false;
        loop {
            if self.check(Kind::Extent) {
                extent = self.parse_extent_clause();
            } else if self.check(Kind::SerializeName) {
                self.advance();
                if self.check(Kind::StringLiteral) {
                    self.advance();
                }
            } else if self.check(Kind::NoUndo) {
                self.advance();
                no_undo = true;
            } else if self.check(Kind::Initial) {
                self.advance();
                // INITIAL can be followed by a value, a list of values or nothing
                if self.check(Kind::LeftBracket) {
                    self.skip_bracketed_initial();
                } else if !matches!(
                    self.peek().kind,
                    Kind::NoUndo
                        | Kind::Extent
                        | Kind::SerializeName
                        | Kind::Get
                        | Kind::Set
                        | Kind::Period
                        | Kind::Public
                        | Kind::Private
                        | Kind::Protected
                        | Kind::PackagePrivate
                        | Kind::PackageProtected
                ) {
                    self.parse_expression_dropped();
                }
            } else {
                break;
            }
        }
        (extent, no_undo)
    }

    /// Skip an access modifier directly preceding `accessor` (`GET` or `SET`).
    fn skip_accessor_modifier(&mut self, accessor: Kind) {
        // Parse GET accessor (with optional leading access modifier, e.g. "protected get.")
        if matches!(
            self.peek().kind,
            Kind::Public
                | Kind::Private
                | Kind::Protected
                | Kind::PackagePrivate
                | Kind::PackageProtected
        ) && self.check_at(1, accessor)
        {
            self.advance();
        }
    }

    /// Optional `[access] GET [(params)] (. | : body END [GET].)` clause on `DEFINE PROPERTY`.
    fn parse_property_getter(&mut self) -> ParseResult<PropertyAccessor> {
        self.skip_accessor_modifier(Kind::Get);
        let get_start = self.current_span().start;
        if !self.check(Kind::Get) {
            return Ok(PropertyAccessor::ABSENT);
        }
        self.advance(); // consume GET
        let parameters = if self.check(Kind::LeftParen) {
            self.parse_parenthesized_params()?
        } else {
            StmtList::EMPTY
        };
        let body = if self.check(Kind::Period) {
            self.advance();
            StmtList::EMPTY
        } else if self.check(Kind::Colon) {
            self.advance();
            self.parse_end_delimited_body(Kind::Get, "Expected '.' after END GET")
        } else {
            return Err(ParseError {
                message: "Expected '.' or ':' after GET".to_string(),
                span: self.current_span(),
            });
        };
        let span = Span {
            start: get_start,
            end: self.prev_end(),
        };
        Ok(PropertyAccessor {
            body: Some(body),
            parameters,
            span: Some(span),
        })
    }

    /// Optional `[access] SET [(params)] (. | : body END [SET].)` clause on `DEFINE PROPERTY`.
    fn parse_property_setter(&mut self) -> ParseResult<PropertyAccessor> {
        // Parse SET accessor (with optional leading access modifier, e.g. "private set.")
        self.skip_accessor_modifier(Kind::Set);
        let set_start = self.current_span().start;
        if !self.check(Kind::Set) {
            return Ok(PropertyAccessor::ABSENT);
        }
        self.advance(); // consume SET
        // Optional parameter list: SET (INPUT p AS TYPE)
        let parameters = if self.check(Kind::LeftParen) {
            self.parse_parenthesized_params()?
        } else {
            StmtList::EMPTY
        };
        let body = if self.check(Kind::Period) {
            self.advance();
            StmtList::EMPTY
        } else if self.check(Kind::Colon) {
            self.advance();
            self.parse_end_delimited_body(Kind::Set, "Expected '.' after END SET")
        } else {
            return Err(ParseError {
                message: "Expected '.' or ':' after SET".to_string(),
                span: self.current_span(),
            });
        };
        let span = Span {
            start: set_start,
            end: self.prev_end(),
        };
        Ok(PropertyAccessor {
            body: Some(body),
            parameters,
            span: Some(span),
        })
    }

    /// Parse a CONSTRUCTOR definition.
    ///
    /// ```text
    /// `CONSTRUCTOR [access] class-name (params):`
    ///     body
    /// END CONSTRUCTOR.
    /// ```
    fn parse_constructor(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume CONSTRUCTOR

        let access = self
            .parse_access_modifier()
            .unwrap_or(AccessModifier::Public);

        // CONSTRUCTOR STATIC classname():
        let is_static = self.check(Kind::KwStatic);
        if is_static {
            self.advance();
        }

        // Skip the class name (constructor name must match class — semantic concern)
        if self.is_class_word(self.peek()) {
            self.advance();
        }

        let parameters = self.parse_parenthesized_params()?;

        // Some include-file-heavy constructors use a period instead of colon to open the body
        // (the include expands to include the actual ':' at preprocessing time).
        if self.check(Kind::Period) {
            self.advance();
        } else {
            self.expect_kind(Kind::Colon, "Expected ':' after CONSTRUCTOR header")?;
        }

        let base = self.stmt_base();
        let mut closed = false;
        while !self.at_end() {
            if self.check(Kind::End) {
                self.advance(); // consume END
                // Accept END CONSTRUCTOR, END METHOD, or just END.
                if self.check(Kind::Constructor) || self.check(Kind::Method) {
                    self.advance();
                }
                if let Err(err) = self.expect_period("Expected '.' after END CONSTRUCTOR") {
                    self.record_error(err);
                }
                closed = true;
                break;
            }
            self.parse_block_statement_recovering();
        }
        let body = self.finish_stmts(base);
        if !closed {
            self.note_unclosed();
        }

        Ok(self.stmt(StatementKind::Constructor {
            access,
            is_static,
            parameters,
            body,
        }))
    }

    /// Parse a DESTRUCTOR definition.
    ///
    /// ```text
    /// `DESTRUCTOR [PUBLIC] class-name ():`
    ///     body
    /// END DESTRUCTOR.
    /// ```
    fn parse_destructor(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume DESTRUCTOR

        // Optional PUBLIC
        if self.check(Kind::Public) {
            self.advance();
        }

        // Skip class name
        if self.is_class_word(self.peek()) {
            self.advance();
        }

        // Expect empty param list
        self.expect_kind(Kind::LeftParen, "Expected '(' after DESTRUCTOR name")?;
        self.expect_kind(
            Kind::RightParen,
            "Expected ')' — destructors take no parameters",
        )?;

        self.expect_kind(Kind::Colon, "Expected ':' after DESTRUCTOR header")?;

        let base = self.stmt_base();
        let mut closed = false;
        while !self.at_end() {
            if self.check(Kind::End) {
                self.advance(); // consume END
                // Accept END DESTRUCTOR, END METHOD, or just END.
                if self.check(Kind::Destructor) || self.check(Kind::Method) {
                    self.advance();
                }
                if let Err(err) = self.expect_period("Expected '.' after END DESTRUCTOR") {
                    self.record_error(err);
                }
                closed = true;
                break;
            }
            self.parse_block_statement_recovering();
        }
        let body = self.finish_stmts(base);
        if !closed {
            self.note_unclosed();
        }

        Ok(self.stmt(StatementKind::Destructor { body }))
    }

    /// Parse a USING statement.
    ///
    /// ```text
    /// USING dotted-name[.*].
    /// ```
    fn parse_using(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume USING

        // Build the type name from dotted identifiers. The whole name or its
        // first part can be quoted: `USING "ap.*".`, `USING "ap".*.`.
        let quoted = self.parse_quoted_class_name();
        // A reserved word starts the name only with its period against it, so a
        // `USING` with no name before the next statement stays an error.
        let joined = self.is_class_word(self.peek())
            && self.peek_at(1).kind == Kind::Period
            && self.peek_at(1).start == self.peek().end;
        if quoted.is_none() && !joined && !Self::can_be_identifier(self.peek().kind) {
            return Err(ParseError {
                message: "Expected type name after USING".to_string(),
                span: self.current_span(),
            });
        }

        let first_span = match quoted {
            Some(name) => name.span,
            None => tok_span(&self.advance()),
        };
        let mut type_name = self.slice(first_span.start, first_span.end).to_string();
        // Tracks the end of the name itself, so the recorded span stops before
        // any `FROM PROPATH` clause and the statement terminator.
        let mut name_end = first_span.end;

        // Consume .segment parts, including .* wildcard
        while self.check(Kind::Period) {
            // Peek past period: identifier or * continues the name, anything else is terminator.
            // Exclude preprocessor tokens — they are never part of a dotted type name.
            let next_kind = self.peek_at(1).kind;
            // A period is a name separator only if the next token touches it: a period
            // followed by white space ends the statement.
            let is_name_segment = self.peek_at(1).start == self.token_at(self.current).end
                && (Self::can_be_identifier(next_kind) || self.is_class_word(self.peek_at(1)))
                // `{...}` is a reference; the word `preprop` is a name.
                && self.source.as_bytes().get(self.peek_at(1).start as usize) != Some(&b'{');
            if is_name_segment {
                self.advance(); // consume .
                let seg = self.advance();
                type_name.push('.');
                type_name.push_str(seg.slice(self.source));
                name_end = seg.end;
            } else if next_kind == Kind::Star {
                self.advance(); // consume .
                let star = self.advance(); // consume *
                type_name.push_str(".*");
                name_end = star.end;
                break; // wildcard is always last
            } else {
                break; // period is statement terminator
            }
        }

        // Preserve the optional source clause: `FROM ASSEMBLY` is semantically
        // different from a workspace lookup through `PROPATH`.
        let source = if self.check(Kind::From) {
            self.parse_using_source()?
        } else {
            UsingSource::Unspecified
        };

        self.expect_period("Expected '.' after USING statement")?;

        let id = self.node_id();
        Ok(self.stmt(StatementKind::Using {
            id,
            type_name,
            name_span: Span {
                start: first_span.start,
                end: name_end,
            },
            source,
        }))
    }

    /// Optional `FROM PROPATH | ASSEMBLY` clause on a `USING` statement.
    fn parse_using_source(&mut self) -> ParseResult<UsingSource> {
        self.advance(); // consume FROM
        let source_token = self.advance();
        let spelling = source_token.slice(self.source);
        if source_token.kind == Kind::Propath {
            Ok(UsingSource::Propath)
        } else if spelling.eq_ignore_ascii_case("assembly") {
            Ok(UsingSource::Assembly)
        } else {
            Err(ParseError {
                message: "Expected PROPATH or ASSEMBLY after FROM".to_string(),
                span: tok_span(&source_token),
            })
        }
    }

    // =========================================================================
    // Database manipulation statements
    // =========================================================================

    // CREATE buffer-name [NO-ERROR].
    // CREATE type handle [IN WIDGET-POOL pool] [ASSIGN attr = expr ...]
    //     [TRIGGERS: ON event block ... END TRIGGERS] [NO-ERROR].
    // CREATE "com.class" | VALUE(expr) handle [CONNECT [TO file]] [NO-ERROR].
    // CREATE WIDGET-POOL [pool] [PERSISTENT] [NO-ERROR].
    fn parse_create_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume CREATE
        let resume = (self.current, self.errors.len(), self.stmt_start_token);
        // The same tokens fail the same way again. Only a CREATE that met the
        // nesting limit can parse when tried again less deep, and the file
        // reports that limit (`limit_error`).
        if let Some(error) = self.failed_creates.get(&resume.0).cloned() {
            return Ok(self.recover_create_as_skipped(resume, error));
        }

        if self.check(Kind::WidgetPool) {
            return Ok(self
                .parse_create_widget_pool()
                .unwrap_or_else(|error| self.recover_create_as_skipped(resume, error)));
        }
        if let Some(kind) = self.match_create_target_kind() {
            self.advance(); // consume the type keyword
            return Ok(self
                .parse_create_handle(kind, None)
                .unwrap_or_else(|error| self.recover_create_as_skipped(resume, error)));
        }
        if self.check(Kind::Value) && self.check_at(1, Kind::LeftParen) {
            return Ok(self
                .parse_create_computed_type()
                .unwrap_or_else(|error| self.recover_create_as_skipped(resume, error)));
        }
        if self.check(Kind::StringLiteral) {
            return Ok(self
                .parse_create_automation()
                .unwrap_or_else(|error| self.recover_create_as_skipped(resume, error)));
        }
        if !Self::can_be_identifier(self.peek().kind) {
            // Forms with no handle or record name to model. Skip to end.
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt(hi));
        }
        let database_form = self.check(Kind::Database)
            && (Self::can_be_identifier(self.peek_at(1).kind)
                || matches!(self.peek_at(1).kind, Kind::StringLiteral | Kind::Value));
        if self.check(Kind::Alias) {
            // CREATE ALIAS name FOR DATABASE VALUE(expr). — the names are literal.
            let (_, hi) = self.skip_to_statement_end_triggers_aware();
            return Ok(self.skipped_stmt_value_operands(hi));
        }
        if database_form {
            // CREATE DATABASE new-name FROM old-name ... — database creation.
            let (_, hi) = self.skip_to_statement_end_triggers_aware();
            return Ok(self.skipped_stmt(hi));
        }

        let name = self.parse_record_name()?;
        // A second identifier means the first was a type keyword we do not model.
        if Self::can_be_identifier(self.peek().kind)
            && !self.check(Kind::NoError)
            && !self.check(Kind::Period)
        {
            self.seek(resume.0);
            let (_, hi) = self.skip_to_statement_end_triggers_aware();
            return Ok(self.skipped_stmt(hi));
        }
        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after CREATE statement")?;
        Ok(self.stmt(StatementKind::Create {
            target: CreateTarget::Name(name),
            no_error,
        }))
    }

    /// Skip the rest of a CREATE whose tail did not parse, so the statement
    /// after it is not swallowed, and record why it did not parse. The names in
    /// it are still harvested.
    ///
    /// A failed `TRIGGERS:` block has parsed statements of its own, which moved
    /// the harvest anchor, so the CREATE's own anchor is put back first. It
    /// may also have read `USING` statements, which the skip drops with the
    /// rest of the block.
    fn recover_create_as_skipped(
        &mut self,
        (resume, error_count, anchor): (usize, usize, usize),
        mut error: ParseError,
    ) -> StmtId {
        // A tail that runs to the end of the text fails there, far from its
        // cause: the error is placed at the `CREATE` keyword.
        let eof = self.tokens.last().map_or(0, |token| token.start);
        if error.span.start >= eof {
            let create = self.token_at(resume.saturating_sub(1));
            error.span = tok_span(create);
        }
        self.errors.truncate(error_count);
        self.failed_creates.insert(resume, error.clone());
        self.record_error(error);
        self.stmt_start_token = anchor;
        self.seek(resume);
        let (_, hi) = self.skip_to_statement_end_triggers_aware();
        self.skipped_stmt(hi)
    }

    // CREATE WIDGET-POOL [pool-name] [PERSISTENT] [NO-ERROR].
    fn parse_create_widget_pool(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume WIDGET-POOL
        let name = if self.check(Kind::Period)
            || self.check(Kind::Persistent)
            || self.check(Kind::NoError)
            || self.at_end()
        {
            None
        } else {
            Some(self.parse_expression()?)
        };
        let mut persistent = false;
        let mut no_error = false;
        loop {
            if self.check(Kind::Persistent) {
                self.advance();
                persistent = true;
            } else if self.check(Kind::NoError) {
                self.advance();
                no_error = true;
            } else {
                break;
            }
        }
        self.expect_period("Expected '.' after CREATE WIDGET-POOL statement")?;
        Ok(self.stmt(StatementKind::CreateWidgetPool {
            name,
            persistent,
            no_error,
        }))
    }

    // CREATE VALUE(type-expr) handle ...
    fn parse_create_computed_type(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume VALUE
        self.advance(); // consume '('
        let class = self.parse_expression()?;
        self.expect_kind(Kind::RightParen, "Expected ')' after CREATE VALUE(")?;
        self.parse_create_handle(CreateTargetKind::Dynamic, Some(class))
    }

    // CREATE "com.class" handle [CONNECT [TO file]] [NO-ERROR].
    fn parse_create_automation(&mut self) -> ParseResult<StmtId> {
        // A primary, not an expression: implicit string concatenation would
        // otherwise read the handle name as part of the class.
        let class = self.parse_primary()?;
        self.parse_create_handle(CreateTargetKind::Automation, Some(class))
    }

    // The part of CREATE type handle ... after the type keyword.
    fn parse_create_handle(
        &mut self,
        kind: CreateTargetKind,
        class: Option<ExprId>,
    ) -> ParseResult<StmtId> {
        let handle = self.parse_postfix()?;
        let mut widget_pool = None;
        let mut assignments = Vec::new();
        let mut triggers = Vec::new();
        let mut connect = None;
        let mut no_error = false;

        // CREATE BUFFER handle FOR TABLE table-name | table-handle-expr
        let for_table = if self.check(Kind::KwFor) {
            self.advance(); // consume FOR
            self.expect_kind(Kind::Table, "Expected TABLE after FOR")?;
            Some(self.parse_expression()?)
        } else {
            None
        };

        loop {
            if self.check(Kind::KwIn) {
                widget_pool = self.parse_optional_widget_pool()?;
            } else if self.check(Kind::Assign) {
                self.advance(); // consume ASSIGN
                self.parse_create_assignments(&mut assignments)?;
            } else if self.check(Kind::BufferName) {
                let token = self.advance();
                let attribute = Identifier {
                    span: tok_span(&token),
                    name: self.names.intern(token.slice(self.source)),
                };
                let value = self.parse_expression()?;
                assignments.push(CreateAssignment { attribute, value });
            } else if self.check(Kind::Triggers) {
                triggers = self.parse_widget_triggers()?;
            } else if self.check(Kind::Connect) {
                self.advance(); // consume CONNECT
                let file = if self.check(Kind::To) {
                    self.advance(); // consume TO
                    Some(self.parse_expression()?)
                } else {
                    None
                };
                connect = Some(CreateConnect { file });
            } else if self.check(Kind::NoError) {
                self.advance();
                no_error = true;
            } else {
                break;
            }
        }

        self.expect_period("Expected '.' after CREATE statement")?;
        Ok(self.stmt(StatementKind::Create {
            target: CreateTarget::Handle(Box::new(CreateHandle {
                kind,
                handle,
                widget_pool,
                class,
                assignments,
                triggers,
                connect,
                for_table,
            })),
            no_error,
        }))
    }

    // attribute = expression ... — runs to the next clause keyword or the period.
    fn parse_create_assignments(&mut self, out: &mut Vec<CreateAssignment>) -> ParseResult<()> {
        while !(self.check(Kind::Period)
            || self.check(Kind::Triggers)
            || self.check(Kind::NoError)
            || self.check(Kind::KwIn)
            || self.at_end())
        {
            let token = self.advance();
            let attribute = Identifier {
                span: tok_span(&token),
                name: self.names.intern(token.slice(self.source)),
            };
            self.expect_kind(Kind::Equals, "Expected '=' after CREATE ASSIGN attribute")?;
            let value = self.parse_expression()?;
            out.push(CreateAssignment { attribute, value });
        }
        Ok(())
    }

    // TRIGGERS: { ON event-list trigger-block } ... END TRIGGERS
    fn parse_widget_triggers(&mut self) -> ParseResult<Vec<WidgetTrigger>> {
        self.advance(); // consume TRIGGERS
        if self.check(Kind::Colon) {
            self.advance();
        }
        let mut triggers = Vec::new();
        while self.check(Kind::On) {
            self.advance(); // consume ON
            let events = self.parse_trigger_event_list()?;
            let action = self.parse_trigger_action()?;
            triggers.push(WidgetTrigger {
                id: self.node_id(),
                events,
                action,
            });
        }
        self.expect_kind(Kind::End, "Expected END TRIGGERS")?;
        self.expect_kind(Kind::Triggers, "Expected TRIGGERS after END")?;
        Ok(triggers)
    }

    /// The keywords that name a widget type in `CREATE` and `DEFINE`.
    fn is_widget_type_kind(kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Browse
                | Kind::Button
                | Kind::ComboBox
                | Kind::ControlFrame
                | Kind::DialogBox
                | Kind::Editor
                | Kind::FillIn
                | Kind::Frame
                | Kind::Image
                | Kind::Menu
                | Kind::MenuItem
                | Kind::RadioSet
                | Kind::Rectangle
                | Kind::SelectionList
                | Kind::Slider
                | Kind::SubMenu
                | Kind::Text
                | Kind::ToggleBox
                | Kind::Window
        )
    }

    fn match_create_target_kind(&self) -> Option<CreateTargetKind> {
        let kind = match self.peek().kind {
            Kind::Dataset => CreateTargetKind::Dataset,
            Kind::DataSource => CreateTargetKind::DataSource,
            Kind::TempTable => CreateTargetKind::TempTable,
            Kind::Buffer => CreateTargetKind::Buffer,
            Kind::Query => CreateTargetKind::Query,
            Kind::Call => CreateTargetKind::Call,
            Kind::XDocument => CreateTargetKind::XDocument,
            Kind::XNoderef => CreateTargetKind::XNodeRef,
            Kind::SaxReader => CreateTargetKind::SaxReader,
            Kind::SaxWriter => CreateTargetKind::SaxWriter,
            Kind::SaxAttributes => CreateTargetKind::SaxAttributes,
            Kind::Socket => CreateTargetKind::Socket,
            Kind::ServerSocket => CreateTargetKind::ServerSocket,
            Kind::Server => CreateTargetKind::Server,
            Kind::SoapHeader => CreateTargetKind::SoapHeader,
            Kind::SoapHeaderEntryref => CreateTargetKind::SoapHeaderEntryRef,
            Kind::ClientPrincipal => CreateTargetKind::ClientPrincipal,
            kind if Self::is_widget_type_kind(kind) => CreateTargetKind::Widget,
            _ => return None,
        };
        // `CREATE call.` can also be a record create on a table named `call`,
        // and the same holds for every other unreserved type keyword.
        let next = self.peek_at(1).kind;
        (Self::can_be_identifier(next) && next != Kind::NoError && next != Kind::Assign)
            .then_some(kind)
    }

    fn parse_optional_widget_pool(&mut self) -> ParseResult<Option<ExprId>> {
        if self.check(Kind::KwIn) {
            self.advance(); // consume IN
            self.expect_kind(Kind::WidgetPool, "Expected WIDGET-POOL after IN")?;
            Ok(Some(self.parse_expression()?))
        } else {
            Ok(None)
        }
    }

    // DELETE buffer-name [NO-ERROR].
    // DELETE OBJECT | PROCEDURE | WIDGET | SERVER handle [NO-ERROR].
    // DELETE WIDGET-POOL [pool-name] [NO-ERROR].
    fn parse_delete_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume DELETE
        if self.check(Kind::WidgetPool) {
            self.advance(); // consume WIDGET-POOL
            let name = if self.check(Kind::Period) || self.check(Kind::NoError) || self.at_end() {
                None
            } else {
                Some(self.parse_expression()?)
            };
            let no_error = self.parse_no_error();
            self.expect_period("Expected '.' after DELETE WIDGET-POOL statement")?;
            return Ok(self.stmt(StatementKind::DeleteWidgetPool { name, no_error }));
        }
        if self.check(Kind::From) {
            // DELETE FROM table [WHERE cond]. — embedded SQL, skipped like the other SQL
            // statements; the table stays a candidate for the name harvest.
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_table_stmt(hi));
        }
        if self.check(Kind::Alias) {
            // DELETE ALIAS name. — delete a database alias; the name is literal.
            let (_, hi) = self.skip_to_statement_end();
            return Ok(self.skipped_stmt_value_operands(hi));
        }
        if let Some(kind) = self.match_delete_object_kind() {
            self.advance(); // consume the type keyword
            // The operand is an expression: `DELETE OBJECT ttbl:HANDLE.` and
            // `DELETE OBJECT hArray[i].` are both ordinary ABL and neither is
            // an identifier.
            let target = self.parse_expression()?;
            let mut extra_targets: SmallVec<[ExprId; 8]> = SmallVec::new();
            if kind == DeleteObjectKind::Widget {
                while !(self.check(Kind::Period) || self.check(Kind::NoError) || self.at_end()) {
                    extra_targets.push(self.parse_expression()?);
                }
            }
            let no_error = self.parse_no_error();
            self.expect_period("Expected '.' after DELETE statement")?;
            let extra_targets = self.push_expr_list(&extra_targets);
            return Ok(self.stmt(StatementKind::DeleteObject {
                kind,
                target,
                extra_targets,
                no_error,
            }));
        }
        let buffer = self.parse_record_name()?;
        // Skip optional VALIDATE(...) clause: DELETE table VALIDATE(true, "msg").
        if self.check(Kind::Validate) {
            self.advance(); // consume VALIDATE
            if self.check(Kind::LeftParen) {
                self.advance();
                while !self.check(Kind::RightParen) && !self.check(Kind::Period) && !self.at_end() {
                    self.advance();
                }
                if self.check(Kind::RightParen) {
                    self.advance();
                }
            }
        }
        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after DELETE statement")?;
        Ok(self.stmt(StatementKind::Delete { buffer, no_error }))
    }

    /// The handle-delete keyword at the cursor. `PROCEDURE`, `WIDGET` and
    /// `SERVER` also name tables, so they need an operand after them.
    fn match_delete_object_kind(&self) -> Option<DeleteObjectKind> {
        let token = self.peek();
        let kind = if token.kind == Kind::Procedure {
            DeleteObjectKind::Procedure
        } else if token.kind == Kind::Server {
            DeleteObjectKind::Server
        } else if token.kind == Kind::Object {
            // The operand may be parenthesized or a preprocessor reference.
            let next = self.peek_at(1).kind;
            return (!matches!(next, Kind::Period | Kind::NoError | Kind::Eof))
                .then_some(DeleteObjectKind::Object);
        } else if token.kind == Kind::Widget {
            DeleteObjectKind::Widget
        } else {
            return None;
        };
        let next = self.peek_at(1).kind;
        (Self::can_be_identifier(next) && next != Kind::NoError).then_some(kind)
    }

    // RELEASE buffer-name [NO-ERROR].
    fn parse_release_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume RELEASE

        // RELEASE OBJECT com-handle [NO-ERROR]. — release a COM object
        // RELEASE EXTERNAL PROCEDURE "name". — release a loaded external procedure
        if self.check(Kind::Object) {
            let resume = (self.current, self.errors.len());
            self.advance(); // consume OBJECT
            return Ok(self
                .parse_release_object()
                .unwrap_or_else(|_| self.recover_release_as_skipped(resume)));
        }
        if self.check(Kind::External) {
            self.advance(); // consume EXTERNAL
            let (_, hi) = self.skip_to_period();
            return Ok(self.skipped_stmt(hi));
        }

        let buffer = self.parse_record_name()?;
        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after RELEASE statement")?;
        Ok(self.stmt(StatementKind::Release { buffer, no_error }))
    }

    fn parse_release_object(&mut self) -> ParseResult<StmtId> {
        let target = self.parse_expression()?;
        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after RELEASE OBJECT statement")?;
        Ok(self.stmt(StatementKind::ReleaseObject { target, no_error }))
    }

    fn recover_release_as_skipped(&mut self, (resume, error_count): (usize, usize)) -> StmtId {
        self.errors.truncate(error_count);
        self.seek(resume);
        let (_, hi) = self.skip_to_statement_end();
        self.skipped_stmt(hi)
    }

    // VALIDATE buffer-name [NO-ERROR].
    fn parse_validate_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume VALIDATE
        let buffer = self.parse_record_name()?;
        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after VALIDATE statement")?;
        Ok(self.stmt(StatementKind::Validate { buffer, no_error }))
    }

    // BUFFER-COPY source [EXCEPT field...] TO target [ASSIGN field = expr ...] [NO-ERROR].
    fn parse_buffer_copy(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume BUFFER-COPY
        let source = self.parse_record_name()?;

        // Optional USING or EXCEPT clause (field list to include/exclude)
        // Appears BEFORE the TO keyword: BUFFER-COPY src [USING|EXCEPT] f1 f2 TO target
        if self.check(Kind::Using) || self.check(Kind::Except) {
            self.skip_buffer_field_list()?;
        }

        self.expect_kind(Kind::To, "Expected TO after source buffer in BUFFER-COPY")?;
        let target = self.parse_record_name()?;

        // Optional ASSIGN clause
        let (assignments, tail) = if self.check(Kind::Assign) {
            self.advance(); // consume ASSIGN
            self.parse_assign_pairs()?
        } else {
            (AssignList::EMPTY, None)
        };

        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after BUFFER-COPY statement")?;

        Ok(self.stmt_with_tail(
            StatementKind::BufferCopy {
                source,
                target,
                assignments,
                no_error,
            },
            tail,
        ))
    }

    // BUFFER-COMPARE source [USING|EXCEPT field...] TO target [BINARY] [SAVE ...] [NO-ERROR].
    fn parse_buffer_compare(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume BUFFER-COMPARE
        let source = self.parse_record_name()?;

        // Optional USING or EXCEPT field-list clause (field1 field2[n] ...) before TO.
        if self.check(Kind::Using) || self.check(Kind::Except) {
            self.skip_buffer_field_list()?;
        }

        self.expect_kind(
            Kind::To,
            "Expected TO after source buffer in BUFFER-COMPARE",
        )?;
        let target = self.parse_record_name()?;

        // Optional BINARY option (compare byte-by-byte rather than field-by-field)
        if self.is_identifier_text_at(0, "BINARY") {
            self.advance();
        }

        // Optional SAVE [RESULT IN] clause
        // ABL supports both: SAVE lvar  and  SAVE RESULT IN lvar
        let result_var = if self.check(Kind::Save) {
            self.advance(); // consume SAVE
            // Optional RESULT IN prefix
            if self.is_identifier_text_at(0, "RESULT") && self.check_at(1, Kind::KwIn) {
                self.advance(); // consume RESULT
                self.advance(); // consume IN
            }
            Some(self.parse_identifier()?)
        } else {
            None
        };

        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after BUFFER-COMPARE statement")?;

        Ok(self.stmt(StatementKind::BufferCompare {
            source,
            target,
            result_var,
            no_error,
        }))
    }

    /// Skip the field list of `BUFFER-COMPARE` or `BUFFER-COPY` `... USING|EXCEPT field ...`.
    ///
    /// Each entry is a field name, optionally qualified (`buf.field`) and
    /// optionally subscripted (`field[expr]`). The compiler accepts array
    /// subscripts here and ignores them, with warning 5377 for `BUFFER-COMPARE`
    /// and 5376 for `BUFFER-COPY`; the tokens stay recorded in
    /// `SkippedTail::dropped`.
    fn skip_buffer_field_list(&mut self) -> ParseResult<()> {
        assert!(self.check(Kind::Using) || self.check(Kind::Except));
        let lo = self.current;
        self.advance(); // consume USING/EXCEPT
        while Self::can_be_identifier(self.peek().kind) {
            self.advance(); // consume field name (or buffer qualifier)
            if self.check(Kind::Period) && self.is_field_access_ahead() {
                self.advance(); // consume '.'
                if Self::can_be_identifier(self.peek().kind) {
                    self.advance(); // consume field name
                }
            }
            if self.check(Kind::LeftBracket) {
                self.advance(); // consume '['
                self.parse_expression()?;
                self.expect_kind(
                    Kind::RightBracket,
                    "Expected ']' after field subscript in USING or EXCEPT list",
                )?;
            }
        }
        assert!(self.current > lo);
        self.note_dropped(lo);
        Ok(())
    }

    // ── Event system parsing ────────────────────────────────────────

    /// Parse event name: string literal, VALUE(expr), or bare identifier.
    ///
    /// Uses a hand-rolled approach matching `parse_run_statement` to avoid
    /// `parse_primary()` or `parse_expression()` consuming parenthesized
    /// arguments as a function call.
    fn parse_event_name(&mut self) -> ParseResult<ExprId> {
        if self.check(Kind::Value) {
            // VALUE(expr)
            self.advance();
            self.expect_kind(Kind::LeftParen, "Expected '(' after VALUE")?;
            let expr = self.parse_expression()?;
            self.expect_kind(Kind::RightParen, "Expected ')' after VALUE expression")?;
            Ok(expr)
        } else if self.check(Kind::StringLiteral) {
            // String literal event name — safe to use parse_primary (no function-call promotion)
            self.parse_primary()
        } else if Self::can_be_identifier(self.peek().kind) || self.check(Kind::Identifier) {
            // Bare identifier — do NOT use parse_primary() which promotes identifier( to function call.
            // Instead, parse just the identifier and return it as an Expression::Identifier.
            let ident = self.parse_identifier()?;
            let sp = ident.span;
            Ok(self.spanned_expr(sp.start, sp.end, ExpressionKind::Identifier(ident)))
        } else {
            Err(ParseError {
                message: "Expected event name (string literal, identifier, or VALUE expression)"
                    .to_string(),
                span: self.current_span(),
            })
        }
    }

    /// Parse RUN-style parenthesized arguments: `(INPUT x, OUTPUT y, ...)`.
    fn parse_run_arguments(&mut self) -> ParseResult<RunArgList> {
        if !self.check(Kind::LeftParen) {
            return Ok(RunArgList::EMPTY);
        }
        self.advance(); // consume (

        let mut args = ArgScratch::new();
        if !self.check(Kind::RightParen) {
            loop {
                let direction = match self.peek().kind {
                    Kind::Input => {
                        self.advance();
                        self.skip_screen_frame();
                        ParameterDirection::Input
                    }
                    Kind::Output => {
                        self.advance();
                        ParameterDirection::Output
                    }
                    Kind::InputOutput => {
                        self.advance();
                        ParameterDirection::InputOutput
                    }
                    _ => ParameterDirection::Input,
                };
                // Skip optional TABLE keyword (for temp-table pass-through args)
                if self.check(Kind::Table) {
                    self.advance();
                }

                let expression = self.parse_expression()?;
                // Consume optional IN FRAME/BROWSE qualifier (e.g. field:handle IN FRAME f)
                if self.at_in_widget_phrase() {
                    self.advance(); // consume IN
                    self.advance(); // consume the widget type
                    self.consume_widget_name();
                }
                args.push(RunArgument {
                    direction,
                    expression,
                });

                if self.check(Kind::Comma) {
                    self.advance(); // consume comma
                } else if matches!(
                    self.peek().kind,
                    Kind::Input | Kind::Output | Kind::InputOutput | Kind::IncludeReference
                ) {
                    // Implicit comma: include reference or bare direction keyword follows
                } else {
                    break;
                }
            }
        }

        self.expect_kind(Kind::RightParen, "Expected ')' after arguments")?;
        Ok(self.stmts.push_run_args(&args))
    }

    /// PUBLISH event-name [FROM publisher-handle] [(args...)].
    fn parse_publish_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume PUBLISH

        let event_name = self.parse_event_name()?;

        let from_handle = if self.check(Kind::From) {
            self.advance();
            // The `(` after the handle opens the parameter list, not a call.
            Some(self.parse_run_in_handle()?)
        } else {
            None
        };

        let arguments = self.parse_run_arguments()?;

        self.expect_period("Expected '.' after PUBLISH statement")?;

        Ok(self.stmt(StatementKind::Publish {
            event_name,
            from_handle,
            arguments,
        }))
    }

    /// `SUBSCRIBE [PROCEDURE subscriber-handle] [TO] event-name {IN handle | ANYWHERE}`
    ///   `[RUN-PROCEDURE handler-name] [NO-ERROR].`
    fn parse_subscribe_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume SUBSCRIBE

        // Optional PROCEDURE subscriber-handle
        let subscriber = if self.check(Kind::Procedure) {
            self.advance();
            Some(self.parse_expression()?)
        } else {
            None
        };

        // Optional TO noise word
        if self.check(Kind::To) {
            self.advance();
        }

        let event_name = self.parse_event_name()?;

        // Required: IN handle or ANYWHERE
        let target = if self.check(Kind::KwIn) {
            self.advance();
            SubscribeTarget::InHandle(self.parse_expression()?)
        } else if self.check(Kind::Anywhere) {
            self.advance();
            SubscribeTarget::Anywhere
        } else {
            return Err(ParseError {
                message: "Expected IN or ANYWHERE after event name in SUBSCRIBE".to_string(),
                span: self.current_span(),
            });
        };

        // Optional RUN-PROCEDURE handler-name
        let run_procedure = if self.check(Kind::RunProcedure) {
            self.advance();
            Some(self.parse_identifier()?)
        } else {
            None
        };

        let no_error = self.parse_no_error();
        self.expect_period("Expected '.' after SUBSCRIBE statement")?;

        Ok(self.stmt(StatementKind::Subscribe {
            subscriber,
            event_name,
            target,
            run_procedure,
            no_error,
        }))
    }

    /// `UNSUBSCRIBE [PROCEDURE subscriber-handle] [TO] {event-name | ALL} [IN publisher-handle].`
    fn parse_unsubscribe_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume UNSUBSCRIBE

        // Optional PROCEDURE subscriber-handle
        let subscriber = if self.check(Kind::Procedure) {
            self.advance();
            Some(self.parse_expression()?)
        } else {
            None
        };

        // Optional TO noise word
        if self.check(Kind::To) {
            self.advance();
        }

        // event-name or ALL
        let event_name = if self.check(Kind::All) {
            self.advance();
            None
        } else {
            Some(self.parse_event_name()?)
        };

        // Optional IN publisher-handle
        let in_handle = if self.check(Kind::KwIn) {
            self.advance();
            Some(self.parse_expression()?)
        } else {
            None
        };

        self.expect_period("Expected '.' after UNSUBSCRIBE statement")?;

        Ok(self.stmt(StatementKind::Unsubscribe {
            subscriber,
            event_name,
            in_handle,
        }))
    }

    /// `DEFINE [access] [STATIC] [ABSTRACT] [OVERRIDE] EVENT event-name [SIGNATURE] VOID
    /// (params...).` or `DEFINE ... EVENT event-name DELEGATE [CLASS] type-name.`
    fn parse_define_event(&mut self, modifiers: DefineModifiers) -> ParseResult<StmtId> {
        self.advance(); // consume EVENT

        let name = self.parse_identifier()?;

        let delegate = if self.is_identifier_text_at(0, "delegate") {
            self.advance(); // consume DELEGATE
            if self.check(Kind::Class) && self.peek_at(1).kind != Kind::Period {
                self.advance();
            }
            let delegate = self.parse_class_qualified_name()?;
            self.parse_generic_type_args(); // not modelled
            Some(delegate)
        } else {
            None
        };
        let parameters = if delegate.is_some() {
            StmtList::EMPTY
        } else {
            if self.check(Kind::Signature) {
                self.advance();
            }
            self.expect_kind(Kind::Void, "Expected VOID before the event parameters")?;
            self.parse_parenthesized_params()?
        };

        self.expect_period("Expected '.' after DEFINE EVENT statement")?;

        Ok(self.stmt(StatementKind::DefineEvent {
            access: modifiers.access.unwrap_or(AccessModifier::Public),
            is_static: modifiers.is_static,
            is_abstract: modifiers.is_abstract,
            is_override: modifiers.is_override,
            name,
            delegate,
            parameters,
        }))
    }

    /// Helper: consume NO-ERROR if present.
    fn parse_no_error(&mut self) -> bool {
        if self.check(Kind::NoError) {
            self.advance();
            true
        } else {
            false
        }
    }

    /// Helper: check if token at offset is an identifier with specific text (case-insensitive).
    fn is_identifier_text_at(&self, offset: usize, text: &str) -> bool {
        let token = self.peek_at(offset);
        (token.kind == Kind::Identifier || Self::can_be_identifier(token.kind))
            && token.slice(self.source).eq_ignore_ascii_case(text)
    }

    // ── Stream / Frame parsing ───────────────────────────────────────

    /// Parse DEFINE STREAM stream-name.
    fn parse_define_stream(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume STREAM
        let name = self.parse_stream_name()?;
        // Skip any options or include files before the terminating period
        let tail = self.skip_tail_to_statement_end();
        Ok(self.stmt_with_tail(StatementKind::DefineStream { name }, tail))
    }

    /// Parse DEFINE FRAME frame-name ... .
    /// Simplified: skips all tokens between name and period, storing the raw span.
    /// Only the frame fields the body declares are modelled.
    fn parse_define_frame(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume FRAME
        let name = self.parse_identifier()?;

        // Record start of unparsed content
        let raw_start = self.peek().start;
        let body = self.current;

        // Skip frame phrase content.  Use skip_to_statement_end() so that field-access dots
        // inside VALIDATE expressions (e.g. t-cost-area.company) are not mistaken for
        // the terminating period.
        let tail = self.skip_tail_to_statement_end();
        let raw_end = self.token_at(self.current - 1).start;
        let raw_span = Span {
            start: raw_start,
            end: raw_end,
        };
        let fields = self.frame_field_declarations(body, self.current - 1);

        Ok(self.stmt_with_tail(
            StatementKind::DefineFrame {
                name,
                raw_span,
                fields,
            },
            tail,
        ))
    }

    /// The `name AS type` / `name LIKE field` items among the tokens
    /// `from..to` of a frame body. A name after `.` or `:` is a field or an
    /// attribute, not an item.
    fn frame_field_declarations(&mut self, from: usize, to: usize) -> Vec<FrameField> {
        let resume = self.current;
        let mut fields = Vec::new();
        let mut i = from;
        while i + 1 < to {
            let kind = self.token_at(i).kind;
            let declares = matches!(self.token_at(i + 1).kind, Kind::KwAs | Kind::Like);
            let after_access = i > from
                && matches!(
                    self.token_at(i - 1).kind,
                    Kind::Period | Kind::Colon | Kind::DoubleColon
                );
            if declares && !after_access && Self::can_be_identifier(kind) {
                self.seek(i);
                if let Ok(name) = self.parse_identifier()
                    && let Ok(type_source) = self.parse_type_source()
                    && self.current <= to
                {
                    fields.push(FrameField { name, type_source });
                    i = self.current;
                    continue;
                }
            }
            i += 1;
        }
        self.seek(resume);
        fields
    }

    /// Parse INPUT/OUTPUT/INPUT-OUTPUT stream I/O statement.
    ///
    /// All three directions share this function:
    /// 1. Advance past direction keyword
    /// 2. Optional STREAM stream-name
    /// 3. Dispatch on operation: FROM / TO / THROUGH / CLOSE
    fn parse_stream_io(&mut self, direction: StreamDirection) -> ParseResult<StmtId> {
        self.advance(); // consume INPUT / OUTPUT / INPUT-OUTPUT

        // Optional STREAM stream-name (or a preprocessor reference expanding to a stream name)
        // e.g. OUTPUT STREAM s-log TO ...  or  OUTPUT {&stream} TO ...
        let stream_name = if self.check(Kind::Stream) {
            self.advance();
            Some(self.parse_stream_name()?)
        } else if self.check(Kind::Preprop) || self.check(Kind::IncludeReference) {
            // {&stream} used directly as stream name — consume and treat like a named stream
            let tok = self.advance();
            Some(Identifier {
                span: tok_span(&tok),
                name: self.names.intern(tok.slice(self.source)),
            })
        } else {
            None
        };

        // Dispatch on operation
        let operation = if self.check(Kind::From) {
            self.parse_stream_from(direction)?
        } else if self.check(Kind::To) {
            let Some(op) = self.parse_stream_to(direction)? else {
                let (_, hi) = self.skip_to_statement_end();
                return Ok(self.skipped_stmt(hi));
            };
            op
        } else if self.check(Kind::Through) || self.check(Kind::Thru) {
            return self.parse_stream_through(direction, stream_name);
        } else if self.check(Kind::Close) {
            self.advance();
            StreamOperation::Close
        } else {
            return Err(ParseError {
                message: "Expected FROM, TO, THROUGH, or CLOSE after stream direction".to_string(),
                span: tok_span(self.peek()),
            });
        };

        // Skip optional trailing clauses: NO-ECHO, CONVERT TARGET "...", PAGE-SIZE n, etc.
        // Use skip_to_statement_end to avoid stopping at field-access dots
        // inside VALUE() arguments (e.g. VALUE(warehouse.remote-host-name)).
        let tail = self.skip_tail_to_statement_end();
        Ok(self.stmt_with_tail(
            StatementKind::StreamIo {
                direction,
                stream_name,
                operation,
            },
            tail,
        ))
    }

    /// `FROM target` clause of a stream I/O statement.
    fn parse_stream_from(&mut self, direction: StreamDirection) -> ParseResult<StreamOperation> {
        if direction == StreamDirection::Output {
            return Err(ParseError {
                message: "OUTPUT does not support FROM".to_string(),
                span: tok_span(self.peek()),
            });
        }
        if direction == StreamDirection::InputOutput {
            return Err(ParseError {
                message: "INPUT-OUTPUT does not support FROM".to_string(),
                span: tok_span(self.peek()),
            });
        }
        self.advance(); // consume FROM
        Ok(StreamOperation::From(self.parse_stream_io_target()?))
    }

    /// `TO target [APPEND]` clause of a stream I/O statement.
    /// Returns `Ok(None)` when the target starts with `/` (raw Unix path to be skipped).
    fn parse_stream_to(
        &mut self,
        direction: StreamDirection,
    ) -> ParseResult<Option<StreamOperation>> {
        if direction == StreamDirection::Input {
            return Err(ParseError {
                message: "INPUT does not support TO".to_string(),
                span: tok_span(self.peek()),
            });
        }
        if direction == StreamDirection::InputOutput {
            return Err(ParseError {
                message: "INPUT-OUTPUT does not support TO".to_string(),
                span: tok_span(self.peek()),
            });
        }
        self.advance(); // consume TO
        // Unix/absolute paths start with '/' (e.g. /usr/tmp/log.txt) — not parseable
        // as an expression. Consume greedily until period and return an empty IO statement.
        if self.check(Kind::Slash) {
            return Ok(None);
        }
        let target = self.parse_stream_io_target()?;
        let append = if self.check(Kind::Append) {
            self.advance();
            true
        } else {
            false
        };
        Ok(Some(StreamOperation::To { target, append }))
    }

    /// `THROUGH/THRU program [argument...] [options]`. The command line is text
    /// that the operating system reads, so only `VALUE(...)` and a preprocessor
    /// reference are expressions. The rest is a tail.
    fn parse_stream_through(
        &mut self,
        direction: StreamDirection,
        stream_name: Option<Identifier>,
    ) -> ParseResult<StmtId> {
        self.advance(); // consume THROUGH/THRU
        // One operand only: in `value(c) -l`, `-l` is an argument, not a subtraction.
        let target = if self.stream_io_target_is_expression() || self.check(Kind::IncludeReference)
        {
            StreamTarget::Expression(self.parse_primary()?)
        } else {
            StreamTarget::FileName(self.parse_file_name())
        };
        let arguments = self.skip_command_line();
        let tail = self.skipped_tail(arguments);
        Ok(self.stmt_with_tail(
            StatementKind::StreamIo {
                direction,
                stream_name,
                operation: StreamOperation::Through(target),
            },
            tail,
        ))
    }

    /// Skip the rest of a command line and the period that ends the statement.
    /// A period that touches the next token is part of a path, as in `./log`.
    fn skip_command_line(&mut self) -> (usize, usize) {
        let start = self.current;
        while !self.at_end() {
            let token = self.advance();
            let (kind, end) = (token.kind, token.end);
            let next = self.peek();
            if kind == Kind::Period && (next.start != end || next.kind == Kind::Eof) {
                break;
            }
        }
        (start, self.current)
    }

    /// Parse the target of a stream I/O `TO`/`FROM` phrase.
    ///
    /// ABL reads a bare, unquoted name here as a *literal* file name, not as an
    /// expression. Only `VALUE(...)`, a string literal, a preprocessor
    /// reference, and the keyword targets (`TERMINAL`, `PRINTER`, `CLIPBOARD`,
    /// `OS-DIR(...)`) are expressions. Everything else is a file name, so
    /// `OUTPUT TO report.txt.` names a file and must not resolve as the field
    /// `txt` of a table named `report`.
    fn parse_stream_io_target(&mut self) -> ParseResult<StreamTarget> {
        if self.stream_io_target_is_expression() {
            return Ok(StreamTarget::Expression(self.parse_expression()?));
        }
        Ok(StreamTarget::FileName(self.parse_file_name()))
    }

    /// True when the token at the cursor begins an expression target rather than
    /// a bare file name.
    fn stream_io_target_is_expression(&self) -> bool {
        match self.peek().kind {
            Kind::Value
            | Kind::Terminal
            | Kind::Clipboard
            | Kind::OsDir
            | Kind::StringLiteral
            | Kind::Preprop
            | Kind::IncludeArgReference => true,
            // `PRINTER`, but not the first part of a touching run such as
            // `printer.txt`.
            Kind::Printer => self.file_name_run_end() == self.peek().end,
            _ => false,
        }
    }

    /// Consume a bare file name and return it.
    ///
    /// A name is a run of tokens that touch each other, e.g. `data/out.d` or
    /// `c:/tmp/in.csv`. A period belongs to the name only when another name
    /// part touches it, so the statement terminator is never swallowed.
    fn parse_file_name(&mut self) -> FileName {
        let start = self.peek().start;
        let end = self.file_name_run_end();
        while self.peek().kind != Kind::Eof && self.peek().start < end {
            self.advance();
        }
        FileName {
            span: Span { start, end },
            name: self.slice(start, end).to_string(),
        }
    }

    /// Byte end of the run of touching tokens that form a bare file name at the
    /// cursor. Does not move the cursor.
    fn file_name_run_end(&self) -> u32 {
        let mut end = self.peek().end;
        let mut i = self.current + 1;
        while let Some(tok) = self.tokens.get(i) {
            if tok.kind == Kind::Comment || tok.kind == Kind::Eof || tok.start != end {
                break;
            }
            if tok.kind == Kind::Period {
                // Part of the name only when a name part touches the period.
                match self.tokens.get(i + 1) {
                    Some(after)
                        if after.kind != Kind::Comment
                            && after.start == tok.end
                            && Self::is_file_name_part(after.kind) =>
                    {
                        end = tok.end;
                        i += 1;
                    }
                    _ => break,
                }
            } else if Self::is_file_name_part(tok.kind) {
                end = tok.end;
                i += 1;
            } else {
                break;
            }
        }
        end
    }

    /// True for a kind that can appear inside a bare file name: word-like tokens
    /// (identifiers and keyword spellings used as path components, e.g. `in` in
    /// `c:/tmp/in.csv`) plus the separators and numeric pieces of a path.
    fn is_file_name_part(kind: Kind) -> bool {
        Self::is_word_kind(kind)
            || matches!(
                kind,
                Kind::Slash
                    | Kind::Colon
                    | Kind::Period
                    | Kind::IntegerLiteral
                    | Kind::DecimalLiteral
                    | Kind::DateLiteral
            )
    }

    // ── Preprocessor parsing ─────────────────────────────────────────

    /// Maximum preprocessor nesting depth to prevent stack overflow.
    const MAX_PREPROC_DEPTH: u32 = 64;

    /// Generic preprocessor &IF parser. The `parse_branch` closure controls
    /// what content type is parsed inside each branch.
    pub(super) fn parse_preproc_if<T>(
        &mut self,
        depth: u32,
        parse_branch: &dyn Fn(&mut Self) -> ParseResult<T>,
    ) -> ParseResult<PreprocIf<T>> {
        if depth > Self::MAX_PREPROC_DEPTH {
            return Err(ParseError {
                message: "Preprocessor nesting too deep".to_string(),
                span: self.current_span(),
            });
        }

        // Already consumed &IF
        let condition = self.parse_expression()?;
        self.expect_kind(Kind::PreprocThen, "Expected '&THEN' after &IF condition")?;

        let then_branch = parse_branch(self)?;

        let mut elseif_branches = Vec::new();
        while self.check(Kind::PreprocElseif) {
            self.advance(); // consume &ELSEIF
            let elseif_cond = self.parse_expression()?;
            self.expect_kind(
                Kind::PreprocThen,
                "Expected '&THEN' after &ELSEIF condition",
            )?;
            let elseif_body = parse_branch(self)?;
            elseif_branches.push((elseif_cond, elseif_body));
        }

        let else_branch = if self.check(Kind::PreprocElse) {
            self.advance(); // consume &ELSE
            Some(parse_branch(self)?)
        } else {
            None
        };

        self.expect_kind(Kind::PreprocEndif, "Expected '&ENDIF'")?;

        Ok(PreprocIf {
            condition,
            then_branch,
            elseif_branches,
            else_branch,
        })
    }

    /// Parse statements until a preprocessor boundary (&ELSEIF, &ELSE, &ENDIF).
    fn parse_block_until_preproc_boundary(&mut self) -> ParseResult<StmtList> {
        let base = self.stmt_base();
        while !self.at_end()
            && !self.check(Kind::PreprocElseif)
            && !self.check(Kind::PreprocElse)
            && !self.check(Kind::PreprocEndif)
        {
            match self.nested(Self::parse_statement) {
                Ok(id) => self.scratch.push(id),
                Err(err) => {
                    self.scratch.truncate(base);
                    return Err(err);
                }
            }
            self.skip_stray_comma();
        }
        Ok(self.finish_stmts(base))
    }

    /// &IF ... &THEN stmts [&ELSEIF ... &THEN stmts]... [&ELSE stmts] &ENDIF
    fn parse_preproc_if_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume &IF
        let preproc = self.parse_preproc_if(1, &Self::parse_block_until_preproc_boundary)?;
        Ok(self.stmt(StatementKind::PreprocIf(preproc)))
    }

    /// &SCOPED-DEFINE name [value tokens...] PreprocEnd
    /// &GLOBAL-DEFINE name [value tokens...] PreprocEnd
    fn parse_preproc_define(&mut self) -> ParseResult<StmtId> {
        let is_global = self.check(Kind::PreprocGlobalDefine);
        self.advance(); // consume &SCOPED-DEFINE or &GLOBAL-DEFINE

        // The macro variable name can be any token (including reserved keywords like TRANS,
        // TRANSACTION, etc.) — preprocessor names are not restricted to identifiers.
        if self.at_end() || self.check(Kind::PreprocEnd) {
            return Err(ParseError {
                message: "Expected name after &SCOPED-DEFINE / &GLOBAL-DEFINE".to_string(),
                span: self.current_span(),
            });
        }
        let name_tok = self.advance();
        let name = Identifier {
            span: tok_span(&name_tok),
            name: self.names.intern(name_tok.slice(self.source)),
        };

        // Collect value span: everything from current position until PreprocEnd or Eof.
        let value_span = if self.check(Kind::PreprocEnd) || self.at_end() {
            None
        } else {
            let start = self.peek().start;
            let mut end = start;
            while !self.check(Kind::PreprocEnd) && !self.at_end() {
                let tok = self.advance();
                end = tok.end;
            }
            Some(Span { start, end })
        };

        // Consume the PreprocEnd if present
        if self.check(Kind::PreprocEnd) {
            self.advance();
        }

        Ok(self.stmt(StatementKind::PreprocDefine {
            name,
            value_span,
            is_global,
        }))
    }

    /// &UNDEFINE name
    fn parse_preproc_undefine(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume &UNDEFINE
        let name = self.parse_identifier()?;
        Ok(self.stmt(StatementKind::PreprocUndefine { name }))
    }

    /// &MESSAGE expression
    fn parse_preproc_message(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume &MESSAGE
        let expression = self.parse_expression()?;
        Ok(self.stmt(StatementKind::PreprocMessage { expression }))
    }

    // =========================================================================
    // ON triggers and TRIGGER PROCEDURE
    // =========================================================================

    /// Parse an ON statement, disambiguating between the 3 forms:
    /// 1. UI/developer event trigger: ON event-list OF widget-list ...
    /// 2. Database event trigger: ON CREATE/DELETE/FIND/WRITE/ASSIGN OF table ...
    /// 3. Key remapping: ON key-label key-function.
    fn parse_on_statement(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume ON

        // Check for string literal event name (e.g., ON "WEB-NOTIFY" ANYWHERE ...)
        // Parsed as UiEvent with the string as the sole event name.
        if self.check(Kind::StringLiteral) {
            return self.parse_on_ui_event();
        }

        // Check for DB events: CREATE/DELETE/FIND/WRITE/ASSIGN followed by OF (not Comma).
        // If followed by Comma, it's a UI event with multiple event names.
        if self.is_db_event_kind(self.peek().kind) && self.check_at(1, Kind::Of) {
            return self.parse_on_db_event();
        }

        // Check for key remapping: ON <ident> <ident> .
        // Two tokens followed by a period, with no OF or comma.
        // UI events always have OF or comma after the event list.
        // Key labels/functions can be any keyword (HELP, ENDKEY, GO, etc.).
        let next_kind = self.peek_at(1).kind;
        if !matches!(next_kind, Kind::Of | Kind::Comma | Kind::Eof | Kind::Period)
            && self.check_at(2, Kind::Period)
        {
            return self.parse_on_key_remap();
        }

        // Default: UI/developer event trigger
        self.parse_on_ui_event()
    }

    /// Parse a UI/developer event trigger:
    /// `ON event-list [OF widget-list] [OR event-list OF widget-list]... [ANYWHERE]`
    ///   `{ trigger-block | REVERT | PERSISTENT RUN proc [(args)] }`
    fn parse_on_ui_event(&mut self) -> ParseResult<StmtId> {
        let mut clauses = Vec::new();
        let mut anywhere = false;

        loop {
            let events = self.parse_trigger_event_list()?;

            // ANYWHERE without OF — standalone form
            if self.check(Kind::Anywhere) && !self.check_at(1, Kind::Of) {
                anywhere = true;
                self.advance();
                break;
            }

            // OF widget-list
            if self.check(Kind::Of) {
                self.advance();
                let widgets = self.parse_widget_ref_list()?;
                clauses.push(OnEventClause { events, widgets });
            } else if clauses.is_empty() && events.is_empty() {
                return Err(ParseError {
                    message: "Expected event name or ANYWHERE after ON".to_string(),
                    span: self.current_span(),
                });
            }

            // Check for OR to chain another event/widget clause
            if self.check(Kind::Or) {
                self.advance();
            } else {
                break;
            }
        }

        // Check for trailing ANYWHERE (after widget list)
        if self.check(Kind::Anywhere) {
            anywhere = true;
            self.advance();
        }

        let action = self.parse_trigger_action()?;
        Ok(self.stmt(StatementKind::On {
            kind: OnKind::UiEvent {
                clauses,
                anywhere,
                action,
            },
        }))
    }

    /// Parse a database event trigger:
    /// `ON CREATE|DELETE|FIND|WRITE|ASSIGN OF table [referencing] [OVERRIDE]`
    ///   `{ trigger-block | REVERT }`
    fn parse_on_db_event(&mut self) -> ParseResult<StmtId> {
        let event = self.parse_db_event_kind()?;
        self.expect_kind(Kind::Of, "Expected OF after database event")?;
        let target = self.parse_trigger_target()?;

        let mut referencing = TriggerReferencing::default();

        // Parse optional referencing phrases for WRITE
        if event == DbTriggerEvent::Write {
            if self.check(Kind::New) {
                self.advance();
                // Optional BUFFER keyword
                if self.check(Kind::Buffer) {
                    self.advance();
                }
                referencing.new_buffer = Some(self.parse_identifier()?);
            }
            if self.check(Kind::Old) {
                self.advance();
                if self.check(Kind::Buffer) {
                    self.advance();
                }
                referencing.old_buffer = Some(self.parse_identifier()?);
            }
        }

        // Parse optional OLD VALUE for ASSIGN
        if event == DbTriggerEvent::Assign && self.check(Kind::Old) {
            self.advance();
            if self.check(Kind::Value) {
                self.advance();
            }
            referencing.old_value = Some(self.parse_identifier()?);
        }

        let is_override = if self.check(Kind::Override) {
            self.advance();
            true
        } else {
            false
        };

        let action = self.parse_trigger_action()?;
        Ok(self.stmt(StatementKind::On {
            kind: OnKind::DbEvent {
                event,
                target,
                referencing: Box::new(referencing),
                is_override,
                action,
            },
        }))
    }

    /// Parse key remapping: ON key-label key-function.
    /// Key labels and functions can be any identifier, including reserved keywords
    /// like HELP, ENDKEY, GO, RETURN, STOP, ERROR, END, TAB, HOME, CLEAR, etc.
    fn parse_on_key_remap(&mut self) -> ParseResult<StmtId> {
        let key_label = self.parse_any_keyword_as_identifier()?;
        let key_function = self.parse_any_keyword_as_identifier()?;
        self.expect_period("Expected '.' after key remapping")?;
        Ok(self.stmt(StatementKind::On {
            kind: OnKind::KeyRemap {
                key_label,
                key_function,
            },
        }))
    }

    /// Parse a trigger action: REVERT, PERSISTENT RUN, DO block, or single statement.
    fn parse_trigger_action(&mut self) -> ParseResult<OnAction> {
        // REVERT
        if self.check(Kind::Revert) {
            self.advance();
            self.expect_period("Expected '.' after REVERT")?;
            return Ok(OnAction::Revert);
        }

        // PERSISTENT RUN procedure | VALUE(expr) [IN handle] [(args)]
        if self.check(Kind::Persistent) {
            self.advance();
            self.expect_kind(Kind::Run, "Expected RUN after PERSISTENT")?;
            let procedure = if self.check(Kind::Value) && self.check_at(1, Kind::LeftParen) {
                self.advance(); // consume VALUE
                self.advance(); // consume '('
                let expression = self.parse_expression()?;
                self.expect_kind(Kind::RightParen, "Expected ')' after VALUE expression")?;
                PersistentRunTarget::Value(expression)
            } else {
                let (name, span) = self.parse_procedure_name()?;
                PersistentRunTarget::Name(Identifier { span, name })
            };
            let in_handle = if self.check(Kind::KwIn) {
                self.advance();
                Some(self.parse_run_in_handle()?)
            } else {
                None
            };
            let arguments = if self.check(Kind::LeftParen) {
                self.parse_persistent_run_args()?
            } else {
                ExprList::EMPTY
            };
            self.expect_period("Expected '.' after PERSISTENT RUN")?;
            return Ok(OnAction::PersistentRun {
                procedure,
                in_handle,
                arguments,
            });
        }

        // DO...END block
        if self.check(Kind::Do) {
            let lo = self.peek().start;
            let block = self.parse_do_statement()?;
            let end = self.prev_end().max(lo);
            self.stmt_mut(block).span = Span { start: lo, end };
            return Ok(OnAction::Block(block));
        }

        // Single statement (terminates with its own period)
        let stmt = self.nested(Self::parse_statement)?;
        Ok(OnAction::Block(stmt))
    }

    /// Parse PERSISTENT RUN arguments: (INPUT expr, ...).
    /// Simplified: just parses comma-separated expressions inside parens.
    fn parse_persistent_run_args(&mut self) -> ParseResult<ExprList> {
        self.expect_kind(Kind::LeftParen, "Expected '(' for arguments")?;
        let mut args: SmallVec<[ExprId; 8]> = SmallVec::new();
        while !self.check(Kind::RightParen) && !self.at_end() {
            // Skip optional INPUT keyword (only INPUT is valid for PERSISTENT RUN)
            if self.check(Kind::Input) {
                self.advance();
            }
            args.push(self.parse_expression()?);
            if !self.check(Kind::RightParen) {
                self.expect_kind(Kind::Comma, "Expected ',' between arguments")?;
            }
        }
        self.expect_kind(Kind::RightParen, "Expected ')' after arguments")?;
        Ok(self.push_expr_list(&args))
    }

    /// Parse a comma-separated list of event names (identifiers).
    /// Accepts keywords that double as event names (LEAVE, ENTRY, CREATE, DELETE, etc.).
    fn parse_trigger_event_list(&mut self) -> ParseResult<Vec<Identifier>> {
        let mut events = Vec::new();
        loop {
            if self.can_be_event_name() {
                events.push(self.parse_event_name_identifier()?);
            } else {
                break;
            }
            if !self.check(Kind::Comma) {
                break;
            }
            self.advance(); // consume comma
        }
        Ok(events)
    }

    /// Check if the current token can be an event name in an ON trigger.
    /// Event names include regular identifiers, `can_be_identifier()` keywords,
    /// and reserved keywords that double as event names (LEAVE, ENTRY, HELP, etc.).
    fn can_be_event_name(&self) -> bool {
        let kind = self.peek().kind;
        kind == Kind::Identifier
            || kind == Kind::StringLiteral
            || Self::can_be_identifier(kind)
            || matches!(
                kind,
                Kind::Leave
                    | Kind::Entry
                    | Kind::Create
                    | Kind::Delete
                    | Kind::Close
                    | Kind::Write
                    | Kind::Help
                    | Kind::GoOn
                    | Kind::ErrorStatus
                    | Kind::ValueChanged
                    // RETURN is a statement keyword but also a keyboard event name in ON triggers
                    | Kind::KwReturn
            )
    }

    /// Parse a single event name identifier, including reserved keywords
    /// that serve as event names in ON trigger context.
    fn parse_event_name_identifier(&mut self) -> ParseResult<Identifier> {
        let token = *self.peek();
        let kind = token.kind;

        if kind == Kind::StringLiteral {
            // String literal event name (e.g., "WEB-NOTIFY")
            let name = self.names.intern(token.slice(self.source));
            let ident = Identifier {
                name,
                span: tok_span(&token),
            };
            self.advance();
            Ok(ident)
        } else if kind == Kind::Identifier || Self::can_be_identifier(kind) {
            self.parse_identifier()
        } else if matches!(
            kind,
            Kind::Leave
                | Kind::Entry
                | Kind::Create
                | Kind::Delete
                | Kind::Close
                | Kind::Write
                | Kind::Help
                | Kind::GoOn
                | Kind::ErrorStatus
                | Kind::ValueChanged
                | Kind::KwReturn
        ) {
            // Reserved keywords that are also valid event names
            let name = self.names.intern(token.slice(self.source));
            let ident = Identifier {
                name,
                span: tok_span(&token),
            };
            self.advance();
            Ok(ident)
        } else {
            Err(ParseError {
                message: "Expected event name".to_string(),
                span: self.current_span(),
            })
        }
    }

    /// Parse a comma-separated list of widget references, each with optional IN FRAME/BROWSE.
    fn parse_widget_ref_list(&mut self) -> ParseResult<Vec<WidgetRef>> {
        let mut refs = Vec::new();
        loop {
            // Handle bare "FRAME name" or "BROWSE name" form: the widget IS the frame/browse.
            // e.g. `of frame fmain anywhere` — consume FRAME and parse the name that follows.
            let name = if self.check(Kind::Frame) || self.check(Kind::Browse) {
                self.advance(); // consume FRAME/BROWSE keyword
                self.parse_identifier()?
            } else {
                let first = self.parse_identifier()?;
                // Handle widget-type + name form: e.g. `MENU-ITEM m_Close` where MENU-ITEM is
                // the widget type prefix and m_Close is the actual widget name.  Only applies
                // when the following token is a plain Identifier (not a reserved keyword used as
                // a trigger action or qualifier — those are Kind::Revert, Kind::Persistent, etc.).
                if self.peek().kind == Kind::Identifier {
                    // First token was the widget type prefix — consume it and use the next as name.
                    self.parse_identifier()?
                } else {
                    first
                }
            };
            let in_start = self.current;
            let qualifier = if self.check(Kind::KwIn) {
                self.advance();
                if self.check(Kind::Frame) {
                    self.advance();
                    Some(WidgetQualifier::InFrame(self.parse_identifier()?))
                } else if self.check(Kind::Browse) {
                    self.advance();
                    Some(WidgetQualifier::InBrowse(self.parse_identifier()?))
                } else {
                    None
                }
            } else {
                None
            };
            // No pass reads the frame or browse of the qualifier.
            if qualifier.is_some() {
                self.note_dropped(in_start);
            }
            refs.push(WidgetRef { name, qualifier });
            if !self.check(Kind::Comma) {
                break;
            }
            self.advance(); // consume comma
        }
        Ok(refs)
    }

    /// Parse any token as an identifier, even reserved keywords.
    /// Used for key labels and key functions where any keyword is valid.
    fn parse_any_keyword_as_identifier(&mut self) -> ParseResult<Identifier> {
        let token = *self.peek();
        if token.kind == Kind::Eof {
            return Err(ParseError {
                message: "Expected identifier".to_string(),
                span: self.current_span(),
            });
        }
        let name = self.names.intern(token.slice(self.source));
        let ident = Identifier {
            name,
            span: tok_span(&token),
        };
        self.advance();
        Ok(ident)
    }

    /// Check if a Kind is a database trigger event keyword.
    fn is_db_event_kind(&self, kind: Kind) -> bool {
        matches!(
            kind,
            Kind::Create | Kind::Delete | Kind::Find | Kind::Write | Kind::Assign
        )
    }

    /// Parse a database event keyword and return the corresponding DbTriggerEvent.
    fn parse_db_event_kind(&mut self) -> ParseResult<DbTriggerEvent> {
        let kind = self.peek().kind;
        let event = match kind {
            Kind::Create => DbTriggerEvent::Create,
            Kind::Delete => DbTriggerEvent::Delete,
            Kind::Find => DbTriggerEvent::Find,
            Kind::Write => DbTriggerEvent::Write,
            Kind::Assign => DbTriggerEvent::Assign,
            _ => {
                return Err(ParseError {
                    message: "Expected database event (CREATE, DELETE, FIND, WRITE, or ASSIGN)"
                        .to_string(),
                    span: self.current_span(),
                });
            }
        };
        self.advance();
        Ok(event)
    }

    /// Parse an annotation: `@name[ qualifier][(attr="value", ...)].`
    fn parse_annotation(&mut self) -> ParseResult<StmtId> {
        // A lone `@` is reported at the `@` itself, before any token is consumed.
        if !self.is_annotation_word(self.peek_at(1)) {
            return Err(ParseError {
                message: "Expected annotation name after '@'".to_string(),
                span: self.current_span(),
            });
        }
        self.advance(); // consume @
        let name = self.parse_annotation_name("Expected annotation name after '@'")?;

        // A bare word before `(` is a qualifier, as in `@x.export FILE(...)`.
        let qualifier = if self.is_annotation_word(self.peek())
            && self.check_at(1, Kind::LeftParen)
            && !self
                .slice(self.prev_end(), self.peek().start)
                .contains('\n')
        {
            Some(self.parse_annotation_name("Expected annotation qualifier")?)
        } else {
            None
        };

        let mut attributes = Vec::new();
        if self.check(Kind::LeftParen) {
            self.advance();
            while !self.check(Kind::RightParen) {
                attributes.push(self.parse_annotation_attribute()?);
                if self.check(Kind::Comma) {
                    self.advance();
                } else if !self.check(Kind::RightParen) {
                    return Err(ParseError {
                        message: "Expected ',' or ')' in annotation attributes".to_string(),
                        span: self.current_span(),
                    });
                }
            }
            self.advance(); // consume )
        }
        self.expect_period("Expected '.' after annotation")?;

        Ok(self.stmt(StatementKind::Annotation(Annotation {
            name,
            qualifier,
            attributes,
        })))
    }

    /// A token that can be part of an annotation name. The lexer gives both `@`
    /// and the word `at` the kind `At`, so the source text decides.
    fn is_annotation_word(&self, token: &oxabl_lexer::Token) -> bool {
        Self::is_word_kind(token.kind) && !token.slice(self.source).starts_with('@')
    }

    /// Parse a dotted annotation or attribute name. Segments must be directly
    /// adjacent, so the period ending `@Test.` is not read as a separator.
    fn parse_annotation_name(&mut self, msg: &str) -> ParseResult<Identifier> {
        if !self.is_annotation_word(self.peek()) {
            return Err(ParseError {
                message: msg.to_string(),
                span: self.current_span(),
            });
        }
        let first = self.advance();
        let start = first.start;
        let mut end = first.end;
        while let (Some(dot), Some(next)) = (
            self.tokens.get(self.current),
            self.tokens.get(self.current + 1),
        ) {
            if dot.kind != Kind::Period
                || dot.start != end
                || next.start != dot.end
                || !self.is_annotation_word(next)
            {
                break;
            }
            self.advance(); // consume '.'
            end = self.advance().end;
        }
        Ok(Identifier {
            span: Span { start, end },
            name: self.intern_ident(start, end),
        })
    }

    /// Parse one `name = value` annotation attribute.
    fn parse_annotation_attribute(&mut self) -> ParseResult<AnnotationAttribute> {
        let name = self.parse_annotation_name("Expected annotation attribute name")?;
        self.expect_kind(Kind::Equals, "Expected '=' after annotation attribute name")?;
        let token = *self.peek();
        let value = match (token.kind, token.text(self.source)) {
            (Kind::StringLiteral, Some(text)) => AnnotationValue::String(text.to_string()),
            (Kind::Eof | Kind::Invalid | Kind::Comma | Kind::RightParen | Kind::Period, _) => {
                return Err(ParseError {
                    message: "Expected annotation attribute value".to_string(),
                    span: self.current_span(),
                });
            }
            _ => AnnotationValue::Bare(token.slice(self.source).to_string()),
        };
        self.advance();
        Ok(AnnotationAttribute { name, value })
    }

    /// A record (buffer) name, which may be qualified by its database:
    /// `customer`, `sports.customer`. The parts must touch, so the period
    /// that ends `RELEASE customer.` is not read as a qualifier.
    pub(crate) fn parse_record_name(&mut self) -> ParseResult<Identifier> {
        let mut name = self.parse_identifier()?;
        let mut combined: Option<String> = None;
        while self.check(Kind::Period)
            && self.tokens[self.current].start == name.span.end
            && self.peek_at(1).start == self.tokens[self.current].end
            && Self::can_be_identifier(self.peek_at(1).kind)
        {
            self.advance(); // consume '.'
            let next = self.advance();
            let buf = combined.get_or_insert_with(|| self.names.get(name.name).to_string());
            buf.push('.');
            buf.push_str(next.slice(self.source));
            name.span.end = next.end;
        }
        if let Some(buf) = combined {
            name.name = self.names.intern(&buf);
        }
        Ok(name)
    }

    /// [`Self::parse_record_name`] for a record that no node holds, where the
    /// header may hold no name at all.
    fn skip_record_name(&mut self) -> ParseResult<Option<Identifier>> {
        if Self::can_be_identifier(self.peek().kind) {
            return self.parse_record_name().map(Some);
        }
        Ok(None)
    }

    /// `OF table`, when the record phrase has one.
    fn parse_of_phrase(&mut self) -> ParseResult<Option<Identifier>> {
        if !self.check(Kind::Of) {
            return Ok(None);
        }
        self.advance();
        if Self::can_be_identifier(self.peek().kind) {
            return self.parse_record_name().map(Some);
        }
        Ok(None)
    }

    fn skip_of_phrase(&mut self) -> ParseResult<()> {
        self.parse_of_phrase().map(drop)
    }

    /// Skip `FOR b1 [, b2]...` of a `DO FOR` / `REPEAT FOR` header. A name may
    /// be qualified by its database (`sports.customer`).
    fn skip_strong_scope_buffers(&mut self, records: &mut HeaderRecords) {
        self.advance(); // consume FOR
        while Self::can_be_identifier(self.peek().kind) {
            let first = self.advance();
            let (start, mut end) = (first.start, first.end);
            while self.check(Kind::Period)
                && self.tokens[self.current].start == end
                && self.peek_at(1).start == self.tokens[self.current].end
                && Self::can_be_identifier(self.peek_at(1).kind)
            {
                self.advance();
                end = self.advance().end;
            }
            let span = Span { start, end };
            // The parts of a qualified name touch, so the text is the name.
            let text = &self.source[start as usize..end as usize];
            let name = self.names.intern(&oxabl_lexer::normalize_identifier(text));
            records.push(HeaderRecord {
                name: Identifier { span, name },
                strength: HeaderStrength::Strong,
                phrase: span,
            });
            if self.check(Kind::Comma) && Self::can_be_identifier(self.peek_at(1).kind) {
                self.advance();
            } else {
                break;
            }
        }
    }

    /// The target of a database event: `[db.]table`, or `[db.]table.field` of `ASSIGN`.
    /// Returns an Identifier whose name contains the full dotted form.
    fn parse_trigger_target(&mut self) -> ParseResult<Identifier> {
        let mut target = self.parse_identifier()?;
        // The second part may stand apart on the same line. The third part must touch, so
        // that the period ending `OF table.field.` is not read as a separator.
        for part in 1..3 {
            if !self.check(Kind::Period) {
                break;
            }
            let period_end = self.token_at(self.current).end;
            let next = self.peek_at(1);
            let joins = if part == 1 {
                !self.slice(period_end, next.start).contains('\n')
            } else {
                self.token_at(self.current).start == target.span.end && next.start == period_end
            };
            if !joins || !Self::can_be_identifier(next.kind) {
                break;
            }
            self.advance(); // consume period
            let second = self.parse_identifier()?;
            let combined = format!(
                "{}.{}",
                self.names.get(target.name),
                self.names.get(second.name)
            );
            target.name = self.names.intern(&combined);
            target.span.end = second.span.end;
        }
        Ok(target)
    }

    /// Parse a TRIGGER PROCEDURE statement:
    /// TRIGGER PROCEDURE FOR event OF table [NEW/OLD clauses].
    fn parse_trigger_procedure(&mut self) -> ParseResult<StmtId> {
        self.advance(); // consume TRIGGER
        self.expect_kind(Kind::Procedure, "Expected PROCEDURE after TRIGGER")?;
        self.expect_kind(Kind::KwFor, "Expected FOR after TRIGGER PROCEDURE")?;

        let event = self.parse_trigger_procedure_event()?;
        // ASSIGN has two mutually exclusive forms
        if event == DbTriggerEvent::Assign {
            return self.parse_trigger_procedure_assign();
        }

        self.expect_kind(Kind::Of, "Expected OF after event")?;
        let target = self.parse_trigger_target()?;

        let mut referencing = TriggerReferencing::default();
        // Write and replication-write triggers support NEW/OLD BUFFER clauses.
        if matches!(
            event,
            DbTriggerEvent::Write
                | DbTriggerEvent::ReplicationWrite
                | DbTriggerEvent::ReplicationCreate
                | DbTriggerEvent::ReplicationDelete
        ) {
            if self.check(Kind::New) {
                self.advance();
                if self.check(Kind::Buffer) {
                    self.advance();
                }
                referencing.new_buffer = Some(self.parse_identifier()?);
            }
            if self.check(Kind::Old) {
                self.advance();
                if self.check(Kind::Buffer) {
                    self.advance();
                }
                referencing.old_buffer = Some(self.parse_identifier()?);
            }
        }

        self.expect_period("Expected '.' after TRIGGER PROCEDURE")?;
        Ok(self.stmt(StatementKind::TriggerProcedure(Box::new(
            TriggerProcedureDef {
                event,
                target,
                referencing,
                new_value: None,
                old_value_param: None,
            },
        ))))
    }

    /// Event keyword of `TRIGGER PROCEDURE FOR <event>`, including `REPLICATION-*`.
    fn parse_trigger_procedure_event(&mut self) -> ParseResult<DbTriggerEvent> {
        // Parse event kind — also check for REPLICATION-* events
        if self.peek().kind == Kind::Identifier {
            if self.peek_text_eq_ignore_ascii_case("replication-create") {
                self.advance();
                return Ok(DbTriggerEvent::ReplicationCreate);
            }
            if self.peek_text_eq_ignore_ascii_case("replication-delete") {
                self.advance();
                return Ok(DbTriggerEvent::ReplicationDelete);
            }
            if self.peek_text_eq_ignore_ascii_case("replication-write") {
                self.advance();
                return Ok(DbTriggerEvent::ReplicationWrite);
            }
        }
        self.parse_db_event_kind()
    }

    /// `OF table.field.` or `NEW [VALUE] param [OLD [VALUE] param].` for
    /// `TRIGGER PROCEDURE FOR ASSIGN`.
    fn parse_trigger_procedure_assign(&mut self) -> ParseResult<StmtId> {
        if self.check(Kind::Of) {
            // OF table.field form
            self.advance();
            let target = self.parse_trigger_target()?;
            self.expect_period("Expected '.' after TRIGGER PROCEDURE")?;
            return Ok(self.stmt(StatementKind::TriggerProcedure(Box::new(
                TriggerProcedureDef {
                    event: DbTriggerEvent::Assign,
                    target,
                    referencing: TriggerReferencing::default(),
                    new_value: None,
                    old_value_param: None,
                },
            ))));
        }
        // NEW VALUE form
        self.expect_kind(Kind::New, "Expected NEW or OF after ASSIGN")?;
        if self.check(Kind::Value) {
            self.advance();
        }
        let new_value = self.parse_trigger_assign_param()?;
        let old_value_param = if self.check(Kind::Old) {
            self.advance();
            if self.check(Kind::Value) {
                self.advance();
            }
            Some(self.parse_trigger_assign_param()?)
        } else {
            None
        };
        self.expect_period("Expected '.' after TRIGGER PROCEDURE")?;
        // Use a placeholder target for the NEW VALUE form
        let target = Identifier {
            name: self.names.intern(""),
            span: self.current_span(),
        };
        Ok(self.stmt(StatementKind::TriggerProcedure(Box::new(
            TriggerProcedureDef {
                event: DbTriggerEvent::Assign,
                target,
                referencing: TriggerReferencing::default(),
                new_value: Some(new_value),
                old_value_param,
            },
        ))))
    }

    /// One value of `TRIGGER PROCEDURE FOR ASSIGN`: it is written as a variable
    /// parameter, with `AS` or `LIKE` and the same options.
    fn parse_trigger_assign_param(&mut self) -> ParseResult<TriggerAssignParam> {
        let ParameterType::Variable {
            name,
            type_source,
            no_undo,
            ..
        } = self.parse_define_variable_parameter()?
        else {
            unreachable!("a variable parameter parses as one");
        };
        Ok(TriggerAssignParam {
            name,
            type_source,
            no_undo,
        })
    }
}

/// The two skipped tails of one statement as one: the names of both and the
/// bytes from the first to the last.
fn join_tails(
    first: Option<Box<SkippedTail>>,
    second: Option<Box<SkippedTail>>,
) -> Option<Box<SkippedTail>> {
    match (first, second) {
        (Some(mut a), Some(b)) => {
            a.names.extend(b.names);
            a.span = Span {
                start: a.span.start.min(b.span.start),
                end: a.span.end.max(b.span.end),
            };
            Some(a)
        }
        (a, b) => a.or(b),
    }
}
