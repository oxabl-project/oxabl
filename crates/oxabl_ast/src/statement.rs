use crate::{
    Annotation, AssignList, ExprId, ExprList, HeaderRecordList, Identifier, JoinRecordList, NameId,
    NodeId, QueryRecordList, RunArgList, Span, StmtId, StmtList, TypeArgsId,
};

/// Preprocessor conditional block, generic over the content type.
///
/// Used as:
/// - `Statement::PreprocIf(PreprocIf<StmtList>)` — statement level
/// - `ExpressionKind::PreprocIf(PreprocIfId)` — expression level, stored in the `ExprPool`
/// - `DataType::PreprocIf(Box<PreprocIf<DataType>>)` — data type level
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PreprocIf<T> {
    pub condition: ExprId,
    pub then_branch: T,
    pub elseif_branches: Vec<(ExprId, T)>,
    pub else_branch: Option<T>,
}

// Guard against accidental growth of the AST's central enum. Expressions,
// names, child statements, `ASSIGN` pairs, `RUN` arguments and the `EXCEPT` list
// of `DISPLAY` live in `AstPools`, and the rare wide payloads
// (`DefineTempTable`, `DefineDataset`, `TriggerProcedure`, `Property`, the
// handle form of `Create`, the `REFERENCING` phrase of a database trigger) are
// boxed, so `StatementKind` fits within 72 bytes. `Method` sets that size
// (68 bytes of fields); `DefineBuffer` and `DefineParameter` come next at 66
// and 65, and `Display`, `Message` and `On` at 64. `Class` holds two 4-byte
// handles of header type arguments and still fits. A variant of 64
// bytes or less gives 64 for the whole enum. The check runs on 64-bit targets
// only. Raise the bound only when a variant must grow.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<StatementKind>() <= 72);

// The size of the `Statement` wrapper is locked (KTD4). The wrapper adds a
// `NodeId` (4 bytes), a `Span` (8 bytes) and the one-pointer `skipped_tail` on
// top of `StatementKind`, padded to alignment. Raise the bound only when the
// wrapper must grow.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<Statement>() <= 96);

// The sizes of the payloads that set the size of `StatementKind`, and of the
// elements of the flat pools, are locked. A `CREATE` of a plain buffer holds
// only an `Identifier` (12 bytes) and `On` holds an `OnKind`, so each of these
// is the size of the widest form that a statement keeps inline. The check runs
// on 64-bit targets only. Raise a bound only on purpose.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<CreateTarget>() <= 16);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<OnKind>() <= 56);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<DataType>() <= 24);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<TypeSource>() <= 24);
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<ParameterType>() <= 56);
const _: () = assert!(std::mem::size_of::<AssignPair>() <= 8);
const _: () = assert!(std::mem::size_of::<RunArgument>() <= 8);
const _: () = assert!(std::mem::size_of::<DisplayItem>() <= 8);

/// A statement in ABL — an executable unit that performs an action.
/// All statements are terminated by a period.
///
/// Wrapped by [`Statement`], which carries a parser-assigned [`NodeId`].
/// See `docs/design/ast-invariants.md` §NodeId invariants.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StatementKind {
    /// Variables
    VariableDeclaration {
        name: Identifier,
        type_source: TypeSource,
        initial_value: Option<ExprId>,
        no_undo: bool,
        /// Extent/Array, none for scalar, some(0) for dynamic
        extent: Option<u32>,
        /// The access modifier a class member declares; `None` when unwritten.
        access: Option<AccessModifier>,
        /// `STATIC` was written.
        is_static: bool,
        /// `DEFINE NEW SHARED …` — producer, visible to callees in this file.
        is_new_shared: bool,
        /// `DEFINE SHARED …` — consumer, binds an existing shared var.
        is_shared: bool,
        /// `DEFINE NEW GLOBAL SHARED …` — producer, visible session-wide.
        is_new_global_shared: bool,
    },

    /// `VAR <type> a [= x], b [= y].` — one declaration per name, sharing the
    /// type. Each child is a [`StatementKind::VariableDeclaration`] spanning
    /// `name [= initial]`. A single-name `VAR` is a plain `VariableDeclaration`.
    VariableDeclarationList(StmtList),

    /// Assignment
    Assignment { target: ExprId, value: ExprId },

    /// Expression Statement
    ExpressionStatement(ExprId),

    /// Code block
    Block(StmtList),

    /// DO block with optional loop
    Do {
        /// loop variable assignment
        loop_var: Option<Identifier>,
        /// the from start value for loops
        from: Option<ExprId>,
        /// End value for loops
        to: Option<ExprId>,
        /// Step value for loops
        by: Option<ExprId>,
        while_condition: Option<ExprId>,
        /// Whether the block runs inside a transaction (DO TRANSACTION:)
        transaction: bool,
        /// Expressions of `RETURN`/`THROW` actions in the header's `ON` phrases
        on_actions: ExprList,
        /// The records that `FOR` and `PRESELECT` of the header name.
        records: HeaderRecordList,
        body: StmtList,
    },

    /// IF statements
    If {
        condition: ExprId,
        then_branch: StmtId,
        else_branch: Option<StmtId>,
    },

    /// REPEAT block
    Repeat {
        while_condition: Option<ExprId>,
        /// Expressions of `RETURN`/`THROW` actions in the header's `ON` phrases
        on_actions: ExprList,
        /// The records that `FOR` and `PRESELECT` of the header name.
        records: HeaderRecordList,
        body: StmtList,
    },

    /// FOR EACH
    ForEach {
        buffer: Identifier,
        // Optional join to parent records
        of_relation: Option<Identifier>,
        where_clause: Option<ExprId>,
        lock_type: LockType,
        /// Expressions of `RETURN`/`THROW` actions in the header's `ON` phrases
        on_actions: ExprList,
        /// The records after the first one: `, EACH t2 ...`.
        joins: JoinRecordList,
        body: StmtList,
    },

    /// `OPEN QUERY q FOR EACH a ... [BY x] [MAX-ROWS n]`. A head that the
    /// parser does not model is [`StatementKind::Skipped`].
    OpenQuery {
        query: Identifier,
        records: QueryRecordList,
        /// The sort expressions of the `BY` and `COLLATE` clauses.
        by: ExprList,
        max_rows: Option<ExprId>,
    },

    /// FIND statement
    Find {
        find_type: FindType,
        buffer: Identifier,
        /// The table of `FIND buffer OF table`, whole: `customer` or `sports.customer`.
        of: Option<Identifier>,
        /// Key value for direct lookup (FIND Customer 1 syntax)
        key_value: Option<ExprId>,
        where_clause: Option<ExprId>,
        lock_type: LockType,
        no_error: bool,
    },

    /// Case statement
    Case {
        expression: ExprId,
        when_branches: Vec<WhenBranch>,
        otherwise: Option<StmtList>,
    },

    /// Procedures
    Procedure {
        name: Identifier,
        body: StmtList, // parameters are parsed as DEFINE PARAMTER statements
        /// An `EXTERNAL` or `IN ...` declaration: a signature with no ABL body,
        /// so its parameters are never referenced by name.
        is_prototype: bool,
        /// An `EXTERNAL` declaration: an entry point of a shared library.
        is_external: bool,
    },

    /// Define input/output params
    DefineParameter {
        direction: ParameterDirection,
        param_type: ParameterType,
    },

    /// RUN statement — executes an internal procedure or external `.p` file.
    ///
    /// Supports static names (`RUN my-proc.`), dynamic dispatch (`RUN VALUE(expr).`),
    /// `IN handle`, `PERSISTENT [SET handle]`, `ASYNCHRONOUS [SET handle] [EVENT-PROCEDURE expr]`,
    /// and `NO-ERROR`.
    Run {
        target: RunTarget,
        arguments: RunArgList,
        /// Handle for `RUN ... IN handle` (run on a persistent server).
        in_handle: Option<ExprId>,
        /// Whether `PERSISTENT` was specified.
        persistent: bool,
        /// Handle variable for `PERSISTENT SET hProc`.
        persistent_handle: Option<ExprId>,
        /// Whether `ASYNCHRONOUS` was specified.
        asynchronous: bool,
        /// Handle variable for `ASYNCHRONOUS SET hAsync`.
        async_handle: Option<ExprId>,
        /// Event procedure for `ASYNCHRONOUS ... EVENT-PROCEDURE expr`.
        event_procedure: Option<ExprId>,
        /// Whether `NO-ERROR` was specified.
        no_error: bool,
    },

    /// Include file reference at statement level: {file.i}, {file.i args}
    IncludeReference {
        /// Raw content between braces (trimmed), e.g. "file.i" or "file.i arg1 arg2".
        path_and_args: NameId,
        span: Span,
    },

    /// Include positional argument reference at statement level: {0}, {1}, {2}
    IncludeArgReference { index: i32, span: Span },

    /// Leave statement - exist innermost loop
    /// DISPLAY statement — outputs field/variable values to the screen or a frame.
    ///
    /// Each item is an expression with an optional per-item WHEN condition.
    /// The EXCEPT clause excludes fields, and WITH FRAME names the target frame.
    Display {
        /// Optional named stream (`DISPLAY STREAM s1 ...`).
        stream_name: Option<Identifier>,
        /// Expressions to display, each with an optional WHEN condition.
        items: Vec<DisplayItem>,
        /// Fields to exclude (`DISPLAY Customer EXCEPT CustNum Customer.Name`):
        /// each is an identifier, a `table.field` access, or either with a
        /// subscript. A bare name is a field of a record in `items`.
        except: ExprList,
        /// Optional frame name (`WITH FRAME f1`).
        frame: Option<Identifier>,
        /// The operands of the color, font and pointer options of all items.
        widget_options: ExprList,
    },

    /// MESSAGE statement — displays messages to the user (console or alert box).
    ///
    /// Items are the expressions in the message body. SET/UPDATE targets are
    /// variables that receive user input (e.g., button responses).
    Message {
        /// The expressions the statement evaluates, in source order: the body,
        /// the `TITLE` of `VIEW-AS` and the window of `IN WINDOW`.
        items: ExprList,
        /// Variables bound by SET or UPDATE clauses.
        set_targets: Vec<Identifier>,
        /// Fields declared by `SET`/`UPDATE name AS type` or `name LIKE field`.
        fields: Vec<FrameField>,
    },

    /// PUT statement — writes values to a stream.
    ///
    /// Only the head is modelled: the stream and the leading value expressions.
    /// Option clauses (`AT`, `TO`, `FORMAT`, ...) and anything after them stay
    /// in [`Statement::skipped_tail`].
    Put {
        /// Optional named stream (`PUT STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Value expressions written, in source order.
        items: ExprList,
    },

    /// EXPORT statement — writes values to a stream in delimited form.
    ///
    /// Only the head is modelled: the stream, the delimiter and the leading item
    /// expressions (a record operand parses as an identifier). `EXCEPT`,
    /// `NO-LOBS` and anything after them stay in [`Statement::skipped_tail`].
    Export {
        /// Optional named stream (`EXPORT STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Optional `DELIMITER` character expression.
        delimiter: Option<ExprId>,
        /// Values or records read, in source order.
        items: ExprList,
    },

    /// IMPORT statement — reads delimited values from a stream into fields,
    /// variables or a record.
    ///
    /// Only the head is modelled: the stream, the delimiter and the targets. A
    /// `^` placeholder is dropped. `EXCEPT`, `NO-LOBS`, `NO-ERROR` and anything
    /// after them stay in [`Statement::skipped_tail`].
    Import {
        /// Optional named stream (`IMPORT STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Optional `DELIMITER` character expression.
        delimiter: Option<ExprId>,
        /// Fields, variables or records written, in source order.
        targets: ExprList,
    },

    /// PAUSE statement — suspends processing for a time or until a key is
    /// pressed.
    ///
    /// The duration and the `MESSAGE` text are modelled; `IN WINDOW` and
    /// anything the parser does not recognise stay in
    /// [`Statement::skipped_tail`].
    Pause {
        /// Optional duration in seconds (`PAUSE 5`).
        duration: Option<ExprId>,
        /// Optional `MESSAGE` text.
        message: Option<ExprId>,
    },

    /// DOWN statement — moves the cursor of a down frame forward.
    ///
    /// The stream and the line count are modelled; the frame phrase stays in
    /// [`Statement::skipped_tail`].
    Down {
        /// Optional named stream (`DOWN STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Optional number of lines.
        lines: Option<ExprId>,
    },

    /// FORM statement — lays out the fields and constants of a frame.
    ///
    /// The items of the form and of its `HEADER` / `BACKGROUND` sections are
    /// modelled as expressions, and their format options (`FORMAT`, `LABEL`,
    /// `AT`, ...) are consumed. The list ends at the first token that does not
    /// start an item; that token, `EXCEPT`, the frame phrase and anything after
    /// stay in [`Statement::skipped_tail`].
    Form {
        /// Items in source order, including `AT` and `SKIP` operands that are
        /// not literals.
        items: ExprList,
        /// The `name AS type` / `name LIKE field` items, which declare a
        /// variable rather than read one. They are not in `items`.
        fields: Vec<FrameField>,
    },

    /// UPDATE statement — displays fields and variables and lets the user
    /// change them.
    ///
    /// The targets are modelled, with their format options consumed; constants
    /// and `^` are passed over. The list ends at the first token that is not a
    /// target or an option the parser models, and the rest, the frame phrase and
    /// any `EDITING` block stay in [`Statement::skipped_tail`].
    Update {
        /// Fields, variables or records read and written, in source order.
        targets: ExprList,
        /// Non-literal expressions of the format options (`VALIDATE`, `WHEN`,
        /// `AT`, ...), read, in source order.
        options: ExprList,
        /// The `name AS type` / `name LIKE field` items, which declare a
        /// variable rather than read one. They are not in `targets`.
        fields: Vec<FrameField>,
    },

    /// SET statement — prompts for fields and variables and assigns the input.
    /// Same shape as [`StatementKind::Update`].
    Set {
        /// Fields, variables or records written, in source order.
        targets: ExprList,
        /// Non-literal expressions of the format options, read, in source order.
        options: ExprList,
        /// The `name AS type` / `name LIKE field` items, which declare a
        /// variable rather than assign one. They are not in `targets`.
        fields: Vec<FrameField>,
    },

    /// PROMPT-FOR statement — prompts for input into the screen buffer of fields
    /// and variables, without assigning it.
    ///
    /// Same shape as [`StatementKind::Update`], with an optional stream. The
    /// targets are read, not written. The list ends at the first token that is
    /// not a target or an option the parser models, and the rest, the frame
    /// phrase and any `EDITING` block stay in [`Statement::skipped_tail`].
    PromptFor {
        /// Optional named stream (`PROMPT-FOR STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Fields, variables or records named, in source order.
        targets: ExprList,
        /// Non-literal expressions of the format options, read, in source order.
        options: ExprList,
        /// The `name AS type` / `name LIKE field` items, which declare a
        /// variable rather than read one. They are not in `targets`.
        fields: Vec<FrameField>,
    },

    /// GET statement — moves a query to a record.
    ///
    /// `get_type` is never [`FindType::Unique`]. The query is a static query
    /// name or a handle expression.
    Get {
        get_type: FindType,
        query: ExprId,
        /// The lock phrase, when written.
        lock: Option<LockType>,
        no_wait: bool,
    },

    /// CLOSE QUERY and CLOSE STORED-PROCEDURE statements.
    ///
    /// `target` is a static query or stored procedure name, or a handle
    /// expression. `status` (`field = PROC-STATUS`, written) and `handle`
    /// (`WHERE PROC-HANDLE = field`, read) are set only for a stored procedure.
    Close {
        kind: CloseKind,
        target: ExprId,
        status: Option<ExprId>,
        handle: Option<ExprId>,
    },

    /// REPOSITION statement — moves a query to a row or a record.
    ///
    /// `query` is a static query name or a handle expression. The operands are
    /// the row number, the `ROWID` or `RECID` expressions, or the `FORWARD` and
    /// `BACKWARD` count, in source order; the keywords are not modelled.
    Reposition {
        query: ExprId,
        operands: ExprList,
        no_error: bool,
    },

    /// CLEAR statement — clears the fields of a frame.
    ///
    /// `ALL` and `NO-PAUSE` are not modelled.
    Clear {
        /// The frame of `CLEAR FRAME f`. `None` for the default frame.
        frame: Option<Identifier>,
    },

    /// ACCUMULATE statement — accumulates aggregate values of an expression.
    ///
    /// `ACCUMULATE expression (aggregate [BY break-group]...)`. The aggregate
    /// keywords are not modelled. An expression that is neither a single name
    /// nor an expression that ends before the parenthesis leaves the statement
    /// [`StatementKind::Skipped`].
    Accumulate {
        expression: ExprId,
        /// The `BY` break groups, in source order.
        breaks: ExprList,
    },

    /// COLOR statement — sets the terminal colors of fields.
    ///
    /// `COLOR [STREAM s] {DISPLAY | PROMPT} color [PROMPT color] [field]...`.
    /// The color words are not symbols and are dropped; a `VALUE(expression)`
    /// color is kept. The frame phrase stays in [`Statement::skipped_tail`].
    Color {
        stream_name: Option<Identifier>,
        /// The `VALUE(...)` colors, then the fields, in source order.
        items: ExprList,
    },

    /// A statement whose only symbols are a stream and values: `GET-KEY-VALUE`,
    /// `PUT-KEY-VALUE`, `STATUS`, `SEEK`, `PAGE` and `READKEY`. The option words
    /// are not kept. `IN WINDOW` and `NO-ERROR` stay in
    /// [`Statement::skipped_tail`].
    Operands {
        stream_name: Option<Identifier>,
        /// The values that the statement reads, in source order.
        reads: ExprList,
        /// The `VALUE` target of `GET-KEY-VALUE`.
        write: Option<ExprId>,
    },

    /// COPY-LOB statement — copies a large object between a file, a variable or
    /// a field.
    ///
    /// `COPY-LOB [FROM] [FILE | OBJECT] source [STARTING AT n] [FOR n] TO
    /// [FILE | OBJECT] target [OVERLAY AT n [TRIM] | APPEND] [CONVERT ...]
    /// [NO-ERROR]`. A form whose source or target does not parse leaves the
    /// statement [`StatementKind::Skipped`].
    CopyLob {
        source: ExprId,
        /// `FILE` was written before the source: it names a file.
        source_file: bool,
        target: ExprId,
        /// `FILE` was written before the target: it names a file, which is
        /// written, and the target expression is read.
        target_file: bool,
        /// The expressions of `STARTING AT`, `FOR`, `OVERLAY AT` and the code
        /// pages, in source order.
        options: ExprList,
        no_error: bool,
    },

    /// APPLY statement — sends an event to a widget or procedure.
    ///
    /// The event and target expressions are modelled; a target that is not an
    /// expression (`FRAME f`, `BROWSE b`) stays in [`Statement::skipped_tail`].
    Apply {
        /// The event, usually a string literal. `None` only when it does not parse.
        event: Option<ExprId>,
        /// The `TO` target.
        target: Option<ExprId>,
    },

    /// WAIT-FOR statement — blocks until an event occurs on a widget.
    ///
    /// The widgets of each `OF` list are modelled; event names are not symbols
    /// and are dropped. `FRAME f`, `FOCUS`, `PAUSE` and a form without `OF`
    /// stay in [`Statement::skipped_tail`].
    WaitFor {
        /// Widgets and handles waited on, in source order.
        widgets: ExprList,
    },

    /// ENABLE statement — enables widgets for input.
    ///
    /// The widgets (fields, variables, buttons, ...) are modelled with their
    /// format options consumed. `ALL`, the frame phrase and anything the parser
    /// does not recognise stay in [`Statement::skipped_tail`].
    Enable {
        /// Widgets named, in source order.
        items: ExprList,
    },

    /// DISABLE statement — disables widgets for input. Same shape as
    /// [`StatementKind::Enable`]; `DISABLE TRIGGERS` is not this statement.
    Disable {
        /// Widgets named, in source order.
        items: ExprList,
    },

    /// HIDE statement — hides widgets.
    ///
    /// The stream and the widgets named are modelled. `FRAME f`, `MESSAGE`,
    /// `ALL`, `IN FRAME f`, `IN WINDOW w` and `NO-PAUSE` stay in
    /// [`Statement::skipped_tail`].
    Hide {
        /// Optional named stream (`HIDE STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Widgets named, in source order.
        items: ExprList,
    },

    /// VIEW statement — shows widgets. Same shape as [`StatementKind::Hide`].
    View {
        /// Optional named stream (`VIEW STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Widgets named, in source order.
        items: ExprList,
    },

    /// UP statement — moves the cursor of a down frame back. Same shape as
    /// [`StatementKind::Down`].
    Up {
        /// Optional named stream (`UP STREAM s ...`).
        stream_name: Option<Identifier>,
        /// Optional number of lines.
        lines: Option<ExprId>,
    },

    /// DEFINE TEMP-TABLE statement.
    ///
    /// ```abl
    /// DEFINE TEMP-TABLE ttCustomer NO-UNDO
    ///     FIELD CustNum AS INTEGER
    ///     FIELD Name AS CHARACTER
    ///     INDEX idx1 IS PRIMARY UNIQUE CustNum.
    /// ```
    DefineTempTable(Box<TempTableDef>),

    /// DEFINE BUFFER statement.
    ///
    /// `DEFINE BUFFER bCust FOR Customer.`
    /// `DEFINE BUFFER bTT FOR TEMP-TABLE ttCustomer.`
    DefineBuffer {
        /// Buffer name.
        name: Identifier,
        /// The target table or temp-table.
        target: BufferTarget,
        /// Whether PRESELECT was specified.
        preselect: bool,
        /// Optional label for error messages.
        label: Option<Box<str>>,
        /// The access modifier a class member declares; `None` when unwritten.
        access: Option<AccessModifier>,
        /// `STATIC` was written.
        is_static: bool,
        /// XML and serialization options (NAMESPACE-URI, SERIALIZE-NAME, etc.);
        /// `None` when none is written.
        xml_options: Option<Box<XmlSerializeOptions>>,
        /// `DEFINE NEW SHARED …` — producer, visible to callees in this file.
        is_new_shared: bool,
        /// `DEFINE SHARED …` — consumer, binds an existing shared buffer.
        is_shared: bool,
        /// `DEFINE NEW GLOBAL SHARED …` — producer, visible session-wide.
        is_new_global_shared: bool,
    },

    /// CATCH block within a DO/REPEAT/FOR block.
    ///
    /// ```abl
    /// CATCH e AS Progress.Lang.Error:
    ///     MESSAGE e:GetMessage(1).
    /// END CATCH.
    /// ```
    Catch {
        /// The error variable name.
        error_var: Identifier,
        /// The error class type (e.g., "Progress.Lang.Error").
        error_type: String,
        /// Statements in the CATCH body.
        body: StmtList,
    },

    /// FINALLY block within a DO/REPEAT/FOR block.
    ///
    /// ```abl
    /// FINALLY:
    ///     cleanup().
    /// END FINALLY.
    /// ```
    Finally {
        /// Statements in the FINALLY body.
        body: StmtList,
    },

    /// UNDO/THROW statement.
    ///
    /// `UNDO, THROW NEW Progress.Lang.AppError("msg").`
    Throw(ExprId),

    /// ASSIGN statement — multi-target assignment.
    ///
    /// `ASSIGN x = 1 y = 2 z = "hello".`
    Assign {
        /// One or more target = value pairs, stored in the [`StmtPool`](crate::StmtPool).
        assignments: AssignList,
    },

    /// FUNCTION definition.
    ///
    /// `FUNCTION name RETURNS type (params): body END FUNCTION.`
    Function {
        /// Function name.
        name: Identifier,
        /// Return data type.
        return_type: DataType,
        /// Function body statements (parameters are parsed as DEFINE PARAMETER).
        body: StmtList,
        /// The parameters of a `FORWARD`, `IN` or `MAP TO` prototype, which has
        /// no body to hold them. Empty for a definition, whose parameters lead
        /// its body.
        prototype_parameters: StmtList,
    },

    /// CLASS definition.
    ///
    /// ```text
    /// CLASS MyApp.CustomerService INHERITS BaseService IMPLEMENTS IService:
    ///   /* body */
    /// END CLASS.
    /// ```
    Class {
        /// Fully qualified class name (e.g., "MyApp.CustomerService").
        name: Identifier,
        /// Parent class name, if any.
        inherits: Option<Identifier>,
        /// Implemented interfaces.
        implements: Vec<Identifier>,
        /// Whether ABSTRACT was specified.
        is_abstract: bool,
        /// Whether FINAL was specified.
        is_final: bool,
        /// Whether `USE-WIDGET-POOL` was specified.
        use_widget_pool: bool,
        /// The names between the angle brackets of the declaration (`T` in
        /// `CLASS G<T AS Progress.Lang.Object>`). The arguments of a parameter
        /// are the classes of its constraint. OpenEdge 12.8.9 refuses the
        /// form.
        type_parameters: Option<TypeArgsId>,
        /// The class names between the angle brackets that follow the
        /// supertypes (`Target` in `INHERITS G<Target>`), in the order written
        /// and with the nesting of the source. The names of `inherits` and
        /// `implements` stay bare.
        supertype_arguments: Option<TypeArgsId>,
        /// Class body statements (methods, properties, variables, constructors).
        body: StmtList,
    },

    /// METHOD definition inside a CLASS.
    ///
    /// `METHOD PUBLIC VOID DoSomething(INPUT x AS INTEGER): body END METHOD.`
    Method {
        /// Access modifier.
        access: AccessModifier,
        /// Whether STATIC was specified.
        is_static: bool,
        /// Whether ABSTRACT was specified (no body).
        is_abstract: bool,
        /// Whether OVERRIDE was specified.
        is_override: bool,
        /// Whether FINAL was specified.
        is_final: bool,
        /// Return type (None = VOID).
        return_type: Option<DataType>,
        /// `EXTENT [n]` after the return type; `None` for a scalar.
        extent: Option<ParameterExtent>,
        /// Method name.
        name: Identifier,
        /// Parameters (reuses DefineParameter Statement variant).
        parameters: StmtList,
        /// Method body (empty list if abstract).
        body: StmtList,
    },

    /// DEFINE PROPERTY inside a CLASS.
    ///
    /// ```text
    /// DEFINE PUBLIC PROPERTY Name AS CHARACTER NO-UNDO
    ///     GET.
    ///     SET.
    /// ```
    Property(Box<PropertyDef>),

    /// CONSTRUCTOR definition inside a CLASS.
    ///
    /// `CONSTRUCTOR PUBLIC MyClass(INPUT x AS INTEGER): body END CONSTRUCTOR.`
    Constructor {
        /// Access modifier.
        access: AccessModifier,
        /// `CONSTRUCTOR STATIC`: the static constructor of the class.
        is_static: bool,
        /// Parameters (reuses DefineParameter Statement variant).
        parameters: StmtList,
        /// Constructor body.
        body: StmtList,
    },

    /// DESTRUCTOR definition inside a CLASS.
    ///
    /// `DESTRUCTOR PUBLIC MyClass(): body END DESTRUCTOR.`
    Destructor {
        /// Destructor body.
        body: StmtList,
    },

    /// INTERFACE definition.
    ///
    /// `INTERFACE IService: METHOD PUBLIC VOID Run(). END INTERFACE.`
    Interface {
        /// Interface name.
        name: Identifier,
        /// Interfaces this interface inherits from.
        inherits: Vec<Identifier>,
        /// The names between the angle brackets of the declaration, as for
        /// [`StatementKind::Class`].
        type_parameters: Option<TypeArgsId>,
        /// The class names between the angle brackets that follow the
        /// inherited interfaces, as for [`StatementKind::Class`].
        supertype_arguments: Option<TypeArgsId>,
        /// Interface body (method signatures, property signatures).
        body: StmtList,
    },

    /// USING statement for class imports.
    ///
    /// `USING MyApp.Services.*.`
    /// `USING Progress.Lang.Object.`
    Using {
        /// Identity of the named import, so workspace resolution can record it
        /// as a reference entry (`docs/design/ast-invariants.md` §2).
        id: NodeId,
        /// Type name or wildcard path (e.g., "MyApp.Services.*").
        type_name: String,
        /// Byte extent of `type_name` itself — not of the enclosing statement,
        /// which carries its own span on the [`Statement`] wrapper.
        name_span: Span,
        /// Where the AVM should load the imported type from.
        source: UsingSource,
    },

    /// CREATE statement — record creation or dynamic object creation.
    Create {
        target: CreateTarget,
        no_error: bool,
    },

    /// DELETE buffer-name [NO-ERROR] — a record delete.
    ///
    /// Handle deletes are [`Self::DeleteObject`]; pool deletes are
    /// [`Self::DeleteWidgetPool`].
    Delete { buffer: Identifier, no_error: bool },

    /// `DELETE OBJECT | PROCEDURE | WIDGET | SERVER <expression> [NO-ERROR].` —
    /// destroy an object or handle.
    ///
    /// Its own variant rather than a spelling of [`Self::Delete`] because the
    /// operand is an **expression**, not a name: `DELETE OBJECT ttbl:HANDLE.` and
    /// `DELETE OBJECT hArray[i].` are both ordinary ABL, and neither fits an
    /// `Identifier`. That is why the parser used to skip the whole statement, which
    /// cost every name it passed over a real reference — a handle deleted and never
    /// read again looked touched-by-something-unmodelled rather than dead.
    DeleteObject {
        kind: DeleteObjectKind,
        /// The object being destroyed. Resolved like any other expression, so the
        /// handle it names is credited a read.
        target: ExprId,
        /// Further handles of `DELETE WIDGET h1 h2 ...`; empty for every other form.
        extra_targets: ExprList,
        no_error: bool,
    },

    /// `DELETE WIDGET-POOL [pool-name] [NO-ERROR].`
    ///
    /// `name` is `None` for the unnamed pool.
    DeleteWidgetPool {
        name: Option<ExprId>,
        no_error: bool,
    },

    /// `CREATE WIDGET-POOL [pool-name] [PERSISTENT] [NO-ERROR].`
    ///
    /// `name` is `None` for the unnamed pool.
    CreateWidgetPool {
        name: Option<ExprId>,
        persistent: bool,
        no_error: bool,
    },

    /// RELEASE buffer-name [NO-ERROR] — a record release.
    Release { buffer: Identifier, no_error: bool },

    /// `RELEASE OBJECT com-handle [NO-ERROR].` — release a COM object.
    ReleaseObject { target: ExprId, no_error: bool },

    /// VALIDATE buffer-name [NO-ERROR].
    Validate { buffer: Identifier, no_error: bool },

    /// BUFFER-COPY source TO target [ASSIGN field = expr ...] [NO-ERROR].
    BufferCopy {
        source: Identifier,
        target: Identifier,
        assignments: AssignList,
        no_error: bool,
    },

    /// BUFFER-COMPARE source TO target [SAVE RESULT IN lvar] [NO-ERROR].
    BufferCompare {
        source: Identifier,
        target: Identifier,
        result_var: Option<Identifier>,
        no_error: bool,
    },

    /// Preprocessor conditional: &IF cond &THEN stmts [&ELSEIF ...] [&ELSE stmts] &ENDIF
    PreprocIf(PreprocIf<StmtList>),

    /// &SCOPED-DEFINE name value / &GLOBAL-DEFINE name value
    PreprocDefine {
        name: Identifier,
        /// Byte offsets into source for the define value (not a String allocation).
        value_span: Option<Span>,
        is_global: bool,
    },

    /// &UNDEFINE name
    PreprocUndefine { name: Identifier },

    /// &MESSAGE expression
    PreprocMessage { expression: ExprId },

    /// DEFINE STREAM stream-name.
    DefineStream { name: Identifier },

    /// DEFINE FRAME frame-name ... .
    /// Simplified: captures name and raw span of unparsed content for formatter round-tripping.
    DefineFrame {
        name: Identifier,
        raw_span: Span,
        /// The `name AS type` / `name LIKE field` items of the frame.
        fields: Vec<FrameField>,
    },

    /// DEFINE BUTTON / BROWSE / RECTANGLE / IMAGE / MENU / SUB-MENU — a static
    /// widget definition. Only the widget name is modelled; the rest of the
    /// statement stays in [`Statement::skipped_tail`].
    DefineWidget { name: Identifier },

    /// DEFINE DATASET statement.
    ///
    /// ```abl
    /// DEFINE DATASET dsPerson FOR ttPerson, ttAddress
    ///     DATA-RELATION drPersonAddr FOR ttPerson, ttAddress
    ///     RELATION-FIELDS (personId, personId).
    /// ```
    DefineDataset(Box<DatasetDef>),

    /// DEFINE DATA-SOURCE statement.
    ///
    /// `DEFINE DATA-SOURCE dsCustomer FOR Customer.`
    DefineDataSource {
        name: Identifier,
        access: Option<AccessModifier>,
        is_static: bool,
        query: Option<Identifier>,
        source_buffers: Vec<DataSourceBuffer>,
    },

    /// PUBLISH event-name [FROM publisher-handle] [(args...)].
    Publish {
        /// Event name — string literal or character expression.
        event_name: ExprId,
        /// Optional FROM publisher-handle.
        from_handle: Option<ExprId>,
        /// Arguments passed to subscribers (reuses RunArgument).
        arguments: RunArgList,
    },

    /// `SUBSCRIBE [PROCEDURE subscriber-handle] [TO] event-name {IN handle | ANYWHERE}`
    ///   [RUN-PROCEDURE handler-name] [NO-ERROR].
    Subscribe {
        /// Optional PROCEDURE subscriber-handle.
        subscriber: Option<ExprId>,
        /// Event name — string literal or character expression.
        event_name: ExprId,
        /// IN publisher-handle or ANYWHERE (required).
        target: SubscribeTarget,
        /// Optional RUN-PROCEDURE handler name.
        run_procedure: Option<Identifier>,
        /// Whether NO-ERROR was specified.
        no_error: bool,
    },

    /// `UNSUBSCRIBE [PROCEDURE subscriber-handle] [TO] {event-name | ALL} [IN publisher-handle].`
    Unsubscribe {
        /// Optional PROCEDURE subscriber-handle.
        subscriber: Option<ExprId>,
        /// Event name, or None if ALL was specified.
        event_name: Option<ExprId>,
        /// Optional IN publisher-handle.
        in_handle: Option<ExprId>,
    },

    /// `DEFINE [access] [STATIC] [ABSTRACT] [OVERRIDE] EVENT event-name [SIGNATURE] VOID
    /// (params...).` or `... EVENT event-name DELEGATE [CLASS] type-name.`
    DefineEvent {
        /// Access modifier (defaults to PUBLIC).
        access: AccessModifier,
        /// Whether STATIC was specified.
        is_static: bool,
        /// Whether ABSTRACT was specified.
        is_abstract: bool,
        /// Whether OVERRIDE was specified.
        is_override: bool,
        /// Event name.
        name: Identifier,
        /// The type of a `DELEGATE` event, which has no parameters.
        delegate: Option<Identifier>,
        /// Signature parameters (`DefineParameter` statements).
        parameters: StmtList,
    },

    /// INPUT/OUTPUT/INPUT-OUTPUT stream I/O statement.
    StreamIo {
        direction: StreamDirection,
        stream_name: Option<Identifier>,
        operation: StreamOperation,
    },

    /// ON trigger statement -- event handlers for UI, database, and key events.
    ///
    /// ```abl
    /// ON CHOOSE OF btnOk IN FRAME f1 DO: /* ... */ END.
    /// ON WRITE OF Customer NEW BUFFER bNew OLD BUFFER bOld DO: /* ... */ END.
    /// ON F1 HELP.
    /// ```
    On { kind: OnKind },

    /// TRIGGER PROCEDURE FOR event OF table [NEW/OLD clauses].
    ///
    /// Declares a schema trigger -- always the first statement in a trigger procedure file.
    ///
    /// ```abl
    /// TRIGGER PROCEDURE FOR WRITE OF Customer
    ///     NEW BUFFER bNew OLD BUFFER bOld.
    /// ```
    TriggerProcedure(Box<TriggerProcedureDef>),

    /// Leave statement - exit innermost loop, optionally naming the target label
    Leave(Option<String>),

    /// Next statement - skip to next iteration, optionally naming the target label
    Next(Option<String>),

    /// Return statement with an optional return value expression.
    Return(Option<ExprId>),

    /// Empty (just a period)
    Empty,

    /// A statement form the parser *recognizes* but does not model: the
    /// dispatch site matched a leading keyword and then skipped the statement's
    /// tokens wholesale (`PUT`, `UPDATE`, `ENABLE`, `EXPORT`, embedded SQL, …).
    ///
    /// Distinct from [`Self::Empty`], which means error recovery or a genuinely
    /// empty statement. The distinction matters because these forms carry real
    /// variable traffic in both directions, and consumers that reason about
    /// whether a variable was touched must not read a `Skipped` node as "nothing
    /// happened here".
    ///
    /// `names` holds the identifier-shaped tokens the skip passed over, filtered
    /// lexically: the dispatch keyword itself is dropped, as is any token
    /// byte-adjacent to a preceding `.`, `:`, or `/` (so `table.field` keeps only
    /// `table`, and a path like `/usr/tmp/log.txt` keeps nothing). The filter is
    /// deliberately broad — ABL lexes a variable named `value` as a keyword kind,
    /// so option keywords are kept as candidate names and the semantic pass's
    /// non-diagnostic lookup is the real filter. Over-inclusion can only silence
    /// a diagnostic, never invent one. Under a loaded schema, a name that is a
    /// schema table and nothing local also gives the file a dependency on that
    /// table, so an over-inclusive name can add a dependency edge.
    ///
    /// `may_reference_tables` is a narrow marker, `false` for every ordinary
    /// unmodelled form. `true` means the form is one whose grammar names a table
    /// or temp-table (`DEFINE QUERY`, `OPEN QUERY`, `EMPTY TEMP-TABLE`), so the
    /// semantic pass should additionally offer `names` to the buffer/table
    /// namespaces as read candidates. It is a request for a conservative extra
    /// lookup, not an assertion that any particular name *is* a table — the same
    /// silent-on-miss resolution applies, so an over-inclusive candidate can only
    /// silence a diagnostic, never invent one.
    ///
    /// The statement's full extent is [`Statement::span`]; no companion
    /// `raw_span` is needed.
    Skipped {
        names: Vec<Identifier>,
        may_reference_tables: bool,
        /// The first two words of the statement, which tell its form.
        lead: [Lead; 2],
    },

    /// An annotation: `@Name.` or `@Name(attr="value").`
    ///
    /// Standalone, not attached to the statement it precedes; use
    /// [`associate_annotations`](crate::associate_annotations) to pair them.
    Annotation(Annotation),

    /// A labeled block: `LABEL: DO: ... END.` or `LABEL: REPEAT: ... END.`
    /// The label can be referenced by LEAVE and NEXT statements.
    Label { name: String, body: StmtId },
}

/// Source clause attached to a [`StatementKind::Using`] import.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum UsingSource {
    /// No `FROM` clause was written.
    #[default]
    Unspecified,
    /// `FROM PROPATH` — resolve against configured source paths.
    Propath,
    /// `FROM ASSEMBLY` — the type is supplied by a .NET assembly, outside the
    /// source workspace index.
    Assembly,
}

/// A statement in ABL paired with its parser-assigned [`NodeId`].
///
/// `PartialEq` is implemented manually to ignore the `id` field, so
/// structural value-equality in tests continues to work unchanged — tests can
/// hand-construct `Statement` values via [`Statement::new`] (which defaults
/// `id` to [`NodeId::DUMMY`]) or compare directly against a [`StatementKind`]
/// value (the impl short-circuits through the wrapper).
///
/// See `docs/design/ast-invariants.md` §NodeId invariants.
#[derive(Debug, Clone, Eq)]
pub struct Statement {
    pub id: NodeId,
    pub kind: StatementKind,
    /// Full byte extent of this statement in source, including its trailing
    /// `.`/`:`. Defaults to [`Span::DUMMY`] on hand-constructed nodes; the
    /// parser stamps a real span. Excluded from `PartialEq`
    /// (`docs/design/ast-invariants.md` §1).
    pub span: Span,
    /// Identifier-shaped tokens of a trailing range the parser skipped without
    /// modelling, on a statement that is itself modelled (`DISPLAY ... WITH
    /// FRAME f TITLE x`, `RETURN ERROR msg`, the `VIEW-AS` tail of a `DEFINE
    /// VARIABLE`, ...). `None` when nothing was skipped or the range held no
    /// identifier. [`StatementKind::Skipped`] is the equivalent for a statement
    /// that is skipped whole.
    ///
    /// Filtered lexically, exactly as [`StatementKind::Skipped::names`] is, and
    /// meant only for the semantic pass's best-effort lookup: a name here can
    /// silence a diagnostic, never raise one. Excluded from `PartialEq`.
    pub skipped_tail: Option<Box<SkippedTail>>,
}

/// The identifiers of a [`Statement::skipped_tail`]. A named struct so the field
/// is one pointer wide: `Statement` is the element type of every block body.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SkippedTail {
    pub names: Vec<Identifier>,
    /// The bytes of the skipped range, from its first token to its last; the
    /// source of the tail, for a rule that lexes it.
    pub span: Span,
    /// Ranges the parser read and dropped (a `FIELDS` or `EXCEPT` list, an
    /// expression it did not keep): names in them are not sites. They are
    /// not harvested into `names`.
    pub dropped: Vec<Span>,
}

impl Statement {
    /// Construct a `Statement` with `id` set to [`NodeId::DUMMY`] and `span`
    /// set to [`Span::DUMMY`].
    ///
    /// Intended for hand-constructed AST in tests. The parser always assigns
    /// a real NodeId and span via [`Statement::with_id`].
    #[inline]
    pub fn new(kind: StatementKind) -> Self {
        Statement {
            id: NodeId::DUMMY,
            kind,
            span: Span::DUMMY,
            skipped_tail: None,
        }
    }

    /// Construct a `Statement` with an explicit `NodeId` and `span`.
    ///
    /// Used by the parser; external callers should prefer [`Statement::new`].
    #[inline]
    pub fn with_id(id: NodeId, span: Span, kind: StatementKind) -> Self {
        Statement {
            id,
            kind,
            span,
            skipped_tail: None,
        }
    }
}

impl PartialEq for Statement {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.kind == other.kind
    }
}

impl PartialEq<StatementKind> for Statement {
    #[inline]
    fn eq(&self, other: &StatementKind) -> bool {
        &self.kind == other
    }
}

impl PartialEq<Statement> for StatementKind {
    #[inline]
    fn eq(&self, other: &Statement) -> bool {
        self == &other.kind
    }
}

impl From<StatementKind> for Statement {
    #[inline]
    fn from(kind: StatementKind) -> Self {
        Statement::new(kind)
    }
}

/// Access modifier for OO-ABL members.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AccessModifier {
    Public,
    Private,
    Protected,
    PackagePrivate,
    PackageProtected,
}

/// A class name between the angle brackets of a generic type: `pkg.Thing` in
/// `List<pkg.Thing>`.
///
/// Only class-shaped arguments are kept. A built-in type such as `INT64` names
/// no class and is dropped.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeArgument {
    /// The class name as written, possibly dotted.
    pub name: Identifier,
    /// The arguments of this argument: `List<Thing>` in `Map<Key, List<Thing>>`.
    pub arguments: TypeArguments,
}

/// The class names between the angle brackets of a generic type.
///
/// A newtype so that a pool can store it and a node can hold a `TypeArgsId`.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct TypeArguments(pub Vec<TypeArgument>);

/// A class name with the type arguments written after it. Boxed in
/// [`DataType::Generic`] so a generic type costs the common type no space.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GenericClass {
    /// The class name without its type arguments.
    pub class: String,
    pub arguments: TypeArguments,
}

/// ABL data types for variable declarations
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DataType {
    Integer,
    Int64,
    Decimal,
    Character,
    Logical,
    Date,
    DateTime,
    DateTimeTz,
    Handle,
    Rowid,
    Recid,
    Raw,
    Memptr,
    Longchar,
    Clob,
    Blob,
    Com,
    /// Class type with fully qualified name
    Class(String),
    /// Generic class type, `List<pkg.Thing>`. A class written with no type
    /// arguments is a [`DataType::Class`].
    Generic(Box<GenericClass>),
    /// Conditional data type: &IF DEFINED(x) &THEN INTEGER &ELSE CHARACTER &ENDIF
    /// The else_branch is semantically required (parser enforces this).
    PreprocIf(Box<PreprocIf<DataType>>),
}

impl DataType {
    /// The class name of a class type, with any type arguments left off.
    pub fn class_name(&self) -> Option<&str> {
        match self {
            DataType::Class(name) => Some(name),
            DataType::Generic(generic) => Some(&generic.class),
            _ => None,
        }
    }
}

/// ABL Record Lock Types
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LockType {
    NoLock,
    ShareLock,
    ExclusiveLock,
}

/// What a CLOSE statement closes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CloseKind {
    Query,
    StoredProcedure,
}

/// ABL Find Type
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FindType {
    First,
    Last,
    Next,
    Prev,
    Current,
    Unique, // No qualifier
}

/// A single WHEN branch in a CASE statement.
///
/// Supports multiple match values via `WHEN "a" OR WHEN "b"` syntax.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WhenBranch {
    /// One or more values to match against the CASE expression.
    pub values: ExprList,
    /// Statements to execute when a value matches.
    pub body: StmtList,
}

/// Direction qualifier for a procedure parameter (INPUT, OUTPUT, or INPUT-OUTPUT).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParameterDirection {
    /// Parameter is passed into the procedure.
    Input,
    /// Parameter is returned from the procedure.
    Output,
    /// Parameter is both passed in and returned.
    InputOutput,
    /// Return value parameter (DEFINE RETURN PARAMETER).
    Return,
}

/// Target of a RUN statement -- either a static procedure name or a dynamic expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RunTarget {
    /// Static procedure name, e.g. `RUN my-proc.p` or `RUN "file.p"`.
    Literal {
        /// Identity of the named target, so workspace resolution can record it
        /// as a reference entry (`docs/design/ast-invariants.md` §2).
        id: NodeId,
        /// The target as written, with any surrounding quotes stripped.
        name: NameId,
        /// Byte extent of the target as written. For a quoted target the span
        /// **includes** the quotes even though `name` excludes them, so a
        /// diagnostic underlines the whole literal as it appears in source.
        name_span: Span,
    },
    /// Dynamic target via `RUN VALUE(expr)`.
    Dynamic(ExprId),
}

impl RunTarget {
    /// Construct a [`RunTarget::Literal`] with `id` set to [`NodeId::DUMMY`] and
    /// `name_span` set to [`Span::DUMMY`].
    ///
    /// Intended for hand-constructed AST in tests, mirroring
    /// [`Statement::new`]; the parser always allocates a real id and records
    /// the name's own span.
    #[inline]
    pub fn literal(name: NameId) -> Self {
        RunTarget::Literal {
            id: NodeId::DUMMY,
            name,
            name_span: Span::DUMMY,
        }
    }

    /// The interned name of the statically named target (read its text with
    /// `AstPools::name`), or `None` for a `RUN VALUE(...)` target.
    #[inline]
    pub fn literal_name(&self) -> Option<NameId> {
        match self {
            RunTarget::Literal { name, .. } => Some(*name),
            RunTarget::Dynamic(_) => None,
        }
    }
}

/// A single argument passed to a RUN statement, with its [`ParameterDirection`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RunArgument {
    pub direction: ParameterDirection,
    pub expression: ExprId,
}

/// A single item in a DISPLAY statement.
///
/// Each display item is an expression with an optional WHEN condition
/// that controls whether it is displayed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DisplayItem {
    /// The expression to display.
    pub expression: ExprId,
    /// Optional `WHEN condition` — controls whether this item is displayed.
    pub when_condition: Option<ExprId>,
}

/// Source of a type specification — either explicit (`AS type`) or inherited (`LIKE field`).
///
/// Used in variable declarations, parameter declarations, and temp-table field definitions.
/// For temp-table fields, the enclosing [`TempTableField`] carries the `validate` flag
/// separately (VALIDATE is not valid on DEFINE VARIABLE or DEFINE PARAMETER LIKE).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeSource {
    /// Explicit type: `... AS INTEGER` or `... AS CLASS Foo`
    Explicit(DataType),
    /// Inherited type: `... LIKE Customer.CustNum`
    Like { source: Identifier },
}

/// A frame field that a FORM or DEFINE FRAME item declares as a variable:
/// `name AS type` or `name LIKE field`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FrameField {
    pub name: Identifier,
    pub type_source: TypeSource,
}

/// A field definition in a DEFINE TEMP-TABLE statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TempTableField {
    /// Field name.
    pub name: Identifier,
    /// Type source — either explicit (AS type) or inherited (LIKE field).
    pub type_source: TypeSource,
    /// Whether to inherit validation rules from the source field (`LIKE field VALIDATE`).
    /// Only meaningful when `type_source` is [`TypeSource::Like`]; always `false` otherwise.
    pub validate: bool,
    /// Optional initial value(s). Scalar fields have one element; array fields may have multiple.
    pub initial_value: Option<ExprList>,
    /// Extent/array size. None for scalar, Some(0) for dynamic extent.
    pub extent: Option<u32>,
    /// The whole definition, from `FIELD` to its last option. Defaults to
    /// [`Span::DUMMY`] on hand-constructed nodes.
    pub span: Span,
}

/// A USE-INDEX clause in a DEFINE TEMP-TABLE LIKE statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UseIndex {
    pub name: Identifier,
    pub as_primary: bool,
}

/// An index definition in a DEFINE TEMP-TABLE statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TempTableIndex {
    /// Index name.
    pub name: Identifier,
    /// Whether this is a PRIMARY index.
    pub is_primary: bool,
    /// Whether this index enforces UNIQUE values.
    pub is_unique: bool,
    /// Whether this is a WORD-INDEX.
    pub is_word_index: bool,
    /// Fields in this index with optional sort direction.
    pub fields: Vec<IndexField>,
}

/// A field in an index definition with optional sort direction.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexField {
    pub name: Identifier,
    /// Explicit sort direction. None means inherit from previous field (or ASCENDING by default).
    pub direction: Option<SortDirection>,
}

/// Sort direction for index fields.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SortDirection {
    Ascending,
    Descending,
}

/// Direction for stream I/O statements.
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum StreamDirection {
    Input,
    Output,
    InputOutput,
}

/// An unquoted file name in a stream I/O `TO`/`FROM` phrase, such as
/// `OUTPUT TO report.txt.`. ABL reads a bare name there as a literal file name,
/// not as an expression, so it stays out of the expression tree: the parts of
/// `report.txt` must not resolve as a table named `report` or its field `txt`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileName {
    /// Byte extent of the name as written, without the statement terminator.
    pub span: Span,
    /// The name as written, e.g. `data/out.d`.
    pub name: String,
}

/// Target of a stream I/O `TO`/`FROM` phrase.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StreamTarget {
    /// An expression target: `VALUE(expr)`, a string literal, a preprocessor
    /// reference, or a keyword target such as `TERMINAL`, `PRINTER`,
    /// `CLIPBOARD` or `OS-DIR(...)`.
    Expression(ExprId),
    /// A bare, unquoted file name.
    FileName(FileName),
}

impl StreamTarget {
    /// The expression this target holds, or `None` for a bare file name.
    pub fn expression(&self) -> Option<ExprId> {
        match self {
            StreamTarget::Expression(e) => Some(*e),
            StreamTarget::FileName(_) => None,
        }
    }
}

/// Operation for stream I/O statements.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum StreamOperation {
    From(StreamTarget),
    To {
        target: StreamTarget,
        append: bool,
    },
    /// The program of the command line. The words after it are text.
    Through(StreamTarget),
    Close,
}

/// Target of a DEFINE BUFFER statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BufferTarget {
    /// Buffer for a database table: `FOR Customer`
    Table(Identifier),
    /// Buffer for a temp-table: `FOR TEMP-TABLE ttCustomer`
    TempTable(Identifier),
}

/// A single target = value pair in an ASSIGN statement.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AssignPair {
    /// The assignment target (variable or field reference).
    pub target: ExprId,
    /// The value to assign.
    pub value: ExprId,
}

/// The payload of [`StatementKind::DefineTempTable`], boxed so that the rare
/// definition does not set the size of every statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TempTableDef {
    /// Table name.
    pub name: Identifier,
    /// Whether NO-UNDO was specified.
    pub no_undo: bool,
    /// Table to inherit structure from (`LIKE table-name`).
    pub like_table: Option<Identifier>,
    /// Whether VALIDATE was specified with LIKE.
    pub validate: bool,
    /// The access modifier a class member declares; `None` when unwritten.
    pub access: Option<AccessModifier>,
    /// `STATIC` was written.
    pub is_static: bool,
    /// USE-INDEX clauses for LIKE.
    pub use_indexes: Vec<UseIndex>,
    /// Field definitions.
    pub fields: Vec<TempTableField>,
    /// Index definitions.
    pub indexes: Vec<TempTableIndex>,
    /// XML and serialization options (NAMESPACE-URI, SERIALIZE-NAME, etc.);
    /// `None` when none is written.
    pub xml_options: Option<Box<XmlSerializeOptions>>,
    /// `DEFINE NEW SHARED …` — producer, visible to callees in this file.
    pub is_new_shared: bool,
    /// `DEFINE SHARED …` — consumer, binds an existing shared temp-table.
    pub is_shared: bool,
    /// `DEFINE NEW GLOBAL SHARED …` — producer, visible session-wide.
    pub is_new_global_shared: bool,
}

/// The payload of [`StatementKind::DefineDataset`], boxed so that the rare
/// definition does not set the size of every statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DatasetDef {
    pub name: Identifier,
    pub access: Option<AccessModifier>,
    pub is_static: bool,
    /// `DEFINE NEW SHARED …` — producer, visible to callees in this file.
    pub is_new_shared: bool,
    /// `DEFINE SHARED …` — consumer, binds an existing shared dataset.
    pub is_shared: bool,
    /// `DEFINE NEW GLOBAL SHARED …` — producer, visible session-wide.
    pub is_new_global_shared: bool,
    pub serializable: bool,
    pub non_serializable: bool,
    /// XML and serialization options; `None` when none is written.
    pub xml_options: Option<Box<XmlSerializeOptions>>,
    pub reference_only: bool,
    pub buffers: Vec<Identifier>,
    pub data_relations: Vec<DataRelation>,
    pub parent_id_relations: Vec<ParentIdRelation>,
}

/// The payload of [`StatementKind::TriggerProcedure`], boxed so that the rare
/// statement does not set the size of every statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TriggerProcedureDef {
    /// The trigger event (CREATE, DELETE, FIND, WRITE, ASSIGN, or REPLICATION-*).
    pub event: DbTriggerEvent,
    /// The target table (or table.field for ASSIGN OF form).
    pub target: Identifier,
    /// NEW/OLD BUFFER referencing (WRITE triggers).
    pub referencing: TriggerReferencing,
    /// NEW VALUE variable definition (ASSIGN triggers, mutually exclusive with OF form).
    pub new_value: Option<TriggerAssignParam>,
    /// OLD VALUE variable definition (ASSIGN NEW VALUE form).
    pub old_value_param: Option<TriggerAssignParam>,
}

/// The payload of [`StatementKind::Property`], boxed so that a property does not
/// set the size of every statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PropertyDef {
    /// Access modifier.
    pub access: AccessModifier,
    /// Whether STATIC was specified.
    pub is_static: bool,
    /// Whether ABSTRACT was specified.
    pub is_abstract: bool,
    /// Property name.
    pub name: Identifier,
    /// Property data type.
    pub data_type: DataType,
    /// `EXTENT [n]` after the type; `None` for a scalar.
    pub extent: Option<ParameterExtent>,
    /// Whether NO-UNDO was specified.
    pub no_undo: bool,
    /// GET accessor: None = no getter, Some(empty list) = auto-getter (`GET.`),
    /// Some(body) = computed getter (`GET: body END GET.`).
    pub get_body: Option<StmtList>,
    /// The index parameter of a computed GET accessor of an array property
    /// (`GET(INPUT i AS INTEGER):`), as a `DefineParameter` statement. Only
    /// the getter sees it.
    pub get_parameters: StmtList,
    /// The text of the GET accessor, from `GET` to the period after its
    /// `END` (or after `GET.`). `None` when there is no getter.
    pub get_span: Option<Span>,
    /// SET accessor: None = no setter, Some(empty list) = auto-setter (`SET.`),
    /// Some(body) = computed setter (`SET: body END SET.`).
    pub set_body: Option<StmtList>,
    /// Parameters of a computed SET accessor (`SET (INPUT pv AS CHARACTER):`).
    /// Empty when the setter has no parenthesized parameter list. Each
    /// entry is a `DefineParameter` statement (same shape as METHOD params).
    pub set_parameters: StmtList,
    /// The text of the SET accessor, from `SET` to the period after its
    /// `END` (or after `SET.`). `None` when there is no setter.
    pub set_span: Option<Span>,
}

// =============================================================================
// XML / Serialize options (shared across TEMP-TABLE, BUFFER, DATASET)
// =============================================================================

/// XML and serialization options shared by TEMP-TABLE, BUFFER, and DATASET definitions.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct XmlSerializeOptions {
    pub namespace_uri: Option<Identifier>,
    pub namespace_prefix: Option<Identifier>,
    pub xml_node_name: Option<Identifier>,
    pub xml_node_type: Option<Identifier>,
    pub serialize_name: Option<Identifier>,
    pub serialize_hidden: bool,
}

// =============================================================================
// Dataset types
// =============================================================================

/// A DATA-RELATION clause in a DEFINE DATASET statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DataRelation {
    pub name: Option<Identifier>,
    pub parent_buffer: Identifier,
    pub child_buffer: Identifier,
    /// Pairs of (parent_field, child_field) from RELATION-FIELDS.
    pub relation_fields: Vec<(Identifier, Identifier)>,
    pub reposition: bool,
    pub nested: bool,
    pub foreign_key_hidden: bool,
    pub not_active: bool,
    pub recursive: bool,
}

/// A PARENT-ID-RELATION clause in a DEFINE DATASET statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParentIdRelation {
    pub name: Option<Identifier>,
    pub parent_buffer: Identifier,
    pub child_buffer: Identifier,
    pub id_field: Identifier,
    pub parent_fields_before: Vec<Identifier>,
    pub parent_fields_after: Vec<Identifier>,
}

// =============================================================================
// Data-source types
// =============================================================================

/// A source buffer phrase in a DEFINE DATA-SOURCE statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DataSourceBuffer {
    pub name: Identifier,
    pub keys: Option<DataSourceKeys>,
}

/// KEYS clause in a DATA-SOURCE source buffer phrase.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DataSourceKeys {
    /// KEYS (field1, field2, ...)
    Fields(Vec<Identifier>),
    /// KEYS (ROWID)
    Rowid,
}

// =============================================================================
// CREATE target types
// =============================================================================

/// One of the first two words of a statement that the parser does not model
/// ([`StatementKind::Skipped`]). A word that no form needs is [`Lead::Other`].
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub enum Lead {
    Define,
    Query,
    Open,
    Insert,
    Into,
    Delete,
    From,
    Update,
    RawTransfer,
    Select,
    Underline,
    Choose,
    #[default]
    Other,
}

/// How the header of a `DO` or `REPEAT` block names a record.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HeaderStrength {
    /// `DO FOR` or `REPEAT FOR`: a strong buffer scope.
    Strong,
    /// A `PRESELECT` phrase.
    Preselect,
}

/// A record that the header of a `DO` or `REPEAT` block names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HeaderRecord {
    /// The name whole, with the span of its text: `acct` or `dba.acct`.
    pub name: Identifier,
    pub strength: HeaderStrength,
    /// The record phrase. After `FOR` it is the name.
    pub phrase: Span,
}

/// A record that a `FOR` header joins to the first one: `, EACH t2 ...`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct JoinRecord {
    /// The name whole, with the span of its text.
    pub name: Identifier,
    /// The record phrase, from its `EACH`, `FIRST` or `LAST`.
    pub phrase: Span,
}

/// One buffer of an `OPEN QUERY`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct QueryRecord {
    /// The name whole, with the span of its text.
    pub name: Identifier,
    /// The table of `OF table`.
    pub of: Option<Identifier>,
    pub where_clause: Option<ExprId>,
    /// The record phrase, from its `EACH`, `FIRST` or `LAST`.
    pub phrase: Span,
}

/// Target of a CREATE statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CreateTarget {
    /// CREATE buffer-name — record creation or any unrecognized CREATE.
    Name(Identifier),
    /// `CREATE <type> handle [IN WIDGET-POOL pool] ...` — a dynamic object.
    /// Boxed: the wide payload would make `CreateTarget`, and so
    /// `StatementKind`, 64 bytes larger for the plain `CREATE buffer`.
    Handle(Box<CreateHandle>),
}

/// The payload of [`CreateTarget::Handle`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CreateHandle {
    pub kind: CreateTargetKind,
    /// The variable or field that receives the new handle. An expression so
    /// that `hArr[i]` and `tt.hq` keep their real target.
    pub handle: ExprId,
    pub widget_pool: Option<ExprId>,
    /// The class of an [`Automation`](CreateTargetKind::Automation) or
    /// [`Dynamic`](CreateTargetKind::Dynamic) create: the string literal of
    /// `CREATE "Excel.Application" ch`, or the argument of `CREATE VALUE(expr) ch`.
    pub class: Option<ExprId>,
    /// `ASSIGN attribute = expression ...` of a widget create.
    pub assignments: Vec<CreateAssignment>,
    /// `TRIGGERS: ON event ... END TRIGGERS` of a widget create.
    pub triggers: Vec<WidgetTrigger>,
    /// `CONNECT [TO file]` of a COM create.
    pub connect: Option<CreateConnect>,
    /// The `FOR TABLE` operand of `CREATE BUFFER`: a table name or a handle
    /// expression, so a bare name in it may not be a variable.
    pub for_table: Option<ExprId>,
}

/// One `attribute = expression` pair of a widget create's ASSIGN clause.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CreateAssignment {
    pub attribute: Identifier,
    pub value: ExprId,
}

/// One `ON event-list trigger-block` entry of a widget create's TRIGGERS phrase.
///
/// The body is a deferred trigger, not inline control flow.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WidgetTrigger {
    /// Keys the reference entry of a `PERSISTENT RUN` name: one statement can
    /// hold several triggers.
    pub id: NodeId,
    pub events: Vec<Identifier>,
    pub action: OnAction,
}

/// The `CONNECT [TO file]` clause of a COM create.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CreateConnect {
    pub file: Option<ExprId>,
}

/// The type keyword in a CREATE ... handle statement.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum CreateTargetKind {
    Dataset,
    DataSource,
    TempTable,
    Buffer,
    Query,
    /// Any widget type: `CREATE BUTTON h`, `CREATE WINDOW h`, `CREATE BROWSE h`, ...
    Widget,
    /// `CREATE CALL handle` — a dynamic call object.
    Call,
    XDocument,
    XNodeRef,
    SaxReader,
    SaxWriter,
    SaxAttributes,
    Socket,
    ServerSocket,
    Server,
    SoapHeader,
    SoapHeaderEntryRef,
    ClientPrincipal,
    /// `CREATE "Excel.Application" ch` — a COM automation object.
    Automation,
    /// `CREATE VALUE(expr) h` — the type is computed, so it may be a COM object
    /// or a dynamic handle.
    Dynamic,
}

/// Which keyword a [`StatementKind::DeleteObject`] was written with.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum DeleteObjectKind {
    Object,
    Procedure,
    Widget,
    Server,
}

// =============================================================================
// Parameter types
// =============================================================================

/// The type/shape of a DEFINE PARAMETER statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ParameterType {
    /// Standard variable parameter: DEFINE INPUT PARAMETER name AS type [NO-UNDO].
    Variable {
        name: Identifier,
        type_source: TypeSource,
        no_undo: bool,
        /// `EXTENT [n]` after the type; `None` for a scalar.
        extent: Option<ParameterExtent>,
    },
    /// Handle-based parameter: TABLE/TABLE-HANDLE/DATASET/DATASET-HANDLE
    Handle {
        kind: HandleParamKind,
        name: Identifier,
        passing: HandlePassingOptions,
    },
    /// Buffer parameter: DEFINE PARAMETER BUFFER buf FOR table.
    Buffer {
        name: Identifier,
        target: Identifier,
    },
}

/// The `EXTENT` clause of a variable parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParameterExtent {
    /// `EXTENT` with no size.
    Indeterminate,
    /// `EXTENT n`.
    Fixed(u32),
    /// A size the parser cannot read, such as an unexpanded `{&NAME}`. Two
    /// such clauses are never known to be equal.
    Unresolved(Span),
}

/// Discriminant for handle-based parameter types.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HandleParamKind {
    Table,
    TableHandle,
    Dataset,
    DatasetHandle,
}

/// Passing options for handle-based parameters (APPEND, BIND, BY-VALUE).
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct HandlePassingOptions {
    pub append: bool,
    pub bind: bool,
    pub by_value: bool,
}

// =============================================================================
// Event system types
// =============================================================================

/// Target for SUBSCRIBE — where to listen for events.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SubscribeTarget {
    /// Subscribe to events from a specific publisher handle.
    InHandle(ExprId),
    /// Subscribe to events from any publisher.
    Anywhere,
}

// =============================================================================
// ON trigger types
// =============================================================================

/// Discriminant for the different forms of the ON statement.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OnKind {
    /// UI/developer event trigger (includes "WEB-NOTIFY" ANYWHERE form):
    /// `ON event-list OF widget-list [OR event-list OF widget-list]... [ANYWHERE]`
    ///   `{ trigger-block | REVERT | PERSISTENT RUN proc [(args)] }`
    UiEvent {
        /// Event/widget clauses -- at least one, chained via OR.
        /// Empty when ANYWHERE is used standalone (e.g., ON "WEB-NOTIFY" ANYWHERE).
        clauses: Vec<OnEventClause>,
        /// Whether ANYWHERE was specified.
        anywhere: bool,
        /// The trigger action.
        action: OnAction,
    },
    /// Database event trigger:
    /// `ON CREATE|DELETE|FIND|WRITE|ASSIGN OF table [referencing] [OVERRIDE]`
    ///   `{ trigger-block | REVERT }`
    DbEvent {
        /// The database event.
        event: DbTriggerEvent,
        /// The table (or table.field for ASSIGN) the trigger is on.
        target: Identifier,
        /// NEW/OLD BUFFER/VALUE referencing phrases. Boxed: three optional
        /// identifiers would make `OnKind`, and so `StatementKind`, the widest
        /// in the tree for a form that few statements take.
        referencing: Box<TriggerReferencing>,
        /// Whether OVERRIDE was specified.
        is_override: bool,
        /// The trigger action (block or REVERT).
        action: OnAction,
    },
    /// Key remapping: ON key-label key-function.
    KeyRemap {
        /// The key label (e.g., F1, CTRL-X) -- any identifier.
        key_label: Identifier,
        /// The key function (e.g., HELP, ENDKEY, GO) -- any identifier.
        key_function: Identifier,
    },
}

/// A single event/widget-list clause in a UI ON trigger.
///
/// `ON CHOOSE, ENTRY OF btnOk IN FRAME f1, btnCancel`
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OnEventClause {
    /// Comma-separated event names (identifiers, including keywords like LEAVE/ENTRY).
    pub events: Vec<Identifier>,
    /// Comma-separated widget references with optional frame/browse qualifiers.
    pub widgets: Vec<WidgetRef>,
}

/// The action taken by an ON trigger.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OnAction {
    /// A trigger block -- either a single statement or DO...END block.
    Block(StmtId),
    /// REVERT -- removes the trigger.
    Revert,
    /// PERSISTENT RUN procedure | VALUE(expr) [IN handle] [(args)].
    PersistentRun {
        procedure: PersistentRunTarget,
        in_handle: Option<ExprId>,
        arguments: ExprList,
    },
}

/// The procedure a trigger's `PERSISTENT RUN` starts.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PersistentRunTarget {
    /// A name or path as written, e.g. `myProc` or `lib/util.w`.
    Name(Identifier),
    /// `VALUE(expr)`: the expression inside the parentheses.
    Value(ExprId),
}

impl PersistentRunTarget {
    /// The expression of a `VALUE(expr)` target, `None` for a name.
    pub fn expression(&self) -> Option<ExprId> {
        match self {
            Self::Name(_) => None,
            Self::Value(expression) => Some(*expression),
        }
    }
}

/// Database trigger event types.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DbTriggerEvent {
    Create,
    Delete,
    Find,
    Write,
    Assign,
    ReplicationCreate,
    ReplicationDelete,
    ReplicationWrite,
}

/// Referencing phrase for database triggers (NEW/OLD BUFFER for WRITE, OLD VALUE for ASSIGN).
/// Shared between ON db-event triggers and TRIGGER PROCEDURE.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct TriggerReferencing {
    /// `NEW [BUFFER] alias` (WRITE triggers).
    pub new_buffer: Option<Identifier>,
    /// `OLD [BUFFER] alias` (WRITE triggers).
    pub old_buffer: Option<Identifier>,
    /// `OLD [VALUE] alias` (ASSIGN triggers in ON statement).
    pub old_value: Option<Identifier>,
}

/// Widget reference in an ON trigger, with optional frame/browse qualifier.
///
/// `btnOk IN FRAME main-frame` or `col1 IN BROWSE brw1`
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WidgetRef {
    pub name: Identifier,
    pub qualifier: Option<WidgetQualifier>,
}

/// Optional qualification for a widget reference.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WidgetQualifier {
    /// IN FRAME frame-name
    InFrame(Identifier),
    /// IN BROWSE browse-name
    InBrowse(Identifier),
}

/// A variable-like parameter for TRIGGER PROCEDURE FOR ASSIGN NEW VALUE form.
///
/// ```abl
/// TRIGGER PROCEDURE FOR ASSIGN
///     NEW VALUE newVal AS CHARACTER
///     OLD VALUE oldVal AS CHARACTER.
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TriggerAssignParam {
    pub name: Identifier,
    pub type_source: TypeSource,
    pub no_undo: bool,
}

#[cfg(test)]
mod skipped_tests {
    use super::{Statement, StatementKind};
    use crate::node_id::NodeId;
    use crate::span::Span;

    fn skipped(pool: &mut crate::NamePool, names: Vec<&str>, span_start: u32) -> Statement {
        let mut s = Statement::new(StatementKind::Skipped {
            names: names
                .into_iter()
                .map(|n| crate::Identifier {
                    name: pool.push(n),
                    span: Span {
                        start: span_start,
                        end: span_start + u32::try_from(n.len()).expect("short test name"),
                    },
                })
                .collect(),
            may_reference_tables: false,
            lead: Default::default(),
        });
        s.span = Span {
            start: span_start,
            end: span_start + 10,
        };
        s
    }

    /// `PartialEq` ignores `id` and `span`, as it does for every other variant
    /// (§2 of `docs/design/ast-invariants.md`).
    #[test]
    fn skipped_equality_ignores_id_and_span() {
        let mut a = Statement::new(StatementKind::Skipped {
            names: Vec::new(),
            may_reference_tables: false,
            lead: Default::default(),
        });
        let mut b = Statement::new(StatementKind::Skipped {
            names: Vec::new(),
            may_reference_tables: false,
            lead: Default::default(),
        });
        a.id = NodeId::from_u32(7);
        a.span = Span { start: 0, end: 4 };
        b.id = NodeId::from_u32(99);
        b.span = Span { start: 40, end: 90 };
        assert_eq!(a, b);
    }

    /// The whole point of the variant: a recognized-but-unmodelled statement is
    /// not an error-recovery `Empty`. A consumer that folded them together would
    /// read "the parser skipped a `PUT` that reads v-total" as "nothing here".
    #[test]
    fn skipped_is_not_empty() {
        let a = Statement::new(StatementKind::Skipped {
            names: Vec::new(),
            may_reference_tables: false,
            lead: Default::default(),
        });
        let b = Statement::new(StatementKind::Empty);
        assert_ne!(a, b);
        assert_ne!(a, StatementKind::Empty);
    }

    /// Harvested names participate in equality — two skips over different
    /// content are different statements. `Identifier` equality includes `span`,
    /// so tests that care about names should assert on the vec's contents rather
    /// than hand-building whole statements.
    #[test]
    fn skipped_equality_discriminates_on_names() {
        let mut pool = crate::NameInterner::new();
        let a_id = pool.intern("v-total");
        let b_id = pool.intern("v-count");
        let a1 = Statement::new(StatementKind::Skipped {
            names: vec![crate::Identifier {
                name: a_id,
                span: Span { start: 0, end: 7 },
            }],
            may_reference_tables: false,
            lead: Default::default(),
        });
        let a2 = Statement::new(StatementKind::Skipped {
            names: vec![crate::Identifier {
                name: a_id,
                span: Span { start: 0, end: 7 },
            }],
            may_reference_tables: false,
            lead: Default::default(),
        });
        let b = Statement::new(StatementKind::Skipped {
            names: vec![crate::Identifier {
                name: b_id,
                span: Span { start: 0, end: 7 },
            }],
            may_reference_tables: false,
            lead: Default::default(),
        });
        assert_ne!(a1, b);
        assert_eq!(a1, a2);
        let _ = skipped;
    }

    /// The table-candidate marker participates in structural equality. It is a
    /// semantic difference, not an annotation: the marked node asks the resolve
    /// pass for a buffer/table lookup the unmarked one does not get, so two nodes
    /// over identical tokens are not interchangeable.
    #[test]
    fn skipped_equality_discriminates_on_table_marker() {
        let unmarked = Statement::new(StatementKind::Skipped {
            names: Vec::new(),
            may_reference_tables: false,
            lead: Default::default(),
        });
        let marked = Statement::new(StatementKind::Skipped {
            names: Vec::new(),
            may_reference_tables: true,
            lead: Default::default(),
        });
        assert_ne!(unmarked, marked);
    }
}
