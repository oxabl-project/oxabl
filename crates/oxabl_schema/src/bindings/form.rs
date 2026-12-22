//! The table of statement kinds (`docs/design/multi-database.md`, "The
//! statement kinds"): what a statement that names a table does to the binding
//! of that table's default buffer.
//!
//! A cell is `Open`, `None` or `Record` only where a recorded run decided it.
//! Every other cell is `Taint`.

use super::UnitKind;

/// The kind of a statement, as the table keys its rows.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum StatementForm {
    Find,
    ForEach,
    DoPreselect,
    RepeatPreselect,
    DoFor,
    RepeatFor,
    Create,
    CreateHandle,
    Delete,
    Release,
    Validate,
    BufferCopy,
    BufferCompare,
    Run,
    DefineDataSource,
    TriggerProcedure,
    On,
    DefineBuffer,
    DefineParameter,
    Variable,
    DefineTempTable,
    DefineFrame,
    Form,
    Enable,
    Disable,
    Color,
    PromptFor,
    Underline,
    Choose,
    Display,
    Message,
    Put,
    Update,
    Set,
    Assign,
    Assignment,
    If,
    Export,
    Hide,
    View,
    Accumulate,
    Import,
    DefineQuery,
    OpenQuery,
    Get,
    Close,
    Reposition,
    DefineWidget,
    DefineDataset,
    Insert,
    RawTransfer,
    Select,
    /// `INSERT INTO`, `DELETE FROM` and `UPDATE ... SET`.
    SqlDml,
    Publish,
    /// A statement form that the parser does not model.
    Unmodelled,
    /// Every other statement: it reads fields and records in expressions.
    Expression,
}

/// The event of a database trigger.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TriggerEvent {
    Write,
    Create,
    Delete,
    Find,
    Assign,
    ReplicationCreate,
    Other,
}

/// The position of a table in a statement.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Operand {
    /// The record that the statement or the header works on.
    Record,
    /// A field, or a record operand, of an expression or a frame list.
    Field,
    Source,
    Target,
    /// `BUFFER t` in the arguments of `RUN`.
    BufferArgument,
    FieldArgument,
    Of,
    Where,
    By,
    /// Text that the parser does not model.
    Tail,
    /// Text of the phrase of a header record or a join.
    Phrase,
    /// The table of `ON <event> OF t`, after the statement.
    Event(TriggerEvent),
    /// `BUFFER t:attribute`.
    BufferAttribute,
    Available,
    /// `RECID`, `LOCKED` or `NEW`.
    MarkedFunction,
    /// Every other record function, `ROWID` for example.
    RecordFunction,
    /// `BUFFER-GROUP-ID` and the three functions of its row.
    BufferGroupFunction,
    CanFind,
    /// A table of the query of another unit that `CLOSE` or `REPOSITION` names.
    ForeignQuery,
}

impl Operand {
    /// Whether a field may stand in this position. There the compiler reads a
    /// name that two tables answer as the field of a record in scope.
    pub const fn takes_field(self) -> bool {
        matches!(
            self,
            Operand::Field | Operand::FieldArgument | Operand::Where | Operand::By
        )
    }
}

/// What a statement does with the table in one position.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Cell {
    /// It opens the default buffer.
    Open,
    /// It opens nothing and the binding stays.
    None,
    /// It needs a record that is already in scope.
    Record,
    /// It names a query only.
    Query,
    /// No run decided it.
    Taint,
    /// The compiler refuses the statement.
    Error,
}

/// The cells of one row, for the units that the runs cover.
struct Row {
    main: Cell,
    procedure: Cell,
    ui_trigger: Cell,
    method: Cell,
}

const fn row(main: Cell, procedure: Cell, ui_trigger: Cell, method: Cell) -> Row {
    Row {
        main,
        procedure,
        ui_trigger,
        method,
    }
}

const fn same(cell: Cell) -> Row {
    row(cell, cell, cell, cell)
}

/// `main` in the main block and `other` in a procedure, a UI trigger and a
/// method.
const fn split(main: Cell, other: Cell) -> Row {
    row(main, other, other, other)
}

const OPEN: Row = same(Cell::Open);
const TAINT: Row = same(Cell::Taint);
const NOTHING: Row = same(Cell::None);
const ERROR: Row = same(Cell::Error);
const FRAME_FIELD: Row = split(Cell::None, Cell::Open);
const VALUE_OPERAND: Row = split(Cell::Record, Cell::Open);

fn event_row(event: TriggerEvent) -> Row {
    match event {
        TriggerEvent::Write
        | TriggerEvent::Create
        | TriggerEvent::Delete
        | TriggerEvent::Find
        | TriggerEvent::Assign => NOTHING,
        TriggerEvent::ReplicationCreate | TriggerEvent::Other => split(Cell::None, Cell::Taint),
    }
}

/// The operand kind of a built-in whose single argument names a record or
/// buffer; its name may be abbreviated.
#[inline]
pub fn record_function_operand(name: &str) -> Option<Operand> {
    use Operand::{Available, BufferGroupFunction, MarkedFunction, RecordFunction};
    // (keyword, shortest abbreviation, operand kind)
    const RECORD_FUNCTIONS: &[(&str, usize, Operand)] = &[
        ("ambiguous", 5, RecordFunction),
        ("available", 5, Available),
        ("buffer-group-id", 15, BufferGroupFunction),
        ("buffer-group-name", 17, BufferGroupFunction),
        ("buffer-partition-id", 19, BufferGroupFunction),
        ("buffer-tenant-id", 16, RecordFunction),
        ("buffer-tenant-name", 18, BufferGroupFunction),
        ("current-changed", 15, RecordFunction),
        ("data-source-modified", 20, RecordFunction),
        ("error", 5, RecordFunction),
        ("locked", 6, MarkedFunction),
        ("new", 3, MarkedFunction),
        ("recid", 5, MarkedFunction),
        ("record-length", 13, RecordFunction),
        ("rejected", 8, RecordFunction),
        ("row-state", 9, RecordFunction),
        ("rowid", 5, RecordFunction),
    ];
    RECORD_FUNCTIONS
        .iter()
        .find(|(keyword, shortest, _)| {
            (*shortest..=keyword.len()).contains(&name.len())
                && keyword.as_bytes()[..name.len()].eq_ignore_ascii_case(name.as_bytes())
        })
        .map(|(_, _, operand)| *operand)
}

/// The rows that no statement kind limits: a function of an expression, and
/// the text that the parser does not model.
fn operand_row(operand: Operand) -> Option<Row> {
    match operand {
        Operand::Tail | Operand::Phrase | Operand::ForeignQuery => Some(TAINT),
        Operand::BufferAttribute
        | Operand::Available
        | Operand::MarkedFunction
        | Operand::RecordFunction => Some(OPEN),
        Operand::BufferGroupFunction => Some(split(Cell::Open, Cell::Taint)),
        Operand::CanFind => Some(NOTHING),
        Operand::Record
        | Operand::Field
        | Operand::Source
        | Operand::Target
        | Operand::BufferArgument
        | Operand::FieldArgument
        | Operand::Of
        | Operand::Where
        | Operand::By
        | Operand::Event(_) => None,
    }
}

fn record_row(form: StatementForm) -> Row {
    use StatementForm as S;
    match form {
        S::Find
        | S::ForEach
        | S::DoPreselect
        | S::RepeatPreselect
        | S::Create
        | S::Delete
        | S::Release
        | S::Validate
        | S::DefineDataSource
        | S::DefineQuery
        | S::OpenQuery
        | S::Insert => OPEN,
        S::DoFor => split(Cell::Open, Cell::Error),
        S::RepeatFor => row(Cell::Open, Cell::Error, Cell::Taint, Cell::Taint),
        S::DefineBuffer => row(Cell::None, Cell::None, Cell::Taint, Cell::None),
        S::DefineParameter => row(Cell::None, Cell::None, Cell::Taint, Cell::Taint),
        S::DefineTempTable => split(Cell::None, Cell::Error),
        S::DefineDataset => ERROR,
        S::Display
        | S::Message
        | S::Put
        | S::Update
        | S::Set
        | S::Assign
        | S::Assignment
        | S::If
        | S::Export => VALUE_OPERAND,
        S::Import => row(Cell::Record, Cell::Open, Cell::Taint, Cell::Taint),
        S::Publish => split(Cell::Record, Cell::Taint),
        S::SqlDml => split(Cell::None, Cell::Taint),
        S::Get | S::Close | S::Reposition => same(Cell::Query),
        S::Select => row(Cell::None, Cell::None, Cell::None, Cell::Error),
        S::CreateHandle
        | S::BufferCopy
        | S::BufferCompare
        | S::Run
        | S::TriggerProcedure
        | S::On
        | S::Variable
        | S::DefineFrame
        | S::Form
        | S::Enable
        | S::Disable
        | S::Color
        | S::PromptFor
        | S::Underline
        | S::Choose
        | S::Hide
        | S::View
        | S::Accumulate
        | S::DefineWidget
        | S::RawTransfer
        | S::Unmodelled
        | S::Expression => TAINT,
    }
}

fn field_row(form: StatementForm) -> Row {
    use StatementForm as S;
    match form {
        S::DefineFrame | S::Form | S::Enable | S::Disable | S::Color | S::PromptFor => FRAME_FIELD,
        S::Underline => FRAME_FIELD,
        S::Choose => row(Cell::None, Cell::Open, Cell::Open, Cell::Error),
        S::Display
        | S::Message
        | S::Put
        | S::Update
        | S::Set
        | S::Assign
        | S::Assignment
        | S::If
        | S::Export
        | S::Hide
        | S::View
        | S::Accumulate => VALUE_OPERAND,
        S::Import => row(Cell::Record, Cell::Open, Cell::Taint, Cell::Taint),
        S::Publish => split(Cell::Record, Cell::Taint),
        S::Variable => NOTHING,
        S::DefineParameter => row(Cell::None, Cell::None, Cell::Taint, Cell::Taint),
        S::DefineTempTable => split(Cell::None, Cell::Error),
        S::DefineDataset => ERROR,
        S::SqlDml => split(Cell::None, Cell::Taint),
        S::Select => row(Cell::None, Cell::None, Cell::None, Cell::Error),
        S::Get | S::Close | S::Reposition => same(Cell::Query),
        S::Find
        | S::ForEach
        | S::DoPreselect
        | S::RepeatPreselect
        | S::DoFor
        | S::RepeatFor
        | S::Create
        | S::CreateHandle
        | S::Delete
        | S::Release
        | S::Validate
        | S::BufferCopy
        | S::BufferCompare
        | S::Run
        | S::DefineDataSource
        | S::TriggerProcedure
        | S::On
        | S::DefineBuffer
        | S::DefineQuery
        | S::OpenQuery
        | S::DefineWidget
        | S::Insert
        | S::RawTransfer
        | S::Unmodelled
        | S::Expression => TAINT,
    }
}

fn table_row(form: StatementForm, operand: Operand) -> Row {
    use StatementForm as S;
    // The whole text of these forms is one row.
    let whole = match form {
        S::SqlDml => Some(split(Cell::None, Cell::Taint)),
        S::Unmodelled | S::DefineWidget => Some(TAINT),
        _ => None,
    };
    if let Some(row) = whole {
        return row;
    }
    if let Some(row) = operand_row(operand) {
        return row;
    }
    match (form, operand) {
        (_, Operand::Record) => record_row(form),
        (_, Operand::Field) => field_row(form),
        (S::Get | S::Close | S::Reposition, _) => same(Cell::Query),
        (S::BufferCopy, Operand::Source | Operand::Target) => OPEN,
        (S::BufferCompare, Operand::Source) => OPEN,
        (S::BufferCompare, Operand::Target) => {
            row(Cell::Open, Cell::Open, Cell::Taint, Cell::Taint)
        }
        (S::RawTransfer, Operand::Source | Operand::Target) => OPEN,
        (S::Run, Operand::BufferArgument) => row(Cell::Open, Cell::Open, Cell::Open, Cell::Taint),
        (S::Run, Operand::FieldArgument) => row(Cell::Record, Cell::Open, Cell::Taint, Cell::Taint),
        (S::Find | S::ForEach, Operand::Where) => {
            row(Cell::Record, Cell::Open, Cell::Taint, Cell::Taint)
        }
        (S::Find, Operand::By) | (S::OpenQuery, Operand::Where | Operand::By) => {
            row(Cell::Taint, Cell::Open, Cell::Taint, Cell::Taint)
        }
        (S::On, Operand::Event(event)) => event_row(event),
        _ => TAINT,
    }
}

/// Whether a run covers the row in a function, a constructor, a property
/// accessor, a destructor or the block of a table-event trigger. MB40 ran
/// `ENABLE` and `MESSAGE` in some of those units only.
fn ran_in_other_units(form: StatementForm, operand: Operand, unit: UnitKind) -> bool {
    use StatementForm as S;
    let record_of_ran_form = matches!(
        form,
        S::Find | S::ForEach | S::DoPreselect | S::RepeatPreselect | S::Create
    ) && operand == Operand::Record;
    if record_of_ran_form {
        return true;
    }
    match form {
        S::DefineQuery => operand == Operand::Record && unit == UnitKind::Function,
        S::Enable => matches!(
            unit,
            UnitKind::Function
                | UnitKind::Constructor
                | UnitKind::GetAccessor
                | UnitKind::TableTrigger
        ),
        S::Message => matches!(
            unit,
            UnitKind::Function | UnitKind::Constructor | UnitKind::GetAccessor
        ),
        S::Display => operand == Operand::Field && unit == UnitKind::Destructor,
        _ => false,
    }
}

/// A definition in the class body binds nothing (MB24).
fn is_definition(form: StatementForm) -> bool {
    use StatementForm as S;
    matches!(
        form,
        S::DefineBuffer
            | S::DefineParameter
            | S::Variable
            | S::DefineTempTable
            | S::DefineFrame
            | S::DefineDataset
    )
}

/// What `form` does with the table at `operand` in a unit of kind `unit`.
pub fn cell(form: StatementForm, operand: Operand, unit: UnitKind) -> Cell {
    let row = table_row(form, operand);
    match unit {
        UnitKind::Main => row.main,
        UnitKind::Procedure => row.procedure,
        UnitKind::UiTrigger | UnitKind::WidgetTrigger => row.ui_trigger,
        UnitKind::Method => row.method,
        UnitKind::Function
        | UnitKind::Constructor
        | UnitKind::GetAccessor
        | UnitKind::SetAccessor
        | UnitKind::Destructor
        | UnitKind::TableTrigger => {
            // The compiler refuses the statement kind in every routine.
            let refused = matches!(form, StatementForm::DoFor | StatementForm::DefineTempTable)
                || row.procedure == Cell::Error && row.method == Cell::Error;
            if refused {
                Cell::Error
            } else if ran_in_other_units(form, operand, unit) {
                row.procedure
            } else {
                Cell::Taint
            }
        }
        UnitKind::FieldTrigger => Cell::Taint,
        UnitKind::ClassBody if is_definition(form) => Cell::None,
        UnitKind::ClassBody => Cell::Taint,
    }
}
