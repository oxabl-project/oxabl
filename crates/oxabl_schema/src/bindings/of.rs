//! The form of a statement of the AST: the row of the table of statement kinds
//! that it takes.

use oxabl_ast::{CreateTarget, HeaderStrength, Lead, Statement, StatementKind, StatementKind as K};
use oxabl_lexer::{Kind, Token};

use super::StatementForm::{self, *};

impl StatementForm {
    /// The form of `stmt`. `tokens` are the tokens of its file, in source
    /// order: one form is told apart by a token that no node holds.
    ///
    /// A record of a `DO` or `REPEAT` header takes the form of
    /// [`of_header`](Self::of_header); the form here is of the expressions of
    /// that header.
    // A table with no `_` arm, so a new statement kind does not compile until
    // it has a row.
    #[rustfmt::skip]
    pub fn of(stmt: &Statement, tokens: &[Token]) -> StatementForm {
        match &stmt.kind {
            K::Find { .. } => Find,
            K::ForEach { .. } => ForEach,
            K::OpenQuery { .. } => OpenQuery,
            K::Create { target: CreateTarget::Handle(_), .. } => CreateHandle,
            K::Create { .. } => Create,
            K::Delete { .. } => Delete,
            K::Release { .. } => Release,
            K::Validate { .. } => Validate,
            K::BufferCopy { .. } => BufferCopy,
            K::BufferCompare { .. } => BufferCompare,
            K::Run { .. } => Run,
            K::DefineDataSource { .. } => DefineDataSource,
            K::TriggerProcedure(_) => TriggerProcedure,
            K::On { .. } => On,
            K::DefineBuffer { .. } => DefineBuffer,
            K::DefineParameter { .. } => DefineParameter,
            K::VariableDeclaration { .. } | K::VariableDeclarationList(_) => Variable,
            K::DefineTempTable(_) => DefineTempTable,
            K::DefineFrame { .. } => DefineFrame,
            K::Form { .. } => Form,
            K::Enable { .. } => Enable,
            K::Disable { .. } => Disable,
            K::Color { .. } => Color,
            K::PromptFor { .. } => PromptFor,
            K::Display { .. } => Display,
            K::Message { .. } => Message,
            K::Put { .. } => Put,
            K::Update { .. } if tail_starts_with_set(stmt, tokens) => SqlDml,
            K::Update { .. } => Update,
            K::Set { .. } => Set,
            K::Assign { .. } => Assign,
            K::Assignment { .. } => Assignment,
            K::If { .. } => If,
            K::Export { .. } => Export,
            K::Hide { .. } => Hide,
            K::View { .. } => View,
            K::Accumulate { .. } => Accumulate,
            K::Import { .. } => Import,
            K::Get { .. } => Get,
            K::Close { .. } => Close,
            K::Reposition { .. } => Reposition,
            K::DefineWidget { .. } => DefineWidget,
            K::DefineDataset(_) => DefineDataset,
            K::Publish { .. } => Publish,
            K::Skipped { lead, .. } => skipped_form(*lead),
            K::ExpressionStatement(_) | K::Block(_) | K::Do { .. } | K::Repeat { .. }
            | K::Case { .. } | K::Procedure { .. } | K::IncludeReference { .. }
            | K::IncludeArgReference { .. } | K::Pause { .. } | K::Down { .. } | K::Clear { .. }
            | K::CopyLob { .. } | K::Apply { .. } | K::WaitFor { .. } | K::Up { .. }
            | K::Catch { .. } | K::Finally { .. } | K::Throw(_) | K::Function { .. }
            | K::Class { .. } | K::Method { .. } | K::Property(_) | K::Constructor { .. }
            | K::Destructor { .. } | K::Interface { .. } | K::Using { .. } | K::DeleteObject { .. }
            | K::DeleteWidgetPool { .. } | K::CreateWidgetPool { .. } | K::ReleaseObject { .. }
            | K::PreprocIf(_) | K::PreprocDefine { .. } | K::PreprocUndefine { .. }
            | K::PreprocMessage { .. } | K::DefineStream { .. } | K::Subscribe { .. }
            | K::Unsubscribe { .. } | K::DefineEvent { .. } | K::StreamIo { .. } | K::Leave(_)
            | K::Next(_) | K::Return(_) | K::Empty | K::Annotation(_) | K::Operands { .. }
            | K::Label { .. } => Expression,
        }
    }

    /// The form of a record that the header of a `DO` or `REPEAT` names.
    pub fn of_header(kind: &StatementKind, strength: HeaderStrength) -> StatementForm {
        let repeat = match kind {
            K::Repeat { .. } => true,
            other => {
                assert!(
                    matches!(other, K::Do { .. }),
                    "only DO and REPEAT have records"
                );
                false
            }
        };
        match (repeat, strength) {
            (false, HeaderStrength::Strong) => DoFor,
            (false, HeaderStrength::Preselect) => DoPreselect,
            (true, HeaderStrength::Strong) => RepeatFor,
            (true, HeaderStrength::Preselect) => RepeatPreselect,
        }
    }
}

/// The form of a statement that the parser skips, by its first two words.
fn skipped_form(lead: [Lead; 2]) -> StatementForm {
    match lead {
        [Lead::Define, Lead::Query] => DefineQuery,
        [Lead::Open, Lead::Query] => OpenQuery,
        [Lead::Insert, Lead::Into] | [Lead::Delete, Lead::From] => SqlDml,
        [Lead::Insert, _] => Insert,
        [Lead::RawTransfer, _] => RawTransfer,
        [Lead::Select, _] => Select,
        [Lead::Underline, _] => Underline,
        [Lead::Choose, _] => Choose,
        _ => Unmodelled,
    }
}

/// Whether the text that the parser did not model of an `UPDATE` starts with
/// `SET`, which makes it the statement of embedded SQL.
fn tail_starts_with_set(stmt: &Statement, tokens: &[Token]) -> bool {
    let Some(tail) = stmt.skipped_tail.as_deref() else {
        return false;
    };
    let from = tokens.partition_point(|token| token.start < tail.span.start);
    tokens[from..]
        .iter()
        .find(|token| token.kind != Kind::Comment)
        .is_some_and(|token| token.kind == Kind::Set)
}
