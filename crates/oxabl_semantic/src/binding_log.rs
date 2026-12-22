//! The steps that the resolve pass gives [`Bindings`], in walk order. The pass
//! applies each step through this log, so a reader that replays it has the
//! state that the pass had at one place of the file.

use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_schema::{
    Bindings, BlockKind, Buffer, NotKnownReason, Operand, Qualifier, Schema, StatementForm,
    TableId, TaintAt, TriggerEvent, UnitKind, Written,
};

/// A step that opens or closes a scope, or counts a statement.
#[derive(Debug, Clone, Copy)]
pub(crate) enum ScopeStep {
    EnterUnit(UnitKind),
    LeaveUnit,
    EnterBlock(BlockKind),
    LeaveBlock,
    EnterPreprocIf,
    LeavePreprocIf,
    Statement,
    GiveUp,
}

impl ScopeStep {
    fn apply(self, bindings: &mut Bindings) {
        match self {
            ScopeStep::EnterUnit(kind) => bindings.enter_unit(kind, false),
            ScopeStep::LeaveUnit => bindings.leave_unit(),
            ScopeStep::EnterBlock(kind) => bindings.enter_block(kind),
            ScopeStep::LeaveBlock => bindings.leave_block(),
            ScopeStep::EnterPreprocIf => bindings.enter_preproc_if(),
            ScopeStep::LeavePreprocIf => bindings.leave_preproc_if(),
            ScopeStep::Statement => bindings.begin_statement(),
            ScopeStep::GiveUp => bindings.give_up(),
        }
    }
}

/// How a name writes the database of its table.
#[derive(Debug, Clone)]
pub(crate) enum QualifierName {
    None,
    Logical,
    DictDb,
    Alias(OxablAtom),
}

/// The table of a name, with the name as the code writes it, folded.
#[derive(Debug, Clone)]
pub(crate) struct BufferName {
    pub(crate) table: TableId,
    pub(crate) written: OxablAtom,
    pub(crate) qualifier: QualifierName,
}

impl BufferName {
    fn buffer(&self) -> Buffer<'_> {
        Buffer {
            table: self.table,
            written: self.written.as_str(),
            qualifier: match &self.qualifier {
                QualifierName::None => Qualifier::None,
                QualifierName::Logical => Qualifier::Logical,
                QualifierName::DictDb => Qualifier::DictDb,
                QualifierName::Alias(alias) => Qualifier::Alias(alias.as_str()),
            },
        }
    }
}

/// A step that a table name gives.
#[derive(Debug, Clone)]
pub(crate) enum NameStep {
    Reference {
        form: StatementForm,
        operand: Operand,
        buffer: BufferName,
    },
    Header {
        form: StatementForm,
        buffer: BufferName,
    },
    EventTable {
        event: TriggerEvent,
        buffer: BufferName,
    },
    TaintWritten {
        table: OxablAtom,
        qualified: bool,
        reason: NotKnownReason,
        at: TaintAt,
    },
}

impl NameStep {
    fn apply(&self, bindings: &mut Bindings, schema: &Schema) {
        match self {
            NameStep::Reference {
                form,
                operand,
                buffer,
            } => bindings.reference(schema, *form, *operand, buffer.buffer()),
            NameStep::Header { form, buffer } => bindings.header(schema, *form, buffer.buffer()),
            NameStep::EventTable { event, buffer } => {
                bindings.open_event_table(schema, *event, buffer.buffer());
            }
            NameStep::TaintWritten {
                table,
                qualified,
                reason,
                at,
            } => {
                let written = Written {
                    table: table.as_str(),
                    qualified: *qualified,
                    reason: *reason,
                };
                bindings.taint_written(schema, written, *at);
            }
        }
    }
}

#[derive(Debug, Clone)]
enum Step {
    Scope(ScopeStep),
    Name(NameStep),
}

#[derive(Debug, Clone)]
struct Entry {
    /// The byte where the text of the step starts; where it ends for a step
    /// that closes a scope.
    at: u32,
    step: Step,
}

/// One entry for each step of the pass. Empty with one database.
#[derive(Debug, Default)]
pub(crate) struct BindingLog {
    /// The unit of the file level, and whether it is opaque.
    main: Option<(UnitKind, bool)>,
    entries: Vec<Entry>,
}

impl BindingLog {
    pub(crate) const EMPTY: BindingLog = BindingLog {
        main: None,
        entries: Vec::new(),
    };

    /// Start a log and the bindings that it describes.
    pub(crate) fn start(main: UnitKind, opaque: bool) -> (Self, Bindings) {
        let log = BindingLog {
            main: Some((main, opaque)),
            entries: Vec::new(),
        };
        let mut bindings = Bindings::new();
        bindings.enter_unit(main, opaque);
        (log, bindings)
    }

    pub(crate) fn scope(&mut self, bindings: &mut Bindings, at: u32, step: ScopeStep) {
        step.apply(bindings);
        // Statements with no other step between them count as one.
        let repeated = matches!(step, ScopeStep::Statement)
            && matches!(
                self.entries.last(),
                Some(Entry {
                    step: Step::Scope(ScopeStep::Statement),
                    ..
                })
            );
        if !repeated {
            let step = Step::Scope(step);
            self.entries.push(Entry { at, step });
        }
    }

    pub(crate) fn name(
        &mut self,
        bindings: &mut Bindings,
        schema: &Schema,
        at: u32,
        step: NameStep,
    ) {
        step.apply(bindings, schema);
        let step = Step::Name(step);
        self.entries.push(Entry { at, step });
    }

    /// The bindings at byte `offset`: the steps of the text before it, and no
    /// end of a scope that holds it.
    pub(crate) fn replay(&self, schema: &Schema, offset: u32) -> Option<Bindings> {
        let (main, opaque) = self.main?;
        let mut bindings = Bindings::new();
        bindings.enter_unit(main, opaque);
        // The scopes open here that start at or after `offset`.
        let mut skipped = 0usize;
        // A scope holds `offset`: no scope around it has ended there.
        let mut held = false;
        for Entry { at, step } in &self.entries {
            match step {
                Step::Scope(
                    step @ (ScopeStep::EnterUnit(_)
                    | ScopeStep::EnterBlock(_)
                    | ScopeStep::EnterPreprocIf),
                ) => {
                    if skipped > 0 || *at >= offset {
                        skipped += 1;
                    } else {
                        step.apply(&mut bindings);
                    }
                }
                Step::Scope(
                    step @ (ScopeStep::LeaveUnit
                    | ScopeStep::LeaveBlock
                    | ScopeStep::LeavePreprocIf),
                ) => {
                    if skipped > 0 {
                        skipped -= 1;
                    } else if !held && *at <= offset {
                        step.apply(&mut bindings);
                    } else {
                        held = true;
                    }
                }
                _ if skipped > 0 || *at >= offset => {}
                Step::Scope(step) => step.apply(&mut bindings),
                Step::Name(step) => step.apply(&mut bindings, schema),
            }
        }
        Some(bindings)
    }
}
