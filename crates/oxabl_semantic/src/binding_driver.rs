//! What the resolve pass tells [`oxabl_schema::Bindings`], which keeps the
//! default buffers of a schema of two or more databases
//! (`docs/design/multi-database.md`, "The binding of a default buffer").

use oxabl_ast::{
    DbTriggerEvent, HeaderStrength, OnAction, OnKind, Span, Statement, StatementKind, StmtPool,
};
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_lexer::{Kind, Token};
use oxabl_schema::{
    Binding, Bindings, BlockKind, Cell, LookupKey, LookupVia, NotKnownReason, Operand, Schema,
    StatementForm, TableId, TaintAt, TriggerEvent, UnitKind, cell, fold_atom,
};
use smallvec::SmallVec;

use crate::binding_log::{BindingLog, BufferName, NameStep, QualifierName, ScopeStep};
use crate::database_names::{TableResolution, abbreviates};

/// What the walk does with the table names that it looks up now.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Place {
    /// An operand of the statement of this position.
    Operand(Operand, TaintAt),
    /// A record of a block header of this form.
    Header(StatementForm),
    /// The table of a trigger, opened in the unit that the walk has entered.
    Event(TriggerEvent),
    /// The name of a trigger's table in a form that opens nothing.
    Unread,
}

/// The statement that a walk is inside.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Position {
    pub(crate) form: StatementForm,
    pub(crate) place: Place,
}

/// What entering a statement opened, which leaving it closes.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Scoping {
    None,
    Unit,
    Block,
    PreprocIf,
}

pub(crate) struct Driver {
    bindings: Bindings,
    /// What gave `bindings` its state, for [`crate::Semantic::bindings_at`].
    pub(crate) log: BindingLog,
    /// The tokens of the file, without comments.
    pub(crate) tokens: Vec<Token>,
    units: SmallVec<[UnitKind; 4]>,
    pub(crate) at: Position,
    /// Which dropped ranges a statement has read.
    read: Vec<bool>,
}

impl Driver {
    /// `main` is the unit of the file level.
    pub(crate) fn new(source: &str, ranges: &[Span], main: UnitKind, opaque: bool) -> Box<Self> {
        let mut tokens = oxabl_lexer::tokenize(source);
        tokens.retain(|token| !matches!(token.kind, Kind::Comment | Kind::Eof));
        let (log, bindings) = BindingLog::start(main, opaque);
        Box::new(Driver {
            bindings,
            log,
            tokens,
            units: SmallVec::from_slice(&[main]),
            at: Position {
                form: StatementForm::Expression,
                place: Place::Operand(Operand::Field, TaintAt::Statement),
            },
            read: vec![false; ranges.len()],
        })
    }

    fn step(&mut self, at: u32, step: ScopeStep) {
        self.log.scope(&mut self.bindings, at, step);
    }

    pub(crate) fn unit(&self) -> UnitKind {
        self.units.last().copied().unwrap_or(UnitKind::Main)
    }

    /// Whether the walk is in a trigger, the one unit that can sit inside a
    /// block of another unit.
    pub(crate) fn in_trigger(&self) -> bool {
        matches!(
            self.unit(),
            UnitKind::UiTrigger
                | UnitKind::WidgetTrigger
                | UnitKind::TableTrigger
                | UnitKind::FieldTrigger
        )
    }

    /// Enter a unit whose text starts at byte `at`.
    pub(crate) fn enter_unit(&mut self, kind: UnitKind, at: u32) {
        self.units.push(kind);
        self.step(at, ScopeStep::EnterUnit(kind));
    }

    /// Leave the unit that was entered last, whose text ends at byte `end`.
    pub(crate) fn leave_unit(&mut self, end: u32) {
        self.step(end, ScopeStep::LeaveUnit);
        self.units.pop();
    }

    /// Start `stmt`, and enter the unit or the block that all of it is. A
    /// trigger and a property accessor are a part of their statement, so the
    /// walk enters those itself.
    pub(crate) fn enter(&mut self, stmt: &Statement, pools: &StmtPool) -> Scoping {
        let start = stmt.span.start;
        self.step(start, ScopeStep::Statement);
        // A statement whose AST names are records, and nothing else.
        let operand = match &stmt.kind {
            StatementKind::Create { .. }
            | StatementKind::Delete { .. }
            | StatementKind::Release { .. }
            | StatementKind::Validate { .. }
            | StatementKind::DefineDataSource { .. }
            | StatementKind::DefineBuffer { .. }
            | StatementKind::DefineParameter { .. } => Operand::Record,
            _ => Operand::Field,
        };
        self.at = Position {
            form: StatementForm::of(stmt, &self.tokens),
            place: Place::Operand(operand, TaintAt::Statement),
        };
        let unit = match &stmt.kind {
            StatementKind::Procedure { .. } => UnitKind::Procedure,
            StatementKind::Function { .. } => UnitKind::Function,
            StatementKind::Method { .. } => UnitKind::Method,
            StatementKind::Constructor { .. } => UnitKind::Constructor,
            StatementKind::Destructor { .. } => UnitKind::Destructor,
            StatementKind::Class { .. } | StatementKind::Interface { .. } => {
                if self.unit() == UnitKind::ClassBody {
                    return Scoping::None;
                }
                UnitKind::ClassBody
            }
            StatementKind::PreprocIf(_) => {
                self.step(start, ScopeStep::EnterPreprocIf);
                return Scoping::PreprocIf;
            }
            other => {
                let Some(block) = block_kind(other, pools) else {
                    return Scoping::None;
                };
                self.step(start, ScopeStep::EnterBlock(block));
                return Scoping::Block;
            }
        };
        self.enter_unit(unit, start);
        Scoping::Unit
    }

    /// Leave what [`Self::enter`] entered for a statement that ends at `end`.
    pub(crate) fn leave(&mut self, scoping: Scoping, end: u32) {
        match scoping {
            Scoping::None => {}
            Scoping::Unit => self.leave_unit(end),
            Scoping::Block => self.step(end, ScopeStep::LeaveBlock),
            Scoping::PreprocIf => self.step(end, ScopeStep::LeavePreprocIf),
        }
    }

    /// A statement names more tables than oxabl reads, from byte `at`.
    pub(crate) fn give_up(&mut self, at: u32) {
        self.step(at, ScopeStep::GiveUp);
    }

    /// The dropped ranges of `from..to` that no statement has read. `ranges`
    /// are the ranges that the driver was made with.
    pub(crate) fn claim(&mut self, ranges: &[Span], from: u32, to: u32) -> SmallVec<[Span; 4]> {
        debug_assert_eq!(ranges.len(), self.read.len());
        let first = ranges.partition_point(|range| range.start < from);
        let mut claimed = SmallVec::new();
        for (range, read) in ranges.iter().zip(&mut self.read).skip(first) {
            if range.start >= to {
                break;
            }
            if range.end <= to && !*read {
                *read = true;
                claimed.push(*range);
            }
        }
        claimed
    }

    /// Whether every dropped range has been read.
    pub(crate) fn read_all(&self) -> bool {
        self.read.iter().all(|&read| read)
    }

    /// What the bound names give for the unqualified `written`: the answer and,
    /// for a lookup row, the answer or else the shadow.
    pub(crate) fn lookup(&self, schema: &Schema, written: &str) -> (Binding, Binding) {
        if written.contains('.') {
            return (Binding::None, Binding::None);
        }
        let found = self.bindings.lookup(written, schema);
        let row = match &found.binding {
            Binding::None => found.shadow,
            binding => binding.clone(),
        };
        (found.binding, row)
    }

    /// The walk looked up `written` at byte `at`, where it stands now, and got
    /// `resolution`.
    pub(crate) fn refer(
        &mut self,
        schema: &Schema,
        at: u32,
        written: &str,
        (resolution, key): &(TableResolution, LookupKey),
    ) {
        let (qualifier, table) = match written.split_once('.') {
            Some((qualifier, table)) => (Some(qualifier), table),
            None => (None, written),
        };
        let buffer = |id: TableId| BufferName {
            table: id,
            written: fold_atom(table),
            qualifier: match (qualifier, key.via) {
                (None, _) => QualifierName::None,
                (Some(_), None) => QualifierName::Logical,
                (Some(_), Some(LookupVia::DictDb)) => QualifierName::DictDb,
                (Some(alias), Some(LookupVia::Alias)) => QualifierName::Alias(fold_atom(alias)),
            },
        };
        // The table that the statement binds, or why oxabl does not know it.
        let bound: Result<TableId, NotKnownReason> = match *resolution {
            TableResolution::One(id) => Ok(id),
            TableResolution::Uncertain { best, reason } => {
                if abbreviates(schema, table, best) {
                    Err(reason)
                } else {
                    Ok(best)
                }
            }
            TableResolution::NotKnown { reason, .. } => Err(reason),
            // The compiler refuses the statement.
            TableResolution::Ambiguous { .. } => return,
        };
        let unknown = |reason, taint_at| NameStep::TaintWritten {
            table: fold_atom(table),
            qualified: qualifier.is_some(),
            reason,
            at: taint_at,
        };
        let form = self.at.form;
        let step = match (self.at.place, bound) {
            (Place::Unread, _) => return,
            (Place::Operand(operand, _), Ok(id)) => NameStep::Reference {
                form,
                operand,
                buffer: buffer(id),
            },
            (Place::Operand(operand, taint_at), Err(reason)) => {
                if !matches!(cell(form, operand, self.unit()), Cell::Open | Cell::Taint) {
                    return;
                }
                unknown(reason, taint_at)
            }
            (Place::Header(header), Ok(id)) => NameStep::Header {
                form: header,
                buffer: buffer(id),
            },
            (Place::Header(_), Err(reason)) => unknown(reason, TaintAt::Header),
            (Place::Event(event), Ok(id)) => NameStep::EventTable {
                event,
                buffer: buffer(id),
            },
            (Place::Event(_), Err(reason)) => unknown(reason, TaintAt::Statement),
        };
        self.log.name(&mut self.bindings, schema, at, step);
    }
}

/// The block that all of a statement is.
fn block_kind(kind: &StatementKind, pools: &StmtPool) -> Option<BlockKind> {
    Some(match kind {
        StatementKind::ForEach { .. } => BlockKind::For,
        StatementKind::Repeat { .. } => BlockKind::Repeat,
        StatementKind::Do { records, .. } => {
            match pools
                .header_records(*records)
                .first()
                .map(|record| record.strength)
            {
                None => BlockKind::Plain,
                Some(HeaderStrength::Strong) => BlockKind::DoFor,
                Some(HeaderStrength::Preselect) => BlockKind::DoPreselect,
            }
        }
        StatementKind::Catch { .. } | StatementKind::Finally { .. } => BlockKind::Plain,
        _ => return None,
    })
}

/// The unit that the action block of `ON` is, and the table that it opens.
pub(crate) fn trigger_unit(kind: &OnKind) -> Option<(UnitKind, Option<TriggerEvent>)> {
    match kind {
        OnKind::UiEvent {
            action: OnAction::Block(_),
            ..
        } => Some((UnitKind::UiTrigger, None)),
        OnKind::DbEvent {
            action: OnAction::Block(_),
            event,
            ..
        } => {
            let unit = match event {
                DbTriggerEvent::Assign => UnitKind::FieldTrigger,
                _ => UnitKind::TableTrigger,
            };
            Some((unit, Some(trigger_event(*event))))
        }
        _ => None,
    }
}

pub(crate) fn trigger_event(event: DbTriggerEvent) -> TriggerEvent {
    match event {
        DbTriggerEvent::Write => TriggerEvent::Write,
        DbTriggerEvent::Create => TriggerEvent::Create,
        DbTriggerEvent::Delete => TriggerEvent::Delete,
        DbTriggerEvent::Find => TriggerEvent::Find,
        DbTriggerEvent::Assign => TriggerEvent::Assign,
        DbTriggerEvent::ReplicationCreate => TriggerEvent::ReplicationCreate,
        _ => TriggerEvent::Other,
    }
}

/// The resolution that the bound names give in place of the schema's.
pub(crate) fn bound_resolution(
    schema: &Schema,
    written: &str,
    binding: Binding,
) -> Option<TableResolution> {
    let no_file = schema.a_database_has_no_file();
    let not_known = |candidates, truncated, reason| TableResolution::NotKnown {
        candidates,
        truncated,
        reason,
        qualifier_key: None,
    };
    Some(match binding {
        Binding::None => return None,
        Binding::Bound(best) if no_file => TableResolution::Uncertain {
            best,
            reason: NotKnownReason::NoFile,
        },
        Binding::Bound(id) => TableResolution::One(id),
        // Two buffers of an exact name are refused whatever a database with no
        // file holds. It may hold the name of an abbreviation.
        Binding::Many(candidates)
            if no_file && schema.tables_named(&fold_atom(written)).len() < 2 =>
        {
            not_known(candidates, false, NotKnownReason::NoFile)
        }
        Binding::Many(candidates) => TableResolution::Ambiguous {
            candidates,
            truncated: false,
        },
        Binding::Unknown => {
            let atom: OxablAtom = fold_atom(written);
            let (candidates, truncated) = schema.table_candidates(&atom);
            not_known(candidates, truncated, NotKnownReason::Binding)
        }
    })
}
