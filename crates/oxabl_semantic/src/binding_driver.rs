//! What the resolve pass tells [`oxabl_schema::Bindings`], which keeps the
//! default buffers of a schema of two or more databases
//! (`docs/design/multi-database.md`, "The binding of a default buffer").

use oxabl_ast::{
    DbTriggerEvent, HeaderStrength, OnAction, OnKind, Span, Statement, StatementKind, StmtPool,
};
use oxabl_lexer::oxabl_atom::OxablAtom;
use oxabl_lexer::{Kind, Token};
use oxabl_schema::{
    Binding, Bindings, BlockKind, Buffer, Cell, LookupKey, LookupVia, NotKnownReason, Operand,
    Qualifier, Schema, StatementForm, TableId, TaintAt, TriggerEvent, UnitKind, Written, cell,
    fold_atom,
};
use smallvec::SmallVec;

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
        let mut driver = Box::new(Driver {
            bindings: Bindings::new(),
            tokens,
            units: SmallVec::new(),
            at: Position {
                form: StatementForm::Expression,
                place: Place::Operand(Operand::Field, TaintAt::Statement),
            },
            read: vec![false; ranges.len()],
        });
        driver.enter_unit(main, opaque);
        driver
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

    pub(crate) fn enter_unit(&mut self, kind: UnitKind, opaque: bool) {
        self.units.push(kind);
        self.bindings.enter_unit(kind, opaque);
    }

    pub(crate) fn leave_unit(&mut self) {
        self.bindings.leave_unit();
        self.units.pop();
    }

    /// Start `stmt`, and enter the unit or the block that all of it is. A
    /// trigger and a property accessor are a part of their statement, so the
    /// walk enters those itself.
    pub(crate) fn enter(&mut self, stmt: &Statement, pools: &StmtPool) -> Scoping {
        self.bindings.begin_statement();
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
                self.bindings.enter_preproc_if();
                return Scoping::PreprocIf;
            }
            other => {
                let Some(block) = block_kind(other, pools) else {
                    return Scoping::None;
                };
                self.bindings.enter_block(block);
                return Scoping::Block;
            }
        };
        self.enter_unit(unit, false);
        Scoping::Unit
    }

    pub(crate) fn leave(&mut self, scoping: Scoping) {
        match scoping {
            Scoping::None => {}
            Scoping::Unit => self.leave_unit(),
            Scoping::Block => self.bindings.leave_block(),
            Scoping::PreprocIf => self.bindings.leave_preproc_if(),
        }
    }

    /// A statement names more tables than oxabl reads.
    pub(crate) fn give_up(&mut self) {
        self.bindings.give_up();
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

    /// The walk looked up `written` where it stands now and got `resolution`.
    pub(crate) fn refer(
        &mut self,
        schema: &Schema,
        written: &str,
        resolution: &TableResolution,
        key: &LookupKey,
    ) {
        let (qualifier, table) = match written.split_once('.') {
            Some((qualifier, table)) => (Some(qualifier), table),
            None => (None, written),
        };
        let folded = qualifier.map(fold_atom);
        let buffer = |id: TableId| Buffer {
            table: id,
            written: table,
            qualifier: match (&folded, key.via) {
                (None, _) => Qualifier::None,
                (Some(_), None) => Qualifier::Logical,
                (Some(_), Some(LookupVia::DictDb)) => Qualifier::DictDb,
                (Some(alias), Some(LookupVia::Alias)) => Qualifier::Alias(alias.as_str()),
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
        let unknown = |reason| Written {
            table,
            qualified: qualifier.is_some(),
            reason,
        };
        let form = self.at.form;
        match (self.at.place, bound) {
            (Place::Unread, _) => {}
            (Place::Operand(operand, _), Ok(id)) => {
                self.bindings.reference(schema, form, operand, buffer(id));
            }
            (Place::Operand(operand, at), Err(reason)) => {
                if matches!(cell(form, operand, self.unit()), Cell::Open | Cell::Taint) {
                    self.bindings.taint_written(schema, unknown(reason), at);
                }
            }
            (Place::Header(header), Ok(id)) => self.bindings.header(schema, header, buffer(id)),
            (Place::Header(_), Err(reason)) => {
                self.bindings
                    .taint_written(schema, unknown(reason), TaintAt::Header);
            }
            (Place::Event(event), Ok(id)) => {
                self.bindings.open_event_table(schema, event, buffer(id));
            }
            (Place::Event(_), Err(reason)) => {
                self.bindings
                    .taint_written(schema, unknown(reason), TaintAt::Statement);
            }
        }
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
