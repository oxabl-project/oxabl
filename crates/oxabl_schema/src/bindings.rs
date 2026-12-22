//! The binding of default buffers in a schema of two or more databases
//! (`docs/design/multi-database.md`, "The binding of a default buffer", "The
//! level of a buffer" and "A taint only takes answers away").
//!
//! [`Bindings`] is a state machine with no AST. `oxabl_semantic` and
//! `oxabl_scope` drive it, in multi mode only, so the two cannot read one name
//! in two ways.

use std::borrow::Cow;
use std::collections::BTreeMap;
use std::ops::Bound;

use oxabl_lexer::oxabl_atom::OxablAtom;
use smallvec::SmallVec;

use crate::database::{Candidates, DatabaseScope, Lookup, NotKnownReason};
use crate::schema::sort_table_ids;
use crate::{Schema, TableId, fold_atom};

mod form;
mod of;
mod operands;
pub use form::{Cell, Operand, StatementForm, TriggerEvent, cell, record_function_operand};
pub use operands::{
    OPERANDS_MAX, StatementOperands, TableOperand, range_operands, range_owner, statement_operands,
};

/// The most names that one unit binds, levels that one unit nests, entries of
/// one name and marks of the main block. Past it every later lookup is
/// [`Binding::Unknown`].
pub const BINDINGS_MAX: usize = 4096;

/// The kind of a unit, which has buffers of its own.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum UnitKind {
    /// The main block of a procedure file, a trigger procedure included.
    Main,
    Procedure,
    Function,
    Method,
    GetAccessor,
    SetAccessor,
    Constructor,
    Destructor,
    UiTrigger,
    /// A trigger of the `TRIGGERS:` phrase of `CREATE <widget>`.
    WidgetTrigger,
    /// The block of `ON <event> OF t`.
    TableTrigger,
    /// The block of `ON ASSIGN OF t.f`.
    FieldTrigger,
    /// The statements of a class outside its members.
    ClassBody,
}

/// The kind of a block inside a unit.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum BlockKind {
    For,
    Repeat,
    DoFor,
    DoPreselect,
    /// Every other `DO` block, `CATCH` and `FINALLY`.
    Plain,
    /// A block that no run covers.
    Undecided,
}

/// The lookup of a name among the bound names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Binding {
    /// No buffer of the name is bound: the schema decides.
    None,
    Bound(TableId),
    /// Two or more default buffers of one name, in connection order.
    Many(Candidates<TableId>),
    Unknown,
}

/// The answer of [`Bindings::lookup`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BoundName {
    pub binding: Binding,
    /// What the bound names give when an exact table name answered first;
    /// [`Binding::None`] otherwise.
    pub shadow: Binding,
}

/// How a reference writes the database of its table.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Qualifier<'a> {
    None,
    Logical,
    DictDb,
    Alias(&'a str),
}

/// The table that a reference names.
#[derive(Debug, Clone, Copy)]
pub struct Buffer<'a> {
    pub table: TableId,
    /// The table part of the name as the code writes it.
    pub written: &'a str,
    pub qualifier: Qualifier<'a>,
}

/// A table name of a statement whose table is not known.
#[derive(Debug, Clone, Copy)]
pub struct Written<'a> {
    /// The table part of the name as the code writes it.
    pub table: &'a str,
    /// The name has a database qualifier.
    pub qualified: bool,
    pub reason: NotKnownReason,
}

/// Where the text of a taint stands.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TaintAt {
    Statement,
    /// The header of the block that is entered last.
    Header,
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Via {
    DictDb,
    Alias(Box<str>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Made {
    /// A block header; the flag says it names its tables strongly, the other
    /// that the block is a `FOR` block.
    Header { strong: bool, for_block: bool },
    /// Step 5 or step 6, a reach, or a trigger's own table.
    Reference,
}

#[derive(Debug, Clone)]
enum EntryKind {
    Real {
        table: TableId,
        via: Option<Via>,
        made: Made,
        statement: u32,
    },
    Taint {
        table: TableId,
        /// The taint went to one level only.
        single: bool,
        /// Two tables of one name in one statement (MN12).
        twin: bool,
    },
    /// A statement whose table is not known, under the written name.
    Written {
        /// It covers only the names that the written name starts with.
        narrow: bool,
        /// Every candidate of its answer is known.
        known: bool,
    },
}

#[derive(Debug, Clone)]
struct Entry {
    level: usize,
    kind: EntryKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum MarkKind {
    Weak,
    Strong,
    UnknownTable,
    UnknownWritten { narrow: bool },
}

/// What an ended scope leaves in the main block.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Mark {
    /// `None` for [`MarkKind::UnknownWritten`].
    table: Option<TableId>,
    via: Option<Via>,
    kind: MarkKind,
    /// The scoping blocks around the block that ended, which are still open.
    /// The block itself is not here, so sibling blocks leave one mark.
    path: SmallVec<[u32; 4]>,
}

#[derive(Debug)]
struct Block {
    kind: BlockKind,
    serial: u32,
    /// The names with an entry at this level.
    names: Vec<Box<str>>,
}

type Names = BTreeMap<Box<str>, SmallVec<[Entry; 1]>>;
type Marks = BTreeMap<Box<str>, SmallVec<[Mark; 1]>>;

#[derive(Debug)]
struct Unit {
    kind: UnitKind,
    /// The includer may bind names that this main block cannot see.
    opaque: bool,
    blocks: Vec<Block>,
    names: Names,
}

/// What a reference needs to know about its row.
#[derive(Debug, Clone, Copy)]
struct Row {
    form: StatementForm,
    operand: Operand,
}

impl Row {
    fn is_find(self) -> bool {
        self.form == StatementForm::Find && self.operand == Operand::Record
    }

    /// The `open` rows that raise (MB57).
    fn opens_raised(self) -> bool {
        use StatementForm as S;
        match self.operand {
            Operand::Record => matches!(self.form, S::Find | S::Create | S::Delete),
            Operand::Available => true,
            _ => false,
        }
    }

    /// The `open` rows that MB61 placed at their innermost scoping block.
    fn is_scoped(self) -> bool {
        use StatementForm as S;
        match self.operand {
            Operand::Record => matches!(
                self.form,
                S::Find
                    | S::Create
                    | S::Delete
                    | S::Release
                    | S::Validate
                    | S::DefineDataSource
                    | S::DefineQuery
                    | S::Insert
            ),
            Operand::Source | Operand::Target => {
                matches!(self.form, S::BufferCopy | S::BufferCompare | S::RawTransfer)
            }
            Operand::BufferArgument => self.form == S::Run,
            Operand::BufferAttribute | Operand::Available | Operand::MarkedFunction => true,
            _ => false,
        }
    }

    /// The `record` cells that raise (MB29, MB47).
    fn raises(self) -> bool {
        use StatementForm as S;
        match self.operand {
            Operand::Where => matches!(self.form, S::Find | S::ForEach),
            _ => matches!(
                self.form,
                S::Display
                    | S::Message
                    | S::Put
                    | S::Update
                    | S::Set
                    | S::Assign
                    | S::Assignment
                    | S::If
                    | S::Export
                    | S::Publish
            ),
        }
    }

    /// Whether a run covers the reach of this row from a unit to the main
    /// block (MB09, MB39).
    fn reach_ran(self, unit: UnitKind) -> bool {
        use StatementForm as S;
        match self.form {
            S::Find | S::ForEach | S::DefineQuery => matches!(
                unit,
                UnitKind::Procedure | UnitKind::Function | UnitKind::UiTrigger
            ),
            S::Create
            | S::DefineFrame
            | S::Form
            | S::Enable
            | S::PromptFor
            | S::Disable
            | S::Color
            | S::Underline
            | S::Choose => unit == UnitKind::Procedure,
            _ => false,
        }
    }
}

/// One level of one unit.
#[derive(Debug, Clone, Copy)]
struct Slot {
    unit: usize,
    level: usize,
}

const MAIN_LEVEL: Slot = Slot { unit: 0, level: 0 };

/// Where a reference goes.
#[derive(Debug, Clone, Copy)]
enum Placement {
    /// The compiler refuses it, or it uses a live scope.
    Nothing,
    At(usize),
    Taint,
}

/// The buffer that a reference means.
struct Referenced {
    name: Box<str>,
    table: TableId,
    via: Option<Via>,
}

/// The default buffers that the statements of one file bind.
#[derive(Debug, Default)]
pub struct Bindings {
    units: Vec<Unit>,
    /// The marks of the main block.
    marks: Marks,
    mark_count: usize,
    statement: u32,
    block_serial: u32,
    preproc_ifs: u32,
    overflowed: bool,
}

/// `name` in lower case, borrowed when it already is.
fn folded(name: &str) -> Cow<'_, str> {
    if name.bytes().any(|byte| byte.is_ascii_uppercase()) {
        Cow::Owned(name.to_ascii_lowercase())
    } else {
        Cow::Borrowed(name)
    }
}

/// The entries of `map` whose key starts with `prefix`.
fn starting_with<'a, 'p, V>(
    map: &'a BTreeMap<Box<str>, V>,
    prefix: &'p str,
) -> impl Iterator<Item = (&'a str, &'a V)> + use<'a, 'p, V> {
    map.range::<str, _>((Bound::Included(prefix), Bound::Unbounded))
        .map(|(key, value)| (&**key, value))
        .take_while(move |(key, _)| key.starts_with(prefix))
}

/// The entries of `map` whose key is a shorter prefix of `name`.
fn prefixes_of<'a, V>(
    map: &'a BTreeMap<Box<str>, V>,
    name: &'a str,
) -> impl Iterator<Item = &'a V> {
    (1..name.len()).filter_map(move |end| map.get(name.get(..end)?))
}

/// The written entries that cover `name`, each with its level.
fn covering<'a>(names: &'a Names, name: &'a str) -> impl Iterator<Item = (usize, bool)> + 'a {
    // A shorter written name covers `name` when its cover is wide, a longer
    // one or the same one always.
    let shorter = prefixes_of(names, name)
        .flatten()
        .filter_map(|entry| match entry.kind {
            EntryKind::Written {
                narrow: false,
                known,
            } => Some((entry.level, known)),
            _ => None,
        });
    let longer = starting_with(names, name)
        .flat_map(|(_, entries)| entries)
        .filter_map(|entry| match entry.kind {
            EntryKind::Written { known, .. } => Some((entry.level, known)),
            _ => None,
        });
    shorter.chain(longer)
}

fn is_bound_entry(entry: &Entry) -> bool {
    !matches!(entry.kind, EntryKind::Written { .. })
}

fn has_bound_entry(entries: &SmallVec<[Entry; 1]>) -> bool {
    entries.iter().any(is_bound_entry)
}

/// The tables that an unqualified abbreviation can mean: each database gives
/// the one table of it that starts with `name`, or nothing. `None` when that
/// list is not complete, so no bound name can be left out.
fn abbreviated_tables(schema: &Schema, name: &OxablAtom) -> Option<Candidates<TableId>> {
    let answer = schema.lookup_table(name, DatabaseScope::Any);
    if answer.no_file {
        return None;
    }
    match answer.lookup {
        Lookup::None => Some(Candidates::new()),
        Lookup::One(table) => Some(std::iter::once(table).collect()),
        Lookup::Ambiguous {
            candidates,
            truncated: false,
        } => Some(candidates.into_iter().collect()),
        Lookup::Ambiguous { .. } | Lookup::NotKnown { .. } => None,
    }
}

/// What the entries of `level` give for their name.
fn decide<'a>(entries: impl Iterator<Item = &'a Entry>, level: usize, schema: &Schema) -> Binding {
    let mut tables: Candidates<TableId> = Candidates::new();
    let mut tainted: Option<TableId> = None;
    let mut taints_differ = false;
    for entry in entries.filter(|entry| entry.level == level) {
        match entry.kind {
            EntryKind::Real { table, .. } => {
                if !tables.contains(&table) {
                    tables.push(table);
                }
            }
            EntryKind::Taint { table, .. } => {
                taints_differ |= tainted.is_some_and(|other| other != table);
                tainted = Some(table);
            }
            EntryKind::Written { .. } => {}
        }
    }
    match (tables.len(), tainted) {
        (0, None) => Binding::None,
        (1, None) => Binding::Bound(tables[0]),
        (1, Some(table)) if table == tables[0] && !taints_differ => Binding::Bound(table),
        (_, None) => {
            sort_table_ids(&mut tables, &|a, b| {
                schema.database_of(a).cmp(&schema.database_of(b))
            });
            Binding::Many(tables)
        }
        (_, Some(_)) => Binding::Unknown,
    }
}

impl Bindings {
    pub fn new() -> Self {
        Bindings::default()
    }

    /// Whether the current unit is the main block of an include file that is
    /// read on its own.
    pub(crate) fn is_opaque(&self) -> bool {
        self.units.last().is_some_and(|unit| unit.opaque)
    }

    /// Enter a unit. `opaque` is the main block of an include file that is
    /// read on its own.
    pub fn enter_unit(&mut self, kind: UnitKind, opaque: bool) {
        if self.units.len() >= BINDINGS_MAX {
            self.overflowed = true;
        }
        self.units.push(Unit {
            kind,
            opaque,
            blocks: Vec::new(),
            names: Names::new(),
        });
    }

    /// # Panics
    /// When no unit is entered.
    pub fn leave_unit(&mut self) {
        assert!(!self.units.is_empty(), "no unit to leave");
        self.units.pop();
    }

    /// # Panics
    /// When no unit is entered.
    pub fn enter_block(&mut self, kind: BlockKind) {
        self.block_serial = self.block_serial.wrapping_add(1);
        let serial = self.block_serial;
        let unit = self.unit_mut();
        let deep = unit.blocks.len() >= BINDINGS_MAX;
        unit.blocks.push(Block {
            kind,
            serial,
            names: Vec::new(),
        });
        self.overflowed |= deep;
    }

    /// Leave the block that was entered last. Each of its entries leaves a
    /// mark in the main block.
    ///
    /// # Panics
    /// When no block is entered.
    pub fn leave_block(&mut self) {
        let level = self.unit().blocks.len();
        assert!(level > 0, "no block to leave");
        let is_main = self.in_main();
        let path = self.scoping_path(level.saturating_sub(1));
        let Some(block) = self.unit_mut().blocks.pop() else {
            return;
        };
        for name in block.names {
            let unit = self.unit_mut();
            let Some(entries) = unit.names.get_mut(&name) else {
                continue;
            };
            let ended: SmallVec<[Entry; 2]> = entries
                .iter()
                .filter(|entry| entry.level == level)
                .cloned()
                .collect();
            entries.retain(|entry| entry.level != level);
            if entries.is_empty() {
                unit.names.remove(&name);
            }
            if is_main {
                for entry in ended {
                    self.leave_mark(&name, entry.kind, &path);
                }
            }
        }
    }

    pub fn enter_preproc_if(&mut self) {
        self.preproc_ifs = self.preproc_ifs.saturating_add(1);
    }

    /// # Panics
    /// When no `&IF` is entered.
    pub fn leave_preproc_if(&mut self) {
        assert!(self.preproc_ifs > 0, "no &IF to leave");
        self.preproc_ifs -= 1;
    }

    /// Start the next statement: two tables of one name that one statement
    /// opens are not two buffers for sure.
    pub fn begin_statement(&mut self) {
        self.statement = self.statement.wrapping_add(1);
    }

    /// A statement names more tables than oxabl reads: every later lookup of
    /// the file is [`Binding::Unknown`].
    pub fn give_up(&mut self) {
        self.overflowed = true;
    }

    /// A statement of `form` names `buffer` at `operand`.
    pub fn reference(
        &mut self,
        schema: &Schema,
        form: StatementForm,
        operand: Operand,
        buffer: Buffer,
    ) {
        let row = Row { form, operand };
        match cell(form, operand, self.unit().kind) {
            Cell::Open => self.open(schema, row, buffer),
            Cell::Record => self.record(schema, row, buffer),
            Cell::Taint => {
                let header = matches!(
                    form,
                    StatementForm::ForEach
                        | StatementForm::DoPreselect
                        | StatementForm::RepeatPreselect
                        | StatementForm::DoFor
                        | StatementForm::RepeatFor
                ) && matches!(
                    operand,
                    Operand::Tail | Operand::Phrase | Operand::Of | Operand::By
                );
                let at = if header {
                    TaintAt::Header
                } else {
                    TaintAt::Statement
                };
                self.taint(schema, buffer.table, at);
            }
            Cell::None | Cell::Query | Cell::Error => {}
        }
    }

    /// A header of the block that was entered last names `buffer`.
    pub fn header(&mut self, schema: &Schema, form: StatementForm, buffer: Buffer) {
        let unit = self.unit();
        match cell(form, Operand::Record, unit.kind) {
            Cell::Open => {}
            Cell::Taint => return self.taint(schema, buffer.table, TaintAt::Header),
            Cell::None | Cell::Record | Cell::Query | Cell::Error => return,
        }
        if self.preproc_ifs > 0 || self.in_undecided_block() {
            return self.taint(schema, buffer.table, TaintAt::Header);
        }
        let level = if self.in_main() {
            self.unit().blocks.len()
        } else {
            0
        };
        let strong = matches!(form, StatementForm::DoFor | StatementForm::RepeatFor);
        let for_block = form == StatementForm::ForEach;
        let referenced = self.referenced(schema, buffer, level);
        let Some(referenced) = referenced else {
            return self.taint(schema, buffer.table, TaintAt::Header);
        };
        self.push_real(level, &referenced, Made::Header { strong, for_block });
        let row = Row {
            form,
            operand: Operand::Record,
        };
        self.reach(row, &referenced);
    }

    /// The table of a trigger, opened at the start of its block, or of a
    /// trigger procedure, opened at the start of the main block.
    pub fn open_event_table(&mut self, schema: &Schema, event: TriggerEvent, buffer: Buffer) {
        let kind = self.unit().kind;
        let parent = self
            .units
            .len()
            .checked_sub(2)
            .map(|at| self.units[at].kind);
        let decided = match (kind, event) {
            (UnitKind::Main, TriggerEvent::Other) => false,
            (UnitKind::Main, _) => true,
            (_, TriggerEvent::Write | TriggerEvent::Create) => true,
            (_, TriggerEvent::Delete | TriggerEvent::Find) => true,
            (_, TriggerEvent::Assign) => {
                matches!(parent, Some(UnitKind::Main | UnitKind::Procedure))
            }
            (_, TriggerEvent::ReplicationCreate | TriggerEvent::Other) => false,
        };
        // A run covers the block of a trigger in these units only.
        let parent_ran = matches!(
            parent,
            None | Some(
                UnitKind::Main | UnitKind::Procedure | UnitKind::UiTrigger | UnitKind::Method
            )
        );
        if decided
            && parent_ran
            && self.preproc_ifs == 0
            && let Some(referenced) = self.referenced(schema, buffer, 0)
        {
            return self.push_real(0, &referenced, Made::Reference);
        }
        let name = self.table_name(schema, buffer.table);
        let slot = Slot {
            unit: self.units.len() - 1,
            level: 0,
        };
        self.push_taint(slot, &name, buffer.table, true);
    }

    /// A statement that no run covers names `table`.
    pub fn taint(&mut self, schema: &Schema, table: TableId, at: TaintAt) {
        let name = self.table_name(schema, table);
        let levels = self.taint_levels(at);
        let single = levels.len() == 1;
        let unit = self.units.len() - 1;
        for level in levels {
            self.push_taint(Slot { unit, level }, &name, table, single);
        }
        if !self.in_main() && self.has_main() {
            self.push_taint(MAIN_LEVEL, &name, table, true);
        }
    }

    /// A statement names a table that oxabl does not know.
    pub fn taint_written(&mut self, schema: &Schema, written: Written, at: TaintAt) {
        let table: Box<str> = folded(written.table).into();
        let no_file = schema.a_database_has_no_file();
        let narrow =
            !written.qualified && !no_file && !schema.tables_named(&fold_atom(&table)).is_empty();
        let known = match written.reason {
            NotKnownReason::Binding
            | NotKnownReason::TooManyCandidates
            | NotKnownReason::FieldPositionAbbreviation
            | NotKnownReason::Fragment
            | NotKnownReason::UnreadBase => true,
            NotKnownReason::UnknownQualifier
            | NotKnownReason::NoFileQualifier
            | NotKnownReason::NoFile
            | NotKnownReason::MetaschemaAbbreviation
            | NotKnownReason::UnknownSequenceDatabase => false,
        };
        let kind = EntryKind::Written { narrow, known };
        let levels = match at {
            TaintAt::Header if self.in_main() => SmallVec::from_slice(&[self.unit().blocks.len()]),
            _ => self.taint_levels(at),
        };
        for level in levels {
            self.push_entry(level, &table, kind.clone());
        }
        if !self.in_main() && self.has_main() {
            self.push_entry_in(MAIN_LEVEL, &table, kind);
        }
    }

    /// What the bound names give for `name`, an unqualified table name.
    pub fn lookup(&self, name: &str, schema: &Schema) -> BoundName {
        let answer = |binding| BoundName {
            binding,
            shadow: Binding::None,
        };
        let Some(unit) = self.units.last() else {
            return answer(Binding::None);
        };
        if self.overflowed {
            return answer(Binding::Unknown);
        }
        let name = folded(name);
        let atom = fold_atom(&name);
        let tables = schema.tables_named(&atom);
        let one_user_table = tables.len() == 1 && !tables[0].is_builtin();
        let no_file = schema.a_database_has_no_file();
        let bound = self.bound_names(unit, (&name, &atom), tables.len(), schema);
        // Step 0: an exact name of one table, which a binding cannot change.
        if one_user_table
            && !(unit.opaque && no_file)
            && covering(&unit.names, &name).all(|(_, known)| known && !no_file)
        {
            return BoundName {
                binding: Binding::None,
                shadow: bound,
            };
        }
        if bound == Binding::None && unit.opaque && tables.len() != 1 {
            // The includer may bind the name, or a longer one.
            let unknown = schema.lookup_table(&atom, DatabaseScope::Any).lookup != Lookup::None;
            if unknown {
                return answer(Binding::Unknown);
            }
        }
        answer(bound)
    }

    /// Steps 1 to 4 of the lookup. `exact` is how many tables have the name.
    fn bound_names(
        &self,
        unit: &Unit,
        (name, atom): (&str, &OxablAtom),
        exact: usize,
        schema: &Schema,
    ) -> Binding {
        let names = &unit.names;
        let own = names.get(name).filter(|entries| has_bound_entry(entries));
        let written_level = covering(names, name).map(|(level, _)| level).max();
        if own.is_some() || written_level.is_some() {
            let own_level = own.and_then(|entries| {
                let bound = entries.iter().filter(|entry| is_bound_entry(entry));
                bound.map(|entry| entry.level).max()
            });
            return match own {
                Some(entries) if own_level > written_level => {
                    decide(entries.iter(), own_level.unwrap_or(0), schema)
                }
                _ => Binding::Unknown,
            };
        }
        if exact > 0 {
            // Step 2. No run has two tables of an exact name beside a binding
            // of a longer one.
            let mut longer =
                starting_with(names, name).filter(|(_, entries)| has_bound_entry(entries));
            return if exact > 1 && longer.next().is_some() {
                Binding::Unknown
            } else {
                Binding::None
            };
        }
        // Step 3. A bound name only chooses among the tables that the schema
        // gives for the abbreviation.
        let tables = abbreviated_tables(schema, atom);
        let counts = |entry: &&Entry| match entry.kind {
            EntryKind::Real { table, .. } | EntryKind::Taint { table, .. } => {
                tables.as_ref().is_none_or(|tables| tables.contains(&table))
            }
            EntryKind::Written { .. } => false,
        };
        let mut longer =
            starting_with(names, name).filter(|(_, entries)| entries.iter().any(|e| counts(&e)));
        match (longer.next(), longer.next()) {
            (Some((_, entries)), None) => {
                let level = entries.iter().filter(counts).map(|entry| entry.level).max();
                decide(entries.iter().filter(counts), level.unwrap_or(0), schema)
            }
            (Some(_), Some(_)) => Binding::Unknown,
            (None, _) => Binding::None,
        }
    }

    fn unit(&self) -> &Unit {
        assert!(!self.units.is_empty(), "no unit is entered");
        &self.units[self.units.len() - 1]
    }

    fn unit_mut(&mut self) -> &mut Unit {
        let last = self.units.len().checked_sub(1);
        assert!(last.is_some(), "no unit is entered");
        &mut self.units[last.unwrap_or(0)]
    }

    fn in_main(&self) -> bool {
        self.unit().kind == UnitKind::Main
    }

    /// Whether the units of this file reach a main block.
    fn has_main(&self) -> bool {
        self.units
            .first()
            .is_some_and(|unit| unit.kind == UnitKind::Main)
    }

    fn in_undecided_block(&self) -> bool {
        let blocks = &self.unit().blocks;
        blocks
            .iter()
            .any(|block| block.kind == BlockKind::Undecided)
    }

    /// The level of the innermost scoping block of the current unit.
    fn scoping_level(&self) -> usize {
        if !self.in_main() {
            return 0;
        }
        let blocks = &self.unit().blocks;
        blocks
            .iter()
            .rposition(|block| matches!(block.kind, BlockKind::For | BlockKind::Repeat))
            .map_or(0, |at| at + 1)
    }

    /// The serials of the scoping blocks among the first `depth` blocks.
    fn scoping_path(&self, depth: usize) -> SmallVec<[u32; 4]> {
        self.unit().blocks[..depth]
            .iter()
            .filter(|block| matches!(block.kind, BlockKind::For | BlockKind::Repeat))
            .map(|block| block.serial)
            .collect()
    }

    /// Each level that a taint goes to.
    fn taint_levels(&self, at: TaintAt) -> SmallVec<[usize; 4]> {
        let mut levels = SmallVec::from_slice(&[0]);
        if !self.in_main() {
            return levels;
        }
        let blocks = &self.unit().blocks;
        let undecided = self.in_undecided_block();
        for (at_block, block) in blocks.iter().enumerate() {
            let innermost = at_block + 1 == blocks.len();
            let scoping = matches!(block.kind, BlockKind::For | BlockKind::Repeat);
            let here = innermost && (at == TaintAt::Header || undecided);
            if scoping || here || block.kind == BlockKind::Undecided {
                levels.push(at_block + 1);
            }
        }
        levels
    }

    fn table_name(&self, schema: &Schema, table: TableId) -> Box<str> {
        let found = schema.get_by_id(table);
        assert!(found.is_some(), "a table of another schema");
        found.map_or_else(Box::default, |table| Box::from(&*table.name))
    }

    /// The entry that decides `name`: the one of step 1 or step 3.
    fn deciding<'a>(&'a self, name: &str, table: TableId) -> Option<&'a Entry> {
        let names = &self.unit().names;
        let entries = match names.get(name).filter(|entries| has_bound_entry(entries)) {
            Some(entries) => entries,
            None => {
                let mut longer =
                    starting_with(names, name).filter(|(_, entries)| has_bound_entry(entries));
                match (longer.next(), longer.next()) {
                    (Some((_, entries)), None) => entries,
                    _ => return None,
                }
            }
        };
        let of_table = entries.iter().filter(
            |entry| matches!(entry.kind, EntryKind::Real { table: other, .. } if other == table),
        );
        // The innermost level decides, and there the buffer of the logical
        // name comes first.
        of_table.max_by_key(|entry| {
            let plain = matches!(entry.kind, EntryKind::Real { via: None, .. });
            (entry.level, plain)
        })
    }

    /// The buffer that `buffer` means: its table and the alias it goes
    /// through. `None` when a run does not decide the alias, so the reference
    /// is a taint. `scoping` is the innermost scoping level of the reference.
    fn referenced(&self, schema: &Schema, buffer: Buffer, scoping: usize) -> Option<Referenced> {
        let name = self.table_name(schema, buffer.table);
        let via = match buffer.qualifier {
            Qualifier::Logical => None,
            Qualifier::DictDb => Some(Via::DictDb),
            Qualifier::Alias(alias) => Some(Via::Alias(folded(alias).into())),
            Qualifier::None => {
                let written = folded(buffer.written);
                match self
                    .deciding(&written, buffer.table)
                    .map(|entry| (entry.level, &entry.kind))
                {
                    Some((
                        level,
                        EntryKind::Real {
                            via: Some(via),
                            made,
                            ..
                        },
                    )) => {
                        // MB64: an entry at the main level. MB65: the header
                        // of a `FOR` block around the reference.
                        let main_level = level == 0 && scoping == 0;
                        let for_header = matches!(
                            made,
                            Made::Header {
                                for_block: true,
                                ..
                            }
                        );
                        if !(main_level || for_header || !self.in_main()) {
                            return None;
                        }
                        Some(via.clone())
                    }
                    _ => None,
                }
            }
        };
        Some(Referenced {
            name,
            table: buffer.table,
            via,
        })
    }

    /// Whether a level that holds the reference has a scope of the buffer.
    fn live(&self, referenced: &Referenced) -> bool {
        let entries = self.unit().names.get(&referenced.name);
        entries.into_iter().flatten().any(|entry| {
            matches!(
                &entry.kind,
                EntryKind::Real { table, via, .. }
                    if *table == referenced.table && *via == referenced.via
            )
        })
    }

    /// Whether a live taint holds the table of the reference.
    fn tainted(&self, referenced: &Referenced) -> bool {
        let entries = self.unit().names.get(&referenced.name);
        entries.into_iter().flatten().any(|entry| {
            matches!(entry.kind, EntryKind::Taint { table, twin: false, .. } if table == referenced.table)
        })
    }

    /// The marks of the buffer: `None` when the reference is a taint, because
    /// an unknown mark covers its table or another alias has its marks.
    fn marks_of(&self, referenced: &Referenced) -> Option<SmallVec<[&Mark; 2]>> {
        if !self.in_main() {
            return Some(SmallVec::new());
        }
        self.main_marks(referenced)
    }

    fn main_marks(&self, referenced: &Referenced) -> Option<SmallVec<[&Mark; 2]>> {
        let name = &*referenced.name;
        let unknown_written = |mark: &Mark, wide_only: bool| match mark.kind {
            MarkKind::UnknownWritten { narrow } => !(wide_only && narrow),
            _ => false,
        };
        if prefixes_of(&self.marks, name)
            .flatten()
            .any(|mark| unknown_written(mark, true))
        {
            return None;
        }
        if starting_with(&self.marks, name)
            .filter(|(key, _)| *key != name)
            .flat_map(|(_, marks)| marks)
            .any(|mark| unknown_written(mark, false))
        {
            return None;
        }
        let mut own = SmallVec::new();
        let mut other_alias = false;
        for mark in self.marks.get(name).into_iter().flatten() {
            match mark.kind {
                MarkKind::UnknownWritten { .. } => return None,
                _ if mark.table != Some(referenced.table) => {}
                MarkKind::UnknownTable => return None,
                _ if mark.via != referenced.via => other_alias = true,
                _ => own.push(mark),
            }
        }
        if own.is_empty() && other_alias {
            return None;
        }
        Some(own)
    }

    /// The innermost scoping block that holds both the block of `mark` and
    /// the reference, as a level.
    fn raise_target(&self, mark: &Mark) -> usize {
        let blocks = &self.unit().blocks;
        blocks
            .iter()
            .rposition(|block| {
                matches!(block.kind, BlockKind::For | BlockKind::Repeat)
                    && mark.path.contains(&block.serial)
            })
            .map_or(0, |at| at + 1)
    }

    /// The one target of the weak marks, when they agree.
    fn one_target(&self, marks: &[&Mark]) -> Placement {
        let mut targets = marks.iter().map(|mark| self.raise_target(mark));
        let Some(first) = targets.next() else {
            return Placement::Nothing;
        };
        if targets.all(|target| target == first) {
            Placement::At(first)
        } else {
            Placement::Taint
        }
    }

    /// Steps 4 to 6 for an `open`.
    fn place_open(&self, row: Row, referenced: &Referenced) -> Placement {
        if !self.in_main() {
            return Placement::At(0);
        }
        let Some(marks) = self.marks_of(referenced) else {
            return Placement::Taint;
        };
        let scoping = self.scoping_level();
        let strong: SmallVec<[&Mark; 2]> = marks
            .iter()
            .copied()
            .filter(|mark| mark.kind == MarkKind::Strong)
            .collect();
        if !strong.is_empty() {
            // Step 4, which ran `FIND` with one mark only.
            if !row.is_find() || marks.len() != 1 {
                return Placement::Taint;
            }
            let path = self.scoping_path(self.unit().blocks.len());
            // The innermost scoping block holds the block that ended: 244.
            let holds = path
                .last()
                .is_none_or(|serial| strong[0].path.contains(serial));
            return if holds {
                Placement::Nothing
            } else {
                Placement::At(scoping)
            };
        }
        if !marks.is_empty() {
            // Step 5.
            return if row.opens_raised() || scoping == 0 {
                self.one_target(&marks)
            } else {
                Placement::Taint
            };
        }
        // Step 6.
        if row.is_scoped() || scoping == 0 {
            Placement::At(scoping)
        } else {
            Placement::Taint
        }
    }

    fn open(&mut self, schema: &Schema, row: Row, buffer: Buffer) {
        if self.preproc_ifs > 0 || self.in_undecided_block() {
            return self.taint(schema, buffer.table, TaintAt::Statement);
        }
        let Some(referenced) = self.referenced(schema, buffer, self.scoping_level()) else {
            return self.taint(schema, buffer.table, TaintAt::Statement);
        };
        // Step 3. A `FIND` of the buffer of a `FOR` header is refused.
        if !self.live(&referenced) {
            match self.place_open(row, &referenced) {
                Placement::Nothing if !self.tainted(&referenced) => {}
                Placement::Nothing | Placement::Taint => {
                    return self.taint(schema, buffer.table, TaintAt::Statement);
                }
                Placement::At(level) => {
                    let unit = self.units.len() - 1;
                    if !self.end_taint(unit, &referenced, level) {
                        return self.taint(schema, buffer.table, TaintAt::Statement);
                    }
                    self.push_real(level, &referenced, Made::Reference);
                }
            }
        }
        self.reach(row, &referenced);
    }

    /// Steps 3 to 5 for a `record` cell of the main block.
    fn record(&mut self, schema: &Schema, row: Row, buffer: Buffer) {
        let scoping = self.scoping_level();
        let Some(referenced) = self.referenced(schema, buffer, scoping) else {
            return self.taint(schema, buffer.table, TaintAt::Statement);
        };
        if self.live(&referenced) {
            return;
        }
        if self.tainted(&referenced) {
            return self.taint(schema, buffer.table, TaintAt::Statement);
        }
        let placement = match self.marks_of(&referenced) {
            None => Placement::Taint,
            Some(marks) if marks.is_empty() => Placement::Nothing,
            Some(marks) if marks.iter().any(|mark| mark.kind == MarkKind::Strong) => {
                // Step 4: `DISPLAY` is refused (232), but a run did not cover
                // one in a block after a strong and a weak mark.
                let weak = marks.iter().any(|mark| mark.kind == MarkKind::Weak);
                if row.form == StatementForm::Display && (!weak || scoping == 0) {
                    Placement::Nothing
                } else {
                    Placement::Taint
                }
            }
            Some(marks) if row.raises() => self.one_target(&marks),
            Some(_) => Placement::Taint,
        };
        match placement {
            Placement::Nothing => {}
            Placement::Taint => self.taint(schema, buffer.table, TaintAt::Statement),
            Placement::At(level) => {
                let undecided = self.preproc_ifs > 0 || self.in_undecided_block();
                if undecided {
                    return self.taint(schema, buffer.table, TaintAt::Statement);
                }
                self.push_real(level, &referenced, Made::Reference);
            }
        }
    }

    /// End the live taints of the table for an `open` at `level` of `unit`.
    /// `false` when a taint does not allow it, so the `open` is a taint too.
    fn end_taint(&mut self, unit: usize, referenced: &Referenced, level: usize) -> bool {
        let Some(entries) = self.units[unit].names.get_mut(&referenced.name) else {
            return true;
        };
        let of_table = |entry: &Entry| {
            matches!(
                entry.kind,
                EntryKind::Taint { table, twin: false, .. } if table == referenced.table
            )
        };
        let ends = |entry: &Entry| {
            entry.level == level && matches!(entry.kind, EntryKind::Taint { single: true, .. })
        };
        if !entries.iter().filter(|entry| of_table(entry)).all(ends) {
            return false;
        }
        entries.retain(|entry| !of_table(entry));
        true
    }

    /// The reach of an `open` in a unit to the main block (step 2).
    fn reach(&mut self, row: Row, referenced: &Referenced) {
        if self.in_main() || !self.has_main() {
            return;
        }
        let main = &self.units[0];
        let entries = main.names.get(&referenced.name);
        let mut held = false;
        let mut strong_live = false;
        let mut at_main_level = false;
        for entry in entries.into_iter().flatten() {
            let EntryKind::Real {
                table, via, made, ..
            } = &entry.kind
            else {
                continue;
            };
            if *table != referenced.table {
                continue;
            }
            match entry.level {
                0 => at_main_level |= *via == referenced.via,
                level => {
                    held |= main.blocks[level - 1].kind == BlockKind::DoFor;
                    strong_live |= matches!(made, Made::Header { strong: true, .. });
                }
            }
        }
        // A trigger that names the buffer of a live `DO FOR` is refused (3508).
        if held {
            return;
        }
        let strong_mark = self
            .main_marks(referenced)
            .is_none_or(|marks| marks.iter().any(|mark| mark.kind == MarkKind::Strong));
        // MB59 did not run a trigger beside a live `REPEAT FOR` of the buffer.
        let decided = row.reach_ran(self.unit().kind) && !strong_mark && !strong_live;
        if decided && at_main_level {
            return;
        }
        if decided && self.end_taint(0, referenced, 0) {
            let real = EntryKind::Real {
                table: referenced.table,
                via: referenced.via.clone(),
                made: Made::Reference,
                statement: self.statement,
            };
            self.push_entry_in(MAIN_LEVEL, &referenced.name, real);
        } else {
            self.push_taint(MAIN_LEVEL, &referenced.name, referenced.table, true);
        }
    }

    fn push_real(&mut self, level: usize, referenced: &Referenced, made: Made) {
        let statement = self.statement;
        let table = referenced.table;
        let name = &referenced.name;
        let twin = self
            .unit()
            .names
            .get(name)
            .into_iter()
            .flatten()
            .any(|entry| {
                entry.level == level
                    && matches!(
                        entry.kind,
                        EntryKind::Real { table: other, statement: at, .. }
                            if at == statement && other != table
                    )
            });
        self.push_entry(
            level,
            name,
            EntryKind::Real {
                table,
                via: referenced.via.clone(),
                made,
                statement,
            },
        );
        if twin {
            let kind = EntryKind::Taint {
                table,
                single: true,
                twin: true,
            };
            self.push_entry(level, name, kind);
        }
    }

    /// A taint of `table` at `slot`: a second one there is the same entry.
    fn push_taint(&mut self, slot: Slot, name: &str, table: TableId, single: bool) {
        let Slot { unit, level } = slot;
        let entries = self.units[unit].names.get_mut(name);
        let same = entries.into_iter().flatten().find(|entry| {
            entry.level == level
                && matches!(
                    entry.kind,
                    EntryKind::Taint { table: other, twin: false, .. } if other == table
                )
        });
        if let Some(Entry {
            kind: EntryKind::Taint { single: one, .. },
            ..
        }) = same
        {
            *one &= single;
            return;
        }
        let kind = EntryKind::Taint {
            table,
            single,
            twin: false,
        };
        self.push_entry_in(slot, name, kind);
    }

    /// Add an entry at `level` of the current unit.
    fn push_entry(&mut self, level: usize, name: &str, kind: EntryKind) {
        let unit = self.units.len() - 1;
        self.push_entry_in(Slot { unit, level }, name, kind);
    }

    fn push_entry_in(&mut self, slot: Slot, name: &str, kind: EntryKind) {
        let level = slot.level;
        let unit = &mut self.units[slot.unit];
        assert!(level <= unit.blocks.len(), "a level that is not open");
        if !unit.names.contains_key(name) {
            if unit.names.len() >= BINDINGS_MAX {
                self.overflowed = true;
                return;
            }
            unit.names.insert(Box::from(name), SmallVec::new());
        }
        let Some(entries) = unit.names.get_mut(name) else {
            return;
        };
        if let EntryKind::Written { narrow, known } = kind {
            let repeated = entries.iter().any(|entry| {
                entry.level == level
                    && matches!(entry.kind, EntryKind::Written { narrow: a, known: b } if a == narrow && b == known)
            });
            if repeated {
                return;
            }
        }
        if entries.len() >= BINDINGS_MAX {
            self.overflowed = true;
            return;
        }
        let first_at_level = !entries.iter().any(|entry| entry.level == level);
        entries.push(Entry { level, kind });
        if first_at_level && level > 0 {
            unit.blocks[level - 1].names.push(Box::from(name));
        }
    }

    fn leave_mark(&mut self, name: &str, kind: EntryKind, path: &SmallVec<[u32; 4]>) {
        // The scope of a reference replaces the weak marks of its buffer.
        let replaces = matches!(
            kind,
            EntryKind::Real {
                made: Made::Reference,
                ..
            }
        );
        let mark = match kind {
            EntryKind::Real {
                table, via, made, ..
            } => Mark {
                table: Some(table),
                via,
                kind: match made {
                    Made::Header { strong: true, .. } => MarkKind::Strong,
                    Made::Header { strong: false, .. } | Made::Reference => MarkKind::Weak,
                },
                path: path.clone(),
            },
            EntryKind::Taint { twin: true, .. } => return,
            EntryKind::Taint { table, .. } => Mark {
                table: Some(table),
                via: None,
                kind: MarkKind::UnknownTable,
                path: SmallVec::new(),
            },
            EntryKind::Written { narrow, .. } => Mark {
                table: None,
                via: None,
                kind: MarkKind::UnknownWritten { narrow },
                path: SmallVec::new(),
            },
        };
        if !self.marks.contains_key(name) {
            self.marks.insert(Box::from(name), SmallVec::new());
        }
        let Some(marks) = self.marks.get_mut(name) else {
            return;
        };
        let before = marks.len();
        if replaces {
            marks.retain(|old| {
                !(old.kind == MarkKind::Weak && old.table == mark.table && old.via == mark.via)
            });
        }
        self.mark_count -= before - marks.len();
        if marks.contains(&mark) {
            return;
        }
        if self.mark_count >= BINDINGS_MAX {
            self.overflowed = true;
            return;
        }
        marks.push(mark);
        self.mark_count += 1;
    }
}
