//! The tables whose default buffer the statements before a use put in scope,
//! for a schema of one database. An unqualified field may name a field of any
//! of them. (`oxabl_schema::Bindings` follows the buffers of two or more.)
//!
//! The walk goes in the order of the text. A routine (a procedure, function,
//! method, property accessor or trigger) starts with no table, and what it
//! opens reaches the rest of the main block too. A table of a `DO FOR`, `REPEAT
//! FOR` or table trigger block is in scope for that block only.

use oxabl_schema::TableId;
use smallvec::SmallVec;

use crate::resolve::ScopeBareFields;

#[derive(Default)]
pub(crate) struct Unit {
    /// Every table in scope, each once.
    visible: ScopeBareFields,
    /// The tables of the blocks around the walk that end with their block, and
    /// whether the block is what made each one visible.
    strong: SmallVec<[(TableId, bool); 2]>,
}

impl Unit {
    fn is_strong(&self, table: TableId) -> bool {
        self.strong.iter().any(|&(strong, _)| strong == table)
    }

    /// Returns whether `table` was not in scope before.
    fn show(&mut self, table: TableId) -> bool {
        let hidden = !self.visible.schema_tables.contains(&table);
        if hidden {
            self.visible.schema_tables.push(table);
        }
        hidden
    }
}

#[derive(Default)]
pub(crate) struct RecordScope {
    main: Unit,
    routine: Option<Unit>,
}

impl RecordScope {
    fn unit(&mut self) -> &mut Unit {
        self.routine.as_mut().unwrap_or(&mut self.main)
    }

    pub(crate) fn in_routine(&self) -> bool {
        self.routine.is_some()
    }

    /// A statement here put the default buffer of `table` in scope.
    pub(crate) fn open(&mut self, table: TableId) {
        let unit = self.unit();
        // A table that a routine already sees is in the main block's set too, or
        // is the buffer of a block, which ends with the block.
        if unit.is_strong(table) || !unit.show(table) {
            return;
        }
        if self.in_routine() {
            self.main.show(table);
        }
    }

    /// Returns what [`Self::leave_routine`] takes: the routine around this one.
    pub(crate) fn enter_routine(&mut self) -> Option<Unit> {
        self.routine.replace(Unit::default())
    }

    pub(crate) fn leave_routine(&mut self, outer: Option<Unit>) {
        debug_assert!(self.routine.is_some());
        self.routine = outer;
    }

    /// Returns what [`Self::leave_strong`] takes.
    pub(crate) fn strong_depth(&mut self) -> usize {
        self.unit().strong.len()
    }

    /// A block here holds the buffer of `table`.
    pub(crate) fn enter_strong(&mut self, table: TableId) {
        let unit = self.unit();
        let shown = unit.show(table);
        unit.strong.push((table, shown));
    }

    /// End the blocks entered since `depth`.
    pub(crate) fn leave_strong(&mut self, depth: usize) {
        let unit = self.unit();
        debug_assert!(depth <= unit.strong.len());
        for (table, shown) in unit.strong.drain(depth..) {
            if shown {
                unit.visible.schema_tables.retain(|&mut t| t != table);
            }
        }
    }

    /// The records in scope where the walk stands.
    pub(crate) fn visible(&self) -> &ScopeBareFields {
        &self.routine.as_ref().unwrap_or(&self.main).visible
    }
}
