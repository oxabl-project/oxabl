//! The `UPDATE`, `RENAME` and `DROP` directives.
//!
//! The header of a directive is read with no diagnostic: a form that the
//! reader does not know is a [`SkippedDirective`], as it was before the
//! directives were read, and the loader reports it.

use std::sync::Arc;

use oxabl_ast::Span;
use oxabl_common::FileSpan;
use oxabl_lexer::oxabl_atom::OxablAtom;

use super::{Parser, SkippedDirective};
use crate::atom::fold_atom;
use crate::database::DatabaseId;
use crate::patch::{
    AttributeSet, Change, ChangeAction, ChangeTarget, FieldPatch, IndexPatch, Patch, SequencePatch,
    TablePatch, index_bits,
};
use crate::schema::{Field, Index, SchemaType, Sequence, Table};
use crate::token::TokKind;

/// The table that an `OF` or `ON` names: its folded atom and its spelling.
type TableRef = (OxablAtom, Arc<str>);

impl Parser<'_> {
    /// An `UPDATE`, `CHANGE`, `DROP` or `RENAME` directive, with its keyword at
    /// the cursor.
    pub(super) fn parse_change(&mut self, keyword: String) {
        let start = self.idx;
        // Consume the starting keyword so a skip does not match on its own
        // `line_start` and stall.
        self.idx += 1;
        // `UPDATE DATABASE` names the database and changes no object, as
        // `ADD DATABASE` does: it is read and has no effect.
        if keyword == "UPDATE" && self.peek_is("DATABASE") {
            self.skip_to_next_directive();
            return;
        }
        let parsed = match keyword.as_str() {
            "UPDATE" => self.parse_update(),
            "DROP" => self.parse_drop(),
            "RENAME" => self.parse_rename(),
            _ => None,
        };
        self.patching = false;
        let ended = parsed.is_some() && self.is_at_next_directive();
        if !ended {
            self.skip_to_next_directive();
        }
        let source = FileSpan {
            file: self.file_id,
            span: Span {
                start: self.tokens[start].start,
                end: self.tokens[self.idx - 1].end,
            },
        };
        match parsed {
            Some((target, action)) if ended => {
                self.outcome.changes.push(Change {
                    action,
                    target,
                    source,
                });
            }
            _ => self
                .outcome
                .skipped
                .push(SkippedDirective { keyword, source }),
        }
    }

    /// The quoted name at the cursor, read with no diagnostic.
    fn quiet_name(&mut self) -> Option<String> {
        let t = self.tokens.get(self.idx)?;
        if t.kind != TokKind::QuotedString {
            return None;
        }
        let text = self.quoted_string_contents(t).into_owned();
        self.idx += 1;
        Some(text)
    }

    /// The table that the quoted name at the cursor names.
    fn quiet_table(&mut self) -> Option<TableRef> {
        let name = self.quiet_name()?;
        Some(self.table_ref(&name))
    }

    /// Consume the word `expected` when it is next, in any case.
    fn quiet_word(&mut self, expected: &str) -> bool {
        let found = self.peek_is(expected);
        if found {
            self.idx += 1;
        }
        found
    }

    /// `OF` or `ON` and the table it names.
    fn quiet_of_on_table(&mut self) -> Option<TableRef> {
        if !(self.quiet_word("OF") || self.quiet_word("ON")) {
            return None;
        }
        self.quiet_table()
    }

    /// The object keyword at the cursor, in upper case.
    fn quiet_object(&mut self) -> Option<String> {
        if self.is_at_next_directive() {
            return None;
        }
        let word = self.peek_word_upper()?;
        self.idx += 1;
        Some(String::from_utf8_lossy(word.bytes()).into_owned())
    }

    fn parse_drop(&mut self) -> Option<(ChangeTarget, ChangeAction)> {
        let object = self.quiet_object()?;
        let target = match object.as_str() {
            "TABLE" => {
                let display = self.quiet_name()?;
                ChangeTarget::Table {
                    name: fold_atom(&display),
                    display,
                }
            }
            "FIELD" => {
                let display = self.quiet_name()?;
                let (table, table_display) = self.quiet_of_on_table()?;
                ChangeTarget::Field {
                    table,
                    table_display,
                    name: fold_atom(&display),
                    display,
                }
            }
            "INDEX" => {
                let display = self.quiet_name()?;
                let (table, table_display) = self.quiet_of_on_table()?;
                ChangeTarget::Index {
                    table,
                    table_display,
                    name: fold_atom(&display),
                    display,
                }
            }
            "SEQUENCE" => {
                let display = self.quiet_name()?;
                ChangeTarget::Sequence {
                    name: fold_atom(&display),
                    display,
                }
            }
            _ => return None,
        };
        Some((target, ChangeAction::Drop))
    }

    fn parse_rename(&mut self) -> Option<(ChangeTarget, ChangeAction)> {
        let object = self.quiet_object()?;
        let from = self.quiet_name()?;
        let (target, to) = match object.as_str() {
            "TABLE" => {
                if !self.quiet_word("TO") {
                    return None;
                }
                let to = self.quiet_name()?;
                let target = ChangeTarget::Table {
                    name: fold_atom(&from),
                    display: from,
                };
                (target, to)
            }
            "FIELD" => {
                let (table, table_display) = self.quiet_of_on_table()?;
                if !self.quiet_word("TO") {
                    return None;
                }
                let to = self.quiet_name()?;
                let target = ChangeTarget::Field {
                    table,
                    table_display,
                    name: fold_atom(&from),
                    display: from,
                };
                (target, to)
            }
            "INDEX" => {
                if !self.quiet_word("TO") {
                    return None;
                }
                let to = self.quiet_name()?;
                let (table, table_display) = self.quiet_of_on_table()?;
                let target = ChangeTarget::Index {
                    table,
                    table_display,
                    name: fold_atom(&from),
                    display: from,
                };
                (target, to)
            }
            "SEQUENCE" => {
                if !self.quiet_word("TO") {
                    return None;
                }
                let to = self.quiet_name()?;
                let target = ChangeTarget::Sequence {
                    name: fold_atom(&from),
                    display: from,
                };
                (target, to)
            }
            _ => return None,
        };
        Some((target, ChangeAction::Rename { to }))
    }

    /// The span of the name token just before the cursor.
    fn last_name_span(&self) -> FileSpan {
        let t = &self.tokens[self.idx - 1];
        FileSpan {
            file: self.file_id,
            span: Span {
                start: t.start,
                end: t.end,
            },
        }
    }

    fn parse_update(&mut self) -> Option<(ChangeTarget, ChangeAction)> {
        let mut object = self.quiet_object()?;
        // `UPDATE PRIMARY INDEX` and `UPDATE INACTIVE INDEX` set that one
        // attribute of the index.
        let mut flag = 0;
        if matches!(object.as_str(), "PRIMARY" | "INACTIVE") {
            flag = if object == "PRIMARY" {
                index_bits::PRIMARY
            } else {
                index_bits::INACTIVE
            };
            object = self.quiet_object()?;
            if object != "INDEX" {
                return None;
            }
        }
        match object.as_str() {
            "TABLE" => self.update_table(),
            "FIELD" => self.update_field(),
            "INDEX" => self.update_index(flag),
            "SEQUENCE" => self.update_sequence(),
            _ => None,
        }
    }

    fn update_table(&mut self) -> Option<(ChangeTarget, ChangeAction)> {
        let display = self.quiet_name()?;
        let source = self.last_name_span();
        let mut patch = TablePatch {
            table: Table::new(&display, source),
            set: AttributeSet::default(),
            deleted_triggers: Vec::new(),
        };
        self.patching = true;
        self.consume_table_options(&mut patch);
        let target = ChangeTarget::Table {
            name: fold_atom(&display),
            display,
        };
        Some((target, ChangeAction::Update(Patch::Table(Box::new(patch)))))
    }

    fn update_field(&mut self) -> Option<(ChangeTarget, ChangeAction)> {
        let display = self.quiet_name()?;
        let source = self.last_name_span();
        let (table, table_display) = self.quiet_of_on_table()?;
        // A change of the type is not read.
        if self.peek_is("AS") {
            return None;
        }
        let mut patch = FieldPatch {
            field: Field::new(&display, SchemaType::Unknown(fold_atom("")), source),
            set: AttributeSet::default(),
            deleted_triggers: Vec::new(),
        };
        self.patching = true;
        self.consume_field_options(&mut patch);
        let target = ChangeTarget::Field {
            table,
            table_display,
            name: fold_atom(&display),
            display,
        };
        Some((target, ChangeAction::Update(Patch::Field(Box::new(patch)))))
    }

    fn update_index(&mut self, flag: u64) -> Option<(ChangeTarget, ChangeAction)> {
        let display = self.quiet_name()?;
        let source = self.last_name_span();
        let (table, table_display) = self.quiet_of_on_table()?;
        let mut patch = IndexPatch {
            index: Index::new(&display, source),
            set: AttributeSet::default(),
        };
        patch.set.insert(flag);
        patch.index.primary = flag == index_bits::PRIMARY;
        patch.index.inactive = flag == index_bits::INACTIVE;
        self.patching = true;
        self.consume_index_options(&mut patch);
        let target = ChangeTarget::Index {
            table,
            table_display,
            name: fold_atom(&display),
            display,
        };
        Some((target, ChangeAction::Update(Patch::Index(patch))))
    }

    fn update_sequence(&mut self) -> Option<(ChangeTarget, ChangeAction)> {
        let display = self.quiet_name()?;
        let source = self.last_name_span();
        let mut patch = SequencePatch {
            sequence: Sequence {
                name: fold_atom(&display),
                display_name: display.clone(),
                initial: None,
                increment: None,
                min_val: None,
                max_val: None,
                cycle_on_limit: false,
                database: DatabaseId::FIRST,
                source,
            },
            set: AttributeSet::default(),
        };
        self.patching = true;
        self.consume_sequence_options(&mut patch);
        let target = ChangeTarget::Sequence {
            name: fold_atom(&display),
            display,
        };
        Some((target, ChangeAction::Update(Patch::Sequence(patch))))
    }
}
