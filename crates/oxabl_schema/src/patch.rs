//! The `UPDATE`, `RENAME` and `DROP` directives of a `.df` as the parser reads
//! them, and the rules that apply an `UPDATE` to an object.
//!
//! An `UPDATE` carries the attributes it sets in a scratch object of the
//! object's own type, and a bit set that says which of them the text wrote:
//! an attribute that is not in the set keeps the value of the object. A
//! cleared attribute (`VALEXP ?`, `VALMSG ""`) is in the set with no value.

use std::sync::Arc;

use oxabl_common::FileSpan;
use oxabl_lexer::oxabl_atom::OxablAtom;

use crate::atom::fold_atom;
use crate::schema::{Field, FieldDetails, Index, Sequence, Table, Trigger};

/// The attributes an `UPDATE` wrote, one bit each. The bits of one kind of
/// object are the constants of its module below.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct AttributeSet(u64);

impl AttributeSet {
    /// Whether the directive wrote the attribute with bit `bit`.
    #[must_use]
    pub const fn contains(self, bit: u64) -> bool {
        self.0 & bit != 0
    }

    pub(crate) fn insert(&mut self, bit: u64) {
        self.0 |= bit;
    }
}

/// The attribute bits of an `UPDATE TABLE`.
pub(crate) mod table_bits {
    pub const AREA: u64 = 1;
    pub const DESCRIPTION: u64 = 1 << 1;
    pub const DUMP_NAME: u64 = 1 << 2;
    pub const FROZEN: u64 = 1 << 3;
    pub const HIDDEN: u64 = 1 << 4;
    pub const LABEL: u64 = 1 << 5;
    pub const VALEXP: u64 = 1 << 6;
    pub const VALMSG: u64 = 1 << 7;
    pub const CATEGORY: u64 = 1 << 8;
    pub const MULTITENANT: u64 = 1 << 9;
    pub const KEEP_DEFAULT_AREA: u64 = 1 << 10;
    pub const BUFFER_POOL: u64 = 1 << 11;
    pub const ENCRYPTION: u64 = 1 << 12;
    pub const CIPHER_NAME: u64 = 1 << 13;
}

/// The attribute bits of an `UPDATE FIELD`.
pub(crate) mod field_bits {
    pub const FORMAT: u64 = 1;
    pub const INITIAL: u64 = 1 << 1;
    pub const LABEL: u64 = 1 << 2;
    pub const DESCRIPTION: u64 = 1 << 3;
    pub const HELP: u64 = 1 << 4;
    pub const VALEXP: u64 = 1 << 5;
    pub const VALMSG: u64 = 1 << 6;
    pub const POSITION: u64 = 1 << 7;
    pub const ORDER: u64 = 1 << 8;
    pub const MAX_WIDTH: u64 = 1 << 9;
    pub const DECIMALS: u64 = 1 << 10;
    pub const EXTENT: u64 = 1 << 11;
    pub const MANDATORY: u64 = 1 << 12;
    pub const CASE_SENSITIVE: u64 = 1 << 13;
    pub const COLUMN_LABEL: u64 = 1 << 14;
    pub const LOB_AREA: u64 = 1 << 15;
    pub const LOB_BYTES: u64 = 1 << 16;
    pub const LOB_SIZE: u64 = 1 << 17;
    pub const CLOB_CODEPAGE: u64 = 1 << 18;
    pub const CLOB_COLLATION: u64 = 1 << 19;
    pub const CLOB_TYPE: u64 = 1 << 20;
    pub const LABEL_SA: u64 = 1 << 21;
    pub const COLUMN_LABEL_SA: u64 = 1 << 22;
    pub const FORMAT_SA: u64 = 1 << 23;
    pub const INITIAL_SA: u64 = 1 << 24;
    pub const HELP_SA: u64 = 1 << 25;
    pub const VALMSG_SA: u64 = 1 << 26;
}

/// The attribute bits of an `UPDATE INDEX`.
pub(crate) mod index_bits {
    pub const AREA: u64 = 1;
    pub const DESCRIPTION: u64 = 1 << 1;
    pub const UNIQUE: u64 = 1 << 2;
    pub const PRIMARY: u64 = 1 << 3;
    pub const WORD: u64 = 1 << 4;
    pub const INACTIVE: u64 = 1 << 5;
    pub const IS_LOCAL: u64 = 1 << 6;
    pub const FIELDS: u64 = 1 << 7;
}

/// The attribute bits of an `UPDATE SEQUENCE`.
pub(crate) mod sequence_bits {
    pub const INITIAL: u64 = 1;
    pub const INCREMENT: u64 = 1 << 1;
    pub const MIN_VAL: u64 = 1 << 2;
    pub const MAX_VAL: u64 = 1 << 3;
    pub const CYCLE: u64 = 1 << 4;
}

/// One `UPDATE`, `RENAME` or `DROP` directive, in file order.
#[derive(Debug, Clone)]
pub struct Change {
    pub action: ChangeAction,
    pub target: ChangeTarget,
    /// The whole directive, from its keyword to its last token.
    pub source: FileSpan,
}

/// The object a [`Change`] names.
#[derive(Debug, Clone)]
pub enum ChangeTarget {
    Table {
        name: OxablAtom,
        display: String,
    },
    Field {
        table: OxablAtom,
        table_display: Arc<str>,
        name: OxablAtom,
        display: String,
    },
    Index {
        table: OxablAtom,
        table_display: Arc<str>,
        name: OxablAtom,
        display: String,
    },
    Sequence {
        name: OxablAtom,
        display: String,
    },
}

impl ChangeTarget {
    /// The kind and name of the object, as a message names it:
    /// ``field `a` of table `t` ``.
    #[must_use]
    pub fn describe(&self) -> String {
        match self {
            ChangeTarget::Table { display, .. } => format!("table `{display}`"),
            ChangeTarget::Field {
                table_display,
                display,
                ..
            } => format!("field `{display}` of table `{table_display}`"),
            ChangeTarget::Index {
                table_display,
                display,
                ..
            } => format!("index `{display}` of table `{table_display}`"),
            ChangeTarget::Sequence { display, .. } => format!("sequence `{display}`"),
        }
    }
}

#[derive(Debug, Clone)]
pub enum ChangeAction {
    Update(Patch),
    /// The new name, as written.
    Rename {
        to: String,
    },
    Drop,
}

impl ChangeAction {
    /// The directive keyword in upper case.
    #[must_use]
    pub fn keyword(&self) -> &'static str {
        match self {
            ChangeAction::Update(_) => "UPDATE",
            ChangeAction::Rename { .. } => "RENAME",
            ChangeAction::Drop => "DROP",
        }
    }
}

/// The attributes an `UPDATE` sets, for the kind of object it names.
#[derive(Debug, Clone)]
pub enum Patch {
    Table(Box<TablePatch>),
    Field(Box<FieldPatch>),
    Index(IndexPatch),
    Sequence(SequencePatch),
}

/// The attributes of a `ADD TABLE` or `UPDATE TABLE`: the values, which of
/// them the text wrote, and the triggers a `TABLE-TRIGGER "e" DELETE` removes.
#[derive(Debug, Clone)]
pub struct TablePatch {
    pub table: Table,
    pub set: AttributeSet,
    pub deleted_triggers: Vec<String>,
}

/// As [`TablePatch`], for a field.
#[derive(Debug, Clone)]
pub struct FieldPatch {
    pub field: Field,
    pub set: AttributeSet,
    pub deleted_triggers: Vec<String>,
}

/// As [`TablePatch`], for an index.
#[derive(Debug, Clone)]
pub struct IndexPatch {
    pub index: Index,
    pub set: AttributeSet,
}

/// As [`TablePatch`], for a sequence.
#[derive(Debug, Clone)]
pub struct SequencePatch {
    pub sequence: Sequence,
    pub set: AttributeSet,
}

/// `new` into `dst` when the directive wrote the attribute.
fn take<T: Clone>(set: AttributeSet, bit: u64, dst: &mut T, new: &T) {
    if set.contains(bit) {
        dst.clone_from(new);
    }
}

/// As [`take`], for a text that the data dictionary clears with `?` or with
/// an empty string.
fn take_text(set: AttributeSet, bit: u64, dst: &mut Option<String>, new: &Option<String>) {
    if set.contains(bit) {
        *dst = new.clone().filter(|text| !text.is_empty());
    }
}

/// The triggers of `target` after a directive that removes the events of
/// `deleted` and sets `set`. An event is compared in any case.
fn apply_triggers(target: &mut Vec<Trigger>, set: &[Trigger], deleted: &[String]) {
    target.retain(|t| !deleted.iter().any(|e| e.eq_ignore_ascii_case(&t.event)));
    for trigger in set {
        match target
            .iter_mut()
            .find(|t| t.event.eq_ignore_ascii_case(&trigger.event))
        {
            Some(existing) => existing.clone_from(trigger),
            None => target.push(trigger.clone()),
        }
    }
}

impl TablePatch {
    /// Set on `table` each attribute the directive wrote.
    pub(crate) fn apply_to(&self, table: &mut Table) {
        use table_bits as b;
        let (set, new) = (self.set, &self.table);
        take(set, b::AREA, &mut table.area, &new.area);
        take(set, b::DUMP_NAME, &mut table.dump_name, &new.dump_name);
        take(set, b::FROZEN, &mut table.frozen, &new.frozen);
        take(set, b::HIDDEN, &mut table.hidden, &new.hidden);
        take_text(
            set,
            b::DESCRIPTION,
            &mut table.description,
            &new.description,
        );
        take_text(set, b::LABEL, &mut table.label, &new.label);
        take_text(set, b::VALEXP, &mut table.valexp, &new.valexp);
        take_text(set, b::VALMSG, &mut table.valmsg, &new.valmsg);
        take_text(set, b::CATEGORY, &mut table.category, &new.category);
        take(
            set,
            b::MULTITENANT,
            &mut table.multitenant,
            &new.multitenant,
        );
        take(
            set,
            b::KEEP_DEFAULT_AREA,
            &mut table.keep_default_area,
            &new.keep_default_area,
        );
        take_text(
            set,
            b::BUFFER_POOL,
            &mut table.buffer_pool,
            &new.buffer_pool,
        );
        take(set, b::ENCRYPTION, &mut table.encryption, &new.encryption);
        take_text(
            set,
            b::CIPHER_NAME,
            &mut table.cipher_name,
            &new.cipher_name,
        );
        apply_triggers(&mut table.triggers, &new.triggers, &self.deleted_triggers);
    }
}

impl FieldPatch {
    /// Set on `field` each attribute the directive wrote.
    pub(crate) fn apply_to(&self, field: &mut Field) {
        use field_bits as b;
        let (set, new) = (self.set, &self.field);
        take(set, b::FORMAT, &mut field.format, &new.format);
        take_text(set, b::LABEL, &mut field.label, &new.label);
        take_text(
            set,
            b::DESCRIPTION,
            &mut field.description,
            &new.description,
        );
        take_text(set, b::HELP, &mut field.help, &new.help);
        take_text(set, b::VALEXP, &mut field.valexp, &new.valexp);
        take_text(set, b::VALMSG, &mut field.valmsg, &new.valmsg);
        take_text(
            set,
            b::COLUMN_LABEL,
            &mut field.column_label,
            &new.column_label,
        );
        take(set, b::POSITION, &mut field.position, &new.position);
        take(set, b::ORDER, &mut field.order, &new.order);
        take(set, b::MAX_WIDTH, &mut field.max_width, &new.max_width);
        take(set, b::DECIMALS, &mut field.decimals, &new.decimals);
        take(set, b::EXTENT, &mut field.extent, &new.extent);
        take(set, b::MANDATORY, &mut field.mandatory, &new.mandatory);
        take(
            set,
            b::CASE_SENSITIVE,
            &mut field.case_sensitive,
            &new.case_sensitive,
        );
        self.apply_initial(field);
        self.apply_details(field);
        self.apply_extras(field);
    }

    /// `INITIAL`, with the marker that tells `"?"` from the unknown value.
    fn apply_initial(&self, field: &mut Field) {
        if !self.set.contains(field_bits::INITIAL) {
            return;
        }
        field.initial.clone_from(&self.field.initial);
        let marker = fold_atom(Field::INITIAL_QUOTED);
        field.extras.retain(|(key, _)| *key != marker);
        if self.field.extras.iter().any(|(key, _)| *key == marker) {
            field.extras.push((marker, String::new()));
        }
    }

    fn apply_details(&self, field: &mut Field) {
        use field_bits as b;
        let empty = FieldDetails::default();
        let new = self.field.details.as_deref().unwrap_or(&empty);
        let touches_details = !self.deleted_triggers.is_empty()
            || !new.triggers.is_empty()
            || self.set.0
                & (b::LOB_AREA
                    | b::LOB_BYTES
                    | b::LOB_SIZE
                    | b::CLOB_CODEPAGE
                    | b::CLOB_COLLATION
                    | b::CLOB_TYPE
                    | b::LABEL_SA
                    | b::COLUMN_LABEL_SA
                    | b::FORMAT_SA
                    | b::INITIAL_SA
                    | b::HELP_SA
                    | b::VALMSG_SA)
                != 0;
        if !touches_details {
            return;
        }
        let set = self.set;
        let details = field.details.get_or_insert_with(Box::default);
        apply_triggers(&mut details.triggers, &new.triggers, &self.deleted_triggers);
        take_text(set, b::LOB_AREA, &mut details.lob_area, &new.lob_area);
        take(set, b::LOB_BYTES, &mut details.lob_bytes, &new.lob_bytes);
        take_text(set, b::LOB_SIZE, &mut details.lob_size, &new.lob_size);
        take_text(
            set,
            b::CLOB_CODEPAGE,
            &mut details.clob_codepage,
            &new.clob_codepage,
        );
        take_text(
            set,
            b::CLOB_COLLATION,
            &mut details.clob_collation,
            &new.clob_collation,
        );
        take(set, b::CLOB_TYPE, &mut details.clob_type, &new.clob_type);
        take_text(set, b::LABEL_SA, &mut details.label_sa, &new.label_sa);
        take_text(
            set,
            b::COLUMN_LABEL_SA,
            &mut details.column_label_sa,
            &new.column_label_sa,
        );
        take_text(set, b::FORMAT_SA, &mut details.format_sa, &new.format_sa);
        take_text(set, b::INITIAL_SA, &mut details.initial_sa, &new.initial_sa);
        take_text(set, b::HELP_SA, &mut details.help_sa, &new.help_sa);
        take_text(set, b::VALMSG_SA, &mut details.valmsg_sa, &new.valmsg_sa);
        if **details == FieldDetails::default() {
            field.details = None;
        }
    }

    /// An attribute that the model keeps as text (`VIEW-AS`, `LENGTH`): the
    /// value of the directive replaces the one of the same name.
    fn apply_extras(&self, field: &mut Field) {
        let marker = fold_atom(Field::INITIAL_QUOTED);
        for (key, value) in self.field.extras.iter().filter(|(key, _)| *key != marker) {
            match field.extras.iter_mut().find(|(known, _)| known == key) {
                Some((_, old)) => old.clone_from(value),
                None => field.extras.push((key.clone(), value.clone())),
            }
        }
    }
}

impl IndexPatch {
    /// Set on `index` each attribute the directive wrote.
    pub(crate) fn apply_to(&self, index: &mut Index) {
        use index_bits as b;
        let (set, new) = (self.set, &self.index);
        take_text(set, b::AREA, &mut index.area, &new.area);
        take_text(
            set,
            b::DESCRIPTION,
            &mut index.description,
            &new.description,
        );
        take(set, b::UNIQUE, &mut index.unique, &new.unique);
        take(set, b::PRIMARY, &mut index.primary, &new.primary);
        take(set, b::WORD, &mut index.word, &new.word);
        take(set, b::INACTIVE, &mut index.inactive, &new.inactive);
        take(set, b::IS_LOCAL, &mut index.is_local, &new.is_local);
        take(set, b::FIELDS, &mut index.fields, &new.fields);
    }
}

impl SequencePatch {
    /// Set on `sequence` each attribute the directive wrote.
    pub(crate) fn apply_to(&self, sequence: &mut Sequence) {
        use sequence_bits as b;
        let (set, new) = (self.set, &self.sequence);
        take(set, b::INITIAL, &mut sequence.initial, &new.initial);
        take(set, b::INCREMENT, &mut sequence.increment, &new.increment);
        take(set, b::MIN_VAL, &mut sequence.min_val, &new.min_val);
        take(set, b::MAX_VAL, &mut sequence.max_val, &new.max_val);
        take(
            set,
            b::CYCLE,
            &mut sequence.cycle_on_limit,
            &new.cycle_on_limit,
        );
    }
}
