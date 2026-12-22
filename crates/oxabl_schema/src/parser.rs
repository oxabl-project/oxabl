//! Hand-written recursive-descent parser for Progress `.df` dump files.
//!
//! Grammar follows Riverside Software's `DumpFileGrammar.g4`
//! (MIT, sonar-openedge) — see `docs/plans/2026-04-16-004-feat-semantic-layer-v1-plan.md`
//! §`oxabl_schema`. The v1 scope covers `ADD TABLE`, `ADD FIELD`, and
//! `ADD INDEX` with their attributes; other directives (`ADD SEQUENCE`,
//! `ADD DATABASE`, `ADD CONSTRAINT`, `@annotations`, and the `PSC` trailer)
//! are accepted and skipped so that format drift never hard-errors the
//! loader. The `UPDATE`, `RENAME` and `DROP` directives are read into
//! [`ParseOutcome::changes`]; a `CHANGE` directive, and a form of the others
//! that the parser does not know, is listed in [`ParseOutcome::skipped`].
//!
//! Unknown attributes on a recognised directive are captured in
//! `Field::extras` as opaque `(name, value)` pairs so they round-trip into
//! any future formatter or schema inspector.

use std::borrow::Cow;
use std::sync::Arc;

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, FileSpan};
use oxabl_lexer::oxabl_atom::OxablAtom;

use crate::atom::fold_atom;
use crate::database::DatabaseId;
use crate::diagnostics::SCHEMA0001;
use crate::grammar::starts_directive;
use crate::patch::{
    AttributeSet, Change, FieldPatch, IndexPatch, SequencePatch, TablePatch, field_bits,
    index_bits, sequence_bits, table_bits,
};
use crate::progress::Progress;
use crate::schema::{Field, FieldDetails, Index, IndexField, SchemaType, Sequence, Table, Trigger};
use crate::token::{TokKind, Token, Tokenizer, quoted_contents};

mod change;

/// Parse the contents of a single `.df` file into table/field/index
/// records, ready to be merged into a [`crate::Schema`] by the loader.
pub fn parse_df(source: &str, file_id: FileId) -> ParseOutcome {
    let (tokens, mut diags) = Tokenizer::<false>::run(source, file_id);
    let mut parser = Parser {
        src: source,
        tokens: &tokens,
        idx: 0,
        file_id,
        outcome: ParseOutcome::default(),
        last_table: None,
        patching: false,
    };
    parser.parse_dump();
    let mut outcome = parser.outcome;
    outcome.diagnostics.append(&mut diags);
    outcome
}

/// Records produced by parsing one `.df` file. The loader is responsible for
/// stitching fields and indexes into their parent tables (they may appear in
/// the file before the parent `ADD TABLE` directive only via `UPDATE`, which
/// v1 skips).
#[derive(Debug, Clone, Default)]
pub struct ParseOutcome {
    pub tables: Vec<Table>,
    /// Field entries associated with the quoted table name they declare
    /// themselves `OF`. The loader matches this back to a `Table` by folded
    /// atom.
    pub fields: Vec<PendingField>,
    pub indexes: Vec<PendingIndex>,
    pub sequences: Vec<Sequence>,
    /// The `UPDATE`, `RENAME` and `DROP` directives the parser read, in file
    /// order. The loader applies each one between the records above that
    /// come before it and those that come after it.
    pub changes: Vec<Change>,
    /// The `UPDATE`, `CHANGE`, `DROP` and `RENAME` directives the parser read
    /// past without reading their meaning: a `CHANGE`, and a form of the
    /// others that it does not know. A file that has one describes a schema
    /// the records above do not.
    pub skipped: Vec<SkippedDirective>,
    pub diagnostics: Vec<Diagnostic>,
}

/// A directive of a `.df` that the parser does not apply.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SkippedDirective {
    /// The directive keyword in upper case: `UPDATE`, `CHANGE`, `DROP` or `RENAME`.
    pub keyword: String,
    /// The whole directive, from its keyword to its last token.
    pub source: FileSpan,
}

#[derive(Debug, Clone)]
pub struct PendingField {
    pub table: OxablAtom,
    pub table_display: Arc<str>,
    pub field: Field,
}

#[derive(Debug, Clone)]
pub struct PendingIndex {
    pub table: OxablAtom,
    pub table_display: Arc<str>,
    pub index: Index,
}

// ---------------------------------------------------------------------------
// Parser
// ---------------------------------------------------------------------------

struct Parser<'a> {
    src: &'a str,
    tokens: &'a [Token],
    idx: usize,
    file_id: FileId,
    outcome: ParseOutcome,
    /// The table the last `OF` or `ON` named: consecutive fields and indexes of
    /// one table share its atom and its spelling.
    last_table: Option<(OxablAtom, Arc<str>)>,
    /// Whether the attributes being read belong to an `UPDATE`: a bare `?`
    /// then clears the attribute.
    patching: bool,
}

/// A word in upper case, held on the stack. A word longer than any keyword is
/// empty: it equals no keyword.
struct Upper {
    buf: [u8; Upper::CAP],
    len: usize,
}

impl Upper {
    const CAP: usize = 24;

    fn new(word: &str) -> Self {
        let mut upper = Upper {
            buf: [0; Upper::CAP],
            len: 0,
        };
        if word.len() <= Upper::CAP {
            upper.buf[..word.len()].copy_from_slice(word.as_bytes());
            upper.buf[..word.len()].make_ascii_uppercase();
            upper.len = word.len();
        }
        upper
    }

    fn bytes(&self) -> &[u8] {
        &self.buf[..self.len]
    }
}

impl<'a> Parser<'a> {
    fn parse_dump(&mut self) {
        let mut progress = Progress::new();
        while self.idx < self.tokens.len() {
            progress.at(self.idx);
            // Swallow trailing footer markers: `.` at line_start, optional
            // `PSC`, `cpstream=...`, trailing digits.
            if self.peek_kind() == Some(TokKind::Dot) && self.tokens[self.idx].line_start {
                self.skip_footer();
                continue;
            }
            if self.peek_kind() == Some(TokKind::Annotation) {
                self.skip_annotation();
                continue;
            }
            let Some(word) = self.peek_word_upper() else {
                // Stray punctuation / unrecognised construct — skip one token
                // and keep going.
                self.emit_unexpected();
                self.idx += 1;
                continue;
            };
            // A directive keyword starts a directive only at the start of a
            // line, as in the tree (`tree::build`). After other text on the
            // line it is part of that text.
            let line_start = self.tokens[self.idx].line_start;
            match word.bytes() {
                b"ADD" if line_start => self.parse_add(),
                b"UPDATE" | b"CHANGE" | b"DROP" | b"RENAME" if line_start => {
                    let keyword = String::from_utf8_lossy(word.bytes()).into_owned();
                    self.parse_change(keyword);
                }
                _ => {
                    self.emit_unexpected();
                    self.idx += 1;
                    self.skip_to_next_directive();
                }
            }
        }
    }

    fn parse_add(&mut self) {
        // Consume `ADD`.
        self.idx += 1;
        // Optional `UNIQUE` modifier between `ADD` and `INDEX`.
        let unique = self.peek_is("UNIQUE");
        if unique {
            self.idx += 1;
        }
        let Some(kind) = self.peek_word_upper() else {
            self.emit_unexpected();
            // The footer or an annotation after a lone `ADD` is not part of it.
            if !self.is_at_next_directive() {
                self.idx += 1;
            }
            self.skip_to_next_directive();
            return;
        };
        match kind.bytes() {
            b"TABLE" => {
                self.idx += 1;
                self.parse_add_table();
            }
            b"FIELD" => {
                self.idx += 1;
                self.parse_add_field();
            }
            b"INDEX" => {
                self.idx += 1;
                self.parse_add_index(unique);
            }
            b"SEQUENCE" => {
                self.idx += 1;
                self.parse_add_sequence();
            }
            b"DATABASE" | b"CONSTRAINT" => {
                // The model keeps neither: skip to the next directive.
                self.skip_to_next_directive();
            }
            _ => {
                // A form that is no `ADD` of OpenEdge. Reading the file as
                // whole would hide the object that it was meant to add.
                self.emit_unexpected();
                self.skip_to_next_directive();
            }
        }
    }

    fn parse_add_table(&mut self) {
        let Some((display_name, source)) = self.expect_quoted() else {
            self.skip_to_next_directive();
            return;
        };
        // Optional `TYPE <ident>` — we ignore the value.
        if self.peek_is("TYPE") {
            self.idx += 1;
            if self.peek_kind() == Some(TokKind::Word) && !self.is_at_next_directive() {
                self.idx += 1;
            }
        }
        let mut patch = TablePatch {
            table: Table::new(display_name, source),
            set: AttributeSet::default(),
            deleted_triggers: Vec::new(),
        };
        self.consume_table_options(&mut patch);
        self.outcome.tables.push(patch.table);
    }

    /// The text of a table attribute: a quoted string, or in an `UPDATE` the
    /// bare `?` that clears it.
    fn table_text(&mut self) -> Option<String> {
        if self.patching && self.peek_is("?") {
            self.idx += 1;
            return None;
        }
        if self.is_at_next_directive() {
            // The attribute has no value: the next directive is not it.
            self.emit_missing_value();
            return None;
        }
        self.expect_quoted().map(|(s, _)| s)
    }

    /// The value of an attribute that a `.df` writes quoted or bare: a quoted
    /// string, a word, or `?` for no value.
    fn table_value(&mut self) -> Option<String> {
        if self.peek_is("?") {
            self.idx += 1;
            return None;
        }
        self.expect_string_or_word()
    }

    fn consume_table_options(&mut self, p: &mut TablePatch) {
        use table_bits as b;
        let mut progress = Progress::within(self.tokens.len());
        loop {
            if self.is_at_next_directive() {
                break;
            }
            progress.at(self.idx);
            let Some(attr) = self.peek_word_upper() else {
                // Non-word token at an attribute position — skip to recover.
                self.idx += 1;
                continue;
            };
            let bit = match attr.bytes() {
                b"AREA" => {
                    self.idx += 1;
                    p.table.area = self.table_text();
                    b::AREA
                }
                b"DESCRIPTION" => {
                    self.idx += 1;
                    p.table.description = self.table_text();
                    b::DESCRIPTION
                }
                b"LABEL" => {
                    self.idx += 1;
                    p.table.label = self.table_text();
                    b::LABEL
                }
                b"DUMP-NAME" => {
                    self.idx += 1;
                    p.table.dump_name = self.table_text();
                    b::DUMP_NAME
                }
                b"FROZEN" => {
                    self.idx += 1;
                    p.table.frozen = true;
                    b::FROZEN
                }
                b"HIDDEN" => {
                    self.idx += 1;
                    p.table.hidden = true;
                    b::HIDDEN
                }
                b"VALEXP" => {
                    self.idx += 1;
                    p.table.valexp = self.table_text();
                    b::VALEXP
                }
                b"VALMSG" => {
                    self.idx += 1;
                    p.table.valmsg = self.table_text();
                    b::VALMSG
                }
                b"VALMSG-SA" | b"LABEL-SA" => {
                    self.idx += 1;
                    let _ = self.table_text();
                    0
                }
                b"TABLE-TRIGGER" => {
                    self.read_trigger(&mut p.table.triggers, &mut p.deleted_triggers);
                    0
                }
                _ => self.consume_table_storage(p, &attr),
            };
            p.set.insert(bit);
        }
    }

    /// The table attributes of storage and tenancy. Returns the bit of the
    /// attribute it read, or 0 for one it skipped.
    fn consume_table_storage(&mut self, p: &mut TablePatch, attr: &Upper) -> u64 {
        use table_bits as b;
        match attr.bytes() {
            b"CATEGORY" => {
                self.idx += 1;
                p.table.category = self.table_value();
                b::CATEGORY
            }
            b"MULTITENANT" => {
                p.table.multitenant = self.flag_value();
                b::MULTITENANT
            }
            b"KEEP-DEFAULT-AREA" => {
                p.table.keep_default_area = self.flag_value();
                b::KEEP_DEFAULT_AREA
            }
            b"BUFFER-POOL" => {
                self.idx += 1;
                p.table.buffer_pool = self.table_value();
                b::BUFFER_POOL
            }
            b"ENCRYPTION" => {
                p.table.encryption = self.flag_option();
                b::ENCRYPTION
            }
            b"CIPHER-NAME" => {
                self.idx += 1;
                p.table.cipher_name = self.table_value();
                b::CIPHER_NAME
            }
            _ => {
                self.skip_unknown_attr();
                0
            }
        }
    }

    /// An attribute that is a flag, or a flag with a `yes` or `no` after it
    /// on the same line. The keyword is at the cursor.
    fn flag_value(&mut self) -> bool {
        self.flag_option().unwrap_or(true)
    }

    /// The keyword at the cursor and the `yes` or `no` after it on the same
    /// line: `Some` of the answer, or `None` when it has none or another word.
    fn flag_option(&mut self) -> Option<bool> {
        self.idx += 1;
        let t = self.tokens.get(self.idx)?;
        if t.kind != TokKind::Word || t.line_start || self.is_at_next_directive() {
            return None;
        }
        let word = self.word_text(t);
        self.idx += 1;
        if word.eq_ignore_ascii_case("yes") || word.eq_ignore_ascii_case("true") {
            Some(true)
        } else if word.eq_ignore_ascii_case("no") || word.eq_ignore_ascii_case("false") {
            Some(false)
        } else {
            None
        }
    }

    /// A `TABLE-TRIGGER` or `FIELD-TRIGGER`, with the keyword at the cursor:
    /// `"event" [OVERRIDE|NO-OVERRIDE] PROCEDURE "name" [CRC "x"]`, or
    /// `"event" DELETE` in an `UPDATE`. A trigger goes to `triggers`; the event
    /// of a `DELETE` goes to `deleted`.
    fn read_trigger(&mut self, triggers: &mut Vec<Trigger>, deleted: &mut Vec<String>) {
        self.idx += 1;
        let Some(event) = self.trigger_word() else {
            self.skip_unknown_attr_values();
            return;
        };
        let mut trigger = Trigger {
            event,
            procedure: None,
            overridable: false,
            crc: None,
        };
        let mut delete = false;
        let mut progress = Progress::new();
        while let Some(t) = self.tokens.get(self.idx) {
            progress.at(self.idx);
            if t.line_start || self.is_at_next_directive() {
                break;
            }
            let word = Upper::new(self.word_text(t));
            self.idx += 1;
            match word.bytes() {
                b"OVERRIDE" => trigger.overridable = true,
                b"NO-OVERRIDE" => trigger.overridable = false,
                b"DELETE" => delete = true,
                b"PROCEDURE" => trigger.procedure = self.trigger_word(),
                b"CRC" => {
                    trigger.crc = self.trigger_word().filter(|crc| crc != "?");
                }
                _ => {}
            }
        }
        if delete {
            deleted.push(trigger.event);
        } else {
            triggers.push(trigger);
        }
    }

    /// The quoted string or word at the cursor, which `self.idx` passes.
    fn trigger_word(&mut self) -> Option<String> {
        let t = self.tokens.get(self.idx)?;
        if t.line_start {
            return None;
        }
        let text = match t.kind {
            TokKind::QuotedString => self.quoted_string_contents(t).into_owned(),
            TokKind::Word => self.word_text(t).to_string(),
            _ => return None,
        };
        self.idx += 1;
        Some(text)
    }

    fn parse_add_sequence(&mut self) {
        let Some((display_name, source)) = self.expect_quoted() else {
            self.skip_to_next_directive();
            return;
        };
        let mut patch = SequencePatch {
            sequence: Sequence {
                name: fold_atom(&display_name),
                display_name,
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
        self.consume_sequence_options(&mut patch);
        self.outcome.sequences.push(patch.sequence);
    }

    fn consume_sequence_options(&mut self, p: &mut SequencePatch) {
        use sequence_bits as b;
        let mut progress = Progress::within(self.tokens.len());
        loop {
            if self.is_at_next_directive() {
                break;
            }
            progress.at(self.idx);
            let Some(attr) = self.peek_word_upper() else {
                self.idx += 1;
                continue;
            };
            let bit = match attr.bytes() {
                b"INITIAL" => {
                    self.idx += 1;
                    p.sequence.initial = self.expect_i64();
                    b::INITIAL
                }
                b"INCREMENT" => {
                    self.idx += 1;
                    p.sequence.increment = self.expect_i64();
                    b::INCREMENT
                }
                b"MIN-VAL" => {
                    self.idx += 1;
                    p.sequence.min_val = self.expect_i64();
                    b::MIN_VAL
                }
                b"MAX-VAL" => {
                    self.idx += 1;
                    p.sequence.max_val = self.expect_i64();
                    b::MAX_VAL
                }
                b"CYCLE-ON-LIMIT" => {
                    self.idx += 1;
                    if self.peek_kind() == Some(TokKind::Word) && !self.tokens[self.idx].line_start
                    {
                        p.sequence.cycle_on_limit = self.peek_is("YES");
                        self.idx += 1;
                    }
                    b::CYCLE
                }
                _ => {
                    self.skip_unknown_attr();
                    0
                }
            };
            p.set.insert(bit);
        }
    }

    fn parse_add_field(&mut self) {
        let Some((field_name, field_source)) = self.expect_quoted() else {
            self.skip_to_next_directive();
            return;
        };
        if !self.expect_word_ci("OF") {
            self.skip_to_next_directive();
            return;
        }
        let Some((table, table_display)) = self.expect_table() else {
            self.skip_to_next_directive();
            return;
        };
        if !self.expect_word_ci("AS") {
            self.skip_to_next_directive();
            return;
        }
        let data_type = match self.expect_word() {
            Some(text) => SchemaType::classify(text),
            None => {
                self.skip_to_next_directive();
                return;
            }
        };
        let mut patch = FieldPatch {
            field: Field::new(field_name, data_type, field_source),
            set: AttributeSet::default(),
            deleted_triggers: Vec::new(),
        };
        self.consume_field_options(&mut patch);
        self.outcome.fields.push(PendingField {
            table,
            table_display,
            field: patch.field,
        });
    }

    /// The text of a field attribute: a quoted string or a word, and in an
    /// `UPDATE` the bare `?` that clears it.
    fn field_text(&mut self) -> Option<String> {
        if self.patching && self.peek_is("?") {
            self.idx += 1;
            return None;
        }
        self.expect_string_or_word()
    }

    fn consume_field_options(&mut self, p: &mut FieldPatch) {
        let mut progress = Progress::within(self.tokens.len());
        loop {
            if self.is_at_next_directive() {
                break;
            }
            progress.at(self.idx);
            let Some(attr) = self.peek_word_upper() else {
                self.idx += 1;
                continue;
            };
            let bit = self
                .consume_field_text(p, &attr)
                .or_else(|| self.consume_field_number(p, &attr))
                .or_else(|| self.consume_field_flag(p, &attr))
                .or_else(|| self.consume_field_detail(p, &attr));
            match bit {
                Some(bit) => p.set.insert(bit),
                None => self.collect_extra(&mut p.field),
            }
        }
    }

    /// The text attributes of a field. `None` when `attr` is another kind.
    fn consume_field_text(&mut self, p: &mut FieldPatch, attr: &Upper) -> Option<u64> {
        use field_bits as b;
        let (bit, slot) = match attr.bytes() {
            b"FORMAT" => (b::FORMAT, &mut p.field.format),
            b"LABEL" => (b::LABEL, &mut p.field.label),
            b"DESCRIPTION" => (b::DESCRIPTION, &mut p.field.description),
            b"HELP" => (b::HELP, &mut p.field.help),
            b"VALEXP" => (b::VALEXP, &mut p.field.valexp),
            b"VALMSG" => (b::VALMSG, &mut p.field.valmsg),
            b"COLUMN-LABEL" => (b::COLUMN_LABEL, &mut p.field.column_label),
            b"INITIAL" => {
                self.idx += 1;
                let quoted = self
                    .tokens
                    .get(self.idx)
                    .is_some_and(|t| t.kind == TokKind::QuotedString);
                p.field.initial = self.expect_string_or_word();
                if quoted && p.field.initial.as_deref() == Some("?") {
                    p.field
                        .extras
                        .push((fold_atom(Field::INITIAL_QUOTED), String::new()));
                }
                return Some(b::INITIAL);
            }
            _ => return None,
        };
        self.idx += 1;
        *slot = self.field_text();
        Some(bit)
    }

    /// The number attributes of a field. `None` when `attr` is another kind.
    fn consume_field_number(&mut self, p: &mut FieldPatch, attr: &Upper) -> Option<u64> {
        use field_bits as b;
        let (bit, slot) = match attr.bytes() {
            b"POSITION" => (b::POSITION, &mut p.field.position),
            b"ORDER" => (b::ORDER, &mut p.field.order),
            b"MAX-WIDTH" => (b::MAX_WIDTH, &mut p.field.max_width),
            b"DECIMALS" => (b::DECIMALS, &mut p.field.decimals),
            b"EXTENT" => (b::EXTENT, &mut p.field.extent),
            _ => return None,
        };
        self.idx += 1;
        *slot = self.expect_u32();
        Some(bit)
    }

    /// The flags of a field. `None` when `attr` is another kind.
    fn consume_field_flag(&mut self, p: &mut FieldPatch, attr: &Upper) -> Option<u64> {
        use field_bits as b;
        let (bit, mandatory, case_sensitive) = match attr.bytes() {
            b"MANDATORY" => (b::MANDATORY, Some(true), None),
            b"NULL-ALLOWED" => (b::MANDATORY, Some(false), None),
            b"CASE-SENSITIVE" => (b::CASE_SENSITIVE, None, Some(true)),
            b"NOT-CASE-SENSITIVE" => (b::CASE_SENSITIVE, None, Some(false)),
            _ => return None,
        };
        self.idx += 1;
        p.field.mandatory = mandatory.unwrap_or(p.field.mandatory);
        p.field.case_sensitive = case_sensitive.unwrap_or(p.field.case_sensitive);
        Some(bit)
    }

    /// The triggers, the LOB attributes and the `-SA` texts of a field, which
    /// go to its `details`. `None` when `attr` is another kind.
    fn consume_field_detail(&mut self, p: &mut FieldPatch, attr: &Upper) -> Option<u64> {
        use field_bits as b;
        let bit = match attr.bytes() {
            b"FIELD-TRIGGER" => {
                let details = p.field.details.get_or_insert_with(Box::default);
                self.read_trigger(&mut details.triggers, &mut p.deleted_triggers);
                return Some(0);
            }
            b"LOB-AREA" => b::LOB_AREA,
            b"LOB-SIZE" => b::LOB_SIZE,
            b"LOB-BYTES" => b::LOB_BYTES,
            b"CLOB-CODEPAGE" => b::CLOB_CODEPAGE,
            b"CLOB-COLLATION" => b::CLOB_COLLATION,
            b"CLOB-TYPE" => b::CLOB_TYPE,
            b"LABEL-SA" => b::LABEL_SA,
            b"COLUMN-LABEL-SA" => b::COLUMN_LABEL_SA,
            b"FORMAT-SA" => b::FORMAT_SA,
            b"INITIAL-SA" => b::INITIAL_SA,
            b"HELP-SA" => b::HELP_SA,
            b"VALMSG-SA" => b::VALMSG_SA,
            _ => return None,
        };
        self.idx += 1;
        let text = if bit == b::LOB_BYTES || bit == b::CLOB_TYPE {
            None
        } else {
            self.detail_text()
        };
        let number = match bit {
            b::LOB_BYTES => self.expect_u64(),
            b::CLOB_TYPE => self.expect_u32().map(u64::from),
            _ => None,
        };
        let details = p.field.details.get_or_insert_with(Box::default);
        match bit {
            b::LOB_AREA => details.lob_area = text,
            b::LOB_SIZE => details.lob_size = text,
            b::LOB_BYTES => details.lob_bytes = number,
            b::CLOB_CODEPAGE => details.clob_codepage = text,
            b::CLOB_COLLATION => details.clob_collation = text,
            b::CLOB_TYPE => details.clob_type = number.and_then(|n| u32::try_from(n).ok()),
            b::LABEL_SA => details.label_sa = text,
            b::COLUMN_LABEL_SA => details.column_label_sa = text,
            b::FORMAT_SA => details.format_sa = text,
            b::INITIAL_SA => details.initial_sa = text,
            b::HELP_SA => details.help_sa = text,
            _ => details.valmsg_sa = text,
        }
        if **details == FieldDetails::default() {
            p.field.details = None;
        }
        Some(bit)
    }

    /// The value of an attribute that few fields set: a quoted string, a
    /// word, or `?` for no value.
    fn detail_text(&mut self) -> Option<String> {
        if self.peek_is("?") {
            self.idx += 1;
            return None;
        }
        self.expect_string_or_word()
    }

    fn collect_extra(&mut self, f: &mut Field) {
        let attr_atom = fold_atom(self.word_text(&self.tokens[self.idx]));
        self.idx += 1;
        let value = self.collect_attr_value();
        f.extras.push((attr_atom, value));
    }

    /// Collect a free-form attribute value: zero or more tokens on the same
    /// logical option until we see the next attribute keyword (line_start)
    /// or next directive.
    fn collect_attr_value(&mut self) -> String {
        let mut out = String::new();
        let mut first = true;
        let mut progress = Progress::new();
        while self.idx < self.tokens.len() {
            progress.at(self.idx);
            let t = &self.tokens[self.idx];
            if t.line_start {
                break;
            }
            let part = match t.kind {
                TokKind::Word => Cow::Borrowed(self.word_text(t)),
                TokKind::QuotedString => self.quoted_string_contents(t),
                TokKind::LParen | TokKind::RParen | TokKind::Equals | TokKind::Comma => {
                    Cow::Borrowed(self.raw_slice(t))
                }
                // The tokenizer of the model gives no trivia.
                TokKind::Dot
                | TokKind::Annotation
                | TokKind::Whitespace
                | TokKind::Newline
                | TokKind::LineComment
                | TokKind::BlockComment
                | TokKind::Bom
                | TokKind::Error => break,
            };
            if !first {
                out.push(' ');
            }
            first = false;
            out.push_str(&part);
            self.idx += 1;
        }
        out
    }

    fn parse_add_index(&mut self, unique: bool) {
        let Some((name, source)) = self.expect_quoted() else {
            self.skip_to_next_directive();
            return;
        };
        if !self.expect_word_ci("ON") {
            self.skip_to_next_directive();
            return;
        }
        let Some((table, table_display)) = self.expect_table() else {
            self.skip_to_next_directive();
            return;
        };
        let mut index = Index::new(name, source);
        index.unique = unique;
        let mut patch = IndexPatch {
            index,
            set: AttributeSet::default(),
        };
        self.consume_index_options(&mut patch);
        self.outcome.indexes.push(PendingIndex {
            table,
            table_display,
            index: patch.index,
        });
    }

    fn consume_index_options(&mut self, p: &mut IndexPatch) {
        use index_bits as b;
        let mut progress = Progress::within(self.tokens.len());
        loop {
            if self.is_at_next_directive() {
                break;
            }
            progress.at(self.idx);
            let Some(attr) = self.peek_word_upper() else {
                self.idx += 1;
                continue;
            };
            let i = &mut p.index;
            let bit = match attr.bytes() {
                b"AREA" => {
                    self.idx += 1;
                    i.area = self.table_text();
                    b::AREA
                }
                b"UNIQUE" => {
                    self.idx += 1;
                    i.unique = true;
                    b::UNIQUE
                }
                b"PRIMARY" => {
                    self.idx += 1;
                    i.primary = true;
                    b::PRIMARY
                }
                b"WORD" => {
                    self.idx += 1;
                    i.word = true;
                    b::WORD
                }
                b"INACTIVE" => {
                    self.idx += 1;
                    i.inactive = true;
                    b::INACTIVE
                }
                b"DESCRIPTION" => {
                    self.idx += 1;
                    i.description = self.table_text();
                    b::DESCRIPTION
                }
                b"INDEX-FIELD" => {
                    self.idx += 1;
                    if let Some(field) = self.parse_index_field() {
                        p.index.fields.push(field);
                    }
                    b::FIELDS
                }
                b"IS-LOCAL" => {
                    self.idx += 1;
                    i.is_local = true;
                    b::IS_LOCAL
                }
                _ => {
                    self.skip_unknown_attr();
                    0
                }
            };
            p.set.insert(bit);
        }
    }

    fn parse_index_field(&mut self) -> Option<IndexField> {
        let (name, _) = self.expect_quoted()?;
        let mut ascending = true;
        let mut abbreviated = false;
        let mut unsorted = false;
        let mut progress = Progress::new();
        while let Some(w) = self.peek_word_upper() {
            progress.at(self.idx);
            match w.bytes() {
                b"ASCENDING" => {
                    ascending = true;
                    self.idx += 1;
                }
                b"DESCENDING" => {
                    ascending = false;
                    self.idx += 1;
                }
                b"ABBREVIATED" => {
                    abbreviated = true;
                    self.idx += 1;
                }
                b"UNSORTED" => {
                    unsorted = true;
                    self.idx += 1;
                }
                _ => break,
            }
        }
        Some(IndexField {
            name: fold_atom(&name),
            display_name: name,
            ascending,
            abbreviated,
            unsorted,
        })
    }

    // -----------------------------------------------------------------------
    // Helpers
    // -----------------------------------------------------------------------

    fn peek_kind(&self) -> Option<TokKind> {
        self.tokens.get(self.idx).map(|t| t.kind)
    }

    fn peek_word_upper(&self) -> Option<Upper> {
        let t = self.tokens.get(self.idx)?;
        if t.kind != TokKind::Word {
            return None;
        }
        Some(Upper::new(self.word_text(t)))
    }

    /// Whether the next token is the word `keyword` (upper case), in any case.
    fn peek_is(&self, keyword: &str) -> bool {
        self.tokens.get(self.idx).is_some_and(|t| {
            t.kind == TokKind::Word && self.word_text(t).eq_ignore_ascii_case(keyword)
        })
    }

    fn is_at_next_directive(&self) -> bool {
        let Some(t) = self.tokens.get(self.idx) else {
            return true;
        };
        starts_directive(t.kind, t.line_start, self.word_text(t))
    }

    fn expect_quoted(&mut self) -> Option<(String, FileSpan)> {
        let (text, span) = self.expect_quoted_cow()?;
        Some((text.into_owned(), span))
    }

    /// The table that an `OF` or `ON` names: its folded atom and its spelling.
    fn expect_table(&mut self) -> Option<(OxablAtom, Arc<str>)> {
        let (name, _) = self.expect_quoted_cow()?;
        Some(self.table_ref(&name))
    }

    /// The folded atom and the shared spelling of table `name`: consecutive
    /// references to one table share both.
    fn table_ref(&mut self, name: &str) -> (OxablAtom, Arc<str>) {
        if let Some((atom, shown)) = &self.last_table
            && **shown == *name
        {
            return (atom.clone(), Arc::clone(shown));
        }
        let atom = fold_atom(name);
        let shown: Arc<str> = Arc::from(name);
        self.last_table = Some((atom.clone(), Arc::clone(&shown)));
        (atom, shown)
    }

    fn expect_quoted_cow(&mut self) -> Option<(Cow<'a, str>, FileSpan)> {
        let Some(t) = self.tokens.get(self.idx) else {
            self.emit_end_of_file();
            return None;
        };
        if t.kind != TokKind::QuotedString {
            self.emit_at(
                self.idx,
                format!("expected quoted string, got `{}`", self.raw_slice(t)),
            );
            return None;
        }
        let span = FileSpan {
            file: self.file_id,
            span: Span {
                start: t.start,
                end: t.end,
            },
        };
        let text = self.quoted_string_contents(t);
        self.idx += 1;
        Some((text, span))
    }

    fn expect_word(&mut self) -> Option<&'a str> {
        let Some(t) = self.tokens.get(self.idx) else {
            self.emit_end_of_file();
            return None;
        };
        if t.kind != TokKind::Word || self.is_at_next_directive() {
            self.emit_at(
                self.idx,
                format!("expected identifier, got `{}`", self.raw_slice(t)),
            );
            return None;
        }
        let text = self.word_text(t);
        self.idx += 1;
        Some(text)
    }

    fn expect_word_ci(&mut self, expected: &str) -> bool {
        let Some(t) = self
            .tokens
            .get(self.idx)
            .filter(|t| t.kind == TokKind::Word)
        else {
            self.emit_at(self.idx, format!("expected `{expected}`"));
            return false;
        };
        let word = self.word_text(t);
        if word.eq_ignore_ascii_case(expected) {
            self.idx += 1;
            true
        } else {
            let got = word.to_ascii_uppercase();
            self.emit_at(self.idx, format!("expected `{expected}`, got `{got}`"));
            false
        }
    }

    /// Accept either a quoted string or a single unquoted word — mirrors the
    /// `('?' | UNQUOTED_STRING | QUOTED_STRING)` alternatives in the grammar
    /// for many field attributes.
    fn expect_string_or_word(&mut self) -> Option<String> {
        let Some(t) = self.tokens.get(self.idx) else {
            self.emit_end_of_file();
            return None;
        };
        match t.kind {
            TokKind::QuotedString => {
                let v = self.quoted_string_contents(t).into_owned();
                self.idx += 1;
                Some(v)
            }
            TokKind::Word if self.is_at_next_directive() => {
                // The attribute has no value: the next directive is not it.
                self.emit_missing_value();
                None
            }
            TokKind::Word => {
                let v = self.word_text(t).to_string();
                self.idx += 1;
                Some(v)
            }
            _ => {
                self.emit_at(
                    self.idx,
                    format!("expected string or word, got `{}`", self.raw_slice(t)),
                );
                None
            }
        }
    }

    fn expect_u32(&mut self) -> Option<u32> {
        let t = self.tokens.get(self.idx)?;
        if t.kind != TokKind::Word {
            return None;
        }
        let text = self.word_text(t);
        let parsed = text.parse::<i64>().ok()?;
        self.idx += 1;
        if parsed < 0 {
            None
        } else {
            Some(parsed.min(u32::MAX as i64) as u32)
        }
    }

    fn expect_u64(&mut self) -> Option<u64> {
        let t = self.tokens.get(self.idx)?;
        if t.kind != TokKind::Word {
            return None;
        }
        let text = self.word_text(t);
        if text == "?" {
            self.idx += 1;
            return None;
        }
        let parsed = text.parse::<u64>().ok()?;
        self.idx += 1;
        Some(parsed)
    }

    /// A signed integer, or `?` (no value). Anything else is left unconsumed.
    fn expect_i64(&mut self) -> Option<i64> {
        let t = self.tokens.get(self.idx)?;
        if t.kind != TokKind::Word {
            return None;
        }
        let text = self.word_text(t);
        if text == "?" {
            self.idx += 1;
            return None;
        }
        let parsed = text.parse::<i64>().ok()?;
        self.idx += 1;
        Some(parsed)
    }

    fn skip_to_next_directive(&mut self) {
        let mut progress = Progress::new();
        while self.idx < self.tokens.len() && !self.is_at_next_directive() {
            progress.at(self.idx);
            self.idx += 1;
        }
    }

    fn skip_unknown_attr(&mut self) {
        // Unknown attribute on a known directive: consume the attr name and
        // its value(s) until the next attribute or directive. This keeps us
        // resilient to format drift across OpenEdge versions.
        self.idx += 1;
        self.skip_unknown_attr_values();
    }

    /// Skip the rest of an attribute: the tokens up to the next one.
    fn skip_unknown_attr_values(&mut self) {
        let mut progress = Progress::new();
        while self.idx < self.tokens.len() {
            progress.at(self.idx);
            let t = &self.tokens[self.idx];
            if t.line_start {
                break;
            }
            if self.is_at_next_directive() {
                break;
            }
            self.idx += 1;
        }
    }

    fn skip_annotation(&mut self) {
        // @name ( key=value , ... ) .
        self.idx += 1;
        if self.peek_kind() == Some(TokKind::LParen) {
            let mut depth = 0u32;
            let mut progress = Progress::new();
            while self.idx < self.tokens.len() {
                progress.at(self.idx);
                match self.tokens[self.idx].kind {
                    TokKind::LParen => depth += 1,
                    TokKind::RParen => {
                        depth -= 1;
                        if depth == 0 {
                            self.idx += 1;
                            break;
                        }
                    }
                    _ => {}
                }
                self.idx += 1;
            }
        }
        // Optional trailing `.`.
        if self.peek_kind() == Some(TokKind::Dot) {
            self.idx += 1;
        }
    }

    fn skip_footer(&mut self) {
        // `.` PSC? (word '=' (word|number))? (. number?)?
        // Easiest: consume every remaining token. A `.df` file has at most
        // one footer and nothing valid follows it.
        self.idx = self.tokens.len();
    }

    fn emit_at(&mut self, idx: usize, msg: String) {
        let span = match self.tokens.get(idx) {
            Some(t) => FileSpan {
                file: self.file_id,
                span: Span {
                    start: t.start,
                    end: t.end,
                },
            },
            None => FileSpan {
                file: self.file_id,
                span: Span {
                    start: self.src.len() as u32,
                    end: self.src.len() as u32,
                },
            },
        };
        self.outcome
            .diagnostics
            .push(Diagnostic::error(SCHEMA0001, msg, span));
    }

    /// A diagnostic on the attribute keyword just before the cursor, which
    /// has no value.
    fn emit_missing_value(&mut self) {
        let attr = match self.idx.checked_sub(1).and_then(|i| self.tokens.get(i)) {
            Some(t) => self.raw_slice(t).to_ascii_uppercase(),
            None => String::new(),
        };
        let at = self.idx.saturating_sub(1);
        self.emit_at(at, format!("attribute `{attr}` has no value"));
    }

    /// A directive or an attribute that the text ends inside: a file that was
    /// cut is no whole file (OpenEdge backs out the load of such a file).
    fn emit_end_of_file(&mut self) {
        self.emit_at(self.idx, "the text ends inside a directive".to_string());
    }

    fn emit_unexpected(&mut self) {
        let snippet = self
            .tokens
            .get(self.idx)
            .map(|t| self.raw_slice(t).to_string())
            .unwrap_or_default();
        self.emit_at(self.idx, format!("unexpected `{snippet}`"));
    }

    fn raw_slice(&self, t: &Token) -> &'a str {
        &self.src[t.start as usize..t.end as usize]
    }

    fn word_text(&self, t: &Token) -> &'a str {
        self.raw_slice(t)
    }

    fn quoted_string_contents(&self, t: &Token) -> Cow<'a, str> {
        quoted_contents(self.raw_slice(t))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use oxabl_common::FileId;

    fn parse(src: &str) -> ParseOutcome {
        parse_df(src, FileId::new(1))
    }

    #[test]
    fn empty_input_produces_no_records() {
        let out = parse("");
        assert!(out.tables.is_empty());
        assert!(out.fields.is_empty());
        assert!(out.indexes.is_empty());
        assert!(out.diagnostics.is_empty());
    }

    #[test]
    fn parses_minimal_add_table() {
        let out = parse("ADD TABLE \"Customer\"\n");
        assert_eq!(out.tables.len(), 1);
        assert_eq!(out.tables[0].display_name, "Customer");
        assert!(out.diagnostics.is_empty());
    }

    #[test]
    fn parses_add_table_with_attributes() {
        let out = parse(
            r#"
ADD TABLE "Customer"
  AREA "Inventory"
  DESCRIPTION "Customer table."
  DUMP-NAME "customer"
"#,
        );
        assert_eq!(out.tables.len(), 1);
        let t = &out.tables[0];
        assert_eq!(t.area.as_deref(), Some("Inventory"));
        assert_eq!(t.description.as_deref(), Some("Customer table."));
        assert_eq!(t.dump_name.as_deref(), Some("customer"));
    }

    #[test]
    fn parses_add_field() {
        let out = parse(
            r#"
ADD FIELD "CustNum" OF "Customer" AS integer
  FORMAT ">>,>>9"
  INITIAL "0"
  LABEL "Customer Num"
  POSITION 2
  MAX-WIDTH 4
  ORDER 10
  MANDATORY
"#,
        );
        assert_eq!(out.fields.len(), 1);
        let pf = &out.fields[0];
        assert_eq!(&*pf.table_display, "Customer");
        assert_eq!(pf.field.display_name, "CustNum");
        assert_eq!(pf.field.data_type, SchemaType::Integer);
        assert_eq!(pf.field.format.as_deref(), Some(">>,>>9"));
        assert_eq!(pf.field.initial.as_deref(), Some("0"));
        assert_eq!(pf.field.label.as_deref(), Some("Customer Num"));
        assert_eq!(pf.field.position, Some(2));
        assert_eq!(pf.field.max_width, Some(4));
        assert_eq!(pf.field.order, Some(10));
        assert!(pf.field.mandatory);
    }

    #[test]
    fn a_quoted_question_mark_initial_is_not_the_unknown_value() {
        let out = parse(
            r#"
ADD FIELD "a" OF "T" AS date
  INITIAL ?
ADD FIELD "b" OF "T" AS character
  INITIAL "?"
ADD FIELD "c" OF "T" AS character
  INITIAL ""
ADD FIELD "d" OF "T" AS character
"#,
        );
        let unknown: Vec<bool> = out
            .fields
            .iter()
            .map(|f| f.field.initial_is_unknown())
            .collect();
        assert_eq!(unknown, [true, false, false, false]);
        assert_eq!(out.fields[1].field.initial.as_deref(), Some("?"));
    }

    #[test]
    fn parses_add_index_with_fields() {
        let out = parse(
            r#"
ADD UNIQUE INDEX "custnum" ON "Customer"
  AREA "Inventory"
  PRIMARY
  INDEX-FIELD "CustNum" ASCENDING
"#,
        );
        assert_eq!(out.indexes.len(), 1);
        let pi = &out.indexes[0];
        assert_eq!(&*pi.table_display, "Customer");
        assert!(pi.index.unique);
        assert!(pi.index.primary);
        assert_eq!(pi.index.area.as_deref(), Some("Inventory"));
        assert_eq!(pi.index.fields.len(), 1);
        assert_eq!(pi.index.fields[0].display_name, "CustNum");
        assert!(pi.index.fields[0].ascending);
    }

    #[test]
    fn multi_field_index() {
        let out = parse(
            r#"
ADD INDEX "composite" ON "Order"
  INDEX-FIELD "CustNum" ASCENDING
  INDEX-FIELD "OrderDate" DESCENDING
"#,
        );
        assert_eq!(out.indexes.len(), 1);
        assert_eq!(out.indexes[0].index.fields.len(), 2);
        assert!(out.indexes[0].index.fields[0].ascending);
        assert!(!out.indexes[0].index.fields[1].ascending);
    }

    #[test]
    fn parses_add_sequence() {
        let out = parse(
            r#"
ADD SEQUENCE "NextNum"
  INITIAL 1000
  INCREMENT -2
  CYCLE-ON-LIMIT yes
  MIN-VAL 5
  MAX-VAL ?

ADD TABLE "Customer"
"#,
        );
        assert_eq!(out.tables.len(), 1);
        assert!(out.diagnostics.is_empty());
        assert_eq!(out.sequences.len(), 1);
        let s = &out.sequences[0];
        assert_eq!(s.display_name, "NextNum");
        assert_eq!(s.name, fold_atom("nextnum"));
        assert_eq!(s.initial, Some(1000));
        assert_eq!(s.increment, Some(-2));
        assert_eq!(s.min_val, Some(5));
        assert_eq!(s.max_val, None);
        assert!(s.cycle_on_limit);
    }

    #[test]
    fn add_sequence_with_no_attributes_and_unknown_attribute() {
        let out = parse(
            r#"
ADD SEQUENCE "Bare"

ADD SEQUENCE "Odd"
  FUTURE-ATTR "x"
  CYCLE-ON-LIMIT no
"#,
        );
        assert!(out.diagnostics.is_empty());
        assert_eq!(out.sequences.len(), 2);
        assert_eq!(out.sequences[0].initial, None);
        assert!(!out.sequences[1].cycle_on_limit);
    }

    #[test]
    fn reads_update_drop_rename_and_skips_change() {
        let out = parse(
            r#"
UPDATE TABLE "Old"
  ENCRYPTION YES
DROP TABLE "Gone"
RENAME FIELD "a" OF "T" TO "b"
CHANGE TABLE "Odd"
ADD TABLE "Kept"
"#,
        );
        assert_eq!(out.tables.len(), 1);
        assert_eq!(out.tables[0].display_name, "Kept");
        let kinds: Vec<_> = out
            .changes
            .iter()
            .map(|c| (c.action.keyword(), c.target.describe()))
            .collect();
        assert_eq!(
            kinds,
            [
                ("UPDATE", "table `Old`".to_string()),
                ("DROP", "table `Gone`".to_string()),
                ("RENAME", "field `a` of table `T`".to_string()),
            ]
        );
        let skipped: Vec<_> = out.skipped.iter().map(|s| s.keyword.as_str()).collect();
        assert_eq!(skipped, ["CHANGE"]);
        assert!(out.diagnostics.is_empty());
    }

    #[test]
    fn a_change_covers_its_whole_directive() {
        let src = "DROP INDEX \"i\" ON \"t\"\nUPDATE TABLE \"t\"\n  LABEL \"x\"\n";
        let out = parse(src);
        let spans: Vec<&str> = out
            .changes
            .iter()
            .map(|c| &src[c.source.span.start as usize..c.source.span.end as usize])
            .collect();
        assert_eq!(
            spans,
            [
                "DROP INDEX \"i\" ON \"t\"",
                "UPDATE TABLE \"t\"\n  LABEL \"x\""
            ]
        );
    }

    #[test]
    fn an_update_that_writes_nothing_sets_nothing() {
        let out = parse("UPDATE TABLE \"t\"\nUPDATE FIELD \"f\" OF \"t\"\n");
        for change in &out.changes {
            let crate::patch::ChangeAction::Update(patch) = &change.action else {
                panic!("an update");
            };
            let set = match patch {
                crate::patch::Patch::Table(p) => p.set,
                crate::patch::Patch::Field(p) => p.set,
                _ => panic!("a table or a field"),
            };
            assert_eq!(set, crate::patch::AttributeSet::default());
        }
    }

    #[test]
    fn handles_line_comments() {
        let out = parse(
            r#"
# hand-edited note
ADD TABLE "Customer"
  # comment inside directive
  AREA "Main"
"#,
        );
        assert_eq!(out.tables.len(), 1);
        assert_eq!(out.tables[0].area.as_deref(), Some("Main"));
    }

    #[test]
    fn handles_crlf_line_endings() {
        let src = "ADD TABLE \"Customer\"\r\n  AREA \"Main\"\r\n";
        let out = parse(src);
        assert_eq!(out.tables.len(), 1);
        assert_eq!(out.tables[0].area.as_deref(), Some("Main"));
    }

    #[test]
    fn strips_utf8_bom() {
        let mut src = vec![0xEF, 0xBB, 0xBF];
        src.extend_from_slice(b"ADD TABLE \"Customer\"\n");
        let out = parse(std::str::from_utf8(&src).unwrap());
        assert_eq!(out.tables.len(), 1);
        assert!(out.diagnostics.is_empty());
    }

    #[test]
    fn embedded_quote_decodes() {
        let out = parse(r#"ADD TABLE "Quote""Test""#);
        assert_eq!(out.tables.len(), 1);
        assert_eq!(out.tables[0].display_name, "Quote\"Test");
    }

    #[test]
    fn unknown_attr_round_trips_to_extras() {
        let out = parse(
            r#"
ADD FIELD "f" OF "T" AS integer
  SHADOW-COL "col"
  FOREIGN-POS 5
  FORMAT "zz9"
"#,
        );
        assert_eq!(out.fields.len(), 1);
        let f = &out.fields[0].field;
        assert_eq!(f.format.as_deref(), Some("zz9"));
        assert!(
            f.extras.iter().any(|(k, _)| *k == fold_atom("SHADOW-COL")),
            "expected SHADOW-COL in extras; got {:?}",
            f.extras
        );
        assert!(
            f.extras.iter().any(|(k, _)| *k == fold_atom("FOREIGN-POS")),
            "expected FOREIGN-POS in extras; got {:?}",
            f.extras
        );
    }

    #[test]
    fn missing_quoted_name_emits_diagnostic_and_recovers() {
        let out = parse(
            r#"
ADD TABLE
ADD TABLE "Customer"
"#,
        );
        assert_eq!(out.tables.len(), 1);
        assert_eq!(out.tables[0].display_name, "Customer");
        assert!(!out.diagnostics.is_empty());
    }

    #[test]
    fn unknown_data_type_round_trips_as_unknown() {
        let out = parse("ADD FIELD \"x\" OF \"T\" AS com-handle\n");
        let dt = &out.fields[0].field.data_type;
        match dt {
            SchemaType::Unknown(atom) => assert_eq!(*atom, fold_atom("com-handle")),
            other => panic!("expected Unknown, got {other:?}"),
        }
    }

    #[test]
    fn footer_psc_trailer_is_ignored() {
        let src = r#"
ADD TABLE "X"
.
PSC
cpstream=ISO8859-15
.
0000060070
"#;
        let out = parse(src);
        assert_eq!(out.tables.len(), 1);
        assert!(out.diagnostics.is_empty());
    }

    #[test]
    fn annotation_directive_is_skipped() {
        let out = parse(
            r#"
@Some.Annotation(key="value").
ADD TABLE "Customer"
"#,
        );
        assert_eq!(out.tables.len(), 1);
    }

    #[test]
    fn add_sequence_then_add_field_associates_field() {
        let out = parse(
            r#"
ADD SEQUENCE "NextNum"
  INITIAL 1

ADD TABLE "T"
ADD FIELD "f" OF "T" AS character
"#,
        );
        assert_eq!(out.tables.len(), 1);
        assert_eq!(out.fields.len(), 1);
        assert_eq!(&*out.fields[0].table_display, "T");
    }
}
