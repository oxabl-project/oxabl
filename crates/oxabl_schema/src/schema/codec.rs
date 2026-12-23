//! The binary form of a loaded schema and the diagnostics of its load.
//!
//! A cache keeps this form, so it is read as untrusted: every count and length
//! is checked against the bytes that remain, and `decode` gives `None` for
//! anything it does not fully understand. `encode` gives `None` for a schema
//! it cannot give back exactly, so the loader then writes no entry.
//!
//! Names are written once, as the `.df` spelled them: the folded atom of each
//! is made again on reading. `encode` checks that each atom is the fold of its
//! spelling, which every loaded schema holds.
//!
//! The text of every string is in one pool before the records, which refer to
//! it by length, so reading checks the UTF-8 of the whole pool once.

use std::path::PathBuf;

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, DiagnosticCode, FileId, FileSpan, Label, Severity};
use oxabl_lexer::oxabl_atom::OxablAtom;

use super::multi::Multi;
use super::{
    Field, FieldDetails, Index, IndexField, Schema, SchemaRevision, SchemaType, Sequence, Table,
    Trigger, position, sort_table_ids,
};
use crate::atom::fold_atom;
use crate::database::{DATABASES_MAX, Database, DatabaseId};
use crate::diagnostics::{
    SCHEMA0001, SCHEMA0010, SCHEMA0011, SCHEMA0012, SCHEMA0020, SCHEMA0021, SCHEMA0030, SCHEMA0031,
};

const MAGIC: &[u8; 8] = b"OXSCHEMA";
/// Raise it with any change of the layout below.
const VERSION: u32 = 3;

const CODES: [&str; 8] = [
    SCHEMA0001, SCHEMA0010, SCHEMA0011, SCHEMA0012, SCHEMA0020, SCHEMA0021, SCHEMA0030, SCHEMA0031,
];

/// The bytes of `schema` and `diagnostics`, or `None` when they do not
/// round-trip.
pub(crate) fn encode(schema: &Schema, diagnostics: &[Diagnostic]) -> Option<Vec<u8>> {
    let mut w = Writer {
        records: Vec::with_capacity(1 << 16),
        pool: String::with_capacity(1 << 16),
    };
    w.u32(schema.revision.raw());
    w.u8(u8::from(schema.metaschema));
    w.databases(schema)?;
    w.len(schema.arena.len());
    for table in &schema.arena {
        w.table(table)?;
    }
    w.len(schema.sequences.len());
    for sequence in &schema.sequences {
        w.sequence(sequence)?;
    }
    w.len(schema.source_files.len());
    for (file, path) in &schema.source_files {
        w.u32(file.raw());
        w.str(path.to_str()?);
    }
    w.len(diagnostics.len());
    for diagnostic in diagnostics {
        w.diagnostic(diagnostic)?;
    }
    let mut out = Vec::with_capacity(MAGIC.len() + 8 + w.pool.len() + w.records.len());
    out.extend_from_slice(MAGIC);
    out.extend_from_slice(&VERSION.to_le_bytes());
    out.extend_from_slice(&u32::try_from(w.pool.len()).ok()?.to_le_bytes());
    out.extend_from_slice(w.pool.as_bytes());
    out.extend_from_slice(&w.records);
    Some(out)
}

/// The schema and the load diagnostics that `encode` wrote, or `None` when
/// `bytes` are not exactly such a form.
pub(crate) fn decode(bytes: &[u8]) -> Option<(Schema, Vec<Diagnostic>)> {
    let mut r = Reader {
        pool: "",
        records: bytes,
    };
    if r.take(MAGIC.len())? != MAGIC || r.u32()? != VERSION {
        return None;
    }
    let pool = r.u32()? as usize;
    r.pool = std::str::from_utf8(r.take(pool)?).ok()?;
    let mut schema = Schema::empty();
    schema.revision = SchemaRevision::new(r.u32()?);
    schema.metaschema = match r.u8()? {
        0 => false,
        1 => true,
        _ => return None,
    };
    let (databases, aliases) = r.databases()?;
    let single = databases.is_empty();
    if single && !aliases.is_empty() {
        return None;
    }
    r.tables(&mut schema, single)?;
    r.sequences(&mut schema, single)?;
    let files = r.count(8)?;
    for _ in 0..files {
        let file = FileId::new(r.u32()?);
        let path = PathBuf::from(r.str()?);
        if single {
            schema.record_source_file(file, path);
        } else {
            schema.source_files.push((file, path));
        }
    }
    if !single {
        let multi = Multi::build(&schema.arena, &schema.sequences, databases, aliases)?;
        schema.multi = Some(Box::new(multi));
    }
    let count = r.count(MIN_DIAGNOSTIC)?;
    let mut diagnostics = Vec::with_capacity(count);
    for _ in 0..count {
        diagnostics.push(r.diagnostic()?);
    }
    (r.records.is_empty() && r.pool.is_empty()).then_some((schema, diagnostics))
}

// The fewest bytes of one element of each list, so a count that the bytes
// cannot hold is refused before anything is reserved for it. Each is the sum
// of the sizes of the fixed parts of its record, as `Writer` writes them: a
// bound that is too small only refuses later, and one that is too large
// refuses a good entry.
const MIN_DATABASE: usize = 8;
const MIN_ALIAS: usize = 5;
const MIN_TABLE: usize = 31;
const MIN_FIELD: usize = 25;
const MIN_INDEX: usize = 21;
const MIN_TRIGGER: usize = 5;
const MIN_SEQUENCE: usize = 18;
const MIN_DIAGNOSTIC: usize = 26;

// The breakdown of each bound, as `Writer` writes the fixed parts of a record.
const _: () = {
    assert!(MIN_DATABASE == 4 + 4);
    assert!(MIN_ALIAS == 4 + 1);
    assert!(MIN_TABLE == 4 + 1 + 2 + 12 + 4 + 4 + 4);
    assert!(MIN_FIELD == 4 + 1 + 4 + 4 + 12);
    assert!(MIN_INDEX == 4 + 1 + 4 + 12);
    assert!(MIN_TRIGGER == 4 + 1);
    assert!(MIN_SEQUENCE == 4 + 1 + 1 + 12);
    assert!(MIN_DIAGNOSTIC == 1 + 4 + 4 + 12 + 4 + 1);
};

// Presence and truth bits of a table, a field, an index and a sequence.
const T_FROZEN: u16 = 1;
const T_HIDDEN: u16 = 1 << 1;
const T_AREA: u16 = 1 << 2;
const T_DESCRIPTION: u16 = 1 << 3;
const T_DUMP_NAME: u16 = 1 << 4;
const T_LABEL: u16 = 1 << 5;
const T_VALEXP: u16 = 1 << 6;
const T_VALMSG: u16 = 1 << 7;
const T_CATEGORY: u16 = 1 << 8;
const T_MULTITENANT: u16 = 1 << 9;
const T_KEEP_DEFAULT_AREA: u16 = 1 << 10;
const T_BUFFER_POOL: u16 = 1 << 11;
const T_ENCRYPTION_SET: u16 = 1 << 12;
const T_ENCRYPTION_ON: u16 = 1 << 13;
const T_CIPHER_NAME: u16 = 1 << 14;
const T_KNOWN: u16 = (1 << 15) - 1;

const F_MANDATORY: u32 = 1;
const F_CASE_SENSITIVE: u32 = 1 << 1;
const F_EXTENT: u32 = 1 << 2;
const F_FORMAT: u32 = 1 << 3;
const F_LABEL: u32 = 1 << 4;
const F_INITIAL: u32 = 1 << 5;
const F_DESCRIPTION: u32 = 1 << 6;
const F_DECIMALS: u32 = 1 << 7;
const F_POSITION: u32 = 1 << 8;
const F_ORDER: u32 = 1 << 9;
const F_MAX_WIDTH: u32 = 1 << 10;
const F_HELP: u32 = 1 << 11;
const F_VALEXP: u32 = 1 << 12;
const F_VALMSG: u32 = 1 << 13;
const F_COLUMN_LABEL: u32 = 1 << 14;
const F_DETAILS: u32 = 1 << 15;
const F_KNOWN: u32 = (1 << 16) - 1;

const D_LOB_AREA: u16 = 1;
const D_LOB_BYTES: u16 = 1 << 1;
const D_LOB_SIZE: u16 = 1 << 2;
const D_CLOB_CODEPAGE: u16 = 1 << 3;
const D_CLOB_COLLATION: u16 = 1 << 4;
const D_CLOB_TYPE: u16 = 1 << 5;
const D_LABEL_SA: u16 = 1 << 6;
const D_COLUMN_LABEL_SA: u16 = 1 << 7;
const D_FORMAT_SA: u16 = 1 << 8;
const D_INITIAL_SA: u16 = 1 << 9;
const D_HELP_SA: u16 = 1 << 10;
const D_VALMSG_SA: u16 = 1 << 11;
const D_KNOWN: u16 = (1 << 12) - 1;

const G_PROCEDURE: u8 = 1;
const G_CRC: u8 = 1 << 1;
const G_OVERRIDABLE: u8 = 1 << 2;
const G_KNOWN: u8 = (1 << 3) - 1;

const I_UNIQUE: u8 = 1;
const I_PRIMARY: u8 = 1 << 1;
const I_WORD: u8 = 1 << 2;
const I_INACTIVE: u8 = 1 << 3;
const I_AREA: u8 = 1 << 4;
const I_DESCRIPTION: u8 = 1 << 5;
const I_IS_LOCAL: u8 = 1 << 6;
const I_KNOWN: u8 = (1 << 7) - 1;

const X_ASCENDING: u8 = 1;
const X_ABBREVIATED: u8 = 1 << 1;
const X_UNSORTED: u8 = 1 << 2;

const S_CYCLE: u8 = 1;
const S_INITIAL: u8 = 1 << 1;
const S_INCREMENT: u8 = 1 << 2;
const S_MIN_VAL: u8 = 1 << 3;
const S_MAX_VAL: u8 = 1 << 4;

const TYPES: [SchemaType; 15] = [
    SchemaType::Integer,
    SchemaType::Int64,
    SchemaType::Decimal,
    SchemaType::Character,
    SchemaType::Longchar,
    SchemaType::Logical,
    SchemaType::Date,
    SchemaType::Datetime,
    SchemaType::DatetimeTz,
    SchemaType::Handle,
    SchemaType::Raw,
    SchemaType::Recid,
    SchemaType::Rowid,
    SchemaType::Blob,
    SchemaType::Clob,
];
const TYPE_UNKNOWN: u8 = TYPES.len() as u8;
const TYPE_ERROR: u8 = TYPE_UNKNOWN + 1;

fn has_upper(s: &str) -> bool {
    s.bytes().any(|b| b.is_ascii_uppercase())
}

struct Writer {
    records: Vec<u8>,
    pool: String,
}

impl Writer {
    fn u8(&mut self, v: u8) {
        self.records.push(v);
    }

    fn u16(&mut self, v: u16) {
        self.records.extend_from_slice(&v.to_le_bytes());
    }

    fn u32(&mut self, v: u32) {
        self.records.extend_from_slice(&v.to_le_bytes());
    }

    fn i64(&mut self, v: i64) {
        self.records.extend_from_slice(&v.to_le_bytes());
    }

    fn u64(&mut self, v: u64) {
        self.records.extend_from_slice(&v.to_le_bytes());
    }

    fn len(&mut self, n: usize) {
        self.u32(u32::try_from(n).unwrap_or(u32::MAX));
    }

    fn str(&mut self, s: &str) {
        self.len(s.len());
        self.pool.push_str(s);
    }

    fn opt_str(&mut self, s: &Option<String>) {
        if let Some(s) = s {
            self.str(s);
        }
    }

    fn opt_u32(&mut self, v: Option<u32>) {
        if let Some(v) = v {
            self.u32(v);
        }
    }

    fn span(&mut self, s: FileSpan) {
        self.u32(s.file.raw());
        self.u32(s.span.start);
        self.u32(s.span.end);
    }

    /// `name` must be the fold of `shown`, or the entry would not give it back.
    fn name(&mut self, name: &OxablAtom, shown: &str) -> Option<()> {
        let name: &str = name;
        (name.len() == shown.len() && name.eq_ignore_ascii_case(shown) && !has_upper(name))
            .then(|| self.str(shown))
    }

    /// The databases and aliases of two or more databases. Single mode writes
    /// two empty lists: its one database is the list of source files.
    fn databases(&mut self, schema: &Schema) -> Option<()> {
        let Some(multi) = &schema.multi else {
            self.len(0);
            self.len(0);
            return Some(());
        };
        self.len(multi.databases.len());
        for database in &multi.databases {
            self.name(database.name.as_ref()?, &database.display_name)?;
            self.len(database.files.len());
            for file in &database.files {
                self.u32(file.raw());
            }
        }
        self.len(multi.aliases.len());
        for (alias, database) in &multi.aliases {
            self.str(alias);
            self.u8(database.raw());
        }
        Some(())
    }

    fn table(&mut self, t: &Table) -> Option<()> {
        self.name(&t.name, &t.display_name)?;
        self.u8(t.database.raw());
        let mut bits = 0u16;
        for (set, bit) in [
            (t.frozen, T_FROZEN),
            (t.hidden, T_HIDDEN),
            (t.area.is_some(), T_AREA),
            (t.description.is_some(), T_DESCRIPTION),
            (t.dump_name.is_some(), T_DUMP_NAME),
            (t.label.is_some(), T_LABEL),
            (t.valexp.is_some(), T_VALEXP),
            (t.valmsg.is_some(), T_VALMSG),
            (t.category.is_some(), T_CATEGORY),
            (t.multitenant, T_MULTITENANT),
            (t.keep_default_area, T_KEEP_DEFAULT_AREA),
            (t.buffer_pool.is_some(), T_BUFFER_POOL),
            (t.encryption.is_some(), T_ENCRYPTION_SET),
            (t.encryption == Some(true), T_ENCRYPTION_ON),
            (t.cipher_name.is_some(), T_CIPHER_NAME),
        ] {
            if set {
                bits |= bit;
            }
        }
        self.u16(bits);
        for s in [
            &t.area,
            &t.description,
            &t.dump_name,
            &t.label,
            &t.valexp,
            &t.valmsg,
            &t.category,
            &t.buffer_pool,
            &t.cipher_name,
        ] {
            self.opt_str(s);
        }
        self.triggers(&t.triggers);
        self.span(t.source);
        self.len(t.fields.len());
        for field in &t.fields {
            self.field(field)?;
        }
        self.len(t.indexes.len());
        for index in &t.indexes {
            self.index(index)?;
        }
        Some(())
    }

    fn triggers(&mut self, triggers: &[Trigger]) {
        self.len(triggers.len());
        for trigger in triggers {
            self.str(&trigger.event);
            let mut bits = 0u8;
            for (set, bit) in [
                (trigger.procedure.is_some(), G_PROCEDURE),
                (trigger.crc.is_some(), G_CRC),
                (trigger.overridable, G_OVERRIDABLE),
            ] {
                if set {
                    bits |= bit;
                }
            }
            self.u8(bits);
            self.opt_str(&trigger.procedure);
            self.opt_str(&trigger.crc);
        }
    }

    fn details(&mut self, d: &FieldDetails) {
        self.triggers(&d.triggers);
        let mut bits = 0u16;
        for (set, bit) in [
            (d.lob_area.is_some(), D_LOB_AREA),
            (d.lob_bytes.is_some(), D_LOB_BYTES),
            (d.lob_size.is_some(), D_LOB_SIZE),
            (d.clob_codepage.is_some(), D_CLOB_CODEPAGE),
            (d.clob_collation.is_some(), D_CLOB_COLLATION),
            (d.clob_type.is_some(), D_CLOB_TYPE),
            (d.label_sa.is_some(), D_LABEL_SA),
            (d.column_label_sa.is_some(), D_COLUMN_LABEL_SA),
            (d.format_sa.is_some(), D_FORMAT_SA),
            (d.initial_sa.is_some(), D_INITIAL_SA),
            (d.help_sa.is_some(), D_HELP_SA),
            (d.valmsg_sa.is_some(), D_VALMSG_SA),
        ] {
            if set {
                bits |= bit;
            }
        }
        self.u16(bits);
        self.opt_str(&d.lob_area);
        if let Some(bytes) = d.lob_bytes {
            self.u64(bytes);
        }
        self.opt_str(&d.lob_size);
        self.opt_str(&d.clob_codepage);
        self.opt_str(&d.clob_collation);
        self.opt_u32(d.clob_type);
        for s in [
            &d.label_sa,
            &d.column_label_sa,
            &d.format_sa,
            &d.initial_sa,
            &d.help_sa,
            &d.valmsg_sa,
        ] {
            self.opt_str(s);
        }
    }

    fn field(&mut self, f: &Field) -> Option<()> {
        self.name(&f.name, &f.display_name)?;
        match &f.data_type {
            SchemaType::Unknown(atom) => {
                self.u8(TYPE_UNKNOWN);
                self.str(atom);
            }
            SchemaType::Error => self.u8(TYPE_ERROR),
            known => self.u8(TYPES.iter().position(|t| t == known)? as u8),
        }
        let mut bits = 0u32;
        for (set, bit) in [
            (f.mandatory, F_MANDATORY),
            (f.case_sensitive, F_CASE_SENSITIVE),
            (f.extent.is_some(), F_EXTENT),
            (f.format.is_some(), F_FORMAT),
            (f.label.is_some(), F_LABEL),
            (f.initial.is_some(), F_INITIAL),
            (f.description.is_some(), F_DESCRIPTION),
            (f.decimals.is_some(), F_DECIMALS),
            (f.position.is_some(), F_POSITION),
            (f.order.is_some(), F_ORDER),
            (f.max_width.is_some(), F_MAX_WIDTH),
            (f.help.is_some(), F_HELP),
            (f.valexp.is_some(), F_VALEXP),
            (f.valmsg.is_some(), F_VALMSG),
            (f.column_label.is_some(), F_COLUMN_LABEL),
            (f.details.is_some(), F_DETAILS),
        ] {
            if set {
                bits |= bit;
            }
        }
        self.u32(bits);
        self.opt_u32(f.extent);
        self.opt_str(&f.format);
        self.opt_str(&f.label);
        self.opt_str(&f.initial);
        self.opt_str(&f.description);
        self.opt_u32(f.decimals);
        self.opt_u32(f.position);
        self.opt_u32(f.order);
        self.opt_u32(f.max_width);
        self.opt_str(&f.help);
        self.opt_str(&f.valexp);
        self.opt_str(&f.valmsg);
        self.opt_str(&f.column_label);
        if let Some(details) = &f.details {
            self.details(details);
        }
        self.len(f.extras.len());
        for (key, value) in &f.extras {
            self.str(key);
            self.str(value);
        }
        self.span(f.source);
        Some(())
    }

    fn index(&mut self, i: &Index) -> Option<()> {
        self.name(&i.name, &i.display_name)?;
        let mut bits = 0u8;
        for (set, bit) in [
            (i.unique, I_UNIQUE),
            (i.primary, I_PRIMARY),
            (i.word, I_WORD),
            (i.inactive, I_INACTIVE),
            (i.area.is_some(), I_AREA),
            (i.description.is_some(), I_DESCRIPTION),
            (i.is_local, I_IS_LOCAL),
        ] {
            if set {
                bits |= bit;
            }
        }
        self.u8(bits);
        self.opt_str(&i.area);
        self.opt_str(&i.description);
        self.len(i.fields.len());
        for field in &i.fields {
            self.name(&field.name, &field.display_name)?;
            let mut bits = 0u8;
            for (set, bit) in [
                (field.ascending, X_ASCENDING),
                (field.abbreviated, X_ABBREVIATED),
                (field.unsorted, X_UNSORTED),
            ] {
                if set {
                    bits |= bit;
                }
            }
            self.u8(bits);
        }
        self.span(i.source);
        Some(())
    }

    fn sequence(&mut self, s: &Sequence) -> Option<()> {
        self.name(&s.name, &s.display_name)?;
        self.u8(s.database.raw());
        let mut bits = 0u8;
        for (set, bit) in [
            (s.cycle_on_limit, S_CYCLE),
            (s.initial.is_some(), S_INITIAL),
            (s.increment.is_some(), S_INCREMENT),
            (s.min_val.is_some(), S_MIN_VAL),
            (s.max_val.is_some(), S_MAX_VAL),
        ] {
            if set {
                bits |= bit;
            }
        }
        self.u8(bits);
        for v in [s.initial, s.increment, s.min_val, s.max_val]
            .into_iter()
            .flatten()
        {
            self.i64(v);
        }
        self.span(s.source);
        Some(())
    }

    fn diagnostic(&mut self, d: &Diagnostic) -> Option<()> {
        self.u8(match d.severity {
            Severity::Error => 0,
            Severity::Warning => 1,
            Severity::Info => 2,
            Severity::Hint => 3,
        });
        CODES.contains(&d.code.0).then(|| self.str(d.code.0))?;
        self.str(&d.message);
        self.span(d.span);
        self.len(d.labels.len());
        for label in &d.labels {
            self.span(label.span);
            self.str(&label.message);
        }
        match &d.help {
            Some(help) => {
                self.u8(1);
                self.str(help);
            }
            None => self.u8(0),
        }
        Some(())
    }
}

/// The databases of a schema and its aliases.
type DatabaseLists = (Vec<Database>, Vec<(String, DatabaseId)>);

struct Reader<'a> {
    /// The text of the strings not read yet.
    pool: &'a str,
    records: &'a [u8],
}

impl<'a> Reader<'a> {
    fn take(&mut self, n: usize) -> Option<&'a [u8]> {
        let (head, rest) = self.records.split_at_checked(n)?;
        self.records = rest;
        Some(head)
    }

    fn u8(&mut self) -> Option<u8> {
        Some(self.take(1)?[0])
    }

    fn u16(&mut self) -> Option<u16> {
        Some(u16::from_le_bytes(self.take(2)?.try_into().ok()?))
    }

    fn u32(&mut self) -> Option<u32> {
        Some(u32::from_le_bytes(self.take(4)?.try_into().ok()?))
    }

    fn i64(&mut self) -> Option<i64> {
        Some(i64::from_le_bytes(self.take(8)?.try_into().ok()?))
    }

    fn u64(&mut self) -> Option<u64> {
        Some(u64::from_le_bytes(self.take(8)?.try_into().ok()?))
    }

    /// A list length, refused when `min` bytes for each element are not left.
    fn count(&mut self, min: usize) -> Option<usize> {
        let n = self.u32()? as usize;
        (n.checked_mul(min)? <= self.records.len()).then_some(n)
    }

    /// The next string of the pool; `None` when it ends inside a character.
    fn str(&mut self) -> Option<&'a str> {
        let n = self.u32()? as usize;
        let (head, rest) = (self.pool.get(..n)?, self.pool.get(n..)?);
        self.pool = rest;
        Some(head)
    }

    fn string(&mut self) -> Option<String> {
        self.str().map(str::to_owned)
    }

    fn opt_string(&mut self, present: bool) -> Option<Option<String>> {
        if present {
            self.string().map(Some)
        } else {
            Some(None)
        }
    }

    fn opt_u32(&mut self, present: bool) -> Option<Option<u32>> {
        if present {
            self.u32().map(Some)
        } else {
            Some(None)
        }
    }

    fn span(&mut self) -> Option<FileSpan> {
        let file = FileId::new(self.u32()?);
        let start = self.u32()?;
        let end = self.u32()?;
        Some(FileSpan {
            file,
            span: Span { start, end },
        })
    }

    /// The tables, with the name maps of single mode.
    fn tables(&mut self, schema: &mut Schema, single: bool) -> Option<()> {
        let tables = self.count(MIN_TABLE)?;
        schema.arena.reserve_exact(tables);
        if single {
            schema.tables.reserve(tables);
        }
        for at in 0..tables {
            let table = self.table()?;
            if single
                && (table.database != DatabaseId::FIRST
                    || schema
                        .tables
                        .insert(table.name.clone(), super::TableId::new(position(at)))
                        .is_some())
            {
                return None;
            }
            schema.arena.push(table);
        }
        if single {
            schema.by_name = (0..position(tables)).map(super::TableId::new).collect();
            let arena = &schema.arena;
            sort_table_ids(&mut schema.by_name, &|a, b| {
                arena[a.index()]
                    .name
                    .as_str()
                    .cmp(arena[b.index()].name.as_str())
            });
        }
        Some(())
    }

    fn sequences(&mut self, schema: &mut Schema, single: bool) -> Option<()> {
        let sequences = self.count(MIN_SEQUENCE)?;
        for _ in 0..sequences {
            let sequence = self.sequence()?;
            if !single {
                schema.sequences.push(sequence);
            } else if sequence.database != DatabaseId::FIRST
                || schema.insert_sequence(sequence).is_some()
            {
                return None;
            }
        }
        Some(())
    }

    fn databases(&mut self) -> Option<DatabaseLists> {
        let count = self.count(MIN_DATABASE)?;
        if count > DATABASES_MAX {
            return None;
        }
        let mut databases = Vec::with_capacity(count);
        for _ in 0..count {
            let display_name = self.string()?;
            let files = self.count(4)?;
            let files = (0..files)
                .map(|_| self.u32().map(FileId::new))
                .collect::<Option<Vec<_>>>()?;
            databases.push(Database {
                name: Some(fold_atom(&display_name)),
                display_name,
                has_files: !files.is_empty(),
                files,
            });
        }
        let count = self.count(MIN_ALIAS)?;
        let mut aliases = Vec::with_capacity(count);
        for _ in 0..count {
            let alias = self.string()?;
            aliases.push((alias, DatabaseId::new(self.u8()?)));
        }
        Some((databases, aliases))
    }

    fn table(&mut self) -> Option<Table> {
        let display_name = self.string()?;
        let database = DatabaseId::new(self.u8()?);
        let bits = self.u16()?;
        let has = |bit: u16| bits & bit != 0;
        if bits & !T_KNOWN != 0 || (has(T_ENCRYPTION_ON) && !has(T_ENCRYPTION_SET)) {
            return None;
        }
        let area = self.opt_string(has(T_AREA))?;
        let description = self.opt_string(has(T_DESCRIPTION))?;
        let dump_name = self.opt_string(has(T_DUMP_NAME))?;
        let label = self.opt_string(has(T_LABEL))?;
        let valexp = self.opt_string(has(T_VALEXP))?;
        let valmsg = self.opt_string(has(T_VALMSG))?;
        let category = self.opt_string(has(T_CATEGORY))?;
        let buffer_pool = self.opt_string(has(T_BUFFER_POOL))?;
        let cipher_name = self.opt_string(has(T_CIPHER_NAME))?;
        let triggers = self.triggers()?;
        let source = self.span()?;
        let count = self.count(MIN_FIELD)?;
        let mut fields = Vec::with_capacity(count);
        for _ in 0..count {
            fields.push(self.field()?);
        }
        let count = self.count(MIN_INDEX)?;
        let mut indexes = Vec::with_capacity(count);
        for _ in 0..count {
            indexes.push(self.index()?);
        }
        Some(Table {
            name: fold_atom(&display_name),
            display_name,
            fields,
            indexes,
            area,
            description,
            dump_name,
            frozen: has(T_FROZEN),
            hidden: has(T_HIDDEN),
            label,
            valexp,
            valmsg,
            triggers,
            category,
            multitenant: has(T_MULTITENANT),
            keep_default_area: has(T_KEEP_DEFAULT_AREA),
            buffer_pool,
            encryption: has(T_ENCRYPTION_SET).then(|| has(T_ENCRYPTION_ON)),
            cipher_name,
            database,
            source,
        })
    }

    fn triggers(&mut self) -> Option<Vec<Trigger>> {
        let count = self.count(MIN_TRIGGER)?;
        let mut triggers = Vec::with_capacity(count);
        for _ in 0..count {
            let event = self.string()?;
            let bits = self.u8()?;
            if bits & !G_KNOWN != 0 {
                return None;
            }
            let procedure = self.opt_string(bits & G_PROCEDURE != 0)?;
            let crc = self.opt_string(bits & G_CRC != 0)?;
            triggers.push(Trigger {
                event,
                procedure,
                overridable: bits & G_OVERRIDABLE != 0,
                crc,
            });
        }
        Some(triggers)
    }

    fn details(&mut self) -> Option<FieldDetails> {
        let triggers = self.triggers()?;
        let bits = self.u16()?;
        let has = |bit: u16| bits & bit != 0;
        if bits & !D_KNOWN != 0 {
            return None;
        }
        let lob_area = self.opt_string(has(D_LOB_AREA))?;
        let lob_bytes = if has(D_LOB_BYTES) {
            Some(self.u64()?)
        } else {
            None
        };
        let lob_size = self.opt_string(has(D_LOB_SIZE))?;
        let clob_codepage = self.opt_string(has(D_CLOB_CODEPAGE))?;
        let clob_collation = self.opt_string(has(D_CLOB_COLLATION))?;
        let clob_type = self.opt_u32(has(D_CLOB_TYPE))?;
        let label_sa = self.opt_string(has(D_LABEL_SA))?;
        let column_label_sa = self.opt_string(has(D_COLUMN_LABEL_SA))?;
        let format_sa = self.opt_string(has(D_FORMAT_SA))?;
        let initial_sa = self.opt_string(has(D_INITIAL_SA))?;
        let help_sa = self.opt_string(has(D_HELP_SA))?;
        let valmsg_sa = self.opt_string(has(D_VALMSG_SA))?;
        Some(FieldDetails {
            triggers,
            lob_area,
            lob_bytes,
            lob_size,
            clob_codepage,
            clob_collation,
            clob_type,
            label_sa,
            column_label_sa,
            format_sa,
            initial_sa,
            help_sa,
            valmsg_sa,
        })
    }

    fn field(&mut self) -> Option<Field> {
        let display_name = self.string()?;
        let data_type = match self.u8()? {
            TYPE_UNKNOWN => SchemaType::Unknown(OxablAtom::from(self.str()?)),
            TYPE_ERROR => SchemaType::Error,
            known => TYPES.get(known as usize)?.clone(),
        };
        let bits = self.u32()?;
        let has = |bit: u32| bits & bit != 0;
        if bits & !F_KNOWN != 0 {
            return None;
        }
        let extent = self.opt_u32(has(F_EXTENT))?;
        let format = self.opt_string(has(F_FORMAT))?;
        let label = self.opt_string(has(F_LABEL))?;
        let initial = self.opt_string(has(F_INITIAL))?;
        let description = self.opt_string(has(F_DESCRIPTION))?;
        let decimals = self.opt_u32(has(F_DECIMALS))?;
        let position = self.opt_u32(has(F_POSITION))?;
        let order = self.opt_u32(has(F_ORDER))?;
        let max_width = self.opt_u32(has(F_MAX_WIDTH))?;
        let help = self.opt_string(has(F_HELP))?;
        let valexp = self.opt_string(has(F_VALEXP))?;
        let valmsg = self.opt_string(has(F_VALMSG))?;
        let column_label = self.opt_string(has(F_COLUMN_LABEL))?;
        let details = if has(F_DETAILS) {
            Some(Box::new(self.details()?))
        } else {
            None
        };
        let count = self.count(8)?;
        let mut extras = Vec::with_capacity(count);
        for _ in 0..count {
            extras.push((OxablAtom::from(self.str()?), self.string()?));
        }
        let source = self.span()?;
        Some(Field {
            name: fold_atom(&display_name),
            display_name,
            data_type,
            extent,
            mandatory: has(F_MANDATORY),
            case_sensitive: has(F_CASE_SENSITIVE),
            format,
            label,
            initial,
            description,
            decimals,
            position,
            order,
            max_width,
            help,
            valexp,
            valmsg,
            column_label,
            details,
            extras,
            source,
        })
    }

    fn index(&mut self) -> Option<Index> {
        let display_name = self.string()?;
        let bits = self.u8()?;
        let has = |bit: u8| bits & bit != 0;
        if bits & !I_KNOWN != 0 {
            return None;
        }
        let area = self.opt_string(has(I_AREA))?;
        let description = self.opt_string(has(I_DESCRIPTION))?;
        let count = self.count(5)?;
        let mut fields = Vec::with_capacity(count);
        for _ in 0..count {
            let display_name = self.string()?;
            let bits = self.u8()?;
            fields.push(IndexField {
                name: fold_atom(&display_name),
                display_name,
                ascending: bits & X_ASCENDING != 0,
                abbreviated: bits & X_ABBREVIATED != 0,
                unsorted: bits & X_UNSORTED != 0,
            });
        }
        let source = self.span()?;
        Some(Index {
            name: fold_atom(&display_name),
            display_name,
            unique: has(I_UNIQUE),
            primary: has(I_PRIMARY),
            word: has(I_WORD),
            inactive: has(I_INACTIVE),
            is_local: has(I_IS_LOCAL),
            area,
            description,
            fields,
            source,
        })
    }

    fn sequence(&mut self) -> Option<Sequence> {
        let display_name = self.string()?;
        let database = DatabaseId::new(self.u8()?);
        let bits = self.u8()?;
        let mut value = |bit: u8| -> Option<Option<i64>> {
            if bits & bit != 0 {
                self.i64().map(Some)
            } else {
                Some(None)
            }
        };
        let initial = value(S_INITIAL)?;
        let increment = value(S_INCREMENT)?;
        let min_val = value(S_MIN_VAL)?;
        let max_val = value(S_MAX_VAL)?;
        let source = self.span()?;
        Some(Sequence {
            name: fold_atom(&display_name),
            display_name,
            initial,
            increment,
            min_val,
            max_val,
            cycle_on_limit: bits & S_CYCLE != 0,
            database,
            source,
        })
    }

    fn diagnostic(&mut self) -> Option<Diagnostic> {
        let severity = match self.u8()? {
            0 => Severity::Error,
            1 => Severity::Warning,
            2 => Severity::Info,
            3 => Severity::Hint,
            _ => return None,
        };
        let code = self.str()?;
        let code = DiagnosticCode(CODES.iter().find(|known| **known == code)?);
        let message = self.string()?;
        let span = self.span()?;
        let count = self.count(13)?;
        let mut labels = Vec::with_capacity(count);
        for _ in 0..count {
            labels.push(Label {
                span: self.span()?,
                message: self.string()?,
            });
        }
        let help = match self.u8()? {
            0 => None,
            1 => Some(self.string()?),
            _ => return None,
        };
        Some(Diagnostic {
            severity,
            code,
            message,
            span,
            labels,
            help,
            hint: None,
            fixes: Vec::new(),
            needs_complete_class_listing: false,
            unless_skipped_text_holds: None,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn table(name: &str, display: &str) -> Table {
        let mut table = Table::new(
            display,
            FileSpan {
                file: FileId::UNKNOWN,
                span: Span { start: 0, end: 0 },
            },
        );
        table.name = fold_atom(name);
        table
    }

    fn encoded(name: &str, display: &str) -> Option<Vec<u8>> {
        let mut schema = Schema::empty();
        schema.insert_table(table(name, display));
        encode(&schema, &[])
    }

    #[test]
    fn a_name_that_is_not_the_fold_of_its_spelling_is_not_encoded() {
        assert!(encoded("customer", "Customer").is_some());
        assert!(encoded("customer", "CUSTOMER").is_some());
        assert!(encoded("customer", "Custom").is_none());
        assert!(encoded("customer", "Customes").is_none());
        // The atom must be the folded spelling, not just equal to it ignoring case.
        let mut schema = Schema::empty();
        let mut mixed = table("customer", "Customer");
        mixed.name = OxablAtom::from("Customer");
        schema.insert_table(mixed);
        assert!(encode(&schema, &[]).is_none());
    }

    #[test]
    fn two_tables_of_one_name_do_not_decode() {
        let mut schema = Schema::empty();
        schema.insert_table(table("a", "A"));
        schema.insert_table(table("a", "A"));
        let bytes = encode(&schema, &[]).expect("encodes");
        assert!(decode(&bytes).is_none());
    }

    fn span_at(start: u32) -> FileSpan {
        FileSpan {
            file: FileId::UNKNOWN,
            span: Span {
                start,
                end: start + 1,
            },
        }
    }

    #[test]
    fn a_diagnostic_of_each_severity_with_labels_and_help_comes_back() {
        let base = Diagnostic::error(SCHEMA0001, "m".to_string(), span_at(3))
            .with_label(span_at(9), "here".to_string())
            .with_label(span_at(11), "and here".to_string())
            .with_help("try this".to_string());
        let with = |severity| Diagnostic {
            severity,
            ..base.clone()
        };
        let diagnostics = vec![
            with(Severity::Error),
            with(Severity::Warning),
            with(Severity::Info),
            with(Severity::Hint),
            Diagnostic::error(SCHEMA0001, "plain".to_string(), span_at(0)),
        ];
        let bytes = encode(&Schema::empty(), &diagnostics).expect("encodes");
        let (_, back) = decode(&bytes).expect("decodes");
        assert_eq!(back, diagnostics);
    }

    #[test]
    fn a_schema_without_the_metaschema_comes_back_without_it() {
        let mut schema = Schema::empty();
        let bytes = encode(&schema, &[]).expect("encodes");
        assert!(!decode(&bytes).expect("decodes").0.metaschema_enabled());
        schema.enable_metaschema();
        let bytes = encode(&schema, &[]).expect("encodes");
        assert!(decode(&bytes).expect("decodes").0.metaschema_enabled());
    }

    #[test]
    fn bytes_left_over_after_the_records_or_the_pool_are_refused() {
        let mut schema = Schema::empty();
        schema.insert_table(table("a", "A"));
        let bytes = encode(&schema, &[]).expect("encodes");
        assert!(decode(&bytes).is_some());

        let mut records = bytes.clone();
        records.push(0);
        assert!(decode(&records).is_none());

        // One more byte in the pool, which no record names.
        let at = MAGIC.len() + 4;
        let pool = u32::from_le_bytes(bytes[at..at + 4].try_into().unwrap());
        let mut grown = bytes;
        grown[at..at + 4].copy_from_slice(&(pool + 1).to_le_bytes());
        grown.insert(at + 4 + pool as usize, b'x');
        assert!(decode(&grown).is_none());
    }

    #[test]
    fn a_table_flag_that_the_codec_does_not_know_is_refused() {
        let encoded_with = |hidden: bool| {
            let mut schema = Schema::empty();
            let mut one = table("a", "A");
            one.hidden = hidden;
            schema.insert_table(one);
            encode(&schema, &[]).expect("encodes")
        };
        let plain = encoded_with(false);
        let hidden = encoded_with(true);
        // The flags are a little endian u16: `hidden` is bit 1 of the first byte.
        let at = plain.iter().zip(&hidden).position(|(a, b)| a != b).unwrap();
        assert_eq!(hidden[at], plain[at] | 2);
        assert!(decode(&plain).is_some());

        let mut unknown = plain.clone();
        unknown[at + 1] |= 0x80;
        assert!(decode(&unknown).is_none(), "bit 15 is no flag");

        let mut on_without_set = plain.clone();
        on_without_set[at + 1] |= 0x20;
        assert!(
            decode(&on_without_set).is_none(),
            "on with no encryption set"
        );

        let mut on_and_set = plain;
        on_and_set[at + 1] |= 0x30;
        let (schema, _) = decode(&on_and_set).expect("encryption on and set");
        assert_eq!(schema.table("a").unwrap().encryption, Some(true));
    }

    #[test]
    fn a_diagnostic_of_a_foreign_code_is_not_encoded() {
        let span = FileSpan {
            file: FileId::UNKNOWN,
            span: Span { start: 0, end: 0 },
        };
        let known = Diagnostic::error(SCHEMA0001, "m".to_string(), span);
        let foreign = Diagnostic::error("OTHER001", "m".to_string(), span);
        assert!(encode(&Schema::empty(), &[known]).is_some());
        assert!(encode(&Schema::empty(), &[foreign]).is_none());
    }
}
