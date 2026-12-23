//! The binary form of the facts of a kept pass, for the store of the workspace
//! index (`docs/design/workspace-index-store.md`).
//!
//! The store keeps this form in a file, so it is read as untrusted: every count
//! is checked against the bytes that remain, every id against the size of its
//! table, and `decode` gives `None` for anything it does not fully understand.
//! `encode` gives `None` for facts that it cannot give back exactly, so no
//! store is then written.
//!
//! The layout is a magic value, a version, the text of every string in one
//! pool, and the records, which refer to the pool by length: the table of
//! paths, the table of the subjects of the graph rows, then each file.

use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::PathBuf;
use std::sync::Arc;

use oxabl_daemon_protocol::{ByteSpan, Subject as SymbolSubject, SymbolKind, SymbolRow};
use oxabl_index::calls::DynamicCalls;
use oxabl_index::search::normalize_lexically;
use oxabl_pipeline::{
    DegradedReason, EdgeKind, FilePart, FilePartData, FilePartView, Span, Subject,
    UnresolvedReference,
};
use oxabl_semantic::builtin::Catalog;
use oxabl_semantic::{IndexName, UnresolvedReason};

use super::{BuiltinKept, KeptFile};

const MAGIC: &[u8; 8] = b"OXINDEX\0";
/// Raise it with any change of the layout.
const VERSION: u32 = 1;

/// The facts of a pass without what each process makes again: the
/// configuration, the disk stamps, the watch and the graph.
pub(crate) struct Stored {
    /// The table of paths. An input of a file is a position in it.
    pub(super) paths: Vec<PathBuf>,
    /// What the pass read at each path of `paths`.
    pub(super) records: Vec<Record>,
    /// The files, in the order of the pass.
    pub(super) files: Vec<StoredFile>,
    /// Whether each file has its `SHARED` names.
    pub(super) scanned: bool,
}

/// What the pass read at one path.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct Record {
    pub(super) read: Read,
    /// The path was looked for and was not there.
    pub(super) absent: bool,
    /// The hash of the entries of a directory that was listed.
    pub(super) listed: Option<[u8; 32]>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Read {
    No,
    /// Only the existence of the file was used.
    Exists,
    Text {
        hash: [u8; 32],
        tokens: Option<[u8; 32]>,
    },
}

/// One file of a stored pass.
pub(super) struct StoredFile {
    /// The path of the file in the table of paths.
    pub(super) id: u32,
    pub(super) file: Arc<KeptFile>,
    pub(super) inputs: Arc<[u32]>,
    pub(super) shared: Option<Arc<[IndexName]>>,
}

// The flags of a path record.
const EXISTS: u8 = 1;
const TEXT: u8 = 2;
const TOKENS: u8 = 4;
const ABSENT: u8 = 8;
const LISTED: u8 = 16;

// The flags of a symbol row.
const FILE_OWN: u8 = 1;
const FILE_OTHER: u8 = 2;
const SPAN: u8 = 4;
const SUBJECT_OWN: u8 = 8;
const SUBJECT_FILE: u8 = 16;
const SUBJECT_TABLE: u8 = 32;
const SUBJECT_SEQUENCE: u8 = 64;
const DATABASE: u8 = 128;

// The flags of an unresolved reference.
const AT: u8 = 1;
const INCLUDE_SITE: u8 = 2;

// The fewest bytes of one element of each list, so a count that the bytes
// cannot hold is refused at once. A bound that is too small only refuses later.
const MIN_PATH: usize = 5;
const MIN_SUBJECT: usize = 5;
const MIN_FILE: usize = 40;
const MIN_ROW: usize = 6;
const MIN_UNNAMEABLE: usize = 5;
const MIN_UNRESOLVED: usize = 7;
const MIN_SYMBOL: usize = 10;

/// The bytes of `stored`, or `None` when they would not give it back.
pub(super) fn encode(stored: &Stored) -> Option<Vec<u8>> {
    let mut w = Writer::default();
    w.len(stored.paths.len())?;
    for (path, record) in stored.paths.iter().zip(&stored.records) {
        w.str(path.to_str()?)?;
        w.record(record);
    }
    let subjects = w.subjects(&stored.files)?;
    w.u8(u8::from(stored.scanned));
    w.len(stored.files.len())?;
    for file in &stored.files {
        w.file(stored, file, &subjects)?;
    }
    let pool = u32::try_from(w.pool.len()).ok()?;
    let mut out = Vec::with_capacity(MAGIC.len() + 8 + w.pool.len() + w.records.len());
    out.extend_from_slice(MAGIC);
    out.extend_from_slice(&VERSION.to_le_bytes());
    out.extend_from_slice(&pool.to_le_bytes());
    out.extend_from_slice(w.pool.as_bytes());
    out.extend_from_slice(&w.records);
    Some(out)
}

/// The facts that `encode` wrote, or `None` when `bytes` are not such a form.
pub(super) fn decode(bytes: &[u8]) -> Option<Stored> {
    let mut r = Reader {
        pool: "",
        records: bytes,
    };
    if r.take(MAGIC.len())? != MAGIC || r.u32()? != VERSION {
        return None;
    }
    let pool = usize::try_from(r.u32()?).ok()?;
    r.pool = std::str::from_utf8(r.take(pool)?).ok()?;
    let (paths, records) = r.paths()?;
    let subjects = r.subjects()?;
    let scanned = r.bool()?;
    let count = r.count(MIN_FILE)?;
    let mut files = Vec::new();
    let mut seen = HashSet::new();
    for _ in 0..count {
        let file = r.file(&paths, &subjects, scanned)?;
        if !seen.insert(file.id) {
            return None;
        }
        files.push(file);
    }
    (r.records.is_empty() && r.pool.is_empty()).then_some(Stored {
        paths,
        records,
        files,
        scanned,
    })
}

/// Decode `bytes` and encode what they give. The outer `None` says that they
/// do not decode, the inner one that the facts cannot be written again.
pub(crate) fn reencode(bytes: &[u8]) -> Option<Option<Vec<u8>>> {
    decode(bytes).map(|stored| encode(&stored))
}

#[derive(Default)]
struct Writer {
    pool: String,
    records: Vec<u8>,
}

impl Writer {
    fn u8(&mut self, value: u8) {
        self.records.push(value);
    }

    fn u16(&mut self, value: u16) {
        self.records.extend_from_slice(&value.to_le_bytes());
    }

    fn u32(&mut self, value: u32) {
        self.records.extend_from_slice(&value.to_le_bytes());
    }

    fn len(&mut self, len: usize) -> Option<()> {
        self.u32(u32::try_from(len).ok()?);
        Some(())
    }

    fn str(&mut self, text: &str) -> Option<()> {
        self.len(text.len())?;
        self.pool.push_str(text);
        Some(())
    }

    fn strings<'s>(&mut self, count: usize, texts: impl Iterator<Item = &'s String>) -> Option<()> {
        self.len(count)?;
        for text in texts {
            self.str(text)?;
        }
        Some(())
    }

    fn ids(&mut self, count: usize, ids: impl Iterator<Item = u32>) -> Option<()> {
        self.len(count)?;
        for id in ids {
            self.u32(id);
        }
        Some(())
    }

    fn span(&mut self, start: u32, end: u32) -> Option<()> {
        self.u32(start);
        self.u32(end);
        (start <= end).then_some(())
    }

    fn record(&mut self, record: &Record) {
        let mut flags = match record.read {
            Read::No => 0,
            Read::Exists => EXISTS,
            Read::Text { tokens: None, .. } => TEXT,
            Read::Text {
                tokens: Some(_), ..
            } => TEXT | TOKENS,
        };
        if record.absent {
            flags |= ABSENT;
        }
        if record.listed.is_some() {
            flags |= LISTED;
        }
        self.u8(flags);
        if let Read::Text { hash, tokens } = record.read {
            self.records.extend_from_slice(&hash);
            if let Some(tokens) = tokens {
                self.records.extend_from_slice(&tokens);
            }
        }
        if let Some(listed) = record.listed {
            self.records.extend_from_slice(&listed);
        }
    }

    /// The table of the subjects of every row, and the place of each in it.
    fn subjects<'s>(&mut self, files: &'s [StoredFile]) -> Option<HashMap<&'s Subject, u32>> {
        let mut places = HashMap::new();
        let mut table: Vec<&Subject> = Vec::new();
        for file in files {
            for (subject, _, _) in file.file.part.view()?.rows {
                let next = u32::try_from(table.len()).ok()?;
                places.entry(&**subject).or_insert_with(|| {
                    table.push(subject);
                    next
                });
            }
        }
        self.len(table.len())?;
        for subject in table {
            let (kind, name) = match subject {
                Subject::File(path) => (0, path.to_str()?),
                Subject::Table(name) => (1, name.as_str()),
                Subject::Sequence(name) => (2, name.as_str()),
                Subject::Lookup(key) => (3, key.as_str()),
            };
            self.u8(kind);
            self.str(name)?;
        }
        Some(places)
    }

    fn file(
        &mut self,
        stored: &Stored,
        file: &StoredFile,
        subjects: &HashMap<&Subject, u32>,
    ) -> Option<()> {
        let path = stored.paths.get(usize::try_from(file.id).ok()?)?;
        self.u32(file.id);
        self.ids(file.inputs.len(), file.inputs.iter().copied())?;
        if stored.scanned {
            let names = file.shared.as_deref()?;
            self.len(names.len())?;
            for name in names {
                (IndexName::new(name.as_written()).as_str() == name.as_str()).then_some(())?;
                self.str(name.as_written())?;
            }
        }
        self.part(&file.file.part.view()?, subjects)?;
        let own = path.to_str()?;
        self.len(file.file.symbols.len())?;
        for row in &file.file.symbols {
            self.symbol(row, own)?;
        }
        let builtin = file.file.builtin.as_deref();
        let types = builtin.map_or(&[][..], |kept| &kept.types);
        let members = builtin.map_or(&[][..], |kept| &kept.members);
        self.ids(types.len(), types.iter().map(|id| id.index()))?;
        self.ids(members.len(), members.iter().map(|id| id.index()))
    }

    fn part(&mut self, part: &FilePartView<'_>, subjects: &HashMap<&Subject, u32>) -> Option<()> {
        self.len(part.rows.len())?;
        for (subject, kind, span) in part.rows {
            self.u32(*subjects.get(&**subject)?);
            self.u8(edge_kind_code(*kind)?);
            self.u8(u8::from(span.is_some()));
            if let Some(span) = span {
                self.span(span.start, span.end)?;
            }
        }
        self.u32(u32::try_from(part.named).ok()?);
        self.len(part.unnameable.len())?;
        for (kind, target) in part.unnameable {
            self.u8(edge_kind_code(*kind)?);
            self.str(target)?;
        }
        self.len(part.unresolved.len())?;
        for reference in part.unresolved {
            self.unresolved(reference)?;
        }
        self.u8(u8::from(part.degraded.is_some()));
        if let Some(reasons) = part.degraded {
            self.len(reasons.len())?;
            for reason in reasons {
                self.u8(degraded_code(*reason)?);
            }
        }
        self.dynamic(part.dynamic)
    }

    fn unresolved(&mut self, reference: &UnresolvedReference) -> Option<()> {
        self.u8(edge_kind_code(reference.kind)?);
        self.str(&reference.name)?;
        self.u8(reason_code(reference.reason));
        let mut flags = 0;
        if reference.span.is_some() {
            flags |= AT;
        }
        if reference.include_site.is_some() {
            flags |= INCLUDE_SITE;
        }
        self.u8(flags);
        for span in [reference.span, reference.include_site]
            .into_iter()
            .flatten()
        {
            self.span(span.start, span.end)?;
        }
        Some(())
    }

    fn dynamic(&mut self, calls: &DynamicCalls) -> Option<()> {
        // Every field is named, so a new one is a decision here.
        let DynamicCalls {
            run_value,
            dynamic_new,
            dynamic_invoke,
            dynamic_property,
            reflection,
            member_reflection,
            subscribed,
            subscribed_computed,
            dynamic_function,
            dynamic_function_computed,
            unfollowed,
            unfollowed_any,
            plain_runs,
            rcode_runs,
            adds_super_procedure,
            event_names,
            event_computed,
            name_strings,
        } = calls;
        let flags = [
            run_value,
            dynamic_new,
            dynamic_invoke,
            dynamic_property,
            reflection,
            member_reflection,
            subscribed_computed,
            dynamic_function,
            dynamic_function_computed,
            unfollowed_any,
            adds_super_procedure,
            event_computed,
        ];
        self.u16(
            flags
                .iter()
                .rev()
                .fold(0, |bits, &&set| (bits << 1) | u16::from(set)),
        );
        for set in [
            subscribed,
            unfollowed,
            rcode_runs,
            event_names,
            name_strings,
        ] {
            self.strings(set.len(), set.iter())?;
        }
        self.len(plain_runs.len())?;
        for (name, program) in plain_runs {
            self.str(name)?;
            self.str(program)?;
        }
        Some(())
    }

    fn symbol(&mut self, row: &SymbolRow, own: &str) -> Option<()> {
        self.str(&row.id)?;
        self.str(&row.name)?;
        self.u8(symbol_kind_code(row.kind));
        let file = match &row.file {
            None => 0,
            Some(file) if file == own => FILE_OWN,
            Some(_) => FILE_OTHER,
        };
        let span = if row.span.is_some() { SPAN } else { 0 };
        let (subject, name, database) = match &row.subject {
            SymbolSubject::File { path } if path == own => (SUBJECT_OWN, None, None),
            SymbolSubject::File { path } => (SUBJECT_FILE, Some(path), None),
            SymbolSubject::Table { name, database } => {
                (SUBJECT_TABLE, Some(name), database.as_ref())
            }
            SymbolSubject::Sequence { name, database } => {
                (SUBJECT_SEQUENCE, Some(name), database.as_ref())
            }
        };
        let qualified = if database.is_some() { DATABASE } else { 0 };
        self.u8(file | span | subject | qualified);
        if file == FILE_OTHER {
            self.str(row.file.as_deref()?)?;
        }
        if let Some(span) = row.span {
            self.span(span.start, span.end)?;
        }
        for text in [name, database].into_iter().flatten() {
            self.str(text)?;
        }
        Some(())
    }
}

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

    fn bool(&mut self) -> Option<bool> {
        match self.u8()? {
            0 => Some(false),
            1 => Some(true),
            _ => None,
        }
    }

    fn u16(&mut self) -> Option<u16> {
        Some(u16::from_le_bytes(self.take(2)?.try_into().ok()?))
    }

    fn u32(&mut self) -> Option<u32> {
        Some(u32::from_le_bytes(self.take(4)?.try_into().ok()?))
    }

    fn hash(&mut self) -> Option<[u8; 32]> {
        self.take(32)?.try_into().ok()
    }

    /// A list length, refused when `min` bytes for each element are not left.
    fn count(&mut self, min: usize) -> Option<usize> {
        let n = usize::try_from(self.u32()?).ok()?;
        (n.checked_mul(min)? <= self.records.len()).then_some(n)
    }

    /// The next string of the pool; `None` when it ends inside a character.
    fn str(&mut self) -> Option<&'a str> {
        let n = usize::try_from(self.u32()?).ok()?;
        let (head, rest) = (self.pool.get(..n)?, self.pool.get(n..)?);
        self.pool = rest;
        Some(head)
    }

    fn string(&mut self) -> Option<String> {
        self.str().map(str::to_owned)
    }

    fn strings(&mut self) -> Option<BTreeSet<String>> {
        let count = self.count(4)?;
        (0..count).map(|_| self.string()).collect()
    }

    fn ids(&mut self) -> Option<Vec<u32>> {
        let count = self.count(4)?;
        (0..count).map(|_| self.u32()).collect()
    }

    fn span(&mut self) -> Option<Span> {
        let (start, end) = (self.u32()?, self.u32()?);
        (start <= end).then_some(Span { start, end })
    }

    fn opt_span(&mut self, present: bool) -> Option<Option<Span>> {
        if present {
            self.span().map(Some)
        } else {
            Some(None)
        }
    }

    fn paths(&mut self) -> Option<(Vec<PathBuf>, Vec<Record>)> {
        let count = self.count(MIN_PATH)?;
        let (mut paths, mut records) = (Vec::new(), Vec::new());
        let mut seen = HashSet::new();
        for _ in 0..count {
            let path = self.str()?;
            if !seen.insert(path) {
                return None;
            }
            paths.push(PathBuf::from(path));
            records.push(self.record()?);
        }
        Some((paths, records))
    }

    fn record(&mut self) -> Option<Record> {
        let flags = self.u8()?;
        if flags & !(EXISTS | TEXT | TOKENS | ABSENT | LISTED) != 0 {
            return None;
        }
        let read = match flags & (EXISTS | TEXT | TOKENS) {
            0 => Read::No,
            EXISTS => Read::Exists,
            TEXT => Read::Text {
                hash: self.hash()?,
                tokens: None,
            },
            both if both == TEXT | TOKENS => Read::Text {
                hash: self.hash()?,
                tokens: Some(self.hash()?),
            },
            _ => return None,
        };
        let listed = if flags & LISTED != 0 {
            Some(self.hash()?)
        } else {
            None
        };
        Some(Record {
            read,
            absent: flags & ABSENT != 0,
            listed,
        })
    }

    fn subjects(&mut self) -> Option<Vec<Arc<Subject>>> {
        let count = self.count(MIN_SUBJECT)?;
        let mut subjects = Vec::new();
        for _ in 0..count {
            let kind = self.u8()?;
            let name = self.str()?;
            subjects.push(Arc::new(match kind {
                0 => Subject::file(name),
                1 => Subject::Table(name.to_owned()),
                2 => Subject::Sequence(name.to_owned()),
                3 => Subject::Lookup(name.to_owned()),
                _ => return None,
            }));
        }
        Some(subjects)
    }

    /// The inputs of the file `id`: ascending ids of `paths`, with `id` among
    /// them.
    fn inputs(&mut self, id: u32, paths: usize) -> Option<Arc<[u32]>> {
        let inputs = self.ids()?;
        let ascending = inputs.windows(2).all(|pair| pair[0] < pair[1]);
        let inside = inputs
            .last()
            .is_some_and(|&last| usize::try_from(last).is_ok_and(|last| last < paths));
        (ascending && inside && inputs.binary_search(&id).is_ok()).then(|| inputs.into())
    }

    fn file(
        &mut self,
        paths: &[PathBuf],
        subjects: &[Arc<Subject>],
        scanned: bool,
    ) -> Option<StoredFile> {
        let id = self.u32()?;
        let path = paths.get(usize::try_from(id).ok()?)?;
        let inputs = self.inputs(id, paths.len())?;
        let shared = if scanned {
            let count = self.count(4)?;
            let names: Option<Vec<IndexName>> =
                (0..count).map(|_| self.str().map(IndexName::new)).collect();
            Some(names?.into())
        } else {
            None
        };
        let part = self.part(normalize_lexically(path), subjects)?;
        let own = path.to_str()?;
        let count = self.count(MIN_SYMBOL)?;
        let mut symbols = Vec::new();
        for _ in 0..count {
            symbols.push(Arc::new(self.symbol(own)?));
        }
        let builtin = self.builtin()?;
        if let Some(kept) = &builtin {
            kept.check(path).ok()?;
        }
        let file = Arc::new(KeptFile {
            part,
            symbols: symbols.into(),
            builtin,
            usage: None,
        });
        Some(StoredFile {
            id,
            file,
            inputs,
            shared,
        })
    }

    fn builtin(&mut self) -> Option<Option<Box<BuiltinKept>>> {
        let catalog = Catalog::shipped();
        let types: Option<Box<[_]>> = self
            .ids()?
            .into_iter()
            .map(|at| catalog.type_at(at))
            .collect();
        let members: Option<Box<[_]>> = self
            .ids()?
            .into_iter()
            .map(|at| catalog.member_at(at))
            .collect();
        let (types, members) = (types?, members?);
        let used = !types.is_empty() || !members.is_empty();
        Some(used.then(|| Box::new(BuiltinKept { types, members })))
    }

    fn part(&mut self, file: PathBuf, subjects: &[Arc<Subject>]) -> Option<FilePart> {
        let count = self.count(MIN_ROW)?;
        let mut rows = Vec::new();
        for _ in 0..count {
            let subject = subjects.get(usize::try_from(self.u32()?).ok()?)?;
            let kind = edge_kind(self.u8()?)?;
            let spanned = self.bool()?;
            rows.push((Arc::clone(subject), kind, self.opt_span(spanned)?));
        }
        let named = usize::try_from(self.u32()?).ok()?;
        let count = self.count(MIN_UNNAMEABLE)?;
        let mut unnameable = Vec::new();
        for _ in 0..count {
            unnameable.push((edge_kind(self.u8()?)?, self.string()?));
        }
        let count = self.count(MIN_UNRESOLVED)?;
        let mut unresolved = Vec::new();
        for _ in 0..count {
            unresolved.push(self.unresolved()?);
        }
        let degraded = if self.bool()? {
            let count = self.count(1)?;
            let reasons: Option<Vec<DegradedReason>> =
                (0..count).map(|_| degraded_reason(self.u8()?)).collect();
            Some(reasons?)
        } else {
            None
        };
        let dynamic = self.dynamic()?;
        Some(FilePart::from_data(FilePartData {
            file,
            rows,
            named,
            unnameable,
            unresolved,
            degraded,
            dynamic,
        }))
    }

    fn unresolved(&mut self) -> Option<UnresolvedReference> {
        let kind = edge_kind(self.u8()?)?;
        let name = self.string()?;
        let reason = unresolved_reason(self.u8()?)?;
        let flags = self.u8()?;
        if flags & !(AT | INCLUDE_SITE) != 0 {
            return None;
        }
        Some(UnresolvedReference {
            kind,
            name,
            reason,
            span: self.opt_span(flags & AT != 0)?,
            include_site: self.opt_span(flags & INCLUDE_SITE != 0)?,
        })
    }

    fn dynamic(&mut self) -> Option<DynamicCalls> {
        let flags = self.u16()?;
        if flags >> 12 != 0 {
            return None;
        }
        let set = |bit: u16| flags & (1 << bit) != 0;
        let mut calls = DynamicCalls {
            run_value: set(0),
            dynamic_new: set(1),
            dynamic_invoke: set(2),
            dynamic_property: set(3),
            reflection: set(4),
            member_reflection: set(5),
            subscribed_computed: set(6),
            dynamic_function: set(7),
            dynamic_function_computed: set(8),
            unfollowed_any: set(9),
            adds_super_procedure: set(10),
            event_computed: set(11),
            subscribed: self.strings()?,
            unfollowed: self.strings()?,
            rcode_runs: self.strings()?,
            event_names: self.strings()?,
            name_strings: self.strings()?,
            plain_runs: BTreeSet::new(),
        };
        let count = self.count(8)?;
        for _ in 0..count {
            calls.plain_runs.insert((self.string()?, self.string()?));
        }
        Some(calls)
    }

    fn symbol(&mut self, own: &str) -> Option<SymbolRow> {
        let id = self.string()?;
        let name = self.string()?;
        let kind = symbol_kind(self.u8()?)?;
        let flags = self.u8()?;
        let file = match flags & (FILE_OWN | FILE_OTHER) {
            0 => None,
            FILE_OWN => Some(own.to_owned()),
            FILE_OTHER => Some(self.string()?),
            _ => return None,
        };
        let span = self.opt_span(flags & SPAN != 0)?.map(|span| ByteSpan {
            start: span.start,
            end: span.end,
        });
        let subject = self.symbol_subject(flags, own)?;
        Some(SymbolRow {
            id,
            name,
            kind,
            file,
            span,
            subject,
        })
    }

    fn symbol_subject(&mut self, flags: u8, own: &str) -> Option<SymbolSubject> {
        let kind = flags & (SUBJECT_OWN | SUBJECT_FILE | SUBJECT_TABLE | SUBJECT_SEQUENCE);
        let database = flags & DATABASE != 0;
        let file = kind == SUBJECT_OWN || kind == SUBJECT_FILE;
        if file && database {
            return None;
        }
        Some(match kind {
            SUBJECT_OWN => SymbolSubject::File {
                path: own.to_owned(),
            },
            SUBJECT_FILE => SymbolSubject::File {
                path: self.string()?,
            },
            SUBJECT_TABLE => SymbolSubject::Table {
                name: self.string()?,
                database: database
                    .then(|| self.string())
                    .map_or(Some(None), |text| text.map(Some))?,
            },
            SUBJECT_SEQUENCE => SymbolSubject::Sequence {
                name: self.string()?,
                database: database
                    .then(|| self.string())
                    .map_or(Some(None), |text| text.map(Some))?,
            },
            _ => return None,
        })
    }
}

/// `None` for a kind that this layout does not have.
fn edge_kind_code(kind: EdgeKind) -> Option<u8> {
    Some(match kind {
        EdgeKind::DirectInclude => 0,
        EdgeKind::TransitiveInclude => 1,
        EdgeKind::SchemaTable => 2,
        EdgeKind::ClassReference => 3,
        EdgeKind::ProgramReference => 4,
        EdgeKind::SharedProducer => 5,
        EdgeKind::SchemaSequence => 6,
        EdgeKind::SchemaLookup => 7,
    })
}

fn edge_kind(code: u8) -> Option<EdgeKind> {
    Some(match code {
        0 => EdgeKind::DirectInclude,
        1 => EdgeKind::TransitiveInclude,
        2 => EdgeKind::SchemaTable,
        3 => EdgeKind::ClassReference,
        4 => EdgeKind::ProgramReference,
        5 => EdgeKind::SharedProducer,
        6 => EdgeKind::SchemaSequence,
        7 => EdgeKind::SchemaLookup,
        _ => return None,
    })
}

fn degraded_code(reason: DegradedReason) -> Option<u8> {
    Some(match reason {
        DegradedReason::ParseRecovered => 0,
        DegradedReason::UnresolvedInclude => 1,
        DegradedReason::UnreadableInclude => 2,
        DegradedReason::PreprocessorLoss => 3,
        DegradedReason::UnmodelledStatement => 4,
        DegradedReason::TooManyOperands => 5,
        _ => return None,
    })
}

fn degraded_reason(code: u8) -> Option<DegradedReason> {
    Some(match code {
        0 => DegradedReason::ParseRecovered,
        1 => DegradedReason::UnresolvedInclude,
        2 => DegradedReason::UnreadableInclude,
        3 => DegradedReason::PreprocessorLoss,
        4 => DegradedReason::UnmodelledStatement,
        5 => DegradedReason::TooManyOperands,
        _ => return None,
    })
}

fn reason_code(reason: UnresolvedReason) -> u8 {
    match reason {
        UnresolvedReason::NotInScope => 0,
        UnresolvedReason::External => 1,
        UnresolvedReason::NoSchema => 2,
        UnresolvedReason::AbsentFromWorkspace => 3,
        UnresolvedReason::PresentButUnusable => 4,
        UnresolvedReason::Unknowable => 5,
    }
}

fn unresolved_reason(code: u8) -> Option<UnresolvedReason> {
    Some(match code {
        0 => UnresolvedReason::NotInScope,
        1 => UnresolvedReason::External,
        2 => UnresolvedReason::NoSchema,
        3 => UnresolvedReason::AbsentFromWorkspace,
        4 => UnresolvedReason::PresentButUnusable,
        5 => UnresolvedReason::Unknowable,
        _ => return None,
    })
}

fn symbol_kind_code(kind: SymbolKind) -> u8 {
    match kind {
        SymbolKind::File => 0,
        SymbolKind::Class => 1,
        SymbolKind::Interface => 2,
        SymbolKind::Procedure => 3,
        SymbolKind::Function => 4,
        SymbolKind::Table => 5,
        SymbolKind::SharedVariable => 6,
    }
}

fn symbol_kind(code: u8) -> Option<SymbolKind> {
    Some(match code {
        0 => SymbolKind::File,
        1 => SymbolKind::Class,
        2 => SymbolKind::Interface,
        3 => SymbolKind::Procedure,
        4 => SymbolKind::Function,
        5 => SymbolKind::Table,
        6 => SymbolKind::SharedVariable,
        _ => return None,
    })
}

#[cfg(test)]
mod tests;
