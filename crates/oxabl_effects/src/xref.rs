//! The compiler's `COMPILE ... XREF` output: the oracle for index selection.
//!
//! [`parse`] reads the text form (section 8.1, R rows): one reference per
//! line, `<compiled file> <source file> <line> <TYPE> <details...>`, with
//! file names in double quotes when they hold spaces. The format is
//! remembered, not read from a real file on this host, so the parser is
//! lenient: it splits on white space, keeps quoted fields whole, and skips a
//! line it cannot read. [`searches`] keeps the `SEARCH` rows, and [`compare`]
//! matches them with the model's searches by file, line and table, and
//! reports every disagreement with both sides.
//!
//! The `search.*` test files in `crates/oxabl_effects/tests/xref/` are
//! **synthetic**: written from this description, not produced by a compiler.
//! `fields.p` and `fields.xref` are a program and the compiler's own XREF of
//! it (OpenEdge 12.8.9).
//!
//! [`fields`] keeps the `ACCESS` and `UPDATE` rows, [`model_fields`] lists the
//! rows the model expects, and [`compare_fields`] matches the two by file,
//! line, table, field and update flag: the oracle for the field facts. What
//! the compiler writes, as seen:
//!
//! - A field written in full or abbreviated gives one `ACCESS` row with the
//!   full name.
//! - An assignment target gives an `ACCESS` row and an `UPDATE` row.
//! - `BUFFER-COPY a TO b` gives an `ACCESS` row for every field of a database
//!   source, and an `UPDATE` row for every field of a database target that
//!   the `EXCEPT` list does not name.
//! - An `OF` join gives an `ACCESS` row for the key field of each table.

use oxabl_ast::Span;
use oxabl_scope::Table;
use oxabl_scope::listing::same_name;

use crate::FileEffects;
use crate::model::{Access, FieldAccess, FieldList, JoinKind, RecordUseKind};

/// One XREF line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Row {
    /// The file that was compiled.
    pub compiled: String,
    /// The file the line is in (an include for a line from an include).
    pub source: String,
    pub line: u32,
    /// The reference type, upper case (`SEARCH`, `ACCESS`, `RUN`, ...).
    pub kind: String,
    /// The rest of the line, split on white space.
    pub details: Vec<String>,
}

/// Split a line into fields: white space separates, double quotes group.
fn split_fields(line: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut cur = String::new();
    let mut quoted = false;
    let mut any = false;
    for c in line.chars() {
        match c {
            '"' => {
                quoted = !quoted;
                any = true;
            }
            c if c.is_whitespace() && !quoted => {
                if any {
                    out.push(std::mem::take(&mut cur));
                    any = false;
                }
            }
            c => {
                cur.push(c);
                any = true;
            }
        }
    }
    if any {
        out.push(cur);
    }
    out
}

/// Parse XREF text. Lines that do not have the four leading fields are
/// skipped.
pub fn parse(text: &str) -> Vec<Row> {
    text.lines()
        .filter_map(|l| {
            let mut f = split_fields(l).into_iter();
            let compiled = f.next()?;
            let source = f.next()?;
            let line = f.next()?.parse().ok()?;
            let kind = f.next()?.to_ascii_uppercase();
            Some(Row {
                compiled,
                source,
                line,
                kind,
                details: f.collect(),
            })
        })
        .collect()
}

/// A `SEARCH` row.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct XrefSearch {
    pub source: String,
    pub line: u32,
    /// The table as written (`db.table`, or a temp-table name).
    pub table: String,
    /// The index; `None` for a `TABLE-SCAN` row without one.
    pub index: Option<String>,
    pub whole: bool,
    pub table_scan: bool,
}

/// The `SEARCH` rows of an XREF file.
pub fn searches(rows: &[Row]) -> Vec<XrefSearch> {
    rows.iter()
        .filter(|r| r.kind == "SEARCH" && !r.details.is_empty())
        .map(|r| {
            let flag = |w: &str| r.details.iter().skip(1).any(|d| d.eq_ignore_ascii_case(w));
            let index = r
                .details
                .get(1)
                .filter(|d| {
                    !["WHOLE-INDEX", "TABLE-SCAN", "TEMPTABLE"]
                        .iter()
                        .any(|w| d.eq_ignore_ascii_case(w))
                })
                .cloned();
            XrefSearch {
                source: r.source.clone(),
                line: r.line,
                table: r.details[0].clone(),
                index,
                whole: flag("WHOLE-INDEX"),
                table_scan: flag("TABLE-SCAN"),
            }
        })
        .collect()
}

/// One search of the model, placed in a file and line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModelSearch {
    pub file: String,
    pub line: u32,
    /// With its database in a schema of two or more (`Table::qualified_name`).
    pub table: String,
    pub access: Access,
}

/// A disagreement, with both sides.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Disagreement {
    pub file: String,
    pub line: u32,
    pub table: String,
    /// The model's searches at this place (empty: the model has none).
    pub model: Vec<String>,
    /// The XREF searches at this place (empty: XREF has none).
    pub xref: Vec<String>,
    /// Whether the two sides at least agree on `WHOLE-INDEX`.
    pub whole_agrees: bool,
}

/// The counts of a comparison.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Comparison {
    /// Places (file, line, table) with a search on either side.
    pub places: usize,
    /// Places with a search on both sides.
    pub matched: usize,
    /// Matched places where the model answers Unknown: not compared.
    pub unknown: usize,
    /// Matched places where every search agrees on the index and
    /// `WHOLE-INDEX`.
    pub agree: usize,
    /// Matched, known places where the two sides agree on `WHOLE-INDEX` for
    /// every search (the DB002 gate).
    pub whole_agree: usize,
    /// Of the matched, known places: XREF says `WHOLE-INDEX` and the model
    /// does not.
    pub whole_missed: usize,
    /// Of the matched, known places: the model says `WHOLE-INDEX` and XREF
    /// does not.
    pub whole_extra: usize,
    /// Places only the model has (a `ROWID` search counted apart).
    pub model_only: usize,
    /// `ROWID` searches of the model with no XREF row.
    pub rowid: usize,
    /// Places only XREF has.
    pub xref_only: usize,
    pub disagreements: Vec<Disagreement>,
}

impl Comparison {
    /// Add another comparison's counts and disagreements.
    pub fn add(&mut self, o: &Comparison) {
        self.places += o.places;
        self.matched += o.matched;
        self.unknown += o.unknown;
        self.agree += o.agree;
        self.whole_agree += o.whole_agree;
        self.whole_missed += o.whole_missed;
        self.whole_extra += o.whole_extra;
        self.model_only += o.model_only;
        self.rowid += o.rowid;
        self.xref_only += o.xref_only;
        self.disagreements.extend(o.disagreements.iter().cloned());
    }
}

/// The join key of a path: slashes are `/`, ASCII case is folded, and every
/// `.` segment and empty segment is dropped, so `/src/./a.p`, `/src//a.p` and
/// `./src/a.p` read as `/src/a.p` and `src/a.p`. A leading `/` stays: it tells
/// an absolute path from a relative one.
pub fn path_key(path: &str) -> String {
    let path = path.replace('\\', "/").to_ascii_lowercase();
    let mut key = String::with_capacity(path.len());
    if path.starts_with('/') {
        key.push('/');
    }
    let mut first = true;
    for segment in path.split('/').filter(|s| !s.is_empty() && *s != ".") {
        if !first {
            key.push('/');
        }
        key.push_str(segment);
        first = false;
    }
    key
}

/// Whether two paths name the same file: equal as [`path_key`]s, or one ends
/// with the other at a `/`.
pub fn same_file(a: &str, b: &str) -> bool {
    let (a, b) = (path_key(a), path_key(b));
    if a == b {
        return true;
    }
    let (long, short) = if a.len() > b.len() {
        (&a, &b)
    } else {
        (&b, &a)
    };
    long.ends_with(short.as_str()) && long.as_bytes()[long.len() - short.len() - 1] == b'/'
}

fn last(name: &str) -> &str {
    name.rsplit('.').next().unwrap_or(name)
}

/// The database that a table name names, in lower case; empty for none.
fn database(name: &str) -> String {
    name.rsplit_once('.')
        .map_or_else(String::new, |(database, _)| database.to_ascii_lowercase())
}

fn render_xref(x: &XrefSearch) -> String {
    match (&x.index, x.table_scan, x.whole) {
        (_, true, _) => "table-scan".to_string(),
        (Some(i), _, true) => format!("{i} whole-index"),
        (Some(i), _, false) => i.clone(),
        (None, _, _) => "?".to_string(),
    }
}

fn render_model(a: &Access) -> String {
    match a {
        Access::Index(c) if c.whole => format!("{} whole-index", c.name),
        Access::Index(c) => c.name.clone(),
        Access::TableScan => "table-scan".to_string(),
        Access::Rowid(_) => "rowid".to_string(),
        Access::Unknown(u) => format!("unknown({})", u.as_str()),
    }
}

fn whole_of_model(a: &Access) -> bool {
    matches!(a, Access::Index(c) if c.whole) || matches!(a, Access::TableScan)
}

fn whole_of_xref(x: &XrefSearch) -> bool {
    x.whole || x.table_scan
}

/// Compare the model's searches with the XREF `SEARCH` rows, place by place
/// (file, line, table). Tables match by [`same_name`]. `XREF` writes the
/// qualifier that the code uses, so a caller maps `DICTDB` and each alias to
/// its database first. The XREF rows of every file the model does not name are
/// ignored.
pub fn compare(model: &[ModelSearch], xref: &[XrefSearch]) -> Comparison {
    let mut c = Comparison::default();
    let mut used = vec![false; xref.len()];
    let mut done = vec![false; model.len()];
    for i in 0..model.len() {
        if done[i] {
            continue;
        }
        let m = &model[i];
        let key =
            |o: &ModelSearch| o.line == m.line && o.file == m.file && same_name(&o.table, &m.table);
        let ms: Vec<&ModelSearch> = model
            .iter()
            .enumerate()
            .filter(|(j, o)| !done[*j] && key(o))
            .map(|(_, o)| o)
            .collect();
        for (j, o) in model.iter().enumerate() {
            if !done[j] && key(o) {
                done[j] = true;
            }
        }
        let xs: Vec<usize> = xref
            .iter()
            .enumerate()
            .filter(|(j, x)| {
                !used[*j]
                    && x.line == m.line
                    && same_name(&x.table, &m.table)
                    && same_file(&x.source, &m.file)
            })
            .map(|(j, _)| j)
            .collect();
        for &j in &xs {
            used[j] = true;
        }
        c.places += 1;
        let xs: Vec<&XrefSearch> = xs.iter().map(|&j| &xref[j]).collect();
        let disagreement = |whole_agrees: bool| Disagreement {
            file: m.file.clone(),
            line: m.line,
            table: m.table.clone(),
            model: ms.iter().map(|o| render_model(&o.access)).collect(),
            xref: xs.iter().map(|x| render_xref(x)).collect(),
            whole_agrees,
        };
        if xs.is_empty() {
            if ms.iter().all(|o| matches!(o.access, Access::Rowid(_))) {
                c.rowid += 1;
            } else if ms.iter().any(|o| matches!(o.access, Access::Unknown(_))) {
                c.unknown += 1;
            } else {
                c.model_only += 1;
                c.disagreements.push(disagreement(false));
            }
            continue;
        }
        c.matched += 1;
        if ms.iter().any(|o| matches!(o.access, Access::Unknown(_))) {
            c.unknown += 1;
            continue;
        }
        let mut model_side: Vec<String> = ms.iter().map(|o| render_model(&o.access)).collect();
        let mut xref_side: Vec<String> = xs.iter().map(|x| render_xref(x)).collect();
        for s in model_side.iter_mut().chain(xref_side.iter_mut()) {
            *s = s.to_ascii_lowercase();
        }
        model_side.sort();
        xref_side.sort();
        let mut mw: Vec<bool> = ms.iter().map(|o| whole_of_model(&o.access)).collect();
        let mut xw: Vec<bool> = xs.iter().map(|x| whole_of_xref(x)).collect();
        mw.sort();
        xw.sort();
        let whole_agrees = mw == xw;
        if whole_agrees {
            c.whole_agree += 1;
        } else if xw.iter().any(|&w| w) && !mw.iter().any(|&w| w) {
            c.whole_missed += 1;
        } else {
            c.whole_extra += 1;
        }
        if model_side == xref_side {
            c.agree += 1;
        } else {
            c.disagreements.push(disagreement(whole_agrees));
        }
    }
    // XREF rows of the model's files that the model has no search for.
    let files: Vec<&str> = {
        let mut f: Vec<&str> = model.iter().map(|m| m.file.as_str()).collect();
        f.sort_unstable();
        f.dedup();
        f
    };
    let mut extra: Vec<&XrefSearch> = xref
        .iter()
        .enumerate()
        .filter(|(j, x)| !used[*j] && files.iter().any(|f| same_file(&x.source, f)))
        .map(|(_, x)| x)
        .collect();
    extra.sort_by(|a, b| (&a.source, a.line, &a.table).cmp(&(&b.source, b.line, &b.table)));
    let mut k = 0;
    while k < extra.len() {
        let x = extra[k];
        let group: Vec<&XrefSearch> = extra[k..]
            .iter()
            .take_while(|y| y.source == x.source && y.line == x.line && y.table == x.table)
            .copied()
            .collect();
        k += group.len();
        c.places += 1;
        c.xref_only += 1;
        c.disagreements.push(Disagreement {
            file: x.source.clone(),
            line: x.line,
            table: x.table.clone(),
            model: Vec::new(),
            xref: group.iter().map(|y| render_xref(y)).collect(),
            whole_agrees: false,
        });
    }
    c
}

/// An `ACCESS` or `UPDATE` row: one field of a table.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct XrefField {
    pub file: String,
    pub line: u32,
    /// The table as written (`db.table`).
    pub table: String,
    pub field: String,
    /// An `UPDATE` row; an `ACCESS` row is `false`.
    pub update: bool,
}

/// The `ACCESS` and `UPDATE` rows of an XREF file that name a table and a
/// field.
pub fn fields(rows: &[Row]) -> Vec<XrefField> {
    rows.iter()
        .filter(|r| r.kind == "ACCESS" || r.kind == "UPDATE")
        .filter(|r| r.details.len() >= 2)
        .map(|r| XrefField {
            file: r.source.clone(),
            line: r.line,
            table: r.details[0].clone(),
            field: r.details[1].clone(),
            update: r.kind == "UPDATE",
        })
        .collect()
}

/// A field row the model expects, placed in a file and line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ModelField {
    pub file: String,
    pub line: u32,
    pub table: String,
    pub field: String,
    pub update: bool,
}

/// How the model's field rows compare with the compiler's.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FieldComparison {
    /// Rows both sides have.
    pub matched: usize,
    /// Rows of the compiler that the model does not have.
    pub missed: Vec<XrefField>,
    /// Rows of the model that the compiler does not have.
    pub extra: Vec<ModelField>,
}

impl FieldComparison {
    /// The share of the compiler's rows the model has; 1 when there are none.
    pub fn recall(&self) -> f64 {
        ratio(self.matched, self.matched + self.missed.len())
    }

    /// The share of the model's rows the compiler has; 1 when there are none.
    pub fn precision(&self) -> f64 {
        ratio(self.matched, self.matched + self.extra.len())
    }

    /// Add another comparison.
    pub fn add(&mut self, o: &FieldComparison) {
        self.matched += o.matched;
        self.missed.extend(o.missed.iter().cloned());
        self.extra.extend(o.extra.iter().cloned());
    }
}

fn ratio(part: usize, whole: usize) -> f64 {
    if whole == 0 {
        1.0
    } else {
        part as f64 / whole as f64
    }
}

/// The part of a row that two rows share when they are the same fact: the
/// line, the table without its database, the field, and the update flag, in
/// ASCII lower case.
type Key = (u32, String, String, bool);

fn key(line: u32, table: &str, field: &str, update: bool) -> Key {
    (
        line,
        last(table).to_ascii_lowercase(),
        field.to_ascii_lowercase(),
        update,
    )
}

/// Compare the model's field rows with the compiler's, one fact for each
/// (file, line, table, field, update flag). Tables match as in [`compare`].
/// The compiler's rows of every file the model does not name are ignored.
pub fn compare_fields(model: &[ModelField], xref: &[XrefField]) -> FieldComparison {
    use std::collections::{HashMap, HashSet};
    let mut by_key: HashMap<Key, Vec<&ModelField>> = HashMap::new();
    for m in model {
        by_key
            .entry(key(m.line, &m.table, &m.field, m.update))
            .or_default()
            .push(m);
    }
    let files: HashSet<&str> = model.iter().map(|m| m.file.as_str()).collect();
    let mut c = FieldComparison::default();
    let mut seen: HashSet<(String, String, Key)> = HashSet::new();
    let mut hit: HashSet<(String, String, Key)> = HashSet::new();
    for x in xref {
        if !files.iter().any(|f| same_file(&x.file, f)) {
            continue;
        }
        let k = key(x.line, &x.table, &x.field, x.update);
        if !seen.insert((path_key(&x.file), database(&x.table), k.clone())) {
            continue;
        }
        let mut found = false;
        for m in by_key.get(&k).into_iter().flatten() {
            if same_file(&x.file, &m.file) && same_name(&x.table, &m.table) {
                found = true;
                hit.insert((path_key(&m.file), database(&m.table), k.clone()));
            }
        }
        match found {
            true => c.matched += 1,
            false => c.missed.push(x.clone()),
        }
    }
    let mut counted: HashSet<(String, String, Key)> = HashSet::new();
    for m in model {
        let k = key(m.line, &m.table, &m.field, m.update);
        let id = (path_key(&m.file), database(&m.table), k);
        if !hit.contains(&id) && counted.insert(id) {
            c.extra.push(m.clone());
        }
    }
    c
}

/// The field rows the model expects for a file, from its field uses, its
/// `BUFFER-COPY` statements and its `OF` joins, for the database tables only.
/// `place` gives the file and line of a span (`None` leaves the row out) and
/// `fields_of` the fields of a table, in its spelling.
pub fn model_fields(
    effects: &FileEffects,
    place: &mut dyn FnMut(Span) -> Option<(String, u32)>,
    fields_of: &dyn Fn(&Table) -> Option<Vec<String>>,
) -> Vec<ModelField> {
    let mut out = Vec::new();
    let mut add = |at: Span, table: &Table, field: &str, update: bool| {
        if !table.is_database() {
            return;
        }
        if let Some((file, line)) = place(at) {
            out.push(ModelField {
                file,
                line,
                table: table
                    .qualified_name()
                    .map_or_else(|| table.name().to_string(), |name| name.into_owned()),
                field: field.to_string(),
                update,
            });
        }
    };
    for u in effects.field_uses() {
        add(u.at, &u.table, &u.field, false);
        if let FieldAccess::Write(_) = u.access {
            add(u.at, &u.table, &u.field, true);
        }
    }
    for r in effects.record_uses() {
        let update = match r.kind {
            // The `ACCESS` rows of a source are its fields that the list
            // leaves in; the names of the list are `REFERENCE` rows (OpenEdge
            // 12.8.9, `R4-10` and `R4-11`).
            RecordUseKind::BufferCopySource => false,
            RecordUseKind::BufferCopyTarget => true,
            // The compiler's rows of a comparison are the common fields, on
            // each side (OpenEdge 12.8.9, `R4-14` to `R4-16`).
            RecordUseKind::BufferCompare => false,
            _ => continue,
        };
        let Some(all) = fields_of(&r.table) else {
            continue;
        };
        let listed = |f: &str, names: &[String]| names.iter().any(|n| n.eq_ignore_ascii_case(f));
        for f in &all {
            let kept = match &r.fields {
                FieldList::All => true,
                FieldList::Except(n) => !listed(f, n),
                FieldList::Only(n) => listed(f, n),
            };
            if kept {
                add(r.statement, &r.table, f, update);
            }
        }
    }
    for e in effects.effects() {
        for j in e.joins.iter().filter(|j| j.kind == JoinKind::Of) {
            add(j.at, &e.table, &j.field, false);
            add(j.at, &j.other_table, &j.other_field, false);
        }
    }
    out
}
