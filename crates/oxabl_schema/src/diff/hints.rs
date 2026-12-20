//! Rename hints: the one way a diff pairs two objects of different names.
//!
//! A hint file has the form that `prodict/dump_inc.p` reads as its rename
//! file, one hint a line:
//!
//! ```text
//! T,old,new
//! F,table,old,new
//! I,table,old,new
//! S,old,new
//! ```
//!
//! The table of an `F` or `I` line is the name that the table has in the first
//! schema, or, as `dump_inc.p` reads it, the new name of a table that a `T` line
//! renames (step RN01). A hint is never guessed or half applied: one that names
//! an object that is not there, or an object that another hint names too, is a
//! problem and changes nothing.

use rustc_hash::{FxHashMap, FxHashSet};

use crate::schema::{Sequence, Table};

/// At most this many lines of a hint file are read.
pub const MAX_HINT_LINES: usize = 100_000;

/// One hint line.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NameHint {
    /// The line of the hint file, from 1.
    pub line: u32,
    /// The table of a field or index hint, as the first schema names it, or
    /// by its new name when a table hint renames it.
    pub table: Option<String>,
    pub old: String,
    pub new: String,
}

/// The hints of a file, by kind of object.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RenameHints {
    pub tables: Vec<NameHint>,
    pub fields: Vec<NameHint>,
    pub indexes: Vec<NameHint>,
    pub sequences: Vec<NameHint>,
}

/// Read a hint file. A line that is not a hint is a problem with its line
/// number, and the other lines still count. Blank lines are skipped.
pub fn read_rename_hints(text: &str) -> (RenameHints, Vec<String>) {
    let mut hints = RenameHints::default();
    let mut problems = Vec::new();
    for (at, raw) in text.lines().enumerate() {
        let line = u32::try_from(at + 1).unwrap_or(u32::MAX);
        if at >= MAX_HINT_LINES {
            problems.push(format!(
                "line {line}: a hint file has at most {MAX_HINT_LINES} lines; the rest is not read"
            ));
            break;
        }
        if raw.trim().is_empty() {
            continue;
        }
        if let Err(problem) = read_line(raw, line, &mut hints) {
            problems.push(format!("line {line}: {problem}"));
        }
    }
    (hints, problems)
}

fn read_line(raw: &str, line: u32, hints: &mut RenameHints) -> Result<(), String> {
    let parts: Vec<&str> = raw.split(',').map(str::trim).collect();
    let (kind, names) = (parts[0], &parts[1..]);
    let (slot, with_table) = match kind {
        "T" => (&mut hints.tables, false),
        "F" => (&mut hints.fields, true),
        "I" => (&mut hints.indexes, true),
        "S" => (&mut hints.sequences, false),
        other => {
            return Err(format!(
                "`{other}` is not a hint kind; the kinds are T, F, I and S"
            ));
        }
    };
    let want = if with_table { 3 } else { 2 };
    if names.len() != want {
        let form = if with_table {
            format!("{kind},table,old,new")
        } else {
            format!("{kind},old,new")
        };
        return Err(format!("expected `{form}`"));
    }
    if names.iter().any(|name| name.is_empty()) {
        return Err("a name is empty".to_string());
    }
    let (table, old, new) = if with_table {
        (Some(names[0].to_string()), names[1], names[2])
    } else {
        (None, names[0], names[1])
    };
    slot.push(NameHint {
        line,
        table,
        old: old.to_string(),
        new: new.to_string(),
    });
    Ok(())
}

/// The hints that apply to a pair of schemas.
#[derive(Debug, Default)]
pub(crate) struct Resolved {
    /// Folded `(old, new)` names.
    pub tables: Vec<(String, String)>,
    /// By the folded name of the table in the first schema.
    pub fields: FxHashMap<String, Vec<(String, String)>>,
    pub indexes: FxHashMap<String, Vec<(String, String)>>,
    pub sequences: Vec<(String, String)>,
    pub problems: Vec<String>,
}

type Names<'a> = FxHashSet<&'a str>;
type Members<'a> = FxHashMap<&'a str, Names<'a>>;

/// The folded names of one schema that the hints are checked against.
pub(crate) struct Scope<'a> {
    tables: Names<'a>,
    sequences: Names<'a>,
    /// The fields and the indexes of each table, by the folded table name.
    fields: Members<'a>,
    indexes: Members<'a>,
}

/// The kind of a member of a table.
#[derive(Clone, Copy)]
enum Member {
    Field,
    Index,
}

impl Member {
    fn word(self) -> &'static str {
        match self {
            Member::Field => "field",
            Member::Index => "index",
        }
    }
}

impl<'a> Scope<'a> {
    fn members(&self, kind: Member) -> &Members<'a> {
        match kind {
            Member::Field => &self.fields,
            Member::Index => &self.indexes,
        }
    }

    pub fn new(tables: &[&'a Table], sequences: &[&'a Sequence]) -> Self {
        let key = |t: &&'a Table| -> &'a str { t.name.as_ref() };
        Scope {
            tables: tables.iter().map(key).collect(),
            sequences: sequences.iter().map(|s| s.name.as_ref()).collect(),
            fields: tables
                .iter()
                .map(|t| (key(t), t.fields.iter().map(|f| f.name.as_ref()).collect()))
                .collect(),
            indexes: tables
                .iter()
                .map(|t| (key(t), t.indexes.iter().map(|i| i.name.as_ref()).collect()))
                .collect(),
        }
    }
}

/// Problems with the line of the hint, in the order they were found.
type Found = Vec<(u32, String)>;

/// Check each hint against the two schemas and keep the good ones.
pub(crate) fn resolve(hints: &RenameHints, a: &Scope<'_>, b: &Scope<'_>) -> Resolved {
    let mut found = Found::new();
    let tables = accept("table", &hints.tables, &a.tables, &b.tables, &mut found);
    let sequences = accept(
        "sequence",
        &hints.sequences,
        &a.sequences,
        &b.sequences,
        &mut found,
    );
    let members = MemberHints {
        a,
        b,
        renamed: tables
            .iter()
            .map(|(old, new)| (old.as_str(), new.as_str()))
            .collect(),
        renamed_back: tables
            .iter()
            .map(|(old, new)| (new.as_str(), old.as_str()))
            .collect(),
        taken: tables.iter().map(|(_, new)| new.as_str()).collect(),
    };
    let fields = members.accept(&hints.fields, Member::Field, &mut found);
    let indexes = members.accept(&hints.indexes, Member::Index, &mut found);
    found.sort_by_key(|(line, _)| *line);
    Resolved {
        tables,
        fields,
        indexes,
        sequences,
        problems: found
            .into_iter()
            .map(|(line, text)| format!("line {line}: {text}"))
            .collect(),
    }
}

/// The two sides and the table renames that were accepted, which a field or
/// index hint needs to find the table that it names in the second schema.
struct MemberHints<'r, 'a> {
    a: &'r Scope<'a>,
    b: &'r Scope<'a>,
    /// The accepted table renames, by the old name, and the new names they take.
    renamed: FxHashMap<&'r str, &'r str>,
    /// The same, by the new name, and the old names they leave.
    renamed_back: FxHashMap<&'r str, &'r str>,
    taken: FxHashSet<&'r str>,
}

impl MemberHints<'_, '_> {
    /// The name that the first schema has for the table that a hint names, which
    /// is the old name of a renamed table, or its new name as `dump_inc.p` wants
    /// it. A name that is the old name of one rename and the new name of
    /// another (two tables that swap names, a chain) names no one table: `Err`.
    fn first_schema_name<'h>(&'h self, table: &'h str) -> Result<&'h str, ()> {
        let as_old = self.renamed.contains_key(table);
        match (as_old, self.renamed_back.get(table).copied()) {
            (true, Some(_)) => Err(()),
            (false, Some(old)) => Ok(old),
            _ => Ok(table),
        }
    }

    fn accept(
        &self,
        hints: &[NameHint],
        member: Member,
        found: &mut Found,
    ) -> FxHashMap<String, Vec<(String, String)>> {
        let mut out = FxHashMap::default();
        let mut named: Vec<NameHint> = Vec::with_capacity(hints.len());
        for hint in hints {
            let table = fold(hint.table.as_deref().unwrap_or_default());
            match self.first_schema_name(&table) {
                Ok(first) => named.push(NameHint {
                    table: Some(first.to_string()),
                    ..hint.clone()
                }),
                Err(()) => found.push((
                    hint.line,
                    format!(
                        "the table `{}` of the {} hint is the old name of one table rename and the new name of another; none of its hints is applied",
                        hint.table.as_deref().unwrap_or_default(),
                        member.word()
                    ),
                )),
            }
        }
        for (table, group) in group_by_table(&named) {
            let accepted = self.accept_in(member, &table, &group, found);
            if !accepted.is_empty() {
                out.insert(table, accepted);
            }
        }
        out
    }

    fn accept_in(
        &self,
        member: Member,
        table: &str,
        group: &[&NameHint],
        found: &mut Found,
    ) -> Vec<(String, String)> {
        let kind = member.word();
        let shown = group[0].table.as_deref().unwrap_or_default();
        let reject = |found: &mut Found, why: String| {
            for hint in group {
                found.push((hint.line, why.clone()));
            }
            Vec::new()
        };
        if !self.a.tables.contains(table) {
            return reject(
                found,
                format!("the table `{shown}` of the {kind} hint is not in the first schema"),
            );
        }
        let Some(counterpart) = self.counterpart(table) else {
            return reject(
                found,
                format!("the table `{shown}` of the {kind} hint has no table in the second schema"),
            );
        };
        let empty = Names::default();
        let from = self.a.members(member).get(table).unwrap_or(&empty);
        let to = self.b.members(member).get(counterpart).unwrap_or(&empty);
        accept_names(kind, group, from, to, found)
    }

    /// The table of the second schema that `table` of the first one becomes:
    /// the target of its rename, else the table of the same name when no
    /// rename takes that name.
    fn counterpart<'s>(&'s self, table: &'s str) -> Option<&'s str> {
        if let Some(new) = self.renamed.get(table) {
            return Some(new);
        }
        (self.b.tables.contains(table) && !self.taken.contains(table)).then_some(table)
    }
}

fn group_by_table(list: &[NameHint]) -> Vec<(String, Vec<&NameHint>)> {
    let mut order: Vec<(String, Vec<&NameHint>)> = Vec::new();
    let mut at: FxHashMap<String, usize> = FxHashMap::default();
    for hint in list {
        let key = fold(hint.table.as_deref().unwrap_or_default());
        let slot = *at.entry(key.clone()).or_insert_with(|| {
            order.push((key, Vec::new()));
            order.len() - 1
        });
        order[slot].1.push(hint);
    }
    order
}

fn accept(
    kind: &str,
    hints: &[NameHint],
    from: &Names<'_>,
    to: &Names<'_>,
    found: &mut Found,
) -> Vec<(String, String)> {
    let refs: Vec<&NameHint> = hints.iter().collect();
    accept_names(kind, &refs, from, to, found)
}

/// The hints of one scope that are good: both names are there, they differ in
/// more than case, and no other hint names the same old or the same new object.
fn accept_names(
    kind: &str,
    hints: &[&NameHint],
    from: &Names<'_>,
    to: &Names<'_>,
    found: &mut Found,
) -> Vec<(String, String)> {
    let mut olds: FxHashMap<String, u32> = FxHashMap::default();
    let mut news: FxHashMap<String, u32> = FxHashMap::default();
    for hint in hints {
        *olds.entry(fold(&hint.old)).or_default() += 1;
        *news.entry(fold(&hint.new)).or_default() += 1;
    }
    let mut accepted = Vec::new();
    for hint in hints {
        let (old, new) = (fold(&hint.old), fold(&hint.new));
        let problem = if old == new {
            Some(format!(
                "the {kind} `{}` and `{}` differ only in case; that is not a rename",
                hint.old, hint.new
            ))
        } else if !from.contains(old.as_str()) {
            Some(format!(
                "the {kind} `{}` is not in the first schema",
                hint.old
            ))
        } else if !to.contains(new.as_str()) {
            Some(format!(
                "the {kind} `{}` is not in the second schema",
                hint.new
            ))
        } else if olds[&old] > 1 || news[&new] > 1 {
            Some(format!(
                "the {kind} `{}` or `{}` is named by more than one hint; none of them is applied",
                hint.old, hint.new
            ))
        } else {
            None
        };
        match problem {
            Some(text) => found.push((hint.line, text)),
            None => accepted.push((old, new)),
        }
    }
    accepted
}

fn fold(name: &str) -> String {
    name.to_ascii_lowercase()
}
