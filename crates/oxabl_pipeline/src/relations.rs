//! The relations between database tables, inferred from the code and the
//! schema (`docs/design/schema-usage.md`, "Relations").
//!
//! OpenEdge has no foreign keys. A relation here is a guess with its evidence:
//! a join of a program (`OF`, or an equality in a `WHERE`), and field names
//! that match a unique key. Each relation names its two tables, the pairs of
//! fields and the unique index of the table it points to (`to`), a confidence
//! in per mille and the places that gave the evidence. A file beside
//! `oxabl.toml` ([`RELATIONS_FILE`]) can confirm or reject a relation.
//!
//! A relation needs a key: the fields of `to` cover every component of an
//! active unique index that is not a word index. A join whose other side is no
//! key is the evidence of nothing.
//!
//! # Cost
//!
//! The code evidence is one pass over the join rows (a hash map of the units
//! that join two tables). The name match is one count of the field names, one
//! map from the rarest field of each key to the keys it leads, and one lookup
//! for each field of each table; a candidate key costs one step
//! ([`NAME_STEP`]). Both are bounded: [`MAX_RELATIONS`] relations and
//! [`MAX_NAME_STEPS`] candidate keys. A field name that leads more than
//! [`MAX_KEYS_PER_NAME`] keys gives no name match, so the steps never grow with
//! the tables times the keys.

use std::cmp::Reverse;
use std::path::{Path, PathBuf};

use oxabl_effects::{JoinKind, JoinOp};
use oxabl_schema::{Schema, SchemaType, Table, TableId, fold_atom};
use oxabl_workspace::{FileSystem, RELATIONS_FILE, RelationEntry, parse_relations_file};
use rustc_hash::{FxHashMap, FxHashSet};
use serde_json::{Value, json};

use crate::usage::{FileUsage, JoinRow, PlaceUsage, UsageIndex, UsagePlace, resolve_table_name};

/// The test-tally event of one candidate key of the name match.
pub const NAME_STEP: &str = "relations.name_step";

/// The weight of an `OF` join, in per mille.
pub const OF_WEIGHT: u16 = 600;
/// The weight of an equality of a `WHERE`, in per mille.
pub const JOIN_WEIGHT: u16 = 300;
/// The weight of a name match, in per mille.
pub const NAME_WEIGHT: u16 = 500;

/// Evidence a relation keeps at most; [`Relation::evidence_count`] has the rest.
pub const EVIDENCE_KEPT: usize = 20;
/// Code evidences (of distinct units) that count towards the confidence.
pub const CODE_COUNTED: usize = 5;
/// Relations a [`Relations`] keeps at most. Past it the name matches stop
/// first, and [`Relations::truncated`] says so.
pub const MAX_RELATIONS: usize = 50_000;
/// Candidate keys the name match looks at, at most.
pub const MAX_NAME_STEPS: usize = 4_000_000;
/// Unique keys that one field name may lead in the name match. A name that
/// leads more (`Id`, `Code`, `Company`) says nothing about which table a field
/// points to, and each table that has the field would pair with each of the
/// keys: the work is the keys that a name leads times the tables that have it,
/// so this bound keeps it linear in the fields. A key that few tables lead and
/// many tables use (`CustNum`) is the case that stays.
pub const MAX_KEYS_PER_NAME: usize = 8;
/// Entries each list of the overrides file keeps at most.
pub const MAX_OVERRIDES: usize = 10_000;
/// Bytes of the overrides file that are read at most.
pub const MAX_OVERRIDES_BYTES: usize = 4 * 1024 * 1024;
/// Warnings a [`Relations`] keeps at most.
pub const MAX_WARNINGS: usize = 100;
/// Pairs of fields that one search's joins of two tables keep at most.
const MAX_GROUP_PAIRS: usize = 32;

/// A place that gave code evidence, with the root file whose analysis read it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EvidencePlace {
    pub root: PathBuf,
    pub place: PlaceUsage,
}

/// What supports a relation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Evidence {
    /// An `OF` phrase of a program.
    Of { place: EvidencePlace },
    /// An equality of a `WHERE` of a program.
    Join { place: EvidencePlace },
    /// Every component of the key is a field of the other table, by name.
    NameMatch,
}

impl Evidence {
    /// The kebab-case name, as the wire and the reports write it.
    pub fn as_str(&self) -> &'static str {
        match self {
            Evidence::Of { .. } => "of",
            Evidence::Join { .. } => "join",
            Evidence::NameMatch => "name-match",
        }
    }

    /// The weight in per mille.
    pub fn weight(&self) -> u16 {
        match self {
            Evidence::Of { .. } => OF_WEIGHT,
            Evidence::Join { .. } => JOIN_WEIGHT,
            Evidence::NameMatch => NAME_WEIGHT,
        }
    }

    /// The place of a code evidence.
    pub fn place(&self) -> Option<&EvidencePlace> {
        match self {
            Evidence::Of { place } | Evidence::Join { place } => Some(place),
            Evidence::NameMatch => None,
        }
    }
}

/// Whether the file confirmed or rejected the relation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RelationState {
    Inferred,
    Confirmed,
    Rejected,
}

impl RelationState {
    pub fn as_str(self) -> &'static str {
        match self {
            RelationState::Inferred => "inferred",
            RelationState::Confirmed => "confirmed",
            RelationState::Rejected => "rejected",
        }
    }
}

/// A relation from table `from` to table `to`, which holds the key.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Relation {
    /// The schema's spelling of each table name, `db.table` with two or more
    /// databases.
    pub from: String,
    pub to: String,
    /// `(field of from, field of to)`, in the order of the key's fields.
    pub pairs: Vec<(String, String)>,
    /// The unique index of `to` that the pairs cover.
    pub key: String,
    /// In per mille: 1000 for a confirmed relation, 0 for a rejected one.
    pub confidence: u16,
    pub state: RelationState,
    /// At most [`EVIDENCE_KEPT`], the strongest first.
    pub evidence: Vec<Evidence>,
    /// All the evidence, kept or not.
    pub evidence_count: u32,
    /// Of all the evidence, the `OF` phrases, kept or not.
    pub of_count: u32,
}

/// One entry of the overrides file.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RelationKey {
    pub from: String,
    pub to: String,
    pub fields: Vec<(String, String)>,
}

/// What the overrides file says.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct RelationOverrides {
    pub confirm: Vec<RelationKey>,
    pub reject: Vec<RelationKey>,
}

impl RelationOverrides {
    /// Whether the file has no entry.
    pub fn is_empty(&self) -> bool {
        self.confirm.is_empty() && self.reject.is_empty()
    }
}

fn key_of(entry: RelationEntry) -> RelationKey {
    RelationKey {
        from: entry.from,
        to: entry.to,
        fields: entry.fields,
    }
}

/// Read `oxabl-relations.toml` in `root`, the directory of `oxabl.toml`. A file
/// that is not there gives no entry and no warning. A file that cannot be read
/// or parsed gives no entry and one warning. A list past [`MAX_OVERRIDES`]
/// entries is cut with a warning.
pub fn read_overrides(fs: &dyn FileSystem, root: &Path) -> (RelationOverrides, Vec<String>) {
    let path = root.join(RELATIONS_FILE);
    if !fs.exists(&path) {
        return (RelationOverrides::default(), Vec::new());
    }
    let text = match fs.read(&path) {
        Ok(text) => text,
        Err(error) => {
            return (
                RelationOverrides::default(),
                vec![format!("{RELATIONS_FILE}: cannot read the file: {error}")],
            );
        }
    };
    if text.len() > MAX_OVERRIDES_BYTES {
        return (
            RelationOverrides::default(),
            vec![format!(
                "{RELATIONS_FILE}: the file is larger than {MAX_OVERRIDES_BYTES} bytes and is not read"
            )],
        );
    }
    let file = match parse_relations_file(&text) {
        Ok(file) => file,
        Err(error) => {
            return (
                RelationOverrides::default(),
                vec![format!("{RELATIONS_FILE}: {error}")],
            );
        }
    };
    let mut warnings = Vec::new();
    let mut take = |list: Vec<RelationEntry>, name: &str| -> Vec<RelationKey> {
        if list.len() > MAX_OVERRIDES {
            warnings.push(format!(
                "{RELATIONS_FILE}: {} [[{name}]] entries; only the first {MAX_OVERRIDES} are used",
                list.len()
            ));
        }
        list.into_iter().take(MAX_OVERRIDES).map(key_of).collect()
    };
    let overrides = RelationOverrides {
        confirm: take(file.confirm, "confirm"),
        reject: take(file.reject, "reject"),
    };
    (overrides, warnings)
}

/// A comparison of two fields in one unit of one root file, with the places
/// that name it.
#[derive(Debug, Clone, Copy)]
pub struct JoinEvidence<'a> {
    /// The root file (an index into the files of the pass) and the unit.
    pub unit: (u32, u32),
    /// The search whose phrase holds the comparison, one number for each
    /// search of the root file. Two comparisons of one unit join two tables
    /// on a key together only when they are in the same search.
    pub search: u32,
    pub row: &'a JoinRow,
    pub root: &'a Path,
    /// The files the row's place indexes.
    pub files: &'a [PathBuf],
}

impl FileUsage {
    /// The tables that a row of this file names.
    pub fn touched_tables(&self) -> FxHashSet<TableId> {
        let mut tables = FxHashSet::default();
        tables.extend(self.effects.iter().map(|row| row.table));
        tables.extend(self.fields.iter().map(|row| row.table));
        tables.extend(self.records.iter().map(|row| row.table));
        tables.extend(self.tables.iter().map(|row| row.table));
        tables.extend(self.joins.iter().flat_map(|j| [j.table, j.other_table]));
        tables
    }

    /// The joins of this file, as evidence. `part` tells the root files of one
    /// pass apart.
    pub fn join_evidence(&self, part: u32) -> impl Iterator<Item = JoinEvidence<'_>> {
        let root = self.root().unwrap_or(Path::new(""));
        self.joins.iter().map(move |row| JoinEvidence {
            unit: (part, row.unit),
            search: row.search,
            row,
            root,
            files: &self.files,
        })
    }
}

impl UsageIndex {
    /// The joins of every file of the pass, as evidence.
    pub fn join_evidence(&self) -> impl Iterator<Item = JoinEvidence<'_>> {
        self.parts()
            .iter()
            .enumerate()
            .flat_map(|(at, part)| part.join_evidence(u32::try_from(at).unwrap_or(u32::MAX)))
    }
}

/// The relations of a schema. Built once for a pass and an overrides file.
#[derive(Debug, Default)]
pub struct Relations {
    all: Vec<Relation>,
    by_pair: FxHashMap<(TableId, TableId), Vec<u32>>,
    by_table: FxHashMap<TableId, Vec<u32>>,
    names: FxHashMap<String, TableId>,
    warnings: Vec<String>,
    truncated: bool,
}

impl Relations {
    /// The relations that `joins` and the schema show, with the overrides
    /// applied. Sorted by confidence, then by names.
    pub fn infer<'a>(
        schema: &Schema,
        joins: impl Iterator<Item = JoinEvidence<'a>>,
        overrides: &RelationOverrides,
    ) -> Relations {
        let mut builder = Builder::new(schema);
        builder.add_joins(joins);
        builder.add_name_matches();
        builder.apply(overrides);
        builder.finish()
    }

    /// [`Relations::infer`] for the relations that have one of `tables` on a
    /// side: a name match or a confirmed relation of two other tables is left
    /// out, and the name match counts no candidate for it. For the tables of
    /// one file.
    pub fn infer_touching<'a>(
        schema: &Schema,
        joins: impl Iterator<Item = JoinEvidence<'a>>,
        overrides: &RelationOverrides,
        tables: FxHashSet<TableId>,
    ) -> Relations {
        let mut builder = Builder::new(schema);
        builder.touching = Some(tables);
        builder.add_joins(joins);
        builder.add_name_matches();
        builder.apply(overrides);
        builder.finish()
    }

    /// These relations with `warnings` before their own, at most
    /// [`MAX_WARNINGS`] in all. For the warnings of reading the overrides file.
    #[must_use]
    pub fn with_warnings(mut self, warnings: Vec<String>) -> Relations {
        self.warnings.splice(0..0, warnings);
        self.warnings.truncate(MAX_WARNINGS);
        self
    }

    /// Every relation, the most confident first.
    pub fn all(&self) -> &[Relation] {
        &self.all
    }

    pub fn len(&self) -> usize {
        self.all.len()
    }

    pub fn is_empty(&self) -> bool {
        self.all.is_empty()
    }

    /// Warnings about the overrides: an entry that names no table or field, or
    /// fields that cover no key.
    pub fn warnings(&self) -> &[String] {
        &self.warnings
    }

    /// Whether the relations were cut at [`MAX_RELATIONS`] or the name match at
    /// [`MAX_NAME_STEPS`].
    pub fn truncated(&self) -> bool {
        self.truncated
    }

    /// The relations between the tables `a` and `b` in either direction, the
    /// most confident first. A name is written as [`Relation::from`] is. A name
    /// the relations do not know gives none.
    pub fn between(&self, a: &str, b: &str) -> impl Iterator<Item = &Relation> {
        let ids = (self.table_named(a), self.table_named(b));
        let mut found: Vec<u32> = Vec::new();
        if let (Some(a), Some(b)) = ids {
            for pair in [(a, b), (b, a)] {
                if let Some(list) = self.by_pair.get(&pair) {
                    found.extend(list);
                }
            }
        }
        // Each list is in the order of `all`, which is the order of confidence.
        found.sort_unstable();
        found.into_iter().filter_map(|at| self.all.get(at as usize))
    }

    /// The relations that have the table `table` on either side.
    pub fn of_table(&self, table: &str) -> impl Iterator<Item = &Relation> {
        let list: &[u32] = self
            .table_named(table)
            .and_then(|id| self.by_table.get(&id))
            .map_or(&[], Vec::as_slice);
        list.iter().filter_map(|at| self.all.get(*at as usize))
    }

    fn table_named(&self, name: &str) -> Option<TableId> {
        self.names.get(&name.to_ascii_lowercase()).copied()
    }

    /// The relations of `table` (its name as [`resolve_table_name`] reads it),
    /// or all of them, for a report. `None` when the schema has no such table.
    pub fn view<'r>(&'r self, schema: &Schema, table: Option<&str>) -> Option<RelationsView<'r>> {
        let (table, rows) = match table {
            Some(name) => {
                let found = schema.qualified_name(resolve_table_name(schema, None, name)?);
                let rows = self.of_table(found).collect();
                (Some(found.to_string()), rows)
            }
            None => (None, self.all.iter().collect()),
        };
        Some(RelationsView {
            table,
            rows,
            warnings: &self.warnings,
            truncated: self.truncated,
        })
    }
}

/// The relations a report shows.
#[derive(Debug)]
pub struct RelationsView<'r> {
    /// The schema's spelling of the table the report is about.
    pub table: Option<String>,
    pub rows: Vec<&'r Relation>,
    pub warnings: &'r [String],
    pub truncated: bool,
}

impl RelationsView<'_> {
    /// One line for each relation, with a line of its evidence at
    /// `path:line`.
    pub fn render_text(&self, lines: &crate::usage::PlaceLines<'_>) -> String {
        let mut out = String::new();
        if self.rows.is_empty() {
            out.push_str("no relations\n");
        }
        for relation in &self.rows {
            let pairs: Vec<String> = relation
                .pairs
                .iter()
                .map(|(from, to)| format!("{from} = {to}"))
                .collect();
            out.push_str(&format!(
                "{} -> {}  {}%  {}  key {}  ({})\n",
                relation.from,
                relation.to,
                relation.confidence / 10,
                relation.state.as_str(),
                relation.key,
                pairs.join(", "),
            ));
            for found in &relation.evidence {
                let at = match found.place() {
                    Some(at) => format!(
                        " {}",
                        lines.text(&at.place.path, &at.place.path, at.place.start)
                    ),
                    None => String::new(),
                };
                out.push_str(&format!("    {}{at}\n", found.as_str()));
            }
            let more = relation
                .evidence_count
                .saturating_sub(u32::try_from(relation.evidence.len()).unwrap_or(u32::MAX));
            if more > 0 {
                out.push_str(&format!("    and {more} more\n"));
            }
        }
        if self.truncated {
            out.push_str("the list is cut at a bound\n");
        }
        for warning in self.warnings {
            out.push_str(&format!("warning: {warning}\n"));
        }
        out
    }

    /// The report as JSON, version 1.
    pub fn to_json(&self) -> Value {
        json!({
            "version": 1,
            "table": self.table,
            "relations": self.rows.iter().map(|r| relation_json(r)).collect::<Vec<_>>(),
            "truncated": self.truncated,
            "warnings": self.warnings,
        })
    }
}

/// One relation as JSON: the object of `oxabl effects --relations --json` and
/// of the `relations` of `oxabl explain --json`.
pub fn relation_json(relation: &Relation) -> Value {
    json!({
        "from": relation.from,
        "to": relation.to,
        "pairs": relation.pairs.iter()
            .map(|(from, to)| json!({"from": from, "to": to}))
            .collect::<Vec<_>>(),
        "key": relation.key,
        "confidence": relation.confidence,
        "state": relation.state.as_str(),
        "evidence": relation.evidence.iter().map(|found| {
            let at = found.place();
            json!({
                "kind": found.as_str(),
                "weight": found.weight(),
                "root": at.map(|at| &at.root),
                "path": at.map(|at| &at.place.path),
                "start": at.map(|at| at.place.start),
                "end": at.map(|at| at.place.end),
                "include": at.map(|at| at.place.include),
            })
        }).collect::<Vec<_>>(),
        "evidenceCount": relation.evidence_count,
    })
}

/// One unique index of a table: its position and the positions of its fields.
struct Key {
    index: u16,
    fields: Box<[u16]>,
}

/// The active unique indexes of `table` that are not word indexes, with the
/// positions of their fields.
fn keys_of(table: &Table) -> Vec<Key> {
    let positions = field_positions(table);
    let mut keys = Vec::new();
    for (at, index) in table.indexes.iter().enumerate() {
        if !index.unique || index.inactive || index.word || index.fields.is_empty() {
            continue;
        }
        let found: Option<Vec<u16>> = index
            .fields
            .iter()
            .map(|part| positions.get::<str>(part.name.as_ref()).copied())
            .collect();
        let (Some(fields), Ok(index)) = (found, u16::try_from(at)) else {
            continue;
        };
        keys.push(Key {
            index,
            fields: fields.into_boxed_slice(),
        });
    }
    keys
}

/// The position of each field of `table` by its folded name.
fn field_positions(table: &Table) -> FxHashMap<&str, u16> {
    let mut map = FxHashMap::default();
    for (at, field) in table.fields.iter().enumerate() {
        if let Ok(at) = u16::try_from(at) {
            map.insert(field.name.as_ref(), at);
        }
    }
    map
}

/// The identity of a relation: the tables, the key and the fields of `from`
/// in the key's order.
type Identity = (TableId, TableId, u16, Box<[u16]>);

/// A code evidence that a relation keeps, with borrowed places.
struct CodeEvidence<'a> {
    of: bool,
    root: &'a Path,
    files: &'a [PathBuf],
    place: UsagePlace,
}

impl<'a> CodeEvidence<'a> {
    /// The written join this evidence is: the file and the bytes. Roots that
    /// expand one include give the same key.
    fn written(&self) -> (&'a Path, u32, u32) {
        let file = self
            .files
            .get(usize::from(self.place.file))
            .map_or(Path::new(""), PathBuf::as_path);
        (file, self.place.start, self.place.end)
    }

    fn weight(&self) -> u16 {
        if self.of { OF_WEIGHT } else { JOIN_WEIGHT }
    }

    /// The order evidence is kept in: strongest first, then by place.
    fn order(&self) -> (Reverse<u16>, &Path, &Path, u32, u32) {
        let file = self
            .files
            .get(usize::from(self.place.file))
            .map_or(Path::new(""), PathBuf::as_path);
        (
            Reverse(self.weight()),
            self.root,
            file,
            self.place.start,
            self.place.end,
        )
    }

    fn owned(&self) -> Evidence {
        let place = EvidencePlace {
            root: self.root.to_path_buf(),
            place: PlaceUsage {
                path: self
                    .files
                    .get(usize::from(self.place.file))
                    .cloned()
                    .unwrap_or_default(),
                start: self.place.start,
                end: self.place.end,
                include: self.place.file != 0,
            },
        };
        if self.of {
            Evidence::Of { place }
        } else {
            Evidence::Join { place }
        }
    }
}

/// What the builder knows of one relation.
struct Acc<'a> {
    from: TableId,
    to: TableId,
    key: u16,
    from_fields: Box<[u16]>,
    /// The first [`EVIDENCE_KEPT`] code evidences, in order.
    code: Vec<CodeEvidence<'a>>,
    /// The written joins that gave code evidence: each counts once, whatever
    /// the number of roots that expand it.
    written: FxHashSet<(&'a Path, u32, u32)>,
    code_count: u32,
    /// Of those, the `OF` phrases.
    of_count: u32,
    name_match: bool,
    state: RelationState,
}

impl<'a> Acc<'a> {
    fn push_code(&mut self, found: CodeEvidence<'a>) {
        let key = found.written();
        if self.written.insert(key) {
            self.code_count = self.code_count.saturating_add(1);
            self.of_count = self.of_count.saturating_add(u32::from(found.of));
        } else if let Some(held) = self.code.iter().position(|kept| kept.written() == key) {
            // The same join from another root: the first root by name stays.
            if found.order() >= self.code[held].order() {
                return;
            }
            self.code.remove(held);
        }
        let at = self
            .code
            .partition_point(|kept| kept.order() <= found.order());
        if at < EVIDENCE_KEPT {
            self.code.insert(at, found);
            self.code.truncate(EVIDENCE_KEPT);
        }
    }

    /// The code evidences that count, then the name match, folded as
    /// independent evidence: `1000 - 1000 * prod((1000 - w) / 1000)`.
    fn confidence(&self) -> u16 {
        match self.state {
            RelationState::Confirmed => return 1000,
            RelationState::Rejected => return 0,
            RelationState::Inferred => {}
        }
        let weights = self
            .code
            .iter()
            .take(CODE_COUNTED)
            .map(CodeEvidence::weight)
            .chain(self.name_match.then_some(NAME_WEIGHT));
        let mut miss: u32 = 1000;
        for weight in weights {
            miss = miss * u32::from(1000 - weight.min(1000)) / 1000;
        }
        u16::try_from(1000 - miss).unwrap_or(1000)
    }
}

struct Builder<'s, 'a> {
    schema: &'s Schema,
    accs: Vec<Acc<'a>>,
    by_identity: FxHashMap<Identity, usize>,
    keys: FxHashMap<TableId, Vec<Key>>,
    /// The code evidence of the joins read so far, before each unit is cut to
    /// one evidence of a relation.
    found: Vec<Found<'a>>,
    warnings: Vec<String>,
    truncated: bool,
    /// Only the relations that have one of these tables on a side: the tables
    /// of one file. `None` for every relation of the schema.
    touching: Option<FxHashSet<TableId>>,
}

/// The equalities of one search between two tables, oriented from the lower
/// table id to the higher.
struct Group<'a> {
    unit: (u32, u32),
    root: &'a Path,
    files: &'a [PathBuf],
    /// `(field of the lower table, field of the higher, of, place)`.
    pairs: Vec<(u16, u16, bool, UsagePlace)>,
}

impl<'s, 'a> Builder<'s, 'a> {
    fn new(schema: &'s Schema) -> Self {
        Builder {
            schema,
            accs: Vec::new(),
            by_identity: FxHashMap::default(),
            keys: FxHashMap::default(),
            found: Vec::new(),
            warnings: Vec::new(),
            truncated: false,
            touching: None,
        }
    }

    /// Whether a relation of `from` and `to` is wanted.
    fn wants(&self, from: TableId, to: TableId) -> bool {
        self.touching
            .as_ref()
            .is_none_or(|set| set.contains(&from) || set.contains(&to))
    }

    fn keys_of(&mut self, table: TableId) -> &[Key] {
        let schema = self.schema;
        self.keys
            .entry(table)
            .or_insert_with(|| schema.get_by_id(table).map(keys_of).unwrap_or_default())
    }

    /// The relation of `identity`, made when it is new. `None` when the list
    /// is full.
    fn acc(&mut self, identity: Identity, force: bool) -> Option<usize> {
        if let Some(at) = self.by_identity.get(&identity) {
            return Some(*at);
        }
        if self.accs.len() >= MAX_RELATIONS && !force {
            self.truncated = true;
            return None;
        }
        let at = self.accs.len();
        self.accs.push(Acc {
            from: identity.0,
            to: identity.1,
            key: identity.2,
            from_fields: identity.3.clone(),
            code: Vec::new(),
            written: FxHashSet::default(),
            code_count: 0,
            of_count: 0,
            name_match: false,
            state: RelationState::Inferred,
        });
        self.by_identity.insert(identity, at);
        Some(at)
    }

    fn add_joins(&mut self, joins: impl Iterator<Item = JoinEvidence<'a>>) {
        // The unit, the search, and the pair of tables.
        type GroupKey = (u32, u32, u32, TableId, TableId);
        let mut groups: FxHashMap<GroupKey, Group<'a>> = FxHashMap::default();
        for join in joins {
            let row = join.row;
            if row.op != JoinOp::Eq || !row.conjunct {
                continue;
            }
            // A field compared with itself in two buffers of one table says
            // nothing about a relation.
            if row.table == row.other_table && row.field == row.other_field {
                continue;
            }
            let (low, high, pair) = if row.table.raw() <= row.other_table.raw() {
                (row.table, row.other_table, (row.field, row.other_field))
            } else {
                (row.other_table, row.table, (row.other_field, row.field))
            };
            let group = groups
                .entry((join.unit.0, join.unit.1, join.search, low, high))
                .or_insert_with(|| Group {
                    unit: join.unit,
                    root: join.root,
                    files: join.files,
                    pairs: Vec::new(),
                });
            let of = row.kind == JoinKind::Of;
            if let Some(known) = group.pairs.iter_mut().find(|p| (p.0, p.1) == pair) {
                known.2 |= of;
            } else if group.pairs.len() < MAX_GROUP_PAIRS {
                group.pairs.push((pair.0, pair.1, of, row.place));
            }
        }
        for ((_, _, _, low, high), group) in &groups {
            self.add_group(*low, *high, group);
        }
        self.push_found();
    }

    /// The relations that one search's equalities of two tables show, in both
    /// directions.
    fn add_group(&mut self, low: TableId, high: TableId, group: &Group<'a>) {
        // `from` is the low table and `to` the high one, then the other way.
        let forward: Vec<(u16, u16, bool, UsagePlace)> = group.pairs.clone();
        let backward: Vec<(u16, u16, bool, UsagePlace)> = group
            .pairs
            .iter()
            .map(|&(a, b, of, place)| (b, a, of, place))
            .collect();
        self.add_direction(low, high, &forward, group);
        self.add_direction(high, low, &backward, group);
    }

    /// `pairs` are `(field of from, field of to, of, place)`.
    fn add_direction(
        &mut self,
        from: TableId,
        to: TableId,
        pairs: &[(u16, u16, bool, UsagePlace)],
        group: &Group<'a>,
    ) {
        let keys: Vec<(u16, Vec<usize>)> = self
            .keys_of(to)
            .iter()
            .filter_map(|key| {
                let used: Option<Vec<usize>> = key
                    .fields
                    .iter()
                    .map(|part| pairs.iter().position(|pair| pair.1 == *part))
                    .collect();
                used.map(|used| (key.index, used))
            })
            .collect();
        for (key, used) in keys {
            let from_fields: Box<[u16]> = used.iter().map(|at| pairs[*at].0).collect();
            let of = used.iter().any(|at| pairs[*at].2);
            let place = used
                .iter()
                .find(|at| pairs[**at].2 == of)
                .map_or(pairs[used[0]].3, |at| pairs[*at].3);
            self.found.push(Found {
                unit: group.unit,
                identity: (from, to, key, from_fields),
                evidence: CodeEvidence {
                    of,
                    root: group.root,
                    files: group.files,
                    place,
                },
            });
        }
    }

    /// Keep one evidence of each relation for each unit, the first by place,
    /// and give it to the relation. The order of the evidence read does not
    /// matter.
    fn push_found(&mut self) {
        let mut found = std::mem::take(&mut self.found);
        let key = |f: &Found<'a>| {
            let (from, to, index, fields) = &f.identity;
            (f.unit, from.raw(), to.raw(), *index, fields.clone())
        };
        found.sort_by(|a, b| {
            key(a)
                .cmp(&key(b))
                .then_with(|| a.evidence.order().cmp(&b.evidence.order()))
        });
        let mut last = None;
        for f in found {
            let held = key(&f);
            if last.as_ref() == Some(&held) {
                continue;
            }
            last = Some(held);
            let Some(acc) = self.acc(f.identity, false) else {
                continue;
            };
            self.accs[acc].push_code(f.evidence);
        }
    }
}

/// A code evidence of one unit for one relation, before the evidence of a
/// unit is cut to one.
struct Found<'a> {
    unit: (u32, u32),
    identity: Identity,
    evidence: CodeEvidence<'a>,
}

/// A unique key and the names of its fields, by the table it belongs to.
struct Lead<'s> {
    to: TableId,
    index: u16,
    /// The name and the type of each field of the key.
    fields: Vec<(&'s str, &'s SchemaType)>,
}

impl<'s> Builder<'s, '_> {
    /// Add the relation that each key shows with each table that has a field of
    /// the same name for every field of the key.
    ///
    /// Each key is filed under its rarest field. A table is then looked up once
    /// for each of its fields, and a lookup meets only the keys that the field
    /// leads, so the work is the fields plus the candidates, not the tables
    /// times the keys.
    fn add_name_matches(&mut self) {
        let schema: &'s Schema = self.schema;
        let leads = leads_of(schema);
        let mut steps = 0usize;
        for (from, table) in schema.tables() {
            let positions = field_positions(table);
            for field in &table.fields {
                let Some(candidates) = leads.get::<str>(field.name.as_ref()) else {
                    continue;
                };
                for lead in candidates {
                    if steps >= MAX_NAME_STEPS {
                        self.truncated = true;
                        return;
                    }
                    if !self.wants(from, lead.to) {
                        continue;
                    }
                    steps += 1;
                    oxabl_common::test_tally::count(NAME_STEP);
                    // The table itself, or its copy in another database.
                    if schema
                        .get_by_id(lead.to)
                        .is_some_and(|to| to.name == table.name)
                    {
                        continue;
                    }
                    let Some(from_fields) = matching_fields(table, &positions, &lead.fields) else {
                        continue;
                    };
                    let identity = (from, lead.to, lead.index, from_fields.into_boxed_slice());
                    if let Some(acc) = self.acc(identity, false) {
                        self.accs[acc].name_match = true;
                    }
                }
            }
        }
    }
}

/// The positions of the fields of `table` that match the fields of a key by
/// name and by type, in the order of the key. `None` when one has no match.
fn matching_fields(
    table: &Table,
    positions: &FxHashMap<&str, u16>,
    key: &[(&str, &SchemaType)],
) -> Option<Vec<u16>> {
    key.iter()
        .map(|(name, kind)| {
            let at = *positions.get(*name)?;
            let field = table.fields.get(usize::from(at))?;
            same_values(&field.data_type, kind).then_some(at)
        })
        .collect()
}

/// Whether two fields can hold the same values: the same type, or the two
/// integer types. A type that the schema does not know matches only itself.
fn same_values(a: &SchemaType, b: &SchemaType) -> bool {
    let integer = |kind: &SchemaType| matches!(kind, SchemaType::Integer | SchemaType::Int64);
    a == b || (integer(a) && integer(b))
}

/// The unique keys of the schema, each filed under its rarest field name. A
/// name that leads more than [`MAX_KEYS_PER_NAME`] keys is dropped.
fn leads_of(schema: &Schema) -> FxHashMap<&str, Vec<Lead<'_>>> {
    let mut frequency: FxHashMap<&str, u32> = FxHashMap::default();
    for (_, table) in schema.tables() {
        for field in &table.fields {
            *frequency.entry(field.name.as_ref()).or_default() += 1;
        }
    }
    let mut leads: FxHashMap<&str, Vec<Lead<'_>>> = FxHashMap::default();
    for (to, table) in schema.tables() {
        let positions = field_positions(table);
        for (at, index) in table.indexes.iter().enumerate() {
            if !index.unique || index.inactive || index.word {
                continue;
            }
            let named: Vec<&str> = index.fields.iter().map(|part| part.name.as_ref()).collect();
            let rarest = named
                .iter()
                .min_by_key(|name| frequency.get::<str>(name).copied().unwrap_or(0));
            let typed: Option<Vec<(&str, &SchemaType)>> = named
                .iter()
                .map(|name| {
                    let field = table.fields.get(usize::from(*positions.get(*name)?))?;
                    Some((*name, &field.data_type))
                })
                .collect();
            let (Some(rarest), Some(fields), Ok(at)) = (rarest, typed, u16::try_from(at)) else {
                continue;
            };
            leads.entry(rarest).or_default().push(Lead {
                to,
                index: at,
                fields,
            });
        }
    }
    leads.retain(|_, keys| keys.len() <= MAX_KEYS_PER_NAME);
    leads
}

impl<'s, 'a> Builder<'s, 'a> {
    /// Confirm or reject the relations that `overrides` name. A confirmed
    /// relation that the evidence did not show is added; a rejected one stays
    /// with its evidence. An entry that names no table or field, or fields that
    /// cover no key, is a warning.
    fn apply(&mut self, overrides: &RelationOverrides) {
        for (at, entry) in overrides.confirm.iter().enumerate() {
            match self.resolve(entry) {
                Ok(identity) => {
                    if self.wants(identity.0, identity.1)
                        && let Some(acc) = self.acc(identity, true)
                    {
                        self.accs[acc].state = RelationState::Confirmed;
                    }
                }
                Err(why) => self.warn("confirm", at, &why),
            }
        }
        for (at, entry) in overrides.reject.iter().enumerate() {
            match self.resolve(entry) {
                Ok(identity) => {
                    if let Some(acc) = self.by_identity.get(&identity).copied() {
                        self.accs[acc].state = RelationState::Rejected;
                    }
                }
                Err(why) => self.warn("reject", at, &why),
            }
        }
    }

    fn warn(&mut self, list: &str, at: usize, why: &str) {
        if self.warnings.len() < MAX_WARNINGS {
            self.warnings.push(format!(
                "{RELATIONS_FILE}: [[{list}]] entry {}: {why}",
                at + 1
            ));
        }
    }

    /// The table that an entry of the overrides file names, in full. With two
    /// or more databases that is `db.table`, or a name that one database holds.
    fn table_named(&self, name: &str) -> Result<(TableId, &'s Table), String> {
        let schema: &'s Schema = self.schema;
        let unknown = || format!("unknown table `{name}`");
        let id = if !schema.is_multi() {
            schema.table_id(&fold_atom(name)).ok_or_else(unknown)?
        } else if let Some((database, table)) = name.split_once('.') {
            let database = schema.database_named(&fold_atom(database));
            *schema
                .tables_named(&fold_atom(table))
                .iter()
                .find(|id| Some(schema.database_of(**id)) == database)
                .ok_or_else(unknown)?
        } else {
            match schema.tables_named(&fold_atom(name)) {
                [] => return Err(unknown()),
                [id] => *id,
                [first, ..] => {
                    return Err(format!(
                        "table `{name}` is in more than one database; write it as `{}`",
                        schema.qualified_name(*first)
                    ));
                }
            }
        };
        let table = schema
            .get_by_id(id)
            .ok_or_else(|| format!("unknown table `{name}`"))?;
        Ok((id, table))
    }

    /// The identity of the relation an entry names.
    fn resolve(&mut self, entry: &RelationKey) -> Result<Identity, String> {
        let (from, from_table) = self.table_named(&entry.from)?;
        let (to, to_table) = self.table_named(&entry.to)?;
        if entry.fields.is_empty() {
            return Err("no fields".to_string());
        }
        let schema: &'s Schema = self.schema;
        let position = |id: TableId, table: &Table, name: &str| -> Result<u16, String> {
            let folded = fold_atom(name);
            table
                .fields
                .iter()
                .position(|field| field.name == folded)
                .and_then(|at| u16::try_from(at).ok())
                .ok_or_else(|| {
                    format!(
                        "unknown field `{name}` of table `{}`",
                        schema.qualified_name(id)
                    )
                })
        };
        let mut pairs: Vec<(u16, u16)> = Vec::with_capacity(entry.fields.len());
        for (own, other) in &entry.fields {
            let own = position(from, from_table, own)?;
            pairs.push((own, position(to, to_table, other)?));
        }
        let covered = self.keys_of(to).iter().find_map(|key| {
            let used: Option<Vec<u16>> = key
                .fields
                .iter()
                .map(|part| pairs.iter().find(|pair| pair.1 == *part).map(|pair| pair.0))
                .collect();
            let exact = key.fields.len() == pairs.len();
            used.filter(|_| exact).map(|used| (key.index, used))
        });
        match covered {
            Some((key, fields)) => Ok((from, to, key, fields.into_boxed_slice())),
            None => Err(format!(
                "the fields cover no unique key of table `{}`",
                self.schema.qualified_name(to)
            )),
        }
    }

    fn finish(self) -> Relations {
        let schema = self.schema;
        let mut built: Vec<(Relation, TableId, TableId)> = self
            .accs
            .iter()
            .filter_map(|acc| {
                let relation = relation_of(schema, acc)?;
                Some((relation, acc.from, acc.to))
            })
            .collect();
        built.sort_by(|a, b| {
            let key = |r: &Relation| {
                (
                    Reverse(r.confidence),
                    r.from.clone(),
                    r.to.clone(),
                    r.key.clone(),
                )
            };
            key(&a.0).cmp(&key(&b.0))
        });
        let mut out = Relations {
            warnings: self.warnings,
            truncated: self.truncated,
            ..Relations::default()
        };
        for (at, (relation, from, to)) in built.into_iter().enumerate() {
            let at = u32::try_from(at).unwrap_or(u32::MAX);
            out.by_pair.entry((from, to)).or_default().push(at);
            out.by_table.entry(from).or_default().push(at);
            if from != to {
                out.by_table.entry(to).or_default().push(at);
            }
            out.names
                .entry(relation.from.to_ascii_lowercase())
                .or_insert(from);
            out.names
                .entry(relation.to.to_ascii_lowercase())
                .or_insert(to);
            out.all.push(relation);
        }
        out
    }
}

fn relation_of(schema: &Schema, acc: &Acc<'_>) -> Option<Relation> {
    let from = schema.get_by_id(acc.from)?;
    let to = schema.get_by_id(acc.to)?;
    let key = to.indexes.get(usize::from(acc.key))?;
    let mut pairs = Vec::with_capacity(acc.from_fields.len());
    for (own, part) in acc.from_fields.iter().zip(&key.fields) {
        let own = from.fields.get(usize::from(*own))?;
        let other = to
            .get_field(&part.name)
            .map_or_else(|| part.display_name.clone(), |f| f.display_name.clone());
        pairs.push((own.display_name.clone(), other));
    }
    let mut evidence: Vec<Evidence> = acc.code.iter().map(CodeEvidence::owned).collect();
    if acc.name_match {
        evidence.push(Evidence::NameMatch);
    }
    Some(Relation {
        from: schema.qualified_name(acc.from).to_string(),
        to: schema.qualified_name(acc.to).to_string(),
        pairs,
        key: key.display_name.clone(),
        confidence: acc.confidence(),
        state: acc.state,
        evidence,
        evidence_count: acc.code_count.saturating_add(u32::from(acc.name_match)),
        of_count: acc.of_count,
    })
}
