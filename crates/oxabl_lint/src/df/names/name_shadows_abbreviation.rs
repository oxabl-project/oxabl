//! `name-shadows-abbreviation` lint (DF012).
//!
//! Fires on a field name that is a proper prefix of another field name of the
//! same table, and on a table name that is a proper prefix of another table
//! name of the same database, when a directive of the file adds or renames one
//! of the two names. OpenEdge loads the file, and it keeps the name. The change
//! is in the programs: a name that a program writes as an abbreviation can now
//! mean another object, or no object. It is a design rule, not a load error, so
//! it is in the opt-in `schema` group.
//!
//! ```text
//! ADD FIELD "CustName" OF "customer" AS character
//!
//! ADD FIELD "CustNa" OF "customer" AS character
//! ```
//!
//! OpenEdge 12.8.9 loads this file. After it, a program that writes
//! `customer.CustNa` for `CustName` reads the new field (AB11a), and a program
//! that writes `customer.CustN` no longer compiles: it is a prefix of two
//! fields (AB11c, error 3509). A table `cust` beside `customer` does the same
//! to `FIND FIRST cust` (AB12a) and to `FIND FIRST cus` (AB12b, error 725).
//!
//! # What is reported
//!
//! The names are compared in one table for fields, and in one database for
//! tables. The tables of one database are the tables that an `ADD TABLE` of the
//! file declares, plus every table of the schema when the file extends or
//! changes the files before it (`reads_earlier`), as DF010 reads them. The
//! comparison folds ASCII case.
//!
//! A pair is reported when a directive of this file adds or renames one of its
//! two names. The finding sits on that name: on the shorter one when the file
//! adds both. The message names both. The names are found with one sort and a
//! scan of the names that follow while they start with the current one, so the
//! work is O(n log n) in the names of a table or a database plus the pairs, and
//! at most 100 pairs are reported for each table and for the database.
//!
//! With two or more databases, a table name is also compared with the table
//! names of the other databases, because a program reaches them all with an
//! unqualified name. The other name is then written `db.table`.
//!
//! With the uses of the workspace (the editor gives them when a workspace pass
//! has them), the message adds how many uses would break and where the first
//! are. `oxabl check` has no workspace pass and gives the plain message.
//!
//! # What is not reported, and why
//!
//! A name that a later directive of the file renames or drops is not in the
//! schema under the old name, and gives no finding. A pair of names that only
//! earlier files add or rename is not judged by this file. A field of a table
//! that a later directive renames is not found under the name of its `ADD`: it
//! gives no finding. A name in a table that the schema does not have gives none.
//!
//! # OpenEdge results (12.8.9)
//!
//! | Id | Program | Result | Rule |
//! |---|---|---|---|
//! | NS01 | one table with fields `CustName` and `CustNa` | loads | reports |
//! | NS02 | tables `cust` and `customer` | loads | reports |
//! | NS03 | a base with `CustName` and a delta that adds `CustNa` | loads | reports the delta |
//! | AB11 | after that delta: `customer.CustNa` and `customer.CustNam` | compile (the first now means the new field) | named in the message |
//! | AB11 | after that delta: `customer.CustN` | refused, 3509 | named in the message |
//! | AB12 | after a delta that adds a table `cust`: `FIND FIRST cust`; `FIND FIRST cus` | the first compiles (the exact table wins); the second is refused, 725 | named in the message |

use std::collections::{HashMap, HashSet};

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{ObjectKind, Table, Verb, fold_atom};

use crate::df::{DfInput, SchemaObject, SchemaUses, directive_name};
use crate::registry::{FnRule, RuleMeta, Stability, groups};

/// The test-tally event of one comparison of a name with the name that follows
/// it in the sorted list.
const PREFIX_WORK: &str = "df012.prefix_steps";

/// Most pairs reported for one table, and for the tables of the database.
const PAIRS_MAX: usize = 100;

/// Most places of uses that a message gives.
const USES_SHOWN: usize = 3;

/// Diagnostic code for `name-shadows-abbreviation` (DF012).
pub const DF012: &str = "DF012";
pub const NAME: &str = "name-shadows-abbreviation";
pub const GROUP: &str = groups::SCHEMA;
pub const DEFAULT_SEVERITY: Severity = Severity::Warning;
pub const DESCRIPTION: &str = "A field or table name that is a prefix of another name of its table or database: a name that a \
     program writes as an abbreviation can then mean another object, or none.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF012, NAME, GROUP, DESCRIPTION)
        .with_default_severity(DEFAULT_SEVERITY)
        .with_stability(Stability::Preview),
    check,
);

/// A name of a scope, in ASCII lower case, with its schema spelling and the
/// place of the directive of the file that adds or renames it.
struct Item<'a> {
    folded: String,
    display: &'a str,
    touched: Option<Span>,
}

/// What a pair of names is a pair of.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind<'a> {
    /// Fields of the table with this display name.
    Field(&'a str),
    Table,
}

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let (fields, tables) = touched_names(input);
    let mut pairs = Vec::new();
    for (table, touched) in &fields {
        let items: Vec<Item<'_>> = table
            .fields
            .iter()
            .map(|f| Item {
                folded: f.display_name.to_ascii_lowercase(),
                display: &f.display_name,
                touched: touched.get(&f.display_name.to_ascii_lowercase()).copied(),
            })
            .collect();
        pairs_of(items, Kind::Field(&table.display_name), &mut pairs);
    }
    if !tables.is_empty() {
        let mut items: Vec<Item<'_>> = considered_tables(input)
            .into_iter()
            .map(|t| Item {
                folded: t.display_name.to_ascii_lowercase(),
                display: &t.display_name,
                touched: tables.get(&t.display_name.to_ascii_lowercase()).copied(),
            })
            .collect();
        items.extend(other_database_tables(input, &items));
        pairs_of(items, Kind::Table, &mut pairs);
    }
    let mut out = report(input, &pairs);
    out.sort_by_key(|d| (d.span.span.start, d.span.span.end));
    out
}

/// The fields and the tables that a directive of the file adds or renames, by
/// their folded names. The place is the last such directive. A name that a
/// later directive renames or drops is not among the names of the schema, so no
/// pair finds it: the judged state decides, and this list does not.
#[allow(clippy::type_complexity)]
fn touched_names<'a>(
    input: &DfInput<'a>,
) -> (
    Vec<(&'a Table, HashMap<String, Span>)>,
    HashMap<String, Span>,
) {
    let tree = input.tree;
    let mut tables: HashMap<String, Span> = HashMap::new();
    let mut fields: Vec<(&Table, HashMap<String, Span>)> = Vec::new();
    let mut by_table: HashMap<*const Table, usize> = HashMap::new();
    for directive in tree.directives() {
        // `ADD FIELD "f" OF "t"`, `RENAME FIELD "a" OF "t" TO "f"`,
        // `ADD TABLE "t"` and `RENAME TABLE "a" TO "t"`: the position of the
        // new name, as DF001 reads them.
        let name_at = match (directive.verb, directive.object) {
            (Verb::Add, ObjectKind::Field | ObjectKind::Table) => 0,
            (Verb::Rename, ObjectKind::Field) => 2,
            (Verb::Rename, ObjectKind::Table) => 1,
            _ => continue,
        };
        let Some(name) = directive_name(tree, directive, name_at) else {
            continue;
        };
        let place = input.name_span(directive, name_at);
        let folded = name.to_ascii_lowercase();
        if directive.object == ObjectKind::Table {
            tables.insert(folded, place);
            continue;
        }
        let Some(table) = directive_name(tree, directive, 1).and_then(|t| input.schema.table(&t))
        else {
            continue;
        };
        let key = std::ptr::from_ref(table);
        let at = *by_table.entry(key).or_insert_with(|| {
            fields.push((table, HashMap::new()));
            fields.len() - 1
        });
        fields[at].1.insert(folded, place);
    }
    (fields, tables)
}

/// The tables that are compared, as DF010 reads them. A file that reads no
/// earlier file has only the tables that its own `ADD TABLE` directives
/// declare, so two independent configured files never collide.
fn considered_tables<'a>(input: &DfInput<'a>) -> Vec<&'a Table> {
    if input.reads_earlier {
        return input.schema.tables().map(|(_, table)| table).collect();
    }
    let tree = input.tree;
    let mut seen: HashSet<*const Table> = HashSet::new();
    let mut tables = Vec::new();
    for directive in tree.directives() {
        if directive.verb != Verb::Add || directive.object != ObjectKind::Table {
            continue;
        }
        let Some(table) =
            directive_name(tree, directive, 0).and_then(|name| input.schema.table(&name))
        else {
            continue;
        };
        if seen.insert(std::ptr::from_ref(table)) {
            tables.push(table);
        }
    }
    tables
}

/// The tables of the other databases. A name that `own` has is not added: two
/// equal names would end the scan of the names that start with them.
fn other_database_tables<'a>(input: &DfInput<'a>, own: &[Item<'a>]) -> Vec<Item<'a>> {
    let all = input.all_databases;
    let database = input.database.map(fold_atom);
    let Some(database) = database.and_then(|name| all.database_named(&name)) else {
        return Vec::new();
    };
    let mut seen: HashSet<String> = own.iter().map(|item| item.folded.clone()).collect();
    all.tables()
        .filter(|(id, _)| all.database_of(*id) != database)
        .filter_map(|(id, table)| {
            let folded = table.display_name.to_ascii_lowercase();
            seen.insert(folded.clone()).then(|| Item {
                folded,
                display: all.qualified_name(id),
                touched: None,
            })
        })
        .collect()
}

/// A pair of names to report, on the name that the file touched.
struct Pair<'a> {
    kind: Kind<'a>,
    place: Span,
    new: &'a str,
    other: &'a str,
    new_is_short: bool,
}

impl<'a> Pair<'a> {
    /// The new name, as the workspace is asked for the uses that it breaks.
    fn object(&self) -> SchemaObject<'a> {
        match self.kind {
            Kind::Field(table) => SchemaObject::Field {
                table,
                name: self.new,
            },
            Kind::Table => SchemaObject::Table(self.new),
        }
    }
}

/// The pairs of one scope in which one name is a proper prefix of the other and
/// the file touched one of them.
///
/// The names are sorted, so the names that start with a name follow it: each
/// name scans the names after it while they start with it. A name has at most
/// 32 characters, so a name has at most 31 shorter prefixes among the others,
/// and the scan costs the names plus the pairs.
fn pairs_of<'a>(mut items: Vec<Item<'a>>, kind: Kind<'a>, out: &mut Vec<Pair<'a>>) {
    items.sort_by(|a, b| a.folded.cmp(&b.folded));
    let before = out.len();
    for (i, short) in items.iter().enumerate() {
        for long in &items[i + 1..] {
            if !follows(&short.folded, &long.folded) {
                break;
            }
            // The file touched the shorter name, or only the longer one.
            let Some((place, new, other, new_is_short)) = (match (short.touched, long.touched) {
                (Some(at), _) => Some((at, short.display, long.display, true)),
                (None, Some(at)) => Some((at, long.display, short.display, false)),
                (None, None) => None,
            }) else {
                continue;
            };
            if out.len() - before >= PAIRS_MAX {
                return;
            }
            out.push(Pair {
                kind,
                place,
                new,
                other,
                new_is_short,
            });
        }
    }
}

/// The findings of `pairs`. The workspace is asked once, for all the new names
/// of the file together.
fn report(input: &DfInput<'_>, pairs: &[Pair<'_>]) -> Vec<Diagnostic> {
    let places = match input.uses {
        Some(uses) => breaking(uses, input.database, pairs),
        None => Vec::new(),
    };
    let none = (Vec::new(), 0);
    pairs
        .iter()
        .enumerate()
        .map(|(at, pair)| {
            let message = message(
                pair.kind,
                pair.new,
                pair.other,
                pair.new_is_short,
                places.get(at).unwrap_or(&none),
            );
            input
                .finding(DF012, message, pair.place)
                .with_help(help(pair.kind))
        })
        .collect()
}

/// The uses that the new name of each pair would break, one answer a pair.
fn breaking(
    uses: &dyn SchemaUses,
    database: Option<&str>,
    pairs: &[Pair<'_>],
) -> Vec<(Vec<String>, usize)> {
    // A name of several pairs is asked once.
    let mut asked: HashMap<(Option<&str>, &str), usize> = HashMap::new();
    let mut objects = Vec::new();
    let at: Vec<usize> = pairs
        .iter()
        .map(|pair| {
            let table = match pair.kind {
                Kind::Field(table) => Some(table),
                Kind::Table => None,
            };
            *asked.entry((table, pair.new)).or_insert_with(|| {
                objects.push(pair.object());
                objects.len() - 1
            })
        })
        .collect();
    if objects.is_empty() {
        return Vec::new();
    }
    let answers = uses.breaking_uses_of_each(database, &objects, USES_SHOWN);
    at.into_iter()
        .map(|at| answers.get(at).cloned().unwrap_or_default())
        .collect()
}

/// Whether `long` starts with `short` and is longer. Every comparison of the
/// scan goes through here, so a test can count them.
fn follows(short: &str, long: &str) -> bool {
    oxabl_common::test_tally::count(PREFIX_WORK);
    long.len() > short.len() && long.starts_with(short)
}

fn message(
    kind: Kind<'_>,
    new: &str,
    other: &str,
    new_is_short: bool,
    places: &(Vec<String>, usize),
) -> String {
    let (word, scope) = match kind {
        Kind::Field(table) => ("field", format!(" of table `{table}`")),
        Kind::Table => ("table", String::new()),
    };
    let mut text = if new_is_short {
        format!(
            "the {word} `{new}`{scope} is a prefix of the {word} `{other}`: a program that writes \
             `{new}` for `{other}` now means `{new}`, and one that writes a shorter prefix of both \
             no longer compiles"
        )
    } else {
        format!(
            "the {word} `{new}`{scope} begins with the name of the {word} `{other}`: a program \
             that writes a shorter prefix of both no longer compiles"
        )
    };
    let (shown, count) = places;
    if *count > 0 {
        text.push_str(&format!(
            "; {count} {} would break, such as {}",
            if *count == 1 { "use" } else { "uses" },
            shown.join(", ")
        ));
    }
    text
}

fn help(kind: Kind<'_>) -> String {
    let word = match kind {
        Kind::Field(_) => "field",
        Kind::Table => "table",
    };
    format!(
        "OpenEdge loads the file and keeps the name. Give the {word} a name that is not a prefix of \
         another, or check the programs that write the shorter name."
    )
}
