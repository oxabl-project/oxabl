//! The judge of a change of names with two or more databases
//! (`docs/design/multi-database.md`, "The judge"). Each case states what the
//! change does to its program, and is checked against its definition too: the
//! verdict of every name is the comparison of its resolution under the schema
//! before and after the change.

use std::sync::Arc;

use oxabl_lint::SchemaObject;
use oxabl_pipeline::usage::{Answered, ConflictKind, LookupRow, NewName, SchemaName, UsageIndex};
use oxabl_schema::Schema;
use oxabl_scope::Inherited;

use crate::usage_multi_database::{TableDef, df, load_aliased, usage, usage_of};

/// One database: its name, its tables and its sequences.
type Db = (
    &'static str,
    &'static [TableDef<'static>],
    &'static [&'static str],
);

/// A table or a sequence of one database.
type Name = (&'static str, &'static str);

#[derive(Default)]
struct Change {
    tables: &'static [Name],
    sequences: &'static [Name],
}

struct Case {
    base: &'static [Db],
    added: Change,
    removed: Change,
    /// The aliases of the first database.
    aliases: &'static [&'static str],
    source: &'static str,
    expected: &'static [&'static str],
}

fn schema(base: &[Db], added: &Change, removed: &Change, aliases: &[&str]) -> Schema {
    let held = |names: &[Name], database: &str, name: &str| names.contains(&(database, name));
    let texts: Vec<(&str, String)> = base
        .iter()
        .map(|&(database, tables, sequences)| {
            let mut kept: Vec<TableDef<'_>> = tables.to_vec();
            kept.retain(|(name, _)| !held(removed.tables, database, name));
            let new = added.tables.iter().filter(|(of, _)| *of == database);
            kept.extend(new.map(|&(_, name)| (name, &["k"][..])));
            let mut text = df(&kept);
            let new = added.sequences.iter().filter(|(of, _)| *of == database);
            let all = sequences.iter().copied().chain(new.map(|&(_, name)| name));
            for name in all.filter(|name| !held(removed.sequences, database, name)) {
                text.push_str(&format!("ADD SEQUENCE \"{name}\"\n\n"));
            }
            (database, text)
        })
        .collect();
    let files: Vec<(&str, &str)> = texts.iter().map(|(name, text)| (*name, &**text)).collect();
    load_aliased(&files, aliases, &[])
}

fn new_names(change: &Change) -> Vec<NewName> {
    let name = |&(database, object): &Name, sequence| NewName {
        table: format!("{database}.{object}"),
        field: None,
        sequence,
    };
    let tables = change.tables.iter().map(|object| name(object, false));
    let sequences = change.sequences.iter().map(|object| name(object, true));
    tables.chain(sequences).collect()
}

fn word(kind: ConflictKind) -> &'static str {
    match kind {
        ConflictKind::Ambiguous => "ambiguous",
        ConflictKind::Rebinds => "rebinds",
        ConflictKind::Unsure => "unsure",
        ConflictKind::Breaks => "breaks",
    }
}

/// The verdict by its definition: the answer of the name before the change
/// against its answer after it.
fn compare(before: (&Schema, &LookupRow), after: (&Schema, &LookupRow)) -> Option<ConflictKind> {
    let key = |schema: &Schema, object: SchemaName| match object {
        SchemaName::Table(id) => schema.qualified_key(id).clone(),
        SchemaName::Sequence(id) => schema.qualified_sequence_key(id).clone(),
    };
    match (&before.1.answered, &after.1.answered) {
        (Answered::Unsure(_), _) | (_, Answered::Unsure(_)) => Some(ConflictKind::Unsure),
        (Answered::One(was), Answered::One(is)) => {
            (key(before.0, *was) != key(after.0, *is)).then_some(ConflictKind::Rebinds)
        }
        (Answered::One(_) | Answered::Ambiguous(_), Answered::None) => Some(ConflictKind::Breaks),
        (Answered::Ambiguous(_), Answered::Ambiguous(_)) | (Answered::None, Answered::None) => None,
        (Answered::One(_) | Answered::None, Answered::Ambiguous(_)) => {
            Some(ConflictKind::Ambiguous)
        }
        (Answered::Ambiguous(_) | Answered::None, Answered::One(_)) => Some(ConflictKind::Rebinds),
    }
}

fn check(case: &Case) {
    let none = Change::default();
    let before = schema(case.base, &none, &none, case.aliases);
    let after = schema(case.base, &case.added, &case.removed, case.aliases);
    let old = usage(&before, case.source);
    let new = usage(&after, case.source);
    let mut defined: Vec<String> = old
        .lookups
        .iter()
        .filter_map(|was| {
            // A name can stop being one: the `x` of `x.y` when `y` becomes a
            // table of the database `x`.
            let is = new
                .lookups
                .iter()
                .find(|is| is.place == was.place && is.key.scope == was.key.scope)?;
            let kind = compare((&before, was), (&after, is))?;
            Some(format!("{} {}", was.written, word(kind)))
        })
        .collect();
    defined.sort();

    let index = UsageIndex::build(vec![Arc::new(old)], Vec::new());
    let removed = new_names(&case.removed);
    let conflicts = if removed.is_empty() {
        index.abbreviation_conflicts(&before, &new_names(&case.added))
    } else {
        index.removal_conflicts(&before, &after, &removed)
    };
    let mut judged: Vec<String> = conflicts
        .iter()
        .map(|found| format!("{} {}", found.written, word(found.kind)))
        .collect();
    judged.sort();
    assert_eq!(judged, case.expected, "{}", case.source);
    assert_eq!(judged, defined, "{}: the definition", case.source);
}

const K: &[&str] = &["k"];
/// `acct` in `dba` alone.
const ONE_ACCT: &[Db] = &[
    ("dba", &[("acct", K), ("other", K)], &["seqa"]),
    ("dbb", &[("onlyb", K)], &[]),
];
/// The same databases in the other order: `dbb` is the first.
const DBB_FIRST: &[Db] = &[
    ("dbb", &[("onlyb", K)], &[]),
    ("dba", &[("acct", K), ("other", K)], &["seqa"]),
];
/// The table `dbb` of `dba` has the name of the other database.
const NAMED_AS_A_DATABASE: &[Db] = &[
    ("dba", &[("dbb", &["fa"]), ("other", K)], &[]),
    ("dbb", &[("onlyb", K)], &[]),
];

fn adds(base: &'static [Db], tables: &'static [Name], source: &'static str) -> Case {
    Case {
        base,
        added: Change {
            tables,
            sequences: &[],
        },
        removed: Change::default(),
        aliases: &[],
        source,
        expected: &[],
    }
}

fn removes(base: &'static [Db], tables: &'static [Name], source: &'static str) -> Case {
    Case {
        base,
        added: Change::default(),
        removed: Change {
            tables,
            sequences: &[],
        },
        aliases: &[],
        source,
        expected: &[],
    }
}

fn gives(case: Case, expected: &'static [&'static str]) {
    check(&Case { expected, ..case });
}

#[test]
fn a_new_table_moves_an_abbreviation_and_keeps_a_bound_name() {
    let bound_abbreviation = "FIND FIRST dba.acct.\nFIND FIRST acc.\n";
    for added in [&[("dbb", "acc")], &[("dba", "acc")]] {
        gives(adds(ONE_ACCT, added, bound_abbreviation), &["acc rebinds"]);
    }
    let bound = "FIND FIRST dba.acct.\nFIND FIRST acct.\n";
    gives(adds(ONE_ACCT, &[("dbb", "acct")], bound), &[]);
    let free = "FIND FIRST acct.\n";
    gives(
        adds(ONE_ACCT, &[("dbb", "acct")], free),
        &["acct ambiguous"],
    );
}

#[test]
fn a_qualified_name_is_reached_by_its_own_database_only() {
    let added: &[Name] = &[("dbb", "acx")];
    gives(adds(ONE_ACCT, added, "FIND FIRST dba.ac.\n"), &[]);
    gives(adds(ONE_ACCT, added, "FIND FIRST ac.\n"), &["ac ambiguous"]);
}

#[test]
fn a_new_sequence_reaches_a_name_with_no_database() {
    let case = |source| Case {
        added: Change {
            tables: &[],
            sequences: &[("dbb", "seqa")],
        },
        ..adds(ONE_ACCT, &[], source)
    };
    let free = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = NEXT-VALUE(seqa).\n";
    gives(case(free), &["seqa ambiguous"]);
    let named = "DEFINE VARIABLE i AS INTEGER NO-UNDO.\ni = NEXT-VALUE(seqa, dba).\n";
    gives(case(named), &[]);
}

#[test]
fn a_field_position_reads_the_table_of_its_database() {
    let source = "DISPLAY dbb.fa.\n";
    gives(
        adds(NAMED_AS_A_DATABASE, &[("dbb", "fab")], source),
        &["fa rebinds"],
    );
    gives(adds(NAMED_AS_A_DATABASE, &[("dba", "fab")], source), &[]);
}

#[test]
fn a_run_time_name_is_the_table_of_the_first_database() {
    let source = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE \"onlyb\".\n";
    let added: &[Name] = &[("dba", "onlyb")];
    gives(adds(ONE_ACCT, added, source), &["onlyb rebinds"]);
    gives(adds(DBB_FIRST, added, source), &[]);
}

#[test]
fn a_removal_frees_a_name_for_another_table() {
    const ITEMS: &[Db] = &[
        ("dba", &[("item", K), ("other", K)], &[]),
        ("dbb", &[("itemx", K)], &[]),
    ];
    gives(
        removes(ITEMS, &[("dba", "item")], "FIND FIRST item.\n"),
        &["item rebinds"],
    );
    // `dba` holds two tables that `wz` abbreviates, so it gives none.
    const WZ: &[Db] = &[
        ("dba", &[("wza", K), ("wzb", K)], &[]),
        ("dbb", &[("wzc", K)], &[]),
    ];
    gives(
        removes(WZ, &[("dba", "wzb")], "FIND FIRST wz.\n"),
        &["wz ambiguous"],
    );
}

#[test]
fn a_removed_table_breaks_its_uses() {
    gives(
        removes(ONE_ACCT, &[("dba", "acct")], "FIND FIRST acct.\n"),
        &["acct breaks"],
    );
}

#[test]
fn an_exact_name_is_not_reached_by_a_longer_one() {
    const ORDERS: &[Db] = &[
        ("dba", &[("order", K), ("order-line", K)], &[]),
        ("dbb", &[("onlyb", K)], &[]),
    ];
    let source = "FIND FIRST order.\nFIND FIRST dba.order.\n";
    gives(removes(ORDERS, &[("dba", "order-line")], source), &[]);
    // The bound names of `order` are not known, so a probe that reached the
    // name would call it unsure.
    let tainted = "DEFINE NEW SHARED QUERY q FOR dba.order.\nFIND FIRST order.\n";
    gives(removes(ORDERS, &[("dba", "order-line")], tainted), &[]);
}

const WITH_INVOICE: &[Db] = &[
    ("dba", &[("acct", K), ("invoice", K)], &[]),
    ("dbb", &[("onlyb", K)], &[]),
];

/// The `acct` after the loop is open at the `FOR` of the loop, not at a block
/// that has ended.
#[test]
fn a_name_after_a_block_that_has_ended_is_reached_by_a_new_table() {
    let source = "DO FOR dba.acct: FIND FIRST dba.acct. END.\n\
                  FOR EACH dba.invoice: FIND FIRST acct. END.\n";
    gives(
        adds(WITH_INVOICE, &[("dbb", "acct")], source),
        &["acct ambiguous"],
    );
}

#[test]
fn a_reference_that_is_only_a_taint_leaves_a_later_name_unsure() {
    let aliased = "DO FOR app.acct: FIND FIRST acct EXCLUSIVE-LOCK. END.\nFIND FIRST acct.\n";
    let case = adds(ONE_ACCT, &[("dbb", "acct")], aliased);
    gives(
        Case {
            aliases: &["app"],
            ..case
        },
        &["acct unsure"],
    );
    // The taint of the first block is live at the main level.
    let repeated = "REPEAT: DEFINE NEW SHARED QUERY q FOR dba.acct. LEAVE. END.\n\
                    REPEAT: FIND FIRST dba.acct. LEAVE. END.\nFIND FIRST acct.\n";
    gives(
        adds(ONE_ACCT, &[("dbb", "acct")], repeated),
        &["acct unsure"],
    );
}

/// A statement that names a table and holds no record row is a use of it too:
/// a new table of the same name reaches it, and a removal breaks it.
#[test]
fn each_statement_that_names_a_table_is_reached_by_an_add_and_a_drop() {
    for source in [
        "IF AVAILABLE acct THEN MESSAGE 1.",
        "IF CAN-FIND(FIRST acct) THEN MESSAGE 1.",
        "DEFINE PARAMETER BUFFER b FOR acct.",
        "DEFINE DATA-SOURCE ds FOR acct.",
        "TRIGGER PROCEDURE FOR WRITE OF acct.",
        "ON WRITE OF acct DO: END.",
        "DO FOR acct: END.",
    ] {
        gives(
            adds(ONE_ACCT, &[("dbb", "acct")], source),
            &["acct ambiguous"],
        );
        gives(
            removes(ONE_ACCT, &[("dba", "acct")], source),
            &["acct breaks"],
        );
        let schema = schema(ONE_ACCT, &Change::default(), &Change::default(), &[]);
        let index = UsageIndex::build(vec![Arc::new(usage(&schema, source))], Vec::new());
        let uses = index.object_uses(&schema, &SchemaObject::Table("dba.acct"), 10);
        assert!(uses.is_some_and(|uses| uses.total > 0), "{source}");
    }
}

#[test]
fn a_use_that_two_new_names_reach_is_one_conflict() {
    let added: &[Name] = &[("dba", "acc"), ("dbb", "acc")];
    gives(
        adds(ONE_ACCT, added, "FIND FIRST acc.\n"),
        &["acc ambiguous"],
    );
}

#[test]
fn a_name_that_was_not_known_stays_unsure() {
    let source = "DEFINE NEW SHARED QUERY q FOR dba.acct.\nFIND FIRST acc.\n";
    gives(adds(ONE_ACCT, &[("dbb", "accz")], source), &["acc unsure"]);
}

#[test]
fn an_include_that_a_program_reads_twice_is_one_conflict() {
    let schema = schema(ONE_ACCT, &Change::default(), &Change::default(), &[]);
    let includes = [("find.i", "FIND FIRST acc.\n")];
    let source = "{find.i}\n{find.i}\n";
    let part = usage_of(&schema, source, &Inherited::default(), &includes);
    assert_eq!(part.lookups.len(), 2, "one lookup row for each read");
    let index = UsageIndex::build(vec![Arc::new(part)], Vec::new());
    let new = new_names(&Change {
        tables: &[("dbb", "acc")],
        sequences: &[],
    });
    let found = index.abbreviation_conflicts(&schema, &new);
    assert_eq!(found.len(), 1, "{found:?}");
}

#[test]
fn a_new_field_is_a_field_of_the_table_of_its_database() {
    const CUSTOMERS: &[Db] = &[
        ("dba", &[("cust", &["custname"])], &[]),
        ("dbb", &[("cust", &["custname"])], &[]),
    ];
    let schema = schema(CUSTOMERS, &Change::default(), &Change::default(), &[]);
    let source = "FIND FIRST dbb.cust.\nDISPLAY dbb.cust.custn.\n";
    let index = UsageIndex::build(vec![Arc::new(usage(&schema, source))], Vec::new());
    for (table, expected) in [("dbb.cust", &["custn ambiguous"][..]), ("dba.cust", &[])] {
        let new = NewName {
            table: table.to_string(),
            field: Some("custnx".to_string()),
            sequence: false,
        };
        let found: Vec<String> = index
            .abbreviation_conflicts(&schema, &[new])
            .iter()
            .map(|found| format!("{} {}", found.written, word(found.kind)))
            .collect();
        assert_eq!(found, expected, "{table}");
    }
}
