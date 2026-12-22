//! The delta writer: `load(a) + delta(a, b)` has no difference from `load(b)`,
//! and the same for the reverse. The pairs are the four of `fixtures/delta/`
//! (one of them real `prodict/dump_inc.p` output) and the synthetic pairs of
//! `fixtures/delta-write/`, one for each row of the order table. The delta is
//! applied with the merging loader, not with the writer's own check, so the
//! two do not share a mistake.

use std::fs;
use std::path::{Path, PathBuf};

use oxabl_common::Severity;
use oxabl_schema::{
    DeltaError, DeltaOptions, LineEnd, PrintOptions, RenameHints, Schema, SchemaDiff, SchemaLoader,
    diff, print_schema, read_rename_hints, write_delta, write_delta_with,
};
use oxabl_workspace::InMemoryFileSystem;

fn load_all(texts: &[&str]) -> (Schema, Vec<oxabl_common::Diagnostic>) {
    let mut fs = InMemoryFileSystem::new();
    let mut paths = Vec::new();
    for (at, text) in texts.iter().enumerate() {
        let path = PathBuf::from(format!("/f{at}.df"));
        fs.insert(path.clone(), (*text).to_string());
        paths.push(path);
    }
    SchemaLoader::load_files_without_metaschema(&paths, &fs)
}

fn load(text: &str) -> Schema {
    let (schema, diagnostics) = load_all(&[text]);
    assert!(
        diagnostics.iter().all(|d| d.severity != Severity::Error),
        "{diagnostics:#?}"
    );
    schema
}

fn options() -> PrintOptions {
    PrintOptions::default()
}

/// The delta of `a_text` to `b_text` with `hints`, or the error.
fn delta_of(a_text: &str, b_text: &str, hints: &str) -> Result<oxabl_schema::Delta, DeltaError> {
    let (hints, problems) = read_rename_hints(hints);
    assert!(problems.is_empty(), "{problems:?}");
    let (a, b) = (load(a_text), load(b_text));
    write_delta(&diff(&a, &b, &hints), &a, &b, &options())
}

fn delta_text(a_text: &str, b_text: &str, hints: &str) -> String {
    delta_of(a_text, b_text, hints)
        .unwrap_or_else(|e| panic!("{e}"))
        .text
}

/// `a_text` and then `delta` loaded as two files give a schema with no
/// logical difference from `b_text`, and the loader says nothing. A delta
/// leaves the physical attributes of the objects that stay as they were.
fn assert_applies(a_text: &str, delta: &str, b_text: &str) {
    let (applied, diagnostics) = load_all(&[a_text, delta]);
    assert_eq!(diagnostics, [], "the loader on the delta:\n{delta}");
    let rest = diff(&applied, &load(b_text), &RenameHints::default()).logical_only();
    assert!(rest.is_empty(), "left over:\n{}\n{delta}", rest.to_text());
}

/// One pair, both ways. `reverse_refused` is the word that the refusal of the
/// reverse names, for a pair whose reverse no directive can make.
fn assert_round_trip(a_text: &str, b_text: &str, hints_text: &str, reverse_refused: Option<&str>) {
    let (hints, problems) = read_rename_hints(hints_text);
    assert!(problems.is_empty(), "{problems:?}");
    let (a, b) = (load(a_text), load(b_text));
    let forward = write_delta(&diff(&a, &b, &hints), &a, &b, &options())
        .unwrap_or_else(|e| panic!("forward: {e}"));
    assert_applies(a_text, &forward.text, b_text);
    let back = write_delta(&diff(&b, &a, &hints.reversed()), &b, &a, &options());
    match (back, reverse_refused) {
        (Ok(back), None) => assert_applies(b_text, &back.text, a_text),
        (Err(DeltaError::NotWritable(lines)), Some(word)) => {
            assert!(lines.iter().any(|l| l.contains(word)), "{lines:?}");
        }
        (Ok(back), Some(word)) => panic!("`{word}` was written:\n{}", back.text),
        (Err(e), None) => panic!("reverse: {e}"),
    }
}

/// The pairs whose reverse is refused, with the attribute that no directive
/// clears. `HIDDEN` has no negative keyword in the grammar.
// pending OpenEdge confirmation (step DL09)
const REVERSE_REFUSED: &[(&str, &str)] =
    &[("drop-and-update", "HIDDEN"), ("rename-change", "HIDDEN")];

struct Pair {
    name: String,
    a: String,
    b: String,
    renames: String,
}

fn pairs(dir: &str) -> Vec<Pair> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("fixtures")
        .join(dir);
    let mut out: Vec<Pair> = fs::read_dir(&root)
        .unwrap_or_else(|e| panic!("{}: {e}", root.display()))
        .map(|entry| entry.expect("a directory entry").path())
        .filter(|path| path.is_dir())
        .map(|path| Pair {
            name: path.file_name().unwrap().to_string_lossy().into_owned(),
            a: fs::read_to_string(path.join("a.df")).expect("a.df"),
            b: fs::read_to_string(path.join("b.df")).expect("b.df"),
            renames: fs::read_to_string(path.join("renames.txt")).unwrap_or_default(),
        })
        .collect();
    out.sort_by(|x, y| x.name.cmp(&y.name));
    out
}

#[test]
fn every_fixture_pair_loads_to_the_second_schema_and_back() {
    let all: Vec<Pair> = pairs("delta")
        .into_iter()
        .chain(pairs("delta-write"))
        .collect();
    // A directory that goes missing must not pass as "no pair".
    assert!(all.len() >= 19, "{} pairs", all.len());
    for pair in &all {
        eprintln!("pair {}", pair.name);
        let refused = REVERSE_REFUSED
            .iter()
            .find(|(name, _)| *name == pair.name)
            .map(|(_, word)| *word);
        assert_round_trip(&pair.a, &pair.b, &pair.renames, refused);
    }
}

#[test]
fn a_renamed_table_gets_a_dump_name_update_when_the_files_set_none() {
    // OpenEdge gives a table with no `DUMP-NAME` its own name on load and keeps
    // it through a rename, so the renamed table needs its new dump name. The
    // files set none; the loaded databases differ in it.
    let a = include_str!("../fixtures/delta-write/rename-dump-name/a.df");
    let b = include_str!("../fixtures/delta-write/rename-dump-name/b.df");
    let hints = "T,tbold,tbnew\n";
    let text = delta_text(a, b, hints);
    let rename = at(&text, "RENAME TABLE \"tbold\" TO \"tbnew\"");
    let update = at(&text, "UPDATE TABLE \"tbnew\"\n  DUMP-NAME \"tbnew\"\n");
    assert!(rename < update, "{text}");
    assert_applies(a, &text, b);
    // The rename alone leaves the databases different: the control.
    let renamed = load_all(&[a, "RENAME TABLE \"tbold\" TO \"tbnew\"\n"]).0;
    let rest = diff(&renamed, &load(b), &RenameHints::default());
    assert!(
        rest.to_text().contains("DUMP-NAME \"tbold\" -> \"tbnew\""),
        "{}",
        rest.to_text()
    );
    // The reverse needs the old dump name back.
    let (hints, _) = read_rename_hints(hints);
    let (la, lb) = (load(a), load(b));
    let back = write_delta(&diff(&lb, &la, &hints.reversed()), &lb, &la, &options()).unwrap();
    assert!(
        back.text
            .contains("UPDATE TABLE \"tbold\"\n  DUMP-NAME \"tbold\"\n")
    );
    assert_applies(b, &back.text, a);
}

#[test]
fn a_dump_name_that_differs_from_the_name_is_updated_and_one_that_equals_it_is_not() {
    let plain = "ADD TABLE \"t\"\n";
    let named = "ADD TABLE \"t\"\n  DUMP-NAME \"tt\"\n";
    let text = delta_text(plain, named, "");
    assert_eq!(text, "UPDATE TABLE \"t\"\n  DUMP-NAME \"tt\"\n\n");
    assert_applies(plain, &text, named);
    // Back to the table's own name: written, not cleared with `?`.
    let back = delta_text(named, plain, "");
    assert_eq!(back, "UPDATE TABLE \"t\"\n  DUMP-NAME \"t\"\n\n");
    assert_applies(named, &back, plain);
    // A dump name that is the name is the same as none.
    let explicit = "ADD TABLE \"t\"\n  DUMP-NAME \"t\"\n";
    assert_eq!(delta_text(plain, explicit, ""), "");
}

#[test]
fn an_empty_diff_is_an_empty_delta() {
    let text = "ADD TABLE \"t\"\n";
    let delta = delta_of(text, text, "").unwrap();
    assert_eq!(delta.text, "");
    assert_eq!(delta.data_loss, Vec::<String>::new());
}

/// The position of `needle` in `text`, which must be there once.
fn at(text: &str, needle: &str) -> usize {
    let mut found = text.match_indices(needle);
    let first = found
        .next()
        .unwrap_or_else(|| panic!("`{needle}` is not in:\n{text}"));
    assert!(found.next().is_none(), "`{needle}` is twice in:\n{text}");
    first.0
}

const NEW_PRIMARY_A: &str = include_str!("../fixtures/delta-write/new-primary/a.df");
const NEW_PRIMARY_B: &str = include_str!("../fixtures/delta-write/new-primary/b.df");

// OpenEdge loads this order, and `dump_inc.p` writes it (step DL01). Both orders
// load; this one never leaves the table with no index.
#[test]
fn the_new_primary_index_is_set_before_the_old_one_is_dropped() {
    let text = delta_text(NEW_PRIMARY_A, NEW_PRIMARY_B, "");
    assert!(
        at(&text, "UPDATE PRIMARY INDEX \"mid\" ON \"t\"")
            < at(&text, "DROP INDEX \"former\" ON \"t\""),
        "{text}"
    );
    // The new index is added with no `PRIMARY` and made primary after.
    assert!(at(&text, "ADD INDEX \"fresh\"") < at(&text, "UPDATE PRIMARY INDEX"));
    assert!(!text.contains("  PRIMARY\n"), "{text}");
}

const CASE_FLAG_A: &str = include_str!("../fixtures/delta-write/case-flag/a.df");
const CASE_FLAG_B: &str = include_str!("../fixtures/delta-write/case-flag/b.df");

// OpenEdge refuses an `UPDATE FIELD` that changes `CASE-SENSITIVE` while an
// index holds the field, an inactive one too (step DL16).
#[test]
fn an_index_of_a_field_whose_case_changes_is_dropped_first_and_added_after() {
    for (a, b) in [(CASE_FLAG_A, CASE_FLAG_B), (CASE_FLAG_B, CASE_FLAG_A)] {
        let text = delta_text(a, b, "");
        for (index, field) in [("pk", "f2"), ("byf3", "f3")] {
            let drop = at(&text, &format!("DROP INDEX \"{index}\" ON \"t\""));
            let update = at(&text, &format!("UPDATE FIELD \"{field}\" OF \"t\""));
            let add = at(&text, &format!("ADD INDEX \"{index}\""));
            assert!(drop < update && update < add, "{text}");
        }
        assert!(at(&text, "ADD INDEX \"pk\"") < at(&text, "UPDATE PRIMARY INDEX \"pk\""));
        assert!(!text.contains("\"byf1\""), "{text}");
        assert_applies(a, &text, b);
    }
    // An index that only the first schema has goes before the field changes.
    let text = delta_text(CASE_FLAG_A, CASE_FLAG_B, "");
    assert!(
        at(&text, "DROP INDEX \"gone\" ON \"t\"") < at(&text, "UPDATE FIELD \"f2\""),
        "{text}"
    );
}

// OpenEdge refuses to drop the last index that is not a word index, so no
// order of directives changes the case of its field (step DL16).
#[test]
fn a_case_change_of_a_field_that_every_index_holds_is_refused() {
    let table = |flag: &str| {
        format!(
            "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n{flag}\
             ADD INDEX \"pk\" ON \"t\"\n  PRIMARY\n  INDEX-FIELD \"f\" ASCENDING\n"
        )
    };
    let refused = delta_of(&table("  CASE-SENSITIVE\n"), &table(""), "");
    let Err(DeltaError::NotWritable(lines)) = refused else {
        panic!("{refused:?}");
    };
    assert!(
        lines.iter().any(|line| line.contains("last index")),
        "{lines:?}"
    );
}

// OpenEdge refuses a `DROP FIELD` that comes before the `DROP INDEX` of an index
// that uses the field (step DL02), so the index goes first.
#[test]
fn an_index_is_dropped_before_the_field_it_uses() {
    let a = include_str!("../fixtures/delta-write/drop-field-index/a.df");
    let b = include_str!("../fixtures/delta-write/drop-field-index/b.df");
    let text = delta_text(a, b, "");
    assert!(
        at(&text, "DROP INDEX \"i23\" ON \"t\"") < at(&text, "DROP FIELD \"f2\" OF \"t\""),
        "{text}"
    );
    assert_applies(a, &text, b);
}

// A directive after a `RENAME TABLE` names the table by its new name; OpenEdge
// refuses the old name (step DL03).
#[test]
fn a_renamed_table_is_named_by_its_new_name_after_the_rename() {
    let a = include_str!("../fixtures/delta-write/rename-change/a.df");
    let b = include_str!("../fixtures/delta-write/rename-change/b.df");
    let text = delta_text(a, b, "T,former,renamed\n");
    assert!(
        text.starts_with("RENAME TABLE \"former\" TO \"renamed\"\n"),
        "{text}"
    );
    assert!(
        text.contains("UPDATE FIELD \"amount\" OF \"renamed\""),
        "{text}"
    );
    assert!(!text.contains("OF \"former\""), "{text}");
    assert!(!text.contains("ON \"former\""), "{text}");
}

// `UPDATE INDEX` cannot change the fields of an index ("Cannot add index field to
// existing index"), and `ADD INDEX` of an existing name is refused, so the index
// is dropped and added (step DL04).
#[test]
fn an_index_whose_fields_change_is_dropped_and_added_again() {
    let a = include_str!("../fixtures/delta-write/index-fields/a.df");
    let b = include_str!("../fixtures/delta-write/index-fields/b.df");
    let text = delta_text(a, b, "");
    for name in ["ia", "iab", "ic"] {
        let drop = at(&text, &format!("DROP INDEX \"{name}\" ON \"t\""));
        let add = at(&text, &format!("ADD INDEX \"{name}\" ON \"t\""));
        assert!(drop < add, "{name}: the drop comes first:\n{text}");
    }
    assert_applies(a, &text, b);
}

#[test]
fn a_table_whose_every_index_changes_is_refused_because_openedge_cannot_drop_its_last_index() {
    // The pair of the test above without its fourth index `id`, which stays:
    // the drops come before the adds, and OpenEdge refuses the drop of the last
    // index that is not a word index ("Cannot remove last non-word index").
    let cut =
        |text: &'static str| format!("{}.\n", &text[..text.find("ADD INDEX \"id\"").expect("id")]);
    let a = cut(include_str!("../fixtures/delta-write/index-fields/a.df"));
    let b = cut(include_str!("../fixtures/delta-write/index-fields/b.df"));
    let lines = refused(&a, &b, "");
    assert!(
        lines
            .iter()
            .any(|l| l.contains("last index that is not a word index")),
        "{lines:?}"
    );
}

#[test]
fn an_index_on_a_renamed_field_follows_the_rename() {
    // `RENAME FIELD` renames the field in each index that uses it (step RN03),
    // so the index is only renamed, never dropped and added.
    let a = include_str!("../fixtures/delta-write/rename-add/a.df");
    let b = include_str!("../fixtures/delta-write/rename-add/b.df");
    let text = delta_text(
        a,
        b,
        include_str!("../fixtures/delta-write/rename-add/renames.txt"),
    );
    assert!(
        text.contains("RENAME FIELD \"name\" OF \"client\" TO \"label2\""),
        "{text}"
    );
    assert!(
        text.contains("RENAME INDEX \"byname\" TO \"bylabel\" ON \"client\""),
        "{text}"
    );
    assert!(!text.contains("DROP INDEX \"byname\""), "{text}");
    assert!(!text.contains("ADD INDEX \"bylabel\""), "{text}");
    assert!(
        text.contains("RENAME INDEX \"byid\" TO \"byident\" ON \"client\""),
        "{text}"
    );
    // Control: the same field rename with no hint for the index is a drop and an
    // add of the index, because the index changes name and fields.
    let no_index_hint = delta_text(a, b, "T,cust,client\nF,cust,name,label2\n");
    assert!(
        no_index_hint.contains("DROP INDEX \"byname\""),
        "{no_index_hint}"
    );
}

// `UPDATE FIELD` cannot change the data type ("Cannot change datatype of
// existing field"); a drop and an add loads (step DL05).
#[test]
fn a_field_whose_type_changes_is_dropped_and_added_and_its_data_is_lost() {
    let a = include_str!("../fixtures/delta-write/type-change/a.df");
    let b = include_str!("../fixtures/delta-write/type-change/b.df");
    let delta = delta_of(a, b, "").unwrap();
    let text = &delta.text;
    assert!(!text.contains("UPDATE FIELD \"code\""), "{text}");
    assert!(
        at(text, "DROP FIELD \"code\" OF \"t\"")
            < at(text, "ADD FIELD \"code\" OF \"t\" AS character")
    );
    // The index on the field is dropped before the field and added after it.
    assert!(
        at(text, "DROP INDEX \"bycode\"") < at(text, "DROP FIELD \"code\""),
        "{text}"
    );
    assert!(
        at(text, "ADD FIELD \"code\"") < at(text, "ADD INDEX \"bycode\""),
        "{text}"
    );
    assert_eq!(
        delta.data_loss,
        [
            "t.code: the data type changes; the field is dropped and added",
            "t.qty: the extent changes; the field is dropped and added",
        ]
    );
    assert_applies(a, text, b);
}

// OpenEdge loads the drops of a table and of a sequence at the end (step DL06),
// and at the start too; `dump_inc.p` writes the table drop first.
#[test]
fn dropped_tables_and_sequences_come_last() {
    let a = include_str!("../fixtures/delta-write/drop-table/a.df");
    let b = include_str!("../fixtures/delta-write/drop-table/b.df");
    let text = delta_text(a, b, "");
    assert_eq!(
        text, "DROP TABLE \"scrap\"\n\nDROP SEQUENCE \"s\"\n\n",
        "nothing else changes"
    );
    let body = |text: &str| text.trim_end().trim_end_matches('.').to_string();
    let mixed = format!("{}\nADD TABLE \"keep2\"\n  LABEL \"Old\"\n", body(a));
    let mixed_b = format!(
        "{}\nADD TABLE \"keep2\"\n  LABEL \"New\"\nADD SEQUENCE \"new\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n",
        body(b)
    );
    let text = delta_text(&mixed, &mixed_b, "");
    assert!(
        at(&text, "ADD SEQUENCE \"new\"") < at(&text, "DROP TABLE"),
        "{text}"
    );
    assert!(
        at(&text, "UPDATE TABLE \"keep2\"") < at(&text, "DROP TABLE"),
        "{text}"
    );
    assert!(
        at(&text, "DROP TABLE") < at(&text, "DROP SEQUENCE"),
        "{text}"
    );
}

#[test]
fn a_new_table_comes_with_its_fields_and_indexes_before_the_changes_of_other_tables() {
    let a = include_str!("../fixtures/delta-write/new-table/a.df");
    let b = include_str!("../fixtures/delta-write/new-table/b.df");
    let text = delta_text(a, b, "");
    assert!(text.starts_with("ADD TABLE \"fresh\"\n"), "{text}");
    assert!(
        at(&text, "ADD FIELD \"id\" OF \"fresh\"") < at(&text, "ADD INDEX \"pk\" ON \"fresh\"")
    );
    // A new table keeps `PRIMARY` and `INACTIVE` in its `ADD INDEX`: the table
    // has no other index.
    assert!(text.contains("  PRIMARY\n"), "{text}");
    assert!(text.contains("  INACTIVE\n"), "{text}");
}

#[test]
fn a_changed_sequence_clears_a_limit_with_a_question_mark() {
    let a = include_str!("../fixtures/delta-write/sequences/a.df");
    let b = include_str!("../fixtures/delta-write/sequences/b.df");
    let text = delta_text(a, b, "");
    assert!(
        text.contains("UPDATE SEQUENCE \"keep\"\n  INITIAL 10\n  INCREMENT 5\n  CYCLE-ON-LIMIT yes\n  MIN-VAL ?\n  MAX-VAL ?\n"),
        "{text}"
    );
    assert!(text.contains("DROP SEQUENCE \"gone\""), "{text}");
}

#[test]
fn cleared_attributes_are_written_as_the_dump_clears_them() {
    let a = include_str!("../fixtures/delta-write/clear-attributes/a.df");
    let b = include_str!("../fixtures/delta-write/clear-attributes/b.df");
    let text = delta_text(a, b, "");
    for line in [
        "  LABEL ?\n",
        "  DESCRIPTION ?\n",
        "  VALEXP ?\n",
        "  VALMSG \"\"\n",
        "  HELP ?\n",
        "  COLUMN-LABEL ?\n",
        "  NOT-CASE-SENSITIVE\n",
        "  NULL-ALLOWED\n",
    ] {
        assert!(text.contains(line), "{line:?} is not in:\n{text}");
    }
}

#[test]
fn a_yes_or_no_attribute_that_goes_away_is_written_as_no() {
    let a = "ADD TABLE \"t\"\n  MULTITENANT yes\n";
    let b = "ADD TABLE \"t\"\n";
    let text = delta_text(a, b, "");
    assert!(
        text.starts_with("UPDATE TABLE \"t\"\n  MULTITENANT no\n"),
        "{text}"
    );
}

#[test]
fn a_field_attribute_whose_name_is_not_a_keyword_is_refused() {
    let a = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\n  X?Y 1\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\n  X?Y 2\n";
    let lines = refused(a, b, "");
    assert!(
        lines.iter().any(|l| l.contains("has no directive")),
        "{lines:?}"
    );
}

#[test]
fn an_index_is_made_inactive_with_an_update_and_made_active_with_a_new_index() {
    let a = include_str!("../fixtures/delta-write/inactive/a.df");
    let b = include_str!("../fixtures/delta-write/inactive/b.df");
    let text = delta_text(a, b, "");
    assert!(
        text.contains("UPDATE INACTIVE INDEX \"ib\" OF \"t\""),
        "{text}"
    );
    // pending OpenEdge confirmation (step DL13): no `UPDATE` makes an index active.
    assert!(
        at(&text, "DROP INDEX \"ic\"") < at(&text, "ADD INDEX \"ic\""),
        "{text}"
    );
    assert!(!text.contains("UPDATE INACTIVE INDEX \"ic\""), "{text}");
}

#[test]
fn triggers_are_set_and_deleted_by_event() {
    let a = include_str!("../fixtures/delta-write/triggers/a.df");
    let b = include_str!("../fixtures/delta-write/triggers/b.df");
    let text = delta_text(a, b, "");
    assert!(
        text.contains("TABLE-TRIGGER \"WRITE\" NO-OVERRIDE PROCEDURE \"wr2.p\" CRC \"5\""),
        "{text}"
    );
    assert!(
        text.contains("TABLE-TRIGGER \"DELETE\" NO-OVERRIDE PROCEDURE \"del.p\""),
        "{text}"
    );
    assert!(text.contains("TABLE-TRIGGER \"CREATE\" DELETE"), "{text}");
    assert!(
        text.contains("FIELD-TRIGGER \"ASSIGN\" OVERRIDE PROCEDURE \"as2.p\""),
        "{text}"
    );
    assert!(!text.contains("\"WRITE\" DELETE"), "{text}");
}

#[test]
fn a_name_that_differs_only_in_case_is_renamed_in_two_steps_but_for_a_field() {
    // OpenEdge refuses `RENAME TABLE "t" TO "T"`, and the same for an index and
    // a sequence, and loads the two steps through a free name (step DL12). A
    // field is renamed in one step.
    let a = include_str!("../fixtures/delta-write/case-rename/a.df");
    let b = include_str!("../fixtures/delta-write/case-rename/b.df");
    let text = delta_text(a, b, "");
    // The name between the two steps: the `TO` name of the first directive.
    let two_steps = |first: &str, header: fn(&str, &str) -> String, last: &str| {
        let start = text
            .find(first)
            .unwrap_or_else(|| panic!("{first} in:\n{text}"));
        let rest = &text[start + first.len()..];
        let temp = rest[..rest.find('"').expect("a closing quote")].to_string();
        let second = header(&temp, last);
        assert!(text[start..].contains(&second), "{second} in:\n{text}");
        assert_ne!(temp.to_lowercase(), last.to_lowercase(), "{text}");
    };
    two_steps(
        "RENAME TABLE \"customer\" TO \"",
        |from, to| format!("RENAME TABLE \"{from}\" TO \"{to}\""),
        "Customer",
    );
    two_steps(
        "RENAME SEQUENCE \"seq\" TO \"",
        |from, to| format!("RENAME SEQUENCE \"{from}\" TO \"{to}\""),
        "Seq",
    );
    two_steps(
        "RENAME INDEX \"custidx\" TO \"",
        |from, to| format!("RENAME INDEX \"{from}\" TO \"{to}\" ON \"Customer\""),
        "CustIdx",
    );
    assert!(
        text.contains("RENAME FIELD \"custnum\" OF \"Customer\" TO \"CustNum\""),
        "{text}"
    );
    // The index follows the renamed field (step RN03): it is renamed, not
    // dropped and added again.
    assert!(!text.contains("DROP INDEX"), "{text}");
    assert_applies(a, &text, b);
}

#[test]
fn the_rename_file_of_dump_inc_names_the_new_table_for_its_fields_and_indexes() {
    // `F,client,name,label2` is the line that `dump_inc.p` reads for a field of
    // a table that `T,cust,client` renames; the old table name also works.
    let a = include_str!("../fixtures/delta-write/rename-add/a.df");
    let b = include_str!("../fixtures/delta-write/rename-add/b.df");
    let old_form = include_str!("../fixtures/delta-write/rename-add/renames.txt");
    let new_form =
        "T,cust,client\nF,client,name,label2\nI,client,byid,byident\nI,client,byname,bylabel\n";
    let text = delta_text(a, b, new_form);
    assert_eq!(text, delta_text(a, b, old_form));
    assert!(
        text.contains("RENAME FIELD \"name\" OF \"client\" TO \"label2\""),
        "{text}"
    );
    assert!(!text.contains("DROP FIELD"), "{text}");
    assert_round_trip(a, b, new_form, None);
}

#[test]
fn a_sequence_that_a_hint_names_is_renamed_and_updated_by_its_new_name() {
    // `dump_inc.p` writes `RENAME SEQUENCE "old" TO "new"` and then
    // `UPDATE SEQUENCE "new"` (step RN01).
    let a = "ADD SEQUENCE \"s1\"\n  INITIAL 1\n  INCREMENT 1\n  CYCLE-ON-LIMIT no\n";
    let b = "ADD SEQUENCE \"s2\"\n  INITIAL 1\n  INCREMENT 3\n  CYCLE-ON-LIMIT no\n";
    let text = delta_text(a, b, "S,s1,s2\n");
    assert!(
        at(&text, "RENAME SEQUENCE \"s1\" TO \"s2\"")
            < at(&text, "UPDATE SEQUENCE \"s2\"\n  INCREMENT 3\n"),
        "{text}"
    );
    assert!(
        !text.contains("ADD SEQUENCE") && !text.contains("DROP SEQUENCE"),
        "{text}"
    );
    assert_applies(a, &text, b);
    assert_round_trip(a, b, "S,s1,s2\n", None);
    // Control: without the hint the sequence is dropped and added.
    let plain = delta_text(a, b, "");
    assert!(plain.contains("ADD SEQUENCE \"s2\""), "{plain}");
    assert!(plain.contains("DROP SEQUENCE \"s1\""), "{plain}");
    assert!(!plain.contains("RENAME SEQUENCE"), "{plain}");
}

fn refused(a: &str, b: &str, hints: &str) -> Vec<String> {
    match delta_of(a, b, hints) {
        Err(DeltaError::NotWritable(lines)) => lines,
        Ok(delta) => panic!("a delta was written:\n{}", delta.text),
    }
}

#[test]
fn tables_that_swap_names_have_no_delta() {
    let a = "ADD TABLE \"x\"\n  AREA \"Data\"\nADD TABLE \"y\"\n  AREA \"Other\"\n";
    let b = "ADD TABLE \"x\"\n  AREA \"Other\"\nADD TABLE \"y\"\n  AREA \"Data\"\n";
    let lines = refused(a, b, "T,x,y\nT,y,x\n");
    assert_eq!(lines.len(), 2, "{lines:?}");
    assert!(lines.iter().all(|l| l.contains("swap names")), "{lines:?}");
}

#[test]
fn a_chain_of_renames_runs_the_end_first() {
    let a = "ADD TABLE \"x\"\n  AREA \"A\"\nADD TABLE \"y\"\n  AREA \"B\"\n";
    let b = "ADD TABLE \"y\"\n  AREA \"A\"\nADD TABLE \"z\"\n  AREA \"B\"\n";
    let text = delta_text(a, b, "T,x,y\nT,y,z\n");
    assert!(
        at(&text, "RENAME TABLE \"y\" TO \"z\"") < at(&text, "RENAME TABLE \"x\" TO \"y\""),
        "{text}"
    );
    assert_applies(a, &text, b);
}

#[test]
fn a_rename_onto_a_name_that_a_dropped_table_has_is_refused() {
    let a = "ADD TABLE \"x\"\nADD TABLE \"y\"\n";
    let b = "ADD TABLE \"y\"\n";
    let lines = refused(a, b, "T,x,y\n");
    assert_eq!(lines.len(), 1, "{lines:?}");
    assert!(lines[0].contains("x -> y"), "{lines:?}");
}

#[test]
fn a_flag_that_no_directive_clears_is_named() {
    let a = "ADD TABLE \"t\"\n  FROZEN\n";
    let b = "ADD TABLE \"t\"\n";
    let lines = refused(a, b, "");
    assert_eq!(lines.len(), 1, "{lines:?}");
    assert!(
        lines[0].contains("table t") && lines[0].contains("FROZEN"),
        "{lines:?}"
    );
}

#[test]
fn a_number_that_no_directive_clears_is_named() {
    let a = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n  MAX-WIDTH 40\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n";
    let lines = refused(a, b, "");
    assert_eq!(lines.len(), 1, "{lines:?}");
    assert!(
        lines[0].contains("field t.f") && lines[0].contains("MAX-WIDTH"),
        "{lines:?}"
    );
}

#[test]
fn a_primary_index_that_loses_the_flag_with_no_successor_is_named() {
    // The first index of a table is primary whatever the text says, so only a
    // table with no index that is not a word index has none.
    let a = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  PRIMARY\n  INDEX-FIELD \"f\" ASCENDING\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  WORD\n  INDEX-FIELD \"f\" ASCENDING\n";
    let lines = refused(a, b, "");
    assert!(
        lines.iter().any(|l| l.contains("primary index")),
        "{lines:?}"
    );
}

#[test]
fn an_unknown_field_attribute_that_goes_away_is_named() {
    let a = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n  VIEW-AS \"x\"\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n";
    let lines = refused(a, b, "");
    assert!(lines.iter().any(|l| l.contains("VIEW-AS")), "{lines:?}");
}

#[test]
fn a_dropped_field_that_a_kept_index_uses_is_named() {
    // A second schema that is not whole: its index names a field it lacks.
    let a = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n";
    let b = "ADD TABLE \"t\"\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n";
    let lines = refused(a, b, "");
    assert!(
        lines.iter().any(|l| l.contains("still uses it")),
        "{lines:?}"
    );
}

/// The guard that no model quirk can slip a wrong delta out: when the text does
/// not give the second schema, the error says what is left.
#[test]
fn a_delta_that_the_loader_does_not_turn_into_the_second_schema_is_refused() {
    // `INITIAL` is cleared with `?`, which the loader reads as the unknown
    // value and not as no value.
    let a = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n  INITIAL \"x\"\n";
    let b = "ADD TABLE \"t\"\nADD FIELD \"f\" OF \"t\" AS character\n";
    let lines = refused(a, b, "");
    assert!(
        lines
            .iter()
            .any(|l| l.contains("the delta leaves a difference")),
        "{lines:?}"
    );
}

#[test]
fn the_codepage_option_writes_the_trailer_and_the_line_end_follows_the_option() {
    let a = load("ADD TABLE \"t\"\n  LABEL \"a\"\n");
    let b = load("ADD TABLE \"t\"\n  LABEL \"b\"\n");
    let d = diff(&a, &b, &RenameHints::default());
    let options = PrintOptions {
        codepage: Some("utf-8".to_string()),
        line_end: LineEnd::CrLf,
    };
    let delta = write_delta(&d, &a, &b, &options).unwrap();
    assert!(
        delta.text.starts_with(
            "UPDATE TABLE \"t\"\r\n  LABEL \"b\"\r\n\r\n.\r\nPSC\r\ncpstream=utf-8\r\n.\r\n"
        ),
        "{:?}",
        delta.text
    );
    assert!(!delta.text.replace("\r\n", "").contains('\n'));
}

#[test]
fn a_hint_that_is_reversed_names_the_new_table_for_its_fields() {
    let (hints, _) = read_rename_hints("T,cust,client\nF,cust,name,label\nI,cust,i1,i2\nS,s1,s2\n");
    let back = hints.reversed();
    assert_eq!(
        (back.tables[0].old.as_str(), back.tables[0].new.as_str()),
        ("client", "cust")
    );
    let field = &back.fields[0];
    assert_eq!(
        (
            field.table.as_deref(),
            field.old.as_str(),
            field.new.as_str()
        ),
        (Some("client"), "label", "name")
    );
    let index = &back.indexes[0];
    assert_eq!(
        (
            index.table.as_deref(),
            index.old.as_str(),
            index.new.as_str()
        ),
        (Some("client"), "i2", "i1")
    );
    assert_eq!(back.sequences[0].line, hints.sequences[0].line);
    assert_eq!(back.reversed(), hints);
}

/// The reverse of the pair cannot clear `HIDDEN`, so the test drops it.
fn strip_hidden(text: &str) -> String {
    text.replace("  HIDDEN\n", "")
}

/// Without the reversed hints a renamed table is a removal and an addition in
/// the reverse delta: the delta is longer, and the data of the table is lost.
#[test]
fn the_reverse_delta_with_reversed_hints_renames_and_without_them_drops() {
    let a = include_str!("../fixtures/delta-write/rename-change/a.df");
    let b = include_str!("../fixtures/delta-write/rename-change/b.df");
    let (hints, _) = read_rename_hints("T,former,renamed\n");
    let (sa, sb) = (load(&strip_hidden(a)), load(&strip_hidden(b)));
    let with = write_delta(&diff(&sb, &sa, &hints.reversed()), &sb, &sa, &options()).unwrap();
    assert!(
        with.text
            .starts_with("RENAME TABLE \"renamed\" TO \"former\""),
        "{}",
        with.text
    );
    let without = write_delta(
        &diff(&sb, &sa, &RenameHints::default()),
        &sb,
        &sa,
        &options(),
    )
    .unwrap();
    assert!(
        without.text.contains("DROP TABLE \"renamed\""),
        "{}",
        without.text
    );
}

/// A seeded generator of pairs: the delta of any two schemas of a small
/// family either loads to the second one, or is refused with a reason. It is
/// never a delta that leaves a difference.
#[test]
fn generated_pairs_give_a_delta_that_works_or_a_refusal() {
    let mut seed = 0x9e37_79b9_7f4a_7c15_u64;
    let mut next = move |n: u64| {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        seed % n
    };
    let (mut written, mut refused_count) = (0, 0);
    for _ in 0..200 {
        let (a_text, b_text) = (schema_text(&mut next), schema_text(&mut next));
        let (a, b) = (load(&a_text), load(&b_text));
        let d: SchemaDiff = diff(&a, &b, &RenameHints::default());
        match write_delta(&d, &a, &b, &options()) {
            Ok(delta) => {
                assert_applies(&a_text, &delta.text, &b_text);
                written += 1;
            }
            Err(DeltaError::NotWritable(lines)) => {
                assert!(!lines.is_empty());
                refused_count += 1;
            }
        }
        // Printing a schema and loading it again changes nothing.
        let printed = print_schema(&a, &options());
        assert!(diff(&a, &load(&printed), &RenameHints::default()).is_empty());
    }
    assert!(
        written > 20 && refused_count > 0,
        "{written} written, {refused_count} refused"
    );
}

fn schema_text(next: &mut impl FnMut(u64) -> u64) -> String {
    let mut out = String::new();
    for table in ["t1", "t2", "t3"] {
        if next(4) == 0 {
            continue;
        }
        out.push_str(&format!("ADD TABLE \"{table}\"\n  AREA \"Data\"\n"));
        if next(3) == 0 {
            out.push_str(&format!("  LABEL \"l{}\"\n", next(3)));
        }
        let fields = ["a", "b", "c"];
        let mut have = Vec::new();
        for field in fields {
            if next(3) == 0 {
                continue;
            }
            have.push(field);
            let ty = ["integer", "character"][usize::try_from(next(2)).unwrap_or(0)];
            out.push_str(&format!(
                "ADD FIELD \"{field}\" OF \"{table}\" AS {ty}\n  FORMAT \"x({})\"\n",
                5 + next(3)
            ));
            if next(4) == 0 {
                out.push_str(&format!("  LABEL \"{field}{}\"\n", next(2)));
            }
        }
        let mut primary = true;
        for (at, field) in have.iter().enumerate() {
            if next(2) == 0 {
                continue;
            }
            out.push_str(&format!(
                "ADD INDEX \"i{at}\" ON \"{table}\"\n  AREA \"Data\"\n"
            ));
            if primary && next(2) == 0 {
                out.push_str("  PRIMARY\n");
                primary = false;
            }
            if next(4) == 0 {
                out.push_str("  UNIQUE\n");
            }
            out.push_str(&format!("  INDEX-FIELD \"{field}\" ASCENDING\n"));
        }
    }
    out
}

/// A chain of 5,000 renames (`t0` to `t1`, `t1` to `t2`, ...) runs from the
/// end: each new name is free when its rename runs. The order is made with a
/// loop, so a long chain is no deep recursion.
#[test]
fn a_long_chain_of_renames_is_ordered_from_its_end() {
    const LENGTH: usize = 5_000;
    let table = |n: usize| format!("ADD TABLE \"t{n}\"\n  LABEL \"l{n}\"\n");
    let a: String = (0..LENGTH).map(table).collect();
    let b: String = (1..=LENGTH)
        .map(|n| format!("ADD TABLE \"t{n}\"\n  LABEL \"l{}\"\n", n - 1))
        .collect();
    let hints: String = (0..LENGTH)
        .map(|n| format!("T,t{n},t{}\n", n + 1))
        .collect();
    let text = delta_text(&a, &b, &hints);
    let first = format!("RENAME TABLE \"t{}\" TO \"t{LENGTH}\"", LENGTH - 1);
    assert!(text.starts_with(&first), "{}", &text[..80]);
    assert_eq!(text.matches("RENAME TABLE").count(), LENGTH);
    assert_applies(&a, &text, &b);
}

/// The delta leaves physical attributes out unless it is asked for them: a
/// database has its own areas, and OpenEdge keeps the area of an object that an
/// `UPDATE` names (step DL11).
#[test]
fn a_changed_area_is_not_written_unless_the_delta_is_physical() {
    let a = include_str!("../fixtures/delta-write/rename-change/a.df");
    let b = include_str!("../fixtures/delta-write/rename-change/b.df");
    let text = delta_text(a, b, "T,former,renamed\n");
    assert!(!text.contains("AREA"), "{text}");
    assert!(text.contains("UPDATE FIELD \"amount\""), "{text}");
    assert_applies(a, &text, b);
}

#[test]
fn with_the_physical_option_a_changed_area_is_updated() {
    let a = include_str!("../fixtures/delta-write/rename-change/a.df");
    let b = include_str!("../fixtures/delta-write/rename-change/b.df");
    let (hints, _) = read_rename_hints("T,former,renamed\n");
    let (schema_a, schema_b) = (load(a), load(b));
    let text = write_delta_with(
        &diff(&schema_a, &schema_b, &hints),
        &schema_a,
        &schema_b,
        &options(),
        DeltaOptions { physical: true },
    )
    .unwrap_or_else(|e| panic!("{e}"))
    .text;
    assert!(
        text.contains(
            "UPDATE INDEX \"pk\" ON \"renamed\"\n  AREA \"Schema Area\"\n  DESCRIPTION \"the key\"\n"
        ),
        "{text}"
    );
    let (applied, diagnostics) = load_all(&[a, &text]);
    assert_eq!(diagnostics, [], "{text}");
    let rest = diff(&applied, &schema_b, &RenameHints::default());
    assert!(rest.is_empty(), "left over:\n{}", rest.to_text());
}

/// No directive makes an object leave its area: OpenEdge refuses `AREA ?`
/// (step DL11), so a cleared area is named and never written.
#[test]
fn an_area_that_goes_away_is_never_written_as_a_cleared_area() {
    let a = "ADD TABLE \"t\"\n  AREA \"Data\"\n  LABEL \"x\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  AREA \"Data\"\n  INDEX-FIELD \"f\" ASCENDING\n";
    let b = "ADD TABLE \"t\"\n  LABEL \"y\"\nADD FIELD \"f\" OF \"t\" AS integer\nADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n";
    let text = delta_text(a, b, "");
    assert!(!text.contains("AREA"), "{text}");
    assert_applies(a, &text, b);
    let (schema_a, schema_b) = (load(a), load(b));
    let physical = write_delta_with(
        &diff(&schema_a, &schema_b, &RenameHints::default()),
        &schema_a,
        &schema_b,
        &options(),
        DeltaOptions { physical: true },
    );
    let Err(DeltaError::NotWritable(lines)) = physical else {
        panic!("a delta was written: {physical:?}");
    };
    assert!(
        lines
            .iter()
            .any(|l| l.contains("clears a physical attribute")),
        "{lines:?}"
    );
}

#[test]
fn an_update_writes_a_field_attribute_that_the_grammar_does_not_know() {
    let field = |attributes: &str| {
        format!("ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS integer\n{attributes}")
    };
    let a = field("  X-TEXT \"a\"\n  X-NUMBER 1\n");
    let b = field("  X-TEXT \"b\"\n  X-NUMBER 2\n  X-FLAG\n");
    let delta = delta_text(&a, &b, "");
    for line in ["\n  X-TEXT \"b\"\n", "\n  X-NUMBER 2\n", "\n  X-FLAG\n"] {
        assert!(delta.contains(line), "{line:?} in:\n{delta}");
    }
    assert_applies(&a, &delta, &b);
}

#[test]
fn an_update_writes_no_for_a_yes_or_no_attribute_that_is_gone() {
    let a = "ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT yes\n";
    let b = "ADD SEQUENCE \"s\"\n";
    let delta = delta_text(a, b, "");
    assert!(delta.contains("\n  CYCLE-ON-LIMIT no\n"), "{delta}");
    assert_applies(a, &delta, b);
}

#[test]
fn a_start_value_of_a_sequence_that_is_gone_has_no_directive() {
    for keyword in ["INITIAL", "INCREMENT"] {
        let a = format!("ADD SEQUENCE \"s\"\n  {keyword} 5\n");
        let Err(DeltaError::NotWritable(lines)) = delta_of(&a, "ADD SEQUENCE \"s\"\n", "") else {
            panic!("{keyword} was written");
        };
        assert!(lines.iter().any(|l| l.contains(keyword)), "{lines:?}");
    }
}

#[test]
fn a_sequence_whose_name_stays_is_updated_and_not_renamed() {
    let a = "ADD SEQUENCE \"seq\"\n  INCREMENT 1\n";
    let b = "ADD SEQUENCE \"seq\"\n  INCREMENT 2\n";
    let delta = delta_text(a, b, "");
    assert!(!delta.contains("RENAME"), "{delta}");
    assert_applies(a, &delta, b);
}

#[test]
fn a_case_rename_goes_through_the_first_temp_name_that_is_free() {
    for (a, b, step) in [
        (
            "ADD TABLE \"temp-1\"\n",
            "ADD TABLE \"Temp-1\"\n",
            "RENAME TABLE \"temp-1\" TO \"temp-2\"",
        ),
        (
            "ADD TABLE \"t\"\nADD TABLE \"temp-1\"\nADD TABLE \"temp-2\"\n",
            "ADD TABLE \"T\"\nADD TABLE \"temp-1\"\nADD TABLE \"temp-2\"\n",
            "RENAME TABLE \"t\" TO \"temp-3\"",
        ),
    ] {
        let delta = delta_text(a, b, "");
        assert!(delta.contains(step), "{step} in:\n{delta}");
        assert_applies(a, &delta, b);
    }
}

#[test]
fn an_index_flag_that_goes_to_no_does_not_count_as_a_cleared_primary_index() {
    // A table with word indexes only has no primary index.
    let schema = |flag: &str| {
        format!(
            "ADD TABLE \"t\"\n\nADD FIELD \"f\" OF \"t\" AS character\n\n\
             ADD INDEX \"i\" ON \"t\"\n  WORD\n{flag}  INDEX-FIELD \"f\" ASCENDING\n"
        )
    };
    let (a, b) = (schema("  INACTIVE\n"), schema(""));
    let delta = delta_text(&a, &b, "");
    assert_applies(&a, &delta, &b);
}
