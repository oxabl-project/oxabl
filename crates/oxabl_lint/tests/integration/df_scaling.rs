//! The `.df` rules of a full-schema file do linear work.
//!
//! DF008, DF010 and DF011 each walked the directives once per table or once
//! per problem. This guard builds a file of N tables with 10 fields and 3
//! indexes per table, counts the name reads, the dump-name comparisons and the
//! matches of a table to its `DUMP-NAME` directive with `oxabl_common::test_tally`,
//! and checks that the count at 4,000 tables is at most 2.5 times the count at
//! 2,000. A quadratic path gives about 4 times. Every match of a table in DF010
//! goes through a counted helper, so a search that goes over a list counts one
//! step for each entry, and a rule that drops the helper counts nothing and fails
//! the check that work was counted.

use oxabl_common::Diagnostic;
use oxabl_lint::{DfInput, DfProblem, Registry};
use oxabl_schema::{ObjectKind, Verb};

use super::df_engine::{Fixture, fixture, schema_group_on};

/// The test-tally events. Every walk of the directives reads a name through
/// `df::directive_name`; DF010 compares two dump names through
/// `df::indexes::duplicate_dump_name::same_dump_name`, and matches a table to the
/// directive that sets its dump name through `same_table`.
const DIRECTIVE_NAME_WORK: &str = "df.directive_name";
const DF010_WORK: &str = "df010.dump_name_comparisons";
const DF010_TABLE_WORK: &str = "df010.table_matches";

/// A full-schema `.df` with `tables` tables, 10 fields and 3 indexes each. The
/// first field of each table has a bad `VALEXP`, so DF011 has one problem per
/// table, the first index of each table is a prefix of the second, so DF008
/// reports one, and every table has one dump name, so DF010 compares names.
fn schema_text(tables: usize) -> String {
    let mut text = String::new();
    for table in 0..tables {
        text.push_str(&format!(
            "ADD TABLE \"t{table}\"\n  AREA \"Schema Area\"\n  DUMP-NAME \"same\"\n\n"
        ));
        for field in 0..10 {
            text.push_str(&format!(
                "ADD FIELD \"f{field}\" OF \"t{table}\" AS integer\n"
            ));
            if field == 0 {
                text.push_str("  VALEXP \"nosuch > 0\"\n  VALMSG \"m\"\n");
            }
            text.push_str(&format!(
                "  POSITION {}\n  ORDER {}\n\n",
                field + 2,
                (field + 1) * 10
            ));
        }
        // The first index of a table is primary, and a primary index is never
        // redundant, so it is one on a field of its own.
        text.push_str(&format!(
            "ADD INDEX \"ix{table}p\" ON \"t{table}\"\n  INDEX-FIELD \"f9\" ASCENDING\n\n"
        ));
        text.push_str(&format!(
            "ADD INDEX \"ix{table}a\" ON \"t{table}\"\n  INDEX-FIELD \"f0\" ASCENDING\n  \
             INDEX-FIELD \"f1\" ASCENDING\n\n"
        ));
        text.push_str(&format!(
            "ADD INDEX \"ix{table}b\" ON \"t{table}\"\n  INDEX-FIELD \"f0\" ASCENDING\n  \
             INDEX-FIELD \"f1\" ASCENDING\n  INDEX-FIELD \"f2\" ASCENDING\n\n"
        ));
        text.push_str(&format!(
            "ADD INDEX \"ix{table}c\" ON \"t{table}\"\n  INDEX-FIELD \"f3\" ASCENDING\n\n"
        ));
    }
    text.push_str(".\n");
    text
}

/// One problem for the `VALEXP` of each field that sets one.
fn valexp_problems(fixture: &Fixture) -> Vec<DfProblem> {
    let input = fixture.input();
    let mut problems = Vec::new();
    for directive in input.tree.directives() {
        if directive.verb != Verb::Add || directive.object != ObjectKind::Field {
            continue;
        }
        let sets_valexp = directive
            .attributes
            .iter()
            .any(|attribute| attribute.name(input.tree).eq_ignore_ascii_case("VALEXP"));
        if !sets_valexp {
            continue;
        }
        problems.push(DfProblem {
            span: input.value_span(directive, "VALEXP"),
            message: "unknown field".to_string(),
            unknown_field: true,
        });
    }
    problems
}

/// The findings and the test-tally counts of one run over `text`.
fn work(text: &str, label: &str) -> (Vec<Diagnostic>, Vec<(String, &'static str, usize)>) {
    let fixture = fixture(&[], text);
    let problems = valexp_problems(&fixture);
    let input = DfInput {
        valexp: &problems,
        ..fixture.input()
    };
    let registry = Registry::builtin();
    let severities = schema_group_on();
    let found = oxabl_common::test_tally::within(
        || label.to_string(),
        || registry.run_df(&input, &severities),
    );
    let counts = oxabl_common::test_tally::counts()
        .expect("a test build counts")
        .into_iter()
        .filter(|(counted, _, _)| counted == label)
        .collect();
    (found, counts)
}

fn count(counts: &[(String, &'static str, usize)], event: &str) -> usize {
    counts
        .iter()
        .filter(|(_, counted, _)| *counted == event)
        .map(|(_, _, n)| *n)
        .sum()
}

#[test]
fn the_df_rules_do_linear_work_in_the_size_of_the_file() {
    let small_text = schema_text(2_000);
    let large_text = schema_text(4_000);
    let (small_found, small) = work(&small_text, "df-scaling-2000");
    let (large_found, large) = work(&large_text, "df-scaling-4000");
    // The fixture reaches the rules: DF008 reports the prefix index, DF010 the
    // repeated dump name and DF011 the `VALEXP` problem of each table.
    assert!(
        small_found.iter().any(|found| found.code.0 == "DF008"),
        "{small_found:?}"
    );
    assert!(
        large_found.iter().any(|found| found.code.0 == "DF010"),
        "{large_found:?}"
    );
    assert!(
        large_found.iter().any(|found| found.code.0 == "DF011"),
        "{large_found:?}"
    );
    for event in [DIRECTIVE_NAME_WORK, DF010_WORK, DF010_TABLE_WORK] {
        let at_2000 = count(&small, event);
        let at_4000 = count(&large, event);
        assert!(at_2000 > 0, "{event}: no work counted");
        assert!(
            at_4000 <= at_2000 * 5 / 2,
            "{event}: {at_2000} steps at 2,000 tables and {at_4000} at 4,000: a quadratic path"
        );
    }
}

/// The names that DF012 compares. Every comparison of a name with the name
/// that follows it in the sorted list goes through `follows`.
const DF012_WORK: &str = "df012.prefix_steps";

/// A `.df` of `tables` tables with 10 fields each. The names have one width, so
/// no name is a prefix of another except the one pair that the file adds on
/// purpose: a table `pfx` beside `pfx_a`, and a field `ab` beside `abc`.
fn prefix_text(tables: usize) -> String {
    let mut text = String::new();
    for table in 0..tables {
        text.push_str(&format!(
            "ADD TABLE \"t{table:06}\"\n  AREA \"Schema Area\"\n\n"
        ));
        for field in 0..10 {
            text.push_str(&format!(
                "ADD FIELD \"f{field:03}\" OF \"t{table:06}\" AS integer\n  POSITION {}\n\n",
                field + 2
            ));
        }
    }
    text.push_str("ADD TABLE \"pfx_a\"\n  AREA \"Schema Area\"\n\nADD TABLE \"pfx\"\n  AREA \"Schema Area\"\n\n");
    text.push_str("ADD FIELD \"abc\" OF \"pfx\" AS integer\n  POSITION 2\n\n");
    text.push_str("ADD FIELD \"ab\" OF \"pfx\" AS integer\n  POSITION 3\n\n");
    text.push_str(".\n");
    text
}

/// A `.df` of one table with `fields` fields of one width, and one pair.
fn wide_table_text(fields: usize) -> String {
    let mut text = String::from("ADD TABLE \"wide\"\n  AREA \"Schema Area\"\n\n");
    for field in 0..fields {
        text.push_str(&format!(
            "ADD FIELD \"f{field:06}\" OF \"wide\" AS integer\n  POSITION {}\n\n",
            field + 2
        ));
    }
    text.push_str("ADD FIELD \"g\" OF \"wide\" AS integer\n  POSITION 1\n\n");
    text.push_str("ADD FIELD \"g1\" OF \"wide\" AS integer\n  POSITION 1\n\n.\n");
    text
}

fn df012_steps(text: &str, label: &str) -> (usize, usize) {
    let fixture = fixture(&[], text);
    let input = fixture.input();
    let registry = Registry::builtin();
    let severities = schema_group_on();
    let found = oxabl_common::test_tally::within(
        || label.to_string(),
        || registry.run_df(&input, &severities),
    );
    let reported = found.iter().filter(|d| d.code.0 == "DF012").count();
    let steps = oxabl_common::test_tally::counts()
        .expect("a test build counts")
        .into_iter()
        .filter(|(counted, event, _)| counted == label && *event == DF012_WORK)
        .map(|(_, _, n)| n)
        .sum();
    (reported, steps)
}

#[test]
fn df012_compares_each_name_with_the_names_that_follow_it_while_they_share_its_prefix() {
    for (label, make) in [
        ("df012-tables", prefix_text as fn(usize) -> String),
        ("df012-fields", wide_table_text as fn(usize) -> String),
    ] {
        let (found_small, small) = df012_steps(&make(2_000), &format!("{label}-2000"));
        let (found_large, large) = df012_steps(&make(4_000), &format!("{label}-4000"));
        // The names that the file adds on purpose are the only pairs.
        assert_eq!(found_small, found_large, "{label}");
        assert!(found_large >= 1, "{label}: no finding");
        assert!(small > 0, "{label}: no work counted");
        assert!(
            large <= small * 5 / 2,
            "{label}: {small} steps at 2,000 and {large} at 4,000: a quadratic path"
        );
    }
}
