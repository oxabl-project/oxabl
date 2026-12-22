//! DF001 `reserved-schema-name`: each name that OpenEdge refuses to load is
//! reported at its quoted name, and the names it loads give no finding. The
//! snippet ids are those of the OpenEdge runs in the module doc of the rule.

use oxabl_common::Severity;
use oxabl_lint::DF001;

use super::df_engine::{at, lint};

/// A `.df` that adds one table `t` with one integer field `f` and the index
/// `x` on it, then `directive`.
fn with(directive: &str) -> String {
    format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n\
         ADD FIELD \"f\" OF \"t\" AS integer\n  POSITION 2\n\n\
         ADD INDEX \"x\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n\n\
         {directive}\n\n.\n"
    )
}

/// The texts at the places of the DF001 findings of `text`.
fn reported(text: &str) -> Vec<String> {
    lint(&[], text)
        .iter()
        .filter(|d| d.code.0 == DF001)
        .map(|d| at(text, d).to_string())
        .collect()
}

/// A name of `length` characters.
fn long(length: usize) -> String {
    "a".repeat(length)
}

#[test]
fn a_reserved_table_name_is_reported_at_the_name() {
    // N01
    let text = "ADD TABLE \"for\"\n  AREA \"Schema Area\"\n\n.\n";
    // DF009 also fires on a table with no unique index; this test is about
    // the name.
    let found: Vec<_> = lint(&[], text)
        .into_iter()
        .filter(|diagnostic| diagnostic.code.0 == DF001)
        .collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].code.0, DF001);
    assert_eq!(found[0].severity, Severity::Error);
    assert_eq!(at(text, &found[0]), "\"for\"");
    assert!(found[0].message.contains("`for`"), "{}", found[0].message);
    assert!(found[0].message.contains("table"));
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("OpenEdge keywords can not be object names."));
}

#[test]
fn an_abbreviation_of_a_keyword_is_reported() {
    // N02
    assert_eq!(reported("ADD TABLE \"defi\"\n\n.\n"), ["\"defi\""]);
}

#[test]
fn a_reserved_field_index_and_sequence_name_is_reported() {
    // N04, N05, N06
    assert_eq!(
        reported(&with(
            "ADD FIELD \"each\" OF \"t\" AS integer\n  POSITION 3"
        )),
        ["\"each\""]
    );
    assert_eq!(
        reported(&with(
            "ADD INDEX \"for\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING"
        )),
        ["\"for\""]
    );
    assert_eq!(
        reported(&with("ADD SEQUENCE \"for\"\n  INITIAL 0")),
        ["\"for\""]
    );
}

#[test]
fn the_message_has_the_right_article_for_each_kind_of_object() {
    let message = |directive: &str, name: &str| {
        let text = with(directive);
        lint(&[], &text)
            .into_iter()
            .find(|d| d.code.0 == DF001 && at(&text, d) == format!("\"{name}\""))
            .map(|d| d.message)
            .unwrap_or_default()
    };
    let index = message(
        "ADD INDEX \"for\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING",
        "for",
    );
    assert!(index.contains("cannot name an index"), "{index}");
    let long_index = message(
        &format!(
            "ADD INDEX \"{}\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING",
            long(33)
        ),
        &long(33),
    );
    assert!(
        long_index.contains("an index name has at most"),
        "{long_index}"
    );
    let field = message(
        "ADD FIELD \"each\" OF \"t\" AS integer\n  POSITION 3",
        "each",
    );
    assert!(field.contains("cannot name a field"), "{field}");
    let sequence = message("ADD SEQUENCE \"for\"\n  INITIAL 0", "for");
    assert!(sequence.contains("cannot name a sequence"), "{sequence}");
    let first = message(
        "ADD INDEX \"1x\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING",
        "1x",
    );
    assert!(first.starts_with("an index name starts"), "{first}");
}

#[test]
fn a_table_name_that_is_too_long_or_has_a_bad_character_is_reported() {
    // N08, N09, N10, N11, N14
    let too_long = format!("ADD TABLE \"{}\"\n\n.\n", long(33));
    assert_eq!(reported(&too_long), [format!("\"{}\"", long(33))]);
    assert_eq!(reported("ADD TABLE \"1abc\"\n\n.\n"), ["\"1abc\""]);
    assert_eq!(reported("ADD TABLE \"a.b\"\n\n.\n"), ["\"a.b\""]);
    assert_eq!(reported("ADD TABLE \"a b\"\n\n.\n"), ["\"a b\""]);
    assert_eq!(reported("ADD TABLE \"größe\"\n\n.\n"), ["\"größe\""]);
}

#[test]
fn a_field_index_and_sequence_name_that_is_too_long_or_has_a_bad_character_is_reported() {
    // N18a-c, N19a-c, N20a-c
    let field = |name: &str| format!("ADD FIELD \"{name}\" OF \"t\" AS integer\n  POSITION 3");
    let index =
        |name: &str| format!("ADD INDEX \"{name}\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING");
    let sequence = |name: &str| format!("ADD SEQUENCE \"{name}\"\n  INITIAL 0");
    let wide = long(33);
    for name in [wide.as_str(), "1f", "a.b"] {
        let quoted = [format!("\"{name}\"")];
        assert_eq!(reported(&with(&field(name))), quoted, "field {name}");
        assert_eq!(reported(&with(&index(name))), quoted, "index {name}");
        assert_eq!(reported(&with(&sequence(name))), quoted, "sequence {name}");
    }
    assert_eq!(reported(&with(&index("a b"))), ["\"a b\""]);
}

#[test]
fn an_empty_table_name_is_reported() {
    // N21
    assert_eq!(reported("ADD TABLE \"\"\n\n.\n"), ["\"\""]);
}

#[test]
fn a_rename_to_a_reserved_name_is_reported_at_the_new_name() {
    // N16, N17
    assert_eq!(
        reported(&with("RENAME TABLE \"t\" TO \"for\"")),
        ["\"for\""]
    );
    assert_eq!(
        reported(&with("RENAME FIELD \"f\" OF \"t\" TO \"each\"")),
        ["\"each\""]
    );
}

#[test]
fn the_names_that_openedge_loads_give_no_finding() {
    // N03, N07, N12, N13, N15
    for name in ["each2", "_mine", "a#$%&-_", long(32).as_str()] {
        let text = format!("ADD TABLE \"{name}\"\n\n.\n");
        assert!(reported(&text).is_empty(), "{name}");
    }
    assert!(
        reported(&with(
            "ADD FIELD \"date\" OF \"t\" AS integer\n  POSITION 3"
        ))
        .is_empty(),
        "date is an unreserved keyword"
    );
}

#[test]
fn a_name_is_read_with_each_doubled_quote_as_one_quote() {
    let text = "ADD TABLE \"a\"\"b\"\n\n.\n";
    assert_eq!(reported(text), ["\"a\"\"b\""]);
    let found = lint(&[], text);
    assert!(found[0].message.contains("a\"b"), "{}", found[0].message);
}

#[test]
fn a_change_of_an_existing_object_is_not_judged() {
    let text = with("UPDATE TABLE \"t\"\n  AREA \"other\"\n\nDROP INDEX \"x\" ON \"t\"");
    assert!(reported(&text).is_empty());
}

#[test]
fn a_case_that_no_openedge_run_decides_gives_no_finding() {
    // No row of the case table names these: the rule stays silent.
    let blank_field = with("ADD FIELD \"\" OF \"t\" AS integer\n  POSITION 3");
    assert!(reported(&blank_field).is_empty());
    let to_index = with("RENAME INDEX \"x\" TO \"for\" ON \"t\"");
    assert!(reported(&to_index).is_empty());
    let to_sequence = with("ADD SEQUENCE \"s\"\n  INITIAL 0\n\nRENAME SEQUENCE \"s\" TO \"for\"");
    assert!(reported(&to_sequence).is_empty());
    let to_bad_table = with("RENAME TABLE \"t\" TO \"a.b\"");
    assert!(reported(&to_bad_table).is_empty());
}

#[test]
fn a_sequence_finding_does_not_quote_the_misleading_message() {
    let text = format!("ADD SEQUENCE \"{}\"\n  INITIAL 0\n\n.\n", long(33));
    let found = lint(&[], &text);
    assert_eq!(found.len(), 1);
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("does not name the cause"), "{help}");
    assert!(
        help.contains("(1700)"),
        "the rule is the one that a table gets: {help}"
    );
}

#[test]
fn the_rule_is_on_by_default_and_a_project_can_turn_it_off() {
    use oxabl_common::LintSeverityMap;
    use oxabl_lint::Registry;

    let text = "ADD TABLE \"for\"\n\n.\n";
    let fixture = super::df_engine::fixture(&[], text);
    let registry = Registry::builtin();
    let on = registry.run_df(&fixture.input(), &LintSeverityMap::new());
    assert_eq!(on.len(), 1);
    let mut off = LintSeverityMap::new();
    off.set("DF001", None);
    assert!(registry.run_df(&fixture.input(), &off).is_empty());
    let mut by_name = LintSeverityMap::new();
    by_name.set("reserved-schema-name", Some(Severity::Warning));
    assert_eq!(
        registry.run_df(&fixture.input(), &by_name)[0].severity,
        Severity::Warning
    );
}

// DF012 `name-shadows-abbreviation`: a name that is a prefix of another name of
// its table or database, when a directive of the file adds or renames one of
// them. The ids are those of the OpenEdge runs in the module doc of the rule.

mod df012 {
    use oxabl_common::{Diagnostic, LintSeverityMap};
    use oxabl_lint::{DF012, DfInput, Registry, SchemaObject, SchemaUses};

    use super::super::df_engine::{at, fixture, lint, schema_group_on};

    const BASE: &str = "\
ADD TABLE \"customer\"
  AREA \"Schema Area\"

ADD FIELD \"CustNum\" OF \"customer\" AS integer
  POSITION 2

ADD FIELD \"CustName\" OF \"customer\" AS character
  POSITION 3

.
";

    /// The DF012 findings of `text` read after the files `earlier`.
    fn found(earlier: &[&str], text: &str) -> Vec<Diagnostic> {
        lint(earlier, text)
            .into_iter()
            .filter(|d| d.code.0 == DF012)
            .collect()
    }

    fn places(earlier: &[&str], text: &str) -> Vec<String> {
        found(earlier, text)
            .iter()
            .map(|d| at(text, d).to_string())
            .collect()
    }

    #[test]
    fn two_fields_of_one_table_that_the_file_adds_are_reported_on_the_shorter_name() {
        // NS01.
        let text = "\
ADD TABLE \"customer\"
  AREA \"Schema Area\"

ADD FIELD \"CustName\" OF \"customer\" AS character
  POSITION 2

ADD FIELD \"CustNa\" OF \"customer\" AS character
  POSITION 3

.
";
        let diags = found(&[], text);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(at(text, &diags[0]), "\"CustNa\"");
        let m = &diags[0].message;
        assert!(m.contains("`CustNa`") && m.contains("`CustName`"), "{m}");
        assert!(m.contains("table `customer`"), "{m}");
        assert!(m.contains("now means `CustNa`"), "{m}");
        assert!(m.contains("no longer compiles"), "{m}");
        assert_eq!(diags[0].severity, oxabl_common::Severity::Warning);
    }

    #[test]
    fn two_tables_of_one_database_are_reported_on_the_shorter_name() {
        // NS02.
        let text = "\
ADD TABLE \"customer\"
  AREA \"Schema Area\"

ADD TABLE \"cust\"
  AREA \"Schema Area\"

.
";
        let diags = found(&[], text);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(at(text, &diags[0]), "\"cust\"");
        assert!(
            diags[0]
                .message
                .contains("the table `cust` is a prefix of the table `customer`")
        );
    }

    #[test]
    fn a_delta_that_adds_the_shorter_name_is_reported_in_the_delta() {
        // NS03, AB11, AB12.
        let delta = "\
ADD FIELD \"CustNa\" OF \"customer\" AS character
  POSITION 4

.
";
        assert_eq!(places(&[BASE], delta), ["\"CustNa\""]);
        // A delta that adds a table reads the tables of the files before it
        // only when it changes one of them, so it is the fold that decides.
        let both = "\
ADD TABLE \"cust\"
  AREA \"Schema Area\"

UPDATE TABLE \"customer\"
  LABEL \"c\"

.
";
        assert_eq!(places(&[BASE], both), ["\"cust\""]);
    }

    #[test]
    fn a_delta_that_adds_the_longer_name_is_reported_on_it() {
        let base = "\
ADD TABLE \"customer\"
  AREA \"Schema Area\"

ADD FIELD \"CustNa\" OF \"customer\" AS character
  POSITION 2

.
";
        let delta = "\
ADD FIELD \"CustName\" OF \"customer\" AS character
  POSITION 3

.
";
        let diags = found(&[base], delta);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(at(delta, &diags[0]), "\"CustName\"");
        assert!(
            diags[0]
                .message
                .contains("begins with the name of the field `CustNa`")
        );
    }

    #[test]
    fn a_pair_that_only_earlier_files_make_is_not_judged() {
        let base = "\
ADD TABLE \"customer\"
  AREA \"Schema Area\"

ADD FIELD \"CustName\" OF \"customer\" AS character
  POSITION 2

ADD FIELD \"CustNa\" OF \"customer\" AS character
  POSITION 3

.
";
        let unrelated = "ADD FIELD \"Region\" OF \"customer\" AS character\n  POSITION 4\n\n.\n";
        assert!(found(&[base], unrelated).is_empty());
        // A change of the field is not an add or a rename.
        let update = "UPDATE FIELD \"CustNa\" OF \"customer\"\n  LABEL \"x\"\n\n.\n";
        assert!(found(&[base], update).is_empty());
    }

    #[test]
    fn a_name_that_a_later_directive_renames_is_judged_after_the_rename() {
        let renamed_away = "\
ADD FIELD \"CustNa\" OF \"customer\" AS character
  POSITION 4

RENAME FIELD \"CustNa\" OF \"customer\" TO \"Zed\"

.
";
        assert!(found(&[BASE], renamed_away).is_empty());
        let renamed_to = "\
ADD FIELD \"Zed\" OF \"customer\" AS character
  POSITION 4

RENAME FIELD \"Zed\" OF \"customer\" TO \"CustNa\"

.
";
        assert_eq!(places(&[BASE], renamed_to), ["\"CustNa\""]);
    }

    #[test]
    fn the_comparison_folds_case_and_needs_a_proper_prefix() {
        let delta = "ADD FIELD \"custna\" OF \"customer\" AS character\n  POSITION 4\n\n.\n";
        assert_eq!(places(&[BASE], delta), ["\"custna\""]);
        // Neither is a prefix of the other, or the names are equal in length.
        for name in ["CustNom", "Cust", "Region"] {
            let text =
                format!("ADD FIELD \"{name}\" OF \"customer\" AS character\n  POSITION 4\n\n.\n");
            let hits = places(&[BASE], &text);
            // `Cust` is a prefix of both names: it is reported, the other two are not.
            assert_eq!(hits.is_empty(), name != "Cust", "{name}: {hits:?}");
        }
    }

    #[test]
    fn two_independent_files_are_two_databases() {
        let other = "ADD TABLE \"cust\"\n  AREA \"Schema Area\"\n\n.\n";
        assert!(found(&[BASE], other).is_empty());
    }

    #[test]
    fn at_most_100_pairs_are_reported_for_a_table() {
        let mut text = String::from("ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n");
        text.push_str("ADD FIELD \"a\" OF \"t\" AS integer\n  POSITION 2\n\n");
        for i in 0..150 {
            text.push_str(&format!(
                "ADD FIELD \"a{i}\" OF \"t\" AS integer\n  POSITION {}\n\n",
                i + 3
            ));
        }
        text.push_str(".\n");
        assert_eq!(found(&[], &text).len(), 100);
    }

    /// A fake that knows the uses of one name.
    struct Fake;

    impl SchemaUses for Fake {
        fn breaking_uses(
            &self,
            database: Option<&str>,
            new: &SchemaObject<'_>,
            limit: usize,
        ) -> (Vec<String>, usize) {
            let field = SchemaObject::Field {
                table: "customer",
                name: "CustNa",
            };
            assert_eq!((database, *new, limit), (None, field, 3));
            (vec!["a.p:12".to_string(), "b.p:7".to_string()], 2)
        }

        fn index_chosen(&self, _: Option<&str>, _: &str, _: &str) -> Option<bool> {
            None
        }
    }

    #[test]
    fn the_uses_of_the_workspace_are_in_the_message_when_there_are_some() {
        let delta = "ADD FIELD \"CustNa\" OF \"customer\" AS character\n  POSITION 4\n\n.\n";
        let fixture = fixture(&[BASE], delta);
        let with_uses = DfInput {
            uses: Some(&Fake),
            ..fixture.input()
        };
        let registry = Registry::builtin();
        let hits: Vec<_> = registry
            .run_df(&with_uses, &schema_group_on())
            .into_iter()
            .filter(|d| d.code.0 == DF012)
            .collect();
        assert_eq!(hits.len(), 1);
        assert!(
            hits[0]
                .message
                .ends_with("; 2 uses would break, such as a.p:12, b.p:7"),
            "{}",
            hits[0].message
        );
        // With no pass, the message is the plain one.
        let plain = found(&[BASE], delta);
        assert_eq!(plain.len(), 1);
        assert!(
            !plain[0].message.contains("would break"),
            "{}",
            plain[0].message
        );
    }

    #[test]
    fn the_rule_is_in_the_schema_group_and_off_by_default() {
        let delta = "ADD FIELD \"CustNa\" OF \"customer\" AS character\n  POSITION 4\n\n.\n";
        let fixture = fixture(&[BASE], delta);
        let registry = Registry::builtin();
        let off = registry.run_df(&fixture.input(), &LintSeverityMap::new());
        assert!(off.iter().all(|d| d.code.0 != DF012), "{off:?}");
        let meta = registry.rule("DF012").unwrap().meta();
        assert_eq!(meta.group, "schema");
        assert_eq!(meta.name, "name-shadows-abbreviation");
    }
}
