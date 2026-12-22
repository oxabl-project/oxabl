//! The `.df` rules about tables and indexes.
//!
//! DF007 `invalid-index-definition`: each index shape that OpenEdge 12.8.9
//! refused is reported at the field name, and the two shapes that it loads
//! (X03, X08, X12, X15) are silent. DF008 `redundant-index`, DF009
//! `table-without-unique-index` and DF010 `duplicate-dump-name` are design
//! rules of the `schema` group. The snippet ids are those of the OpenEdge runs
//! in the module docs of the rules.

use oxabl_common::{Diagnostic, Severity};
use oxabl_lint::{DF007, DF008, DF009, DF010, SchemaObject};

use super::df_engine::{at, lint};

const LOB: &str = "  LOB-AREA \"Schema Area\"\n  LOB-BYTES 104857600\n  LOB-SIZE 100M\n";

fn field(name: &str, data_type: &str, extra: &str) -> String {
    format!("ADD FIELD \"{name}\" OF \"t\" AS {data_type}\n{extra}  POSITION 2\n  ORDER 10\n\n")
}

fn index(name: &str, body: &str) -> String {
    format!("ADD INDEX \"{name}\" ON \"t\"\n{body}\n")
}

fn index_field(name: &str, flags: &str) -> String {
    format!("  INDEX-FIELD \"{name}\" ASCENDING{flags}\n")
}

/// A table `t` with `fields` and `indexes`.
fn table(fields: &str, indexes: &str) -> String {
    format!("ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n{fields}{indexes}.\n")
}

fn fields<'a>(found: &'a [Diagnostic], code: &'static str) -> Vec<&'a Diagnostic> {
    found.iter().filter(|d| d.code.0 == code).collect()
}

/// The text at the place of every finding of `code`.
fn reported(code: &'static str, text: &str) -> Vec<String> {
    lint(&[], text)
        .iter()
        .filter(|d| d.code.0 == code)
        .map(|d| at(text, d).to_string())
        .collect()
}

// ---------------------------------------------------------------------------
// DF007

#[test]
fn a_blob_or_clob_index_field_is_reported_at_the_field() {
    // X01, X02
    let blob = table(&field("b", "blob", LOB), &index("x", &index_field("b", "")));
    let found = lint(&[], &blob);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Error);
    assert_eq!(at(&blob, found[0]), "\"b\"");
    assert!(found[0].help.as_deref().unwrap().contains("10889"));

    let clob = table(
        &field(
            "cl",
            "clob",
            &format!(
                "{LOB}  CLOB-CODEPAGE \"ISO8859-1\"\n  CLOB-COLLATION \"BASIC\"\n  CLOB-TYPE 2\n"
            ),
        ),
        &index("x", &index_field("cl", "")),
    );
    assert_eq!(reported(DF007, &clob), ["\"cl\""]);
}

#[test]
fn a_missing_index_field_is_reported_at_the_field() {
    // X04
    let text = table(
        &field("i", "integer", ""),
        &index("x", &index_field("nosuch", "")),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"nosuch\"");
    assert!(found[0].message.contains("nosuch"), "{}", found[0].message);
    assert!(
        found[0]
            .help
            .as_deref()
            .unwrap()
            .contains("Cannot find field")
    );
}

#[test]
fn an_index_field_with_an_empty_name_is_reported_with_its_own_message() {
    // X17: OpenEdge refuses an empty field name (7129).
    let text = table(
        &field("i", "integer", ""),
        &index("x", &index_field("", "")),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"\"");
    assert!(
        found[0].message.contains("empty name"),
        "{}",
        found[0].message
    );
    assert!(!found[0].message.contains("``"), "{}", found[0].message);
    assert!(found[0].help.as_deref().unwrap().contains("7129"));
}

#[test]
fn a_word_index_on_a_clob_is_reported() {
    // X16: a WORD index does not make a CLOB indexable.
    let text = table(
        &field(
            "cl",
            "clob",
            &format!(
                "{LOB}  CLOB-CODEPAGE \"ISO8859-1\"\n  CLOB-COLLATION \"BASIC\"\n  CLOB-TYPE 2\n"
            ),
        ),
        &index("x", &format!("  WORD\n{}", index_field("cl", ""))),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"cl\"");
    assert!(found[0].help.as_deref().unwrap().contains("10889"));
}

#[test]
fn a_word_index_with_two_components_is_reported_at_the_second() {
    // X05
    let text = table(
        &format!(
            "{}{}",
            field("c", "character", ""),
            field("d", "character", "")
        ),
        &index(
            "x",
            &format!("  WORD\n{}{}", index_field("c", ""), index_field("d", "")),
        ),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"d\"");
    assert!(found[0].help.as_deref().unwrap().contains("5394"));
}

#[test]
fn an_array_index_field_is_reported() {
    // X06
    let text = table(
        &field("a", "character", "  EXTENT 3\n  FORMAT \"x(30)\"\n"),
        &index("x", &index_field("a", "")),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"a\"");
    assert!(found[0].help.as_deref().unwrap().contains("370"));
}

#[test]
fn a_unique_word_index_is_reported() {
    // X07
    let text = table(
        &field("c", "character", ""),
        &index("x", &format!("  UNIQUE\n  WORD\n{}", index_field("c", ""))),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"c\"");
    assert!(found[0].help.as_deref().unwrap().contains("5395"));
}

#[test]
fn an_abbreviated_field_that_is_not_last_is_reported() {
    // X14
    let text = table(
        &format!(
            "{}{}",
            field("c", "character", ""),
            field("i", "integer", "")
        ),
        &index(
            "x",
            &format!(
                "{}{}",
                index_field("c", " ABBREVIATED"),
                index_field("i", "")
            ),
        ),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"c\"");
    assert!(found[0].help.as_deref().unwrap().contains("362"));
}

#[test]
fn an_abbreviated_non_character_field_is_reported() {
    // X09
    let text = table(
        &field("i", "integer", ""),
        &index("x", &index_field("i", " ABBREVIATED")),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"i\"");
}

#[test]
fn seventeen_index_fields_are_reported_at_the_seventeenth() {
    // X10
    let mut fields_text = String::new();
    let mut index_text = String::new();
    for at in 1..=17 {
        fields_text.push_str(&field(&format!("f{at}"), "integer", ""));
        index_text.push_str(&index_field(&format!("f{at}"), ""));
    }
    let text = table(&fields_text, &index("x", &index_text));
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"f17\"");
    assert!(found[0].help.as_deref().unwrap().contains("454"));
}

#[test]
fn an_index_with_no_index_field_is_reported_at_its_name() {
    // X11
    let text = table(&field("i", "integer", ""), &index("x", ""));
    let found = lint(&[], &text);
    let found = fields(&found, DF007);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(&text, found[0]), "\"x\"");
    assert!(found[0].help.as_deref().unwrap().contains("8176"));
}

#[test]
fn the_index_shapes_that_openedge_loads_are_silent() {
    // X03: a WORD index on an integer loads. X08: the same field twice loads.
    // X12: a WORD index on a character. X13: a datetime-tz field. X15: a WORD
    // index on a character array field.
    let word_integer = table(
        &field("i", "integer", ""),
        &index("x", &format!("  WORD\n{}", index_field("i", ""))),
    );
    assert!(reported(DF007, &word_integer).is_empty(), "X03");
    let twice = table(
        &field("c", "character", ""),
        &index(
            "x",
            &format!("{}{}", index_field("c", ""), index_field("c", "")),
        ),
    );
    assert!(reported(DF007, &twice).is_empty(), "X08");
    let word_character = table(
        &field("c", "character", ""),
        &index("x", &format!("  WORD\n{}", index_field("c", ""))),
    );
    assert!(reported(DF007, &word_character).is_empty(), "X12");
    let word_array = table(
        &field("a", "character", "  EXTENT 5\n  FORMAT \"x(30)\"\n"),
        &index("x", &format!("  WORD\n{}", index_field("a", ""))),
    );
    assert!(reported(DF007, &word_array).is_empty(), "X15");
    let datetime_tz = table(
        &field("dtz", "datetime-tz", ""),
        &index("x", &index_field("dtz", "")),
    );
    assert!(reported(DF007, &datetime_tz).is_empty(), "X13");
}

#[test]
fn an_index_that_an_update_of_an_earlier_table_names_is_not_judged() {
    let base = table(&field("b", "blob", LOB), &index("x", &index_field("b", "")));
    let delta = "UPDATE INDEX \"x\" ON \"t\"\n  INACTIVE\n";
    assert_eq!(reported(DF007, &base), ["\"b\""]);
    let found = lint(&[&base], delta);
    assert!(fields(&found, DF007).is_empty(), "{found:?}");
}

#[test]
fn an_index_that_the_file_renames_gives_no_finding() {
    let base = table(&field("b", "blob", LOB), &index("x", &index_field("b", "")));
    let base = base.strip_suffix(".\n").unwrap();
    let text = format!("{base}\nRENAME INDEX \"x\" TO \"y\" ON \"t\"\n.\n");
    assert!(reported(DF007, &text).is_empty());
}

// ---------------------------------------------------------------------------
// DF008

/// Two indexes after a primary index on a field of its own: the first index of
/// a table is primary, and a primary index is never redundant.
fn two_indexes(first: &str, second: &str) -> String {
    table(
        &format!(
            "{}{}{}",
            field("a", "character", ""),
            field("b", "character", ""),
            field("pk", "character", "")
        ),
        &format!("{}{first}{second}", index("ix-pk", &index_field("pk", ""))),
    )
}

#[test]
fn a_prefix_index_is_reported_at_its_name() {
    let text = two_indexes(
        &index("ix-a", &index_field("a", "")),
        &index(
            "ix-ab",
            &format!("{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF008);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Warning);
    assert_eq!(at(&text, found[0]), "\"ix-a\"");
    assert!(found[0].message.contains("ix-ab"), "{}", found[0].message);
}

#[test]
fn a_unique_prefix_is_not_redundant() {
    let text = two_indexes(
        &index("ix-a", &format!("  UNIQUE\n{}", index_field("a", ""))),
        &index(
            "ix-ab",
            &format!("  UNIQUE\n{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    assert!(reported(DF008, &text).is_empty());
}

#[test]
fn the_non_unique_of_two_equal_indexes_is_reported() {
    let text = two_indexes(
        &index(
            "ix-unique",
            &format!("  UNIQUE\n{}{}", index_field("a", ""), index_field("b", "")),
        ),
        &index(
            "ix-plain",
            &format!("{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    assert_eq!(reported(DF008, &text), ["\"ix-plain\""]);
}

#[test]
fn the_later_of_two_equal_non_unique_indexes_is_reported() {
    let body = format!("{}{}", index_field("a", ""), index_field("b", ""));
    let text = two_indexes(&index("ix-first", &body), &index("ix-second", &body));
    assert_eq!(reported(DF008, &text), ["\"ix-second\""]);
}

#[test]
fn the_later_of_two_equal_unique_indexes_is_reported() {
    let body = format!("  UNIQUE\n{}{}", index_field("a", ""), index_field("b", ""));
    let text = two_indexes(&index("ix-first", &body), &index("ix-second", &body));
    assert_eq!(reported(DF008, &text), ["\"ix-second\""]);
}

#[test]
fn a_field_in_the_other_direction_is_not_a_prefix() {
    let text = two_indexes(
        &index("ix-a-desc", "  INDEX-FIELD \"a\" DESCENDING\n"),
        &index(
            "ix-ab",
            &format!("{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    assert!(reported(DF008, &text).is_empty());
}

#[test]
fn a_word_inactive_or_primary_index_is_not_reported() {
    let word = two_indexes(
        &index("ix-a", &format!("  WORD\n{}", index_field("a", ""))),
        &index(
            "ix-ab",
            &format!("{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    assert!(reported(DF008, &word).is_empty(), "word");
    let inactive = two_indexes(
        &index("ix-a", &format!("  INACTIVE\n{}", index_field("a", ""))),
        &index(
            "ix-ab",
            &format!("{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    assert!(reported(DF008, &inactive).is_empty(), "inactive");
    let primary = two_indexes(
        &index("ix-a", &format!("  PRIMARY\n{}", index_field("a", ""))),
        &index(
            "ix-ab",
            &format!("{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    assert!(reported(DF008, &primary).is_empty(), "primary");
}

// ---------------------------------------------------------------------------
// DF009

#[test]
fn a_table_with_only_a_non_unique_index_is_reported_at_the_table_name() {
    let text = table(
        &field("a", "character", ""),
        &index("ix-a", &index_field("a", "")),
    );
    let found = lint(&[], &text);
    let found = fields(&found, DF009);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Warning);
    assert_eq!(at(&text, found[0]), "\"t\"");
    assert!(
        found[0].message.contains("no unique index"),
        "{}",
        found[0].message
    );
}

#[test]
fn a_unique_index_of_the_same_file_makes_the_table_silent() {
    let text = table(
        &field("a", "character", ""),
        &index("ix-a", &format!("  UNIQUE\n{}", index_field("a", ""))),
    );
    assert!(reported(DF009, &text).is_empty());
}

#[test]
fn an_inactive_unique_index_does_not_count() {
    let text = table(
        &field("a", "character", ""),
        &index(
            "ix-a",
            &format!("  UNIQUE\n  INACTIVE\n{}", index_field("a", "")),
        ),
    );
    assert_eq!(reported(DF009, &text), ["\"t\""]);
}

#[test]
fn a_unique_index_of_a_delta_makes_the_table_silent() {
    let base = table(&field("a", "character", ""), "");
    let delta = format!(
        "ADD INDEX \"ix-a\" ON \"t\"\n  UNIQUE\n{}\n",
        index_field("a", "")
    );
    let found = lint(&[&base], &delta);
    assert!(fields(&found, DF009).is_empty(), "{found:?}");
}

#[test]
fn a_table_that_no_add_table_declares_is_not_judged() {
    let base = table(&field("a", "character", ""), "");
    let delta = "UPDATE TABLE \"t\"\n  LABEL \"T\"\n";
    let found = lint(&[&base], delta);
    assert!(fields(&found, DF009).is_empty(), "{found:?}");
}

// ---------------------------------------------------------------------------
// DF010

#[test]
fn two_tables_with_one_dump_name_report_the_later() {
    let text = "ADD TABLE \"first\"\n  DUMP-NAME \"same\"\n\n\
                ADD TABLE \"second\"\n  DUMP-NAME \"same\"\n\n.\n";
    let found = lint(&[], text);
    let found = fields(&found, DF010);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Warning);
    assert_eq!(at(text, found[0]), "\"same\"");
    assert!(
        found[0].message.contains("same-------1"),
        "{}",
        found[0].message
    );
}

#[test]
fn the_dump_name_comparison_is_case_sensitive() {
    // D02
    let text = "ADD TABLE \"first\"\n  DUMP-NAME \"Same\"\n\n\
                ADD TABLE \"second\"\n  DUMP-NAME \"same\"\n\n.\n";
    assert!(reported(DF010, text).is_empty());
}

#[test]
fn a_delta_table_with_the_dump_name_of_the_base_is_reported() {
    // D03
    let base = "ADD TABLE \"first\"\n  DUMP-NAME \"x\"\n\n.\n";
    let delta = "UPDATE TABLE \"first\"\n  LABEL \"First\"\n\n\
                  ADD TABLE \"second\"\n  DUMP-NAME \"x\"\n";
    let found = lint(&[base], delta);
    let found = fields(&found, DF010);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"x\"");
    assert!(
        found[0].message.contains("x-------1"),
        "{}",
        found[0].message
    );
}

#[test]
fn two_independent_configured_files_are_two_databases() {
    let base = "ADD TABLE \"first\"\n  DUMP-NAME \"same\"\n\n.\n";
    let independent = "ADD TABLE \"second\"\n  DUMP-NAME \"same\"\n\n.\n";
    let found = lint(&[base], independent);
    assert!(fields(&found, DF010).is_empty(), "{found:?}");
}

#[test]
fn a_table_with_no_dump_name_is_silent() {
    let text = "ADD TABLE \"first\"\n  AREA \"Schema Area\"\n\n\
                ADD TABLE \"second\"\n  AREA \"Schema Area\"\n\n.\n";
    assert!(reported(DF010, text).is_empty());
}

#[test]
fn an_update_that_sets_the_dump_name_is_judged_at_the_update() {
    let base = "ADD TABLE \"first\"\n  DUMP-NAME \"same\"\n\n\
                ADD TABLE \"second\"\n  AREA \"Schema Area\"\n\n.\n";
    let delta = "UPDATE TABLE \"second\"\n  DUMP-NAME \"same\"\n";
    let found = lint(&[base], delta);
    let found = fields(&found, DF010);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"same\"");
}

#[test]
fn a_table_that_the_file_renames_is_not_judged() {
    let text = "ADD TABLE \"first\"\n  DUMP-NAME \"same\"\n\n\
                ADD TABLE \"second\"\n  DUMP-NAME \"same\"\n\n\
                RENAME TABLE \"second\" TO \"third\"\n\n.\n";
    assert!(reported(DF010, text).is_empty());
}

// A control for the test helpers: every rule leaves an ordinary table alone.
#[test]
fn an_ordinary_schema_has_no_finding_of_these_rules() {
    let text = table(
        &format!(
            "{}{}",
            field("name", "character", ""),
            field("city", "character", "")
        ),
        &index(
            "by-name-city",
            &format!(
                "  UNIQUE\n{}{}",
                index_field("name", ""),
                index_field("city", "")
            ),
        ),
    );
    let found = lint(&[], &text);
    for code in [DF007, DF008, DF009, DF010] {
        assert!(fields(&found, code).is_empty(), "{code}: {found:?}");
    }
}

/// What a workspace pass says about the index `ix-a`: the answer of
/// `SchemaUses::index_chosen`, with the names it was asked about checked.
struct Chosen(Option<bool>);

impl oxabl_lint::SchemaUses for Chosen {
    fn breaking_uses(
        &self,
        _: Option<&str>,
        _: &SchemaObject<'_>,
        _: usize,
    ) -> (Vec<String>, usize) {
        (Vec::new(), 0)
    }

    fn index_chosen(&self, _: Option<&str>, table: &str, index: &str) -> Option<bool> {
        assert_eq!((table, index), ("t", "ix-a"));
        self.0
    }
}

fn df008_message(chosen: Option<Option<bool>>) -> String {
    use oxabl_lint::{DfInput, Registry};

    let text = two_indexes(
        &index("ix-a", &index_field("a", "")),
        &index(
            "ix-ab",
            &format!("{}{}", index_field("a", ""), index_field("b", "")),
        ),
    );
    let fixture = super::df_engine::fixture(&[], &text);
    let uses = chosen.map(Chosen);
    let input = DfInput {
        uses: uses
            .as_ref()
            .map(|uses| uses as &dyn oxabl_lint::SchemaUses),
        ..fixture.input()
    };
    let found = Registry::builtin().run_df(&input, &super::df_engine::schema_group_on());
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF008).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    found[0].message.clone()
}

#[test]
fn a_redundant_index_says_what_the_searches_of_the_workspace_do_with_it() {
    let plain = "index `ix-a` is redundant: index `ix-ab` starts with the same fields, so \
                 `ix-a` adds no access path";
    // No pass, or a pass that cannot tell: the plain message.
    assert_eq!(df008_message(None), plain);
    assert_eq!(df008_message(Some(None)), plain);
    assert_eq!(
        df008_message(Some(Some(false))),
        format!("{plain}, and no search of the workspace chooses it")
    );
    assert_eq!(
        df008_message(Some(Some(true))),
        format!(
            "{plain}; a search of the workspace chooses it, so check the access before you drop it"
        )
    );
}
