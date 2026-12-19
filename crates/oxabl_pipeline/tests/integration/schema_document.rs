//! The outline, folds, hover, completions and semantic tokens of one `.df`
//! text, through the public functions of `schema_document`.

use oxabl_common::FileId;
use oxabl_pipeline::schema_document::{
    ANOTHER_FILE, DfCompletionKind, DfSymbol, DfSymbolKind, MAX_LENS_SITES, MAX_OUTLINE_SYMBOLS,
    SchemaObject, completion, folding, hover, lens_sites, object_at, object_places, outline,
    tokens, use_index_name,
};
use oxabl_pipeline::{SemanticKind, SemanticModifiers};
use oxabl_schema::{DfTree, Schema, SchemaLoader, parse_df_tree};

const FILE: FileId = FileId::new(1);

const BASE: &str = r#"ADD TABLE "cust"
  AREA "Data"
  VALEXP "cust-num > 0"
  VALMSG "A customer number is positive"

ADD FIELD "cust-num" OF "cust" AS integer
  FORMAT ">>>9"
  VALEXP "cust-num < 100"
  VALMSG "Under one hundred"
  ORDER 10

ADD FIELD "name" OF "cust" AS character
  FORMAT "x(20)"
  ORDER 20

ADD INDEX "by-num" ON "cust"
  AREA "Index"
  UNIQUE
  PRIMARY
  INDEX-FIELD "cust-num" ASCENDING
  INDEX-FIELD "name" DESCENDING

ADD SEQUENCE "next-cust"
  INITIAL 1
  INCREMENT 2
  CYCLE-ON-LIMIT no
  MIN-VAL 1
  MAX-VAL ?

.
PSC
cpstream=UTF-8
.
0000000100
"#;

const DELTA: &str = r#"UPDATE FIELD "name" OF "cust"
  FORMAT "x(30)"

ADD FIELD "late" OF "cust" AS logical
  ORDER 30

ADD INDEX "by-late" ON "cust"
  INDEX-FIELD "late" ASCENDING

RENAME FIELD "name" OF "cust" TO "title"

DROP SEQUENCE "next-cust"

UPDATE PRIMARY INDEX "by-num" ON "cust"

ADD TABLE "ledger"
  AREA "Data"
"#;

fn tree(text: &str) -> DfTree {
    parse_df_tree(text, FILE)
}

fn schema_of(text: &str) -> Schema {
    SchemaLoader::load_file_after(text, FILE, Schema::empty()).folded
}

/// The fold of `base` and then `delta`, a file that changes what `base` declares.
fn schema_after(base: &str, delta: &str) -> Schema {
    SchemaLoader::load_file_after(delta, FileId::new(2), schema_of(base)).folded
}

/// The byte offset of the `n`th (from 0) occurrence of `needle`.
#[track_caller]
fn at(text: &str, needle: &str, n: usize) -> u32 {
    text.match_indices(needle)
        .nth(n)
        .unwrap_or_else(|| panic!("no occurrence {n} of {needle:?}"))
        .0 as u32
}

fn names(symbols: &[DfSymbol]) -> Vec<&str> {
    symbols.iter().map(|s| s.name.as_str()).collect()
}

#[test]
fn the_outline_has_tables_with_their_fields_and_indexes_and_the_sequences() {
    let outline = outline(&tree(BASE));
    assert_eq!(names(&outline), ["cust", "next-cust"]);
    let table = &outline[0];
    assert_eq!(table.kind, DfSymbolKind::Table);
    assert_eq!(names(&table.children), ["cust-num", "name", "by-num"]);
    assert_eq!(table.children[0].kind, DfSymbolKind::Field);
    assert_eq!(table.children[0].detail.as_deref(), Some("integer"));
    assert_eq!(table.children[1].detail.as_deref(), Some("character"));
    assert_eq!(table.children[2].kind, DfSymbolKind::Index);
    assert_eq!(table.children[2].detail.as_deref(), Some("unique, primary"));
    assert_eq!(outline[1].kind, DfSymbolKind::Sequence);
    assert!(outline[1].children.is_empty());
}

#[test]
fn an_entry_covers_its_name_and_a_table_covers_its_children() {
    let text = BASE;
    let outline = outline(&tree(text));
    let table = &outline[0];
    let name = &text[table.selection.start as usize..table.selection.end as usize];
    assert_eq!(name, "\"cust\"");
    for symbol in std::iter::once(table)
        .chain(&table.children)
        .chain(&outline[1..])
    {
        assert!(
            symbol.range.start <= symbol.selection.start
                && symbol.selection.end <= symbol.range.end,
            "{} holds its name",
            symbol.name
        );
    }
    for child in &table.children {
        assert!(
            table.range.start <= child.range.start && child.range.end <= table.range.end,
            "the table holds {}",
            child.name
        );
    }
    // The table does not run over the next top-level entry.
    assert!(table.range.end <= outline[1].range.start);
}

#[test]
fn a_field_of_a_table_of_another_file_sits_under_a_container_for_that_table() {
    let outline = outline(&tree(DELTA));
    assert_eq!(
        names(&outline),
        [
            "UPDATE FIELD cust.name",
            "cust",
            "RENAME FIELD cust.name TO title",
            "DROP SEQUENCE next-cust",
            "UPDATE PRIMARY INDEX cust.by-num",
            "ledger"
        ]
    );
    let container = &outline[1];
    assert_eq!(container.kind, DfSymbolKind::Container);
    assert_eq!(container.detail.as_deref(), Some(ANOTHER_FILE));
    assert_eq!(names(&container.children), ["late", "by-late"]);
    assert_eq!(outline[0].kind, DfSymbolKind::Directive);
    assert_eq!(outline[5].kind, DfSymbolKind::Table);
    assert!(outline[5].children.is_empty());
}

#[test]
fn a_rename_names_the_table_and_the_new_name_in_the_place_each_object_puts_them() {
    let text = "RENAME INDEX \"a\" TO \"b\" ON \"t\"\n\n\
                RENAME FIELD \"f\" OF \"t\" TO \"g\"\n\n\
                RENAME TABLE \"t\" TO \"u\"\n\n\
                RENAME FIELD \"f\" OF \"t\"\n\n\
                RENAME INDEX \"a\" TO \"b\"\n";
    assert_eq!(
        names(&outline(&tree(text))),
        [
            "RENAME INDEX t.a TO b",
            "RENAME FIELD t.f TO g",
            "RENAME TABLE t TO u",
            "RENAME FIELD t.f",
            "RENAME INDEX a TO b",
        ]
    );
}

/// A table `t` with `fields` fields, then `tables` more tables with no field.
fn big_schema(fields: usize, tables: usize) -> String {
    let mut text = String::from("ADD TABLE \"t\"\n  AREA \"Data\"\n\n");
    for field in 0..fields {
        text.push_str(&format!("ADD FIELD \"f{field}\" OF \"t\" AS integer\n\n"));
    }
    for table in 0..tables {
        text.push_str(&format!("ADD TABLE \"u{table}\"\n\n"));
    }
    text
}

fn entries(outline: &[DfSymbol]) -> usize {
    outline.iter().map(|symbol| 1 + symbol.children.len()).sum()
}

const LIMIT_REACHED: &str = "outline limit reached";

#[test]
fn an_outline_at_the_limit_keeps_its_children() {
    let outline = outline(&tree(&big_schema(MAX_OUTLINE_SYMBOLS - 1, 0)));
    assert_eq!(entries(&outline), MAX_OUTLINE_SYMBOLS);
    assert_eq!(outline[0].children.len(), MAX_OUTLINE_SYMBOLS - 1);
    assert_eq!(outline[0].detail, None);
}

#[test]
fn an_outline_over_the_limit_has_the_tables_without_their_children_and_says_so() {
    let outline = outline(&tree(&big_schema(MAX_OUTLINE_SYMBOLS, 3)));
    assert_eq!(outline.len(), 4, "the table and the three after it");
    assert!(outline.iter().all(|symbol| symbol.children.is_empty()));
    assert_eq!(outline[0].detail.as_deref(), Some(LIMIT_REACHED));
    assert_eq!(
        outline[1].detail, None,
        "a table with no field lost nothing"
    );
}

#[test]
fn a_container_over_the_limit_keeps_its_own_detail_beside_the_marker() {
    let mut text = String::new();
    for field in 0..MAX_OUTLINE_SYMBOLS {
        text.push_str(&format!(
            "ADD FIELD \"f{field}\" OF \"other\" AS integer\n\n"
        ));
    }
    let outline = outline(&tree(&text));
    assert_eq!(outline.len(), 1);
    assert_eq!(outline[0].kind, DfSymbolKind::Container);
    assert!(outline[0].children.is_empty());
    assert_eq!(
        outline[0].detail.as_deref(),
        Some(format!("{ANOTHER_FILE}, {LIMIT_REACHED}").as_str())
    );
}

#[test]
fn a_top_level_over_the_limit_is_cut_and_its_last_entry_counts_what_it_left_out() {
    let extra = 11;
    let text = big_schema(0, MAX_OUTLINE_SYMBOLS - 1 + extra);
    let outline = outline(&tree(&text));
    assert_eq!(outline.len(), MAX_OUTLINE_SYMBOLS);
    let last = outline.last().unwrap();
    assert_eq!(last.name, LIMIT_REACHED);
    // The entries after the cut: the table `t`, and the tables that did not fit.
    let left_out = 1 + MAX_OUTLINE_SYMBOLS - 1 + extra - (MAX_OUTLINE_SYMBOLS - 1);
    assert_eq!(last.detail, Some(format!("{left_out} more")));
    assert!(last.range.start <= last.selection.start && last.selection.end <= last.range.end);
    // The marker covers the entries that were left out, and no other.
    let covered = &text[last.range.start as usize..last.range.end as usize];
    let first_left_out = MAX_OUTLINE_SYMBOLS - 2;
    let last_left_out = MAX_OUTLINE_SYMBOLS - 2 + extra;
    assert!(
        covered.starts_with(&format!("ADD TABLE \"u{first_left_out}\"")),
        "{covered:?}"
    );
    assert!(
        covered.ends_with(&format!("\"u{last_left_out}\"")),
        "{covered:?}"
    );
}

#[test]
fn a_directive_that_names_nothing_still_has_a_non_empty_name() {
    let outline = outline(&tree("ADD TABLE\n\nADD TABLE \"\"\n  AREA \"a\"\n"));
    assert_eq!(outline.len(), 2);
    assert!(
        outline.iter().all(|symbol| !symbol.name.is_empty()),
        "{outline:?}"
    );
}

#[test]
fn an_annotation_and_text_before_the_first_directive_are_no_symbols() {
    let outline = outline(&tree("@Version(\"1\").\nstray words\nADD TABLE \"t\"\n"));
    assert_eq!(names(&outline), ["t"]);
}

#[test]
fn a_directive_of_several_lines_folds_and_a_one_line_directive_does_not() {
    let text = format!("{BASE}\nDROP TABLE \"x\"\n");
    let spans = folding(&tree(&text));
    let start_of = |needle: &str| at(&text, needle, 0);
    let starts: Vec<u32> = spans.iter().map(|s| s.start).collect();
    assert!(starts.contains(&start_of("ADD TABLE \"cust\"")));
    assert!(starts.contains(&start_of("ADD INDEX \"by-num\"")));
    assert!(starts.contains(&start_of("ADD SEQUENCE")));
    assert!(
        !starts.contains(&start_of("DROP TABLE")),
        "a directive of one line has nothing to fold"
    );
    let trailer = spans
        .iter()
        .find(|s| s.start == at(&text, "\n.\nPSC", 0) + 1);
    assert!(trailer.is_some(), "the footer folds: {spans:?}");
}

fn hover_text(text: &str, schema: &Schema, needle: &str, n: usize, shift: u32) -> Option<String> {
    hover(&tree(text), schema, at(text, needle, n) + shift).map(|h| h.markdown)
}

#[test]
fn a_hover_on_a_table_and_a_field_shows_what_the_schema_says_with_the_validation() {
    let schema = schema_of(BASE);
    let table = hover_text(BASE, &schema, "\"cust\"", 0, 2).unwrap();
    assert!(table.contains("TABLE cust"), "{table}");
    assert!(table.contains("Validation: `cust-num > 0`"), "{table}");
    assert!(
        table.contains("Message: `A customer number is positive`"),
        "{table}"
    );

    let field = hover_text(BASE, &schema, "\"cust-num\"", 0, 2).unwrap();
    assert!(field.contains("FIELD cust.cust-num AS INTEGER"), "{field}");
    assert!(field.contains("Validation: `cust-num < 100`"), "{field}");
    assert!(field.contains("Message: `Under one hundred`"), "{field}");

    // The table name inside a field directive is a table.
    let owner = hover_text(BASE, &schema, "OF \"cust\"", 0, 5).unwrap();
    assert!(owner.contains("TABLE cust"), "{owner}");
}

#[test]
fn a_field_with_no_validation_has_no_validation_line() {
    let schema = schema_of(BASE);
    let name = hover_text(BASE, &schema, "\"name\"", 0, 2).unwrap();
    assert!(name.contains("FIELD cust.name AS CHARACTER"), "{name}");
    assert!(
        !name.contains("Validation:") && !name.contains("Message:"),
        "{name}"
    );
}

#[test]
fn a_hover_on_an_index_and_a_sequence_gives_their_facts() {
    let schema = schema_of(BASE);
    let index = hover_text(BASE, &schema, "\"by-num\"", 0, 2).unwrap();
    assert!(index.contains("INDEX cust.by-num"), "{index}");
    assert!(
        index.contains("Primary") && index.contains("Unique"),
        "{index}"
    );
    assert!(index.contains("`cust-num, name DESC`"), "{index}");
    let sequence = hover_text(BASE, &schema, "\"next-cust\"", 0, 2).unwrap();
    assert!(sequence.contains("SEQUENCE next-cust"), "{sequence}");
    assert!(
        sequence.contains("Increment: `2`") && sequence.contains("Maximum: none"),
        "{sequence}"
    );
}

#[test]
fn a_hover_where_there_is_no_name_or_no_object_gives_nothing() {
    let schema = schema_of(BASE);
    assert!(
        hover_text(BASE, &schema, "FORMAT", 0, 1).is_none(),
        "an attribute"
    );
    assert!(hover_text(BASE, &schema, "AS integer", 0, 0).is_none());
    // A table that the schema does not have.
    let text = "ADD FIELD \"f\" OF \"elsewhere\" AS integer\n";
    assert!(hover_text(text, &Schema::empty(), "\"f\"", 0, 1).is_none());
    assert!(hover_text(text, &Schema::empty(), "\"elsewhere\"", 0, 1).is_none());
}

#[test]
fn a_name_that_the_file_renames_or_drops_has_no_hover() {
    let delta = "RENAME FIELD \"name\" OF \"cust\" TO \"title\"\n\nDROP SEQUENCE \"next-cust\"\n";
    let schema = schema_after(BASE, delta);
    let old = hover_text(delta, &schema, "\"name\"", 0, 2);
    assert!(old.is_none(), "the old name is gone: {old:?}");
    let new = hover_text(delta, &schema, "\"title\"", 0, 2).unwrap();
    assert!(new.contains("FIELD cust.title"), "{new}");
    let dropped = hover_text(delta, &schema, "\"next-cust\"", 0, 2);
    assert!(dropped.is_none(), "the sequence is dropped: {dropped:?}");
    // The table of the changed field is still there.
    let table = hover_text(delta, &schema, "\"cust\"", 0, 2).unwrap();
    assert!(table.contains("TABLE cust"), "{table}");
}

#[test]
fn a_rename_of_an_index_hovers_the_index_on_both_names_and_the_table_on_its_own() {
    let delta = "RENAME INDEX \"by-num\" TO \"by-id\" ON \"cust\"\n";
    let schema = schema_after(BASE, delta);
    // The old name is gone from the schema after the file.
    let old = hover_text(delta, &schema, "\"by-num\"", 0, 2);
    assert!(old.is_none(), "the old name is gone: {old:?}");
    // The new name is an index of the table that comes last, not a table.
    let new = hover_text(delta, &schema, "\"by-id\"", 0, 2).unwrap();
    assert!(new.contains("INDEX cust.by-id"), "{new}");
    let table = hover_text(delta, &schema, "\"cust\"", 0, 2).unwrap();
    assert!(table.contains("TABLE cust"), "{table}");
    assert!(!table.contains("INDEX"), "{table}");
}

#[test]
fn a_delta_that_updates_an_object_of_an_earlier_file_hovers_as_it_is_after_the_file() {
    let delta = "UPDATE FIELD \"name\" OF \"cust\"\n  FORMAT \"x(30)\"\n";
    let schema = schema_after(BASE, delta);
    let field = hover_text(delta, &schema, "\"name\"", 0, 2).unwrap();
    assert!(field.contains("Format: `x(30)`"), "{field}");
}

fn labels(text: &str, marker_at: u32) -> (Vec<String>, Vec<DfCompletionKind>) {
    let answer = completion(&tree(text), marker_at);
    (
        answer.items.iter().map(|i| i.label.clone()).collect(),
        answer.items.iter().map(|i| i.kind).collect(),
    )
}

/// The completions at the `|` of `text`, which is removed.
#[track_caller]
fn at_bar(text: &str) -> (Vec<String>, Vec<DfCompletionKind>) {
    let bar = text.find('|').expect("a bar");
    let clean = text.replace('|', "");
    labels(&clean, bar as u32)
}

#[test]
fn a_new_line_of_a_field_directive_offers_the_attributes_it_does_not_have() {
    let (items, kinds) = at_bar("ADD FIELD \"f\" OF \"t\" AS integer\n  FORMAT \"9\"\n  |");
    assert!(items.contains(&"MANDATORY".to_string()), "{items:?}");
    assert!(items.contains(&"MAX-WIDTH".to_string()));
    assert!(
        !items.contains(&"FORMAT".to_string()),
        "FORMAT is already there"
    );
    assert!(kinds.iter().all(|k| *k == DfCompletionKind::Attribute));
    assert!(!items.iter().any(|i| i.starts_with("ADD")));
}

#[test]
fn the_attributes_follow_the_object_of_the_directive_and_the_word_typed() {
    let (items, _) = at_bar("ADD INDEX \"i\" ON \"t\"\n  UN|");
    assert_eq!(items, ["UNIQUE"]);
    let (items, _) = at_bar("ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"a\"\n  |");
    assert!(
        items.contains(&"INDEX-FIELD".to_string()),
        "an index has many index fields"
    );
    assert!(items.contains(&"PRIMARY".to_string()));
    let (items, _) = at_bar("ADD SEQUENCE \"s\"\n  |");
    assert_eq!(
        items,
        [
            "CYCLE-ON-LIMIT",
            "INCREMENT",
            "INITIAL",
            "MAX-VAL",
            "MIN-VAL"
        ]
    );
    let (items, _) = at_bar("ADD TABLE \"t\"\n  AREA \"a\"\n  |");
    assert!(items.contains(&"DUMP-NAME".to_string()) && !items.contains(&"AREA".to_string()));
}

#[test]
fn a_drop_directive_has_no_attributes() {
    let (items, _) = at_bar("DROP TABLE \"t\"\n  |");
    assert!(items.is_empty(), "{items:?}");
}

#[test]
fn a_line_after_a_blank_line_offers_the_directives() {
    let (items, kinds) = at_bar("ADD TABLE \"t\"\n  AREA \"a\"\n\n|");
    for wanted in [
        "ADD TABLE",
        "ADD FIELD",
        "ADD INDEX",
        "ADD SEQUENCE",
        "UPDATE FIELD",
        "RENAME TABLE",
        "DROP INDEX",
    ] {
        assert!(items.contains(&wanted.to_string()), "{wanted} in {items:?}");
    }
    assert!(kinds.iter().all(|k| *k == DfCompletionKind::Keyword));
    let (items, _) = at_bar("ADD TABLE \"t\"\n\nUPD|");
    assert_eq!(
        items,
        [
            "UPDATE TABLE",
            "UPDATE FIELD",
            "UPDATE INDEX",
            "UPDATE SEQUENCE"
        ]
    );
    let (items, _) = at_bar("|");
    assert!(items.contains(&"ADD TABLE".to_string()), "an empty file");
}

#[test]
fn after_a_directive_word_the_object_words_come() {
    let (items, _) = at_bar("ADD |");
    assert_eq!(items, ["TABLE", "FIELD", "INDEX", "SEQUENCE"]);
    let (items, _) = at_bar("ADD TABLE \"t\"\n\nDROP I|");
    assert_eq!(items, ["INDEX"]);
}

#[test]
fn after_as_the_data_types_come() {
    let (items, kinds) = at_bar("ADD FIELD \"f\" OF \"t\" AS |");
    assert_eq!(items.len(), 15);
    assert!(items.contains(&"integer".to_string()) && items.contains(&"datetime-tz".to_string()));
    assert!(kinds.iter().all(|k| *k == DfCompletionKind::Type));
    let (items, _) = at_bar("ADD FIELD \"f\" OF \"t\" AS da|");
    assert_eq!(items, ["date", "datetime", "datetime-tz"]);
}

#[test]
fn after_area_the_areas_that_the_file_uses_come_once_and_the_one_being_typed_is_left_out() {
    let text = "ADD TABLE \"a\"\n  AREA \"Data\"\n\nADD TABLE \"b\"\n  AREA \"Data\"\n\n\
                ADD INDEX \"i\" ON \"a\"\n  AREA \"Index\"\n\nADD FIELD \"c\" OF \"a\" AS clob\n  LOB-AREA \"Lobs\"\n\n\
                ADD TABLE \"c\"\n  AREA |";
    let (items, kinds) = at_bar(text);
    assert_eq!(items, ["\"Data\"", "\"Index\"", "\"Lobs\""]);
    assert!(kinds.iter().all(|k| *k == DfCompletionKind::Area));
    let (items, _) = at_bar(&text.replace("AREA |", "AREA \"In|\""));
    assert_eq!(
        items,
        ["\"Index\""],
        "the typed quote and letters pick the area"
    );
    let alone = at_bar("ADD TABLE \"c\"\n  AREA \"Wh|");
    assert!(
        alone.0.is_empty(),
        "an area that only this attribute names is not offered"
    );
}

#[test]
fn the_replaced_bytes_are_the_word_typed_with_its_quote() {
    let text = "ADD TABLE \"a\"\n  AREA \"Data\"\n\nADD TABLE \"c\"\n  AREA \"Da";
    let answer = completion(&tree(text), text.len() as u32);
    let replaced = &text[answer.replace.start as usize..answer.replace.end as usize];
    assert_eq!(replaced, "\"Da");
    let text = "ADD FIELD \"f\" OF \"t\" AS da";
    let answer = completion(&tree(text), text.len() as u32);
    assert_eq!(
        &text[answer.replace.start as usize..answer.replace.end as usize],
        "da"
    );
}

#[test]
fn after_encryption_and_cycle_on_limit_yes_and_no_come() {
    let (items, kinds) = at_bar("ADD TABLE \"t\"\n  ENCRYPTION |");
    assert_eq!(items, ["yes", "no"]);
    assert!(kinds.iter().all(|k| *k == DfCompletionKind::Value));
    let (items, _) = at_bar("ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT |");
    assert_eq!(items, ["yes", "no"]);
    let (items, _) = at_bar("ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT n|");
    assert_eq!(items, ["no"]);
}

#[test]
fn a_comment_and_a_string_have_no_completions() {
    for text in [
        "ADD TABLE \"t\"\n  # a comment |",
        "ADD TABLE \"t\"\n  /* a block |*/",
        "ADD TABLE \"t\"\n  DESCRIPTION \"one\n  |two\"",
        "ADD TABLE \"t\"\n  DESCRIPTION \"AS |x\"\n",
    ] {
        let (items, _) = at_bar(text);
        assert!(items.is_empty(), "{text:?}: {items:?}");
    }
}

#[test]
fn an_offset_in_the_middle_of_a_character_gives_an_answer_and_does_not_panic() {
    let text = "ADD TABLE \"größe\"\n  AREA \"Data\"\n  ";
    for offset in 0..=text.len() as u32 + 3 {
        let _ = completion(&tree(text), offset);
    }
}

fn token_texts(text: &str) -> Vec<(String, SemanticKind, bool)> {
    tokens(&tree(text))
        .into_iter()
        .map(|t| {
            (
                text[t.span.start as usize..t.span.end as usize].to_string(),
                t.kind,
                t.modifiers.contains(SemanticModifiers::DECLARATION),
            )
        })
        .collect()
}

#[test]
fn the_names_are_tokens_and_an_add_declares_its_name() {
    use SemanticKind::{DatabaseField, Index, Sequence, Table};
    let tokens = token_texts(BASE);
    let expected = [
        ("cust", Table, true),
        ("cust-num", DatabaseField, true),
        ("cust", Table, false),
        ("name", DatabaseField, true),
        ("cust", Table, false),
        ("by-num", Index, true),
        ("cust", Table, false),
        ("cust-num", DatabaseField, false),
        ("name", DatabaseField, false),
        ("next-cust", Sequence, true),
    ];
    let expected: Vec<_> = expected
        .into_iter()
        .map(|(name, kind, declares)| (name.to_string(), kind, declares))
        .collect();
    assert_eq!(tokens, expected);
}

#[test]
fn an_update_a_rename_and_a_drop_name_their_objects_without_declaring_them() {
    use SemanticKind::{DatabaseField, Table};
    let tokens = token_texts(
        "UPDATE FIELD \"f\" OF \"t\"\n  FORMAT \"x\"\n\nRENAME FIELD \"f\" OF \"t\" TO \"g\"\n\nDROP TABLE \"t\"\n",
    );
    let expected = [
        ("f", DatabaseField),
        ("t", Table),
        ("f", DatabaseField),
        ("t", Table),
        ("g", DatabaseField),
        ("t", Table),
    ];
    let expected: Vec<_> = expected
        .into_iter()
        .map(|(name, kind)| (name.to_string(), kind, false))
        .collect();
    assert_eq!(tokens, expected);
}

#[test]
fn a_rename_of_an_index_names_two_indexes_and_a_table() {
    use SemanticKind::{Index, Table};
    let tokens = token_texts("RENAME INDEX \"a\" TO \"b\" ON \"t\"\n");
    let expected: Vec<_> = [("a", Index), ("b", Index), ("t", Table)]
        .into_iter()
        .map(|(name, kind)| (name.to_string(), kind, false))
        .collect();
    assert_eq!(tokens, expected);
}

#[test]
fn a_name_with_a_doubled_quote_has_one_token_and_an_empty_name_has_none() {
    let tokens = token_texts("ADD TABLE \"a\"\"b\"\n\nADD TABLE \"\"\n\nADD TABLE \"open");
    let names: Vec<&str> = tokens.iter().map(|(n, _, _)| n.as_str()).collect();
    assert_eq!(names, ["a\"\"b", "open"]);
}

#[test]
fn the_tokens_are_sorted_and_do_not_overlap() {
    let text = format!("{BASE}\n{DELTA}");
    let tokens = tokens(&tree(&text));
    assert!(!tokens.is_empty());
    for pair in tokens.windows(2) {
        assert!(pair[0].span.end <= pair[1].span.start, "{pair:?}");
    }
}

#[test]
fn a_line_in_the_footer_has_no_attributes() {
    let (items, _) = at_bar("ADD TABLE \"t\"\n  AREA \"a\"\n.\nPSC\n|");
    assert!(items.is_empty(), "{items:?}");
}

fn table(name: &str) -> SchemaObject {
    SchemaObject::Table {
        table: name.to_string(),
    }
}

fn field(table: &str, name: &str) -> SchemaObject {
    SchemaObject::Field {
        table: table.to_string(),
        field: name.to_string(),
    }
}

fn index(table: &str, name: &str) -> SchemaObject {
    SchemaObject::Index {
        table: table.to_string(),
        index: name.to_string(),
    }
}

fn sequence(name: &str) -> SchemaObject {
    SchemaObject::Sequence {
        sequence: name.to_string(),
    }
}

/// The object at the first byte of the `n`th occurrence of `name` (with its
/// quotes) in `text`.
fn object_named(text: &str, quoted: &str, n: usize) -> Option<SchemaObject> {
    object_at(&tree(text), at(text, quoted, n) + 1)
}

// The forms of the names of a header, one row for each (R-forms): the object
// that each name stands for.
#[test]
fn each_form_of_a_header_names_the_objects_it_places() {
    /// The names of a header: the quoted name, which one, and its object.
    type Names<'a> = &'a [(&'a str, usize, SchemaObject)];
    let rows: &[(&str, Names)] = &[
        ("ADD TABLE \"t\"\n", &[("\"t\"", 0, table("t"))]),
        ("UPDATE TABLE \"t\"\n", &[("\"t\"", 0, table("t"))]),
        ("DROP TABLE \"t\"\n", &[("\"t\"", 0, table("t"))]),
        (
            "RENAME TABLE \"a\" TO \"b\"\n",
            &[("\"a\"", 0, table("a")), ("\"b\"", 0, table("b"))],
        ),
        (
            "ADD FIELD \"f\" OF \"t\" AS integer\n",
            &[("\"f\"", 0, field("t", "f")), ("\"t\"", 0, table("t"))],
        ),
        (
            "UPDATE FIELD \"f\" OF \"t\"\n  FORMAT \"x\"\n",
            &[("\"f\"", 0, field("t", "f")), ("\"t\"", 0, table("t"))],
        ),
        (
            "DROP FIELD \"f\" OF \"t\"\n",
            &[("\"f\"", 0, field("t", "f")), ("\"t\"", 0, table("t"))],
        ),
        (
            "RENAME FIELD \"a\" OF \"t\" TO \"b\"\n",
            &[
                ("\"a\"", 0, field("t", "a")),
                ("\"t\"", 0, table("t")),
                ("\"b\"", 0, field("t", "b")),
            ],
        ),
        (
            "ADD INDEX \"i\" ON \"t\"\n  INDEX-FIELD \"f\" ASCENDING\n",
            &[
                ("\"i\"", 0, index("t", "i")),
                ("\"t\"", 0, table("t")),
                ("\"f\"", 0, field("t", "f")),
            ],
        ),
        (
            "UPDATE PRIMARY INDEX \"i\" ON \"t\"\n",
            &[("\"i\"", 0, index("t", "i")), ("\"t\"", 0, table("t"))],
        ),
        (
            "DROP INDEX \"i\" ON \"t\"\n",
            &[("\"i\"", 0, index("t", "i")), ("\"t\"", 0, table("t"))],
        ),
        (
            "RENAME INDEX \"a\" TO \"b\" ON \"t\"\n",
            &[
                ("\"a\"", 0, index("t", "a")),
                ("\"b\"", 0, index("t", "b")),
                ("\"t\"", 0, table("t")),
            ],
        ),
        ("ADD SEQUENCE \"s\"\n", &[("\"s\"", 0, sequence("s"))]),
        ("DROP SEQUENCE \"s\"\n", &[("\"s\"", 0, sequence("s"))]),
        (
            "RENAME SEQUENCE \"a\" TO \"b\"\n",
            &[("\"a\"", 0, sequence("a")), ("\"b\"", 0, sequence("b"))],
        ),
    ];
    for (text, names) in rows {
        for (quoted, n, expected) in names.iter() {
            assert_eq!(
                object_named(text, quoted, *n).as_ref(),
                Some(expected),
                "{quoted} in {text:?}"
            );
        }
    }
}

#[test]
fn a_place_that_is_no_name_of_an_object_has_none() {
    let text = "# \"t\" in a comment\nADD TABLE \"t\"\n  AREA \"Data\"\n  VALEXP \"t > 1\"\n\n\
        ADD FIELD \"f\" OF \"t\" AS integer\n  VALMSG \"t\"\n";
    let tree = tree(text);
    for (needle, n) in [
        ("# ", 0),
        ("AREA", 0),
        ("\"Data\"", 0),
        ("VALEXP \"t > 1\"", 0),
        ("VALMSG \"t\"", 0),
        ("AS integer", 0),
    ] {
        assert_eq!(object_at(&tree, at(text, needle, n) + 1), None, "{needle}");
    }
    // The end of the file, and a text with no directive.
    assert_eq!(object_at(&tree, u32::try_from(text.len()).unwrap()), None);
    assert_eq!(object_at(&self::tree(""), 0), None);
}

#[test]
fn the_cursor_may_sit_on_either_end_of_a_name() {
    let text = "ADD TABLE \"cust\"\n";
    let start = at(text, "cust", 0);
    for offset in [start, start + 2, start + 4] {
        assert_eq!(object_at(&tree(text), offset), Some(table("cust")));
    }
    // On a quote, outside the name itself.
    assert_eq!(object_at(&tree(text), start - 1), None);
}

#[test]
fn the_places_of_an_object_say_which_of_them_declare_it() {
    let tree = tree(BASE);
    let places = |object: &SchemaObject| -> Vec<(u32, bool)> {
        object_places(&tree, object)
            .into_iter()
            .map(|place| (place.span.start, place.declares))
            .collect()
    };
    // The field `cust-num`: declared, and named by the `INDEX-FIELD` of the index.
    assert_eq!(
        places(&field("CUST", "Cust-Num")),
        [
            (at(BASE, "\"cust-num\" OF", 0) + 1, true),
            (at(BASE, "INDEX-FIELD \"cust-num\"", 0) + 13, false),
        ],
        "the case of a name does not matter"
    );
    // The table: declared once, named by each `OF` and `ON` after it.
    let found = places(&table("cust"));
    assert_eq!(found.iter().filter(|(_, declares)| *declares).count(), 1);
    assert_eq!(found.len(), 1 + 3, "{found:?}");
    assert!(found[0].1 && found[1..].iter().all(|(_, declares)| !declares));
    // An object of another table with the same name is another object.
    assert_eq!(places(&field("other", "cust-num")), []);
    // A sequence.
    assert_eq!(
        places(&sequence("next-cust")),
        [(at(BASE, "\"next-cust\"", 0) + 1, true)]
    );

    // The directives of a delta that change an object declare it too: they give
    // it its own name.
    let delta = self::tree(DELTA);
    let found: Vec<bool> = object_places(&delta, &index("cust", "by-num"))
        .into_iter()
        .map(|place| place.declares)
        .collect();
    assert_eq!(found, [true]);
    let found: Vec<bool> = object_places(&delta, &field("cust", "name"))
        .into_iter()
        .map(|place| place.declares)
        .collect();
    assert_eq!(
        found,
        [true, true],
        "an UPDATE and a RENAME of the old name"
    );
    let renamed: Vec<bool> = object_places(&delta, &field("cust", "title"))
        .into_iter()
        .map(|place| place.declares)
        .collect();
    assert_eq!(renamed, [true], "the new name of the RENAME");
}

#[test]
fn only_an_add_of_a_table_a_field_an_index_or_a_sequence_gets_a_lens() {
    let sites = lens_sites(&tree(BASE));
    let objects: Vec<&SchemaObject> = sites.iter().map(|site| &site.object).collect();
    assert_eq!(
        objects,
        [
            &table("cust"),
            &field("cust", "cust-num"),
            &field("cust", "name"),
            &index("cust", "by-num"),
            &sequence("next-cust"),
        ]
    );
    // A lens is at the start of its directive, and its name is in it.
    for site in &sites {
        assert!(site.start < site.name || site.object == table("cust"));
        assert_eq!(&BASE[site.start as usize..][..3], "ADD");
    }
    // A delta: only its `ADD` directives. An `UPDATE`, a `RENAME` and a `DROP`
    // have none.
    let delta = lens_sites(&tree(DELTA));
    let objects: Vec<&SchemaObject> = delta.iter().map(|site| &site.object).collect();
    assert_eq!(
        objects,
        [
            &field("cust", "late"),
            &index("cust", "by-late"),
            &table("ledger")
        ]
    );
}

#[test]
fn a_document_gets_at_most_the_limit_of_lenses() {
    let text: String = (0..MAX_LENS_SITES + 50)
        .map(|n| format!("ADD TABLE \"t{n}\"\n  AREA \"Data\"\n\n"))
        .collect();
    let sites = lens_sites(&tree(&text));
    assert_eq!(sites.len(), MAX_LENS_SITES);
    assert_eq!(sites[0].object, table("t0"));
    assert_eq!(
        sites[MAX_LENS_SITES - 1].object,
        table(&format!("t{}", MAX_LENS_SITES - 1))
    );
}

/// The text `use_index_name` finds in `phrase`, searching from the start of
/// the first word, for the index `index`.
fn use_index_of(phrase: &str, index: &str) -> Option<String> {
    use_index_name(phrase, 0, index)
        .map(|span| phrase[span.start as usize..span.end as usize].to_string())
}

#[test]
fn the_use_index_of_a_phrase_is_read_to_the_end_of_that_phrase_and_no_further() {
    // The name, as written.
    assert_eq!(
        use_index_of("customer NO-LOCK USE-INDEX Region.\n", "Region").as_deref(),
        Some("Region")
    );
    // Case does not matter, and an abbreviation of the index is the index.
    assert_eq!(
        use_index_of("customer USE-INDEX region.", "Region").as_deref(),
        Some("region")
    );
    assert_eq!(
        use_index_of("customer USE-INDEX Reg.", "Region").as_deref(),
        Some("Reg")
    );
    // Another index, and a name that is longer than the index.
    assert_eq!(use_index_of("customer USE-INDEX Other.", "Region"), None);
    assert_eq!(use_index_of("customer USE-INDEX RegionX.", "Region"), None);
    // The phrase of the next table in a `FOR`: a comma ends the phrase.
    let two = "customer NO-LOCK, EACH order USE-INDEX Region:\n";
    assert_eq!(use_index_of(two, "Region"), None);
    // A period of a qualified name does not end the phrase; the one that ends
    // the statement does.
    assert_eq!(
        use_index_of(
            "customer WHERE customer.Region = 1 USE-INDEX Region.",
            "Region"
        )
        .as_deref(),
        Some("Region")
    );
    assert_eq!(
        use_index_of(
            "customer WHERE customer.Region = 1.\nFIND x USE-INDEX Region.",
            "Region"
        ),
        None
    );
    // A colon that ends a block header does; a colon of a method call does not.
    assert_eq!(
        use_index_of("customer:\nDISPLAY x USE-INDEX Region.", "Region"),
        None
    );
    assert_eq!(
        use_index_of("customer WHERE h:Name = 1 USE-INDEX Region:", "Region").as_deref(),
        Some("Region")
    );
    // The `USE-INDEX` of a `CAN-FIND` inside the phrase is another phrase.
    let inner = "customer WHERE CAN-FIND(order USE-INDEX Region) USE-INDEX Other.";
    assert_eq!(use_index_of(inner, "Region"), None);
    assert_eq!(use_index_of(inner, "Other").as_deref(), Some("Other"));
    // A comment between the words.
    assert_eq!(
        use_index_of("customer /* USE-INDEX Other */ USE-INDEX Region.", "Region").as_deref(),
        Some("Region")
    );
    // No `USE-INDEX` at all.
    assert_eq!(use_index_of("customer NO-LOCK.", "Region"), None);
}

#[test]
fn a_use_index_past_the_window_is_not_placed() {
    let filler = "x = 1 AND ".repeat(1_000);
    let phrase = format!("customer WHERE {filler}y = 2 USE-INDEX Region.");
    assert!(phrase.len() > 8192);
    assert_eq!(use_index_of(&phrase, "Region"), None);
    let near = format!(
        "customer WHERE {}y = 2 USE-INDEX Region.",
        "x = 1 AND ".repeat(10)
    );
    assert_eq!(use_index_of(&near, "Region").as_deref(), Some("Region"));
}

#[test]
fn the_search_starts_where_it_is_told() {
    let text = "FIND a USE-INDEX One.\nFIND b USE-INDEX Two.\n";
    let second = u32::try_from(text.find("b USE").unwrap()).unwrap();
    assert!(use_index_name(text, second, "One").is_none());
    let found = use_index_name(text, second, "Two").unwrap();
    assert_eq!(&text[found.start as usize..found.end as usize], "Two");
    // An offset past the text, or inside a character, gives nothing and never panics.
    assert!(use_index_name(text, 10_000, "Two").is_none());
    assert!(use_index_name("é USE-INDEX Two.", 1, "Two").is_none());
}

#[test]
fn a_referent_of_the_schema_is_the_declaration_that_go_to_definition_gives() {
    let mut fs = oxabl_workspace::InMemoryFileSystem::new();
    let path = std::path::PathBuf::from("/ws/shop.df");
    fs.insert(path.clone(), BASE);
    let (schema, _) = SchemaLoader::load_files(std::slice::from_ref(&path), &fs);
    let referent = oxabl_pipeline::Referent::of_schema(&schema, &field("CUST", "NAME")).unwrap();
    assert_eq!(referent.name, "name");
    assert_eq!(referent.declarations().len(), 1);
    assert_eq!(referent.declarations()[0].path, path);
    assert!(!referent.is_local());
    assert!(!referent.is_member());
    let table_referent = oxabl_pipeline::Referent::of_schema(&schema, &table("cust")).unwrap();
    assert_eq!(table_referent.name, "cust");
    // A sequence is a referent too: the files that read it are searched.
    let sequence_referent =
        oxabl_pipeline::Referent::of_schema(&schema, &sequence("NEXT-CUST")).unwrap();
    assert_eq!(sequence_referent.name, "next-cust");
    assert_eq!(sequence_referent.declarations().len(), 1);
    assert!(!sequence_referent.is_local());
    // No key in code resolves to an index or a name the schema lacks.
    for object in [
        index("cust", "by-num"),
        sequence("nothing"),
        field("cust", "nothing"),
        table("nothing"),
    ] {
        assert!(
            oxabl_pipeline::Referent::of_schema(&schema, &object).is_none(),
            "{object:?}"
        );
    }
}
