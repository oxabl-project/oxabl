//! A `.df` writer may put several attributes on one line. The parser reads
//! each value exactly: one that it leaves unread would make the parser skip
//! the rest of the line, and the attribute after it would be lost. Each case
//! puts a second attribute on the same line, after a value in one of its
//! forms. All inputs are synthetic.

use oxabl_common::FileId;
use oxabl_schema::{Field, ParseOutcome, parse_df};

fn parse(text: &str) -> ParseOutcome {
    let outcome = parse_df(text, FileId::new(1));
    let messages: Vec<_> = outcome.diagnostics.iter().map(|d| &d.message).collect();
    assert!(messages.is_empty(), "{text:?}: {messages:?}");
    outcome
}

#[test]
fn a_table_value_in_each_form_leaves_the_next_attribute_on_the_line() {
    for value in ["?", "\"Cat\"", "Cat"] {
        let outcome = parse(&format!("ADD TABLE \"t\" CATEGORY {value} AREA \"A\"\n"));
        assert_eq!(outcome.tables[0].area.as_deref(), Some("A"), "{value}");
        let outcome = parse(&format!(
            "ADD TABLE \"t\" BUFFER-POOL {value} CIPHER-NAME {value} AREA \"A\"\n"
        ));
        assert_eq!(outcome.tables[0].area.as_deref(), Some("A"), "{value}");
    }
}

#[test]
fn a_flag_with_its_word_leaves_the_next_attribute_on_the_line() {
    for word in ["yes", "no", "true", "false", "YES"] {
        let outcome = parse(&format!("ADD TABLE \"t\" MULTITENANT {word} AREA \"A\"\n"));
        assert_eq!(outcome.tables[0].area.as_deref(), Some("A"), "{word}");
        assert_eq!(
            outcome.tables[0].multitenant,
            matches!(word, "yes" | "true" | "YES"),
            "{word}"
        );
        let outcome = parse(&format!("ADD TABLE \"t\" ENCRYPTION {word} AREA \"A\"\n"));
        assert_eq!(outcome.tables[0].area.as_deref(), Some("A"), "{word}");
    }
}

#[test]
fn a_sequence_number_in_each_form_leaves_the_next_attribute_on_the_line() {
    let outcome = parse("ADD SEQUENCE \"s\" INITIAL ? INCREMENT -3 MIN-VAL ? MAX-VAL 99\n");
    let s = &outcome.sequences[0];
    assert_eq!(
        (s.initial, s.increment, s.min_val, s.max_val),
        (None, Some(-3), None, Some(99))
    );
    let outcome = parse("ADD SEQUENCE \"s\" CYCLE-ON-LIMIT yes MAX-VAL 7\n");
    assert!(outcome.sequences[0].cycle_on_limit);
    assert_eq!(outcome.sequences[0].max_val, Some(7));
    let outcome = parse("ADD SEQUENCE \"s\" CYCLE-ON-LIMIT no MAX-VAL 7\n");
    assert!(!outcome.sequences[0].cycle_on_limit);
    assert_eq!(outcome.sequences[0].max_val, Some(7));
}

#[test]
fn a_field_value_in_each_form_leaves_the_next_attribute_on_the_line() {
    let outcome = parse(
        "ADD FIELD \"f\" OF \"t\" AS clob LOB-AREA ? LOB-BYTES ? LOB-SIZE 5M \
         CLOB-CODEPAGE cp CLOB-TYPE 2 LABEL-SA \"l\" FORMAT \"x(5)\"\n",
    );
    let field = &outcome.fields[0].field;
    let details = field.details.as_deref().expect("details");
    assert_eq!(details.lob_area, None);
    assert_eq!(details.lob_bytes, None);
    assert_eq!(details.lob_size.as_deref(), Some("5M"));
    assert_eq!(details.clob_codepage.as_deref(), Some("cp"));
    assert_eq!(details.clob_type, Some(2));
    assert_eq!(details.label_sa.as_deref(), Some("l"));
    assert_eq!(field.format.as_deref(), Some("x(5)"));

    let outcome = parse("ADD FIELD \"f\" OF \"t\" AS blob LOB-BYTES 104857600 FORMAT \"x\"\n");
    let field = &outcome.fields[0].field;
    assert_eq!(field.details.as_deref().unwrap().lob_bytes, Some(104857600));
    assert_eq!(field.format.as_deref(), Some("x"));

    let outcome = parse("ADD FIELD \"f\" OF \"t\" AS integer INITIAL \"3\" LABEL \"L\"\n");
    assert_eq!(outcome.fields[0].field.initial.as_deref(), Some("3"));
    assert_eq!(outcome.fields[0].field.label.as_deref(), Some("L"));
}

#[test]
fn a_type_word_leaves_the_next_attribute_on_the_line() {
    let outcome = parse("ADD FIELD \"f\" OF \"t\" AS integer FORMAT \"->9\"\n");
    assert_eq!(outcome.fields[0].field.format.as_deref(), Some("->9"));
}

#[test]
fn a_clearing_question_mark_in_an_update_leaves_the_next_attribute_on_the_line() {
    let outcome = parse(
        "UPDATE TABLE \"t\" LABEL ? AREA \"A\"\n\
         UPDATE FIELD \"f\" OF \"t\" FORMAT ? LABEL \"L\"\n",
    );
    assert_eq!(outcome.changes.len(), 2);
    let text = format!("{:?}", outcome.changes);
    assert!(text.contains("\"A\""), "{text}");
    assert!(text.contains("\"L\""), "{text}");
}

/// The text attributes of a field, with how to read each one.
type FieldText = (&'static str, fn(&Field) -> Option<&str>);

const FIELD_TEXTS: &[FieldText] = &[
    ("FORMAT", |f| f.format.as_deref()),
    ("LABEL", |f| f.label.as_deref()),
    ("DESCRIPTION", |f| f.description.as_deref()),
    ("HELP", |f| f.help.as_deref()),
    ("VALEXP", |f| f.valexp.as_deref()),
    ("VALMSG", |f| f.valmsg.as_deref()),
    ("COLUMN-LABEL", |f| f.column_label.as_deref()),
];

#[test]
fn a_bare_question_mark_in_an_added_field_is_no_text_and_a_quoted_one_is_text() {
    for (keyword, read) in FIELD_TEXTS {
        for (value, expected) in [("?", None), ("\"?\"", Some("?")), ("\"a\"", Some("a"))] {
            let outcome = parse(&format!(
                "ADD FIELD \"f\" OF \"t\" AS character {keyword} {value} MAX-WIDTH 7\n"
            ));
            let field = &outcome.fields[0].field;
            assert_eq!(read(field), expected, "{keyword} {value}");
            assert_eq!(field.max_width, Some(7), "{keyword} {value}");
        }
    }
}
