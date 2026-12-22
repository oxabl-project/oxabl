//! The model parser at the edges of its rules: stray tokens, annotations,
//! options that carry no meaning here, trigger words, index field flags and
//! the numbers that an attribute takes. All inputs are synthetic.

use oxabl_common::FileId;
use oxabl_schema::{ParseOutcome, parse_df};

fn parse(text: &str) -> ParseOutcome {
    parse_df(text, FileId::new(1))
}

fn messages(outcome: &ParseOutcome) -> Vec<&str> {
    outcome
        .diagnostics
        .iter()
        .map(|d| d.message.as_str())
        .collect()
}

fn names(outcome: &ParseOutcome) -> Vec<&str> {
    outcome
        .tables
        .iter()
        .map(|t| t.display_name.as_str())
        .collect()
}

#[test]
fn a_change_keyword_in_the_middle_of_a_line_is_a_stray_token() {
    let outcome = parse("@note(a=1) UPDATE TABLE \"t\"\n  LABEL \"x\"\n");
    assert_eq!(outcome.changes.len(), 0);
    assert_eq!(outcome.skipped.len(), 0);
    assert_eq!(messages(&outcome), ["unexpected `UPDATE`"]);
    let outcome = parse("@note(a=1) ADD TABLE \"t\"\n");
    assert_eq!(names(&outcome), Vec::<&str>::new());
    assert_eq!(messages(&outcome), ["unexpected `ADD`"]);
}

#[test]
fn a_stray_word_is_reported_and_skipped_to_the_next_directive() {
    let outcome = parse("FOO\nADD TABLE \"t\"\n");
    assert_eq!(names(&outcome), ["t"]);
    assert_eq!(messages(&outcome), ["unexpected `FOO`"]);
    let outcome = parse("ADD \"x\"\nADD TABLE \"u\"\n");
    assert_eq!(names(&outcome), ["u"]);
    assert_eq!(messages(&outcome), ["unexpected `\"x\"`"]);
}

#[test]
fn an_annotation_is_skipped_with_its_parameters_and_its_dot() {
    for text in [
        "@a(k=\"v\", n=(1,2)).\nADD TABLE \"t\"\n",
        "@a\nADD TABLE \"t\"\n",
        "@a(x=1)\nADD TABLE \"t\"\n",
        "@a(x=(1)(2)).\nADD TABLE \"t\"\n",
    ] {
        let outcome = parse(text);
        assert_eq!(names(&outcome), ["t"], "{text:?}");
        assert_eq!(messages(&outcome), Vec::<&str>::new(), "{text:?}");
    }
    assert_eq!(messages(&parse("@a(")), Vec::<&str>::new());
}

#[test]
fn a_table_type_takes_one_word_and_no_attribute() {
    let outcome = parse("ADD TABLE \"t\" TYPE AREA \"x\"\n");
    assert_eq!(outcome.tables[0].area, None, "AREA is the type here");
    assert_eq!(messages(&outcome), Vec::<&str>::new());
    let outcome = parse("ADD TABLE \"t\" TYPE T LABEL \"L\"\n");
    assert_eq!(outcome.tables[0].label.as_deref(), Some("L"));
    assert_eq!(messages(&outcome), Vec::<&str>::new());
    let outcome = parse("ADD TABLE \"t\" TYPE FOO\n  AREA \"A\"\n");
    assert_eq!(outcome.tables[0].area.as_deref(), Some("A"));
    assert_eq!(messages(&outcome), Vec::<&str>::new());
}

#[test]
fn the_table_attributes_that_carry_no_meaning_here_are_read_past() {
    let outcome = parse(
        "ADD TABLE \"t\"\n  LABEL-SA \"x\"\n  AREA \"A\"\n  VALMSG-SA \"y\"\n  LABEL \"L\"\n",
    );
    assert_eq!(outcome.tables[0].area.as_deref(), Some("A"));
    assert_eq!(outcome.tables[0].label.as_deref(), Some("L"));
    assert_eq!(messages(&outcome), Vec::<&str>::new());
}

fn trigger(text: &str) -> (String, Option<String>, bool, Option<String>) {
    let outcome = parse(&format!("ADD TABLE \"t\"\n  TABLE-TRIGGER {text}\n"));
    assert_eq!(messages(&outcome), Vec::<&str>::new(), "{text}");
    let triggers = &outcome.tables[0].triggers;
    assert_eq!(triggers.len(), 1, "{text}");
    let t = &triggers[0];
    (
        t.event.clone(),
        t.procedure.clone(),
        t.overridable,
        t.crc.clone(),
    )
}

fn some(text: &str) -> Option<String> {
    Some(text.to_string())
}

#[test]
fn a_trigger_reads_its_words_and_not_quoted_strings_that_spell_them() {
    assert_eq!(
        trigger("\"CREATE\" \"OVERRIDE\" \"DELETE\" PROCEDURE \"p.p\" CRC \"c\""),
        ("CREATE".to_string(), some("p.p"), false, some("c"))
    );
    assert_eq!(
        trigger("\"CREATE\" OVERRIDE PROCEDURE \"p.p\""),
        ("CREATE".to_string(), some("p.p"), true, None)
    );
}

#[test]
fn the_last_override_word_of_a_trigger_wins() {
    assert!(!trigger("\"CREATE\" OVERRIDE NO-OVERRIDE PROCEDURE \"p.p\"").2);
    assert!(trigger("\"CREATE\" NO-OVERRIDE OVERRIDE PROCEDURE \"p.p\"").2);
}

#[test]
fn a_trigger_procedure_or_crc_may_be_a_bare_word_and_a_question_mark_is_none() {
    assert_eq!(
        trigger("\"CREATE\" PROCEDURE myproc CRC mycrc"),
        ("CREATE".to_string(), some("myproc"), false, some("mycrc"))
    );
    assert_eq!(
        trigger("\"CREATE\" PROCEDURE \"p.p\" CRC ?"),
        ("CREATE".to_string(), some("p.p"), false, None)
    );
}

#[test]
fn cycle_on_limit_takes_a_word_on_its_own_line_only() {
    for (text, cycles) in [
        ("ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT", false),
        (
            "ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT\nADD TABLE \"t\"\n",
            false,
        ),
        (
            "ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT yes\nADD TABLE \"t\"\n",
            true,
        ),
        (
            "ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT no\nADD TABLE \"t\"\n",
            false,
        ),
    ] {
        let outcome = parse(text);
        assert_eq!(outcome.sequences[0].cycle_on_limit, cycles, "{text:?}");
        assert_eq!(messages(&outcome), Vec::<&str>::new(), "{text:?}");
    }
    let outcome = parse("ADD SEQUENCE \"s\"\n  CYCLE-ON-LIMIT\nADD TABLE \"t\"\n");
    assert_eq!(names(&outcome), ["t"]);
}

#[test]
fn an_index_field_takes_its_flags_in_any_order() {
    let outcome = parse(
        "ADD TABLE \"t\"\nADD INDEX \"i\" ON \"t\"\n\
         \x20 INDEX-FIELD \"a\" DESCENDING ASCENDING ABBREVIATED UNSORTED\n\
         \x20 INDEX-FIELD \"b\" DESCENDING\n\
         \x20 INDEX-FIELD \"c\" ABBREVIATED\n\
         \x20 INDEX-FIELD \"d\" UNSORTED\n\
         \x20 INDEX-FIELD \"e\"\n",
    );
    let fields: Vec<_> = outcome.indexes[0]
        .index
        .fields
        .iter()
        .map(|f| {
            (
                f.display_name.as_str(),
                f.ascending,
                f.abbreviated,
                f.unsorted,
            )
        })
        .collect();
    assert_eq!(
        fields,
        [
            ("a", true, true, true),
            ("b", false, false, false),
            ("c", true, true, false),
            ("d", true, false, true),
            ("e", true, false, false),
        ]
    );
}

#[test]
fn an_attribute_that_carries_no_meaning_swallows_the_words_of_its_line() {
    let outcome = parse(
        "ADD TABLE \"t\"\nADD INDEX \"i\" ON \"t\"\n  BUFFER-POOL UNIQUE\n  INDEX-FIELD \"a\" ASCENDING\n",
    );
    let index = &outcome.indexes[0].index;
    assert!(!index.unique, "UNIQUE is the value of BUFFER-POOL");
    assert_eq!(index.fields.len(), 1);
}

#[test]
fn a_number_attribute_takes_zero_and_not_a_negative_number() {
    let outcome = parse(
        "ADD TABLE \"t\"\n\
         ADD FIELD \"f\" OF \"t\" AS integer\n  ORDER 0\n  POSITION 0\n  DECIMALS 0\n\
         ADD FIELD \"g\" OF \"t\" AS integer\n  ORDER -5\n",
    );
    let f = &outcome.fields[0].field;
    assert_eq!(
        (f.order, f.position, f.decimals),
        (Some(0), Some(0), Some(0))
    );
    let g = &outcome.fields[1].field;
    assert_eq!(g.order, None);
}

#[test]
fn a_change_with_text_the_parser_does_not_read_is_skipped_whole() {
    let outcome = parse("DROP TABLE \"t\" JUNK\nADD TABLE \"u\"\n");
    assert_eq!(outcome.changes.len(), 0);
    let kinds: Vec<_> = outcome.skipped.iter().map(|k| k.keyword.as_str()).collect();
    assert_eq!(kinds, ["DROP"]);
    assert_eq!(names(&outcome), ["u"]);
    let outcome = parse("DROP TABLE \"t\"\nADD TABLE \"u\"\n");
    assert_eq!(outcome.changes.len(), 1);
    assert_eq!(outcome.skipped.len(), 0);
    let outcome = parse("DROP FOO\nADD TABLE \"u\"\n");
    assert_eq!(outcome.changes.len(), 0);
    assert_eq!(outcome.skipped.len(), 1);
}

#[test]
fn a_trigger_procedure_or_crc_that_spells_a_keyword_is_a_name() {
    assert_eq!(
        trigger("\"CREATE\" PROCEDURE OVERRIDE"),
        ("CREATE".to_string(), some("OVERRIDE"), false, None)
    );
    assert_eq!(
        trigger("\"CREATE\" PROCEDURE \"p.p\" CRC OVERRIDE"),
        ("CREATE".to_string(), some("p.p"), false, some("OVERRIDE"))
    );
    assert_eq!(
        trigger("\"CREATE\" PROCEDURE DELETE"),
        ("CREATE".to_string(), some("DELETE"), false, None)
    );
}

#[test]
fn a_table_attribute_with_no_value_reports_it() {
    for attribute in ["LABEL-SA", "VALMSG-SA"] {
        let outcome = parse(&format!("ADD TABLE \"t\"\n  {attribute}\n  AREA \"A\"\n"));
        assert_eq!(messages(&outcome).len(), 1, "{attribute}");
        assert_eq!(outcome.tables[0].area.as_deref(), Some("A"));
    }
}

#[test]
fn a_stray_token_among_the_attributes_is_read_past() {
    let outcome = parse("ADD FIELD \"f\" OF \"t\" AS integer \"stray\" LABEL \"L\"\n");
    assert_eq!(outcome.fields[0].field.label.as_deref(), Some("L"));
    assert_eq!(messages(&outcome), Vec::<&str>::new());
    let outcome =
        parse("ADD TABLE \"t\"\nADD INDEX \"i\" ON \"t\" \"stray\" UNIQUE INDEX-FIELD \"f\"\n");
    assert!(outcome.indexes[0].index.unique);
    assert_eq!(messages(&outcome), Vec::<&str>::new());
    let outcome = parse("ADD SEQUENCE \"s\" \"stray\" MAX-VAL 5\n");
    assert_eq!(outcome.sequences[0].max_val, Some(5));
    assert_eq!(messages(&outcome), Vec::<&str>::new());
}
