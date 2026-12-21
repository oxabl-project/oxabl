//! The `.df` rules about values (`INITIAL`, `FORMAT`, `MAX-WIDTH`, `MANDATORY`,
//! trigger procedures and validation expressions). A rule adds its tests here.
//!
//! DF002 `initial-type-mismatch`: each `INITIAL` shape that OpenEdge refused to
//! load is reported at the value, and each shape that it loaded is silent. The
//! snippet ids are those of the OpenEdge runs in the module doc of the rule.

use oxabl_common::Severity;
use oxabl_lint::DF002;

use super::df_engine::{at, lint};

/// A `.df` with the table `t` and the field `f` of `data_type`, with `lines` as
/// the attributes of the field.
fn field(data_type: &str, lines: &str) -> String {
    format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n\n\
         ADD FIELD \"f\" OF \"t\" AS {data_type}\n{lines}  POSITION 2\n  ORDER 10\n\n.\n"
    )
}

/// The texts at the places of the DF002 findings of `text`.
fn reported(text: &str) -> Vec<String> {
    lint(&[], text)
        .iter()
        .filter(|d| d.code.0 == DF002)
        .map(|d| at(text, d).to_string())
        .collect()
}

fn initial(data_type: &str, value: &str) -> Vec<String> {
    reported(&field(data_type, &format!("  INITIAL {value}\n")))
}

fn formatted(data_type: &str, format: &str, value: &str) -> Vec<String> {
    reported(&field(
        data_type,
        &format!("  FORMAT \"{format}\"\n  INITIAL {value}\n"),
    ))
}

const LOB: &str = "  LOB-AREA \"Schema Area\"\n  LOB-BYTES 104857600\n  LOB-SIZE 100M\n";

fn lob(data_type: &str, initial: &str) -> Vec<String> {
    reported(&field(data_type, &format!("  INITIAL {initial}\n{LOB}")))
}

#[test]
fn an_integer_that_is_not_a_number_is_reported_at_the_value() {
    // I01
    let text = field("integer", "  INITIAL \"abc\"\n");
    let found = lint(&[], &text);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF002).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Error);
    assert_eq!(at(&text, found[0]), "\"abc\"");
    assert!(found[0].message.contains("`abc`"), "{}", found[0].message);
    assert!(found[0].message.contains("`f`"));
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("Invalid Initial value"), "{help}");
}

#[test]
fn an_integer_or_int64_out_of_range_is_reported() {
    // I02, I03
    assert_eq!(initial("integer", "\"2147483648\""), ["\"2147483648\""]);
    assert_eq!(initial("integer", "\"-2147483649\""), ["\"-2147483649\""]);
    assert_eq!(
        initial("int64", "\"9223372036854775808\""),
        ["\"9223372036854775808\""]
    );
    assert!(initial("integer", "\"2147483647\"").is_empty());
    assert!(initial("int64", "\"9223372036854775807\"").is_empty());
}

#[test]
fn an_int64_that_is_not_a_number_is_reported() {
    // I28
    assert_eq!(initial("int64", "\"abc\""), ["\"abc\""]);
}

#[test]
fn a_decimal_that_is_not_a_number_is_reported() {
    // R22 (I04 was run in a default session only), I18, I19
    assert_eq!(initial("decimal", "\"1.2.3,4,5\""), ["\"1.2.3,4,5\""]);
    assert_eq!(initial("decimal", "\"abc\""), ["\"abc\""]);
    assert_eq!(initial("decimal", "\"1e5\""), ["\"1e5\""]);
}

#[test]
fn a_decimal_that_a_session_with_a_comma_point_loads_is_silent() {
    // R06, R12, R13, R15-R21: `-E` reads `.` as a group separator, which may
    // stand anywhere, and the `.df` does not say which session loads it.
    for value in [
        "\"1.234.567\"",
        "\"12.345\"",
        "\"-1.234.567.890\"",
        "\"1,5\"",
        "\"1.2.3\"",
        "\"1.23.456\"",
        "\"1234.567.890\"",
        "\"1.234.56\"",
        "\"1.234,56\"",
        "\"1,234.56\"",
        "\"1..2\"",
    ] {
        assert!(initial("decimal", value).is_empty(), "{value}");
    }
    // R22: two decimal points with either character as the decimal point.
    for value in ["\"1.2.3,4,5\"", "\"1,,2..3\""] {
        assert_eq!(initial("decimal", value), [value], "{value}");
    }
}

#[test]
fn a_logical_that_is_not_one_of_its_words_is_reported() {
    // I05, I22
    assert_eq!(formatted("logical", "yes/no", "\"maybe\""), ["\"maybe\""]);
    assert_eq!(initial("logical", "\"1\""), ["\"1\""]);
}

#[test]
fn a_logical_abbreviation_gives_no_finding() {
    // H01 to H04, H06: a prefix of a word, with no case, loads.
    for (id, format, value) in [
        ("H01", "SUPPLEMENT/", "\"N\""),
        ("H02", "SUPPLEMENT/", "\"S\""),
        ("H03", "SUPPLEMENT/", "\"SUPP\""),
        ("H04", "SUPPLEMENT/", "\"y\""),
        ("H06", "Y/N", "\"n\""),
    ] {
        assert!(formatted("logical", format, value).is_empty(), "{id}");
    }
    // No OpenEdge run for an empty logical value: DF002 has no row for it.
    assert!(formatted("logical", "Y/N", "\"\"").is_empty());
}

#[test]
fn a_logical_that_is_no_prefix_of_a_word_is_still_reported() {
    // H05, L01
    assert_eq!(formatted("logical", "SUPPLEMENT/", "\"x\""), ["\"x\""]);
    assert_eq!(formatted("logical", "yes/no", "\"maybe\""), ["\"maybe\""]);
}

#[test]
fn a_date_that_does_not_exist_or_is_written_year_first_is_reported() {
    // I07, I25, I24
    assert_eq!(
        formatted("date", "99/99/9999", "\"13/45/2020\""),
        ["\"13/45/2020\""]
    );
    assert_eq!(
        formatted("date", "99/99/9999", "\"2/30/2020\""),
        ["\"2/30/2020\""]
    );
    assert_eq!(
        formatted("date", "99/99/9999", "\"2020-12-31\""),
        ["\"2020-12-31\""]
    );
}

#[test]
fn a_date_is_read_as_month_day_year_whatever_the_session() {
    // R01, R04: the load reads month, day, year with any `-d` and any trailer
    // `dateformat`, so a day-first date that is no month-first date is refused
    // and a month-first date is loaded.
    assert_eq!(
        formatted("date", "99/99/9999", "\"31/12/2020\""),
        ["\"31/12/2020\""]
    );
    assert!(formatted("date", "99/99/9999", "\"12/31/2020\"").is_empty());
    // R02, R03: the same under the other separators.
    assert_eq!(
        formatted("date", "99.99.9999", "\"31.12.2020\""),
        ["\"31.12.2020\""]
    );
    assert_eq!(
        formatted("date", "99-99-9999", "\"25-12-2020\""),
        ["\"25-12-2020\""]
    );
}

#[test]
fn a_value_on_a_blob_or_clob_is_reported() {
    // I10, I12
    assert_eq!(lob("blob", "\"x\""), ["\"x\""]);
    let clob = field(
        "clob",
        &format!(
            "  INITIAL \"x\"\n{LOB}  CLOB-CODEPAGE \"ISO8859-1\"\n  CLOB-COLLATION \"BASIC\"\n  CLOB-TYPE 2\n"
        ),
    );
    assert_eq!(reported(&clob), ["\"x\""]);
}

#[test]
fn the_values_that_openedge_loads_give_no_finding() {
    // I06, I08, I09: controls of the first run
    assert!(formatted("logical", "Y/N", "\"yes\"").is_empty());
    assert!(formatted("date", "99/99/9999", "\"TODAY\"").is_empty());
    assert!(formatted("datetime", "99/99/9999 HH:MM:SS.SSS", "\"NOW\"").is_empty());
    assert!(formatted("date", "99/99/9999", "\"1/1/2020\"").is_empty());
    // I11: more decimals than DECIMALS
    assert!(
        reported(&field("decimal", "  DECIMALS 2\n  INITIAL \"1.234\"\n")).is_empty(),
        "I11"
    );
    // I13 to I17: an integer that is written loosely
    for value in ["\"+5\"", "\" 5\"", "\"1,000\"", "\"\"", "\"?\""] {
        assert!(initial("integer", value).is_empty(), "{value}");
    }
    // I20, I21: a decimal without a leading digit, a logical word under Y/N
    assert!(initial("decimal", "\".5\"").is_empty());
    assert!(formatted("logical", "Y/N", "\"TRUE\"").is_empty());
    // I23: a date with `/` under a format that separates with `-`
    assert!(formatted("date", "99-99-9999", "\"12/31/2020\"").is_empty());
    // I26, I27: a time that stops after the minutes, a zone that is left out
    assert!(formatted("datetime", "99/99/9999 HH:MM:SS", "\"01/01/2020 10:00\"").is_empty());
    assert!(
        formatted(
            "datetime-tz",
            "99/99/9999 HH:MM:SS.SSS+HH:MM",
            "\"01/01/2020 10:00:00.000\""
        )
        .is_empty()
    );
}

#[test]
fn the_unknown_value_is_not_a_mismatch() {
    for data_type in ["integer", "int64", "decimal", "logical", "date", "datetime"] {
        assert!(initial(data_type, "?").is_empty(), "{data_type}");
    }
    assert!(lob("blob", "?").is_empty());
    assert!(initial("character", "\"anything\"").is_empty());
}

#[test]
fn a_format_that_does_not_fit_is_not_this_rules_finding() {
    // The format is bad, so the value cannot be judged: the format is another
    // rule's.
    assert!(formatted("date", "x(8)", "\"13/45/2020\"").is_empty());
    // F04: two slashes, which OpenEdge refuses.
    assert!(formatted("logical", "yes/no/maybe", "\"maybe\"").is_empty());
}

#[test]
fn a_shape_that_no_openedge_run_decided_gives_no_finding() {
    // No row of the case table names these: the rule stays silent.
    assert!(initial("integer", "\"1.0\"").is_empty());
    assert!(initial("integer", "\"5 \"").is_empty());
    assert!(initial("integer", "\"--5\"").is_empty());
    assert!(initial("decimal", "\"1,5\"").is_empty());
    assert!(formatted("date", "99/99/9999", "\"02/29/2021\"").is_empty());
    assert!(formatted("date", "99/99/9999", "\"?\"").is_empty());
    assert!(formatted("date", "99-99-9999", "\"2020-12-31\"").is_empty());
    assert!(formatted("date", "99/99/9999", "\"1-1-2020\"").is_empty());
    assert!(
        formatted(
            "datetime",
            "99/99/9999 HH:MM:SS.SSS",
            "\"12/31/2020 25:00:00.000\""
        )
        .is_empty()
    );
    assert!(lob("blob", "\"\"").is_empty());
    assert!(lob("blob", "\"?\"").is_empty());
}

#[test]
fn an_update_that_sets_a_bad_value_reports_at_the_update() {
    let base = field("integer", "  INITIAL \"1\"\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  INITIAL \"abc\"\n";
    let found = lint(&[&base], delta);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF002).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"abc\"");
}

#[test]
fn an_update_that_changes_the_format_of_a_logical_judges_the_value_again() {
    let base = field("logical", "  FORMAT \"yes/no\"\n  INITIAL \"yes\"\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  FORMAT \"on/off\"\n";
    let found = lint(&[&base], delta);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF002).collect();
    // `yes` is a word that OpenEdge reads whatever the format says.
    assert!(found.is_empty(), "{found:?}");
    let base = field("logical", "  FORMAT \"yes/no\"\n  INITIAL \"maybe\"\n");
    let found = lint(&[&base], delta);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF002).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"on/off\"", "the FORMAT value");
}

#[test]
fn a_format_only_update_is_judged_against_the_earlier_initial() {
    // U01: OpenEdge refuses the delta (87 "Input value: Active should be
    // yes/no.", 155), so the finding sits at the FORMAT of the delta.
    let base = field(
        "logical",
        "  FORMAT \"Active/Inactive\"\n  INITIAL \"Active\"\n",
    );
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  FORMAT \"yes/no\"\n";
    let found = lint(&[&base], delta);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF002).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"yes/no\"");
    // U02: the delta `FORMAT "99/99"` on a date is refused (154); DF003 reports
    // it at its FORMAT.
    let base = field(
        "date",
        "  FORMAT \"99/99/9999\"\n  INITIAL \"12/31/2020\"\n",
    );
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  FORMAT \"99/99\"\n";
    let found = lint(&[&base], delta);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF003).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"99/99\"");
    assert!(found[0].help.as_deref().unwrap().contains("(154)"));
}

#[test]
fn an_update_that_changes_nothing_about_the_value_is_not_judged() {
    let base = field("integer", "  INITIAL \"abc\"\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  LABEL \"Number\"\n";
    let found = lint(&[&base], delta);
    assert!(
        found.iter().all(|d| d.code.0 != DF002),
        "the field is judged where its INITIAL is written: {found:?}"
    );
}

#[test]
fn a_field_that_a_later_directive_renames_is_not_judged() {
    let text = "ADD TABLE \"t\"\n\n\
                ADD FIELD \"f\" OF \"t\" AS integer\n  INITIAL \"abc\"\n  POSITION 2\n\n\
                RENAME FIELD \"f\" OF \"t\" TO \"g\"\n\n.\n";
    assert!(reported(text).is_empty());
}

#[test]
fn a_long_value_is_shortened_in_the_message_and_not_at_its_place() {
    let long = "x".repeat(200);
    let text = field("integer", &format!("  INITIAL \"{long}\"\n"));
    let found = lint(&[], &text);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF002).collect();
    assert_eq!(found.len(), 1);
    assert!(found[0].message.len() < 160, "{}", found[0].message);
    assert!(found[0].message.contains('…'));
    assert_eq!(at(&text, found[0]), format!("\"{long}\""));
}

// DF003 `format-type-mismatch`: each `FORMAT` shape that OpenEdge refused to
// load is reported at the value, and each shape that it loaded, or that no run
// decided, is silent. The snippet ids are those of the OpenEdge runs in the
// module doc of the rule.

use oxabl_lint::DF003;

/// The texts at the places of the DF003 findings of `text`.
fn format_findings(text: &str) -> Vec<String> {
    lint(&[], text)
        .iter()
        .filter(|d| d.code.0 == DF003)
        .map(|d| at(text, d).to_string())
        .collect()
}

/// The DF003 findings of a field of `data_type` with the format `format`.
fn format_of(data_type: &str, format: &str) -> Vec<String> {
    format_findings(&field(data_type, &format!("  FORMAT \"{format}\"\n")))
}

#[test]
fn a_refused_format_is_reported_at_the_value() {
    let text = field("integer", "  FORMAT \"x(8)\"\n");
    let found = lint(&[], &text);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF003).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Error);
    assert_eq!(at(&text, found[0]), "\"x(8)\"");
    assert!(found[0].message.contains("`x(8)`"), "{}", found[0].message);
    assert!(found[0].message.contains("`f`"));
    assert!(found[0].message.contains("integer"));
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("error 22"), "{help}");
    assert!(!help.contains("\"a character"), "{help}");
}

#[test]
fn each_format_that_openedge_refused_is_reported() {
    let refused = [
        ("F01", "integer", "x(8)"),
        ("F04", "logical", "yes/no/maybe"),
        ("F05", "date", "x(8)"),
        ("F06", "date", "99/99"),
        ("F25", "date", "9999"),
        ("F07", "integer", "999-99-9999"),
        ("F08", "integer", "99:99"),
        ("F09", "decimal", "(999) 999-9999"),
        ("F12", "integer", ""),
        ("G05", "integer", "9x9"),
        ("G12", "integer", "x(8)9"),
        ("F13", "character", "x(32001)"),
        ("F14", "decimal", ">>9.99.99"),
        ("F15", "integer", "->>9-"),
        ("F17", "integer", "$"),
    ];
    for (id, data_type, format) in refused {
        assert_eq!(
            format_of(data_type, format),
            [format!("\"{format}\"")],
            "{id}"
        );
    }
}

#[test]
fn a_date_format_with_no_separator_is_refused_only_at_four_digits() {
    // F23, F24 load; F25 is refused (154).
    assert!(format_of("date", "99999999").is_empty(), "F23");
    assert!(format_of("date", "999999").is_empty(), "F24");
    assert_eq!(format_of("date", "9999"), ["\"9999\""], "F25");
    // No run for the other lengths: silent.
    for format in ["9", "99", "999", "99999", "9999999"] {
        assert!(format_of("date", format).is_empty(), "{format}");
    }
}

#[test]
fn the_message_numbers_follow_the_row() {
    let help = |data_type: &str, format: &str| {
        let text = field(data_type, &format!("  FORMAT \"{format}\"\n"));
        let found = lint(&[], &text);
        found
            .iter()
            .find(|d| d.code.0 == DF003)
            .and_then(|d| d.help.clone())
            .unwrap_or_default()
    };
    assert!(help("integer", "").contains("(148)"));
    assert!(help("integer", "$").contains("(148)"));
    assert!(help("date", "99/99").contains("(154)"));
    assert!(help("character", "x(32001)").contains("(74)"));
    let bad = help("integer", "x(8)");
    assert!(bad.contains("error 22"), "{bad}");
    assert!(
        bad.contains("a character of the format is invalid"),
        "{bad}"
    );
    assert!(!bad.contains("\"a character"), "{bad}");
    assert!(!bad.contains("<n>"), "{bad}");
}

#[test]
fn the_formats_that_openedge_loads_give_no_finding() {
    // F02: a numeric-looking format on a character field is a character format.
    assert!(format_of("character", ">>9").is_empty(), "F02");
    // F03, F10, F11, F16: formats that OpenEdge loads.
    assert!(format_of("logical", "yes").is_empty(), "F03");
    assert!(format_of("datetime", "99/99/9999").is_empty(), "F10");
    assert!(
        format_of("datetime-tz", "99/99/9999 HH:MM:SS").is_empty(),
        "F11"
    );
    assert!(format_of("integer", "(>>9").is_empty(), "F16");
    // F18 to F22: controls.
    assert!(format_of("integer", "->,>>>,>>9").is_empty(), "F18");
    assert!(format_of("decimal", "->>,>>9.99").is_empty(), "F19");
    assert!(
        format_of("datetime", "99/99/9999 HH:MM:SS.SSS").is_empty(),
        "F20"
    );
    assert!(format_of("character", "x(32000)").is_empty(), "F22");
    let blob = field(
        "blob",
        "  FORMAT \"x(8)\"\n  LOB-AREA \"Schema Area\"\n  LOB-BYTES 104857600\n  LOB-SIZE 100M\n",
    );
    assert!(format_findings(&blob).is_empty(), "F21");
}

#[test]
fn a_number_format_with_literal_characters_around_its_digits_gives_no_finding() {
    let loads = [
        ("G01", "integer", "xx9"),
        ("G02", "integer", "xxx,xx9"),
        ("G03", "decimal", "zz9.99-%"),
        ("G04", "integer", "ab9"),
        ("G06", "integer", ">>9 kg"),
        ("G07", "decimal", "zz9.99%"),
        ("G08", "integer", "x9x"),
        ("G09", "integer", "9-x"),
        ("G10", "decimal", "->>9.99 %"),
        ("G11", "integer", "#9"),
    ];
    for (id, data_type, format) in loads {
        assert!(format_of(data_type, format).is_empty(), "{id} {format}");
    }
}

#[test]
fn a_format_that_no_openedge_run_decided_gives_no_finding() {
    // pending OpenEdge confirmation: no run for an int64, a datetime or a
    // datetime-tz field, for the other kinds of problem of a decimal, or for a
    // longchar.
    assert!(format_of("int64", "x(8)").is_empty());
    assert!(format_of("int64", "999-99-9999").is_empty());
    assert!(format_of("decimal", "x(8)").is_empty());
    assert!(format_of("decimal", "").is_empty());
    assert!(format_of("decimal", "$").is_empty());
    assert!(format_of("datetime", "x(8)").is_empty());
    assert!(format_of("datetime", "99/99").is_empty());
    assert!(format_of("datetime-tz", "99/99/9999").is_empty());
    assert!(format_of("date", "99/99/9999x").is_empty());
    assert!(format_of("date", "99-99/9999").is_empty());
    assert!(format_of("character", "").is_empty());
    assert!(format_of("longchar", "x(32001)").is_empty());
    assert!(format_of("integer", ">>9)").is_empty());
    // a literal and a digit place with another format character between them
    assert!(format_of("integer", "9x.9").is_empty());
    assert!(format_of("integer", "9x,9").is_empty());
    assert!(format_of("integer", "9(99999999999)").is_empty());
    assert!(format_of("character", &"x".repeat(1_025)).is_empty());
}

#[test]
fn an_update_that_sets_a_bad_format_reports_at_the_update() {
    let base = field("integer", "  FORMAT \">>9\"\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  FORMAT \"x(8)\"\n";
    let found = lint(&[&base], delta);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF003).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"x(8)\"");
}

#[test]
fn an_update_that_does_not_set_the_format_does_not_judge_it() {
    let base = field("integer", "  FORMAT \"x(8)\"\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  LABEL \"Number\"\n";
    let found = lint(&[&base], delta);
    assert!(
        found.iter().all(|d| d.code.0 != DF003),
        "the field is judged where its FORMAT is written: {found:?}"
    );
}

#[test]
fn a_field_that_a_later_directive_renames_is_not_judged_for_its_format() {
    let text = "ADD TABLE \"t\"\n\n\
                ADD FIELD \"f\" OF \"t\" AS integer\n  FORMAT \"x(8)\"\n  POSITION 2\n\n\
                RENAME FIELD \"f\" OF \"t\" TO \"g\"\n\n.\n";
    assert!(format_findings(text).is_empty());
}

#[test]
fn a_field_with_no_format_is_not_judged() {
    assert!(format_findings(&field("integer", "")).is_empty());
}

// DF004 `sql-width-below-format`: a character field whose `MAX-WIDTH` is below
// its format width. `lint` has the `schema` group on; the rule is off without it.

use oxabl_lint::DF004;

/// The texts at the places of the DF004 findings of `text`.
fn width_findings(text: &str) -> Vec<String> {
    lint(&[], text)
        .iter()
        .filter(|d| d.code.0 == DF004)
        .map(|d| at(text, d).to_string())
        .collect()
}

fn widths(data_type: &str, lines: &str) -> Vec<String> {
    width_findings(&field(data_type, lines))
}

#[test]
fn a_max_width_below_the_format_width_is_reported_at_the_value() {
    // S01
    let text = field("character", "  FORMAT \"x(30)\"\n  MAX-WIDTH 10\n");
    let found = lint(&[], &text);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF004).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Warning);
    assert_eq!(at(&text, found[0]), "10");
    assert!(found[0].message.contains("10"), "{}", found[0].message);
    assert!(found[0].message.contains("30"), "{}", found[0].message);
    assert!(found[0].message.contains("`f`"));
}

#[test]
fn a_max_width_that_holds_the_format_is_silent() {
    // S02: the dictionary writes twice the width.
    assert!(widths("character", "  FORMAT \"x(30)\"\n  MAX-WIDTH 60\n").is_empty());
    assert!(widths("character", "  FORMAT \"x(30)\"\n  MAX-WIDTH 30\n").is_empty());
    assert_eq!(
        widths("character", "  FORMAT \"x(30)\"\n  MAX-WIDTH 29\n"),
        ["29"]
    );
}

#[test]
fn a_field_that_is_not_a_character_field_is_silent() {
    // S03: a numeric MAX-WIDTH is a storage width.
    assert!(widths("integer", "  FORMAT \">>>>>>>>>9\"\n  MAX-WIDTH 4\n").is_empty());
    assert!(widths("date", "  FORMAT \"99/99/9999\"\n  MAX-WIDTH 4\n").is_empty());
    assert!(widths("decimal", "  FORMAT \">>>>>>>>>9.99\"\n  MAX-WIDTH 4\n").is_empty());
}

#[test]
fn a_field_with_no_max_width_or_no_format_is_silent() {
    assert!(widths("character", "  FORMAT \"x(30)\"\n").is_empty());
    assert!(widths("character", "  MAX-WIDTH 1\n").is_empty());
}

#[test]
fn an_extent_field_is_silent() {
    // S04
    assert!(
        widths(
            "character",
            "  FORMAT \"x(30)\"\n  EXTENT 3\n  MAX-WIDTH 10\n"
        )
        .is_empty()
    );
}

#[test]
fn a_format_that_does_not_fit_is_not_judged_for_its_width() {
    assert!(widths("character", "  FORMAT \"x(32001)\"\n  MAX-WIDTH 10\n").is_empty());
    assert!(widths("character", "  FORMAT \"\"\n  MAX-WIDTH 10\n").is_empty());
}

#[test]
fn the_rule_is_off_until_the_schema_group_is_on() {
    use oxabl_common::LintSeverityMap;
    use oxabl_lint::Registry;
    let text = field("character", "  FORMAT \"x(30)\"\n  MAX-WIDTH 10\n");
    let fixture = super::df_engine::fixture(&[], &text);
    let found = Registry::builtin().run_df(&fixture.input(), &LintSeverityMap::new());
    assert!(found.iter().all(|d| d.code.0 != DF004), "{found:?}");
}

#[test]
fn an_update_that_sets_max_width_or_format_judges_the_pair_again() {
    let base = field("character", "  FORMAT \"x(30)\"\n  MAX-WIDTH 60\n");
    let narrower = "UPDATE FIELD \"f\" OF \"t\"\n  MAX-WIDTH 5\n";
    let found = lint(&[&base], narrower);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF004).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(narrower, found[0]), "5");
    let wider_format = "UPDATE FIELD \"f\" OF \"t\"\n  FORMAT \"x(100)\"\n";
    let found = lint(&[&base], wider_format);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF004).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(wider_format, found[0]), "\"x(100)\"", "the FORMAT value");
    let label = "UPDATE FIELD \"f\" OF \"t\"\n  LABEL \"Name\"\n";
    let low = field("character", "  FORMAT \"x(30)\"\n  MAX-WIDTH 5\n");
    let found = lint(&[&low], label);
    assert!(found.iter().all(|d| d.code.0 != DF004), "{found:?}");
}

/// A rule of the `schema` group is a preview rule that reports at warning.
fn assert_preview_warning(code: &str) {
    use oxabl_lint::{Registry, Stability, groups};
    let registry = Registry::builtin();
    let meta = registry.rule(code).unwrap().meta();
    assert_eq!(meta.group, groups::SCHEMA, "{code}");
    assert_eq!(meta.stability, Stability::Preview, "{code}");
    assert_eq!(meta.default_severity, Severity::Warning, "{code}");
}

#[test]
fn the_value_rules_of_the_schema_group_are_preview_warnings() {
    assert_preview_warning("DF004");
    assert_preview_warning("DF005");
    assert_preview_warning("DF006");
}

// DF005 `mandatory-unknown-initial`: a `MANDATORY` field that starts at `?`.

use oxabl_lint::DF005;

/// The texts at the places of the DF005 findings of `text`.
fn mandatory_findings(text: &str) -> Vec<String> {
    lint(&[], text)
        .iter()
        .filter(|d| d.code.0 == DF005)
        .map(|d| at(text, d).to_string())
        .collect()
}

fn mandatory(data_type: &str, lines: &str) -> Vec<String> {
    mandatory_findings(&field(data_type, lines))
}

#[test]
fn a_mandatory_field_that_starts_at_unknown_is_reported_at_the_value() {
    // M01, M02
    let text = field("character", "  INITIAL ?\n  MANDATORY\n");
    let found = lint(&[], &text);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF005).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Warning);
    assert_eq!(at(&text, found[0]), "?");
    assert!(found[0].message.contains("`f`"), "{}", found[0].message);
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("(110)") && help.contains("t.f"), "{help}");
    assert_eq!(mandatory("integer", "  MANDATORY\n  INITIAL ?\n"), ["?"]);
}

#[test]
fn a_field_that_is_not_both_mandatory_and_unknown_is_silent() {
    // A quoted `?` is a string.
    assert!(mandatory("character", "  INITIAL \"?\"\n  MANDATORY\n").is_empty());
    // Not mandatory.
    assert!(mandatory("character", "  INITIAL ?\n").is_empty());
    // A known value.
    assert!(mandatory("character", "  INITIAL \"x\"\n  MANDATORY\n").is_empty());
    // No INITIAL at all.
    assert!(mandatory("character", "  MANDATORY\n").is_empty());
}

#[test]
fn null_allowed_after_mandatory_makes_the_field_optional() {
    let base = field("character", "  INITIAL ?\n  MANDATORY\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  NULL-ALLOWED\n";
    let found = lint(&[&base], delta);
    assert!(found.iter().all(|d| d.code.0 != DF005), "{found:?}");
    assert!(mandatory("character", "  INITIAL ?\n  MANDATORY\n  NULL-ALLOWED\n").is_empty());
}

#[test]
fn an_update_that_makes_a_field_mandatory_reports_at_the_field_name() {
    let base = field("character", "  INITIAL ?\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  MANDATORY\n";
    let found = lint(&[&base], delta);
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF005).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, found[0]), "\"f\"");
}

#[test]
fn an_update_that_sets_neither_attribute_does_not_judge_the_field() {
    let base = field("character", "  INITIAL ?\n  MANDATORY\n");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  LABEL \"Code\"\n";
    let found = lint(&[&base], delta);
    assert!(
        found.iter().all(|d| d.code.0 != DF005),
        "the field is judged where MANDATORY or INITIAL is written: {found:?}"
    );
}

// DF006 `missing-trigger-procedure`: a trigger procedure that is on none of the
// include paths. The lookup runs through a real `BatchIndex` over an
// `InMemoryFileSystem`, and the r-code lookup through the same file system, as
// the pipeline does it.

use std::path::{Path, PathBuf};

use oxabl_common::LintSeverityMap;
use oxabl_index::BatchIndex;
use oxabl_lint::{DF006, DfInput, Registry};
use oxabl_workspace::{FileSystem, InMemoryFileSystem};

const PROGRAM: &str = "MESSAGE \"x\".\n";

/// A table `t` with a `CREATE` trigger on `procedure`.
fn table_trigger(procedure: &str) -> String {
    format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  \
         TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"{procedure}\" CRC \"?\"\n\n.\n"
    )
}

/// The texts at the places of the DF006 findings of `text`, with `files` in the
/// workspace and `dirs` as the include paths.
fn trigger_findings(files: &[&str], dirs: &[&str], text: &str) -> Vec<String> {
    trigger_findings_after(files, dirs, &[], text)
}

fn trigger_findings_after(
    files: &[&str],
    dirs: &[&str],
    earlier: &[&str],
    text: &str,
) -> Vec<String> {
    let mut fs = InMemoryFileSystem::new();
    for file in files {
        fs.insert(PathBuf::from(file), PROGRAM);
    }
    let dirs: Vec<PathBuf> = dirs.iter().map(PathBuf::from).collect();
    let index = BatchIndex::new(&fs, &dirs);
    let rcode = |relative: &str| {
        dirs.iter()
            .any(|dir| fs.resolve_existing_in(dir, Path::new(relative)).is_some())
    };
    let fixture = super::df_engine::fixture(earlier, text);
    let input = DfInput {
        index: Some(&index),
        rcode: Some(&rcode),
        ..fixture.input()
    };
    Registry::builtin()
        .run_df(&input, &super::df_engine::schema_group_on())
        .iter()
        .filter(|d| d.code.0 == DF006)
        .map(|d| at(text, d).to_string())
        .collect()
}

fn missing(files: &[&str], procedure: &str) -> Vec<String> {
    trigger_findings(files, &["/src"], &table_trigger(procedure))
}

#[test]
fn a_trigger_procedure_that_nothing_supplies_is_reported_at_its_name() {
    // P01
    let text = table_trigger("nosuch.p");
    let found = {
        let mut fs = InMemoryFileSystem::new();
        fs.insert(PathBuf::from("/src/other.p"), PROGRAM);
        let dirs = vec![PathBuf::from("/src")];
        let index = BatchIndex::new(&fs, &dirs);
        let rcode = |_: &str| false;
        let fixture = super::df_engine::fixture(&[], &text);
        let input = DfInput {
            index: Some(&index),
            rcode: Some(&rcode),
            ..fixture.input()
        };
        Registry::builtin().run_df(&input, &super::df_engine::schema_group_on())
    };
    let found: Vec<_> = found.iter().filter(|d| d.code.0 == DF006).collect();
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Warning);
    assert_eq!(at(&text, found[0]), "\"nosuch.p\"");
    assert!(
        found[0].message.contains("`nosuch.p`"),
        "{}",
        found[0].message
    );
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("(293)") && help.contains("`t`"), "{help}");
}

#[test]
fn a_field_trigger_is_judged_too() {
    // P05
    let text = "ADD TABLE \"t\"\n\n\
                ADD FIELD \"f\" OF \"t\" AS integer\n  \
                FIELD-TRIGGER \"ASSIGN\" NO-OVERRIDE PROCEDURE \"nosucha.p\" CRC \"?\"\n  \
                POSITION 2\n\n.\n";
    assert_eq!(trigger_findings(&[], &["/src"], text), ["\"nosucha.p\""]);
}

#[test]
fn a_procedure_on_the_include_paths_is_silent() {
    // P03
    assert!(missing(&["/src/trg/crt.p"], "trg/crt.p").is_empty());
}

#[test]
fn r_code_beside_the_name_counts_as_present() {
    // P04: only the .r is on the path.
    assert!(missing(&["/src/trg/crt.r"], "trg/crt.p").is_empty());
    assert_eq!(
        missing(&["/src/trg/other.r"], "trg/crt.p"),
        ["\"trg/crt.p\""]
    );
}

#[test]
fn a_file_of_another_case_does_not_supply_the_name() {
    // P06: the file is `trg/Crt.p` and the trigger names `trg/crt.p`.
    assert_eq!(missing(&["/src/trg/Crt.p"], "trg/crt.p"), ["\"trg/crt.p\""]);
    assert_eq!(missing(&["/src/trg/Crt.r"], "trg/crt.p"), ["\"trg/crt.p\""]);
}

#[test]
fn a_run_that_could_not_search_reports_nothing() {
    let text = table_trigger("nosuch.p");
    // No include path.
    assert!(trigger_findings(&[], &[], &text).is_empty());
    // No index and no r-code lookup: the `lint` helper builds neither.
    let found = lint(&[], &text);
    assert!(found.iter().all(|d| d.code.0 != DF006), "{found:?}");
}

#[test]
fn a_run_that_cannot_ask_for_r_code_reports_nothing() {
    let text = table_trigger("nosuch.p");
    let fs = InMemoryFileSystem::new();
    let dirs = vec![PathBuf::from("/src")];
    let index = BatchIndex::new(&fs, &dirs);
    let fixture = super::df_engine::fixture(&[], &text);
    let input = DfInput {
        index: Some(&index),
        rcode: None,
        ..fixture.input()
    };
    let found = Registry::builtin().run_df(&input, &super::df_engine::schema_group_on());
    assert!(found.iter().all(|d| d.code.0 != DF006), "{found:?}");
}

#[test]
fn a_name_that_the_include_paths_cannot_supply_is_silent() {
    for name in [
        "../trg/crt.p",
        "./../trg/crt.p",
        "/abs/crt.p",
        "\\abs\\crt.p",
        "C:/abs/crt.p",
        "prodict/x.p",
        "adecomm/x.p",
    ] {
        assert!(missing(&[], name).is_empty(), "{name}");
    }
}

#[test]
fn a_name_that_no_openedge_run_decided_is_silent() {
    for name in ["crt", "crt.w", "trg/crt.i", "crt.P", ".p"] {
        assert!(missing(&[], name).is_empty(), "{name}");
    }
}

#[test]
fn a_name_that_two_files_match_is_silent() {
    let files = ["/a/crt.p", "/b/crt.p"];
    assert!(trigger_findings(&files, &["/a", "/b"], &table_trigger("crt.p")).is_empty());
}

#[test]
fn a_delete_trigger_names_no_procedure() {
    let text = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  \
                TABLE-TRIGGER \"CREATE\" DELETE\n\n.\n";
    assert!(trigger_findings(&[], &["/src"], text).is_empty());
}

#[test]
fn only_the_last_trigger_of_an_event_is_judged() {
    let base = table_trigger("old.p");
    // A later UPDATE replaces the procedure of the event.
    let replace = "UPDATE TABLE \"t\"\n  \
                   TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"new.p\" CRC \"?\"\n\n.\n";
    assert_eq!(
        trigger_findings_after(&[], &["/src"], &[&base], replace),
        ["\"new.p\""]
    );
    // A later DELETE of the same event removes it.
    let delete = "UPDATE TABLE \"t\"\n  TABLE-TRIGGER \"CREATE\" DELETE\n\n.\n";
    assert!(trigger_findings_after(&[], &["/src"], &[&base], delete).is_empty());
    // The same file: the first of two directives for one event is replaced.
    let both = "ADD TABLE \"t\"\n  \
                TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"first.p\" CRC \"?\"\n\n\
                UPDATE TABLE \"t\"\n  \
                TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"second.p\" CRC \"?\"\n\n.\n";
    assert_eq!(trigger_findings(&[], &["/src"], both), ["\"second.p\""]);
}

#[test]
fn two_events_of_one_table_are_two_findings() {
    let text = "ADD TABLE \"t\"\n  \
                TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"a.p\" CRC \"?\"\n  \
                TABLE-TRIGGER \"DELETE\" NO-OVERRIDE PROCEDURE \"b.p\" CRC \"?\"\n\n.\n";
    assert_eq!(
        trigger_findings(&[], &["/src"], text),
        ["\"a.p\"", "\"b.p\""]
    );
}

#[test]
fn a_trigger_of_an_object_that_a_later_directive_renames_is_silent() {
    let text = "ADD TABLE \"t\"\n  \
                TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"a.p\" CRC \"?\"\n\n\
                RENAME TABLE \"t\" TO \"u\"\n\n.\n";
    assert!(trigger_findings(&[], &["/src"], text).is_empty());
}

#[test]
fn the_trigger_rule_is_off_until_the_schema_group_is_on() {
    let text = table_trigger("nosuch.p");
    let fs = InMemoryFileSystem::new();
    let dirs = vec![PathBuf::from("/src")];
    let index = BatchIndex::new(&fs, &dirs);
    let rcode = |_: &str| false;
    let fixture = super::df_engine::fixture(&[], &text);
    let input = DfInput {
        index: Some(&index),
        rcode: Some(&rcode),
        ..fixture.input()
    };
    let found = Registry::builtin().run_df(&input, &LintSeverityMap::new());
    assert!(found.iter().all(|d| d.code.0 != DF006), "{found:?}");
}

// DF011 `invalid-valexp`: one finding for each problem of the `VALEXP` of a
// field that the pipeline reports in `DfInput::valexp`. These tests give the
// rule the problems; the pipeline's reading of the expression is tested in
// `oxabl_pipeline` and through the binary in `schema_rules_cli`.

use oxabl_ast::Span;
use oxabl_common::Diagnostic;
use oxabl_lint::{DF011, DfProblem};

/// The span of the first `needle` in `text`.
fn span_of(text: &str, needle: &str) -> Span {
    let start = text.find(needle).unwrap();
    Span {
        start: u32::try_from(start).unwrap(),
        end: u32::try_from(start + needle.len()).unwrap(),
    }
}

fn problem(text: &str, needle: &str, unknown_field: bool) -> DfProblem {
    DfProblem {
        span: span_of(text, needle),
        message: format!("problem with {needle}"),
        unknown_field,
    }
}

/// The DF011 findings of `text` read after `earlier`, given `problems`.
fn valexp_findings(earlier: &[&str], text: &str, problems: &[DfProblem]) -> Vec<Diagnostic> {
    let fixture = super::df_engine::fixture(earlier, text);
    let input = DfInput {
        valexp: problems,
        ..fixture.input()
    };
    Registry::builtin()
        .run_df(&input, &super::df_engine::schema_group_on())
        .into_iter()
        .filter(|d| d.code.0 == DF011)
        .collect()
}

fn valexp_field(valexp: &str) -> String {
    field("integer", &format!("  VALEXP \"{valexp}\"\n"))
}

#[test]
fn a_problem_in_the_valexp_of_a_field_is_reported_at_the_problem() {
    // V01
    let text = valexp_field("nosuch > 0");
    let found = valexp_findings(&[], &text, &[problem(&text, "nosuch", true)]);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Error);
    assert_eq!(at(&text, &found[0]), "nosuch");
    assert!(found[0].message.contains("`f`"), "{}", found[0].message);
    assert!(found[0].message.contains("problem with nosuch"));
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("(201)") && help.contains("(575)"), "{help}");
}

#[test]
fn a_syntax_problem_names_the_syntax_errors() {
    // V03
    let text = valexp_field("f >");
    let found = valexp_findings(&[], &text, &[problem(&text, "f >", false)]);
    assert_eq!(found.len(), 1, "{found:?}");
    let help = found[0].help.as_deref().unwrap();
    assert!(help.contains("247") && help.contains("(575)"), "{help}");
    assert!(!help.contains("(201)"), "{help}");
}

#[test]
fn each_problem_is_one_finding() {
    let text = valexp_field("a > 0 and b > 0");
    let problems = [problem(&text, "a >", true), problem(&text, "b >", true)];
    assert_eq!(valexp_findings(&[], &text, &problems).len(), 2);
}

#[test]
fn no_problem_is_no_finding() {
    // V05
    assert!(valexp_findings(&[], &valexp_field("f > 0"), &[]).is_empty());
}

#[test]
fn a_problem_in_a_table_valexp_is_not_reported() {
    // No OpenEdge run decided a bad table VALEXP; V04 is a valid one.
    let text = "ADD TABLE \"t\"\n  AREA \"Schema Area\"\n  VALEXP \"nosuch > 0\"\n\n.\n";
    assert!(valexp_findings(&[], text, &[problem(text, "nosuch", true)]).is_empty());
}

#[test]
fn a_problem_that_sits_in_no_directive_is_not_reported() {
    let text = valexp_field("nosuch > 0");
    let outside = DfProblem {
        span: Span {
            start: u32::try_from(text.len() + 100).unwrap(),
            end: u32::try_from(text.len() + 101).unwrap(),
        },
        message: "elsewhere".to_string(),
        unknown_field: true,
    };
    assert!(valexp_findings(&[], &text, &[outside]).is_empty());
}

#[test]
fn a_valexp_that_a_later_directive_replaces_is_not_judged() {
    let base = valexp_field("nosuch > 0");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  VALEXP \"f > 0\"\n\n.\n";
    // The earlier file is another file: its problem is not in this file.
    assert!(valexp_findings(&[&base], delta, &[]).is_empty());
    // Within one file the first directive's problem is stale.
    let text = "ADD TABLE \"t\"\n\n\
                ADD FIELD \"f\" OF \"t\" AS integer\n  VALEXP \"nosuch > 0\"\n  POSITION 2\n\n\
                UPDATE FIELD \"f\" OF \"t\"\n  VALEXP \"f > 0\"\n\n.\n";
    assert!(valexp_findings(&[], text, &[problem(text, "nosuch", true)]).is_empty());
    // A later UPDATE that sets something else leaves the VALEXP in force.
    let kept = "ADD TABLE \"t\"\n\n\
                ADD FIELD \"f\" OF \"t\" AS integer\n  VALEXP \"nosuch > 0\"\n  POSITION 2\n\n\
                UPDATE FIELD \"f\" OF \"t\"\n  LABEL \"F\"\n\n.\n";
    assert_eq!(
        valexp_findings(&[], kept, &[problem(kept, "nosuch", true)]).len(),
        1
    );
}

#[test]
fn a_later_valexp_of_a_field_of_another_table_does_not_replace_this_one() {
    let text = "ADD TABLE \"t\"\n\n\
                ADD FIELD \"f\" OF \"t\" AS integer\n  VALEXP \"nosuch > 0\"\n  POSITION 2\n\n\
                ADD TABLE \"u\"\n\n\
                ADD FIELD \"f\" OF \"u\" AS integer\n  POSITION 2\n\n\
                UPDATE FIELD \"f\" OF \"u\"\n  VALEXP \"f > 0\"\n\n.\n";
    let found = valexp_findings(&[], text, &[problem(text, "nosuch", true)]);
    assert_eq!(found.len(), 1, "{found:?}");
}

#[test]
fn a_field_that_a_later_directive_renames_is_not_judged_for_its_valexp() {
    let text = "ADD TABLE \"t\"\n\n\
                ADD FIELD \"f\" OF \"t\" AS integer\n  VALEXP \"nosuch > 0\"\n  POSITION 2\n\n\
                RENAME FIELD \"f\" OF \"t\" TO \"g\"\n\n.\n";
    assert!(valexp_findings(&[], text, &[problem(text, "nosuch", true)]).is_empty());
}

#[test]
fn an_update_that_sets_a_bad_valexp_reports_at_the_update() {
    let base = field("integer", "");
    let delta = "UPDATE FIELD \"f\" OF \"t\"\n  VALEXP \"nosuch > 0\"\n\n.\n";
    let found = valexp_findings(&[&base], delta, &[problem(delta, "nosuch", true)]);
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(at(delta, &found[0]), "nosuch");
}
