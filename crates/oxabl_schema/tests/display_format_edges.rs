//! `parse_display_format` at the edges of its rules: the bounds, the codes
//! that take a repeat count, trailing sign words, parentheses, the fraction of
//! a time and its AM or PM. All inputs are synthetic.

use oxabl_schema::{FormatKind, FormatProblem, SchemaType, parse_display_format};

fn parsed(format: &str, data_type: &SchemaType) -> Result<(u32, FormatKind), (u32, FormatProblem)> {
    parse_display_format(format, data_type)
        .map(|f| (f.width, f.kind))
        .map_err(|e| (e.offset, e.problem))
}

fn width(format: &str, data_type: &SchemaType) -> Result<u32, FormatProblem> {
    parsed(format, data_type)
        .map(|(width, _)| width)
        .map_err(|(_, problem)| problem)
}

#[test]
fn a_format_may_be_1024_bytes_long_and_no_longer() {
    let character = SchemaType::Character;
    assert_eq!(width(&"x".repeat(1024), &character), Ok(1024));
    assert_eq!(
        width(&"x".repeat(1025), &character),
        Err(FormatProblem::TooLong)
    );
}

#[test]
fn a_format_may_be_32000_columns_wide_and_no_wider() {
    let character = SchemaType::Character;
    assert_eq!(width("x(32000)", &character), Ok(32_000));
    assert_eq!(width("x(31999)x", &character), Ok(32_000));
    assert_eq!(
        parsed("x(32000)x", &character),
        Err((9, FormatProblem::RepeatOverflow))
    );
}

#[test]
fn only_the_character_codes_take_a_repeat_count() {
    let character = SchemaType::Character;
    for code in ["x", "X", "n", "N", "a", "A", "!", "9"] {
        assert_eq!(width(&format!("{code}(3)"), &character), Ok(3), "{code}");
    }
    for other in ["q", "Q", "z", "-", "b"] {
        assert_eq!(width(&format!("{other}(3)"), &character), Ok(4), "{other}");
    }
}

#[test]
fn a_trailing_cr_db_or_dr_is_a_suffix_of_two_columns() {
    let integer = SchemaType::Integer;
    for suffix in ["CR", "cr", "DB", "db", "DR", "dr"] {
        assert_eq!(width(&format!("999{suffix}"), &integer), Ok(5), "{suffix}");
    }
    // Spaces may follow, and each is a column.
    assert_eq!(width("999CR  ", &integer), Ok(7));
    assert_eq!(width("999 CR", &integer), Ok(6));
}

#[test]
fn a_suffix_needs_digits_before_it() {
    let integer = SchemaType::Integer;
    for text in ["CR", "cr", "DB", "DR", "CR  "] {
        assert_eq!(
            parsed(text, &integer),
            Err((0, FormatProblem::BadCharacter { character: 'D' })),
            "{text}"
        );
    }
    assert_eq!(parsed("DRAW", &integer), Err((0, FormatProblem::NoDigits)));
    assert_eq!(parsed("XY", &integer), Err((0, FormatProblem::NoDigits)));
}

#[test]
fn letters_that_are_no_suffix_are_literals() {
    let integer = SchemaType::Integer;
    assert_eq!(width("99CRX", &integer), Ok(5));
    assert_eq!(width("99DRAW", &integer), Ok(6));
    assert_eq!(width("99C", &integer), Ok(3));
    assert_eq!(width("9CRDB", &integer), Ok(5));
    assert_eq!(width("99XY", &integer), Ok(4));
    assert_eq!(
        parsed("9C9", &integer),
        Err((1, FormatProblem::BadCharacter { character: 'C' }))
    );
}

#[test]
fn parentheses_around_a_number_open_once_and_close_once() {
    let integer = SchemaType::Integer;
    assert_eq!(width("(999)", &integer), Ok(5));
    assert_eq!(width("(999", &integer), Ok(4), "an open one loads");
    for text in ["999)", "((9))", "(9)(9)", "((9)", "(9)("] {
        assert_eq!(
            width(text, &integer),
            Err(FormatProblem::UnclosedParenthesis),
            "{text}"
        );
    }
}

#[test]
fn a_trailing_sign_may_close_a_parenthesis_and_may_not_open_one() {
    let integer = SchemaType::Integer;
    assert_eq!(width("999-)", &integer), Ok(5));
    assert_eq!(width("999-(", &integer), Err(FormatProblem::BadSign));
}

#[test]
fn a_fraction_of_a_time_has_one_to_three_places() {
    let datetime = SchemaType::Datetime;
    let date = "99/99/9999 HH:MM:SS";
    for (places, columns) in [(1, 21), (2, 22), (3, 23)] {
        let format = format!("{date}.{}", "S".repeat(places));
        assert_eq!(
            parsed(&format, &datetime),
            Ok((
                columns,
                FormatKind::DateTime {
                    fraction_digits: u32::try_from(places).unwrap()
                }
            )),
            "{format}"
        );
    }
    assert_eq!(
        parsed(&format!("{date}.SSSS"), &datetime),
        Err((23, FormatProblem::BadTime))
    );
    for text in [".", ".X", ".x"] {
        assert_eq!(
            parsed(&format!("{date}{text}"), &datetime),
            Err((19, FormatProblem::BadTime)),
            "{text}"
        );
    }
}

#[test]
fn a_time_may_end_in_am_pm_or_one_letter_of_them() {
    let datetime = SchemaType::Datetime;
    let date = "99/99/9999 HH:MM:SS";
    for text in [" AM", " pm", " Am", " pM"] {
        assert_eq!(width(&format!("{date}{text}"), &datetime), Ok(22), "{text}");
    }
    for text in ["A", "a", "P", "p"] {
        assert_eq!(width(&format!("{date}{text}"), &datetime), Ok(20), "{text}");
    }
    for text in ["X", "  x"] {
        assert!(
            width(&format!("{date}{text}"), &datetime).is_err(),
            "{text}"
        );
    }
}
