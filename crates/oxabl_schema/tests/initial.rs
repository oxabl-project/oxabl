use std::path::PathBuf;

use oxabl_schema::{Field, InitialProblem, InitialValue, SchemaLoader, fold_atom};
use oxabl_workspace::InMemoryFileSystem;

fn field(data_type: &str, format: Option<&str>, decimals: Option<u32>, initial: &str) -> Field {
    let mut source = format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\nADD FIELD \"f\" OF \"t\" AS {data_type}\n"
    );
    if let Some(format) = format {
        source.push_str(&format!("  FORMAT \"{format}\"\n"));
    }
    if let Some(decimals) = decimals {
        source.push_str(&format!("  DECIMALS {decimals}\n"));
    }
    source.push_str(&format!("  INITIAL {initial}\n"));
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/case.df"), source);
    let (schema, diagnostics) = SchemaLoader::load_files(&[PathBuf::from("/case.df")], &fs);
    assert!(
        diagnostics
            .iter()
            .all(|diagnostic| diagnostic.severity != oxabl_common::Severity::Error),
        "{data_type} {format:?} {initial}: {diagnostics:#?}"
    );
    let table = schema
        .get(&fold_atom("t"))
        .expect("the synthetic table must load");
    table
        .get_field(&fold_atom("f"))
        .expect("the synthetic field must load")
        .clone()
}

fn initial(data_type: &str, initial: &str) -> Result<Option<InitialValue>, InitialProblem> {
    oxabl_schema::parse_initial(&field(data_type, None, None, initial))
}

fn formatted(
    data_type: &str,
    format: &str,
    initial: &str,
) -> Result<Option<InitialValue>, InitialProblem> {
    oxabl_schema::parse_initial(&field(data_type, Some(format), None, initial))
}

#[test]
fn no_initial_and_unknown_are_distinct() {
    assert_eq!(initial("integer", "?"), Ok(Some(InitialValue::Unknown)));
    assert_eq!(initial("blob", "?"), Ok(Some(InitialValue::Unknown)));
    let mut field = field("integer", None, None, "1");
    field.initial = None;
    assert_eq!(oxabl_schema::parse_initial(&field), Ok(None));
}

#[test]
fn integer_values_cover_the_signed_32_bit_range() {
    // Step I01: a non-number is refused.
    assert_eq!(
        initial("integer", "\"abc\""),
        Err(InitialProblem::NotANumber)
    );
    // Step I02: 2147483648 is refused.
    assert_eq!(
        initial("integer", "\"2147483648\""),
        Err(InitialProblem::OutOfRange {
            min: i64::from(i32::MIN),
            max: i64::from(i32::MAX),
        })
    );
    assert_eq!(
        initial("integer", "\"2147483647\""),
        Ok(Some(InitialValue::Integer(2_147_483_647)))
    );
    assert_eq!(
        initial("integer", "\"-2147483648\""),
        Ok(Some(InitialValue::Integer(-2_147_483_648)))
    );
    assert_eq!(
        initial("integer", "\"-2147483649\""),
        Err(InitialProblem::OutOfRange {
            min: i64::from(i32::MIN),
            max: i64::from(i32::MAX),
        })
    );
    assert_eq!(
        initial("integer", "\"+42\""),
        Ok(Some(InitialValue::Integer(42)))
    );
    assert_eq!(
        initial("integer", "\"1.0\""),
        Err(InitialProblem::NotANumber)
    );
    assert_eq!(
        initial("integer", "\"?\""),
        Ok(Some(InitialValue::Raw("?".to_string())))
    );
}

/// OpenEdge 12.8.9 loads these integers (I13 to I17), so they are valid.
#[test]
fn an_integer_that_openedge_loads_in_a_loose_form_is_valid() {
    // I13: a plus sign
    assert_eq!(
        initial("integer", "\"+5\""),
        Ok(Some(InitialValue::Integer(5)))
    );
    // I14: a leading blank
    assert_eq!(
        initial("integer", "\" 5\""),
        Ok(Some(InitialValue::Integer(5)))
    );
    // I15: a thousands separator
    assert_eq!(
        initial("integer", "\"1,000\""),
        Ok(Some(InitialValue::Raw("1,000".to_string())))
    );
    // I16: no digits, which the dictionary stores as 0
    assert_eq!(
        initial("integer", "\"\""),
        Ok(Some(InitialValue::Integer(0)))
    );
    // I17: a quoted question mark
    assert_eq!(
        initial("integer", "\"?\""),
        Ok(Some(InitialValue::Raw("?".to_string())))
    );
    // Not run: a trailing blank, a misplaced comma, an int64 in the same forms.
    for text in ["\"5 \"", "\"1,00\"", "\"1,0000\"", "\",000\""] {
        assert_eq!(
            initial("integer", text),
            Err(InitialProblem::NotANumber),
            "{text}"
        );
    }
    assert_eq!(initial("int64", "\" 5\""), Err(InitialProblem::NotANumber));
}

#[test]
fn int64_values_cover_the_signed_64_bit_range() {
    // Step I03: 9223372036854775808 is refused.
    assert_eq!(
        initial("int64", "\"9223372036854775808\""),
        Err(InitialProblem::OutOfRange {
            min: i64::MIN,
            max: i64::MAX,
        })
    );
    assert_eq!(
        initial("int64", "\"9223372036854775807\""),
        Ok(Some(InitialValue::Integer(i64::MAX)))
    );
    assert_eq!(
        initial("int64", "\"-9223372036854775808\""),
        Ok(Some(InitialValue::Integer(i64::MIN)))
    );
}

#[test]
fn decimal_values_are_normalized_and_checked() {
    assert_eq!(
        initial("decimal", "\"+001.25\""),
        Ok(Some(InitialValue::Decimal("1.25".to_string())))
    );
    assert_eq!(
        initial("decimal", "\"-0.50\""),
        Ok(Some(InitialValue::Decimal("-0.50".to_string())))
    );
    assert_eq!(
        initial("decimal", "\".5\""),
        Ok(Some(InitialValue::Decimal("0.5".to_string())))
    );
    assert_eq!(
        initial("decimal", "\"-0.00\""),
        Ok(Some(InitialValue::Decimal("0.00".to_string())))
    );
    // Step I04: two decimal points are refused.
    assert_eq!(
        initial("decimal", "\"1.2.3\""),
        Err(InitialProblem::NotANumber)
    );
    assert_eq!(
        initial("decimal", "\"abc\""),
        Err(InitialProblem::NotANumber)
    );
    // I11: more places than DECIMALS is loaded.
    assert_eq!(
        oxabl_schema::parse_initial(&field("decimal", None, Some(2), "\"1.234\"")),
        Ok(Some(InitialValue::Decimal("1.234".to_string())))
    );
    // I19: an exponent is refused.
    assert_eq!(
        initial("decimal", "\"1e5\""),
        Err(InitialProblem::NotANumber)
    );
}

#[test]
fn logical_values_use_the_format_texts_and_the_compiler_words() {
    // Step I05: a word outside yes/no is refused.
    assert_eq!(
        formatted("logical", "yes/no", "\"maybe\""),
        Err(InitialProblem::NotLogical {
            true_text: "yes".to_string(),
            false_text: "no".to_string(),
        })
    );
    // Step I06: the compiler also accepts yes/no with a Y/N format.
    assert_eq!(
        formatted("logical", "Y/N", "\"yes\""),
        Ok(Some(InitialValue::Logical(true)))
    );
    assert_eq!(
        formatted("logical", "Y/N", "\"N\""),
        Ok(Some(InitialValue::Logical(false)))
    );
    // I21: TRUE under a Y/N format is loaded. I22: 1 is refused.
    assert_eq!(
        formatted("logical", "Y/N", "\"TRUE\""),
        Ok(Some(InitialValue::Logical(true)))
    );
    assert!(matches!(
        initial("logical", "\"1\""),
        Err(InitialProblem::NotLogical { .. })
    ));
    assert_eq!(
        formatted("logical", "yes/no", "\"TRUE\""),
        Ok(Some(InitialValue::Logical(true)))
    );
    assert_eq!(
        formatted("logical", "yes/no", "\"false\""),
        Ok(Some(InitialValue::Logical(false)))
    );
    // F04: two slashes make the format bad, so the value is not judged.
    assert_eq!(
        formatted("logical", "yes/no/maybe", "\"yes\""),
        Err(InitialProblem::BadFormat(
            oxabl_schema::FormatProblem::TwoSlashes
        ))
    );
}

/// H01 to H06: OpenEdge 12.8.9 loads an abbreviation of a logical word.
#[test]
fn a_logical_value_may_be_an_abbreviation_of_a_word() {
    let cases = [
        ("H01", "SUPPLEMENT/", "N", false),
        ("H02", "SUPPLEMENT/", "S", true),
        ("H03", "SUPPLEMENT/", "SUPP", true),
        ("H04", "SUPPLEMENT/", "y", true),
        ("H06", "Y/N", "n", false),
        ("", "yes/no", "tr", true),
        ("", "yes/no", "Fal", false),
    ];
    for (id, format, value, expected) in cases {
        assert_eq!(
            formatted("logical", format, &format!("\"{value}\"")),
            Ok(Some(InitialValue::Logical(expected))),
            "{id} {format} {value}"
        );
    }
    assert_eq!(
        initial("logical", "\"t\""),
        Ok(Some(InitialValue::Logical(true)))
    );
    // H05 and L01: not a prefix of any word.
    for (id, format, value) in [
        ("H05", "SUPPLEMENT/", "x"),
        ("L01", "yes/no", "maybe"),
        ("", "SUPPLEMENT/", "SUPPLEMENTS"),
        ("", "yes/no", "yess"),
    ] {
        assert!(
            matches!(
                formatted("logical", format, &format!("\"{value}\"")),
                Err(InitialProblem::NotLogical { .. })
            ),
            "{id} {format} {value}"
        );
    }
    // No run for an empty value: it stays unread, and DF002 has no row for it.
    assert!(matches!(
        formatted("logical", "Y/N", "\"\""),
        Err(InitialProblem::NotLogical { .. })
    ));
}

#[test]
fn date_values_are_read_as_month_day_year() {
    // Step I07: an impossible month and day are refused.
    assert_eq!(
        formatted("date", "99/99/9999", "\"13/45/2020\""),
        Err(InitialProblem::NotADate)
    );
    // Step I08: TODAY is accepted.
    assert_eq!(
        formatted("date", "99/99/9999", "\"TODAY\""),
        Ok(Some(InitialValue::Today))
    );
    assert_eq!(
        formatted("date", "99/99/9999", "\"12/31/2020\""),
        Ok(Some(InitialValue::Date {
            year: 2020,
            month: 12,
            day: 31,
        }))
    );
    assert_eq!(
        formatted("date", "99/99/9999", "\"02/29/2020\""),
        Ok(Some(InitialValue::Date {
            year: 2020,
            month: 2,
            day: 29,
        }))
    );
    assert_eq!(
        formatted("date", "99/99/9999", "\"02/29/2021\""),
        Err(InitialProblem::NotADate)
    );
    assert_eq!(
        formatted("date", "99/99/99", "\"12/31/49\""),
        Ok(Some(InitialValue::Date {
            year: 2049,
            month: 12,
            day: 31,
        }))
    );
    assert_eq!(
        formatted("date", "99/99/99", "\"12/31/50\""),
        Ok(Some(InitialValue::Date {
            year: 1950,
            month: 12,
            day: 31,
        }))
    );
    assert_eq!(
        formatted("date", "99/99/9999", "\"?\""),
        Err(InitialProblem::NotADate)
    );
    // I25: a day that the month does not have.
    assert_eq!(
        formatted("date", "99/99/9999", "\"2/30/2020\""),
        Err(InitialProblem::NotADate)
    );
    // I24: the year first, under a format that separates with `/`.
    assert_eq!(
        formatted("date", "99/99/9999", "\"2020-12-31\""),
        Err(InitialProblem::NotADate)
    );
    // I23: `/` under a format that separates with `-` is loaded.
    assert_eq!(
        formatted("date", "99-99-9999", "\"12/31/2020\""),
        Ok(Some(InitialValue::Date {
            year: 2020,
            month: 12,
            day: 31,
        }))
    );
    assert_eq!(
        formatted("date", "99-99-9999", "\"12-31-2020\""),
        Ok(Some(InitialValue::Date {
            year: 2020,
            month: 12,
            day: 31,
        }))
    );
}

#[test]
fn a_date_part_may_have_fewer_digits_than_the_format() {
    // OpenEdge 12.8.9 loads `1/1/2020` for `99/99/9999`.
    assert_eq!(
        formatted("date", "99/99/9999", "\"1/1/2020\""),
        Ok(Some(InitialValue::Date {
            year: 2020,
            month: 1,
            day: 1,
        }))
    );
    // A part has at least one digit, at most the width, and the separators match.
    for text in ["\"//2020\"", "\"1/1/\"", "\"123/1/2020\"", "\"1-1-2020\""] {
        assert_eq!(
            formatted("date", "99/99/9999", text),
            Err(InitialProblem::NotADate),
            "{text}"
        );
    }
}

/// A `.df` field with `FORMAT "99/99/9999"` and a short year. OpenEdge 12.8.9
/// loaded `12/31/99`, `1/1/20` and `1/1/202` and gave the dates 1999, 2020 and
/// year 202. The other rows were not loaded: they follow the documented year
/// window (`-yy` 1950 by default), where one or two digits take the window and
/// three digits are the year.
#[test]
fn a_short_year_in_a_four_digit_place_takes_the_year_window() {
    for (text, year, month, day) in [
        ("\"12/31/99\"", 1999, 12, 31),
        ("\"1/1/20\"", 2020, 1, 1),
        ("\"1/1/202\"", 202, 1, 1),
        ("\"1/1/49\"", 2049, 1, 1),
        ("\"1/1/50\"", 1950, 1, 1),
        ("\"1/1/0\"", 2000, 1, 1),
        ("\"1/1/5\"", 2005, 1, 1),
        ("\"1/1/1999\"", 1999, 1, 1),
    ] {
        assert_eq!(
            formatted("date", "99/99/9999", text),
            Ok(Some(InitialValue::Date { year, month, day })),
            "{text}"
        );
    }
}

#[test]
fn datetime_values_accept_now_and_a_value_in_the_field_format() {
    // Step I09: NOW is accepted.
    assert_eq!(
        formatted("datetime", "99/99/9999 HH:MM:SS.SSS", "\"NOW\""),
        Ok(Some(InitialValue::Now))
    );
    assert_eq!(
        formatted(
            "datetime",
            "99/99/9999 HH:MM:SS.SSS",
            "\"12/31/2020 23:59:59.123\""
        ),
        Ok(Some(InitialValue::DateTime(
            "12/31/2020 23:59:59.123".to_string()
        )))
    );
    assert_eq!(
        formatted(
            "datetime-tz",
            "99/99/9999 HH:MM:SS.SSS+HH:MM",
            "\"12/31/2020 23:59:59.123-05:00\""
        ),
        Ok(Some(InitialValue::DateTime(
            "12/31/2020 23:59:59.123-05:00".to_string()
        )))
    );
    assert_eq!(
        formatted(
            "datetime",
            "99/99/9999 HH:MM:SS.SSS",
            "\"12/31/2020 25:00:00.000\""
        ),
        Err(InitialProblem::NotADate)
    );
    // I27: a date-time with no zone is loaded.
    assert_eq!(
        formatted(
            "datetime-tz",
            "99/99/9999 HH:MM:SS.SSS+HH:MM",
            "\"01/01/2020 10:00:00.000\""
        ),
        Ok(Some(InitialValue::DateTime(
            "01/01/2020 10:00:00.000".to_string()
        )))
    );
    // I26: a time that stops after the minutes is loaded.
    assert_eq!(
        formatted("datetime", "99/99/9999 HH:MM:SS", "\"01/01/2020 10:00\""),
        Ok(Some(InitialValue::DateTime("01/01/2020 10:00".to_string())))
    );
    // Not run: a time that stops before the minutes, and a part past its end.
    for text in [
        "\"01/01/2020 10\"",
        "\"01/01/2020 10:0\"",
        "\"01/01/2020 10:00:00:00\"",
    ] {
        assert_eq!(
            formatted("datetime", "99/99/9999 HH:MM:SS", text),
            Err(InitialProblem::NotADate),
            "{text}"
        );
    }
}

#[test]
fn character_raw_and_lob_values_follow_their_types() {
    assert_eq!(
        initial("character", "\"hello\""),
        Ok(Some(InitialValue::Character("hello".to_string())))
    );
    // A quoted question mark is a one-character string, not the unknown value.
    assert_eq!(
        initial("character", "\"?\""),
        Ok(Some(InitialValue::Character("?".to_string())))
    );
    assert_eq!(
        initial("raw", "\"abc\""),
        Ok(Some(InitialValue::Raw("abc".to_string())))
    );
    // Step I10: a BLOB INITIAL is refused unless it is the bare unknown value.
    assert_eq!(initial("blob", "\"x\""), Err(InitialProblem::NotForType));
    assert_eq!(initial("clob", "\"x\""), Err(InitialProblem::NotForType));
    assert_eq!(initial("blob", "\"?\""), Err(InitialProblem::NotForType));
}

#[test]
fn a_format_that_does_not_fit_its_type_is_bad_format() {
    assert!(matches!(
        formatted("date", "x(8)", "\"12/31/2020\""),
        Err(InitialProblem::BadFormat(_))
    ));
    assert!(matches!(
        formatted("logical", "99/99/9999", "\"yes\""),
        Err(InitialProblem::BadFormat(_))
    ));
}
