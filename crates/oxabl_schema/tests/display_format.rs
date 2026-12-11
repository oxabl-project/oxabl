use oxabl_schema::{FormatKind, FormatProblem, SchemaType, parse_display_format};

fn width(format: &str, data_type: &SchemaType) -> Result<u32, FormatProblem> {
    parse_display_format(format, data_type)
        .map(|parsed| parsed.width)
        .map_err(|error| error.problem)
}

#[test]
fn character_formats_count_their_display_columns() {
    let cases = [
        // ABL Reference, FORMAT phrase / Display formats: X is any character.
        ("x(20)", 20),
        // ABL Reference, FORMAT phrase / Display formats: ! shows a letter upper case.
        ("!(5)", 5),
        // ABL Reference, FORMAT phrase / Display formats: fill characters are shown as written.
        ("999-99-9999", 11),
        // ABL Reference, FORMAT phrase / Display formats: each x is one column.
        ("xx:xx", 5),
        // ABL Reference, FORMAT phrase / Display formats: repeat counts are case-insensitive.
        ("X(12)", 12),
        // ABL Reference, FORMAT phrase / Display formats: a repeat is a count of columns.
        ("X(200)", 200),
        // ABL Reference, FORMAT phrase / Display formats: ordinary text is fill.
        ("abc", 3),
        // ABL Reference, FORMAT phrase / Display formats: a repeat is of the preceding code.
        ("A(2)9", 3),
        // ABL Reference, FORMAT phrase / Display formats: N accepts letters and digits.
        ("N(4)", 4),
        // ABL Reference, FORMAT phrase / Display formats: all non-code characters are fill.
        ("(999) 999-9999", 14),
    ];
    for (format, expected) in cases {
        assert_eq!(
            width(format, &SchemaType::Character),
            Ok(expected),
            "{format}"
        );
    }
}

#[test]
fn character_format_errors_are_typed() {
    let cases = [
        // ABL Reference, FORMAT phrase / Display formats: a format is not empty.
        ("", FormatProblem::Empty),
        // ABL Reference, FORMAT phrase / Display formats: a repeat needs a count.
        ("x(0)", FormatProblem::BadRepeat),
        // ABL Reference, FORMAT phrase / Display formats: a repeat needs its closing parenthesis.
        ("x(12", FormatProblem::BadRepeat),
        // ABL Reference, FORMAT phrase / Display formats: a repeat needs digits.
        ("x(abc)", FormatProblem::BadRepeat),
        // ABL Reference, FORMAT phrase / Display formats: a repeat count is bounded.
        ("x(99999999999)", FormatProblem::RepeatOverflow),
        // ABL Reference, FORMAT phrase / Display formats: the width is bounded.
        ("x(32001)", FormatProblem::RepeatOverflow),
    ];
    for (format, expected) in cases {
        assert_eq!(
            width(format, &SchemaType::Character),
            Err(expected),
            "{format}"
        );
    }
}

#[test]
fn numeric_formats_count_digits_separators_and_sign_characters() {
    let cases = [
        // ABL Reference, FORMAT phrase / Display formats: > suppresses leading zeroes.
        (">>>,>>9.99", 10),
        // ABL Reference, FORMAT phrase / Display formats: parentheses show a negative value.
        ("(>>9)", 5),
        // ABL Reference, FORMAT phrase / Display formats: a leading minus is the sign.
        ("->,>>>,>>9", 10),
        // ABL Reference, FORMAT phrase / Display formats: z blanks a leading zero.
        ("zzzzzzzzz9", 10),
        // ABL Reference, FORMAT phrase / Display formats: * asterisks a leading zero.
        ("***,**9", 7),
        // ABL Reference, FORMAT phrase / Display formats: a comma groups thousands.
        (">>,>>9", 6),
        // ABL Reference, FORMAT phrase / Display formats: a decimal point has a place.
        (">>9.99", 6),
        // ABL Reference, FORMAT phrase / Display formats: < floats with >.
        (">>>9.<<", 7),
        // ABL Reference, FORMAT phrase / Display formats: a trailing sign is one column.
        (">>9.99-", 7),
        // ABL Reference, FORMAT phrase / Display formats: a trailing CR is two columns.
        (">>9CR", 5),
        // ABL Reference, FORMAT phrase / Display formats: a trailing DB is two columns.
        (">>9DB", 5),
        // ABL Reference, FORMAT phrase / Display formats: a trailing DR is two columns.
        (">>9DR", 5),
        // ABL Reference, FORMAT phrase / Display formats: currency signs are literals.
        ("$>>,>>>,>>>", 11),
        // ABL Reference, FORMAT phrase / Display formats: percent signs are literals.
        (">>9%", 4),
        // ABL Reference, FORMAT phrase / Display formats: a digit code repeats.
        ("9(4).9(2)", 7),
    ];
    for (format, expected) in cases {
        assert_eq!(
            width(format, &SchemaType::Decimal),
            Ok(expected),
            "{format}"
        );
    }
}

#[test]
fn numeric_kind_counts_integer_digits_and_decimals() {
    let parsed = parse_display_format(">>>,>>9.99", &SchemaType::Decimal).unwrap();
    assert_eq!(
        parsed.kind,
        FormatKind::Numeric {
            digits: 6,
            decimals: 2
        }
    );
    let decimal = parse_display_format(">>9.<<", &SchemaType::Decimal).unwrap();
    assert_eq!(
        decimal.kind,
        FormatKind::Numeric {
            digits: 3,
            decimals: 2
        }
    );
}

#[test]
fn numeric_format_errors_are_typed() {
    let cases = [
        // ABL Reference, FORMAT phrase / Display formats: one sign form only.
        ("->>9-", FormatProblem::TwoSigns),
        // ABL Reference, FORMAT phrase / Display formats: one decimal point only.
        ("99.99.9", FormatProblem::TwoDecimalPoints),
        // ABL Reference, FORMAT phrase / Display formats: parentheses close.
        ("(>>9", FormatProblem::UnclosedParenthesis),
        // ABL Reference, FORMAT phrase / Display formats: parentheses open.
        (">>9)", FormatProblem::UnclosedParenthesis),
        // ABL Reference, FORMAT phrase / Display formats: a numeric format has a digit.
        ("$", FormatProblem::NoDigits),
        // ABL Reference, FORMAT phrase / Display formats: a repeat count is bounded.
        ("9(99999999999)", FormatProblem::RepeatOverflow),
        // ABL Reference, FORMAT phrase / Display formats: a sign comes before or after the digits.
        ("9-9", FormatProblem::BadSign),
        // ABL Reference, FORMAT phrase / Display formats: date punctuation is not numeric.
        ("99/99", FormatProblem::BadCharacter { character: '/' }),
    ];
    for (format, expected) in cases {
        assert_eq!(
            width(format, &SchemaType::Decimal),
            Err(expected),
            "{format}"
        );
    }
}

#[test]
fn numeric_formats_with_other_fill_are_refused() {
    // OpenEdge 12.8.9 refuses each of these with error 22.
    let cases = [
        ("999-99-9999", SchemaType::Integer, FormatProblem::BadSign),
        (
            "99:99",
            SchemaType::Integer,
            FormatProblem::BadCharacter { character: ':' },
        ),
        (
            "(999) 999-9999",
            SchemaType::Decimal,
            FormatProblem::BadSign,
        ),
    ];
    for (format, data_type, expected) in cases {
        assert_eq!(width(format, &data_type), Err(expected), "{format}");
    }
}

#[test]
fn logical_formats_take_the_longer_text_as_width() {
    let yes_no = parse_display_format("yes/no", &SchemaType::Logical).unwrap();
    assert_eq!(yes_no.width, 3);
    assert_eq!(
        yes_no.kind,
        FormatKind::Logical {
            true_text: "yes".to_string(),
            false_text: "no".to_string()
        }
    );
    let true_false = parse_display_format("true/false", &SchemaType::Logical).unwrap();
    assert_eq!(true_false.width, 5);
    let short = parse_display_format("Y/N", &SchemaType::Logical).unwrap();
    assert_eq!(short.width, 1);
    // ABL Reference, FORMAT phrase / Display formats: a tilde escapes a slash.
    let escaped = parse_display_format("yes~/no/maybe", &SchemaType::Logical).unwrap();
    assert_eq!(
        escaped.kind,
        FormatKind::Logical {
            true_text: "yes/no".to_string(),
            false_text: "maybe".to_string()
        }
    );
}

#[test]
fn logical_format_errors_are_typed() {
    let cases = [
        // ABL Reference, FORMAT phrase / Display formats: one slash separates the texts.
        ("maybe", FormatProblem::MissingSlash),
        // ABL Reference, FORMAT phrase / Display formats: only one slash is allowed.
        ("yes/no/maybe", FormatProblem::TwoSlashes),
        // ABL Reference, FORMAT phrase / Display formats: the two texts cannot both be empty.
        ("/", FormatProblem::BadLogical),
        // ABL Reference, FORMAT phrase / Display formats: a trailing escape has no character.
        ("yes/no~", FormatProblem::BadLogical),
    ];
    for (format, expected) in cases {
        assert_eq!(
            width(format, &SchemaType::Logical),
            Err(expected),
            "{format}"
        );
    }
}

#[test]
fn date_formats_count_three_numeric_parts_and_their_separators() {
    let cases = [
        // ABL Reference, FORMAT phrase / Display formats: a two-digit year.
        ("99/99/99", 8),
        // ABL Reference, FORMAT phrase / Display formats: a four-digit year.
        ("99/99/9999", 10),
        // ABL Reference, FORMAT phrase / Display formats: dashes separate the parts.
        ("99-99-9999", 10),
        // ABL Reference, FORMAT phrase / Display formats: dots separate the parts.
        ("99.99.9999", 10),
    ];
    for (format, expected) in cases {
        assert_eq!(width(format, &SchemaType::Date), Ok(expected), "{format}");
    }
}

#[test]
fn datetime_formats_count_the_date_time_fraction_and_zone() {
    // ABL Reference, FORMAT phrase / Display formats: date, time and fractional seconds.
    let parsed = parse_display_format("99/99/9999 HH:MM:SS.SSS", &SchemaType::Datetime).unwrap();
    assert_eq!(parsed.width, 23);
    assert_eq!(parsed.kind, FormatKind::DateTime { fraction_digits: 3 });

    // ABL Reference, FORMAT phrase / Display formats: datetime-tz also shows the zone.
    let zoned =
        parse_display_format("99/99/9999 HH:MM:SS.SSS+HH:MM ", &SchemaType::DatetimeTz).unwrap();
    assert_eq!(zoned.width, 30);
    assert_eq!(zoned.kind, FormatKind::DateTimeTz { fraction_digits: 3 });

    // ABL Reference, FORMAT phrase / Display formats: minutes, seconds and fractions are optional.
    let minutes = parse_display_format("99/99/9999 HH:MM", &SchemaType::Datetime).unwrap();
    assert_eq!(minutes.width, 16);
    assert_eq!(minutes.kind, FormatKind::DateTime { fraction_digits: 0 });

    // ABL Reference, FORMAT phrase / Display formats: a meridiem marker has a place.
    let meridiem = parse_display_format("99/99/9999 HH:MM AM", &SchemaType::Datetime).unwrap();
    assert_eq!(meridiem.width, 19);
}

#[test]
fn format_errors_cover_type_mismatches_and_lengths() {
    assert_eq!(
        width(
            "x(8)",
            &SchemaType::Unknown(oxabl_lexer::oxabl_atom::OxablAtom::from("thing"))
        ),
        Err(FormatProblem::NotForType)
    );
    assert_eq!(
        width("x(8)", &SchemaType::Error),
        Err(FormatProblem::NotForType)
    );
    assert_eq!(
        width(&"x".repeat(1_025), &SchemaType::Character),
        Err(FormatProblem::TooLong)
    );
    assert_eq!(
        width("99/99/9999", &SchemaType::Datetime),
        Err(FormatProblem::MissingTime)
    );
    assert_eq!(
        width("99/99/9999 HH:MM:SS.SSS+HH:MM", &SchemaType::Datetime),
        Err(FormatProblem::NotForType)
    );
}

#[test]
fn every_repository_format_parses() {
    let repository = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let source =
        std::fs::read_to_string(repository.join("crates/oxabl_schema/fixtures/sp2k.df")).unwrap();
    for line in source.lines() {
        let Some(rest) = line.trim().strip_prefix("FORMAT \"") else {
            continue;
        };
        let Some(format) = rest.strip_suffix('"') else {
            continue;
        };
        let data_type = if format.starts_with("99/") && format.contains("HH:") {
            if format.contains("+HH:MM") {
                SchemaType::DatetimeTz
            } else {
                SchemaType::Datetime
            }
        } else if format.starts_with("99/") {
            SchemaType::Date
        } else if format == "yes/no" {
            SchemaType::Logical
        } else if format.starts_with("x(") || format.starts_with("X(") || format == "xx:xx" {
            SchemaType::Character
        } else {
            SchemaType::Decimal
        };
        assert!(
            parse_display_format(format, &data_type).is_ok(),
            "sp2k format {format:?} as {data_type:?}"
        );
    }
}

#[test]
fn short_inputs_never_panic_and_an_ok_width_is_positive() {
    let alphabet = [
        'X', 'N', 'A', '!', '9', 'z', 'Z', '*', '>', '<', ',', '.', '+', '-', '(', ')', '/', ':',
        'H', 'M', 'S', 'C', 'R', 'D', 'B', ' ', 'x', '1', '0',
    ];
    let types = [
        SchemaType::Integer,
        SchemaType::Int64,
        SchemaType::Decimal,
        SchemaType::Character,
        SchemaType::Longchar,
        SchemaType::Logical,
        SchemaType::Date,
        SchemaType::Datetime,
        SchemaType::DatetimeTz,
        SchemaType::Blob,
        SchemaType::Clob,
        SchemaType::Raw,
        SchemaType::Handle,
        SchemaType::Recid,
        SchemaType::Rowid,
        SchemaType::Unknown(oxabl_lexer::oxabl_atom::OxablAtom::from("thing")),
        SchemaType::Error,
    ];
    // Debug builds stop at three characters. Release builds, which the
    // acceptance command uses, cover every string of at most four.
    let max_len = if cfg!(debug_assertions) {
        3_usize
    } else {
        4_usize
    };
    for len in 0..=max_len {
        let total = alphabet.len().pow(u32::try_from(len).unwrap());
        for mut n in 0..total {
            let mut text = String::new();
            for _ in 0..len {
                text.push(alphabet[n % alphabet.len()]);
                n /= alphabet.len();
            }
            for data_type in &types {
                if let Ok(parsed) = parse_display_format(&text, data_type) {
                    assert!(parsed.width >= 1, "{text:?} as {data_type:?}");
                }
            }
        }
    }
}

#[test]
fn seeded_long_inputs_never_panic() {
    let alphabet = [
        'X', 'N', 'A', '!', '9', 'z', 'Z', '*', '>', '<', ',', '.', '+', '-', '(', ')', '/', ':',
        'H', 'M', 'S', 'C', 'R', 'D', 'B', ' ', 'x', '1', '0', '~', 'é',
    ];
    let types = [
        SchemaType::Integer,
        SchemaType::Int64,
        SchemaType::Decimal,
        SchemaType::Character,
        SchemaType::Longchar,
        SchemaType::Logical,
        SchemaType::Date,
        SchemaType::Datetime,
        SchemaType::DatetimeTz,
        SchemaType::Blob,
        SchemaType::Clob,
        SchemaType::Raw,
        SchemaType::Handle,
        SchemaType::Recid,
        SchemaType::Rowid,
        SchemaType::Unknown(oxabl_lexer::oxabl_atom::OxablAtom::from("thing")),
        SchemaType::Error,
    ];
    let mut state = 0x4d35_99ab_21c0_7e11_u64;
    for _ in 0..200_000_u32 {
        state = state
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        let len = usize::try_from((state >> 33) % 65).unwrap();
        let mut text = String::new();
        for _ in 0..len {
            state = state
                .wrapping_mul(6_364_136_223_846_793_005)
                .wrapping_add(1_442_695_040_888_963_407);
            let index = usize::try_from((state >> 33) % alphabet.len() as u64).unwrap();
            text.push(alphabet[index]);
        }
        for data_type in &types {
            if let Ok(parsed) = parse_display_format(&text, data_type) {
                assert!(parsed.width >= 1, "{text:?} as {data_type:?}");
            }
        }
    }
}
