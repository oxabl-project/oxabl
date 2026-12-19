//! `parse_initial` at the edges of its rules: each word that a logical value
//! may be, the last day of each month, the first year, and a time zone. All
//! inputs are synthetic.

use std::path::PathBuf;

use oxabl_schema::{Field, InitialProblem, InitialValue, SchemaLoader, fold_atom, parse_initial};
use oxabl_workspace::InMemoryFileSystem;

fn field(data_type: &str, format: Option<&str>, initial: &str) -> Field {
    let mut source = format!(
        "ADD TABLE \"t\"\n  AREA \"Schema Area\"\nADD FIELD \"f\" OF \"t\" AS {data_type}\n"
    );
    if let Some(format) = format {
        source.push_str(&format!("  FORMAT \"{format}\"\n"));
    }
    source.push_str(&format!("  INITIAL \"{initial}\"\n"));
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/case.df"), source);
    let (schema, _) = SchemaLoader::load_files(&[PathBuf::from("/case.df")], &fs);
    schema
        .get(&fold_atom("t"))
        .expect("the synthetic table must load")
        .get_field(&fold_atom("f"))
        .expect("the synthetic field must load")
        .clone()
}

fn value(
    data_type: &str,
    format: Option<&str>,
    initial: &str,
) -> Result<Option<InitialValue>, InitialProblem> {
    parse_initial(&field(data_type, format, initial))
}

fn logical(format: Option<&str>, initial: &str) -> Option<bool> {
    match value("logical", format, initial) {
        Ok(Some(InitialValue::Logical(truth))) => Some(truth),
        Err(InitialProblem::NotLogical { .. }) => None,
        other => panic!("{other:?}"),
    }
}

#[test]
fn the_default_words_of_a_logical_value() {
    for text in ["yes", "YES", "true", "TRUE", "y", "t"] {
        assert_eq!(logical(None, text), Some(true), "{text}");
    }
    for text in ["no", "NO", "false", "FALSE", "n", "f"] {
        assert_eq!(logical(None, text), Some(false), "{text}");
    }
    assert_eq!(logical(None, "maybe"), None);
}

#[test]
fn the_words_of_a_format_are_logical_values_beside_the_default_words() {
    let format = Some("ja/nein");
    for text in ["ja", "JA", "yes", "true", "j"] {
        assert_eq!(logical(format, text), Some(true), "{text}");
    }
    for text in ["nein", "NEIN", "no", "false", "ne"] {
        assert_eq!(logical(format, text), Some(false), "{text}");
    }
    assert_eq!(logical(format, "other"), None);
}

#[test]
fn a_whole_false_word_wins_over_the_start_of_a_true_word() {
    // `no` is a whole false word and the start of the true word `north`: the
    // whole word is read first, and only then the start of a word.
    let format = Some("north/nay");
    assert_eq!(logical(format, "no"), Some(false));
    assert_eq!(logical(format, "NO"), Some(false));
    assert_eq!(logical(format, "nay"), Some(false));
    assert_eq!(logical(format, "nort"), Some(true));
    assert_eq!(logical(format, "north"), Some(true));
    let format = Some("falsehood/nay");
    assert_eq!(logical(format, "false"), Some(false));
    assert_eq!(logical(format, "falseh"), Some(true));
}

#[test]
fn a_date_exists_on_the_last_day_of_its_month_and_not_after() {
    let date = |text: &str| match value("date", Some("99/99/9999"), text) {
        Ok(Some(InitialValue::Date { year, month, day })) => Some((year, month, day)),
        Err(InitialProblem::NotADate) => None,
        other => panic!("{other:?}"),
    };
    for (last, month) in [(30, 4), (30, 6), (30, 9), (30, 11), (31, 1), (31, 12)] {
        assert_eq!(
            date(&format!("{month:02}/{last}/2024")),
            Some((2024, month, last)),
            "{month}/{last}"
        );
    }
    for month in [4, 6, 9, 11] {
        assert_eq!(date(&format!("{month:02}/31/2024")), None, "{month}/31");
    }
    assert_eq!(date("02/29/2024"), Some((2024, 2, 29)));
    assert_eq!(date("02/29/2023"), None);
    assert_eq!(date("02/29/1900"), None);
    assert_eq!(date("02/29/2000"), Some((2000, 2, 29)));
    assert_eq!(date("02/28/2023"), Some((2023, 2, 28)));
}

#[test]
fn a_date_needs_a_year_a_month_and_a_day() {
    let valid = |text: &str| matches!(value("date", Some("99/99/9999"), text), Ok(Some(_)));
    assert!(valid("01/01/0001"));
    assert!(!valid("01/01/0000"));
    assert!(!valid("13/01/2024"));
    assert!(!valid("00/01/2024"));
    assert!(!valid("01/00/2024"));
    assert!(valid("12/31/2024"));
    assert!(valid("01/01/2024"));
}

#[test]
fn a_datetime_with_a_zone_is_read_through_the_zone() {
    let time = |format: &str, text: &str| value("datetime-tz", Some(format), text);
    let same = |format: &str, text: &str| {
        assert_eq!(
            time(format, text),
            Ok(Some(InitialValue::DateTime(text.to_string()))),
            "{format}: {text}"
        );
    };
    same("99/99/9999 HH:MM:SS+HH:MM", "01/02/2024 10:20:30+01:00");
    same(
        "99/99/9999 HH:MM:SS.SSS+HH:MM",
        "01/02/2024 10:20:30.123+01:00",
    );
    same("99/99/9999 HH:MM+HH:MM AM", "01/02/2024 10:20+01:00 AM");
    // A time may stop before its zone.
    same("99/99/9999 HH:MM:SS+HH:MM", "01/02/2024 10:20:30");
    assert_eq!(
        time("99/99/9999 HH:MM:SS+HH:MM", "01/02/2024 10:20:30+01"),
        Err(InitialProblem::NotADate)
    );
    assert_eq!(
        time("99/99/9999 HH:MM+HH:MM AM", "01/02/2024 10:20+01:00 XM"),
        Err(InitialProblem::NotADate)
    );
}

#[test]
fn the_meridiem_of_a_time_follows_its_format() {
    let time = |format: &str, text: &str| value("datetime", Some(format), text);
    let same = |format: &str, text: &str| {
        assert_eq!(
            time(format, text),
            Ok(Some(InitialValue::DateTime(text.to_string()))),
            "{format}: {text}"
        );
    };
    let refused = |format: &str, text: &str| {
        assert_eq!(
            time(format, text),
            Err(InitialProblem::NotADate),
            "{format}: {text}"
        );
    };
    // A lone `A` in the format is a marker of two letters with no space before.
    same("99/99/9999 HH:MMA", "01/02/2024 10:30AM");
    same("99/99/9999 HH:MM:SSA", "01/02/2024 10:30:00PM");
    refused("99/99/9999 HH:MMA", "01/02/2024 10:30A");
    // `PM` is a marker in `AM` format.
    same("99/99/9999 HH:MM:SS AM", "01/02/2024 10:30:00 PM");
    // The spaces that follow a marker are literals of the format.
    same("99/99/9999 HH:MM AM  ", "01/02/2024 10:30 AM  ");
    // A part of the clock is all digits: a character before `0` or after `9`
    // that would still give a small number is no digit.
    for text in [
        "01/02/2024 1:30",
        "01/02/2024 /1:30",
        "01/02/2024 10:3:",
        "01/02/2024 1 :30",
    ] {
        refused("99/99/9999 HH:MM", text);
    }
    // The marker needs hours of a 12-hour clock.
    refused("99/99/9999 HH:MM AM", "01/02/2024 13:30 PM");
}
