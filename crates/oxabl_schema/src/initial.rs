//! A field's `INITIAL` value, checked against its schema type.
//!
//! A `.df` writes the initial value as text. The Data Dictionary refuses a
//! value that does not fit the field. This module reads the same value before
//! a load is asked to apply it.
//!
//! A date with a one or two digit year takes the year window of the session
//! (`-yy`). The value depends on that startup parameter. This module uses the
//! default, 1950, so `12/31/99` is in 1999 and `1/1/20` is in 2020.
//!
//! A value is invalid when OpenEdge refuses it, and not when this module finds
//! it odd. OpenEdge 12.8.9 loads these values, so they are valid: a decimal with
//! more places than `DECIMALS`, an integer with a leading blank, with a
//! thousands separator, with no digits at all or written as a quoted `?`, a date
//! with `/` under a format that separates with `-`, and a date-time that stops
//! after the minutes or before the zone. A logical value may also be an
//! abbreviation: a non-empty prefix of `yes`, `no`, `true`, `false` or a word of
//! the format, with no regard to case.

use crate::display_format::{DateLayout, FormatProblem, date_layout_prefix, parse_display_format};
use crate::progress::Progress;
use crate::{Field, SchemaType};

/// The typed initial value of a field.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InitialValue {
    Unknown,
    Today,
    Now,
    Integer(i64),
    Decimal(String),
    Logical(bool),
    Character(String),
    Date {
        year: i32,
        month: u8,
        day: u8,
    },
    DateTime(String),
    /// The text as written, for a value that has no typed reading here: the
    /// value of a `raw` field, and an integer that OpenEdge loads as a quoted
    /// `?` or with a thousands separator.
    Raw(String),
}

/// Why an `INITIAL` value is not valid for its field.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InitialProblem {
    NotANumber,
    OutOfRange {
        min: i64,
        max: i64,
    },
    NotLogical {
        true_text: String,
        false_text: String,
    },
    NotADate,
    NotForType,
    BadFormat(FormatProblem),
}

/// Read `field.initial`. `Ok(None)` means the field has no `INITIAL` attribute.
///
/// A bare `?` is the unknown value. A quoted `"?"` is a string: it is a
/// character value, and it is invalid for a number, a logical, a date or a
/// LOB field. Date values are read as month/day/year, the OpenEdge default
/// `-d mdy`.
pub fn parse_initial(field: &Field) -> Result<Option<InitialValue>, InitialProblem> {
    let Some(text) = field.initial.as_deref() else {
        return Ok(None);
    };
    if field.initial_is_unknown() {
        return Ok(Some(InitialValue::Unknown));
    }
    let value = match field.data_type {
        SchemaType::Integer => integer_field_value(text)?,
        SchemaType::Int64 => integer_value(text, i64::MIN, i64::MAX)?,
        SchemaType::Decimal => InitialValue::Decimal(decimal_value(text)?),
        SchemaType::Logical => InitialValue::Logical(logical_value(text, field.format.as_deref())?),
        SchemaType::Date => date_value(text, field.format.as_deref())?,
        SchemaType::Datetime => datetime_value(text, field.format.as_deref(), false)?,
        SchemaType::DatetimeTz => datetime_value(text, field.format.as_deref(), true)?,
        SchemaType::Character | SchemaType::Longchar => InitialValue::Character(text.to_string()),
        SchemaType::Raw => InitialValue::Raw(text.to_string()),
        SchemaType::Blob | SchemaType::Clob => return Err(InitialProblem::NotForType),
        SchemaType::Handle
        | SchemaType::Recid
        | SchemaType::Rowid
        | SchemaType::Unknown(_)
        | SchemaType::Error => return Err(InitialProblem::NotForType),
    };
    Ok(Some(value))
}

/// The value of an `integer` field. OpenEdge loads more than a plain number
/// here (I14 to I17): a leading blank, a thousands separator, no digits (stored
/// as 0) and a quoted `?`.
fn integer_field_value(text: &str) -> Result<InitialValue, InitialProblem> {
    if text.is_empty() {
        return Ok(InitialValue::Integer(0));
    }
    if text == "?" || has_thousands_separators(text) {
        return Ok(InitialValue::Raw(text.to_string()));
    }
    integer_value(
        text.trim_start_matches(' '),
        i64::from(i32::MIN),
        i64::from(i32::MAX),
    )
}

/// Groups of three digits after a first group of one to three, joined by commas:
/// `1,000`.
fn has_thousands_separators(text: &str) -> bool {
    let mut groups = text.split(',');
    let first = groups.next().unwrap_or_default();
    let mut rest = groups.peekable();
    let digits = |group: &str| group.bytes().all(|byte| byte.is_ascii_digit());
    (1..=3).contains(&first.len())
        && digits(first)
        && rest.peek().is_some()
        && rest.all(|group| group.len() == 3 && digits(group))
}

fn integer_value(text: &str, min: i64, max: i64) -> Result<InitialValue, InitialProblem> {
    let bytes = text.as_bytes();
    let (negative, digits) = match bytes.split_first() {
        Some((&b'-', rest)) => (true, rest),
        Some((&b'+', rest)) => (false, rest),
        _ => (false, bytes),
    };
    if digits.is_empty() || !digits.iter().all(u8::is_ascii_digit) {
        return Err(InitialProblem::NotANumber);
    }
    let magnitude = digits.iter().try_fold(0_i128, |value, digit| {
        value
            .checked_mul(10)
            .and_then(|value| value.checked_add(i128::from(digit - b'0')))
    });
    let value = match magnitude {
        Some(magnitude) if negative => magnitude.checked_neg(),
        Some(magnitude) => Some(magnitude),
        None => None,
    };
    let min = i128::from(min);
    let max = i128::from(max);
    match value {
        Some(value) if (min..=max).contains(&value) => {
            let value = i64::try_from(value).map_err(|_| InitialProblem::OutOfRange {
                min: i64::MIN,
                max: i64::MAX,
            })?;
            Ok(InitialValue::Integer(value))
        }
        Some(_) | None => Err(InitialProblem::OutOfRange {
            min: i64::try_from(min).unwrap_or(i64::MIN),
            max: i64::try_from(max).unwrap_or(i64::MAX),
        }),
    }
}

fn decimal_value(text: &str) -> Result<String, InitialProblem> {
    let bytes = text.as_bytes();
    let (negative, unsigned) = match bytes.split_first() {
        Some((b'-', rest)) => (true, rest),
        Some((b'+', rest)) => (false, rest),
        _ => (false, bytes),
    };
    let mut parts = unsigned.split(|byte| *byte == b'.');
    let integer = parts.next().unwrap_or_default();
    let fraction = parts.next();
    if parts.next().is_some()
        || (integer.is_empty() && fraction.is_none_or(|part| part.is_empty()))
        || !integer.iter().all(u8::is_ascii_digit)
        || !fraction.is_none_or(|part| part.iter().all(u8::is_ascii_digit))
    {
        return Err(InitialProblem::NotANumber);
    }
    // More places than `DECIMALS` is loaded (I11), so it is not a problem.
    let fraction = fraction.unwrap_or_default();
    let mut normalized = String::new();
    if negative && has_nonzero_digit(integer, fraction) {
        normalized.push('-');
    }
    let integer = trim_leading_zeroes(integer);
    if integer.is_empty() {
        normalized.push('0');
    } else {
        normalized.push_str(integer);
    }
    if !fraction.is_empty() {
        normalized.push('.');
        // The bytes are ASCII digits, checked above.
        normalized.push_str(std::str::from_utf8(fraction).unwrap_or_default());
    }
    Ok(normalized)
}

fn has_nonzero_digit(integer: &[u8], fraction: &[u8]) -> bool {
    integer.iter().chain(fraction).any(|digit| *digit != b'0')
}

fn trim_leading_zeroes(digits: &[u8]) -> &str {
    let first = digits
        .iter()
        .position(|digit| *digit != b'0')
        .unwrap_or(digits.len());
    std::str::from_utf8(&digits[first..]).unwrap_or_default()
}

fn logical_value(text: &str, format: Option<&str>) -> Result<bool, InitialProblem> {
    let (true_text, false_text) = match format {
        Some(format) => {
            let parsed = parse_display_format(format, &SchemaType::Logical)
                .map_err(|error| InitialProblem::BadFormat(error.problem))?;
            match parsed.kind {
                crate::display_format::FormatKind::Logical {
                    true_text,
                    false_text,
                } => (true_text, false_text),
                _ => return Err(InitialProblem::NotForType),
            }
        }
        None => ("yes".to_string(), "no".to_string()),
    };
    if text.eq_ignore_ascii_case("yes")
        || text.eq_ignore_ascii_case("true")
        || text.eq_ignore_ascii_case(&true_text)
    {
        return Ok(true);
    }
    if text.eq_ignore_ascii_case("no")
        || text.eq_ignore_ascii_case("false")
        || text.eq_ignore_ascii_case(&false_text)
    {
        return Ok(false);
    }
    // OpenEdge also loads an abbreviation: a non-empty prefix of a word (H01
    // to H04). The true words come first, so a prefix of both is true.
    if !text.is_empty() {
        let prefix = |word: &str| {
            word.len() >= text.len()
                && word.is_char_boundary(text.len())
                && word[..text.len()].eq_ignore_ascii_case(text)
        };
        if ["yes", "true", true_text.as_str()].into_iter().any(prefix) {
            return Ok(true);
        }
        if ["no", "false", false_text.as_str()].into_iter().any(prefix) {
            return Ok(false);
        }
    }
    Err(InitialProblem::NotLogical {
        true_text,
        false_text,
    })
}

fn date_value(text: &str, format: Option<&str>) -> Result<InitialValue, InitialProblem> {
    let layout = date_layout(format)?;
    if text.eq_ignore_ascii_case("TODAY") {
        return Ok(InitialValue::Today);
    }
    let (year, month, day, end) = date_prefix_value(text, &layout)?;
    if end != text.len() {
        return Err(InitialProblem::NotADate);
    }
    Ok(InitialValue::Date { year, month, day })
}

fn datetime_value(
    text: &str,
    format: Option<&str>,
    timezone: bool,
) -> Result<InitialValue, InitialProblem> {
    let default = if timezone {
        "99/99/9999 HH:MM:SS.SSS+HH:MM"
    } else {
        "99/99/9999 HH:MM:SS.SSS"
    };
    let format = format.unwrap_or(default);
    let data_type = if timezone {
        SchemaType::DatetimeTz
    } else {
        SchemaType::Datetime
    };
    let parsed = parse_display_format(format, &data_type)
        .map_err(|error| InitialProblem::BadFormat(error.problem))?;
    if text.eq_ignore_ascii_case("NOW") {
        return Ok(InitialValue::Now);
    }
    let layout =
        date_layout_prefix(format, 0).map_err(|error| InitialProblem::BadFormat(error.problem))?;
    let (_, _, _, mut index) = date_prefix_value(text, &layout)?;
    if text.as_bytes().get(index) != Some(&b' ') {
        return Err(InitialProblem::NotADate);
    }
    index += 1;
    let pattern = format.get(layout.end..).unwrap_or_default();
    let pattern = pattern.strip_prefix(' ').unwrap_or(pattern);
    match parsed.kind {
        crate::display_format::FormatKind::DateTime { .. }
        | crate::display_format::FormatKind::DateTimeTz { .. } => {}
        _ => return Err(InitialProblem::NotForType),
    }
    time_value(text, &mut index, pattern)?;
    if index != text.len() {
        return Err(InitialProblem::NotADate);
    }
    Ok(InitialValue::DateTime(text.to_string()))
}

/// The first two-digit year of the 1900s under the default `-yy` of 1950.
const YEAR_WINDOW_PIVOT: i32 = 50;

fn date_layout(format: Option<&str>) -> Result<DateLayout, InitialProblem> {
    let format = format.unwrap_or("99/99/99");
    parse_display_format(format, &SchemaType::Date)
        .map_err(|error| InitialProblem::BadFormat(error.problem))?;
    date_layout_prefix(format, 0).map_err(|error| InitialProblem::BadFormat(error.problem))
}

fn date_prefix_value(
    text: &str,
    layout: &DateLayout,
) -> Result<(i32, u8, u8, usize), InitialProblem> {
    let bytes = text.as_bytes();
    let mut index = 0_usize;
    let mut parts = [0_u32; 3];
    let mut year_digits = 0_usize;
    for (part, (slot, part_width)) in parts.iter_mut().zip(layout.part_widths).enumerate() {
        // A part has 1 up to the width of its place in the format: OpenEdge
        // loads `1/1/2020` for `99/99/9999`.
        let width = usize::try_from(part_width).unwrap_or(usize::MAX);
        let rest = bytes.get(index..).ok_or(InitialProblem::NotADate)?;
        let count = rest
            .iter()
            .take(width)
            .take_while(|byte| byte.is_ascii_digit())
            .count();
        if count == 0 {
            return Err(InitialProblem::NotADate);
        }
        let end = index + count;
        if part == 2 {
            year_digits = count;
        }
        let digits = &bytes[index..end];
        *slot = digits
            .iter()
            .try_fold(0_u32, |value, digit| {
                value
                    .checked_mul(10)
                    .and_then(|value| value.checked_add(u32::from(digit - b'0')))
            })
            .ok_or(InitialProblem::NotADate)?;
        index = end;
        if part < 2 {
            // OpenEdge loads `/` under a format that separates with `-` (I23).
            let separator = bytes.get(index);
            if separator != Some(&layout.separators[part]) && separator != Some(&b'/') {
                return Err(InitialProblem::NotADate);
            }
            index += 1;
        }
    }
    let month = u8::try_from(parts[0]).map_err(|_| InitialProblem::NotADate)?;
    let day = u8::try_from(parts[1]).map_err(|_| InitialProblem::NotADate)?;
    let year = windowed_year(parts[2], year_digits)?;
    if !valid_date(year, month, day) {
        return Err(InitialProblem::NotADate);
    }
    Ok((year, month, day, index))
}

/// The year of a date part of `digits` digits. One or two digits take the
/// session's year window (`-yy`, 1950 by default): 50 to 99 give 19xx and 00 to
/// 49 give 20xx, whatever the width of the year place of the format. Three or
/// more digits are the year as written.
fn windowed_year(value: u32, digits: usize) -> Result<i32, InitialProblem> {
    let year = i32::try_from(value).map_err(|_| InitialProblem::NotADate)?;
    Ok(match digits {
        1 | 2 if year < YEAR_WINDOW_PIVOT => 2000 + year,
        1 | 2 => 1900 + year,
        _ => year,
    })
}

fn valid_date(year: i32, month: u8, day: u8) -> bool {
    if year < 1 || !(1..=12).contains(&month) || day < 1 {
        return false;
    }
    let leap = year % 4 == 0 && (year % 100 != 0 || year % 400 == 0);
    let days = match month {
        2 if leap => 29,
        2 => 28,
        4 | 6 | 9 | 11 => 30,
        _ => 31,
    };
    day <= days
}

fn time_value(text: &str, index: &mut usize, pattern: &str) -> Result<(), InitialProblem> {
    let pattern_bytes = pattern.as_bytes();
    let mut pattern_index = 0_usize;
    let mut hour = None;
    let mut meridiem = false;
    let mut minutes_read = false;
    let mut progress = Progress::new();
    while pattern_index < pattern_bytes.len() {
        progress.at(pattern_index);
        // A time may stop at the end of a component once it has its minutes: the
        // seconds, the fraction or the zone may be left out (I26, I27).
        if minutes_read && *index == text.len() {
            break;
        }
        if pattern[pattern_index..].starts_with("+HH:MM") {
            timezone_value(text, index)?;
            pattern_index += "+HH:MM".len();
            continue;
        }
        if pattern[pattern_index..].starts_with("HH") {
            hour = Some(clock_part(text, index, 2, 23)?);
            pattern_index += 2;
            continue;
        }
        if pattern[pattern_index..].starts_with("MM") {
            clock_part(text, index, 2, 59)?;
            minutes_read = true;
            pattern_index += 2;
            continue;
        }
        if pattern[pattern_index..].starts_with("SS") {
            clock_part(text, index, 2, 59)?;
            pattern_index += 2;
            continue;
        }
        if pattern[pattern_index..].starts_with('.') {
            literal_byte(text, index, b'.')?;
            pattern_index += 1;
            let fraction_count = pattern_bytes[pattern_index..]
                .iter()
                .take_while(|byte| **byte == b'S')
                .count();
            pattern_index += fraction_count;
            let fraction_count = u32::try_from(fraction_count).unwrap_or(u32::MAX);
            if fraction_count == 0 {
                return Err(InitialProblem::NotADate);
            }
            clock_part(text, index, fraction_count, u32::MAX)?;
            continue;
        }
        if pattern[pattern_index..].starts_with(" AM") {
            meridiem = true;
            meridiem_value(text, index, true)?;
            pattern_index += 3;
            continue;
        }
        if pattern[pattern_index..].starts_with('A') {
            meridiem = true;
            meridiem_value(text, index, false)?;
            pattern_index += 1;
            continue;
        }
        let literal = pattern_bytes[pattern_index];
        literal_byte(text, index, literal)?;
        pattern_index += 1;
    }
    if let Some(hour) = hour
        && meridiem
        && !(1..=12).contains(&hour)
    {
        return Err(InitialProblem::NotADate);
    }
    Ok(())
}

fn clock_part(text: &str, index: &mut usize, width: u32, max: u32) -> Result<u32, InitialProblem> {
    let width = usize::try_from(width).unwrap_or(usize::MAX);
    let end = index.checked_add(width).ok_or(InitialProblem::NotADate)?;
    let digits = text
        .as_bytes()
        .get(*index..end)
        .ok_or(InitialProblem::NotADate)?;
    // Every caller asks for at least one digit.
    if !digits.iter().all(u8::is_ascii_digit) {
        return Err(InitialProblem::NotADate);
    }
    let value = digits.iter().try_fold(0_u32, |value, digit| {
        value
            .checked_mul(10)
            .and_then(|value| value.checked_add(u32::from(digit - b'0')))
    });
    let value = value.ok_or(InitialProblem::NotADate)?;
    if value > max {
        return Err(InitialProblem::NotADate);
    }
    *index = end;
    Ok(value)
}

fn timezone_value(text: &str, index: &mut usize) -> Result<(), InitialProblem> {
    let bytes = text.as_bytes();
    if !matches!(bytes.get(*index), Some(b'+' | b'-')) {
        return Err(InitialProblem::NotADate);
    }
    *index += 1;
    clock_part(text, index, 2, 23)?;
    literal_byte(text, index, b':')?;
    clock_part(text, index, 2, 59)?;
    Ok(())
}

fn meridiem_value(text: &str, index: &mut usize, with_space: bool) -> Result<(), InitialProblem> {
    if with_space {
        literal_byte(text, index, b' ')?;
    }
    let rest = text.get(*index..).ok_or(InitialProblem::NotADate)?;
    let marker = rest.get(..2).ok_or(InitialProblem::NotADate)?;
    if !(marker.eq_ignore_ascii_case("am") || marker.eq_ignore_ascii_case("pm")) {
        return Err(InitialProblem::NotADate);
    }
    *index += 2;
    Ok(())
}

fn literal_byte(text: &str, index: &mut usize, literal: u8) -> Result<(), InitialProblem> {
    if text.as_bytes().get(*index) != Some(&literal) {
        return Err(InitialProblem::NotADate);
    }
    *index += 1;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn date_validation_knows_leap_years() {
        assert!(valid_date(2000, 2, 29));
        assert!(!valid_date(1900, 2, 29));
        assert!(!valid_date(2021, 2, 29));
        assert!(valid_date(2021, 12, 31));
        assert!(!valid_date(2021, 13, 1));
    }
}
