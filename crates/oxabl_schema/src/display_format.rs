//! The display width and shape of a `.df` `FORMAT` string.
//!
//! The grammar is the FORMAT phrase of the ABL Reference. A format is read
//! against the field type because the same spelling has a different meaning
//! for a character, a number, a logical or a date.

use crate::SchemaType;
use crate::progress::Progress;

const FORMAT_BYTES_MAX: usize = 1_024;
const FORMAT_WIDTH_MAX: u32 = 32_000;

/// A `FORMAT` string that fits its data type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DisplayFormat {
    pub width: u32,
    pub kind: FormatKind,
}

/// The type-specific meaning of a display format.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FormatKind {
    Character,
    /// `digits` counts the places before the decimal point, `decimals` the
    /// places after it.
    Numeric {
        digits: u32,
        decimals: u32,
    },
    Logical {
        true_text: String,
        false_text: String,
    },
    Date,
    DateTime {
        fraction_digits: u32,
    },
    DateTimeTz {
        fraction_digits: u32,
    },
}

/// A format that is empty, too long, malformed or not for the field type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FormatError {
    pub offset: u32,
    pub problem: FormatProblem,
}

/// The kind of a malformed display format.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FormatProblem {
    Empty,
    TooLong,
    BadRepeat,
    RepeatOverflow,
    NotForType,
    TwoDecimalPoints,
    TwoSigns,
    UnclosedParenthesis,
    TwoSlashes,
    BadLogical,
    BadCharacter { character: char },
    NoDigits,
    BadSign,
    BadDate,
    MissingTime,
    BadTime,
    MissingTimeZone,
}

/// Parse `text` as the display format of a field of `data_type`.
///
/// `width` is the number of character positions the format shows. A repeat
/// count that would make the width exceed 32,000 is refused.
pub fn parse_display_format(
    text: &str,
    data_type: &SchemaType,
) -> Result<DisplayFormat, FormatError> {
    if text.is_empty() {
        return Err(error(0, FormatProblem::Empty));
    }
    if text.len() > FORMAT_BYTES_MAX {
        return Err(error(0, FormatProblem::TooLong));
    }
    match data_type {
        SchemaType::Character | SchemaType::Longchar => character_format(text),
        SchemaType::Integer | SchemaType::Int64 | SchemaType::Decimal => numeric_format(text),
        SchemaType::Logical => logical_format(text),
        SchemaType::Date => date_format(text),
        SchemaType::Datetime => datetime_format(text, false),
        SchemaType::DatetimeTz => datetime_format(text, true),
        SchemaType::Blob
        | SchemaType::Clob
        | SchemaType::Raw
        | SchemaType::Handle
        | SchemaType::Recid
        | SchemaType::Rowid => character_format(text),
        SchemaType::Unknown(_) | SchemaType::Error => Err(error(0, FormatProblem::NotForType)),
    }
}

fn character_format(text: &str) -> Result<DisplayFormat, FormatError> {
    let bytes = text.as_bytes();
    let mut index = 0_usize;
    let mut width = 0_u32;
    let mut progress = Progress::new();
    while index < bytes.len() {
        progress.at(index);
        let character = next_character(text, &mut index);
        if is_character_code(character) && bytes.get(index) == Some(&b'(') {
            let count = repeat_count(text, &mut index)?;
            width = add_width(width, count, index)?;
        } else {
            width = add_width(width, 1, index)?;
        }
    }
    Ok(DisplayFormat {
        width,
        kind: FormatKind::Character,
    })
}

fn is_character_code(character: char) -> bool {
    matches!(character, 'X' | 'x' | 'N' | 'n' | 'A' | 'a' | '!' | '9')
}

/// Read one character and advance `index`. The index always stays on a UTF-8
/// boundary because a non-ASCII character is consumed whole.
fn next_character(text: &str, index: &mut usize) -> char {
    let rest = &text[*index..];
    let character = rest.chars().next().unwrap_or('\0');
    *index += character.len_utf8();
    character
}

fn repeat_count(text: &str, index: &mut usize) -> Result<u32, FormatError> {
    let bytes = text.as_bytes();
    debug_assert_eq!(bytes.get(*index), Some(&b'('));
    let start = *index;
    *index += 1;
    let mut count = 0_u32;
    let digits = bytes[*index..]
        .iter()
        .take_while(|byte| byte.is_ascii_digit())
        .count();
    for byte in &bytes[*index..*index + digits] {
        count = count
            .checked_mul(10)
            .and_then(|value| value.checked_add(u32::from(byte - b'0')))
            .ok_or_else(|| error(*index, FormatProblem::RepeatOverflow))?;
        *index += 1;
    }
    if digits == 0 || bytes.get(*index) != Some(&b')') || count == 0 {
        return Err(error(start, FormatProblem::BadRepeat));
    }
    *index += 1;
    Ok(count)
}

fn add_width(width: u32, count: u32, at: usize) -> Result<u32, FormatError> {
    let width = width
        .checked_add(count)
        .ok_or_else(|| error(at, FormatProblem::RepeatOverflow))?;
    if width > FORMAT_WIDTH_MAX {
        return Err(error(at, FormatProblem::RepeatOverflow));
    }
    Ok(width)
}

fn numeric_format(text: &str) -> Result<DisplayFormat, FormatError> {
    let mut scan = NumericScan::default();
    let bytes = text.as_bytes();
    let mut index = 0_usize;
    while index < bytes.len() {
        if let Some(suffix) = numeric_suffix(text, index)? {
            scan.suffix(suffix, index)?;
            index += 2;
            continue;
        }
        let character = next_character(text, &mut index);
        match character {
            '(' | ')' => scan.parenthesis(character, index)?,
            '+' | '-' => scan.sign(character, index)?,
            '.' => scan.decimal_point(index)?,
            ',' | '$' | '%' | ' ' => scan.literal(index)?,
            '9' | 'z' | 'Z' | '*' | '>' | '<' => scan.digit(text, &mut index, character)?,
            // A digit inside the sign parentheses is not a literal (`x(8)`).
            '0'..='8' if scan.parenthesis_open && !scan.parenthesis_closed => {
                return Err(bad_character(index, character));
            }
            _ => scan.other(index, character)?,
        }
    }
    scan.finish()
}

/// `after` is the offset after the character.
fn bad_character(after: usize, character: char) -> FormatError {
    error(
        after.saturating_sub(character.len_utf8()),
        FormatProblem::BadCharacter { character },
    )
}

/// `CR`, `DB` and `DR` are trailing markers. They are recognised only when
/// nothing but spaces follows them, so a word such as `DRAW` is not read as
/// `DR` plus a bad character.
fn numeric_suffix(text: &str, index: usize) -> Result<Option<&'static str>, FormatError> {
    let rest = &text[index..];
    let mut chars = rest.chars();
    let Some(first) = chars.next() else {
        return Ok(None);
    };
    let Some(second) = chars.next() else {
        return Ok(None);
    };
    if !first.is_ascii_alphabetic() || !second.is_ascii_alphabetic() {
        return Ok(None);
    }
    if !chars.all(|character| character == ' ') {
        return Ok(None);
    }
    let pair = [first.to_ascii_uppercase(), second.to_ascii_uppercase()];
    match pair {
        ['C', 'R'] => Ok(Some("CR")),
        ['D', 'B'] => Ok(Some("DB")),
        ['D', 'R'] => Ok(Some("DR")),
        _ => Ok(None),
    }
}

#[derive(Default)]
struct NumericScan {
    width: u32,
    digits: u32,
    decimals: u32,
    seen_decimal: bool,
    seen_digit: bool,
    seen_sign: bool,
    trailing_sign: bool,
    parenthesis_open: bool,
    parenthesis_closed: bool,
    suffix_seen: bool,
    /// The first literal character after the digit part began, as the offset
    /// after it. It is a suffix unless a digit code follows it (`9x9`). Another
    /// format character after it (`9x.9`, `9x,9`) is a shape that no run decided,
    /// so it clears the mark.
    literal_after_digits: Option<(usize, char)>,
}

impl NumericScan {
    fn literal(&mut self, index: usize) -> Result<(), FormatError> {
        self.literal_after_digits = None;
        self.width = add_width(self.width, 1, index)?;
        Ok(())
    }

    /// A character that is no format code. Before the digit codes it is a
    /// literal prefix (`xx9`, `#9`) and after them a literal suffix (`>>9 kg`,
    /// `9-x`); each counts one column. `after` is the offset after it.
    fn other(&mut self, after: usize, character: char) -> Result<(), FormatError> {
        if self.seen_digit && self.literal_after_digits.is_none() {
            self.literal_after_digits = Some((after, character));
        }
        self.width = add_width(self.width, 1, after)?;
        Ok(())
    }

    fn parenthesis(&mut self, character: char, index: usize) -> Result<(), FormatError> {
        self.literal_after_digits = None;
        if self.trailing_sign {
            if character == ')' {
                self.width = add_width(self.width, 1, index)?;
                self.parenthesis_closed = true;
                return Ok(());
            }
            return Err(error(index, FormatProblem::BadSign));
        }
        match character {
            '(' if !self.parenthesis_open && !self.parenthesis_closed => {
                self.parenthesis_open = true;
            }
            ')' if self.parenthesis_open && !self.parenthesis_closed => {
                self.parenthesis_closed = true;
            }
            _ => return Err(error(index, FormatProblem::UnclosedParenthesis)),
        }
        self.width = add_width(self.width, 1, index)?;
        Ok(())
    }

    fn sign(&mut self, _character: char, index: usize) -> Result<(), FormatError> {
        self.literal_after_digits = None;
        if self.seen_sign {
            return Err(error(index, FormatProblem::TwoSigns));
        }
        self.seen_sign = true;
        self.trailing_sign = self.seen_digit;
        self.width = add_width(self.width, 1, index)?;
        Ok(())
    }

    fn decimal_point(&mut self, index: usize) -> Result<(), FormatError> {
        self.literal_after_digits = None;
        if self.trailing_sign {
            return Err(error(index, FormatProblem::BadSign));
        }
        if self.seen_decimal {
            return Err(error(index, FormatProblem::TwoDecimalPoints));
        }
        self.seen_decimal = true;
        self.width = add_width(self.width, 1, index)?;
        Ok(())
    }

    fn digit(
        &mut self,
        text: &str,
        index: &mut usize,
        _character: char,
    ) -> Result<(), FormatError> {
        if self.trailing_sign {
            return Err(error(*index, FormatProblem::BadSign));
        }
        if let Some((after, character)) = self.literal_after_digits {
            return Err(bad_character(after, character));
        }
        let mut count = 1_u32;
        if text.as_bytes().get(*index) == Some(&b'(') {
            count = repeat_count(text, index)?;
        }
        if self.seen_decimal {
            self.decimals = self
                .decimals
                .checked_add(count)
                .ok_or_else(|| error(*index, FormatProblem::RepeatOverflow))?;
        } else {
            self.digits = self
                .digits
                .checked_add(count)
                .ok_or_else(|| error(*index, FormatProblem::RepeatOverflow))?;
        }
        self.seen_digit = true;
        self.width = add_width(self.width, count, *index)?;
        Ok(())
    }

    fn suffix(&mut self, _suffix: &'static str, index: usize) -> Result<(), FormatError> {
        if self.suffix_seen || !self.seen_digit {
            return Err(error(index, FormatProblem::BadCharacter { character: 'D' }));
        }
        self.suffix_seen = true;
        self.width = add_width(self.width, 2, index)?;
        Ok(())
    }

    fn finish(self) -> Result<DisplayFormat, FormatError> {
        // An opening parenthesis with no closing one loads (F16).
        if !self.seen_digit {
            return Err(error(0, FormatProblem::NoDigits));
        }
        Ok(DisplayFormat {
            width: self.width,
            kind: FormatKind::Numeric {
                digits: self.digits,
                decimals: self.decimals,
            },
        })
    }
}

fn logical_format(text: &str) -> Result<DisplayFormat, FormatError> {
    let mut true_text = String::new();
    let mut false_text = String::new();
    let mut in_false = false;
    let mut chars = text.chars();
    while let Some(character) = chars.next() {
        match character {
            '~' => {
                let escaped = chars
                    .next()
                    .ok_or_else(|| error(0, FormatProblem::BadLogical))?;
                if in_false {
                    false_text.push(escaped);
                } else {
                    true_text.push(escaped);
                }
            }
            '/' if !in_false => {
                in_false = true;
            }
            '/' => return Err(error(0, FormatProblem::TwoSlashes)),
            _ => {
                if in_false {
                    false_text.push(character);
                } else {
                    true_text.push(character);
                }
            }
        }
    }
    // A text with no slash loads, as `yes` does (F03): it is the true text.
    let true_width = u32::try_from(true_text.chars().count()).unwrap_or(u32::MAX);
    let false_width = u32::try_from(false_text.chars().count()).unwrap_or(u32::MAX);
    let width = true_width.max(false_width);
    if width == 0 {
        return Err(error(0, FormatProblem::BadLogical));
    }
    Ok(DisplayFormat {
        width,
        kind: FormatKind::Logical {
            true_text,
            false_text,
        },
    })
}

pub(crate) struct DateLayout {
    pub(crate) part_widths: [u32; 3],
    pub(crate) separators: [u8; 2],
    pub(crate) width: u32,
    pub(crate) end: usize,
}

fn date_format(text: &str) -> Result<DisplayFormat, FormatError> {
    let date = date_layout_prefix(text, 0)?;
    if date.end != text.len() {
        return Err(error(date.end, FormatProblem::BadDate));
    }
    Ok(DisplayFormat {
        width: date.width,
        kind: FormatKind::Date,
    })
}

pub(crate) fn date_layout_prefix(text: &str, start: usize) -> Result<DateLayout, FormatError> {
    let bytes = text.as_bytes();
    let mut index = start;
    let mut width = 0_u32;
    let mut separator = None;
    let mut part_widths = [0_u32; 3];
    let mut separators = [0_u8; 2];
    for part in 0..3_usize {
        let (part_width, next) = nine_group(text, index)?;
        part_widths[part] = part_width;
        width = add_width(width, part_width, index)?;
        index = next;
        if part < 2 {
            let Some(byte) = bytes.get(index).copied() else {
                return Err(error(index, FormatProblem::BadDate));
            };
            if !matches!(byte, b'/' | b'-' | b'.') {
                return Err(error(index, FormatProblem::BadDate));
            }
            if let Some(previous) = separator
                && previous != byte
            {
                return Err(error(index, FormatProblem::BadDate));
            }
            separator = Some(byte);
            separators[part] = byte;
            width = add_width(width, 1, index)?;
            index += 1;
        }
    }
    Ok(DateLayout {
        part_widths,
        separators,
        width,
        end: index,
    })
}

fn nine_group(text: &str, mut index: usize) -> Result<(u32, usize), FormatError> {
    let bytes = text.as_bytes();
    let mut width = 0_u32;
    let mut progress = Progress::new();
    while index < bytes.len() && bytes[index] == b'9' {
        progress.at(index);
        index += 1;
        let mut count = 1_u32;
        if bytes.get(index) == Some(&b'(') {
            count = repeat_count(text, &mut index)?;
        }
        width = add_width(width, count, index)?;
    }
    if width == 0 {
        return Err(error(index, FormatProblem::BadDate));
    }
    Ok((width, index))
}

fn datetime_format(text: &str, timezone: bool) -> Result<DisplayFormat, FormatError> {
    let date = date_layout_prefix(text, 0)?;
    let bytes = text.as_bytes();
    let mut index = date.end;
    if index == text.len() && !timezone {
        // A datetime format with no time loads (F10).
        return Ok(DisplayFormat {
            width: date.width,
            kind: FormatKind::DateTime { fraction_digits: 0 },
        });
    }
    if bytes.get(index) != Some(&b' ') {
        return Err(error(index, FormatProblem::MissingTime));
    }
    index += 1;
    let mut width = add_width(date.width, 1, index)?;
    width = add_width(width, time_prefix(text, &mut index)?, index)?;
    let fraction_digits = fraction_digits(text, &mut index)?;
    width = add_width(width, fraction_digits.width, index)?;
    if timezone {
        width = add_width(width, timezone_suffix(text, &mut index)?, index)?;
    } else if bytes.get(index) == Some(&b'+') {
        return Err(error(index, FormatProblem::NotForType));
    }
    width = add_width(width, meridiem_suffix(text, &mut index), index)?;
    while bytes.get(index) == Some(&b' ') {
        width = add_width(width, 1, index)?;
        index += 1;
    }
    if index != text.len() {
        return Err(error(index, FormatProblem::BadTime));
    }
    let kind = if timezone {
        FormatKind::DateTimeTz {
            fraction_digits: fraction_digits.digits,
        }
    } else {
        FormatKind::DateTime {
            fraction_digits: fraction_digits.digits,
        }
    };
    Ok(DisplayFormat { width, kind })
}

/// The `HH`, with optional `:MM` and `:SS`. Returns the width.
fn time_prefix(text: &str, index: &mut usize) -> Result<u32, FormatError> {
    literal_text(text, index, "HH")?;
    let mut width = 2_u32;
    if literal_text(text, index, ":MM").is_ok() {
        width += 3;
        if literal_text(text, index, ":SS").is_ok() {
            width += 3;
        }
    }
    Ok(width)
}

struct Fraction {
    width: u32,
    digits: u32,
}

/// A `.` followed by one to three `S` characters, or no fraction.
fn fraction_digits(text: &str, index: &mut usize) -> Result<Fraction, FormatError> {
    let bytes = text.as_bytes();
    if bytes.get(*index) != Some(&b'.') {
        return Ok(Fraction {
            width: 0,
            digits: 0,
        });
    }
    let start = *index;
    *index += 1;
    let mut digits = 0_u32;
    while bytes.get(*index) == Some(&b'S') && digits < 3 {
        digits += 1;
        *index += 1;
    }
    if digits == 0 {
        *index = start;
        return Ok(Fraction {
            width: 0,
            digits: 0,
        });
    }
    Ok(Fraction {
        width: digits + 1,
        digits,
    })
}

fn timezone_suffix(text: &str, index: &mut usize) -> Result<u32, FormatError> {
    // A datetime-tz format that ends before its zone loads (F11).
    if *index == text.len() {
        return Ok(0);
    }
    if !text[*index..].starts_with("+HH:MM") {
        return Err(error(*index, FormatProblem::MissingTimeZone));
    }
    *index += "+HH:MM".len();
    Ok(6)
}

fn meridiem_suffix(text: &str, index: &mut usize) -> u32 {
    let rest = &text[*index..];
    let three = rest.get(..3);
    if three.is_some_and(|prefix| {
        prefix.eq_ignore_ascii_case(" am") || prefix.eq_ignore_ascii_case(" pm")
    }) {
        *index += 3;
        3
    } else if rest.starts_with('A')
        || rest.starts_with('a')
        || rest.starts_with('P')
        || rest.starts_with('p')
    {
        *index += 1;
        1
    } else {
        0
    }
}

fn literal_text(text: &str, index: &mut usize, literal: &str) -> Result<(), FormatError> {
    if !text[*index..].starts_with(literal) {
        return Err(error(*index, FormatProblem::BadTime));
    }
    *index += literal.len();
    Ok(())
}

fn error(offset: usize, problem: FormatProblem) -> FormatError {
    FormatError {
        offset: u32::try_from(offset).unwrap_or(u32::MAX),
        problem,
    }
}
