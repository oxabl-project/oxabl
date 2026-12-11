//! `initial-type-mismatch` lint (DF002).
//!
//! Fires on an `INITIAL` value that OpenEdge refuses for the data type of its
//! field when it loads the `.df` file. The load stops and backs out the whole
//! file with `Invalid Initial value`. The snippet ids (`I01` ...) name loads of
//! `prodict/load_df.p` into an empty OpenEdge 12.8.9 database;
//! `docs/design/schema-rules.md` lists them.
//!
//! ```text
//! ADD FIELD "qty" OF "item" AS integer
//!   FORMAT ">>9"
//!   INITIAL "abc"
//! ```
//!
//! The load says `Invalid Initial value`. Write a number (`INITIAL "0"`), or
//! `INITIAL ?` for the unknown value, and the file loads.
//!
//! # What is reported
//!
//! The fields judged are the fields that an `ADD FIELD` or `UPDATE FIELD` of
//! the file names, as the schema holds them after the file. The directive must
//! set `INITIAL`, or `FORMAT` for a logical or a date field, because the format
//! decides which words and which separators a value may use. The finding sits
//! on the `INITIAL` value, or on the `FORMAT` value of a directive that sets no
//! `INITIAL`. The reading of the value is `oxabl_schema::parse_initial`; the
//! shape of the text decides whether OpenEdge was seen to refuse it.
//!
//! | Field | Value | Snippets |
//! |---|---|---|
//! | integer | a text with an ASCII letter (`"abc"`) | I01 |
//! | integer | digits that are out of the 32-bit range (`"2147483648"`) | I02 |
//! | int64 | digits that are out of the 64-bit range | I03 |
//! | int64 | a text with an ASCII letter | I28 |
//! | decimal | a text with two decimal points that is no run of dotted groups of three digits (`"1.2.3"`) | I04 |
//! | decimal | a text with an ASCII letter (`"abc"`, `"1e5"`) | I18, I19 |
//! | logical | a word or digits that is no prefix of a format text, `yes`, `no`, `true` or `false` (`"maybe"`, `"1"`, `"x"` under `SUPPLEMENT/`) | I05, I22, H05, L01 |
//! | date | three numbers with an impossible month or day (`"13/45/2020"`, `"2/30/2020"`) | I07, I25 |
//! | date | a year first, as in `"2020-12-31"`, under a format that separates with `/` | I24 |
//! | blob, clob | any text but `?` | I10, I12 |
//!
//! # What is not reported, and why
//!
//! A value that OpenEdge loads gives no finding, and the reading of the value
//! agrees: more decimals than `DECIMALS` (I11), `"+5"`, `" 5"`, `"1,000"`, `""`
//! and a quoted `"?"` on an integer (I13 to I17), `".5"` on a decimal (I20),
//! `"TRUE"` under a `Y/N` format (I21), a logical that abbreviates a word (`"N"`,
//! `"S"` and `"SUPP"` under `SUPPLEMENT/`; H01 to H04, H06), a date with `/` under a format that
//! separates with `-` (I23), and a date-time whose time stops after the minutes
//! or before the zone (I26, I27).
//!
//! A decimal such as `"1.234.567"` is silent: a session that starts with `-E`
//! reads `.` as the group separator and loads it (R06, R12, R13), and the
//! trailer of the `.df` does not change that. The rule reports a decimal only
//! when it is invalid with either character as the decimal point.
//!
//! The load reads a date as month, day and year whatever the date order of the
//! session or the `dateformat` of the trailer (R01 to R05, R08 to R11, R14), so
//! a date is judged as month, day and year.
//!
//! A value that the reading refuses and no OpenEdge run decided gives no
//! finding either: the case table has no row for it. Examples: `"1.0"` on an
//! integer, a decimal with a comma, a date with an impossible 29 February, a
//! date with the wrong separator, a date-time with an hour of 25. A format that
//! does not fit the type is the problem of a later rule, not of this one.

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{Field, InitialProblem, SchemaType, parse_initial};

use super::super::{DfInput, Named};
use crate::registry::{FnRule, RuleMeta, groups};

/// Diagnostic code for `initial-type-mismatch` (DF002).
pub const DF002: &str = "DF002";
pub const NAME: &str = "initial-type-mismatch";
pub const GROUP: &str = groups::DEFAULT;
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
pub const DESCRIPTION: &str = "An INITIAL value that OpenEdge refuses to load for the data type \
     of its field: a number that is not a number or is out of range, a logical that is neither \
     of its words, an impossible date, or any value on a BLOB or CLOB field.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF002, NAME, GROUP, DESCRIPTION).with_default_severity(DEFAULT_SEVERITY),
    check,
);

/// The data types that a row names.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Kind {
    Integer,
    Int64,
    Decimal,
    Logical,
    Date,
    Blob,
    Clob,
}

/// What the text of a refused value looks like.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Shape {
    /// A text with an ASCII letter.
    Letters,
    /// An optional sign and digits only, out of the range of the type.
    OutOfRange,
    /// Digits and two or more decimal points.
    TwoDecimalPoints,
    /// Letters or digits only.
    Word,
    /// Three numbers with a month or day that no year has.
    ImpossibleDate,
    /// `dddd-dd-dd`, under a format that does not separate with `-`.
    YearFirstDate,
    /// A value on a large object.
    LargeObject,
}

/// One case of the table of OpenEdge results.
#[derive(Debug)]
struct Row {
    kind: Kind,
    shape: Shape,
}

const fn row(kind: Kind, shape: Shape) -> Row {
    Row { kind, shape }
}

use Kind::{Blob, Clob, Date, Decimal, Int64, Integer, Logical};
use Shape::{
    ImpossibleDate, LargeObject, Letters, OutOfRange, TwoDecimalPoints, Word, YearFirstDate,
};

/// Every row is a case that an OpenEdge run refused; the snippet ids are in the
/// comment of the row. A case that no row names gives no finding.
const ROWS: &[Row] = &[
    row(Integer, Letters),          // I01
    row(Integer, OutOfRange),       // I02
    row(Int64, OutOfRange),         // I03
    row(Int64, Letters),            // I28
    row(Decimal, TwoDecimalPoints), // I04
    row(Decimal, Letters),          // I18 I19
    row(Logical, Word),             // I05 I22
    row(Date, ImpossibleDate),      // I07 I25
    row(Date, YearFirstDate),       // I24
    row(Blob, LargeObject),         // I10
    row(Clob, LargeObject),         // I12
];

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let mut out = Vec::new();
    for named in input.named_fields() {
        let field = named.object;
        let Some(place) = judged_place(input, &named) else {
            continue;
        };
        let Some(text) = field.initial.as_deref() else {
            continue;
        };
        let Err(problem) = parse_initial(field) else {
            continue;
        };
        let Some((kind, shape)) = classify(field, text, &problem) else {
            continue;
        };
        if ROWS
            .iter()
            .any(|row| row.kind == kind && row.shape == shape)
        {
            let refused = Refused {
                field,
                text,
                kind,
                shape,
                place,
            };
            out.push(finding(input, &refused));
        }
    }
    out
}

/// Where the finding sits, when the last directive of the field changes what
/// `INITIAL` may hold: its `INITIAL` value, else its `FORMAT` value for a
/// logical or date field. `None` for a directive that changes neither.
fn judged_place(input: &DfInput<'_>, named: &Named<'_, Field>) -> Option<Span> {
    let has = |word: &str| {
        named
            .directive
            .attributes
            .iter()
            .any(|attribute| attribute.name(input.tree).eq_ignore_ascii_case(word))
    };
    if has("INITIAL") {
        return Some(input.value_span(named.directive, "INITIAL"));
    }
    let format_decides = matches!(
        named.object.data_type,
        SchemaType::Logical | SchemaType::Date
    );
    (format_decides && has("FORMAT")).then(|| input.value_span(named.directive, "FORMAT"))
}

/// The row key of a refused value. `None` for a problem that is not this
/// rule's: a bad format, and a case with no row.
fn classify(field: &Field, text: &str, problem: &InitialProblem) -> Option<(Kind, Shape)> {
    match (&field.data_type, problem) {
        (SchemaType::Integer, InitialProblem::NotANumber) => letters(Integer, text),
        (SchemaType::Int64, InitialProblem::NotANumber) => letters(Int64, text),
        (SchemaType::Integer, InitialProblem::OutOfRange { .. }) => {
            plain_digits(text).then_some((Integer, OutOfRange))
        }
        (SchemaType::Int64, InitialProblem::OutOfRange { .. }) => {
            plain_digits(text).then_some((Int64, OutOfRange))
        }
        (SchemaType::Decimal, InitialProblem::NotANumber) => decimal_shape(text),
        (SchemaType::Logical, InitialProblem::NotLogical { .. }) => word(text),
        (SchemaType::Date, InitialProblem::NotADate) => date_shape(field, text),
        (SchemaType::Blob, InitialProblem::NotForType) => large_object(Blob, text),
        (SchemaType::Clob, InitialProblem::NotForType) => large_object(Clob, text),
        _ => None,
    }
}

fn letters(kind: Kind, text: &str) -> Option<(Kind, Shape)> {
    text.bytes()
        .any(|byte| byte.is_ascii_alphabetic())
        .then_some((kind, Letters))
}

/// An optional sign and one or more ASCII digits, and nothing else.
fn plain_digits(text: &str) -> bool {
    let digits = text.strip_prefix(['+', '-']).unwrap_or(text);
    !digits.is_empty() && digits.bytes().all(|byte| byte.is_ascii_digit())
}

fn decimal_shape(text: &str) -> Option<(Kind, Shape)> {
    if let Some(found) = letters(Decimal, text) {
        return Some(found);
    }
    let body = text.strip_prefix(['+', '-']).unwrap_or(text);
    let only_digits_and_marks = body
        .bytes()
        .all(|byte| byte.is_ascii_digit() || byte == b'.' || byte == b',');
    let points = body.bytes().filter(|byte| *byte == b'.').count();
    let commas = body.bytes().filter(|byte| *byte == b',').count();
    (only_digits_and_marks && points >= 2 && commas >= 2).then_some((Decimal, TwoDecimalPoints))
}

// The `.df` does not say which session loads it. A default session reads `.` as
// the decimal point and `,` as a group separator; a session that starts with
// `-E` reads them the other way round. A group separator may stand anywhere and
// any number of times (`1..2` loads under `-E`, R21), so a text has two decimal
// points in both sessions only when it has two or more of each mark (R22).

fn word(text: &str) -> Option<(Kind, Shape)> {
    let plain = !text.is_empty() && text.bytes().all(|byte| byte.is_ascii_alphanumeric());
    plain.then_some((Logical, Word))
}

fn large_object(kind: Kind, text: &str) -> Option<(Kind, Shape)> {
    (!text.is_empty() && text != "?").then_some((kind, LargeObject))
}

/// The separator of a date format: its first character that is not `9`. The
/// default format of a date field is `99/99/99`.
fn date_separator(format: Option<&str>) -> char {
    format
        .unwrap_or("99/99/99")
        .chars()
        .find(|c| *c != '9')
        .unwrap_or('/')
}

fn date_shape(field: &Field, text: &str) -> Option<(Kind, Shape)> {
    let separator = date_separator(field.format.as_deref());
    if separator == '/' && year_first(text) {
        return Some((Date, YearFirstDate));
    }
    impossible_calendar(text, separator).then_some((Date, ImpossibleDate))
}

/// `dddd-dd-dd`.
fn year_first(text: &str) -> bool {
    let parts: Vec<&str> = text.split('-').collect();
    matches!(parts.as_slice(), [year, month, day]
        if year.len() == 4 && month.len() == 2 && day.len() == 2
            && [year, month, day].iter().all(|p| p.bytes().all(|b| b.is_ascii_digit())))
}

/// Three numbers joined by the separator of the format, or by `/`, whose month
/// is not 1 to 12 or whose day no year gives that month. 29 February is
/// possible, so no year is needed.
fn impossible_calendar(text: &str, separator: char) -> bool {
    for joiner in [separator, '/'] {
        let parts: Vec<&str> = text.split(joiner).collect();
        let [month, day, year] = parts.as_slice() else {
            continue;
        };
        let number = |part: &str, width: usize| -> Option<u32> {
            let digits = !part.is_empty()
                && part.len() <= width
                && part.bytes().all(|byte| byte.is_ascii_digit());
            digits.then(|| part.parse().ok()).flatten()
        };
        let (Some(month), Some(day), Some(_)) = (number(month, 2), number(day, 2), number(year, 4))
        else {
            continue;
        };
        let days = match month {
            2 => 29,
            4 | 6 | 9 | 11 => 30,
            _ => 31,
        };
        return !(1..=12).contains(&month) || day == 0 || day > days;
    }
    false
}

/// A value that OpenEdge refuses, and where it is written.
struct Refused<'a> {
    field: &'a Field,
    text: &'a str,
    kind: Kind,
    shape: Shape,
    place: Span,
}

fn finding(input: &DfInput<'_>, refused: &Refused<'_>) -> Diagnostic {
    let Refused {
        field,
        text,
        kind,
        shape,
        place,
    } = *refused;
    let name = &field.display_name;
    let (what, fix) = match (kind, shape) {
        (Integer | Int64, Letters) | (Decimal, Letters) => (
            "is not a number".to_string(),
            "Write a number, or `?` for the unknown value.".to_string(),
        ),
        (Integer, _) => (
            "is out of the range of an integer".to_string(),
            "An integer is from -2147483648 to 2147483647.".to_string(),
        ),
        (Int64, _) => (
            "is out of the range of an int64".to_string(),
            "An int64 is from -9223372036854775808 to 9223372036854775807.".to_string(),
        ),
        (Decimal, _) => (
            "has more than one decimal point".to_string(),
            "Write one number, with at most one decimal point.".to_string(),
        ),
        (Logical, _) => (
            "is neither of the words of the logical format".to_string(),
            "Write one of the words of the format, or `yes`, `no`, `true`, `false`, or `?`."
                .to_string(),
        ),
        (Date, YearFirstDate) => (
            "puts the year first, which a date format with `/` does not read".to_string(),
            "Write the date as month, day and year, for example `12/31/2020`.".to_string(),
        ),
        (Date, _) => (
            "is not a date: the month or the day does not exist".to_string(),
            "Write a month from 1 to 12 and a day of that month.".to_string(),
        ),
        (Blob | Clob, _) => (
            "cannot be set: a large object has no initial value".to_string(),
            "Remove the `INITIAL` attribute, or write `?`.".to_string(),
        ),
    };
    input
        .finding(
            DF002,
            format!(
                "the `INITIAL` value `{}` of the field `{name}` {what}",
                shown(text)
            ),
            place,
        )
        .with_help(format!(
            "OpenEdge refuses to load the file: \"Invalid Initial value\". {fix}"
        ))
}

/// The value as a message shows it: at most 40 characters.
fn shown(text: &str) -> String {
    const CHARACTERS_MAX: usize = 40;
    let mut shown: String = text.chars().take(CHARACTERS_MAX).collect();
    if text.chars().nth(CHARACTERS_MAX).is_some() {
        shown.push('…');
    }
    shown
}
