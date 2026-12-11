//! `format-type-mismatch` lint (DF003).
//!
//! Fires on a `FORMAT` value that OpenEdge refuses for the data type of its
//! field when it loads the `.df` file. The load stops and backs out the whole
//! file. The snippet ids (`F01` ...) name loads of `prodict/load_df.p` into an
//! empty OpenEdge 12.8.9 database; `docs/design/schema-rules.md` lists them.
//!
//! ```text
//! ADD FIELD "qty" OF "item" AS integer
//!   FORMAT "x(8)"
//! ```
//!
//! The load says `Character number 3 of format x(8) is invalid.` Write a number
//! format (`FORMAT ">>>>9"`) and the file loads.
//!
//! # What is reported
//!
//! The fields judged are the fields that an `ADD FIELD` or `UPDATE FIELD` of the
//! file names, as the schema holds them after the file, when that directive sets
//! `FORMAT`. The finding sits on the `FORMAT` value. The reading of the format
//! is `oxabl_schema::parse_display_format`; the data type and the kind of
//! problem decide whether OpenEdge was seen to refuse it.
//!
//! | Field | Format | Snippets | OpenEdge says |
//! |---|---|---|---|
//! | integer | a literal character between digit places (`9x9`, `99:99`), or a digit inside parentheses (`x(8)`, `x(8)9`) | F01, F08, G05, G12 | `Character number <n> of format <f> is invalid.` (22) |
//! | integer | a sign or fill after the digits (`999-99-9999`) | F07 | 22 |
//! | integer | two signs (`->>9-`) | F15 | 22 |
//! | integer | no digit place (`$`) | F17 | `Numeric format <f> provides for no digits.` (148) |
//! | integer | an empty format | F12 | 148 |
//! | decimal | a sign or fill after the digits (`(999) 999-9999`) | F09 | 22 |
//! | decimal | two decimal points (`>>9.99.99`) | F14 | 22 |
//! | date | no date part (`x(8)`) | F05 | 22 |
//! | date | fewer than three date parts (`99/99`, `9999`) | F06, F25 | `Date format <f> is incomplete.` (154) |
//! | logical | two slashes (`yes/no/maybe`) | F04 | 22 |
//! | character | wider than 32000 characters (`x(32001)`) | F13 | `Value  cannot be displayed using <f>.` (74) |
//!
//! # What is not reported, and why
//!
//! A format that OpenEdge loads gives no finding, and the reading of the format
//! agrees: any format on a character field (`>>9` is a character format, F02),
//! a logical format with no slash (`yes`, F03), a datetime format with no time
//! (F10), a datetime-tz format with no zone (F11), and a numeric format with an
//! opening parenthesis and no closing one (F16). A number format also takes
//! literal characters before its digit places (`xx9`, `xxx,xx9`, `#9`; G01,
//! G02, G04, G11) and after them (`>>9 kg`, `zz9.99-%`, `x9x`, `9-x`; G03, G06 to
//! G10): a literal between digit places is the refused shape. A date format of
//! `9`s with no separator loads when it is `99999999` or `999999` (F23, F24); only
//! `9999` is refused (F25).
//!
//! A format that the reading refuses and no OpenEdge run decided gives no
//! finding either: the case table has no row for it. Examples: any refusal on
//! an int64, a datetime or a datetime-tz field; a refusal of another kind than
//! the table names, such as `x(8)` on a decimal field; a format of more than
//! 1024 bytes.

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, Severity};
use oxabl_schema::{Field, FormatProblem, SchemaType, parse_display_format};

use super::super::{DfInput, Named};
use super::sets;
use crate::registry::{FnRule, RuleMeta, groups};

/// Diagnostic code for `format-type-mismatch` (DF003).
pub const DF003: &str = "DF003";
pub const NAME: &str = "format-type-mismatch";
pub const GROUP: &str = groups::DEFAULT;
pub const DEFAULT_SEVERITY: Severity = Severity::Error;
pub const DESCRIPTION: &str = "A FORMAT value that OpenEdge refuses to load for the data type \
     of its field: a number format with a character, a sign or a decimal point it does not \
     allow, or with no digit, an incomplete date format, a logical format with two slashes, or \
     a character format wider than 32000.";

pub(crate) const RULE: FnRule = FnRule::over_df(
    RuleMeta::new(DF003, NAME, GROUP, DESCRIPTION).with_default_severity(DEFAULT_SEVERITY),
    check,
);

/// The data types that a row names.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Kind {
    Integer,
    Decimal,
    Date,
    Logical,
    Character,
}

/// What is wrong with the text of a refused format.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Shape {
    /// A character that no number format has.
    BadCharacter,
    /// A sign or fill character after the digits.
    FillAfterDigits,
    TwoSigns,
    NoDigits,
    Empty,
    TwoDecimalPoints,
    /// A date format that does not start with a date part.
    NoDatePart,
    /// A date format with fewer than three parts.
    IncompleteDate,
    TwoSlashes,
    TooWide,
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

use Kind::{Character, Date, Decimal, Integer, Logical};
use Shape::{
    BadCharacter, Empty, FillAfterDigits, IncompleteDate, NoDatePart, NoDigits, TooWide,
    TwoDecimalPoints, TwoSigns, TwoSlashes,
};

/// Every row is a case that an OpenEdge run refused; the snippet ids are in the
/// comment of the row. A case that no row names gives no finding.
const ROWS: &[Row] = &[
    row(Integer, BadCharacter),     // F01 F08
    row(Integer, FillAfterDigits),  // F07
    row(Integer, TwoSigns),         // F15
    row(Integer, NoDigits),         // F17
    row(Integer, Empty),            // F12
    row(Decimal, FillAfterDigits),  // F09
    row(Decimal, TwoDecimalPoints), // F14
    row(Date, NoDatePart),          // F05
    row(Date, IncompleteDate),      // F06 F25
    row(Logical, TwoSlashes),       // F04
    row(Character, TooWide),        // F13
];

fn check(input: &DfInput<'_>) -> Vec<Diagnostic> {
    let mut out = Vec::new();
    for named in input.named_fields() {
        let Some(place) = judged_place(input, &named) else {
            continue;
        };
        let field = named.object;
        let Some(text) = field.format.as_deref() else {
            continue;
        };
        let Err(error) = parse_display_format(text, &field.data_type) else {
            continue;
        };
        let Some((kind, shape)) = classify(field, text, &error.problem) else {
            continue;
        };
        if ROWS
            .iter()
            .any(|row| row.kind == kind && row.shape == shape)
        {
            out.push(finding(input, field, text, (kind, shape), place));
        }
    }
    out
}

/// The `FORMAT` value of the last directive of the field, when it sets one.
fn judged_place(input: &DfInput<'_>, named: &Named<'_, Field>) -> Option<Span> {
    sets(input, named.directive, "FORMAT").then(|| input.value_span(named.directive, "FORMAT"))
}

/// The row key of a refused format. `None` for a data type that no row names
/// and a problem that the table has no shape for.
fn classify(field: &Field, text: &str, problem: &FormatProblem) -> Option<(Kind, Shape)> {
    let numeric = |kind: Kind| match problem {
        FormatProblem::BadCharacter { .. } => Some((kind, BadCharacter)),
        FormatProblem::BadSign => Some((kind, FillAfterDigits)),
        FormatProblem::TwoSigns => Some((kind, TwoSigns)),
        FormatProblem::NoDigits => Some((kind, NoDigits)),
        FormatProblem::Empty => Some((kind, Empty)),
        FormatProblem::TwoDecimalPoints => Some((kind, TwoDecimalPoints)),
        _ => None,
    };
    match (&field.data_type, problem) {
        (SchemaType::Integer, _) => numeric(Integer),
        (SchemaType::Decimal, _) => numeric(Decimal),
        (SchemaType::Date, FormatProblem::BadDate) => date_shape(text),
        (SchemaType::Logical, FormatProblem::TwoSlashes) => Some((Logical, TwoSlashes)),
        (SchemaType::Character, FormatProblem::RepeatOverflow) => Some((Character, TooWide)),
        _ => None,
    }
}

/// A date format that starts with no `9`, or that is only `9`s with one
/// separator (F06), or the four `9`s of `9999` (F25). Other formats of `9`s
/// with no separator load (`99999999`, `999999`; F23, F24), and no run decided
/// the rest.
fn date_shape(text: &str) -> Option<(Kind, Shape)> {
    if !text.starts_with('9') {
        return Some((Date, NoDatePart));
    }
    let only_parts = text.chars().all(|c| matches!(c, '9' | '/' | '-' | '.'));
    let separators = text.chars().filter(|c| *c != '9').count();
    let incomplete = match separators {
        0 => text == "9999",
        1 => true,
        _ => false,
    };
    (only_parts && incomplete).then_some((Date, IncompleteDate))
}

/// The OpenEdge message of a row, with its number. Only a message that
/// OpenEdge prints as written is in quotation marks. Error 22 names the
/// character and its place, which the reading of the format does not give, so
/// it gets a description without quotation marks.
fn openedge(shape: Shape, text: &str) -> String {
    match shape {
        Empty | NoDigits => {
            format!("\"Numeric format {text} provides for no digits.\" (148)")
        }
        IncompleteDate => format!("\"Date format {text} is incomplete.\" (154)"),
        TooWide => format!("\"Value  cannot be displayed using {text}.\" (74)"),
        _ => "error 22 (a character of the format is invalid)".to_string(),
    }
}

/// What the format does wrong, and what to write.
fn reason(shape: Shape) -> (&'static str, &'static str) {
    match shape {
        BadCharacter => (
            "has a literal character between its digit places, or a digit inside parentheses",
            "Put literal characters before the first digit place or after the last one, for example `>>9 kg`.",
        ),
        FillAfterDigits => (
            "has a sign or a fill character after the digits",
            "A number format has no fill text such as `-` or `)` between its digits: write the digits only, for example `>>9`.",
        ),
        TwoSigns => (
            "has two signs",
            "A number format has one sign, before or after its digits.",
        ),
        NoDigits | Empty => (
            "has no place for a digit",
            "Write at least one digit code, for example `>>9`.",
        ),
        TwoDecimalPoints => (
            "has two decimal points",
            "A number format has one decimal point.",
        ),
        NoDatePart => (
            "does not start with a date part",
            "Write three groups of `9`, for example `99/99/9999`.",
        ),
        IncompleteDate => (
            "has fewer than three date parts",
            "Write three groups of `9`, for example `99/99/9999`.",
        ),
        TwoSlashes => (
            "has two slashes",
            "A logical format has one slash between its two texts, for example `yes/no`.",
        ),
        TooWide => (
            "is wider than 32000 characters",
            "Use a width of 32000 or less.",
        ),
    }
}

fn type_name(kind: Kind) -> &'static str {
    match kind {
        Integer => "integer",
        Decimal => "decimal",
        Date => "date",
        Logical => "logical",
        Character => "character",
    }
}

fn finding(
    input: &DfInput<'_>,
    field: &Field,
    text: &str,
    (kind, shape): (Kind, Shape),
    place: Span,
) -> Diagnostic {
    let name = &field.display_name;
    let (what, fix) = reason(shape);
    input
        .finding(
            DF003,
            format!(
                "the `FORMAT` value `{}` of the {} field `{name}` {what}",
                shown(text),
                type_name(kind)
            ),
            place,
        )
        .with_help(format!(
            "OpenEdge refuses to load the file: {}. {fix}",
            openedge(shape, &shown(text))
        ))
}

/// The format as a message shows it: at most 40 characters.
fn shown(text: &str) -> String {
    const CHARACTERS_MAX: usize = 40;
    let mut shown: String = text.chars().take(CHARACTERS_MAX).collect();
    if text.chars().nth(CHARACTERS_MAX).is_some() {
        shown.push('…');
    }
    shown
}
