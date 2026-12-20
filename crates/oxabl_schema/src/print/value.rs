//! How the value of one attribute is written: the quoting, the words and the
//! numbers. One function, [`render`], turns a model value into text for the
//! style that the layout table gives the attribute.

use crate::schema::{IndexField, Trigger};

/// A model value of an attribute, before it is written. The layout row of the
/// attribute decides how it is written.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AttrValue<'a> {
    /// The text of a string attribute, as the model keeps it (`""` already
    /// decoded to `"`).
    Text(&'a str),
    /// A number. A sequence limit and a `LOB-BYTES` count both fit.
    Integer(i128),
    /// A flag. `true` is written, `false` is the default and is written only
    /// where the keyword has a negative form or a `yes`/`no` value.
    Flag(bool),
    /// The unknown value, written `?`. In an `UPDATE` it clears the attribute.
    Unknown,
    /// A `TABLE-TRIGGER` or `FIELD-TRIGGER`.
    Trigger(&'a Trigger),
    /// The event of a trigger that an `UPDATE` removes: `"CREATE" DELETE`.
    TriggerDelete(&'a str),
    /// An `INDEX-FIELD`.
    IndexField(&'a IndexField),
}

/// How the layout table writes the value of one attribute.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Style {
    /// A quoted string.
    Quoted,
    /// A bare word when the text is one, else a quoted string.
    Word,
    /// A decimal number.
    Number,
    /// The keyword alone, when the flag is true.
    Flag,
    /// The keyword and `yes` or `no`.
    YesNo,
    /// `"event" [NO-]OVERRIDE PROCEDURE "name" CRC "x"` of a field, which the
    /// dump ends with a space.
    Trigger,
    /// The same of a table.
    TableTrigger,
    /// `"name" ASCENDING|DESCENDING [ABBREVIATED] [UNSORTED]`.
    IndexField,
    /// A field attribute that the model keeps as text in `Field::extras`: a
    /// number is bare, anything else is quoted.
    ExtraNumber,
    /// As above, always quoted.
    ExtraText,
    /// An unknown attribute of a field: bare when it is a number, nothing when
    /// it is empty, else quoted.
    ExtraAuto,
    /// The negative keyword of another row (`NULL-ALLOWED`): never written on
    /// its own.
    Inverse,
    /// An attribute of the grammar that the model does not keep.
    NotKept,
}

impl Style {
    /// Whether the dump writes a space after the end of the line of this style.
    pub(crate) fn trailing_space(self) -> bool {
        matches!(
            self,
            Style::Trigger | Style::TableTrigger | Style::IndexField
        )
    }
}

/// What [`render`] makes of a value.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Rendered {
    /// Nothing is written: a flag that is false, a style that writes nothing,
    /// or a value that does not belong to the style.
    Skip,
    /// The keyword alone.
    Flag,
    /// The text after the keyword.
    Value(String),
}

/// `text` in quotes, each `"` doubled: the reverse of the loader's decoding.
pub(crate) fn quote(text: &str) -> String {
    let mut out = String::with_capacity(text.len() + 2);
    out.push('"');
    for ch in text.chars() {
        if ch == '"' {
            out.push('"');
        }
        out.push(ch);
    }
    out.push('"');
    out
}

/// Whether `text` is a run of letters, digits, `_` and `-`: a word that the
/// tokenizer reads back as one token and that no reader takes for a number,
/// the unknown value or a directive.
pub(crate) fn is_bare_word(text: &str) -> bool {
    !text.is_empty()
        && text
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b'-')
}

/// Whether `text` can stand as an attribute keyword: one word token.
pub(crate) fn is_keyword_text(text: &str) -> bool {
    !text.is_empty()
        && !text.chars().any(|ch| {
            ch.is_whitespace()
                || ch.is_control()
                || matches!(
                    ch,
                    '"' | '\'' | '(' | ')' | '=' | ',' | '.' | '#' | '?' | '@'
                )
        })
}

fn is_digits(text: &str) -> bool {
    !text.is_empty() && text.bytes().all(|b| b.is_ascii_digit())
}

/// A bare word, or a quoted string for a text that is not one.
pub(crate) fn word_or_quoted(text: &str) -> String {
    if is_bare_word(text) {
        text.to_string()
    } else {
        quote(text)
    }
}

/// The text of a trigger after its keyword.
pub(crate) fn trigger_text(trigger: &Trigger) -> String {
    let mut out = quote(&trigger.event);
    out.push_str(if trigger.overridable {
        " OVERRIDE"
    } else {
        " NO-OVERRIDE"
    });
    if let Some(procedure) = &trigger.procedure {
        out.push_str(" PROCEDURE ");
        out.push_str(&quote(procedure));
    }
    out.push_str(" CRC ");
    out.push_str(&quote(trigger.crc.as_deref().unwrap_or("?")));
    out
}

/// The text of an index field after its keyword.
pub(crate) fn index_field_text(field: &IndexField) -> String {
    let mut out = quote(&field.display_name);
    out.push_str(if field.ascending {
        " ASCENDING"
    } else {
        " DESCENDING"
    });
    if field.abbreviated {
        out.push_str(" ABBREVIATED");
    }
    if field.unsorted {
        out.push_str(" UNSORTED");
    }
    out
}

/// Writes `value` in `style`.
pub(crate) fn render(style: Style, value: &AttrValue<'_>) -> Rendered {
    if matches!(style, Style::Inverse | Style::NotKept) {
        return Rendered::Skip;
    }
    if *value == AttrValue::Unknown {
        return Rendered::Value("?".to_string());
    }
    match (style, value) {
        (Style::Quoted | Style::ExtraText, AttrValue::Text(text)) => Rendered::Value(quote(text)),
        (Style::Word, AttrValue::Text(text)) => Rendered::Value(word_or_quoted(text)),
        (Style::Number | Style::ExtraNumber, AttrValue::Integer(number)) => {
            Rendered::Value(number.to_string())
        }
        (Style::ExtraNumber, AttrValue::Text(text)) if is_digits(text) => {
            Rendered::Value((*text).to_string())
        }
        (Style::ExtraNumber, AttrValue::Text(text)) => Rendered::Value(quote(text)),
        (Style::ExtraAuto, AttrValue::Text("")) => Rendered::Flag,
        (Style::ExtraAuto, AttrValue::Text(text)) if is_digits(text) => {
            Rendered::Value((*text).to_string())
        }
        (Style::ExtraAuto, AttrValue::Text(text)) => Rendered::Value(quote(text)),
        (Style::Flag, AttrValue::Flag(true)) => Rendered::Flag,
        (Style::YesNo, AttrValue::Flag(on)) => {
            Rendered::Value(if *on { "yes" } else { "no" }.to_string())
        }
        (Style::Trigger | Style::TableTrigger, AttrValue::Trigger(trigger)) => {
            Rendered::Value(trigger_text(trigger))
        }
        (Style::Trigger | Style::TableTrigger, AttrValue::TriggerDelete(event)) => {
            Rendered::Value(format!("{} DELETE", quote(event)))
        }
        (Style::IndexField, AttrValue::IndexField(field)) => {
            Rendered::Value(index_field_text(field))
        }
        _ => Rendered::Skip,
    }
}
