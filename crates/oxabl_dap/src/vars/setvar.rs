//! The value that a person types for `setVariable`, as the constant that `assign` takes.
//!
//! The AVM reads one constant after the `=` (`docs/design/debugger.md`, "Set a variable"): no
//! expression, no name, no sum. It also reads words that run no code but are not literals
//! (`TODAY`, `NOW`), and it turns `~n` into the letter `n`. So the adapter writes the constant
//! itself, from a small grammar for each type, and never sends the text of the person as it is.

use oxabl_debug::AssignKind;

/// The longest text of a value that the adapter sends to `assign`.
pub const VALUE_BYTES_MAX: usize = 4096;

/// The types that the AVM assigns with a constant.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Kind {
    Integer,
    Decimal,
    Logical,
    Character,
    Date,
    DateTime,
}

/// Where a value can be set, and how the AVM names it: the word before the target (none for a
/// member of `THIS-OBJECT`, which the AVM refuses with a word), the target and its type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Setting {
    Allowed {
        word: Option<AssignKind>,
        target: String,
        kind: Kind,
    },
    /// The reason that the value is not set.
    Refused(String),
}

impl Setting {
    #[must_use]
    pub fn refused(reason: &str) -> Setting {
        Setting::Refused(reason.to_string())
    }
}

/// The kind of a declared type, or the reason that the type cannot be set. `LONGCHAR` is refused
/// by the AVM (error 5729), `RAW`, `MEMPTR` and `ROWID` too (4358, 4370), a handle takes no
/// number (3135), and an object is not a constant.
///
/// # Errors
///
/// The reason, as a clause that follows the name of the value.
pub fn kind_of(type_name: &str) -> Result<Kind, String> {
    match type_name.to_ascii_uppercase().as_str() {
        "INTEGER" | "INT64" => Ok(Kind::Integer),
        "DECIMAL" => Ok(Kind::Decimal),
        "LOGICAL" => Ok(Kind::Logical),
        "CHARACTER" => Ok(Kind::Character),
        "DATE" => Ok(Kind::Date),
        "DATETIME" | "DATETIME-TZ" => Ok(Kind::DateTime),
        "HANDLE" => Err("is a handle: the AVM takes no constant for it".to_string()),
        "LONGCHAR" | "RAW" | "MEMPTR" | "ROWID" | "RECID" => Err(format!(
            "is of type {}: the AVM does not assign it from a constant",
            type_name.to_ascii_uppercase()
        )),
        _ if super::format::is_primitive(type_name) => {
            Err(format!("is of type {type_name}, which is not set"))
        }
        _ => Err("is an object: it is not set from a constant".to_string()),
    }
}

/// The constant for a value that the person typed.
///
/// # Errors
///
/// The reason that the text is not a value of the kind. Nothing is sent then.
pub fn constant(kind: Kind, typed: &str) -> Result<String, String> {
    let text = typed.trim();
    if text.is_empty() {
        return Err("the value is empty: type `?` for the unknown value".to_string());
    }
    if text.len() > VALUE_BYTES_MAX {
        return Err(format!("the value is longer than {VALUE_BYTES_MAX} bytes"));
    }
    if text == "?" {
        return Ok("?".to_string());
    }
    match kind {
        Kind::Integer => integer(text),
        Kind::Decimal => decimal(text),
        Kind::Logical => logical(text),
        Kind::Character => character(text),
        Kind::Date => date(text),
        Kind::DateTime => date_time(text),
    }
}

fn unquoted(text: &str) -> &str {
    text.strip_prefix('"')
        .and_then(|rest| rest.strip_suffix('"'))
        .unwrap_or(text)
}

// An INT64 holds 19 digits. The text must fit in an `i64`: the AVM refuses what does not fit in
// an INTEGER (15747), and the adapter does not guess which of the two the value is for.
fn integer(text: &str) -> Result<String, String> {
    let digits = text.strip_prefix(['+', '-']).unwrap_or(text);
    let fits = digits.len() <= 40
        && digits.bytes().all(|byte| byte.is_ascii_digit())
        && text.parse::<i64>().is_ok();
    if digits.is_empty() || !fits {
        return Err(format!(
            "{text:?} is not a whole number that an INT64 holds"
        ));
    }
    Ok(text.to_string())
}

fn decimal(text: &str) -> Result<String, String> {
    let digits = text.strip_prefix(['+', '-']).unwrap_or(text);
    let (whole, fraction) = match digits.split_once('.') {
        Some((whole, fraction)) => (whole, Some(fraction)),
        None => (digits, None),
    };
    let only_digits = |part: &str| part.bytes().all(|byte| byte.is_ascii_digit());
    let fine = only_digits(whole)
        && fraction.is_none_or(|part| !part.is_empty() && only_digits(part))
        && (!whole.is_empty() || fraction.is_some())
        && digits.len() <= 40;
    if !fine {
        return Err(format!("{text:?} is not a decimal number"));
    }
    Ok(text.to_string())
}

fn logical(text: &str) -> Result<String, String> {
    match text.to_ascii_lowercase().as_str() {
        "yes" | "true" => Ok("yes".to_string()),
        "no" | "false" => Ok("no".to_string()),
        _ => Err(format!("{text:?} is not yes, no, true or false")),
    }
}

// The date as the AVM reads it with its date format (`-d`): the parts and their order are the
// AVM's to judge. The adapter only keeps out anything that is not digits and slashes.
fn date(text: &str) -> Result<String, String> {
    let inner = unquoted(text);
    let parts: Vec<&str> = inner.split('/').collect();
    let fine = parts.len() == 3
        && parts
            .iter()
            .all(|part| (1..=4).contains(&part.len()) && part.bytes().all(|b| b.is_ascii_digit()));
    if !fine {
        return Err(format!("{inner:?} is not a date written as 01/15/2026"));
    }
    Ok(inner.to_string())
}

fn date_time(text: &str) -> Result<String, String> {
    let inner = unquoted(text);
    let allowed = |byte: u8| byte.is_ascii_digit() || b"/:.+- TZ".contains(&byte);
    if !inner.contains('/') || inner.len() > 40 || !inner.bytes().all(allowed) {
        return Err(format!(
            "{inner:?} is not a date and time written as 01/15/2026 10:20:30.000"
        ));
    }
    Ok(format!("\"{inner}\""))
}

// A string, as the Variables view shows it (`"text"`) or as typed bare. One rule: the characters
// between the quotes are the characters of the value, as they stand. The view writes a line break
// as `~n` or `~r` and nothing else with a `~`, so a text with `~n` or `~r` in it cannot be told
// from a line break and is refused: the AVM reads `~n` as the letter `n` and cannot take a line
// break in an assigned string. The adapter writes the constant for the AVM itself: `~~` for a
// tilde, `~"` for a quote and `~{` for a brace (the AVM keeps a `{` as a character, but a
// preprocessor name in a string is a place where it could be read).
fn character(text: &str) -> Result<String, String> {
    let characters = text
        .strip_prefix('"')
        .and_then(|rest| rest.strip_suffix('"'))
        .filter(|_| text.len() >= 2)
        .unwrap_or(text);
    if let Some(bad) = characters.chars().find(|c| c.is_control()) {
        return Err(format!(
            "the text holds the control character U+{:04X}: the AVM cannot take a line break or a \
             control character in an assigned string",
            u32::from(bad)
        ));
    }
    if characters.contains("~n") || characters.contains("~r") {
        return Err(
            "the text holds `~n` or `~r`, which the view shows for a line break: the AVM cannot \
             take a line break in an assigned string"
                .to_string(),
        );
    }
    let mut out = String::with_capacity(characters.len() + 2);
    out.push('"');
    for character in characters.chars() {
        if matches!(character, '"' | '~' | '{') {
            out.push('~');
        }
        out.push(character);
    }
    out.push('"');
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn numbers_are_written_as_the_avm_reads_them() {
        assert_eq!(constant(Kind::Integer, " -12 "), Ok("-12".to_string()));
        assert!(constant(Kind::Integer, "3.7").is_err());
        assert!(constant(Kind::Integer, "4 + 1").is_err());
        assert!(constant(Kind::Integer, "iCount").is_err());
        assert!(constant(Kind::Integer, "0x10").is_err());
        // An INT64 holds 19 digits; one more does not fit.
        assert_eq!(
            constant(Kind::Integer, "9223372036854775807"),
            Ok("9223372036854775807".to_string())
        );
        assert_eq!(
            constant(Kind::Integer, "-9223372036854775808"),
            Ok("-9223372036854775808".to_string())
        );
        assert!(constant(Kind::Integer, "9223372036854775808").is_err());
        assert_eq!(constant(Kind::Decimal, "-.5"), Ok("-.5".to_string()));
        assert_eq!(constant(Kind::Decimal, "7"), Ok("7".to_string()));
        assert!(constant(Kind::Decimal, "1.5.").is_err());
        assert!(constant(Kind::Decimal, "1e3").is_err());
        assert!(constant(Kind::Decimal, ".").is_err());
    }

    #[test]
    fn the_unknown_value_and_a_logical_are_words_the_avm_knows() {
        for kind in [Kind::Integer, Kind::Character, Kind::Date, Kind::Logical] {
            assert_eq!(constant(kind, "?"), Ok("?".to_string()));
        }
        assert_eq!(constant(Kind::Logical, "TRUE"), Ok("yes".to_string()));
        assert_eq!(constant(Kind::Logical, "No"), Ok("no".to_string()));
        assert!(constant(Kind::Logical, "1").is_err());
        assert!(constant(Kind::Integer, "").is_err());
    }

    #[test]
    fn a_word_that_runs_nothing_but_is_no_literal_is_not_sent() {
        assert!(constant(Kind::Date, "TODAY").is_err());
        assert!(constant(Kind::DateTime, "NOW").is_err());
        assert_eq!(
            constant(Kind::Date, "\"02/21/2026\""),
            Ok("02/21/2026".to_string())
        );
        assert_eq!(
            constant(Kind::DateTime, "03/01/2026 11:12:13.000"),
            Ok("\"03/01/2026 11:12:13.000\"".to_string())
        );
        assert!(constant(Kind::DateTime, "03/01/2026 \"x\"").is_err());
    }

    #[test]
    fn a_string_is_quoted_with_its_quote_and_tilde_escaped() {
        assert_eq!(
            constant(Kind::Character, "hello"),
            Ok("\"hello\"".to_string())
        );
        assert_eq!(
            constant(Kind::Character, "\"with space\""),
            Ok("\"with space\"".to_string())
        );
        assert_eq!(
            constant(Kind::Character, "a;b = c"),
            Ok("\"a;b = c\"".to_string())
        );
        // The characters between the quotes are the characters of the value, and the adapter
        // escapes a quote, a tilde and a brace for the AVM.
        assert_eq!(
            constant(Kind::Character, "\"q\"uote~x\""),
            Ok("\"q~\"uote~~x\"".to_string())
        );
        assert_eq!(
            constant(Kind::Character, "\"a~~b~\"c\""),
            Ok("\"a~~~~b~~~\"c\"".to_string())
        );
        assert_eq!(
            constant(Kind::Character, "{&OPSYS} {x.i}"),
            Ok("\"~{&OPSYS} ~{x.i}\"".to_string())
        );
    }

    // What the AVM makes of a constant that the adapter wrote: the text between the quotes, with
    // each `~` taking the character that follows it (observed on 12.8.9).
    fn avm_reads(constant: &str) -> String {
        let inner = &constant[1..constant.len() - 1];
        let mut out = String::new();
        let mut chars = inner.chars();
        while let Some(character) = chars.next() {
            if character == '~' {
                out.extend(chars.next());
            } else {
                out.push(character);
            }
        }
        out
    }

    #[test]
    fn a_string_that_the_view_showed_sets_the_same_string_again() {
        use super::super::format::display;
        use oxabl_debug::Value;
        for original in [
            "plain",
            "",
            "a\"b",
            "\"",
            "\"quoted\"",
            "a~~b",
            "a~b",
            "~\"",
            "~",
            "{&OPSYS}",
            "a{b",
            " lead and trail ",
            "a;b = c",
            "100%",
            "é€",
        ] {
            let shown = display(&Value::Text(original.to_string()));
            let sent = constant(Kind::Character, &shown)
                .unwrap_or_else(|reason| panic!("{original:?} shown as {shown}: {reason}"));
            assert_eq!(avm_reads(&sent), original, "shown as {shown}");
        }
        // A line break is shown as `~n`, and the same text typed is a refused value: setting it
        // would turn the line break into the letter `n`.
        let shown = display(&Value::Text("a\nb".to_string()));
        assert_eq!(shown, "\"a~nb\"");
        assert!(constant(Kind::Character, &shown).is_err());
    }

    #[test]
    fn a_line_break_and_a_control_character_are_refused() {
        assert!(constant(Kind::Character, "\"a~nb\"").is_err());
        assert!(constant(Kind::Character, "\"a~rb\"").is_err());
        assert!(constant(Kind::Character, "a\tb").is_err());
        assert!(constant(Kind::Character, "a\u{7}b").is_err());
    }

    #[test]
    fn the_types_that_the_avm_does_not_assign_say_why() {
        assert!(kind_of("INTEGER").is_ok());
        assert!(kind_of("datetime-tz").is_ok());
        for refused in ["LONGCHAR", "RAW", "MEMPTR", "ROWID", "HANDLE", "Holder"] {
            assert!(kind_of(refused).is_err(), "{refused}");
        }
    }
}
