//! The values of the fake's data model, and how the AVM writes them in a frame
//! (`docs/design/debugger.md`, "String values").

use super::declare::is_class_type;

#[derive(Debug, Clone, PartialEq)]
pub enum Val {
    Unknown,
    Int(i64),
    /// A decimal as text, so `2.5` stays `2.5`.
    Dec(String),
    Str(String),
    Bool(bool),
    /// The id of an object.
    Obj(u32),
    /// The id of a handle (a query or a buffer).
    Handle(u32),
}

/// A literal of the source: a number, a quoted string, `TRUE`, `FALSE`, `YES`, `NO` or `?`.
pub fn literal(text: &str) -> Option<Val> {
    let text = text.trim();
    if text == "?" {
        return Some(Val::Unknown);
    }
    if let Some(inner) = text
        .strip_prefix('"')
        .and_then(|rest| rest.strip_suffix('"'))
        .or_else(|| {
            text.strip_prefix('\'')
                .and_then(|rest| rest.strip_suffix('\''))
        })
    {
        return Some(Val::Str(inner.replace("~~", "~")));
    }
    match text.to_ascii_uppercase().as_str() {
        "TRUE" | "YES" => return Some(Val::Bool(true)),
        "FALSE" | "NO" => return Some(Val::Bool(false)),
        _ => {}
    }
    if let Ok(number) = text.parse::<i64>() {
        return Some(Val::Int(number));
    }
    if text.parse::<f64>().is_ok() && text.contains('.') {
        return Some(Val::Dec(text.to_string()));
    }
    None
}

/// The default value of a variable of a type.
pub fn default_of(ty: &str) -> Val {
    match ty {
        "INTEGER" | "INT64" => Val::Int(0),
        "DECIMAL" => Val::Dec("0".to_string()),
        "CHARACTER" | "LONGCHAR" => Val::Str(String::new()),
        "LOGICAL" => Val::Bool(false),
        _ => Val::Unknown,
    }
}

/// The value as a variable of `ty` holds it.
pub fn coerce(value: Val, ty: &str) -> Val {
    match (ty, value) {
        // The whole part: the model has no use for the rounding of a decimal into an integer.
        ("INTEGER" | "INT64", Val::Dec(text)) => text
            .split('.')
            .next()
            .and_then(|whole| whole.parse::<i64>().ok())
            .map_or(Val::Unknown, Val::Int),
        ("DECIMAL", Val::Int(number)) => Val::Dec(number.to_string()),
        (_, value) => value,
    }
}

fn number(value: &Val) -> Option<f64> {
    match value {
        Val::Int(number) => Some(*number as f64),
        Val::Dec(text) => text.parse().ok(),
        _ => None,
    }
}

fn dec_text(number: f64) -> String {
    let text = format!("{number}");
    text.trim_end_matches(".0").to_string()
}

/// `left op right` for `+`, `-` and `*`, with the types that the model knows: numbers and, for
/// `+`, strings.
pub fn arithmetic(left: &Val, op: &str, right: &Val) -> Option<Val> {
    if let (Val::Str(a), "+", Val::Str(b)) = (left, op, right) {
        return Some(Val::Str(format!("{a}{b}")));
    }
    if let (Val::Int(a), Val::Int(b)) = (left, right) {
        return match op {
            "+" => a.checked_add(*b).map(Val::Int),
            "-" => a.checked_sub(*b).map(Val::Int),
            "*" => a.checked_mul(*b).map(Val::Int),
            _ => None,
        };
    }
    let (a, b) = (number(left)?, number(right)?);
    let result = match op {
        "+" => a + b,
        "-" => a - b,
        "*" => a * b,
        _ => return None,
    };
    Some(Val::Dec(dec_text(result)))
}

fn escaped(text: &str) -> String {
    text.replace('\n', "~n").replace('\r', "~r")
}

/// A value as a frame has it. `class` is the class of an object value.
pub fn wire(value: &Val, class: Option<&str>) -> String {
    match value {
        Val::Unknown => "?".to_string(),
        Val::Int(number) => number.to_string(),
        Val::Dec(text) => text.clone(),
        Val::Bool(flag) => if *flag { "yes" } else { "no" }.to_string(),
        Val::Str(text) => {
            let inner = format!("\"{}\"", escaped(text));
            format!("\u{12}{}{inner}", inner.chars().count())
        }
        Val::Handle(id) => id.to_string(),
        Val::Obj(id) => format!("{id}  (Class {})", class.unwrap_or("Progress.Lang.Object")),
    }
}

/// Whether the type holds an object.
pub fn holds_object(ty: &str) -> bool {
    is_class_type(ty)
}

/// Breaks every line of a frame into lines of at most 400 bytes, counted from its start, and
/// counts again after each break (observed on 12.8.9, `docs/design/debugger.md`).
pub fn wrap_rows(frame: &str) -> String {
    let mut out = String::with_capacity(frame.len() + frame.len() / 400 + 1);
    for (index, line) in frame.split('\n').enumerate() {
        if index > 0 {
            out.push('\n');
        }
        let mut bytes = 0;
        for character in line.chars() {
            if bytes + character.len_utf8() > 400 {
                out.push('\n');
                bytes = 0;
            }
            out.push(character);
            bytes += character.len_utf8();
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn literals() {
        assert_eq!(literal("\"a b\""), Some(Val::Str("a b".into())));
        assert_eq!(literal("10"), Some(Val::Int(10)));
        assert_eq!(literal("2.5"), Some(Val::Dec("2.5".into())));
        assert_eq!(literal("TRUE"), Some(Val::Bool(true)));
        assert_eq!(literal("?"), Some(Val::Unknown));
        assert_eq!(literal("iCount"), None);
    }

    #[test]
    fn a_string_counts_its_quotes_and_escapes_its_line_breaks() {
        assert_eq!(wire(&Val::Str("a;b\nc".into()), None), "\u{12}8\"a;b~nc\"");
        assert_eq!(wire(&Val::Bool(true), None), "yes");
        assert_eq!(wire(&Val::Obj(1002), Some("Child")), "1002  (Class Child)");
    }

    #[test]
    fn arithmetic_on_numbers_and_strings() {
        assert_eq!(
            arithmetic(&Val::Int(1), "+", &Val::Int(2)),
            Some(Val::Int(3))
        );
        assert_eq!(
            arithmetic(&Val::Dec("2.5".into()), "*", &Val::Int(2)),
            Some(Val::Dec("5".into()))
        );
        assert_eq!(
            arithmetic(&Val::Str("a".into()), "+", &Val::Str("b".into())),
            Some(Val::Str("ab".into()))
        );
    }

    #[test]
    fn a_row_wraps_every_400_bytes_from_its_own_start() {
        let wrapped = wrap_rows(&format!("{}\n{}", "a".repeat(450), "b".repeat(10)));
        let lines: Vec<&str> = wrapped.split('\n').collect();
        assert_eq!(lines[0].len(), 400);
        assert_eq!(lines[1].len(), 50);
        assert_eq!(lines[2], "bbbbbbbbbb");
    }
}
