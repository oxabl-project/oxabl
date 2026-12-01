//! How a value of the AVM looks to the editor, and the shapes of the values that name an object
//! or an array.

use oxabl_debug::Value;

/// The longest text of a value that the adapter sends: a `CHARACTER` of 30,000 characters is
/// useless in a variables view and costs the editor and the pipe.
pub const VALUE_CHARS_MAX: usize = 1000;

/// The text, cut at `VALUE_CHARS_MAX` characters with `…` as the sign of the cut.
#[must_use]
pub fn cut(text: &str) -> String {
    match text.char_indices().nth(VALUE_CHARS_MAX) {
        Some((at, _)) => format!("{}…", &text[..at]),
        None => text.to_string(),
    }
}

fn escape(text: &str) -> String {
    text.replace('\n', "~n").replace('\r', "~r")
}

/// The value as text for the editor: a string in quotes with its line breaks as `~n` and `~r`,
/// `?` for the unknown value, an object as `Class (id 1002)`, anything else as the AVM wrote it.
#[must_use]
pub fn display(value: &Value) -> String {
    match value {
        Value::Unknown => "?".to_string(),
        Value::Text(text) => cut(&format!("\"{}\"", escape(text))),
        Value::LongText { size, preview } => {
            let shown = cut(&format!("\"{}\"", escape(preview)));
            match u64::try_from(preview.chars().count()) {
                Ok(count) if count < *size => format!("{shown} ({size} characters)"),
                _ => shown,
            }
        }
        Value::Bare(text) | Value::Counted(text) => match object_of(text) {
            Some((id, class)) => cut(&format!("{class} (id {id})")),
            None => cut(text),
        },
    }
}

/// The text of an object value, `<id>  (Class <name>)`: the id and the class.
#[must_use]
pub fn object_of(text: &str) -> Option<(&str, &str)> {
    let (id, rest) = text.split_once("(Class ")?;
    let id = id.trim();
    let class = rest.strip_suffix(')')?;
    if id.is_empty() || !id.bytes().all(|byte| byte.is_ascii_digit()) || class.is_empty() {
        return None;
    }
    Some((id, class))
}

/// The class that an object value names. `None` for any other value, `?` included.
#[must_use]
pub fn object_class(value: &Value) -> Option<String> {
    match value {
        Value::Bare(text) | Value::Counted(text) => {
            object_of(text).map(|(_, class)| class.to_string())
        }
        _ => None,
    }
}

/// The size in the value of an array, `[3]`.
#[must_use]
pub fn array_len(value: &Value) -> Option<usize> {
    match value {
        Value::Bare(text) => text
            .strip_prefix('[')?
            .strip_suffix(']')?
            .parse::<usize>()
            .ok(),
        _ => None,
    }
}

/// The types that hold no object. Any other type name is a class.
const PRIMITIVE_TYPES: [&str; 19] = [
    "BLOB",
    "CHARACTER",
    "CLOB",
    "COM-HANDLE",
    "DATE",
    "DATETIME",
    "DATETIME-TZ",
    "DECIMAL",
    "HANDLE",
    "INT64",
    "INTEGER",
    "LOGICAL",
    "LONGCHAR",
    "MEMPTR",
    "RAW",
    "RECID",
    "ROWID",
    "WIDGET-HANDLE",
    "UNKNOWN",
];

#[must_use]
pub fn is_primitive(type_name: &str) -> bool {
    PRIMITIVE_TYPES
        .iter()
        .any(|primitive| primitive.eq_ignore_ascii_case(type_name))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_string_shows_in_quotes_with_its_line_breaks() {
        assert_eq!(display(&Value::Text("a;b\nc".into())), "\"a;b~nc\"");
        assert_eq!(display(&Value::Unknown), "?");
        assert_eq!(display(&Value::Bare("42".into())), "42");
    }

    #[test]
    fn an_object_shows_its_class_and_id() {
        let value = Value::Bare("1002  (Class Child)".into());
        assert_eq!(display(&value), "Child (id 1002)");
        assert_eq!(object_class(&value).as_deref(), Some("Child"));
        assert_eq!(object_class(&Value::Bare("[3]".into())), None);
        assert_eq!(object_class(&Value::Unknown), None);
        assert_eq!(object_of("x  (Class A)"), None);
    }

    #[test]
    fn an_array_value_names_its_size() {
        assert_eq!(array_len(&Value::Bare("[1500]".into())), Some(1500));
        assert_eq!(array_len(&Value::Bare("[x]".into())), None);
        assert_eq!(array_len(&Value::Text("[3]".into())), None);
    }

    #[test]
    fn a_long_value_is_cut_at_a_character() {
        let text = "é".repeat(VALUE_CHARS_MAX + 5);
        let shown = cut(&text);
        assert_eq!(shown.chars().count(), VALUE_CHARS_MAX + 1);
        assert!(shown.ends_with('…'));
        assert_eq!(cut("short"), "short");
    }

    #[test]
    fn an_object_value_with_a_long_class_name_is_cut() {
        let value = Value::Bare(format!("1002  (Class {})", "C".repeat(5000)));
        assert_eq!(display(&value).chars().count(), VALUE_CHARS_MAX + 1);
    }

    #[test]
    fn a_long_text_value_says_how_long_it_is() {
        let value = Value::LongText {
            size: 210_000,
            preview: "yyy".into(),
        };
        assert_eq!(display(&value), "\"yyy\" (210000 characters)");
    }

    #[test]
    fn a_type_that_is_not_built_in_is_a_class() {
        assert!(is_primitive("integer"));
        assert!(!is_primitive("Progress.Lang.Object"));
    }
}
