//! Which expressions `evaluate` may read, and the shape of a reference.
//!
//! The AVM's `watch` command reads an expression in the selected frame, and the AVM reads it
//! again at every later `show watch`. A hover or a watch must never run program code, so the
//! adapter decides in two steps. This module is the first one: only the form of a reference
//! passes (names, `[n]` items with a number, `.` and `:` paths), and `Reference` says which kind
//! of reference it is. `read::plan` is the second one: it sends a watch only for a reference
//! whose root is in the lists of the frame and whose path the observations show to be a read
//! (`docs/design/debugger.md`, "`evaluate`").

/// The longest expression that `evaluate` sends.
pub const EXPRESSION_CHARS_MAX: usize = 256;

/// The text for a refused form.
pub const REFUSED: &str = "only a variable, an array item, a field or a property can be evaluated \
    (for example `name`, `name[2]`, `buffer.field`, `object:Property`)";

fn is_name_char(character: char) -> bool {
    character.is_alphanumeric() || matches!(character, '_' | '-' | '$' | '&' | '%' | '#')
}

fn is_name(text: &str) -> bool {
    !text.is_empty() && text.chars().all(is_name_char)
}

// The index of an item is a number. The AVM gives no value for a name in the brackets
// (observed on 12.8.9: `aInt[iCount]` is `UNKNOWN`), so a name there is refused.
fn is_number(text: &str) -> bool {
    !text.is_empty() && text.bytes().all(|byte| byte.is_ascii_digit())
}

// One part between `:` or `.`: a name, with at most one `[number]` after it.
fn is_part(part: &str) -> bool {
    match part.split_once('[') {
        None => is_name(part),
        Some((name, rest)) => match rest.strip_suffix(']') {
            Some(index) => is_name(name) && is_number(index),
            None => false,
        },
    }
}

/// The name of a part, without its `[index]`.
#[must_use]
pub fn base_name(part: &str) -> &str {
    part.split_once('[').map_or(part, |(name, _)| name)
}

/// The expression as the AVM gets it, or the reason it is not a read.
///
/// # Errors
///
/// The text for the editor: the expression is empty, too long, or not a reference.
pub fn validate(text: &str) -> Result<&str, String> {
    let text = text.trim();
    if text.is_empty() {
        return Err("the expression is empty".to_string());
    }
    if text.chars().count() > EXPRESSION_CHARS_MAX {
        return Err(format!(
            "the expression is longer than {EXPRESSION_CHARS_MAX} characters"
        ));
    }
    // `a.b` names a field of a buffer, `a:b` a member of an object or an attribute of a handle.
    if !text.split([':', '.']).all(is_part) {
        return Err(REFUSED.to_string());
    }
    Ok(text)
}

/// What a valid expression names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Reference<'a> {
    /// `name` or `name[n]`: a variable, a parameter, an item of an array, a buffer, a table or a
    /// dataset of the frame.
    Name { name: &'a str, indexed: bool },
    /// `buffer.field` or `buffer.field[n]`.
    Field { buffer: &'a str },
    /// `root:member`, `root:member:member[n]`: the parts as written, the first is the root.
    Members { parts: Vec<&'a str> },
    /// A name with a `.` in front of a `:`, or with several `.`: a class path or a qualified
    /// name (`Pkg.Stat:Prop`, `DICTDB._File.name`). It names nothing of the frame.
    Qualified,
}

/// The kind of a valid expression (one that `validate` returned).
#[must_use]
pub fn classify(text: &str) -> Reference<'_> {
    let dots = text.matches('.').count();
    let colons = text.matches(':').count();
    match (dots, colons) {
        (0, 0) => Reference::Name {
            name: base_name(text),
            indexed: text.contains('['),
        },
        (1, 0) => match text.split_once('.') {
            Some((buffer, _)) => Reference::Field { buffer },
            None => Reference::Qualified,
        },
        (0, _) => Reference::Members {
            parts: text.split(':').collect(),
        },
        _ => Reference::Qualified,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_reference_passes() {
        for text in [
            "iCount",
            " cText ",
            "aInt[2]",
            "ttOrder.ordName",
            "oHolder:Inner:Memo",
            "THIS-OBJECT:Sizes[2]",
            "dsOrder:NUM-BUFFERS",
            "Next-Sibling",
            "h:SENSITIVE",
        ] {
            assert!(validate(text).is_ok(), "{text}");
        }
        assert_eq!(validate("  iCount ").unwrap_or(""), "iCount");
    }

    #[test]
    fn anything_that_could_do_more_than_read_is_refused() {
        for text in [
            "",
            "   ",
            "iCount = 5",
            "iCount + 1",
            "oHolder:Describe(\"x\")",
            "RUN sub1",
            "DYNAMIC-FUNCTION(\"f\")",
            "h:DELETE-ME()",
            "a;b",
            "a\nb",
            "\"text\"",
            "x[",
            "x[1][2]",
            "x[]",
            ":a",
            "a:",
            "a..b",
            "a, b",
            "a\0b",
            "a<>b",
            "a@b",
        ] {
            assert!(validate(text).is_err(), "{text:?}");
        }
        assert!(validate(&"a".repeat(EXPRESSION_CHARS_MAX + 1)).is_err());
        assert!(validate(&"a".repeat(EXPRESSION_CHARS_MAX)).is_ok());
    }

    #[test]
    fn an_index_is_a_number() {
        // The AVM gives no value for `aInt[iCount]`: it would only use a watch for nothing.
        assert!(validate("aInt[iCount]").is_err());
        assert!(validate("aInt[-1]").is_err());
        assert!(validate("aInt[1]").is_ok());
        assert!(validate("oHolder:Items[12]:Name").is_ok());
    }

    #[test]
    fn a_reference_has_a_kind() {
        assert_eq!(
            classify("iCount"),
            Reference::Name {
                name: "iCount",
                indexed: false
            }
        );
        assert_eq!(
            classify("aInt[2]"),
            Reference::Name {
                name: "aInt",
                indexed: true
            }
        );
        assert_eq!(
            classify("ttOrder.ordName"),
            Reference::Field { buffer: "ttOrder" }
        );
        assert_eq!(
            classify("oHolder:Inner:Memo"),
            Reference::Members {
                parts: vec!["oHolder", "Inner", "Memo"]
            }
        );
        // A class path is not in the frame, and would load the class.
        assert_eq!(classify("Pkg.Stat:Prop"), Reference::Qualified);
        assert_eq!(classify("a.b.c"), Reference::Qualified);
        assert_eq!(classify("a:b.c"), Reference::Qualified);
    }
}
