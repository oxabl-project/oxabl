//! Which expressions the adapter lets `evaluate` send to the AVM.
//!
//! The AVM's `watch` command reads an expression in the selected frame. It reads a name, an
//! array item, a field and the attributes of a handle, and it gives no value for an operator or a
//! function (observed on 12.8.9: `iCount + 1` is `UNKNOWN`). It may still run a method call that
//! has parentheses, and a debugger must never change the program by a hover, so the adapter
//! sends only what has the form of a reference: names, `[n]` items, `.` and `:` paths. No
//! blank, quote, parenthesis, operator or `;` passes.

/// The longest expression that `evaluate` sends.
pub const EXPRESSION_CHARS_MAX: usize = 256;

const REFUSED: &str = "only a variable, an array item, a field or a property can be evaluated \
    (for example `name`, `name[2]`, `buffer.field`, `object:Property`)";

fn is_name_char(character: char) -> bool {
    character.is_alphanumeric() || matches!(character, '_' | '-' | '$' | '&' | '%' | '#')
}

// A name, or a digit string, inside brackets or between separators.
fn is_name(text: &str) -> bool {
    !text.is_empty() && text.chars().all(is_name_char)
}

// One part between `:` or `.`: a name, with at most one `[index]` after it. The index is a number
// or a name.
fn is_part(part: &str) -> bool {
    match part.split_once('[') {
        None => is_name(part),
        Some((name, rest)) => match rest.strip_suffix(']') {
            Some(index) => is_name(name) && is_name(index),
            None => false,
        },
    }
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
    // A path of both is a reference too: `oHolder:Inner:Memo`, `ttOrder.ordName`.
    let valid = text.split([':', '.']).all(is_part);
    if !valid {
        return Err(REFUSED.to_string());
    }
    Ok(text)
}

/// Whether the expression is one name, which `list variables` and `list parameters` can answer
/// with no watch.
#[must_use]
pub fn is_plain_name(text: &str) -> bool {
    !text.contains([':', '.', '[']) && is_name(text)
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
            "aInt[iCount]",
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
    fn a_plain_name_needs_no_watch() {
        assert!(is_plain_name("iCount"));
        assert!(!is_plain_name("a.b"));
        assert!(!is_plain_name("a[1]"));
        assert!(!is_plain_name("a:b"));
    }
}
