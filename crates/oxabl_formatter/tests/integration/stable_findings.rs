//! Inputs from the `format` fuzz target where a second pass changed the output
//! (`fuzz/findings/format`). Each case is a small synthetic text.

use oxabl_formatter::{FormatFailure, try_format_source};
use oxabl_style::StyleGuide;

/// Formatting `src` bails, or gives `expected`; either way a second pass
/// changes nothing.
fn assert_stable(src: &str, expected: Option<&str>) {
    let style = StyleGuide::default_base();
    match (try_format_source(src, &style), expected) {
        (Ok(once), Some(expected)) => {
            assert_eq!(once, expected, "first format of {src:?}");
            assert_eq!(
                try_format_source(&once, &style).as_deref(),
                Ok(once.as_str()),
                "second format of {src:?} changed the output"
            );
        }
        (Err(FormatFailure::Bail(_)), None) => {}
        (other, _) => panic!("unexpected result for {src:?}: {other:?}"),
    }
}

#[test]
fn an_unterminated_comment_keeps_its_line_endings() {
    // The lexer gives an invalid token that runs to the end of the file. The
    // printer keeps one `\r` of the `\r\r\n` and writes its own `\n`, so the
    // token lost a byte on each pass until the guard compared invalid tokens.
    assert_stable("e\n/*\r\r\n\n", None);
    assert_stable("e\n/* a\r\r\nb\n", None);
    // A CRLF file keeps the `\r\r\n` as written.
    assert_stable("x\r\n/* a\r\r\nb\r\n", Some("x\r\n/* a\r\r\nb\r\n"));
}

#[test]
fn stray_tokens_inside_a_property_do_not_move_on_each_pass() {
    // The line `, END` follows the accessor body and is covered by no body
    // statement, so the accessor shift must not move it.
    assert_stable(
        "DEF PROPERTY g AS O\n  GET:.\n, END ",
        Some("DEF PROPERTY g AS O\n  GET:.\n, END \n"),
    );
    assert_stable(
        "DEF PROPERTY g AS O\n  GET:\n  x = 1.\n  ,\n  END GET.\n",
        Some("DEF PROPERTY g AS O\n  GET:\n      x = 1.\n  ,\n  END GET.\n"),
    );
}
