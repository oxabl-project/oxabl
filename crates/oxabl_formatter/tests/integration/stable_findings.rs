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
fn an_unterminated_comment_or_string_keeps_its_line_endings() {
    // The lexer gives an invalid token that runs to the end of the file. The
    // printer kept one `\r` of the `\r\r\n` and wrote its own `\n`, so the
    // token lost a byte on each pass. It keeps the bytes now.
    for src in ["e\n\"abc\r\r\n\n", "e\n/*\r\r\n\n", "e\n/* a\r\r\nb\n"] {
        assert_stable(src, Some(src));
    }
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

/// An accessor in a class, indented by 2 columns in the input.
fn accessor(body: &str) -> String {
    format!(
        "CLASS c2:\n  DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n    {body}\n    END {}.\nEND CLASS.\n",
        if body.starts_with("GET") {
            "GET"
        } else {
            "SET"
        }
    )
}

#[test]
fn a_continuation_line_of_a_statement_on_the_head_line_does_not_move_on_each_pass() {
    // The statement starts on the head line, which takes the head's column, so
    // its continuation line keeps its offset from the head line.
    assert_stable(
        &accessor("GET(): RETURN \"a\" +\n        \"b\"."),
        Some(
            "CLASS c2:\n    DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n      GET(): RETURN \"a\" +\n          \"b\".\n      END GET.\nEND CLASS.\n",
        ),
    );
    assert_stable(
        &accessor("SET(INPUT v AS CHARACTER): p = v\n        + \"x\"."),
        Some(
            "CLASS c2:\n    DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n      SET(INPUT v AS CHARACTER): p = v\n          + \"x\".\n      END SET.\nEND CLASS.\n",
        ),
    );
    // The `END` shares the last line.
    assert_stable(
        "CLASS c2:\n  DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n    GET(): RETURN \"a\" +\n        \"b\". END GET.\nEND CLASS.\n",
        Some(
            "CLASS c2:\n    DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n      GET(): RETURN \"a\" +\n          \"b\". END GET.\nEND CLASS.\n",
        ),
    );
}

#[test]
fn a_multi_line_trailing_comment_in_an_accessor_body_does_not_move_on_each_pass() {
    // The second line of the comment is covered by the property only. It
    // follows the property's shift once and then stays.
    assert_stable(
        &accessor("GET():\n      RETURN p. /* a\n         b */"),
        Some(
            "CLASS c2:\n    DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n      GET():\n          RETURN p. /* a\n           b */\n      END GET.\nEND CLASS.\n",
        ),
    );
    assert_stable(
        &accessor("GET(): /* a\n         b */\n      RETURN p."),
        Some(
            "CLASS c2:\n    DEFINE PUBLIC PROPERTY p AS CHARACTER NO-UNDO\n      GET(): /* a\n           b */\n          RETURN p.\n      END GET.\nEND CLASS.\n",
        ),
    );
}

/// Formatting `src` bails, or gives text that a second pass leaves alone.
/// Returns the first pass, or `None` for a bail.
fn format_once_stable(src: &str) -> Option<String> {
    let style = StyleGuide::default_base();
    match try_format_source(src, &style) {
        Ok(once) => {
            assert_eq!(
                try_format_source(&once, &style).as_deref(),
                Ok(once.as_str()),
                "second format of {src:?} changed the output"
            );
            Some(once)
        }
        Err(FormatFailure::Bail(_)) => None,
        Err(other) => panic!("unexpected result for {src:?}: {other:?}"),
    }
}

#[test]
fn an_unterminated_preprocessor_reference_keeps_its_carriage_returns() {
    // The fuzz input: the reference runs to the end of the file, with a run of
    // `\r` before a `\n` in a file whose lines mostly end in `\n`. The printer
    // took one `\r` of the run for the line ending it writes itself.
    assert_stable("{&d'//\0\0\0\x11\r\r\r\r\n\n\n\0c\0J", None);
    assert_stable("{&d\r\r\n\n", None);
}

/// The line endings and fillers of the cases below: `(eol, filler)`. The
/// filler decides which ending the flush writes.
const ENDINGS: [(&str, &str); 4] = [
    // Lines mostly end in `\n`: the flush writes `\n`.
    ("\r\r\n", "a = 1.\nb = 2.\n"),
    ("\r\r\r\r\n", "a = 1.\nb = 2.\n"),
    // Lines mostly end in `\r\n`: the flush writes `\r\n`.
    ("\r\r\n", "a = 1.\r\nb = 2.\r\n"),
    ("\r\r\r\r\n", "a = 1.\r\nb = 2.\r\n"),
];

#[test]
fn a_token_that_spans_lines_keeps_a_run_of_carriage_returns() {
    // The same `\r\r\n` inside each kind of value-bearing token that can hold a
    // line break, once in a file of `\n` lines and once in a file of `\r\n`
    // lines. The formatter keeps the token bytes as they are.
    let tokens = [
        "x = \"a{eol}b\".",
        "x = 'a{eol}b'.",
        "x = \"a~{eol}b\".",
        "{&name{eol}}",
        "x = {&name{eol}}.",
        "{inc.i{eol} a}",
        "{inc.i &x=1{eol} &y=2}",
        "x = {inc.i{eol}}.",
    ];
    for token in tokens {
        for (eol, filler) in ENDINGS {
            let token = token.replace("{eol}", eol);
            let src = format!("{filler}{token}\n");
            let once =
                format_once_stable(&src).unwrap_or_else(|| panic!("{src:?}: the formatter bailed"));
            assert!(
                once.contains(&token),
                "{src:?} gave {once:?}: the token changed"
            );
        }
    }
}

#[test]
fn text_that_spans_lines_but_is_trivia_or_a_directive_is_stable() {
    // Comments, directive text, line-continued macro values and a token that
    // runs to the end of the file (the line ending the formatter adds there
    // may change the token, so it may bail): a second pass must not drift.
    let texts = [
        "&SCOPED-DEFINE m a ~{eol}b",
        "&GLOBAL-DEFINE m \"a ~{eol}b\"",
        "&IF 1 = 1{eol} &THEN x = 1. &ENDIF",
        "&ANALYZE-SUSPEND _UIB-CODE-BLOCK{eol}x = 1.{eol}&ANALYZE-RESUME",
        "x = 1. /* a{eol}b */",
        "x = 1. // a{eol}y = 2.",
        "/* a{eol}",
        "{&name{eol}",
        "{inc.i{eol}",
        "\"a{eol}",
        "x = ~{eol}1.",
    ];
    for text in texts {
        for (eol, filler) in ENDINGS {
            let src = format!("{filler}{}\n", text.replace("{eol}", eol));
            format_once_stable(&src);
        }
    }
}
