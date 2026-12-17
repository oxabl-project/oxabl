//! Legal ABL that the parser once rejected. The formatter must take each form,
//! keep its tokens, and leave an already formatted text alone. All text here
//! is synthetic.

use oxabl_formatter::format;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_style::StyleGuide;

fn run(src: &str) -> String {
    let tokens = tokenize(src);
    let program = Parser::new(&tokens, src).parse_program();
    assert!(program.is_ok(), "fixture must parse: {:?}", program.errors);
    format(src, &program, &StyleGuide::default_base())
        .unwrap_or_else(|e| panic!("unexpected bail: {e}\n{src}"))
}

/// `src` is already formatted: it comes back unchanged.
#[track_caller]
fn assert_stable(src: &str) {
    let out = run(src);
    assert_eq!(out, src);
    assert_eq!(run(&out), out, "not idempotent");
}

/// `input` formats to `expected`, and the result is a fixpoint.
#[track_caller]
fn assert_formats(input: &str, expected: &str) {
    let out = run(input);
    assert_eq!(out, expected);
    assert_eq!(run(&out), out, "not idempotent");
}

#[test]
fn a_block_the_end_of_the_text_closes_gets_its_body_indented() {
    assert_formats(
        "FOR EACH tt WHERE tt.k = 1:\nDISPLAY tt.k.\nUPDATE tt.k.\n",
        "FOR EACH tt WHERE tt.k = 1:\n    DISPLAY tt.k.\n    UPDATE tt.k.\n",
    );
    assert_formats(
        "PROCEDURE p:\nDO:\nx = 1.\nREPEAT:\nx = 2.\n",
        "PROCEDURE p:\n    DO:\n        x = 1.\n        REPEAT:\n            x = 2.\n",
    );
    assert_stable("REPEAT:\n    UPDATE x.\n    IF x = 1 THEN\n        UPDATE y.\n");
}

#[test]
fn preselect_with_a_while_phrase_is_stable() {
    assert_stable(
        "DO PRESELECT EACH tt WHERE tt.k = 1 EXCLUSIVE-LOCK WHILE TRUE:\n    FIND NEXT tt NO-ERROR.\nEND.\n",
    );
    assert_stable(
        "REPEAT PRESELECT EACH tt WHILE x = 1 BY tt.k DESCENDING TRANSACTION:\n    x = 2.\nEND.\n",
    );
    assert_stable("DO PRESELECT EACH tt WHILE x = 1 BY tt.k:\n    x = 2.\nEND.\n");
}

#[test]
fn names_with_an_ampersand_or_percent_are_stable() {
    assert_stable(
        "DEFINE TEMP-TABLE tt NO-UNDO\n    FIELD r&d AS DECIMAL\n    FIELD r%k AS INTEGER.\nDEFINE INPUT PARAMETER r&d AS DECIMAL NO-UNDO.\nx = tt.r&d + r&d + tt.r%k.\n",
    );
}

#[test]
fn can_find_of_a_database_qualified_keyword_table_is_stable() {
    assert_stable("IF CAN-FIND(sports.item WHERE sports.item.num EQ x) THEN\n    x = 2.\n");
}

#[test]
fn a_statement_keyword_as_a_variable_is_stable() {
    assert_stable(
        "empty = LOGICAL(GetValue(h, \"x\")).\nIF empty THEN\n    empty = FALSE.\nEMPTY TEMP-TABLE tt NO-ERROR.\n",
    );
}

#[test]
fn last_key_is_stable() {
    assert_stable("IF ((last-key EQ ASC(\"X\")) OR (last-key EQ ASC(\"x\"))) THEN\n    x = 1.\n");
}

#[test]
fn sql_delete_from_is_stable() {
    assert_stable(
        "DELETE FROM customer.\nDELETE FROM customer\n    WHERE num = 1 AND region = \"\".\n",
    );
}

/// A text that ends inside a block and holds an include or a reference may be
/// closed by it: the compiler sees the `END`. The formatter refuses it, whole
/// and by range, and gives no edit.
#[test]
fn a_text_that_ends_in_a_block_and_holds_an_include_or_a_reference_is_refused() {
    use oxabl_formatter::{FormatBail, RangeBail, format_ranges};

    let texts = [
        "DO:\n  x = 1.\n{end.i}\nx = 2.\nMESSAGE x.\n",
        "PROCEDURE p:\n  x = 1.\n{procend.i}\n\nPROCEDURE q:\n  x = 2.\n{procend.i}\n",
        "DO:\n  x = 1.\n{&close-it}\nx = 2.\n",
    ];
    for src in texts {
        let tokens = tokenize(src);
        let program = Parser::new(&tokens, src).parse_program();
        assert!(program.is_ok(), "fixture must parse: {:?}", program.errors);
        assert!(
            !program.unclosed_blocks.is_empty(),
            "fixture must end in a block"
        );
        let style = StyleGuide::default_base();
        assert_eq!(
            format(src, &program, &style),
            Err(FormatBail::ExpansionDependent),
            "{src}"
        );
        assert_eq!(
            format_ranges(src, &program, &style, std::slice::from_ref(&(0..src.len()))),
            Err(RangeBail::File(FormatBail::ExpansionDependent)),
            "{src}"
        );
    }
}

/// With no include or reference nothing can close the block, so the layout is
/// still applied.
#[test]
fn a_text_that_ends_in_a_block_with_no_reference_is_still_formatted() {
    assert_formats("DO:\nx = 1.\n", "DO:\n    x = 1.\n");
}

/// `&THEN` ends the last word of an `&IF` condition, so the file parses and is
/// not refused.
#[test]
fn a_then_directive_glued_to_a_condition_word_is_stable() {
    assert_formats(
        "&IF 1 = 1 AND TRUE&THEN\nx = 1.\n&ELSE\nx = 2.\n&ENDIF\nMESSAGE x.\n",
        "&IF 1 = 1 AND TRUE&THEN\n    x = 1.\n&ELSE\n    x = 2.\n&ENDIF\nMESSAGE x.\n",
    );
}
