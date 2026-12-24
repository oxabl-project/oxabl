//! `app-error-without-number` (PF005).
//!
//! OpenEdge 12.8.9 confirmed: `NEW AppError("msg")` gives `NumMessages` 0, an
//! empty `GetMessage(1)` and `ReturnValue` `msg`; `NEW AppError("msg", 1)` and
//! `NEW AppError("a" + "b", 0)` give `NumMessages` 1, `GetMessage(1)` the text
//! and an empty `ReturnValue`. `RETURN ERROR NEW AppError("m")` and `UNDO,
//! THROW NEW AppError("m")` give `NumMessages` 0 and `ReturnValue` `m`. The
//! caller of a routine that ends with `RETURN ERROR NEW AppError("m1")` has
//! `ERROR-STATUS:ERROR` yes and `RETURN-VALUE` `m1`; with `UNDO, THROW NEW
//! AppError("m2")` it has `ERROR-STATUS:ERROR` no, and an error that nobody
//! catches ends the program with no text on the screen, while `AppError("with
//! number", 1)` prints its text. A
//! `LONGCHAR` argument does not compile. The rule leaves out the arguments whose
//! type the semantic model does not give, such as `STRING(5)`. A subclass whose
//! constructor calls `SUPER("msg")` also sets `ReturnValue` only, and the rule
//! leaves it out.

use oxabl_lint::app_error_without_number::run;

use super::check;

fn program(body: &str) -> String {
    format!(
        "USING Progress.Lang.*.\n\
         DEFINE VARIABLE e AS AppError NO-UNDO.\n\
         DEFINE VARIABLE s AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE x AS Some.Subclass NO-UNDO.\n\
         {body}\n"
    )
}

/// The text of each finding span, in order.
fn found(body: &str) -> Vec<String> {
    let source = program(body);
    check(run, &source)
        .iter()
        .map(|d| source[d.span.span.start as usize..d.span.span.end as usize].to_string())
        .collect()
}

#[test]
fn a_one_argument_constructor_is_reported_with_its_severity() {
    let source = program("e = NEW AppError(\"msg\").");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`NEW AppError` with one argument sets `ReturnValue` and no message"
    );
    assert_eq!(diags[0].severity, oxabl_common::Severity::Info);
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "NEW AppError(\"msg\")"
    );
}

#[test]
fn every_confirmed_form_is_reported() {
    for (body, text) in [
        ("e = NEW AppError(\"msg\").", "NEW AppError(\"msg\")"),
        (
            "e = NEW Progress.Lang.AppError(\"msg\").",
            "NEW Progress.Lang.AppError(\"msg\")",
        ),
        ("e = NEW AppError(s).", "NEW AppError(s)"),
        (
            "e = NEW AppError(\"a\" + \"b\").",
            "NEW AppError(\"a\" + \"b\")",
        ),
        (
            "UNDO, THROW NEW AppError(\"throw-one\").",
            "NEW AppError(\"throw-one\")",
        ),
    ] {
        assert_eq!(found(body), [text], "{body}");
    }
}

#[test]
fn what_sets_a_message_or_cannot_be_judged_is_silent() {
    assert_eq!(found("e = NEW AppError(\"msg\").").len(), 1);
    for body in [
        // Two arguments set a message.
        "e = NEW AppError(\"msg\", 1).",
        "e = NEW AppError(s, i).",
        // No argument, or an argument that is not a CHARACTER.
        "e = NEW AppError().",
        "e = NEW AppError(i).",
        // A class that is not the built-in one.
        "x = NEW Some.Subclass(\"msg\").",
        "e = NEW Other.AppError(\"msg\").",
        // The file reads the return value of an error: the author wants it.
        "e = NEW AppError(\"msg\"). MESSAGE e:ReturnValue.",
        "e = NEW AppError(\"msg\"). MESSAGE e:returnvalue.",
    ] {
        assert_eq!(found(body), Vec::<String>::new(), "{body}");
    }
    // A name that only starts with the word does not count as a read.
    assert_eq!(
        found("e = NEW AppError(\"msg\"). MESSAGE e:ReturnValues.").len(),
        1
    );
}

#[test]
fn return_error_and_a_read_of_return_value_are_the_caller_s_way_to_read_the_text() {
    // The control: the same constructor, thrown.
    assert_eq!(found("UNDO, THROW NEW AppError(\"m\").").len(), 1);
    for body in [
        "RETURN ERROR NEW AppError(\"m1\").",
        "RETURN ERROR NEW Progress.Lang.AppError(s).",
        "return  error  new AppError(\"m1\").",
        "RETURN\n  ERROR NEW AppError(\"m1\").",
        "UNDO, THROW NEW AppError(\"m2\"). IF ERROR-STATUS:ERROR THEN MESSAGE RETURN-VALUE.",
        "e = NEW AppError(\"m\"). MESSAGE return-value.",
    ] {
        assert_eq!(found(body), Vec::<String>::new(), "{body}");
    }
    // A longer word is no read.
    assert_eq!(
        found("e = NEW AppError(\"m\"). MESSAGE my-return-values.").len(),
        1
    );
    assert_eq!(
        found("RETURN (NEW AppError(\"m\")):ReturnMessage.").len(),
        1
    );
}
