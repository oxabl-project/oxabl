//! `json-write-output` (PF002).
//!
//! OpenEdge 12.8.9 confirmed on a document of 100,904 characters: `Write(OUTPUT
//! lc)` and `Write(OUTPUT lc, TRUE)` of a `JsonObject`, a `JsonArray` and a
//! `JsonConstruct` fail with error 9324 and leave `lc` empty, while `Write(lc)`,
//! `Write(lc, TRUE)`, `Write(INPUT-OUTPUT lc)` and `WriteFile` write all of it.
//! With a `CHARACTER` the `OUTPUT` form works on a small document.

use oxabl_lint::json_write_output::run;

use super::check;

fn program(body: &str) -> String {
    format!(
        "USING Progress.Json.ObjectModel.*.\n\
         DEFINE VARIABLE o AS JsonObject NO-UNDO.\n\
         DEFINE VARIABLE a AS JsonArray NO-UNDO.\n\
         DEFINE VARIABLE c AS JsonConstruct NO-UNDO.\n\
         DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n\
         DEFINE VARIABLE ch AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
         DEFINE VARIABLE u AS Some.Unknown NO-UNDO.\n\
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
fn an_output_longchar_is_reported_on_the_argument() {
    let source = program("o:Write(OUTPUT lc).");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`Write(OUTPUT ...)` fails with error 9324 when the document is long"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "lc"
    );
}

#[test]
fn every_confirmed_receiver_and_form_is_reported() {
    for body in [
        "o:Write(OUTPUT lc).",
        "a:Write(OUTPUT lc).",
        "c:Write(OUTPUT lc).",
        "o:Write(OUTPUT lc, TRUE).",
        "o:write(output lc).",
        "o:Write(OUTPUT lc) NO-ERROR.",
        "IF TRUE THEN o:Write(OUTPUT lc).",
    ] {
        assert_eq!(found(body), ["lc"], "{body}");
    }
}

#[test]
fn the_forms_that_write_the_whole_document_are_silent() {
    assert_eq!(found("o:Write(OUTPUT lc).").len(), 1);
    for body in [
        "o:Write(lc).",
        "o:Write(lc, TRUE).",
        "o:Write(INPUT-OUTPUT lc).",
        "o:WriteFile(\"x.json\").",
        "o:WriteStream(h).",
        // Another method, with the same kind of argument.
        "o:Other(OUTPUT lc).",
        // A CHARACTER is not a LONGCHAR.
        "o:Write(OUTPUT ch).",
        // Receivers whose type is not one of the three.
        "h:Write(OUTPUT lc).",
        "u:Write(OUTPUT lc).",
    ] {
        assert_eq!(found(body), Vec::<String>::new(), "{body}");
    }
}
