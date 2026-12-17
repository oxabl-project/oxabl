//! `&IF` conditions as `COMPILE ... PREPROCESS` reads them (OpenEdge 12.8.9).
//! Each expected branch is the compiler's choice for the text.

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

fn preprocess(source: &str) -> PreprocessedFile {
    let fs = InMemoryFileSystem::new();
    Preprocessor::new(&fs, &[])
        .with_branch_tracking(true)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

/// The text of `source` with its lines trimmed and its blank lines removed, and no loss reported.
fn decided(source: &str) -> String {
    let result = preprocess(source);
    assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    assert!(result.text_losses.is_empty(), "{:?}", result.text_losses);
    result
        .to_text()
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .collect::<Vec<_>>()
        .join("\n")
}

fn guessed(source: &str) {
    let result = preprocess(source);
    assert!(
        result.diagnostics.iter().any(|d| d.code.0 == "PREPROC010"),
        "{source:?}"
    );
    assert!(!result.text_losses.is_empty(), "{source:?}");
}

#[test]
fn a_period_in_a_value_ends_the_condition() {
    // The value is `FALSE .` and the condition reads `NOT FALSE`.
    assert_eq!(
        decided("&SCOP DEBUG FALSE .\n&IF NOT {&DEBUG} &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "A"
    );
    assert_eq!(
        decided("&SCOP DEBUG TRUE .\n&IF NOT {&DEBUG} &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "B"
    );
    assert_eq!(
        decided("&SCOP DEBUG TRUE .\n&IF {&DEBUG} &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "A"
    );
}

#[test]
fn the_text_after_a_period_is_not_read() {
    // `TRUE . AND FALSE` is `TRUE`, and `FALSE. OR TRUE` is `FALSE`.
    assert_eq!(
        decided("&IF TRUE . AND FALSE &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "A"
    );
    assert_eq!(
        decided("&IF FALSE. OR TRUE &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "B"
    );
}

#[test]
fn a_period_inside_a_word_or_a_number_is_not_the_end() {
    assert_eq!(decided("&IF 1.5 > 1 &THEN\nA\n&ELSE\nB\n&ENDIF"), "A");
    guessed("&IF a.b = 1 &THEN\nA\n&ELSE\nB\n&ENDIF");
}

#[test]
fn an_else_before_then_is_no_text() {
    let chain = "&Scoped-define SCR \"LXE\"\n&If {&SCR} eq \"LXE\"\n&Else\n&Then\nA\n&EndIf";
    assert_eq!(decided(chain), "A");
    let other = chain.replace("\"LXE\"\n&If", "\"OTHER\"\n&If");
    assert_eq!(decided(&other), "");
    assert_eq!(
        decided("&Scoped-define SCR \"LXE\"\n&If {&SCR} eq \"LXE\" &Else &Then A &EndIf"),
        "A"
    );
}

#[test]
fn an_else_elsewhere_in_a_condition_is_a_guess() {
    guessed("&Scoped-define SCR \"LXE\"\n&If {&SCR} &Else eq \"LXE\"\n&Then\nA\n&EndIf");
    guessed("&Scoped-define SCR \"LXE\"\n&If &Else {&SCR} eq \"LXE\"\n&Then\nA\n&EndIf");
}

#[test]
fn the_opsys_forms_of_a_workspace_decide_their_branch() {
    assert_eq!(
        decided("&If \"{&OPSYS}\" eq \"UNIX\"\n&Then\nA\n&Else\nB\n&EndIf"),
        "A"
    );
    assert_eq!(
        decided("&IF opsys = 'msdos' &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "B"
    );
}

#[test]
fn an_else_before_then_is_a_guess_when_the_chain_goes_on() {
    // OpenEdge 12.8.9 stops with errors 2950, 2947, 2964 and 2951 on each.
    guessed("&If TRUE\n&Else\n&Then\nA\n&Else\nB\n&EndIf");
    guessed("&If TRUE\n&Else\n&Then\nA\n&ElseIf FALSE &Then\nB\n&EndIf");
    guessed("&If TRUE &Then\nA\n&ElseIf FALSE\n&Else\n&Then\nB\n&Else\nC\n&EndIf");
    guessed("&If TRUE &Else &Then A &Else B &EndIf");
}

#[test]
fn an_else_before_then_in_the_last_branch_of_a_chain_is_no_text() {
    assert_eq!(
        decided("&If FALSE &Then\nA\n&ElseIf TRUE\n&Else\n&Then\nB\n&EndIf"),
        "B"
    );
}

#[test]
fn a_trailing_blank_does_not_change_an_equality() {
    // OpenEdge 12.8.9: `=` and `<>` ignore it.
    assert_eq!(
        decided("&IF \"a \" = \"a\" &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "A"
    );
    assert_eq!(
        decided("&IF \"a\" = \"a  \" &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "A"
    );
    assert_eq!(decided("&IF \"\" = \" \" &THEN\nA\n&ELSE\nB\n&ENDIF"), "A");
    assert_eq!(
        decided("&IF \"a \" <> \"a\" &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "B"
    );
    // `BEGINS` and `MATCHES` do not ignore it, and a leading blank counts.
    assert_eq!(
        decided("&IF \"a\" BEGINS \"a \" &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "B"
    );
    assert_eq!(
        decided("&IF \"a \" MATCHES \"a\" &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "B"
    );
    assert_eq!(
        decided("&IF \" a\" = \"a\" &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "B"
    );
}

#[test]
fn an_ordering_with_a_trailing_blank_is_a_guess() {
    // The compiler gives `FALSE` for `"a " < "a~001"`, which no trimming reads.
    guessed("&IF \"a \" < \"b\" &THEN\nA\n&ENDIF");
    guessed("&IF \"b\" >= \"a  \" &THEN\nA\n&ENDIF");
}

#[test]
fn a_comparison_of_text_that_is_not_ascii_is_a_guess() {
    // The compiler folds the case of `É` and `é` by its collation.
    guessed("&IF \"\u{c9}\" = \"\u{e9}\" &THEN\nA\n&ENDIF");
    guessed("&IF \"caf\u{e9}\" < \"cafe\" &THEN\nA\n&ENDIF");
    guessed("&IF MAXIMUM(\"\u{e9}\", \"a\") = \"a\" &THEN\nA\n&ENDIF");
    // The same bytes are equal under every collation.
    assert_eq!(
        decided("&IF \"caf\u{e9}\" = \"caf\u{e9}\" &THEN\nA\n&ELSE\nB\n&ENDIF"),
        "A"
    );
}
