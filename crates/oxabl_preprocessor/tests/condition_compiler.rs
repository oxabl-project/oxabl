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
