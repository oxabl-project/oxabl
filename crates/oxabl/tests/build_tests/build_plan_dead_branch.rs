//! A missing include in a branch that oxabl decided is not taken gives no
//! reason for a missing key; one in a branch it guessed or took still does.
//! The tests drive `oxabl build --plan --probe` with the fake AVM. The forms are
//! the ones that `COMPILE ... PREPROCESS` reads in OpenEdge 12.8.9 (see
//! `crates/oxabl_preprocessor/tests`).

use crate::common::keyed::Keyed;

#[test]
fn a_missing_include_in_a_branch_that_is_decided_not_taken_gives_a_key() {
    let workspace = Keyed::simple();
    workspace.write("src/here.i", "MESSAGE \"here\".\n");
    workspace.write(
        "src/a.p",
        "&If \"{&OPSYS}\" eq \"UNIX\"\n&Then\n{here.i}\n&Else\n{gone.i}\n&EndIf\n",
    );
    workspace.write(
        "src/b.p",
        "&SCOP DEBUG FALSE\n&IF opsys = 'msdos' &THEN\n   &IF {&DEBUG} &THEN\n      {gone.i NEW}\n   &ELSE\n      {gone.i}\n   &ENDIF\n&ELSE\n   {here.i}\n&ENDIF\n",
    );

    let plan = workspace.plan();

    assert!(plan.key("src/a.p").is_some(), "{}", plan.unit("src/a.p"));
    assert!(plan.key("src/b.p").is_some(), "{}", plan.unit("src/b.p"));
}

#[test]
fn a_computed_include_in_a_branch_that_is_decided_not_taken_gives_a_key() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "&IF DEFINED(neverdefined) &THEN\n{{&prefix}.i}\n&ENDIF\nMESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert!(plan.key("src/a.p").is_some(), "{}", plan.unit("src/a.p"));
}

#[test]
fn a_missing_include_in_a_branch_that_is_a_guess_keeps_no_key() {
    let workspace = Keyed::simple();
    // `SEARCH` asks whether a file exists, which the evaluator cannot know.
    workspace.write(
        "src/a.p",
        "&IF SEARCH(\"flag.txt\") = ? &THEN\n{gone.i}\n&ENDIF\nMESSAGE \"a\".\n",
    );
    // The name `later` is defined in a branch that is a guess.
    workspace.write(
        "src/b.p",
        "&IF SEARCH(\"flag.txt\") = ? &THEN\n&SCOP later yes\n&ENDIF\n&IF DEFINED(later) = 0 &THEN\n{gone.i}\n&ENDIF\nMESSAGE \"b\".\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
    assert_eq!(plan.key("src/b.p"), None, "{}", plan.unit("src/b.p"));
}

#[test]
fn a_missing_include_in_a_branch_that_is_taken_keeps_no_key() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "&IF opsys = 'UNIX' &THEN\n{gone.i}\n&ENDIF\nMESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
}
