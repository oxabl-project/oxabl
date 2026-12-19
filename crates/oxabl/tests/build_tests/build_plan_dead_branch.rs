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
fn a_computed_include_in_a_branch_that_is_decided_not_taken_keeps_no_key() {
    // The file that the compiler reads is never in the closure, whatever the
    // decision, so a change of it would leave the key where it was.
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "&IF DEFINED(neverdefined) &THEN\n{{&prefix}.i}\n&ENDIF\nMESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
}

/// Plan a unit that holds `condition` with an include where `{}` stands, once
/// with a name that no file has and once with a name that the analysis cannot
/// read, and assert that neither gets a key. OpenEdge 12.8.9 takes the branch
/// with the include in every form that calls this.
fn assert_no_key(condition: &str) {
    let workspace = Keyed::simple();
    workspace.write("src/x.i", "MESSAGE \"x\".\n");
    // The compile fails, or finds the name elsewhere.
    workspace.write("src/missing.p", &condition.replace("{}", "{gone.i}"));
    // `x.i` is never in the closure, so no change of it would reach the key.
    workspace.write("src/computed.p", &condition.replace("{}", "{{&p}x.i}"));

    let plan = workspace.plan();

    for unit in ["src/missing.p", "src/computed.p"] {
        assert_eq!(plan.key(unit), None, "{}", plan.unit(unit));
    }
}

#[test]
fn a_branch_decided_on_the_host_path_of_the_file_keeps_no_key() {
    // The build analyses the host path; the compiler reads the compile name.
    // A path is never empty, so the evaluator takes the first branch on every
    // system and the include is in the branch it decides is dead.
    assert_no_key("&IF \"{&FILE-NAME}\" <> \"\" &THEN\nMESSAGE \"named\".\n&ELSE\n{}\n&ENDIF\n");
    assert_no_key(
        "&SCOP WHERE {&FILE-NAME}\n&IF \"{&WHERE}\" <> \"\" &THEN\nMESSAGE \"named\".\n&ELSE\n{}\n&ENDIF\n",
    );
}

#[test]
fn a_branch_decided_on_the_line_number_keeps_no_key() {
    assert_no_key("&IF {&LINE-NUMBER} = 1 &THEN\nMESSAGE \"first\".\n&ELSE\n{}\n&ENDIF\n");
}

#[test]
fn a_branch_decided_on_text_that_is_not_ascii_keeps_no_key() {
    // The compiler takes the branch: `"\u{c9}" = "\u{e9}"` is true there.
    assert_no_key("&IF \"\u{c9}\" = \"\u{e9}\" &THEN\n{}\n&ENDIF\n");
}

#[test]
fn a_branch_decided_on_the_order_of_two_strings_keeps_no_key() {
    // The AVM orders text by the collation of the session, which the evaluator
    // does not read.
    for condition in [
        "\"a-b\" < \"a_b\"",
        "\"a\" LT \"b\"",
        "\"b\" > \"a\"",
        "\"b\" GT \"a\"",
        "\"a\" <= \"b\"",
        "\"a\" LE \"b\"",
        "\"b\" >= \"a\"",
        "\"b\" GE \"a\"",
    ] {
        // Each condition is true for the evaluator, so the include is in the
        // branch it does not take.
        assert_no_key(&format!(
            "&IF {condition} &THEN\nMESSAGE \"x\".\n&ELSE\n{{}}\n&ENDIF\n"
        ));
        assert_no_key(&format!("&IF NOT ({condition}) &THEN\n{{}}\n&ENDIF\n"));
    }
}

#[test]
fn a_branch_decided_on_a_count_of_sequence_keeps_no_key() {
    // The compiler counts a `{&SEQUENCE}` in the `&ELSEIF` that it does not
    // evaluate, so the second `&IF` reads 1 there.
    assert_no_key(
        "&IF TRUE &THEN\nMESSAGE \"t\".\n&ELSEIF {&SEQUENCE} = 5 &THEN\nMESSAGE \"u\".\n&ENDIF\n&IF {&SEQUENCE} = 1 &THEN\n{}\n&ENDIF\n",
    );
}

#[test]
fn a_trailing_blank_in_an_equality_is_ignored_as_the_compiler_does() {
    // OpenEdge 12.8.9 takes the branch of `"a " = "a"`, so the include is read.
    let workspace = Keyed::simple();
    workspace.write("src/x.i", "MESSAGE \"x\".\n");
    let condition = "&IF \"a \" = \"a\" &THEN\n{}\n&ENDIF\n";
    workspace.write("src/missing.p", &condition.replace("{}", "{gone.i}"));
    workspace.write("src/computed.p", &condition.replace("{}", "{{&p}x.i}"));

    let plan = workspace.plan();
    let first = plan.key_of("src/computed.p");
    workspace.write("src/x.i", "MESSAGE \"changed\".\n");

    assert_eq!(
        plan.key("src/missing.p"),
        None,
        "{}",
        plan.unit("src/missing.p")
    );
    assert_ne!(workspace.plan().key_of("src/computed.p"), first);
}

#[test]
fn a_computed_name_that_only_the_text_reads_keeps_a_dead_branch_decided() {
    let workspace = Keyed::simple();
    workspace.write("src/here.i", "MESSAGE \"here\".\n");
    workspace.write(
        "src/a.p",
        "MESSAGE \"{&FILE-NAME} {&LINE-NUMBER} {&SEQUENCE}\".\n&SCOP DEBUG FALSE\n&IF {&DEBUG} &THEN\n{gone.i}\n&ELSE\n{here.i}\n&ENDIF\n",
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
