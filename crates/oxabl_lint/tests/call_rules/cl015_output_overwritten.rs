//! `output-overwritten` (CL015).

use oxabl_lint::output_overwritten::run;

use super::{Setup, lines, run_with};

fn check(source: &str) -> Vec<oxabl_common::Diagnostic> {
    run_with(run, source, &Setup::default())
}

const HEAD: &str = "\
CLASS Flow:
    DEFINE VARIABLE member AS LOGICAL NO-UNDO.
    METHOD PUBLIC VOID work(INPUT n AS INTEGER, OUTPUT ok AS LOGICAL):
        DEFINE VARIABLE t AS LOGICAL NO-UNDO.
        DEFINE VARIABLE u AS CHARACTER NO-UNDO.
";

fn program(body: &str) -> String {
    format!("{HEAD}{body}\n    END METHOD.\nEND CLASS.\n")
}

/// The lines of the findings, counted from the first line of `body`.
fn found(body: &str) -> Vec<usize> {
    let src = program(body);
    lines(&src, &check(&src))
        .into_iter()
        .map(|line| line - HEAD.lines().count())
        .collect()
}

#[track_caller]
fn silent(body: &str) {
    assert_eq!(found(body), Vec::<usize>::new(), "{body}");
}

#[test]
fn only_a_token_of_a_variables_length_is_copied_to_be_compared() {
    let filler = "        DISPLAY n.\n".repeat(50);
    let src = program(&format!(
        "        DEFINE VARIABLE priceWasAccepted AS LOGICAL NO-UNDO.\n{filler}        RUN price.p (OUTPUT priceWasAccepted).\n        PriceWasAccepted = TRUE.\n        DISPLAY priceWasAccepted."
    ));
    let label = || "cl015 name copies".to_string();
    let diags = oxabl_common::test_tally::within(label, || check(&src));
    assert_eq!(diags.len(), 1, "{diags:?}");
    let counts = oxabl_common::test_tally::counts().expect("a test build");
    let copies: usize = counts
        .iter()
        .filter(|(l, event, _)| *l == label() && *event == "output_overwritten.name_copied")
        .map(|(_, _, n)| n)
        .sum();
    // The declaration, the argument, the assignment and the read.
    assert_eq!(copies, 4);
}

#[test]
fn an_output_parameter_that_is_set_again_is_reported() {
    let src = program("        RUN price.p (INPUT n, OUTPUT ok).\n        ok = TRUE.");
    let diags = check(&src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "the value `price.p` returns in `ok` is overwritten on every path before it is read"
    );
    let label = &diags[0].labels[0];
    assert_eq!(label.message, "overwritten here");
    assert_eq!(
        &src[label.span.span.start as usize..label.span.span.end as usize],
        "ok"
    );
    let help = diags[0].help.as_deref().unwrap();
    assert!(!help.to_lowercase().contains("remove the call"), "{help}");
}

#[test]
fn every_form_of_call_is_read() {
    for (call, name) in [
        ("RUN price.p (OUTPUT t).", "`price.p`"),
        ("RUN price.p (OUTPUT t) NO-ERROR.", "`price.p`"),
        ("RUN price IN h (OUTPUT t).", "`price`"),
        ("h:price(OUTPUT t).", "`price`"),
        ("price(n, OUTPUT t).", "`price`"),
        ("n = price(INPUT (n + 1), OUTPUT t).", "`price`"),
        ("IF price(OUTPUT t) THEN n = 1.", "`price`"),
        ("RUN VALUE(u) (OUTPUT t).", "the call"),
        ("DYNAMIC-FUNCTION(\"price\", OUTPUT t).", "the call"),
    ] {
        let src = program(&format!(
            "        {call}\n        t = TRUE.\n        ok = t."
        ));
        let diags = check(&src);
        assert_eq!(diags.len(), 1, "{call}: {diags:?}");
        assert!(
            diags[0]
                .message
                .starts_with(&format!("the value {name} returns in `t`")),
            "{call}: {}",
            diags[0].message
        );
    }
}

#[test]
fn two_variables_with_names_of_one_length_are_both_followed() {
    assert_eq!(
        found(
            "        DEFINE VARIABLE v AS LOGICAL NO-UNDO.\n        RUN a.p (OUTPUT t).\n        RUN b.p (OUTPUT v).\n        t = TRUE.\n        v = TRUE.\n        ok = t AND v."
        ),
        [2, 3]
    );
}

#[test]
fn a_second_output_argument_overwrites() {
    assert_eq!(
        found("        RUN a.p (OUTPUT t).\n        RUN b.p (OUTPUT t).\n        ok = t."),
        [1]
    );
    silent("        RUN a.p (OUTPUT t).\n        RUN b.p (OUTPUT t) NO-ERROR.\n        ok = t.");
}

#[test]
fn every_path_must_overwrite() {
    silent("        RUN a.p (OUTPUT ok).\n        IF n > 0 THEN ok = TRUE.");
    silent("        RUN a.p (OUTPUT ok).\n        IF n > 0 THEN RETURN.\n        ok = TRUE.");
    silent(
        "        RUN a.p (OUTPUT t).\n        IF n > 0 THEN RETURN.\n        t = TRUE.\n        ok = t.",
    );
    assert_eq!(
        found(
            "        RUN a.p (OUTPUT ok).\n        IF n > 0 THEN ok = TRUE.\n        ELSE ok = FALSE OR TRUE."
        ),
        [1]
    );
}

#[test]
fn a_read_on_some_path_is_silent() {
    for read in [
        "IF NOT t THEN RETURN.",
        "MESSAGE t.",
        "ok = NOT t.",
        "t = NOT t.",
        "RUN b.p (INPUT t).",
        "RUN b.p (t).",
        "RUN b.p (INPUT-OUTPUT t).",
        "PUT t.",
        "UPDATE t.",
    ] {
        silent(&format!(
            "        RUN a.p (OUTPUT t).\n        {read}\n        t = TRUE.\n        ok = t."
        ));
    }
    silent(
        "        DO n = 1 TO 3:\n            IF t THEN LEAVE.\n            RUN a.p (OUTPUT t).\n        \
         END.\n        t = TRUE.\n        ok = t.",
    );
    silent("        RUN a.p (OUTPUT t).\n        ASSIGN u = STRING(t) t = TRUE.\n        ok = t.");
}

#[test]
fn a_statement_between_does_not_hide_the_overwrite() {
    assert_eq!(
        found(
            "        RUN a.p (OUTPUT ok).\n        RUN b.p.\n        MESSAGE n.\n        ok = TRUE."
        ),
        [1]
    );
}

#[test]
fn an_error_path_counts_when_the_routine_reads_there() {
    silent(
        "        RUN a.p (OUTPUT t).\n        RUN b.p.\n        t = TRUE.\n        ok = t.\n        \
         CATCH e AS Progress.Lang.Error:\n            MESSAGE t.\n        END CATCH.",
    );
}

#[test]
fn an_explicit_throw_hands_the_output_to_the_caller() {
    silent(
        "        RUN a.p (OUTPUT ok).\n        IF n > 0 THEN\n            \
         UNDO, THROW NEW Progress.Lang.AppError(\"no\", 1).\n        ok = TRUE.",
    );
    // A local variable goes with the routine.
    assert_eq!(
        found(
            "        RUN a.p (OUTPUT t).\n        IF n > 0 THEN\n            \
             UNDO, THROW NEW Progress.Lang.AppError(\"no\", 1).\n        t = TRUE.\n        ok = t."
        ),
        [1]
    );
    // `RETURN ERROR` does not.
    assert_eq!(
        found(
            "        RUN a.p (OUTPUT ok).\n        IF n > 0 THEN RETURN ERROR.\n        ok = TRUE."
        ),
        [1]
    );
}

#[test]
fn a_blank_reset_right_after_is_a_deliberate_discard() {
    for blank in ["\"\"", "''", "\"\":U", "?", "0", "NO", "FALSE"] {
        silent(&format!(
            "        RUN a.p (OUTPUT u).\n        u = {blank}.\n        MESSAGE u."
        ));
        silent(&format!(
            "        RUN a.p (OUTPUT u).\n        ASSIGN u = {blank}.\n        MESSAGE u."
        ));
    }
    silent(
        "        DO:\n            RUN a.p (OUTPUT u).\n        END.\n        u = \"\".\n        MESSAGE u.",
    );
    assert_eq!(
        found("        RUN a.p (OUTPUT u).\n        u = \"x\".\n        MESSAGE u."),
        [1]
    );
    assert_eq!(
        found("        RUN a.p (OUTPUT u).\n        n = 1.\n        u = \"\".\n        MESSAGE u."),
        [1],
        "not right after"
    );
}

#[test]
fn a_local_variable_that_nothing_reads_takes_discarded_answers() {
    silent("        RUN a.p (OUTPUT t).\n        RUN b.p (OUTPUT t).\n        t = TRUE.");
}

#[test]
fn an_assignment_that_can_leave_the_value_is_silent() {
    for assignment in ["t = LOGICAL(u) NO-ERROR.", "ASSIGN t = TRUE WHEN n > 0."] {
        silent(&format!(
            "        RUN a.p (OUTPUT t).\n        {assignment}\n        ok = t."
        ));
    }
}

#[test]
fn a_call_that_answers_later_is_silent() {
    for call in [
        "PUBLISH \"price\" (OUTPUT t).",
        "RUN price.p ON SERVER h ASYNCHRONOUS (OUTPUT t).",
        "RUN price.p (INPUT-OUTPUT t).",
    ] {
        silent(&format!(
            "        {call}\n        t = TRUE.\n        ok = t."
        ));
    }
}

#[test]
fn a_member_of_the_class_is_silent() {
    silent("        RUN a.p (OUTPUT member).\n        member = TRUE.\n        ok = member.");
}

#[test]
fn a_field_and_a_property_are_silent() {
    for (member, target) in [
        ("DEFINE TEMP-TABLE tt NO-UNDO FIELD f AS LOGICAL.", "tt.f"),
        ("DEFINE PUBLIC PROPERTY p AS LOGICAL NO-UNDO GET. SET.", "p"),
    ] {
        let src = format!(
            "CLASS Flow:\n    {member}\n    METHOD PUBLIC VOID work(OUTPUT ok AS LOGICAL):\n        \
             RUN a.p (OUTPUT {target}).\n        {target} = TRUE.\n        ok = {target}.\n    \
             END METHOD.\nEND CLASS.\n"
        );
        assert_eq!(check(&src), [], "{target}");
    }
}

#[test]
fn a_callee_of_the_file_that_does_not_name_its_output_is_silent() {
    let class = |callee: &str, call: &str| {
        format!(
            "CLASS Flow:\n    METHOD PUBLIC VOID work(OUTPUT ok AS LOGICAL):\n        \
             {call}\n        ok = TRUE.\n    END METHOD.\n{callee}END CLASS.\n"
        )
    };
    let unset = "    METHOD PUBLIC VOID price(OUTPUT b AS LOGICAL):\n    END METHOD.\n";
    let set = "    METHOD PUBLIC VOID price(OUTPUT b AS LOGICAL):\n        b = TRUE.\n    \
               END METHOD.\n";
    for call in ["price(OUTPUT ok).", "THIS-OBJECT:price(OUTPUT ok)."] {
        assert_eq!(check(&class(unset, call)), [], "{call}");
        assert_eq!(check(&class(set, call)).len(), 1, "{call}");
    }
    assert_eq!(check(&class(unset, "other:price(OUTPUT ok).")).len(), 1);

    let program = |body: &str, call: &str| {
        format!(
            "DEFINE OUTPUT PARAMETER ok AS LOGICAL NO-UNDO.\n{call}\nok = TRUE.\n\
             PROCEDURE price:\n    DEFINE OUTPUT PARAMETER b AS LOGICAL NO-UNDO.\n{body}\
             END PROCEDURE.\n"
        )
    };
    for call in [
        "RUN price (OUTPUT ok).",
        "RUN price IN THIS-PROCEDURE (OUTPUT ok).",
    ] {
        assert_eq!(check(&program("", call)), [], "{call}");
        assert_eq!(check(&program("    b = TRUE.\n", call)).len(), 1, "{call}");
    }
    assert_eq!(check(&program("", "RUN price IN h (OUTPUT ok).")).len(), 1);
}

#[test]
fn a_variable_of_the_main_block_that_a_procedure_names_is_silent() {
    let program = |body: &str| {
        format!(
            "DEFINE VARIABLE t AS LOGICAL NO-UNDO.\nRUN a.p (OUTPUT t).\nt = TRUE.\n\
             MESSAGE t.\nPROCEDURE show:\n{body}END PROCEDURE.\n"
        )
    };
    assert_eq!(lines(&program(""), &check(&program(""))), [2]);
    assert_eq!(check(&program("    MESSAGE t.\n")), []);
}

#[test]
fn a_local_of_a_procedure_is_followed() {
    let src = "PROCEDURE work:\n    DEFINE VARIABLE t AS LOGICAL NO-UNDO.\n    \
               RUN a.p (OUTPUT t).\n    t = TRUE.\n    MESSAGE t.\nEND PROCEDURE.\n";
    assert_eq!(lines(src, &check(src)), [3]);
    let shared = src.replace("DEFINE VARIABLE", "DEFINE SHARED VARIABLE");
    assert_eq!(check(&shared), []);
}

#[test]
fn a_file_that_cannot_be_read_whole_is_silent() {
    let src = program("        RUN a.p (OUTPUT ok).\n        ok = TRUE.");
    assert_eq!(check(&src).len(), 1);
    let lost = Setup {
        elided_includes: &[1],
        ..Setup::default()
    };
    assert_eq!(run_with(run, &src, &lost), []);
}

#[test]
fn an_overwrite_that_fails_leaves_the_value_for_the_handler() {
    let body = |value: &str| {
        format!(
            "        RUN a.p (OUTPUT t).\n        t = {value}.\n        ok = t.\n        \
             CATCH e AS Progress.Lang.Error:\n            ok = t.\n        END CATCH."
        )
    };
    silent(&body("LOGICAL(u)"));
    assert_eq!(found(&body("TRUE")), [1], "a literal cannot fail");
}

#[test]
fn an_output_argument_that_may_not_run_does_not_overwrite() {
    for second in [
        "IF n > 0 AND price(OUTPUT t) THEN n = 1.",
        "IF n > 0 OR price(OUTPUT t) THEN n = 1.",
        "n = IF n > 0 THEN price(OUTPUT t) ELSE 0.",
    ] {
        silent(&format!(
            "        RUN a.p (OUTPUT t).\n        {second}\n        ok = t."
        ));
    }
}

#[test]
fn a_variable_that_an_undo_can_restore_is_silent() {
    let src = |no_undo: &str, undo: &str| {
        format!(
            "PROCEDURE work:\n    DEFINE VARIABLE t AS LOGICAL{no_undo}.\n    \
             RUN a.p (OUTPUT t).\n    DO TRANSACTION:\n        t = TRUE.\n        {undo}\n    \
             END.\n    MESSAGE t.\nEND PROCEDURE.\n"
        )
    };
    assert_eq!(check(&src("", "UNDO, LEAVE.")), []);
    assert_eq!(check(&src(" NO-UNDO", "UNDO, LEAVE.")).len(), 1);
    assert_eq!(check(&src("", "")).len(), 1, "nothing undoes");
}

#[test]
fn a_method_with_a_catch_is_judged_when_no_block_is_undone_on_its_own() {
    let body = |block: &str| {
        format!(
            "        RUN a.p (OUTPUT ok).\n        ok = TRUE.\n{block}        \
             CATCH e AS Progress.Lang.Error:\n            n = 1.\n        END CATCH."
        )
    };
    assert_eq!(found(&body("")), [1]);
    assert_eq!(
        found(&body("        DO:\n            n = 2.\n        END.\n")),
        [1]
    );
    for block in [
        "DO TRANSACTION:",
        "DO ON ERROR UNDO, LEAVE:",
        "REPEAT:",
        "FOR EACH customer:",
    ] {
        silent(&body(&format!(
            "        {block}\n            n = 2.\n        END.\n"
        )));
    }
}

#[test]
fn a_statement_that_names_the_variable_twice_is_silent() {
    for both in [
        "u = price(OUTPUT t) + STRING(t).",
        "IF price(OUTPUT t) = t THEN n = 1.",
    ] {
        silent(&format!(
            "        {both}\n        t = TRUE.\n        ok = t."
        ));
    }
}

#[test]
fn an_assign_that_can_fail_leaves_the_value_for_the_handler() {
    let body = |other: &str| {
        format!(
            "        RUN a.p (OUTPUT t).\n        ASSIGN t = TRUE n = {other}.\n        ok = t.\n        \
             CATCH e AS Progress.Lang.Error:\n            ok = t.\n        END CATCH."
        )
    };
    silent(&body("INTEGER(u)"));
    assert_eq!(found(&body("1")), [1]);
}

#[test]
fn a_value_that_a_case_branch_compares_with_is_read() {
    silent(
        "        RUN a.p (OUTPUT u).\n        CASE n:\n            WHEN 1 THEN n = 1.\n            \
         WHEN INTEGER(u) THEN n = 2.\n        END CASE.\n        u = \"x\".\n        MESSAGE u.",
    );
}
