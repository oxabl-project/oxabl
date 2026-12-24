//! `memptr-not-resized` (HD006).
//!
//! OpenEdge 12.8.9 confirmed with `GET-SIZE`: `SET-SIZE(m) = 10. SET-SIZE(m) =
//! 20.` leaves 10, also with the second size in a variable (`n` = 20) and in a
//! counted loop after a size of 10; with `SET-SIZE(m) = 0` between them it is 20;
//! the same constant twice leaves 10, and a loop of `SET-SIZE(m) = 5` leaves 5;
//! when only one path sized the variable first (`IF n = 0 THEN SET-SIZE(m) =
//! 10.` with `n` not 0) the second size is 20. `COPY-LOB FROM c TO m` of 40
//! characters makes the size 40, an `OUTPUT` argument that the callee resizes
//! gives 64 (and a later `SET-SIZE(m) = 128` leaves 64), and after `m = m2` of a
//! MEMPTR of size 30 both are 30 and `SET-SIZE(m) = 40` leaves 30.

use oxabl_lint::memptr_not_resized::run;

use super::{ACCESS_SCHEMA, check, check_lost_include, labels, lines};

fn program(body: &str) -> String {
    format!(
        "DEFINE VARIABLE m AS MEMPTR NO-UNDO.\n\
         DEFINE VARIABLE m2 AS MEMPTR NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n\
         {body}\n"
    )
}

/// The 1-based lines of the findings, counted from the first line of `body`.
fn found(body: &str) -> Vec<usize> {
    let source = program(body);
    lines(&source, &check(run, &source))
        .into_iter()
        .map(|line| line - 5)
        .collect()
}

#[test]
fn a_second_size_is_reported_with_the_first() {
    let source = program("SET-SIZE(m) = 10.\nSET-SIZE(m) = 20.");
    let diags = check(run, &source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`m` already has a size, so this SET-SIZE does nothing"
    );
    assert_eq!(
        &source[diags[0].span.span.start as usize..diags[0].span.span.end as usize],
        "SET-SIZE(m) = 20"
    );
    assert_eq!(labels(&source, &diags[0]), [(6, "sized here".to_string())]);
}

#[test]
fn every_confirmed_form_is_reported() {
    for (body, line) in [
        ("SET-SIZE(m) = 10.\nSET-SIZE(m) = 20.", 2),
        ("SET-SIZE(m) = 10.\nSET-SIZE(m) = n.", 2),
        (
            "SET-SIZE(m) = 10.\nDO i = 1 TO 3:\n  SET-SIZE(m) = 20.\nEND.",
            3,
        ),
        (
            "IF n = 0 THEN SET-SIZE(m) = 10. ELSE SET-SIZE(m) = 30.\nSET-SIZE(m) = 20.",
            2,
        ),
        (
            "SET-SIZE(m) = 10.\nMESSAGE GET-SIZE(m).\nSET-SIZE(m) = 20.",
            3,
        ),
        (
            "SET-SIZE(m) = 10.\nPUT-BYTE(m, 1) = 1.\nSET-SIZE(m) = 20.",
            3,
        ),
        ("SET-SIZE(m) = 10.\nSET-SIZE(m) = GET-SIZE(m) * 2.", 2),
    ] {
        assert_eq!(found(body), [line], "{body}");
    }
}

#[test]
fn a_routine_with_its_own_memptr_is_judged() {
    let source = "PROCEDURE p:\n  DEFINE VARIABLE b AS MEMPTR NO-UNDO.\n  SET-SIZE(b) = 10.\n  SET-SIZE(b) = 20.\n  SET-SIZE(b) = 0.\nEND PROCEDURE.\n";
    assert_eq!(lines(source, &check(run, source)), [4]);
}

#[test]
fn a_size_that_changes_something_is_silent() {
    assert_eq!(found("SET-SIZE(m) = 10.\nSET-SIZE(m) = 20.").len(), 1);
    for body in [
        // Freed between.
        "SET-SIZE(m) = 10.\nSET-SIZE(m) = 0.\nSET-SIZE(m) = 20.",
        // The same constant: it does what the author expects.
        "SET-SIZE(m) = 10.\nSET-SIZE(m) = 10.",
        "DO i = 1 TO 3:\n  SET-SIZE(m) = 5.\nEND.",
        // One path leaves it unsized.
        "IF n = 0 THEN SET-SIZE(m) = 10.\nSET-SIZE(m) = 20.",
        "IF n = 0 THEN SET-SIZE(m) = 10. ELSE SET-SIZE(m) = 0.\nSET-SIZE(m) = 20.",
        // The first size and nothing else.
        "SET-SIZE(m) = 10.",
        "SET-SIZE(m) = n.\nSET-SIZE(m) = 0.",
        // Touched between: a copy fills it, a call may resize it, an assignment
        // moves the pointer.
        "SET-SIZE(m) = 10.\nCOPY-LOB FROM lc TO m.\nSET-SIZE(m) = 20.",
        "SET-SIZE(m) = 10.\nRUN grow(OUTPUT m).\nSET-SIZE(m) = 20.",
        "SET-SIZE(m) = 10.\nRUN grow(INPUT m).\nSET-SIZE(m) = 20.",
        "SET-SIZE(m) = 10.\nSET-SIZE(m2) = 30.\nm = m2.\nSET-SIZE(m) = 40.",
        "SET-SIZE(m) = 10.\nn = shrink(m).\nSET-SIZE(m) = 20.",
        // A statement that the parser keeps in no node and that names it.
        "SET-SIZE(m) = 10.\nRAW-TRANSFER m TO lc.\nSET-SIZE(m) = 20.",
        // Another variable.
        "SET-SIZE(m) = 10.\nSET-SIZE(m2) = 20.",
    ] {
        assert_eq!(found(body), Vec::<usize>::new(), "{body}");
    }
}

#[test]
fn a_variable_that_leaves_the_routine_is_silent() {
    for source in [
        // A parameter.
        "PROCEDURE p:\n  DEFINE INPUT-OUTPUT PARAMETER b AS MEMPTR NO-UNDO.\n  SET-SIZE(b) = 10.\n  SET-SIZE(b) = 20.\nEND PROCEDURE.\n",
        // A variable of the main block that a procedure also names.
        "DEFINE VARIABLE b AS MEMPTR NO-UNDO.\nPROCEDURE p:\n  SET-SIZE(b) = 0.\nEND PROCEDURE.\nSET-SIZE(b) = 10.\nSET-SIZE(b) = 20.\n",
        "DEFINE VARIABLE b AS MEMPTR NO-UNDO.\nPROCEDURE p:\n  RUN grow(OUTPUT b).\nEND PROCEDURE.\nSET-SIZE(b) = 10.\nSET-SIZE(b) = 20.\n",
        // A shared variable.
        "DEFINE SHARED VARIABLE b AS MEMPTR NO-UNDO.\nSET-SIZE(b) = 10.\nSET-SIZE(b) = 20.\n",
        // A class member.
        "CLASS C:\n  DEFINE PRIVATE VARIABLE b AS MEMPTR NO-UNDO.\n  METHOD PUBLIC VOID m():\n    SET-SIZE(b) = 10.\n    SET-SIZE(b) = 20.\n  END METHOD.\nEND CLASS.\n",
    ] {
        assert_eq!(
            lines(source, &check(run, source)),
            Vec::<usize>::new(),
            "{source}"
        );
    }
    // The first of these is the control: a name that no other routine uses.
    let control = "DEFINE VARIABLE b AS MEMPTR NO-UNDO.\nPROCEDURE p:\n  MESSAGE 1.\nEND PROCEDURE.\nSET-SIZE(b) = 10.\nSET-SIZE(b) = 20.\n";
    assert_eq!(lines(control, &check(run, control)), [6]);
}

/// The message names the argument, not the same letters in `SET-SIZE`.
#[test]
fn a_name_that_is_part_of_set_size_is_shown_as_written() {
    let source =
        "DEFINE VARIABLE Ize AS MEMPTR NO-UNDO.\nSET-SIZE(Ize) = 10.\nset-size(Ize) = 20.\n";
    let diags = check(run, source);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`Ize` already has a size, so this SET-SIZE does nothing"
    );
}

#[test]
fn text_that_did_not_arrive_is_silent() {
    let source = program("SET-SIZE(m) = 10.\n@SET-SIZE(m) = 20.");
    assert_eq!(check_lost_include(run, ACCESS_SCHEMA, &source).len(), 0);
    assert_eq!(found("SET-SIZE(m) = 10.\nSET-SIZE(m) = 20.").len(), 1);
}

#[test]
fn the_same_identifier_twice_is_silent_like_the_same_constant() {
    // The controls: another identifier, and a constant next to an identifier.
    for body in [
        "SET-SIZE(m) = n.\nSET-SIZE(m) = i.",
        "SET-SIZE(m) = 10.\nSET-SIZE(m) = n.",
        "SET-SIZE(m) = n.\nSET-SIZE(m) = 10.",
    ] {
        assert_eq!(found(body), [2], "{body}");
    }
    for body in [
        "SET-SIZE(m) = n.\nSET-SIZE(m) = n.",
        "SET-SIZE(m) = n.\nSET-SIZE(m) = N.",
        "DO i = 1 TO 3:\n  SET-SIZE(m) = n.\nEND.",
    ] {
        assert_eq!(found(body), Vec::<usize>::new(), "{body}");
    }
}

#[test]
fn a_routine_with_more_variables_than_one_dataflow_run_follows_is_judged() {
    // 600 variables: the dataflow follows them in runs of fewer. Each is sized
    // twice, and every second one is freed in between.
    let count = 600;
    let mut source = String::new();
    for i in 0..count {
        source.push_str(&format!("DEFINE VARIABLE v{i} AS MEMPTR NO-UNDO.\n"));
    }
    for i in 0..count {
        source.push_str(&format!("SET-SIZE(v{i}) = 10.\n"));
        if i % 2 == 0 {
            source.push_str(&format!("SET-SIZE(v{i}) = 0.\n"));
        }
        source.push_str(&format!("SET-SIZE(v{i}) = 20.\n"));
    }
    let diags = check(run, &source);
    let named: Vec<usize> = diags
        .iter()
        .map(|d| {
            let text = &source[d.span.span.start as usize..d.span.span.end as usize];
            text.trim_start_matches("SET-SIZE(v")
                .split(')')
                .next()
                .and_then(|n| n.parse().ok())
                .expect("a variable number")
        })
        .collect();
    let odd: Vec<usize> = (0..count).filter(|i| i % 2 == 1).collect();
    assert_eq!(named, odd);
}
