//! `persistent-procedure-leak` (HD003).

use oxabl_lint::persistent_procedure_leak::run;

use super::{check, check_fragment, check_without_include, help, labels, lines};

#[test]
fn reports_a_persistent_procedure_that_is_never_deleted() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
DEFINE VARIABLE hTool AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
RUN tool.p PERSISTENT SET hTool.
DELETE PROCEDURE hTool.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [3]);
    assert!(diags[0].message.contains("RUN lib.p PERSISTENT SET hLib"));
    assert!(help(&diags[0]).contains("DELETE PROCEDURE hLib"));
}

#[test]
fn run_persistent_without_set_is_not_reported() {
    let src = "RUN singleton.p PERSISTENT.\n";
    assert!(check(run, src).is_empty());
}

#[test]
fn apply_close_deletes_the_procedure() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
APPLY \"CLOSE\" TO hLib.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_valid_handle_guard_is_a_delete() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
IF VALID-HANDLE(hLib) THEN DELETE PROCEDURE hLib.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_delete_in_finally_is_not_reported() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
DO ON ERROR UNDO, THROW:
    RUN lib.p PERSISTENT SET hLib.
    RUN work IN hLib.
    FINALLY:
        IF VALID-HANDLE(hLib) THEN DELETE PROCEDURE hLib.
    END FINALLY.
END.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_handle_passed_to_the_caller_is_not_reported() {
    let src = "\
DEFINE OUTPUT PARAMETER phLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET phLib.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_super_procedure_is_not_reported() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
THIS-PROCEDURE:ADD-SUPER-PROCEDURE(hLib).
";
    assert!(check(run, src).is_empty());
}

#[test]
fn other_dynamic_objects_are_not_reported() {
    let src = "\
DEFINE VARIABLE hQuery AS HANDLE NO-UNDO.
CREATE QUERY hQuery.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn a_destroy_call_leaves_the_state_unknown() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
RUN destroy IN hLib.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn an_include_names_its_includer() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
";
    let diags = check_fragment(run, src);
    assert_eq!(diags.len(), 1);
    assert!(help(&diags[0]).contains("This file is an include"));
}

#[test]
fn a_procedure_named_destroy_something_leaves_the_state_unknown() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
RUN DestroyThis IN hLib.
";
    assert!(check(run, src).is_empty());
}

#[test]
fn the_adm_dispatch_destroy_leaves_the_state_unknown() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
RUN dispatch IN hLib ('destroy').
";
    assert!(check(run, src).is_empty());
}

#[test]
fn another_dispatch_method_does_not_hide_the_leak() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
RUN dispatch IN hLib ('initialize').
";
    assert_eq!(check(run, src).len(), 1);
}

#[test]
fn a_finding_relates_the_statement_before_the_exit() {
    let src = "\
PROCEDURE p:
    DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
    RUN lib.p PERSISTENT SET hLib.
    MESSAGE \"started\".
END PROCEDURE.
";
    let diags = check(run, src);
    assert_eq!(lines(src, &diags), [3]);
    assert_eq!(
        labels(src, &diags[0]),
        [(4, "path ends after `MESSAGE \"started\"`".to_string())]
    );
}

/// A class with a private handle field, the given members and a destructor
/// that deletes the field.
fn class(members: &str) -> String {
    format!(
        "CLASS Handles:\n\
         DEFINE PRIVATE VARIABLE hHelper AS HANDLE NO-UNDO.\n\
         DEFINE PRIVATE VARIABLE lReady AS LOGICAL NO-UNDO.\n\
         {members}\n\
         DESTRUCTOR PUBLIC Handles():\n\
         DELETE OBJECT hHelper NO-ERROR.\n\
         END DESTRUCTOR.\n\
         END CLASS.\n"
    )
}

#[test]
fn a_method_that_runs_into_a_field_on_every_call_is_reported() {
    let src = class(
        "METHOD PUBLIC VOID price():\n\
         RUN helper.p PERSISTENT SET hHelper.\n\
         RUN doWork IN hHelper.\n\
         END METHOD.",
    );
    let diags = check(run, &src);
    assert_eq!(lines(&src, &diags), [5]);
    assert!(
        diags[0].message.contains("`hHelper` may still hold"),
        "{}",
        diags[0].message
    );
    assert!(help(&diags[0]).contains("IF NOT VALID-HANDLE(hHelper)"));
}

#[test]
fn a_run_into_a_field_in_a_loop_of_a_method_is_reported() {
    let src = class(
        "METHOD PUBLIC VOID price():\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         IF i < 0 THEN i = 0.\n\
         FOR EACH orderLine NO-LOCK:\n\
         RUN helper.p PERSISTENT SET hHelper.\n\
         RUN doWork IN hHelper.\n\
         END.\n\
         END METHOD.",
    );
    assert_eq!(lines(&src, &check(run, &src)), [8]);
}

#[test]
fn a_run_into_a_field_that_a_condition_decides_is_not_reported() {
    for body in [
        "IF NOT VALID-HANDLE(hHelper) THEN RUN helper.p PERSISTENT SET hHelper.",
        "IF hHelper = ? THEN DO:\nRUN helper.p PERSISTENT SET hHelper.\nEND.",
        "IF VALID-HANDLE(hHelper) THEN RETURN.\nRUN helper.p PERSISTENT SET hHelper.",
        "IF NOT lReady THEN RUN helper.p PERSISTENT SET hHelper.",
        "IF lReady THEN RETURN.\nRUN helper.p PERSISTENT SET hHelper.",
        "FOR FIRST setting NO-LOCK:\nRUN helper.p PERSISTENT SET hHelper.\nEND.",
        "DO WHILE NOT lReady:\nRUN helper.p PERSISTENT SET hHelper.\nlReady = TRUE.\nEND.",
    ] {
        let src = class(&format!("METHOD PUBLIC VOID price():\n{body}\nEND METHOD."));
        assert!(check(run, &src).is_empty(), "{body}");
    }
}

#[test]
fn a_field_that_the_method_clears_before_or_after_the_run_is_not_reported() {
    for body in [
        "DELETE PROCEDURE hHelper NO-ERROR.\nRUN helper.p PERSISTENT SET hHelper.",
        "{stop.i}\nRUN helper.p PERSISTENT SET hHelper.",
        "RUN stop IN hHelper NO-ERROR.\nRUN helper.p PERSISTENT SET hHelper.",
        "RUN helper.p PERSISTENT SET hHelper.\nDELETE PROCEDURE hHelper.",
        "RUN helper.p PERSISTENT SET hHelper.\nRUN destroyObject IN hHelper.",
        "RUN helper.p PERSISTENT SET hHelper.\nFINALLY:\n\
         IF VALID-HANDLE(hHelper) THEN DELETE PROCEDURE hHelper.\nEND FINALLY.",
    ] {
        let src = class(&format!("METHOD PUBLIC VOID price():\n{body}\nEND METHOD."));
        assert!(check(run, &src).is_empty(), "{body}");
    }
}

#[test]
fn a_field_that_another_member_manages_is_not_reported() {
    let price = "METHOD PUBLIC VOID price():\n\
                 RUN helper.p PERSISTENT SET hHelper.\n\
                 END METHOD.\n";
    for other in [
        "METHOD PUBLIC VOID done():\nDELETE PROCEDURE hHelper.\nEND METHOD.",
        "METHOD PUBLIC VOID done():\nhHelper = ?.\nEND METHOD.",
        "METHOD PUBLIC HANDLE detach():\nRETURN hHelper.\nEND METHOD.",
        "METHOD PUBLIC VOID done():\nRUN destroyObject IN hHelper.\nEND METHOD.",
    ] {
        let src = class(&format!("{price}{other}"));
        assert!(check(run, &src).is_empty(), "{other}");
    }
}

#[test]
fn a_class_with_an_include_that_did_not_arrive_is_not_reported() {
    let src = class(
        "METHOD PUBLIC VOID price():\n\
         RUN helper.p PERSISTENT SET hHelper.\n\
         END METHOD.",
    );
    // The include may hold the member that deletes the procedure.
    let at = src.find("DESTRUCTOR").unwrap() as u32;
    assert!(check_without_include(run, &src, at).is_empty());
}

#[test]
fn a_run_into_a_field_that_may_run_once_is_not_reported() {
    for member in [
        "CONSTRUCTOR PUBLIC Handles():\n\
         RUN helper.p PERSISTENT SET hHelper.\n\
         END CONSTRUCTOR.",
        "METHOD PRIVATE VOID load():\n\
         RUN helper.p PERSISTENT SET hHelper.\n\
         END METHOD.",
        // The method owns the handle it returns or hands on.
        "METHOD PUBLIC HANDLE make():\n\
         RUN helper.p PERSISTENT SET hHelper.\n\
         RETURN hHelper.\n\
         END METHOD.",
        "METHOD PUBLIC VOID price():\n\
         RUN helper.p PERSISTENT SET hHelper.\n\
         THIS-PROCEDURE:ADD-SUPER-PROCEDURE(hHelper).\n\
         END METHOD.",
        // Another owner can delete a field that is not private.
        "DEFINE PUBLIC VARIABLE hShown AS HANDLE NO-UNDO.\n\
         METHOD PUBLIC VOID price():\n\
         RUN helper.p PERSISTENT SET hShown.\n\
         END METHOD.",
    ] {
        let src = class(member);
        assert!(check(run, &src).is_empty(), "{member}");
    }
}

#[test]
fn a_run_into_a_variable_of_a_procedure_file_is_not_reported() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
PROCEDURE price:
    RUN lib.p PERSISTENT SET hLib.
END PROCEDURE.
";
    assert!(check(run, src).is_empty());
}
