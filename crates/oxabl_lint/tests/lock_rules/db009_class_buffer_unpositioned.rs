//! `class-buffer-unpositioned` (DB009).

use oxabl_lint::class_buffer_unpositioned::run;

use super::{ACCESS_SCHEMA, check_indexed, check_with, check_with_recovered, labels, lines};

/// A method that positions the class default buffer of `OrderLine`.
const LOAD: &str = "\
    METHOD PUBLIC VOID load():
        FIND FIRST OrderLine NO-LOCK NO-ERROR.
    END METHOD.
";
const HEAD: &str = "CLASS Shared:\n    DEFINE VARIABLE n AS INTEGER NO-UNDO.\n";

fn program(members: &str) -> String {
    format!("{HEAD}{LOAD}{members}\nEND CLASS.\n")
}

fn method(body: &str) -> String {
    format!("    METHOD PUBLIC VOID work():\n{body}\n    END METHOD.")
}

/// The lines of the findings, counted from the first member after [`LOAD`].
fn found(members: &str) -> Vec<usize> {
    let src = program(members);
    let offset = HEAD.lines().count() + LOAD.lines().count();
    lines(&src, &check_with(run, ACCESS_SCHEMA, &src))
        .into_iter()
        .map(|line| line - offset)
        .collect()
}

#[test]
fn a_test_of_available_is_reported() {
    let src = program(&method(
        "        IF AVAILABLE OrderLine THEN MESSAGE OrderLine.LineNum.",
    ));
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].message,
        "`OrderLine` is tested before this method positions it; its record comes from an \
         earlier call on this object"
    );
    assert_eq!(
        labels(&src, &diags[0]),
        [(
            4,
            "the class default buffer is also positioned here".to_string()
        )]
    );
}

#[test]
fn a_field_read_is_reported_once() {
    let members = method(
        "        MESSAGE OrderLine.LineNum.\n        MESSAGE OrderLine.OrderNum.\n        \
         FIND LAST OrderLine NO-LOCK.",
    );
    let src = program(&members);
    let diags = check_with(run, ACCESS_SCHEMA, &src);
    assert!(diags[0].message.contains("is read before"));
    assert_eq!(found(&members), [2]);
}

#[test]
fn a_method_that_positions_the_buffer_on_a_path_is_silent() {
    for body in [
        "FIND FIRST OrderLine NO-LOCK. MESSAGE OrderLine.LineNum.",
        "FOR EACH OrderLine NO-LOCK: MESSAGE OrderLine.LineNum. END.",
        "CREATE OrderLine. MESSAGE OrderLine.LineNum.",
        "IF n = 0 THEN FIND FIRST OrderLine NO-LOCK. MESSAGE OrderLine.LineNum.",
        "RELEASE OrderLine. MESSAGE AVAILABLE OrderLine.",
        "INSERT OrderLine. MESSAGE OrderLine.LineNum.",
        "load(). IF AVAILABLE OrderLine THEN MESSAGE OrderLine.LineNum.",
        "THIS-OBJECT:load(). MESSAGE OrderLine.LineNum.",
    ] {
        assert_eq!(found(&method(body)), [0usize; 0], "{body}");
    }
}

#[test]
fn a_delete_that_comes_first_reads_the_record_of_an_earlier_call() {
    let members = method("        DELETE OrderLine.\n        MESSAGE AVAILABLE OrderLine.");
    // The DELETE, after the header of the method.
    assert_eq!(found(&members), [2]);
}

#[test]
fn a_reuse_on_purpose_is_silent() {
    for body in [
        "IF NOT AVAILABLE OrderLine THEN FIND FIRST OrderLine NO-LOCK. \
         MESSAGE OrderLine.LineNum.",
        "IF NOT AVAILABLE OrderLine THEN DO: load(). END. MESSAGE OrderLine.LineNum.",
        "MESSAGE OrderLine.LineNum. FIND NEXT OrderLine NO-LOCK NO-ERROR.",
        "FIND CURRENT OrderLine EXCLUSIVE-LOCK. MESSAGE OrderLine.LineNum.",
        "MESSAGE OrderLine.LineNum. FIND PREV OrderLine NO-LOCK NO-ERROR.",
    ] {
        assert_eq!(found(&method(body)), [0usize; 0], "{body}");
    }
}

#[test]
fn a_helper_that_every_caller_supplies_is_silent() {
    let helper =
        "    METHOD PRIVATE VOID show():\n        MESSAGE OrderLine.LineNum.\n    END METHOD.\n";
    let caller = method("        FIND LAST OrderLine NO-LOCK.\n        show().");
    assert_eq!(found(&format!("{helper}{caller}")), [0usize; 0]);
    // One caller that has no record leaves the helper reading an older one.
    let other = "\n    METHOD PUBLIC VOID other():\n        show().\n    END METHOD.";
    assert_eq!(found(&format!("{helper}{caller}{other}")), [2]);
}

#[test]
fn a_call_that_may_run_unnamed_code_of_the_object_is_silent() {
    for call in [
        "DYNAMIC-INVOKE(THIS-OBJECT, \"load\").",
        "n = DYNAMIC-FUNCTION(\"load\").",
        "PUBLISH \"ready\".",
        "APPLY \"ready\" TO THIS-PROCEDURE.",
        "PROCESS EVENTS.",
        "WAIT-FOR CLOSE OF THIS-PROCEDURE.",
        "oOther:listen(THIS-OBJECT).",
    ] {
        let body = format!(
            "        DEFINE VARIABLE oOther AS Progress.Lang.Object NO-UNDO.\n        {call}\n        \
             MESSAGE OrderLine.LineNum."
        );
        assert_eq!(found(&method(&body)), [0usize; 0], "{call}");
    }
}

#[test]
fn constructors_destructors_and_accessors_are_silent() {
    for member in [
        "CONSTRUCTOR PUBLIC Shared(): MESSAGE OrderLine.LineNum. END CONSTRUCTOR.",
        "DESTRUCTOR PUBLIC Shared(): MESSAGE OrderLine.LineNum. END DESTRUCTOR.",
        "DEFINE PUBLIC PROPERTY num AS INTEGER NO-UNDO GET(): RETURN OrderLine.LineNum. END GET.",
    ] {
        assert_eq!(found(member), [0usize; 0], "{member}");
    }
}

#[test]
fn a_buffer_that_no_method_positions_is_silent() {
    for positioning in [
        "",
        "CONSTRUCTOR PUBLIC Shared(): FIND FIRST OrderLine NO-LOCK. END CONSTRUCTOR.",
    ] {
        let src = format!(
            "CLASS Shared:\n    {positioning}\n    METHOD PUBLIC VOID work():\n        \
             MESSAGE OrderLine.LineNum.\n    END METHOD.\nEND CLASS.\n"
        );
        assert_eq!(check_with(run, ACCESS_SCHEMA, &src), [], "{positioning}");
    }
}

#[test]
fn a_named_buffer_and_a_temp_table_are_silent() {
    let src = "\
CLASS Shared:
    DEFINE TEMP-TABLE ttRow NO-UNDO FIELD seq AS INTEGER.
    DEFINE BUFFER bLine FOR OrderLine.
    METHOD PUBLIC VOID load():
        FIND FIRST bLine NO-LOCK.
        FIND FIRST ttRow.
    END METHOD.
    METHOD PUBLIC VOID work(BUFFER pItem FOR Item):
        MESSAGE bLine.LineNum ttRow.seq pItem.ItemNum.
    END METHOD.
END CLASS.
";
    assert_eq!(check_with(run, ACCESS_SCHEMA, src), []);
}

#[test]
fn an_override_that_positions_is_silent_only_in_a_subclass() {
    let members = "\
    METHOD PROTECTED OVERRIDE VOID onLoad():
        FIND FIRST OrderLine NO-LOCK.
    END METHOD.
    METHOD PUBLIC VOID work():
        MESSAGE OrderLine.LineNum.
    END METHOD.
";
    let sub = format!("CLASS Shared INHERITS Base:\n{members}END CLASS.\n");
    assert_eq!(check_with(run, ACCESS_SCHEMA, &sub), []);
    // A subclass is judged for a buffer that no override positions.
    let plain = members.replace(" OVERRIDE", "");
    let sub = format!("CLASS Shared INHERITS Base:\n{plain}END CLASS.\n");
    assert_eq!(check_with(run, ACCESS_SCHEMA, &sub).len(), 1);
}

#[test]
fn a_buffer_that_other_code_can_move_is_silent() {
    for other in [
        "",
        "DEFINE QUERY q FOR OrderLine.",
        "DEFINE DATA-SOURCE src FOR OrderLine.",
        "METHOD PUBLIC HANDLE give(): RETURN BUFFER OrderLine:HANDLE. END METHOD.",
        "METHOD PUBLIC VOID wire(): ON \"ready\" ANYWHERE DO: FIND LAST OrderLine NO-LOCK. END. \
         END METHOD.",
    ] {
        let members = format!(
            "    {other}\n{}",
            method("        MESSAGE OrderLine.LineNum.")
        );
        let expected = usize::from(other.is_empty());
        assert_eq!(found(&members).len(), expected, "{other}");
    }
}

#[test]
fn an_unjudged_file_is_silent() {
    let body = program(&method("        MESSAGE OrderLine.LineNum."));
    assert_eq!(check_indexed(run, ACCESS_SCHEMA, &body).len(), 1);
    let unread = body.replace("CLASS Shared:", "CLASS Shared INHERITS Base:");
    assert_eq!(check_indexed(run, ACCESS_SCHEMA, &unread), []);
    let recovered = program(&method("        MESSAGE OrderLine.LineNum.\n        n = ."));
    assert_eq!(check_with_recovered(run, ACCESS_SCHEMA, &recovered), []);
}
