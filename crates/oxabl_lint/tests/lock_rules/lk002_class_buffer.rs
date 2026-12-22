//! `lock-outlives-transaction` (LK002) on a class default buffer, which is
//! scoped to the class block, so its record outlives the method (rule B3).

use oxabl_lint::lock_outlives_transaction::run;

use super::{ACCESS_SCHEMA, check, check_indexed, help, lines};

const LOCK: &str = "\
    DO TRANSACTION:
      FIND FIRST Customer EXCLUSIVE-LOCK NO-ERROR.
      IF AVAILABLE Customer THEN Customer.Balance = 0.
    END.
";

/// A class with one method whose body is `LOCK` and then `after`.
fn method(after: &str) -> String {
    class(&format!(
        "  METHOD PUBLIC VOID setTotal():\n{LOCK}{after}  END METHOD.\n"
    ))
}

fn class(members: &str) -> String {
    format!("CLASS Locks:\n{members}END CLASS.\n")
}

fn silent(src: &str) {
    let diags = check(run, src);
    assert!(diags.is_empty(), "{src}\n{diags:?}");
}

fn fires(src: &str) {
    assert_eq!(check(run, src).len(), 1, "{src}");
}

#[test]
fn a_method_that_locks_the_class_buffer_is_reported() {
    let src = method("");
    let diags = check(run, &src);
    assert_eq!(lines(&src, &diags), [4]);
    assert_eq!(
        diags[0].message,
        "`Customer` is the class default buffer: its record stays SHARE-LOCKed after the \
         transaction of `DO TRANSACTION` ends, until the object is deleted or the buffer moves"
    );
    assert!(help(&diags[0]).contains("`DEFINE BUFFER Customer FOR Customer.`"));
    assert!(help(&diags[0]).contains("`RELEASE Customer` before the transaction ends"));
}

#[test]
fn a_share_lock_in_the_transaction_is_reported() {
    let src = class(
        "  METHOD PUBLIC VOID Load():\n    DO TRANSACTION:\n      FIND FIRST Customer.\n    \
         END.\n  END METHOD.\n",
    );
    fires(&src);
}

#[test]
fn a_constructor_is_reported() {
    fires(&class(&format!(
        "  CONSTRUCTOR PUBLIC Locks():\n{LOCK}  END CONSTRUCTOR.\n"
    )));
}

#[test]
fn a_static_method_is_reported_without_an_object() {
    let src = class(&format!(
        "  METHOD PUBLIC STATIC VOID setTotal():\n{LOCK}  END METHOD.\n"
    ));
    let diags = check(run, &src);
    assert_eq!(diags.len(), 1);
    assert!(diags[0].message.ends_with("ends, until the buffer moves"));
}

#[test]
fn a_release_or_a_no_lock_read_on_only_one_path_is_reported() {
    fires(&method("    IF 1 = 2 THEN RELEASE Customer.\n"));
    fires(&method("    IF 1 = 2 THEN FIND FIRST Customer NO-LOCK.\n"));
    fires(&method(
        "    IF 1 = 2 THEN RETURN.\n    RELEASE Customer.\n",
    ));
    fires(&method(
        "    IF 1 = 2 THEN RETURN ERROR \"no\".\n    RELEASE Customer.\n",
    ));
}

#[test]
fn a_read_with_a_lock_or_a_release_of_another_buffer_does_not_clear() {
    fires(&method("    MESSAGE Customer.Name.\n"));
    fires(&method("    RELEASE Order.\n"));
}

#[test]
fn a_release_on_every_path_is_silent() {
    silent(&method("    RELEASE Customer.\n"));
    silent(&method("    MESSAGE \"a\".\n    RELEASE Customer.\n"));
    silent(&method(
        "    IF 1 = 2 THEN RELEASE Customer.\n    ELSE RELEASE Customer.\n",
    ));
    silent(&method(
        "    FINALLY:\n      RELEASE Customer.\n    END FINALLY.\n",
    ));
}

#[test]
fn a_new_read_with_no_lock_on_every_path_is_silent() {
    silent(&method("    FIND FIRST Customer NO-LOCK NO-ERROR.\n"));
    silent(&method("    FIND CURRENT Customer NO-LOCK.\n"));
    silent(&method(
        "    FOR FIRST Customer NO-LOCK:\n      MESSAGE Customer.Name.\n    END.\n",
    ));
}

#[test]
fn a_delete_after_the_transaction_is_silent() {
    silent(&method("    DELETE Customer.\n"));
}

#[test]
fn a_call_of_a_method_that_clears_the_buffer_is_silent() {
    let release = "  METHOD PRIVATE VOID Done():\n    RELEASE Customer.\n  END METHOD.\n";
    let other = "  METHOD PRIVATE VOID Done():\n    MESSAGE \"a\".\n  END METHOD.\n";
    let call = |body: &str, done: &str| {
        class(&format!(
            "  METHOD PUBLIC VOID setTotal():\n{body}  END METHOD.\n{done}"
        ))
    };
    silent(&call(&format!("{LOCK}    Done().\n"), release));
    silent(&call(&format!("{LOCK}    THIS-OBJECT:Done().\n"), release));
    let inside = LOCK.replace("    END.\n", "      Done().\n    END.\n");
    silent(&call(&inside, release));
    fires(&call(&format!("{LOCK}    Done().\n"), other));
    // The method that clears is not called.
    fires(&call(LOCK, release));
}

#[test]
fn a_release_in_the_transaction_is_silent() {
    let body = LOCK.replace("    END.\n", "      RELEASE Customer.\n    END.\n");
    silent(&class(&format!(
        "  METHOD PUBLIC VOID setTotal():\n{body}  END METHOD.\n"
    )));
}

#[test]
fn a_buffer_defined_in_the_method_is_silent() {
    let src = class(&format!(
        "  METHOD PUBLIC VOID setTotal():\n    DEFINE BUFFER Customer FOR Customer.\n{LOCK}    \
         MESSAGE \"a\".\n  END METHOD.\n"
    ));
    silent(&src);
}

#[test]
fn a_buffer_the_class_body_defines_is_silent() {
    // Only the default buffer is confirmed by a compiler.
    let src = class(
        "  DEFINE PRIVATE BUFFER bCust FOR Customer.\n  METHOD PUBLIC VOID setTotal():\n    \
         DO TRANSACTION:\n      FIND FIRST bCust EXCLUSIVE-LOCK.\n    END.\n  END METHOD.\n",
    );
    silent(&src);
}

#[test]
fn a_buffer_parameter_is_silent() {
    let src = class(&format!(
        "  METHOD PUBLIC VOID setTotal(BUFFER Customer FOR Customer):\n{LOCK}  END METHOD.\n"
    ));
    silent(&src);
}

#[test]
fn a_lock_that_is_not_known_is_silent() {
    silent(&method("").replace("EXCLUSIVE-LOCK", "{&lock}"));
    // One read of the transaction is enough.
    silent(&method("").replace(
        "DO TRANSACTION:\n",
        "DO TRANSACTION:\n      FIND FIRST Customer {&lock}.\n",
    ));
}

#[test]
fn a_last_read_with_no_lock_in_the_transaction_is_silent() {
    silent(&method("").replace(
        "    END.\n",
        "      FIND FIRST Customer NO-LOCK.\n    END.\n",
    ));
}

#[test]
fn a_table_an_unread_base_class_may_shadow_is_silent() {
    let count = |src: &str| check_indexed(run, ACCESS_SCHEMA, src).len();
    assert_eq!(count(&method("")), 1);
    let inherits = method("").replace("CLASS Locks:", "CLASS Locks INHERITS Unread.Base:");
    assert_eq!(count(&inherits), 0);
}

#[test]
fn a_destructor_an_accessor_and_a_method_transaction_are_silent() {
    silent(&class(&format!(
        "  DESTRUCTOR PUBLIC Locks():\n{LOCK}  END DESTRUCTOR.\n"
    )));
    silent(&class(&format!(
        "  DEFINE PUBLIC PROPERTY Total AS DECIMAL NO-UNDO\n    GET():\n{LOCK}      RETURN 0.\n    \
         END GET.\n"
    )));
    silent(&class(
        "  METHOD PUBLIC VOID Load():\n    FIND FIRST Customer EXCLUSIVE-LOCK.\n    \
         Customer.Balance = 0.\n  END METHOD.\n",
    ));
}

#[test]
fn a_scope_the_block_takes_itself_is_silent() {
    silent(&class(
        "  METHOD PUBLIC VOID Load():\n    DO FOR Customer TRANSACTION:\n      \
         FIND FIRST Customer EXCLUSIVE-LOCK.\n    END.\n  END METHOD.\n",
    ));
    // A FIND in a REPEAT: the model's class scope here is not confirmed.
    silent(&class(
        "  METHOD PUBLIC VOID Load():\n    REPEAT:\n      DO TRANSACTION:\n        \
         FIND NEXT Customer EXCLUSIVE-LOCK.\n      END.\n      LEAVE.\n    END.\n  END METHOD.\n",
    ));
}

#[test]
fn a_for_phrase_that_another_method_raises_is_silent() {
    silent(&class(
        "  METHOD PUBLIC VOID Load():\n    DO TRANSACTION:\n      \
         FOR FIRST Customer EXCLUSIVE-LOCK:\n        Customer.Balance = 0.\n      END.\n    \
         END.\n  END METHOD.\n  METHOD PUBLIC VOID Show():\n    FIND FIRST Customer NO-LOCK.\n  \
         END METHOD.\n",
    ));
}
