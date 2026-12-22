//! [`Semantic::bindings_at`]: the default buffers at one place of a file.

use super::*;

/// What the bindings at the `|` of `marked` give for `acct`.
fn bound_at(marked: &str) -> String {
    let at = marked.find('|').expect("a `|`");
    let source = format!("{}{}", &marked[..at], &marked[at + 1..]);
    let schema = tables(false);
    let semantic = analyze(&source, &schema);
    let at = u32::try_from(at).expect("a short program");
    let bindings = semantic
        .bindings_at(&schema, at)
        .expect("two or more databases");
    match bindings.lookup("acct", &schema).binding {
        Binding::None => "none".to_owned(),
        Binding::Bound(id) => schema.qualified_name(id).to_owned(),
        Binding::Many(_) => "many".to_owned(),
        Binding::Unknown => "unknown".to_owned(),
    }
}

#[track_caller]
fn each(programs: &[(&str, &str)]) {
    let wrong: Vec<String> = programs
        .iter()
        .filter_map(|(marked, expected)| {
            let found = bound_at(marked);
            (found != *expected).then(|| format!("{found}, not {expected}: {marked:?}"))
        })
        .collect();
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

#[test]
fn only_the_text_before_the_place_binds() {
    each(&[
        ("|FIND FIRST dba.acct.\n", "none"),
        ("FIND FIRST dba.acct.\n|", "dba.acct"),
        ("FIND FIRST dba.acct.\n|FIND FIRST dbb.acct.\n", "dba.acct"),
        ("FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\n|", "many"),
    ]);
}

#[test]
fn a_block_that_holds_the_place_has_not_ended_there() {
    each(&[
        (
            "FIND FIRST dba.acct.\nFOR EACH dbb.acct:\n  |\nEND.\n",
            "dbb.acct",
        ),
        (
            "FIND FIRST dba.acct.\nFOR EACH dbb.acct:\nEND.\n|",
            "dba.acct",
        ),
        (
            "DO:\n  FOR EACH dbb.acct:\n  END.\n  |\nEND.\nFOR EACH dba.acct:\nEND.\n",
            "none",
        ),
        (
            "PROCEDURE p:\n  FIND FIRST dbb.acct.\n  |\nEND PROCEDURE.\nFIND FIRST dba.acct.\n",
            "dbb.acct",
        ),
        (
            "ON CHOOSE OF hButton DO:\n  FIND FIRST dbb.acct.\n  |\nEND.\n",
            "dbb.acct",
        ),
    ]);
}

#[test]
fn each_accessor_of_a_property_has_its_own_buffers() {
    const CLASS: &str = "CLASS c:\n\
        DEFINE PUBLIC PROPERTY n AS INTEGER NO-UNDO\n\
        GET():\n  FIND FIRST dba.acct.\n  <get>RETURN 1.\n  END GET.\n\
        SET(INPUT v AS INTEGER):\n  FIND FIRST dbb.acct.\n  <set>RETURN.\n  END SET.\n\
        METHOD PUBLIC VOID m():\n  <method>RETURN.\n  END METHOD.\n\
        END CLASS.\n";
    let at = |marker: &str| {
        let mut text = CLASS.replace(marker, "|");
        for other in ["<get>", "<set>", "<method>"] {
            text = text.replace(other, "");
        }
        text
    };
    each(&[
        (&at("<get>"), "dba.acct"),
        (&at("<set>"), "dbb.acct"),
        (&at("<method>"), "none"),
    ]);
}

#[test]
fn an_accessor_with_no_body_leaves_the_method_before_it_as_it_is() {
    for accessors in ["GET. SET.", "GET. PRIVATE SET.", "SET. GET."] {
        let class = format!(
            "CLASS c:\n\
             METHOD PUBLIC VOID m():\n  FIND FIRST dbb.acct.\n  |FIND FIRST acct.\n  END METHOD.\n\
             DEFINE PUBLIC PROPERTY p AS INTEGER NO-UNDO {accessors}\n\
             END CLASS.\n"
        );
        each(&[(&class, "dbb.acct")]);
    }
}
