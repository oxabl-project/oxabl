//! A unit whose include comes from a macro that a later text closes gets a compile
//! key, and one whose macro nothing closes keeps none.
//! The tests drive `oxabl build --plan --probe` with the fake AVM. The forms are
//! the ones that `COMPILE ... PREPROCESS` reads in OpenEdge 12.8.9 (see
//! `crates/oxabl_preprocessor/tests`).

use crate::common::keyed::Keyed;

/// The text that a macro opens and a later name closes.
const MACROS: &str =
    "&GLOBAL-DEFINE CHECK ~{chk.i ~\n    &fname=\"~{&FILE-NAME}\" ~\n\n&GLOBAL-DEFINE ENDCHECK }\n";

#[test]
fn an_include_that_a_macro_opens_and_a_later_name_closes_gives_a_key() {
    let workspace = Keyed::simple();
    workspace.write("src/macros.i", MACROS);
    workspace.write("src/chk.i", "MESSAGE \"{&fname}\" \"{&fact}\".\n");
    workspace.write(
        "src/a.p",
        "{macros.i}\n{&CHECK} &fact=\"1\" {&ENDCHECK}\nMESSAGE \"a\".\n",
    );

    let first = workspace.plan().key_of("src/a.p");

    // The file that the macro names is in the closure.
    workspace.write("src/chk.i", "MESSAGE \"changed {&fname}\" \"{&fact}\".\n");
    assert_ne!(workspace.plan().key_of("src/a.p"), first);
}

#[test]
fn a_macro_that_opens_an_include_nothing_closes_keeps_no_key() {
    let workspace = Keyed::simple();
    workspace.write("src/macros.i", MACROS);
    workspace.write("src/chk.i", "MESSAGE \"{&fname}\".\n");
    workspace.write(
        "src/a.p",
        "{macros.i}\n{&CHECK} &fact=\"1\"\nMESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
}

#[test]
fn a_macro_include_that_names_a_missing_file_keeps_no_key() {
    let workspace = Keyed::simple();
    workspace.write("src/macros.i", MACROS);
    workspace.write(
        "src/a.p",
        "{macros.i}\n{&CHECK} &fact=\"1\" {&ENDCHECK}\nMESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
}
