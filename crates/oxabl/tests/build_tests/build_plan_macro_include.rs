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

#[test]
fn an_include_that_a_define_reads_in_full_is_in_the_closure() {
    // OpenEdge 12.8.9 reads `~{chk.i~}` where the name is defined, and the text
    // after `{&X}` stays code.
    let workspace = Keyed::simple();
    workspace.write("src/chk.i", "MESSAGE \"chk\".\n");
    workspace.write("src/other.i", "MESSAGE \"other\".\n");
    workspace.write(
        "src/a.p",
        "&GLOBAL-DEFINE X ~{chk.i~}\n{&X} MESSAGE \"a\". /* } */\n{other.i}\n",
    );

    let first = workspace.plan().key_of("src/a.p");
    workspace.write("src/chk.i", "MESSAGE \"changed\".\n");
    let second = workspace.plan().key_of("src/a.p");
    assert_ne!(second, first);
    workspace.write("src/other.i", "MESSAGE \"changed\".\n");
    assert_ne!(workspace.plan().key_of("src/a.p"), second);
}

#[test]
fn a_define_that_reads_a_missing_include_in_full_keeps_no_key() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "&GLOBAL-DEFINE X ~{gone.i~}\n{&X} MESSAGE \"a\".\n",
    );

    let plan = workspace.plan();

    assert_eq!(plan.key("src/a.p"), None, "{}", plan.unit("src/a.p"));
}
