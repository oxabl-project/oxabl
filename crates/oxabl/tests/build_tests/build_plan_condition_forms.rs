//! A unit whose `&IF` text oxabl reads as the compiler does gets a compile key,
//! and one whose text it can only guess keeps none.
//! The tests drive `oxabl build --plan --probe` with the fake AVM. The forms are
//! the ones that `COMPILE ... PREPROCESS` reads in OpenEdge 12.8.9 (see
//! `crates/oxabl_preprocessor/tests`).

use crate::common::keyed::Keyed;

#[test]
fn a_condition_that_ends_in_a_period_gives_a_key() {
    let workspace = Keyed::simple();
    workspace.write(
        "src/a.p",
        "&SCOP DEBUG FALSE .\n&IF NOT {&DEBUG} &THEN\nMESSAGE \"a\".\n&ELSE\nMESSAGE \"b\".\n&ENDIF\n",
    );
    workspace.write(
        "src/c.p",
        "&IF \"{&OPSYS}\" eq \"UNIX\"\n&Else\n&Then\nMESSAGE \"a\".\n&EndIf\n",
    );

    let plan = workspace.plan();

    assert!(plan.key("src/a.p").is_some(), "{}", plan.unit("src/a.p"));
    assert!(plan.key("src/c.p").is_some(), "{}", plan.unit("src/c.p"));
}

#[test]
fn a_condition_oxabl_cannot_read_as_the_compiler_does_keeps_no_key() {
    let workspace = Keyed::simple();
    workspace.write("src/a.p", "&IF a.b = 1 &THEN\nMESSAGE \"a\".\n&ENDIF\n");
    workspace.write(
        "src/b.p",
        "&IF \"{&OPSYS}\" &Else eq \"UNIX\" &THEN\nMESSAGE \"a\".\n&ENDIF\n",
    );

    let plan = workspace.plan();

    for unit in ["src/a.p", "src/b.p"] {
        assert_eq!(plan.key(unit), None, "{}", plan.unit(unit));
    }
}
