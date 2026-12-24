//! What a branch that another compile could choose otherwise, and a reference
//! that was not read, leave open.

use oxabl_apimodel::{ApiModel, Reason};

use super::*;

const UNIX: &str = "&IF OPSYS = \"UNIX\" &THEN\n";

/// Why the routine `p` of `src/a.p` is incomplete.
fn routine_reasons(model: &ApiModel) -> &[Reason] {
    &routine(program(model, "src/a.p"), "p").incomplete
}

#[test]
fn a_shared_definition_counts_when_a_reference_gives_a_word_before_shared() {
    for scope in ["SHARED", "NEW SHARED", "NEW GLOBAL SHARED"] {
        let text = format!(
            "&GLOBAL-DEFINE quiet\n{UNIX}DEFINE {{&quiet}} {scope} VARIABLE x AS INTEGER.\n\
             &ENDIF\n"
        );
        let model = model(&[("src/a.p", &text)]);
        let item = program(&model, "src/a.p");
        assert_eq!(item.incomplete, [Reason::ConditionalMember], "{scope}");
    }
}

#[test]
fn an_include_that_a_branch_around_the_class_takes_counts_for_the_type() {
    let text = "&IF OPSYS = \"UNIX\" &THEN\n{acme/unix.i}\n&ENDIF\nCLASS acme.A:\nEND CLASS.\n";
    let model = model(&[
        ("src/acme/A.cls", text),
        ("src/acme/unix.i", "&SCOPED-DEFINE unix yes\n"),
    ]);
    let item = type_named(&model, "acme.A");
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
}

#[test]
fn a_condition_in_an_include_of_a_procedure_counts_only_around_a_parameter() {
    for (statement, reasons) in [
        ("MESSAGE 1.", &[][..]),
        (
            "DEFINE INPUT PARAMETER i AS INTEGER NO-UNDO.",
            &[Reason::ConditionalMember][..],
        ),
    ] {
        let include = format!("{UNIX}{statement}\n&ENDIF\n");
        let model = model(&[
            ("src/a.p", "PROCEDURE p:\n  {m.i}\nEND PROCEDURE.\n"),
            ("src/m.i", &include),
        ]);
        assert_eq!(routine_reasons(&model), reasons, "{statement}");
    }
}

#[test]
fn an_include_directly_after_a_procedure_is_outside_of_it() {
    let include = format!("\n{UNIX}DEFINE NEW SHARED VARIABLE x AS INTEGER.\n&ENDIF\n");
    let model = model(&[
        ("src/a.p", "PROCEDURE p:\nEND PROCEDURE.{m.i}\n"),
        ("src/m.i", &include),
    ]);
    let item = program(&model, "src/a.p");
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
    assert_eq!(routine_reasons(&model), []);
}

#[test]
fn a_reference_in_a_constructor_destructor_or_accessor_leaves_the_type_whole() {
    let text = "CLASS acme.A:\n  \
        CONSTRUCTOR PUBLIC A():\n    {gone.i}\n    {&none}\n  END CONSTRUCTOR.\n  \
        DESTRUCTOR PUBLIC A():\n    {gone.i}\n  END DESTRUCTOR.\n  \
        DEFINE PUBLIC PROPERTY P AS INTEGER NO-UNDO\n    \
        GET():\n      {gone.i}\n      RETURN 1.\n    END GET.\n    \
        SET(INPUT i AS INTEGER):\n      {gone.i}\n    END SET.\n\
        END CLASS.\n";
    let model = model(&[("src/acme/A.cls", text)]);
    let item = type_named(&model, "acme.A");
    assert!(item.complete, "{:?}", item.incomplete);
}

#[test]
fn a_reference_glued_to_the_colon_of_a_routine_header_is_in_its_body() {
    let model = model(&[("src/a.p", "PROCEDURE p:{gone.i}\nEND PROCEDURE.\n")]);
    assert_eq!(program(&model, "src/a.p").incomplete, []);
    assert_eq!(routine_reasons(&model), [Reason::IncludeNotRead]);
}

#[test]
fn a_reference_before_the_colon_of_a_routine_header_is_outside_of_its_body() {
    let model = model(&[("src/a.p", "PROCEDURE p{gone.i}:\nEND PROCEDURE.\n")]);
    let item = program(&model, "src/a.p");
    assert_eq!(item.incomplete, [Reason::IncludeNotRead]);
}

#[test]
fn a_reference_glued_to_the_end_of_a_routine_is_outside_of_it() {
    let model = model(&[("src/a.p", "PROCEDURE p:\nEND PROCEDURE.{gone.i}\n")]);
    let item = program(&model, "src/a.p");
    assert_eq!(item.incomplete, [Reason::IncludeNotRead]);
    assert_eq!(routine_reasons(&model), []);
}
