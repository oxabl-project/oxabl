use oxabl_apimodel::{ParseState, Reason, TypeItem};

use crate::{member, model, type_named};

fn class(text: &str) -> TypeItem {
    let model = model(&[("src/acme/A.cls", text)]);
    type_named(&model, "acme.A").clone()
}

fn body(body: &str) -> TypeItem {
    class(&format!("CLASS acme.A:\n{body}\nEND CLASS.\n"))
}

#[test]
fn an_include_that_is_not_found_leaves_the_type_incomplete() {
    let item = body("  {acme/gone.i}");
    assert!(!item.complete);
    assert_eq!(item.incomplete, [Reason::IncludeNotRead]);
}

#[test]
fn a_reference_in_a_method_body_leaves_the_type_whole() {
    let item = body("  METHOD PUBLIC VOID Run():\n    {acme/gone.i}\n    {&none}\n  END METHOD.");
    assert!(item.complete, "{:?}", item.incomplete);
}

#[test]
fn a_condition_around_a_member_leaves_the_type_incomplete() {
    for text in [
        "  &IF DEFINED(extra) &THEN\n  METHOD PUBLIC VOID Extra():\n  END METHOD.\n  &ENDIF",
        "  &IF TRUE &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
    ] {
        assert_eq!(body(text).incomplete, [Reason::ConditionalMember], "{text}");
    }
}

#[test]
fn a_condition_in_an_include_at_member_level_counts() {
    let model = model(&[
        (
            "src/acme/A.cls",
            "CLASS acme.A:\n  {acme/m.i}\nEND CLASS.\n",
        ),
        (
            "src/acme/m.i",
            "&IF DEFINED(extra) &THEN\nDEFINE VARIABLE x AS INTEGER.\n&ENDIF\n",
        ),
    ]);
    let item = type_named(&model, "acme.A");
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
}

#[test]
fn a_name_or_type_from_a_reference_marks_the_member_only() {
    let item = class(
        "&SCOPED-DEFINE name mB\n&SCOPED-DEFINE type AS LOGICAL\nCLASS acme.A:\n  \
         DEFINE VARIABLE {&name} AS DATE.\n  DEFINE VARIABLE mC {&type}.\n  \
         DEFINE VARIABLE mD AS DATE.\nEND CLASS.\n",
    );
    assert!(item.complete, "{:?}", item.incomplete);
    assert_eq!(
        member(&item, "mB").incomplete,
        [Reason::PreprocessorReference]
    );
    assert_eq!(
        member(&item, "mC").incomplete,
        [Reason::PreprocessorReference]
    );
    assert!(member(&item, "mD").complete);
}

#[test]
fn an_undefined_name_outside_a_body_leaves_the_type_incomplete() {
    let item = body("  {&nothing}\n  DEFINE VARIABLE x AS INTEGER.");
    assert_eq!(item.incomplete, [Reason::UndefinedReference]);
}

#[test]
fn a_parse_error_leaves_the_type_incomplete_and_marks_the_unit() {
    let model = model(&[(
        "src/acme/A.cls",
        "CLASS acme.A:\n  DEFINE VARIABLE AS.\n  DEFINE VARIABLE x AS INTEGER.\nEND CLASS.\n",
    )]);
    assert_eq!(model.units[0].parse, ParseState::Errors);
    let item = type_named(&model, "acme.A");
    assert!(item.incomplete.contains(&Reason::ParseErrors));
}
