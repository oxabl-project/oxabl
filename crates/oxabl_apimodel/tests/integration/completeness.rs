use oxabl_apimodel::{ParseState, Reason, TypeItem};

use crate::{member, model, program, type_named};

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

/// The reasons of a procedure that is `text`.
fn program_reasons(text: &str) -> Vec<Reason> {
    let model = model(&[("src/p.p", text)]);
    program(&model, "src/p.p").incomplete.clone()
}

#[test]
fn an_undefined_name_that_cannot_hold_a_declaration_is_not_a_reason() {
    for text in [
        "DEFINE NEW {&gone} SHARED VARIABLE x AS INTEGER.\n",
        "MESSAGE \"a\" {&gone}.\n",
        "{&gone} \"<p>\".\n",
        "MESSAGE 1.\n{&gone}\n  \"<p>\".\n",
        "DO:\n  {&gone} 1 SKIP.\nEND.\n",
    ] {
        assert_eq!(program_reasons(text), [], "{text}");
    }
}

#[test]
fn an_undefined_name_that_can_hold_a_declaration_is_a_reason() {
    for text in [
        "{&gone}\nDEFINE NEW SHARED VARIABLE x AS INTEGER.\n",
        "MESSAGE 1.\n{&gone}.\n",
        "MESSAGE 1.\n{&gone}\n",
        "{&gone} DEFINE NEW SHARED VARIABLE x AS INTEGER.\n",
        "{&gone}\n/* note */\nRUN q.\n",
    ] {
        assert_eq!(
            program_reasons(text),
            [Reason::UndefinedReference],
            "{text}"
        );
    }
}

#[test]
fn a_reference_that_gives_modifier_words_leaves_a_shared_definition_whole() {
    for text in [
        "&SCOPED-DEFINE kind NEW\nDEFINE {&kind} SHARED VARIABLE x AS INTEGER.\n",
        "&SCOPED-DEFINE kind NEW GLOBAL\nDEFINE {&kind} SHARED VARIABLE x AS INTEGER.\n",
        "DEFINE {&gone} SHARED VARIABLE x AS INTEGER.\n",
    ] {
        let model = model(&[("src/p.p", text)]);
        let shared = &program(&model, "src/p.p").shared[0];
        assert_eq!(shared.incomplete, [], "{text}");
    }
}

#[test]
fn a_reference_before_the_kind_of_an_object_leaves_the_definition_whole() {
    let model = model(&[(
        "src/p.p",
        "&SCOPED-DEFINE kind NEW SHARED\nDEFINE {&gone} TEMP-TABLE ttA FIELD a AS INTEGER.\n\
         DEFINE {&kind} TEMP-TABLE ttB FIELD a AS INTEGER.\nDEFINE {&gone} STREAM s.\n\
         DEFINE {&gone} BUFFER b FOR ttA.\nDEFINE {&gone} DATASET ds FOR ttA.\n",
    )]);
    let item = program(&model, "src/p.p");
    for member in item.data.iter() {
        assert_eq!(member.incomplete, [], "{}", member.name);
    }
    for shared in item.shared.iter() {
        assert_eq!(shared.incomplete, [], "{}", shared.name);
    }
    assert_eq!(item.data.len(), 3);
}

#[test]
fn a_reference_glued_to_a_name_marks_the_definition() {
    for text in [
        "&SCOPED-DEFINE pre NEW\nDEFINE SHARED VARIABLE {&pre}static AS INTEGER.\n",
        "DEFINE SHARED VARIABLE {&gone}static AS INTEGER.\n",
        "&SCOPED-DEFINE kind NEW\nDEFINE SHARED VARIABLE tt-{&kind} AS INTEGER.\n",
    ] {
        let model = model(&[("src/p.p", text)]);
        let shared = &program(&model, "src/p.p").shared[0];
        assert_ne!(shared.incomplete, [], "{text}");
    }
}

/// The reasons of a class that includes the fragment `text`, which does not
/// parse alone, at member level.
fn fragment_reasons(text: &str) -> Vec<Reason> {
    let model = model(&[
        (
            "src/acme/A.cls",
            "CLASS acme.A:\n  DEFINE VARIABLE a AS INTEGER {acme/m.i}.\nEND CLASS.\n",
        ),
        ("src/acme/m.i", text),
    ]);
    type_named(&model, "acme.A").incomplete.clone()
}

#[test]
fn a_fragment_whose_condition_can_declare_leaves_the_type_incomplete() {
    for text in [
        "NO-UNDO\n&IF DEFINED(extra) &THEN\n. DEFINE VARIABLE x AS INTEGER\n&ENDIF\n",
        "NO-UNDO\n&IF DEFINED(extra) &THEN\nINITIAL {&more}\n&ENDIF\n",
        "NO-UNDO\n&ENDIF\n&IF DEFINED(extra) &THEN\n&ENDIF\n",
    ] {
        assert!(
            fragment_reasons(text).contains(&Reason::ConditionalMember),
            "{text}"
        );
    }
}

#[test]
fn a_fragment_whose_condition_cannot_declare_is_not_a_reason() {
    for text in [
        "&IF DEFINED(extra) &THEN\nNO-UNDO\n&ENDIF\n",
        "&IF {&level} > 1 &THEN\nINITIAL 2\n&ELSE\nINITIAL 1\n&ENDIF\n",
    ] {
        let reasons = fragment_reasons(text);
        assert!(!reasons.contains(&Reason::ConditionalMember), "{text}");
    }
}
