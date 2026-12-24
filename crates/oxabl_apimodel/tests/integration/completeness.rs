use oxabl_apimodel::{ParseState, Reason, TypeItem};

use crate::{member, model, model_with_opsys, program, type_named};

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
fn a_condition_around_a_member_that_can_differ_leaves_the_type_incomplete() {
    for condition in [
        "OPSYS = \"UNIX\"",
        "\"{&OPSYS}\" = \"UNIX\"",
        "\"{&WINDOW-SYSTEM}\" = \"TTY\"",
        "\"{&window-system-version}\" = \"\"",
        "PROVERSION >= \"12\"",
        "\"{&PROVERSION}\" = \"\"",
        "{&PROCESS-ARCHITECTURE} = 64",
        "\"{&BATCH-MODE}\" = \"yes\"",
        "\"{&FILE-NAME}\" = \"a\"",
        "{&LINE-NUMBER} > 1",
        "{&SEQUENCE} = 0",
        "DBTYPE(\"sports\") = \"PROGRESS\"",
        "CONNECTED(\"sports\")",
        "LDBNAME(\"sports\") = \"sports\"",
        "SEARCH(\"a.p\") = ?",
        "\"a\" < \"B\"",
    ] {
        let text = format!("  &IF {condition} &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF");
        assert_eq!(
            body(&text).incomplete,
            [Reason::ConditionalMember],
            "{condition}"
        );
    }
}

#[test]
fn a_built_in_name_that_the_configuration_states_can_still_differ() {
    let text = "CLASS acme.A:\n  &IF \"{&OPSYS}\" = \"UNIX\" &THEN\n  \
                DEFINE VARIABLE x AS INTEGER.\n  &ENDIF\nEND CLASS.\n";
    let model = model_with_opsys(&[("src/acme/A.cls", text)]);
    let item = type_named(&model, "acme.A");
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
}

#[test]
fn a_value_built_from_a_built_in_name_can_differ() {
    let text = "&SCOPED-DEFINE os {&OPSYS}\n&SCOPED-DEFINE again {&os}\nCLASS acme.A:\n  \
                &IF \"{&again}\" = \"UNIX\" &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  \
                &ENDIF\nEND CLASS.\n";
    assert_eq!(class(text).incomplete, [Reason::ConditionalMember]);
}

#[test]
fn a_name_that_a_varying_branch_defines_can_differ() {
    let text = "&IF OPSYS = \"UNIX\" &THEN\n&SCOPED-DEFINE extra yes\n&ENDIF\nCLASS acme.A:\n  \
                &IF DEFINED(extra) &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF\nEND CLASS.\n";
    assert_eq!(class(text).incomplete, [Reason::ConditionalMember]);
}

#[test]
fn a_condition_after_an_include_that_was_not_read_can_differ() {
    let item = body(
        "  {acme/gone.i}\n  &IF DEFINED(extra) &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
    );
    assert_eq!(
        item.incomplete,
        [Reason::ConditionalMember, Reason::IncludeNotRead]
    );
}

#[test]
fn a_condition_that_each_compile_decides_alike_leaves_the_type_whole() {
    for text in [
        "&IF DEFINED(extra) &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
        "&IF DEFINED(extra) = 0 &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
        "&IF TRUE &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
        "&SCOPED-DEFINE level 2\n  &IF {&level} > 1 &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
        "&IF \"{&nowhere}\" = \"\" &THEN\n  DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
    ] {
        let item = body(text);
        assert!(item.complete, "{text}: {:?}", item.incomplete);
    }
}

#[test]
fn a_condition_on_an_include_argument_leaves_the_type_whole() {
    let include = "&IF DEFINED(extra) &THEN\nDEFINE VARIABLE x AS INTEGER.\n&ENDIF\n\
                   &IF \"{1}\" = \"b\" &THEN\nDEFINE VARIABLE y AS INTEGER.\n&ENDIF\n";
    for reference in ["{acme/m.i}", "{acme/m.i &extra=yes}", "{acme/m.i b}"] {
        let class = format!("CLASS acme.A:\n  {reference}\nEND CLASS.\n");
        let model = model(&[("src/acme/A.cls", &class), ("src/acme/m.i", include)]);
        let item = type_named(&model, "acme.A");
        assert!(item.complete, "{reference}: {:?}", item.incomplete);
    }
    let class = "CLASS acme.A:\n  {acme/m.i {&OPSYS}}\nEND CLASS.\n";
    let model = model(&[("src/acme/A.cls", class), ("src/acme/m.i", include)]);
    let item = type_named(&model, "acme.A");
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
}

#[test]
fn an_include_whose_name_can_differ_leaves_the_type_incomplete() {
    let model = model(&[
        (
            "src/acme/A.cls",
            "CLASS acme.A:\n  {acme/{&OPSYS}.i}\nEND CLASS.\n",
        ),
        ("src/acme/UNIX.i", "DEFINE VARIABLE x AS INTEGER.\n"),
    ]);
    let item = type_named(&model, "acme.A");
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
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
            "&IF OPSYS = \"UNIX\" &THEN\nDEFINE VARIABLE x AS INTEGER.\n&ENDIF\n",
        ),
    ]);
    let item = type_named(&model, "acme.A");
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
}

#[test]
fn a_shared_object_in_a_varying_condition_marks_the_program() {
    for object in [
        "STREAM s",
        "FRAME f",
        "QUERY q FOR Item",
        "WORK-TABLE w FIELD a AS INTEGER",
        "BROWSE b QUERY q DISPLAY a",
        "DATA-SOURCE src FOR Item",
    ] {
        let text = format!(
            "&IF OPSYS = \"UNIX\" &THEN\nDEFINE NEW SHARED {object}.\n&ENDIF\nMESSAGE 1.\n"
        );
        assert_eq!(
            program_reasons(&text),
            [Reason::ConditionalMember],
            "{object}"
        );
    }
}

#[test]
fn a_name_or_type_from_a_reference_that_can_differ_marks_the_member_only() {
    let item = class(
        "&SCOPED-DEFINE name m{&OPSYS}\n&SCOPED-DEFINE type AS {&OPSYS}\nCLASS acme.A:\n  \
         DEFINE VARIABLE {&name} AS DATE.\n  DEFINE VARIABLE mC {&type}.\n  \
         DEFINE VARIABLE mD AS DATE.\nEND CLASS.\n",
    );
    assert!(item.complete, "{:?}", item.incomplete);
    assert_eq!(
        member(&item, "mUNIX").incomplete,
        [Reason::PreprocessorReference]
    );
    assert_eq!(
        member(&item, "mC").incomplete,
        [Reason::PreprocessorReference]
    );
    assert!(member(&item, "mD").complete);
}

#[test]
fn a_statement_from_a_reference_that_can_differ_leaves_the_type_incomplete() {
    for value in ["MESSAGE 1.", ""] {
        let text = format!(
            "&IF OPSYS = \"UNIX\" &THEN\n&SCOPED-DEFINE extra {value}\n&ELSE\n\
             &SCOPED-DEFINE extra DEFINE VARIABLE y AS INTEGER.\n&ENDIF\n\
             CLASS acme.A:\n  {{&extra}}\n  DEFINE VARIABLE x AS INTEGER.\nEND CLASS.\n"
        );
        assert_eq!(
            class(&text).incomplete,
            [Reason::ConditionalMember],
            "{value}"
        );
    }
}

#[test]
fn an_include_with_a_name_that_can_differ_marks_the_procedure_that_takes_it() {
    let model = model(&[
        (
            "src/a.p",
            "PROCEDURE doIt:\n    {acme/{&OPSYS}.i}\nEND PROCEDURE.\n",
        ),
        (
            "src/acme/UNIX.i",
            "DEFINE INPUT PARAMETER p AS INTEGER NO-UNDO.\n",
        ),
    ]);
    let item = program(&model, "src/a.p");
    let do_it = item.routines.iter().find(|r| r.name == "doIt");
    assert!(
        do_it.is_some_and(|r| r.incomplete.contains(&Reason::ConditionalMember)),
        "{do_it:?}"
    );
}

#[test]
fn a_condition_in_an_include_that_is_a_part_of_a_declaration_marks_it() {
    let condition = "&IF OPSYS = \"UNIX\" &THEN\nINTEGER\n&ELSE\nDATE\n&ENDIF";
    for outer in [condition, "{acme/inner.i}"] {
        let model = model(&[
            (
                "src/acme/A.cls",
                "CLASS acme.A:\n  DEFINE VARIABLE x AS {acme/type.i}.\nEND CLASS.\n",
            ),
            ("src/acme/type.i", outer),
            ("src/acme/inner.i", condition),
        ]);
        let item = type_named(&model, "acme.A");
        assert_eq!(
            member(item, "x").incomplete,
            [Reason::PreprocessorReference],
            "{outer}"
        );
    }
}

#[test]
fn a_varying_branch_holds_what_follows_a_condition_inside_it() {
    let item = body(
        "  &IF OPSYS = \"UNIX\" &THEN\n  &IF OPSYS = \"UNIX\" &THEN\n  &ENDIF\n  \
         DEFINE VARIABLE x AS INTEGER.\n  &ENDIF",
    );
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
}

#[test]
fn a_name_from_the_unit_or_from_no_define_is_seen_whole() {
    let item = class(
        "&SCOPED-DEFINE name mB\nCLASS acme.A:\n  DEFINE VARIABLE {&name} AS DATE.\n  \
         DEFINE VARIABLE {&nowhere}mC AS DATE.\n  {&nowhere}\n  DEFINE VARIABLE mD AS DATE.\n\
         END CLASS.\n",
    );
    assert!(item.complete, "{:?}", item.incomplete);
    for name in ["mB", "mC", "mD"] {
        assert!(member(&item, name).complete, "{name}");
    }
}

#[test]
fn an_undefined_name_that_can_differ_leaves_the_type_incomplete() {
    let text = format!(
        "{VARYING}CLASS acme.A:\n  {{&gone}}\n  DEFINE VARIABLE x AS INTEGER.\nEND CLASS.\n"
    );
    assert_eq!(class(&text).incomplete, [Reason::UndefinedReference]);
}

#[test]
fn an_undefined_name_after_an_include_that_was_not_read_can_differ() {
    let item = body("  {acme/gone.i}\n  {&nothing}\n  DEFINE VARIABLE x AS INTEGER.");
    assert_eq!(
        item.incomplete,
        [Reason::IncludeNotRead, Reason::UndefinedReference]
    );
}

#[test]
fn a_condition_inside_a_declaration_marks_the_member_when_it_can_differ() {
    let item = body(
        "  DEFINE VARIABLE x AS &IF OPSYS = \"UNIX\" &THEN INTEGER &ELSE DATE &ENDIF.\n  \
         DEFINE VARIABLE y AS &IF DEFINED(extra) &THEN INTEGER &ELSE DATE &ENDIF.",
    );
    assert_eq!(member(&item, "x").incomplete, [Reason::ConditionalMember]);
    assert!(member(&item, "y").complete, "{:?}", member(&item, "y"));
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

/// `gone` is defined, to nothing that is seen here, only on another system.
const VARYING: &str = "&IF OPSYS = \"WIN32\" &THEN\n&SCOPED-DEFINE gone x\n&ENDIF\n";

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
        assert_eq!(program_reasons(&format!("{VARYING}{text}")), [], "{text}");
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
            program_reasons(&format!("{VARYING}{text}")),
            [Reason::UndefinedReference],
            "{text}"
        );
    }
}

#[test]
fn a_reference_that_gives_modifier_words_leaves_a_shared_definition_whole() {
    for text in [
        "&IF OPSYS = \"UNIX\" &THEN\n&SCOPED-DEFINE kind NEW\n&ENDIF\n\
         DEFINE {&kind} SHARED VARIABLE x AS INTEGER.\n",
        "&IF OPSYS = \"UNIX\" &THEN\n&SCOPED-DEFINE kind NEW GLOBAL\n&ENDIF\n\
         DEFINE {&kind} SHARED VARIABLE x AS INTEGER.\n",
        "DEFINE {&gone} SHARED VARIABLE x AS INTEGER.\n",
    ] {
        let model = model(&[("src/p.p", &format!("{VARYING}{text}"))]);
        let shared = &program(&model, "src/p.p").shared[0];
        assert_eq!(shared.incomplete, [], "{text}");
    }
}

#[test]
fn a_reference_before_the_kind_of_an_object_leaves_the_definition_whole() {
    let model = model(&[(
        "src/p.p",
        "&IF OPSYS = \"UNIX\" &THEN\n&SCOPED-DEFINE kind NEW SHARED\n&ENDIF\n\
         DEFINE {&window-system-version} TEMP-TABLE ttA FIELD a AS INTEGER.\n\
         DEFINE {&kind} TEMP-TABLE ttB FIELD a AS INTEGER.\nDEFINE {&window-system-version} STREAM s.\n\
         DEFINE {&window-system-version} BUFFER b FOR ttA.\n\
         DEFINE {&window-system-version} DATASET ds FOR ttA.\n",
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
        "&SCOPED-DEFINE pre {&OPSYS}\nDEFINE SHARED VARIABLE {&pre}static AS INTEGER.\n",
        "DEFINE SHARED VARIABLE {&gone}static AS INTEGER.\n",
        "&SCOPED-DEFINE kind {&OPSYS}\nDEFINE SHARED VARIABLE tt-{&kind} AS INTEGER.\n",
    ] {
        let model = model(&[("src/p.p", &format!("{VARYING}{text}"))]);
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
        "NO-UNDO\n&IF OPSYS = \"UNIX\" &THEN\n. DEFINE VARIABLE x AS INTEGER\n&ENDIF\n",
        "NO-UNDO\n&IF OPSYS = \"UNIX\" &THEN\nINITIAL {&more}\n&ENDIF\n",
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
        "&IF OPSYS = \"UNIX\" &THEN\nNO-UNDO\n&ENDIF\n",
        "&IF {&PROCESS-ARCHITECTURE} > 1 &THEN\nINITIAL 2\n&ELSE\nINITIAL 1\n&ENDIF\n",
    ] {
        let reasons = fragment_reasons(text);
        assert!(!reasons.contains(&Reason::ConditionalMember), "{text}");
    }
}
