//! Procedure and window files.

use oxabl_apimodel::{
    Access, Mode, ParameterForm, Reason, RoutineKind, SharedKind, SharedScope, UnitKind,
};

use super::{at, model, program, routine};

const RUN: &str = "\
@openapi.openedge.export FILE(type=\"REST\").
DEFINE INPUT PARAMETER pId AS INTEGER NO-UNDO.
DEFINE OUTPUT PARAMETER TABLE FOR ttOut.
DO ON ERROR UNDO, LEAVE:
    DEFINE INPUT-OUTPUT PARAMETER pFlag AS LOGICAL NO-UNDO.
END.
DEFINE VARIABLE local AS INTEGER NO-UNDO.
@Tag(name = \"a\").
PROCEDURE doIt PRIVATE:
    DEFINE INPUT PARAMETER x AS CHARACTER NO-UNDO.
    DEFINE VARIABLE y AS INTEGER NO-UNDO.
END PROCEDURE.
FUNCTION total RETURNS DECIMAL EXTENT 3 PRIVATE (INPUT qty AS INTEGER) FORWARD.
FUNCTION inSuper RETURNS INTEGER (a AS INTEGER) IN SUPER.
FUNCTION mapped RETURNS INTEGER () MAP TO other IN hLib.
PROCEDURE upward IN SUPER.
PROCEDURE GetTicks EXTERNAL \"ticks.dll\" CDECL ORDINAL 7:
    DEFINE RETURN PARAMETER t AS LONG.
    DEFINE INPUT PARAMETER u AS UNSIGNED-SHORT.
END PROCEDURE.
FUNCTION total RETURNS DECIMAL:
    RETURN 0.
END FUNCTION.
";

#[test]
fn a_procedure_file_is_a_program_with_its_parameters() {
    let m = model(&[("src/acme/run.p", RUN)]);
    let item = program(&m, "src/acme/run.p");
    assert!(item.complete, "{:?}", item.incomplete);
    let names: Vec<_> = item.parameters.iter().map(|p| p.name.as_str()).collect();
    assert_eq!(names, ["pId", "ttOut", "pFlag"]);
    assert_eq!(item.parameters[1].form, ParameterForm::Table);
    assert_eq!(item.parameters[1].mode, Mode::Output);
    assert_eq!(item.parameters[2].mode, Mode::InputOutput);
    assert_eq!(item.annotations.len(), 1);
    assert_eq!(item.annotations[0].name, "openapi.openedge.export");
    assert!(m.types.is_empty());
}

#[test]
fn internal_procedures_and_functions_are_routines() {
    let m = model(&[("src/acme/run.p", RUN)]);
    let item = program(&m, "src/acme/run.p");
    let names: Vec<_> = item.routines.iter().map(|r| r.name.as_str()).collect();
    assert_eq!(
        names,
        ["doIt", "inSuper", "mapped", "upward", "GetTicks", "total"]
    );

    let do_it = routine(item, "doIt");
    assert_eq!(do_it.kind, RoutineKind::Procedure);
    assert_eq!(do_it.access, Access::Private);
    assert_eq!(do_it.parameters.len(), 1);
    assert_eq!(do_it.annotations[0].name, "Tag");
    assert_eq!(at(&do_it.place), ("src/acme/run.p", 9, 11));

    // The `FORWARD` declaration gives what the definition leaves out.
    let total = routine(item, "total");
    assert_eq!(total.kind, RoutineKind::Function);
    assert_eq!(total.access, Access::Private);
    assert_eq!(total.extent.as_ref().and_then(|e| e.size), Some(3));
    assert_eq!(total.parameters[0].name, "qty");
    assert_eq!(at(&total.place), ("src/acme/run.p", 21, 10));

    assert_eq!(
        routine(item, "inSuper").declared_in.as_deref(),
        Some("SUPER")
    );
    assert_eq!(
        routine(item, "upward").declared_in.as_deref(),
        Some("SUPER")
    );
    let mapped = routine(item, "mapped");
    assert_eq!(mapped.maps_to.as_deref(), Some("other"));
    assert_eq!(mapped.declared_in.as_deref(), Some("hLib"));
}

#[test]
fn an_external_declaration_has_its_library_and_types() {
    let m = model(&[("src/acme/run.p", RUN)]);
    let ticks = routine(program(&m, "src/acme/run.p"), "GetTicks");
    let external = ticks
        .external
        .as_ref()
        .unwrap_or_else(|| panic!("external"));
    assert_eq!(external.library, "ticks.dll");
    assert_eq!(external.ordinal, Some(7));
    assert_eq!(ticks.parameters[0].mode, Mode::Return);
    let types: Vec<_> = ticks
        .parameters
        .iter()
        .filter_map(|p| p.ty.as_ref()?.data_type.as_deref())
        .collect();
    assert_eq!(types, ["LONG", "UNSIGNED-SHORT"]);
}

#[test]
fn shared_definitions_say_their_kind_and_scope() {
    let source = "\
DEFINE NEW SHARED VARIABLE gUser AS CHARACTER NO-UNDO.
DEFINE SHARED STREAM sLog.
DEFINE SHARED QUERY q FOR Item.
DEFINE NEW GLOBAL SHARED TEMP-TABLE ttG NO-UNDO FIELD a AS CHARACTER.
DEFINE SHARED BUFFER bItem FOR Item.
DEFINE VARIABLE plain AS INTEGER NO-UNDO.
";
    let m = model(&[("src/acme/w.w", source)]);
    assert_eq!(m.units[0].kind, UnitKind::Window);
    let shared = &program(&m, "src/acme/w.w").shared;
    let got: Vec<_> = shared
        .iter()
        .map(|s| (s.name.as_str(), s.kind, s.scope))
        .collect();
    assert_eq!(
        got,
        [
            ("gUser", SharedKind::Variable, SharedScope::New),
            ("sLog", SharedKind::Stream, SharedScope::Shared),
            ("q", SharedKind::Query, SharedScope::Shared),
            ("ttG", SharedKind::TempTable, SharedScope::NewGlobal),
            ("bItem", SharedKind::Buffer, SharedScope::Shared),
        ]
    );
    assert_eq!(
        shared[0].ty.as_ref().and_then(|t| t.data_type.as_deref()),
        Some("CHARACTER")
    );
    assert_eq!(shared[4].buffer_for.as_deref(), Some("Item"));
}

#[test]
fn an_if_around_an_internal_procedure_leaves_the_program_incomplete() {
    let source = "\
&IF OPSYS = \"UNIX\" &THEN
PROCEDURE doIt:
END PROCEDURE.
&ENDIF
";
    let m = model(&[("src/acme/a.p", source)]);
    let item = program(&m, "src/acme/a.p");
    assert!(!item.complete);
    assert_eq!(item.incomplete, [Reason::ConditionalMember]);
}

#[test]
fn an_if_around_a_local_variable_leaves_the_program_whole() {
    let source = "\
&IF OPSYS = \"UNIX\" &THEN
DEFINE VARIABLE d AS INTEGER NO-UNDO.
&ENDIF
PROCEDURE doIt:
    &IF OPSYS = \"UNIX\" &THEN
    MESSAGE \"x\".
    &ENDIF
END PROCEDURE.
";
    let m = model(&[("src/acme/a.p", source)]);
    let item = program(&m, "src/acme/a.p");
    assert!(item.complete, "{:?}", item.incomplete);
    assert!(routine(item, "doIt").complete);
}

#[test]
fn an_if_around_a_parameter_of_a_procedure_marks_the_procedure() {
    let written = "\
PROCEDURE doIt:
    &IF OPSYS = \"UNIX\" &THEN
    DEFINE INPUT PARAMETER p AS INTEGER NO-UNDO.
    &ENDIF
END PROCEDURE.
";
    let included = "PROCEDURE doIt:\n    {acme/params.i}\nEND PROCEDURE.\n";
    let params = "\
&IF OPSYS = \"UNIX\" &THEN
DEFINE INPUT PARAMETER p AS INTEGER NO-UNDO.
&ENDIF
";
    let m = model(&[
        ("src/acme/a.p", written),
        ("src/acme/b.p", included),
        ("src/acme/params.i", params),
    ]);
    for unit in ["src/acme/a.p", "src/acme/b.p"] {
        let do_it = routine(program(&m, unit), "doIt");
        assert_eq!(do_it.incomplete, [Reason::ConditionalMember], "{unit}");
    }
}

#[test]
fn an_include_that_is_not_found_in_a_procedure_marks_it() {
    let source = "PROCEDURE doIt:\n    {acme/gone.i}\nEND PROCEDURE.\n";
    let m = model(&[("src/acme/a.p", source)]);
    let item = program(&m, "src/acme/a.p");
    assert_eq!(routine(item, "doIt").incomplete, [Reason::IncludeNotRead]);
    assert!(item.complete, "nothing of the program itself is hidden");
}

#[test]
fn a_parameter_from_a_reference_is_marked() {
    let source = "\
&IF OPSYS = \"UNIX\" &THEN
&SCOPED-DEFINE kind INTEGER
&ENDIF
DEFINE INPUT PARAMETER p AS {&kind} NO-UNDO.
PROCEDURE doIt:
    DEFINE INPUT PARAMETER q AS {&kind} NO-UNDO.
END PROCEDURE.
";
    let m = model(&[("src/acme/a.p", source)]);
    let item = program(&m, "src/acme/a.p");
    assert_eq!(item.incomplete, [Reason::PreprocessorReference]);
    assert_eq!(
        routine(item, "doIt").incomplete,
        [Reason::PreprocessorReference]
    );
}

#[test]
fn an_if_around_a_program_parameter_or_a_shared_definition_marks_the_program() {
    let parameter = "\
&IF OPSYS = \"UNIX\" &THEN
DEFINE INPUT PARAMETER p AS INTEGER NO-UNDO.
&ENDIF
";
    let shared = "\
&IF OPSYS = \"UNIX\" &THEN
DEFINE SHARED VARIABLE v AS INTEGER NO-UNDO.
&ENDIF
";
    let m = model(&[("src/acme/a.p", parameter), ("src/acme/b.p", shared)]);
    for unit in ["src/acme/a.p", "src/acme/b.p"] {
        assert_eq!(
            program(&m, unit).incomplete,
            [Reason::ConditionalMember],
            "{unit}"
        );
    }
}
