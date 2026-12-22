//! The opt-in rules `CL006` and `CL007` on built-in classes through `oxabl check`: a call that no
//! overload takes and a member that the class does not have. Step 5 of
//! `docs/design/builtin-classes-steps.md`. It uses the helpers of
//! `common/builtin_classes_ws.rs`.

use crate::common::builtin_classes_ws::{
    CONFIG, CONFIG_NO_SOURCES_STRICT, CONFIG_STRICT, Workspace, assert_findings, calls_findings,
    calls_program, check, finding, no_member, no_overload_count, no_overload_mode,
    no_overload_types,
};

#[test]
fn calls_that_no_overload_takes_and_unknown_members() {
    let ws = Workspace::new(Some(CONFIG_STRICT));
    ws.write("calls.p", &calls_program(true));
    let report = check(&ws, "calls.p");
    let (cl006, cl007) = calls_findings(true);
    assert_findings(&report, "CL006", cl006);
    assert_findings(&report, "CL007", cl007);
}

#[test]
fn the_member_rules_are_off_by_default() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write("calls.p", &calls_program(true));
    let report = check(&ws, "calls.p");
    assert_findings(&report, "CL006", vec![]);
    assert_findings(&report, "CL007", vec![]);
}

#[test]
fn the_member_rules_need_no_search_path() {
    // The catalog is in the binary: no index is read. The rows of a class of the workspace are
    // left out, because the class is not read.
    let ws = Workspace::new(Some(CONFIG_NO_SOURCES_STRICT));
    ws.write("calls.p", &calls_program(false));
    let report = check(&ws, "calls.p");
    let (cl006, cl007) = calls_findings(false);
    assert_findings(&report, "CL006", cl006);
    assert_findings(&report, "CL007", cl007);
}

#[test]
fn a_super_receiver_is_not_judged_by_the_member_rules() {
    // `app.ErrorUser` inherits `Progress.Lang.AppError`: the receivers `SUPER` and `THIS-OBJECT`
    // are a class of the workspace, and a bare name is no receiver.
    let ws = Workspace::new(Some(CONFIG_STRICT));
    let report = check(&ws, "app/ErrorUser.cls");
    assert_findings(&report, "CL006", vec![]);
    assert_findings(&report, "CL007", vec![]);
    // `CL006` does not judge the same wrong calls either, and judges a variable of the built-in
    // type in the same class. `CL007` reads the chain of the class of the file for
    // `THIS-OBJECT`; `SUPER` is not judged.
    ws.write(
        "app/WrongUser.cls",
        "CLASS app.WrongUser INHERITS Progress.Lang.AppError:\n\
         \x20   CONSTRUCTOR PUBLIC WrongUser():\n\
         \x20       SUPER(1, 2, 3).\n\
         \x20   END CONSTRUCTOR.\n\
         \x20   METHOD PUBLIC VOID Check():\n\
         \x20       DEFINE VARIABLE oE AS Progress.Lang.AppError NO-UNDO.\n\
         \x20       MESSAGE SUPER:GetMessage(1, 2).\n\
         \x20       MESSAGE SUPER:GetMesage(1).\n\
         \x20       MESSAGE THIS-OBJECT:GetMessage(1, 2).\n\
         \x20       MESSAGE THIS-OBJECT:GetMesage(1).\n\
         \x20       MESSAGE GetMessage(1, 2).\n\
         \x20       MESSAGE oE:GetMessage(1, 2).\n\
         \x20       MESSAGE oE:GetMesage(1).\n\
         \x20   END METHOD.\n\
         END CLASS.\n",
    );
    let report = check(&ws, "app/WrongUser.cls");
    assert_findings(
        &report,
        "CL006",
        vec![finding(
            "MESSAGE oE:GetMessage(1, 2).",
            no_overload_count("Progress.Lang.AppError", "GetMessage", 2),
            "oE:GetMessage(1, 2)",
        )],
    );
    assert_findings(
        &report,
        "CL007",
        vec![
            finding(
                "MESSAGE THIS-OBJECT:GetMesage(1).",
                "class `app.WrongUser` has no member `GetMesage`".to_string(),
                "GetMesage",
            ),
            finding(
                "MESSAGE oE:GetMesage(1).",
                no_member("Progress.Lang.AppError", "GetMesage"),
                "GetMesage",
            ),
        ],
    );
}

#[test]
fn a_constant_at_an_output_position_is_a_mode_misfit() {
    // `GetOutputFileName(OUTPUT CHARACTER)` is static; `Read(INPUT CHARACTER, OUTPUT CHARACTER)`
    // and `Read(INPUT CHARACTER, OUTPUT LONGCHAR)` are the two overloads of an instance method.
    // A variable is what an `OUTPUT` parameter takes, a constant is not.
    let profiler = "Progress.Profiler.MemoryProfiler";
    let stream = "Progress.IO.InputStream";
    let ws = Workspace::new(Some(CONFIG_STRICT));
    ws.write(
        "modes.p",
        "DEFINE VARIABLE oIn AS Progress.IO.InputStream NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n\
         DEFINE VARIABLE i AS INTEGER NO-UNDO.\n\
         MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(\"f\").\n\
         MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(c).\n\
         oIn:Read(\"f\", \"x\").\n\
         oIn:Read(\"f\", 0).\n\
         oIn:Read(\"f\", -5).\n\
         oIn:Read(\"f\", c).\n\
         oIn:Read(\"f\", lc).\n\
         oIn:Read(\"f\", i).\n\
         oIn:Read(c, c).\n",
    );
    let report = check(&ws, "modes.p");
    assert_findings(
        &report,
        "CL006",
        vec![
            finding(
                "MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(\"f\").",
                no_overload_mode(profiler, "GetOutputFileName", 1, "OUTPUT"),
                "Progress.Profiler.MemoryProfiler:GetOutputFileName(\"f\")",
            ),
            finding(
                "oIn:Read(\"f\", \"x\").",
                no_overload_mode(stream, "Read", 2, "OUTPUT"),
                "oIn:Read(\"f\", \"x\")",
            ),
            // An `INTEGER` never converts to a character parameter, whatever its mode: the types
            // rule out both overloads, so the message is the one of the types.
            finding(
                "oIn:Read(\"f\", 0).",
                no_overload_types(stream, "Read", &["CHARACTER", "INTEGER"]),
                "oIn:Read(\"f\", 0)",
            ),
            finding(
                "oIn:Read(\"f\", -5).",
                no_overload_types(stream, "Read", &["CHARACTER", "INTEGER"]),
                "oIn:Read(\"f\", -5)",
            ),
            finding(
                "oIn:Read(\"f\", i).",
                no_overload_types(stream, "Read", &["CHARACTER", "INTEGER"]),
                "oIn:Read(\"f\", i)",
            ),
        ],
    );
}

#[test]
fn a_type_that_is_not_complete_is_not_judged() {
    // `OpenEdge.Core.String` and `Progress.Lang.Class` have a row that the catalog could not
    // read, so an overload or a member may be missing. A complete type in the same file is
    // judged.
    let ws = Workspace::new(Some(CONFIG_STRICT));
    ws.write(
        "partial.p",
        "DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\n\
         DEFINE VARIABLE oCls AS Progress.Lang.Class NO-UNDO.\n\
         DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         MESSAGE oStr:ToString(1, 2).\n\
         MESSAGE oStr:NoSuchMember.\n\
         MESSAGE oCls:NoSuchMember().\n\
         MESSAGE OpenEdge.Core.String:NoSuchMember().\n\
         oStr = NEW OpenEdge.Core.String(1, 2, 3, 4).\n\
         MESSAGE oErr:GetMessage(1, 2).\n\
         MESSAGE oErr:NoSuchMember.\n",
    );
    let report = check(&ws, "partial.p");
    assert_findings(
        &report,
        "CL006",
        vec![finding(
            "MESSAGE oErr:GetMessage(1, 2).",
            no_overload_count("Progress.Lang.AppError", "GetMessage", 2),
            "oErr:GetMessage(1, 2)",
        )],
    );
    assert_findings(
        &report,
        "CL007",
        vec![finding(
            "MESSAGE oErr:NoSuchMember.",
            no_member("Progress.Lang.AppError", "NoSuchMember"),
            "NoSuchMember",
        )],
    );
}

#[test]
fn a_call_in_an_include_analysed_alone_is_not_judged() {
    // An include checked alone is a fragment: its includer may declare what it uses.
    let text = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
                MESSAGE oErr:GetMessage(1, 2).\n\
                MESSAGE oErr:GetMesage(1).\n";
    let ws = Workspace::new(Some(CONFIG_STRICT));
    ws.write("whole.p", text);
    ws.write("frag.i", text);
    let whole = check(&ws, "whole.p");
    assert_findings(
        &whole,
        "CL006",
        vec![finding(
            "MESSAGE oErr:GetMessage(1, 2).",
            no_overload_count("Progress.Lang.AppError", "GetMessage", 2),
            "oErr:GetMessage(1, 2)",
        )],
    );
    assert_findings(
        &whole,
        "CL007",
        vec![finding(
            "MESSAGE oErr:GetMesage(1).",
            no_member("Progress.Lang.AppError", "GetMesage"),
            "GetMesage",
        )],
    );
    let alone = check(&ws, "frag.i");
    assert_findings(&alone, "CL006", vec![]);
    assert_findings(&alone, "CL007", vec![]);
}

#[test]
fn a_newer_openedge_than_the_catalog_silences_the_member_rules() {
    const PROGRAM: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
        MESSAGE oErr:GetMessage().\n\
        MESSAGE oErr:GetMesage(1).\n";
    for (proversion, judged) in [
        (None, true),
        (Some("11.7"), true),
        (Some("12.8"), true),
        (Some("12.8.9"), true),
        (Some("12.9"), false),
        (Some("13.0"), false),
    ] {
        let config = match proversion {
            Some(version) => {
                format!("{CONFIG_STRICT}[workspace.preprocessor]\nproversion = \"{version}\"\n")
            }
            None => CONFIG_STRICT.to_string(),
        };
        let ws = Workspace::new(Some(&config));
        ws.write("calls.p", PROGRAM);
        let report = check(&ws, "calls.p");
        let cl006 = judged.then(|| {
            finding(
                "MESSAGE oErr:GetMessage().",
                no_overload_count("Progress.Lang.AppError", "GetMessage", 0),
                "oErr:GetMessage()",
            )
        });
        let cl007 = judged.then(|| {
            finding(
                "MESSAGE oErr:GetMesage(1).",
                no_member("Progress.Lang.AppError", "GetMesage"),
                "GetMesage",
            )
        });
        assert_findings(&report, "CL006", cl006.into_iter().collect());
        assert_findings(&report, "CL007", cl007.into_iter().collect());
    }
}
