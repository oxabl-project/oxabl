//! Built-in members through `oxabl check` (steps 2 and 3 of `docs/design/builtin-classes-steps.md`):
//! the types of the members of a built-in class, the built-in levels of a user class, the members
//! of `Progress.Lang.Object` on every class and interface, `PROTECTED` access, and the pick among
//! overloads with the modes of the catalog. Each case shows the type of a member through the
//! `LINT0004` finding of an assignment, which writes the documented name of a type, and runs the
//! built binary over a temporary workspace. It uses the helpers of
//! `common/builtin_classes_ws.rs`.

use std::process::Command;

use crate::common::builtin_classes_ws::{
    CONFIG, CONFIG_NO_SOURCES, Workspace, assert_findings, assert_lint0004, assert_program, check,
    error_user_lint, finding, members_lint0004, members_program, mismatch,
};

// ---------------------------------------------------------------------------
// Members of a value of a built-in class
// ---------------------------------------------------------------------------

#[test]
fn built_in_member_types() {
    let ws = Workspace::new(Some(CONFIG));
    assert_program(&ws, "members.p", &members_program(), members_lint0004(true));
}

#[test]
fn built_in_member_types_with_no_search_path() {
    // The members of a built-in class come from the catalog: no index is needed. The rows of a
    // class of the workspace are silent, because the class is not read.
    let ws = Workspace::new(Some(CONFIG_NO_SOURCES));
    assert_program(
        &ws,
        "members.p",
        &members_program(),
        members_lint0004(false),
    );
}

// ---------------------------------------------------------------------------
// A class that inherits a built-in class
// ---------------------------------------------------------------------------

#[test]
fn a_user_class_that_inherits_a_built_in_class() {
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "order.p",
        "DEFINE VARIABLE oOE AS app.OrderError NO-UNDO.\n\
         DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
         DEFINE VARIABLE l AS LOGICAL NO-UNDO.\n\
         l = oOE:GetMessage(1).\n\
         l = oOE:NumMessages.\n\
         l = oOE:OrderNum.\n\
         l = oOE:Describe().\n\
         l = oOE:ToString().\n\
         l = oOE:Severity.\n\
         oObj = oOE.\n\
         MESSAGE oOE oObj l.\n",
        vec![
            finding(
                "l = oOE:GetMessage(1).",
                mismatch("CHARACTER", "LOGICAL"),
                "l",
            ),
            finding("l = oOE:NumMessages.", mismatch("INTEGER", "LOGICAL"), "l"),
            finding("l = oOE:OrderNum.", mismatch("INTEGER", "LOGICAL"), "l"),
            finding("l = oOE:Describe().", mismatch("CHARACTER", "LOGICAL"), "l"),
            finding("l = oOE:ToString().", mismatch("CHARACTER", "LOGICAL"), "l"),
            finding("l = oOE:Severity.", mismatch("INTEGER", "LOGICAL"), "l"),
        ],
    );
}

#[test]
fn a_class_that_inherits_a_built_in_class_types_its_own_calls() {
    // `app.ErrorUser` inherits `Progress.Lang.AppError`: the built-in members are found by
    // `THIS-OBJECT`, `SUPER` and a bare name, the catalog has its protected members, and the
    // one name that no level has is an undefined symbol, as in a class with no built-in
    // ancestor (no softening any more).
    let ws = Workspace::new(Some(CONFIG));
    let (lint0004, lint0001) = error_user_lint();
    let report = check(&ws, "app/ErrorUser.cls");
    assert_lint0004(&report, lint0004);
    assert_findings(&report, "LINT0001", lint0001);
}

#[test]
fn a_class_of_the_file_with_a_built_in_parent_types_its_members_with_no_search_path() {
    // A single-file run, as in the WASM client: the tail comes from the header.
    let ws = Workspace::new(Some(CONFIG_NO_SOURCES));
    let (lint0004, lint0001) = error_user_lint();
    let report = check(&ws, "app/ErrorUser.cls");
    assert_lint0004(&report, lint0004);
    assert_findings(&report, "LINT0001", lint0001);
}

#[test]
fn a_protected_member_is_reached_inside_a_subclass() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write(
        "app/MyArray.cls",
        "CLASS app.MyArray INHERITS OpenEdge.Core.Collections.Array:\n    \
         METHOD PUBLIC VOID Go():\n        \
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n        \
         c = Length.\n        \
         c = THIS-OBJECT:Length.\n        \
         c = Size.\n        \
         MESSAGE c.\n    \
         END METHOD.\nEND CLASS.\n",
    );
    let report = check(&ws, "app/MyArray.cls");
    let integer = |line: &str| finding(line, mismatch("INTEGER", "CHARACTER"), "c");
    assert_lint0004(
        &report,
        vec![
            integer("c = Length."),
            integer("c = THIS-OBJECT:Length."),
            integer("c = Size."),
        ],
    );
    // Through an instance of that class, from outside, `Length` is protected: no type, and
    // no undefined symbol.
    assert_program(
        &ws,
        "outside.p",
        "DEFINE VARIABLE oMy AS app.MyArray NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         c = oMy:Length.\n\
         c = oMy:Size.\n\
         MESSAGE oMy c.\n",
        vec![finding(
            "c = oMy:Size.",
            mismatch("INTEGER", "CHARACTER"),
            "c",
        )],
    );
}

#[test]
fn a_user_method_hides_a_built_in_candidate_with_the_same_parameter_types() {
    // `GetMessage(INTEGER)` of the class is the method that the call reaches: the nearer
    // declaration hides the one of `Progress.Lang.AppError`, which has another type. A
    // method with other parameters is a second overload, and the call picks the one that its
    // argument takes.
    let ws = Workspace::new(Some(CONFIG));
    ws.write(
        "app/Shadow.cls",
        "CLASS app.Shadow INHERITS Progress.Lang.AppError:\n    \
         METHOD PUBLIC INTEGER GetMessage(INPUT n AS INTEGER):\n        RETURN n.\n    END METHOD.\n    \
         METHOD PUBLIC DECIMAL GetMessage(INPUT n AS INTEGER, INPUT m AS INTEGER):\n        RETURN n.\n    END METHOD.\n\
         END CLASS.\n",
    );
    assert_program(
        &ws,
        "shadow.p",
        "DEFINE VARIABLE oS AS app.Shadow NO-UNDO.\n\
         DEFINE VARIABLE l AS LOGICAL NO-UNDO.\n\
         l = oS:GetMessage(1).\n\
         l = oS:GetMessage(1, 2).\n\
         MESSAGE oS l.\n",
        vec![
            finding("l = oS:GetMessage(1).", mismatch("INTEGER", "LOGICAL"), "l"),
            finding(
                "l = oS:GetMessage(1, 2).",
                mismatch("DECIMAL", "LOGICAL"),
                "l",
            ),
        ],
    );
}

// ---------------------------------------------------------------------------
// `Progress.Lang.Object` on every class and interface
// ---------------------------------------------------------------------------

#[test]
fn a_variable_of_an_interface_type_has_the_members_of_progress_lang_object() {
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "iface.p",
        "DEFINE VARIABLE oShape AS app.IShape NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE l AS LOGICAL NO-UNDO.\n\
         c = oShape:ToString().\n\
         l = oShape:ToString().\n\
         l = oShape:GetClass():TypeName.\n\
         l = oShape:Area().\n\
         MESSAGE oShape c l.\n",
        vec![
            finding(
                "l = oShape:ToString().",
                mismatch("CHARACTER", "LOGICAL"),
                "l",
            ),
            // `GetClass` is the method of `Progress.Lang.Object`, and the property of the class
            // that it returns keeps its type although that class is not whole.
            finding(
                "l = oShape:GetClass():TypeName.",
                mismatch("CHARACTER", "LOGICAL"),
                "l",
            ),
            finding("l = oShape:Area().", mismatch("DECIMAL", "LOGICAL"), "l"),
        ],
    );
}

#[test]
fn a_class_that_overrides_an_object_method_gives_no_finding_alone() {
    // `app.Named` overrides `ToString` with the type of the method of `Progress.Lang.Object`:
    // the override hides it, and nothing is reported on the class or on a call.
    let ws = Workspace::new(Some(CONFIG));
    let report = check(&ws, "app/Named.cls");
    assert_findings(&report, "LINT0004", vec![]);
    assert_findings(&report, "LINT0001", vec![]);
    assert_program(
        &ws,
        "named.p",
        "DEFINE VARIABLE oNamed AS app.Named NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         c = oNamed:ToString().\n\
         MESSAGE oNamed c.\n",
        vec![],
    );
}

// ---------------------------------------------------------------------------
// Enums
// ---------------------------------------------------------------------------

#[test]
fn a_user_enum_has_the_methods_of_progress_lang_enum() {
    let ws = Workspace::new(Some(CONFIG));
    ws.write(
        "app/Shade.cls",
        "ENUM app.Shade:\n    DEFINE ENUM Dark Light.\nEND ENUM.\n",
    );
    assert_program(
        &ws,
        "enum.p",
        "DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         c = app.Shade:Dark:GetValue().\n\
         c = app.Shade:Dark:ToString().\n\
         c = app.Shade:Dark.\n\
         MESSAGE c.\n",
        vec![
            finding(
                "c = app.Shade:Dark:GetValue().",
                mismatch("INT64", "CHARACTER"),
                "c",
            ),
            finding(
                "c = app.Shade:Dark.",
                mismatch("app.shade", "CHARACTER"),
                "c",
            ),
        ],
    );
}

// ---------------------------------------------------------------------------
// The arguments of a call
// ---------------------------------------------------------------------------

#[test]
fn an_argument_of_a_built_in_call_is_used_and_read() {
    // A variable that is only an argument of a built-in method is read: no unused variable and
    // no write-only finding.
    let ws = Workspace::new(Some(CONFIG));
    ws.write(
        "args.p",
        "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         n = 1.\n\
         c = oErr:GetMessage(n).\n\
         MESSAGE c.\n",
    );
    let report = check(&ws, "args.p");
    for code in ["LINT0002", "LINT0006"] {
        assert_eq!(report.span_texts(code), Vec::<String>::new(), "{code}");
    }
}

#[test]
fn signature_mismatch_reads_built_in_member_types() {
    // The member type is the one of the candidate that the arguments leave: the only
    // `GetCharacter` takes a `CHARACTER`, so an argument that cannot be one leaves no
    // candidate and gives the call no type.
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "pick.p",
        "DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
         DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
         DEFINE VARIABLE l AS LOGICAL NO-UNDO.\n\
         l = oJson:GetCharacter(\"a\").\n\
         l = oJson:GetCharacter(oObj).\n\
         l = oJson:GetCharacter(\"a\", 1, 2).\n\
         MESSAGE oJson oObj l.\n",
        vec![finding(
            "l = oJson:GetCharacter(\"a\").",
            mismatch("CHARACTER", "LOGICAL"),
            "l",
        )],
    );
}

// ---------------------------------------------------------------------------
// The pick among built-in overloads
// ---------------------------------------------------------------------------

#[test]
fn the_exact_fit_picks_among_built_in_overloads_with_the_modes_of_the_catalog() {
    // `StringStringMap:Put` has four overloads: `CHARACTER Put(INPUT CHARACTER, INPUT
    // CHARACTER)`, `LONGCHAR Put(INPUT CHARACTER, INPUT LONGCHAR)` and two that take classes.
    // The catalog gives each parameter its mode, so the candidate with the exact fit is picked
    // (rule 3) and the two class candidates are out (a class never takes a `CHARACTER`).
    // With modes that are not known, both fits would be `Maybe` and the call would be `Unknown`.
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "put.p",
        "DEFINE VARIABLE oMap AS OpenEdge.Core.Collections.StringStringMap NO-UNDO.\n\
         DEFINE VARIABLE c1 AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE c2 AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n\
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE d AS DATE NO-UNDO.\n\
         d = oMap:Put(c1, c2).\n\
         d = oMap:Put(c1, lc).\n\
         d = oMap:Put(c1, ?).\n\
         d = oMap:Put(n, c2).\n\
         d = oMap:Put(c1).\n\
         MESSAGE oMap c1 c2 lc n d.\n",
        // `Put(c1, lc)`: the first overload takes the `LONGCHAR` only as a narrowing (`Maybe`),
        // so an exact fit has a `Maybe` beside it and nothing is picked. `Put(c1, ?)`: both
        // fit. `Put(n, c2)` and `Put(c1)`: no candidate has such parameters.
        vec![finding(
            "d = oMap:Put(c1, c2).",
            mismatch("CHARACTER", "DATE"),
            "d",
        )],
    );
}

#[test]
fn built_in_candidates_that_agree_on_the_return_type_give_the_call_that_type() {
    // Rule 5 of `class-members.md`, "The pick": `JsonObject:Write` has four overloads with two
    // parameters and `JsonObject:Add` many with two, and all return `LOGICAL`. The argument
    // `?` fits every one of them as a `Maybe`, and the call still has the type.
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "agree.p",
        "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
         DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n\
         DEFINE VARIABLE d AS DATE NO-UNDO.\n\
         d = oErr:GetMessage(1).\n\
         d = oJson:Write(lc, TRUE).\n\
         d = oJson:Add(\"a\", ?).\n\
         MESSAGE oErr oJson lc d.\n",
        vec![
            finding(
                "d = oErr:GetMessage(1).",
                mismatch("CHARACTER", "DATE"),
                "d",
            ),
            finding(
                "d = oJson:Write(lc, TRUE).",
                mismatch("LOGICAL", "DATE"),
                "d",
            ),
            finding("d = oJson:Add(\"a\", ?).", mismatch("LOGICAL", "DATE"), "d"),
        ],
    );
}

#[test]
fn a_call_that_no_built_in_overload_takes_has_no_type_although_every_overload_returns_one() {
    // Every overload of `JsonObject:Add` returns `LOGICAL`, so a call that one of them takes is
    // `LOGICAL`. A call that none of them takes, by the type of an argument or by the count, is
    // `Unknown`: rules 1 and 2 leave no candidate, and no finding follows.
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "none_left.p",
        "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
         DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
         DEFINE VARIABLE d AS DATE NO-UNDO.\n\
         d = oJson:Add(\"a\", 1).\n\
         d = oJson:Add(\"a\", oErr).\n\
         d = oJson:Add(\"a\").\n\
         MESSAGE oErr oJson d.\n",
        vec![finding(
            "d = oJson:Add(\"a\", 1).",
            mismatch("LOGICAL", "DATE"),
            "d",
        )],
    );
}

#[test]
fn two_arrays_never_convert_when_their_elements_never_convert() {
    // `JsonSerializer:Serialize(Progress.Lang.Object)` returns a `JsonObject`, and
    // `Serialize(Progress.Lang.Object EXTENT)` a `JsonArray`. An array of `CHARACTER` never
    // converts to an array of a class (whatever its extent), and not to a class either, so no
    // candidate is left and the call has no type. A class value fits the first one only.
    let ws = Workspace::new(Some(CONFIG));
    assert_program(
        &ws,
        "serialize.p",
        "DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
         DEFINE VARIABLE cFixed AS CHARACTER EXTENT 2 NO-UNDO.\n\
         DEFINE VARIABLE cFlex AS CHARACTER EXTENT NO-UNDO.\n\
         DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE d AS DATE NO-UNDO.\n\
         d = OpenEdge.Core.Json.JsonSerializer:Serialize(oObj).\n\
         d = OpenEdge.Core.Json.JsonSerializer:Serialize(cFixed).\n\
         d = OpenEdge.Core.Json.JsonSerializer:Serialize(cFlex).\n\
         d = OpenEdge.Core.Json.JsonSerializer:Serialize(c).\n\
         MESSAGE oObj cFixed[1] cFlex[1] c d.\n",
        vec![finding(
            "d = OpenEdge.Core.Json.JsonSerializer:Serialize(oObj).",
            mismatch("Progress.Json.ObjectModel.JsonObject", "DATE"),
            "d",
        )],
    );
}

// ---------------------------------------------------------------------------
// The cost: a name is hashed once for the file
// ---------------------------------------------------------------------------

/// The names that `oxabl check` of `source` hashes for the catalog, as a test build counts them
/// (`oxabl_common::test_tally`). The count has no file name, so each case checks one file.
fn name_hashes(source: &str) -> usize {
    let ws = Workspace::new(Some(CONFIG_NO_SOURCES));
    ws.write("x.p", source);
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(&ws.root)
        .env("OXABL_TEST_TALLY", "1")
        .args(["check", "--no-format", "-j", "1", "x.p"])
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.code().is_some_and(|code| code <= 1),
        "oxabl check failed: {:?}\nstderr:\n{stderr}",
        out.status
    );
    stderr
        .lines()
        .filter_map(|line| line.strip_prefix("oxabl-test: tally builtin.name-hash "))
        .map(|line| line.split(' ').next().unwrap().parse::<usize>().unwrap())
        .sum()
}

#[test]
fn a_member_name_is_hashed_once_for_the_file_whatever_the_number_of_its_uses() {
    // Five names that the type does not have, six uses of each: the walk looks each use up,
    // and a hash of the name is made at the first use only.
    let mut source = String::from(
        "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\nDEFINE VARIABLE l AS LOGICAL NO-UNDO.\n",
    );
    for name in ["Alpha", "Beta", "Gamma", "Delta", "Epsilon"] {
        for _ in 0..6 {
            source.push_str(&format!("l = oErr:{name}.\n"));
        }
    }
    source.push_str("MESSAGE oErr l.\n");
    assert_eq!(name_hashes(&source), 5);
}

#[test]
fn a_name_that_no_object_row_can_have_is_not_hashed_in_a_class_with_no_built_in_level() {
    // The members of `Progress.Lang.Object` are read for a name that may be one of them only.
    let source = "CLASS app.Plain:\n    METHOD PUBLIC VOID Go():\n        \
         DEFINE VARIABLE n AS INTEGER NO-UNDO.\n        n = LENGTH(\"x\").\n        MESSAGE n.\n    \
         END METHOD.\nEND CLASS.\n";
    assert_eq!(name_hashes(source), 0);
}
