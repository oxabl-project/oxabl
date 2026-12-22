//! CL006 `member-call-mismatch` and CL007 `unknown-member`: calls and member
//! names of built-in types, judged from the catalog only where it is whole.

use oxabl_lint::{member_call_mismatch, unknown_member};

use super::{Setup, lines, messages, run_with};

const DECLS: &str = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\n\
DEFINE VARIABLE oJson AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\n\
DEFINE VARIABLE oArr AS Progress.Json.ObjectModel.JsonArray NO-UNDO.\n\
DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
DEFINE VARIABLE oCls AS Progress.Lang.Class NO-UNDO.\n\
DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\n\
DEFINE VARIABLE oIn AS Progress.IO.InputStream NO-UNDO.\n\
DEFINE VARIABLE i64 AS INT64 NO-UNDO.\n\
DEFINE VARIABLE c AS CHARACTER NO-UNDO.\n\
DEFINE VARIABLE lc AS LONGCHAR NO-UNDO.\n";

/// The lines of `DECLS`.
const DECL_LINES: usize = 10;

fn source(rows: &str) -> String {
    format!("{DECLS}{rows}")
}

fn cl006(rows: &str, setup: &Setup) -> Vec<String> {
    let src = source(rows);
    messages(&run_with(member_call_mismatch::run, &src, setup))
        .into_iter()
        .map(String::from)
        .collect()
}

fn cl007(rows: &str, setup: &Setup) -> Vec<String> {
    let src = source(rows);
    messages(&run_with(unknown_member::run, &src, setup))
        .into_iter()
        .map(String::from)
        .collect()
}

fn no_index() -> Setup<'static> {
    Setup {
        no_index: true,
        ..Setup::default()
    }
}

fn fragment() -> Setup<'static> {
    Setup {
        fragment: true,
        ..Setup::default()
    }
}

#[test]
fn a_call_that_no_overload_takes_is_reported() {
    let rows = "MESSAGE oErr:GetMessage(1, 2).\n\
                MESSAGE oErr:GetMessage(\"1\").\n\
                MESSAGE oErr:GetMessage(oJson).\n\
                oErr:AddMessage(\"x\").\n\
                oErr = NEW Progress.Lang.AppError(\"a\", 1, 2).\n\
                oErr = NEW Progress.Lang.AppError(oJson).\n\
                MESSAGE oObj:Equals(1, 2).\n\
                MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(c, c).\n";
    for setup in [Setup::default(), no_index()] {
        assert_eq!(
            cl006(rows, &setup),
            [
                "no overload of `Progress.Lang.AppError:GetMessage` takes 2 arguments",
                "no overload of `Progress.Lang.AppError:GetMessage` takes arguments of these types: `CHARACTER`",
                "no overload of `Progress.Lang.AppError:GetMessage` takes arguments of these types: `Progress.Json.ObjectModel.JsonObject`",
                "no overload of `Progress.Lang.AppError:AddMessage` takes 1 argument",
                "no constructor of `Progress.Lang.AppError` takes 3 arguments",
                "no constructor of `Progress.Lang.AppError` takes arguments of these types: `Progress.Json.ObjectModel.JsonObject`",
                "no overload of `Progress.Lang.Object:Equals` takes 2 arguments",
                "no overload of `Progress.Profiler.MemoryProfiler:GetOutputFileName` takes 2 arguments",
            ]
        );
    }
    let src = source(rows);
    let found = run_with(member_call_mismatch::run, &src, &Setup::default());
    let first = DECL_LINES + 1;
    assert_eq!(
        lines(&src, &found),
        (first..first + 8).collect::<Vec<usize>>()
    );
    // The span is the whole call.
    let first = &found[0].span.span;
    assert_eq!(
        &src[first.start as usize..first.end as usize],
        "oErr:GetMessage(1, 2)"
    );
}

#[test]
fn a_constructor_parameter_that_is_a_class_is_read_when_the_file_names_the_class() {
    // `TestConfig(JsonObject)`: a class never converts to a class that it does not reach.
    let rows = "DEFINE VARIABLE oCfg AS OpenEdge.ABLUnit.Runner.TestConfig NO-UNDO.\n\
                oCfg = NEW OpenEdge.ABLUnit.Runner.TestConfig(oJson).\n\
                oCfg = NEW OpenEdge.ABLUnit.Runner.TestConfig(oObj).\n\
                oCfg = NEW OpenEdge.ABLUnit.Runner.TestConfig(oErr).\n\
                oCfg = NEW OpenEdge.ABLUnit.Runner.TestConfig(c).\n";
    for setup in [Setup::default(), no_index()] {
        assert_eq!(
            cl006(rows, &setup),
            [
                "no constructor of `OpenEdge.ABLUnit.Runner.TestConfig` takes arguments of these types: `Progress.Lang.Object`",
                "no constructor of `OpenEdge.ABLUnit.Runner.TestConfig` takes arguments of these types: `Progress.Lang.AppError`",
                "no constructor of `OpenEdge.ABLUnit.Runner.TestConfig` takes arguments of these types: `CHARACTER`",
            ]
        );
    }
    // A file with no symbol for `JsonObject` has no type to compare with: the parameter is
    // `Unknown`, which never rules out a constructor.
    let alone = "DEFINE VARIABLE oObj AS Progress.Lang.Object NO-UNDO.\n\
                 DEFINE VARIABLE oCfg AS OpenEdge.ABLUnit.Runner.TestConfig NO-UNDO.\n\
                 oCfg = NEW OpenEdge.ABLUnit.Runner.TestConfig(oObj).\n";
    let found = run_with(member_call_mismatch::run, alone, &Setup::default());
    assert!(found.is_empty(), "{:?}", messages(&found));
}

#[test]
fn a_constant_never_meets_an_output_parameter() {
    let rows = "MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(\"x\").\n\
                oIn:Read(\"x\", \"y\").\n\
                oIn:Read(\"x\", -1).\n";
    for setup in [Setup::default(), no_index()] {
        assert_eq!(
            cl006(rows, &setup),
            [
                "no overload of `Progress.Profiler.MemoryProfiler:GetOutputFileName` takes a constant as argument 1: the parameter is OUTPUT and wants a variable",
                "no overload of `Progress.IO.InputStream:Read` takes a constant as argument 2: the parameter is OUTPUT and wants a variable",
                "no overload of `Progress.IO.InputStream:Read` takes arguments of these types: `CHARACTER`, `INTEGER`",
            ]
        );
    }
    // A variable at the same position is what the parameter wants.
    let rows = "MESSAGE Progress.Profiler.MemoryProfiler:GetOutputFileName(c).\n\
                oIn:Read(\"x\", c).\n\
                oIn:Read(\"x\", lc).\n";
    assert!(cl006(rows, &Setup::default()).is_empty());
}

#[test]
fn a_call_some_overload_may_take_is_silent() {
    let rows = "MESSAGE oErr:GetMessage(1).\n\
                MESSAGE oErr:GetMessage(i64).\n\
                MESSAGE oErr:GetMessage(?).\n\
                MESSAGE oErr:GetMessage(1.5).\n\
                oErr = NEW Progress.Lang.AppError().\n\
                oErr = NEW Progress.Lang.AppError(\"a\").\n\
                oErr = NEW Progress.Lang.AppError(\"a\", 1).\n\
                oErr:AddMessage(\"x\", 1).\n\
                MESSAGE oJson:Add(\"k\", 1).\n\
                MESSAGE oJson:Add(\"k\", oArr).\n\
                MESSAGE oObj:Equals(oErr).\n\
                MESSAGE oErr:NumMessages().\n";
    assert!(cl006(rows, &Setup::default()).is_empty());
}

#[test]
fn a_set_with_static_and_instance_overloads_is_judged_by_the_count() {
    // `GetMessage` is an instance method, called through the type name: the compiler takes no
    // call of it, so the types of the arguments are not read, and the count still is.
    let rows = "MESSAGE Progress.Lang.AppError:GetMessage(\"1\").\n\
                MESSAGE Progress.Lang.AppError:GetMessage(1, 2).\n";
    assert_eq!(
        cl006(rows, &Setup::default()),
        ["no overload of `Progress.Lang.AppError:GetMessage` takes 2 arguments"]
    );
}

#[test]
fn a_type_the_catalog_does_not_have_whole_is_not_judged() {
    // `OpenEdge.Core.String` and `Progress.Lang.Class` have a row the catalog could not read, so
    // an overload may be missing: neither the count nor the types are judged.
    let rows = "MESSAGE oStr:ToString(1, 2).\n\
                MESSAGE OpenEdge.Core.String:IsNullOrEmpty(lc, 1).\n\
                MESSAGE oCls:Invoke(oObj, \"x\", 1, 2, 3, 4, 5, 6, 7, 8, 9).\n\
                oStr = NEW OpenEdge.Core.String(1, 2, 3).\n";
    assert!(cl006(rows, &Setup::default()).is_empty());
}

#[test]
fn facts_that_are_not_known_give_no_call_finding() {
    let rows = "MESSAGE oErr:GetMessage({missing-arg.i}).\n\
                MESSAGE oErr:GetMessage(1, {&extra}).\n";
    assert!(cl006(rows, &Setup::default()).is_empty());
    // An include analysed alone.
    assert!(cl006("MESSAGE oErr:GetMessage(1, 2).\n", &fragment()).is_empty());
}

#[test]
fn a_class_that_inherits_a_built_in_class_has_its_members_judged_and_not_its_calls() {
    let files = [(
        "/src/app/OrderError.cls",
        "CLASS app.OrderError INHERITS Progress.Lang.AppError:\nEND CLASS.\n",
    )];
    let rows = "DEFINE VARIABLE oOE AS app.OrderError NO-UNDO.\n\
                MESSAGE oOE:GetMessage(1, 2).\n\
                MESSAGE oOE:GetMesage(1).\n";
    let setup = Setup {
        files: &files,
        ..Setup::default()
    };
    assert!(cl006(rows, &setup).is_empty());
    assert_eq!(
        cl007(rows, &setup),
        ["class `app.OrderError` has no member `GetMesage`"]
    );
}

#[test]
fn a_super_or_this_object_receiver_is_not_judged_as_a_built_in_type() {
    let class: &str = "CLASS app.ErrorUser INHERITS Progress.Lang.AppError:\n\
                 CONSTRUCTOR PUBLIC ErrorUser():\n\
                 SUPER(1, 2, 3).\n\
                 END CONSTRUCTOR.\n\
                 CONSTRUCTOR PUBLIC ErrorUser(INPUT pcMsg AS CHARACTER):\n\
                 THIS-OBJECT(1, 2, 3).\n\
                 END CONSTRUCTOR.\n\
                 METHOD PUBLIC VOID Check():\n\
                 MESSAGE SUPER:GetMessage(1, 2).\n\
                 MESSAGE SUPER:GetMesage(1).\n\
                 MESSAGE THIS-OBJECT:GetMessage(1, 2).\n\
                 MESSAGE THIS-OBJECT:GetMesage(1).\n\
                 END METHOD.\n\
                 END CLASS.\n";
    // The control: a variable of the built-in type in the same class is judged.
    let control = class.replace(
        "END METHOD.\nEND CLASS.",
        "DEFINE VARIABLE oE AS Progress.Lang.AppError NO-UNDO.\n\
         MESSAGE oE:GetMessage(1, 2).\n\
         MESSAGE oE:GetMesage(1).\n\
         END METHOD.\nEND CLASS.",
    );
    // With no search path the chain of the class of the file is not read.
    let own = "class `app.ErrorUser` has no member `GetMesage`";
    for (setup, own) in [(Setup::default(), Some(own)), (no_index(), None)] {
        assert!(run_with(member_call_mismatch::run, class, &setup).is_empty());
        let judged = run_with(unknown_member::run, class, &setup);
        assert_eq!(messages(&judged), Vec::from_iter(own));
        let calls = run_with(member_call_mismatch::run, &control, &setup);
        assert_eq!(
            messages(&calls),
            ["no overload of `Progress.Lang.AppError:GetMessage` takes 2 arguments"]
        );
        let names = run_with(unknown_member::run, &control, &setup);
        let built_in = "built-in type `Progress.Lang.AppError` has no member `GetMesage`";
        assert_eq!(
            messages(&names),
            Vec::from_iter(own.into_iter().chain([built_in]))
        );
    }
}

#[test]
fn a_name_a_complete_built_in_type_does_not_have_is_reported() {
    let rows = "MESSAGE oErr:GetMesage(1).\n\
                MESSAGE oErr:CallStak.\n\
                MESSAGE oObj:Lookup(\"x\").\n\
                MESSAGE Progress.Json.ObjectModel.JsonDataType:Strings.\n\
                MESSAGE OpenEdge.Net.UriSchemeEnum:nosuch.\n";
    for setup in [Setup::default(), no_index()] {
        assert_eq!(
            cl007(rows, &setup),
            [
                "built-in type `Progress.Lang.AppError` has no member `GetMesage`",
                "built-in type `Progress.Lang.AppError` has no member `CallStak`",
                "built-in type `Progress.Lang.Object` has no member `Lookup`",
                "built-in type `Progress.Json.ObjectModel.JsonDataType` has no member `Strings`",
                "built-in type `OpenEdge.Net.UriSchemeEnum` has no member `nosuch`",
            ]
        );
    }
    let src = source(rows);
    let found = run_with(unknown_member::run, &src, &Setup::default());
    let first = &found[0].span.span;
    assert_eq!(&src[first.start as usize..first.end as usize], "GetMesage");
}

#[test]
fn a_name_the_type_has_is_silent() {
    let rows = "MESSAGE oErr:CallStack.\n\
                MESSAGE oErr:NumMessages().\n\
                MESSAGE oErr:GetMessage(1).\n\
                MESSAGE oErr:ToString().\n\
                MESSAGE oObj:Equals(oErr).\n\
                MESSAGE OpenEdge.Net.UriSchemeEnum:http.\n\
                MESSAGE OpenEdge.Net.UriSchemeEnum:GetValue().\n\
                MESSAGE OpenEdge.Net.UriSchemeEnum:GetEnum(\"x\").\n";
    assert!(cl007(rows, &Setup::default()).is_empty());
    // A name that the type has as another kind of member is a name it has: a method written with
    // no parentheses is no member that the type lacks. The names of the levels and of the tails
    // of the type are all read.
    let rows = "MESSAGE oErr:GetMessage.\n\
                MESSAGE oErr:ToString.\n\
                MESSAGE OpenEdge.Net.UriSchemeEnum:GetEnum.\n\
                MESSAGE OpenEdge.Core.IOModeEnum:SetFlag.\n";
    assert!(cl007(rows, &Setup::default()).is_empty());
}

#[test]
fn a_name_the_catalog_may_lack_is_silent() {
    let rows = "MESSAGE oCls:NoSuch().\n\
                MESSAGE oStr:NoSuch().\n\
                DEFINE VARIABLE oList AS Progress.Collections.List<OpenEdge.Core.String> NO-UNDO.\n\
                MESSAGE oList:NoSuch().\n";
    assert!(cl007(rows, &Setup::default()).is_empty());
    assert!(cl007("MESSAGE oErr:GetMesage(1).\n", &fragment()).is_empty());
}
