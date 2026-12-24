//! The static call graph: what each call of a file calls, resolution over the
//! search path through the run index, and the components of the graph.

use std::path::{Path, PathBuf};

use oxabl_index::BatchIndex;
use oxabl_index::calls::{
    CallGraph, CallKind, CallTarget, Callee, FileCalls, ProgramAnswer, UnknownCall, resolve_program,
};
use oxabl_parser::Parser;
use oxabl_workspace::InMemoryFileSystem;

fn calls(source: &str) -> FileCalls {
    let tokens = oxabl_lexer::tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    FileCalls::extract(program.statements, &program.pools, source, &tokens)
}

/// The calls of a source that the parser reads with errors: the facts of the
/// tokens do not depend on the tree.
fn calls_recovered(source: &str) -> FileCalls {
    let tokens = oxabl_lexer::tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    FileCalls::extract(program.statements, &program.pools, source, &tokens)
}

fn targets(source: &str) -> Vec<(CallKind, CallTarget)> {
    calls(source)
        .sites
        .into_iter()
        .map(|s| (s.kind, s.target))
        .collect()
}

fn unknown(name: Option<&str>, reason: UnknownCall) -> CallTarget {
    CallTarget::Unknown {
        name: name.map(str::to_string),
        reason,
    }
}

#[test]
fn run_targets_are_internal_external_or_unknown() {
    let src = "\
PROCEDURE inner:
END PROCEDURE.
PROCEDURE viaSuper IN SUPER.
PROCEDURE lib EXTERNAL \"lib.so\":
END PROCEDURE.
RUN inner.
RUN INNER IN THIS-PROCEDURE.
RUN other.p.
RUN viaSuper.
RUN lib.
RUN SUPER.
RUN VALUE(\"x.p\").
RUN far.p ASYNCHRONOUS.
";
    assert_eq!(
        targets(src),
        [
            (CallKind::Run, CallTarget::Procedure("inner".into())),
            (CallKind::Run, CallTarget::Procedure("INNER".into())),
            (CallKind::Run, CallTarget::Program("other.p".into())),
            (CallKind::Run, unknown(Some("viaSuper"), UnknownCall::Super)),
            (CallKind::Run, CallTarget::Library("lib".into())),
            (CallKind::Run, unknown(None, UnknownCall::Super)),
            (CallKind::Run, unknown(None, UnknownCall::Dynamic)),
            (CallKind::Remote, CallTarget::Program("far.p".into())),
        ]
    );
}

#[test]
fn the_first_prototype_of_a_name_says_where_it_is_delegated() {
    let src = "\
PROCEDURE away IN SUPER.
PROCEDURE AWAY IN h.
RUN Away.
";
    assert_eq!(
        targets(src),
        [(CallKind::Run, unknown(Some("Away"), UnknownCall::Super))]
    );
}

#[test]
fn a_handle_set_only_by_one_persistent_run_names_its_program() {
    let src = "\
DEFINE VARIABLE hLib AS HANDLE NO-UNDO.
DEFINE VARIABLE hOther AS HANDLE NO-UNDO.
DEFINE VARIABLE hTwo AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET hLib.
RUN a.p PERSISTENT SET hTwo.
RUN b.p PERSISTENT SET hTwo.
hOther = SESSION:FIRST-PROCEDURE.
RUN go IN hLib.
RUN go IN hOther.
RUN go IN hTwo.
";
    let t = targets(src);
    assert_eq!(
        t[0],
        (CallKind::Persistent, CallTarget::Program("lib.p".into()))
    );
    assert_eq!(
        t[3].1,
        CallTarget::InProgram {
            program: "lib.p".into(),
            procedure: "go".into()
        }
    );
    assert_eq!(t[4].1, unknown(Some("go"), UnknownCall::Handle));
    assert_eq!(t[5].1, unknown(Some("go"), UnknownCall::Handle));
}

#[test]
fn a_handle_that_another_program_or_a_computed_run_can_set_is_unknown() {
    for define in ["SHARED", "NEW SHARED", "NEW GLOBAL SHARED"] {
        let src = format!(
            "DEFINE {define} VARIABLE h AS HANDLE NO-UNDO.\n\
             RUN lib.p PERSISTENT SET h.\n\
             RUN go IN h.\n"
        );
        assert_eq!(
            targets(&src)[1].1,
            unknown(Some("go"), UnknownCall::Handle),
            "{define}"
        );
    }
    let src = "\
DEFINE VARIABLE h AS HANDLE NO-UNDO.
DEFINE VARIABLE c AS CHARACTER NO-UNDO.
RUN lib.p PERSISTENT SET h.
RUN VALUE(c) PERSISTENT SET h.
RUN go IN h.
";
    assert_eq!(targets(src)[2].1, unknown(Some("go"), UnknownCall::Handle));
}

#[test]
fn the_routines_of_a_file_are_listed_as_written() {
    let src = "\
FUNCTION noBody RETURNS INTEGER ():
END FUNCTION.
FUNCTION away RETURNS INTEGER () IN SUPER.
PROCEDURE Inner:
    RETURN.
END PROCEDURE.
PROCEDURE viaSuper IN SUPER.
";
    let calls = calls(src);
    assert_eq!(calls.functions, ["noBody"]);
    assert_eq!(calls.procedures, ["Inner"]);
}

#[test]
fn an_output_argument_or_a_parameter_makes_a_handle_unknown() {
    let src = "\
DEFINE INPUT PARAMETER hIn AS HANDLE NO-UNDO.
DEFINE VARIABLE h AS HANDLE NO-UNDO.
RUN lib.p PERSISTENT SET h.
RUN getHandle.p (OUTPUT h).
RUN lib.p PERSISTENT SET hIn.
RUN go IN h.
RUN go IN hIn.
";
    let t = targets(src);
    assert_eq!(t[3].1, unknown(Some("go"), UnknownCall::Handle));
    assert_eq!(t[4].1, unknown(Some("go"), UnknownCall::Handle));
}

#[test]
fn function_calls_and_dynamic_calls() {
    let src = "\
DEFINE VARIABLE x AS INTEGER NO-UNDO.
DEFINE VARIABLE h AS HANDLE NO-UNDO.
FUNCTION addOne RETURNS INTEGER (INPUT i AS INTEGER) FORWARD.
FUNCTION far RETURNS INTEGER (INPUT i AS INTEGER) IN h.
FUNCTION upper1 RETURNS INTEGER (INPUT i AS INTEGER) IN SUPER.
x = addOne(1) + far(2) + upper1(3).
x = DYNAMIC-FUNCTION(\"addOne\", 1).
PUBLISH \"changed\".
FUNCTION addOne RETURNS INTEGER (INPUT i AS INTEGER):
    RETURN i + 1.
END FUNCTION.
";
    assert_eq!(
        targets(src),
        [
            (CallKind::Call, CallTarget::Function("addOne".into())),
            (CallKind::Call, unknown(Some("far"), UnknownCall::Handle)),
            (CallKind::Call, unknown(Some("upper1"), UnknownCall::Super)),
            (CallKind::Call, unknown(None, UnknownCall::Dynamic)),
            (CallKind::Publish, unknown(None, UnknownCall::Event)),
        ]
    );
}

#[test]
fn a_parameter_and_a_field_are_handles_when_their_type_is_one() {
    let src = "\
DEFINE TEMP-TABLE tt NO-UNDO FIELD hField AS HANDLE FIELD oField AS Progress.Lang.Object.
DEFINE INPUT PARAMETER hIn AS HANDLE NO-UNDO.
DEFINE INPUT PARAMETER oIn AS Progress.Lang.Object NO-UNDO.
DEFINE INPUT PARAMETER TABLE-HANDLE hTable.
hIn:Go().
oIn:ToString().
hTable:Go().
tt.hField:Go().
tt.oField:Equals(?).
";
    assert_eq!(
        targets(src),
        [
            (
                CallKind::Call,
                unknown(Some("ToString"), UnknownCall::Method)
            ),
            (CallKind::Call, unknown(Some("Equals"), UnknownCall::Method)),
        ]
    );
}

#[test]
fn a_method_that_the_class_does_not_declare_is_no_method_of_the_file() {
    let src = "\
CLASS demo.Thing:
    METHOD PUBLIC VOID Go():
        THIS-OBJECT:Inherited().
        Inherited().
    END METHOD.
END CLASS.
";
    assert_eq!(
        targets(src),
        [(
            CallKind::Call,
            unknown(Some("Inherited"), UnknownCall::Method)
        )]
    );
}

#[test]
fn methods_of_handles_are_built_in_and_of_objects_unknown() {
    let src = "\
CLASS demo.Thing:
    DEFINE VARIABLE hq AS HANDLE NO-UNDO.
    DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.
    METHOD PUBLIC VOID Go():
        hq:QUERY-OPEN().
        hq:GET-BUFFER-HANDLE(1):BUFFER-FIELD(\"f\"):BUFFER-VALUE().
        ERROR-STATUS:GET-MESSAGE(1).
        BUFFER Customer:HANDLE:BUFFER-RELEASE().
        o:ToString().
        THIS-OBJECT:Helper().
        Helper().
    END METHOD.
    METHOD PRIVATE VOID Helper():
    END METHOD.
END CLASS.
";
    assert_eq!(
        targets(src),
        [
            (
                CallKind::Call,
                unknown(Some("ToString"), UnknownCall::Method)
            ),
            (CallKind::Call, CallTarget::Method("Helper".into())),
            (CallKind::Call, CallTarget::Method("Helper".into())),
        ]
    );
}

#[test]
fn programs_resolve_over_the_search_path_through_the_run_index() {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/src/lib.p"), "MESSAGE 1.");
    fs.insert(PathBuf::from("/src/broken.p"), "DEFINE VARIABLE.");
    let paths = vec![PathBuf::from("/src")];
    let index = BatchIndex::new(&fs, &paths);
    let ProgramAnswer::Found(id) = resolve_program(&index, "lib.p") else {
        panic!("lib.p is on the path");
    };
    assert_eq!(index.indexed_path(id), Some(PathBuf::from("/src/lib.p")));
    assert_eq!(
        resolve_program(&index, "missing.p"),
        ProgramAnswer::Unknown(UnknownCall::NotFound)
    );
    assert_eq!(
        resolve_program(&index, "broken.p"),
        ProgramAnswer::Unknown(UnknownCall::Unusable)
    );
}

#[test]
fn components_come_callees_first() {
    // 0 -> 1 -> 2 -> 1 (a cycle of 1 and 2), 0 -> 3, 3 -> unknown.
    let mut g = CallGraph::new(4);
    g.add(0, Callee::Node(1));
    g.add(1, Callee::Node(2));
    g.add(2, Callee::Node(1));
    g.add(0, Callee::Node(3));
    g.add(3, Callee::Unknown(UnknownCall::Dynamic));
    g.add(0, Callee::Node(1));
    assert_eq!(g.callees(0), [Callee::Node(1), Callee::Node(3)]);
    let comps = g.components();
    let pos = |n: u32| comps.iter().position(|c| c.contains(&n)).unwrap();
    assert_eq!(comps[pos(1)], [1, 2]);
    assert!(pos(1) < pos(0) && pos(3) < pos(0));
    assert_eq!(comps.len(), 3);
}

#[test]
fn dynamic_calls_are_read_by_kind() {
    let dynamic = |src: &str| calls(src).dynamic;
    // `SUPER` in a class calls a superclass, which runs no procedure.
    let child = "CLASS a.Child INHERITS a.Base:\n  CONSTRUCTOR Child():\n    SUPER().\n  \
                 END CONSTRUCTOR.\nEND CLASS.\n";
    assert!(!dynamic(child).unfollowed_any);
    assert!(dynamic("PROCEDURE p:\nEND PROCEDURE.\nRUN p.\nRUN a.p.\n").is_empty());
    // A call through a handle or a super procedure is no fact of this kind:
    // it can reach only a routine.
    assert!(dynamic("RUN doWork IN h.\nRUN SUPER.\nRUN VALUE(c) IN h.\n").run_value);
    let handled = dynamic("RUN doWork IN h.\nRUN SUPER.\n");
    assert!(!handled.run_value && !handled.dynamic_function && !handled.dynamic_invoke);
    // The names of such calls are kept for a rename, which refuses on them.
    assert!(handled.unfollowed_names("DOWORK") && handled.unfollowed_any);
    let named = dynamic("RUN doWork IN h.\n");
    assert!(named.unfollowed_names("dowork") && !named.unfollowed_names("other"));
    assert!(!named.unfollowed_any);
    assert!(dynamic("MESSAGE DYNAMIC-FUNCTION(c).\n").dynamic_function);
    assert!(!dynamic("RUN doWork.\n").unfollowed_names("doWork"));

    // A persistent trigger can run a program by a computed name.
    let trigger = dynamic("DEFINE BUTTON b.\nON CHOOSE OF b PERSISTENT RUN VALUE(c).\n");
    assert!(trigger.run_value && !trigger.dynamic_new);
    assert!(dynamic("DEFINE BUTTON b.\nON CHOOSE OF b PERSISTENT RUN helper.\n").is_empty());

    // A static name in a trigger is a call, as a `RUN` is, with its handle.
    let site = |src: &str| targets(&format!("DEFINE BUTTON b.\n{src}\n"));
    assert_eq!(
        site("ON CHOOSE OF b PERSISTENT RUN lib/p.p."),
        vec![(CallKind::Persistent, CallTarget::Program("lib/p.p".into()))]
    );
    assert_eq!(
        site("ON CHOOSE OF b PERSISTENT RUN go IN h."),
        vec![(
            CallKind::Persistent,
            unknown(Some("go"), UnknownCall::Handle)
        )]
    );

    // A `RUN` of r-code names the stem of a program that it can run.
    let rcode = dynamic(
        "RUN dir/Prog.R.\nRUN w.r PERSISTENT SET h.\nRUN go IN h.\nRUN a.p.\n\
         DEFINE BUTTON b.\nON CHOOSE OF b PERSISTENT RUN t.r.\n",
    );
    assert!(rcode.runs_rcode_of("PROG") && rcode.runs_rcode_of("w") && rcode.runs_rcode_of("t"));
    assert!(!rcode.runs_rcode_of("a") && !rcode.runs_rcode_of("go"));

    let run_value = dynamic("RUN VALUE(c).\n");
    assert!(run_value.run_value && !run_value.dynamic_new && !run_value.reflection);

    let new = dynamic("o = DYNAMIC-NEW \"demo.Thing\" ().\n");
    assert!(new.dynamic_new && !new.dynamic_invoke && !new.run_value);
    let invoke = dynamic("DYNAMIC-INVOKE(o, \"Go\").\n");
    assert!(invoke.dynamic_invoke && !invoke.dynamic_new);
    let property = dynamic("x = DYNAMIC-PROPERTY(o, \"Total\").\n");
    assert!(property.dynamic_property && !property.dynamic_invoke);
    // A DYNAMIC-FUNCTION reaches only a function. A name in one string is that
    // function's; any other name is computed.
    let function = dynamic("x = DYNAMIC-FUNCTION(\"f\", 1).\n");
    assert!(function.dynamic_function && !function.run_value && !function.dynamic_invoke);
    for literal in [
        "x = DYNAMIC-FUNCTION(\"f\").\n",
        "x = DYNAMIC-FUNCTION(\"f\":U, 1).\n",
        "x = DYNAMIC-FUNCTION(\"f\" IN h).\n",
    ] {
        let found = dynamic(literal);
        assert!(!found.dynamic_function_computed, "{literal}");
        assert!(found.string_names("F"), "{literal}");
    }
    for computed in [
        "x = DYNAMIC-FUNCTION(c).\n",
        "x = DYNAMIC-FUNCTION(c IN h).\n",
        "x = DYNAMIC-FUNCTION(\"f\" + c).\n",
        "x = DYNAMIC-FUNCTION(\"not a name\").\n",
    ] {
        assert!(dynamic(computed).dynamic_function_computed, "{computed}");
    }

    // A reflection call, by any method that gives a class or a member.
    for call in [
        "o = Progress.Lang.Class:GetClass(\"a.B\"):New().\n",
        "c = Progress.Lang.Class:GetClass(cName).\n",
        "o:GetClass():Invoke(o, \"Go\").\n",
        "m = c:GetMethod(\"Go\").\n",
        "m = c:GETPROPERTY(\"Total\").\n",
    ] {
        let found = dynamic(call);
        assert!(found.reflection, "{call}");
        assert!(!found.dynamic_new && !found.run_value, "{call}");
    }
    // `GetClass` gives a class and reaches no member by name.
    let class_only = dynamic("c = Progress.Lang.Class:GetClass(cName).\n");
    assert!(!class_only.member_reflection, "{class_only:?}");
    // Each call that reaches a member by a computed name, or lists them.
    for call in [
        "o:GetClass():Invoke(o, cName).\n",
        "m = c:GetMethod(cName).\n",
        "a = c:GetMethods().\n",
        "p = c:GetProperty(cName).\n",
        "a = c:GetProperties().\n",
        "e = c:GetEvent(cName).\n",
        "a = c:GetEvents().\n",
        "v = c:GetVariable(cName).\n",
        "a = c:GetVariables().\n",
        "x = c:GetPropertyValue(o, cName).\n",
        "c:SetPropertyValue(o, cName, 1).\n",
    ] {
        let found = dynamic(call);
        assert!(found.member_reflection && found.reflection, "{call}");
    }
    // The string form of a class event's Subscribe names a method.
    let named = dynamic(
        "p:Changed:Subscribe(THIS-OBJECT, \"OnChanged\").\np:Changed:UNSUBSCRIBE(THIS-OBJECT, \"Other\").\n",
    );
    assert!(named.subscribes("onchanged") && named.subscribes("OTHER"));
    assert!(!named.subscribes("third") && !named.subscribed_computed);
    let computed = dynamic("p:Changed:Subscribe(THIS-OBJECT, cName).\n");
    assert!(computed.subscribed_computed && computed.subscribes("anything"));
    // The symbolic form names no string.
    let sym = dynamic("p:Changed:Subscribe(OnSym).\n");
    assert!(
        sym.subscribed.is_empty() && !sym.subscribed_computed,
        "{sym:?}"
    );
    // A class event's Subscribe takes at most two arguments: a call with
    // three is a method of another class that has the name.
    let method = dynamic("o:Unsubscribe(cCompany, cUser, ROWID(prospect)).\n");
    assert!(
        method.subscribed.is_empty() && !method.subscribed_computed,
        "{method:?}"
    );
    let two = dynamic("o:Unsubscribe(cCompany, ROWID(prospect)).\n");
    assert!(two.subscribed_computed, "{two:?}");

    // A method of another name is no reflection.
    let other = dynamic("x = o:GetName().\nGetClass = 1.\n");
    assert!(!other.reflection, "{other:?}");

    // A CALL object runs a program or a method by a name it computes.
    let call = dynamic("DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE CALL h.\n");
    assert!(call.run_value && call.dynamic_invoke && !call.dynamic_new);
}

#[test]
fn event_statements_and_super_procedures_are_read_for_a_rename() {
    let dynamic = |src: &str| calls(src).dynamic;
    let subscribed = dynamic(
        "SUBSCRIBE PROCEDURE h TO \"onSaved\" ANYWHERE.\n\
         SUBSCRIBE TO \"evt\" IN h.\n\
         PUBLISH \"Fired\".\n",
    );
    for name in ["onsaved", "EVT", "fired"] {
        assert!(subscribed.names_event(name), "{name}");
    }
    assert!(!subscribed.names_event("third") && !subscribed.event_computed);
    // The local name of a subscription is a character expression: a string
    // is the name, any other token is a computed one.
    let local = calls_recovered("SUBSCRIBE TO \"evt\" IN h RUN-PROCEDURE \"OnOther\".\n").dynamic;
    assert!(local.names_event_string("onother") && !local.event_computed);
    let local = dynamic("SUBSCRIBE TO \"evt\" IN h RUN-PROCEDURE cProc.\n");
    assert!(local.event_computed && !local.names_event_string("cproc"));
    // A subscription by a computed name can run any routine; a publication
    // or an unsubscription runs none by its own name.
    assert!(dynamic("SUBSCRIBE PROCEDURE h TO VALUE(c) ANYWHERE.\n").event_computed);
    assert!(!dynamic("PUBLISH VALUE(c).\nUNSUBSCRIBE TO ALL.\n").event_computed);
    // The method of a class event is no event statement.
    let method = dynamic("p:Changed:Subscribe(OnSym).\n");
    assert!(method.event_names.is_empty() && !method.event_computed);
    // A statement ends at its period, not at one inside a name.
    let split = dynamic("SUBSCRIBE PROCEDURE o.h TO \"onSaved\" ANYWHERE.\n");
    assert!(split.names_event("onsaved"));

    // A super procedure supplies a routine that a program runs and does not
    // declare.
    let supers = dynamic("SESSION:ADD-SUPER-PROCEDURE(h).\nRUN doWork.\n");
    assert!(
        supers.supplied_by_super("DOWORK", Path::new("lib.p"))
            && !supers.supplied_by_super("other", Path::new("lib.p"))
    );
    assert!(!dynamic("RUN doWork.\n").supplied_by_super("doWork", Path::new("lib.p")));
    assert!(
        !dynamic("SESSION:ADD-SUPER-PROCEDURE(h).\n")
            .supplied_by_super("doWork", Path::new("lib.p"))
    );
    // A routine that the file declares is no plain program run.
    let declared = dynamic(
        "SESSION:ADD-SUPER-PROCEDURE(h).\nPROCEDURE doWork:\nEND PROCEDURE.\nRUN doWork.\n",
    );
    assert!(!declared.supplied_by_super("doWork", Path::new("lib.p")));
    let mut joined = dynamic("SESSION:ADD-SUPER-PROCEDURE(h).\n");
    joined.absorb(&dynamic("RUN doWork.\nPUBLISH \"x\".\n"));
    assert!(joined.supplied_by_super("doWork", Path::new("lib.p")) && joined.names_event("x"));
}

#[test]
fn a_string_with_a_suffix_is_its_content() {
    let dynamic = |src: &str| calls(src).dynamic;
    let published = dynamic("PUBLISH \"Fired\":U.\n");
    assert!(published.names_event_string("fired") && published.string_names("fired"));
    let local = calls_recovered("SUBSCRIBE TO \"evt\" IN h RUN-PROCEDURE \"OnOther\":U.\n").dynamic;
    assert!(local.names_event_string("onother"));
    let method = dynamic("p:Changed:Subscribe(THIS-OBJECT, \"OnChanged\":U).\n");
    assert!(method.subscribes("onchanged"));
}

#[test]
fn a_run_that_no_statement_reads_is_not_followed() {
    let dynamic = |src: &str| calls(src).dynamic;
    let trigger = |action: &str| {
        dynamic(&format!(
            "DEFINE BUTTON b TRIGGERS:\n  ON CHOOSE {action}\nEND TRIGGERS.\n"
        ))
    };
    for action in ["PERSISTENT RUN go IN h.", "DO:\n    RUN go IN h.\n  END."] {
        let found = trigger(action);
        assert!(found.unfollowed_names("GO"), "{action}: {found:?}");
        assert!(
            !found.unfollowed_names("other") && !found.run_value,
            "{action}"
        );
    }
    assert!(trigger("PERSISTENT RUN VALUE(c).").run_value);
    assert!(trigger("DO:\n    RUN SUPER.\n  END.").unfollowed_any);
    // A `RUN` that a statement reads is a call site, and a member of that
    // name is none.
    let read = dynamic(
        "DEFINE BUTTON b.\nPROCEDURE go:\nEND PROCEDURE.\nRUN go.\n\
         ON CHOOSE OF b PERSISTENT RUN go.\nx = o:Run(1).\n",
    );
    assert!(
        !read.unfollowed_names("go") && !read.unfollowed_any,
        "{read:?}"
    );
}

#[test]
fn a_super_procedure_can_supply_a_run_through_another_handle() {
    let through = |program: &str| {
        calls(&format!(
            "DEFINE VARIABLE o AS HANDLE NO-UNDO.\nRUN {program} PERSISTENT SET o.\n\
             o:ADD-SUPER-PROCEDURE(h).\nRUN go IN o.\n"
        ))
        .dynamic
    };
    let supplied = |program: &str, routine_of: &str| {
        through(program).supplied_by_super("GO", Path::new(routine_of))
    };
    assert!(supplied("other.p", "/ws/lib.p"));
    assert!(supplied("sub/lib.p", "/ws/lib.p"));
    assert!(supplied("lib.p", "/ws/mylib.p"));
    // The handle runs the program of the routine itself.
    assert!(!supplied("lib.p", "/ws/lib.p"));
    assert!(!supplied("LIB", "/ws/lib.p"));
    assert!(!supplied("sub\\lib.r", "/ws/sub/lib.p"));
    assert!(through("other.p").supplied_by_super("go", Path::new("lib.p")));
    assert!(!through("other.p").supplied_by_super("gone", Path::new("lib.p")));
}

#[test]
fn an_event_statement_that_starts_a_block_body_is_read() {
    let dynamic = |src: &str| calls(src).dynamic;
    // The colon of a block header is not the colon of a method call.
    for (what, src) in [
        (
            "DO",
            "IF TRUE THEN DO:\n  SUBSCRIBE PROCEDURE h TO \"onSaved\" ANYWHERE.\nEND.\n",
        ),
        (
            "FOR EACH",
            "FOR EACH t:\n  SUBSCRIBE PROCEDURE h TO \"onSaved\" ANYWHERE.\nEND.\n",
        ),
        (
            "PROCEDURE",
            "PROCEDURE p:\n  SUBSCRIBE PROCEDURE h TO \"onSaved\" ANYWHERE.\nEND PROCEDURE.\n",
        ),
        ("PUBLISH", "DO:\n  PUBLISH \"onSaved\".\nEND.\n"),
    ] {
        assert!(dynamic(src).names_event("onsaved"), "{what}");
    }
    let computed = dynamic("DO:\n  SUBSCRIBE PROCEDURE h TO VALUE(c) ANYWHERE.\nEND.\n");
    assert!(computed.event_computed);
    // A method of an object, with no space after the colon, is no statement.
    let method = dynamic("o:Subscribe(OnSym).\nx = o:Publish.\n");
    assert!(method.event_names.is_empty() && !method.event_computed);
}

#[test]
fn the_strings_and_the_callbacks_that_can_name_a_routine_are_read() {
    let dynamic = |src: &str| calls(src).dynamic;
    // A string that is a name, or a list of names with no space.
    let strings = dynamic("MESSAGE \"onEnd\" \"a,B\" \"not a name\" \"x.p\".\n");
    assert!(
        strings.string_names("ONEND") && strings.string_names("a") && strings.string_names("b")
    );
    assert!(!strings.string_names("not") && !strings.string_names("x"));
    // A callback or an event procedure with a name that is not a string.
    for computed in [
        "hQ:SET-CALLBACK(\"OFF-END\", cProc, hA).\n",
        "hQ:SET-CALLBACK-PROCEDURE(\"OFF-END\", cProc).\n",
        "hQ:SET-CALLBACK(\"OFF-END\", \"a\" + c, hA).\n",
        "hS:SET-READ-RESPONSE-PROCEDURE(cProc).\n",
        "hS:SET-CONNECT-PROCEDURE(cProc, hA).\n",
        "RUN x.p ON SERVER hS ASYNCHRONOUS SET hR EVENT-PROCEDURE cProc IN hA.\n",
        "hR:EVENT-PROCEDURE = cProc.\n",
    ] {
        assert!(dynamic(computed).event_computed, "{computed}");
    }
    for named in [
        "hQ:SET-CALLBACK(\"OFF-END\", \"onEnd\", hA).\n",
        "hS:SET-READ-RESPONSE-PROCEDURE(\"onRead\").\n",
        "RUN x.p ON SERVER hS ASYNCHRONOUS SET hR EVENT-PROCEDURE \"onDone\" IN hA.\n",
        "hR:EVENT-PROCEDURE = \"onDone\".\n",
        "x = hQ:SET-CALLBACK-FOO(cProc).\n",
    ] {
        assert!(!dynamic(named).event_computed, "{named}");
    }
    assert!(dynamic("hQ:SET-CALLBACK(\"OFF-END\", \"onEnd\", hA).\n").string_names("onEnd"));
}

#[test]
fn the_dynamic_calls_of_two_files_join() {
    let mut joined = calls("RUN VALUE(c).\n").dynamic;
    joined.absorb(&calls("o = DYNAMIC-NEW \"x\" ().\n").dynamic);
    joined.absorb(&calls("x = DYNAMIC-PROPERTY(o, \"p\").\n").dynamic);
    assert!(joined.run_value && joined.dynamic_new && joined.dynamic_property);
    assert!(!joined.dynamic_invoke && !joined.reflection);
}
