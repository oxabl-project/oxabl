//! `textDocument/completion` after a system handle, a handle and a value of a
//! documented built-in class: the attributes and methods of the handle type
//! that the code shows, the union of all handle types when it shows none,
//! and the members of the built-in class (`docs/design/handle-completion.md`).
//!
//! All fixtures are synthetic ABL.

use crate::completion;

use completion::{Case, Files, METHOD, PROPERTY, documentation};

const ENUM_MEMBER: u64 = 20;

/// A new file name for each request, so that each request has a base of
/// its own text: a name declared in text that changed since the base is not
/// typed (`docs/design/completion.md`, "Members").
fn fresh() -> String {
    use std::sync::atomic::{AtomicU32, Ordering};
    static NEXT: AtomicU32 = AtomicU32::new(0);
    format!("case{}.p", NEXT.fetch_add(1, Ordering::Relaxed))
}

/// `SESSION:` lists the attributes and methods of the SESSION system handle,
/// in the keyword case of the file, with the data type and the read-only
/// mark as detail, and documentation on resolve.
#[test]
fn session_lists_its_attributes_and_methods() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(&fresh(), "MESSAGE SESSION:|\n");
    let list = answer.list();
    list.contains(PROPERTY, &["BATCH-MODE", "DATE-FORMAT", "TEMP-DIRECTORY"]);
    list.contains(METHOD, &["ADD-SUPER-PROCEDURE", "GET-PRINTERS"]);
    // A buffer has these; the session has not.
    list.lacks(&["BUFFER-FIELD", "AVAILABLE", "QUERY-PREPARE"]);
    assert!(!list.incomplete, "{}", list.summary());
    let batch = list.item(PROPERTY, "BATCH-MODE");
    assert_eq!(batch["detail"], "LOGICAL, read-only");
    let date_format = list.item(PROPERTY, "DATE-FORMAT");
    assert_eq!(date_format["detail"], "CHARACTER");
    let resolved = ws.resolve(batch);
    let doc = documentation(&resolved);
    assert!(doc.contains("batch mode"), "{doc}");
    assert!(doc.contains("Read-only"), "{doc}");
    assert!(doc.contains("SESSION-system-handle.html") || doc.contains("SESSION system handle"));

    let mut lower = Files::config_n(Case::Lower).start();
    let answer = lower.complete(&fresh(), "message session:|\n");
    answer.list().contains(PROPERTY, &["batch-mode"]);
}

/// The other system handles, an abbreviation of one, and the handles whose
/// page names the type whose members they have.
#[test]
fn other_system_handles_list_their_members() {
    let mut ws = Files::config_n(Case::Upper).start();
    let cases: &[(&str, &[&str], &[&str])] = &[
        ("ERROR-STATUS", &["ERROR", "NUM-MESSAGES"], &["GET-MESSAGE"]),
        ("ERROR-STAT", &["NUM-MESSAGES"], &["GET-MESSAGE"]),
        ("COMPILER", &["ERROR", "NUM-MESSAGES"], &["GET-MESSAGE"]),
        (
            "FILE-INFO",
            &["FILE-NAME", "FILE-SIZE", "FULL-PATHNAME"],
            &[],
        ),
        (
            "LOG-MANAGER",
            &["LOGFILE-NAME", "LOGGING-LEVEL"],
            &["WRITE-MESSAGE"],
        ),
        ("SECURITY-POLICY", &["XCODE-SESSION-KEY"], &[]),
        // THIS-PROCEDURE has the members of the procedure object handle.
        (
            "THIS-PROCEDURE",
            &["FILE-NAME", "PERSISTENT"],
            &["ADD-SUPER-PROCEDURE"],
        ),
        // ACTIVE-WINDOW has those of the window widget.
        ("ACTIVE-WINDOW", &["TITLE", "WIDTH-CHARS"], &[]),
    ];
    for (handle, attributes, methods) in cases {
        let answer = ws.complete(&fresh(), &format!("MESSAGE {handle}:|\n"));
        let list = answer.list();
        list.contains(PROPERTY, attributes);
        list.contains(METHOD, methods);
    }
}

/// A buffer handle: `CREATE BUFFER`, `h = BUFFER b:HANDLE`, `BUFFER b:` and
/// a chain to a buffer-field.
#[test]
fn a_buffer_handle_lists_the_buffer_members() {
    let mut ws = Files::config_a(Case::Upper).start();
    let sources = [
        "DEFINE VARIABLE hBuf AS HANDLE NO-UNDO.\nCREATE BUFFER hBuf FOR TABLE \"Customer\".\nhBuf:|\n",
        "DEFINE VARIABLE hBuf AS HANDLE NO-UNDO.\nhBuf = BUFFER Customer:HANDLE.\nhBuf:|\n",
        "DEFINE VARIABLE hBuf AS HANDLE NO-UNDO.\nASSIGN hBuf = BUFFER Customer:HANDLE.\nhBuf:|\n",
        "DEFINE BUFFER bCust FOR Customer.\nDEFINE VARIABLE hBuf AS HANDLE NO-UNDO.\nhBuf = bCust:HANDLE.\nhBuf:|\n",
        "MESSAGE BUFFER Customer:|\n",
    ];
    for source in sources {
        let answer = ws.complete(&fresh(), source);
        let list = answer.list();
        list.contains(PROPERTY, &["AVAILABLE", "NUM-FIELDS", "TABLE"]);
        list.contains(METHOD, &["BUFFER-FIELD", "FIND-FIRST", "BUFFER-CREATE"]);
        list.lacks(&["QUERY-PREPARE", "BATCH-MODE"]);
        assert!(!list.incomplete, "{source}: {}", list.summary());
    }
    let source = "DEFINE VARIABLE hBuf AS HANDLE NO-UNDO.\nhBuf = BUFFER Customer:HANDLE.\nhBuf:BUFFER-FIELD(1):|\n";
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    list.contains(PROPERTY, &["BUFFER-VALUE", "DATA-TYPE"]);
    list.lacks(&["NUM-FIELDS"]);
}

/// A query handle and a temp-table handle.
#[test]
fn a_query_handle_lists_the_query_members() {
    let mut ws = Files::config_a(Case::Upper).start();
    let sources = [
        "DEFINE VARIABLE hQry AS HANDLE NO-UNDO.\nCREATE QUERY hQry.\nhQry:|\n",
        "DEFINE QUERY qCust FOR Customer.\nDEFINE VARIABLE hQry AS HANDLE NO-UNDO.\nhQry = QUERY qCust:HANDLE.\nhQry:|\n",
    ];
    for source in sources {
        let answer = ws.complete(&fresh(), source);
        let list = answer.list();
        list.contains(PROPERTY, &["NUM-BUFFERS", "QUERY-OFF-END"]);
        list.contains(
            METHOD,
            &[
                "QUERY-PREPARE",
                "QUERY-OPEN",
                "GET-NEXT",
                "GET-BUFFER-HANDLE",
            ],
        );
        list.lacks(&["BUFFER-CREATE", "BATCH-MODE"]);
    }
    let source = "DEFINE VARIABLE hTT AS HANDLE NO-UNDO.\nCREATE TEMP-TABLE hTT.\nhTT:|\n";
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    list.contains(METHOD, &["ADD-NEW-FIELD", "TEMP-TABLE-PREPARE"]);
    list.contains(PROPERTY, &["DEFAULT-BUFFER-HANDLE"]);
    // A chain through DEFAULT-BUFFER-HANDLE is a buffer.
    let source = "DEFINE VARIABLE hTT AS HANDLE NO-UNDO.\nCREATE TEMP-TABLE hTT.\nhTT:DEFAULT-BUFFER-HANDLE:|\n";
    let answer = ws.complete(&fresh(), source);
    answer.list().contains(METHOD, &["BUFFER-CREATE"]);
}

/// A static-object keyword in an expression of a block header takes members;
/// only `FRAME`, `BROWSE` and `STREAM` after `WITH`, `IN` or `DOWN` end the
/// header with their colon.
#[test]
fn a_block_header_ends_only_at_a_frame_browse_or_stream_name() {
    let mut ws = Files::config_a(Case::Upper).start();
    let members = [
        "DEFINE QUERY q FOR Customer.\nDO WHILE QUERY q:|\n",
        "DEFINE QUERY q FOR Customer.\nREPEAT WHILE QUERY q:|\n",
        "DEFINE QUERY q FOR Customer.\nFOR EACH Customer WHERE QUERY q:|\n",
        "DEFINE QUERY q FOR Customer.\nIF QUERY q:|\n",
    ];
    for source in members {
        let answer = ws.complete(&fresh(), source);
        answer
            .list()
            .contains(METHOD, &["QUERY-PREPARE", "GET-NEXT"]);
    }
    let ends = [
        "DO WITH FRAME f:|\n",
        "DO WITH 5 DOWN FRAME f:|\n",
        "FOR EACH Customer WITH 5 DOWN FRAME f:|\n",
        "REPEAT WITH FRAME f:|\n",
        "FOR EACH Customer IN STREAM s:|\n",
    ];
    for source in ends {
        ws.complete(&fresh(), source).assert_null();
    }
}

/// A handle whose type the code does not show lists the attributes and
/// methods of every handle type, and says that the list is incomplete. So do
/// a handle that two types are stored into, and a parameter.
#[test]
fn an_untyped_handle_lists_every_handle_member() {
    let mut ws = Files::config_a(Case::Upper).start();
    let sources = [
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh:|\n",
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE QUERY h.\nCREATE BUFFER h FOR TABLE \"Customer\".\nh:|\n",
        "DEFINE INPUT PARAMETER h AS HANDLE NO-UNDO.\nh:|\n",
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nRUN getit.p (OUTPUT h).\nh:|\n",
    ];
    for source in sources {
        let answer = ws.complete(&fresh(), source);
        let list = answer.list();
        assert!(list.incomplete, "{source}: an untyped list is incomplete");
        assert!(!list.items.is_empty(), "{source}");
    }
    // The items that match the word come first.
    let answer = ws.complete(
        &fresh(),
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh:QUERY-PRE|\n",
    );
    let list = answer.list();
    list.contains(METHOD, &["QUERY-PREPARE"]);
    let answer = ws.complete(
        &fresh(),
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh:BUFFER-CRE|\n",
    );
    answer.list().contains(METHOD, &["BUFFER-CREATE"]);
}

/// A value of a built-in class lists the members of the class and of its
/// parents; a type name lists the static members; an enum type its members.
#[test]
fn a_built_in_class_value_lists_its_members() {
    let mut ws = Files::config_n(Case::Upper).start();
    let source = "DEFINE VARIABLE oErr AS Progress.Lang.AppError NO-UNDO.\noErr:|\n";
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    list.contains(
        METHOD,
        &["AddMessage", "GetMessage", "ToString", "GetClass"],
    );
    list.contains(PROPERTY, &["ReturnValue", "NumMessages"]);
    let add = list.item(METHOD, "AddMessage");
    // The detail shows the types of the parameters, with no mode and no name.
    assert_eq!(add["detail"], "METHOD VOID (CHARACTER, INTEGER)");
    let resolved = ws.resolve(add);
    let doc = documentation(&resolved);
    // The catalog gives the mode and the name that the runtime reports: the
    // documentation page wrote `ErrorMessage`.
    assert!(
        doc.contains(
            "AddMessage(INPUT errorMessage AS CHARACTER, INPUT messageNum AS INTEGER) AS VOID"
        ),
        "{doc}"
    );
    assert!(doc.contains("Progress.Lang.AppError"), "{doc}");

    // Through USING, and the implicit Progress.Lang import.
    let source = "USING Progress.Lang.*.\nDEFINE VARIABLE oErr AS AppError NO-UNDO.\noErr:|\n";
    ws.complete(&fresh(), source)
        .list()
        .contains(METHOD, &["AddMessage"]);
    let source = "DEFINE VARIABLE o AS Object NO-UNDO.\no:|\n";
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    list.contains(METHOD, &["ToString", "Equals"]);
    list.lacks(&["AddMessage"]);

    let source = "DEFINE VARIABLE oStr AS OpenEdge.Core.String NO-UNDO.\noStr:|\n";
    let answer = ws.complete(&fresh(), source);
    answer.list().contains(PROPERTY, &["Value"]);

    // A type name reaches the static members only.
    let answer = ws.complete(&fresh(), "MESSAGE Progress.Lang.Class:|\n");
    let list = answer.list();
    list.contains(METHOD, &["GetClass"]);
    list.lacks(&["ToString"]);
    let answer = ws.complete(&fresh(), "MESSAGE Progress.IO.ByteOrder:|\n");
    answer
        .list()
        .contains(ENUM_MEMBER, &["BigEndian", "LittleEndian"]);
}

/// The name of a handle type that is typed by a statement the test names:
/// `QUERY-PREPARE` is a query's, `BUFFER-CREATE` a buffer's, `ADD-SUPER-PROCEDURE`
/// a procedure's.
fn types_to(ws: &mut completion::Ws, source: &str, wanted: (u64, &str), others: &[&str]) {
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    list.contains(wanted.0, &[wanted.1]);
    list.lacks(others);
    assert!(!list.incomplete, "{source}: {}", list.summary());
}

/// The statements that show the type of a handle, one by one: a persistent
/// run, an asynchronous run, `THIS-PROCEDURE`, a copy of another handle, `?`
/// and `DELETE OBJECT`, which store no type.
#[test]
fn each_statement_that_shows_a_handle_type_is_read() {
    let mut ws = Files::config_a(Case::Upper).start();
    let decl = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE h2 AS HANDLE NO-UNDO.\n";
    let cases: &[(&str, (u64, &str), &[&str])] = &[
        (
            "RUN a.p PERSISTENT SET h.\nh:|",
            (METHOD, "ADD-SUPER-PROCEDURE"),
            &["QUERY-PREPARE"],
        ),
        (
            "RUN a.p ASYNCHRONOUS SET h.\nh:|",
            (PROPERTY, "PERSISTENT-PROCEDURE"),
            &["QUERY-PREPARE", "BUFFER-CREATE"],
        ),
        (
            "h = THIS-PROCEDURE.\nh:|",
            (METHOD, "ADD-SUPER-PROCEDURE"),
            &["QUERY-PREPARE"],
        ),
        (
            "CREATE QUERY h2.\nh = h2.\nh:QUERY-PRE|",
            (METHOD, "QUERY-PREPARE"),
            &["BUFFER-CREATE"],
        ),
        // `?` and `DELETE OBJECT` keep the type that the other statements give.
        (
            "CREATE QUERY h.\nh = ?.\nh:|",
            (METHOD, "QUERY-PREPARE"),
            &["BUFFER-CREATE"],
        ),
        (
            "CREATE QUERY h.\nDELETE OBJECT h.\nh:|",
            (METHOD, "QUERY-PREPARE"),
            &["BUFFER-CREATE"],
        ),
        // A copy depth of four is read; the copies agree on one type.
        (
            "DEFINE VARIABLE h3 AS HANDLE NO-UNDO.\nCREATE QUERY h3.\nh2 = h3.\nh = h2.\nh:QUERY-PRE|",
            (METHOD, "QUERY-PREPARE"),
            &["BUFFER-CREATE"],
        ),
    ];
    for (body, wanted, others) in cases {
        types_to(&mut ws, &format!("{decl}{body}\n"), *wanted, others);
    }
}

/// A conflict that comes through a copy, a copy of an untyped handle and a
/// chain of copies deeper than the bound give the untyped list, never one
/// type.
#[test]
fn a_conflict_or_an_unknown_copy_gives_the_untyped_list() {
    let mut ws = Files::config_a(Case::Upper).start();
    let decl = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE h2 AS HANDLE NO-UNDO.\n";
    let sources = [
        // The conflict is in the copy.
        "CREATE QUERY h2.\nCREATE BUFFER h2 FOR TABLE \"Customer\".\nh = h2.\nh:QUERY-PRE|",
        // The copy is untyped.
        "DEFINE INPUT PARAMETER hp AS HANDLE NO-UNDO.\nh = hp.\nh:QUERY-PRE|",
        // The variable holds a query and a copy of a buffer.
        "CREATE QUERY h.\nCREATE BUFFER h2 FOR TABLE \"Customer\".\nh = h2.\nh:QUERY-PRE|",
        // Deeper than the bound of four copies.
        "DEFINE VARIABLE h3 AS HANDLE NO-UNDO.\nDEFINE VARIABLE h4 AS HANDLE NO-UNDO.\nDEFINE VARIABLE h5 AS HANDLE NO-UNDO.\nDEFINE VARIABLE h6 AS HANDLE NO-UNDO.\nCREATE QUERY h6.\nh5 = h6.\nh4 = h5.\nh3 = h4.\nh2 = h3.\nh = h2.\nh:QUERY-PRE|",
    ];
    for body in sources {
        let source = format!("{decl}{body}\n");
        let answer = ws.complete(&fresh(), &source);
        let list = answer.list();
        assert!(list.incomplete, "{source}: an untyped list is incomplete");
        list.contains(METHOD, &["QUERY-PREPARE"]);
    }
}

/// A value that continues past the form that gives a type has the type of
/// the whole value, which oxabl does not read: the untyped list, and never
/// the list of the first link.
#[test]
fn an_assigned_chain_is_not_typed_by_its_first_link() {
    let mut ws = Files::config_a(Case::Upper).start();
    let sources = [
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh = BUFFER Customer:HANDLE:BUFFER-FIELD(\"Name\").\nh:QUERY-PRE|\n",
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE hTT AS HANDLE NO-UNDO.\nCREATE TEMP-TABLE hTT.\nh = hTT:DEFAULT-BUFFER-HANDLE:BUFFER-FIELD(1).\nh:QUERY-PRE|\n",
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE hQ AS HANDLE NO-UNDO.\nCREATE QUERY hQ.\nh = hQ:GET-BUFFER-HANDLE(1):TABLE-HANDLE.\nh:QUERY-PRE|\n",
    ];
    for source in sources {
        let answer = ws.complete(&fresh(), source);
        let list = answer.list();
        assert!(list.incomplete, "{source}: an untyped list is incomplete");
        list.contains(METHOD, &["QUERY-PREPARE"]);
    }
    // The same members, ending the value, give their type.
    let buffer = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE hTT AS HANDLE NO-UNDO.\nCREATE TEMP-TABLE hTT.\nh = hTT:DEFAULT-BUFFER-HANDLE.\nh:|\n";
    types_to(
        &mut ws,
        buffer,
        (METHOD, "BUFFER-CREATE"),
        &["QUERY-PREPARE"],
    );
    let call = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nDEFINE VARIABLE hQ AS HANDLE NO-UNDO.\nCREATE QUERY hQ.\nh = hQ:GET-BUFFER-HANDLE(1).\nh:|\n";
    types_to(&mut ws, call, (METHOD, "BUFFER-CREATE"), &["QUERY-PREPARE"]);
    let with_error =
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh = BUFFER Customer:HANDLE NO-ERROR.\nh:|\n";
    types_to(
        &mut ws,
        with_error,
        (METHOD, "BUFFER-CREATE"),
        &["QUERY-PREPARE"],
    );
}

/// A value of a COM-HANDLE type is a COM object, not an ABL handle.
#[test]
fn a_com_handle_is_not_an_abl_handle() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(
        &fresh(),
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE CONTROL-FRAME h.\nMESSAGE h:COM-HANDLE:|\n",
    );
    answer.assert_null();
}

/// `FILE-INFORMATION` is the full name of `FILE-INFO`.
#[test]
fn a_system_handle_is_found_by_its_full_name() {
    let mut ws = Files::config_n(Case::Upper).start();
    for name in ["FILE-INFORMATION", "FILE-INFORM", "FILE-INFO"] {
        let answer = ws.complete(&fresh(), &format!("MESSAGE {name}:|\n"));
        answer
            .list()
            .contains(PROPERTY, &["FILE-NAME", "FULL-PATHNAME"]);
    }
}

/// A page that the docs list under attributes and methods gives one item.
#[test]
fn an_item_is_listed_once() {
    let mut ws = Files::config_a(Case::Upper).start();
    let source =
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nh = BUFFER Customer:HANDLE.\nh:BUFFER-FIELD(1):|\n";
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    for name in ["BUFFER-VALUE", "STRING-VALUE"] {
        let count = list
            .items
            .iter()
            .filter(|i| completion::label(i) == name)
            .count();
        assert_eq!(count, 1, "{name}: {}", list.summary());
    }
}

/// The variable of a `CATCH` block of a built-in class lists the members of
/// the class: `e:GetMessage(1)` is the most common use of one.
#[test]
fn a_catch_variable_lists_the_members_of_its_class() {
    let mut ws = Files::config_n(Case::Upper).start();
    // `Progress.Lang.Error` is an interface: it has no `ToString`.
    let classes = [
        ("Progress.Lang.Error", "GetMessage"),
        ("Progress.Lang.AppError", "ToString"),
        ("Progress.Lang.SysError", "ToString"),
    ];
    for (class, method) in classes {
        let source = format!(
            "DO ON ERROR UNDO, LEAVE:\n    CATCH e AS {class}:\n        MESSAGE e:|\n    END CATCH.\nEND.\n"
        );
        let answer = ws.complete(&fresh(), &source);
        let list = answer.list();
        list.contains(METHOD, &["GetMessage", method]);
        list.contains(PROPERTY, &["NumMessages", "CallStack"]);
    }
}

/// The members of the errors that every `CATCH` reads are real names, and
/// the pages that open with an example give the name of their link.
#[test]
fn the_members_of_the_error_classes_have_their_names() {
    let mut ws = Files::config_n(Case::Upper).start();
    let source = "DEFINE INPUT PARAMETER e AS Progress.Lang.AppError.\ne:|\n";
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    list.contains(PROPERTY, &["CallStack"]);
    for item in &list.items {
        let label = completion::label(item);
        assert!(!label.contains(' '), "{label}");
    }
    let answer = ws.complete(&fresh(), "DEFINE VARIABLE c AS Progress.Lang.Class.\nc:|\n");
    answer
        .list()
        .contains(METHOD, &["Invoke", "GetPropertyValue", "SetPropertyValue"]);
}

/// A value of an enum that the table gives no parent has the members of
/// `Progress.Lang.Enum`.
#[test]
fn an_enum_value_reaches_the_members_of_the_enum_class() {
    let mut ws = Files::config_n(Case::Upper).start();
    let source = "DEFINE VARIABLE eb AS Progress.IO.ByteOrder NO-UNDO.\neb:|\n";
    let answer = ws.complete(&fresh(), source);
    answer.list().contains(METHOD, &["GetValue", "ToString"]);
}

// ---------------------------------------------------------------------------
// The catalog against the text table
// ---------------------------------------------------------------------------

/// Why a list differs from the list of the text table that the catalog replaced.
const OBJECT_OF_INTERFACE: &str =
    "a value of an interface type reaches the members of Progress.Lang.Object";
const STATIC_ENUM_METHOD: &str =
    "GetEnum is an implicit static method of every enum, which no page lists";
const NOT_STATIC: &str = "GetEnum is static: a value of the enum does not reach it";
const ENUM_VALUES: &str = "the runtime lists the values of the enum, and the page does not";
const PROTECTED: &str = "a PROTECTED member: listed in a subclass only";
const STATIC_NAME_HIDES_TAIL: &str = "the class declares a static GetClass: a name that a level \
     gave reads no tail, and a value does not reach a static member, as the resolve pass reads it";
const NOT_PUBLIC: &str =
    "the page lists it, and the runtime says it is private or package-private: no row";

/// A member that the catalog spells as the runtime does, and the text table as the page did.
const RESPELLED: &[(&str, &str)] = &[
    ("NEXT-SIBLING", "Next-Sibling"),
    ("PREV-SIBLING", "Prev-Sibling"),
    ("GetAnnotations", "getAnnotations"),
    ("TypeName", "typeName"),
    ("name", "Name"),
];

/// One receiver, the labels of its list in the text table (the last run of the code before the
/// catalog, sorted), and each change that the catalog makes, with its reason.
struct Golden {
    source: &'static str,
    base: &'static str,
    added: Vec<(&'static str, &'static str)>,
    removed: Vec<(&'static str, &'static str)>,
    /// The catalog does not hold every member of the type (`is_complete()` is false).
    incomplete: bool,
}

const BUSINESS_PROTECTED: &[&str] = &[
    "AttachDataSources",
    "CommitData",
    "CountBufferRecords",
    "CountDatasetRecords",
    "CreateData",
    "DeleteData",
    "DoFill",
    "FieldMapping",
    "ProDataSet",
    "ProDataSource",
    "ProcessTransactionalError",
    "ReadData",
    "SaveRows",
    "SetFillWhereString",
    "SkipList",
    "Submit",
    "UpdateData",
    "ValidateDataSources",
    "ValidateFieldLists",
];

const BUSINESS_NOT_PUBLIC: &[&str] = &[
    "AdjustWhere",
    "AdjustWheres",
    "CommitChildBuffers",
    "CommitRows",
    "DetachDataSources",
    "EmptyDataSet",
    "GetBufferIndex",
    "GetRowErrorMessage",
    "GetRowState",
    "GetSkipListEntry",
    "ProcessBIData",
    "SetFillWhereStrings",
    "SetUndos",
    "UpdateMode",
];

fn reasons(names: &'static [&'static str], why: &'static str) -> Vec<(&'static str, &'static str)> {
    names.iter().map(|name| (*name, why)).collect()
}

fn golden_receivers() -> Vec<(&'static str, Golden)> {
    let own = |source, base, incomplete| Golden {
        source,
        base,
        added: Vec::new(),
        removed: Vec::new(),
        incomplete,
    };
    let mut business = own(
        "DEFINE VARIABLE o AS OpenEdge.BusinessLogic.BusinessEntity NO-UNDO.\no:|\n",
        "AdjustWhere AdjustWheres AttachDataSources Clone CommitChildBuffers CommitData CommitRows \
         CountBufferRecords CountDatasetRecords CreateData DeleteData DetachDataSources DoFill \
         EmptyDataSet Equals FieldMapping GetBufferIndex GetClass GetRowErrorMessage GetRowState \
         GetSkipListEntry NEXT-SIBLING PREV-SIBLING ProcessBIData ProcessTransactionalError \
         ProDataSet ProDataSource ReadData SaveRows SetFillWhereString SetFillWhereStrings SetUndos \
         SkipList Submit ToString UpdateData UpdateMode ValidateDataSources ValidateFieldLists",
        false,
    );
    let removed: Vec<_> = reasons(BUSINESS_PROTECTED, PROTECTED)
        .into_iter()
        .chain(reasons(BUSINESS_NOT_PUBLIC, NOT_PUBLIC))
        .collect();
    business.removed = removed;
    let mut test_case = own(
        "DEFINE VARIABLE o AS OpenEdge.ABLUnit.Model.TestCase NO-UNDO.\no:|\n",
        "addTestEntity AddTestResult AnnotationInfo Clone DestroyEntity Entity Equals \
         getChildrenSize GetClass GetExpectedErrorType getTestEntities GetTestResults id \
         InstantiateEntity InvokeTestMethod Logger name NEXT-SIBLING PREV-SIBLING RunChild \
         RunLifecycleMethods StartEntity StopEntity Summary timeTaken ToString",
        false,
    );
    let removed = reasons(
        &[
            "DestroyEntity",
            "GetExpectedErrorType",
            "InstantiateEntity",
            "InvokeTestMethod",
            "RunLifecycleMethods",
        ],
        PROTECTED,
    );
    test_case.removed = removed;
    let mut method_enum = own(
        "MESSAGE OpenEdge.Net.HTTP.MethodEnum:|\n",
        "ToObject",
        false,
    );
    method_enum.added = vec![
        ("Copy", ENUM_VALUES),
        ("Delete", ENUM_VALUES),
        ("EXT_0", ENUM_VALUES),
        ("EXT_1", ENUM_VALUES),
        ("EXT_2", ENUM_VALUES),
        ("EXT_3", ENUM_VALUES),
        ("EXT_4", ENUM_VALUES),
        ("EXT_5", ENUM_VALUES),
        ("EXT_6", ENUM_VALUES),
        ("Get", ENUM_VALUES),
        ("GetEnum", STATIC_ENUM_METHOD),
        ("HEAD", ENUM_VALUES),
        ("Invalid", ENUM_VALUES),
        ("LINK", ENUM_VALUES),
        ("LOCK", ENUM_VALUES),
        ("MKCOL", ENUM_VALUES),
        ("MOVE", ENUM_VALUES),
        ("Options", ENUM_VALUES),
        ("POST", ENUM_VALUES),
        ("PROPFIND", ENUM_VALUES),
        ("PROPPATCH", ENUM_VALUES),
        ("Patch", ENUM_VALUES),
        ("Put", ENUM_VALUES),
        ("TRACE", ENUM_VALUES),
        ("UNLINK", ENUM_VALUES),
        ("UNLOCK", ENUM_VALUES),
    ];
    let mut hash_enum = own(
        "MESSAGE OpenEdge.Core.HashAlgorithmEnum:|\n",
        "ToObject",
        false,
    );
    hash_enum.added = vec![
        ("GetEnum", STATIC_ENUM_METHOD),
        ("MD5", ENUM_VALUES),
        ("SHA-1", ENUM_VALUES),
        ("SHA-256", ENUM_VALUES),
        ("SHA-512", ENUM_VALUES),
    ];
    let mut byte_order = own(
        "MESSAGE Progress.IO.ByteOrder:|\n",
        "BigEndian HostByteOrder LittleEndian ToObject",
        false,
    );
    byte_order.added = vec![("GetEnum", STATIC_ENUM_METHOD)];
    let mut flags = own(
        "DEFINE VARIABLE o AS Progress.Reflect.Flags NO-UNDO.\no:|\n",
        "Clone CompareTo Equals GetClass GetEnum GetValue IsFlagSet NEXT-SIBLING PREV-SIBLING \
         SetFlag ToggleFlag ToString UnsetFlag",
        false,
    );
    flags.removed = vec![("GetEnum", NOT_STATIC)];
    let mut error = own(
        "DEFINE VARIABLE o AS Progress.Lang.Error NO-UNDO.\no:|\n",
        "CallStack GetMessage GetMessageNum NumMessages Severity",
        false,
    );
    error.added = vec![
        ("Clone", OBJECT_OF_INTERFACE),
        ("Equals", OBJECT_OF_INTERFACE),
        ("GetClass", OBJECT_OF_INTERFACE),
        ("Next-Sibling", OBJECT_OF_INTERFACE),
        ("Prev-Sibling", OBJECT_OF_INTERFACE),
        ("ToString", OBJECT_OF_INTERFACE),
    ];
    vec![
        (
            "AppError",
            own(
                "DEFINE VARIABLE o AS Progress.Lang.AppError NO-UNDO.\no:|\n",
                "AddMessage CallStack Clone Equals GetClass GetMessage GetMessageNum NEXT-SIBLING \
             NumMessages PREV-SIBLING RemoveMessage ReturnValue Severity ToString",
                false,
            ),
        ),
        (
            "Object",
            own(
                "DEFINE VARIABLE o AS Progress.Lang.Object NO-UNDO.\no:|\n",
                "Clone Equals GetClass NEXT-SIBLING PREV-SIBLING ToString",
                false,
            ),
        ),
        // 79 members that no page lists keep the type from being complete.
        (
            "OpenEdge.Core.String",
            own(
                "DEFINE VARIABLE o AS OpenEdge.Core.String NO-UNDO.\no:|\n",
                "Append Clone CompareTo Encoding Equals GetClass HashCode IsNullOrEmpty NEXT-SIBLING \
             Prepend PREV-SIBLING Size Split ToString Trim Value",
                true,
            ),
        ),
        ("Progress.Lang.Error", error),
        (
            "OpenEdge.Core.Collections.List",
            own(
                "DEFINE VARIABLE o AS OpenEdge.Core.Collections.List NO-UNDO.\no:|\n",
                "Add AddAll AddArray AddNull Clear Clone Contains ContainsAll Equals Get GetClass \
             IndexOf IsEmpty Iterator LastIndexOf ListIterator NEXT-SIBLING PREV-SIBLING Remove \
             RemoveAll RetainAll Set Size SubList ToArray ToString ToTable",
                false,
            ),
        ),
        (
            "OpenEdge.Core.Collections.IList",
            own(
                "DEFINE VARIABLE o AS OpenEdge.Core.Collections.IList NO-UNDO.\no:|\n",
                "Add AddAll AddArray AddNull Clear Clone Contains ContainsAll Equals Get GetClass \
             IndexOf IsEmpty Iterator LastIndexOf ListIterator NEXT-SIBLING PREV-SIBLING Remove \
             RemoveAll RetainAll Set Size SubList ToArray ToString ToTable",
                false,
            ),
        ),
        (
            "JsonObject",
            own(
                "DEFINE VARIABLE o AS Progress.Json.ObjectModel.JsonObject NO-UNDO.\no:|\n",
                "Add AddNull AddNumber Clone Equals GetCharacter GetClass GetCOMHandle GetDate \
             GetDatetime GetDatetimeTZ GetDecimal GetHandle GetInt64 GetInteger GetJsonArray \
             GetJsonObject GetJsonText GetLogical GetLongchar GetMemptr GetNames GetRaw GetRecid \
             GetRowid GetType Has IsNull NEXT-SIBLING PREV-SIBLING Read Remove Set SetNull \
             SetNumber ToString Write WriteFile WriteStream",
                false,
            ),
        ),
        // The annotation methods of 13.x are rows with no runtime signature.
        (
            "Progress.Lang.Class value",
            Golden {
                removed: vec![("GetClass", STATIC_NAME_HIDES_TAIL)],
                ..own(
                    "DEFINE VARIABLE o AS Progress.Lang.Class NO-UNDO.\no:|\n",
                    "Clone Equals GetAnnotation GetAnnotations GetClass GetConstructor \
             GetConstructors GetEnumName GetEnumNames GetEnumValue GetEnumValues GetEvent \
             GetEvents GetInterfaces GetMethod GetMethods GetProperties GetProperty \
             GetPropertyValue GetTypeArguments GetTypeParameters GetVariable GetVariables \
             HasAnnotation HasStatics HasWidgetPool Invoke IsA IsAbstract IsAnnotation IsEnum \
             IsFinal IsFlagsEnum IsGeneric IsIndexed IsInstantiable IsInterface IsSerializable \
             New NEXT-SIBLING Package PREV-SIBLING SetPropertyValue SuperClass ToString TypeName",
                    true,
                )
            },
        ),
        (
            "Progress.Lang.Class",
            own("MESSAGE Progress.Lang.Class:|\n", "GetClass", true),
        ),
        ("Progress.IO.ByteOrder", byte_order),
        (
            "ByteOrder value",
            own(
                "DEFINE VARIABLE o AS Progress.IO.ByteOrder NO-UNDO.\no:|\n",
                "Clone CompareTo Equals GetClass GetValue NEXT-SIBLING PREV-SIBLING ToString",
                false,
            ),
        ),
        ("OpenEdge.Net.HTTP.MethodEnum", method_enum),
        ("OpenEdge.Core.HashAlgorithmEnum", hash_enum),
        ("Progress.Reflect.Flags", flags),
        ("OpenEdge.BusinessLogic.BusinessEntity", business),
        ("OpenEdge.ABLUnit.Model.TestCase", test_case),
        (
            "OpenEdge.Core.String statics",
            own(
                "MESSAGE OpenEdge.Core.String:|\n",
                "Empty IsNullOrEmpty IsQuoted Join Split Unknown",
                true,
            ),
        ),
    ]
}

/// The completion after a built-in receiver gives the items that the text table gave, with the
/// changes that the catalog makes and the test names. The lists of `base` are the labels of the
/// last run of the code that read the text table.
#[test]
fn the_catalog_lists_the_items_of_the_text_table_except_the_changes_it_names() {
    let mut ws = Files::config_n(Case::Upper).start();
    for (name, golden) in golden_receivers() {
        let answer = ws.complete(&fresh(), golden.source);
        let list = answer.list();
        let mut expected: Vec<String> = golden
            .base
            .split_whitespace()
            .map(|label| {
                RESPELLED
                    .iter()
                    .find(|(old, _)| *old == label)
                    .map_or(label, |(_, new)| *new)
                    .to_string()
            })
            .collect();
        for (label, why) in &golden.removed {
            assert!(!why.is_empty());
            let at = expected
                .iter()
                .position(|l| l == label)
                .unwrap_or_else(|| panic!("{name}: `{label}` is not in the base list"));
            expected.remove(at);
        }
        for (label, why) in &golden.added {
            assert!(!why.is_empty());
            assert!(
                !expected.iter().any(|l| l == label),
                "{name}: `{label}` is in the base list"
            );
            expected.push((*label).to_string());
        }
        expected.sort();
        let mut found: Vec<String> = list
            .items
            .iter()
            .map(|i| completion::label(i).to_string())
            .collect();
        found.sort();
        assert_eq!(found, expected, "{name}: {}", list.summary());
        assert_eq!(
            list.incomplete,
            golden.incomplete,
            "{name}: {}",
            list.summary()
        );
    }
}

/// `OpenEdge.Core.HashAlgorithmEnum:` completes its values. The page of an `OpenEdge.*` enum
/// lists none; the runtime does, and the catalog has them.
#[test]
fn an_enum_of_the_api_reference_lists_its_values() {
    let mut ws = Files::config_n(Case::Upper).start();
    let answer = ws.complete(&fresh(), "MESSAGE OpenEdge.Core.HashAlgorithmEnum:|\n");
    let list = answer.list();
    list.contains(ENUM_MEMBER, &["MD5", "SHA-1", "SHA-256", "SHA-512"]);
    assert_eq!(
        list.item(ENUM_MEMBER, "SHA-256")["detail"],
        "OpenEdge.Core.HashAlgorithmEnum"
    );
    // A value of the enum has no static member, and the type name has no instance member.
    let answer = ws.complete(
        &fresh(),
        "DEFINE VARIABLE o AS OpenEdge.Core.HashAlgorithmEnum NO-UNDO.\no:|\n",
    );
    answer.list().lacks(&["SHA-256", "GetEnum"]);
}

/// A member that the documentation of 13.x lists and the 12.8 runtime does not have is listed
/// with the note that it is from the documentation only. A member of the runtime has no note.
#[test]
fn a_documented_member_that_the_runtime_lacks_carries_its_note() {
    let mut ws = Files::config_n(Case::Upper).start();
    let source = "DEFINE VARIABLE o AS Progress.Lang.Class NO-UNDO.\no:|\n";
    let answer = ws.complete(&fresh(), source);
    let list = answer.list();
    assert!(list.incomplete, "{}", list.summary());
    for name in ["HasAnnotation", "GetAnnotation", "IsAnnotation"] {
        let item = list.item(METHOD, name);
        let detail = item["detail"].as_str().unwrap_or_default();
        assert!(detail.ends_with("(documentation only)"), "{detail}");
        let doc = documentation(&ws.resolve(item));
        assert!(doc.contains("From the documentation only"), "{doc}");
    }
    let invoke = list.item(METHOD, "Invoke");
    let detail = invoke["detail"].as_str().unwrap_or_default();
    assert!(!detail.contains("documentation only"), "{detail}");
    let doc = documentation(&ws.resolve(invoke));
    assert!(!doc.contains("documentation only"), "{doc}");
    assert!(
        doc.contains("METHOD Invoke(INPUT methodName AS CHARACTER) AS ANY"),
        "{doc}"
    );
}
