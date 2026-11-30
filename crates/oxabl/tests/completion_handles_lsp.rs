//! `textDocument/completion` after a system handle, a handle and a value of a
//! documented built-in class: the attributes and methods of the handle type
//! that the code shows, the union of all handle types when it shows none,
//! and the members of the built-in class (`docs/design/handle-completion.md`).
//!
//! All fixtures are synthetic ABL.

#![cfg(unix)]

#[path = "lsp/session.rs"]
mod session;

#[path = "lsp/completion.rs"]
mod completion;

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
    assert_eq!(
        add["detail"],
        "METHOD VOID (INPUT CHARACTER, INPUT INTEGER)"
    );
    let resolved = ws.resolve(add);
    let doc = documentation(&resolved);
    assert!(
        doc.contains("AddMessage(ErrorMessage AS CHARACTER"),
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
