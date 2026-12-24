use std::path::PathBuf;
use std::sync::Arc;

use oxabl_analyze::{PreprocessMode, expand_source_tracking};
use oxabl_common::FileId;
use oxabl_pipeline::ExpandedUnit;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig};

use super::{NoSignature, check_bodies, signature};

fn expand(source: &str, includes: &[(&str, &str)], mode: PreprocessMode) -> ExpandedUnit {
    let mut fs = InMemoryFileSystem::new();
    for (name, text) in includes {
        fs.insert(PathBuf::from("/w").join(name), *text);
    }
    let expanded = expand_source_tracking(
        FileId::new(0),
        Some("pkg/Thing.cls"),
        source,
        &fs,
        &[PathBuf::from("/w")],
        &PreprocessorConfig::default(),
        mode,
    )
    .expect("the source expands");
    ExpandedUnit::parse(Arc::new(expanded))
}

fn with(source: &str, includes: &[(&str, &str)]) -> Result<String, NoSignature> {
    let unit = expand(source, includes, PreprocessMode::TrackBranches);
    signature(&unit).map(|signature| signature.text().to_owned())
}

fn of(source: &str) -> Result<String, NoSignature> {
    with(source, &[])
}

const CLASS: &str = r#"
USING Progress.Lang.*.

CLASS pkg.Thing INHERITS pkg.Base IMPLEMENTS pkg.IThing:
    DEFINE PUBLIC VARIABLE Seen AS INTEGER NO-UNDO INITIAL 7.
    DEFINE PRIVATE VARIABLE hidden AS CHARACTER NO-UNDO.
    DEFINE VARIABLE alsoHidden AS CHARACTER NO-UNDO.
    DEFINE PRIVATE TEMP-TABLE ttRow FIELD RowNum AS INTEGER.
    DEFINE PUBLIC EVENT Changed SIGNATURE VOID (INPUT what AS CHARACTER).

    DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO
        GET:
            RETURN hidden.
        END GET.
        PRIVATE SET.

    CONSTRUCTOR PUBLIC Thing(INPUT n AS INTEGER):
        SUPER().
        Seen = n.
    END CONSTRUCTOR.

    METHOD PUBLIC INTEGER Total(INPUT a AS INTEGER):
        RETURN a + Seen.
    END METHOD.

    METHOD PRIVATE VOID Helper():
        hidden = "x".
    END METHOD.

    DESTRUCTOR PUBLIC Thing():
        hidden = "".
    END DESTRUCTOR.
END CLASS.
"#;

fn changed(from: &str, to: &str) -> (String, String) {
    assert!(CLASS.contains(from), "no `{from}` in the class");
    let before = of(CLASS).expect("a signature");
    let after = of(&CLASS.replacen(from, to, 1)).expect("a signature");
    (before, after)
}

#[track_caller]
fn keeps(from: &str, to: &str) {
    let (before, after) = changed(from, to);
    assert_eq!(before, after, "`{from}` to `{to}` changed the signature");
}

#[track_caller]
fn changes(from: &str, to: &str) {
    let (before, after) = changed(from, to);
    assert_ne!(before, after, "`{from}` to `{to}` kept the signature");
}

#[test]
fn a_signature_is_the_declarations_without_bodies() {
    assert_eq!(
        of(CLASS).expect("a signature"),
        "USING Progress.Lang.*. CLASS pkg.Thing INHERITS pkg.Base IMPLEMENTS pkg.IThing: \
         DEFINE PUBLIC VARIABLE Seen AS INTEGER NO-UNDO INITIAL 7. \
         DEFINE PRIVATE VARIABLE hidden AS CHARACTER NO-UNDO. \
         DEFINE VARIABLE alsoHidden AS CHARACTER NO-UNDO. \
         DEFINE PRIVATE TEMP-TABLE ttRow FIELD RowNum AS INTEGER. \
         DEFINE PUBLIC EVENT Changed SIGNATURE VOID (INPUT what AS CHARACTER). \
         DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET: END GET. PRIVATE SET. \
         CONSTRUCTOR PUBLIC Thing(INPUT n AS INTEGER): END CONSTRUCTOR. \
         METHOD PUBLIC INTEGER Total(INPUT a AS INTEGER): END METHOD. \
         METHOD PRIVATE VOID Helper(): END METHOD. \
         DESTRUCTOR PUBLIC Thing(): END DESTRUCTOR. END CLASS."
    );
}

#[test]
fn a_body_and_a_comment_keep_the_signature() {
    keeps(
        "RETURN a + Seen.",
        "DEFINE VARIABLE b AS INTEGER.\n RETURN a * 2.",
    );
    keeps("Seen = n.", "Seen = n + 1.\n FOR EACH ttRow: END.");
    keeps("RETURN hidden.", "RETURN SUBSTRING(hidden, 1).");
    keeps("hidden = \"x\".", "hidden = \"y\".");
    keeps(
        "    DEFINE PRIVATE VARIABLE hidden",
        "\n\n    /* note */ // more\n    DEFINE PRIVATE VARIABLE hidden",
    );
}

// A user of a class reads more than its visible members. A private method can
// overload an inherited public one, a static member changes a subclass and a
// caller, and a subclass with data members of its own holds the number of the
// data members above it.
#[test]
fn a_private_member_is_in_the_signature() {
    for member in [
        "DEFINE PRIVATE VARIABLE one AS INTEGER NO-UNDO.",
        "DEFINE VARIABLE one AS INTEGER NO-UNDO.",
        "DEFINE PRIVATE PROPERTY one AS INTEGER NO-UNDO GET. SET.",
        "VAR PRIVATE INTEGER one, two.",
        "DEFINE PRIVATE STATIC VARIABLE one AS INTEGER NO-UNDO.",
        "METHOD PRIVATE VOID Extra(INPUT x AS DATE): END METHOD.",
    ] {
        changes("    CONSTRUCTOR", &format!("    {member}\n    CONSTRUCTOR"));
    }
    changes("hidden AS CHARACTER", "hidden AS INTEGER");
    changes(
        "METHOD PRIVATE VOID Helper():",
        "METHOD PRIVATE VOID Helper(INPUT x AS DATE):",
    );
    changes("    DEFINE VARIABLE alsoHidden AS CHARACTER NO-UNDO.\n", "");
}

#[test]
fn a_change_that_a_user_reads_changes_the_signature() {
    changes("INITIAL 7", "INITIAL 8");
    changes("Seen AS INTEGER", "Seen AS INT64");
    changes("Seen AS INTEGER", "seen AS INTEGER");
    changes("PUBLIC VARIABLE Seen", "PROTECTED VARIABLE Seen");
    changes("Total(INPUT a AS INTEGER)", "Total(INPUT a AS INT64)");
    changes(
        "Total(INPUT a AS INTEGER)",
        "Total(INPUT-OUTPUT a AS INTEGER)",
    );
    changes("PUBLIC INTEGER Total", "PUBLIC DECIMAL Total");
    changes("PUBLIC INTEGER Total", "PUBLIC STATIC INTEGER Total");
    changes("METHOD PUBLIC INTEGER Total", "METHOD INTEGER Total");
    changes("PRIVATE SET.", "SET.");
    changes("CONSTRUCTOR PUBLIC", "CONSTRUCTOR PRIVATE");
    changes("RowNum AS INTEGER", "RowNum AS CHARACTER");
    changes("what AS CHARACTER", "what AS LONGCHAR");
    changes("INHERITS pkg.Base", "INHERITS pkg.Other");
    changes("IMPLEMENTS pkg.IThing", "IMPLEMENTS pkg.IOther");
    changes(
        "USING Progress.Lang.*.",
        "USING Progress.Lang.*.\nUSING other.*.",
    );
    changes(
        "    CONSTRUCTOR",
        "    METHOD PUBLIC VOID Extra():\n    END METHOD.\n    CONSTRUCTOR",
    );
}

#[test]
fn an_interface_and_an_enum_are_their_whole_text() {
    assert_eq!(
        of("INTERFACE pkg.IThing:\n  METHOD PUBLIC VOID Run(). /* c */\nEND INTERFACE.")
            .expect("a signature"),
        "INTERFACE pkg.IThing: METHOD PUBLIC VOID Run(). END INTERFACE."
    );
    assert_eq!(
        of("ENUM pkg.Color:\n  DEFINE ENUM Red Green = 4.\nEND ENUM.").expect("a signature"),
        "ENUM pkg.Color: DEFINE ENUM Red Green = 4. END ENUM."
    );
}

#[test]
fn an_include_is_part_of_the_signature() {
    let source = "CLASS pkg.Thing:\n  {members.i}\nEND CLASS.";
    let signed = |text: &str| with(source, &[("members.i", text)]).expect("a signature");
    let first =
        signed("DEFINE PUBLIC VARIABLE A AS INTEGER. DEFINE PRIVATE VARIABLE b AS INTEGER.");
    let second = signed("DEFINE PUBLIC VARIABLE A AS INT64. DEFINE PRIVATE VARIABLE b AS INTEGER.");
    assert_ne!(first, second);
    assert!(first.contains("VARIABLE b"), "{first}");
}

#[test]
fn a_substitution_in_a_body_is_no_matter() {
    let source = "&SCOPED-DEFINE n 1\nCLASS pkg.Thing:\n  METHOD PUBLIC VOID Run():\n    MESSAGE {&n}.\n  END METHOD.\nEND CLASS.";
    assert!(of(source).is_ok(), "{:?}", of(source));
}

#[test]
fn a_class_in_doubt_has_no_signature() {
    let class = |member: &str| format!("CLASS pkg.Thing:\n{member}\nEND CLASS.");
    let cases: [(&str, NoSignature); 9] = [
        ("{missing.i}", NoSignature::LostText),
        (
            "&IF DEFINED(x) = 0 &THEN DEFINE PUBLIC VARIABLE a AS INTEGER. &ENDIF",
            NoSignature::Conditional,
        ),
        (
            "&SCOPED-DEFINE t INTEGER\nDEFINE PUBLIC VARIABLE a AS {&t}.",
            NoSignature::Substitution,
        ),
        (
            "DEFINE PUBLIC VARIABLE a AS INTEGER {&nothing}.",
            NoSignature::Substitution,
        ),
        ("{typed.i INTEGER}", NoSignature::Substitution),
        (
            "DEFINE PUBLIC VARIABLE a AS INTEGER INITIAL \u{1}.",
            NoSignature::NotText,
        ),
        ("DEFINE PUBLIC VARIABLE .", NoSignature::Unparsed),
        ("METHOD PUBLIC VOID Run():", NoSignature::Unparsed),
        (
            "METHOD PUBLIC VOID Run():\n  MESSAGE method.\n  END METHOD.",
            NoSignature::Body,
        ),
    ];
    for (member, reason) in cases {
        let includes = [("typed.i", "DEFINE PUBLIC VARIABLE a AS {1}.")];
        assert_eq!(with(&class(member), &includes), Err(reason), "{member}");
    }
    assert_eq!(
        of("DEFINE VARIABLE a AS INTEGER."),
        Err(NoSignature::NotAClass)
    );
}

/// The verdict on a tree whose one body runs from the start of `source` to
/// `end`.
fn body_up_to(source: &str, end: &str) -> Result<(), NoSignature> {
    let unit = expand(source, &[], PreprocessMode::TrackBranches);
    let body = 0..u32::try_from(source.find(end).unwrap()).unwrap();
    check_bodies(source, unit.tokens(), std::slice::from_ref(&body))
}

#[test]
fn a_body_that_no_end_closes_is_in_doubt() {
    let source = "MESSAGE 1.\nMESSAGE 2.\nEND METHOD.";
    assert_eq!(body_up_to(source, "END"), Ok(()));
    assert_eq!(body_up_to(source, "MESSAGE 2"), Err(NoSignature::Body));
    for closes in [
        "END.",
        "END GET.",
        "END SET.",
        "END CONSTRUCTOR.",
        "END DESTRUCTOR.",
    ] {
        let source = format!("MESSAGE 1.\n{closes}");
        assert_eq!(body_up_to(&source, "END"), Ok(()), "{closes}");
    }
    for does_not in ["END CLASS.", "END PROCEDURE.", "END", "MESSAGE 2."] {
        let source = format!("MESSAGE 1.\n{does_not}");
        let end = does_not.split(' ').next().unwrap();
        let end = if end == "MESSAGE" { "MESSAGE 2" } else { end };
        assert_eq!(
            body_up_to(&source, end),
            Err(NoSignature::Body),
            "{does_not}"
        );
    }
}

#[test]
fn a_body_that_declares_a_member_is_in_doubt() {
    for member in [
        "DEFINE PRIVATE VARIABLE a AS INTEGER NO-UNDO.",
        "DEFINE STATIC VARIABLE a AS INTEGER NO-UNDO.",
        "DEFINE ABSTRACT PROPERTY a AS INTEGER GET.",
        "DEFINE OVERRIDE PROPERTY a AS INTEGER GET.",
        "DEFINE PROPERTY a AS INTEGER NO-UNDO GET. SET.",
        "DEF SERIALIZABLE PROPERTY a AS INTEGER NO-UNDO GET. SET.",
        "DEFINE EVENT Changed SIGNATURE VOID ().",
    ] {
        let source = format!("{member}\nEND METHOD.");
        assert_eq!(
            body_up_to(&source, "END METHOD"),
            Err(NoSignature::Body),
            "{member}"
        );
    }
}

#[test]
fn names_that_are_also_member_words_and_a_catch_leave_the_signature() {
    let source = "CLASS pkg.Thing:\n  METHOD PUBLIC VOID Run():\n    ttLog.event = ttLog.property.\n    CATCH e AS Progress.Lang.Error:\n      MESSAGE 1.\n    END CATCH.\n  END METHOD.\nEND CLASS.";
    assert!(of(source).is_ok(), "{:?}", of(source));
}

// A period or a colon with no white space behind it ends no statement, so the
// word behind it declares nothing.
#[test]
fn a_member_word_directly_behind_a_name_is_a_name() {
    for statement in [
        "ttRow.method = ttRow.private + ttRow.static.",
        "FIND FIRST ttRow WHERE ttRow.constructor = 1 NO-ERROR.",
        "MESSAGE obj:Method() obj:destructor obj:protected.",
        "MESSAGE Make():public Make():abstract list[1]:override THIS-OBJECT:package-private.",
        "MESSAGE db.ttRow.package-protected.",
    ] {
        let source = format!(
            "CLASS pkg.Thing:\n  METHOD PUBLIC VOID Run():\n    {statement}\n  END METHOD.\nEND CLASS."
        );
        assert!(of(&source).is_ok(), "{statement}: {:?}", of(&source));
    }
}

#[test]
fn a_member_word_that_may_not_be_a_name_leaves_the_body_in_doubt() {
    for statement in [
        "MESSAGE method.",
        "MESSAGE obj: method.",
        "MESSAGE obj :method.",
        "MESSAGE obj:/* c */method.",
        "MESSAGE obj/* c */:method.",
        "MESSAGE obj::private.",
        "MESSAGE 1.method.",
        "END.METHOD PUBLIC VOID More().",
        "END METHOD.METHOD PUBLIC VOID More().",
        "END GET.PRIVATE SET.",
        "PUBLIC.STATIC VOID More().",
        "MESSAGE obj:public:protected.",
    ] {
        let source = format!("MESSAGE 0.\n{statement}\nEND METHOD.\n/*last*/");
        assert_eq!(
            body_up_to(&source, "\nEND METHOD.\n/*last*/"),
            Err(NoSignature::Body),
            "{statement}"
        );
    }
}

#[test]
fn an_expansion_that_tracks_no_branch_has_no_signature() {
    let unit = expand(CLASS, &[], PreprocessMode::Expand);
    assert_eq!(signature(&unit), Err(NoSignature::Conditional));
}
