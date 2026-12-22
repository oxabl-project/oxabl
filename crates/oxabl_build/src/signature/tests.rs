use std::path::PathBuf;
use std::sync::Arc;

use oxabl_analyze::{PreprocessMode, expand_source_tracking};
use oxabl_common::FileId;
use oxabl_pipeline::ExpandedUnit;
use oxabl_workspace::{InMemoryFileSystem, PreprocessorConfig};

use super::{NoSignature, signature};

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
fn a_signature_is_the_declarations_without_bodies_and_private_members() {
    assert_eq!(
        of(CLASS).expect("a signature"),
        "USING Progress.Lang.*. CLASS pkg.Thing INHERITS pkg.Base IMPLEMENTS pkg.IThing: \
         DEFINE PUBLIC VARIABLE Seen AS INTEGER NO-UNDO INITIAL 7. \
         DEFINE PRIVATE TEMP-TABLE ttRow FIELD RowNum AS INTEGER. \
         DEFINE PUBLIC EVENT Changed SIGNATURE VOID (INPUT what AS CHARACTER). \
         DEFINE PUBLIC PROPERTY Label AS CHARACTER NO-UNDO GET: END GET. PRIVATE SET. \
         CONSTRUCTOR PUBLIC Thing(INPUT n AS INTEGER): END CONSTRUCTOR. \
         METHOD PUBLIC INTEGER Total(INPUT a AS INTEGER): END METHOD. \
         DESTRUCTOR PUBLIC Thing(): END DESTRUCTOR. END CLASS."
    );
}

#[test]
fn a_body_a_comment_and_a_private_member_keep_the_signature() {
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
    keeps("hidden AS CHARACTER", "hidden AS INTEGER");
    keeps(
        "METHOD PRIVATE VOID Helper():",
        "METHOD PRIVATE INTEGER Helper(INPUT x AS DATE):",
    );
    keeps(
        "    DEFINE PRIVATE VARIABLE hidden AS CHARACTER NO-UNDO.\n    DEFINE VARIABLE alsoHidden AS CHARACTER NO-UNDO.\n",
        "    DEFINE VARIABLE alsoHidden AS CHARACTER NO-UNDO.\n    DEFINE PRIVATE VARIABLE hidden AS CHARACTER NO-UNDO.\n",
    );
    keeps(
        "    CONSTRUCTOR",
        "    DEFINE PRIVATE PROPERTY Own AS INTEGER NO-UNDO GET. SET.\n    CONSTRUCTOR",
    );
    keeps(
        "    CONSTRUCTOR",
        "    VAR PRIVATE INTEGER one, two.\n    CONSTRUCTOR",
    );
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
fn a_private_member_that_kept_text_names_stays() {
    let source = r#"
CLASS pkg.Thing:
    DEFINE PRIVATE VARIABLE model AS DECIMAL NO-UNDO.
    DEFINE PRIVATE VARIABLE unused AS DECIMAL NO-UNDO.
    DEFINE PRIVATE VARIABLE second LIKE model.
    DEFINE PUBLIC VARIABLE Seen LIKE Second.
END CLASS.
"#;
    let signed = of(source).expect("a signature");
    assert!(signed.contains("model AS DECIMAL"), "{signed}");
    assert!(signed.contains("second LIKE model"), "{signed}");
    assert!(!signed.contains("unused"), "{signed}");
}

#[test]
fn an_overload_of_a_public_name_stays_without_its_body() {
    let source = r#"
CLASS pkg.Thing:
    METHOD PUBLIC VOID Put(INPUT a AS DECIMAL):
    END METHOD.
    METHOD PRIVATE VOID put(INPUT a AS INTEGER):
        a = 1.
    END METHOD.
END CLASS.
"#;
    let signed = of(source).expect("a signature");
    assert!(
        signed.contains("PRIVATE VOID put(INPUT a AS INTEGER): END METHOD."),
        "{signed}"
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
    assert!(!first.contains("VARIABLE b"), "{first}");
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
            "METHOD PUBLIC VOID Run():\n  obj:Method().\n  END METHOD.",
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

#[test]
fn an_expansion_that_tracks_no_branch_has_no_signature() {
    let unit = expand(CLASS, &[], PreprocessMode::Expand);
    assert_eq!(signature(&unit), Err(NoSignature::Conditional));
}
