//! A class name written as a string, and a `DELEGATE` event, through
//! `oxabl check`. The quoted names follow what OpenEdge 12.8.9 does with a
//! synthetic file of the same shape. It parsed each `DELEGATE` form too, but
//! took no type that was tried as a delegate type.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n";

/// The findings of `rel` as `(code, the text at its span)`, without the ones of
/// the format check and of unused symbols.
#[track_caller]
fn findings(rel: &str, text: &str) -> Vec<(String, String)> {
    let dir = TempDir::new().unwrap();
    let write = |rel: &str, text: &str| {
        let path = dir.path().join(rel);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, text).unwrap();
    };
    write("oxabl.toml", CONFIG);
    write("ap/Base.cls", "CLASS ap.Base:\nEND CLASS.\n");
    write("ap/IThing.cls", "INTERFACE ap.IThing:\nEND INTERFACE.\n");
    write(rel, text);
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--json", "--no-format", rel])
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout);
    let v: Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("stdout is not JSON ({e}):\n{stdout}"));
    assert!(
        v["failures"].as_array().is_some_and(|f| f.is_empty()),
        "the file was not checked:\n{stdout}"
    );
    v["diagnostics"]
        .as_array()
        .expect("diagnostics array")
        .iter()
        .filter(|d| !matches!(d["code"].as_str(), Some("LINT0002" | "LINT0006")))
        .map(|d| {
            let start = d["span"]["start"].as_u64().unwrap() as usize;
            let end = d["span"]["end"].as_u64().unwrap() as usize;
            (
                d["code"].as_str().unwrap().to_string(),
                text[start..end].to_string(),
            )
        })
        .collect()
}

#[track_caller]
fn silent(rel: &str, text: &str) {
    assert_eq!(findings(rel, text), [], "{text}");
}

#[test]
fn a_quoted_name_of_a_class_that_exists_is_read_as_the_name() {
    for text in [
        "CLASS Thing INHERITS \"ap.Base\":\nEND CLASS.\n",
        "CLASS Thing INHERITS 'ap.Base':U:\nEND CLASS.\n",
        "CLASS Thing IMPLEMENTS \"ap.IThing\":\nEND CLASS.\n",
        "CLASS \"Thing\":\nEND CLASS.\n",
        "INTERFACE \"Thing\" INHERITS \"ap.IThing\":\nEND INTERFACE.\n",
    ] {
        silent("Thing.cls", text);
    }
    for text in [
        "DEFINE VARIABLE o AS CLASS \"ap.Base\" NO-UNDO.\n",
        "DEFINE VARIABLE o AS 'ap.Base' NO-UNDO.\no = NEW 'ap.Base'().\n",
        "DEFINE VARIABLE o AS ap.Base NO-UNDO.\no = NEW \"ap.Base\":U ().\n",
        "USING \"ap.*\" FROM PROPATH.\nDEFINE VARIABLE o AS Base NO-UNDO.\n",
        "USING \"ap\".*.\nDEFINE VARIABLE o AS Base NO-UNDO.\n",
        "USING \"ap.Base\".\nDEFINE VARIABLE o AS Base NO-UNDO.\n",
        "FUNCTION f RETURNS \"ap.Base\" (p AS \"ap.Base\"):\n    RETURN p.\nEND FUNCTION.\n",
        "DEFINE VARIABLE i AS \"INTEGER\" NO-UNDO.\ni = 1.\n",
    ] {
        silent("p.p", text);
    }
}

#[test]
fn a_quoted_name_of_a_missing_class_is_reported_between_the_quotes() {
    let missing = |text: &str| {
        assert_eq!(
            findings("Thing.cls", text),
            [("LINT0001".to_string(), "ap.Nope".to_string())],
            "{text}"
        );
    };
    missing("CLASS Thing INHERITS \"ap.Nope\":\nEND CLASS.\n");
    missing("CLASS Thing IMPLEMENTS \"ap.Nope\":\nEND CLASS.\n");
    missing("CLASS Thing:\n    DEFINE VARIABLE o AS CLASS \"ap.Nope\" NO-UNDO.\nEND CLASS.\n");
    missing("CLASS Thing:\n    DEFINE VARIABLE o AS \"ap.Nope\" NO-UNDO.\nEND CLASS.\n");
}

#[test]
fn a_quoted_class_name_is_checked_against_the_file() {
    assert_eq!(
        findings("Thing.cls", "CLASS \"Other\":\nEND CLASS.\n"),
        [("LINT0009".to_string(), "Other".to_string())]
    );
}

#[test]
fn the_type_of_a_delegate_event_is_a_class_name() {
    let event = |spec: &str| {
        let text =
            format!("CLASS Thing:\n    DEFINE PUBLIC EVENT Changed DELEGATE {spec}.\nEND CLASS.\n");
        findings("Thing.cls", &text)
    };
    for spec in [
        "ap.Base",
        "CLASS ap.Base",
        "\"ap.Base\"",
        "System.EventHandler",
        "CLASS System.EventHandler<System.EventArgs>",
    ] {
        assert_eq!(event(spec), [], "{spec}");
    }
    for spec in ["ap.Nope", "CLASS ap.Nope", "CLASS \"ap.Nope\""] {
        assert_eq!(
            event(spec),
            [("LINT0001".to_string(), "ap.Nope".to_string())],
            "{spec}"
        );
    }
}
