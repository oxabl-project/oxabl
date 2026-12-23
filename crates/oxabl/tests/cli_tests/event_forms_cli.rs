//! The forms of `DEFINE EVENT` that the OpenEdge 12.8 compiler accepts: no
//! `SIGNATURE` word, `OVERRIDE` on either side of the access mode, and the
//! parameters of a signature, which have no body that could use them.

use std::fs;
use std::process::{Command, Output};

use serde_json::Value;
use tempfile::TempDir;

use crate::common::builtin_classes_ws::CONFIG_STRICT;

const BASE: &str = "CLASS app.Base ABSTRACT:\n\
    \x20   DEFINE PUBLIC ABSTRACT EVENT Changed SIGNATURE VOID (INPUT i AS INTEGER).\n\
    \n\
    \x20   DEFINE PUBLIC ABSTRACT EVENT Moved VOID (OUTPUT o AS INTEGER).\n\
    \n\
    \x20   DEFINE PUBLIC ABSTRACT EVENT Closed VOID ().\n\
    END CLASS.\n";

const DERIVED: &str = "CLASS app.Derived INHERITS app.Base:\n\
    \x20   DEFINE PUBLIC OVERRIDE EVENT Changed SIGNATURE VOID (INPUT i AS INTEGER).\n\
    \n\
    \x20   DEFINE OVERRIDE PUBLIC EVENT Moved VOID (OUTPUT o AS INTEGER).\n\
    \n\
    \x20   DEFINE OVERRIDE EVENT Closed VOID ().\n\
    \n\
    \x20   DEFINE PUBLIC EVENT Other VOID (INPUT j AS INTEGER).\n\
    END CLASS.\n";

const IFACE: &str = "INTERFACE app.IWatched:\n\
    \x20   DEFINE PUBLIC EVENT Saved VOID (INPUT i AS INTEGER).\n\
    \n\
    \x20   DEFINE PUBLIC EVENT Lost SIGNATURE VOID (INPUT i AS INTEGER).\n\
    END INTERFACE.\n";

/// `oxabl check --json` of the class files, with the `strict.calls` rules.
fn check(files: &[(&str, &str)]) -> (Output, Value) {
    let dir = TempDir::new().unwrap();
    fs::create_dir(dir.path().join("app")).unwrap();
    fs::write(dir.path().join("oxabl.toml"), CONFIG_STRICT).unwrap();
    for (file, text) in files {
        fs::write(dir.path().join(file), text).unwrap();
    }
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .args(["check", "--json", "."])
        .current_dir(dir.path())
        .output()
        .unwrap();
    let report: Value = serde_json::from_slice(&out.stdout).unwrap_or_else(|e| {
        panic!(
            "stdout is not JSON ({e}): {}",
            String::from_utf8_lossy(&out.stderr)
        )
    });
    (out, report)
}

#[test]
fn every_form_of_an_event_is_read_formatted_and_has_no_finding() {
    let (out, report) = check(&[
        ("app/Base.cls", BASE),
        ("app/Derived.cls", DERIVED),
        ("app/IWatched.cls", IFACE),
    ]);
    assert_eq!(report["diagnostics"], Value::Array(Vec::new()), "{report}");
    assert!(out.status.success(), "{report}");
}

#[test]
fn an_event_needs_void_with_or_without_signature() {
    for header in ["E (INPUT i AS INTEGER)", "E SIGNATURE (INPUT i AS INTEGER)"] {
        let class = format!("CLASS app.C:\n    DEFINE PUBLIC EVENT {header}.\nEND CLASS.\n");
        let (_, report) = check(&[("app/C.cls", &class)]);
        let first = report["diagnostics"][0]["message"].as_str();
        assert!(
            first.is_some_and(|found| found.starts_with("Expected VOID")),
            "{header}: {report}"
        );
    }
}
