//! DB010 `condition-always-false` through `oxabl check`: a `FALSE` that the
//! preprocessor gave is configuration, and only one written by hand is
//! reported.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

/// The lines of `main.p` that DB010 reports, with `inc.i` beside it.
#[track_caller]
fn reported(main: &str, include: &str) -> Vec<usize> {
    let dir = TempDir::new().unwrap();
    for (name, text) in [
        (
            "oxabl.toml",
            "[workspace]\nname = \"t\"\n\n[workspace.sources]\ninclude_paths = [\".\"]\n\n\
             [workspace.lint]\nenable = [\"strict.access\"]\n",
        ),
        ("main.p", main),
        ("inc.i", include),
    ] {
        fs::write(dir.path().join(name), text).unwrap();
    }
    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(dir.path())
        .args(["check", "--json", "--no-format", "main.p"])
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
        .filter(|d| d["code"] == "DB010")
        .map(|d| {
            let start = d["span"]["start"].as_u64().unwrap() as usize;
            main[..start].lines().count()
        })
        .collect()
}

const HEAD: &str = "DEFINE VARIABLE n AS INTEGER NO-UNDO.\n";

#[test]
fn a_false_written_by_hand_is_reported() {
    let main = format!("{HEAD}IF n > 0 AND FALSE THEN MESSAGE n.\n");
    assert_eq!(reported(&main, ""), [2]);
}

#[test]
fn a_preprocessor_name_is_configuration() {
    for condition in ["{&flag}", "n > 0 AND {&flag}", "NOT {&on}", "{&whole}"] {
        let main = format!(
            "{HEAD}&SCOPED-DEFINE flag FALSE\n&SCOPED-DEFINE on TRUE\n\
             &SCOPED-DEFINE whole n > 0 AND FALSE\nIF {condition} THEN MESSAGE n.\n"
        );
        assert_eq!(reported(&main, ""), Vec::<usize>::new(), "{condition}");
    }
}

#[test]
fn an_include_argument_is_configuration() {
    let include = "IF {1} THEN MESSAGE 1.\nIF {&flag} THEN MESSAGE 2.\n";
    let main = format!("{HEAD}{{inc.i FALSE &flag=NO}}\n{{inc.i &flag=FALSE FALSE}}\n");
    assert_eq!(reported(&main, include), Vec::<usize>::new());
}

#[test]
fn a_reference_with_no_value_is_silent() {
    let main = format!("{HEAD}IF FALSE {{&or-more}} THEN MESSAGE n.\n");
    assert_eq!(reported(&main, ""), Vec::<usize>::new());
}

#[test]
fn a_switch_the_preprocessor_chose_is_silent() {
    let main = format!(
        "{HEAD}&IF DEFINED(debug) &THEN\nIF TRUE THEN\n&ELSE\nIF FALSE THEN\n&ENDIF\n    \
         MESSAGE n.\n"
    );
    assert_eq!(reported(&main, ""), Vec::<usize>::new());
}

#[test]
fn a_record_found_in_a_skipped_branch_is_silent() {
    let body = |skipped: &str| {
        format!(
            "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\nDEFINE BUFFER b FOR tt.\n\
             RELEASE b.\n&IF DEFINED(x) &THEN\n{skipped}\n&ENDIF\n\
             IF AVAILABLE b THEN MESSAGE 1.\n"
        )
    };
    assert_eq!(reported(&body("MESSAGE 2."), ""), [7]);
    assert_eq!(reported(&body("FIND FIRST b."), ""), Vec::<usize>::new());
}
