//! DB010 `condition-always-false` through `oxabl check`: a `FALSE` that a
//! `{&name}`, an include argument or an `&IF` branch gave is a build choice, and
//! only one written by hand outside them is reported.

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
    for condition in [
        "{&flag}",
        "{&debug}",
        "n > 0 AND {&debug}",
        "n > 0 AND {&flag}",
        "NOT {&on}",
        "{&whole}",
    ] {
        let main = format!(
            "{HEAD}&SCOPED-DEFINE flag FALSE\n&GLOBAL-DEFINE debug false\n&SCOPED-DEFINE on TRUE\n\
             &SCOPED-DEFINE whole n > 0 AND FALSE\nIF {condition} THEN MESSAGE n.\n"
        );
        assert_eq!(reported(&main, ""), Vec::<usize>::new(), "{condition}");
    }
}

#[test]
fn an_include_argument_is_configuration() {
    // The condition starts in `main.p`, where the finding would be.
    for (include, reference) in [("{1}", "{inc.i FALSE}"), ("{&flag}", "{inc.i &flag=NO}")] {
        let main = format!("{HEAD}IF n > 0 AND {reference} THEN MESSAGE n.\n");
        assert_eq!(reported(&main, include), Vec::<usize>::new(), "{reference}");
    }
}

#[test]
fn a_reference_with_no_value_is_silent() {
    let main = format!("{HEAD}IF FALSE {{&or-more}} THEN MESSAGE n.\n");
    assert_eq!(reported(&main, ""), Vec::<usize>::new());
}

#[test]
fn a_false_that_a_branch_supplies_is_a_build_choice() {
    for chosen in [
        // The `&ELSE` branch.
        "&IF DEFINED(x) &THEN\nIF n > 0\n&ELSE\nIF (FALSE)\n&ENDIF\nTHEN MESSAGE n.\n",
        // The `&THEN` branch.
        "&IF DEFINED(x) = 0 &THEN\nIF FALSE\n&ELSE\nIF n > 0\n&ENDIF\nTHEN MESSAGE n.\n",
        "&IF DEFINED(x) &THEN\n&ELSEIF 1 = 1 &THEN\nIF FALSE THEN MESSAGE n.\n&ENDIF\n",
        "IF n > 0\n&IF DEFINED(x) = 0 &THEN AND FALSE &ENDIF\nTHEN MESSAGE n.\n",
        // A chain inside a chain.
        "&IF 1 = 1 &THEN\n&IF 1 = 1 &THEN\n&ENDIF\nIF FALSE THEN MESSAGE n.\n&ENDIF\n",
    ] {
        let main = format!("{HEAD}{chosen}");
        assert_eq!(reported(&main, ""), Vec::<usize>::new(), "{chosen}");
    }
    // The branch of an include that gives part of a condition.
    let include = "&IF DEFINED(x) = 0 &THEN FALSE &ENDIF\n";
    let main = format!("{HEAD}IF n > 0 AND {{inc.i}} THEN MESSAGE n.\n");
    assert_eq!(reported(&main, include), Vec::<usize>::new(), "include");
}

#[test]
fn a_condition_that_an_optional_branch_extends_is_silent() {
    for extended in [
        "IF FALSE\n&IF DEFINED(x) &THEN OR n > 0 &ENDIF\nTHEN MESSAGE n.\n",
        "IF\n&IF DEFINED(x) &THEN n > 0 OR &ENDIF\nFALSE THEN MESSAGE n.\n",
        "DO WHILE FALSE &IF DEFINED(x) &THEN OR n > 0 &ENDIF:\nEND.\n",
        // The chain starts inside the condition and ends after the statement.
        "IF FALSE\n&IF DEFINED(x) &THEN OR n > 0 THEN MESSAGE 1.\n\
         &ELSE THEN MESSAGE n.\n&ENDIF\n",
        // The chain ends inside the condition.
        "&IF DEFINED(x) &THEN IF n > 0 OR &ELSE IF &ENDIF FALSE THEN MESSAGE n.\n",
    ] {
        let main = format!("{HEAD}{extended}");
        assert_eq!(reported(&main, ""), Vec::<usize>::new(), "{extended}");
    }
}

#[test]
fn plain_text_beside_a_chain_keeps_its_finding() {
    // A skipped branch and a taken one, before and after, neither of which
    // touches the condition.
    let around = "&IF DEFINED(x) &THEN\nn = 1.\nIF TRUE THEN n = 2.\n&ENDIF\n\
                  &IF 1 = 1 &THEN\nn = 3.\n&ENDIF\n";
    for plain in [
        "IF FALSE THEN MESSAGE n.",
        "IF n > 0 AND FALSE THEN MESSAGE n.",
    ] {
        let main = format!("{HEAD}{around}{plain}\n{around}");
        assert_eq!(reported(&main, ""), [9], "{plain}");
    }
    let body = format!("{HEAD}IF FALSE THEN DO:\n&IF 1 = 1 &THEN\n    n = 1.\n&ENDIF\nEND.\n");
    assert_eq!(reported(&body, ""), [2], "a chain in the block");
}

#[test]
fn a_released_buffer_in_a_branch_keeps_its_finding() {
    let main = "DEFINE TEMP-TABLE tt NO-UNDO FIELD k AS INTEGER.\nDEFINE BUFFER b FOR tt.\n\
                &IF 1 = 1 &THEN\nRELEASE b.\nIF AVAILABLE b THEN MESSAGE 1.\n&ENDIF\n";
    assert_eq!(reported(main, ""), [5]);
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
