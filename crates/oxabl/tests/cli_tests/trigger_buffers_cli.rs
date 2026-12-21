//! The `NEW BUFFER` and `OLD BUFFER` names of an `ON ... OF` trigger are buffers of its
//! table in the trigger body, and only there.

use std::process::Command;

const OXABL_BIN: &str = env!("CARGO_BIN_EXE_oxabl");

const CONFIG: &str = "[workspace]\nname = \"triggers\"\n[workspace.schema]\nfiles = [\"s.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"acct\"\nADD FIELD \"ka\" OF \"acct\" AS character\n\
    ADD TABLE \"other\"\nADD FIELD \"kb\" OF \"other\" AS character\n";

/// The findings of `oxabl check` for `source`, as `line:column code name`.
#[track_caller]
fn findings(source: &str) -> Vec<String> {
    let dir = tempfile::tempdir().unwrap();
    for (name, text) in [("oxabl.toml", CONFIG), ("s.df", SCHEMA), ("t.p", source)] {
        std::fs::write(dir.path().join(name), text).unwrap();
    }
    let output = Command::new(OXABL_BIN)
        .args(["check", "--no-format", "t.p"])
        .current_dir(dir.path())
        .output()
        .unwrap();
    assert!(
        matches!(output.status.code(), Some(0 | 1)),
        "{:?}: {}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    text.lines()
        .filter_map(|line| {
            let line = line.strip_prefix("t.p:")?;
            let (at, rest) = line.split_once(": ")?;
            let code = rest.split_once('[')?.1.split_once(']')?.0;
            let name = rest.split('`').nth(1).unwrap_or("");
            Some(format!("{at} {code} {name}"))
        })
        .collect()
}

#[test]
fn the_buffer_names_of_a_trigger_are_buffers_of_its_table() {
    for source in [
        "ON WRITE OF acct NEW BUFFER nb OLD BUFFER ob DO:\n  DISPLAY nb.ka ob.ka.\nEND.\n",
        "ON WRITE OF acct NEW nb OLD ob DO:\n  DISPLAY nb.ka ob.ka.\nEND.\n",
        "ON WRITE OF acct OLD ob DO:\n  DISPLAY ob.ka.\nEND.\n",
        "ON WRITE OF s.acct NEW BUFFER nb DO:\n  DISPLAY nb.ka.\nEND.\n",
        "ON WRITE OF acct NEW nb DISPLAY nb.ka.\n",
        "ON WRITE OF acct NEW nb OLD ob DO:\nEND.\n",
        "ON WRITE OF acct NEW nb OVERRIDE DO:\n  DISPLAY nb.ka.\nEND.\n",
        "ON WRITE OF acct NEW nb DO:\n  DISPLAY nb.ka.\nEND.\n\
         ON WRITE OF other NEW nb DO:\n  DISPLAY nb.kb.\nEND.\n",
        "PROCEDURE p:\n  ON WRITE OF acct NEW nb DO:\n    DO:\n      DISPLAY nb.ka.\n    END.\n  \
         END.\nEND PROCEDURE.\n",
        "TRIGGER PROCEDURE FOR WRITE OF acct NEW BUFFER nb OLD BUFFER ob.\n\
         DISPLAY nb.ka ob.ka.\n",
    ] {
        assert_eq!(findings(source), Vec::<String>::new(), "{source}");
    }
}

#[test]
fn a_field_that_the_table_does_not_have_is_reported() {
    assert_eq!(
        findings("ON WRITE OF acct NEW nb OLD ob DO:\n  DISPLAY nb.zz ob.kb.\nEND.\n"),
        ["2:14 LINT0003 zz", "2:20 LINT0003 kb"]
    );
    assert_eq!(
        findings("ON CHOOSE OF SELF DO:\n  DISPLAY acct.zz.\nEND.\n"),
        ["2:16 LINT0003 zz"]
    );
}

#[test]
fn the_names_end_with_the_trigger_body() {
    let found = findings(
        "ON WRITE OF acct NEW nb OLD ob DO:\n  DISPLAY nb.ka ob.ka.\nEND.\n\
         DISPLAY nb.ka.\nDISPLAY ob.ka.\n",
    );
    for line in [4, 5] {
        let undefined = format!("{line}:9 LINT0001");
        assert!(
            found.iter().any(|finding| finding.starts_with(&undefined)),
            "{found:?}"
        );
    }
    assert!(
        found
            .iter()
            .all(|finding| finding.starts_with("4:") || finding.starts_with("5:")),
        "{found:?}"
    );
}

#[test]
fn a_trigger_name_hides_a_buffer_of_the_file_only_in_the_body() {
    assert_eq!(
        findings(
            "DEFINE BUFFER nb FOR other.\n\
             ON WRITE OF acct NEW nb DO:\n  DISPLAY nb.ka.\nEND.\n\
             FIND FIRST nb NO-LOCK NO-ERROR.\nDISPLAY nb.kb.\n"
        ),
        Vec::<String>::new()
    );
}
