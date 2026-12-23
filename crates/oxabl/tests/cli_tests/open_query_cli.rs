//! `oxabl check --json` over `OPEN QUERY`: a name in the statement is read where
//! it is written, a wrong name is reported there, and a name that needs a fact
//! oxabl does not have is silent.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

const CONFIG: &str = "[workspace]\nname = \"queries\"\n\
    [workspace.schema]\nfiles = [\"db.df\"]\n";

const SCHEMA: &str = "ADD TABLE \"Customer\"\n\n\
    ADD FIELD \"CustNum\" OF \"Customer\" AS integer\n\n\
    ADD FIELD \"Name\" OF \"Customer\" AS character\n\n";

const DEFINITIONS: &str = "DEFINE TEMP-TABLE tt FIELD nm AS CHARACTER FIELD numb AS INTEGER.\n\
    DEFINE BUFFER btt FOR tt.\n\
    DEFINE BUFFER bCust FOR Customer.\n\
    DEFINE QUERY q FOR tt, btt, Customer, bCust.\n";

/// `check --json` over `DEFINITIONS` and `body`: each finding as `(code, text
/// at its span)`, and the count of symbols that could not be judged.
fn check(body: &str) -> (Vec<(String, String)>, u64) {
    check_project(CONFIG, SCHEMA, body)
}

fn check_project(config: &str, schema: &str, body: &str) -> (Vec<(String, String)>, u64) {
    let tmp = TempDir::new().unwrap();
    let source = format!("{DEFINITIONS}{body}");
    fs::write(tmp.path().join("oxabl.toml"), config).unwrap();
    fs::write(tmp.path().join("db.df"), schema).unwrap();
    fs::write(tmp.path().join("main.p"), &source).unwrap();

    let out = Command::new(env!("CARGO_BIN_EXE_oxabl"))
        .current_dir(tmp.path())
        .args(["check", "--json", "--no-format", "main.p"])
        .output()
        .unwrap();
    let json: Value = serde_json::from_slice(&out.stdout)
        .unwrap_or_else(|error| panic!("not JSON ({error}): {out:?}"));
    assert_eq!(json["failures"], serde_json::json!([]), "{json}");
    let offset = |value: &Value| usize::try_from(value.as_u64().unwrap()).unwrap();
    let findings = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            let span = offset(&d["span"]["start"])..offset(&d["span"]["end"]);
            (
                d["code"].as_str().unwrap().to_owned(),
                source[span].to_owned(),
            )
        })
        .collect();
    (findings, json["unjudged_symbols"].as_u64().unwrap())
}

fn finding(code: &str, text: &str) -> (String, String) {
    (code.to_owned(), text.to_owned())
}

/// The variables share their names with fields that the query names, so only a
/// pass that knows which names are fields can judge them.
#[test]
fn a_query_does_not_hide_an_unused_variable_or_a_dead_store() {
    let (findings, unjudged) = check(
        "DEFINE VARIABLE nm AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE numb AS INTEGER NO-UNDO.\n\
         DEFINE VARIABLE cFind AS CHARACTER NO-UNDO.\n\
         DEFINE VARIABLE iRows AS INTEGER NO-UNDO.\n\
         numb = 1.\n\
         cFind = \"a\".\n\
         iRows = 5.\n\
         OPEN QUERY q FOR EACH tt WHERE tt.nm = cFind BY tt.numb MAX-ROWS iRows.\n",
    );
    assert_eq!(
        findings,
        [finding("LINT0002", "nm"), finding("LINT0006", "numb")]
    );
    assert_eq!(unjudged, 0);
}

#[test]
fn a_wrong_name_in_a_query_is_reported_where_it_is_written() {
    for (statement, code, name) in [
        ("FOR EACH tt WHERE nope = 1.", "LINT0001", "nope"),
        ("FOR EACH tt WHERE tt.nm = nope.", "LINT0001", "nope"),
        ("FOR EACH tt BY nope.", "LINT0001", "nope"),
        (
            "FOR EACH tt, EACH btt OF tt MAX-ROWS nope.",
            "LINT0001",
            "nope",
        ),
        (
            "PRESELECT EACH tt, FIRST btt WHERE btt.numb = nope OUTER-JOIN.",
            "LINT0001",
            "nope",
        ),
        (
            "FOR EACH Customer WHERE CustNumx = 1.",
            "LINT0001",
            "CustNumx",
        ),
        (
            "FOR EACH Customer WHERE Customer.CustNumx = 1.",
            "LINT0003",
            "CustNumx",
        ),
    ] {
        let (findings, _) = check(&format!("OPEN QUERY q {statement}\n"));
        assert_eq!(findings, [finding(code, name)], "{statement}");
    }
}

#[test]
fn a_name_that_needs_a_missing_fact_is_silent() {
    for statement in [
        // Fields of the buffers of the query, qualified and bare.
        "OPEN QUERY q FOR EACH Customer WHERE CustNum = 1 BY Name.",
        "OPEN QUERY q FOR EACH btt WHERE nm = \"\", EACH bCust WHERE bCust.CustNum = btt.numb.",
        // A table that the schema does not have can own each bare name.
        "OPEN QUERY q FOR EACH Unheard WHERE whatever = 1 BY other.",
        // A query that the file does not declare, such as a shared one.
        "OPEN QUERY elsewhere FOR EACH tt.",
        // Text that the file does not show.
        "OPEN QUERY q FOR EACH tt WHERE {&cond}.",
        "OPEN QUERY q FOR EACH tt WHERE tt.nm = \"\" AND {&cond} BY {&sort}.",
    ] {
        let (findings, _) = check(&format!("{statement}\n"));
        assert_eq!(findings, [], "{statement}");
    }
}

/// `OPEN QUERY` reads no record into a buffer that only its `WHERE` names, so
/// what is known about the fields of that buffer is the same after it.
#[test]
fn a_query_keeps_what_is_known_about_a_field_of_a_buffer_it_names() {
    let config = format!("{CONFIG}[workspace.lint]\nenable = [\"strict.nulls\"]\n");
    let schema = format!("{SCHEMA}ADD FIELD \"Quota\" OF \"Customer\" AS integer\n  INITIAL ?\n\n");
    let open = "OPEN QUERY q FOR EACH tt WHERE tt.numb = bCust.CustNum.\n";
    let used = "iLeft = bCust.Quota - iTotal.\nMESSAGE iLeft.\n";
    let guard = "IF bCust.Quota = ? THEN RETURN.\n";
    let find = "DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n\
        DEFINE VARIABLE iLeft AS INTEGER NO-UNDO.\n\
        FIND FIRST bCust NO-LOCK.\n";
    let each = "DEFINE VARIABLE iTotal AS INTEGER NO-UNDO.\n\
        DEFINE VARIABLE iLeft AS INTEGER NO-UNDO.\n\
        FOR EACH bCust NO-LOCK:\n";
    let unguarded = [finding("NL004", "bCust.Quota")];
    for (body, expected) in [
        (format!("{find}{open}{used}"), &unguarded[..]),
        (format!("{each}{open}{used}END.\n"), &unguarded[..]),
        (format!("{find}{guard}{open}{used}"), &[][..]),
        (format!("{find}{open}{guard}{used}"), &[][..]),
        (format!("{find}bCust.Quota = 1.\n{open}{used}"), &[][..]),
    ] {
        let (findings, _) = check_project(&config, &schema, &body);
        assert_eq!(findings, expected, "{body}");
    }
}

/// A head that is not modelled stays a skipped statement: no parse error, its
/// names are not judged, and the next statement is read.
#[test]
fn a_head_that_is_not_modelled_stays_skipped_and_ends_at_its_period() {
    for statement in [
        "OPEN QUERY q {&phrase} held.",
        "OPEN QUERY q FOR EACH tt WHERE tt.numb = held SOMETHING-NEW.",
        "OPEN QUERY q FOR FIRST tt WHERE tt.numb = held.",
    ] {
        let (findings, unjudged) = check(&format!(
            "DEFINE VARIABLE held AS INTEGER NO-UNDO.\n{statement}\nMESSAGE after.\n"
        ));
        assert_eq!(findings, [finding("LINT0001", "after")], "{statement}");
        assert_eq!(unjudged, 1, "{statement}");
    }
}
