//! `oxabl check --json` over `database.buffer`: a database name in front of a
//! named buffer for a table of that database names the buffer and its fields.

use std::fs;
use std::process::Command;

use serde_json::Value;
use tempfile::TempDir;

const ONE_DATABASE: &str = "[workspace]\nname = \"buffers\"\n\
    [workspace.schema]\nfiles = [\"app.df\"]\n";

const TWO_DATABASES: &str = "[workspace]\nname = \"buffers\"\n\
    [workspace.schema]\nfiles = [\"app.df\", \"stock.df\"]\n\
    [workspace.preprocessor]\ndatabases = [\"app\", \"stock\"]\n";

const APP_SCHEMA: &str = "ADD TABLE \"customer\"\n\n\
    ADD FIELD \"name\" OF \"customer\" AS character\n\n\
    ADD TABLE \"order\"\n\n\
    ADD FIELD \"total\" OF \"order\" AS integer\n\n";

const STOCK_SCHEMA: &str = "ADD TABLE \"item\"\n\n\
    ADD FIELD \"name\" OF \"item\" AS character\n\n";

const DEFINITIONS: &str = "DEFINE BUFFER b FOR app.customer.\n\
    DEFINE TEMP-TABLE tt FIELD name AS CHARACTER.\n\
    DEFINE BUFFER btt FOR tt.\n";

/// `check --json` over `DEFINITIONS` and `body`: each finding as `(code, text at
/// its span)`.
fn check(config: &str, body: &str) -> Vec<(String, String)> {
    let tmp = TempDir::new().unwrap();
    let source = format!("{DEFINITIONS}{body}\n");
    fs::write(tmp.path().join("oxabl.toml"), config).unwrap();
    fs::write(tmp.path().join("app.df"), APP_SCHEMA).unwrap();
    fs::write(tmp.path().join("stock.df"), STOCK_SCHEMA).unwrap();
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
    json["diagnostics"]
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
        .collect()
}

fn finding(code: &str, text: &str) -> (String, String) {
    (code.to_owned(), text.to_owned())
}

#[test]
fn a_named_buffer_behind_its_database_name_is_that_buffer() {
    for config in [ONE_DATABASE, TWO_DATABASES] {
        for statement in [
            "MESSAGE app.b.name.",
            "FOR EACH b WHERE app.b.name = \"x\": END.",
            "OPEN QUERY q FOR EACH b BY app.b.name.",
            "ASSIGN app.b.name = \"x\".",
            "FIND FIRST app.b.",
            "FOR EACH app.b: END.",
            "MESSAGE AVAILABLE app.b BUFFER app.b:HANDLE.",
        ] {
            assert_eq!(check(config, statement), [], "{statement} with {config}");
        }
    }
}

/// `cust` also abbreviates the table `customer`; the buffer of the file wins.
#[test]
fn a_record_phrase_reads_the_named_buffer_and_not_a_table_it_abbreviates() {
    for config in [ONE_DATABASE, TWO_DATABASES] {
        for statement in [
            "FIND FIRST app.cust. MESSAGE app.cust.total cust.total.",
            "FOR EACH app.cust: MESSAGE total app.cust.total. END.",
        ] {
            let body = format!("DEFINE BUFFER cust FOR app.order.\n{statement}");
            assert_eq!(check(config, &body), [], "{statement} with {config}");
        }
    }
}

#[test]
fn a_wrong_field_of_the_buffer_is_still_reported() {
    for config in [ONE_DATABASE, TWO_DATABASES] {
        assert_eq!(
            check(config, "MESSAGE app.b.nope."),
            [finding("LINT0003", "nope")],
            "{config}"
        );
    }
}

/// The compiler refuses a database name in front of a temp-table, and a database
/// name that is not the one of the buffer.
#[test]
fn another_qualifier_does_not_name_the_buffer() {
    let findings = check(ONE_DATABASE, "MESSAGE app.btt.name.");
    assert!(
        findings.contains(&finding("LINT0001", "app")),
        "{findings:?}"
    );
    let findings = check(TWO_DATABASES, "MESSAGE stock.b.name.");
    assert!(!findings.is_empty(), "{findings:?}");
}
