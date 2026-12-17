//! The messages of a unit stay known while the unit is up to date or comes
//! from a cache. The worker is the fake AVM.

use crate::common;

use common::built::{Built, of_kind, unit};
use serde_json::Value;
use tempfile::TempDir;

const WARNS: &str = "/* FAKE-WARN-NOPOS */\nMESSAGE \"w\".\n";
const CLEAN: &str = "MESSAGE \"w\".\n";

fn report(run: &common::built::Run) -> Value {
    serde_json::from_str(&run.stdout).unwrap_or_else(|e| panic!("{e}: {}", run.stdout))
}

#[test]
fn a_warning_of_an_up_to_date_unit_is_an_event_and_a_unit_of_the_report() {
    let workspace = Built::new();
    workspace.write("src/w.p", WARNS);
    workspace.write("src/ok.p", CLEAN);
    workspace.build().succeeded();

    let run = workspace.build_with(&["--events"]);

    run.succeeded();
    let events = run.events();
    let names: Vec<&str> = events
        .iter()
        .map(|event| event["event"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        ["build-started", "message", "unit-up-to-date", "summary"],
        "{events:?}"
    );
    let message = of_kind(&events, "message")[0];
    assert_eq!(message["path"], "src/w.p");
    assert_eq!(message["number"], 214);
    assert_eq!(of_kind(&events, "unit-up-to-date")[0]["path"], "src/w.p");

    let run = workspace.build_with(&["--json"]);
    run.succeeded();
    let report = report(&run);
    let w = unit(&report, "src/w.p");
    assert_eq!(w["status"], "up-to-date");
    assert_eq!(w["messages"][0]["number"], 214);
    assert!(
        report["units"]
            .as_array()
            .unwrap()
            .iter()
            .all(|unit| unit["path"] != "src/ok.p"),
        "an up-to-date unit with no message is only a count: {report}"
    );
    assert_eq!(report["summary"]["up_to_date"], 2);
    assert_eq!(report["summary"]["warnings"], 1);
}

#[test]
fn a_warning_goes_away_when_the_unit_compiles_without_it() {
    let workspace = Built::new();
    workspace.write("src/w.p", WARNS);
    workspace.build().succeeded();
    workspace.write("src/w.p", CLEAN);

    let fixed = workspace.build_with(&["--json"]);

    fixed.succeeded();
    let w = unit(&report(&fixed), "src/w.p").clone();
    assert_eq!(w["status"], "ok");
    assert_eq!(w["messages"], Value::Array(Vec::new()));
    let again = workspace.build_with(&["--events"]);
    again.succeeded();
    let events = again.events();
    assert!(of_kind(&events, "message").is_empty(), "{events:?}");
    assert!(of_kind(&events, "unit-up-to-date").is_empty(), "{events:?}");
}

#[test]
fn a_unit_fetched_from_a_cache_has_the_messages_of_the_compile_that_made_it() {
    let cache = TempDir::new().unwrap();
    let first = Built::new();
    first.cache_in(cache.path());
    first.write("src/w.p", WARNS);
    first.build().succeeded();

    let second = Built::new();
    second.cache_in(cache.path());
    second.write("src/w.p", WARNS);
    let run = second.build_with(&["--events"]);

    run.succeeded();
    assert!(second.compiled().is_empty(), "{:?}", second.compiled());
    let events = run.events();
    let names: Vec<&str> = events
        .iter()
        .map(|event| event["event"].as_str().unwrap())
        .collect();
    assert_eq!(
        names,
        ["build-started", "message", "unit-fetched", "summary"],
        "the messages come before the unit, as for a compile: {events:?}"
    );
    assert_eq!(of_kind(&events, "message")[0]["number"], 214);

    let third = second.build_with(&["--json"]);
    third.succeeded();
    let w = unit(&report(&third), "src/w.p").clone();
    assert_eq!(w["status"], "up-to-date", "{w}");
    assert_eq!(
        w["messages"][0]["number"], 214,
        "the store keeps the messages of a fetched unit: {w}"
    );
}
