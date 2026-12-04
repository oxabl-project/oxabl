//! The `semantic-probe` binary measures one pass of `oxabl_semantic` on a fixture of
//! `semantic_bench`, warm and alone: the gate of every step of the built-in classes
//! (`docs/design/builtin-classes-steps.md`, "Cost"). These tests run the binary. They fail when a
//! fixture is dropped or renamed, when the probe and the bench stop sharing one source of the
//! fixtures, and when the measure takes in more than the pass.

use std::process::Command;

/// The fixtures of the bench and the probe, as `<group>/<name>`. A step compares each of them
/// by name, so a change of this list is a decision, and the steps note changes with it.
const FIXTURES: [&str; 11] = [
    "semantic/tiny",
    "semantic/medium",
    "semantic/skipped",
    "semantic/builtin_classes",
    "semantic/class_members",
    "semantic/builtin_members",
    "semantic/class_members_indexed",
    "semantic/builtin_members_indexed",
    "semantic/builtin_classes_twin",
    "semantic/builtin_members_twin",
    "schema_resolve/schema_heavy",
];

fn probe(args: &[&str]) -> (bool, String) {
    let out = match Command::new(env!("CARGO_BIN_EXE_semantic-probe"))
        .args(args)
        .output()
    {
        Ok(out) => out,
        Err(error) => panic!("the probe does not start: {error}"),
    };
    (
        out.status.success(),
        String::from_utf8_lossy(&out.stdout).into_owned(),
    )
}

/// The allocations that the probe printed for `fixture` and `pass`.
fn allocations(fixture: &str, pass: &str) -> u64 {
    let (ok, text) = probe(&[fixture, pass]);
    assert!(ok, "the probe failed for {fixture} {pass}");
    let counted = text
        .split("allocations=")
        .nth(1)
        .and_then(|rest| rest.split_whitespace().next())
        .and_then(|n| n.parse().ok());
    counted.unwrap_or_else(|| panic!("no allocation count in {text:?}"))
}

#[test]
fn the_probe_lists_the_fixtures_of_the_bench() {
    let (ok, text) = probe(&["--list"]);
    assert!(ok);
    let listed: Vec<&str> = text.lines().collect();
    assert_eq!(listed, FIXTURES);
}

#[test]
fn the_probe_and_the_bench_read_one_source_of_the_fixtures() {
    let bench = include_str!("../../oxabl_semantic/benches/semantic_bench.rs");
    let probe = include_str!("../src/bin/semantic_probe.rs");
    let fixtures = include_str!("../../oxabl_semantic/benches/semantic_fixtures/mod.rs");
    assert!(bench.contains("mod semantic_fixtures;"));
    assert!(probe.contains("semantic_fixtures/mod.rs"));
    // A fixture of the bench is in the shared file and nowhere else.
    for source in ["const TINY", "const BUILTIN_MEMBERS", "struct TwinIndex"] {
        assert!(
            fixtures.contains(source),
            "{source} is not in the shared file"
        );
        assert!(!bench.contains(source), "{source} is also in the bench");
        assert!(!probe.contains(source), "{source} is also in the probe");
    }
}

#[test]
fn every_fixture_runs_in_both_passes() {
    for fixture in FIXTURES {
        let name = fixture.rsplit('/').next().unwrap_or(fixture);
        for pass in ["resolve", "analyze_file"] {
            assert!(allocations(name, pass) > 0, "{fixture} {pass}");
        }
    }
}

#[test]
fn the_measure_is_the_pass_alone() {
    // The resolve pass of `tiny` makes 3 allocations (`builtin_catalog_alloc.rs` holds the
    // budget). The declare pass, which the probe runs before the measure, makes more: a measure
    // that took it in would read higher, and a measure that took in the warm-up would read zero.
    assert_eq!(allocations("tiny", "resolve"), 3);
    assert!(allocations("tiny", "analyze_file") > allocations("tiny", "resolve"));
}

#[test]
fn an_unknown_fixture_or_pass_is_refused() {
    assert!(!probe(&["no_such_fixture", "resolve"]).0);
    assert!(!probe(&["tiny", "no_such_pass"]).0);
    assert!(!probe(&[]).0);
}

#[test]
fn each_catalog_read_makes_its_calls_and_allocates_nothing() {
    for read in [
        "members_named",
        "type_named",
        "member_name",
        "type_ref",
        "params",
    ] {
        let (ok, text) = probe(&["--catalog", read]);
        assert!(ok, "the probe failed for the catalog read {read}");
        let calls: u32 = text
            .split("calls=")
            .nth(1)
            .and_then(|rest| rest.split_whitespace().next())
            .and_then(|n| n.parse().ok())
            .unwrap_or_else(|| panic!("no call count in {text:?}"));
        // Every read but `params` makes one call for each of the 2,000 pairs of the bench; a
        // row has fewer parameters than one on average.
        if read == "params" {
            assert!(calls > 0 && calls < 2_000, "{read}: {calls}");
        } else {
            assert_eq!(calls, 2_000, "{read}");
        }
        assert!(text.contains("allocations=0 "), "{read}: {text:?}");
    }
    assert!(!probe(&["--catalog", "no_such_read"]).0);
}
