//! `Detail::Tables` keeps what the rules over tables and the call summaries
//! read, and nothing of the field facts. The table level is the same in both.

mod support;

use std::path::Path;

use oxabl_effects::summary::{self, Node, Partial};
use oxabl_effects::{Detail, EffectUnknown};
use support::{analyze, analyze_detail, schema_text, with_schema};

/// Every fixture of the fields tests and of the snapshot tests, with its
/// schema.
fn sources() -> Vec<(String, String)> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests");
    let mut out = Vec::new();
    for sub in ["fields", "fixtures"] {
        let mut paths: Vec<_> = std::fs::read_dir(dir.join(sub))
            .expect("fixture directory")
            .map(|e| e.expect("entry").path())
            .filter(|p| p.extension().and_then(|e| e.to_str()) == Some("p"))
            .collect();
        paths.sort();
        for path in paths {
            let text = std::fs::read_to_string(&path).expect("fixture");
            if text.starts_with("/* no-schema */") || text.starts_with("/* fragment */") {
                continue;
            }
            out.push((path.display().to_string(), text));
        }
    }
    assert!(out.len() > 8, "the fixtures moved");
    out
}

#[test]
fn the_table_level_is_the_same_with_and_without_the_field_facts() {
    let df = schema_text();
    for (name, source) in sources() {
        let full = analyze_detail(&source, Some(&df), Detail::Fields);
        let tables = analyze_detail(&source, Some(&df), Detail::Tables);
        assert!(tables.tables_only() && !full.tables_only(), "{name}");
        assert_eq!(full.dump(&source), tables.dump(&source), "{name}");
        for (f, t) in full.effects().iter().zip(tables.effects()) {
            assert_eq!(f.access, t.access, "{name}");
            assert!(
                t.fields.read.is_empty() && t.fields.written.is_empty(),
                "{name}"
            );
            assert!(!t.fields.all_read && !t.fields.all_written, "{name}");
            assert!(t.joins.is_empty(), "{name}");
        }
        assert_eq!(full.effects().len(), tables.effects().len(), "{name}");
    }
}

/// A caller that sets no option gets the field facts.
#[test]
fn the_default_keeps_the_field_facts() {
    let source = "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.";
    let fe = with_schema(source);
    assert!(!fe.tables_only());
    assert_eq!(fe.field_uses().len(), 1);
    assert_eq!(
        analyze(source, Some(&schema_text())).dump_fields(source),
        fe.dump_fields(source)
    );
}

#[test]
fn the_field_facts_are_not_computed_for_the_table_level() {
    let df = schema_text();
    let source = "FIND FIRST customer WHERE customer.CustNum = 1 NO-LOCK.\n\
                  customer.CustName = \"x\".\n\
                  DEFINE VARIABLE h AS HANDLE NO-UNDO.\n\
                  DISPLAY h::name.";
    let full = analyze_detail(source, Some(&df), Detail::Fields);
    assert!(!full.field_uses().is_empty());
    assert!(has_dynamic_field(&full));
    let tables = analyze_detail(source, Some(&df), Detail::Tables);
    assert!(!has_dynamic_field(&tables));
    assert!(
        tables
            .effects()
            .iter()
            .all(|e| e.fields == Default::default())
    );
}

fn has_dynamic_field(fe: &oxabl_effects::FileEffects) -> bool {
    fe.units().iter().any(|u| {
        u.unknown
            .iter()
            .any(|(r, _)| *r == EffectUnknown::DynamicField)
    })
}

#[test]
#[should_panic(expected = "Detail::Tables")]
fn reading_the_field_uses_of_a_table_level_analysis_panics() {
    let tables = analyze_detail("MESSAGE \"x\".", Some(&schema_text()), Detail::Tables);
    let _ = tables.field_uses();
}

#[test]
#[should_panic(expected = "Detail::Tables")]
fn reading_the_record_uses_of_a_table_level_analysis_panics() {
    let tables = analyze_detail("MESSAGE \"x\".", Some(&schema_text()), Detail::Tables);
    let _ = tables.record_uses();
}

#[test]
#[should_panic(expected = "Detail::Tables")]
fn reading_the_table_names_of_a_table_level_analysis_panics() {
    let tables = analyze_detail("MESSAGE \"x\".", Some(&schema_text()), Detail::Tables);
    let _ = tables.table_name_uses();
}

/// A field named at run time leaves the table of a read known, so the call
/// summary of a unit that only reads fields by name stays complete.
#[test]
fn a_field_named_at_run_time_does_not_make_a_summary_partial() {
    let df = schema_text();
    let source = "PROCEDURE peek:\n  DEFINE INPUT PARAMETER h AS HANDLE NO-UNDO.\n  \
                  DISPLAY h::name.\nEND PROCEDURE.";
    let fe = analyze_detail(source, Some(&df), Detail::Fields);
    assert!(has_dynamic_field(&fe), "the unit shows the reason itself");
    let nodes: Vec<Node> = fe
        .units()
        .iter()
        .map(|u| Node::of_unit(&fe, u, |_| None))
        .collect();
    let solved = summary::summarize(&nodes, &summary::graph_of(&nodes));
    assert!(solved.iter().all(|s| s.known_no_writes()), "{solved:?}");
    assert!(solved.iter().all(|s| {
        !s.partial
            .contains(&Partial::Unit(EffectUnknown::DynamicField))
    }));
}

#[test]
#[should_panic(expected = "drop_effects")]
fn reading_the_effects_after_they_are_freed_panics() {
    let mut fe = analyze_detail(
        "FIND FIRST customer NO-LOCK.",
        Some(&schema_text()),
        Detail::Tables,
    );
    assert_eq!(fe.effects().len(), 1);
    fe.drop_effects();
    let _ = fe.effects();
}

#[test]
fn freeing_the_effects_keeps_the_units_and_their_summaries() {
    let df = schema_text();
    let source = "PROCEDURE a:\n  FIND FIRST customer NO-LOCK.\n  RUN b.p.\nEND PROCEDURE.";
    let mut fe = analyze_detail(source, Some(&df), Detail::Tables);
    let calls: Vec<_> = fe
        .units()
        .iter()
        .map(|u| (u.name.clone(), u.calls.len(), u.unknown.clone()))
        .collect();
    fe.drop_effects();
    let after: Vec<_> = fe
        .units()
        .iter()
        .map(|u| (u.name.clone(), u.calls.len(), u.unknown.clone()))
        .collect();
    assert_eq!(calls, after);
    assert!(calls.iter().any(|c| c.1 == 1), "{calls:?}");
}
