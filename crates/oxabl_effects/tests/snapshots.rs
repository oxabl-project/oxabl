//! Snapshot tests: every `fixtures/<name>.p` has its effects dump in
//! `fixtures/<name>.effects`. Set `OXABL_BLESS=1` to rewrite them. The schema
//! is `fixtures/schema.df`; a fixture whose first line is `/* no-schema */`
//! runs without one. A fixture whose first line is `/* fragment */` is read as
//! an include file on its own.

use std::path::Path;

mod support;

use oxabl_effects::EffectOptions;
use oxabl_index::calls::FileCalls;
use oxabl_scope::ScopeOptions;

fn dump(source: &str, schema: Option<&oxabl_schema::Schema>, fragment: bool) -> String {
    let tokens = oxabl_lexer::tokenize(source);
    let mut parser = oxabl_parser::Parser::new(&tokens, source);
    let program = parser.parse_program();
    assert!(
        program.errors.is_empty(),
        "fixture does not parse cleanly: {:?}",
        program.errors
    );
    let options = ScopeOptions::default();
    let flow =
        oxabl_flow::build_file_with(program.statements, &program.pools, source, &options.flow);
    let scopes = oxabl_scope::analyze_flow(
        oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
        &flow,
        schema,
        &options,
    );
    let calls = FileCalls::extract(program.statements, &program.pools, source, &tokens);
    oxabl_effects::analyze_file(
        program.statements,
        &program.pools,
        source,
        &tokens,
        &flow,
        &scopes,
        &calls,
        schema,
        &EffectOptions {
            fragment,
            ..EffectOptions::default()
        },
    )
    .dump(source)
}

#[test]
fn fixtures_match_their_snapshots() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures");
    let df = std::fs::read_to_string(dir.join("schema.df")).expect("schema.df");
    let schema = oxabl_schema::test_support::schema_from_df(&df);
    let bless = std::env::var_os("OXABL_BLESS").is_some();
    let mut entries: Vec<_> = std::fs::read_dir(&dir)
        .expect("fixtures dir")
        .map(|e| e.expect("entry").path())
        .filter(|p| matches!(p.extension().and_then(|e| e.to_str()), Some("p" | "cls")))
        .collect();
    entries.sort();
    assert!(!entries.is_empty());
    let mut failures = Vec::new();
    for path in entries {
        let source = std::fs::read_to_string(&path).expect("fixture");
        let schema = (!source.starts_with("/* no-schema */")).then_some(&schema);
        let actual = dump(&source, schema, source.starts_with("/* fragment */"));
        let expected_path = path.with_extension("effects");
        if bless {
            std::fs::write(&expected_path, &actual).expect("write snapshot");
            continue;
        }
        let expected = std::fs::read_to_string(&expected_path).unwrap_or_default();
        if expected != actual {
            failures.push(format!(
                "{}: snapshot differs\n--- expected\n{expected}\n--- actual\n{actual}",
                path.display()
            ));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}

#[test]
fn truncated_calls_never_produce_a_complete_summary() {
    let source = "MESSAGE \"hi\".";
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    let flow = oxabl_flow::build_file(program.statements, &program.pools, source);
    let scopes = oxabl_scope::analyze_file_with(
        program.statements,
        &program.pools,
        source,
        None,
        &ScopeOptions::default(),
    );
    let calls = FileCalls {
        truncated: true,
        ..FileCalls::default()
    };
    let effects = oxabl_effects::analyze_file(
        program.statements,
        &program.pools,
        source,
        &tokens,
        &flow,
        &scopes,
        &calls,
        None,
        &EffectOptions::default(),
    );
    let nodes: Vec<_> = effects
        .units()
        .iter()
        .map(|u| oxabl_effects::summary::Node::of_unit(&effects, u, |_| None))
        .collect();
    let summaries =
        oxabl_effects::summary::summarize(&nodes, &oxabl_effects::summary::graph_of(&nodes));
    assert!(!summaries[0].known_no_writes());
    assert!(
        summaries[0]
            .partial
            .contains(&oxabl_effects::summary::Partial::Unit(
                oxabl_effects::EffectUnknown::TooComplex
            ))
    );
}

/// Every `fields/<name>.p` has its field dump in `fields/<name>.fields`; the
/// schema is `fields/schema.df`. Set `OXABL_BLESS=1` to rewrite them.
#[test]
fn field_fixtures_match_their_snapshots() {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fields");
    let bless = std::env::var_os("OXABL_BLESS").is_some();
    let mut entries: Vec<_> = std::fs::read_dir(&dir)
        .expect("fields dir")
        .map(|e| e.expect("entry").path())
        .filter(|p| p.extension().and_then(|e| e.to_str()) == Some("p"))
        .collect();
    entries.sort();
    assert!(!entries.is_empty());
    let mut failures = Vec::new();
    for path in entries {
        let source = std::fs::read_to_string(&path).expect("fixture");
        let actual = support::with_schema(&source).dump_fields(&source);
        let expected_path = path.with_extension("fields");
        if bless {
            std::fs::write(&expected_path, &actual).expect("write snapshot");
            continue;
        }
        let expected = std::fs::read_to_string(&expected_path).unwrap_or_default();
        if expected != actual {
            failures.push(format!(
                "{}: snapshot differs\n--- expected\n{expected}\n--- actual\n{actual}",
                path.display()
            ));
        }
    }
    assert!(failures.is_empty(), "{}", failures.join("\n"));
}
