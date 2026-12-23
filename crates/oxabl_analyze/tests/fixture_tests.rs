//! Fixture-driven tests for the `oxabl_analyze` JSON dump.
//!
//! Instead of brittle exact-JSON goldens (NodeIds aren't stable across
//! parser changes), these tests assert *structural* properties of the
//! dump for each fixture: envelope shape, expected symbols, expected
//! diagnostics by code, section invariants. Fixtures live in
//! `tests/fixtures/`.

use oxabl_analyze::dump_json;
use oxabl_common::FileId;
use oxabl_index::BatchIndex;
use oxabl_lexer::tokenize;
use oxabl_parser::Parser;
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader};
use oxabl_semantic::{AnalysisContext, Resolution, UnresolvedReason, analyze_file};
use oxabl_workspace::InMemoryFileSystem;
use serde_json::{Value, json};
use std::path::{Path, PathBuf};

fn dump_fixture(name: &str) -> Value {
    let path = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures")
        .join(name);
    let source =
        std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("read {}: {e}", path.display()));
    let tokens = tokenize(&source);
    let mut parser = Parser::new(&tokens, &source);
    let parsed = parser
        .parse_statements()
        .unwrap_or_else(|e| panic!("parse {}: {}", path.display(), e.message));
    let program = parsed.statements;
    let schema = Schema::empty();
    let ctx = AnalysisContext::new(FileId::new(1), &source, &schema, &parsed.pools);
    let sem = analyze_file(program, &ctx);
    dump_json(
        program,
        &sem,
        &ctx,
        true,
        &oxabl_analyze::DependencySection::default(),
    )
}

fn symbol_names(dump: &Value) -> Vec<String> {
    dump["symbols"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["name"].as_str().unwrap().to_string())
        .collect()
}

fn diagnostic_codes(dump: &Value) -> Vec<String> {
    dump["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| d["code"].as_str().unwrap().to_string())
        .collect()
}

// ---------------------------------------------------------------------------
// Shared envelope checks
// ---------------------------------------------------------------------------

fn assert_envelope_sane(dump: &Value) {
    assert_eq!(dump["envelope"], 1);
    // Presence and numeric type only, deliberately: a section version *bumps*
    // whenever that section's rows change shape, so pinning the numbers here
    // would turn every legitimate bump into a fixture-test failure.
    let names = [
        "scopes",
        "symbols",
        "types",
        "references",
        "diagnostics",
        "preproc",
        "coverage",
        "dependencies",
    ];
    assert_eq!(names.len(), 8, "the envelope emits eight sections");
    for section in names {
        assert!(
            dump["sections"][section].is_number(),
            "{section} must carry a version"
        );
    }
    assert!(dump["scopes"].is_array());
    assert!(dump["symbols"].is_array());
    assert!(dump["references"].is_array());
    assert!(dump["types"].is_array());
    assert!(dump["diagnostics"].is_array());
    // `preproc` is an array of the same diagnostic rows; `coverage` is an object,
    // so the next coverage fact is an added key rather than a new section.
    assert!(dump["preproc"].is_array());
    assert!(dump["coverage"]["unjudged_symbols"].is_u64());
    // `dependencies` is an object for the same reason `coverage` is: the next
    // index fact is an added key, not a ninth section. Empty-but-present on a
    // file with nothing cross-file about it — these fixtures are all single-file
    // and analyzed with no index, so `index_revision` is 0 and both arrays are
    // empty, which is a shape a consumer can index into unconditionally.
    assert!(
        dump["dependencies"].is_object(),
        "dependencies is an object"
    );
    assert_eq!(dump["dependencies"]["index_revision"], 0);
    assert_eq!(
        dump["dependencies"]["edges"].as_array().map(Vec::len),
        Some(0)
    );
    assert_eq!(
        dump["dependencies"]["unresolved"].as_array().map(Vec::len),
        Some(0)
    );
}

// ---------------------------------------------------------------------------
// Per-fixture tests
// ---------------------------------------------------------------------------

#[test]
fn simple_variable_has_x_and_y_and_no_diagnostics() {
    let d = dump_fixture("simple_variable.p");
    assert_envelope_sane(&d);
    let names = symbol_names(&d);
    assert!(names.contains(&"x".into()));
    assert!(names.contains(&"y".into()));
    // Only semantic diagnostics should appear here (none expected).
    let semantic_only: Vec<_> = d["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["source"] == "semantic")
        .collect();
    assert!(
        semantic_only.is_empty(),
        "unexpected semantic diagnostics: {semantic_only:?}"
    );
}

#[test]
fn simple_variable_both_x_and_y_used() {
    // MESSAGE reads them, so LINT0002 should not fire for either.
    let d = dump_fixture("simple_variable.p");
    let codes = diagnostic_codes(&d);
    assert!(
        !codes.contains(&"LINT0002".into()),
        "unexpected unused-variable lint: {codes:?}"
    );
}

#[test]
fn procedure_with_params_declares_procedure_symbol() {
    let d = dump_fixture("procedure_with_params.p");
    assert_envelope_sane(&d);
    let procs: Vec<_> = d["symbols"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|s| s["kind"] == "procedure")
        .collect();
    assert_eq!(procs.len(), 1);
    assert_eq!(procs[0]["name"], "add-numbers");
}

#[test]
fn procedure_params_are_scoped_inside_procedure() {
    let d = dump_fixture("procedure_with_params.p");
    // Find procedure scope.
    let proc_scope = d["scopes"]
        .as_array()
        .unwrap()
        .iter()
        .find(|s| s["kind"] == "procedure")
        .expect("procedure scope");
    // Its bindings should include a, b, result in values ns.
    let binding_names: Vec<&str> = proc_scope["bindings"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|b| b["namespace"] == "values")
        .map(|b| b["name"].as_str().unwrap())
        .collect();
    for expected in ["a", "b", "result"] {
        assert!(
            binding_names.contains(&expected),
            "missing param {expected} in {binding_names:?}"
        );
    }
}

#[test]
fn procedure_no_unused_output_parameter_warning() {
    let d = dump_fixture("procedure_with_params.p");
    // `result` is OUTPUT — LINT0002 should skip it even though it's never read.
    let codes = diagnostic_codes(&d);
    assert!(
        !codes.contains(&"LINT0002".into()),
        "OUTPUT param must be skipped: {codes:?}"
    );
}

#[test]
fn function_with_return_has_decimal_return_type() {
    let d = dump_fixture("function_with_return.p");
    let f = d["symbols"]
        .as_array()
        .unwrap()
        .iter()
        .find(|s| s["kind"] == "function" && s["name"] == "calc")
        .expect("calc function symbol");
    assert_eq!(f["data_type"], "decimal");
}

#[test]
fn unused_variable_fixture_emits_lint0002() {
    let d = dump_fixture("unused_variable.p");
    let codes = diagnostic_codes(&d);
    // The `unused` variable should trigger LINT0002 once; `used` is read.
    let unused_count = codes.iter().filter(|c| *c == "LINT0002").count();
    assert!(unused_count >= 1, "expected LINT0002, got: {codes:?}");
}

#[test]
fn undefined_symbol_fixture_emits_lint0001() {
    let d = dump_fixture("undefined_symbol.p");
    let codes = diagnostic_codes(&d);
    assert!(
        codes.iter().any(|c| c == "LINT0001"),
        "expected LINT0001, got: {codes:?}"
    );
}

#[test]
fn every_fixture_round_trips_as_json_string() {
    for name in [
        "simple_variable.p",
        "procedure_with_params.p",
        "function_with_return.p",
        "unused_variable.p",
        "undefined_symbol.p",
    ] {
        let dump = dump_fixture(name);
        let s = serde_json::to_string(&dump).unwrap();
        let back: Value = serde_json::from_str(&s).unwrap();
        assert_eq!(back["envelope"], 1, "{name} fails round-trip");
    }
}

#[test]
fn every_fixture_has_file_scope() {
    for name in [
        "simple_variable.p",
        "procedure_with_params.p",
        "function_with_return.p",
        "unused_variable.p",
        "undefined_symbol.p",
    ] {
        let d = dump_fixture(name);
        let has_file = d["scopes"]
            .as_array()
            .unwrap()
            .iter()
            .any(|s| s["kind"] == "file");
        assert!(has_file, "{name} missing file scope");
    }
}

#[test]
fn every_fixture_seeds_system_handle_builtins() {
    for name in [
        "simple_variable.p",
        "procedure_with_params.p",
        "function_with_return.p",
        "unused_variable.p",
        "undefined_symbol.p",
    ] {
        let d = dump_fixture(name);
        let builtins: Vec<_> = d["symbols"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|s| s["kind"] == "builtin")
            .collect();
        assert_eq!(
            builtins.len(),
            oxabl_semantic::SYSTEM_HANDLES.len(),
            "{name} should seed the full system-handle set"
        );
    }
}

#[test]
fn diagnostics_each_have_source_tag() {
    let d = dump_fixture("unused_variable.p");
    for diag in d["diagnostics"].as_array().unwrap() {
        let src = diag["source"].as_str().unwrap();
        assert!(matches!(src, "semantic" | "lint"), "bad source: {src}");
    }
}

/// The inherited buffer lives in the workspace index, which this crate has for
/// its tests. `dba.acct` has the field `ka` and `dbb.acct` has `kb`. Returns the
/// names that are reported as unknown in a method of a child class that runs
/// `read`, under a base class that defines `acct` for `table`.
#[track_caller]
fn inherited_buffer_misses(table: &str, read: &str) -> Vec<String> {
    let mut fs = InMemoryFileSystem::new();
    let base = format!("CLASS base:\n DEFINE PROTECTED BUFFER acct FOR {table}.\nEND CLASS.");
    fs.insert(PathBuf::from("/src/base.cls"), base);
    let databases: Vec<DatabaseFiles> = [("dba", "ka", 1), ("dbb", "kb", 2)]
        .into_iter()
        .map(|(name, field, id)| {
            let path = PathBuf::from(format!("/schema/{name}.df"));
            let text =
                format!("ADD TABLE \"acct\"\n\nADD FIELD \"{field}\" OF \"acct\" AS integer\n\n");
            fs.insert(path.clone(), text);
            DatabaseFiles {
                name: name.to_owned(),
                files: vec![DatabaseFile {
                    id: FileId::new(id),
                    path,
                }],
            }
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&databases, &[], &fs);
    assert_eq!(diagnostics, []);
    let dirs = vec![PathBuf::from("/src")];
    let index = BatchIndex::new(&fs, &dirs);

    let source = format!(
        "CLASS child INHERITS base:\n METHOD PUBLIC VOID m():\n  {read}\n END METHOD.\nEND CLASS."
    );
    let tokens = tokenize(&source);
    let program = Parser::new(&tokens, &source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let mut ctx = AnalysisContext::new(FileId::new(3), &source, &schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_index(&index);
    ctx.schema_loaded = true;
    let semantic = analyze_file(program.statements, &ctx);

    assert!(semantic.table_resolutions().is_empty(), "{read}");
    let mut misses: Vec<String> = semantic
        .references
        .iter()
        .filter_map(|(_, resolution)| match resolution {
            Resolution::Unresolved {
                name,
                reason: UnresolvedReason::NotInScope,
            } => Some(name.to_string()),
            _ => None,
        })
        .collect();
    misses.sort_unstable();
    misses
}

#[test]
fn an_inherited_buffer_keeps_the_table_of_its_database() {
    for read in [
        "FIND FIRST acct.\n  MESSAGE acct.kb acct.ka.",
        "FOR EACH acct:\n   MESSAGE kb acct.ka.\n  END.",
    ] {
        // `kb` is a field of the table of `dbb`, `ka` of the table of `dba`.
        assert_eq!(inherited_buffer_misses("dbb.acct", read), ["ka"], "{read}");
    }
}

#[test]
fn a_bare_field_of_an_inherited_buffer_of_an_unknown_table_is_silent() {
    let misses = inherited_buffer_misses("xx.acct", "FOR EACH acct:\n   MESSAGE kb.\n  END.");
    assert!(misses.is_empty(), "{misses:?}");
}

/// The dump of `source` against the schemas of `databases`, each a logical name
/// and the text of its `.df`. One database is loaded as a project with no
/// database names loads it.
#[track_caller]
fn database_dump(databases: &[(&str, &str)], source: &str) -> Value {
    let mut fs = InMemoryFileSystem::new();
    let files: Vec<DatabaseFiles> = databases
        .iter()
        .zip(1..)
        .map(|(&(name, text), id)| {
            let path = PathBuf::from(format!("/schema/{name}.df"));
            fs.insert(path.clone(), text);
            DatabaseFiles {
                name: name.to_owned(),
                files: vec![DatabaseFile {
                    id: FileId::new(id),
                    path,
                }],
            }
        })
        .collect();
    let (schema, diagnostics) = match &files[..] {
        [only] => SchemaLoader::load_files(std::slice::from_ref(&only.files[0].path), &fs),
        _ => SchemaLoader::load_databases(&files, &[], &fs),
    };
    assert_eq!(diagnostics, []);
    let tokens = tokenize(source);
    let program = Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let mut ctx = AnalysisContext::new(FileId::new(9), source, &schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges);
    ctx.schema_loaded = true;
    let semantic = analyze_file(program.statements, &ctx);
    dump_json(
        program.statements,
        &semantic,
        &ctx,
        false,
        &oxabl_analyze::DependencySection::default(),
    )
}

const DBA: &str = "ADD TABLE \"acct\"\n\nADD FIELD \"ka\" OF \"acct\" AS integer\n\n\
                   ADD SEQUENCE \"seqa\"\n\n";
const DBB: &str = "ADD TABLE \"acct\"\n\nADD FIELD \"kb\" OF \"acct\" AS integer\n\n\
                   ADD SEQUENCE \"seqb\"\n\n";
const DATABASE_READS: &str = "DEFINE BUFFER b FOR dbb.acct.\nFIND FIRST dba.acct.\n\
                              FIND FIRST acct.\nMESSAGE NEXT-VALUE(seqb) dbb.acct.kb.";

/// The `name database` of each symbol of `dump` that has a database.
fn symbol_databases(dump: &Value) -> Vec<String> {
    let mut rows: Vec<String> = dump["symbols"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|symbol| {
            let database = symbol.get("database")?.as_str().unwrap();
            Some(format!("{} {database}", symbol["name"].as_str().unwrap()))
        })
        .collect();
    rows.sort_unstable();
    rows
}

#[test]
fn a_dump_of_two_databases_names_them() {
    let dump = database_dump(&[("dba", DBA), ("dbb", DBB)], DATABASE_READS);
    assert_eq!(
        symbol_databases(&dump),
        ["acct dba", "acct dbb", "b dbb", "seqb dbb"]
    );
    let rows: Vec<String> = dump["database_resolutions"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            let start = row["start"].as_u64().unwrap() as usize;
            let end = row["end"].as_u64().unwrap() as usize;
            let targets: Vec<&str> = row["targets"]
                .as_array()
                .unwrap()
                .iter()
                .map(|target| target.as_str().unwrap())
                .collect();
            format!(
                "{} {} {} {} {}",
                &DATABASE_READS[start..end],
                row["use"].as_str().unwrap(),
                row["answer"].as_str().unwrap(),
                targets.join(","),
                row.get("reason").and_then(Value::as_str).unwrap_or("-"),
            )
        })
        .collect();
    assert_eq!(
        rows,
        [
            "dbb.acct table one dbb.acct -",
            "dba.acct table one dba.acct -",
            "acct table one dba.acct -",
            "seqb sequence one dbb.seqb -",
            "dbb.acct table one dbb.acct -",
        ]
    );
}

#[test]
fn a_dump_has_the_operands_and_the_candidates() {
    let source = "FIND FIRST acct.\nDEFINE NEW SHARED QUERY q FOR dbb.acct.";
    let dump = database_dump(&[("dba", DBA), ("dbb", DBB)], source);
    let rows = &dump["database_resolutions"];
    assert_eq!(
        (&rows[1]["use"], &rows[1]["targets"]),
        (&json!("operand"), &json!(["dbb.acct"]))
    );
    assert_eq!(
        (&rows[0]["answer"], &rows[0]["targets"]),
        (&json!("ambiguous"), &json!(["dba.acct", "dbb.acct"]))
    );
}

#[test]
fn a_dump_of_one_database_names_no_database() {
    let source = "DEFINE BUFFER b FOR acct.\nFIND FIRST acct.\nMESSAGE NEXT-VALUE(seqa) acct.ka.";
    let dump = database_dump(&[("dba", DBA)], source);
    assert!(dump.get("database_resolutions").is_none());
    assert_eq!(symbol_databases(&dump), [""; 0]);
}

#[test]
fn no_fixture_fills_a_side_table_with_one_database() {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/schema/one.df");
    fs.insert(
        path.clone(),
        "ADD TABLE \"customer\"\n\nADD SEQUENCE \"seqa\"\n\n".to_owned(),
    );
    let (schema, diagnostics) = SchemaLoader::load_files(&[path], &fs);
    assert_eq!(diagnostics, []);
    let fixtures = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures");
    let mut read = 0;
    for entry in std::fs::read_dir(fixtures).unwrap() {
        let path = entry.unwrap().path();
        let source = std::fs::read_to_string(&path).unwrap();
        let tokens = tokenize(&source);
        let program = Parser::new(&tokens, &source).parse_program();
        let ctx = AnalysisContext::new(FileId::new(1), &source, &schema, &program.pools)
            .with_dropped_ranges(&program.dropped_ranges);
        let semantic = analyze_file(program.statements, &ctx);
        assert!(
            semantic.table_resolutions().is_empty(),
            "{}",
            path.display()
        );
        assert!(
            semantic.operand_resolutions().is_empty(),
            "{}",
            path.display()
        );
        assert!(
            semantic.sequence_resolutions().is_empty(),
            "{}",
            path.display()
        );
        read += 1;
    }
    assert!(read > 0);
}
