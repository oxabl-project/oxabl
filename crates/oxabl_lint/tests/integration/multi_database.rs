//! The rules over a schema of two databases that both have the table `acct`
//! (`docs/design/multi-database.md`). Most tests call one rule with scopes made
//! here; the tests at the end run every rule through the registry.

use std::path::PathBuf;

use oxabl_common::{Diagnostic, FileId, LintSeverityMap};
use oxabl_effects::{Detail, EffectOptions, FileEffects};
use oxabl_flow::FileInput;
use oxabl_index::calls::FileCalls;
use oxabl_lint::{Registry, groups};
use oxabl_nulls::NullOptions;
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader};
use oxabl_scope::{FileScopes, ScopeOptions};
use oxabl_semantic::{AnalysisContext, analyze_file};
use oxabl_workspace::InMemoryFileSystem;

fn schema(databases: &[&str]) -> Schema {
    let df = "ADD TABLE \"acct\"\n\n\
              ADD FIELD \"k\" OF \"acct\" AS integer\n\n\
              ADD FIELD \"other\" OF \"acct\" AS integer\n\n\
              ADD INDEX \"kix\" ON \"acct\"\n  UNIQUE\n  PRIMARY\n  INDEX-FIELD \"k\" ASCENDING\n\n";
    if let [_] = databases {
        return oxabl_schema::test_support::schema_from_df(df);
    }
    // Only `dba` has `customer`, and `audit` is listed with no schema file.
    let own = |name: &str| match name {
        "dba" => "ADD TABLE \"customer\"\n\nADD FIELD \"num\" OF \"customer\" AS integer\n\n",
        _ => "",
    };
    let mut fs = InMemoryFileSystem::new();
    let mut files = Vec::new();
    for (at, name) in databases.iter().enumerate() {
        let path = PathBuf::from(format!("/schema/{name}.df"));
        fs.insert(path.clone(), format!("{df}{}", own(name)));
        let file = DatabaseFile {
            id: FileId::new(at as u32 + 1),
            path,
        };
        files.push(DatabaseFiles {
            name: (*name).to_owned(),
            files: if *name == "audit" {
                Vec::new()
            } else {
                vec![file]
            },
        });
    }
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &[], &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

enum Rule {
    Lk002,
    Lk003,
    Lk004,
    Tx005,
    Db002,
    Db005,
    Db006,
    Nl003,
}

/// The findings of one rule over `source`.
fn findings(rule: Rule, databases: &[&str], source: &str) -> Vec<Diagnostic> {
    let schema = schema(databases);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let mut ctx = AnalysisContext::new(FileId::new(0), source, &schema, &program.pools)
        .with_tokens(&tokens)
        .with_dropped_ranges(&program.dropped_ranges);
    ctx.schema_loaded = true;
    let options = ScopeOptions {
        dropped: Some(&program.dropped_ranges),
        ..ScopeOptions::default()
    };
    let input = FileInput::new(program.statements, &program.pools, source, &tokens);
    let flow = oxabl_flow::build_file_tokens(
        program.statements,
        &program.pools,
        source,
        &tokens,
        &options.flow,
    );
    let scopes: FileScopes = oxabl_scope::analyze_flow(input, &flow, Some(&schema), &options);
    let effects = || -> FileEffects {
        let calls = FileCalls::extract(program.statements, &program.pools, source, &tokens);
        oxabl_effects::analyze_file(
            program.statements,
            &program.pools,
            source,
            &tokens,
            &flow,
            &scopes,
            &calls,
            Some(&schema),
            &EffectOptions {
                elided: &[],
                fragment: false,
                detail: Detail::Fields,
            },
        )
    };
    match rule {
        Rule::Lk002 => {
            oxabl_lint::lock_outlives_transaction::check(&scopes, program.statements, &ctx)
        }
        Rule::Lk003 => oxabl_lint::lock_upgrade_in_loop::check(&scopes, program.statements, &ctx),
        Rule::Lk004 => oxabl_lint::locked_never_true::run(
            program.statements,
            &analyze_file(program.statements, &ctx),
            &ctx,
        ),
        Rule::Tx005 => oxabl_lint::scope_widened::check(&scopes, program.statements, &ctx),
        Rule::Db002 => {
            oxabl_lint::whole_index_scan::check(&effects(), &scopes, program.statements, &ctx)
        }
        Rule::Db005 => {
            oxabl_lint::find_not_unique::check(&effects(), &scopes, program.statements, &ctx)
        }
        Rule::Db006 => {
            oxabl_lint::unknown_use_index::check(&effects(), &scopes, program.statements, &ctx)
        }
        Rule::Nl003 => {
            let nulls =
                oxabl_nulls::analyze_file(source, &tokens, &flow, &scopes, &NullOptions::default());
            oxabl_lint::field_after_failed_find::check(&nulls, &scopes, program.statements, &ctx)
        }
    }
}

/// The 1-based lines of the findings.
fn lines(rule: Rule, databases: &[&str], source: &str) -> Vec<usize> {
    findings(rule, databases, source)
        .iter()
        .map(|d| source[..d.span.span.start as usize].matches('\n').count() + 1)
        .collect()
}

const TWO: &[&str] = &["dba", "dbb"];

#[test]
fn a_lock_stays_when_the_table_of_the_other_database_is_released() {
    let source = |released: &str| {
        format!(
            "DEFINE BUFFER b FOR dba.acct.\n\
             DO TRANSACTION:\n\
             FIND FIRST dba.acct EXCLUSIVE-LOCK.\n\
             FIND FIRST dbb.acct NO-LOCK.\n\
             FIND FIRST b NO-LOCK.\n\
             RELEASE {released}.\n\
             END.\n\
             MESSAGE dba.acct.k.\n"
        )
    };
    for other in ["dbb.acct", "b"] {
        assert_eq!(
            findings(Rule::Lk002, TWO, &source(other)).len(),
            1,
            "{other}"
        );
    }
    assert_eq!(findings(Rule::Lk002, TWO, &source("dba.acct")), []);
}

#[test]
fn a_one_database_file_keeps_its_lock_findings() {
    let source = |released: &str| {
        format!(
            "DEFINE BUFFER b FOR acct.\n\
             DO TRANSACTION:\n\
             FIND FIRST acct EXCLUSIVE-LOCK.\n\
             FIND FIRST b NO-LOCK.\n\
             RELEASE {released}.\n\
             END.\n\
             MESSAGE acct.k.\n"
        )
    };
    assert_eq!(findings(Rule::Lk002, &["dba"], &source("b")).len(), 1);
    assert_eq!(findings(Rule::Lk002, &["dba"], &source("acct")), []);
    // With one database the rules do not read a `db.table` after `RELEASE`
    // or inside `ROWID`, and two databases must not change that.
    assert_eq!(
        findings(Rule::Lk002, &["dba"], &source("dba.acct")).len(),
        1
    );
    let again = "DEFINE BUFFER b FOR acct.\n\
                 FOR EACH acct NO-LOCK:\n\
                 FIND b WHERE ROWID(b) = ROWID(dba.acct) EXCLUSIVE-LOCK.\n\
                 END.\n";
    assert_eq!(findings(Rule::Lk003, &["dba"], again), []);
}

#[test]
fn only_the_table_that_is_locked_has_the_finding_and_it_is_qualified() {
    let source = "DO TRANSACTION:\n\
                  FIND FIRST dba.acct NO-LOCK.\n\
                  FIND FIRST dbb.acct EXCLUSIVE-LOCK.\n\
                  END.\n\
                  MESSAGE dba.acct.k dbb.acct.k.\n";
    assert_eq!(lines(Rule::Lk002, TWO, source), [3]);
}

#[test]
fn a_record_of_the_other_database_is_not_the_one_locked_again() {
    let source = |read: &str| {
        format!(
            "DEFINE BUFFER b FOR dba.acct.\n\
             FOR EACH {read} NO-LOCK:\n\
             FIND b WHERE ROWID(b) = ROWID(dba.acct) EXCLUSIVE-LOCK.\n\
             END.\n"
        )
    };
    assert_eq!(
        lines(Rule::Lk003, TWO, &source("dbb.acct")),
        [] as [usize; 0]
    );
    assert_eq!(lines(Rule::Lk003, TWO, &source("dba.acct")), [3]);
}

#[test]
fn the_other_side_of_a_rowid_term_is_found_by_its_buffer() {
    let source = "FOR EACH dbb.acct NO-LOCK:\n\
                  FIND dba.acct WHERE ROWID(dba.acct) = ROWID(dbb.acct) EXCLUSIVE-LOCK.\n\
                  END.\n";
    assert_eq!(lines(Rule::Lk003, TWO, source), [2]);
}

/// The message and help of the one finding.
fn text(rule: Rule, source: &str) -> String {
    let found = findings(rule, TWO, source);
    assert_eq!(found.len(), 1, "{found:?}");
    format!("{}\n{:?}", found[0].message, found[0])
}

#[test]
fn the_rules_name_the_table_with_its_database() {
    let cases = [
        (
            Rule::Db002,
            "FOR EACH dbb.acct WHERE dbb.acct.other = 1:\nEND.\n",
        ),
        (Rule::Db005, "FIND dbb.acct WHERE dbb.acct.other = 1.\n"),
        (Rule::Db006, "FIND FIRST dbb.acct USE-INDEX nosuch.\n"),
        (
            Rule::Lk002,
            "DO TRANSACTION:\n\
             FIND FIRST dbb.acct EXCLUSIVE-LOCK.\n\
             END.\n\
             MESSAGE dbb.acct.k.\n",
        ),
        (
            Rule::Lk002,
            "CLASS C:\n\
             METHOD PUBLIC VOID m():\n\
             DO TRANSACTION:\n\
             FIND FIRST dbb.acct EXCLUSIVE-LOCK.\n\
             END.\n\
             END METHOD.\n\
             END CLASS.\n",
        ),
        (
            Rule::Lk004,
            "FIND FIRST dbb.acct EXCLUSIVE-LOCK.\n\
             IF LOCKED dbb.acct THEN MESSAGE 1.\n",
        ),
        (
            Rule::Nl003,
            "FIND FIRST dbb.acct NO-ERROR.\n\
             MESSAGE dbb.acct.k.\n",
        ),
        (
            Rule::Tx005,
            "DO:\n\
             FOR EACH dbb.acct:\n\
             END.\n\
             END.\n\
             MESSAGE dbb.acct.k.\n",
        ),
    ];
    for (rule, source) in cases {
        let text = text(rule, source);
        assert!(text.contains("dbb.acct"), "{source}{text}");
        assert!(!text.contains("of `acct`"), "{source}{text}");
        assert!(!text.contains("FOR acct"), "{source}{text}");
        assert!(!text.contains("`acct`"), "{source}{text}");
        assert!(!text.contains("AVAILABLE acct"), "{source}{text}");
        assert!(!text.contains("bdbb."), "{source}{text}");
    }
}

#[test]
fn a_join_of_the_two_tables_locks_the_one_that_is_found_again() {
    let source = "FOR EACH dba.acct NO-LOCK, EACH dbb.acct NO-LOCK WHERE dbb.acct.k = dba.acct.k:\n\
                  FIND CURRENT dbb.acct EXCLUSIVE-LOCK.\n\
                  END.\n";
    let text = text(Rule::Lk003, source);
    assert!(text.contains("the record of `dbb.acct`"), "{text}");
}

#[test]
fn an_index_of_a_table_that_is_not_known_is_not_judged() {
    let source = "FIND FIRST cust USE-INDEX regionidx.\n";
    assert_eq!(findings(Rule::Db006, &["dba", "dbb", "audit"], source), []);
    let known = "FIND FIRST dba.customer USE-INDEX regionidx.\n";
    assert_eq!(
        findings(Rule::Db006, &["dba", "dbb", "audit"], known).len(),
        1
    );
}

/// The code and 1-based line of each finding of a registry run with the strict
/// groups that read record scopes, effects and handles.
fn registry_run(databases: &[&str], source: &str) -> Vec<(&'static str, usize)> {
    let schema = schema(databases);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let mut severities = LintSeverityMap::new();
    for group in [
        groups::STRICT_LOCKS,
        groups::STRICT_TRANSACTIONS,
        groups::STRICT_HANDLES,
    ] {
        severities.base_mut().enable_group(group);
    }
    let mut ctx = AnalysisContext::new(FileId::new(0), source, &schema, &program.pools)
        .with_tokens(&tokens)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_lint_severities(severities);
    ctx.schema_loaded = true;
    let sem = analyze_file(program.statements, &ctx);
    Registry::builtin()
        .run(program.statements, &sem, &ctx)
        .iter()
        .map(|d| {
            let before = &source[..d.span.span.start as usize];
            (d.code.0, before.matches('\n').count() + 1)
        })
        .collect()
}

#[test]
fn the_new_buffer_of_a_write_trigger_has_the_fields_of_its_table() {
    let source = "ON WRITE OF dba.acct NEW BUFFER nb DO:\n\
                  DISPLAY nb.k.\n\
                  DISPLAY nb.kb.\n\
                  END.\n";
    let undefined: Vec<_> = registry_run(TWO, source)
        .into_iter()
        .filter(|(code, _)| *code == "LINT0003")
        .collect();
    assert_eq!(undefined, [("LINT0003", 3)]);
}

#[test]
fn a_registry_run_reads_the_ranges_that_the_parser_dropped() {
    // The parser keeps no statement for `OPEN QUERY`: its tables are in a
    // dropped range, which the scope analysis must get from the context.
    let source = "DEFINE QUERY q FOR dbb.acct.\n\
                  DO TRANSACTION:\n\
                  FIND FIRST dba.acct EXCLUSIVE-LOCK.\n\
                  OPEN QUERY q FOR EACH dbb.acct NO-LOCK.\n\
                  RELEASE dbb.acct.\n\
                  END.\n\
                  MESSAGE dba.acct.k.\n";
    let locks: Vec<_> = registry_run(TWO, source)
        .into_iter()
        .filter(|(code, _)| *code == "LK002")
        .collect();
    assert_eq!(locks, [("LK002", 3)]);
}
