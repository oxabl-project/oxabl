//! The analyses over a schema of two databases that both have the table
//! `acct` (`docs/design/multi-database.md`): each table is a buffer of its
//! own.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_flow::{FileFlow, FileInput, NodeKind};
use oxabl_nulls::{FieldSources, NullOptions, ValueState};
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader};
use oxabl_scope::{FileScopes, ScopeOptions};
use oxabl_workspace::InMemoryFileSystem;

fn pair() -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let mut files = Vec::new();
    for (at, (name, field)) in [("dba", "ka"), ("dbb", "kb")].into_iter().enumerate() {
        let path = PathBuf::from(format!("/schema/{name}.df"));
        fs.insert(
            path.clone(),
            format!("ADD TABLE \"acct\"\n\nADD FIELD \"{field}\" OF \"acct\" AS integer\n  INITIAL ?\n\n"),
        );
        files.push(DatabaseFiles {
            name: name.to_owned(),
            files: vec![DatabaseFile {
                id: FileId::new(at as u32 + 1),
                path,
            }],
        });
    }
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &[], &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

/// Run `check` over the analyses of `source`.
fn with(source: &str, check: impl FnOnce(FileInput<'_>, &FileFlow, &FileScopes, &Schema)) {
    let schema = pair();
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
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
    let scopes = oxabl_scope::analyze_flow(input, &flow, Some(&schema), &options);
    check(input, &flow, &scopes, &schema);
}

/// Whether the analysis can reach each `MESSAGE` of `source`.
fn reachable(source: &str) -> Vec<bool> {
    let mut found = Vec::new();
    with(source, |input, flow, scopes, _| {
        let nulls = oxabl_nulls::analyze_values(input, flow, scopes, &NullOptions::default());
        let cfg = &flow.units()[0];
        found = cfg
            .nodes()
            .filter(|(_, n)| {
                n.kind == NodeKind::Stmt
                    && source[n.span.start as usize..n.span.end as usize].starts_with("MESSAGE")
            })
            .map(|(node, _)| {
                nulls.value_before(cfg.id(), node, "n") != Some(ValueState::Unreachable)
            })
            .collect();
    });
    found
}

/// The finds of `source` that may have left a record missing where it is
/// used: the 1-based line of each use.
fn missing(source: &str) -> Vec<usize> {
    let mut found = Vec::new();
    with(source, |input, flow, scopes, _| {
        let nulls =
            oxabl_nulls::analyze_file(source, input.tokens, flow, scopes, &NullOptions::default());
        found = nulls
            .missing()
            .iter()
            .map(|m| source[..m.at.start as usize].lines().count())
            .collect();
    });
    found
}

#[test]
fn each_table_of_one_name_is_an_available_atom_of_its_own() {
    let source = "DEFINE VARIABLE n AS INTEGER NO-UNDO.\n\
                  FIND FIRST dba.acct NO-ERROR.\n\
                  FIND FIRST dbb.acct NO-ERROR.\n\
                  IF AVAILABLE dba.acct THEN\n\
                  IF NOT AVAILABLE dbb.acct THEN MESSAGE n.\n\
                  IF AVAILABLE dbb.acct THEN\n\
                  IF NOT AVAILABLE dbb.acct THEN MESSAGE n.\n";
    assert_eq!(reachable(source), [true, false]);
}

#[test]
fn a_hidden_name_of_two_buffers_proves_neither() {
    let source = "DEFINE VARIABLE acct AS INTEGER NO-UNDO.\n\
                  FIND FIRST dba.acct NO-ERROR.\n\
                  FIND FIRST dbb.acct NO-ERROR.\n\
                  IF NOT AVAILABLE acct THEN RETURN.\n\
                  MESSAGE dba.acct.ka.\n\
                  MESSAGE dbb.acct.kb.\n";
    assert_eq!(missing(source), [5, 6]);
}

#[test]
fn a_nullable_field_is_read_from_the_table_of_its_database() {
    let source = "FIND FIRST dbb.acct NO-LOCK.\n\
                  IF dbb.acct.kb > 0 THEN MESSAGE \"m\".\n";
    let mut names = Vec::new();
    with(source, |input, flow, scopes, schema| {
        let sources = FieldSources { schema, scopes };
        let nulls = oxabl_nulls::analyze_fields(input, flow, &sources, &NullOptions::default());
        names = nulls
            .field_values()
            .iter()
            .map(|u| u.name.clone())
            .collect();
    });
    assert_eq!(names, ["acct.kb"]);
}
