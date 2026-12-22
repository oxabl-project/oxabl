//! The resolution of names against a schema of two or more databases
//! (`docs/design/multi-database.md`).

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_schema::{
    DatabaseFile, DatabaseFiles, DatabaseId, KeyScope, LookupKey, LookupSpace, LookupVia, Schema,
    SchemaLoader, SequenceId,
};
use oxabl_semantic::{
    AnalysisContext, Resolution, Semantic, SequenceResolution, SymbolKind, UnresolvedReason,
    analyze_file,
};
use oxabl_workspace::InMemoryFileSystem;

/// A database, its sequences, and whether a schema file describes it.
type Spec<'a> = (&'a str, Option<&'a [&'a str]>);

fn load(databases: &[Spec], aliases: &[(&str, &str)]) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let databases: Vec<DatabaseFiles> = databases
        .iter()
        .zip(1u32..)
        .map(|((name, sequences), id)| DatabaseFiles {
            name: (*name).to_owned(),
            files: sequences
                .map(|sequences| {
                    let path = PathBuf::from(format!("/schema/{name}.df"));
                    let text: String = sequences
                        .iter()
                        .map(|sequence| format!("ADD SEQUENCE \"{sequence}\"\n\n"))
                        .collect();
                    fs.insert(
                        path.clone(),
                        format!("ADD TABLE \"t{id}\"\n\nADD FIELD \"k\" OF \"t{id}\" AS integer\n\n{text}"),
                    );
                    DatabaseFile {
                        id: FileId::new(id),
                        path,
                    }
                })
                .into_iter()
                .collect(),
        })
        .collect();
    let aliases: Vec<(String, DatabaseId)> = aliases
        .iter()
        .map(|(alias, database)| {
            let position = databases.iter().position(|d| d.name == *database).unwrap();
            let position = u8::try_from(position).unwrap();
            ((*alias).to_owned(), DatabaseId::new(position))
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&databases, &aliases, &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

/// `seqab` in both, `seqa` in `dba`, `seqb` in `dbb`.
const DBA: Spec = ("dba", Some(&["seqab", "seqa"]));
const DBB: Spec = ("dbb", Some(&["seqab", "seqb"]));
const AUDIT: Spec = ("audit", None);

fn analyze(source: &str, schema: &Schema) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools);
    analyze_file(program.statements, &ctx)
}

fn sequence_name(schema: &Schema, id: SequenceId) -> &str {
    schema.qualified_sequence_name(id)
}

fn names(schema: &Schema, ids: &[SequenceId]) -> String {
    let names: Vec<&str> = ids.iter().map(|&id| sequence_name(schema, id)).collect();
    names.join(",")
}

fn key_text(key: &LookupKey) -> String {
    assert_eq!(key.space, LookupSpace::Sequence);
    let scope = match &key.scope {
        KeyScope::Any => "any".to_owned(),
        KeyScope::In(database) => format!("in({})", database.as_str()),
        KeyScope::Runtime => "runtime".to_owned(),
    };
    let via = match key.via {
        None => "",
        Some(LookupVia::DictDb) => " via dictdb",
        Some(LookupVia::Alias) => " via alias",
    };
    format!("{scope} {}{via}", key.written.as_str())
}

/// Each sequence resolution as `written: answer | key`, in source order.
fn sequences(source: &str, semantic: &Semantic, schema: &Schema) -> Vec<String> {
    let mut entries: Vec<_> = semantic.sequence_resolutions.iter().collect();
    entries.sort_by_key(|(span, _)| span.start);
    entries
        .into_iter()
        .map(|(span, (resolution, key))| {
            let answer = match resolution {
                SequenceResolution::One(id) => format!("one {}", sequence_name(schema, *id)),
                SequenceResolution::Uncertain { best, reason } => {
                    format!("uncertain {reason:?} {}", sequence_name(schema, *best))
                }
                SequenceResolution::Ambiguous {
                    candidates,
                    truncated: false,
                } => format!("ambiguous {}", names(schema, candidates)),
                SequenceResolution::NotKnown {
                    candidates,
                    truncated: false,
                    reason,
                } => format!("not-known {reason:?} [{}]", names(schema, candidates)),
                other => panic!("unexpected truncation: {other:?}"),
            };
            let written = &source[span.start as usize..span.end as usize];
            format!("{written}: {answer} | {}", key_text(key))
        })
        .collect()
}

/// What `references` says of each sequence operand.
fn operands(semantic: &Semantic) -> Vec<&'static str> {
    semantic
        .references
        .iter()
        .filter_map(|(_, resolution)| match resolution {
            Resolution::Resolved(symbol) => {
                (semantic.symbols.get(*symbol).kind == SymbolKind::Sequence).then_some("resolved")
            }
            Resolution::Unresolved { name, reason } => (name.as_str().starts_with("seq")
                || name.as_str() == "nope")
                .then_some(match reason {
                    UnresolvedReason::External => "external",
                    UnresolvedReason::NotInScope => "unknown",
                    _ => "other",
                }),
        })
        .collect()
}

#[track_caller]
fn check(schema: &Schema, source: &str, expected: &[&str], references: &[&str]) {
    let semantic = analyze(source, schema);
    assert_eq!(sequences(source, &semantic, schema), expected, "{source}");
    assert_eq!(operands(&semantic), references, "{source}");
}

#[test]
fn an_unqualified_sequence_is_looked_up_in_every_database() {
    let schema = load(&[DBA, DBB], &[]);
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqa).",
        &["seqa: one dba.seqa | any seqa"],
        &["resolved"],
    );
    check(
        &schema,
        "MESSAGE CURRENT-VALUE(seqab).",
        &["seqab: ambiguous dba.seqab,dbb.seqab | any seqab"],
        &["external"],
    );
    check(&schema, "MESSAGE NEXT-VALUE(nope).", &[], &["unknown"]);
}

#[test]
fn the_database_argument_names_the_database() {
    let schema = load(&[DBA, DBB], &[("app", "dbb")]);
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqab, dbb).",
        &["seqab: one dbb.seqab | in(dbb) seqab"],
        &["resolved"],
    );
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqab, DICTDB).",
        &["seqab: one dba.seqab | in(dba) seqab via dictdb"],
        &["resolved"],
    );
    check(
        &schema,
        "MESSAGE CURRENT-VALUE(seqab, app).",
        &["seqab: one dbb.seqab | in(dbb) seqab via alias"],
        &["resolved"],
    );
    check(&schema, "MESSAGE NEXT-VALUE(seqa, dbb).", &[], &["unknown"]);
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqab, xx).",
        &["seqab: not-known UnknownSequenceDatabase [dba.seqab,dbb.seqab] | any seqab"],
        &["external"],
    );
}

#[test]
fn two_sequences_of_one_name_are_two_symbols() {
    let schema = load(&[DBA, DBB], &[]);
    let semantic = analyze(
        "MESSAGE NEXT-VALUE(seqab, dba) NEXT-VALUE(seqab, dbb) NEXT-VALUE(seqab, dba).",
        &schema,
    );
    let symbols: Vec<_> = semantic
        .references
        .iter()
        .filter_map(|(_, resolution)| match resolution {
            Resolution::Resolved(symbol) => Some(*symbol),
            Resolution::Unresolved { .. } => None,
        })
        .collect();
    assert_eq!(symbols.len(), 3);
    assert_eq!(symbols[0], symbols[2]);
    assert_ne!(symbols[0], symbols[1]);
}

#[test]
fn a_qualified_operand_is_no_sequence_use() {
    let schema = load(&[DBA, DBB], &[]);
    check(
        &schema,
        "MESSAGE NEXT-VALUE(dbb.seqab).",
        &[],
        &["external"],
    );
    check(
        &schema,
        "MESSAGE CURRENT-VALUE(dbb.nope).",
        &[],
        &["external"],
    );
}

#[test]
fn a_dynamic_function_names_its_database_with_a_string() {
    let schema = load(&[DBA, DBB], &[]);
    check(
        &schema,
        r#"MESSAGE DYNAMIC-NEXT-VALUE("seqab", "dbb")."#,
        &[r#""seqab": one dbb.seqab | in(dbb) seqab"#],
        &["resolved"],
    );
    check(
        &schema,
        r#"MESSAGE DYNAMIC-CURRENT-VALUE("seqab", "dictdb")."#,
        &[r#""seqab": one dba.seqab | in(dba) seqab via dictdb"#],
        &["resolved"],
    );
    check(
        &schema,
        r#"DEFINE VARIABLE v AS CHARACTER. MESSAGE DYNAMIC-NEXT-VALUE("seqab", v)."#,
        &[r#""seqab": not-known UnknownSequenceDatabase [dba.seqab,dbb.seqab] | any seqab"#],
        &["external"],
    );
}

#[test]
fn a_database_with_no_file_could_hold_the_sequence() {
    let schema = load(&[DBA, DBB, AUDIT], &[]);
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqab, audit).",
        &["seqab: not-known NoFileQualifier [] | in(audit) seqab"],
        &["external"],
    );
    check(
        &schema,
        "MESSAGE NEXT-VALUE(nope).",
        &["nope: not-known NoFile [] | any nope"],
        &["external"],
    );
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqa).",
        &["seqa: uncertain NoFile dba.seqa | any seqa"],
        &["external"],
    );
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqab).",
        &["seqab: ambiguous dba.seqab,dbb.seqab | any seqab"],
        &["external"],
    );
    check(
        &schema,
        "MESSAGE NEXT-VALUE(seqa, dba).",
        &["seqa: one dba.seqa | in(dba) seqa"],
        &["resolved"],
    );
}

#[test]
fn one_database_has_no_side_table() {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/schema/one.df");
    fs.insert(path.clone(), "ADD SEQUENCE \"seqa\"\n\n".to_owned());
    let (schema, _) = SchemaLoader::load_files(&[path], &fs);
    check(&schema, "MESSAGE NEXT-VALUE(seqa).", &[], &["resolved"]);
    check(
        &schema,
        "MESSAGE NEXT-VALUE(dictdb.seqa).",
        &[],
        &["resolved"],
    );
}
