//! The resolution of names against a schema of two or more databases
//! (`docs/design/multi-database.md`).

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_schema::fold_atom;
use oxabl_schema::{
    Binding, DatabaseFile, DatabaseFiles, DatabaseId, DatabaseScope, KeyScope, Lookup, LookupKey,
    LookupKind, LookupSpace, LookupVia, Schema, SchemaLoader, SequenceId, TableId,
};
use oxabl_semantic::{
    AnalysisContext, Resolution, Semantic, SequenceResolution, SiteTarget, SourceContext,
    SymbolKind, TableResolution, UnresolvedReason, analyze_file,
};
use oxabl_workspace::InMemoryFileSystem;

#[path = "multi_database/cases.rs"]
mod cases;
#[path = "multi_database/names.rs"]
mod names;
#[path = "multi_database/parity.rs"]
mod parity;
#[path = "multi_database/programs.rs"]
mod programs;
#[path = "multi_database/replay.rs"]
mod replay;

/// A database, its sequences, and whether a schema file describes it.
type Spec<'a> = (&'a str, Option<&'a [&'a str]>);

fn load(databases: &[Spec], aliases: &[(&str, &str)]) -> Schema {
    let texts: Vec<_> = databases
        .iter()
        .zip(1u32..)
        .map(|((name, sequences), id)| {
            let text = sequences.map(|sequences| {
                let sequences: String = sequences
                    .iter()
                    .map(|sequence| format!("ADD SEQUENCE \"{sequence}\"\n\n"))
                    .collect();
                format!("{}{sequences}", table(&format!("t{id}"), &["k"]))
            });
            (*name, text)
        })
        .collect();
    load_texts(&texts, aliases)
}

/// The `.df` text of a table and its integer fields.
fn table(name: &str, fields: &[&str]) -> String {
    let fields: String = fields
        .iter()
        .map(|field| format!("ADD FIELD \"{field}\" OF \"{name}\" AS integer\n\n"))
        .collect();
    format!("ADD TABLE \"{name}\"\n\n{fields}")
}

/// Each database with the text of its schema file, if it has one.
fn load_texts(databases: &[(&str, Option<String>)], aliases: &[(&str, &str)]) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let databases: Vec<DatabaseFiles> = databases
        .iter()
        .zip(1u32..)
        .map(|((name, text), id)| DatabaseFiles {
            name: (*name).to_owned(),
            files: text
                .as_ref()
                .map(|text| {
                    let path = PathBuf::from(format!("/schema/{name}.df"));
                    fs.insert(path.clone(), text.clone());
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

/// `dba` holds `acct` and `onlya`, `dbb` holds `acct` and `onlyb`. With
/// `audit`, a third database has no file.
fn tables(audit: bool) -> Schema {
    let dba = table("acct", &["ka"]) + &table("onlya", &["x"]) + &table("sole", &["s"]);
    let dbb = table("acct", &["kb"]) + &table("onlyb", &["y"]);
    let mut databases = vec![("dba", Some(dba)), ("dbb", Some(dbb))];
    if audit {
        databases.push(("audit", None));
    }
    load_texts(&databases, &[("app", "dbb")])
}

/// `seqab` in both, `seqa` in `dba`, `seqb` in `dbb`.
const DBA: Spec = ("dba", Some(&["seqab", "seqa"]));
const DBB: Spec = ("dbb", Some(&["seqab", "seqb"]));
const AUDIT: Spec = ("audit", None);

fn analyze(source: &str, schema: &Schema) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges);
    let semantic = analyze_file(program.statements, &ctx);
    parity::check(source, &program, schema, false, &semantic);
    semantic
}

fn sequence_name(schema: &Schema, id: SequenceId) -> &str {
    schema.qualified_sequence_name(id)
}

fn names(schema: &Schema, ids: &[SequenceId]) -> String {
    let names: Vec<&str> = ids.iter().map(|&id| sequence_name(schema, id)).collect();
    names.join(",")
}

fn key_text(key: &LookupKey) -> String {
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
    let mut entries: Vec<_> = semantic.sequence_resolutions().iter().collect();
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
            assert_eq!(key.space, LookupSpace::Sequence);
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

fn table_names(schema: &Schema, ids: &[TableId]) -> String {
    let names: Vec<&str> = ids.iter().map(|&id| schema.qualified_name(id)).collect();
    names.join(",")
}

/// Each table resolution as `written: answer | key`, in source order.
fn records(source: &str, semantic: &Semantic, schema: &Schema) -> Vec<String> {
    let mut entries: Vec<_> = semantic.table_resolutions().iter().collect();
    entries.sort_by_key(|(span, _)| (span.start, span.end));
    entries
        .into_iter()
        .map(|(span, (resolution, key))| {
            let mut key_of = key_text(key);
            assert_eq!(key.space, LookupSpace::Table);
            let answer = match resolution {
                TableResolution::One(id) => format!("one {}", schema.qualified_name(*id)),
                TableResolution::Uncertain { best, reason } => {
                    format!("uncertain {reason:?} {}", schema.qualified_name(*best))
                }
                TableResolution::Ambiguous {
                    candidates,
                    truncated: false,
                } => format!("ambiguous {}", table_names(schema, candidates)),
                TableResolution::NotKnown {
                    candidates,
                    truncated: false,
                    reason,
                    qualifier_key,
                } => {
                    if let Some(other) = qualifier_key {
                        key_of = format!("{key_of} + {}", key_text(other));
                    }
                    format!("not-known {reason:?} [{}]", table_names(schema, candidates))
                }
                other => panic!("unexpected truncation: {other:?}"),
            };
            let written = &source[span.start as usize..span.end as usize];
            format!("{written}: {answer} | {key_of}")
        })
        .collect()
}

/// What `references` says of each name of the source, in source order:
/// `text=resolved`, `text=external` or `text=unknown`.
fn answers(source: &str, semantic: &Semantic) -> Vec<String> {
    let mut answers: Vec<String> = semantic
        .references
        .iter()
        .map(|(_, resolution)| match resolution {
            Resolution::Resolved(symbol) => {
                let name = semantic.symbols.get(*symbol).name.as_str();
                format!("{name}=resolved")
            }
            Resolution::Unresolved { name, reason } => {
                let reason = match reason {
                    UnresolvedReason::External => "external",
                    UnresolvedReason::NotInScope => "unknown",
                    other => panic!("unexpected reason {other:?} in {source}"),
                };
                format!("{}={reason}", name.as_str())
            }
        })
        .collect();
    answers.sort();
    answers
}

#[track_caller]
fn check_records(schema: &Schema, source: &str, expected: &[&str], names: &[&str]) {
    let semantic = analyze(source, schema);
    assert_eq!(records(source, &semantic, schema), expected, "{source}");
    assert_eq!(answers(source, &semantic), names, "{source}");
}

#[test]
fn a_record_name_is_looked_up_in_every_database() {
    let schema = tables(false);
    check_records(
        &schema,
        "FIND FIRST onlya.",
        &["onlya: one dba.onlya | any onlya"],
        &[],
    );
    check_records(
        &schema,
        "FIND FIRST acct.",
        &["acct: ambiguous dba.acct,dbb.acct | any acct"],
        &[],
    );
    check_records(&schema, "FIND FIRST nope.", &[], &[]);
}

#[test]
fn a_qualifier_names_the_database_of_a_record() {
    let schema = tables(false);
    check_records(
        &schema,
        "FIND FIRST dbb.acct.\nFIND FIRST DICTDB.acc.\nFIND FIRST app.acct.",
        &[
            "dbb.acct: one dbb.acct | in(dbb) acct",
            "DICTDB.acc: one dba.acct | in(dba) acc via dictdb",
            "app.acct: one dbb.acct | in(dbb) acct via alias",
        ],
        &[],
    );
    check_records(&schema, "FIND FIRST dbb.onlya.", &[], &[]);
    check_records(
        &schema,
        "FIND FIRST xx.acct.",
        &["xx.acct: not-known UnknownQualifier [dba.acct,dbb.acct] | any acct + in(xx) acct"],
        &[],
    );
}

#[test]
fn a_field_of_an_ambiguous_record_is_silent() {
    let schema = tables(false);
    check_records(
        &schema,
        "MESSAGE acct.ka.",
        &["acct: ambiguous dba.acct,dbb.acct | any acct"],
        &["acct=external", "ka=external"],
    );
    check_records(
        &schema,
        "MESSAGE AVAILABLE(acct).",
        &["acct: ambiguous dba.acct,dbb.acct | any acct"],
        &["acct=external", "available=external"],
    );
    check_records(
        &schema,
        "MESSAGE onlya.x onlya.nope.",
        &[
            "onlya: one dba.onlya | any onlya",
            "onlya: one dba.onlya | any onlya",
        ],
        &[
            "nope=unknown",
            "onlya=resolved",
            "onlya=resolved",
            "x=resolved",
        ],
    );
}

#[test]
fn a_three_part_name_is_a_field_of_that_database() {
    let schema = tables(false);
    check_records(
        &schema,
        "MESSAGE dbb.acct.kb dbb.acct.ka.",
        &[
            "dbb.acct: one dbb.acct | in(dbb) acct",
            "dbb.acct: one dbb.acct | in(dbb) acct",
        ],
        &[
            "acct=resolved",
            "acct=resolved",
            "dbb=external",
            "dbb=external",
            "ka=unknown",
            "kb=resolved",
        ],
    );
    check_records(
        &schema,
        "MESSAGE xx.acct.kb.",
        &["xx.acct: not-known UnknownQualifier [dba.acct,dbb.acct] | any acct + in(xx) acct"],
        &["acct=external", "kb=external", "xx=external"],
    );
}

#[test]
fn a_database_wins_over_a_name_in_scope() {
    let schema = tables(false);
    check_records(
        &schema,
        "DEFINE BUFFER dbb FOR onlya.\nMESSAGE dbb.acct.kb.",
        &[
            "onlya: one dba.onlya | any onlya",
            "dbb.acct: one dbb.acct | in(dbb) acct",
        ],
        &["acct=resolved", "dbb=external", "kb=resolved"],
    );
}

#[test]
fn a_chain_with_no_field_of_the_table_is_no_record() {
    let schema = tables(false);
    check_records(
        &schema,
        "MESSAGE xx.acct.nope.",
        &[],
        &["acct=unknown", "xx=unknown"],
    );
}

/// The operands of such a statement are read from its tokens, never from the
/// words that one database harvests.
#[test]
fn a_word_of_skipped_text_is_no_record_position() {
    let schema = tables(false);
    check_records(&schema, "DEFINE QUERY q FOR dbb.acct.", &[], &[]);
}

#[test]
fn the_default_buffers_of_two_tables_are_two_symbols() {
    let schema = tables(false);
    let semantic = analyze("MESSAGE dba.acct.ka dbb.acct.kb.", &schema);
    let buffers: std::collections::BTreeSet<_> = semantic
        .references
        .iter()
        .filter_map(|(_, resolution)| match resolution {
            Resolution::Resolved(symbol) => {
                let symbol_of = semantic.symbols.get(*symbol);
                (symbol_of.kind == SymbolKind::Buffer).then_some(format!("{symbol:?}"))
            }
            Resolution::Unresolved { .. } => None,
        })
        .collect();
    assert_eq!(buffers.len(), 2);
}

#[test]
fn a_database_with_no_file_could_hold_the_table() {
    let schema = tables(true);
    // Each in a file of its own: one statement binds names for the next.
    for expected in [
        "audit.acct: not-known NoFileQualifier [] | in(audit) acct",
        "onlya: uncertain NoFile dba.onlya | any onlya",
        "nope: not-known NoFile [] | any nope",
        "onl: not-known NoFile [dba.onlya,dbb.onlyb] | any onl",
        "acct: ambiguous dba.acct,dbb.acct | any acct",
    ] {
        let (name, _) = expected.split_once(':').unwrap();
        check_records(&schema, &format!("FIND FIRST {name}."), &[expected], &[]);
    }
    check_records(
        &schema,
        "MESSAGE onlya.x.",
        &["onlya: uncertain NoFile dba.onlya | any onlya"],
        &["onlya=external", "x=external"],
    );
}

#[test]
fn one_database_keeps_no_table_resolution() {
    let mut fs = InMemoryFileSystem::new();
    let path = PathBuf::from("/schema/one.df");
    fs.insert(path.clone(), table("acct", &["ka"]));
    let (schema, _) = SchemaLoader::load_files(&[path], &fs);
    check_records(
        &schema,
        "FIND FIRST acct.\nMESSAGE dictdb.acct.ka acc.ka.",
        &[],
        &[
            "acct=resolved",
            "acct=resolved",
            "dictdb=external",
            "ka=resolved",
            "ka=resolved",
        ],
    );
    let source = "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE \"acct\".";
    let semantic = analyze(source, &schema);
    assert!(semantic.table_resolutions().is_empty());
    assert!(semantic.unanswered_lookups().is_empty());
}

#[test]
fn a_buffer_takes_the_table_of_its_database() {
    let schema = tables(false);
    check_records(
        &schema,
        "DEFINE BUFFER b FOR dbb.acct.\nMESSAGE b.kb b.ka.",
        &["dbb.acct: one dbb.acct | in(dbb) acct"],
        &["b=resolved", "b=resolved", "ka=unknown", "kb=resolved"],
    );
    check_records(
        &schema,
        "DEFINE BUFFER b FOR acct.\nMESSAGE b.ka.",
        &["acct: ambiguous dba.acct,dbb.acct | any acct"],
        &["b=resolved", "ka=external"],
    );
}

#[test]
fn a_buffer_wins_over_the_schema() {
    let schema = tables(false);
    check_records(
        &schema,
        "DEFINE BUFFER acct FOR dbb.acct.\nPROCEDURE p:\n FIND FIRST acct.\n MESSAGE acct.kb.\nEND.",
        &["dbb.acct: one dbb.acct | in(dbb) acct"],
        &["acct=resolved", "kb=resolved"],
    );
}

#[test]
fn a_temp_table_is_like_a_table_of_its_database() {
    let schema = tables(false);
    check_records(
        &schema,
        "DEFINE TEMP-TABLE tt LIKE dbb.acct.\nMESSAGE tt.kb.",
        &["dbb.acct: one dbb.acct | in(dbb) acct"],
        &["kb=external", "tt=resolved"],
    );
    check_records(
        &schema,
        "DEFINE TEMP-TABLE tt LIKE acct.\nMESSAGE tt.ka.",
        &["acct: ambiguous dba.acct,dbb.acct | any acct"],
        &["ka=external", "tt=resolved"],
    );
    // The compiler refuses this with 425: `LIKE` sees no `DEFINE BUFFER` name.
    let source = "DEFINE BUFFER acct FOR dba.acct.\nDEFINE TEMP-TABLE tt LIKE acct.";
    let semantic = analyze(source, &schema);
    let (tt, _) = semantic
        .symbols
        .iter()
        .find(|(_, symbol)| symbol.name.as_str() == "tt")
        .unwrap();
    assert_eq!(semantic.symbols.temp_table_like(tt), None);
    check_records(
        &schema,
        "DEFINE BUFFER acct FOR dba.acct.\nDEFINE TEMP-TABLE tt LIKE acct.\nMESSAGE tt.ka.",
        &[
            "dba.acct: one dba.acct | in(dba) acct",
            "acct: ambiguous dba.acct,dbb.acct | any acct",
        ],
        &["ka=external", "tt=resolved"],
    );
}

#[test]
fn a_for_record_has_a_table_resolution() {
    let schema = tables(false);
    check_records(
        &schema,
        "FOR EACH dbb.acct:\n MESSAGE kb.\nEND.",
        &["dbb.acct: one dbb.acct | in(dbb) acct"],
        &["kb=resolved"],
    );
    check_records(
        &schema,
        "FOR EACH onlya:\n MESSAGE x onlya.x.\nEND.",
        &["onlya: one dba.onlya | any onlya"],
        &["onlya=resolved", "x=resolved", "x=resolved"],
    );
    check_records(
        &schema,
        "FOR EACH acct:\n MESSAGE acct.ka.\nEND.",
        &["acct: ambiguous dba.acct,dbb.acct | any acct"],
        &["acct=resolved", "ka=external"],
    );
}

fn analyze_as(context: SourceContext, source: &str, schema: &Schema) -> Semantic {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_source_context(context);
    let semantic = analyze_file(program.statements, &ctx);
    let fragment = context == SourceContext::IncludeFragment;
    parity::check(source, &program, schema, fragment, &semantic);
    semantic
}

fn check_in(context: SourceContext, source: &str, expected: &[&str]) {
    let schema = tables(false);
    let semantic = analyze_as(context, source, &schema);
    assert_eq!(records(source, &semantic, &schema), expected, "{source}");
}

#[test]
fn an_includer_may_bind_a_name_of_its_include_file() {
    let fragment = SourceContext::IncludeFragment;
    check_in(
        fragment,
        "FIND FIRST acct.",
        &["acct: not-known Fragment [dba.acct,dbb.acct] | any acct"],
    );
    check_in(
        fragment,
        "PROCEDURE p:\n FIND FIRST acct.\nEND.",
        &["acct: not-known Fragment [dba.acct,dbb.acct] | any acct"],
    );
    check_in(
        fragment,
        "FIND FIRST sol.",
        &["sol: not-known Fragment [dba.sole] | any sol"],
    );
    check_in(
        fragment,
        "PROCEDURE p:\n FIND FIRST sol.\nEND.",
        &["sol: one dba.sole | any sol"],
    );
    check_in(
        fragment,
        "FIND FIRST sole.\nFIND FIRST dbb.acc.",
        &[
            "sole: one dba.sole | any sole",
            "dbb.acc: one dbb.acct | in(dbb) acc",
        ],
    );
}

#[test]
fn two_buffers_of_one_name_follow_the_doubt_of_the_name() {
    let two = "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.";
    let last = |context, schema: &Schema, written: &str| {
        let source = format!("{two}\nFIND FIRST {written}.");
        let semantic = analyze_as(context, &source, schema);
        records(&source, &semantic, schema).pop().expect("a record")
    };
    let unit = SourceContext::CompilationUnit;
    assert_eq!(
        last(SourceContext::IncludeFragment, &tables(false), "acct"),
        "acct: not-known Fragment [dba.acct,dbb.acct] | any acct"
    );
    // Two buffers of an exact name are refused whatever a database with no
    // file holds (MB44). It may hold the name of an abbreviation.
    assert_eq!(
        last(unit, &tables(true), "acct"),
        "acct: ambiguous dba.acct,dbb.acct | any acct"
    );
    assert_eq!(
        last(unit, &tables(true), "acc"),
        "acc: not-known NoFile [dba.acct,dbb.acct] | any acc"
    );
    assert_eq!(
        last(unit, &tables(false), "acc"),
        "acc: ambiguous dba.acct,dbb.acct | any acc"
    );
}

#[test]
fn an_unread_base_class_may_bind_an_ambiguous_name() {
    let schema = tables(false);
    check_records(
        &schema,
        "CLASS c INHERITS unknown.Base:\n METHOD VOID m():\n  FIND FIRST acct.\n  FIND FIRST onlya.\n END METHOD.\nEND CLASS.",
        &[
            "acct: not-known UnreadBase [dba.acct,dbb.acct] | any acct",
            "onlya: one dba.onlya | any onlya",
        ],
        &[],
    );
}

#[test]
fn an_abbreviation_that_an_includer_may_bind_links_no_table() {
    let schema = tables(false);
    for (context, linked) in [
        (SourceContext::CompilationUnit, true),
        (SourceContext::IncludeFragment, false),
    ] {
        let semantic = analyze_as(context, "DEFINE BUFFER b FOR sol.", &schema);
        let buffer = semantic
            .symbols
            .iter()
            .find(|(_, symbol)| symbol.name.as_str() == "b")
            .unwrap()
            .1;
        assert_eq!(buffer.table_id.is_some(), linked, "{context:?}");
    }
}

#[track_caller]
fn check_bound(schema: &Schema, source: &str, expected: &[&str]) {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges);
    let semantic = analyze_file(program.statements, &ctx);
    assert_eq!(records(source, &semantic, schema), expected, "{source}");
}

const BBB: &str = "dbb.acct: one dbb.acct | in(dbb) acct";
const AAA: &str = "dba.acct: one dba.acct | in(dba) acct";
const BOUND_B: &str = "acct: one dbb.acct | any acct";
const BOTH: &str = "acct: ambiguous dba.acct,dbb.acct | any acct";
const DOUBT: &str = "acct: not-known Binding [dba.acct,dbb.acct] | any acct";

#[test]
fn a_statement_binds_the_default_buffer_of_a_name() {
    let schema = tables(false);
    check_bound(
        &schema,
        "FIND FIRST dbb.acct.\nFIND FIRST acct.\nFIND FIRST acc.",
        &[BBB, BOUND_B, "acc: one dbb.acct | any acc"],
    );
    check_records(
        &schema,
        "FIND FIRST dbb.acct.\nMESSAGE acct.kb.",
        &[BBB, BOUND_B],
        &["acct=resolved", "kb=resolved"],
    );
    check_bound(
        &schema,
        "FIND FIRST DICTDB.acct.\nFIND FIRST acct.",
        &[
            "DICTDB.acct: one dba.acct | in(dba) acct via dictdb",
            "acct: one dba.acct | any acct",
        ],
    );
    check_bound(
        &schema,
        "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acct.",
        &[AAA, BBB, BOTH],
    );
}

#[test]
fn a_routine_has_buffers_of_its_own() {
    let schema = tables(false);
    // A procedure starts empty, and its FIND reaches the main block.
    check_bound(
        &schema,
        "FIND FIRST dbb.acct.\nPROCEDURE p:\n FIND FIRST acct.\nEND.",
        &[BBB, BOTH],
    );
    check_bound(
        &schema,
        "PROCEDURE p:\n FIND FIRST dbb.acct.\nEND.\nFIND FIRST acct.",
        &[BBB, BOUND_B],
    );
    check_bound(
        &schema,
        "ON CHOOSE OF b DO:\n FIND FIRST dbb.acct.\nEND.\nFIND FIRST acct.",
        &[BBB, BOUND_B],
    );
    // A member of a class sees no buffer of another member.
    check_bound(
        &schema,
        "CLASS c:\n METHOD PUBLIC VOID m():\n  FIND FIRST dbb.acct.\n END METHOD.\n \
         METHOD PUBLIC VOID n():\n  FIND FIRST acct.\n END METHOD.\nEND CLASS.",
        &[BBB, BOTH],
    );
}

#[test]
fn a_header_names_the_buffer_of_its_block() {
    let schema = tables(false);
    check_bound(
        &schema,
        "FOR EACH dbb.acct:\n FIND FIRST acct.\nEND.\nFIND FIRST acct.",
        &[BBB, BOUND_B, BOTH],
    );
    for header in ["DO FOR", "REPEAT FOR"] {
        check_bound(
            &schema,
            &format!("{header} dbb.acct:\n FIND FIRST acct.\nEND."),
            &[BBB, BOUND_B],
        );
    }
    check_records(
        &schema,
        "FOR EACH dba.onlya, EACH dbb.acct:\n MESSAGE acct.kb.\nEND.",
        &["dba.onlya: one dba.onlya | in(dba) onlya", BBB, BOUND_B],
        &["acct=resolved", "kb=resolved"],
    );
    // Two tables of one name that one header opens: no run decided it.
    check_bound(
        &schema,
        "FOR EACH dba.acct, EACH dbb.acct:\n FIND FIRST acct.\nEND.",
        &[AAA, BBB, DOUBT],
    );
    // A `FOR` record with no certain table takes the binding.
    check_records(
        &schema,
        "FIND FIRST dbb.acct.\nFOR EACH acct:\n MESSAGE acct.kb.\nEND.",
        &[BBB, BOUND_B],
        &["acct=resolved", "kb=resolved"],
    );
}

#[test]
fn a_trigger_opens_its_table() {
    let schema = tables(false);
    check_bound(
        &schema,
        "TRIGGER PROCEDURE FOR WRITE OF dbb.acct.\nFIND FIRST acct.",
        &[BBB, BOUND_B],
    );
    check_bound(
        &schema,
        "ON WRITE OF dbb.acct DO:\n FIND FIRST acct.\nEND.",
        &[BBB, BOUND_B],
    );
}

#[test]
fn a_define_buffer_takes_the_bound_table() {
    check_records(
        &tables(false),
        "FIND FIRST dbb.acct.\nDEFINE BUFFER b FOR acct.\nMESSAGE b.kb.",
        &[BBB, BOUND_B],
        &["b=resolved", "kb=resolved"],
    );
}

#[test]
fn a_name_that_is_not_known_leaves_the_binding_unknown() {
    check_bound(
        &tables(false),
        "FIND FIRST dbb.acct.\nFIND FIRST xx.acct.\nFIND FIRST acct.",
        &[
            BBB,
            "xx.acct: not-known UnknownQualifier [dba.acct,dbb.acct] | any acct + in(xx) acct",
            DOUBT,
        ],
    );
    check_bound(
        &tables(true),
        "FIND FIRST dba.acct.\nFIND FIRST acct.",
        &[AAA, "acct: uncertain NoFile dba.acct | any acct"],
    );
}

#[test]
fn a_lookup_row_records_what_the_bindings_gave() {
    let schema = tables(false);
    let source = "FIND FIRST dbb.acct.\nFIND FIRST acct.\nFIND FIRST onlya.\nFIND FIRST onlya.";
    let semantic = analyze(source, &schema);
    let mut bound: Vec<(u32, &str)> = semantic
        .table_bindings()
        .iter()
        .map(|(span, binding)| match binding {
            Binding::Bound(id) => (span.start, schema.qualified_name(*id)),
            other => panic!("{other:?}"),
        })
        .collect();
    bound.sort_unstable();
    let second_acct = source.find("\nFIND FIRST acct").unwrap() + "\nFIND FIRST ".len();
    let second_onlya = source.rfind("onlya").unwrap();
    let expected = [(second_acct, "dbb.acct"), (second_onlya, "dba.onlya")]
        .map(|(at, name)| (u32::try_from(at).unwrap(), name));
    assert_eq!(bound, expected);
}

#[test]
fn an_include_file_sees_the_buffers_that_it_binds() {
    check_in(
        SourceContext::IncludeFragment,
        "FIND FIRST dbb.acct.\nFIND FIRST acct.",
        &[BBB, BOUND_B],
    );
}

#[test]
fn a_record_function_reaches_its_record() {
    let schema = tables(false);
    for source in [
        "MESSAGE AVAILABLE dbb.acct.\nFIND FIRST acct.",
        "MESSAGE ROWID(dbb.acct).\nFIND FIRST acct.",
        "DEFINE VARIABLE h AS HANDLE.\nh = BUFFER dbb.acct:HANDLE.\nFIND FIRST acct.",
    ] {
        check_bound(&schema, source, &[BBB, BOUND_B]);
    }
    check_records(
        &schema,
        "MESSAGE AVAILABLE dbb.acct AVAILABLE(dba.onlya).",
        &[BBB, "dba.onlya: one dba.onlya | in(dba) onlya"],
        &[
            "acct=resolved",
            "available=external",
            "available=external",
            "dba=external",
            "dbb=external",
            "onlya=resolved",
        ],
    );
    // `CAN-FIND` opens nothing, in a routine as in the main block.
    check_bound(
        &schema,
        "PROCEDURE p:\n MESSAGE CAN-FIND(FIRST dbb.acct).\nEND.\nFIND FIRST acct.",
        &[BBB, BOTH],
    );
    // `BUFFER t` opens where a field of the same statement only taints.
    check_bound(
        &schema,
        "PROCEDURE p:\n PUBLISH \"e\" (BUFFER onlya:HANDLE).\n FIND FIRST onl.\nEND.",
        &[
            "onlya: one dba.onlya | any onlya",
            "onl: one dba.onlya | any onl",
        ],
    );
    // `CAN-FIND` opens nothing for the statements after it.
    check_bound(
        &schema,
        "IF CAN-FIND(FIRST dbb.acct) THEN.\nFIND FIRST acct.",
        &[BBB, BOTH],
    );
}

#[test]
fn an_operand_that_only_the_text_holds_names_its_table() {
    let schema = tables(false);
    let operands = |source: &str| -> Vec<String> {
        let semantic = analyze(source, &schema);
        let mut found: Vec<_> = semantic
            .operand_resolutions()
            .iter()
            .map(|(span, (resolution, _))| {
                let written = &source[span.start as usize..span.end as usize];
                let table = match resolution {
                    TableResolution::One(id) => schema.qualified_name(*id),
                    _ => "?",
                };
                (span.start, format!("{written}={table}"))
            })
            .collect();
        found.sort_unstable();
        found.into_iter().map(|(_, text)| text).collect()
    };
    assert_eq!(
        operands("FIND FIRST dbb.acct.\nDEFINE QUERY q FOR acct."),
        ["acct=dbb.acct"]
    );
    assert_eq!(
        operands("FIND FIRST dbb.acct.\nMESSAGE CAN-FIND(FIRST dba.onlya OF acct)."),
        ["acct=dbb.acct"]
    );
    // The `OF` of `CAN-FIND` is in no node of the AST.
    assert_eq!(
        operands("FIND FIRST dbb.acct.\nIF CAN-FIND(FIRST dba.onlya OF acct) THEN."),
        ["acct=dbb.acct"]
    );
}

#[test]
fn a_trigger_or_an_accessor_has_buffers_of_its_own() {
    let schema = tables(false);
    // A widget trigger sees no buffer of the block that creates the widget.
    check_bound(
        &schema,
        "DEFINE VARIABLE h AS HANDLE.\nFIND FIRST dbb.acct.\n\
         CREATE BUTTON h TRIGGERS:\n ON CHOOSE DO:\n  FIND FIRST acct.\n END.\nEND TRIGGERS.",
        &[BBB, BOTH],
    );
    check_bound(
        &schema,
        "CLASS c:\n DEFINE PUBLIC PROPERTY p AS INTEGER NO-UNDO\n  GET.\n  SET(v AS INTEGER):\n\
         FIND FIRST dbb.acct.\n   FIND FIRST acct.\n  END SET.\n\
         METHOD PUBLIC VOID m():\n  FIND FIRST acct.\n END METHOD.\nEND CLASS.",
        &[BBB, BOUND_B, BOTH],
    );
    // What a trigger block opens leaves the name not known outside it.
    check_bound(
        &schema,
        "ON WRITE OF dbb.acct DO:\n FIND FIRST acct.\nEND.\nFIND FIRST acct.",
        &[BBB, BOUND_B, DOUBT],
    );
    check_bound(
        &schema,
        "TRIGGER PROCEDURE FOR WRITE OF dbb.acct.\nFIND FIRST acct.",
        &[BBB, BOUND_B],
    );
}

/// `dba` also holds a table with the name of the database `dbb`, whose fields
/// are named like tables of `dbb`.
fn database_and_table() -> Schema {
    let dba = table("acct", &["ka"]) + &table("dbb", &["acct", "fa", "invl", "onlyb"]);
    let dbb = table("acct", &["kb"]) + &table("invline", &["i"]) + &table("onlyb", &["y"]);
    load_texts(&[("dba", Some(dba)), ("dbb", Some(dbb))], &[("app", "dba")])
}

/// The keys of the lookups that answered no table, and the qualifiers of the
/// fields of records.
fn other_keys(semantic: &Semantic) -> (Vec<String>, Vec<&str>) {
    let mut keys: Vec<String> = semantic
        .unanswered_lookups()
        .iter()
        .map(|(_, key)| {
            let kind = if key.kind == LookupKind::FieldPosition {
                " field-position"
            } else {
                ""
            };
            format!("{}{kind}", key_text(key))
        })
        .collect();
    keys.sort();
    let mut qualifiers: Vec<&str> = semantic
        .field_qualifiers()
        .iter()
        .map(|qualifier| qualifier.as_str())
        .collect();
    qualifiers.sort_unstable();
    (keys, qualifiers)
}

#[test]
fn a_database_is_read_first_in_a_field_position() {
    let schema = database_and_table();
    check_records(
        &schema,
        "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.kb.",
        &[
            "dbb.acct: one dbb.acct | in(dbb) acct",
            "dbb.acct: one dbb.acct | in(dbb) acct",
        ],
        &["acct=resolved", "dbb=external", "kb=resolved"],
    );
    let find = "dbb: one dba.dbb | any dbb";
    check_records(
        &schema,
        "FIND FIRST dbb.\nDISPLAY dbb.fa.",
        &[find, "dbb: one dba.dbb | any dbb"],
        &["dbb=resolved", "fa=resolved"],
    );
    for record in ["acct", "onlyb"] {
        let source = format!("FIND FIRST dbb.\nDISPLAY dbb.{record}.");
        let entry = format!("dbb.{record}: one dbb.{record} | in(dbb) {record}");
        let mut names = [format!("{record}=resolved"), "dbb=external".to_owned()];
        names.sort();
        check_records(&schema, &source, &[find, &entry], &[&names[0], &names[1]]);
    }
    // MN17: a buffer or a temp-table of the name does not win.
    check_records(
        &schema,
        "DEFINE TEMP-TABLE ttx FIELD acct AS INTEGER.\nDEFINE BUFFER dbb FOR ttx.\n\
         CREATE dbb.\nDISPLAY dbb.acct.",
        &["dbb.acct: one dbb.acct | in(dbb) acct"],
        &["acct=resolved", "dbb=external"],
    );
    check_records(
        &schema,
        "DEFINE TEMP-TABLE dbb FIELD acct AS INTEGER.\nCREATE dbb.\nDISPLAY dbb.acct.",
        &["dbb.acct: one dbb.acct | in(dbb) acct"],
        &["acct=resolved", "dbb=external"],
    );
}

#[test]
fn a_two_part_name_is_a_field_when_the_database_has_no_such_table() {
    let schema = database_and_table();
    for source in [
        "FIND FIRST dbb.\nDISPLAY dbb.f.",
        "FIND FIRST dbb.\nASSIGN dbb.fa = 1.",
        "FIND FIRST dbb.\nDEFINE VARIABLE v LIKE dbb.fa.",
    ] {
        let semantic = analyze(source, &schema);
        assert_eq!(
            records(source, &semantic, &schema),
            ["dbb: one dba.dbb | any dbb", "dbb: one dba.dbb | any dbb"],
            "{source}"
        );
        let written = source.rsplit_once("dbb.").unwrap().1;
        let written = written.split([' ', '.']).next().unwrap();
        let (keys, qualifiers) = other_keys(&semantic);
        assert_eq!(
            keys,
            [format!("in(dbb) {written} field-position")],
            "{source}"
        );
        assert_eq!(qualifiers, [""; 0], "{source}");
        assert!(
            !answers(source, &semantic)
                .iter()
                .any(|a| a.ends_with("=unknown")),
            "{source}"
        );
    }
    // No such field: the database is known, the field is not.
    check_records(
        &schema,
        "FIND FIRST dbb.\nDISPLAY dbb.zz.",
        &["dbb: one dba.dbb | any dbb", "dbb: one dba.dbb | any dbb"],
        &["dbb=resolved", "zz=unknown"],
    );
    check_records(
        &schema,
        "DISPLAY app.zz.",
        &[],
        &["app=external", "zz=unknown"],
    );
}

#[test]
fn a_dictdb_or_an_alias_qualifier_reads_a_record() {
    let schema = database_and_table();
    for (source, entry) in [
        (
            "IF AVAILABLE dictdb.acct THEN QUIT.",
            "dictdb.acct: one dba.acct | in(dba) acct via dictdb",
        ),
        (
            "DISPLAY app.acct.",
            "app.acct: one dba.acct | in(dba) acct via alias",
        ),
    ] {
        let semantic = analyze(source, &schema);
        assert_eq!(records(source, &semantic, &schema), [entry], "{source}");
        let (_, key) = semantic.table_resolutions().values().next().unwrap();
        assert_eq!(key.kind, LookupKind::FieldPosition, "{source}");
    }
}

#[test]
fn a_qualifier_that_names_nothing_may_be_an_alias() {
    let schema = database_and_table();
    let source = "DISPLAY zz.acct.";
    check_records(
        &schema,
        source,
        &["zz.acct: not-known UnknownQualifier [dba.acct,dbb.acct] | any acct + in(zz) acct"],
        &["acct=external", "zz=external"],
    );
    // No database holds the name and each has a file: the finding stays.
    let source = "DISPLAY zz.nope.";
    let semantic = analyze(source, &schema);
    assert_eq!(records(source, &semantic, &schema), [""; 0]);
    assert_eq!(answers(source, &semantic), ["nope=unknown", "zz=unknown"]);
    let (keys, _) = other_keys(&semantic);
    assert_eq!(
        keys,
        [
            "any nope field-position",
            "any zz",
            "in(zz) nope field-position"
        ]
    );
    // With a database that has no file, any name may be one of its tables.
    check_records(
        &tables(true),
        "DISPLAY zz.nope.",
        &["zz.nope: not-known UnknownQualifier [] | any nope + in(zz) nope"],
        &["nope=external", "zz=external"],
    );
    let source = "DEFINE VARIABLE v LIKE zz.acct.";
    check_records(
        &schema,
        source,
        &["zz.acct: not-known UnknownQualifier [dba.acct,dbb.acct] | any acct + in(zz) acct"],
        &[],
    );
}

#[test]
fn a_record_that_qualifies_a_field_is_a_qualifier() {
    let schema = tables(false);
    let source = "DEFINE TEMP-TABLE tt FIELD f AS INTEGER.\n\
                  DISPLAY onlya.x tt.f onlya.x.\nDEFINE VARIABLE v LIKE onlyb.y.";
    let semantic = analyze(source, &schema);
    let (keys, qualifiers) = other_keys(&semantic);
    assert_eq!(keys, [""; 0]);
    assert_eq!(qualifiers, ["onlya", "onlyb", "tt"]);
}

#[test]
fn a_database_with_no_file_could_hold_the_record_of_a_field_position() {
    let schema = tables(true);
    let source = "DISPLAY audit.fa.";
    let semantic = analyze(source, &schema);
    assert_eq!(
        records(source, &semantic, &schema),
        [
            "audit: not-known NoFile [] | any audit",
            "audit.fa: not-known NoFile [] | in(audit) fa",
        ]
    );
    assert_eq!(
        answers(source, &semantic),
        ["audit=external", "fa=external"]
    );
}

#[test]
fn an_abbreviation_of_two_tables_in_a_field_position_is_not_known() {
    let dba = table("dbb", &["fxc"]);
    let dbb = table("fxa", &["a"]) + &table("fxb", &["b"]);
    let schema = load_texts(&[("dba", Some(dba)), ("dbb", Some(dbb))], &[]);
    check_records(
        &schema,
        "DISPLAY dbb.fx.",
        &[
            "dbb: one dba.dbb | any dbb",
            "dbb.fx: not-known FieldPositionAbbreviation [dbb.fxa,dbb.fxb] | in(dbb) fx",
        ],
        &["dbb=external", "fx=external"],
    );
}

#[test]
fn a_lookup_that_answers_nothing_keeps_its_key() {
    let schema = load(&[DBA, DBB], &[]);
    let semantic = analyze(
        "FIND FIRST nope.\nDISPLAY NEXT-VALUE(none) NEXT-VALUE(other, dbb).",
        &schema,
    );
    let (keys, _) = other_keys(&semantic);
    assert_eq!(keys, ["any none", "any nope", "in(dbb) other"]);
}

#[test]
fn a_part_of_a_longer_chain_is_no_field_position() {
    let schema = tables(true);
    for source in [
        "MESSAGE zz.acct:Method().",
        "MESSAGE zz.acct.Name:Method().",
    ] {
        let semantic = analyze(source, &schema);
        assert!(
            !semantic
                .table_resolutions()
                .values()
                .any(|(_, key)| key.written.as_str() == "acct"),
            "{source}"
        );
    }
    // The colon of a block header ends no chain.
    let source = "DO WHILE zz.acct:\nEND.";
    let semantic = analyze(source, &schema);
    assert_eq!(answers(source, &semantic), ["acct=external", "zz=external"]);
}

#[test]
fn a_table_operand_under_a_database_is_that_record() {
    let schema = database_and_table();
    let source = "DEFINE QUERY q FOR dbb.acct.";
    let semantic = analyze(source, &schema);
    let found: Vec<_> = semantic
        .operand_resolutions()
        .values()
        .map(|(resolution, _)| resolution.clone())
        .collect();
    let id = schema
        .lookup_table(&fold_atom("acct"), DatabaseScope::In(DatabaseId::new(1)))
        .lookup;
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(
        Lookup::One(match found[0] {
            TableResolution::One(id) => id,
            ref other => panic!("{other:?}"),
        }),
        id
    );
}

/// The programs of MN18, with what the compiler reads each name as.
#[test]
fn each_program_of_the_field_position_runs_reads_as_the_compiler_does() {
    let schema = database_and_table();
    let buffer = "DEFINE TEMP-TABLE ttx FIELD fx AS INTEGER FIELD invl AS INTEGER.\n\
                  DEFINE BUFFER dbb FOR ttx.\nCREATE dbb.\n";
    let table = "FIND FIRST dbb NO-ERROR.\n";
    let cases: &[(&str, &str, &[&str])] = &[
        // `invl` is the table `dbb.invline`, although `dbb` has the field.
        (table, "DISPLAY dbb.invl.", &["dbb=external", "invline"]),
        (
            "FIND FIRST dbb.invline NO-ERROR.\n",
            "DISPLAY dbb.invl.",
            &["dbb=external", "invline"],
        ),
        (
            table,
            "DISPLAY dba.dbb.fa.",
            &["dba=external", "fa=resolved"],
        ),
        (buffer, "DISPLAY dbb.fx.", &["fx"]),
        (buffer, "DISPLAY dbb.invl.", &["dbb=external", "invline"]),
        // oxabl reports no unknown field of a temp-table.
        (buffer, "DISPLAY dbb.zz.", &["zz=external"]),
    ];
    for (before, display, names) in cases {
        let source = format!("{before}{display}");
        let semantic = analyze(&source, &schema);
        let found = answers(&source, &semantic);
        for name in *names {
            match *name {
                "invline" => assert!(
                    records(&source, &semantic, &schema)
                        .iter()
                        .any(|entry| entry == "dbb.invl: one dbb.invline | in(dbb) invl"),
                    "{source}: {found:?}"
                ),
                // A field of a temp-table stays unresolved by design.
                "fx" => assert!(!found.contains(&"fx=unknown".to_owned()), "{source}"),
                name => assert!(found.contains(&name.to_owned()), "{source}: {found:?}"),
            }
        }
    }
}

#[test]
fn a_name_under_a_database_is_no_class() {
    let schema = database_and_table();
    for (source, classes) in [
        ("MESSAGE pkg.Thing:Name.", 1),
        ("MESSAGE app.Thing:Name.", 0),
    ] {
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        let ctx = AnalysisContext::new(FileId::UNKNOWN, source, &schema, &program.pools)
            .with_dropped_ranges(&program.dropped_ranges)
            .with_sites(true);
        let semantic = analyze_file(program.statements, &ctx);
        let found = semantic
            .symbols
            .sites()
            .iter()
            .filter(|site| matches!(site.target, SiteTarget::Type(_)))
            .count();
        assert_eq!(found, classes, "{source}");
    }
}

/// Whether each bare field of `source` is silent (`external`) or reported.
#[track_caller]
fn check_bare(schema: &Schema, source: &str, field: &str, expected: &str) {
    let semantic = analyze(source, schema);
    let found = answers(source, &semantic);
    let prefix = format!("{field}=");
    let fields: Vec<&str> = found
        .iter()
        .filter_map(|answer| answer.strip_prefix(&prefix))
        .collect();
    assert_eq!(fields, [expected], "{source}: {found:?}");
}

#[test]
fn a_bare_field_under_a_table_that_is_not_known_is_silent() {
    let schema = tables(false);
    for source in [
        "FOR EACH acct:\nDISPLAY ka.\nEND.",
        "FOR EACH xx.acct:\nDISPLAY ka.\nEND.",
        "DEFINE BUFFER b FOR acct.\nFOR EACH b:\nDISPLAY ka.\nEND.",
        "PROCEDURE p:\nDEFINE PARAMETER BUFFER b FOR xx.acct.\nFOR EACH b:\nDISPLAY ka.\nEND.\nEND PROCEDURE.",
        "DEFINE TEMP-TABLE tt LIKE acct.\nFOR EACH tt:\nDISPLAY ka.\nEND.",
        "DEFINE TEMP-TABLE tu LIKE xx.acct.\nDEFINE TEMP-TABLE tt LIKE tu.\nFOR EACH tt:\nDISPLAY ka.\nEND.",
        "DEFINE TEMP-TABLE tt LIKE acct.\nDEFINE BUFFER b FOR tt.\nFOR EACH b:\nDISPLAY ka.\nEND.",
        "FOR EACH acct:\nFOR EACH dba.onlya:\nDISPLAY ka.\nEND.\nEND.",
        "ON WRITE OF xx.acct NEW BUFFER nb DO:\nDISPLAY ka.\nEND.",
    ] {
        check_bare(&schema, source, "ka", "external");
    }
    check_bare(
        &schema,
        "ON WRITE OF xx.acct NEW BUFFER nb DO:\nDISPLAY nb.ka.\nEND.",
        "nb",
        "resolved",
    );
    let audit = tables(true);
    for source in [
        "FOR EACH onl:\nDISPLAY ka.\nEND.",
        "FOR EACH audit.acct:\nDISPLAY ka.\nEND.",
    ] {
        check_bare(&audit, source, "ka", "external");
    }
}

#[test]
fn a_bare_field_that_no_table_can_hold_is_reported() {
    let schema = tables(false);
    for source in [
        "FOR EACH nosuch:\nDISPLAY zz.\nEND.",
        "DEFINE BUFFER b FOR nosuch.\nFOR EACH b:\nDISPLAY zz.\nEND.",
        "DEFINE TEMP-TABLE tt LIKE nosuch.\nFOR EACH tt:\nDISPLAY zz.\nEND.",
        "FOR EACH dba.onlya:\nDISPLAY zz.\nEND.",
        "FOR EACH acct:\nEND.\nFOR EACH dba.onlya:\nDISPLAY zz.\nEND.",
    ] {
        check_bare(&schema, source, "zz", "unknown");
    }
}

/// The records of `source` after the declaration of the handle that it creates.
#[track_caller]
fn run_time(schema: &Schema, source: &str) -> Vec<String> {
    let source = format!("DEFINE VARIABLE h AS HANDLE NO-UNDO.\n{source}");
    records(&source, &analyze(&source, schema), schema)
}

#[test]
fn a_literal_of_create_buffer_is_a_run_time_name() {
    let schema = tables(false);
    for (source, expected) in [
        (
            "CREATE BUFFER h FOR TABLE \"acct\".",
            "\"acct\": one dba.acct | runtime acct",
        ),
        (
            "CREATE BUFFER h FOR TABLE \"dbb.acct\".",
            "\"dbb.acct\": one dbb.acct | in(dbb) acct",
        ),
        (
            "CREATE BUFFER h FOR TABLE 'app.onlyb'.",
            "'app.onlyb': one dbb.onlyb | in(dbb) onlyb via alias",
        ),
        (
            "CREATE BUFFER h FOR TABLE \"onlyb\".",
            "\"onlyb\": one dbb.onlyb | runtime onlyb",
        ),
        (
            "CREATE BUFFER h FOR TABLE \"xx.acct\".",
            "\"xx.acct\": not-known UnknownQualifier [dba.acct,dbb.acct] | any acct + in(xx) acct",
        ),
    ] {
        assert_eq!(run_time(&schema, source), [expected], "{source}");
        let semantic = analyze(source, &schema);
        assert!(
            semantic
                .table_resolutions()
                .values()
                .all(|(_, key)| key.kind == LookupKind::Runtime),
            "{source}"
        );
    }
}

#[test]
fn a_literal_of_create_buffer_takes_no_abbreviation_and_no_binding() {
    let schema = tables(false);
    // A run-time name takes no abbreviation: no table, and the key alone.
    let source = "CREATE BUFFER h FOR TABLE \"onl\".";
    assert_eq!(run_time(&schema, source), [""; 0]);
    let source = format!("DEFINE VARIABLE h AS HANDLE NO-UNDO.\n{source}");
    let semantic = analyze(&source, &schema);
    assert_eq!(semantic.unanswered_lookups().len(), 1);
    // The connection order answers, not the buffer that a statement bound.
    let source = "FIND FIRST dbb.acct.\nCREATE BUFFER h FOR TABLE \"acct\".\nMESSAGE acct.kb.";
    let semantic = analyze(source, &schema);
    assert_eq!(
        records(source, &semantic, &schema)[1],
        "\"acct\": one dba.acct | runtime acct"
    );
    assert_eq!(
        answers(source, &semantic)
            .iter()
            .filter(|a| *a == "kb=resolved")
            .count(),
        1
    );
}

#[test]
fn a_database_with_no_file_could_hold_a_run_time_name() {
    let schema = tables(true);
    for (source, expected) in [
        (
            "CREATE BUFFER h FOR TABLE \"acct\".",
            "\"acct\": uncertain NoFile dba.acct | runtime acct",
        ),
        (
            "CREATE BUFFER h FOR TABLE \"nosuch\".",
            "\"nosuch\": not-known NoFile [] | runtime nosuch",
        ),
        (
            "CREATE BUFFER h FOR TABLE \"audit.acct\".",
            "\"audit.acct\": not-known NoFileQualifier [] | in(audit) acct",
        ),
    ] {
        assert_eq!(run_time(&schema, source), [expected], "{source}");
    }
}

#[test]
fn a_browse_column_is_a_field_of_the_table_of_its_query() {
    let dba = table("item", &["k"]);
    let dbb = table("item", &["k"]);
    let schema = load_texts(&[("dba", Some(dba)), ("dbb", Some(dbb))], &[]);
    let source = "DEFINE QUERY q FOR dbb.item.\n\
                  FIND FIRST dba.item.\n\
                  DEFINE BROWSE br QUERY q DISPLAY k WITH 5 DOWN.\n";
    let semantic = analyze(source, &schema);
    let column = u32::try_from(source.find("DISPLAY k").unwrap() + "DISPLAY ".len()).unwrap();
    let databases: Vec<&str> = semantic
        .lookups
        .iter()
        .filter(|lookup| lookup.span.start == column)
        .map(|lookup| schema.qualified_name(lookup.table))
        .collect();
    assert_eq!(databases, ["dbb.item"]);
}

/// What each reference to `name` reads, in the order of the parse: the table of
/// the field, or why it has none.
fn bare_field(schema: &Schema, source: &str, name: &str) -> Vec<String> {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    let ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_sites(true);
    let semantic = analyze_file(program.statements, &ctx);
    semantic
        .references
        .iter()
        .filter_map(|(_, resolution)| match resolution {
            Resolution::Resolved(id) => {
                let symbol = semantic.symbols.get(*id);
                let table = semantic.symbols.field_table(*id);
                let table = table.map(|id| schema.qualified_name(id));
                (symbol.name.as_str() == name).then(|| table.unwrap_or("no table").to_owned())
            }
            Resolution::Unresolved {
                name: written,
                reason,
            } => (written.as_str() == name).then(|| format!("{reason:?}")),
        })
        .collect()
}

fn item_tables(audit: bool) -> Schema {
    let dba = table("item", &["k", "both", "qty"]);
    let dbb = table("item", &["kb", "both"]) + &table("onlyb", &["y"]);
    let mut databases = vec![("dba", Some(dba)), ("dbb", Some(dbb))];
    if audit {
        databases.push(("audit", None));
    }
    load_texts(&databases, &[])
}

#[test]
fn a_bare_field_is_a_field_of_the_record_that_a_statement_put_in_scope() {
    let schema = item_tables(false);
    for source in [
        "FIND FIRST dba.item NO-LOCK.\nDISPLAY k.",
        "CREATE dba.item.\nASSIGN k = 1.",
        "RELEASE dba.item.\nDISPLAY k.",
        "MESSAGE AVAILABLE dba.item.\nDISPLAY k.",
        "FIND FIRST dba.item.\nUPDATE k WITH FRAME f.",
        "FOR EACH dbb.onlyb, EACH dba.item:\nEND.\nDISPLAY k.",
        "PROCEDURE p:\n  FOR EACH dba.item:\n  END.\n  DISPLAY k.\nEND.",
        "PROCEDURE p:\n  DISPLAY dba.item.qty.\n  DISPLAY k.\nEND.",
        "PROCEDURE p:\n  FIND FIRST dba.item.\nEND.\nDISPLAY k.",
        "TRIGGER PROCEDURE FOR WRITE OF dba.item.\nDISPLAY k.",
        "PROCEDURE p:\n  IMPORT dba.item.\n  DISPLAY k.\nEND.",
        "REPEAT PRESELECT EACH dba.item:\n  LEAVE.\nEND.\nDISPLAY k.",
    ] {
        assert_eq!(bare_field(&schema, source, "k"), ["dba.item"], "{source}");
    }
}

#[test]
fn a_bare_field_needs_a_record_that_is_in_scope_there() {
    let schema = item_tables(false);
    for (source, expected) in [
        ("DISPLAY k.", &["NotInScope"][..]),
        (
            "DO FOR dba.item:\n  DISPLAY k.\nEND.\nDISPLAY k.",
            &["dba.item", "NotInScope"],
        ),
        (
            "MESSAGE CAN-FIND(FIRST dba.item WHERE k = 1).\nDISPLAY k.",
            &["dba.item", "NotInScope"],
        ),
        (
            "PROCEDURE p:\n  FIND FIRST dba.item.\nEND.\nPROCEDURE q:\n  DISPLAY k.\nEND.",
            &["NotInScope"],
        ),
    ] {
        assert_eq!(bare_field(&schema, source, "k"), expected, "{source}");
    }
}

#[test]
fn a_bare_field_of_records_of_two_databases_names_none_of_them() {
    let schema = item_tables(false);
    for (source, name, expected) in [
        (
            "FIND FIRST dba.item.\nFIND FIRST dbb.item.\nDISPLAY both.",
            "both",
            "PresentButUnusable",
        ),
        // The compiler refuses the FIND, so the field is not reported.
        ("FIND FIRST item.\nDISPLAY k.", "k", "External"),
        (
            "FIND FIRST dba.item.\nDISPLAY nosuch.",
            "nosuch",
            "NotInScope",
        ),
    ] {
        assert_eq!(bare_field(&schema, source, name), [expected], "{source}");
    }
}

#[test]
fn a_bare_field_after_a_record_of_a_database_with_no_file_is_silent() {
    let schema = item_tables(true);
    for (source, name) in [
        ("FIND FIRST dba.item.\nDISPLAY nosuch.", "nosuch"),
        ("FIND FIRST audit.log.\nDISPLAY nosuch.", "nosuch"),
    ] {
        assert_eq!(bare_field(&schema, source, name), ["External"], "{source}");
    }
}

/// `CASE` is a statement that no run of the binding covers in any unit.
#[test]
fn a_statement_that_may_open_a_record_takes_the_report_of_its_fields_away() {
    let schema = item_tables(false);
    for (name, expected) in [("qty", "External"), ("nosuch", "NotInScope")] {
        let source = format!(
            "PROCEDURE p:\n  CASE dba.item.k:\n    WHEN 1 THEN LEAVE.\n  END CASE.\n  \
             DISPLAY {name}.\nEND."
        );
        assert_eq!(bare_field(&schema, &source, name), [expected], "{source}");
    }
}
