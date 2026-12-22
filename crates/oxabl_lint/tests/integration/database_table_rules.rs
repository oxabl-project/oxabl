//! The rules that read a table by name over a schema of two databases: ST001
//! and its fix, and IG001 to IG003 (`docs/design/multi-database.md`, "Every
//! place that keys by table name").

use std::path::PathBuf;

use oxabl_common::{Diagnostic, FileId};
use oxabl_lint::Registry;
use oxabl_schema::{DatabaseFile, DatabaseFiles, Schema, SchemaLoader};
use oxabl_semantic::{AnalysisContext, analyze_file};
use oxabl_workspace::InMemoryFileSystem;

use super::integrity::all_on;

/// A database and its `.df` text. `None` is a database with no file.
type Database<'a> = (&'a str, Option<String>);

/// A database whose tables have one integer field for each name after the
/// colon: `acct:k,ka wzc:k`.
fn tables<'a>(name: &'a str, spec: &str) -> Database<'a> {
    let mut text = String::new();
    for part in spec.split_whitespace() {
        let (table, fields) = part.split_once(':').expect("table:fields");
        text += &format!("ADD TABLE \"{table}\"\n\n");
        for field in fields.split(',') {
            text += &format!("ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n");
        }
    }
    (name, Some(text))
}

fn schema(databases: &[Database]) -> Schema {
    let mut fs = InMemoryFileSystem::new();
    let files: Vec<DatabaseFiles> = databases
        .iter()
        .zip(1u32..)
        .map(|((name, text), id)| DatabaseFiles {
            name: (*name).to_owned(),
            files: text
                .iter()
                .map(|text| {
                    let path = PathBuf::from(format!("/schema/{name}.df"));
                    fs.insert(path.clone(), text.clone());
                    DatabaseFile {
                        id: FileId::new(id),
                        path,
                    }
                })
                .collect(),
        })
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &[], &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

/// The findings of the rule `code` over `source`, in source order.
fn run(code: &str, schema: &Schema, source: &str) -> Vec<Diagnostic> {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let mut ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_tokens(&tokens)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_lint_severities(all_on());
    ctx.schema_loaded = true;
    let semantic = analyze_file(program.statements, &ctx);
    let mut found = Registry::builtin_shared().run(program.statements, &semantic, &ctx);
    found.retain(|d| d.code.0 == code);
    found.sort_by_key(|d| d.span.span.start);
    found
}

fn line(source: &str, d: &Diagnostic) -> usize {
    source[..d.span.span.start as usize].matches('\n').count() + 1
}

/// `source` after every ST001 fix, and the count of the findings.
fn st001_fixed(databases: &[Database], source: &str) -> (usize, String) {
    let found = run("ST001", &schema(databases), source);
    let mut text = source.to_owned();
    for d in found.iter().rev() {
        for fix in d.fixes.iter().filter(|f| f.preferred) {
            for edit in &fix.edits {
                let span = edit.span.span;
                text.replace_range(span.start as usize..span.end as usize, &edit.new_text);
            }
        }
    }
    (found.len(), text)
}

#[test]
fn a_table_fix_qualifies_a_name_that_two_databases_hold() {
    let dbb = tables("dbb", "wzc:k acct:k onlyb:y");
    let dba = tables("dba", "wzc:k wzd:k acct:k,kaa zulu:x");
    let two = [dba, dbb.clone()];
    // MN23: `wz` is `dbb.wzc`, and the plain `wzc` is 425 (MN01).
    assert_eq!(
        st001_fixed(&two, "FIND FIRST wz.\n"),
        (1, "FIND FIRST dbb.wzc.\n".to_owned())
    );
    // With no `wzc` in `dba` the full name is enough.
    let one_wzc = [tables("dba", "wzd:k wze:k"), dbb];
    assert_eq!(
        st001_fixed(&one_wzc, "FIND FIRST wz.\n"),
        (1, "FIND FIRST wzc.\n".to_owned())
    );
    // A written qualifier stays, and the edit is the table part.
    assert_eq!(
        st001_fixed(&two, "FIND FIRST dba.acc.\nDISPLAY dba.acct.ka.\n"),
        (
            2,
            "FIND FIRST dba.acct.\nDISPLAY dba.acct.kaa.\n".to_owned()
        )
    );
    assert_eq!(
        st001_fixed(&two, "FIND FIRST dbb.onl.\nDEFINE BUFFER b FOR dba.acc.\n"),
        (
            2,
            "FIND FIRST dbb.onlyb.\nDEFINE BUFFER b FOR dba.acct.\n".to_owned()
        )
    );
    // A table that one database holds needs no qualifier.
    assert_eq!(
        st001_fixed(&two, "FIND FIRST zul.\n"),
        (1, "FIND FIRST zulu.\n".to_owned())
    );
    let found = run("ST001", &schema(&two), "FIND FIRST wz.\n");
    assert_eq!(found[0].fixes[0].title, "Write dbb.wzc");
}

#[test]
fn a_name_whose_answer_is_not_known_has_no_finding() {
    let dba = tables("dba", "customer:custname");
    let dbb = tables("dbb", "onlyb:y");
    let source = "FIND FIRST cust.\nDISPLAY cust.custna.\n";
    assert_eq!(
        st001_fixed(&[dba.clone(), dbb.clone()], source),
        (
            3,
            "FIND FIRST customer.\nDISPLAY customer.custname.\n".to_owned()
        )
    );
    // `audit` has no file, so `cust` may be a table of it.
    let audit = ("audit", None);
    assert_eq!(
        st001_fixed(&[dba, dbb, audit], source),
        (0, source.to_owned())
    );
    // An ambiguous name is for LINT0011 alone.
    let two = [tables("dba", "acct:k"), tables("dbb", "acct:k")];
    assert_eq!(run("ST001", &schema(&two), "FIND FIRST acc.\n"), []);
}

#[test]
fn a_field_fix_keeps_a_qualifier_that_names_a_database() {
    // MN18: `dbb.fx` is the field `fxc` of the table `dba.dbb`.
    let dba = tables("dba", "dbb:fxc");
    let source = "DISPLAY dbb.fx.\n";
    assert_eq!(
        st001_fixed(&[dba.clone(), tables("dbb", "onlyb:y")], source),
        (1, "DISPLAY dbb.fxc.\n".to_owned())
    );
    // Two tables of `dbb` start with `fx`: which record is read is not known.
    assert_eq!(
        st001_fixed(&[dba, tables("dbb", "fxa:y fxb:y")], source),
        (0, source.to_owned())
    );
}

/// `acct` with a mandatory field, a unique key and a validated field whose
/// names end in `end`, and a field `x`.
fn integrity(name: &str, end: char) -> Database<'_> {
    let text = format!(
        "ADD TABLE \"acct\"\n\n\
         ADD FIELD \"m{end}\" OF \"acct\" AS character\n  INITIAL ?\n  MANDATORY\n\n\
         ADD FIELD \"k{end}\" OF \"acct\" AS integer\n  INITIAL \"0\"\n\n\
         ADD FIELD \"v{end}\" OF \"acct\" AS integer\n  INITIAL \"0\"\n  VALEXP \"v{end} > 0\"\n\n\
         ADD FIELD \"x\" OF \"acct\" AS integer\n  INITIAL \"0\"\n\n\
         ADD INDEX \"i{end}\" ON \"acct\"\n  UNIQUE\n  PRIMARY\n  \
         INDEX-FIELD \"k{end}\" ASCENDING\n\n"
    );
    (name, Some(text))
}

/// `line field` of each finding of `code`, where `field` is the one of
/// `fields` that the message names.
fn named(code: &str, source: &str, fields: [&str; 2]) -> Vec<String> {
    let schema = schema(&[integrity("dba", 'a'), integrity("dbb", 'b')]);
    run(code, &schema, source)
        .iter()
        .map(|d| {
            let names: Vec<&str> = fields
                .into_iter()
                .filter(|field| d.message.contains(&format!("{field}`")))
                .collect();
            format!("{} {}", line(source, d), names.join("+"))
        })
        .collect()
}

#[test]
fn each_table_of_one_name_has_its_own_keys_and_fields() {
    let creates = "DO: CREATE dba.acct. END.\nDO: CREATE dbb.acct. END.\n";
    assert_eq!(named("IG001", creates, ["ma", "mb"]), ["1 ma", "2 mb"]);
    assert_eq!(named("IG002", creates, ["ka", "kb"]), ["1 ka", "2 kb"]);
    let assigns = "dba.acct.va = 1.\ndbb.acct.vb = 1.\n";
    assert_eq!(named("IG003", assigns, ["va", "vb"]), ["1 va", "2 vb"]);
    let found = run(
        "IG001",
        &schema(&[integrity("dba", 'a'), integrity("dbb", 'b')]),
        creates,
    );
    assert!(
        found[1].message.contains("dbb.acct"),
        "{}",
        found[1].message
    );
}

#[test]
fn a_trigger_of_the_file_is_for_the_table_it_names() {
    let creates = "DO: CREATE dba.acct. END.\nDO: CREATE dbb.acct. END.\n";
    for (trigger, expected) in [
        ("ON CREATE OF dba.acct DO: END.", &["3 mb"][..]),
        ("ON CREATE OF dbb.acct DO: END.", &["2 ma"][..]),
        // The compiler refuses it: which table is not known.
        ("ON CREATE OF acct DO: END.", &[][..]),
        ("ON CREATE OF dbb.acc DO: END.", &["2 ma"][..]),
        // Neither a default buffer nor the buffer of another trigger says
        // which `acct` a later name is.
        ("ON CREATE OF acct REVERT.", &[][..]),
        (
            "ON CREATE OF dbb.acct DO: END. ON CREATE OF acct REVERT.",
            &[][..],
        ),
        (
            "DEFINE BUFFER b FOR dbb.acct. ON CREATE OF b DO: END.",
            &["2 ma"][..],
        ),
    ] {
        let source = format!("{trigger}\n{creates}");
        assert_eq!(named("IG001", &source, ["ma", "mb"]), expected, "{trigger}");
    }
    let source = "ON ASSIGN OF dba.acct.x DO: END.\n\
                  DO: CREATE dba.acct. dba.acct.x = 1. END.\n\
                  DO: CREATE dbb.acct. dbb.acct.x = 1. END.\n";
    assert_eq!(named("IG001", source, ["ma", "mb"]), ["3 mb"]);
}
