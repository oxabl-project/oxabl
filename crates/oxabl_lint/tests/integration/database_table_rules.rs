//! The rules that read a table by name over a schema of two databases: ST001
//! and its fix, and IG001 to IG003 (`docs/design/multi-database.md`, "Every
//! place that keys by table name").

use std::collections::BTreeMap;
use std::path::PathBuf;

use oxabl_common::{Diagnostic, FileId};
use oxabl_lint::Registry;
use oxabl_schema::{DatabaseFile, DatabaseFiles, DatabaseId, Schema, SchemaLoader};
use oxabl_semantic::{AnalysisContext, SequenceResolution, TableResolution, analyze_file};
use oxabl_workspace::InMemoryFileSystem;

use super::integrity::all_on;

/// A database and its `.df` text. `None` is a database with no file.
pub(super) type Database<'a> = (&'a str, Option<String>);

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
    schema_with_aliases(databases, &[])
}

/// `aliases` gives each alias the position of its database.
pub(super) fn schema_with_aliases(databases: &[Database], aliases: &[(&str, u8)]) -> Schema {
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
    let aliases: Vec<(String, DatabaseId)> = aliases
        .iter()
        .map(|&(alias, at)| (alias.to_owned(), DatabaseId::new(at)))
        .collect();
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &aliases, &fs);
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

#[test]
fn a_field_after_a_database_with_no_file_is_silent() {
    // `audit` has no file, so `audit.custna` may be a record of it.
    let databases = [
        tables("dba", "audit:custname"),
        tables("dbb", "onlyb:y"),
        ("audit", None),
    ];
    for source in ["DISPLAY audit.custna.\n", "audit.custna = 1.\n"] {
        assert_eq!(
            st001_fixed(&databases, source),
            (0, source.to_owned()),
            "{source}"
        );
    }
    // After a database, `audit` is the table of `dba`.
    assert_eq!(
        st001_fixed(&databases, "DISPLAY dba.audit.custna.\n"),
        (1, "DISPLAY dba.audit.custname.\n".to_owned())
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

/// What the record names, the record operands and the sequence names of
/// `source` mean, in source order, and the diagnostics of every rule.
fn walk(schema: &Schema, source: &str) -> (Vec<Meaning>, Vec<Diagnostic>) {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let mut severities = all_on();
    for rule in Registry::builtin_shared().rules() {
        severities.set(rule.meta().code, Some(rule.meta().default_severity));
    }
    let mut ctx = AnalysisContext::new(FileId::UNKNOWN, source, schema, &program.pools)
        .with_tokens(&tokens)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_lint_severities(severities);
    ctx.schema_loaded = true;
    let semantic = analyze_file(program.statements, &ctx);
    let found = Registry::builtin_shared().run(program.statements, &semantic, &ctx);

    let mut uses: Vec<(u32, u8, Meaning)> = Vec::new();
    for (kind, resolutions) in [
        (0, semantic.table_resolutions()),
        (1, semantic.operand_resolutions()),
    ] {
        for (span, (resolution, _)) in resolutions {
            let meaning = match resolution {
                TableResolution::Ambiguous { candidates, .. } => Meaning::Ambiguous(
                    candidates
                        .iter()
                        .map(|&id| schema.qualified_name(id).to_owned())
                        .collect(),
                ),
                TableResolution::One(id) => Meaning::One(schema.qualified_name(*id).to_owned()),
                other => Meaning::Other(format!("{other:?}")),
            };
            uses.push((span.start, kind, meaning));
        }
    }
    for (span, (resolution, _)) in semantic.sequence_resolutions() {
        let meaning = match resolution {
            SequenceResolution::Ambiguous { candidates, .. } => {
                Meaning::Ambiguous(candidates.iter().map(|id| format!("{id:?}")).collect())
            }
            SequenceResolution::One(id) => Meaning::One(format!("{id:?}")),
            other => Meaning::Other(format!("{other:?}")),
        };
        uses.push((span.start, 2, meaning));
    }
    uses.sort_by_key(|(start, kind, _)| (*start, *kind));
    (uses.into_iter().map(|(_, _, m)| m).collect(), found)
}

#[derive(Debug, PartialEq)]
enum Meaning {
    One(String),
    Ambiguous(Vec<String>),
    Other(String),
}

impl Meaning {
    /// Whether an edit may turn `self` into `after`: an ambiguous name may
    /// take one of its candidates, and every other name keeps its meaning.
    fn allows(&self, after: &Meaning) -> bool {
        match (self, after) {
            (Meaning::Ambiguous(candidates), Meaning::One(chosen)) => candidates.contains(chosen),
            _ => self == after,
        }
    }
}

/// Every fix of every rule, applied alone, leaves each name with the table or
/// sequence that it had ("Every edit that writes a table name").
#[test]
fn every_fix_keeps_the_table_of_every_name() {
    let dba = "wzc:k wzd:k acct:k,kaa zulu:x dbb:fxc";
    let dbb = "wzc:k acct:k onlyb:y";
    let sequence = "ADD SEQUENCE \"seqab\"\n\n";
    let mut two = [tables("dba", dba), tables("dbb", dbb)];
    for (_, text) in &mut two {
        *text.as_mut().expect("a file") += sequence;
    }
    let with_no_file = [two[0].clone(), two[1].clone(), ("audit", None)];
    let programs = [
        // Ambiguous names, and abbreviations that one database decides.
        "DEFINE VARIABLE v AS INTEGER.\n\
         DEFINE VARIABLE unused AS INTEGER NO-UNDO.\n\
         FIND FIRST acct.\n\
         FIND FIRST wz.\n\
         v = NEXT-VALUE(seqab).\n\
         DISPLAY v wz.k.\n\
         FIND FIRST zul.\n",
        // Bound names.
        "FIND FIRST dba.acct.\n\
         FIND NEXT acc.\n\
         DISPLAY acct.ka acc.k.\n",
        "DEFINE BUFFER b FOR dba.acc.\n\
         FIND FIRST dbb.onl.\n\
         DISPLAY dbb.fx onlyb.y.\n",
    ];
    let mut fixed: BTreeMap<String, usize> = BTreeMap::new();
    for databases in [&two[..], &with_no_file[..]] {
        let schema = schema(databases);
        for source in programs {
            let (before, found) = walk(&schema, source);
            for d in &found {
                for fix in d.fixes.iter().filter(|f| f.deferred.is_none()) {
                    let mut text = source.to_owned();
                    for edit in fix.edits.iter().rev() {
                        let span = edit.span.span;
                        text.replace_range(span.start as usize..span.end as usize, &edit.new_text);
                    }
                    let (after, _) = walk(&schema, &text);
                    let kept = before.len() == after.len()
                        && before.iter().zip(&after).all(|(b, a)| b.allows(a));
                    assert!(
                        kept,
                        "{} `{}`\n{source}\n{text}\n{before:?}\n{after:?}",
                        d.code.0, fix.title
                    );
                    *fixed.entry(d.code.0.to_string()).or_default() += 1;
                }
            }
        }
    }
    // Each rule that has a fix in a file with no workspace offered one.
    let codes: Vec<&str> = fixed.keys().map(String::as_str).collect();
    assert_eq!(
        codes,
        ["LINT0002", "LINT0011", "LK001", "ST001", "TX006"],
        "{fixed:?}"
    );
}
