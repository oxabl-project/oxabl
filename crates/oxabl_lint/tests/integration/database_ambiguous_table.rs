//! `database-ambiguous-table` (LINT0011) over the programs of the compiler
//! runs (`docs/design/multi-database.md`), and the silence of the rules that
//! would report the same name again. A silent program has a firing control
//! where the recorded run has one.

use std::path::PathBuf;

use oxabl_common::{Diagnostic, FileId};
use oxabl_lint::Registry;
use oxabl_schema::{DatabaseFile, DatabaseFiles, DatabaseId, Schema, SchemaLoader};
use oxabl_semantic::{AnalysisContext, SourceContext, analyze_file};
use oxabl_workspace::InMemoryFileSystem;

/// A database and its schema: `table:field,field` for each table and `+name`
/// for each sequence, with a space between them. `None` is a database with no
/// file.
type Spec<'a> = (&'a str, Option<&'a str>);

/// The tables of the compiler runs.
const DBA: Spec = (
    "dba",
    Some("acct:k,ka onlya:x item:k invoice:k p:c q:c +seqab +seqa"),
);
const DBB: Spec = (
    "dbb",
    Some("acct:k,kb onlyb:y itemx:k invline:k q:c +seqab +seqb"),
);
const AUDIT: Spec = ("audit", None);

const TWO: &[Spec] = &[DBA, DBB];
const WITH_AUDIT: &[Spec] = &[DBA, DBB, AUDIT];

fn df(spec: &str) -> String {
    let mut text = String::new();
    for part in spec.split_whitespace() {
        if let Some(sequence) = part.strip_prefix('+') {
            text += &format!("ADD SEQUENCE \"{sequence}\"\n\n");
            continue;
        }
        let (table, fields) = part.split_once(':').expect("table:fields");
        text += &format!("ADD TABLE \"{table}\"\n\n");
        for field in fields.split(',') {
            text += &format!("ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n");
        }
    }
    text
}

fn schema(databases: &[Spec]) -> Schema {
    if let [(_, Some(spec))] = databases {
        return oxabl_schema::test_support::schema_from_df(&df(spec));
    }
    let mut fs = InMemoryFileSystem::new();
    let files: Vec<DatabaseFiles> = databases
        .iter()
        .zip(1u32..)
        .map(|((name, spec), id)| DatabaseFiles {
            name: (*name).to_owned(),
            files: spec
                .map(|spec| {
                    let path = PathBuf::from(format!("/schema/{name}.df"));
                    fs.insert(path.clone(), df(spec));
                    DatabaseFile {
                        id: FileId::new(id),
                        path,
                    }
                })
                .into_iter()
                .collect(),
        })
        .collect();
    let aliases: &[(String, DatabaseId)] = &[];
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, aliases, &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

/// The findings of the default rules over one file.
fn lint(databases: &[Spec], context: SourceContext, source: &str) -> Vec<Diagnostic> {
    lint_with(databases, context, &[], source)
}

/// [`lint`] of a text where an include did not arrive at each offset of `lost`.
fn lint_with(
    databases: &[Spec],
    context: SourceContext,
    lost: &[u32],
    source: &str,
) -> Vec<Diagnostic> {
    let schema = schema(databases);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    let mut ctx = AnalysisContext::new(FileId::new(0), source, &schema, &program.pools)
        .with_tokens(&tokens)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_source_context(context)
        .with_elided(lost)
        .with_elided_includes(lost);
    ctx.schema_loaded = true;
    let semantic = analyze_file(program.statements, &ctx);
    Registry::builtin_shared().run(program.statements, &semantic, &ctx)
}

/// `line:name` of each LINT0011 finding, and `code line:name` of each other
/// finding that a name in the schema can cause.
fn reported_as(databases: &[Spec], context: SourceContext, source: &str) -> Vec<String> {
    let mut found = lint(databases, context, source);
    found.sort_by_key(|d| (d.span.span.start, d.code.0));
    found
        .iter()
        .filter(|d| ["LINT0001", "LINT0003", "LINT0004", "LINT0011"].contains(&d.code.0))
        .map(|d| {
            let (start, end) = (d.span.span.start as usize, d.span.span.end as usize);
            let line = source[..start].matches('\n').count() + 1;
            let name = &source[start..end];
            match d.code.0 {
                "LINT0011" => format!("{line}:{name}"),
                code => format!("{code} {line}:{name}"),
            }
        })
        .collect()
}

fn reported(databases: &[Spec], source: &str) -> Vec<String> {
    reported_as(databases, SourceContext::CompilationUnit, source)
}

/// Each program gives exactly the findings beside it. All wrong ones are
/// listed at once.
#[track_caller]
fn each(databases: &[Spec], programs: &[(&str, &str, &[&str])]) {
    let mut wrong = Vec::new();
    for (step, source, expected) in programs {
        let found = reported(databases, source);
        if found != *expected {
            wrong.push(format!("{step}: {found:?}, not {expected:?}: {source:?}"));
        }
    }
    assert!(wrong.is_empty(), "{}", wrong.join("\n"));
}

const SILENT: &[&str] = &[];

#[test]
fn a_name_that_two_databases_hold_is_reported() {
    each(
        TWO,
        &[
            ("MN01", "FIND FIRST acct.", &["1:acct"]),
            ("MN02", "FIND FIRST dbb.acct.\nDISPLAY dbb.acct.k.", SILENT),
            ("MN05 onl", "FIND FIRST onl.", &["1:onl"]),
            ("MN05 inv", "FIND FIRST inv.", &["1:inv"]),
            (
                "MN06",
                "FIND FIRST invo.\nFIND FIRST onlyb.\nFIND FIRST dbb.onl.",
                SILENT,
            ),
            ("MN07", "FIND FIRST item.", SILENT),
            // A name built at run time follows the first database (MD01).
            (
                "MD01",
                "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE \"acct\".",
                SILENT,
            ),
            ("MN08", "DEFINE TEMP-TABLE tt LIKE acct.", &["1:acct"]),
            ("MN08 named", "DEFINE TEMP-TABLE tt LIKE dbb.acct.", SILENT),
            ("MN09", "DEFINE VARIABLE v LIKE acct.k.", &["1:acct"]),
            ("MN09 named", "DEFINE VARIABLE v LIKE dbb.acct.kb.", SILENT),
            ("MN10 buffer", "DEFINE BUFFER b FOR acct.", &["1:acct"]),
            ("MN10 query", "DEFINE QUERY q FOR acct.", &["1:acct"]),
            (
                "MN10 can-find",
                "DISPLAY CAN-FIND(FIRST acct).",
                &["1:acct"],
            ),
            (
                "MN11",
                "DEFINE TEMP-TABLE acct FIELD z AS INTEGER.\nFIND FIRST acct.\nDISPLAY acct.z.",
                SILENT,
            ),
            (
                "MB03",
                "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nDISPLAY acct.k.",
                &["3:acct"],
            ),
            (
                "MB01",
                "FIND FIRST dba.acct.\nFIND FIRST acct.\nDISPLAY acct.ka.",
                SILENT,
            ),
            (
                "MB10",
                "PROCEDURE p1:\nFIND FIRST dba.acct.\nEND PROCEDURE.\nPROCEDURE p2:\nFIND FIRST dbb.acct.\nEND PROCEDURE.\nFIND FIRST acct.",
                &["7:acct"],
            ),
            (
                "MB15",
                "FIND FIRST dba.acct.\nFIND FIRST acc.\nDISPLAY acc.ka.",
                SILENT,
            ),
            (
                "MB17",
                "DEFINE BUFFER acct FOR dbb.acct.\nFIND FIRST dba.acct.\nFIND FIRST acct.\nDISPLAY acct.kb.",
                SILENT,
            ),
            (
                "MB20",
                "DO PRESELECT EACH dba.acct:\nEND.\nFIND FIRST acct.",
                &["3:acct"],
            ),
            (
                "MB21",
                "PROCEDURE pr:\nFOR EACH dba.acct:\nEND.\nFIND FIRST acct.\nEND PROCEDURE.",
                SILENT,
            ),
            (
                "MB22",
                "DEFINE BUTTON bt.\nDEFINE FRAME fr bt.\nFIND FIRST dba.acct.\nON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST acct.\nEND.",
                &["5:acct"],
            ),
            (
                "MB23",
                "ON WRITE OF dba.acct DO:\nFIND FIRST acct.\nEND.",
                SILENT,
            ),
            (
                "MB24",
                "CLASS c:\nMETHOD PUBLIC VOID m():\nFIND FIRST dba.acct.\nEND METHOD.\nDESTRUCTOR c():\nFIND FIRST acct.\nEND DESTRUCTOR.\nEND CLASS.",
                &["6:acct"],
            ),
            (
                "MB27",
                "DEFINE BUTTON bt.\nDEFINE FRAME fr bt.\nPROCEDURE pr:\nFIND FIRST dba.acct.\nON CHOOSE OF bt IN FRAME fr DO:\nFIND FIRST acct.\nEND.\nEND PROCEDURE.",
                &["6:acct"],
            ),
            (
                "OF",
                "FIND FIRST dba.p.\nFIND FIRST dba.q OF p.\nFIND FIRST q.",
                SILENT,
            ),
        ],
    );
}

#[test]
fn a_sequence_that_two_databases_hold_is_reported() {
    each(
        TWO,
        &[
            ("MS01", "DISPLAY NEXT-VALUE(seqab).", &["1:seqab"]),
            (
                "MS01 current",
                "DISPLAY CURRENT-VALUE(seqab).",
                &["1:seqab"],
            ),
            (
                "MS01 again",
                "DISPLAY NEXT-VALUE(seqab, dbb).\nDISPLAY NEXT-VALUE(seqab).",
                &["2:seqab"],
            ),
            (
                "MS02",
                "DISPLAY NEXT-VALUE(seqab, dbb) NEXT-VALUE(seqa) NEXT-VALUE(seqb).",
                SILENT,
            ),
            ("MS06", "DISPLAY NEXT-VALUE(dbb.seqab).", SILENT),
            (
                "MD04",
                "DISPLAY DYNAMIC-NEXT-VALUE(\"seqab\", \"dbb\").",
                SILENT,
            ),
        ],
    );
}

#[test]
fn the_message_lists_the_databases_in_connection_order() {
    let messages = |databases: &[Spec], source: &str| -> Vec<String> {
        lint(databases, SourceContext::CompilationUnit, source)
            .into_iter()
            .filter(|d| d.code.0 == "LINT0011")
            .map(|d| d.message)
            .collect()
    };
    assert_eq!(
        messages(TWO, "FIND FIRST acct."),
        ["`acct` is ambiguous: it is a table of database dba and dbb"]
    );
    assert_eq!(
        messages(&[DBB, DBA], "FIND FIRST acct."),
        ["`acct` is ambiguous: it is a table of database dbb and dba"]
    );
    let third: Spec = ("dbc", Some("acct:x +seqab"));
    assert_eq!(
        messages(&[DBA, DBB, third], "DISPLAY NEXT-VALUE(seqab)."),
        ["`seqab` is ambiguous: it is a sequence of database dba, dbb and dbc"]
    );
}

/// The title of each fix and the source with it applied.
fn fixes(databases: &[Spec], source: &str) -> Vec<(String, String)> {
    let found: Vec<_> = lint(databases, SourceContext::CompilationUnit, source)
        .into_iter()
        .filter(|d| d.code.0 == "LINT0011")
        .collect();
    let [finding] = &found[..] else {
        panic!("one finding in {source}: {found:?}");
    };
    finding
        .fixes
        .iter()
        .map(|fix| {
            assert!(!fix.preferred, "{}: the choice is the person's", fix.title);
            let [edit] = &fix.edits[..] else {
                panic!("one edit: {:?}", fix.edits);
            };
            let (start, end) = (edit.span.span.start as usize, edit.span.span.end as usize);
            let fixed = format!("{}{}{}", &source[..start], edit.new_text, &source[end..]);
            assert_eq!(
                reported(databases, &fixed),
                SILENT,
                "the fix answers it: {fixed}"
            );
            (fix.title.clone(), fixed)
        })
        .collect()
}

fn pairs(pairs: &[(&str, &str)]) -> Vec<(String, String)> {
    pairs
        .iter()
        .map(|(title, fixed)| ((*title).to_owned(), (*fixed).to_owned()))
        .collect()
}

#[test]
fn each_database_has_one_fix() {
    assert_eq!(
        fixes(TWO, "FIND FIRST acct."),
        pairs(&[
            ("Write dba.acct", "FIND FIRST dba.acct."),
            ("Write dbb.acct", "FIND FIRST dbb.acct."),
        ])
    );
    assert_eq!(
        fixes(TWO, "FIND FIRST onl."),
        pairs(&[
            ("Write dba.onlya", "FIND FIRST dba.onlya."),
            ("Write dbb.onlyb", "FIND FIRST dbb.onlyb."),
        ])
    );
    // Only the table part of a field position changes.
    assert_eq!(
        fixes(TWO, "DEFINE VARIABLE v LIKE acct.k."),
        pairs(&[
            ("Write dba.acct", "DEFINE VARIABLE v LIKE dba.acct.k."),
            ("Write dbb.acct", "DEFINE VARIABLE v LIKE dbb.acct.k."),
        ])
    );
    // The name keeps the text around it.
    assert_eq!(
        fixes(TWO, "FIND FIRST ACCT /* c */ NO-LOCK."),
        pairs(&[
            ("Write dba.acct", "FIND FIRST dba.acct /* c */ NO-LOCK."),
            ("Write dbb.acct", "FIND FIRST dbb.acct /* c */ NO-LOCK."),
        ])
    );
    assert_eq!(
        fixes(TWO, "DISPLAY NEXT-VALUE(seqab)."),
        pairs(&[
            (
                "Write NEXT-VALUE(seqab, dba)",
                "DISPLAY NEXT-VALUE(seqab, dba)."
            ),
            (
                "Write NEXT-VALUE(seqab, dbb)",
                "DISPLAY NEXT-VALUE(seqab, dbb)."
            ),
        ])
    );
    assert_eq!(
        fixes(TWO, "DISPLAY current-value ( seqab )."),
        pairs(&[
            (
                "Write CURRENT-VALUE(seqab, dba)",
                "DISPLAY current-value ( seqab, dba )."
            ),
            (
                "Write CURRENT-VALUE(seqab, dbb)",
                "DISPLAY current-value ( seqab, dbb )."
            ),
        ])
    );
}

#[test]
fn an_ambiguous_name_gives_only_this_finding() {
    // Neither the fields of its record nor the value of one is reported.
    each(
        TWO,
        &[
            // Each place that names the table needs the database.
            (
                "fields",
                "FIND FIRST acct.\nDISPLAY acct.k acct.kz.",
                &["1:acct", "2:acct", "2:acct"],
            ),
            (
                "type",
                "DEFINE VARIABLE v AS CHARACTER NO-UNDO.\nFIND FIRST acct.\nv = acct.k.",
                &["2:acct", "3:acct"],
            ),
            ("block", "FOR EACH acct:\nDISPLAY kz.\nEND.", &["1:acct"]),
        ],
    );
}

#[test]
fn a_one_database_project_never_gets_it() {
    let one: &[Spec] = &[("dba", Some("acct:k onlya:x onlyb:x +seqab"))];
    each(
        one,
        &[
            ("exact", "FIND FIRST acct.", SILENT),
            ("abbreviation", "FIND FIRST onl.", SILENT),
            ("sequence", "DISPLAY NEXT-VALUE(seqab).", SILENT),
        ],
    );
}

#[test]
fn an_include_file_read_alone_is_silent() {
    let fragment = SourceContext::IncludeFragment;
    let programs = [
        ("FIND FIRST acct.", "1:acct"),
        ("PROCEDURE p:\nFIND FIRST acct.\nEND PROCEDURE.", "2:acct"),
        (
            "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acct.",
            "3:acct",
        ),
    ];
    for (source, fires) in programs {
        assert_eq!(reported_as(TWO, fragment, source), SILENT, "{source}");
        assert_eq!(reported(TWO, source), [fires], "{source}");
    }
}

#[test]
fn an_include_that_did_not_expand_before_the_name_silences_it() {
    each(
        TWO,
        &[
            ("before", "{lost.i}\nFIND FIRST acct.", SILENT),
            ("after", "FIND FIRST acct.\n{lost.i}", &["1:acct"]),
        ],
    );
    // The preprocessor leaves no text for a file that it does not find.
    let source = "FIND FIRST acct.\nFIND FIRST onl.";
    let lost = u32::try_from(source.find('\n').expect("two lines")).expect("short");
    let found = lint_with(TWO, SourceContext::CompilationUnit, &[lost], source);
    let names: Vec<_> = found
        .iter()
        .filter(|d| d.code.0 == "LINT0011")
        .map(|d| &source[d.span.span.start as usize..d.span.span.end as usize])
        .collect();
    assert_eq!(names, ["acct"]);
}

#[test]
fn a_name_that_oxabl_cannot_know_is_silent() {
    each(
        TWO,
        &[
            // UnknownQualifier.
            ("qualifier", "FIND FIRST xx.acct.", SILENT),
            // UnreadBase.
            (
                "base",
                "CLASS c INHERITS unknown.Base:\nMETHOD VOID m():\nFIND FIRST acct.\nEND METHOD.\nEND CLASS.",
                SILENT,
            ),
            // UnknownSequenceDatabase.
            (
                "sequence database",
                "DISPLAY NEXT-VALUE(seqab, xx).",
                SILENT,
            ),
        ],
    );
    each(
        WITH_AUDIT,
        &[
            // NoFileQualifier.
            ("audit.", "FIND FIRST audit.acct.", SILENT),
            (
                "audit sequence",
                "DISPLAY NEXT-VALUE(seqab, audit).",
                SILENT,
            ),
            (
                "audit dynamic",
                "DISPLAY DYNAMIC-NEXT-VALUE(\"seqab\", \"audit\").",
                SILENT,
            ),
            // NoFile: the third database may hold the name.
            ("abbreviation", "FIND FIRST onl.", SILENT),
            (
                "bound abbreviation",
                "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acc.",
                SILENT,
            ),
            ("one database", "FIND FIRST onlya.", SILENT),
            ("no database", "DISPLAY NEXT-VALUE(seqzz).", SILENT),
            // No content of that database can make these compile (MN26, MB44).
            ("exact", "FIND FIRST acct.", &["1:acct"]),
            (
                "two buffers",
                "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acct.",
                &["3:acct"],
            ),
            ("two sequences", "DISPLAY NEXT-VALUE(seqab).", &["1:seqab"]),
        ],
    );
    each(
        TWO,
        &[
            ("abbreviation without audit", "FIND FIRST onl.", &["1:onl"]),
            (
                "bound abbreviation without audit",
                "FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST acc.",
                &["3:acc"],
            ),
        ],
    );
}

#[test]
fn a_name_that_two_databases_abbreviate_after_an_exact_one_is_silent() {
    // `wz` is one table of `dbb` and two of `dba` (MN23).
    let databases: &[Spec] = &[("dba", Some("wza:x wzb:x")), ("dbb", Some("wzc:x"))];
    each(databases, &[("MN23", "FIND FIRST wz.", SILENT)]);
}
