//! The `security` group through the registry: what each rule reports and what
//! it stays silent on. Synthetic ABL and a small synthetic schema.

use std::path::{Path, PathBuf};

use oxabl_ast::Span;
use oxabl_common::{
    Diagnostic, FieldClass, FieldClasses, FileId, LintSeverityMap, QUALIFIED_WRITER_KEY,
    SecurityPolicy,
};
use oxabl_lexer::tokenize;
use oxabl_lint::{Registry, SecuritySeverity, groups};
use oxabl_parser::Parser;
use oxabl_schema::Schema;
use oxabl_semantic::{AnalysisContext, IncludedSources, analyze_file};

use super::database_table_rules::schema_with_aliases;

/// `audited` has write triggers and a field trigger, `traced` only a `FIND`
/// trigger, `removable` only a `DELETE` trigger and `plain` none.
const SCHEMA: &str = "\
ADD TABLE \"audited\"
  TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"cr.p\" CRC \"?\"
  TABLE-TRIGGER \"WRITE\" NO-OVERRIDE PROCEDURE \"wr.p\" CRC \"?\"
ADD FIELD \"f\" OF \"audited\" AS character
  INITIAL \"\"

ADD TABLE \"stamped\"
ADD FIELD \"f\" OF \"stamped\" AS character
  INITIAL \"\"
  FIELD-TRIGGER \"ASSIGN\" NO-OVERRIDE PROCEDURE \"as.p\" CRC \"?\"

ADD TABLE \"traced\"
  TABLE-TRIGGER \"FIND\" NO-OVERRIDE PROCEDURE \"fi.p\" CRC \"?\"
ADD FIELD \"f\" OF \"traced\" AS character
  INITIAL \"\"

ADD TABLE \"removable\"
  TABLE-TRIGGER \"DELETE\" NO-OVERRIDE PROCEDURE \"de.p\" CRC \"?\"
ADD FIELD \"f\" OF \"removable\" AS character
  INITIAL \"\"

ADD TABLE \"plain\"
ADD FIELD \"f\" OF \"plain\" AS character
  INITIAL \"\"
";

/// One include file over a byte range of the source.
#[derive(Debug)]
struct OneInclude(Span, PathBuf);

impl IncludedSources for OneInclude {
    fn included_path(&self, offset: u32) -> Option<&Path> {
        (self.0.start <= offset && offset < self.0.end).then_some(self.1.as_path())
    }
}

struct Setup<'a> {
    schema: Option<&'a str>,
    policy: SecurityPolicy,
    file: &'a str,
    include: Option<OneInclude>,
    classes: FieldClasses,
}

impl Setup<'_> {
    fn new() -> Self {
        Setup {
            schema: Some(SCHEMA),
            policy: SecurityPolicy::new(Path::new("/w")),
            file: "/w/src/a.p",
            include: None,
            classes: FieldClasses::default(),
        }
    }
}

fn run(code: &str, setup: &Setup<'_>, src: &str) -> Vec<Diagnostic> {
    let tokens = tokenize(src);
    let program = Parser::new(&tokens, src).parse_program();
    let loaded = setup.schema.map(oxabl_schema::test_support::schema_from_df);
    let empty = Schema::empty();
    let mut map = LintSeverityMap::new();
    map.base_mut().enable_group(groups::SECURITY);
    map.set_security_policy(setup.policy.clone());
    map.set_field_classes(setup.classes.clone());
    let mut ctx = AnalysisContext::new(
        FileId::UNKNOWN,
        src,
        loaded.as_ref().unwrap_or(&empty),
        &program.pools,
    )
    .with_lint_severities(map.for_path(Path::new(setup.file)));
    ctx.schema_loaded = loaded.is_some();
    ctx.included = setup.include.as_ref().map(|i| i as &dyn IncludedSources);
    let sem = analyze_file(program.statements, &ctx);
    Registry::builtin_shared()
        .run(program.statements, &sem, &ctx)
        .into_iter()
        .filter(|d| d.code.0 == code)
        .collect()
}

/// The source text of each finding.
fn texts<'a>(found: &[Diagnostic], src: &'a str) -> Vec<&'a str> {
    found
        .iter()
        .map(|d| &src[d.span.span.start as usize..d.span.span.end as usize])
        .collect()
}

#[test]
fn every_security_rule_has_a_help_text_and_a_security_severity() {
    let registry = Registry::builtin();
    let rules: Vec<(&str, &str, Option<SecuritySeverity>)> = registry
        .rules()
        .map(|r| r.meta())
        .filter(|m| m.group == groups::SECURITY)
        .map(|m| {
            assert!(m.help.is_some_and(|h| !h.is_empty()), "{}", m.code);
            (m.code, m.name, m.security_severity)
        })
        .collect();
    let medium = Some(SecuritySeverity::Medium);
    let high = Some(SecuritySeverity::High);
    assert_eq!(
        rules,
        [
            ("ABLSEC017", "triggers-disabled", medium),
            ("ABLSEC018", "metaschema-write", medium),
            ("ABLSEC019", "table-write-policy", medium),
            ("ABLSEC020", "sensitive-field-logged", medium),
            ("ABLSEC021", "sensitive-field-serialized", medium),
            ("ABLSEC022", "credential-stored-plain", high),
        ]
    );
}

// ----- ABLSEC017 triggers-disabled -----

#[test]
fn disabling_the_triggers_of_a_table_that_has_them_is_reported() {
    for src in [
        "DISABLE TRIGGERS FOR LOAD OF audited.",
        "disable triggers for load of AUDITED.",
        "DISABLE TRIGGERS FOR LOAD OF db.audited.",
        "DISABLE TRIGGERS FOR LOAD OF audit.",
        "DISABLE TRIGGERS FOR LOAD OF audited ALLOW-REPLICATION.",
        "DISABLE TRIGGERS FOR LOAD OF stamped.",
        "DISABLE TRIGGERS FOR LOAD OF removable.",
        "DISABLE TRIGGERS FOR DUMP OF traced.",
        "DO:\n  DISABLE TRIGGERS\n    FOR LOAD /* c */ OF audited.\nEND.",
    ] {
        let found = run("ABLSEC017", &Setup::new(), src);
        assert_eq!(found.len(), 1, "{src}: {found:?}");
    }
}

#[test]
fn the_finding_covers_the_statement_and_names_what_it_disables() {
    let src = "DISABLE TRIGGERS FOR LOAD OF db.audited.\n";
    let found = run("ABLSEC017", &Setup::new(), src);
    assert_eq!(
        texts(&found, src),
        ["DISABLE TRIGGERS FOR LOAD OF db.audited"]
    );
    assert_eq!(
        found[0].message,
        "`DISABLE TRIGGERS` switches off the `CREATE` and `WRITE` schema triggers of `audited`"
    );
}

#[test]
fn a_statement_that_disables_no_schema_trigger_is_not_reported() {
    for src in [
        // The table has no trigger at all.
        "DISABLE TRIGGERS FOR LOAD OF plain.",
        "DISABLE TRIGGERS FOR DUMP OF plain.",
        // `FOR DUMP` switches off only the `FIND` triggers.
        "DISABLE TRIGGERS FOR DUMP OF audited.",
        // `FOR LOAD` leaves the `FIND` triggers on.
        "DISABLE TRIGGERS FOR LOAD OF traced.",
        // `ALLOW-REPLICATION` leaves the `DELETE` trigger on.
        "DISABLE TRIGGERS FOR LOAD OF removable ALLOW-REPLICATION.",
        // A table that the schema does not show.
        "DISABLE TRIGGERS FOR LOAD OF elsewhere.",
        // Not the statement.
        "/* DISABLE TRIGGERS FOR LOAD OF audited. */",
        "MESSAGE \"DISABLE TRIGGERS FOR LOAD OF audited.\".",
    ] {
        let found = run("ABLSEC017", &Setup::new(), src);
        assert!(found.is_empty(), "{src}: {found:?}");
    }
}

#[test]
fn without_a_schema_no_table_is_known_to_have_triggers() {
    let setup = Setup {
        schema: None,
        ..Setup::new()
    };
    let found = run("ABLSEC017", &setup, "DISABLE TRIGGERS FOR LOAD OF audited.");
    assert!(found.is_empty(), "{found:?}");
}

fn disablers(patterns: &[&str]) -> SecurityPolicy {
    let mut policy = SecurityPolicy::new(Path::new("/w"));
    let patterns: Vec<String> = patterns.iter().map(|p| p.to_string()).collect();
    assert!(policy.allow_disable_triggers(&patterns).is_empty());
    policy
}

#[test]
fn a_file_the_policy_allows_may_disable_triggers() {
    let src = "DISABLE TRIGGERS FOR LOAD OF audited.";
    for (patterns, file, reported) in [
        (vec!["load/**"], "/w/load/a.p", false),
        (vec!["load"], "/w/load/deep/a.p", false),
        (vec!["LOAD/*.p"], "/w/load/a.p", false),
        (vec!["other/**", "load/**"], "/w/load/a.p", false),
        (vec!["load/**"], "/w/src/a.p", true),
        (vec!["load/**"], "/elsewhere/load/a.p", true),
        (vec!["load/**"], "/w/load/../src/a.p", true),
        (vec![], "/w/load/a.p", true),
    ] {
        let setup = Setup {
            policy: disablers(&patterns),
            file,
            ..Setup::new()
        };
        let found = run("ABLSEC017", &setup, src);
        assert_eq!(!found.is_empty(), reported, "{patterns:?} {file}");
    }
}

#[test]
fn the_file_that_holds_the_statement_is_the_one_judged() {
    let src = "DISABLE TRIGGERS FOR LOAD OF audited.";
    let whole = Span {
        start: 0,
        end: src.len() as u32,
    };
    for (file, include, reported) in [
        ("/w/load/a.p", "/w/inc/off.i", true),
        ("/w/src/a.p", "/w/load/off.i", false),
    ] {
        let setup = Setup {
            policy: disablers(&["load/**"]),
            file,
            include: Some(OneInclude(whole, PathBuf::from(include))),
            ..Setup::new()
        };
        let found = run("ABLSEC017", &setup, src);
        assert_eq!(!found.is_empty(), reported, "{file} {include}");
    }
}

// ----- ABLSEC018 metaschema-write -----

/// The source text of each ABLSEC018 finding, with and without a schema.
fn metaschema_writes(schema: Option<&str>, src: &str) -> Vec<String> {
    let setup = Setup {
        schema,
        ..Setup::new()
    };
    let found = run("ABLSEC018", &setup, src);
    texts(&found, src).into_iter().map(String::from).collect()
}

#[test]
fn a_write_of_a_metaschema_table_is_reported_with_and_without_a_schema() {
    for schema in [Some(SCHEMA), None] {
        for (src, statements) in [
            ("CREATE _User.", 1),
            ("create _USER NO-ERROR.", 1),
            ("CREATE db._User.", 1),
            ("DELETE _User.", 1),
            ("CREATE _MyConn.", 1),
            (
                "FIND FIRST _User.\nASSIGN _User._Userid = \"a\" _User._User-Name = \"b\".",
                1,
            ),
            ("FIND FIRST _User.\n_User._Password = ENCODE(\"a\").", 1),
            (
                "DEFINE BUFFER bu FOR _User.\nCREATE bu.\nbu._Userid = \"a\".",
                2,
            ),
            (
                "DEFINE BUFFER bu FOR db._User.\nFIND FIRST bu.\nDELETE bu.",
                1,
            ),
            (
                "DEFINE TEMP-TABLE tt LIKE _User.\nCREATE tt.\nBUFFER-COPY tt TO _User.",
                1,
            ),
            ("FOR EACH _File: _File._Desc = \"\". END.", 1),
            ("FIND FIRST _Field.\nUPDATE _Field._Label.", 1),
            ("PROCEDURE p: CREATE _User. END PROCEDURE.", 1),
        ] {
            let found = metaschema_writes(schema, src);
            assert_eq!(found.len(), statements, "{schema:?} {src}: {found:?}");
        }
    }
}

#[test]
fn without_a_schema_a_table_that_only_the_write_names_is_not_an_effect() {
    for src in ["IMPORT _User.", "ASSIGN _User._Userid = \"a\"."] {
        assert_eq!(metaschema_writes(Some(SCHEMA), src).len(), 1, "{src}");
        assert!(metaschema_writes(None, src).is_empty(), "{src}");
    }
}

#[test]
fn a_metaschema_finding_covers_the_statement_and_says_what_it_does() {
    let src = "FIND FIRST _User.\nASSIGN _User._Userid = \"a\"\n       _User._User-Name = \"b\".\n";
    let found = run("ABLSEC018", &Setup::new(), src);
    assert_eq!(
        texts(&found, src),
        ["ASSIGN _User._Userid = \"a\"\n       _User._User-Name = \"b\"."]
    );
    assert_eq!(
        found[0].message,
        "This statement updates the metaschema table `_User`"
    );
}

#[test]
fn what_does_not_write_a_metaschema_table_is_not_reported() {
    for src in [
        "FOR EACH _User NO-LOCK:\n  MESSAGE _User._Userid.\nEND.",
        "FIND FIRST _File EXCLUSIVE-LOCK.",
        "DEFINE TEMP-TABLE tt LIKE _User.\nCREATE tt.\ntt._Userid = \"a\".",
        "DEFINE TEMP-TABLE _User FIELD x AS INTEGER.\nCREATE _User.",
        "DEFINE TEMP-TABLE tt LIKE _User.\nFIND FIRST _User.\nBUFFER-COPY _User TO tt.",
        "CREATE audited.",
        // The effects do not show a write through a dynamic buffer.
        "DEFINE VARIABLE h AS HANDLE NO-UNDO.\nCREATE BUFFER h FOR TABLE \"_User\".\nh:BUFFER-CREATE().",
    ] {
        for schema in [Some(SCHEMA), None] {
            let found = metaschema_writes(schema, src);
            assert!(found.is_empty(), "{schema:?} {src}: {found:?}");
        }
    }
}

#[test]
fn a_schema_table_with_the_name_of_a_metaschema_table_is_the_projects_own() {
    let own = "ADD TABLE \"_User\"\nADD FIELD \"f\" OF \"_User\" AS character\n  INITIAL \"\"\n";
    let found = metaschema_writes(Some(own), "CREATE _User.");
    assert!(found.is_empty(), "{found:?}");
}

// ----- ABLSEC019 table-write-policy -----

fn writers(entries: &[(&str, &[&str])]) -> SecurityPolicy {
    let mut policy = SecurityPolicy::new(Path::new("/w"));
    for (table, files) in entries {
        let files: Vec<String> = files.iter().map(|f| f.to_string()).collect();
        let mut rejected = policy.allow_writers(table, &files);
        // The report of a key with a database, which a caller with two or more
        // databases drops.
        rejected.retain(|(_, reason)| reason != QUALIFIED_WRITER_KEY);
        assert!(rejected.is_empty(), "{table}: {rejected:?}");
    }
    policy
}

/// Whether the statement of `src` is an ABLSEC019 finding in `file`.
fn write_reported(
    entries: &[(&str, &[&str])],
    schema: Option<&str>,
    file: &str,
    src: &str,
) -> bool {
    let setup = Setup {
        schema,
        policy: writers(entries),
        file,
        ..Setup::new()
    };
    !run("ABLSEC019", &setup, src).is_empty()
}

const LEDGER: &[(&str, &[&str])] = &[("Audited", &["ledger/**"])];

#[test]
fn a_write_outside_the_listed_files_is_reported() {
    for src in [
        "CREATE audited.",
        "CREATE AUDITED.",
        "CREATE db.audited.",
        "CREATE audit.",
        "FIND FIRST audited.\nDELETE audited.",
        "FIND FIRST audited.\naudited.f = \"a\".",
        "DEFINE BUFFER b FOR audited.\nFIND FIRST b.\nASSIGN b.f = \"a\".",
        "DEFINE TEMP-TABLE tt LIKE audited.\nCREATE tt.\nBUFFER-COPY tt TO audited.",
        "DEFINE PARAMETER BUFFER b FOR audited.\nb.f = \"a\".",
        "TRIGGER PROCEDURE FOR WRITE OF audited.\naudited.f = \"a\".",
    ] {
        assert!(
            write_reported(LEDGER, Some(SCHEMA), "/w/src/a.p", src),
            "{src}"
        );
        assert!(
            !write_reported(LEDGER, Some(SCHEMA), "/w/ledger/a.p", src),
            "{src}"
        );
    }
}

#[test]
fn what_does_not_write_a_listed_table_is_not_reported() {
    for src in [
        "FOR EACH audited NO-LOCK:\n  MESSAGE audited.f.\nEND.",
        "FIND FIRST audited EXCLUSIVE-LOCK.",
        "CREATE plain.",
        "DEFINE TEMP-TABLE tt LIKE audited.\nCREATE tt.\ntt.f = \"a\".",
        "DEFINE TEMP-TABLE audited FIELD f AS CHARACTER.\nCREATE audited.",
    ] {
        assert!(
            !write_reported(LEDGER, Some(SCHEMA), "/w/src/a.p", src),
            "{src}"
        );
    }
}

#[test]
fn a_field_that_is_read_as_a_table_is_not_a_write() {
    // `held` is not seen, so `held.plain` reads as the table `plain`.
    let entries: &[(&str, &[&str])] = &[("plain", &[])];
    for (src, reported) in [
        ("ASSIGN held.plain = \"a\".", false),
        ("held.plain += 1.", false),
        ("ASSIGN held.plain[1] = 1.", false),
        ("plain = 1.", false),
        ("ASSIGN plain.", true),
        (
            "DEFINE TEMP-TABLE tt LIKE plain.\nBUFFER-COPY tt TO plain.",
            true,
        ),
        ("plain.f = \"a\".", true),
    ] {
        assert_eq!(
            write_reported(entries, Some(SCHEMA), "/w/src/a.p", src),
            reported,
            "{src}"
        );
    }
}

#[test]
fn a_name_beats_the_patterns_and_the_patterns_are_joined() {
    let entries: &[(&str, &[&str])] = &[
        ("a*", &["ledger/**"]),
        ("*ed", &["post/**"]),
        ("audited", &["audit/**"]),
        ("plain", &[]),
    ];
    for (file, table, reported) in [
        ("/w/audit/a.p", "audited", false),
        ("/w/ledger/a.p", "audited", true),
        ("/w/post/a.p", "audited", true),
        ("/w/post/a.p", "stamped", false),
        ("/w/ledger/a.p", "stamped", true),
        // No entry covers it.
        ("/w/src/a.p", "removable", false),
        // An empty list allows no file.
        ("/w/plain/a.p", "plain", true),
    ] {
        let src = format!("CREATE {table}.");
        assert_eq!(
            write_reported(entries, Some(SCHEMA), file, &src),
            reported,
            "{file} {table}"
        );
    }
    let patterns: &[(&str, &[&str])] = &[("a*", &["ledger/**"]), ("*ed", &["post/**"])];
    for (file, reported) in [
        ("/w/ledger/a.p", false),
        ("/w/post/a.p", false),
        ("/w/src/a.p", true),
    ] {
        assert_eq!(
            write_reported(patterns, Some(SCHEMA), file, "CREATE audited."),
            reported,
            "{file}"
        );
    }
}

#[test]
fn without_a_schema_only_a_named_table_is_judged() {
    let src = "CREATE audited.";
    assert!(write_reported(LEDGER, None, "/w/src/a.p", src));
    for entries in [&[("aud*", &[] as &[&str])], &[("*", &[] as &[&str])]] {
        assert!(!write_reported(entries, None, "/w/src/a.p", src));
        assert!(write_reported(entries, Some(SCHEMA), "/w/src/a.p", src));
    }
}

#[test]
fn a_table_that_the_schema_does_not_have_is_not_judged() {
    let entries: &[(&str, &[&str])] = &[("absent", &[]), ("*", &[])];
    assert!(!write_reported(
        entries,
        Some(SCHEMA),
        "/w/src/a.p",
        "CREATE absent."
    ));
}

#[test]
fn the_file_that_holds_the_write_is_the_one_judged() {
    let src = "CREATE audited.";
    let whole = Span {
        start: 0,
        end: src.len() as u32,
    };
    for (file, include, reported) in [
        ("/w/ledger/a.p", "/w/inc/add.i", true),
        ("/w/src/a.p", "/w/ledger/add.i", false),
    ] {
        let setup = Setup {
            policy: writers(LEDGER),
            file,
            include: Some(OneInclude(whole, PathBuf::from(include))),
            ..Setup::new()
        };
        let found = run("ABLSEC019", &setup, src);
        assert_eq!(!found.is_empty(), reported, "{file} {include}");
    }
}

#[test]
fn a_write_finding_covers_the_statement_and_names_the_table() {
    let src = "FIND FIRST audited.\nASSIGN audited.f = \"a\"\n       audited.f = \"b\".\n";
    let setup = Setup {
        policy: writers(LEDGER),
        ..Setup::new()
    };
    let found = run("ABLSEC019", &setup, src);
    assert_eq!(
        texts(&found, src),
        ["ASSIGN audited.f = \"a\"\n       audited.f = \"b\"."]
    );
    assert_eq!(
        found[0].message,
        "This statement updates `audited`, and `[workspace.lint.security.writers]` does not \
         allow this file to write that table"
    );
}

#[test]
fn a_key_that_cannot_name_a_table_is_rejected() {
    let mut policy = SecurityPolicy::new(Path::new("/w"));
    for key in ["", "a["] {
        assert_eq!(policy.allow_writers(key, &[]).len(), 1, "{key:?}");
    }
    assert!(policy.is_empty());
    // A key with a database is reported, and names no table where the schema
    // has one database.
    assert_eq!(policy.allow_writers("db.audited", &[]).len(), 1);
    assert!(policy.may_write("audited", &[], true, Some(Path::new("/w/a.p"))));
    assert!(!policy.may_write("audited", &["db"], true, Some(Path::new("/w/a.p"))));
    let listed: &[(&str, &[&str])] = &[("audited", &[])];
    assert!(policy.unmatched_writer_keys(listed).is_empty());
    assert_eq!(
        policy.allow_writers("audited", &["a/[".to_string()]).len(),
        1
    );
    assert!(!policy.is_empty());
}

#[test]
fn a_key_that_matches_no_table_is_listed() {
    let policy = writers(&[("Audited", &[]), ("sta*", &[]), ("audit", &[]), ("x*", &[])]);
    assert_eq!(
        policy.unmatched_writer_keys(&[("audited", &[]), ("stamped", &[])]),
        ["audit", "x*"]
    );
    let policy = writers(&[("db.audited", &[]), ("app.sta*", &[]), ("dbc.audited", &[])]);
    let joined: &[(&str, &[&str])] = &[("audited", &["db"]), ("stamped", &["dbb", "app"])];
    assert_eq!(policy.unmatched_writer_keys(joined), ["dbc.audited"]);
}

// ----- two or more databases -----

/// `acct` is in both databases, with a `CREATE` trigger in `dba` and a
/// `DELETE` trigger in `dbb`. `app` is an alias of `dba`.
fn two_databases() -> Schema {
    let table = |name: &str, trigger: &str| {
        let trigger = match trigger {
            "" => String::new(),
            event => {
                format!("  TABLE-TRIGGER \"{event}\" NO-OVERRIDE PROCEDURE \"t.p\" CRC \"?\"\n")
            }
        };
        format!("ADD TABLE \"{name}\"\n{trigger}\nADD FIELD \"f\" OF \"{name}\" AS character\n\n")
    };
    let dba = table("acct", "CREATE") + &table("onlya", "CREATE");
    let dbb = table("acct", "DELETE") + &table("onlyb", "");
    schema_with_aliases(&[("dba", Some(dba)), ("dbb", Some(dbb))], &[("app", 0)])
}

/// The findings of `code` over `src` in `file`, against [`two_databases`].
fn run_two(code: &str, policy: SecurityPolicy, file: &str, src: &str) -> Vec<Diagnostic> {
    run_joined(&two_databases(), code, policy, file, src)
}

fn run_joined(
    schema: &Schema,
    code: &str,
    policy: SecurityPolicy,
    file: &str,
    src: &str,
) -> Vec<Diagnostic> {
    let tokens = tokenize(src);
    let program = Parser::new(&tokens, src).parse_program();
    assert!(program.errors.is_empty(), "{src}: {:?}", program.errors);
    let mut map = LintSeverityMap::new();
    map.base_mut().enable_group(groups::SECURITY);
    map.set_security_policy(policy);
    let mut ctx = AnalysisContext::new(FileId::UNKNOWN, src, schema, &program.pools)
        .with_tokens(&tokens)
        .with_dropped_ranges(&program.dropped_ranges)
        .with_lint_severities(map.for_path(Path::new(file)));
    ctx.schema_loaded = true;
    let semantic = analyze_file(program.statements, &ctx);
    let mut found = Registry::builtin_shared().run(program.statements, &semantic, &ctx);
    found.retain(|d| d.code.0 == code);
    found.sort_by_key(|d| d.span.span.start);
    found
}

/// The first name in backticks after `lead` of each finding.
fn named(found: &[Diagnostic], lead: &str) -> Vec<String> {
    found
        .iter()
        .map(|d| {
            let (_, rest) = d.message.split_once(lead).expect("the lead of the name");
            rest.split('`').next().unwrap_or_default().to_string()
        })
        .collect()
}

/// The tables that ABLSEC019 reports for `src` in `file`.
fn written_in(entries: &[(&str, &[&str])], file: &str, src: &str) -> Vec<String> {
    let found = run_two("ABLSEC019", writers(entries), file, src);
    let mut tables: Vec<String> = found
        .iter()
        .map(|d| {
            let (_, rest) = d.message.split_once('`').expect("a table");
            rest.split('`').next().unwrap_or_default().to_string()
        })
        .collect();
    tables.sort();
    tables
}

/// One statement that writes each table of [`two_databases`].
const WRITE_ALL: &str = "CREATE dba.acct.\nCREATE dbb.acct.\nCREATE onlya.\nCREATE onlyb.\n";

#[test]
fn a_writers_key_names_a_table_of_each_database_or_of_one() {
    let cases: &[(&str, &[&str])] = &[
        ("acct", &["dba.acct", "dbb.acct"]),
        ("dbb.acct", &["dbb.acct"]),
        ("DBB.Acct", &["dbb.acct"]),
        ("app.acct", &["dba.acct"]),
        ("ac*", &["dba.acct", "dbb.acct"]),
        ("*.acct", &["dba.acct", "dbb.acct"]),
        ("dbb.*", &["dbb.acct", "dbb.onlyb"]),
        ("APP.ac*", &["dba.acct"]),
        ("dbb.onlya", &[]),
        ("dictdb.acct", &[]),
        ("dbc.acct", &[]),
    ];
    for &(key, expected) in cases {
        assert_eq!(
            written_in(&[(key, &[])], "/w/src/a.p", WRITE_ALL),
            expected,
            "{key}"
        );
    }
}

#[test]
fn a_key_with_its_database_replaces_the_name_and_a_name_the_patterns() {
    let src = "CREATE dba.acct.\nCREATE dbb.acct.\n";
    let entries: &[(&str, &[&str])] = &[("dba.acct", &["one/**"]), ("acct", &["two/**"])];
    assert_eq!(written_in(entries, "/w/one/a.p", src), ["dbb.acct"]);
    assert_eq!(written_in(entries, "/w/two/a.p", src), ["dba.acct"]);
    let entries: &[(&str, &[&str])] = &[("dbb.*", &["one/**"]), ("acct", &["two/**"])];
    assert_eq!(
        written_in(entries, "/w/one/a.p", src),
        ["dba.acct", "dbb.acct"]
    );
    assert!(written_in(entries, "/w/two/a.p", src).is_empty());
    // The patterns of both forms are joined.
    let entries: &[(&str, &[&str])] = &[("dbb.*", &["one/**"]), ("a*", &["two/**"])];
    assert_eq!(written_in(entries, "/w/one/a.p", src), ["dba.acct"]);
    assert!(written_in(entries, "/w/two/a.p", src).is_empty());
}

#[test]
fn a_statement_that_writes_one_name_in_two_databases_has_two_findings() {
    let src = "ASSIGN dba.acct.f = \"a\"\n       dbb.acct.f = \"b\".\n";
    assert_eq!(
        written_in(&[("acct", &[])], "/w/src/a.p", src),
        ["dba.acct", "dbb.acct"]
    );
}

#[test]
fn an_ambiguous_name_is_no_write_of_a_listed_table() {
    assert!(written_in(&[("acct", &[])], "/w/src/a.p", "CREATE acct.").is_empty());
}

#[test]
fn a_disabled_table_is_looked_up_in_its_database() {
    let cases: &[(&str, &[&str])] = &[
        ("dba.acct", &["dba.acct"]),
        ("DBB.ACCT", &["dbb.acct"]),
        ("app.acct", &["dba.acct"]),
        ("dictdb.acct", &["dba.acct"]),
        ("dba.acc", &["dba.acct"]),
        ("onlya", &["dba.onlya"]),
        // Ambiguous, or a table that the database does not have.
        ("acct", &[]),
        ("acc", &[]),
        ("dbb.onlya", &[]),
        ("dbc.acct", &[]),
        ("dbb.onlyb", &[]),
    ];
    for &(table, expected) in cases {
        let src = format!("DISABLE TRIGGERS FOR LOAD OF {table}.\n");
        let found = run_two("ABLSEC017", disablers(&[]), "/w/src/a.p", &src);
        assert_eq!(named(&found, "of `"), expected, "{table}");
    }
}

#[test]
fn beside_a_database_with_no_file_an_abbreviation_names_no_disabled_table() {
    let dba =
        "ADD TABLE \"acct\"\n  TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"t.p\" CRC \"?\"\n";
    let schema = schema_with_aliases(&[("dba", Some(dba.to_string())), ("dbb", None)], &[]);
    let cases: &[(&str, &[&str])] = &[
        ("acct", &["dba.acct"]),
        ("dba.acc", &["dba.acct"]),
        // `dbb` may hold a table `acc`, which the name would then mean.
        ("acc", &[]),
        ("dbb.acct", &[]),
    ];
    for &(table, expected) in cases {
        let src = format!("DISABLE TRIGGERS FOR LOAD OF {table}.\n");
        let found = run_joined(&schema, "ABLSEC017", disablers(&[]), "/w/src/a.p", &src);
        assert_eq!(named(&found, "of `"), expected, "{table}");
    }
}

#[test]
fn a_metaschema_write_is_reported_with_each_database() {
    let cases: &[(&str, &[&str])] = &[
        ("CREATE dba._User.", &["dba._User"]),
        ("CREATE dbb._User.", &["dbb._User"]),
        ("CREATE dictdb._User.", &["dba._User"]),
        ("CREATE app._User.", &["dba._User"]),
        // MB13 and MB30: a bare metaschema name is the table of `DICTDB`.
        ("CREATE _User.", &["dba._User"]),
        // No run decided what the method call binds, so the name may be the
        // table of either database. Each is a metaschema table.
        ("obj:m(BUFFER dbb._User).\nCREATE _User.", &["_User"]),
        (
            "ASSIGN dba._User._Userid = \"a\" dbb._User._Userid = \"b\".",
            &["dba._User", "dbb._User"],
        ),
        ("CREATE dba.acct.", &[]),
    ];
    for &(src, expected) in cases {
        let found = run_two("ABLSEC018", disablers(&[]), "/w/src/a.p", src);
        let mut tables = named(&found, "metaschema table `");
        tables.sort();
        assert_eq!(tables, expected, "{src}");
    }
}

// ----- the classified field rules -----

/// The steps that the searches for the routine of a name take, when a file has
/// `routines` routines and then names one variable 500 times in its main block.
fn routine_search_steps(routines: usize) -> usize {
    let mut src = String::from("DEFINE VARIABLE v AS CHARACTER NO-UNDO.\nFIND FIRST plain.\n");
    for at in 0..routines {
        src.push_str(&format!("PROCEDURE p{at}:\nEND PROCEDURE.\n"));
    }
    for _ in 0..500 {
        src.push_str("v = plain.f.\n");
    }
    src.push_str("MESSAGE v.\n");
    let mut setup = Setup::new();
    setup.classes.insert("plain", "f", FieldClass::Pii);
    let label = format!("routines-{routines}");
    let found =
        oxabl_common::test_tally::within(|| label.clone(), || run("ABLSEC020", &setup, &src));
    assert_eq!(found.len(), 1, "the rule followed the variable");
    oxabl_common::test_tally::counts()
        .expect("a test build counts")
        .into_iter()
        .filter(|(of, event, _)| *of == label && *event == "local_values.unit_search")
        .map(|(.., n)| n)
        .sum()
}

#[test]
fn the_routine_of_a_name_is_not_searched_one_routine_after_the_other() {
    let few = routine_search_steps(100);
    let many = routine_search_steps(800);
    assert!(few > 0, "the search is counted");
    assert!(
        many < 2 * few,
        "{few} steps for 100 routines, {many} for 800"
    );
}
