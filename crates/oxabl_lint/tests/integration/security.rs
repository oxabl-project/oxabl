//! The `security` group through the registry: what each rule reports and what
//! it stays silent on. Synthetic ABL and a small synthetic schema.

use std::path::{Path, PathBuf};

use oxabl_ast::Span;
use oxabl_common::{Diagnostic, FileId, LintSeverityMap, SecurityPolicy};
use oxabl_lexer::tokenize;
use oxabl_lint::{Registry, SecuritySeverity, groups};
use oxabl_parser::Parser;
use oxabl_schema::Schema;
use oxabl_semantic::{AnalysisContext, IncludedSources, analyze_file};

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
}

impl Setup<'_> {
    fn new() -> Self {
        Setup {
            schema: Some(SCHEMA),
            policy: SecurityPolicy::new(Path::new("/w")),
            file: "/w/src/a.p",
            include: None,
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
    assert_eq!(
        rules,
        [
            ("ABLSEC017", "triggers-disabled", medium),
            ("ABLSEC018", "metaschema-write", medium),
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
