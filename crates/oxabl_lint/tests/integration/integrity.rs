//! The `strict.integrity` rules IG001, IG002 and IG003 through the registry.
//!
//! Synthetic ABL runs through the real lexer, parser, semantic pass and
//! registry, with a small schema loaded.

use oxabl_common::{Diagnostic, FileId, LintSeverityMap};
use oxabl_lexer::tokenize;
use oxabl_lint::{Registry, groups};
use oxabl_parser::Parser;
use oxabl_schema::Schema;
use oxabl_semantic::{AnalysisContext, SourceContext, analyze_file};

/// The tables of the cases. `t` has a mandatory field that starts at `?` (`f`),
/// a mandatory field with an initial value (`h`) and a plain one (`g`).
/// `ct` is `t` with a `CREATE` trigger, `wt` is `t` with a `WRITE` trigger.
pub(super) const SCHEMA: &str = "\
ADD TABLE \"t\"
ADD FIELD \"f\" OF \"t\" AS character
  INITIAL ?
  MANDATORY
ADD FIELD \"g\" OF \"t\" AS integer
  INITIAL \"0\"
ADD FIELD \"h\" OF \"t\" AS character
  INITIAL \"x\"
  MANDATORY
ADD FIELD \"d\" OF \"t\" AS date
  INITIAL ?
  MANDATORY

ADD TABLE \"src\"
ADD FIELD \"f\" OF \"src\" AS character
  INITIAL \"\"
ADD FIELD \"g\" OF \"src\" AS integer
  INITIAL \"0\"
ADD FIELD \"d\" OF \"src\" AS date
  INITIAL ?

ADD TABLE \"ct\"
  TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"crct.p\" CRC \"?\"
ADD FIELD \"f\" OF \"ct\" AS character
  INITIAL ?
  MANDATORY
ADD FIELD \"g\" OF \"ct\" AS integer
  INITIAL \"0\"

ADD TABLE \"wt\"
  TABLE-TRIGGER \"WRITE\" NO-OVERRIDE PROCEDURE \"wrwt.p\" CRC \"?\"
ADD FIELD \"f\" OF \"wt\" AS character
  INITIAL ?
  MANDATORY
ADD FIELD \"g\" OF \"wt\" AS integer
  INITIAL \"0\"
";

/// How a run is set up.
pub(super) struct Setup<'a> {
    pub schema: Option<&'a str>,
    pub context: SourceContext,
    pub recovered: bool,
    /// Byte ranges of the text that an include wrote.
    pub includes: &'a [oxabl_ast::Span],
    /// Offsets of the text where an include did not arrive.
    pub elided_includes: &'a [u32],
}

impl Setup<'_> {
    pub(super) const fn with(schema: &'static str) -> Setup<'static> {
        Setup {
            schema: Some(schema),
            context: SourceContext::CompilationUnit,
            recovered: false,
            includes: &[],
            elided_includes: &[],
        }
    }
}

/// The groups of this milestone on.
pub(super) fn all_on() -> LintSeverityMap {
    let mut map = LintSeverityMap::new();
    map.base_mut().enable_group(groups::STRICT_INTEGRITY);
    map.base_mut().enable_group(groups::STYLE);
    map
}

/// The findings of the rule `code` over `src`.
pub(super) fn run(code: &str, setup: &Setup<'_>, src: &str) -> Vec<Diagnostic> {
    let tokens = tokenize(src);
    let program = Parser::new(&tokens, src).parse_program();
    assert_eq!(
        !program.errors.is_empty(),
        setup.recovered,
        "parse errors: {:?}\n{src}",
        program.errors
    );
    let loaded = setup.schema.map(oxabl_schema::test_support::schema_from_df);
    let empty = Schema::empty();
    let mut ctx = AnalysisContext::new(
        FileId::UNKNOWN,
        src,
        loaded.as_ref().unwrap_or(&empty),
        &program.pools,
    )
    .with_parse_recovered(setup.recovered)
    .with_source_context(setup.context)
    .with_lint_severities(all_on());
    ctx.schema_loaded = loaded.is_some();
    ctx.include_regions = setup.includes;
    ctx.elided_includes = setup.elided_includes;
    let sem = analyze_file(program.statements, &ctx);
    Registry::builtin_shared()
        .run(program.statements, &sem, &ctx)
        .into_iter()
        .filter(|d| d.code.0 == code)
        .collect()
}

/// `src` with the marker `@` dropped, and the offset where it stood: the text
/// that the preprocessor leaves when an include did not arrive.
fn elided(src: &str) -> (String, Vec<u32>) {
    let at = src.find('@').expect("a marker");
    let text = format!("{}{}", &src[..at], &src[at + 1..]);
    (text, vec![u32::try_from(at).unwrap()])
}

/// The findings of `code` over `src` whose `@` is a missing include.
fn lost_include(code: &str, schema: &'static str, src: &str) -> Vec<Diagnostic> {
    let (text, at) = elided(src);
    let setup = Setup {
        elided_includes: &at,
        ..Setup::with(schema)
    };
    run(code, &setup, &text)
}

/// The 1-based line of each finding.
pub(super) fn lines(src: &str, diags: &[Diagnostic]) -> Vec<usize> {
    diags
        .iter()
        .map(|d| src[..d.span.span.start as usize].matches('\n').count() + 1)
        .collect()
}

fn ig001(src: &str) -> Vec<Diagnostic> {
    run("IG001", &Setup::with(SCHEMA), src)
}

mod ig001 {
    use super::*;

    #[test]
    fn a_create_that_assigns_nothing_is_reported_at_the_create() {
        let src = "\
DO TRANSACTION:
    CREATE t.
    t.g = 1.
END.
";
        let diags = ig001(src);
        assert_eq!(lines(src, &diags), [2]);
        let m = &diags[0].message;
        assert!(m.contains("`CREATE t`"), "{m}");
        assert!(m.contains("`t.f`") && m.contains("`t.d`"), "{m}");
        assert!(m.contains("error 110"), "{m}");
        assert!(!m.contains("`t.h`") && !m.contains("`t.g`"), "{m}");
    }

    #[test]
    fn an_unqualified_abbreviated_assignment_counts_as_the_assignment() {
        // AB03: `flagv` is the field `u.flagval` of the buffer the file
        // names, so the create does not leave it at `?`.
        let df = "\
ADD TABLE \"u\"
ADD FIELD \"flagval\" OF \"u\" AS character
  INITIAL ?
  MANDATORY
ADD FIELD \"other\" OF \"u\" AS integer
  INITIAL \"0\"
";
        let setup = Setup::with(df);
        let abbreviated = "DO TRANSACTION:\n    CREATE u.\n    flagv = \"x\".\nEND.\n";
        assert!(run("IG001", &setup, abbreviated).is_empty());
        let other = "DO TRANSACTION:\n    CREATE u.\n    other = 1.\nEND.\n";
        assert_eq!(run("IG001", &setup, other).len(), 1);
    }

    #[test]
    fn an_assignment_of_every_such_field_is_silent() {
        let src = "\
CREATE t.
t.f = \"x\".
t.d = TODAY.
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn only_the_field_left_out_is_named() {
        let src = "\
CREATE t.
t.f = \"x\".
";
        let diags = ig001(src);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("`t.d`"));
        assert!(!diags[0].message.contains("`t.f`"));
    }

    #[test]
    fn a_call_in_the_window_is_silent() {
        // MM02: a called procedure can assign the default buffer.
        let src = "\
CREATE t.
RUN setf.
PROCEDURE setf:
END PROCEDURE.
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn a_function_call_in_the_window_is_silent() {
        let src = "\
FUNCTION fill RETURNS LOGICAL ():
    RETURN TRUE.
END FUNCTION.
CREATE t.
DISPLAY fill().
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn buffer_copy_assigns_every_field_it_does_not_leave_out() {
        // MM03 runs, MM04 fails with 110.
        let all = "\
DEFINE BUFFER s FOR src.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE t.
BUFFER-COPY s TO t.
";
        assert!(ig001(all).is_empty());
        let except = "\
DEFINE BUFFER s FOR src.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE t.
BUFFER-COPY s EXCEPT f TO t.
";
        let diags = ig001(except);
        assert_eq!(lines(except, &diags), [3]);
        assert!(diags[0].message.contains("`t.f`"));
        assert!(!diags[0].message.contains("`t.d`"));
    }

    #[test]
    fn an_assignment_of_the_unknown_value_counts_as_assigned() {
        // MM08 is error 275, a different finding.
        let src = "\
CREATE t.
ASSIGN t.f = ?
       t.d = ?.
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn a_write_trigger_does_not_silence_the_rule() {
        // WT01: the mandatory check runs before the `WRITE` trigger.
        let src = "DO TRANSACTION:\n    CREATE wt.\n    wt.g = 1.\nEND.\n";
        let diags = ig001(src);
        assert_eq!(lines(src, &diags), [2]);
        assert!(diags[0].message.contains("`wt.f`"), "{}", diags[0].message);
        // WT03: `VALIDATE` is the same.
        let validate = "CREATE wt.\nVALIDATE wt.\n";
        assert_eq!(lines(validate, &ig001(validate)), [1]);
    }

    #[test]
    fn an_insert_assigns_every_field_it_does_not_leave_out() {
        // `INSERT t` creates the record and reads every field from the user.
        let src = "DO TRANSACTION:\n    INSERT t.\nEND.\n";
        assert!(ig001(src).is_empty(), "{:?}", ig001(src));
        // Left out, the field is reported, and the message names the statement.
        let except = "DO TRANSACTION:\n    INSERT t EXCEPT f.\nEND.\n";
        let diags = ig001(except);
        assert_eq!(lines(except, &diags), [2]);
        let m = &diags[0].message;
        assert!(m.starts_with("`INSERT t`"), "{m}");
        assert!(m.contains("`t.f`") && !m.contains("`t.d`"), "{m}");
    }

    #[test]
    fn a_session_trigger_of_the_table_in_the_file_makes_the_rule_silent() {
        let create = "\
ON CREATE OF t DO:
    ASSIGN t.f = \"x\" t.d = TODAY.
END.
DO TRANSACTION:
    CREATE t.
END.
";
        assert!(ig001(create).is_empty(), "{:?}", ig001(create));
        // Control: a trigger of another table does not.
        let other = create.replace("ON CREATE OF t", "ON CREATE OF src");
        assert_eq!(lines(&other, &ig001(&other)), [5]);
        // The trigger of the event `WRITE` does not make it silent (WT01).
        let write = create.replace("ON CREATE OF t", "ON WRITE OF t");
        assert_eq!(lines(&write, &ig001(&write)), [5]);
    }

    #[test]
    fn a_trigger_on_a_buffer_or_an_abbreviation_of_the_table_is_the_trigger_of_the_table() {
        let buffer = "\
DEFINE BUFFER bt FOR t.
ON CREATE OF bt DO:
    ASSIGN t.f = \"x\" t.d = TODAY.
END.
DO TRANSACTION:
    CREATE t.
END.
";
        assert!(ig001(buffer).is_empty(), "{:?}", ig001(buffer));
        // The abbreviation `wt` is the table `wtu`.
        let abbreviated = "\
ON CREATE OF wt DO:
    wtu.k = 1.
END.
DO TRANSACTION:
    CREATE wtu.
END.
";
        assert!(ig002(abbreviated).is_empty(), "{:?}", ig002(abbreviated));
        let plain = abbreviated.replace("ON CREATE OF wt ", "ON CREATE OF u1 ");
        assert_eq!(lines(&plain, &ig002(&plain)), [5]);
    }

    #[test]
    fn an_assign_trigger_makes_the_window_silent_when_it_assigns_the_field() {
        let src = "\
ON ASSIGN OF t.g DO:
    t.f = \"x\".
    t.d = TODAY.
END.
DO TRANSACTION:
    CREATE t.
    t.g = 1.
END.
";
        assert!(ig001(src).is_empty(), "{:?}", ig001(src));
        // The trigger does not run when the window leaves `g` alone.
        let other = src.replace("t.g = 1.", "t.h = \"y\".");
        assert_eq!(lines(&other, &ig001(&other)), [6]);
    }

    #[test]
    fn a_statement_that_runs_the_triggers_of_the_file_is_a_call() {
        // `WAIT-FOR`, `APPLY` and `PROCESS EVENTS` run the triggers; one of
        // them can assign the field, as a `RUN` can (MM02).
        for wait in [
            "WAIT-FOR CHOOSE OF btn IN FRAME fr.",
            "APPLY \"CHOOSE\" TO btn IN FRAME fr.",
            "PROCESS EVENTS.",
        ] {
            let src = format!(
                "DEFINE BUTTON btn.\nDEFINE FRAME fr btn.\n\
                 ON CHOOSE OF btn IN FRAME fr DO:\n    t.f = \"x\".\n    t.d = TODAY.\nEND.\n\
                 DO TRANSACTION:\n    CREATE t.\n    t.g = 1.\n    {wait}\nEND.\n"
            );
            assert!(ig001(&src).is_empty(), "{wait}: {:?}", ig001(&src));
        }
        let plain = "DO TRANSACTION:\n    CREATE t.\n    t.g = 1.\nEND.\n";
        assert_eq!(lines(plain, &ig001(plain)), [2]);
    }

    #[test]
    fn a_table_with_a_create_trigger_is_silent() {
        let src = "\
CREATE ct.
ct.g = 1.
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn a_mandatory_field_with_an_initial_value_is_silent() {
        let df = "\
ADD TABLE \"m\"
ADD FIELD \"h\" OF \"m\" AS character
  INITIAL \"x\"
  MANDATORY
ADD FIELD \"g\" OF \"m\" AS integer
  INITIAL \"0\"
";
        let src = "CREATE m.\nm.g = 1.\n";
        assert!(run("IG001", &Setup::with(df), src).is_empty());
    }

    #[test]
    fn a_dynamic_field_access_in_the_unit_is_silent() {
        let src = "\
DEFINE VARIABLE h AS HANDLE NO-UNDO.
CREATE t.
h = BUFFER t:HANDLE.
h:BUFFER-FIELD(\"f\"):BUFFER-VALUE = \"x\".
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn a_delete_in_the_window_is_silent() {
        // MM05: the record is gone before it is written.
        let src = "\
DO TRANSACTION:
    CREATE t.
    DELETE t.
END.
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn an_undo_in_the_window_is_silent() {
        // MM06.
        let src = "\
REPEAT TRANSACTION:
    CREATE t.
    UNDO, LEAVE.
END.
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn a_release_or_a_validate_ends_the_window() {
        // MM07 and MM10: the record is checked at that statement, so the
        // later assignment is too late.
        let release = "\
DO TRANSACTION:
    CREATE t.
    RELEASE t.
    t.f = \"x\".
    t.d = TODAY.
END.
";
        assert_eq!(lines(release, &ig001(release)), [2]);
        let validate = "\
DO TRANSACTION:
    CREATE t.
    VALIDATE t.
    t.f = \"x\".
    t.d = TODAY.
END.
";
        assert_eq!(lines(validate, &ig001(validate)), [2]);
    }

    #[test]
    fn the_next_create_ends_the_window() {
        let src = "\
DO TRANSACTION:
    CREATE t.
    CREATE t.
    t.f = \"x\".
    t.d = TODAY.
END.
";
        assert_eq!(lines(src, &ig001(src)), [2]);
    }

    #[test]
    fn a_temp_table_is_silent() {
        // A temp-table hides the schema table of the same name.
        let src = "\
DEFINE TEMP-TABLE t NO-UNDO
    FIELD f AS CHARACTER INITIAL ?.
CREATE t.
";
        assert!(ig001(src).is_empty());
    }

    #[test]
    fn an_include_that_did_not_arrive_may_assign_the_field_and_the_rule_is_silent() {
        let src = "\
DO TRANSACTION:
    CREATE t.
    @
    t.g = 1.
END.
";
        assert!(lost_include("IG001", SCHEMA, src).is_empty());
        // The same text with the include in place is the case the rule reports.
        assert_eq!(lines(&elided(src).0, &ig001(&elided(src).0)), [2]);
    }

    #[test]
    fn no_schema_is_silent() {
        let src = "CREATE t.\n";
        let setup = Setup {
            schema: None,
            context: SourceContext::CompilationUnit,
            recovered: false,
            includes: &[],
            elided_includes: &[],
        };
        assert!(run("IG001", &setup, src).is_empty());
    }

    #[test]
    fn a_table_the_schema_lacks_is_silent() {
        assert!(ig001("CREATE nosuch.\n").is_empty());
    }

    #[test]
    fn a_recovered_parse_is_silent() {
        // A block that the end of the text closes is no recovery, unless the text
        // has another END.
        let src = "CREATE t.\nDO:\nEND.\nDO:\n";
        let setup = Setup {
            recovered: true,
            ..Setup::with(SCHEMA)
        };
        assert!(run("IG001", &setup, src).is_empty());
    }

    #[test]
    fn an_include_read_alone_does_not_end_the_scope_of_the_main_block() {
        let src = "CREATE t.\n";
        let setup = Setup {
            context: SourceContext::IncludeFragment,
            ..Setup::with(SCHEMA)
        };
        assert!(run("IG001", &setup, src).is_empty());
        // A `REPEAT` block holds its own scope of the buffer.
        let nested = "REPEAT TRANSACTION:\n    CREATE t.\n    LEAVE.\nEND.\n";
        assert_eq!(run("IG001", &setup, nested).len(), 1);
    }

    #[test]
    fn the_rule_is_off_until_its_group_is_on() {
        let src = "CREATE t.\n";
        let tokens = tokenize(src);
        let program = Parser::new(&tokens, src).parse_program();
        let schema = oxabl_schema::test_support::schema_from_df(SCHEMA);
        let ctx = AnalysisContext::new(FileId::UNKNOWN, src, &schema, &program.pools);
        let sem = analyze_file(program.statements, &ctx);
        let found = Registry::builtin_shared().run(program.statements, &sem, &ctx);
        assert!(found.iter().all(|d| d.code.0 != "IG001"));
    }
}

/// The tables of the IG002 cases: `u1` has an integer key with an initial
/// value, `uq` a key that starts at `?`, `upk` a key of two fields, `uc` a
/// `CREATE` trigger, `ui` an inactive index, `uw` a word index and `ux` a
/// character key.
const KEYS: &str = "\
ADD TABLE \"u1\"
ADD FIELD \"k\" OF \"u1\" AS integer
  INITIAL \"0\"
ADD FIELD \"n\" OF \"u1\" AS integer
  INITIAL \"0\"
ADD INDEX \"uk\" ON \"u1\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"k\" ASCENDING

ADD TABLE \"uq\"
ADD FIELD \"k\" OF \"uq\" AS integer
  INITIAL ?
ADD FIELD \"n\" OF \"uq\" AS integer
  INITIAL \"0\"
ADD INDEX \"uk\" ON \"uq\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"k\" ASCENDING

ADD TABLE \"upk\"
ADD FIELD \"a\" OF \"upk\" AS integer
  INITIAL \"0\"
ADD FIELD \"b\" OF \"upk\" AS integer
  INITIAL \"0\"
ADD FIELD \"n\" OF \"upk\" AS integer
  INITIAL \"0\"
ADD INDEX \"ab\" ON \"upk\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"a\" ASCENDING
  INDEX-FIELD \"b\" ASCENDING

ADD TABLE \"uc\"
  TABLE-TRIGGER \"CREATE\" NO-OVERRIDE PROCEDURE \"cruc.p\" CRC \"?\"
ADD FIELD \"k\" OF \"uc\" AS integer
  INITIAL \"0\"
ADD INDEX \"uk\" ON \"uc\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"k\" ASCENDING

ADD TABLE \"ui\"
ADD FIELD \"k\" OF \"ui\" AS integer
  INITIAL \"0\"
ADD INDEX \"uk\" ON \"ui\"
  UNIQUE
  INACTIVE
  INDEX-FIELD \"k\" ASCENDING

ADD TABLE \"uw\"
ADD FIELD \"k\" OF \"uw\" AS character
  INITIAL \"\"
ADD INDEX \"uk\" ON \"uw\"
  UNIQUE
  WORD
  INDEX-FIELD \"k\" ASCENDING

ADD TABLE \"wtu\"
  TABLE-TRIGGER \"WRITE\" NO-OVERRIDE PROCEDURE \"wrwtu.p\" CRC \"?\"
ADD FIELD \"k\" OF \"wtu\" AS integer
  INITIAL \"0\"
ADD FIELD \"n\" OF \"wtu\" AS integer
  INITIAL \"0\"
ADD INDEX \"uk\" ON \"wtu\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"k\" ASCENDING

ADD TABLE \"ux\"
ADD FIELD \"c\" OF \"ux\" AS character
  INITIAL \"\"
ADD INDEX \"uc\" ON \"ux\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"c\" ASCENDING
";

fn ig002(src: &str) -> Vec<Diagnostic> {
    run("IG002", &Setup::with(KEYS), src)
}

mod ig002 {
    use super::*;

    #[test]
    fn a_key_that_nothing_assigns_is_reported_at_the_create_naming_the_index() {
        // UK01.
        let src = "\
REPEAT TRANSACTION:
    CREATE u1.
    u1.n = 1.
END.
";
        let diags = ig002(src);
        assert_eq!(lines(src, &diags), [2]);
        let m = &diags[0].message;
        assert!(m.contains("`CREATE u1`"), "{m}");
        assert!(m.contains("`uk` (`k`)"), "{m}");
        assert!(m.contains("error 132"), "{m}");
    }

    #[test]
    fn an_insert_assigns_the_key_unless_it_leaves_it_out() {
        let src = "REPEAT TRANSACTION:\n    INSERT u1.\nEND.\n";
        assert!(ig002(src).is_empty(), "{:?}", ig002(src));
        let except = "REPEAT TRANSACTION:\n    INSERT u1 EXCEPT k.\nEND.\n";
        let diags = ig002(except);
        assert_eq!(lines(except, &diags), [2]);
        assert!(
            diags[0].message.starts_with("`INSERT u1`"),
            "{}",
            diags[0].message
        );
    }

    #[test]
    fn a_session_trigger_of_the_table_in_the_file_makes_the_rule_silent() {
        let src = "\
ON CREATE OF u1 DO:
    u1.k = NEXT-VALUE(s).
END.
REPEAT TRANSACTION:
    CREATE u1.
END.
";
        assert!(ig002(src).is_empty(), "{:?}", ig002(src));
        let other = src.replace("ON CREATE OF u1", "ON CREATE OF uq");
        assert_eq!(lines(&other, &ig002(&other)), [5]);
        let assign = "\
ON ASSIGN OF u1.n DO:
    u1.k = 9.
END.
REPEAT TRANSACTION:
    CREATE u1.
    u1.n = 1.
END.
";
        assert!(ig002(assign).is_empty(), "{:?}", ig002(assign));
    }

    #[test]
    fn a_statement_that_runs_the_triggers_of_the_file_is_a_call() {
        let src = "\
DEFINE BUTTON btn.
DEFINE FRAME fr btn.
ON CHOOSE OF btn IN FRAME fr DO:
    u1.k = 3.
END.
DO TRANSACTION:
    CREATE u1.
    u1.n = 1.
    WAIT-FOR CHOOSE OF btn IN FRAME fr.
END.
";
        assert!(ig002(src).is_empty(), "{:?}", ig002(src));
    }

    #[test]
    fn a_key_that_the_window_assigns_is_silent() {
        let src = "\
CREATE u1.
u1.k = 7.
";
        assert!(ig002(src).is_empty());
    }

    #[test]
    fn a_character_key_with_an_empty_initial_value_is_reported() {
        // UK05.
        let src = "CREATE ux.\n";
        let diags = ig002(src);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("`uc` (`c`)"));
    }

    #[test]
    fn a_key_that_starts_at_the_unknown_value_is_silent() {
        // UK02: records with `?` in a unique index do not collide.
        assert!(ig002("CREATE uq.\n").is_empty());
    }

    #[test]
    fn a_key_of_two_fields_with_one_assigned_is_silent() {
        // UK03: a partial key collides only on equal data.
        let one = "CREATE upk.\nupk.a = 1.\n";
        assert!(ig002(one).is_empty());
        let none = "CREATE upk.\nupk.n = 1.\n";
        let diags = ig002(none);
        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("`ab` (`a`, `b`)"));
    }

    #[test]
    fn a_write_trigger_does_not_silence_the_rule() {
        // WT02: a `WRITE` trigger runs after the unique check.
        let src = "REPEAT TRANSACTION:\n    CREATE wtu.\n    wtu.n = 1.\nEND.\n";
        assert_eq!(lines(src, &ig002(src)), [2]);
    }

    #[test]
    fn a_create_trigger_makes_the_rule_silent() {
        // UK04.
        assert!(ig002("CREATE uc.\n").is_empty());
    }

    #[test]
    fn an_inactive_index_and_a_word_index_are_silent() {
        assert!(ig002("CREATE ui.\n").is_empty());
        assert!(ig002("CREATE uw.\n").is_empty());
    }

    #[test]
    fn a_buffer_copy_that_leaves_the_key_out_is_reported() {
        let src = "\
DEFINE BUFFER s FOR u1.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE u1.
BUFFER-COPY s EXCEPT k TO u1.
";
        assert_eq!(lines(src, &ig002(src)), [3]);
        let all = src.replace(" EXCEPT k", "");
        assert!(ig002(&all).is_empty());
    }

    #[test]
    fn a_call_a_delete_and_an_undo_make_the_window_unknown() {
        let call = "CREATE u1.\nRUN setk.\nPROCEDURE setk:\nEND PROCEDURE.\n";
        assert!(ig002(call).is_empty());
        let delete = "CREATE u1.\nDELETE u1.\n";
        assert!(ig002(delete).is_empty());
        let undo = "REPEAT TRANSACTION:\n    CREATE u1.\n    UNDO, LEAVE.\nEND.\n";
        assert!(ig002(undo).is_empty());
    }

    #[test]
    fn a_key_that_the_next_create_or_a_release_closes_is_not_assigned_later() {
        let release = "CREATE u1.\nRELEASE u1.\nu1.k = 1.\n";
        assert_eq!(lines(release, &ig002(release)), [1]);
    }

    #[test]
    fn an_include_that_did_not_arrive_may_assign_the_key_and_the_rule_is_silent() {
        let src = "\
REPEAT TRANSACTION:
    CREATE u1.
    @
    u1.n = 1.
END.
";
        assert!(lost_include("IG002", KEYS, src).is_empty());
        let whole = elided(src).0;
        assert_eq!(lines(&whole, &ig002(&whole)), [2]);
    }

    #[test]
    fn a_temp_table_and_no_schema_are_silent() {
        let tt = "\
DEFINE TEMP-TABLE tt NO-UNDO
    FIELD k AS INTEGER INITIAL 0
    INDEX ik IS UNIQUE PRIMARY k.
CREATE tt.
";
        assert!(ig002(tt).is_empty());
        let setup = Setup {
            schema: None,
            context: SourceContext::CompilationUnit,
            recovered: false,
            includes: &[],
            elided_includes: &[],
        };
        assert!(run("IG002", &setup, "CREATE u1.\n").is_empty());
    }

    #[test]
    fn a_field_whose_initial_value_the_schema_does_not_state_is_silent() {
        let df = "\
ADD TABLE \"v\"
ADD FIELD \"k\" OF \"v\" AS integer
ADD INDEX \"vk\" ON \"v\"
  UNIQUE
  PRIMARY
  INDEX-FIELD \"k\" ASCENDING
";
        assert!(run("IG002", &Setup::with(df), "CREATE v.\n").is_empty());
    }
}

/// The tables of the IG003 cases: `v` has a field with a validation, `w` has
/// a table validation, `x` has two fields with one, `src` is a plain table.
const VALEXPS: &str = "\
ADD TABLE \"v\"
ADD FIELD \"f\" OF \"v\" AS integer
  INITIAL \"0\"
  VALEXP \"f > 0\"
  VALMSG \"f must be positive\"
ADD FIELD \"g\" OF \"v\" AS integer
  INITIAL \"0\"

ADD TABLE \"w\"
  VALEXP \"w.g > 0\"
  VALMSG \"w cannot be deleted\"
ADD FIELD \"g\" OF \"w\" AS integer
  INITIAL \"0\"

ADD TABLE \"x\"
ADD FIELD \"a\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"a > 0\"
ADD FIELD \"b\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"b > 0\"
ADD FIELD \"c\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"c > 0\"
ADD FIELD \"d\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"d > 0\"
ADD FIELD \"e\" OF \"x\" AS integer
  INITIAL \"0\"

ADD TABLE \"src\"
ADD FIELD \"f\" OF \"src\" AS integer
  INITIAL \"0\"
ADD FIELD \"g\" OF \"src\" AS integer
  INITIAL \"0\"
";

fn ig003(src: &str) -> Vec<Diagnostic> {
    run("IG003", &Setup::with(VALEXPS), src)
}

mod ig003 {
    use super::*;

    #[test]
    fn an_assign_statement_is_reported_at_the_field_naming_the_expression() {
        // VX01.
        let src = "FIND FIRST v.\nASSIGN v.f = -1.\n";
        let diags = ig003(src);
        assert_eq!(lines(src, &diags), [2]);
        let m = &diags[0].message;
        assert!(m.contains("`v.f` (`f > 0`)"), "{m}");
        assert!(m.contains("does not run the validation"), "{m}");
        assert!(m.contains("`UPDATE` or `SET`"), "{m}");
        let at = diags[0].span.span;
        assert_eq!(&src[at.start as usize..at.end as usize], "f");
    }

    #[test]
    fn a_plain_assignment_is_reported() {
        // VX02.
        let src = "FIND FIRST v.\nv.f = -1.\n";
        assert_eq!(lines(src, &ig003(src)), [2]);
    }

    #[test]
    fn a_field_without_a_validation_is_silent() {
        assert!(ig003("FIND FIRST v.\nv.g = -1.\n").is_empty());
    }

    #[test]
    fn a_buffer_copy_is_reported_once_at_the_target() {
        // VX03.
        let src = "\
DEFINE BUFFER s FOR src.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE v.
BUFFER-COPY s TO v.
";
        let diags = ig003(src);
        assert_eq!(lines(src, &diags), [4]);
        assert!(diags[0].message.contains("`BUFFER-COPY` into `v`"));
        assert!(diags[0].message.contains("`v.f`"));
        let at = diags[0].span.span;
        assert_eq!(&src[at.start as usize..at.end as usize], "v");
    }

    #[test]
    fn a_buffer_copy_that_leaves_the_field_out_is_silent() {
        let src = "\
DEFINE BUFFER s FOR src.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE v.
BUFFER-COPY s EXCEPT f TO v.
";
        assert!(ig003(src).is_empty());
        let only = src.replace("EXCEPT f", "USING g");
        assert!(ig003(&only).is_empty());
        let using = src.replace("EXCEPT f", "USING f");
        assert_eq!(lines(&using, &ig003(&using)), [4]);
    }

    #[test]
    fn a_buffer_copy_names_three_fields_and_counts_the_rest() {
        let src = "\
DEFINE BUFFER s FOR x.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE x.
BUFFER-COPY s TO x.
";
        let diags = ig003(src);
        assert_eq!(diags.len(), 1);
        let m = &diags[0].message;
        assert!(m.contains("`x.a`, `x.b`, `x.c`, 1 more"), "{m}");
        assert!(!m.contains("`x.e`"), "{m}");
    }

    #[test]
    fn statements_that_read_user_input_are_silent() {
        // VX05: `SET` runs the validation. `UPDATE` and `PROMPT-FOR` are the
        // documented forms of the same.
        for statement in ["SET v.f.", "UPDATE v.f.", "PROMPT-FOR v.f."] {
            let src = format!("FIND FIRST v.\n{statement}\n");
            assert!(ig003(&src).is_empty(), "{statement}");
        }
    }

    #[test]
    fn the_screen_form_of_assign_moves_a_value_the_prompt_checked() {
        // Pending OpenEdge confirmation: no result for `ASSIGN v.f.` yet, and
        // the split form of `SET` checks the value at `PROMPT-FOR`.
        let src = "FIND FIRST v.\nPROMPT-FOR v.f.\nASSIGN v.f.\n";
        assert!(ig003(src).is_empty(), "{:?}", ig003(src));
        // The form with `=` is still VX01, also beside a screen-form target.
        let mixed = "FIND FIRST v.\nASSIGN v.f = -1 v.g.\n";
        assert_eq!(lines(mixed, &ig003(mixed)), [2]);
        let screen = "FIND FIRST v.\nASSIGN v.g = 1 v.f.\n";
        assert!(ig003(screen).is_empty(), "{:?}", ig003(screen));
    }

    #[test]
    fn a_later_validate_does_not_make_the_finding_silent() {
        // VX04: `VALIDATE` does not run the validation of a field.
        let src = "FIND FIRST v.\nv.f = -1.\nVALIDATE v.\n";
        assert_eq!(lines(src, &ig003(src)), [2]);
    }

    #[test]
    fn an_import_of_the_field_is_reported() {
        // VX07.
        let src = "FIND FIRST v.\nIMPORT v.f.\n";
        let diags = ig003(src);
        assert_eq!(lines(src, &diags), [2]);
        assert!(diags[0].message.starts_with("`IMPORT`"));
        // The same field read by `UPDATE` is not an import.
        assert!(ig003("FIND FIRST v.\nUPDATE v.f.\n").is_empty());
    }

    #[test]
    fn raw_transfer_into_a_record_is_reported() {
        // VX08, VX09: `RAW-TRANSFER` stores the record as it is.
        let raw = "\
DEFINE BUFFER s FOR v.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE v.
RAW-TRANSFER s TO v.
";
        let diags = ig003(raw);
        assert_eq!(lines(raw, &diags), [4]);
        let m = &diags[0].message;
        assert!(m.starts_with("`RAW-TRANSFER` into `v`"), "{m}");
        assert!(m.contains("`v.f`") && !m.contains("`v.g`"), "{m}");
        // The source side of the same statement writes nothing: one finding.
        let from = "FIND FIRST v NO-LOCK NO-ERROR.\nDEFINE BUFFER r FOR v.\nCREATE r.\nRAW-TRANSFER v TO r.\n";
        assert_eq!(lines(from, &ig003(from)), [4]);
    }

    #[test]
    fn import_of_a_whole_record_is_reported() {
        // VX10.
        let src = "CREATE v.\nIMPORT v.\n";
        let diags = ig003(src);
        assert_eq!(lines(src, &diags), [2]);
        let m = &diags[0].message;
        assert!(m.starts_with("`IMPORT` of `v`"), "{m}");
        assert!(m.contains("`v.f`"), "{m}");
        // A table with no field that has a `VALEXP` has nothing to bypass.
        assert!(ig003("CREATE w.\nIMPORT w.\n").is_empty());
    }

    #[test]
    fn a_table_with_no_validated_field_is_silent_for_every_whole_record_write() {
        let src = "\
DEFINE BUFFER s FOR w.
FIND FIRST s NO-LOCK NO-ERROR.
CREATE w.
RAW-TRANSFER s TO w.
IMPORT w.
";
        assert!(ig003(src).is_empty());
    }

    #[test]
    fn the_validation_of_a_table_is_not_judged() {
        // VX06: it is the validation of a `DELETE`.
        assert!(ig003("FIND FIRST w.\nASSIGN w.g = -1.\n").is_empty());
    }

    #[test]
    fn a_temp_table_and_no_schema_and_a_missing_table_are_silent() {
        // A temp-table hides the schema table of the same name.
        let tt = "\
DEFINE TEMP-TABLE v NO-UNDO
    FIELD f AS INTEGER.
CREATE v.
v.f = -1.
";
        assert!(ig003(tt).is_empty());
        let setup = Setup {
            schema: None,
            context: SourceContext::CompilationUnit,
            recovered: false,
            includes: &[],
            elided_includes: &[],
        };
        assert!(run("IG003", &setup, "FIND FIRST v.\nv.f = -1.\n").is_empty());
        assert!(ig003("FIND FIRST nosuch.\nnosuch.f = -1.\n").is_empty());
    }

    #[test]
    fn an_include_that_did_not_arrive_leaves_the_file_unjudged() {
        let src = "FIND FIRST v.\n@\nASSIGN v.f = -1.\n";
        assert!(lost_include("IG003", VALEXPS, src).is_empty());
        let whole = elided(src).0;
        assert_eq!(lines(&whole, &ig003(&whole)), [3]);
    }

    #[test]
    fn a_recovered_parse_is_silent() {
        let setup = Setup {
            recovered: true,
            ..Setup::with(VALEXPS)
        };
        assert!(
            run(
                "IG003",
                &setup,
                "FIND FIRST v.\nv.f = -1.\nDO:\nEND.\nDO:\n"
            )
            .is_empty()
        );
    }
}

mod scaling {
    use super::*;

    /// The counts of one run over `src`, for the events of the window code.
    fn work(src: &str, label: &str) -> (usize, usize, usize) {
        let found = oxabl_common::test_tally::within(
            || label.to_string(),
            || run("IG001", &Setup::with(SCHEMA), src),
        );
        let count = |event: &str| {
            oxabl_common::test_tally::counts()
                .expect("a test build counts")
                .into_iter()
                .filter(|(l, e, _)| l == label && *e == event)
                .map(|(_, _, n)| n)
                .sum::<usize>()
        };
        (
            found.len(),
            count("integrity.window_entries"),
            count("integrity.scope_probes"),
        )
    }

    /// `n` records, each followed by an assignment, in one block.
    fn in_one_block(n: usize) -> String {
        (0..n).map(|i| format!("CREATE t.\nt.g = {i}.\n")).collect()
    }

    /// `n` blocks that each hold one record: each `CREATE` has a scope of its
    /// own, and the buffer has `n` scopes.
    fn in_many_blocks(n: usize) -> String {
        (0..n)
            .map(|i| format!("REPEAT:\n    CREATE t.\n    t.g = {i}.\n    LEAVE.\nEND.\n"))
            .collect()
    }

    fn assert_linear(make: fn(usize) -> String, label: &str) {
        let (found_small, entries_small, probes_small) =
            work(&make(1_000), &format!("{label}-1000"));
        let (found_large, entries_large, probes_large) =
            work(&make(2_000), &format!("{label}-2000"));
        // Every record misses `f` and `d`, so the rule has work to judge.
        assert_eq!(found_small, 1_000);
        assert_eq!(found_large, 2_000);
        for (event, small, large) in [
            ("window entries", entries_small, entries_large),
            ("scope probes", probes_small, probes_large),
        ] {
            assert!(small > 0, "{label}: no {event} counted");
            assert!(
                large <= small * 5 / 2,
                "{label}: {small} {event} at 1,000 records and {large} at 2,000: a quadratic path"
            );
        }
    }

    #[test]
    fn the_windows_of_one_buffer_do_not_overlap() {
        assert_linear(in_one_block, "ig-one-block");
    }

    #[test]
    fn a_buffer_with_many_scopes_costs_a_lookup_for_each_create() {
        assert_linear(in_many_blocks, "ig-many-blocks");
    }
}

/// A table whose name can be abbreviated, and a source that has a field of
/// its own.
const THING: &str = "\
ADD TABLE \"thing\"
ADD FIELD \"f\" OF \"thing\" AS character
  INITIAL ?
  MANDATORY
ADD FIELD \"g\" OF \"thing\" AS integer
  INITIAL \"0\"
";

mod abbreviated_tables {
    use super::*;

    fn thing(src: &str) -> Vec<Diagnostic> {
        run("IG001", &Setup::with(THING), src)
    }

    #[test]
    fn a_write_through_an_abbreviated_qualifier_is_a_write_of_the_same_buffer() {
        // AB07, AB10: `thin.f` is `thing.f`.
        let src = "\
DO TRANSACTION:
    CREATE thing.
    ASSIGN thin.f = \"x\" thing.g = 1.
END.
";
        assert!(thing(src).is_empty(), "{:?}", thing(src));
        let control = src.replace("thin.f = \"x\" ", "");
        assert_eq!(lines(&control, &thing(&control)), [2]);
    }

    #[test]
    fn an_abbreviated_table_in_a_create_is_the_table_of_its_window() {
        // AB06: the window of `CREATE thin` is judged, and a write through the
        // full name is in it.
        let src = "\
DO TRANSACTION:
    CREATE thin.
    thing.g = 1.
END.
";
        assert_eq!(lines(src, &thing(src)), [2]);
        let assigned = src.replace("thing.g = 1.", "thing.f = \"x\".");
        assert!(thing(&assigned).is_empty());
    }
}

mod whole_record_statements {
    use super::*;

    #[test]
    fn assign_of_a_record_assigns_every_field_of_it() {
        // The screen form of ASSIGN: a data entry program.
        let src = "\
DO TRANSACTION:
    CREATE t.
    PROMPT-FOR t.
    ASSIGN t.
END.
";
        assert!(ig001(src).is_empty(), "{:?}", ig001(src));
        let keys = "\
DO TRANSACTION:
    CREATE u1.
    PROMPT-FOR u1.
    ASSIGN u1.
END.
";
        assert!(ig002(keys).is_empty(), "{:?}", ig002(keys));
    }

    #[test]
    fn assign_of_a_record_leaves_its_except_list_alone() {
        let src = "\
DO TRANSACTION:
    CREATE t.
    PROMPT-FOR t.
    ASSIGN t EXCEPT f.
END.
";
        let diags = ig001(src);
        assert_eq!(lines(src, &diags), [2]);
        assert!(diags[0].message.contains("`t.f`"), "{}", diags[0].message);
    }

    #[test]
    fn update_and_set_of_a_record_leave_their_except_list_alone() {
        for head in ["UPDATE", "SET"] {
            let src = format!("DO TRANSACTION:\n    CREATE t.\n    {head} t EXCEPT f.\nEND.\n");
            let diags = ig001(&src);
            assert_eq!(lines(&src, &diags), [2], "{head}");
            assert!(diags[0].message.contains("`t.f`"), "{head}");
            let all = src.replace(" EXCEPT f", "");
            assert!(ig001(&all).is_empty(), "{head}");
        }
    }

    #[test]
    fn an_except_list_with_a_keyword_name_leaves_the_names_after_it_out() {
        // NS2: `date` is a field name that the lexer gives a keyword kind. The
        // list goes on past it, so `a`, `b` and `c` are left out and only `d`
        // is imported.
        let src = "FIND FIRST x EXCLUSIVE-LOCK.\nIMPORT x EXCEPT date a b c.\n";
        // The list names fields of the table, so `x` has one called `date`.
        const DF: &str = "\
ADD TABLE \"x\"
ADD FIELD \"date\" OF \"x\" AS date
ADD FIELD \"a\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"a > 0\"
ADD FIELD \"b\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"b > 0\"
ADD FIELD \"c\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"c > 0\"
ADD FIELD \"d\" OF \"x\" AS integer
  INITIAL \"0\"
  VALEXP \"d > 0\"
";
        let diags = run("IG003", &Setup::with(DF), src);
        let named: Vec<_> = diags
            .iter()
            .filter(|d| d.message.contains("`x.d`"))
            .collect();
        assert!(!named.is_empty(), "{diags:?}");
        for left_out in ["`x.a`", "`x.b`", "`x.c`"] {
            assert!(
                diags.iter().all(|d| !d.message.contains(left_out)),
                "{left_out} is left out by the list: {diags:?}"
            );
        }
    }
}

mod copy_by_name {
    use super::*;

    #[test]
    fn a_buffer_copy_does_not_write_a_field_its_source_does_not_have() {
        // The source has no `f`: the copy leaves `t.f` at `?`.
        let src = "\
DEFINE TEMP-TABLE s2 NO-UNDO FIELD g AS INTEGER.
CREATE t.
BUFFER-COPY s2 TO t.
";
        let diags = ig001(src);
        assert_eq!(lines(src, &diags), [2]);
        assert!(diags[0].message.contains("`t.f`"));
        let has = src.replace("FIELD g AS INTEGER", "FIELD f AS CHARACTER FIELD d AS DATE");
        assert!(ig001(&has).is_empty());
    }

    #[test]
    fn a_buffer_copy_from_a_source_without_the_field_bypasses_no_validation() {
        let src = "\
DEFINE TEMP-TABLE s2 NO-UNDO FIELD g AS INTEGER.
CREATE v.
BUFFER-COPY s2 TO v.
";
        assert!(ig003(src).is_empty(), "{:?}", ig003(src));
        let has = src.replace("FIELD g AS INTEGER", "FIELD f AS INTEGER");
        assert_eq!(lines(&has, &ig003(&has)), [3]);
    }

    #[test]
    fn a_buffer_copy_from_a_source_that_is_not_known_gives_no_finding() {
        // The temp-table has a `LIKE` of a table the schema lacks.
        let src = "\
DEFINE TEMP-TABLE s3 LIKE nosuch.
CREATE v.
BUFFER-COPY s3 TO v.
";
        assert!(ig003(src).is_empty(), "{:?}", ig003(src));
        let create = "\
DEFINE TEMP-TABLE s3 LIKE nosuch.
CREATE t.
BUFFER-COPY s3 TO t.
";
        assert!(ig001(create).is_empty(), "{:?}", ig001(create));
    }
}
