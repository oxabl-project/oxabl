//! The default buffers of a schema of two or more databases
//! (`docs/design/multi-database.md`, "Name resolution" and "The level of a
//! buffer").

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_schema::{DatabaseFile, DatabaseFiles, DatabaseId, Schema, SchemaLoader};
use oxabl_scope::{FileScopes, ScopeOptions, Table, UnknownReason};
use oxabl_workspace::InMemoryFileSystem;

fn df(tables: &[(&str, &[&str])]) -> String {
    let mut text = String::new();
    for (table, fields) in tables {
        text.push_str(&format!("ADD TABLE \"{table}\"\n\n"));
        for field in *fields {
            text.push_str(&format!(
                "ADD FIELD \"{field}\" OF \"{table}\" AS integer\n\n"
            ));
        }
    }
    text
}

/// `dba` and `dbb`, with the alias `app` of `dba`.
fn pair() -> Schema {
    databases(&[])
}

/// The databases of [`pair`], and each of `no_file` listed with no file.
fn databases(no_file: &[&str]) -> Schema {
    let dba = df(&[
        ("acct", &["k", "ka"]),
        ("onlya", &["x"]),
        ("p", &["c"]),
        ("q", &["c"]),
    ]);
    let dbb = df(&[("acct", &["k", "kb"]), ("onlyb", &["y"])]);
    let mut fs = InMemoryFileSystem::new();
    let mut files = Vec::new();
    for (at, (name, text)) in [("dba", dba), ("dbb", dbb)].into_iter().enumerate() {
        let path = PathBuf::from(format!("/schema/{name}.df"));
        fs.insert(path.clone(), text);
        files.push(DatabaseFiles {
            name: name.to_owned(),
            files: vec![DatabaseFile {
                id: FileId::new(at as u32 + 1),
                path,
            }],
        });
    }
    files.extend(no_file.iter().map(|name| DatabaseFiles {
        name: (*name).to_owned(),
        files: Vec::new(),
    }));
    let aliases = [("app".to_owned(), DatabaseId::new(0))];
    let (schema, diagnostics) = SchemaLoader::load_databases(&files, &aliases, &fs);
    assert_eq!(diagnostics, [], "the fixture loads cleanly");
    schema
}

fn scopes(source: &str) -> FileScopes {
    scopes_in(&pair(), source)
}

fn scopes_in(schema: &Schema, source: &str) -> FileScopes {
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let options = ScopeOptions {
        dropped: Some(&program.dropped_ranges),
        ..ScopeOptions::default()
    };
    oxabl_scope::analyze_tokens(
        oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
        Some(schema),
        &options,
    )
}

fn table(table: &Table) -> String {
    match table {
        Table::Database { database, name, .. } => {
            let database = database.as_deref().expect("two databases name each");
            format!("{database}.{}", name.to_ascii_lowercase())
        }
        Table::Ambiguous { candidates, .. } => format!("ambiguous {}", candidates.len()),
        Table::NotKnown { reason, .. } => format!("not known {reason:?}"),
        Table::TempTable { name, .. } => format!("temp-table {name}"),
        Table::Unknown(name) => format!("unknown {name}"),
    }
}

/// The table of each record read, in source order.
fn reads(source: &str) -> Vec<String> {
    let scopes = scopes(source);
    scopes.reads().iter().map(|r| table(&r.table)).collect()
}

#[test]
fn a_name_of_two_databases_is_ambiguous() {
    assert_eq!(reads("FIND FIRST acct.\n"), ["ambiguous 2"]);
    assert_eq!(reads("FIND FIRST onlya.\n"), ["dba.onlya"]);
}

#[test]
fn a_qualifier_or_an_alias_names_the_database() {
    assert_eq!(reads("FIND FIRST dbb.acct.\n"), ["dbb.acct"]);
    assert_eq!(reads("FIND FIRST app.acct.\n"), ["dba.acct"]);
    assert_eq!(
        reads("FIND FIRST zz.acct.\n"),
        ["not known UnknownQualifier"]
    );
}

#[test]
fn a_reference_binds_the_name_for_the_names_that_follow() {
    assert_eq!(
        reads("FIND FIRST dbb.acct.\nFIND FIRST acct.\n"),
        ["dbb.acct", "dbb.acct"]
    );
    assert_eq!(
        reads("FIND FIRST dba.acct.\nFIND FIRST acct.\n"),
        ["dba.acct", "dba.acct"]
    );
}

#[test]
fn a_for_block_holds_its_table_for_the_names_inside_it() {
    let source = "FIND FIRST dba.acct.\n\
                  FOR EACH dbb.acct:\n    FIND FIRST acct.\nEND.\n\
                  FIND FIRST acct.\n";
    assert_eq!(
        reads(source),
        ["dba.acct", "dbb.acct", "dbb.acct", "dba.acct"]
    );
}

#[test]
fn a_do_header_holds_its_table() {
    let source = "DO FOR dbb.acct:\n    FIND FIRST acct.\nEND.\n";
    assert_eq!(reads(source), ["dbb.acct"]);
    // The `DO` of a trigger block holds its header too.
    let trigger = "ON CHOOSE OF btn DO PRESELECT EACH dba.acct:\n    FIND FIRST acct.\nEND.\n";
    assert_eq!(reads(trigger), ["dba.acct"]);
}

#[test]
fn a_database_trigger_opens_its_table() {
    let procedure = "TRIGGER PROCEDURE FOR WRITE OF dbb.acct.\nFIND FIRST acct.\n";
    assert_eq!(reads(procedure), ["dbb.acct"]);
    let session = "ON CREATE OF dbb.acct DO:\n    FIND FIRST acct.\nEND.\n";
    assert_eq!(reads(session), ["dbb.acct"]);
}

#[test]
fn a_can_find_reads_the_table_of_the_name() {
    let source = "IF CAN-FIND(FIRST dbb.acct) THEN MESSAGE 1.\n";
    assert_eq!(reads(source), ["dbb.acct"]);
    let bound = "FIND FIRST dbb.acct.\nIF CAN-FIND(FIRST acct) THEN MESSAGE 1.\n";
    assert_eq!(reads(bound), ["dbb.acct", "dbb.acct"]);
}

#[test]
fn a_defined_buffer_is_for_the_table_of_the_name() {
    let source = "DEFINE BUFFER b FOR dbb.acct.\nFIND FIRST b.\n";
    assert_eq!(reads(source), ["dbb.acct"]);
    let bound = "FIND FIRST dbb.acct.\nDEFINE BUFFER b FOR acct.\nFIND FIRST b.\n";
    assert_eq!(reads(bound), ["dbb.acct", "dbb.acct"]);
}

#[test]
fn the_text_the_parser_drops_is_read() {
    for source in [
        "IF CAN-FIND(FIRST dba.p OF dbb.acct) THEN MESSAGE 1.\n",
        "DO PRESELECT EACH dba.acct WHERE dba.acct.ka > 0:\n    FIND FIRST dbb.acct.\nEND.\n",
        "DEFINE VARIABLE v AS INTEGER.\nIF CAN-FIND(FIRST dba.p OF dbb.acct) THEN UPDATE v WITH FRAME f EDITING: READKEY. END.\n",
    ] {
        let tokens = oxabl_lexer::tokenize(source);
        let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
        assert!(!program.dropped_ranges.is_empty(), "{source}");
        // A debug build asserts that each dropped range is read once.
        scopes(source);
    }
}

#[test]
fn a_statement_with_too_many_operands_makes_the_file_unknown() {
    let names = "dbb.acct.kb ".repeat(oxabl_schema::OPERANDS_MAX + 1);
    let source =
        format!("FIND FIRST dbb.acct.\nDISPLAY 1 WITH FRAME f {names}.\nFIND FIRST acct.\n");
    let scopes = scopes(&source);
    let at = |reason| scopes.unknown().iter().any(|u| u.reason == reason);
    assert!(at(UnknownReason::UnplacedTable), "{:?}", scopes.unknown());
    let last = scopes.reads().last().expect("a read").table.clone();
    assert_eq!(table(&last), "not known Binding");
}

#[test]
fn a_header_parameter_binds_in_the_unit_of_its_member() {
    for (open, close) in [
        ("METHOD PUBLIC VOID m", "METHOD"),
        ("CONSTRUCTOR c", "CONSTRUCTOR"),
    ] {
        let header = format!(
            "CLASS c:\n{open}(BUFFER b FOR dbb.acct):\nFIND FIRST acct.\nEND {close}.\nEND CLASS.\n"
        );
        let body = format!(
            "CLASS c:\n{open}():\nDEFINE PARAMETER BUFFER b FOR dbb.acct.\nFIND FIRST acct.\nEND {close}.\nEND CLASS.\n"
        );
        // MB41: no run decided the parameter in a routine of a class.
        assert_eq!(reads(&header), ["not known Binding"], "{header}");
        assert_eq!(reads(&body), ["not known Binding"], "{body}");
    }
}

/// The table of each buffer of the file.
fn buffers(schema: &Schema, source: &str) -> Vec<String> {
    let scopes = scopes_in(schema, source);
    scopes.buffers().iter().map(|b| table(&b.table)).collect()
}

#[test]
fn an_unknown_qualifier_in_a_field_position_may_be_an_alias() {
    let held = "DISPLAY zz.acct.\n";
    assert_eq!(buffers(&pair(), held), ["not known UnknownQualifier"]);
    // No database holds `nothing`, but one with no file may.
    let held_nowhere = "DISPLAY zz.nothing.\n";
    assert_eq!(buffers(&pair(), held_nowhere), Vec::<String>::new());
    assert_eq!(
        buffers(&databases(&["audit"]), held_nowhere),
        ["not known UnknownQualifier"]
    );
}

#[test]
fn the_block_of_a_database_event_is_not_a_ui_trigger() {
    let body = "DISPLAY dba.acct.ka.\nFIND FIRST acct.\nEND.\n";
    let ui = format!("ON CHOOSE OF btn DO:\n{body}");
    assert_eq!(reads(&ui), ["dba.acct"]);
    // No run covers a `DISPLAY` in the block of a table event.
    let written = format!("ON WRITE OF dbb.onlyb DO:\n{body}");
    assert_eq!(reads(&written), ["not known Binding"]);
    // MB42: the block of a field event holds the table of the event.
    let held = "ON ASSIGN OF dbb.acct.kb DO:\nFIND FIRST acct.\nEND.\n";
    assert_eq!(reads(held), ["dbb.acct"]);
    // No run covers any statement in the block of a field event.
    let assigned = "ON ASSIGN OF dbb.onlyb.y DO:\nFIND FIRST dba.acct.\nFIND FIRST acct.\nEND.\n";
    assert_eq!(reads(assigned), ["dba.acct", "not known Binding"]);
}

#[test]
fn a_widget_trigger_only_takes_answers_away_from_the_main_block() {
    let source = "CREATE BUTTON hb TRIGGERS:\nON CHOOSE DO:\nFIND FIRST dba.acct.\nEND.\n\
                  END TRIGGERS.\nFIND FIRST acct.\n";
    assert_eq!(reads(source), ["not known Binding"]);
}

/// The table of the last read of `body` in a procedure.
fn in_a_procedure(body: &str) -> String {
    let source = format!("PROCEDURE p:\n{body}\nFIND FIRST acct.\nEND PROCEDURE.\n");
    reads(&source).pop().expect("the last FIND is a read")
}

#[test]
fn the_words_around_a_name_give_its_position() {
    assert_eq!(
        in_a_procedure("IF AVAILABLE dba.acct THEN MESSAGE 1."),
        "dba.acct"
    );
    assert_eq!(in_a_procedure("RUN x (dba.acct.ka)."), "dba.acct");
    assert_eq!(in_a_procedure("RUN x (BUFFER dba.acct)."), "dba.acct");
}

#[test]
fn a_record_function_and_a_buffer_argument_bind_in_the_main_block() {
    for statement in [
        "IF AVAILABLE dbb.acct THEN MESSAGE 1.",
        "RUN x (BUFFER dbb.acct).",
    ] {
        let source = format!("{statement}\nFIND FIRST acct.\n");
        assert_eq!(reads(&source), ["dbb.acct"], "{statement}");
    }
}

#[test]
fn a_block_that_scopes_ends_the_binding() {
    for block in ["REPEAT:", "FOR EACH dba.onlya:"] {
        let source = format!("{block}\nFIND FIRST dbb.acct.\nEND.\nFIND FIRST acct.\n");
        let last = reads(&source).pop().expect("a read");
        assert_eq!(last, "ambiguous 2", "{block}");
    }
    // MB50: a `DO FOR` around the two is told apart from a `FOR`.
    let inner = "FOR EACH dba.acct:\nEND.\nDISPLAY dba.acct.ka.\nEND.\n\
                 FIND FIRST dbb.acct.\nFIND FIRST acct.\n";
    let in_for = reads(&format!("FOR EACH dba.onlya:\n{inner}")).pop();
    let in_do_for = reads(&format!("DO FOR dba.onlya:\n{inner}")).pop();
    assert_eq!(in_for.as_deref(), Some("dbb.acct"));
    assert_eq!(in_do_for.as_deref(), Some("ambiguous 2"));
}

#[test]
fn can_find_takes_no_answer_away() {
    let source = "IF CAN-FIND(FIRST zz.acct) THEN MESSAGE 1.\nFIND FIRST acct.\n";
    assert_eq!(reads(source), ["not known UnknownQualifier", "ambiguous 2"]);
}

#[test]
fn an_operand_that_no_reference_takes_still_counts() {
    // No buffer use comes from the table of a `DEFINE QUERY`.
    assert_eq!(in_a_procedure("DEFINE QUERY q FOR dbb.acct."), "dbb.acct");
    // The parser drops the `OF` operand of `CAN-FIND`.
    let body = "IF CAN-FIND(FIRST dba.p OF dbb.acct) THEN MESSAGE 1.";
    assert_eq!(in_a_procedure(body), "not known Binding");
}

#[test]
fn a_branch_that_may_not_compile_only_takes_answers_away() {
    let source = "&IF DEFINED(x) &THEN\nFIND FIRST dba.acct.\n&ELSE\nFIND FIRST dbb.acct.\n\
                  &ENDIF\nFIND FIRST acct.\n";
    assert_eq!(reads(source).pop().expect("a read"), "not known Binding");
}

#[test]
fn a_trigger_opens_its_table_for_an_abbreviation() {
    for source in [
        "ON WRITE OF dbb.acct DO:\nFIND FIRST acc.\nEND.\n",
        "TRIGGER PROCEDURE FOR WRITE OF dbb.acct.\nFIND FIRST acc.\n",
    ] {
        assert_eq!(reads(source), ["dbb.acct"], "{source}");
    }
}

#[test]
fn a_trigger_inside_a_do_for_of_its_buffer_reaches_nothing() {
    // The compiler refuses the trigger (3508).
    let source = "DO FOR dbb.acct:\nON CHOOSE OF b DO:\nFIND FIRST dbb.acct.\nEND.\nEND.\n\
                  FIND FIRST acct.\n";
    assert_eq!(reads(source), ["dbb.acct", "ambiguous 2"]);
}
