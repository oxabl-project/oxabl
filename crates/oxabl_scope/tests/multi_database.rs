//! The default buffers of a schema of two or more databases
//! (`docs/design/multi-database.md`, "Name resolution" and "The level of a
//! buffer").

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_schema::{DatabaseFile, DatabaseFiles, DatabaseId, Schema, SchemaLoader, Spelling};
use oxabl_scope::{
    FileScopes, Inherited, InheritedKind, InheritedRecord, InheritedTable, Lock, LockMode,
    ReadKind, ScopeOptions, Table, UnknownReason, listing,
};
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
        ("customer", &["num"]),
        ("p", &["c"]),
        ("q", &["c"]),
    ]);
    let dbb = df(&[("acct", &["k", "kb"]), ("onlyb", &["y"])]);
    loaded(dba, dbb, no_file)
}

fn loaded(dba: String, dbb: String, no_file: &[&str]) -> Schema {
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
fn a_database_with_no_file_leaves_open_only_the_names_it_could_hold() {
    let schema = databases(&["audit"]);
    let held = |source: &str| {
        let mut buffers = scopes_in(&schema, source).buffers().to_vec();
        assert_eq!(buffers.len(), 1, "{source}");
        buffers.pop().expect("one buffer").table
    };
    assert_eq!(
        table(&held("FIND FIRST audit.acct.\n")),
        "not known NoFileQualifier"
    );
    // An exact name of one known database is that table or no compile.
    let exact = held("FIND FIRST onlya.\n");
    assert_eq!(table(&exact), "dba.onlya");
    assert!(matches!(exact, Table::Database { no_file: true, .. }));
    let abbreviated = held("FIND FIRST cust.\n");
    assert_eq!(table(&abbreviated), "not known NoFile");
    let Table::NotKnown { candidates, .. } = abbreviated else {
        unreachable!("not known, by the line above");
    };
    let names: Vec<_> = candidates
        .iter()
        .map(|&id| schema.qualified_name(id).to_owned())
        .collect();
    assert_eq!(names, ["dba.customer"]);
}

#[test]
fn a_database_with_no_file_can_take_an_abbreviation_from_a_binding() {
    let schema = databases(&["audit"]);
    let second = |source: &str| {
        let buffers = scopes_in(&schema, source).reads().to_vec();
        assert_eq!(buffers.len(), 2, "{source}");
        buffers[1].table.clone()
    };
    // MB25: a table `cust` of `audit` would win over the bound `customer`.
    let abbreviated = second("FIND FIRST dba.customer.\nFIND FIRST cust.\n");
    assert_eq!(table(&abbreviated), "not known NoFile");
    // The exact name keeps the bound table, which is that one or no compile.
    let exact = second("FIND FIRST dba.onlya.\nFIND FIRST onlya.\n");
    assert_eq!(table(&exact), "dba.onlya");
    let two = second("FIND FIRST dbb.acct.\nFIND FIRST acct.\n");
    assert_eq!(table(&two), "dbb.acct");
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

/// The buffer and table of each field use that the source writes as `written`.
fn fields(source: &str, written: &str) -> Vec<String> {
    let scopes = scopes(source);
    let uses = scopes
        .references()
        .iter()
        .filter(|r| r.field && &source[r.at.start as usize..r.at.end as usize] == written);
    uses.map(|r| {
        let buffer = scopes.buffer(r.buffer);
        format!("{} {}", buffer.name, table(&buffer.table))
    })
    .collect()
}

#[test]
fn a_field_search_reads_the_table_of_each_database() {
    let source = "FIND FIRST dbb.acct.\nFIND FIRST onlya.\nDISPLAY kb x ka.\n";
    assert_eq!(fields(source, "kb"), ["acct dbb.acct"]);
    assert_eq!(fields(source, "x"), ["onlya dba.onlya"]);
    // Only `dba.acct` has `ka`, and the file names no buffer of it.
    assert_eq!(fields(source, "ka"), Vec::<String>::new());
    assert!(
        scopes(source)
            .buffers()
            .iter()
            .all(|b| b.unknown.is_empty())
    );
}

#[test]
fn a_temp_table_like_a_table_of_a_database_has_its_fields() {
    for define in [
        "DEFINE TEMP-TABLE tt LIKE dbb.acct.\n",
        "DEFINE WORK-TABLE tt LIKE dbb.acct.\n",
        // MB12: `LIKE` skips a `DEFINE BUFFER` name.
        "DEFINE BUFFER onlyb FOR dbb.acct.\nDEFINE TEMP-TABLE tt LIKE onlyb.\n",
    ] {
        let source = format!("{define}FIND FIRST tt.\nDISPLAY kb y ka.\n");
        let held = if define.contains("LIKE onlyb") {
            "y"
        } else {
            "kb"
        };
        assert_eq!(fields(&source, held), ["tt temp-table tt"], "{source}");
        assert_eq!(fields(&source, "ka"), Vec::<String>::new(), "{source}");
    }
}

#[test]
fn a_temp_table_like_a_bound_name_is_like_the_bound_table() {
    let source = "FIND FIRST dbb.acct.\nDEFINE TEMP-TABLE tt LIKE acct.\n\
                  FIND FIRST tt.\nDISPLAY kb.\n";
    let scopes = scopes(source);
    let buffer = scopes.buffers().iter().find(|b| b.name == "tt");
    let unknown = &buffer.expect("the temp-table has a buffer").unknown;
    let reasons: Vec<UnknownReason> = unknown.iter().map(|u| u.reason).collect();
    // `kb` is a field of `dbb.acct` and of `tt`, so of neither for sure.
    assert_eq!(reasons, [UnknownReason::AmbiguousField]);
}

#[test]
fn a_temp_table_like_the_table_of_its_own_name_has_its_fields() {
    let source = "DEFINE TEMP-TABLE onlya LIKE onlya.\nFIND FIRST onlya.\nDISPLAY x.\n";
    assert_eq!(fields(source, "x"), ["onlya temp-table onlya"]);
}

#[test]
fn a_can_find_of_a_defined_buffer_reads_its_table() {
    let source = "DEFINE BUFFER b FOR dbb.acct.\nIF CAN-FIND(FIRST b) THEN MESSAGE 1.\n";
    assert_eq!(reads(source), ["dbb.acct"]);
}

#[test]
fn a_field_that_the_table_of_a_can_find_lacks_is_of_an_outer_buffer() {
    for record in ["onlyb", "b"] {
        let source = format!(
            "DEFINE BUFFER b FOR onlyb.\nFIND FIRST dbb.acct.\n\
             IF CAN-FIND(FIRST {record} WHERE kb = 1) THEN MESSAGE 1.\n"
        );
        assert_eq!(fields(&source, "kb"), ["acct dbb.acct"], "{source}");
    }
}

#[test]
fn the_buffer_of_a_can_find_is_not_that_of_the_other_database() {
    let other = "FIND FIRST dbb.acct.\n\
                 IF CAN-FIND(FIRST dba.acct WHERE dba.acct.k = dbb.acct.kb) THEN MESSAGE 1.\n";
    assert_eq!(fields(other, "dbb.acct.kb"), ["acct dbb.acct"]);
    assert_eq!(fields(other, "dba.acct.k"), Vec::<String>::new());
    let own = "IF CAN-FIND(FIRST dbb.acct WHERE dbb.acct.kb = 1) THEN MESSAGE 1.\n";
    assert_eq!(fields(own, "dbb.acct.kb"), Vec::<String>::new());
}

#[test]
fn a_buffer_for_an_inherited_temp_table_is_not_one_for_a_database_table() {
    let source = "DEFINE BUFFER b FOR acct.\nFIND FIRST b.\n";
    let inherited = Inherited {
        records: vec![InheritedRecord {
            name: "acct".to_owned(),
            kind: InheritedKind::TempTable,
            table: InheritedTable::TempTable("acct".to_owned()),
        }],
        opaque: false,
    };
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    let options = ScopeOptions {
        dropped: Some(&program.dropped_ranges),
        ..ScopeOptions::default()
    };
    let scopes = oxabl_scope::analyze_tokens_inherited(
        oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
        Some(&pair()),
        &options,
        &inherited,
    );
    let read: Vec<String> = scopes.reads().iter().map(|r| table(&r.table)).collect();
    assert_eq!(read, ["temp-table acct"]);
}

#[test]
fn a_query_reads_the_tables_that_its_definition_names() {
    let source = "FIND FIRST dba.acct.\n\
                  FOR EACH dbb.acct:\n    DEFINE QUERY q FOR acct.\n    GET FIRST q.\nEND.\n";
    assert_eq!(reads(source), ["dba.acct", "dbb.acct", "dbb.acct"]);
}

#[test]
fn a_get_takes_the_lock_of_its_own_table() {
    let source = "DEFINE QUERY q FOR dba.acct, dbb.acct.\n\
                  OPEN QUERY q FOR EACH dba.acct NO-LOCK, EACH dbb.acct EXCLUSIVE-LOCK.\n\
                  GET FIRST q.\n";
    let scopes = scopes(source);
    let gets: Vec<(String, Lock)> = scopes
        .reads()
        .iter()
        .filter(|r| r.kind == ReadKind::Get)
        .map(|r| (table(&r.table), r.lock))
        .collect();
    assert_eq!(
        gets,
        [
            ("dba.acct".to_owned(), Lock::Explicit(LockMode::NoLock)),
            (
                "dbb.acct".to_owned(),
                Lock::Explicit(LockMode::ExclusiveLock)
            ),
        ]
    );
}

#[test]
fn an_abbreviated_use_says_how_to_write_the_full_name() {
    for (source, written, spelling) in [
        ("FIND FIRST dba.acc.\n", "acc", Some(Spelling::Qualified)),
        (
            "FIND FIRST dbb.acct.\nFIND FIRST acc.\n",
            "acc",
            Some(Spelling::Plain),
        ),
        ("FIND FIRST dba.onl.\n", "onl", Some(Spelling::Plain)),
        (
            "DEFINE BUFFER onlya FOR dbb.acct.\nFIND FIRST dba.onl.\n",
            "onl",
            Some(Spelling::Qualified),
        ),
        (
            "DEFINE BUFFER b FOR dba.onl.\n",
            "onl",
            Some(Spelling::Plain),
        ),
        (
            "IF CAN-FIND(FIRST dba.onl) THEN MESSAGE 1.\n",
            "onl",
            Some(Spelling::Plain),
        ),
        ("DISPLAY dba.onl.x.\n", "onl", Some(Spelling::Plain)),
        ("FIND FIRST onlya.\n", "onlya", None),
    ] {
        let at = source.rfind(written).expect("the name is in the source");
        let at = u32::try_from(at).expect("a short source");
        assert_eq!(scopes(source).spelling_at(at), spelling, "{source}");
    }
}

#[test]
fn a_use_of_a_table_that_is_not_known_has_a_buffer() {
    for source in [
        "DEFINE SHARED BUFFER sb FOR xx.acct.\nDISPLAY sb.kb.\n",
        "DISPLAY xx.acct.kb.\n",
        "CREATE xx.acct.\n",
    ] {
        let scopes = scopes(source);
        let tables: Vec<String> = scopes
            .references()
            .iter()
            .map(|r| table(&scopes.buffer(r.buffer).table))
            .collect();
        assert_eq!(tables, ["not known UnknownQualifier"], "{source}");
    }
}

#[test]
fn the_buffers_of_a_database_trigger_are_of_the_table_of_its_target() {
    let source = "ON WRITE OF dba.acct NEW BUFFER nb DO:\n    DISPLAY nb.ka.\nEND.\n";
    assert_eq!(fields(source, "nb.ka"), ["nb dba.acct"]);
}

#[test]
fn two_buffers_of_an_exact_name_stay_ambiguous_beside_a_database_with_no_file() {
    let last = |schema: &Schema, written: &str| {
        let source = format!("FIND FIRST dba.acct.\nFIND FIRST dbb.acct.\nFIND FIRST {written}.\n");
        let scopes = scopes_in(schema, &source);
        table(&scopes.reads().last().expect("a read").table)
    };
    let audit = databases(&["audit"]);
    assert_eq!(last(&audit, "acct"), "ambiguous 2");
    // The database with no file may hold the name of an abbreviation.
    assert_eq!(last(&audit, "acc"), "not known NoFile");
    assert_eq!(last(&pair(), "acc"), "ambiguous 2");
}

#[test]
fn the_includer_may_hide_the_full_name_in_a_routine_of_an_include() {
    let source = "PROCEDURE p:\n    FIND FIRST dba.onl.\nEND.\n";
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    let at = u32::try_from(source.find("onl").expect("the name")).expect("a short source");
    for (fragment, expected) in [(false, Spelling::Plain), (true, Spelling::Qualified)] {
        let options = ScopeOptions {
            dropped: Some(&program.dropped_ranges),
            fragment,
            ..ScopeOptions::default()
        };
        let scopes = oxabl_scope::analyze_tokens(
            oxabl_flow::FileInput::new(program.statements, &program.pools, source, &tokens),
            Some(&pair()),
            &options,
        );
        assert_eq!(
            scopes.spelling_at(at),
            Some(expected),
            "fragment {fragment}"
        );
    }
}

/// The table of the buffer that the last `item` of `source` uses.
fn last_item(source: &str) -> String {
    let dba = df(&[
        ("item", &["i"]),
        ("orderline", &["n", "item"]),
        ("shipline", &["item"]),
    ]);
    let schema = loaded(dba, df(&[("item", &["j"])]), &[]);
    let scopes = scopes_in(&schema, source);
    let at = source.rfind("item").unwrap();
    let at = u32::try_from(at).unwrap();
    let reference = scopes.references().iter().rfind(|r| r.at.start == at);
    let read = scopes.reads().iter().rfind(|r| r.at.start == at);
    match (reference, read) {
        (Some(r), _) => table(&scopes.buffers()[r.buffer.index()].table),
        (None, Some(read)) => table(&read.table),
        (None, None) => "-".to_owned(),
    }
}

#[test]
fn a_bare_name_of_two_tables_is_the_field_of_a_record_in_scope() {
    let found = "FIND FIRST orderline NO-ERROR.\n";
    let field = ["DISPLAY item.", "ASSIGN item = 1.", "EXPORT item."];
    for statement in field {
        let source = format!("{found}{statement}\n");
        assert_eq!(last_item(&source), "dba.orderline", "{source}");
    }
    let by = "FOR EACH orderline BREAK BY item: END.\n";
    assert_eq!(last_item(by), "dba.orderline", "{by}");
    let choose = format!("{found}CHOOSE FIELD item.\n");
    assert!(!last_item(&choose).starts_with("ambiguous"), "{choose}");
    assert_eq!(last_item("DISPLAY item.\n"), "ambiguous 2");
    let record = format!("{found}MESSAGE AVAILABLE item.\n");
    assert_eq!(last_item(&record), "ambiguous 2");
}

/// The listing names each buffer of a database table with its database, so the
/// two default buffers of one table name stay apart. The listing is the
/// compiler's on 12.8.9.
/// A reserved word names no table (OpenEdge refuses such a name), so the action
/// of an `UNDO` is no abbreviation of `leave-rate`.
#[test]
fn a_reserved_word_abbreviates_no_table() {
    let dba = df(&[("leave-rate", &["x"]), ("nextday", &["x"])]);
    let dbb = df(&[("returned", &["y"]), ("nexts", &["y"])]);
    let schema = loaded(dba, dbb, &[]);
    for action in ["LEAVE", "NEXT", "RETURN", "RETRY"] {
        let scopes = scopes_in(&schema, &format!("DO ON ERROR UNDO, {action}: END."));
        assert_eq!(
            scopes.buffers().len(),
            0,
            "{action}: {:?}",
            scopes.buffers()
        );
        assert_eq!(scopes.references().len(), 0, "{action}");
    }
}

#[test]
fn the_listing_oracle_tells_the_databases_apart() {
    let source = "DEFINE BUFFER b FOR dbb.acct.\nFOR EACH dba.acct NO-LOCK, EACH dbb.acct NO-LOCK:\n  FIND FIRST b NO-ERROR.\n  DISPLAY dba.acct.k dbb.acct.k b.k.\nEND.\n";
    let compiler = "\
     File Name       Line Blk. Type   Tran            Blk. Label            
-------------------- ---- ----------- ---- --------------------------------
a.p                     0 Procedure   No                                    
a.p                     2 For         No                                    
    Buffers: dbb.b
             dbb.acct
             dba.acct
    Frames:  Unnamed
";
    let scopes = scopes(source);
    let model = listing::model_blocks(
        &scopes,
        |span| {
            let line = source[..span.start as usize].matches('\n').count() as u32 + 1;
            Some(("a.p".to_string(), line))
        },
        "a.p",
    );
    let agree = listing::compare(&listing::parse(compiler), &model);
    assert_eq!(agree.disagreements, []);
    assert_eq!(agree.buffers_agree, 2);

    let other = compiler.replace("dba.acct", "dbb.acct");
    let differ = listing::compare(&listing::parse(&other), &model);
    assert_eq!(differ.disagreements.len(), 1);
}
