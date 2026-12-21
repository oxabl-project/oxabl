//! The options of a record phrase, as the OpenEdge 12.8 compiler reads them:
//! `NO-PREFETCH` in every statement that takes a record phrase, one lock at
//! most, and the exact syntax of `GET`. Each accepted form parses clean and
//! each refused form gives a parse error.

use oxabl_ast::{ExpressionKind, FindType, LockType, OnKind, Statement, StatementKind, StmtList};
use oxabl_parser::{Program, try_parse};

fn parse(source: &str) -> Program {
    match try_parse(source) {
        Ok(program) => program,
        Err(err) => panic!("the parser must not panic: {err:?}"),
    }
}

#[track_caller]
fn assert_clean(source: &str) -> Program {
    let program = parse(source);
    assert!(
        program.errors.is_empty(),
        "{source}: unexpected parse errors: {:?}",
        program.errors
    );
    program
}

#[track_caller]
fn assert_refused(source: &str) {
    let errors = parse(source).errors;
    assert!(!errors.is_empty(), "{source}: expected a parse error");
}

#[track_caller]
fn assert_second_lock(source: &str) {
    let errors = parse(source).errors;
    assert!(
        errors.iter().any(|e| e.message.contains("takes one lock")),
        "{source}: expected the second-lock error, got {errors:?}"
    );
}

#[test]
fn no_prefetch_parses_in_every_record_phrase() {
    for source in [
        "DO PRESELECT EACH Order NO-PREFETCH: END.",
        "REPEAT PRESELECT EACH Order NO-LOCK NO-PREFETCH: LEAVE. END.",
        "DO PRESELECT EACH Order NO-PREFETCH NO-LOCK WHERE Order.OrderNum > 1 USE-INDEX OrderNum: END.",
        "REPEAT PRESELECT EACH Order WHERE Order.OrderNum > 1 NO-LOCK NO-PREFETCH, EACH Line NO-PREFETCH: LEAVE. END.",
        "x = INTEGER(CAN-FIND(FIRST Order NO-PREFETCH)).",
        "x = INTEGER(CAN-FIND(FIRST Order NO-LOCK NO-PREFETCH)).",
        "x = INTEGER(CAN-FIND(FIRST Order NO-PREFETCH NO-LOCK WHERE Order.OrderNum = 1)).",
        "x = INTEGER(CAN-FIND(FIRST Order WHERE Order.OrderNum = 1 NO-LOCK NO-PREFETCH USE-INDEX OrderNum)).",
        "FOR EACH Order NO-PREFETCH: END.",
        "FOR EACH Order NO-LOCK NO-PREFETCH: END.",
        "FOR EACH Order NO-PREFETCH NO-LOCK: END.",
        "FOR EACH Order WHERE Order.OrderNum = 1 NO-PREFETCH: END.",
        "FOR EACH Order WHERE Order.OrderNum = 1 NO-LOCK NO-PREFETCH: END.",
        "FOR EACH Order NO-PREFETCH WHERE Order.OrderNum = 1 NO-LOCK: END.",
        "FOR EACH Order USE-INDEX OrderNum NO-PREFETCH: END.",
        "FOR EACH Order NO-PREFETCH USE-INDEX OrderNum NO-LOCK: END.",
        "FOR FIRST Order NO-PREFETCH: END.",
        "FOR EACH Order NO-LOCK, EACH Line NO-LOCK NO-PREFETCH: END.",
        "OPEN QUERY qo FOR EACH Order NO-PREFETCH.",
        "OPEN QUERY qo FOR EACH Order NO-LOCK NO-PREFETCH.",
        "OPEN QUERY qo PRESELECT EACH Order NO-PREFETCH NO-LOCK.",
        "FIND FIRST Order NO-LOCK NO-PREFETCH.",
    ] {
        assert_clean(source);
    }
}

#[test]
fn a_plain_preselect_header_parses() {
    for source in [
        "DO PRESELECT EACH Order NO-LOCK: END.",
        "DO PRESELECT EACH Order NO-LOCK WHERE Order.OrderNum > 1 BY Order.OrderNum: END.",
        "DO PRESELECT FIRST Order: END.",
        "REPEAT PRESELECT EACH Order EXCLUSIVE-LOCK: LEAVE. END.",
        "DO TRANSACTION PRESELECT EACH Order EXCLUSIVE-LOCK: END.",
    ] {
        assert_clean(source);
    }
}

#[test]
fn no_prefetch_keeps_the_lock_it_is_written_with() {
    let program = assert_clean("FOR EACH Order NO-PREFETCH EXCLUSIVE-LOCK: END.");
    let stmt = program.stmt_iter(program.statements).next().unwrap();
    let StatementKind::ForEach {
        lock_type,
        where_clause,
        ..
    } = &stmt.kind
    else {
        panic!("expected ForEach, got {:?}", stmt.kind);
    };
    assert_eq!(*lock_type, LockType::ExclusiveLock);
    assert!(where_clause.is_none(), "NO-PREFETCH is no WHERE clause");

    let program = assert_clean("x = INTEGER(CAN-FIND(FIRST Order NO-PREFETCH NO-LOCK)).");
    let stmt = program.stmt_iter(program.statements).next().unwrap();
    let StatementKind::Assignment { value, .. } = &stmt.kind else {
        panic!("expected an assignment, got {:?}", stmt.kind);
    };
    let ExpressionKind::FunctionCall { arguments, .. } = &program.expr(*value).kind else {
        panic!("expected INTEGER(...), got {:?}", program.expr(*value).kind);
    };
    let first = program.expr(program.exprs(*arguments)[0]);
    let ExpressionKind::CanFind {
        find_type,
        lock_type,
        ..
    } = &first.kind
    else {
        panic!("expected CAN-FIND, got {:?}", first.kind);
    };
    assert_eq!(
        (*find_type, *lock_type),
        (FindType::First, LockType::NoLock)
    );
}

#[test]
fn a_second_lock_in_one_record_phrase_is_refused() {
    for source in [
        "FIND FIRST Order NO-LOCK NO-LOCK NO-ERROR.",
        "FIND FIRST Order NO-LOCK EXCLUSIVE-LOCK NO-ERROR.",
        "FIND FIRST Order NO-LOCK WHERE Order.OrderNum = 1 NO-LOCK.",
        "FIND FIRST Order NO-LOCK USE-INDEX OrderNum SHARE-LOCK.",
        "FOR EACH Order NO-LOCK NO-LOCK: END.",
        "FOR EACH Order NO-LOCK SHARE-LOCK: END.",
        "FOR EACH Order SHARE-LOCK SHARE-LOCK: END.",
        "FOR EACH Order NO-LOCK WHERE Order.OrderNum = 1 NO-LOCK: END.",
        "FOR EACH Order NO-LOCK USE-INDEX OrderNum NO-LOCK: END.",
        "FOR EACH Order NO-LOCK, EACH Line NO-LOCK EXCLUSIVE-LOCK: END.",
        "FOR FIRST Order NO-LOCK NO-LOCK: END.",
        "OPEN QUERY qo FOR EACH Order NO-LOCK NO-LOCK.",
        "OPEN QUERY qo FOR EACH Order NO-LOCK WHERE Order.OrderNum = 1 NO-LOCK.",
        "OPEN QUERY qo FOR EACH Order NO-LOCK, EACH Line NO-LOCK SHARE-LOCK.",
        "OPEN QUERY qo PRESELECT EACH Order NO-LOCK EXCLUSIVE-LOCK.",
        "GET FIRST qo NO-LOCK NO-LOCK.",
        "GET NEXT qo NO-LOCK EXCLUSIVE-LOCK.",
        "x = INTEGER(CAN-FIND(FIRST Order NO-LOCK NO-LOCK)).",
        "x = INTEGER(CAN-FIND(FIRST Order NO-LOCK WHERE Order.OrderNum = 1 SHARE-LOCK)).",
        "DO PRESELECT EACH Order NO-LOCK NO-LOCK: END.",
        "REPEAT PRESELECT EACH Order NO-LOCK EXCLUSIVE-LOCK: LEAVE. END.",
        "DO PRESELECT EACH Order NO-LOCK WHERE Order.OrderNum = 1 NO-LOCK: END.",
    ] {
        assert_second_lock(source);
    }
}

#[test]
fn one_lock_for_each_table_of_a_join_parses() {
    for source in [
        "FOR EACH Order NO-LOCK, EACH Line NO-LOCK: END.",
        "FOR EACH Order NO-LOCK, EACH Line EXCLUSIVE-LOCK WHERE Line.OrderNum = Order.OrderNum: END.",
        "OPEN QUERY qo FOR EACH Order NO-LOCK, EACH Line NO-LOCK WHERE Line.OrderNum = Order.OrderNum.",
        "OPEN QUERY qo FOR EACH Order WHERE CAN-FIND(FIRST Line NO-LOCK WHERE Line.OrderNum = Order.OrderNum) NO-LOCK.",
        "REPEAT PRESELECT EACH Order NO-LOCK, EACH Line NO-LOCK: LEAVE. END.",
        "DO PRESELECT EACH Order NO-LOCK, EACH Line NO-LOCK: END.",
        "OPEN QUERY qo FOR EACH Order NO-LOCK, EACH Line EXCLUSIVE-LOCK WHERE Line.OrderNum = Order.OrderNum.",
        "FIND FIRST Order WHERE CAN-FIND(FIRST Line NO-LOCK) NO-LOCK.",
    ] {
        assert_clean(source);
    }
}

#[test]
fn get_takes_its_own_options_only() {
    for source in [
        "GET FIRST qo.",
        "GET NEXT qo NO-LOCK.",
        "GET PREV qo SHARE-LOCK.",
        "GET LAST qo EXCLUSIVE-LOCK.",
        "GET CURRENT qo EXCLUSIVE-LOCK NO-WAIT.",
        "GET CURRENT qo NO-WAIT.",
        "GET FIRST qo NO-WAIT NO-LOCK.",
        "GET FIRST qo NO-LOCK",
        "GET FIRST hQuery NO-LOCK.",
    ] {
        assert_clean(source);
    }
}

#[test]
fn get_refuses_what_its_syntax_does_not_hold() {
    for source in [
        "GET FIRST qo NO-PREFETCH.",
        "GET NEXT qo NO-LOCK NO-PREFETCH.",
        "GET FIRST qo GARBAGE WORDS HERE.",
        "GET FIRST qo NO-LOCK GARBAGE.",
        "GET FIRST qo NO-LOCK NO-ERROR.",
        "GET FIRST qo WHERE x = 1.",
        "GET FIRST qo USE-INDEX i.",
        "GET CURRENT qo EXCLUSIVE-LOCK NO-WAIT NO-WAIT.",
    ] {
        assert_refused(source);
    }
}

#[test]
fn a_refused_get_does_not_stop_the_statements_after_it() {
    let program = parse("GET FIRST qo NO-PREFETCH.\nx = 1.\n");
    assert!(!program.errors.is_empty());
    assert!(
        program
            .stmt_iter(program.statements)
            .any(|s| matches!(s.kind, StatementKind::Assignment { .. })),
        "the statement after the refused GET must still parse"
    );
}

fn top(program: &Program) -> Vec<&Statement> {
    program.stmt_iter(program.statements).collect()
}

/// The text of each statement of a block body.
fn body<'s>(program: &Program, source: &'s str, list: StmtList) -> Vec<&'s str> {
    program
        .stmt_iter(list)
        .map(|s| &source[s.span.start as usize..s.span.end as usize])
        .collect()
}

#[test]
fn a_qualified_table_of_a_join_stays_in_the_header() {
    let source = "FOR EACH dba.acct NO-LOCK, EACH dbb.acct NO-LOCK: DISPLAY 1. END.";
    let program = assert_clean(source);
    let [stmt] = top(&program)[..] else {
        panic!("one statement: {:?}", top(&program));
    };
    let StatementKind::ForEach { body: list, .. } = &stmt.kind else {
        panic!("a FOR EACH: {stmt:?}");
    };
    assert_eq!(body(&program, source, *list), ["DISPLAY 1."]);
    let tail = stmt
        .skipped_tail
        .as_ref()
        .expect("the join is skipped text");
    assert!(
        source[tail.span.start as usize..tail.span.end as usize].contains("dbb.acct NO-LOCK"),
        "{tail:?}"
    );
}

#[test]
fn a_qualified_table_of_a_preselect_stays_in_the_header() {
    for (source, expected) in [
        (
            "DO PRESELECT EACH dba.acct NO-LOCK: DISPLAY 1. END.",
            "DISPLAY 1.",
        ),
        ("REPEAT PRESELECT EACH dba.acct: LEAVE. END.", "LEAVE."),
        (
            "REPEAT PRESELECT EACH dba.acct, EACH dbb.acct OF dba.acct: LEAVE. END.",
            "LEAVE.",
        ),
    ] {
        let program = assert_clean(source);
        let [stmt] = top(&program)[..] else {
            panic!("{source}: one statement: {:?}", top(&program));
        };
        let (StatementKind::Do { body: list, .. } | StatementKind::Repeat { body: list, .. }) =
            &stmt.kind
        else {
            panic!("{source}: a block: {stmt:?}");
        };
        assert_eq!(body(&program, source, *list), [expected], "{source}");
    }
}

#[test]
fn the_of_table_of_a_find_is_kept_whole() {
    for (source, expected) in [
        ("FIND FIRST dba.q OF dba.p NO-ERROR.", "dba.p"),
        ("FIND FIRST q OF p NO-ERROR.", "p"),
    ] {
        let program = assert_clean(source);
        let [stmt] = top(&program)[..] else {
            panic!("{source}: one statement: {:?}", top(&program));
        };
        let StatementKind::Find { of, no_error, .. } = &stmt.kind else {
            panic!("{source}: a FIND: {stmt:?}");
        };
        let of = of.expect("the OF table");
        assert_eq!(program.ident(of), expected, "{source}");
        assert_eq!(
            &source[of.span.start as usize..of.span.end as usize],
            expected
        );
        assert!(no_error, "{source}");
    }
}

#[test]
fn the_of_table_of_a_for_each_is_kept_whole() {
    for (source, expected) in [
        ("FOR EACH dba.q OF dba.p: END.", "dba.p"),
        ("FOR EACH dba.q NO-LOCK, EACH dba.r OF dba.q: END.", ""),
        ("FOR EACH q OF p: END.", "p"),
    ] {
        let program = assert_clean(source);
        let [stmt] = top(&program)[..] else {
            panic!("{source}: one statement: {:?}", top(&program));
        };
        let StatementKind::ForEach {
            of_relation,
            body: list,
            ..
        } = &stmt.kind
        else {
            panic!("{source}: a FOR EACH: {stmt:?}");
        };
        assert_eq!(body(&program, source, *list), [""; 0], "{source}");
        assert_eq!(
            of_relation.map_or("", |of| program.ident(of)),
            expected,
            "{source}"
        );
    }
}

#[test]
fn a_qualified_buffer_of_a_data_source_is_kept_whole() {
    for (source, expected) in [
        ("DEFINE DATA-SOURCE ds FOR dba.acct.", &["dba.acct"][..]),
        (
            "DEFINE DATA-SOURCE ds FOR dba.acct KEYS (ka), dbb.acct.",
            &["dba.acct", "dbb.acct"],
        ),
        ("DEFINE DATA-SOURCE ds FOR acct.", &["acct"]),
    ] {
        let program = assert_clean(source);
        let [stmt] = top(&program)[..] else {
            panic!("{source}: one statement: {:?}", top(&program));
        };
        let StatementKind::DefineDataSource { source_buffers, .. } = &stmt.kind else {
            panic!("{source}: a DATA-SOURCE: {stmt:?}");
        };
        let names: Vec<&str> = source_buffers
            .iter()
            .map(|b| program.ident(b.name))
            .collect();
        assert_eq!(names, expected, "{source}");
    }
}

#[test]
fn the_field_of_a_field_event_is_read_with_its_database() {
    for (source, expected) in [
        ("ON ASSIGN OF dba.acct.ka DO: END.", "dba.acct.ka"),
        ("ON ASSIGN OF acct.ka DO: END.", "acct.ka"),
        ("ON WRITE OF dba.acct DO: END.", "dba.acct"),
        ("ON WRITE OF acct DO: END.", "acct"),
        (
            "TRIGGER PROCEDURE FOR ASSIGN OF dba.acct.ka.",
            "dba.acct.ka",
        ),
        ("TRIGGER PROCEDURE FOR ASSIGN OF acct.ka.", "acct.ka"),
        ("TRIGGER PROCEDURE FOR WRITE OF dba.acct.", "dba.acct"),
    ] {
        let program = assert_clean(source);
        let [stmt] = top(&program)[..] else {
            panic!("{source}: one statement: {:?}", top(&program));
        };
        let target = match &stmt.kind {
            StatementKind::On {
                kind: OnKind::DbEvent { target, .. },
            } => *target,
            StatementKind::TriggerProcedure(def) => def.target,
            other => panic!("{source}: a trigger: {other:?}"),
        };
        assert_eq!(program.ident(target), expected, "{source}");
    }
}

/// The period that ends a statement is not read as the field separator.
#[test]
fn a_trigger_target_stops_before_the_next_statement_of_its_line() {
    let source = "TRIGGER PROCEDURE FOR ASSIGN OF acct.ka. x = 1.";
    let program = assert_clean(source);
    assert_eq!(top(&program).len(), 2, "{source}");
}
