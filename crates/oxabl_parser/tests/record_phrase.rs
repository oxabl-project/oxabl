//! The options of a record phrase, as the OpenEdge 12.8 compiler reads them:
//! `NO-PREFETCH` in every statement that takes a record phrase, one lock at
//! most, and the exact syntax of `GET`. Each accepted form parses clean and
//! each refused form gives a parse error.

use oxabl_ast::{ExpressionKind, FindType, LockType, StatementKind};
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
