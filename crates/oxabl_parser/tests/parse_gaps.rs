//! Constructs the OpenEdge compiler accepts that the parser must also accept
//! without recovering. Each gap has a positive fixture parsed end to end and a
//! negative one that must stay an error, so a fix cannot become a blanket skip.

use std::path::PathBuf;

use oxabl_ast::{
    ExpressionKind, FindType, LockType, Statement, StatementKind, StmtList, TempTableDef,
};
use oxabl_common::FileId;
use oxabl_parser::{Program, try_parse};
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::{FileSystem, InMemoryFileSystem};

/// The statements of `list`, in source order.
fn stmts(program: &Program, list: StmtList) -> Vec<&Statement> {
    program.stmt_iter(list).collect()
}

fn parse(source: &str) -> Program {
    match try_parse(source) {
        Ok(program) => program,
        Err(err) => panic!("the parser must not panic: {err:?}"),
    }
}

#[track_caller]
fn parse_clean(source: &str) -> Program {
    let program = parse(source);
    assert!(
        program.errors.is_empty(),
        "unexpected parse errors: {:?}",
        program.errors
    );
    program
}

#[track_caller]
fn assert_errors(source: &str) {
    assert!(
        !parse(source).errors.is_empty(),
        "expected a parse error for {source:?}"
    );
}

/// The arguments of the single `name = FUNC(...)` assignment in `source`.
#[track_caller]
fn call_arguments(program: &Program) -> (&str, Vec<&ExpressionKind>) {
    let top = stmts(program, program.statements);
    let [stmt] = top.as_slice() else {
        panic!("expected one statement, got {}", program.statements.len());
    };
    let StatementKind::Assignment { value, .. } = &stmt.kind else {
        panic!("expected an assignment, got {:?}", stmt.kind);
    };
    let value_expr = program.expr(*value);
    let ExpressionKind::FunctionCall { name, arguments } = &value_expr.kind else {
        panic!("expected a call, got {:?}", value_expr.kind);
    };
    (
        program.ident(*name),
        program
            .exprs(*arguments)
            .iter()
            .map(|a| &program.expr(*a).kind)
            .collect(),
    )
}

#[track_caller]
fn identifier<'a>(program: &'a Program, kind: &ExpressionKind) -> &'a str {
    match kind {
        ExpressionKind::Identifier(id) => program.ident(*id),
        other => panic!("expected an identifier, got {other:?}"),
    }
}

// ---- 1. parameter modes in DYNAMIC-FUNCTION and DYNAMIC-NEW ----------------

#[test]
fn dynamic_function_takes_modes_and_table_arguments() {
    let program = parse_clean(
        "lOk = DYNAMIC-FUNCTION('getNextSteps' IN hLib,
                       INPUT-OUTPUT TABLE ttStep,
                       INPUT iOrder,
                       INPUT FALSE, // a comment
                       OUTPUT DATASET dsX BY-REFERENCE).",
    );
    let (name, args) = call_arguments(&program);
    assert_eq!(name, "DYNAMIC-FUNCTION");
    assert_eq!(args.len(), 6);
    assert_eq!(identifier(&program, args[1]), "hLib");
    assert_eq!(identifier(&program, args[2]), "ttStep");
    assert_eq!(identifier(&program, args[3]), "iOrder");
    assert!(matches!(args[4], ExpressionKind::Literal(_)));
    assert_eq!(identifier(&program, args[5]), "dsX");
}

#[test]
fn dynamic_function_takes_every_argument_form_of_run() {
    let program = parse_clean(
        "x = DYNAMIC-FUNCTION('f', OUTPUT a, TABLE-HANDLE h BIND,
                       DATASET-HANDLE dh BY-VALUE, TABLE t APPEND).",
    );
    let (_, args) = call_arguments(&program);
    let names: Vec<_> = args[1..].iter().map(|a| identifier(&program, a)).collect();
    assert_eq!(names, ["a", "h", "dh", "t"]);
}

#[test]
fn dynamic_new_takes_modes_and_table_arguments() {
    let program =
        parse_clean("oObj = DYNAMIC-NEW 'Cls' (INPUT-OUTPUT TABLE ttStep BY-REFERENCE, OUTPUT b).");
    let (_, args) = call_arguments(&program);
    assert_eq!(args.len(), 3);
    assert_eq!(identifier(&program, args[1]), "ttStep");
    assert_eq!(identifier(&program, args[2]), "b");
}

#[test]
fn other_call_forms_take_modes_and_table_arguments() {
    for source in [
        "x = DYNAMIC-INVOKE(h, 'f', INPUT-OUTPUT TABLE tt, OUTPUT b).",
        "x = SUPER(INPUT-OUTPUT TABLE tt, OUTPUT b).",
        "x = oObj:Method(INPUT-OUTPUT TABLE tt, OUTPUT b, TABLE-HANDLE h).",
        "oObj = NEW Cls(INPUT-OUTPUT TABLE tt, OUTPUT b).",
    ] {
        parse_clean(source);
    }
}

#[test]
fn dynamic_function_rejects_a_mode_without_an_operand() {
    assert_errors("x = DYNAMIC-FUNCTION('f', INPUT).");
    assert_errors("x = DYNAMIC-FUNCTION('f', INPUT-OUTPUT TABLE).");
    assert_errors("x = DYNAMIC-NEW 'Cls' (OUTPUT).");
}

// ---- 2. a stray comma after a statement's period ---------------------------

#[test]
fn a_comma_after_the_terminating_period_is_skipped() {
    let program = parse_clean("RUN x/y.p (INPUT a, INPUT b).,\nMESSAGE 'x'.");
    let kinds: Vec<_> = program.top_level().map(|s| &s.kind).collect();
    assert_eq!(kinds.len(), 2);
    assert!(matches!(kinds[0], StatementKind::Run { .. }));
    assert!(matches!(kinds[1], StatementKind::Message { .. }));
}

#[test]
fn a_comma_after_the_period_inside_a_block_is_skipped() {
    let program = parse_clean("DO:\n  RUN x/y.p.,\n  MESSAGE 'x'.\nEND.");
    let top = stmts(&program, program.statements);
    let [stmt] = top.as_slice() else {
        panic!("expected one DO");
    };
    let StatementKind::Do { body, .. } = &stmt.kind else {
        panic!("expected DO, got {:?}", stmt.kind);
    };
    assert_eq!(body.len(), 2);
}

#[test]
fn commas_stay_an_error_elsewhere() {
    assert_errors("RUN x/y.p.,,\nMESSAGE 'x'.");
    assert_errors(", MESSAGE 'x'.");
    assert_errors("MESSAGE 'x',.");
    assert_errors("RUN x/y.p (INPUT a,, INPUT b).");
    // Only a period-terminated statement may be followed by the stray comma.
    assert_errors("PROCEDURE p: END PROCEDURE, MESSAGE 'x'.");
    assert_errors("DO: END, MESSAGE 'x'.");
}

// ---- 3. IF ... THEN with the block's END right behind ----------------------

fn branch_is_empty(program: &Program, stmt: &Statement) -> bool {
    matches!(
        &stmt.kind,
        StatementKind::If { then_branch, .. }
            if matches!(program.stmt(*then_branch).kind, StatementKind::Empty)
    )
}

#[test]
fn an_empty_then_branch_leaves_the_end_to_the_block() {
    let program = parse_clean(
        "PROCEDURE p:
   DO:
      lOk = sendMail('x', cBody).
      IF NOT lOk THEN
   END.
   MESSAGE 'after'.
END PROCEDURE.
MESSAGE 'top'.",
    );
    let top = stmts(&program, program.statements);
    let [procedure, top] = top.as_slice() else {
        panic!("expected PROCEDURE and MESSAGE");
    };
    assert!(matches!(top.kind, StatementKind::Message { .. }));
    let StatementKind::Procedure { body, .. } = &procedure.kind else {
        panic!("expected PROCEDURE, got {:?}", procedure.kind);
    };
    let inner = stmts(&program, *body);
    let [block, after] = inner.as_slice() else {
        panic!(
            "expected DO and MESSAGE in the procedure, got {}",
            body.len()
        );
    };
    assert!(matches!(after.kind, StatementKind::Message { .. }));
    let StatementKind::Do { body, .. } = &block.kind else {
        panic!("expected DO, got {:?}", block.kind);
    };
    assert_eq!(body.len(), 2);
    assert!(branch_is_empty(&program, stmts(&program, *body)[1]));
}

#[test]
fn an_if_without_a_branch_stays_an_error_unless_a_block_end_follows() {
    assert_errors("IF NOT lOk THEN");
    assert_errors("IF NOT lOk THEN )");
    assert_errors("IF NOT lOk THEN ELSE MESSAGE 'x'.");
}

// ---- 3b. CASE ... WHEN ... THEN with the block's END right behind ---------

fn case_branches(stmt: &Statement) -> &[oxabl_ast::WhenBranch] {
    let StatementKind::Case { when_branches, .. } = &stmt.kind else {
        panic!("expected CASE, got {:?}", stmt.kind);
    };
    when_branches
}

#[test]
fn an_empty_when_branch_leaves_the_end_to_the_enclosing_block() {
    let program = parse_clean(
        "PROCEDURE p1:
  DO:
    CASE s:
      WHEN 'Init' THEN
    END.
  n = TRUE.
END PROCEDURE.
MESSAGE 'top'.",
    );
    let top = stmts(&program, program.statements);
    let [procedure, top] = top.as_slice() else {
        panic!("expected PROCEDURE and MESSAGE");
    };
    assert!(matches!(top.kind, StatementKind::Message { .. }));
    let StatementKind::Procedure { body, .. } = &procedure.kind else {
        panic!("expected PROCEDURE, got {:?}", procedure.kind);
    };
    let inner = stmts(&program, *body);
    let [block, after] = inner.as_slice() else {
        panic!("expected DO and an assignment, got {}", body.len());
    };
    assert!(matches!(after.kind, StatementKind::Assignment { .. }));
    let StatementKind::Do { body, .. } = &block.kind else {
        panic!("expected DO, got {:?}", block.kind);
    };
    let inner = stmts(&program, *body);
    let [case] = inner.as_slice() else {
        panic!("expected only the CASE in the DO, got {}", body.len());
    };
    let branches = case_branches(case);
    assert_eq!(branches.len(), 1);
    assert!(branches[0].body.is_empty());
}

#[test]
fn an_earlier_when_with_a_statement_does_not_change_the_rule() {
    let program = parse_clean(
        "DO:
  CASE s:
    WHEN 'a' THEN x = 1.
    WHEN 'b' OR WHEN 'c' THEN
  END.
y = 2.",
    );
    let top = stmts(&program, program.statements);
    let [block, after] = top.as_slice() else {
        panic!(
            "expected DO and an assignment, got {}",
            program.statements.len()
        );
    };
    assert!(matches!(after.kind, StatementKind::Assignment { .. }));
    let StatementKind::Do { body, .. } = &block.kind else {
        panic!("expected DO, got {:?}", block.kind);
    };
    assert_eq!(body.len(), 1);
    let branches = case_branches(stmts(&program, *body)[0]);
    assert_eq!(branches.len(), 2);
    assert_eq!(branches[0].body.len(), 1);
    assert_eq!(branches[1].values.len(), 2);
    assert!(branches[1].body.is_empty());
}

#[test]
fn a_comment_between_then_and_end_changes_nothing() {
    parse_clean("DO: CASE s: WHEN 'a' THEN /* nothing */ END. END.");
}

#[test]
fn a_filled_or_closed_case_keeps_its_own_end() {
    let program = parse_clean("DO: CASE s: WHEN 'a' THEN x = 1. END. y = 2. END.");
    let top = stmts(&program, program.statements);
    let [block] = top.as_slice() else {
        panic!("expected one DO");
    };
    let StatementKind::Do { body, .. } = &block.kind else {
        panic!("expected DO, got {:?}", block.kind);
    };
    assert_eq!(body.len(), 2);
    parse_clean("DO: CASE s: WHEN 'a' THEN. END CASE. END.");
}

#[test]
fn an_empty_otherwise_leaves_the_end_to_the_enclosing_block() {
    let program = parse_clean(
        "DO:
  CASE s:
    WHEN 'a' THEN x = 1.
    OTHERWISE
  END.
n = TRUE.",
    );
    let top = stmts(&program, program.statements);
    let [block, after] = top.as_slice() else {
        panic!(
            "expected DO and an assignment, got {}",
            program.statements.len()
        );
    };
    assert!(matches!(after.kind, StatementKind::Assignment { .. }));
    let StatementKind::Do { body, .. } = &block.kind else {
        panic!("expected DO, got {:?}", block.kind);
    };
    let inner = stmts(&program, *body);
    let [case] = inner.as_slice() else {
        panic!("expected only the CASE in the DO, got {}", body.len());
    };
    let StatementKind::Case { otherwise, .. } = &case.kind else {
        panic!("expected CASE, got {:?}", case.kind);
    };
    assert!(otherwise.as_ref().is_some_and(|body| body.is_empty()));
    // A filled OTHERWISE keeps its own END.
    parse_clean("DO: CASE s: WHEN 'a' THEN x = 1. OTHERWISE y = 2. END. END.");
    parse_clean("DO: CASE s: OTHERWISE y = 2. END CASE. END.");
}

#[test]
fn the_end_of_an_empty_when_does_not_close_the_case_twice() {
    // The CASE takes no END, so the DO owns the first one and the second is
    // left over at the top level.
    let program = parse("DO: CASE s: WHEN 'a' THEN END. x = 5. END.");
    let top = stmts(&program, program.statements);
    let [block, assign, orphan] = top.as_slice() else {
        panic!(
            "expected DO, assignment and orphan END, got {}",
            program.statements.len()
        );
    };
    assert!(matches!(block.kind, StatementKind::Do { .. }));
    assert!(matches!(assign.kind, StatementKind::Assignment { .. }));
    assert!(matches!(orphan.kind, StatementKind::Empty));
}

#[test]
fn an_empty_when_before_end_stays_an_error_where_the_compiler_refuses() {
    // END CASE has no CASE to close.
    assert_errors("DO: CASE s: WHEN 'a' THEN END CASE. END.");
    assert_errors("CASE s: WHEN 'a' THEN END CASE.");
    // An empty branch cannot run into another WHEN.
    assert_errors("CASE s: WHEN 'a' THEN WHEN 'b' THEN x = 2. END CASE.");
    assert_errors("DO: CASE s: WHEN 'a' THEN WHEN 'b' THEN x = 2. END CASE. END.");
    // An empty branch cannot run into OTHERWISE.
    assert_errors("CASE s: WHEN 'a' THEN OTHERWISE x = 1. END CASE.");
    assert_errors("DO: CASE s: WHEN 'a' THEN OTHERWISE x = 1. END. END.");
    // END CASE after an empty OTHERWISE has no CASE to close either.
    assert_errors("DO: CASE s: OTHERWISE END CASE. END.");
}

// ---- 4. CAN-FIND record-phrase options in any order ------------------------

#[track_caller]
fn can_find(source: &str) -> (FindType, LockType, bool, bool) {
    let program = parse_clean(source);
    let top = stmts(&program, program.statements);
    let [stmt] = top.as_slice() else {
        panic!("expected one statement");
    };
    let StatementKind::If { condition, .. } = &stmt.kind else {
        panic!("expected IF, got {:?}", stmt.kind);
    };
    let cond_expr = program.expr(*condition);
    let ExpressionKind::CanFind {
        find_type,
        where_clause,
        lock_type,
        no_error,
        ..
    } = &cond_expr.kind
    else {
        panic!("expected CAN-FIND, got {:?}", cond_expr.kind);
    };
    (*find_type, *lock_type, where_clause.is_some(), *no_error)
}

#[test]
fn can_find_takes_a_lock_after_use_index() {
    let found = can_find(
        "IF CAN-FIND(FIRST t WHERE t.a EQ 1 AND t.b EQ \"x\":U
                    USE-INDEX idx_ab /* note */
                    NO-LOCK) THEN MESSAGE 'x'.",
    );
    assert_eq!(found, (FindType::First, LockType::NoLock, true, false));
}

#[test]
fn can_find_options_come_in_any_order() {
    for source in [
        "IF CAN-FIND(FIRST t USE-INDEX i NO-LOCK WHERE t.a = 1) THEN MESSAGE 'x'.",
        "IF CAN-FIND(FIRST t NO-LOCK USE-INDEX i WHERE t.a = 1) THEN MESSAGE 'x'.",
        "IF CAN-FIND(FIRST t NO-LOCK WHERE t.a = 1 USE-INDEX i) THEN MESSAGE 'x'.",
        "IF CAN-FIND(FIRST t WHERE t.a = 1 USE-INDEX i NO-LOCK) THEN MESSAGE 'x'.",
    ] {
        let (_, lock, has_where, _) = can_find(source);
        assert_eq!((lock, has_where), (LockType::NoLock, true), "{source}");
    }
    let found =
        can_find("IF CAN-FIND(t USE-INDEX i EXCLUSIVE-LOCK NO-WAIT NO-ERROR) THEN MESSAGE 'x'.");
    assert_eq!(
        found,
        (FindType::Unique, LockType::ExclusiveLock, false, true)
    );
    let found = can_find("IF CAN-FIND(FIRST t USING t.a AND t.b NO-LOCK) THEN MESSAGE 'x'.");
    assert_eq!(found, (FindType::First, LockType::NoLock, false, false));
}

#[test]
fn can_find_still_rejects_what_is_not_an_option() {
    assert_errors("IF CAN-FIND(FIRST t USE-INDEX i NO-LOCK bogus) THEN MESSAGE 'x'.");
    assert_errors("IF CAN-FIND(FIRST t WHERE t.a = 1 WHERE t.b = 2) THEN MESSAGE 'x'.");
    assert_errors("IF CAN-FIND(FIRST t USE-INDEX i NO-LOCK THEN MESSAGE 'x'.");
}

// ---- 5. include arguments with a quoted value ------------------------------

const TT_INCLUDE: &str =
    "DEF TEMP-TABLE {&table} NO-UNDO LIKE customer FIELD x LIKE customer.name.";

fn parse_with_include(main: &str) -> Program {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("lib/tt.v"), TT_INCLUDE);
    let include_paths = vec![PathBuf::from("")];
    let pp = Preprocessor::new(&fs as &dyn FileSystem, &include_paths);
    let expanded = match pp.process(FileId::new(1), main) {
        Ok(preprocessed) => preprocessed.to_text(),
        Err(err) => panic!("preprocessing should succeed: {err:?}"),
    };
    parse(&expanded)
}

#[test]
fn a_quoted_include_argument_substitutes_without_its_quotes() {
    for main in [
        "{lib/tt.v &table=\"ttOrders\"}",
        "{lib/tt.v &table=ttOrders}",
    ] {
        let program = parse_with_include(main);
        assert!(program.errors.is_empty(), "{main}: {:?}", program.errors);
        let top = stmts(&program, program.statements);
        let [stmt] = top.as_slice() else {
            panic!("{main}: expected one statement");
        };
        let StatementKind::DefineTempTable(table) = &stmt.kind else {
            panic!("{main}: expected DEFINE TEMP-TABLE, got {:?}", stmt.kind);
        };
        let TempTableDef {
            name,
            no_undo,
            like_table,
            fields,
            ..
        } = &**table;
        assert_eq!(program.ident(*name), "ttOrders", "{main}");
        assert!(*no_undo);
        assert_eq!(like_table.map(|t| program.ident(t)), Some("customer"));
        assert_eq!(fields.len(), 1);
    }
}

#[test]
fn an_include_without_its_argument_stays_an_error() {
    let program = parse_with_include("{lib/tt.v}");
    assert!(!program.errors.is_empty());
}

#[test]
fn an_enum_block_may_end_with_a_bare_end() {
    let source = "ENUM E:\n  DEFINE ENUM A B.\nEND.\nDEFINE VARIABLE after AS INTEGER NO-UNDO.\n";
    let program = parse_clean(source);
    assert_eq!(program.statements.len(), 2);
    let enum_span = stmts(&program, program.statements)[0].span;
    assert_eq!(
        &source[enum_span.start as usize..enum_span.end as usize],
        "ENUM E:\n  DEFINE ENUM A B.\nEND."
    );
    assert!(matches!(
        stmts(&program, program.statements)[1].kind,
        StatementKind::VariableDeclaration { .. }
    ));
}

#[test]
fn an_enum_block_ends_at_end_enum() {
    let source =
        "ENUM E:\n  DEFINE ENUM A B.\nEND ENUM.\nDEFINE VARIABLE after AS INTEGER NO-UNDO.\n";
    let program = parse_clean(source);
    assert_eq!(program.statements.len(), 2);
    let enum_span = stmts(&program, program.statements)[0].span;
    assert!(matches!(
        stmts(&program, program.statements)[0].kind,
        StatementKind::Empty
    ));
    assert_eq!(
        &source[enum_span.start as usize..enum_span.end as usize],
        "ENUM E:\n  DEFINE ENUM A B.\nEND ENUM."
    );
    assert!(matches!(
        stmts(&program, program.statements)[1].kind,
        StatementKind::VariableDeclaration { .. }
    ));
}

// ---- BUFFER-COMPARE USING / EXCEPT with array elements ---------------------

#[test]
fn buffer_compare_using_and_except_accept_array_elements() {
    // OpenEdge 12.8 compiles and runs this program (with warning 5377: the
    // USING phrase does not honor extent references, so it ignores `a`).
    let source = concat!(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS CHARACTER EXTENT 2 FIELD b AS CHARACTER.\n",
        "DEFINE TEMP-TABLE t2 NO-UNDO LIKE tt.\n",
        "DEFINE VARIABLE l AS LOGICAL NO-UNDO.\n",
        "CREATE tt. CREATE t2.\n",
        "BUFFER-COMPARE tt USING b a[1] TO t2 SAVE RESULT IN l.\n",
    );
    let program = parse_clean(source);
    let top = stmts(&program, program.statements);
    assert_eq!(top.len(), 6);
    let compare = top[5];
    let StatementKind::BufferCompare {
        source: source_buffer,
        target: target_buffer,
        result_var,
        no_error,
    } = &compare.kind
    else {
        panic!("expected BufferCompare, got {:?}", compare.kind);
    };
    assert_eq!(program.ident(*source_buffer), "tt");
    assert_eq!(program.ident(*target_buffer), "t2");
    assert_eq!(result_var.map(|id| program.ident(id)), Some("l"));
    assert!(!no_error);
    let dropped = &compare
        .skipped_tail
        .as_ref()
        .expect("USING field list is recorded as dropped")
        .dropped;
    assert_eq!(dropped.len(), 1);
    assert_eq!(
        &source[dropped[0].start as usize..dropped[0].end as usize],
        "USING b a[1]"
    );

    for variant in [
        "BUFFER-COMPARE tt EXCEPT b a[1] TO t2 SAVE RESULT IN l.",
        "BUFFER-COMPARE tt USING a[1] b[2] TO t2.",
        "BUFFER-COMPARE tt USING a[i + 1] TO t2.",
        "BUFFER-COMPARE tt USING tt.b tt.a[1] TO t2.",
    ] {
        parse_clean(variant);
    }
}

#[test]
fn buffer_compare_using_rejects_malformed_subscripts() {
    for bad in [
        "BUFFER-COMPARE tt USING a[] TO t2.",
        "BUFFER-COMPARE tt USING a[1 TO t2.",
        "BUFFER-COMPARE tt USING [1] TO t2.",
        "BUFFER-COMPARE tt USING a[1][2] TO t2.",
        "BUFFER-COMPARE tt EXCEPT a[] TO t2.",
    ] {
        assert_errors(bad);
    }
}

#[test]
fn buffer_copy_using_and_except_accept_array_elements() {
    // OpenEdge 12.8 compiles and runs both statements (warning 5376: the
    // USING or EXCEPT phrase of BUFFER-COPY does not honor extent references,
    // so it ignores `a`).
    let source = concat!(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD a AS CHARACTER EXTENT 2 FIELD b AS CHARACTER.\n",
        "DEFINE TEMP-TABLE t2 NO-UNDO LIKE tt.\n",
        "CREATE tt. CREATE t2.\n",
        "BUFFER-COPY tt USING b a[1] TO t2.\n",
        "BUFFER-COPY tt EXCEPT a[2] TO t2.\n",
    );
    let program = parse_clean(source);
    let top = stmts(&program, program.statements);
    assert_eq!(top.len(), 6);
    for (stmt, dropped_text) in [(top[4], "USING b a[1]"), (top[5], "EXCEPT a[2]")] {
        let StatementKind::BufferCopy {
            source: source_buffer,
            target: target_buffer,
            no_error,
            ..
        } = &stmt.kind
        else {
            panic!("expected BufferCopy, got {:?}", stmt.kind);
        };
        assert_eq!(program.ident(*source_buffer), "tt");
        assert_eq!(program.ident(*target_buffer), "t2");
        assert!(!no_error);
        let dropped = &stmt
            .skipped_tail
            .as_ref()
            .expect("USING or EXCEPT field list is recorded as dropped")
            .dropped;
        assert_eq!(dropped.len(), 1);
        assert_eq!(
            &source[dropped[0].start as usize..dropped[0].end as usize],
            dropped_text
        );
    }

    for variant in [
        "BUFFER-COPY tt USING a[1] b[2] TO t2 NO-ERROR.",
        "BUFFER-COPY tt USING a[i + 1] TO t2.",
        "BUFFER-COPY tt USING tt.b tt.a[1] TO t2 ASSIGN b = \"x\".",
    ] {
        parse_clean(variant);
    }
}

#[test]
fn buffer_copy_using_rejects_malformed_subscripts() {
    for bad in [
        "BUFFER-COPY tt USING a[] TO t2.",
        "BUFFER-COPY tt USING a[1 TO t2.",
        "BUFFER-COPY tt USING [1] TO t2.",
        "BUFFER-COPY tt EXCEPT a[] TO t2.",
    ] {
        assert_errors(bad);
    }
}

// ---- DISPLAY ... EXCEPT before NO-ERROR and IN WINDOW -----------------------

/// The `EXCEPT` entries of the single `DISPLAY` in `source`, as written.
#[track_caller]
fn display_except_names(source: &str) -> Vec<String> {
    let program = parse_clean(source);
    let top = stmts(&program, program.statements);
    let [stmt] = top.as_slice() else {
        panic!("expected one statement, got {}", top.len());
    };
    let StatementKind::Display { except, .. } = &stmt.kind else {
        panic!("expected Display, got {:?}", stmt.kind);
    };
    program
        .pools
        .exprs(*except)
        .iter()
        .map(|&entry| {
            let span = program.expr(entry).span;
            source[span.start as usize..span.end as usize].to_string()
        })
        .collect()
}

#[test]
fn display_except_list_ends_at_no_error_and_in_window() {
    // OpenEdge 12.8.9 compiles each of these against a table `lobt`.
    for (source, names) in [
        ("DISPLAY lobt EXCEPT cl b NO-ERROR.", vec!["cl", "b"]),
        (
            "DISPLAY lobt EXCEPT cl b IN WINDOW CURRENT-WINDOW.",
            vec!["cl", "b"],
        ),
        (
            "DISPLAY lobt EXCEPT lobt.cl lobt.b NO-ERROR.",
            vec!["lobt.cl", "lobt.b"],
        ),
        (
            "DISPLAY lobt EXCEPT lobt.arr[2] IN WINDOW CURRENT-WINDOW.",
            vec!["lobt.arr[2]"],
        ),
    ] {
        assert_eq!(display_except_names(source), names, "{source}");
    }
}

/// The frame name of the single `DISPLAY` in `source`.
#[track_caller]
fn display_frame(source: &str) -> Option<String> {
    let program = parse_clean(source);
    let top = stmts(&program, program.statements);
    let StatementKind::Display { frame, .. } = &top[0].kind else {
        panic!("expected Display, got {:?}", top[0].kind);
    };
    frame.map(|name| program.ident(name).to_string())
}

#[test]
fn display_options_after_the_items_are_not_items() {
    for (source, items, except, frame) in [
        ("DISPLAY lobt NO-ERROR.", 1, 0, None),
        ("DISPLAY lobt IN WINDOW CURRENT-WINDOW.", 1, 0, None),
        (
            "DISPLAY lobt IN WINDOW CURRENT-WINDOW WITH FRAME f1.",
            1,
            0,
            Some("f1"),
        ),
        (
            "DISPLAY lobt EXCEPT cl IN WINDOW CURRENT-WINDOW WITH FRAME f1 NO-ERROR.",
            1,
            1,
            Some("f1"),
        ),
        ("DISPLAY STREAM s lobt EXCEPT cl NO-ERROR.", 1, 1, None),
        (
            "DISPLAY lobt.cl lobt.b IN WINDOW CURRENT-WINDOW.",
            2,
            0,
            None,
        ),
    ] {
        let program = parse_clean(source);
        let top = stmts(&program, program.statements);
        let StatementKind::Display {
            items: parsed_items,
            except: parsed_except,
            ..
        } = &top[0].kind
        else {
            panic!("expected Display, got {:?}", top[0].kind);
        };
        assert_eq!(parsed_items.len(), items, "{source}");
        assert_eq!(parsed_except.len(), except, "{source}");
        assert_eq!(display_frame(source).as_deref(), frame, "{source}");
    }
}

/// `IN` after a field belongs to the item (`field IN FRAME f`): the expression
/// parser takes it before the item loop looks at it. The `WINDOW` check of
/// `at_display_clause` is defensive, and this test does not guard it.
#[test]
fn display_field_in_frame_stays_an_item() {
    let program = parse_clean("DISPLAY lobt.cl IN FRAME f1.");
    let top = stmts(&program, program.statements);
    let StatementKind::Display { items, .. } = &top[0].kind else {
        panic!("expected Display, got {:?}", top[0].kind);
    };
    assert_eq!(items.len(), 1);
}

#[test]
fn display_takes_unless_hidden_and_a_stream_handle_before_the_items() {
    // OpenEdge 12.8.9 compiles each of these against a table `lobt`.
    for (source, stream, items, except) in [
        ("DISPLAY UNLESS-HIDDEN lobt EXCEPT cl b.", false, 1, 2),
        ("DISPLAY STREAM-HANDLE h lobt EXCEPT cl b.", false, 1, 2),
        (
            "DISPLAY STREAM-HANDLE h UNLESS-HIDDEN lobt.k lobt.c.",
            false,
            2,
            0,
        ),
        (
            "DISPLAY STREAM s UNLESS-HIDDEN lobt EXCEPT cl b.",
            true,
            1,
            2,
        ),
    ] {
        let program = parse_clean(source);
        let top = stmts(&program, program.statements);
        let StatementKind::Display {
            stream_name,
            items: parsed_items,
            except: parsed_except,
            ..
        } = &top[0].kind
        else {
            panic!("expected Display, got {:?}", top[0].kind);
        };
        assert_eq!(stream_name.is_some(), stream, "{source}");
        assert_eq!(parsed_items.len(), items, "{source}");
        assert_eq!(parsed_except.len(), except, "{source}");
    }
}

/// A variable that a dropped `STREAM-HANDLE` or `IN WINDOW` expression reads is
/// a name of the statement's skipped tail, so it counts as a use.
#[test]
fn display_dropped_expressions_keep_their_names() {
    for (source, names) in [
        ("DISPLAY STREAM-HANDLE h lobt.", vec!["h"]),
        ("DISPLAY lobt IN WINDOW w.", vec!["w"]),
        (
            "DISPLAY STREAM-HANDLE h lobt IN WINDOW w WITH FRAME f1.",
            vec!["h", "w"],
        ),
    ] {
        let program = parse_clean(source);
        let top = stmts(&program, program.statements);
        let tail = top[0].skipped_tail.as_deref().expect(source);
        let found: Vec<&str> = tail.names.iter().map(|n| program.ident(*n)).collect();
        assert_eq!(found, names, "{source}");
    }
}

#[test]
fn display_except_still_rejects_a_broken_list() {
    for bad in [
        "DISPLAY lobt EXCEPT cl[ NO-ERROR.",
        "DISPLAY lobt EXCEPT cl[ IN WINDOW CURRENT-WINDOW.",
    ] {
        assert_errors(bad);
    }
}

// ---- 6. a text that ends inside a block ------------------------------------

/// The compiler takes a text that ends inside a `DO`, `FOR`, `REPEAT`,
/// `PROCEDURE` or `FUNCTION` block with no error when no `END` other than the
/// one of a `CASE` appears in it. The end of the text closes each open block.
#[test]
fn a_text_with_no_end_may_end_inside_its_blocks() {
    for (source, unclosed) in [
        ("FOR EACH tt WHERE tt.k = 1:\n  DISPLAY tt.k.\n", 1),
        (
            "REPEAT:\n  UPDATE x.\n  IF AVAILABLE tt THEN UPDATE tt.\n",
            1,
        ),
        ("DO:\n  DO:\n    DISPLAY x.\n", 2),
        ("PROCEDURE p:\n  DO:\n    DISPLAY x.\n", 2),
        ("FUNCTION f RETURNS INTEGER ():\n  RETURN 1.\n", 1),
        ("CASE x:\n  WHEN 1 THEN DISPLAY x.\n", 1),
        // The `END` of a `CASE` closes no other block.
        (
            "DO:\n  CASE x:\n    WHEN 1 THEN DISPLAY x.\n  END CASE.\n",
            1,
        ),
        ("DO:\n  CASE x:\n    WHEN 1 THEN DISPLAY x.\n  END.\n", 1),
    ] {
        let program = parse_clean(source);
        assert_eq!(program.unclosed_blocks.len(), unclosed, "{source}");
    }
}

/// Any other `END` in the text makes the compiler report error 246, and the
/// parser the missing `END`.
#[test]
fn a_block_may_not_lack_its_end_in_a_text_that_has_another() {
    for source in [
        "DO:\n  DISPLAY x.\nEND.\nREPEAT:\n  DISPLAY x.\n",
        "DO:\n  DO:\n    DISPLAY x.\n  END.\n",
        "REPEAT:\n  IF x THEN DO:\n    DISPLAY x.\n  END.\n",
        "PROCEDURE p:\n  DISPLAY x.\nEND PROCEDURE.\nREPEAT:\n  DISPLAY x.\n",
        "FUNCTION f RETURNS INTEGER ():\n  RETURN 1.\nEND FUNCTION.\nDO:\n  DISPLAY x.\n",
        "DO:\n  CASE x:\n    WHEN 1 THEN DO:\n      DISPLAY x.\n    END.\n  END CASE.\n",
    ] {
        assert_errors(source);
    }
}

/// No error from the compiler.
const OK: &str = "";

/// Texts that end in an open `CASE` or in a block around one, with the
/// compiler's answer: `OK`, or the number of its error. An open `CASE` follows
/// its own rule: the `END` count of the text does not matter, but a block other
/// than a `CASE` that encloses it is error 3585.
const OPEN_CASE_ROWS: &[(&str, &str)] = &[
    // A `CASE` that no other block encloses is no error.
    ("CASE x:\n  WHEN 1 THEN DO:\n    x = 2.\n  END.\n", OK),
    (
        "CASE x:\n  WHEN 1 THEN DO:\n    x = 2.\n  END.\n  WHEN 2 THEN x = 3.\n",
        OK,
    ),
    ("DO:\n  x = 1.\nEND.\nCASE x:\n  WHEN 1 THEN x = 2.\n", OK),
    (
        "PROCEDURE p:\n  x = 1.\nEND PROCEDURE.\nCASE x:\n  WHEN 1 THEN x = 2.\n",
        OK,
    ),
    (
        "CASE x:\n  WHEN 1 THEN x = 2.\nEND CASE.\nCASE y:\n  WHEN 1 THEN x = 2.\n",
        OK,
    ),
    (
        "CASE x:\n  WHEN 1 THEN x = 2.\nEND.\nCASE y:\n  WHEN 1 THEN x = 3.\n",
        OK,
    ),
    (
        "IF x = 1 THEN DO:\n  x = 2.\nEND.\nCASE x:\n  WHEN 1 THEN x = 2.\n",
        OK,
    ),
    (
        "DO:\n  x = 1.\nEND.\nCASE x:\n  WHEN 1 THEN DO:\n    x = 2.\n  END.\n  OTHERWISE x = 3.\n",
        OK,
    ),
    // The `WHEN` branch is no block: a `CASE` in it, or after an `IF`, is not enclosed.
    (
        "CASE x:\n  WHEN 1 THEN CASE y:\n    WHEN 1 THEN x = 3.\n",
        OK,
    ),
    ("IF x = 1 THEN CASE y:\n  WHEN 1 THEN x = 2.\n", OK),
    // An open `DO` inside an open `CASE`, and no `END` elsewhere.
    ("CASE x:\n  WHEN 1 THEN DO:\n    x = 2.\n", OK),
    // A block that encloses the open `CASE` is error 3585.
    ("DO:\n  CASE x:\n    WHEN 1 THEN x = 2.\n", "3585"),
    (
        "DO:\n  CASE x:\n    WHEN 1 THEN DO:\n      x = 2.\n    END.\n",
        "3585",
    ),
    ("FOR EACH tt:\n  CASE x:\n    WHEN 1 THEN x = 2.\n", "3585"),
    ("PROCEDURE p:\n  CASE x:\n    WHEN 1 THEN x = 2.\n", "3585"),
    (
        "FUNCTION f RETURNS INTEGER ():\n  CASE x:\n    WHEN 1 THEN RETURN 1.\n",
        "3585",
    ),
    (
        "IF x = 1 THEN DO:\n  CASE y:\n    WHEN 1 THEN x = 2.\n",
        "3585",
    ),
    (
        "CASE x:\n  WHEN 1 THEN DO:\n    CASE y:\n      WHEN 1 THEN x = 2.\n",
        "3585",
    ),
    (
        "DO:\n  CASE x:\n    WHEN 1 THEN x = 2.\n  END CASE.\n  CASE y:\n    WHEN 1 THEN x = 3.\n",
        "3585",
    ),
    (
        "CASE x:\n  WHEN 1 THEN x = 2.\nEND CASE.\nDO:\n  CASE y:\n    WHEN 1 THEN x = 3.\n",
        "3585",
    ),
    (
        "DO:\n  x = 1.\nEND.\nDO:\n  CASE x:\n    WHEN 1 THEN x = 2.\n",
        "3585",
    ),
    // An open block other than a `CASE` and another `END`: error 246.
    (
        "DO:\n  x = 1.\nEND.\nCASE x:\n  WHEN 1 THEN x = 2.\nEND CASE.\nDO:\n  x = 3.\n",
        "246",
    ),
    (
        "REPEAT:\n  x = 1.\nEND.\nCASE x:\n  WHEN 1 THEN x = 2.\n  WHEN 2 THEN DO:\n    x = 4.\n",
        "246",
    ),
    (
        "DO:\n  x = 1.\nEND.\nCASE x:\n  WHEN 1 THEN DO:\n    x = 2.\n  END.\n  WHEN 2 THEN DO:\n    x = 3.\n",
        "246",
    ),
    (
        "DO:\n  x = 1.\nEND.\nCASE x:\n  WHEN 1 THEN x = 2.\n  OTHERWISE DO:\n    x = 3.\n",
        "246",
    ),
    // The `END` of a closed `CASE` does not count against a block of the text.
    (
        "CASE x:\n  WHEN 1 THEN x = 2.\nEND CASE.\nDO:\n  x = 1.\n",
        OK,
    ),
];

#[test]
fn an_open_case_at_the_end_of_the_text_matches_the_compiler() {
    for (source, compiler) in OPEN_CASE_ROWS {
        if compiler.is_empty() {
            parse_clean(source);
        } else {
            let program = parse(source);
            assert!(
                !program.errors.is_empty(),
                "the compiler gives error {compiler} for {source:?}"
            );
        }
    }
}

// ---- 7. WHILE after the PRESELECT clause -----------------------------------

#[track_caller]
fn do_while(source: &str) -> (bool, bool) {
    let program = parse_clean(source);
    let top = stmts(&program, program.statements);
    let [stmt] = top.as_slice() else {
        panic!("expected one statement: {source}");
    };
    match &stmt.kind {
        StatementKind::Do {
            while_condition,
            transaction,
            ..
        } => (while_condition.is_some(), *transaction),
        StatementKind::Repeat {
            while_condition, ..
        } => (while_condition.is_some(), false),
        other => panic!("expected a block, got {other:?}"),
    }
}

#[test]
fn preselect_takes_the_while_phrase_after_the_record_phrase() {
    for source in [
        "DO PRESELECT EACH t WHERE t.k = 1 EXCLUSIVE-LOCK WHILE TRUE:\n  FIND NEXT t.\nEND.",
        "DO PRESELECT EACH t WHERE t.k = 1 EXCLUSIVE-LOCK WHILE TRUE\n  :\n  FIND NEXT t.\nEND.",
        "DO PRESELECT EACH t WHILE x = 1 BY t.k:\n  FIND NEXT t.\nEND.",
        "DO PRESELECT EACH t BY t.k DESCENDING WHILE x = 1:\n  FIND NEXT t.\nEND.",
        "DO PRESELECT EACH t WHILE x = 1 BY t.k DESCENDING:\n  FIND NEXT t.\nEND.",
        "REPEAT PRESELECT EACH t WHILE x = 1:\n  FIND NEXT t.\nEND.",
    ] {
        assert_eq!(do_while(source), (true, false), "{source}");
    }
    let (has_while, transaction) = do_while(
        "DO PRESELECT EACH t WHILE x = 1 TRANSACTION ON ERROR UNDO, LEAVE:\n  x = 2.\nEND.",
    );
    assert!(has_while && transaction);
}

#[test]
fn preselect_without_while_and_other_header_errors_stay() {
    assert_eq!(
        do_while("DO PRESELECT EACH t BY t.k DESCENDING:\n  x = 2.\nEND."),
        (false, false)
    );
    // The compiler takes no second `WHILE` and no `TO` after the clause.
    assert_errors("DO PRESELECT EACH t WHILE x = 1 WHILE y = 2:\n  x = 2.\nEND.");
    assert_errors("DO PRESELECT EACH t TO 3:\n  x = 2.\nEND.");
}

/// The sort group of a `PRESELECT` clause, `[BREAK] BY ...`, comes once, before
/// or after the `WHILE`. The compiler gives error 277 for a second group. Each
/// text is with the compiler's answer.
#[test]
fn a_preselect_clause_takes_one_sort_group() {
    let accepted = [
        // `DO` and `REPEAT` are each checked with the same tails.
        "PRESELECT EACH t WHILE x = 1 BREAK BY t.a:",
        "PRESELECT EACH t WHILE x = 1 BY t.a:",
        "PRESELECT EACH t BREAK BY t.a WHILE x = 1:",
        "PRESELECT EACH t WHILE x = 1 BY t.a BY t.b:",
        "PRESELECT EACH t WHILE x = 1 BREAK BY t.a BY t.b:",
        "PRESELECT EACH t WHILE x = 1 BY t.a DESCENDING BY t.b:",
    ];
    let refused = [
        "PRESELECT EACH t BY t.a WHILE x = 1 BY t.b:",
        "PRESELECT EACH t BREAK BY t.a WHILE x = 1 BREAK BY t.b:",
        "PRESELECT EACH t BREAK BY t.a WHILE x = 1 BY t.b:",
        "PRESELECT EACH t BY t.a BREAK BY t.b:",
        "PRESELECT EACH t BREAK BY t.a BREAK BY t.b:",
        "PRESELECT EACH t WHILE x = 1 BREAK BY t.a WHILE x = 1:",
    ];
    for head in ["DO", "REPEAT"] {
        for tail in accepted {
            parse_clean(&format!("{head} {tail}\n  x = 2.\nEND."));
        }
        for tail in refused {
            assert_errors(&format!("{head} {tail}\n  x = 2.\nEND."));
        }
    }
}

// ---- 8. `&` and `%` inside a name ------------------------------------------

#[test]
fn an_ampersand_or_percent_inside_a_name_is_part_of_it() {
    let program = parse_clean(
        "DEFINE TEMP-TABLE tt NO-UNDO FIELD r&d AS DECIMAL FIELD r%k AS INTEGER.\n\
         DEFINE INPUT PARAMETER r&d AS DECIMAL NO-UNDO.\n\
         x = tt.r&d + r&d + tt.r%k.\n",
    );
    let top = stmts(&program, program.statements);
    let StatementKind::DefineTempTable(def) = &top[0].kind else {
        panic!("expected a temp-table, got {:?}", top[0].kind);
    };
    let fields: Vec<&str> = def.fields.iter().map(|f| program.ident(f.name)).collect();
    assert_eq!(fields, ["r&d", "r%k"]);
    assert!(
        matches!(&top[1].kind, StatementKind::DefineParameter { .. }),
        "expected a parameter, got {:?}",
        top[1].kind
    );
}

// ---- 9. CAN-FIND with a table qualified by its database --------------------

#[track_caller]
fn can_find_table(source: &str) -> String {
    let program = parse_clean(source);
    let top = stmts(&program, program.statements);
    let StatementKind::If { condition, .. } = &top[0].kind else {
        panic!("expected IF, got {:?}", top[0].kind);
    };
    let ExpressionKind::CanFind { buffer, .. } = &program.expr(*condition).kind else {
        panic!("expected CAN-FIND");
    };
    program.ident(*buffer).to_string()
}

#[test]
fn can_find_takes_a_table_qualified_by_its_database() {
    for (source, table) in [
        (
            "IF CAN-FIND(sports.customer WHERE sports.customer.num = 1) THEN x = 1.",
            "sports.customer",
        ),
        (
            "IF CAN-FIND(FIRST sports.customer NO-LOCK WHERE sports.customer.num = 1) THEN x = 1.",
            "sports.customer",
        ),
        // `item` is a keyword too.
        (
            "IF CAN-FIND( sports.item\n  WHERE sports.item.num EQ 1\n  AND sports.item.wh EQ 2\n  ) THEN x = 1.",
            "sports.item",
        ),
        (
            "IF CAN-FIND(sports.customer OF sports.region) THEN x = 1.",
            "sports.customer",
        ),
        (
            "IF CAN-FIND(customer WHERE customer.num = 1) THEN x = 1.",
            "customer",
        ),
    ] {
        assert_eq!(can_find_table(source), table, "{source}");
    }
}

#[test]
fn can_find_still_rejects_a_dangling_qualifier() {
    assert_errors("IF CAN-FIND(sports.) THEN x = 1.");
    assert_errors("IF CAN-FIND(sports. customer) THEN x = 1.");
}

// ---- 10. an unreserved statement keyword as a variable name ----------------

#[test]
fn a_statement_keyword_may_name_a_variable() {
    for source in [
        "empty = TRUE.",
        "empty = LOGICAL(GetValue(h, \"x\")).",
        "IF y THEN empty = FALSE. ELSE empty = TRUE.",
        "empty[2] = TRUE.",
        "catch = 1.",
        "finally = 1.",
        "class = 1.",
        "interface = 1.",
        "constructor = 1.",
        "destructor = 1.",
        "method = 1.",
        "procedure = 1.",
        "validate = 1.",
    ] {
        let program = parse_clean(source);
        let top = stmts(&program, program.statements);
        assert!(
            top.iter().any(|s| matches!(
                s.kind,
                StatementKind::Assignment { .. } | StatementKind::If { .. }
            )),
            "{source}: {:?}",
            top.iter().map(|s| &s.kind).collect::<Vec<_>>()
        );
    }
}

#[test]
fn a_statement_keyword_still_starts_its_statement() {
    let program = parse_clean("EMPTY TEMP-TABLE tt NO-ERROR.\nEMPTY TEMP-TABLE tt.");
    for stmt in stmts(&program, program.statements) {
        let StatementKind::Skipped {
            names,
            may_reference_tables: true,
            ..
        } = &stmt.kind
        else {
            panic!("expected EMPTY TEMP-TABLE, got {:?}", stmt.kind);
        };
        assert_eq!(names.len(), 1);
    }
}

/// A reserved word is no variable name: the compiler gives error 329 for each
/// of these, so the parser keeps its error.
#[test]
fn a_reserved_statement_keyword_is_no_assignment_target() {
    for source in [
        "display = 1.",
        "run = 1.",
        "message[1] = 1.",
        "find = 1.",
        "assign = 1.",
        "delete = 1.",
    ] {
        assert_errors(source);
    }
}

// ---- 11. LAST-KEY, the hyphenated LASTKEY ----------------------------------

#[test]
fn last_key_is_a_function_with_no_arguments() {
    for source in [
        "x = last-key.",
        "IF ((last-key EQ ASC(\"X\")) OR (last-key EQ ASC(\"x\"))) THEN x = 2.",
        "x = last-key + 1.",
        "IF KEYFUNCTION(last-key) = \"GO\" THEN x = 3.",
    ] {
        parse_clean(source);
        parse_clean(&source.replace("last-key", "lastkey"));
    }
}

// ---- 12. SQL DELETE FROM ---------------------------------------------------

#[test]
fn delete_from_is_a_skipped_sql_statement_that_names_its_table() {
    for source in [
        "DELETE FROM customer .",
        "DELETE FROM customer WHERE customer.num = 1.",
        "DELETE FROM customer\n  WHERE num = 1 AND region = \"\".",
    ] {
        let program = parse_clean(source);
        let top = stmts(&program, program.statements);
        assert_eq!(top.len(), 1, "{source}");
        let StatementKind::Skipped {
            names,
            may_reference_tables: true,
            ..
        } = &top[0].kind
        else {
            panic!("expected a skipped statement, got {:?}", top[0].kind);
        };
        let names: Vec<&str> = names.iter().map(|n| program.ident(*n)).collect();
        assert!(
            names.iter().any(|n| n.ends_with("customer")),
            "{source}: {names:?}"
        );
    }
}

#[test]
fn delete_from_takes_a_table_qualified_by_its_database() {
    let program = parse_clean("DELETE FROM sports.customer WHERE sports.customer.num = 1.");
    let top = stmts(&program, program.statements);
    assert!(matches!(
        top[0].kind,
        StatementKind::Skipped {
            may_reference_tables: true,
            ..
        }
    ));
}

#[test]
fn delete_of_a_record_stays_a_delete() {
    let program = parse_clean("DELETE customer NO-ERROR.\nDELETE sports.customer.");
    for stmt in stmts(&program, program.statements) {
        assert!(matches!(stmt.kind, StatementKind::Delete { .. }));
    }
}

/// A token slice need not end in `Eof`: the end of the slice is the end of the
/// input, so it parses as the whole stream does.
#[test]
fn a_slice_without_an_eof_token_ends_the_input() {
    const SOURCES: [&str; 6] = [
        "DEFINE VARIABLE x AS INTEGER NO-UNDO. /* c */",
        "DEFINE VARIABLE x AS INTEGER NO-UNDO.  \n\t ",
        "x = 1.",
        "/* only a comment */",
        "DO: x = 1. /* c */",
        "RUN p(1, /* c */",
    ];
    let (done, parsed) = std::sync::mpsc::sync_channel(SOURCES.len());
    std::thread::spawn(move || {
        for source in SOURCES {
            let tokens = oxabl_lexer::tokenize(source);
            let whole = oxabl_parser::Parser::new(&tokens, source).parse_program();
            let slice = &tokens[..tokens.len() - 1];
            let sliced = oxabl_parser::Parser::new(slice, source).parse_program();
            let shape = |program: &oxabl_parser::Program| {
                (
                    program.statements.len(),
                    program.errors.len(),
                    program.comments.len(),
                )
            };
            assert_eq!(shape(&sliced), shape(&whole), "{source}");
            done.send(()).expect("the test still waits");
        }
    });
    for source in SOURCES {
        parsed
            .recv_timeout(std::time::Duration::from_secs(20))
            .unwrap_or_else(|why| panic!("{source}: {why}"));
    }
}

fn messages(source: &str) -> Vec<String> {
    parse(source)
        .errors
        .into_iter()
        .map(|error| error.message)
        .collect()
}

/// A colon followed by white space ends a statement, so it reads no attribute
/// or method: compiler error 199.
#[test]
fn white_space_after_a_colon_ends_the_statement() {
    const TERMINATES: &str = "Colon followed by white space terminates a statement. (199)";
    for source in [
        "h = TEMP-TABLE tt: HANDLE.",
        "MESSAGE h: NAME.",
        "x = h:\nNAME.",
        "x = h:BUFFER-FIELD(1): BUFFER-VALUE.",
    ] {
        assert_eq!(
            messages(source).first().map(String::as_str),
            Some(TERMINATES),
            "{source}"
        );
    }
}

/// The colon of a `DO` or `FOR` header needs white space before a word:
/// compiler error 247.
#[test]
fn a_block_colon_needs_white_space_before_a_word() {
    assert_eq!(
        messages("DO:MESSAGE \"d\". END."),
        ["Unable to understand after -- \"DO:MESSAGE\". (247)"]
    );
    assert_eq!(
        messages("IF x THEN DO:MESSAGE \"x\". END."),
        ["Unable to understand after -- \"DO:MESSAGE\". (247)"]
    );
    assert_eq!(
        messages("FOR EACH tt:custName = \"x\". END."),
        ["Unable to understand after -- \"tt:custName\". (247)"]
    );
}

#[test]
fn a_colon_with_no_white_space_before_a_name_reads_it() {
    for source in [
        "h = TEMP-TABLE tt:HANDLE.",
        "MESSAGE h:NAME.",
        "MESSAGE h :NAME \"a\":U.",
        "x = h\n  :NAME.",
        "x = h::custName.",
        "DO: MESSAGE \"d\". END.",
        "DO:\nMESSAGE \"d\". END.",
        "DO:/* c */ MESSAGE \"d\". END.",
        "FOR EACH tt: custName = \"x\". END.",
        "DO WHILE h:AVAILABLE: h:GET-NEXT(). END.",
        "REPEAT:\n  LEAVE.\nEND.",
    ] {
        parse_clean(source);
    }
}
