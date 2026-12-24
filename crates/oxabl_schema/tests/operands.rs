//! `statement_operands`: the table operands of a statement that its AST node
//! does not hold (`docs/design/multi-database.md`, "The table operands of a
//! statement").

use oxabl_ast::{Span, StatementKind, StmtId, StmtList};
use oxabl_parser::{Program, try_parse};
use oxabl_schema::{
    OPERANDS_MAX, Operand, StatementForm, range_operands, range_owner, statement_operands,
};

use Operand as O;

fn parse(source: &str) -> Program {
    let program = match try_parse(source) {
        Ok(program) => program,
        Err(err) => panic!("the parser must not panic: {err:?}"),
    };
    assert!(program.errors.is_empty(), "{source}: {:?}", program.errors);
    program
}

/// The statements that a driver reaches, in pre-order, each with its parent.
struct Walk<'p> {
    program: &'p Program,
    ids: Vec<StmtId>,
    spans: Vec<(Span, Option<usize>)>,
}

impl Walk<'_> {
    fn visit(&mut self, id: StmtId, parent: Option<usize>) {
        let program = self.program;
        let statement = &program.pools.stmts[id];
        let index = self.ids.len();
        self.ids.push(id);
        self.spans.push((statement.span, parent));
        match &statement.kind {
            StatementKind::If {
                then_branch,
                else_branch,
                ..
            } => {
                self.visit(*then_branch, Some(index));
                if let Some(else_branch) = else_branch {
                    self.visit(*else_branch, Some(index));
                }
            }
            StatementKind::Case {
                when_branches,
                otherwise,
                ..
            } => {
                for branch in when_branches {
                    self.list(branch.body, Some(index));
                }
                if let Some(otherwise) = otherwise {
                    self.list(*otherwise, Some(index));
                }
            }
            StatementKind::Do { body, .. }
            | StatementKind::Repeat { body, .. }
            | StatementKind::ForEach { body, .. }
            | StatementKind::Procedure { body, .. }
            | StatementKind::Block(body) => self.list(*body, Some(index)),
            _ => {}
        }
    }

    fn list(&mut self, list: StmtList, parent: Option<usize>) {
        for &id in self.program.pools.stmts.list(list) {
            self.visit(id, parent);
        }
    }
}

/// Each operand of each statement of `source`: the statement, the text and the
/// place. Each dropped range is read for one statement, which holds it.
#[track_caller]
fn operands(source: &str) -> Vec<(String, String, Operand)> {
    let program = parse(source);
    let tokens = oxabl_lexer::tokenize(source);
    let mut walk = Walk {
        program: &program,
        ids: Vec::new(),
        spans: Vec::new(),
    };
    walk.list(program.statements, None);
    let mut ranges = vec![Vec::new(); walk.ids.len()];
    for &range in &program.dropped_ranges {
        let Some(owner) = range_owner(&walk.spans, range) else {
            panic!("{source}: no statement holds {range:?}");
        };
        let span = walk.spans[owner].0;
        assert!(
            span.start <= range.start && range.end <= span.end,
            "{source}"
        );
        ranges[owner].push(range);
    }
    let text = |span: Span| source[span.start as usize..span.end as usize].to_string();
    let mut all = Vec::new();
    for (index, &id) in walk.ids.iter().enumerate() {
        let statement = &program.pools.stmts[id];
        let found = statement_operands(
            statement,
            &program.pools.stmts,
            &ranges[index],
            &tokens,
            source,
        );
        assert!(!found.truncated, "{source}");
        for operand in found.operands {
            assert_eq!(operand.written, text(operand.span), "{source}");
            let head = text(statement.span);
            let head = head.split_whitespace().next().unwrap_or_default();
            all.push((head.to_string(), operand.written.to_string(), operand.place));
        }
    }
    all
}

/// The qualified names among the operands, which are the ones a test is about.
#[track_caller]
fn qualified(source: &str) -> Vec<(String, String, Operand)> {
    let mut all = operands(source);
    all.retain(|(_, name, _)| name.contains('.'));
    all
}

fn entry(head: &str, name: &str, place: Operand) -> (String, String, Operand) {
    (head.to_string(), name.to_string(), place)
}

#[test]
fn a_form_that_the_table_names_gives_the_positions_of_its_row() {
    assert_eq!(
        operands("DEFINE QUERY q FOR dba.acct."),
        [entry("DEFINE", "dba.acct", O::Record)]
    );
    assert_eq!(
        operands("DEFINE QUERY q FOR acct FIELDS (kb kc), onlyb."),
        [
            entry("DEFINE", "acct", O::Record),
            entry("DEFINE", "onlyb", O::Record),
        ]
    );
    assert_eq!(
        operands("INSERT dba.acct EXCEPT dba.acct.ka WITH FRAME f."),
        [
            entry("INSERT", "dba.acct", O::Record),
            entry("INSERT", "dba.acct.ka", O::Tail),
        ]
    );
    assert_eq!(
        operands("RAW-TRANSFER BUFFER dba.acct TO BUFFER dbb.acct."),
        [
            entry("RAW-TRANSFER", "dba.acct", O::Source),
            entry("RAW-TRANSFER", "dbb.acct", O::Target),
        ]
    );
    // The field list ends at WITH, so the frame name is no operand.
    assert_eq!(
        operands("UNDERLINE dba.acct.ka dbb.acct.kb WITH FRAME f."),
        [
            entry("UNDERLINE", "dba.acct.ka", O::Field),
            entry("UNDERLINE", "dbb.acct.kb", O::Field),
        ]
    );
    assert_eq!(
        operands("CHOOSE FIELD dba.acct.ka WITH FRAME f."),
        [entry("CHOOSE", "dba.acct.ka", O::Field)]
    );
}

#[test]
fn the_items_of_a_frame_are_fields_up_to_its_options() {
    assert_eq!(
        qualified(
            "DEFINE FRAME f dba.acct.ka VALIDATE(CAN-FIND(dbb.onlyb), \"x\") acct.kb \
             WITH TITLE dbb.acct.kb."
        ),
        [
            entry("DEFINE", "dba.acct.ka", O::Field),
            entry("DEFINE", "dbb.onlyb", O::Tail),
            entry("DEFINE", "acct.kb", O::Field),
            entry("DEFINE", "dbb.acct.kb", O::Tail),
        ]
    );
}

#[test]
fn open_query_gives_its_record_its_clauses_and_its_joins() {
    assert_eq!(
        operands(
            "OPEN QUERY q FOR EACH dba.acct WHERE dba.acct.ka = f(1, 2), \
             EACH dbb.acct OF dba.acct BY dbb.acct.kb."
        )
        .into_iter()
        .filter(|(_, name, _)| name.contains('.'))
        .collect::<Vec<_>>(),
        [
            entry("OPEN", "dba.acct", O::Record),
            entry("OPEN", "dba.acct.ka", O::Where),
            entry("OPEN", "dbb.acct", O::Phrase),
            entry("OPEN", "dba.acct", O::Phrase),
            entry("OPEN", "dbb.acct.kb", O::By),
        ]
    );
}

#[test]
fn a_statement_that_is_not_modelled_gives_every_run() {
    // QUERY, NEW, SHARED and FOR are reserved words, which name no table.
    assert_eq!(
        operands("DEFINE NEW SHARED QUERY q FOR dba.acct."),
        [
            entry("DEFINE", "q", O::Record),
            entry("DEFINE", "dba.acct", O::Record),
        ]
    );
    assert_eq!(
        qualified("DELETE FROM dba.acct WHERE dba.acct.ka = 1."),
        [
            entry("DELETE", "dba.acct", O::Record),
            entry("DELETE", "dba.acct.ka", O::Record),
        ]
    );
}

#[test]
fn an_sql_update_gives_every_run_record_included() {
    assert_eq!(
        qualified("UPDATE dba.acct SET ka = 1 WHERE dba.acct.k = 0."),
        [
            entry("UPDATE", "dba.acct", O::Record),
            entry("UPDATE", "dba.acct.k", O::Record),
        ]
    );
    assert_eq!(operands("UPDATE dba.acct."), []);
}

#[test]
fn a_tail_gives_its_runs() {
    let editing = "UPDATE dba.acct.ka WITH FRAME f EDITING: FIND FIRST dbb.acct. END.";
    assert_eq!(qualified(editing), [entry("UPDATE", "dbb.acct", O::Tail)]);
    assert_eq!(
        qualified("DEFINE BROWSE b QUERY q DISPLAY dba.acct.ka."),
        [entry("DEFINE", "dba.acct.ka", O::Tail)]
    );
    // A colon gives the name of an attribute, which names no table.
    let attribute = operands("ENABLE dba.acct.ka WITH FRAME f TITLE hb:PRIVATE-DATA.");
    let names: Vec<&str> = attribute.iter().map(|(_, name, _)| name.as_str()).collect();
    assert_eq!(names, ["f", "hb"]);
}

#[test]
fn a_join_name_is_a_header_record_and_its_phrase_is_a_phrase() {
    assert_eq!(
        qualified("FOR EACH dba.onlya, EACH dbb.acct BY dbb.acct.kb: END."),
        [entry("FOR", "dbb.acct.kb", O::Tail)]
    );
    assert_eq!(
        qualified("FOR EACH dba.onlya, EACH dbb.acct WHERE dbb.acct.kb = 1: END."),
        [entry("FOR", "dbb.acct.kb", O::Phrase)]
    );
}

#[test]
fn an_of_operand_that_the_ast_holds_is_of() {
    assert_eq!(
        operands("FIND FIRST dba.q OF dba.p."),
        [entry("FIND", "dba.p", O::Of)]
    );
    assert_eq!(
        operands("FOR EACH dba.q OF dba.p: END."),
        [entry("FOR", "dba.p", O::Of)]
    );
}

#[test]
fn a_bare_name_right_after_by_in_a_for_header_is_a_by_operand() {
    assert_eq!(
        operands("FOR EACH dba.acct BY ka: END."),
        [entry("FOR", "ka", O::By)]
    );
}

#[test]
fn raw_transfer_names_its_fields_and_buffers() {
    assert_eq!(
        qualified("RAW-TRANSFER FIELD dba.acct.ka TO BUFFER dbb.acct."),
        [
            entry("RAW-TRANSFER", "dba.acct.ka", O::Field),
            entry("RAW-TRANSFER", "dbb.acct", O::Target),
        ]
    );
    assert_eq!(
        qualified("RAW-TRANSFER BUFFER dba.acct TO FIELD dbb.acct.kb."),
        [
            entry("RAW-TRANSFER", "dba.acct", O::Source),
            entry("RAW-TRANSFER", "dbb.acct.kb", O::Field),
        ]
    );
}

#[test]
fn an_of_operand_of_open_query_is_a_phrase() {
    assert_eq!(
        qualified("OPEN QUERY q FOR EACH dba.p OF dba.q."),
        [
            entry("OPEN", "dba.p", O::Record),
            entry("OPEN", "dba.q", O::Phrase),
        ]
    );
}

#[test]
fn a_do_or_repeat_header_is_read_once_for_the_header() {
    // The range of the PRESELECT phrase lies on the FIND, and is the DO's.
    let source = "DO PRESELECT EACH dba.acct WHERE dba.acct.ka > 0: FIND FIRST dbb.acct. END.";
    assert_eq!(qualified(source), [entry("DO", "dba.acct.ka", O::Phrase)]);
    for source in [
        "REPEAT i = 1 TO dba.acct.ka: DISPLAY 1. END.",
        "REPEAT i = 1 TO dba.acct.ka: END.",
        // The AST holds these, and the header's text is read all the same.
        "DO i = 1 TO dba.acct.ka: END.",
        "DO WHILE dba.acct.ka > 0: END.",
        "REPEAT WHILE dba.acct.ka > 0: END.",
        "DO STOP-AFTER dba.acct.ka: DISPLAY 1. END.",
        "DO STOP-AFTER dba.acct.ka: END.",
        "DO PRESELECT EACH dba.onlya WHILE TRUE BY dba.acct.ka: DISPLAY 1. END.",
        "DO PRESELECT EACH dba.onlya WHILE TRUE BY dba.acct.ka: END.",
    ] {
        let found = qualified(source);
        assert_eq!(found.len(), 1, "{source}: {found:?}");
        let (head, name, place) = &found[0];
        assert!(head == "DO" || head == "REPEAT", "{source}: {head}");
        assert_eq!(
            (name.as_str(), *place),
            ("dba.acct.ka", O::Tail),
            "{source}"
        );
    }
}

#[test]
fn a_dropped_range_is_read_for_the_statement_that_holds_it() {
    let found = "CAN-FIND(FIRST dba.p OF dbb.q)";
    let editing = "UPDATE v WITH FRAME f EDITING: READKEY. END.";
    let cases = [
        (format!("IF {found} THEN DISPLAY 1."), "IF"),
        (format!("IF {found} THEN DO: DISPLAY 1. END."), "IF"),
        (format!("IF {found} THEN DO: END."), "IF"),
        (format!("IF {found} THEN {editing}"), "IF"),
        (
            format!("CASE {found}: WHEN TRUE THEN DISPLAY 1. END CASE."),
            "CASE",
        ),
        (format!("CASE {found}: END CASE."), "CASE"),
        (
            format!("FOR EACH dba.invoice WHERE {found}: DISPLAY 1. END."),
            "FOR",
        ),
        (format!("FOR EACH dba.invoice WHERE {found}: END."), "FOR"),
        (
            format!("FOR EACH dba.invoice WHERE {found}: {editing} END."),
            "FOR",
        ),
    ];
    for (source, head) in cases {
        let found = qualified(&source);
        let dropped: Vec<_> = found
            .iter()
            .filter(|(_, name, _)| name == "dbb.q")
            .collect();
        assert_eq!(dropped, [&entry(head, "dbb.q", O::Tail)], "{source}");
    }
    let by = "FOR EACH dba.acct BY dba.acct.ka: DISPLAY 1. END.";
    assert_eq!(qualified(by), [entry("FOR", "dba.acct.ka", O::Tail)]);
}

#[test]
fn a_range_that_no_statement_holds_is_a_tail() {
    let statements = [
        (Span { start: 0, end: 10 }, None),
        (Span { start: 2, end: 5 }, Some(0)),
        (Span { start: 20, end: 30 }, None),
    ];
    // The statement that starts last before the range has ended.
    assert_eq!(range_owner(&statements, Span { start: 6, end: 8 }), Some(0));
    assert_eq!(range_owner(&statements, Span { start: 3, end: 4 }), Some(1));
    assert_eq!(range_owner(&statements, Span { start: 12, end: 14 }), None);

    let source = "x dbb.q y";
    let tokens = oxabl_lexer::tokenize(source);
    let found = range_operands(Span { start: 2, end: 7 }, &tokens, source);
    assert_eq!(found.operands.len(), 1);
    assert_eq!(found.operands[0].written, "dbb.q");
    assert_eq!(found.operands[0].place, O::Tail);
}

#[test]
fn a_statement_past_the_cap_is_truncated() {
    let statement = |count: usize| {
        let columns = " dba.acct.ka".repeat(count);
        format!("DEFINE BROWSE b QUERY q DISPLAY{columns}.")
    };
    let read = |source: &str| {
        let program = parse(source);
        let tokens = oxabl_lexer::tokenize(source);
        let id = program.pools.stmts.list(program.statements)[0];
        let found = statement_operands(
            &program.pools.stmts[id],
            &program.pools.stmts,
            &[],
            &tokens,
            source,
        );
        (found.operands.len(), found.truncated)
    };
    // The words of the statement that are not reserved are operands too.
    let (under, truncated) = read(&statement(OPERANDS_MAX - 8));
    assert!(under > OPERANDS_MAX - 8 && !truncated, "{under}");
    assert_eq!(read(&statement(OPERANDS_MAX + 2)), (OPERANDS_MAX, true));
}

/// The form of a statement that the parser skips comes from its first words.
#[test]
fn a_skipped_statement_has_the_form_of_its_first_words() {
    for (source, expected) in [
        ("DEFINE QUERY q FOR acct.", StatementForm::DefineQuery),
        (
            "OPEN QUERY q FOR EACH acct SOMETHING-NEW.",
            StatementForm::OpenQuery,
        ),
        ("DELETE FROM acct.", StatementForm::SqlDml),
        ("RAW-TRANSFER acct TO r.", StatementForm::RawTransfer),
    ] {
        let program = parse(source);
        let statement = program.top_level().next().expect("a statement");
        assert!(
            matches!(statement.kind, StatementKind::Skipped { .. }),
            "{source}: {statement:?}"
        );
        let tokens = oxabl_lexer::tokenize(source);
        assert_eq!(StatementForm::of(statement, &tokens), expected, "{source}");
    }
}
