//! What the parser keeps of a statement for the binding of default buffers:
//! the records of a `DO` or `REPEAT` header, the joins of a `FOR` header, the
//! first words of a statement it skips and the ranges it drops.

use oxabl_ast::{HeaderStrength, Lead, Span, Statement, StatementKind};
use oxabl_parser::{Program, try_parse};

#[track_caller]
fn parse(source: &str) -> Program {
    let program = match try_parse(source) {
        Ok(program) => program,
        Err(err) => panic!("the parser must not panic: {err:?}"),
    };
    assert!(
        program.errors.is_empty(),
        "{source}: unexpected parse errors: {:?}",
        program.errors
    );
    program
}

fn text(source: &str, span: Span) -> &str {
    &source[span.start as usize..span.end as usize]
}

fn first(program: &Program) -> &Statement {
    let Some(statement) = program.top_level().next() else {
        panic!("the source has no statement");
    };
    statement
}

/// Each record of the header of the first statement: name, strength and the
/// text of its phrase.
#[track_caller]
fn header(source: &str) -> Vec<(String, HeaderStrength, String)> {
    let program = parse(source);
    let records = match &first(&program).kind {
        StatementKind::Do { records, .. } | StatementKind::Repeat { records, .. } => *records,
        other => panic!("{source}: not a DO or REPEAT: {other:?}"),
    };
    let records = program.pools.stmts.header_records(records);
    records
        .iter()
        .map(|record| {
            let name = program.ident(record.name).to_string();
            assert_eq!(name, text(source, record.name.span), "{source}");
            let phrase = text(source, record.phrase).to_string();
            (name, record.strength, phrase)
        })
        .collect()
}

#[test]
fn do_for_and_repeat_for_give_strong_records_named_whole() {
    let strong = |name: &str| (name.to_string(), HeaderStrength::Strong, name.to_string());
    assert_eq!(
        header("DO FOR dba.acct, dbb.acct: END."),
        [strong("dba.acct"), strong("dbb.acct")]
    );
    assert_eq!(header("REPEAT FOR dba.acct: END."), [strong("dba.acct")]);
    assert_eq!(header("DO TRANSACTION FOR acct: END."), [strong("acct")]);
    assert_eq!(header("DO WHILE TRUE: LEAVE. END."), []);
    assert_eq!(header("REPEAT: LEAVE. END."), []);
}

#[test]
fn preselect_phrases_of_a_do_or_repeat_header_are_records() {
    let preselect = |name: &str, phrase: &str| {
        (
            name.to_string(),
            HeaderStrength::Preselect,
            phrase.to_string(),
        )
    };
    assert_eq!(
        header("DO PRESELECT EACH dba.acct WHERE dba.acct.k > 0: END."),
        [preselect("dba.acct", "EACH dba.acct WHERE dba.acct.k > 0")]
    );
    assert_eq!(
        header("REPEAT PRESELECT EACH dba.acct, EACH dbb.onlyb: LEAVE. END."),
        [
            preselect("dba.acct", "EACH dba.acct"),
            preselect("dbb.onlyb", "EACH dbb.onlyb"),
        ]
    );
    // The sort group is of the clause, not of the last phrase.
    assert_eq!(
        header("DO PRESELECT FIRST dba.item NO-LOCK BY dba.item.k: END."),
        [preselect("dba.item", "FIRST dba.item NO-LOCK")]
    );
}

#[test]
fn for_each_keeps_each_joined_record_whole() {
    let source = "FOR EACH dba.onlya, EACH dbb.acct OF dba.onlya WHERE dbb.acct.k = 1, \
                  FIRST dba.item: END.";
    let program = parse(source);
    let StatementKind::ForEach { buffer, joins, .. } = &first(&program).kind else {
        panic!("not a FOR EACH: {:?}", first(&program).kind);
    };
    assert_eq!(program.ident(*buffer), "dba.onlya");
    let joins: Vec<(&str, &str)> = program
        .pools
        .stmts
        .join_records(*joins)
        .iter()
        .map(|join| (program.ident(join.name), text(source, join.phrase)))
        .collect();
    assert_eq!(
        joins,
        [
            (
                "dbb.acct",
                "EACH dbb.acct OF dba.onlya WHERE dbb.acct.k = 1"
            ),
            ("dba.item", "FIRST dba.item"),
        ]
    );
    // The joins stay in the tail too, as before.
    let Some(tail) = first(&program).skipped_tail.as_deref() else {
        panic!("the FOR EACH has no tail");
    };
    assert!(text(source, tail.span).starts_with(", EACH dbb.acct"));
}

/// The leading words of the skipped statement that `source` is.
#[track_caller]
fn leads(source: &str) -> [Lead; 2] {
    let program = parse(source);
    match &first(&program).kind {
        StatementKind::Skipped { lead, .. } => *lead,
        other => panic!("{source}: not skipped: {other:?}"),
    }
}

#[test]
fn a_skipped_statement_keeps_its_first_two_words() {
    for (source, expected) in [
        ("DEFINE QUERY q FOR acct.", [Lead::Define, Lead::Query]),
        (
            "DEFINE NEW SHARED QUERY q FOR acct.",
            [Lead::Define, Lead::Other],
        ),
        (
            "OPEN QUERY q FOR EACH acct SOMETHING-NEW.",
            [Lead::Open, Lead::Query],
        ),
        ("INSERT acct.", [Lead::Insert, Lead::Other]),
        (
            "INSERT INTO acct (k) VALUES (1).",
            [Lead::Insert, Lead::Into],
        ),
        (
            "INSERT /* c */ INTO acct (k) VALUES (1).",
            [Lead::Insert, Lead::Into],
        ),
        ("DELETE FROM acct.", [Lead::Delete, Lead::From]),
        ("RAW-TRANSFER acct TO r.", [Lead::RawTransfer, Lead::Other]),
        ("SELECT * FROM acct.", [Lead::Select, Lead::Other]),
        ("UNDERLINE acct.k.", [Lead::Underline, Lead::Other]),
    ] {
        assert_eq!(leads(source), expected, "{source}");
    }
}

fn dropped<'a>(source: &'a str, program: &Program) -> Vec<&'a str> {
    program
        .dropped_ranges
        .iter()
        .map(|&range| text(source, range))
        .collect()
}

#[test]
fn the_program_lists_each_dropped_range() {
    let source = "DO PRESELECT EACH dba.acct WHERE dba.acct.k > 0: FIND FIRST dbb.acct. END.";
    let program = parse(source);
    // Two ranges overlap here, the `WHERE` expression in its phrase, and are one.
    assert_eq!(
        dropped(source, &program),
        ["PRESELECT EACH dba.acct WHERE dba.acct.k > 0"]
    );
    // The statement that holds the range keeps it, as before.
    let mut nodes = program.pools.stmts.nodes().iter();
    let holder = nodes.find(|s| matches!(s.kind, StatementKind::Find { .. }));
    let tail = holder.and_then(|find| find.skipped_tail.as_deref());
    assert!(tail.is_some_and(|tail| !tail.dropped.is_empty()));
}

#[test]
fn a_range_on_a_discarded_statement_stays_in_the_program() {
    // The body of EDITING is read and thrown away, so no walk reaches the
    // statement that takes the range of the condition.
    let source = "IF CAN-FIND(FIRST dba.p OF dbb.q) THEN \
                  UPDATE v WITH FRAME f EDITING: READKEY. END.";
    let program = parse(source);
    let ranges = dropped(source, &program);
    assert!(
        ranges.iter().any(|range| range.contains("dbb.q")),
        "{ranges:?}"
    );
    let mut previous = 0;
    for range in &program.dropped_ranges {
        assert!(range.start >= previous, "sorted, with no overlap");
        previous = range.end;
    }
}
