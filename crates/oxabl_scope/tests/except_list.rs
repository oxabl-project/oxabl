//! The `EXCEPT` list of a record statement: its names are no references and
//! no writes, and it ends where the reader knows an end.

use oxabl_scope::except::except_list;

const SCHEMA: &str = "ADD TABLE \"customer\"\n\
ADD FIELD \"CustName\" OF \"customer\" AS character\n\
ADD FIELD \"Region\" OF \"customer\" AS character\n\
ADD TABLE \"ordhead\"\n\
ADD FIELD \"OrdDate\" OF \"ordhead\" AS date\n";

/// The spans of the references of the program, as text, and the writes.
fn references(source: &str) -> (Vec<String>, Vec<String>) {
    let schema = oxabl_schema::test_support::schema_from_df(SCHEMA);
    let tokens = oxabl_lexer::tokenize(source);
    let program = oxabl_parser::Parser::new(&tokens, source).parse_program();
    assert!(program.errors.is_empty(), "{:?}", program.errors);
    let scopes =
        oxabl_scope::analyze_file(program.statements, &program.pools, source, Some(&schema));
    let text = |r: &oxabl_scope::Reference| source[r.at.start as usize..r.at.end as usize].into();
    let all = scopes.references().iter().map(text).collect();
    let writes = scopes
        .references()
        .iter()
        .filter(|r| r.write.is_some())
        .map(text)
        .collect();
    (all, writes)
}

#[test]
fn the_names_of_an_except_list_are_no_reference() {
    for head in ["UPDATE", "SET", "IMPORT"] {
        let source =
            format!("FIND FIRST customer EXCLUSIVE-LOCK.\n{head} customer EXCEPT date Region.");
        let (all, writes) = references(&source);
        assert!(
            all.iter().all(|t| t != "Region" && t != "date"),
            "{head}: {all:?}"
        );
        assert_eq!(writes, ["customer"], "{head}: the record is the one write");
    }
}

/// Run the reader over the tokens of `source`, after the first `EXCEPT`, for
/// the record `c`.
fn list(source: &str) -> (Vec<String>, bool) {
    list_of_record(source, "c")
}

/// [`list`] for the record `record`.
fn list_of_record(source: &str, record: &str) -> (Vec<String>, bool) {
    let toks: Vec<_> = oxabl_lexer::tokenize(source)
        .into_iter()
        .filter(|t| t.kind != oxabl_lexer::Kind::Eof)
        .collect();
    let at = toks
        .iter()
        .position(|t| t.kind == oxabl_lexer::Kind::Except)
        .expect("EXCEPT");
    let read = except_list(source, at + 1, record, |i| {
        toks.get(i)
            .map(|t| (t.kind, t.start as usize, t.end as usize))
    });
    let names = read
        .names
        .iter()
        .map(|n| source[toks[n.start].start as usize..toks[n.end - 1].end as usize].to_string())
        .collect();
    (names, read.complete)
}

#[test]
fn a_list_takes_keywords_dotted_names_and_subscripts() {
    assert_eq!(
        list("UPDATE c EXCEPT date db.c.f g[2] h."),
        (
            vec!["date".into(), "db.c.f".into(), "g[2]".into(), "h".into()],
            true
        )
    );
}

#[test]
fn a_list_ends_at_each_known_end() {
    for tail in [".", " NO-ERROR.", " WITH FRAME f.", " WHEN x:", ":"] {
        let (names, complete) = list(&format!("UPDATE c EXCEPT a b{tail}"));
        assert_eq!(names, ["a", "b"], "{tail}");
        assert!(complete, "{tail}");
    }
}

#[test]
fn a_list_that_ends_at_an_unknown_token_is_not_complete() {
    for tail in [" + 1.", " = 2.", " \"x\".", " (1)."] {
        let (_, complete) = list(&format!("UPDATE c EXCEPT a b{tail}"));
        assert!(!complete, "{tail}");
    }
}

#[test]
fn a_name_of_another_record_in_the_list_is_a_reference_and_ends_it_incomplete() {
    // R4: `ordhead.OrdDate` is the field of another buffer, so the list is not
    // understood: nothing is consumed, and the update of `ordhead` stays.
    let source = "FIND FIRST customer EXCLUSIVE-LOCK.\nFIND FIRST ordhead EXCLUSIVE-LOCK.\n\
                  UPDATE customer EXCEPT Region ordhead.OrdDate WITH FRAME f.";
    let (all, _) = references(source);
    assert!(all.iter().any(|t| t == "ordhead.OrdDate"), "{all:?}");
    // The names before it are not consumed either: the whole list stays as
    // the references of the statement.
    assert!(all.iter().any(|t| t == "Region"), "{all:?}");
    let (_, complete) = list_of_record(source, "customer");
    assert!(!complete);
    // The control: the same field of the record itself is a name of the list.
    let own = "FIND FIRST customer EXCLUSIVE-LOCK.\n\
               UPDATE customer EXCEPT Region customer.CustName WITH FRAME f.";
    let (names, complete) = list_of_record(own, "customer");
    assert_eq!(names, ["Region", "customer.CustName"]);
    assert!(complete);
}

#[test]
fn a_second_except_is_not_a_name() {
    let source = "UPDATE customer EXCEPT Region ordhead EXCEPT CustName WITH FRAME f.";
    assert!(!list_of_record(source, "customer").1);
}

#[test]
fn no_lobs_ends_the_list_complete() {
    let source = "IMPORT customer EXCEPT Region NO-LOBS NO-ERROR.";
    assert_eq!(
        list_of_record(source, "customer"),
        (vec!["Region".into()], true)
    );
}

/// The names of `source` after its first `EXCEPT` and the names that the list
/// skips because the target `ignored` qualifies them.
fn list_ignoring(source: &str, record: &str, ignored: &str) -> (Vec<String>, Vec<String>, bool) {
    let toks: Vec<_> = oxabl_lexer::tokenize(source)
        .into_iter()
        .filter(|t| t.kind != oxabl_lexer::Kind::Eof)
        .collect();
    let at = toks
        .iter()
        .position(|t| t.kind == oxabl_lexer::Kind::Except)
        .expect("EXCEPT");
    let read =
        oxabl_scope::except::except_list_ignoring(source, at + 1, record, Some(ignored), |i| {
            toks.get(i)
                .map(|t| (t.kind, t.start as usize, t.end as usize))
        });
    let text = |n: &std::ops::Range<usize>| {
        source[toks[n.start].start as usize..toks[n.end - 1].end as usize].to_string()
    };
    (
        read.names.iter().map(text).collect(),
        read.ignored.iter().map(text).collect(),
        read.complete,
    )
}

#[test]
fn a_name_of_the_ignored_record_leaves_the_list_and_stays_complete() {
    let (names, ignored, complete) =
        list_ignoring("BUFFER-COPY src EXCEPT a src.b t.c d.", "src", "t");
    assert_eq!(names, ["a", "src.b", "d"]);
    assert_eq!(ignored, ["t.c"]);
    assert!(complete);
    // A name of a third record still ends the list incomplete.
    let (_, _, complete) = list_ignoring("BUFFER-COPY src EXCEPT a other.c.", "src", "t");
    assert!(!complete);
    // Without an ignored record the same name is not understood.
    let (_, complete) = list_of_record("BUFFER-COPY src EXCEPT a t.c.", "src");
    assert!(!complete);
}
