//! The `style` rule ST001 (`abbreviated-schema-name`) through the registry,
//! with its fix.

use oxabl_ast::Span;
use oxabl_common::Diagnostic;
use oxabl_semantic::SourceContext;

use super::integrity::{Setup, lines, run};

const SCHEMA: &str = "\
ADD TABLE \"customer\"
ADD FIELD \"CustNum\" OF \"customer\" AS integer
  INITIAL \"0\"
ADD FIELD \"CustName\" OF \"customer\" AS character
  INITIAL \"\"
ADD FIELD \"Region\" OF \"customer\" AS character
  INITIAL \"\"

ADD TABLE \"ordhead\"
ADD FIELD \"OrdNum\" OF \"ordhead\" AS integer
  INITIAL \"0\"
";

fn st001(src: &str) -> Vec<Diagnostic> {
    run("ST001", &Setup::with(SCHEMA), src)
}

/// The text of the written name that the finding is on.
fn at<'a>(src: &'a str, d: &Diagnostic) -> &'a str {
    &src[d.span.span.start as usize..d.span.span.end as usize]
}

/// `src` after the preferred fix of `d`.
fn fixed(src: &str, d: &Diagnostic) -> String {
    let fix = d
        .fixes
        .iter()
        .find(|f| f.preferred)
        .expect("a preferred fix");
    assert_eq!(fix.edits.len(), 1);
    let edit = &fix.edits[0];
    let span = edit.span.span;
    format!(
        "{}{}{}",
        &src[..span.start as usize],
        edit.new_text,
        &src[span.end as usize..]
    )
}

#[test]
fn an_abbreviated_field_is_reported_with_a_fix_that_writes_the_full_name() {
    // AB01.
    let src = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\n";
    let diags = st001(src);
    assert_eq!(lines(src, &diags), [2]);
    assert_eq!(at(src, &diags[0]), "CustNa");
    assert_eq!(
        diags[0].message,
        "`CustNa` is an abbreviation of `customer.CustName`: a new field or table can make it \
         ambiguous"
    );
    assert_eq!(diags[0].fixes.len(), 1);
    assert_eq!(diags[0].fixes[0].title, "Write CustName");
    assert_eq!(
        fixed(src, &diags[0]),
        "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName.\n"
    );
}

#[test]
fn a_name_written_in_full_is_silent_in_any_case() {
    let src = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustName customer.custname.\n";
    assert!(st001(src).is_empty());
}

#[test]
fn a_one_letter_abbreviation_is_reported() {
    // AB05.
    let src = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.R.\n";
    assert_eq!(lines(src, &st001(src)), [2]);
}

#[test]
fn a_prefix_of_two_fields_is_no_name_and_is_silent() {
    // AB02: the compiler refuses it with 3509.
    let src = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustN.\n";
    assert!(st001(src).is_empty());
}

#[test]
fn an_abbreviated_table_in_a_find_is_reported_with_a_fix() {
    // AB06.
    let src = "FIND FIRST cust NO-LOCK.\n";
    let diags = st001(src);
    assert_eq!(lines(src, &diags), [1]);
    assert_eq!(at(src, &diags[0]), "cust");
    assert!(
        diags[0]
            .message
            .contains("an abbreviation of the table `customer`")
    );
    assert_eq!(fixed(src, &diags[0]), "FIND FIRST customer NO-LOCK.\n");
}

#[test]
fn an_abbreviated_table_in_a_define_buffer_is_reported() {
    // AB08.
    let src = "DEFINE BUFFER b FOR cust.\n";
    let diags = st001(src);
    assert_eq!(lines(src, &diags), [1]);
    assert_eq!(fixed(src, &diags[0]), "DEFINE BUFFER b FOR customer.\n");
}

#[test]
fn an_abbreviated_field_in_a_where_and_in_an_assign_is_reported() {
    // AB09 and AB10.
    let src = "\
FIND FIRST customer WHERE customer.CustNa = \"x\" NO-LOCK NO-ERROR.
DO TRANSACTION:
    ASSIGN customer.CustNa = \"y\".
END.
";
    assert_eq!(lines(src, &st001(src)), [1, 3]);
}

#[test]
fn an_unqualified_abbreviation_is_reported_with_a_fix() {
    // AB03 compiles: the bare word is the field of the buffer the file names.
    let src = "FIND FIRST customer NO-LOCK.\nDISPLAY CustNa.\n";
    let diags = st001(src);
    assert_eq!(lines(src, &diags), [2]);
    assert_eq!(at(src, &diags[0]), "CustNa");
    assert_eq!(
        fixed(src, &diags[0]),
        "FIND FIRST customer NO-LOCK.\nDISPLAY CustName.\n"
    );
}

#[test]
fn a_qualified_abbreviation_keeps_its_fix_when_the_file_declares_the_full_name() {
    let src = "\
DEFINE VARIABLE custname AS CHARACTER NO-UNDO.
FIND FIRST customer NO-LOCK.
DISPLAY customer.CustNa.
";
    let diags = st001(src);
    assert_eq!(diags.len(), 1);
    assert_eq!(diags[0].fixes.len(), 1);
}

#[test]
fn a_temp_table_field_is_silent() {
    // AB13: a temp-table is not a schema name, and it hides the schema table
    // of the same name.
    let src = "\
DEFINE TEMP-TABLE customer NO-UNDO
    FIELD CustName AS CHARACTER.
CREATE customer.
DISPLAY customer.CustNa.
";
    assert!(st001(src).is_empty());
}

#[test]
fn a_name_in_an_include_has_a_finding_and_no_fix() {
    let src = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\nDISPLAY customer.Reg.\n";
    let second = u32::try_from(src.find("DISPLAY customer.Reg").unwrap()).unwrap();
    let region = [Span {
        start: second,
        end: u32::try_from(src.len()).unwrap(),
    }];
    let setup = Setup {
        includes: &region,
        ..Setup::with(SCHEMA)
    };
    let diags = run("ST001", &setup, src);
    assert_eq!(lines(src, &diags), [2, 3]);
    assert_eq!(diags[0].fixes.len(), 1);
    assert!(diags[1].fixes.is_empty());
}

#[test]
fn no_schema_a_missing_table_and_a_recovered_parse_are_silent() {
    let src = "FIND FIRST customer NO-LOCK.\nDISPLAY customer.CustNa.\n";
    let none = Setup {
        schema: None,
        context: SourceContext::CompilationUnit,
        recovered: false,
        includes: &[],
        elided_includes: &[],
    };
    assert!(run("ST001", &none, src).is_empty());
    assert!(st001("FIND FIRST nosuch NO-LOCK.\nDISPLAY nosuch.Abc.\n").is_empty());
    let recovered = Setup {
        recovered: true,
        ..Setup::with(SCHEMA)
    };
    assert!(run("ST001", &recovered, &format!("{src}DO:\nEND.\nDO:\n")).is_empty());
}

#[test]
fn a_buffer_of_a_temp_table_is_not_an_abbreviation_of_a_table() {
    // `cust` is a temp-table here: the schema's `customer` is another table.
    let src = "\
DEFINE TEMP-TABLE cust NO-UNDO FIELD x AS CHARACTER.
DEFINE BUFFER bc FOR cust.
FIND FIRST bc NO-LOCK NO-ERROR.
FIND FIRST cust NO-LOCK NO-ERROR.
";
    assert!(st001(src).is_empty(), "{:?}", st001(src));
}

#[test]
fn an_abbreviated_table_in_a_qualifier_a_create_and_a_delete_is_reported() {
    // AB07, and the statements that name a table without reading it.
    let src = "\
FIND FIRST customer NO-LOCK.
DISPLAY custo.CustName.
DO TRANSACTION:
    CREATE custo.
    DELETE custo.
END.
";
    let diags = st001(src);
    assert_eq!(lines(src, &diags), [2, 4, 5]);
    assert!(diags.iter().all(|d| at(src, d) == "custo"));
    let fixed_src = fixed(src, &diags[0]);
    assert!(
        fixed_src.contains("DISPLAY customer.CustName."),
        "{fixed_src}"
    );
}

#[test]
fn a_qualifier_that_names_a_buffer_is_not_reported() {
    let src = "\
DEFINE BUFFER cu FOR customer.
FIND FIRST cu NO-LOCK.
DISPLAY cu.CustName.
";
    assert!(st001(src).is_empty(), "{:?}", st001(src));
}

#[test]
fn an_include_that_did_not_arrive_leaves_the_file_unjudged() {
    // The missing text may define `custo` as a temp-table: the rule is silent
    // and offers no fix, and the control without the include reports.
    let src = "FIND FIRST custo NO-LOCK.\nDISPLAY custo.CustName.\n";
    assert_eq!(lines(src, &st001(src)), [1, 2]);
    let missing = Setup {
        elided_includes: &[0],
        ..Setup::with(SCHEMA)
    };
    assert!(run("ST001", &missing, src).is_empty());
}

#[test]
fn an_abbreviated_table_is_silent_when_an_include_did_not_arrive() {
    // NS1: the missing include may define a temp-table `custo`; the fix would
    // then read the database table instead of it.
    let src = "@FIND FIRST custo NO-ERROR.\nDISPLAY custo.CustName.\n";
    let at = u32::try_from(src.find('@').unwrap()).unwrap();
    let text = src.replacen('@', "", 1);
    let setup = Setup {
        elided_includes: &[at],
        ..Setup::with(SCHEMA)
    };
    assert!(
        run("ST001", &setup, &text).is_empty(),
        "{:?}",
        run("ST001", &setup, &text)
    );
    // Control: with the include read, the same text is reported.
    assert_eq!(st001(&text).len(), 2, "{:?}", st001(&text));
}

#[test]
fn an_abbreviated_table_is_silent_when_the_file_defines_the_full_name_as_a_temp_table() {
    // `custo` may mean the temp-table `customer`; the fix would write a name
    // that the file defines, and read another table than the finding names.
    let src = "\
DEFINE TEMP-TABLE customer NO-UNDO FIELD x AS INTEGER.
FIND FIRST custo NO-LOCK NO-ERROR.
IF AVAILABLE custo THEN DISPLAY custo.CustName.
";
    assert!(st001(src).is_empty(), "{:?}", st001(src));
    // Control: the same program without the temp-table is reported.
    let plain = src.lines().skip(1).collect::<Vec<_>>().join("\n");
    assert_eq!(st001(&plain).len(), 2, "{:?}", st001(&plain));
}

#[test]
fn an_abbreviated_table_is_silent_when_the_file_defines_the_full_name_as_a_buffer() {
    for define in [
        "DEFINE WORK-TABLE customer FIELD x AS INTEGER.",
        "DEFINE BUFFER customer FOR ordhead.",
    ] {
        let src = format!("{define}\nFIND FIRST cust NO-LOCK NO-ERROR.\n");
        assert!(st001(&src).is_empty(), "{define}: {:?}", st001(&src));
    }
}

#[test]
fn another_declared_name_does_not_silence_a_table_name() {
    // The buffer has another name than the table.
    let src = "DEFINE BUFFER cu FOR ordhead.\nFIND FIRST cust NO-LOCK NO-ERROR.\n";
    assert_eq!(st001(src).len(), 1, "{:?}", st001(src));
}
