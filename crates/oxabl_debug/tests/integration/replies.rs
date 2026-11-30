//! Every frame of the observed protocol, parsed into its typed form, and frames of the wrong
//! shape.

use oxabl_debug::{
    Access, Encoding, ListedBreakpoint, MemberKind, ParseReason, REFUSED_LINE, Reply, StatusKind,
    Value, parse_frame, parse_reply,
};

use crate::rig::must;

fn parse(frame: &str) -> Reply {
    must(parse_reply(frame))
}

#[test]
fn the_frames_without_a_table() {
    assert_eq!(parse("MSG_DISPLAY"), Reply::Display);
    assert_eq!(parse("MSG_ENTER;"), Reply::Enter);
    assert_eq!(parse("MSG_EXIT;"), Reply::Exit);
}

#[test]
fn a_listing_has_its_file_its_ids_and_its_breakpoints() {
    let Reply::Listing(listing) =
        parse("MSG_LISTING;/work/inc1.i;dbg1.p (LOCAL);/work/inc1.i;14829;3;2;2;1;-11;2;-11;3")
    else {
        panic!("not a listing");
    };
    assert_eq!(listing.file, "/work/inc1.i");
    assert_eq!(listing.title, "dbg1.p (LOCAL)");
    assert_eq!(listing.id, 14829);
    assert_eq!(listing.stopped_line, 2);
    assert_eq!(
        listing.breakpoints,
        [
            ListedBreakpoint { line: 2, id: 1 },
            ListedBreakpoint {
                line: REFUSED_LINE,
                id: 2
            },
            ListedBreakpoint {
                line: REFUSED_LINE,
                id: 3
            },
        ]
    );
}

#[test]
fn a_listing_whose_count_does_not_fit_its_fields_is_malformed() {
    for frame in [
        "MSG_LISTING;/work/t1.p;t1.p (LOCAL);/work/t1.p;1;2;0;36;1",
        "MSG_LISTING;/work/t1.p;t1.p (LOCAL);/work/t1.p;1;0;0;36;1",
        // The form with no IDE setting has four fields.
        "MSG_LISTING;dbg_t1_00vbwxc2;t1.p (LOCAL);0;0",
        "MSG_LISTING;/work/t1.p;t1.p (LOCAL);/work/t1.p;x;0;0",
    ] {
        let error = parse_reply(frame).expect_err(frame);
        assert!(
            matches!(error.reason, ParseReason::Malformed { .. }),
            "{frame}"
        );
        assert_eq!(error.frame, frame);
    }
}

#[test]
fn statuses() {
    let Reply::Status(status) = parse("MSG_STATUS;\nStopped at 16 in Greet Child. (3061)\n") else {
        panic!("not a status");
    };
    assert_eq!(status.number, Some(3061));
    assert_eq!(
        status.kind,
        StatusKind::Stopped {
            line: 16,
            location: "Greet Child".to_owned()
        }
    );
    let Reply::Status(status) = parse("MSG_STATUS;\nInterrupted at 5 in loop.p. (20599)\n") else {
        panic!("not a status");
    };
    assert_eq!(
        status.kind,
        StatusKind::Interrupted {
            line: 5,
            location: "loop.p".to_owned()
        }
    );
    let Reply::Status(status) = parse("MSG_STATUS;\nProcedure call stack is empty. (3066)\n")
    else {
        panic!("not a status");
    };
    assert_eq!(status.kind, StatusKind::EmptyStack);
    // A text this crate does not read stays a text.
    let Reply::Status(status) = parse("MSG_STATUS;\nGestoppt bei 16 in dbg1.p. (3061)\n") else {
        panic!("not a status");
    };
    assert_eq!(status.kind, StatusKind::Other);
    assert_eq!(status.text, "Gestoppt bei 16 in dbg1.p. (3061)");
}

#[test]
fn a_stack_has_its_frames_oldest_first() {
    let Reply::StackIde(frames) = parse(
        "STACK-IDE;\nN;5;*LOCAL*;N;/work/wrap.p;/work/wrap.p;*NO_LABEL*;/work/wrap.p;5;\nY;16;*LOCAL*;Y;Child.cls;Child;Greet;Child.cls;16;\n\n",
    ) else {
        panic!("not a stack");
    };
    assert_eq!(frames.len(), 2);
    assert!(!frames[0].internal);
    assert_eq!(frames[0].procedure, "*NO_LABEL*");
    assert!(frames[1].current);
    assert!(frames[1].internal);
    assert_eq!(frames[1].program, "Child");
    assert_eq!(frames[1].procedure, "Greet");
}

#[test]
fn the_text_stack_is_kept_as_it_is() {
    assert_eq!(
        parse("STACK;\n    wrap.p(  )[wrap.p:5];\n--> dbg1.p(  )[dbg1.p:62];\n\n"),
        Reply::StackText("\n    wrap.p(  )[wrap.p:5];\n--> dbg1.p(  )[dbg1.p:62];\n\n".to_owned())
    );
}

#[test]
fn the_empty_tables() {
    assert_eq!(parse("MSG_PARAMETERS;\n"), Reply::Parameters(vec![]));
    assert_eq!(parse("MSG_DATASETS;\n"), Reply::Datasets(vec![]));
    assert_eq!(parse("MSG_VARIABLES;\n"), Reply::Variables(vec![]));
}

#[test]
fn temp_tables_and_datasets_have_a_name_and_a_kind() {
    let Reply::TempTables(rows) = parse("MSG_TEMPTABLES;\nttOrder;TEMP-TABLE;\n") else {
        panic!("not temp-tables");
    };
    assert_eq!(
        (rows[0].name.as_str(), rows[0].kind.as_str()),
        ("ttOrder", "TEMP-TABLE")
    );
    let Reply::Datasets(rows) = parse("MSG_DATASETS;\ndsOrder;DATASET;\n") else {
        panic!("not datasets");
    };
    assert_eq!(rows[0].name, "dsOrder");
}

#[test]
fn every_kind_of_value_in_a_variable_row() {
    let frame = "MSG_VARIABLES;\n\
        a;INTEGER;?;V;0;RW;0;\n\
        b;LOGICAL;?;V;0;RW;yes;\n\
        c;DATE;?;V;0;RW;01/15/26;\n\
        d;DATETIME;?;V;0;RW;\"01/15/2026 10:20:30.000\";\n\
        e;LONGCHAR;?;V;0;R;\u{12}15(9) \"long text\";\n\
        f;RAW;?;V;0;R;00 00 4b ...;\n\
        g;MEMPTR;?;V;0;R;(4) 00 00 00 00 ;\n\
        h;HANDLE;?;V;0;RW;1002;\n\
        i;CHARACTER;?;V;0;RW;\u{12}2\"\";\n";
    let Reply::Variables(rows) = parse(frame) else {
        panic!("not variables");
    };
    let values: Vec<Value> = rows.into_iter().map(|row| row.value).collect();
    assert_eq!(
        values,
        [
            Value::Bare("0".to_owned()),
            Value::Bare("yes".to_owned()),
            Value::Bare("01/15/26".to_owned()),
            Value::Text("01/15/2026 10:20:30.000".to_owned()),
            Value::LongText {
                size: 9,
                preview: "long text".to_owned()
            },
            Value::Bare("00 00 4b ...".to_owned()),
            Value::Bare("(4) 00 00 00 00 ".to_owned()),
            Value::Bare("1002".to_owned()),
            Value::Text(String::new()),
        ]
    );
}

#[test]
fn a_long_text_keeps_its_size_and_the_start_of_it() {
    let preview = format!("{}...", "y".repeat(256));
    let frame = format!("MSG_VARIABLES;\nl;LONGCHAR;?;V;0;R;\u{12}270(210000) \"{preview}\";\n");
    let Reply::Variables(rows) = parse(&frame) else {
        panic!("not variables");
    };
    assert_eq!(
        rows[0].value,
        Value::LongText {
            size: 210_000,
            preview
        }
    );
}

#[test]
fn a_member_row_reads_its_kind_and_a_class_info_its_members() {
    let Reply::ClassInfo(info) = parse(
        "MSG_CLASSINFO;2;oKid;Progress.Lang.Object;N;NULL;P;Next-Sibling;Progress.Lang.Object;1;R;1005  (Class Progress.Lang.AppError);P;Prev-Sibling;Progress.Lang.Object;1;R;?;\n",
    ) else {
        panic!("not class info");
    };
    assert_eq!(info.depth, 2);
    assert_eq!(info.base, None);
    assert_eq!(info.members.len(), 2);
    assert_eq!(info.members[0].kind, MemberKind::Property);
    assert_eq!(info.members[0].access, Access::ReadOnly);
    assert_eq!(info.members[1].value, Value::Unknown);

    let Reply::ClassInfo(info) = parse("MSG_CLASSINFO;0;oKid;Child;Y;Base;\n") else {
        panic!("not class info");
    };
    assert_eq!(info.base.as_deref(), Some("Base"));
    assert!(info.members.is_empty());
}

#[test]
fn a_frame_over_a_utf8_session_that_is_not_utf8_is_undecodable() {
    let error = parse_frame(b"MSG_ENTER;\xff", Encoding::Utf8).expect_err("not UTF-8");
    assert!(matches!(error.reason, ParseReason::Undecodable(_)));
    assert!(parse_frame(b"MSG_ENTER;", Encoding::Utf8).is_ok());
}

#[test]
fn frames_of_the_wrong_shape_are_errors_that_name_the_frame() {
    let cases = [
        "",
        "MSG_UNKNOWN;x",
        "just some text",
        "MSG_ENTER;with a payload",
        "MSG_VARIABLES;\na;INTEGER;?;X;0;RW;0;\n",
        "MSG_VARIABLES;\na;INTEGER;?;V;zero;RW;0;\n",
        "MSG_VARIABLES;\na;INTEGER;?;V;0;RW;\u{12}99\"short\";\n",
        "MSG_VARIABLES;\na;INTEGER;?;V;0;RW;\u{12}\"no number\";\n",
        "MSG_VARIABLES;\na;INTEGER;?;V;0;RW;\u{12}7\"abcde\"x\n",
        "MSG_VARIABLES;\na;INTEGER;?;V;0;RW;no semicolon\n",
        "STACK-IDE;\nQ;5;*LOCAL*;N;a;b;c;d;5;\n",
        "MSG_ARRAY;a;\nx;W;1;\n",
        "MSG_CLASSINFO;0;o;C;Y;B;V;n;T;3;RW;1;\nextra;\n",
        "MSG_CLASSINFO;0;o;C;Y;B;V;n;T;7;RW;1;\n",
    ];
    for frame in cases {
        let error = parse_reply(frame).expect_err(frame);
        assert_eq!(error.frame, frame);
        assert!(!error.to_string().is_empty());
    }
}
