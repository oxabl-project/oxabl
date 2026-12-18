//! The text helpers of the body scan, one case for each rule they hold. All
//! inputs are synthetic.

use std::borrow::Cow;

use super::*;

#[test]
fn count_markers_counts_braces_and_ampersands() {
    assert_eq!(count_markers(b""), (0, 0));
    assert_eq!(count_markers(b"a{b&c{&d}"), (2, 2));
    assert_eq!(count_markers(b"}&"), (0, 1));
    // More bytes than one block of the counters holds.
    let text = "{&x".repeat(400);
    assert_eq!(count_markers(text.as_bytes()), (400, 400));
    let braces = "{".repeat(300);
    assert_eq!(count_markers(braces.as_bytes()), (300, 0));
}

#[test]
fn holds_include_ref_wants_a_brace_and_a_name() {
    assert!(holds_include_ref("x {a.i} y"));
    assert!(holds_include_ref("{ a.i}"));
    assert!(holds_include_ref("{\"a b.i\"}"));
    assert!(holds_include_ref("{{&n}.i}"));
    assert!(!holds_include_ref("{&a}"));
    assert!(!holds_include_ref("{1}"));
    assert!(!holds_include_ref("{ &a}"));
    assert!(!holds_include_ref("a b"));
    assert!(!holds_include_ref("a{"));
    assert!(!holds_include_ref(""));
}

#[test]
fn unclosed_include_open_finds_the_brace_that_never_closes() {
    assert_eq!(unclosed_include_open("plain text"), None);
    assert_eq!(unclosed_include_open("a b"), None);
    assert_eq!(unclosed_include_open("{a.i"), Some(0));
    assert_eq!(unclosed_include_open("x {a.i"), Some(2));
    assert_eq!(unclosed_include_open("{ a.i"), Some(0));
    assert_eq!(unclosed_include_open("{a.i}"), None);
    assert_eq!(unclosed_include_open("{a.i} {b.i"), Some(6));
    assert_eq!(unclosed_include_open("~{a.i"), None);
    assert_eq!(unclosed_include_open("x ~{a.i"), None);
    assert_eq!(unclosed_include_open("{&a"), None);
    assert_eq!(unclosed_include_open("{1"), None);
    assert_eq!(unclosed_include_open("a{"), None);
}

#[test]
fn open_depth_counts_the_braces_a_tail_leaves_open() {
    assert_eq!(open_depth(""), 1);
    assert_eq!(open_depth("a"), 1);
    assert_eq!(open_depth("}"), 0);
    assert_eq!(open_depth("}}"), 0, "no deeper than none");
    assert_eq!(open_depth("{"), 2);
    assert_eq!(open_depth("{{"), 3);
    assert_eq!(open_depth("{}}"), 0);
    assert_eq!(open_depth("{}"), 1);
    assert_eq!(open_depth("~}"), 1, "an escaped brace counts for nothing");
    assert_eq!(open_depth("~{"), 1);
    assert_eq!(open_depth("~~}"), 0);
}

#[test]
fn block_comment_start_skips_strings_and_line_comments() {
    assert_eq!(block_comment_start("no comment"), None);
    assert_eq!(block_comment_start("a /* b */"), Some(2));
    assert_eq!(block_comment_start("/* b"), Some(0));
    assert_eq!(block_comment_start("'/*' x"), None);
    assert_eq!(block_comment_start("\"/*\" x"), None);
    assert_eq!(block_comment_start("\"/*\" x /* y"), Some(7));
    assert_eq!(block_comment_start("'a~'/*' /*"), Some(8));
    assert_eq!(block_comment_start("\"unended /*"), None);
    assert_eq!(block_comment_start("x // /* y"), None);
    assert_eq!(block_comment_start("a / b /* c"), Some(6));
    assert_eq!(block_comment_start("a /b /* c"), Some(5));
    assert_eq!(block_comment_start("a/ /*"), Some(3));
    assert_eq!(block_comment_start("x //* y"), None);
}

#[test]
fn strip_comments_removes_block_and_line_comments() {
    assert_eq!(strip_comments("a /* b */ c"), "a  c");
    assert_eq!(strip_comments("a /* b /* nested */ still */ c"), "a  c");
    assert_eq!(strip_comments("/* only */"), "");
    assert_eq!(strip_comments("a // b"), "a");
    assert_eq!(strip_comments("a /* b */ // c"), "a");
    assert_eq!(strip_comments("a /* b"), "a");
    assert_eq!(strip_comments("\"x /* y */\" /* z */"), "\"x /* y */\"");
    assert_eq!(strip_comments("'x // y' // z"), "'x // y'");
    assert_eq!(strip_comments("\"a~\"/* b */\" /* c */"), "\"a~\"/* b */\"");
    assert_eq!(strip_comments("a/b /* c */"), "a/b");
    assert_eq!(strip_comments("x /b // c"), "x /b");
    assert_eq!(strip_comments("\"unended // x"), "\"unended // x");
}

#[test]
fn strip_comments_borrows_a_value_without_comments() {
    for value in ["a*b", "a/b", " a / b ", "a * b ", "*/", "/", "*", ""] {
        assert!(
            matches!(strip_comments(value), Cow::Borrowed(v) if v == value),
            "{value:?}"
        );
    }
    assert!(matches!(strip_comments(" a /* b */ "), Cow::Owned(_)));
}

#[test]
fn parse_define_body_reads_name_value_and_end() {
    // `start` is where the keyword ends.
    let body = |text: &str| parse_define_body(text, 0);
    assert_eq!(body(" a 1\nX"), ("a".into(), "1".into(), 5));
    assert_eq!(body("   a    1  \nX"), ("a".into(), "1".into(), 12));
    assert_eq!(body(" a"), ("a".into(), String::new(), 2));
    assert_eq!(body(" a\nX"), ("a".into(), String::new(), 3));
    assert_eq!(body(" a-b_c.d v"), ("a-b_c.d".into(), "v".into(), 10));
    assert_eq!(body(" a 1\r\nX"), ("a".into(), "1".into(), 6));
    assert_eq!(body(" a 1\rX"), ("a".into(), "1".into(), 5));
    assert_eq!(body(" a x y z\n"), ("a".into(), "x y z".into(), 9));
    assert_eq!(body("\ta 1"), (String::new(), "\ta 1".into(), 4));
    // The start is where the keyword ends, not the start of the text.
    assert_eq!(
        parse_define_body("xxx a 1\nX", 3),
        ("a".into(), "1".into(), 8)
    );
    assert_eq!(
        parse_define_body("xxx a x ~\n y\nX", 3),
        ("a".into(), "x  y".into(), 13)
    );
    assert_eq!(
        parse_define_body("xxx a 1 &ENDIF", 3),
        ("a".into(), "1".into(), 8)
    );
}

#[test]
fn parse_define_body_joins_continued_lines() {
    let body = |text: &str| parse_define_body(text, 0);
    assert_eq!(
        body(" a one ~\n two\nX"),
        ("a".into(), "one  two".into(), 14)
    );
    assert_eq!(
        body(" a one ~\r\n two\nX"),
        ("a".into(), "one  two".into(), 15)
    );
    assert_eq!(body(" a x~\ny~\nz\nX"), ("a".into(), "xyz".into(), 11));
    assert_eq!(body(" a x~"), ("a".into(), "x".into(), 5));
    assert_eq!(body(" a ~"), ("a".into(), String::new(), 4));
}

#[test]
fn parse_define_body_ends_at_a_closer_on_the_same_line() {
    let body = |text: &str| parse_define_body(text, 0);
    assert_eq!(body(" a 1 &ENDIF x"), ("a".into(), "1".into(), 5));
    assert_eq!(body(" a 1 &ELSE x"), ("a".into(), "1".into(), 5));
    assert_eq!(body(" a 1 &ELSEIF x"), ("a".into(), "1".into(), 5));
    assert_eq!(body(" a 1 ~ &ENDIF\nx"), ("a".into(), "1 ~".into(), 7));
}

#[test]
fn parse_define_body_reads_past_a_comment_that_spans_lines() {
    let body = |text: &str| parse_define_body(text, 0);
    assert_eq!(
        body(" a x /* c\n d */ y\nZ"),
        ("a".into(), "x /* c\n d */ y".into(), 18)
    );
}

#[test]
fn parse_undefine_body_reads_the_name_and_the_end() {
    let body = |text: &str| parse_undefine_body(text, 0);
    assert_eq!(body(" a\nX"), ("a".into(), 3));
    assert_eq!(body("   a-b_c.d  \nX"), ("a-b_c.d".into(), 13));
    assert_eq!(body(" a"), ("a".into(), 2));
    assert_eq!(body(" a &ENDIF"), ("a".into(), 3));
    assert_eq!(body(" a junk\nX"), ("a".into(), 8));
    assert_eq!(body("\ta"), (String::new(), 2));
    assert_eq!(parse_undefine_body("xxx a\nX", 3), ("a".into(), 6));
    assert_eq!(parse_undefine_body("xxx a junk\nX", 3), ("a".into(), 11));
}

#[test]
fn include_skeleton_keeps_the_files_that_were_read() {
    let site = FileSpan {
        file: FileId::new(1),
        span: Span { start: 0, end: 1 },
    };
    let chunk = SpanNode::Chunk {
        file: FileId::new(1),
        start: 0,
        end: 3,
    };
    let include = |path: Option<&str>, children: Vec<SpanNode>| SpanNode::Include {
        site,
        path: path.map(PathBuf::from),
        children,
    };
    let nodes = vec![
        chunk.clone(),
        include(Some("/a.i"), vec![chunk.clone()]),
        include(None, vec![chunk.clone()]),
        include(None, vec![include(Some("/b.i"), vec![chunk.clone()])]),
        include(None, vec![]),
    ];
    let skeleton = include_skeleton(nodes);
    let paths: Vec<_> = skeleton
        .iter()
        .map(|node| match node {
            SpanNode::Include { path, children, .. } => (
                path.as_deref().map(|p| p.to_str().unwrap().to_string()),
                children.len(),
            ),
            SpanNode::Chunk { .. } => panic!("a chunk is not kept"),
        })
        .collect();
    assert_eq!(
        paths,
        [(Some("/a.i".to_string()), 0), (None, 1)],
        "a node that read no file and holds none is left out"
    );
}

const OPEN: char = NESTED_OPEN;

fn escaped(value: &str) -> String {
    read_escaped_references(value.to_string())
}

#[test]
fn an_escaped_include_reference_becomes_a_nested_one() {
    assert_eq!(escaped("~{a.i~}"), format!("{OPEN}a.i}}"));
    assert_eq!(
        escaped("x ~{a.i &p=1 ~} y"),
        format!("x {OPEN}a.i &p=1 }} y")
    );
    assert_eq!(
        escaped("~{a.i ~{b.i ~} ~}"),
        format!("{OPEN}a.i {OPEN}b.i }} }}")
    );
    assert_eq!(escaped("plain"), "plain");
    assert_eq!(escaped("~{a.i"), "~{a.i", "nothing closes it");
}

#[test]
fn an_escaped_brace_that_is_no_include_reference_is_left_alone() {
    // `~~` is one escaped `~`, so the `{` after it is plain text.
    for value in [
        "~{&n~}",
        "abc ~{&n~}",
        "~{1~}",
        "~{ ~}",
        "~{~}",
        "~{ &n~}",
        "~~{a.i~}",
    ] {
        assert_eq!(escaped(value), value, "{value:?}");
    }
}

#[test]
fn a_quoted_escaped_reference_is_text() {
    assert_eq!(escaped("\"~{a.i~}\""), "\"~{a.i~}\"");
    assert_eq!(escaped("'~{a.i~}'"), "'~{a.i~}'");
    assert_eq!(escaped("\"a ~{b.i ~}\""), "\"a ~{b.i ~}\"");
    assert_eq!(escaped("\"x\" ~{a.i~}"), format!("\"x\" {OPEN}a.i}}"));
    assert_eq!(escaped("'x' ~{a.i~}"), format!("'x' {OPEN}a.i}}"));
    assert_eq!(
        escaped("\"a'b\" ~{a.i~}"),
        format!("\"a'b\" {OPEN}a.i}}"),
        "the other quote does not close it"
    );
    assert_eq!(
        escaped("'a\"b' ~{a.i~}"),
        format!("'a\"b' {OPEN}a.i}}"),
        "the other quote does not open one"
    );
}

#[test]
fn a_plain_brace_pair_inside_an_escaped_reference_is_balanced_text() {
    assert_eq!(escaped("~{a.i {b} ~}"), format!("{OPEN}a.i {{b}} }}"));
    assert_eq!(
        escaped("~{a.i {b {c}} ~}"),
        format!("{OPEN}a.i {{b {{c}}}} }}")
    );
    assert_eq!(
        escaped("~{a.i {b ~}"),
        "~{a.i {b ~}",
        "the plain open brace stays open"
    );
}

#[test]
fn a_plain_closing_brace_ends_the_search_for_the_escaped_close() {
    assert_eq!(escaped("~{a.i } ~}"), "~{a.i } ~}");
    assert_eq!(escaped("~{a.i {b}} ~}"), "~{a.i {b}} ~}");
    assert_eq!(escaped("}~{a.i~}"), format!("}}{OPEN}a.i}}"));
}

#[test]
fn escaped_references_nest_to_a_bound() {
    let nest = |depth: usize| {
        let open: String = (0..depth).map(|n| format!("~{{f{n}.i ")).collect();
        format!("{open}{}", "~}".repeat(depth))
    };
    let marked = |text: &str| text.chars().filter(|&c| c == OPEN).count();
    assert_eq!(marked(&escaped(&nest(64))), 64);
    let beyond = escaped(&nest(65));
    assert_eq!(marked(&beyond), 64, "the 65th does not open");
    assert!(beyond.contains("~{f64.i "));
    assert!(beyond.ends_with("~}"));
}

fn unescaped(value: &str) -> String {
    unescape_include_opens(value.to_string())
}

#[test]
fn the_tilde_of_an_escaped_include_open_is_dropped() {
    assert_eq!(unescaped("~{a.i}"), "{a.i}");
    assert_eq!(unescaped("x ~{a.i} y"), "x {a.i} y");
    assert_eq!(unescaped("~{ a.i}"), "{ a.i}");
    assert_eq!(unescaped("~{a.i ~{b.i}"), "{a.i {b.i}");
    assert_eq!(unescaped("plain"), "plain");
}

#[test]
fn the_tilde_of_other_escapes_stays() {
    for value in [
        "~{&n}",
        "abc ~{&n}",
        "~{1}",
        "~{ &n}",
        "~~{a.i}",
        "~}",
        "~x",
        "\"~{a.i}\"",
        "'~{a.i}'",
    ] {
        assert_eq!(unescaped(value), value, "{value:?}");
    }
    assert_eq!(unescaped("\"x\" ~{a.i}"), "\"x\" {a.i}");
    assert_eq!(unescaped("'x' ~{a.i}"), "'x' {a.i}");
    assert_eq!(unescaped("\"a ~{b.i}\""), "\"a ~{b.i}\"");
    assert_eq!(unescaped("'a ~{b.i}'"), "'a ~{b.i}'");
    assert_eq!(unescaped("\"a'b\" ~{a.i}"), "\"a'b\" {a.i}");
    assert_eq!(unescaped("'a\"b' ~{a.i}"), "'a\"b' {a.i}");
}

fn args(list: &[&str]) -> Vec<String> {
    list.iter().map(|s| s.to_string()).collect()
}

#[test]
fn positional_expansion_len_counts_the_bytes_the_arguments_add() {
    let a = args(&["xx", "yyy", ""]);
    for (text, len) in [
        ("", 0),
        ("plain", 0),
        ("{1}", 3),
        ("{0}", 2),
        ("{0}{1}", 5),
        ("a{0}b{1}c{0}", 7),
        ("{2}", 0),
        ("{3}", 0),
        ("{99999999999999999999}", 0),
        ("{", 0),
        ("{1", 0),
        ("{1a}", 0),
        ("{}", 0),
        ("{ 1}", 0),
        ("x{", 0),
        ("{{1}", 3),
        ("{1}}", 3),
        ("{&1}", 0),
        ("{11}", 0),
        ("{01}", 3),
        ("{1}{", 3),
        ("{1}x{", 3),
        ("{0}{1}{", 5),
        ("{1}{1", 3),
    ] {
        assert_eq!(positional_expansion_len(text, &a), len, "{text:?}");
    }
    assert_eq!(positional_expansion_len("{0}", &[]), 0);
    assert_eq!(positional_expansion_len("{0}", &args(&["abcd"])), 4);
}

#[test]
fn expand_positional_refs_fills_each_reference_and_keeps_other_braces() {
    let a = args(&["xx", "yyy"]);
    for (text, out) in [
        ("{0}", "xx"),
        ("{0}{1}", "xxyyy"),
        ("a{0}b{1}c", "axxbyyyc"),
        ("{2}", ""),
        ("{", "{"),
        ("x{", "x{"),
        ("{1", "{1"),
        ("{1a}", "{1a}"),
        ("{}", "{}"),
        ("{{0}", "{xx"),
        ("{0}}", "xx}"),
        ("é{0}é", "éxxé"),
        ("{12345678901234567890}", ""),
        ("{0}{", "xx{"),
        ("{0}x{", "xxx{"),
        ("{0}{1", "xx{1"),
    ] {
        if has_positional_ref(text) {
            assert_eq!(expand_positional_refs(text, &a), out, "{text:?}");
        } else {
            assert!(matches!(expand_positional_refs(text, &a), Cow::Borrowed(_)));
            assert_eq!(expand_positional_refs(text, &a), text);
        }
    }
}

#[test]
fn an_if_condition_ends_at_its_then_and_the_body_starts_after_the_line() {
    // `start` is the offset after `&IF`.
    for (source, condition, rest) in [
        (" A = 1 &THEN\nbody", "A = 1", "body"),
        (" A = 1 &THEN\r\nbody", "A = 1", "body"),
        (" A = 1 &THEN   \t\nbody", "A = 1", "body"),
        (" A = 1 &THEN body", "A = 1", "body"),
        (" A = 1 &then\tbody", "A = 1", "body"),
        (" A = 1 &THEN", "A = 1", ""),
        (" A = 1 &THEN\n", "A = 1", ""),
        (" A = 1 &THEN\r", "A = 1", ""),
        (" A = 1 &THEN \r\n\nbody", "A = 1", "\nbody"),
    ] {
        let (found, end) = parse_if_condition(source, 0);
        assert_eq!(found, condition, "{source:?}");
        assert_eq!(&source[end..], rest, "{source:?}");
    }
    // No `&THEN`: the line is the condition.
    let (found, end) = parse_if_condition(" A = 1\nbody", 0);
    assert_eq!(found, "A = 1");
    assert_eq!(&" A = 1\nbody"[end..], "body");
    let (found, end) = parse_if_condition(" A = 1", 0);
    assert_eq!((found.as_str(), end), ("A = 1", 6));
    // A start that is not 0.
    let source = "&IF A = 1 &THEN\nbody";
    let (found, end) = parse_if_condition(source, 3);
    assert_eq!(found, "A = 1");
    assert_eq!(&source[end..], "body");
}
