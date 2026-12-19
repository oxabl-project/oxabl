//! How the value of a define is read: comments in it, a continuation line, and
//! the positional references of an include that fill it. All inputs are
//! synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

fn run(files: &[(&str, &str)], source: &str) -> (String, Vec<&'static str>) {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(*path), (*text).to_string());
    }
    let paths = vec![PathBuf::from("/inc")];
    let result = Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap();
    let codes = result.diagnostics.iter().map(|d| d.code.0).collect();
    (result.to_text().to_string(), codes)
}

/// The text that `[{&v}]` gives after `source` defines `v`.
fn value(source: &str) -> String {
    run(&[], &format!("{source}\n[{{&v}}]")).0
}

#[test]
fn a_comment_is_no_part_of_a_define_value() {
    for (define, want) in [
        ("&SCOPED-DEFINE v a /* c */ b", "[a  b]"),
        ("&SCOPED-DEFINE v a/*c*/b", "[ab]"),
        ("&SCOPED-DEFINE v a // tail", "[a]"),
        ("&SCOPED-DEFINE v a //*c", "[a]"),
        ("&SCOPED-DEFINE v /* c */", "[]"),
        ("&SCOPED-DEFINE v a /* b /* c */ d */ e", "[a  e]"),
        // A slash that starts no comment is text, also at the end.
        ("&SCOPED-DEFINE v a / b", "[a / b]"),
        ("&SCOPED-DEFINE v a /", "[a /]"),
        ("&SCOPED-DEFINE v a / b /* c */ d", "[a / b  d]"),
        ("&SCOPED-DEFINE v a / b // c", "[a / b]"),
        ("&SCOPED-DEFINE v a / b / c /* d */", "[a / b / c]"),
        // A comment marker in a string is text.
        ("&SCOPED-DEFINE v \"/* x */\" b", "[\"/* x */\" b]"),
        ("&SCOPED-DEFINE v '//' b // c", "['//' b]"),
    ] {
        assert_eq!(value(define), want, "{define}");
    }
}

/// A comment that is open at the end of a line runs on, over lines, to its end,
/// and the value ends on the line of that end. A `//` or a string hides a `/*`.
#[test]
fn a_block_comment_that_spans_lines_belongs_to_the_value() {
    for (define, want) in [
        ("&SCOPED-DEFINE v a /* c\n d */ e", "[a  e]"),
        ("&SCOPED-DEFINE v a / b /* c\n d */ e", "[a / b  e]"),
        ("&SCOPED-DEFINE v a / /* c\n d */ e", "[a /  e]"),
        (
            "&SCOPED-DEFINE v a /* c\n d */ e /* f\n g */ h",
            "[a  e  h]",
        ),
        ("&SCOPED-DEFINE v a // b /* c\n d */ e", " d */ e\n[a]"),
        ("&SCOPED-DEFINE v \"/*\" x\n y", " y\n[\"/*\" x]"),
    ] {
        assert_eq!(value(define), want, "{define:?}");
    }
}

#[test]
fn a_tilde_at_the_end_of_a_line_continues_the_value() {
    assert_eq!(value("&SCOPED-DEFINE v a~\nb"), "[ab]");
    assert_eq!(value("&SCOPED-DEFINE v a~\r\nb"), "[ab]");
    assert_eq!(value("&SCOPED-DEFINE v a\r"), "[a]");
}

#[test]
fn a_continuation_may_end_the_text() {
    for source in [
        "&SCOPED-DEFINE v a~",
        "&SCOPED-DEFINE v a~\n",
        "&SCOPED-DEFINE v a~\r",
        "&SCOPED-DEFINE v a~\r\n",
    ] {
        assert_eq!(run(&[], source), (String::new(), vec![]), "{source:?}");
    }
}

#[test]
fn a_positional_reference_is_filled_where_it_is_whole() {
    let include = |body: &str| run(&[("/inc/a.i", body)], "{a.i Z}");
    for (body, want) in [
        ("x{1}", "xZ"),
        ("{1}{", "Z{"),
        ("{1}{1", "Z{1"),
        ("{1}{12}", "Z"),
        // A digit before a `}` is no reference without its own `{`.
        ("a1}", "a1}"),
        ("x1}y", "x1}y"),
        ("a{1}b", "aZb"),
        ("x{1}a1}y", "xZa1}y"),
        ("&SCOPED-DEFINE v {1}{\n[{&v}]", "[Z{]"),
        ("&SCOPED-DEFINE v {1}{1\n[{&v}]", "[Z{1]"),
        ("&SCOPED-DEFINE v x{1}a1}y\n[{&v}]", "[xZa1}y]"),
        (
            "&IF \"x{1}a1}y\" = \"xZa1}y\" &THEN\nyes\n&ENDIF\n",
            "yes\n",
        ),
        ("&IF \"{1}{\" = \"Z{\" &THEN\nyes\n&ENDIF\n", "yes\n"),
        ("&IF \"{1}{1\" = \"Z{1\" &THEN\nyes\n&ENDIF\n", "yes\n"),
    ] {
        assert_eq!(include(body), (want.to_string(), vec![]), "{body:?}");
    }
}
