//! Where the body of a branch starts after `&THEN` and `&ELSE`, how the name
//! and the arguments of an include reference are cut apart, and which file an
//! include reference that nothing closes still names. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

fn process(source: &str) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/a.i"), "A{1}".to_string());
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
}

fn run(source: &str) -> (String, Vec<&'static str>) {
    let result = process(source);
    let codes = result.diagnostics.iter().map(|d| d.code.0).collect();
    (result.to_text().to_string(), codes)
}

#[test]
fn a_branch_body_starts_on_the_next_line_or_where_the_keyword_ends() {
    for (source, want, codes) in [
        ("&IF TRUE &THEN\nA\n&ENDIF\n", "A\n", &[][..]),
        ("&IF TRUE &THEN\r\nA\r\n&ENDIF\r\n", "A\r\n", &[]),
        ("&IF TRUE &THEN  \t \nA\n&ENDIF", "A\n", &[]),
        ("&IF TRUE &THEN \r\n  A\n&ENDIF", "  A\n", &[]),
        ("&IF TRUE &THEN A &ENDIF", "A ", &[]),
        ("&IF FALSE &THEN\nA\n&ELSE\nB\n&ENDIF", "B\n", &[]),
        ("&IF FALSE &THEN\r\nA\r\n&ELSE\r\nB\r\n&ENDIF", "B\r\n", &[]),
        ("&IF FALSE &THEN A &ELSE  B &ENDIF", "B ", &[]),
        (
            "&IF FALSE &THEN A &ELSEIF TRUE &THEN\r\nB &ENDIF",
            "B ",
            &[],
        ),
        // A branch that the text ends in is not closed.
        ("&IF TRUE &THEN", "", &["PREPROC002"]),
        ("&IF TRUE &THEN\r", "", &["PREPROC002"]),
        ("&IF TRUE &THEN \t", "", &["PREPROC002"]),
        ("&IF TRUE &THEN\r x", " x", &["PREPROC002"]),
    ] {
        let (text, found) = run(source);
        assert_eq!((text.as_str(), found), (want, codes.to_vec()), "{source:?}");
    }
}

#[test]
fn the_name_of_an_include_ends_where_its_arguments_start() {
    for (source, want) in [
        ("{a.i}", "A"),
        ("{a.i x}", "Ax"),
        ("{a.i&n=1}", "A1"),
        ("{ a.i  x}", "Ax"),
        ("{\"a.i\" x}", "Ax"),
        ("{\"a.i\"x}", "Ax"),
        ("{\"a.i\"   x  }", "Ax"),
    ] {
        assert_eq!(run(source), (want.to_string(), vec![]), "{source:?}");
    }
    // A quote that nothing closes takes the rest of the reference as the name.
    assert_eq!(run("{\"a.i}"), (String::new(), vec!["PREPROC007"]));
    assert_eq!(run("{ }"), ("{ }".to_string(), vec![]));
}

#[test]
fn an_include_that_nothing_closes_still_names_its_file() {
    for (source, shown) in [
        ("{a.i", "{a.i"),
        ("x {a.i y", "x {a.i y"),
        ("{\"a.i\"", "{\"a.i\""),
    ] {
        let result = process(source);
        assert_eq!(&*result.to_text(), shown, "{source:?}");
        let names: Vec<_> = result
            .resolved_includes
            .iter()
            .map(|include| include.name.as_str())
            .collect();
        assert_eq!(names, ["a.i"], "{source:?}");
        assert!(result.missed_expansion, "{source:?}");
    }
    // A reference that opens on a quote and ends with the text names no file.
    let result = process("{\"");
    assert!(result.resolved_includes.is_empty());
}
