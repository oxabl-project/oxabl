//! The references that a define value or an include argument holds, read
//! where the define is written: a brace at the end of the value, a name that
//! is not defined, an escaped reference and a computed name. All inputs are
//! synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

fn text(source: &str, files: &[(&str, &str)]) -> String {
    let mut fs = InMemoryFileSystem::new();
    for (path, body) in files {
        fs.insert(PathBuf::from(*path), (*body).to_string());
    }
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .expect("a source with no fatal error")
        .to_text()
        .to_string()
}

#[test]
fn a_global_define_holds_the_value_of_the_names_it_reads_when_it_is_written() {
    assert_eq!(
        text("&GLOBAL-DEFINE a 1\n&GLOBAL-DEFINE v <{&a}>\n{&v}", &[]),
        "<1>"
    );
    // A name that is not defined when the define is written stays as written.
    assert_eq!(
        text("&GLOBAL-DEFINE v <{&a}>\n&GLOBAL-DEFINE a 1\n{&v}", &[]),
        "<{&a}>"
    );
    assert_eq!(
        text("&GLOBAL-DEFINE a 1\n&GLOBAL-DEFINE v {&a}{\n{&v}", &[]),
        "1{"
    );
    assert_eq!(
        text("&GLOBAL-DEFINE a 1\n&GLOBAL-DEFINE v {{&a}\n{&v}", &[]),
        "{1"
    );
    assert_eq!(
        text("&GLOBAL-DEFINE a 1\n&GLOBAL-DEFINE v {&a} {&\n{&v}", &[]),
        "1 {&"
    );
    assert_eq!(
        text("&GLOBAL-DEFINE a 1\n&GLOBAL-DEFINE v {&a} {&b\n{&v}", &[]),
        "1 {&b"
    );
}

#[test]
fn a_scoped_define_reads_the_names_in_its_value_at_the_reference() {
    assert_eq!(
        text("&SCOPED-DEFINE a 1\n&SCOPED-DEFINE v {&a}{\n{&v}", &[]),
        "1{"
    );
    assert_eq!(
        text("&SCOPED-DEFINE a 1\n&SCOPED-DEFINE v {&a} {&\n{&v}", &[]),
        "1 {&"
    );
    assert_eq!(
        text(
            "&SCOPED-DEFINE a 1\n&SCOPED-DEFINE v [{&a}]{&nope}\n{&v}",
            &[]
        ),
        "[1]{&nope}"
    );
}

#[test]
fn an_include_argument_reads_the_names_it_holds_where_the_include_is_written() {
    let files = [("/inc/p.i", "<{&arg}>")];
    assert_eq!(text("&SCOPED-DEFINE a 1\n{p.i &arg={&a}}", &files), "<1>");
    assert_eq!(
        text("&SCOPED-DEFINE a 1\n{p.i &arg=x{&a}y{&a}z}", &files),
        "<x1y1z>"
    );
    assert_eq!(text("{p.i &arg=x{&nope}y}", &files), "<xy>");
    assert_eq!(text("&SCOPED-DEFINE a 1\n{p.i &arg=~{&a~}}", &files), "<1>");
}
