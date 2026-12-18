//! A text that ends in the middle of any construct is read without a panic:
//! each prefix of a source that holds every kind of reference, directive,
//! string and comment is preprocessed, on a branch that is taken and on one
//! that is not. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

const SAMPLE: &str = "&SCOPED-DEFINE a 1\n&GLOBAL-DEFINE b {&a}{\n\
&IF \"{&a}\" = \"1\" AND DEFINED(b) &THEN\n\
x = \"s{&a}~{t~}\" + 'u{&b}' {inc.i &p={&a} &q=~{&b~} \"v w\"} {1} {&a}{2}\n\
&ELSEIF {&a} > 2 &THEN\n\
y = \"{gone.i}\" /* c {&a} */ // d {inc.i}\n\
&ELSE\n\
z = {&b}~\n\
&ENDIF\n\
&UNDEFINE a\n&MESSAGE m {&b}\n";

fn run(source: &str, inside_include: bool) {
    let mut fs = InMemoryFileSystem::new();
    fs.insert(PathBuf::from("/inc/inc.i"), SAMPLE);
    let paths = vec![PathBuf::from("/inc")];
    let preprocessor = Preprocessor::new(&fs, &paths).with_branch_tracking(true);
    let _ = if inside_include {
        preprocessor.process_named(FileId::new(1), "main.p", &format!("{{inc.i {source}}}"))
    } else {
        preprocessor.process_named(FileId::new(1), "main.p", source)
    };
}

#[test]
fn every_prefix_of_a_rich_source_is_read() {
    let ends: Vec<usize> = SAMPLE.char_indices().map(|(at, _)| at).collect();
    for &end in &ends {
        run(&SAMPLE[..end], false);
    }
    // The same text as the body of an include reference, and in a branch that
    // is not taken.
    for &end in &ends {
        run(&SAMPLE[..end], true);
        let hidden = format!("&IF FALSE &THEN\n{}", &SAMPLE[..end]);
        run(&hidden, false);
    }
    run(SAMPLE, false);
}

#[test]
fn a_brace_or_a_tilde_at_the_end_of_a_string_or_a_define_is_read() {
    for source in [
        "\"a{",
        "\"a{&",
        "\"a~",
        "'a{",
        "\"{",
        "\"~",
        "x{",
        "x{&",
        "x{1",
        "x~",
        "&SCOPED-DEFINE v {",
        "&SCOPED-DEFINE v {&a}{",
        "&GLOBAL-DEFINE v {&a}{",
        "&GLOBAL-DEFINE v {&a",
        "&IF FALSE &THEN \"a{",
        "&IF FALSE &THEN \"a{&",
        "&IF FALSE &THEN {",
        "&IF FALSE &THEN {i",
        "&IF TRUE &THEN {",
        "&IF",
        "&IF {&a",
        "&",
        "&S",
        "{&",
        "{",
        "{1",
        "{1}{",
    ] {
        run(source, false);
        run(source, true);
    }
}
