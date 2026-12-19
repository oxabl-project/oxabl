//! Computed names (`{&LINE-NUMBER}`, `{&SEQUENCE}`) and names inside names in
//! an `&IF` condition: the value of each reference is put where the reference
//! stood, with the text around it kept. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

fn text(source: &str) -> String {
    let fs = InMemoryFileSystem::new();
    let paths: Vec<PathBuf> = Vec::new();
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .expect("a source with no fatal error")
        .to_text()
        .to_string()
}

/// `YES` when the condition holds, `NO` when it does not.
fn branch(prefix: &str, condition: &str) -> String {
    let out = text(&format!(
        "{prefix}&IF {condition} &THEN\nYES\n&ELSE\nNO\n&ENDIF\n"
    ));
    out.lines().last().unwrap_or_default().to_string()
}

#[test]
fn a_line_number_stands_where_its_reference_stood() {
    // The directive is on line 1 with no prefix and on line 3 with two lines.
    assert_eq!(branch("", "\"{&LINE-NUMBER}\" = \"1\""), "YES");
    assert_eq!(branch("a\nb\n", "\"{&LINE-NUMBER}\" = \"3\""), "YES");
    assert_eq!(branch("a\nb\n", "\"{&LINE-NUMBER}\" = \"2\""), "NO");
    assert_eq!(branch("a\nb\n", "\"p{&LINE-NUMBER}q\" = \"p3q\""), "YES");
    assert_eq!(
        branch("a\nb\n", "\"{&LINE-NUMBER}-{&LINE-NUMBER}\" = \"3-3\""),
        "YES"
    );
    assert_eq!(
        branch("a\nb\n", "\"<{&LINE-NUMBER}|{&LINE-NUMBER}>\" = \"<3|3>\""),
        "YES"
    );
    assert_eq!(branch("a\nb\n", "{&LINE-NUMBER} = 3"), "YES");
    assert_eq!(branch("a\nb\n", "{&LINE-NUMBER} + 1 = 4"), "YES");
}

#[test]
fn a_name_inside_a_name_is_read_from_the_inside_out() {
    let defines = "&SCOPED-DEFINE a-3 x\n&SCOPED-DEFINE b y\n&SCOPED-DEFINE a-y z\n";
    // The directive is on line 4.
    assert_eq!(branch(defines, "\"{&a-{&b}}\" = \"z\""), "YES");
    assert_eq!(branch(defines, "\"[{&a-{&b}}]\" = \"[z]\""), "YES");
    assert_eq!(branch(defines, "\"{&a-{&LINE-NUMBER}}\" = \"\""), "YES");
    let defines = "&SCOPED-DEFINE a-4 x\n&SCOPED-DEFINE b y\n&SCOPED-DEFINE a-y z\n";
    assert_eq!(branch(defines, "\"{&a-{&LINE-NUMBER}}\" = \"x\""), "YES");
    assert_eq!(
        branch(defines, "\"p{&a-{&LINE-NUMBER}}q\" = \"pxq\""),
        "YES"
    );
    assert_eq!(
        branch(defines, "\"{&LINE-NUMBER}{&a-{&LINE-NUMBER}}\" = \"4x\""),
        "YES"
    );
    assert_eq!(
        branch(
            defines,
            "\"{&a-{&LINE-NUMBER}}{&b}{&LINE-NUMBER}\" = \"xy4\""
        ),
        "YES"
    );
    assert_eq!(
        branch(defines, "\"{&a-{&b}}{&a-{&LINE-NUMBER}}\" = \"zx\""),
        "YES"
    );
}

#[test]
fn a_sequence_counts_each_time_it_is_read() {
    assert_eq!(branch("", "{&SEQUENCE} = 0 AND {&SEQUENCE} = 1"), "YES");
    assert_eq!(
        branch("", "\"{&SEQUENCE}{&SEQUENCE}{&SEQUENCE}\" = \"012\""),
        "YES"
    );
    let first = text("{&SEQUENCE}{&SEQUENCE}{&SEQUENCE}");
    assert_eq!(first, "012");
}
