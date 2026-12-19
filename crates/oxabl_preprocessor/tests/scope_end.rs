//! What an include leaves behind when it ends: a name that it defined with the
//! scope of the include goes away, with the name that it was given as an
//! argument. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

fn text(files: &[(&str, &str)], source: &str) -> String {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(*path), (*text).to_string());
    }
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .unwrap()
        .to_text()
        .to_string()
}

#[test]
fn an_argument_and_a_scoped_define_of_one_name_both_end_with_the_include() {
    // The include holds two definitions of `x` at once: its argument and its
    // own scoped define, which sits above the argument.
    let files = [("/inc/a.i", "&SCOPED-DEFINE x inner\n[{&x}]\n")];
    let source = "&SCOPED-DEFINE x outer\n{a.i &x=arg}\n[{&x}]";
    let result = text(&files, source);
    assert!(result.contains("[inner]"), "{result}");
    assert!(result.ends_with("[outer]"), "{result}");

    // Nothing of the include is left under the name: an `&UNDEFINE` ends it.
    let source = "&SCOPED-DEFINE x outer\n{a.i &x=arg}\n&UNDEFINE x\n[{&x}]";
    let result = text(&files, source);
    assert!(
        !result.contains("outer") && !result.contains("arg"),
        "{result:?}"
    );
}

#[test]
fn a_name_that_only_the_include_defined_is_gone_after_it() {
    let files = [(
        "/inc/a.i",
        "&SCOPED-DEFINE y inner\n&SCOPED-DEFINE y again\n",
    )];
    let result = text(&files, "{a.i &y=arg}\n[{&y}]");
    assert!(
        result.ends_with("[{&y}]") || result.ends_with("[]"),
        "{result}"
    );
    assert!(!result.contains("again"), "{result}");
    assert!(!result.contains("arg"), "{result}");
}

#[test]
fn a_later_include_does_not_read_what_an_earlier_one_left() {
    // Both definitions of `x` of the first include sit at the depth that the
    // second include opens again, so a leftover of either would show there.
    let files = [
        ("/inc/a.i", "&SCOPED-DEFINE x inner\n"),
        ("/inc/b.i", "[{&x}]\n"),
    ];
    let result = text(&files, "{a.i &x=arg}\n{b.i}");
    assert!(
        !result.contains("arg") && !result.contains("inner"),
        "{result:?}"
    );
}

#[test]
fn a_global_define_below_a_hidden_argument_does_not_replace_a_scoped_name() {
    // The AVM rejects a global define over a scoped name. In `b.i` the argument
    // of `a.i` is hidden, and the scoped name of the main file is what is below.
    let files = [
        ("/inc/a.i", "{b.i}\n"),
        ("/inc/b.i", "&GLOBAL-DEFINE x g\n"),
    ];
    let result = text(&files, "&SCOPED-DEFINE x s\n{a.i &x=arg}\n[{&x}]");
    assert!(result.ends_with("[s]"), "{result:?}");
}
