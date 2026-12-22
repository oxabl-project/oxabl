//! Which include names the preprocessor calls computed: a name that holds a
//! `{&name}` or `{N}` reference whose value is not known cannot be resolved to
//! a file, whether or not the file exists. All inputs are synthetic.

use std::path::PathBuf;

use oxabl_common::FileId;
use oxabl_preprocessor::Preprocessor;
use oxabl_workspace::InMemoryFileSystem;

/// The include names that resolved to no file, with whether each is computed.
fn unresolved(files: &[(&str, &str)], source: &str) -> Vec<(String, bool)> {
    let mut fs = InMemoryFileSystem::new();
    for (path, text) in files {
        fs.insert(PathBuf::from(path), (*text).to_string());
    }
    let paths = vec![PathBuf::from("/inc")];
    let result = Preprocessor::new(&fs, &paths)
        .process_named(FileId::new(1), "main.p", source)
        .expect("a source with no fatal error");
    result
        .unresolved_includes
        .into_iter()
        .map(|include| (include.name, include.computed))
        .collect()
}

fn one(name: &str, computed: bool) -> Vec<(String, bool)> {
    vec![(name.to_string(), computed)]
}

#[test]
fn a_name_without_a_reference_is_not_computed() {
    assert_eq!(unresolved(&[], "{ab.i}"), one("ab.i", false));
}

#[test]
fn a_reference_to_a_defined_name_is_known() {
    assert_eq!(
        unresolved(&[], "&GLOBAL-DEFINE n x\n{ab{&n}.i}"),
        one("abx.i", false)
    );
    assert_eq!(
        unresolved(&[], "&GLOBAL-DEFINE n x\n{ab{&n }.i}"),
        one("abx.i", false),
        "a space before the brace is not part of the name"
    );
    assert_eq!(
        unresolved(
            &[],
            "&GLOBAL-DEFINE a x\n&GLOBAL-DEFINE b y\n{ab{&a}cd{&b}.i}"
        ),
        one("abxcdy.i", false)
    );
}

#[test]
fn a_reference_to_an_undefined_name_makes_the_name_computed() {
    assert_eq!(unresolved(&[], "{ab{&n}.i}"), one("ab{&n}.i", true));
    for defines in ["&GLOBAL-DEFINE b y\n", "&GLOBAL-DEFINE a y\n"] {
        assert_eq!(
            unresolved(&[], &format!("{defines}{{ab{{&a}}cd{{&b}}.i}}")),
            one("ab{&a}cd{&b}.i", true),
            "{defines:?}"
        );
    }
}

#[test]
fn the_names_the_preprocessor_supplies_are_known() {
    assert_eq!(
        unresolved(&[], "{ab{&FILE-NAME}.i}"),
        one("abmain.p.i", false)
    );
    assert_eq!(unresolved(&[], "{ab{&LINE-NUMBER}.i}"), one("ab1.i", false));
    assert_eq!(unresolved(&[], "{ab{&SEQUENCE}.i}"), one("ab0.i", false));
}

#[test]
fn an_argument_reference_is_known_when_the_include_has_that_argument() {
    let outer = |index: usize| [("/inc/outer.i", format!("{{ab{{{index}}}.i}}"))];
    let run = |index: usize, call: &str| {
        let files = outer(index);
        let files: Vec<(&str, &str)> = files.iter().map(|(p, t)| (*p, t.as_str())).collect();
        unresolved(&files, call)
    };
    assert_eq!(run(1, "{outer.i foo}"), one("abfoo.i", false));
    assert_eq!(run(1, "{outer.i}"), one("ab{1}.i", true));
    assert_eq!(run(2, "{outer.i foo}"), one("ab{2}.i", true));
    assert_eq!(run(2, "{outer.i foo bar}"), one("abbar.i", false));
}

#[test]
fn a_reference_of_another_form_makes_the_name_computed() {
    for inner in ["", "1x", "&"] {
        let source = format!("{{ab{{{inner}}}.i}}");
        let found = unresolved(&[], &source);
        assert_eq!(found.len(), 1, "{source:?}");
        assert!(found[0].1, "{source:?}: {found:?}");
    }
}

#[test]
fn an_include_inside_a_name_is_looked_up_first() {
    for inner in ["x", "a.i"] {
        let source = format!("{{ab{{{inner}}}.i}}");
        let found = unresolved(&[], &source);
        assert_eq!(found.len(), 2, "{source:?}: {found:?}");
        assert_eq!(found[0], (inner.to_string(), false), "{source:?}");
        assert!(found[1].1, "{source:?}: {found:?}");
    }
}

#[test]
fn an_escaped_brace_in_a_name_is_text() {
    assert_eq!(unresolved(&[], "{ab~{cd.i}"), one("ab~{cd.i", false));
}
