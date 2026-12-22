//! `{*}`, and references inside references, read as `COMPILE ... PREPROCESS`
//! reads them (OpenEdge 12.8.9). Each expected text is the compiler's output,
//! without the line break and the space that the compiler writes after an
//! included text in code.

use std::path::PathBuf;

use oxabl_common::{FileId, FileSpan};
use oxabl_preprocessor::{PreprocessedFile, Preprocessor};
use oxabl_workspace::InMemoryFileSystem;

const FILES: &[(&str, &str)] = &[
    ("all.i", "MESSAGE <{*}>."),
    ("quoted.i", "MESSAGE \"<{*}>\"."),
    ("spaced.i", "MESSAGE <{* }>."),
    ("forward.i", "{all.i {*}}"),
    ("kept.i", "&SCOPED-DEFINE k {*}\nMESSAGE <{&k}>."),
    (
        "asked.i",
        "&IF \"{*}\" = \"a b\" &THEN\nMESSAGE yes.\n&ENDIF",
    ),
    ("one.i", "MESSAGE <{1}>."),
    ("named.i", "MESSAGE <{&n}>."),
    ("built.i", "MESSAGE <{&f-{1}}>."),
    ("x.i", "xval"),
    ("y.i", "{x.i}"),
    ("cycle.i", "{one.i {cycle.i}}"),
    ("table.i", "{one.i {&t-{&b}}}"),
    ("noarg.i", "nothing"),
    ("l2.i", "second"),
    ("remark.i", "text /* {x.i} */"),
    ("star.i", "MESSAGE \"{{*}}\"."),
];

const NAMES: &str = "&SCOPED-DEFINE b br1\n&SCOPED-DEFINE f-br1 x y\n";

fn preprocess(source: &str) -> PreprocessedFile {
    let mut fs = InMemoryFileSystem::new();
    for (name, text) in FILES {
        fs.insert(PathBuf::from("/inc").join(name), *text);
    }
    let paths = vec![PathBuf::from("/inc")];
    Preprocessor::new(&fs, &paths)
        .process(FileId::new(1), source)
        .unwrap()
}

/// The text of `source` without its blank lines and the space around a line.
fn text_of(result: &PreprocessedFile) -> String {
    let lines: Vec<String> = result
        .to_text()
        .lines()
        .map(|line| line.trim().to_string())
        .filter(|line| !line.is_empty())
        .collect();
    lines.join("\n")
}

fn assert_text(source: &str, expected: &str) {
    let result = preprocess(source);
    assert_eq!(text_of(&result), expected, "for {source:?}");
    assert!(
        result.diagnostics.is_empty(),
        "for {source:?}: {:?}",
        result.diagnostics
    );
    assert!(result.unresolved_includes.is_empty(), "for {source:?}");
}

fn codes(result: &PreprocessedFile) -> Vec<&'static str> {
    result.diagnostics.iter().map(|d| d.code.0).collect()
}

#[test]
fn a_star_is_every_argument_of_the_include() {
    assert_text("{all.i a b c}", "MESSAGE <a b c>.");
    assert_text("{all.i}", "MESSAGE <>.");
    assert_text("{spaced.i a b}", "MESSAGE <a b>.");
    assert_text("{quoted.i a b}", "MESSAGE \"<a b>\".");
    // `""` is one `"`, so an argument written so is not empty.
    assert_text("{all.i \"\" b \"\"}", "MESSAGE <\" b \">.");
    assert_text(
        "{all.i &a=1 &b=\"x y\" &c=\"\" &d=4}",
        "MESSAGE <1 x y \" 4>.",
    );
    assert_text("{forward.i \"a b\" \"\" c}", "MESSAGE <a b  c>.");
    assert_text("{kept.i a b}", "MESSAGE <a b>.");
    assert_text("{asked.i a b}", "MESSAGE yes.");
}

#[test]
fn a_star_outside_an_include_stays_as_written() {
    assert_text("MESSAGE <{*}>.", "MESSAGE <{*}>.");
}

#[test]
fn a_name_that_holds_a_reference_is_built_first() {
    for (source, expected) in [
        ("MESSAGE <{&f-{&b}}>.", "MESSAGE <x y>."),
        ("MESSAGE \"<{&f-{&b}}>\".", "MESSAGE \"<x y>\"."),
        (
            "&SCOPED-DEFINE v {&f-{&b}}\nMESSAGE <{&v}>.",
            "MESSAGE <x y>.",
        ),
        ("{one.i {&f-{&b}}}", "MESSAGE <x>."),
        ("{built.i br1}", "MESSAGE <x y>."),
        (
            "&SCOPED-DEFINE c b\nMESSAGE <{&f-{&{&c}}}>.",
            "MESSAGE <x y>.",
        ),
        (
            "MESSAGE <{&f-{&none}br1}> <{&f-{&b} }>.",
            "MESSAGE <x y> <x y>.",
        ),
        ("MESSAGE <{&none-{&b}}>.", "MESSAGE <>."),
    ] {
        assert_text(&format!("{NAMES}{source}"), expected);
    }
}

#[test]
fn an_include_name_that_holds_a_reference_is_built_first() {
    let names = "&SCOPED-DEFINE a-x x\n&SCOPED-DEFINE b x\n";
    assert_text(
        &format!("{names}MESSAGE {{{{&a-{{&b}}}}.i}}."),
        "MESSAGE xval.",
    );
    assert_text(
        &format!("{names}MESSAGE \"{{{{&a-{{&b}}}}.i}}\"."),
        "MESSAGE \"xval \".",
    );
    let include = "&SCOPED-DEFINE a-x x.i\n&SCOPED-DEFINE b x\n";
    assert_text(
        &format!("{include}MESSAGE \"{{{{&a-{{&b}}}}}}\"."),
        "MESSAGE \"xval \".",
    );
}

#[test]
fn an_include_inside_a_reference_is_expanded_before_the_reference_is_read() {
    assert_text("{one.i {x.i}}", "MESSAGE <xval>.");
    assert_text("{one.i {y.i}}", "MESSAGE <xval>.");
    assert_text("&SCOPED-DEFINE i x.i\n{one.i {{&i}}}", "MESSAGE <xval>.");
    assert_text("{named.i &n={x.i}}", "MESSAGE <xval>.");
    // The line break and the space after the include are in the quoted value.
    assert_text("{one.i \"{x.i}\"}", "MESSAGE <xval\n>.");
    assert_text("{one.i \"a {x.i} b\"}", "MESSAGE <a xval\nb>.");
    assert_text("{one.i '{x.i}'}", "MESSAGE <'xval>.");
    // Two levels: the outer include reads the first word of the inner text.
    assert_text("{one.i {one.i {x.i}}}", "MESSAGE <MESSAGE>.");
    assert_text("&SCOPED-DEFINE i {x.i}\n{one.i {&i}}", "MESSAGE <xval>.");
}

#[test]
fn an_include_inside_a_reference_is_an_include_of_the_file() {
    let result = preprocess("{one.i {y.i}}");
    let mut names: Vec<&str> = result
        .resolved_includes
        .iter()
        .map(|include| include.name.as_str())
        .collect();
    names.sort_unstable();
    assert_eq!(names, ["one.i", "x.i", "y.i"]);
    assert_eq!(result.dependencies.len(), 3);
}

#[test]
fn a_missing_include_inside_a_reference_is_reported_outside_quotes() {
    let result = preprocess("{one.i {missing.i}}");
    assert_eq!(codes(&result), ["PREPROC007"]);
    // In quotes it is a string, which stays text when it names no file.
    assert_text("{one.i \"{missing.i}\"}", "MESSAGE <{missing.i}>.");
    assert_text("{one.i \"{ }\"}", "MESSAGE <{ }>.");
}

#[test]
fn an_inner_reference_that_never_closes_is_reported() {
    let result = preprocess("{one.i {x.i}");
    assert!(codes(&result).contains(&"PREPROC008"), "{result:?}");
}

#[test]
fn a_cycle_through_a_nested_reference_ends() {
    let result = preprocess("{one.i {cycle.i}}");
    assert!(codes(&result).contains(&"PREPROC006"), "{result:?}");
}

#[test]
fn nested_references_stop_at_the_depth_limit() {
    let deep = format!("{}a{}", "{one.i ".repeat(5000), "}".repeat(5000));
    let result = preprocess(&deep);
    assert!(
        codes(&result).contains(&"PREPROC003"),
        "{:?}",
        codes(&result)
    );

    // A name is built in one pass over the text, with no limit of its own.
    let names = format!("MESSAGE {}a{}.", "{&".repeat(5000), "}".repeat(5000));
    assert_text(&names, "MESSAGE .");
    let unclosed = format!("MESSAGE {}.", "{&a".repeat(5000));
    assert_text(&unclosed, &unclosed);
}

#[test]
fn a_string_include_in_a_branch_that_is_not_taken_is_still_looked_up() {
    let source = "&IF FALSE &THEN\n\
                  MESSAGE \"{x.i}\" \"{missing.i}\" \"{ }\" \"~{y.i}\" /* \"{one.i}\" */.\n\
                  &ENDIF\n";
    let result = preprocess(source);
    assert!(result.diagnostics.is_empty(), "{:?}", result.diagnostics);
    let skipped: Vec<(&str, bool)> = result
        .skipped_includes
        .iter()
        .map(|include| (include.name.as_str(), include.decided))
        .collect();
    // The compiler reads the file, so it is an input of this compile.
    assert_eq!(skipped, [("x.i", false)]);
}

/// The text at `site` in `source`.
fn written(source: &str, site: FileSpan) -> &str {
    assert_eq!(site.file, FileId::new(1), "{site:?}");
    &source[site.span.start as usize..site.span.end as usize]
}

#[test]
fn a_missing_include_inside_a_reference_is_placed_where_it_is_written() {
    for source in [
        "MESSAGE {one.i {missing.i}}.",
        "x = 1.\nMESSAGE { \t\n  one.i a  {missing.i} b}.",
        "{noarg.i \"é\" {missing.i} {x.i}}",
    ] {
        let result = preprocess(source);
        let places: Vec<&str> = result
            .unresolved_includes
            .iter()
            .map(|include| written(source, include.site))
            .collect();
        assert_eq!(places, ["{missing.i}"], "for {source:?}");
        assert_eq!(codes(&result), ["PREPROC007"], "for {source:?}");
        assert_eq!(written(source, result.diagnostics[0].span), "{missing.i}");
    }
}

#[test]
fn a_line_number_in_a_nested_reference_is_the_line_of_that_reference() {
    // The lines after it catch a place that lies further down.
    let below = "\n".repeat(100);
    assert_text(
        &format!("MESSAGE {{one.i\n{{l{{&LINE-NUMBER}}.i}}}}.{below}"),
        "MESSAGE MESSAGE <second>..",
    );
}

#[test]
fn a_tilde_keeps_a_nested_reference_from_being_read() {
    // The first `{` never closes on its own, so the one after the `~` stands
    // in the text of the reference. `noarg.i` uses no argument.
    assert_text("{noarg.i {1 ~{missing.i}}", "nothing");
}

#[test]
fn a_quoted_argument_ends_at_its_own_quote() {
    // Each missing file stands outside quotes, so it is reported.
    for source in [
        "{noarg.i \"a\" {missing.i}}",
        "{noarg.i 'a' {missing.i}}",
        "{noarg.i \"it's\" {missing.i}}",
        "{noarg.i 'say \"' {missing.i}}",
        // `~"` is a quote of the text and ends nothing.
        "{noarg.i \"say ~\"\" {missing.i}}",
    ] {
        assert_eq!(codes(&preprocess(source)), ["PREPROC007"], "for {source:?}");
    }
}

#[test]
fn a_comment_of_an_include_inside_a_reference_stays_a_comment() {
    let result = preprocess("{noarg.i {remark.i}}");
    let mut names: Vec<&str> = result
        .resolved_includes
        .iter()
        .map(|include| include.name.as_str())
        .collect();
    names.sort_unstable();
    assert_eq!(names, ["noarg.i", "remark.i"]);
}

#[test]
fn a_quote_in_an_include_of_a_string_does_not_end_the_string() {
    // The last argument of the include is quoted. Were the string to end
    // there, the next quote would open one that hides the missing file.
    let result = preprocess("MESSAGE \"{noarg.i \"a\"}\" {missing.i}.");
    assert_eq!(codes(&result), ["PREPROC007"]);
}

#[test]
fn the_length_of_a_string_include_name_counts_the_space_between_arguments() {
    // A name from `{*}` longer than 4096 bytes names no file, and stays text.
    let longest = "a".repeat(4096 - "x.i ".len());
    assert_text(&format!("{{star.i x.i {longest}}}"), "MESSAGE \"xval \".");
    let longer = format!("{longest}a");
    assert_text(
        &format!("{{star.i x.i {longer}}}"),
        &format!("MESSAGE \"{{x.i {longer}}}\"."),
    );
}

#[test]
fn each_string_include_of_a_branch_that_is_not_taken_has_its_own_place() {
    for (string, expected) in [
        ("\"{x.i}\"", &["{x.i}"][..]),
        ("\"ab {x.i} cd { y.i a} ef\"", &["{x.i}", "{ y.i a}"]),
        // A `~` escapes one byte, and the string goes on after it.
        ("\"~{one.i} {x.i} ~~{y.i}\"", &["{x.i}", "{y.i}"]),
        ("\"é~\" {x.i}{y.i}\"", &["{x.i}", "{y.i}"]),
        // A `{` that starts no file name, at the end of the string too.
        ("\"{ } {x.i} {\"", &["{x.i}"]),
        // A brace after the string does not close an include of the string.
        ("\"{x.i \"}", &[]),
        // An include in the arguments of another is not listed by itself.
        ("\"{x.i {y.i}}\"", &["{x.i {y.i}}"]),
    ] {
        let source = format!("&IF FALSE &THEN\nMESSAGE {string}.\n&ENDIF\n");
        let result = preprocess(&source);
        let places: Vec<&str> = result
            .skipped_includes
            .iter()
            .map(|include| written(&source, include.site))
            .collect();
        assert_eq!(places, expected, "for {string:?}");
    }
}
