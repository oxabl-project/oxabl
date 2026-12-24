//! How the text of one doc comment is read.

use oxabl_apimodel::{Doc, FindingKind};

use super::*;

/// The doc of a method with `comment` and `gap` before it.
fn read_apart(comment: &str, gap: &str) -> Option<Box<Doc>> {
    let text = format!(
        "class acme.Order:\n{comment}{gap}\n  method public void Save():\n  end method.\n\
         end class.\n"
    );
    let model = model(&[("src/acme/Order.cls", &text)]);
    member(type_named(&model, "acme.Order"), "Save").doc.clone()
}

fn read(comment: &str) -> Doc {
    *read_apart(comment, "").unwrap_or_else(|| panic!("no doc of {comment}"))
}

fn body(comment: &str) -> String {
    read(comment)
        .body
        .unwrap_or_else(|| panic!("no body of {comment}"))
}

fn tags(doc: &Doc) -> Vec<(&str, &str)> {
    doc.tags
        .iter()
        .map(|t| (t.name.as_str(), t.text.as_str()))
        .collect()
}

fn links(doc: &Doc) -> Vec<&str> {
    doc.links.iter().map(|l| l.text.as_str()).collect()
}

#[test]
fn only_a_comment_of_more_than_64_kib_is_not_read() {
    for (size, too_long) in [(64 * 1024, false), (64 * 1024 + 1, true)] {
        let comment = format!("/** {} */", "a".repeat(size - "/**  */".len()));
        assert_eq!(comment.len(), size);
        let doc = read(&comment);
        let kinds: Vec<_> = doc.findings.iter().map(|f| f.kind).collect();
        assert_eq!(kinds == [FindingKind::TooLong], too_long, "{size}");
        assert_eq!(doc.raw.is_none(), too_long, "{size}");
    }
}

#[test]
fn a_long_doc_comment_is_still_the_doc_across_a_blank_line() {
    let comment = format!("/** {} */", "a".repeat(64 * 1024));
    let doc = read_apart(&comment, "\n").expect("a doc");
    assert_eq!(doc.findings[0].kind, FindingKind::TooLong);
}

#[test]
fn a_comment_with_tags_alone_can_have_a_blank_line_after_it() {
    for comment in ["/* @param a The a. */", "/* @author someone */"] {
        assert!(read_apart(comment, "\n").is_some(), "{comment}");
    }
}

#[test]
fn a_syntax_heading_alone_does_not_make_a_tool_header() {
    let doc = read("/* Syntax: run it. */");
    assert_eq!(doc.body.as_deref(), Some("Syntax: run it."));
    assert_eq!(tags(&doc), []);
}

#[test]
fn each_heading_of_a_tool_header_has_its_place() {
    let doc = read(
        "/*----\n  File: a.p\n  Purpose: Saves.\n  Syntax: run a.p.\n  Created: today\n  \
         Author(s): someone\n  Notes: none yet\n  Parameters: one\n  Input Parameters: two\n  \
         Output Parameters: three\n  History: four\n----*/",
    );
    assert_eq!(
        doc.body.as_deref(),
        Some(
            "Saves.\n\nNotes: none yet\n\nParameters: one\n\nInput Parameters: two\n\n\
             Output Parameters: three\n\nHistory: four"
        )
    );
    assert_eq!(
        tags(&doc),
        [
            ("syntax", "run a.p."),
            ("created", "today"),
            ("author", "someone"),
        ]
    );
}

#[test]
fn lines_that_only_draw_are_removed_around_the_text() {
    let comment = "/*\n\n  -------\n  Saves it.\n  -------\n\n*/";
    assert_eq!(body(comment), "Saves it.");
}

#[test]
fn the_common_indentation_is_removed_and_no_more() {
    assert_eq!(body("/*\n   Steps:\n     one\n*/"), "Steps:\n  one");
}

#[test]
fn a_divider_is_framed_on_both_sides() {
    assert_eq!(body("/* Saves it --- */"), "Saves it ---");
    assert!(read_apart("/* --- Definitions --- */", "").is_none());
}

#[test]
fn a_tag_is_a_word_alone_after_the_at_sign() {
    let doc = read("/** Write to\n  @acme.example or\n  @ home. */");
    assert_eq!(
        doc.body.as_deref(),
        Some("Write to\n@acme.example or\n@ home.")
    );
    assert_eq!(tags(&doc), []);
}

#[test]
fn a_tag_in_a_fenced_block_is_code_and_one_after_it_is_a_tag() {
    for fence in ["```", "~~~"] {
        let comment = format!(
            "/**\n  Use it so:\n  {fence}\n    @inside code\n  {fence}\n  @after the block\n*/"
        );
        let doc = read(&comment);
        assert_eq!(tags(&doc), [("after", "the block")], "{fence}");
        let body = doc.body.expect("a body");
        assert!(body.contains("\n  @inside code\n"), "{fence}: {body}");
    }
}

#[test]
fn a_block_that_opens_a_section_of_a_tool_header_starts_on_its_own_line() {
    for (block, written) in [
        ("  ```\n    run a.p.\n  ```", "```\n  run a.p.\n```"),
        ("  ~~~\n    run a.p.\n  ~~~", "~~~\n  run a.p.\n~~~"),
        ("  - one\n  - two", "- one\n- two"),
        ("  * one\n  * two", "* one\n* two"),
        ("  1. one\n  2. two", "1. one\n2. two"),
    ] {
        let comment = format!("/*\n  Purpose: Saves it.\n  Notes:\n{block}\n*/");
        let expected = format!("Saves it.\n\nNotes:\n{written}");
        assert_eq!(body(&comment), expected, "{block}");
    }
}

#[test]
fn only_a_whole_mark_before_a_parameter_name_is_dropped() {
    let doc = read("/**\n  @param values[] The values.\n  @param {pre}name The name.\n*/");
    let names: Vec<_> = doc.params.iter().map(|p| p.name.as_str()).collect();
    assert_eq!(names, ["values[]", "{pre}name"]);
}

#[test]
fn the_links_of_each_tag_are_links_of_the_doc() {
    let doc = read(
        "/**\n  @param a See [InParam].\n  @return See [InReturn].\n  \
         @throws acme.Error See [InThrows].\n  @deprecated See [InDeprecated].\n  \
         @see [InSee]\n*/",
    );
    assert_eq!(
        links(&doc),
        ["InParam", "InReturn", "InThrows", "InDeprecated", "InSee"]
    );
}

#[test]
fn an_inline_link_names_what_stands_after_the_word_link() {
    let doc = read("/** Saves. See {@link Helper} and {@link Other the other}. */");
    assert_eq!(links(&doc), ["Helper", "Other"]);
}

#[test]
fn a_link_is_a_name_that_starts_with_a_letter_or_an_underscore() {
    let doc = read("/** See [_hidden], [1] and [-x]. */");
    assert_eq!(links(&doc), ["_hidden"]);
}
