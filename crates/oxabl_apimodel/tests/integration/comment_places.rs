//! Which comment documents which declaration.

use oxabl_apimodel::{ApiModel, Doc};

use super::*;

fn class(members: &str) -> ApiModel {
    let text = format!("class acme.Order:\n{members}\nend class.\n");
    model(&[("src/acme/Order.cls", &text)])
}

fn summary(doc: &Option<Box<Doc>>) -> Option<&str> {
    doc.as_ref().and_then(|doc| doc.summary.as_deref())
}

fn member_summary(model: &ApiModel, name: &str) -> Option<String> {
    let item = type_named(model, "acme.Order");
    summary(&member(item, name).doc).map(str::to_owned)
}

#[test]
fn a_comment_after_code_is_no_part_of_the_comment_below_it() {
    let model = class(
        "  define public variable a as integer no-undo. /* About a. */\n  \
         /* About b. */\n  \
         define public variable b as integer no-undo.\n",
    );
    let item = type_named(&model, "acme.Order");
    let doc = member(item, "b").doc.as_ref().expect("a doc");
    assert_eq!(doc.raw.as_deref(), Some("/* About b. */"));
}

#[test]
fn a_comment_at_the_end_of_a_line_documents_the_last_item_of_the_line() {
    let model = class(
        "  method public void m(input table tt, input n as integer, // About n.\n    \
         input l as logical):\n  end method.\n",
    );
    let item = type_named(&model, "acme.Order");
    let docs: Vec<_> = member(item, "m")
        .parameters
        .iter()
        .map(|p| (p.name.as_str(), summary(&p.doc)))
        .collect();
    assert_eq!(docs, [("tt", None), ("n", Some("About n.")), ("l", None)]);
}

#[test]
fn a_list_of_initial_values_does_not_end_the_line_of_its_field() {
    let model = class(
        "  define public temp-table tt no-undo\n    \
         field f as integer extent 3 initial [1, 2, 3] /* About f. */\n    \
         field g as integer.\n",
    );
    let item = type_named(&model, "acme.Order");
    let table = member(item, "tt").table.as_ref().expect("a temp-table");
    assert_eq!(summary(&table.fields[0].doc), Some("About f."));
    assert_eq!(summary(&table.fields[1].doc), None);
}

#[test]
fn a_comment_with_code_after_it_documents_no_parameter() {
    let model = class(
        "  method public void m(input a as integer /* aside */, input b as integer):\n  \
         end method.\n",
    );
    let item = type_named(&model, "acme.Order");
    let docs: Vec<_> = member(item, "m")
        .parameters
        .iter()
        .map(|p| summary(&p.doc))
        .collect();
    assert_eq!(docs, [None, None]);
}

#[test]
fn a_comment_after_a_parameter_list_documents_no_parameter() {
    let model = class(
        "  method public abstract void m(\n    \
         input a as integer). // About the method.\n",
    );
    let item = type_named(&model, "acme.Order");
    assert_eq!(summary(&member(item, "m").parameters[0].doc), None);
}

#[test]
fn a_comment_directly_after_the_colon_is_first_in_the_body() {
    let model = model(&[(
        "src/p.p",
        "procedure p:/* Does p. */\nend procedure.\n",
    )]);
    let doc = &routine(program(&model, "src/p.p"), "p").doc;
    assert_eq!(summary(doc), Some("Does p."));
}

#[test]
fn an_editor_directive_is_skipped_at_the_start_of_a_body() {
    let model = model(&[(
        "src/p.p",
        "procedure p :\n&ANALYZE-SUSPEND _UIB-CODE-BLOCK _PROCEDURE\n\
         /* Does p. */\nend procedure.\n",
    )]);
    let doc = &routine(program(&model, "src/p.p"), "p").doc;
    assert_eq!(summary(doc), Some("Does p."));
}

#[test]
fn the_comment_before_wins_over_the_one_in_the_body_when_both_are_alike() {
    let model = class(
        "  /* Above, plain. */\n  method public void plain():\n    /* Inside, plain. */\n  \
         end method.\n\n  \
         /** Above, a doc. */\n  method public void marked():\n    /** Inside, a doc. */\n  \
         end method.\n",
    );
    assert_eq!(
        member_summary(&model, "plain").as_deref(),
        Some("Above, plain.")
    );
    assert_eq!(
        member_summary(&model, "marked").as_deref(),
        Some("Above, a doc.")
    );
}
