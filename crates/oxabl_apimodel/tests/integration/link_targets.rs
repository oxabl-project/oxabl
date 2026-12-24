//! What a `[name]` in a doc comment points at.

use oxabl_apimodel::{Doc, DocLink};

use super::*;

fn targets(doc: Option<&Doc>) -> Vec<(&str, Option<&str>, Option<&str>)> {
    let links = doc.map_or(&[][..], |d| d.links.as_slice());
    let target = |l: &'_ DocLink| (l.ty.clone(), l.member.clone());
    assert!(links.iter().all(|l| target(l) != (None, None)), "{links:?}");
    links
        .iter()
        .map(|l| (l.text.as_str(), l.ty.as_deref(), l.member.as_deref()))
        .collect()
}

#[test]
fn a_class_names_itself_and_not_its_constructor() {
    let model = model(&[(
        "src/acme/Order.cls",
        "class acme.Order:\n  constructor public Order():\n  end constructor.\n  \
         /** Copies an [Order], that is an [acme.Order]. */\n  \
         method public void Copy():\n  end method.\nend class.\n",
    )]);
    let item = type_named(&model, "acme.Order");
    let doc = member(item, "Copy").doc.as_deref();
    assert_eq!(
        targets(doc),
        [
            ("Order", Some("acme.Order"), None),
            ("acme.Order", Some("acme.Order"), None),
        ]
    );
}

#[test]
fn a_plain_comment_keeps_a_link_to_a_type_or_to_a_routine() {
    let model = model(&[
        ("src/acme/Order.cls", "class acme.Order:\nend class.\n"),
        (
            "src/a.p",
            "/* Saves an [acme.Order] with [save], not [1]. */\nprocedure run:\nend procedure.\n\
             procedure save:\nend procedure.\n",
        ),
    ]);
    let item = program(&model, "src/a.p");
    assert_eq!(
        targets(routine(item, "run").doc.as_deref()),
        [
            ("acme.Order", Some("acme.Order"), None),
            ("save", None, Some("save")),
        ]
    );
}

#[test]
fn the_comment_of_a_parameter_has_targets() {
    let model = model(&[
        ("src/acme/Order.cls", "class acme.Order:\nend class.\n"),
        (
            "src/a.p",
            "define input parameter n as integer. /// Of an [acme.Order].\n",
        ),
    ]);
    let parameter = &program(&model, "src/a.p").parameters[0];
    assert_eq!(
        targets(parameter.doc.as_deref()),
        [("acme.Order", Some("acme.Order"), None)]
    );
}

#[test]
fn an_include_has_targets_when_no_other_comment_has_a_link() {
    let model = model(&[
        ("src/acme/Order.cls", "class acme.Order:\nend class.\n"),
        (
            "src/acme/m.i",
            "/** Fills an [acme.Order]. */\n\n&GLOBAL-DEFINE n 1\n",
        ),
    ]);
    assert_eq!(
        targets(model.includes[0].doc.as_deref()),
        [("acme.Order", Some("acme.Order"), None)]
    );
}
