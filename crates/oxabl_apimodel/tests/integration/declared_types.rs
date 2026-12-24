//! The types, extents, access and passing words that a declaration states.

use oxabl_apimodel::{Access, Extent, Parameter};

use super::*;

fn class(members: &str) -> ApiModel {
    let text = format!("class acme.Order:\n{members}\nend class.\n");
    model(&[("src/acme/Order.cls", &text)])
}

#[test]
fn each_name_of_one_var_statement_is_a_member() {
    let model = class("  var public integer[3] a, b.\n");
    let item = type_named(&model, "acme.Order");
    for name in ["a", "b"] {
        let found = member(item, name);
        assert_eq!(found.access, Access::Public, "{name}");
        assert_eq!(found.extent, Some(Extent { size: Some(3) }), "{name}");
    }
}

#[test]
fn a_dynamic_array_has_an_extent_and_no_size() {
    let model = model(&[
        (
            "src/acme/Order.cls",
            "class acme.Order:\n  \
             define public variable word as integer extent no-undo.\n  \
             define public variable zero as integer extent 0 no-undo.\n  \
             var public integer[] short.\n  \
             method public void m(input p as integer extent 0):\n  end method.\n\
             end class.\n",
        ),
        (
            "src/a.p",
            "define new shared variable s as integer extent no-undo.\n\
             function f returns integer extent 0 () forward.\n",
        ),
    ]);
    let item = type_named(&model, "acme.Order");
    let dynamic = Some(Extent { size: None });
    for name in ["word", "zero", "short"] {
        assert_eq!(member(item, name).extent, dynamic, "{name}");
    }
    assert_eq!(member(item, "m").parameters[0].extent, dynamic);
    let main = program(&model, "src/a.p");
    assert_eq!(main.shared[0].extent, dynamic);
    assert_eq!(routine(main, "f").extent, dynamic);
}

#[test]
fn a_generic_class_has_its_type_arguments() {
    let model = class(
        "  define public variable a as HashMap<acme.Id, List<acme.Item>> no-undo.\n  \
         define public variable b as List<acme.Item> no-undo.\n",
    );
    let item = type_named(&model, "acme.Order");
    for (name, class) in [
        ("a", "HashMap<acme.Id, List<acme.Item>>"),
        ("b", "List<acme.Item>"),
    ] {
        let ty = member(item, name).ty.as_ref().expect("a type");
        assert_eq!(ty.class.as_deref(), Some(class), "{name}");
    }
}

#[test]
fn an_accessor_has_its_own_access_word() {
    let model = class(
        "  define public property p as integer no-undo get. protected set.\n  \
         define public property q as integer no-undo protected get. private set.\n",
    );
    let item = type_named(&model, "acme.Order");
    let access = |name: &str| {
        let found = member(item, name);
        let of = |a: &Option<oxabl_apimodel::Accessor>| a.as_ref().map(|a| a.access);
        (of(&found.get), of(&found.set))
    };
    assert_eq!(access("p"), (Some(Access::Public), Some(Access::Protected)));
    assert_eq!(
        access("q"),
        (Some(Access::Protected), Some(Access::Private))
    );
}

#[test]
fn a_constructor_can_be_documented_first_in_its_body() {
    let model =
        class("  constructor public Order():\n    /* Starts an order. */\n  end constructor.\n");
    let item = type_named(&model, "acme.Order");
    let doc = member(item, "Order").doc.as_ref().expect("a doc");
    assert_eq!(doc.summary.as_deref(), Some("Starts an order."));
}

#[test]
fn only_the_stated_passing_words_of_a_parameter_are_set() {
    let model = model(&[(
        "src/a.p",
        "define temp-table tt field f as integer.\n\
         define input parameter a as integer.\n\
         define input parameter table for tt.\n\
         define input parameter table-handle h.\n\
         define input parameter table-handle k bind.\n\
         define input parameter table-handle l by-value.\n\
         define input parameter table for tt append.\n",
    )]);
    let words = |p: &Parameter| (p.by_value, p.bind, p.append);
    let found: Vec<_> = program(&model, "src/a.p")
        .parameters
        .iter()
        .map(words)
        .collect();
    assert_eq!(
        found,
        [
            (false, false, false),
            (false, false, false),
            (false, false, false),
            (false, true, false),
            (true, false, false),
            (false, false, true),
        ]
    );
}
