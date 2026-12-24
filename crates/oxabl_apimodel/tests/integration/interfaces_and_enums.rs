//! What an interface inherits, and what the `DEFINE ENUM` statements of an
//! enum hold.

use oxabl_apimodel::{EnumValue, TypeItem};

use super::*;

fn enumeration(text: &str) -> TypeItem {
    let model = model(&[("src/acme/E.cls", text)]);
    model.types[0].clone()
}

fn summary(value: &EnumValue) -> Option<&str> {
    value.doc.as_ref()?.summary.as_deref()
}

#[test]
fn an_interface_lists_each_interface_that_it_inherits() {
    let model = model(&[(
        "src/acme/I.cls",
        "interface acme.I inherits acme.J, acme.K:\nend interface.\n",
    )]);
    let names: Vec<_> = type_named(&model, "acme.I")
        .inherits
        .iter()
        .map(|s| s.name.as_str())
        .collect();
    assert_eq!(names, ["acme.J", "acme.K"]);
}

#[test]
fn an_empty_statement_does_not_part_an_annotation_from_its_enum() {
    let item = enumeration("@acme.Tag.\n.\nenum acme.E:\n  define enum a.\nend enum.\n");
    let names: Vec<_> = item.annotations.iter().map(|a| a.name.as_str()).collect();
    assert_eq!(names, ["acme.Tag"]);
}

#[test]
fn an_enum_that_is_named_flags_is_not_a_flags_enum() {
    for (name, header, flags) in [
        ("Flags", "Flags", false),
        ("acme.Flags", "acme.Flags", false),
        ("Flags", "Flags flags", true),
        ("acme.E", "acme.E flags", true),
    ] {
        let item = enumeration(&format!("enum {header}:\n  define enum a.\nend enum.\n"));
        assert_eq!((item.name.as_str(), item.is_flags), (name, flags));
    }
}

#[test]
fn each_define_enum_statement_adds_its_values() {
    let item = enumeration(
        "enum acme.E flags:\n  define enum Read Write = 4.\n  define enum Both = Read, Write\n    \
         Last = -1.\n  define enum After.\nend enum.\n",
    );
    let values: Vec<_> = item
        .values
        .iter()
        .map(|v| (v.name.as_str(), v.value.as_deref()))
        .collect();
    assert_eq!(
        values,
        [
            ("Read", None),
            ("Write", Some("4")),
            ("Both", Some("Read, Write")),
            ("Last", Some("-1")),
            ("After", None),
        ]
    );
}

#[test]
fn a_comment_at_the_end_of_a_line_is_about_the_only_value_of_the_line() {
    let item = enumeration(
        "enum acme.E:\n  define enum\n    Open // Not paid.\n    Held Sent // One of the two.\n    \
         Closed // Paid.\n    .\n  define enum Void. // Cancelled.\nend enum.\n",
    );
    let found: Vec<_> = item
        .values
        .iter()
        .map(|v| (v.name.as_str(), summary(v)))
        .collect();
    assert_eq!(
        found,
        [
            ("Open", Some("Not paid.")),
            ("Held", None),
            ("Sent", Some("One of the two.")),
            ("Closed", Some("Paid.")),
            ("Void", Some("Cancelled.")),
        ]
    );
}
